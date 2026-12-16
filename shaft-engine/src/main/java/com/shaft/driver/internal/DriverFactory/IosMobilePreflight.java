package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * macOS XCUITest preflight helpers (#8381, #8398): validates full Xcode (not CommandLineTools),
 * resolves available CoreSimulator devices from {@code xcrun simctl list devices available --json},
 * rejects {@code iPhoneOS} device {@code .app}/{@code .ipa} bundles fail-closed, and checks Mach-O
 * slices with {@code lipo -archs}.
 */
final class IosMobilePreflight {
    private static final JsonMapper JSON = JsonMapper.builder().build();
    private static final Pattern IOS_RUNTIME_PATTERN = Pattern.compile("SimRuntime\\.iOS-([0-9-]+)$");
    private static final Pattern CF_BUNDLE_EXECUTABLE_XML =
            Pattern.compile("<key>CFBundleExecutable</key>\\s*<string>([^<]+)</string>");
    private static final int MAX_PLIST_BYTES = 2_000_000;

    record SimulatorSelection(String udid, String name, String platformVersion) {
    }

    private record Candidate(SimulatorSelection selection, boolean booted, int major, int minor, int patch) {
    }

    private IosMobilePreflight() {
        throw new IllegalStateException("Utility class");
    }

    static void verifyXcodeReady(MobilePreflightSupport.CommandRunner runner) {
        Optional<String> devDir = runner.run("xcode-select", "-p");
        if (devDir.isPresent()) {
            String trimmed = devDir.get().trim();
            if (trimmed.isEmpty() || trimmed.contains("CommandLineTools")) {
                throw MobilePreflightSupport.fail("Xcode.app is required for iOS execution (xcode-select -p is '"
                        + trimmed + "'). Run: sudo xcode-select -s /Applications/Xcode.app/Contents/Developer");
            }
        }
        Optional<String> firstLaunch = runner.run("xcodebuild", "-checkFirstLaunchStatus");
        if (firstLaunch.isPresent()) {
            String text = firstLaunch.get().trim();
            String lower = text.toLowerCase(Locale.ROOT);
            if (!text.isEmpty() && (lower.contains("error:") || lower.contains("requires xcode")
                    || lower.contains("license") || lower.contains("install"))) {
                throw MobilePreflightSupport.fail("Xcode first-launch check failed: " + text
                        + ". Run: sudo xcodebuild -runFirstLaunch");
            }
        }
    }

    static boolean isIosSimulatorAppBundle(Path appDir) {
        return isIosSimulatorAppBundle(appDir, null);
    }

    static boolean isIosSimulatorAppBundle(
            Path appDir, @javax.annotation.Nullable MobilePreflightSupport.CommandRunner runner) {
        if (appDir == null || !Files.isDirectory(appDir)) {
            return false;
        }
        Path plist = appDir.resolve("Info.plist");
        if (!Files.isRegularFile(plist)) {
            return false;
        }
        try {
            byte[] bytes = Files.readAllBytes(plist);
            return isSimulatorPlistBytes(bytes, plist, runner);
        } catch (IOException e) {
            return false;
        }
    }

    static void validateAppBundlePath(String appPath) {
        validateAppBundlePath(appPath, "");
    }

    static void validateAppBundlePath(String appPath, String udid) {
        validateAppBundlePath(appPath, udid, MobilePreflightSupport::runCommand);
    }

    static void validateAppBundlePath(String appPath, String udid, MobilePreflightSupport.CommandRunner runner) {
        validateAppBundlePath(appPath, udid, runner,
                System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
    }

    static void validateAppBundlePath(
            String appPath,
            String udid,
            @javax.annotation.Nullable MobilePreflightSupport.CommandRunner runner,
            String hostOsName,
            String hostOsArch) {
        if (appPath == null || appPath.isBlank() || isLikelyPhysicalDeviceUdid(udid)) {
            return;
        }
        String trimmedPath = appPath.trim();
        Path bundle = Path.of(trimmedPath);
        if (Files.isRegularFile(bundle) && trimmedPath.toLowerCase(Locale.ROOT).endsWith(".ipa")) {
            validateIpaForSimulator(bundle, trimmedPath, runner);
            return;
        }
        if (!Files.isDirectory(bundle) || !Files.isRegularFile(bundle.resolve("Info.plist"))) {
            return;
        }
        if (!isIosSimulatorAppBundle(bundle, runner)) {
            throw MobilePreflightSupport.fail("iOS Simulator session cannot install device bundle '" + appPath
                    + "' (Info.plist lacks confirmed iPhoneSimulator platform). Build an iphonesimulator .app bundle instead.");
        }
        validateBundleExecutableArchitectures(bundle, runner, hostOsName, hostOsArch);
    }

    private static void validateIpaForSimulator(
            Path ipaFile, String appPath, @javax.annotation.Nullable MobilePreflightSupport.CommandRunner runner) {
        byte[] plistBytes = readIpaInfoPlist(ipaFile, appPath);
        if (!isSimulatorPlistBytes(plistBytes, null, runner)) {
            throw MobilePreflightSupport.fail("iOS Simulator session cannot install .ipa archive '" + appPath
                    + "' (CoreSimulator requires an iphonesimulator .app bundle, not an iphoneos .ipa).");
        }
    }

    private static byte[] readIpaInfoPlist(Path ipaFile, String appPath) {
        try (ZipFile zip = new ZipFile(ipaFile.toFile())) {
            var entries = zip.entries();
            while (entries.hasMoreElements()) {
                ZipEntry entry = entries.nextElement();
                String name = entry.getName();
                if (!entry.isDirectory() && name != null && isPayloadAppInfoPlist(name)
                        && entry.getSize() <= MAX_PLIST_BYTES) {
                    try (InputStream input = zip.getInputStream(entry)) {
                        return input.readNBytes(MAX_PLIST_BYTES);
                    }
                }
            }
        } catch (IOException e) {
            throw MobilePreflightSupport.fail("iOS Simulator session cannot inspect .ipa archive '" + appPath
                    + "' (CoreSimulator requires an iphonesimulator .app bundle): " + e.getMessage());
        }
        throw MobilePreflightSupport.fail("iOS Simulator session cannot install .ipa archive '" + appPath
                + "' (missing Payload/*.app/Info.plist; CoreSimulator requires an iphonesimulator .app bundle).");
    }

    private static boolean isPayloadAppInfoPlist(String entryName) {
        String normalized = entryName.replace('\\', '/');
        if (!normalized.startsWith("Payload/") || !normalized.endsWith(".app/Info.plist")) {
            return false;
        }
        String withoutPrefix = normalized.substring("Payload/".length());
        int slash = withoutPrefix.indexOf('/');
        return slash > 0 && withoutPrefix.substring(slash + 1).equals("Info.plist");
    }

    private static boolean isSimulatorPlistBytes(
            byte[] bytes,
            @javax.annotation.Nullable Path existingPlistPath,
            @javax.annotation.Nullable MobilePreflightSupport.CommandRunner runner) {
        String ascii = new String(bytes, StandardCharsets.ISO_8859_1);
        String lower = ascii.toLowerCase(Locale.ROOT);
        boolean hasSim = lower.contains("iphonesimulator");
        boolean hasDevice = lower.contains("iphoneos");
        if (hasDevice && !hasSim) {
            return false;
        }
        if (hasSim) {
            return true;
        }
        if (runner == null) {
            return false;
        }
        String plutilPlatform = extractPlistKeyWithPlutil(bytes, existingPlistPath, "DTPlatformName", runner);
        return "iphonesimulator".equalsIgnoreCase(plutilPlatform);
    }

    private static String extractPlistKeyWithPlutil(
            byte[] bytes,
            @javax.annotation.Nullable Path existingPlistPath,
            String key,
            MobilePreflightSupport.CommandRunner runner) {
        Path tempPlist = null;
        try {
            Path target = existingPlistPath;
            if (target == null) {
                tempPlist = Files.createTempFile("shaft-ios-plist-", ".plist");
                Files.write(tempPlist, bytes);
                target = tempPlist;
            }
            Optional<String> out = runner.run("plutil", "-extract", key, "raw", target.toString());
            if (out.isEmpty()) {
                return "";
            }
            String trimmed = out.get().trim();
            if (trimmed.isEmpty() || trimmed.toLowerCase(Locale.ROOT).contains("no value at")) {
                return "";
            }
            return trimmed;
        } catch (IOException ignored) {
            return "";
        } finally {
            if (tempPlist != null) {
                try {
                    Files.deleteIfExists(tempPlist);
                } catch (IOException ignored) {
                    // Best-effort cleanup of temp plist copy.
                }
            }
        }
    }

    private static void validateBundleExecutableArchitectures(
            Path bundleDir,
            @javax.annotation.Nullable MobilePreflightSupport.CommandRunner runner,
            String hostOsName,
            String hostOsArch) {
        if (runner == null || !isMacOs(hostOsName)) {
            return;
        }
        String execName = resolveExecutableName(bundleDir, runner);
        if (execName.isBlank()) {
            return;
        }
        Optional<String> lipoOut = readLipoArchitectures(bundleDir.resolve(execName), runner);
        lipoOut.ifPresent(rawArchs -> verifyArchitectureSlices(execName, rawArchs, hostOsArch));
    }

    private static Optional<String> readLipoArchitectures(Path executable, MobilePreflightSupport.CommandRunner runner) {
        if (!Files.isRegularFile(executable)) {
            return Optional.empty();
        }
        Optional<String> lipoOut = runner.run("lipo", "-archs", executable.toString());
        if (lipoOut.isEmpty() || lipoOut.get().isBlank()) {
            return Optional.empty();
        }
        return Optional.of(lipoOut.get().trim());
    }

    private static void verifyArchitectureSlices(String execName, String rawArchs, String hostOsArch) {
        List<String> archs = Arrays.stream(rawArchs.split("\\s+"))
                .filter(token -> !token.isBlank())
                .map(token -> token.toLowerCase(Locale.ROOT))
                .toList();
        if (archs.isEmpty()) {
            return;
        }
        if (!archs.contains("x86_64") && !archs.contains("arm64")) {
            throw MobilePreflightSupport.fail("iOS Simulator executable '" + execName + "' has unsupported Mach-O slices ["
                    + rawArchs + "] for host arch '" + hostOsArch
                    + "'. Rebuild for iphonesimulator.");
        }
        if (isIntelArch(hostOsArch) && !archs.contains("x86_64")) {
            throw MobilePreflightSupport.fail("iOS Simulator executable '" + execName + "' only contains [" + rawArchs
                    + "] slices, which cannot run on Intel host '" + hostOsArch
                    + "'. Rebuild for iphonesimulator with x86_64/universal slices (avoid ARCHS=arm64 EXCLUDED_ARCHS=x86_64).");
        }
        if (isArm64Arch(hostOsArch) && !archs.contains("arm64") && archs.contains("x86_64")) {
            ReportManagerHelper.logDiscrete("iOS Simulator executable '" + execName
                    + "' contains x86_64-only slices on Apple Silicon (" + hostOsArch
                    + "); CoreSimulator will run under Rosetta if available.", Level.WARN);
        }
    }

    private static String resolveExecutableName(Path bundleDir, MobilePreflightSupport.CommandRunner runner) {
        Path plist = bundleDir.resolve("Info.plist");
        Optional<String> plutilOut = runner.run("plutil", "-extract", "CFBundleExecutable", "raw", plist.toString());
        if (plutilOut.isPresent()) {
            String candidate = plutilOut.get().trim();
            if (!candidate.isEmpty() && !candidate.toLowerCase(Locale.ROOT).contains("no value at")
                    && !candidate.toLowerCase(Locale.ROOT).contains("error:")) {
                return candidate;
            }
        }
        try {
            String text = Files.readString(plist, StandardCharsets.ISO_8859_1);
            Matcher matcher = CF_BUNDLE_EXECUTABLE_XML.matcher(text);
            if (matcher.find()) {
                return matcher.group(1).trim();
            }
        } catch (IOException ignored) {
            // Fall through to bundle stem fallback.
        }
        Path fileName = bundleDir.getFileName();
        if (fileName != null) {
            String stem = fileName.toString();
            if (stem.endsWith(".app") && stem.length() > 4) {
                return stem.substring(0, stem.length() - 4);
            }
        }
        return "";
    }

    private static boolean isMacOs(String osName) {
        if (osName == null) {
            return false;
        }
        String lower = osName.toLowerCase(Locale.ROOT);
        return lower.contains("mac") || lower.contains("darwin");
    }

    private static boolean isIntelArch(String osArch) {
        if (osArch == null) {
            return false;
        }
        String lower = osArch.toLowerCase(Locale.ROOT);
        return lower.equals("x86_64") || lower.equals("amd64");
    }

    private static boolean isArm64Arch(String osArch) {
        if (osArch == null) {
            return false;
        }
        String lower = osArch.toLowerCase(Locale.ROOT);
        return lower.equals("arm64") || lower.equals("aarch64");
    }

    private static boolean isLikelyPhysicalDeviceUdid(String udid) {
        if (udid == null || udid.isBlank()) {
            return false;
        }
        String trimmed = udid.trim();
        // Simulator UDIDs are 36-char hyphenated UUIDs; physical Apple device UDIDs are 24-hex / 40-hex / 00008...-....
        return !trimmed.matches("^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$");
    }

    static Optional<SimulatorSelection> resolveAvailableSimulator(
            String requestedDevice, String requestedVersion, String udid, MobilePreflightSupport.CommandRunner runner) {
        Optional<String> raw = runner.run("xcrun", "simctl", "list", "devices", "available", "--json");
        if (raw.isEmpty() || raw.get().isBlank()) {
            return Optional.empty();
        }
        List<Candidate> candidates = parseCandidates(raw.get());
        if (candidates.isEmpty()) {
            return Optional.empty();
        }
        String wantedUdid = udid == null ? "" : udid.trim();
        if (!wantedUdid.isEmpty()) {
            return candidates.stream()
                    .map(Candidate::selection)
                    .filter(sel -> sel.udid().equalsIgnoreCase(wantedUdid))
                    .findFirst();
        }
        Optional<SimulatorSelection> picked = pickBestCandidate(candidates,
                requestedDevice == null ? "" : requestedDevice.trim(),
                requestedVersion == null ? "" : requestedVersion.trim());
        picked.ifPresent(sel -> ReportManagerHelper.logDiscrete(
                "Resolved iOS Simulator '" + sel.name() + "' (" + sel.platformVersion() + ", udid=" + sel.udid() + ").",
                Level.INFO));
        return picked;
    }

    private static List<Candidate> parseCandidates(String jsonText) {
        try {
            JsonNode root = JSON.readTree(jsonText);
            JsonNode devices = root.path("devices");
            if (!devices.isObject()) {
                return List.of();
            }
            List<Candidate> out = new ArrayList<>();
            Iterator<Map.Entry<String, JsonNode>> runtimes = devices.properties().iterator();
            while (runtimes.hasNext()) {
                Map.Entry<String, JsonNode> runtime = runtimes.next();
                String version = parseIosRuntimeVersion(runtime.getKey());
                if (version.isEmpty() || !runtime.getValue().isArray()) {
                    continue;
                }
                int[] semver = parseSemver(version);
                for (JsonNode dev : runtime.getValue()) {
                    if (!dev.path("isAvailable").asBoolean(true)) {
                        continue;
                    }
                    String deviceUdid = dev.path("udid").asText("").trim();
                    String name = dev.path("name").asText("").trim();
                    if (!deviceUdid.isEmpty() && !name.isEmpty()) {
                        boolean booted = "Booted".equalsIgnoreCase(dev.path("state").asText(""));
                        out.add(new Candidate(new SimulatorSelection(deviceUdid, name, version),
                                booted, semver[0], semver[1], semver[2]));
                    }
                }
            }
            out.sort(Comparator.comparingInt(Candidate::major)
                    .thenComparingInt(Candidate::minor)
                    .thenComparingInt(Candidate::patch)
                    .reversed());
            return out;
        } catch (RuntimeException ignored) {
            return List.of();
        }
    }

    private static Optional<SimulatorSelection> pickBestCandidate(
            List<Candidate> candidates, String wantedDevice, String wantedVersion) {
        Optional<Candidate> exactBooted = candidates.stream()
                .filter(c -> c.booted() && matches(c, wantedDevice, wantedVersion))
                .findFirst();
        if (exactBooted.isPresent()) {
            return Optional.of(exactBooted.get().selection());
        }
        Optional<Candidate> exact = candidates.stream()
                .filter(c -> matches(c, wantedDevice, wantedVersion))
                .findFirst();
        if (exact.isPresent()) {
            return Optional.of(exact.get().selection());
        }
        Optional<Candidate> anyBooted = candidates.stream().filter(Candidate::booted).findFirst();
        if (anyBooted.isPresent()) {
            return Optional.of(anyBooted.get().selection());
        }
        return candidates.stream()
                .filter(c -> c.selection().name().toLowerCase(Locale.ROOT).contains("iphone"))
                .findFirst()
                .or(() -> Optional.of(candidates.getFirst()))
                .map(Candidate::selection);
    }

    private static boolean matches(Candidate candidate, String wantedDevice, String wantedVersion) {
        boolean deviceOk = wantedDevice.isEmpty()
                || candidate.selection().name().equalsIgnoreCase(wantedDevice);
        boolean versionOk = wantedVersion.isEmpty()
                || candidate.selection().platformVersion().equals(wantedVersion)
                || candidate.selection().platformVersion().startsWith(wantedVersion + ".");
        return deviceOk && versionOk;
    }

    static String parseIosRuntimeVersion(String runtimeKey) {
        if (runtimeKey == null) {
            return "";
        }
        Matcher matcher = IOS_RUNTIME_PATTERN.matcher(runtimeKey.trim());
        return matcher.find() ? matcher.group(1).replace('-', '.') : "";
    }

    private static int[] parseSemver(String version) {
        String[] parts = version.split("\\.", -1);
        int major = parts.length > 0 ? parsePositiveInt(parts[0]) : 0;
        int minor = parts.length > 1 ? parsePositiveInt(parts[1]) : 0;
        int patch = parts.length > 2 ? parsePositiveInt(parts[2]) : 0;
        return new int[]{major, minor, patch};
    }

    private static int parsePositiveInt(String part) {
        try {
            return Integer.parseInt(part);
        } catch (NumberFormatException ignored) {
            return 0;
        }
    }
}
