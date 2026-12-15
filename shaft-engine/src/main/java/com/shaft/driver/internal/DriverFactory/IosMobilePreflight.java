package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * macOS XCUITest preflight helpers (#8381): validates full Xcode (not CommandLineTools), resolves
 * available CoreSimulator devices from {@code xcrun simctl list devices available --json}, and rejects
 * {@code iPhoneOS} device bundles when targeting an iOS Simulator.
 */
final class IosMobilePreflight {
    private static final JsonMapper JSON = JsonMapper.builder().build();
    private static final Pattern IOS_RUNTIME_PATTERN = Pattern.compile("SimRuntime\\.iOS-([0-9-]+)$");

    record SimulatorSelection(String udid, String name, String platformVersion) {
    }

    private record Candidate(SimulatorSelection selection, boolean booted, int major, int minor, int patch) {
    }

    private IosMobilePreflight() {
        throw new IllegalStateException("Utility class");
    }

    static void verifyXcodeReady(MobilePreflight.CommandRunner runner) {
        Optional<String> devDir = runner.run("xcode-select", "-p");
        if (devDir.isPresent()) {
            String trimmed = devDir.get().trim();
            if (trimmed.isEmpty() || trimmed.contains("CommandLineTools")) {
                throw MobilePreflight.fail("Xcode.app is required for iOS execution (xcode-select -p is '"
                        + trimmed + "'). Run: sudo xcode-select -s /Applications/Xcode.app/Contents/Developer");
            }
        }
        Optional<String> firstLaunch = runner.run("xcodebuild", "-checkFirstLaunchStatus");
        if (firstLaunch.isPresent()) {
            String text = firstLaunch.get().trim();
            String lower = text.toLowerCase(Locale.ROOT);
            if (!text.isEmpty() && (lower.contains("error:") || lower.contains("requires xcode")
                    || lower.contains("license") || lower.contains("install"))) {
                throw MobilePreflight.fail("Xcode first-launch check failed: " + text
                        + ". Run: sudo xcodebuild -runFirstLaunch");
            }
        }
    }

    static boolean isIosSimulatorAppBundle(Path appDir) {
        if (appDir == null || !Files.isDirectory(appDir)) {
            return false;
        }
        Path plist = appDir.resolve("Info.plist");
        if (!Files.isRegularFile(plist)) {
            return false;
        }
        try {
            String ascii = Files.readString(plist, StandardCharsets.ISO_8859_1);
            if (ascii.contains("iPhoneSimulator") || ascii.contains("iphonesimulator")) {
                return true;
            }
            return !(ascii.contains("iPhoneOS") && !ascii.contains("iPhoneSimulator"));
        } catch (IOException e) {
            return false;
        }
    }

    static void validateAppBundlePath(String appPath) {
        validateAppBundlePath(appPath, "");
    }

    static void validateAppBundlePath(String appPath, String udid) {
        if (appPath == null || appPath.isBlank() || isLikelyPhysicalDeviceUdid(udid)) {
            return;
        }
        Path bundle = Path.of(appPath.trim());
        if (!Files.isDirectory(bundle) || !Files.isRegularFile(bundle.resolve("Info.plist"))) {
            return;
        }
        if (!isIosSimulatorAppBundle(bundle)) {
            throw MobilePreflight.fail("iOS Simulator session cannot install iPhoneOS device bundle '" + appPath
                    + "' (Info.plist lacks iPhoneSimulator platform). Build an iphonesimulator .app bundle instead.");
        }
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
            String requestedDevice, String requestedVersion, String udid, MobilePreflight.CommandRunner runner) {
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
