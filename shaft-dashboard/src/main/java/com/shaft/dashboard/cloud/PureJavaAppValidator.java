package com.shaft.dashboard.cloud;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * Pure-Java ZIP/archive validator for {@code .apk} (Android) and {@code .ipa} (iOS) binaries
 * with zero Python or external CLI dependencies.
 */
public final class PureJavaAppValidator {

    private static final long MAX_PLIST_BYTES = 2_000_000L;
    private static final Pattern XML_KEY_VAL = Pattern.compile(
            "<key>\\s*([^<]+?)\\s*</key>\\s*<string>\\s*([^<]*?)\\s*</string>", Pattern.DOTALL);

    /**
     * Structured validation result for a mobile application binary.
     */
    public record AppInspectionResult(
            boolean valid,
            String detectedOs,
            String format,
            @Nullable String applePlatform,
            @Nullable String bundleId,
            @Nullable String version,
            List<String> abis,
            boolean emulatorOnlyApk,
            String message) {

        public AppInspectionResult {
            abis = abis == null ? List.of() : List.copyOf(abis);
        }

        /** Converts this inspection result to a JSON-friendly map. */
        public Map<String, Object> toMap() {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("valid", valid);
            m.put("detectedOs", detectedOs);
            m.put("format", format);
            m.put("applePlatform", applePlatform);
            m.put("bundleId", bundleId);
            m.put("version", version);
            m.put("abis", abis);
            m.put("emulatorOnlyApk", emulatorOnlyApk);
            m.put("message", message);
            return m;
        }
    }

    private PureJavaAppValidator() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Inspects an {@code .apk} or {@code .ipa} file and verifies compatibility with {@code expectedOs}
     * ({@code android} or {@code ios}) and {@code forCloudDevice}.
     *
     * @param appFile        candidate archive file
     * @param expectedOs     expected mobile OS ({@code android} or {@code ios})
     * @param forCloudDevice {@code true} when targeting a real-device cloud farm
     * @return inspection result
     */
    public static AppInspectionResult validate(
            @Nullable Path appFile, @Nullable String expectedOs, boolean forCloudDevice) {
        if (appFile == null || !Files.isRegularFile(appFile) || Files.isSymbolicLink(appFile)) {
            return new AppInspectionResult(false, "unknown", "missing", null, null, null,
                    List.of(), false, "App file does not exist or is not a regular file");
        }
        Path leafPath = appFile.getFileName();
        String name = leafPath != null ? leafPath.toString().toLowerCase(Locale.ROOT) : "";
        String normOs = expectedOs == null ? "" : expectedOs.trim().toLowerCase(Locale.ROOT);
        try (ZipFile zip = new ZipFile(appFile.toFile())) {
            if (name.endsWith(".apk") || zip.getEntry("AndroidManifest.xml") != null) {
                return inspectApk(zip, normOs, forCloudDevice);
            }
            if (name.endsWith(".ipa") || hasPayloadApp(zip)) {
                return inspectIpa(zip, normOs, forCloudDevice);
            }
            return new AppInspectionResult(false, "unknown", "unknown", null, null, null,
                    List.of(), false, "Archive is neither a valid .apk nor .ipa");
        } catch (IOException e) {
            return new AppInspectionResult(false, "unknown", "invalid-zip", null, null, null,
                    List.of(), false, "Invalid zip archive: " + e.getMessage());
        }
    }

    private static AppInspectionResult inspectApk(ZipFile zip, String expectedOs, boolean forCloudDevice) {
        boolean hasManifest = zip.getEntry("AndroidManifest.xml") != null;
        if (!hasManifest) {
            return new AppInspectionResult(false, "android", "apk", null, null, null,
                    List.of(), false, "Missing AndroidManifest.xml in .apk archive");
        }
        Set<String> abis = new LinkedHashSet<>();
        var entries = zip.entries();
        while (entries.hasMoreElements()) {
            String en = entries.nextElement().getName();
            if (en != null && en.startsWith("lib/")) {
                int slash = en.indexOf('/', 4);
                if (slash > 4) {
                    abis.add(en.substring(4, slash));
                }
            }
        }
        boolean emuOnly = !abis.isEmpty() && abis.stream().allMatch(a -> "x86".equals(a) || "x86_64".equals(a));
        if (!expectedOs.isEmpty() && !"android".equals(expectedOs)) {
            return new AppInspectionResult(false, "android", "apk", null, null, null,
                    new ArrayList<>(abis), emuOnly, "Expected " + expectedOs + " build but got Android .apk");
        }
        if (forCloudDevice && emuOnly) {
            return new AppInspectionResult(false, "android", "apk", null, null, null,
                    new ArrayList<>(abis), true, "Emulator-only x86/x86_64 .apk cannot run on cloud real devices");
        }
        return new AppInspectionResult(true, "android", "apk", null, null, null,
                new ArrayList<>(abis), emuOnly, "Valid Android .apk");
    }

    private static AppInspectionResult inspectIpa(ZipFile zip, String expectedOs, boolean forCloudDevice)
            throws IOException {
        ZipEntry plist = findTopLevelAppInfoPlist(zip);
        if (plist == null) {
            return new AppInspectionResult(false, "ios", "ipa", null, null, null,
                    List.of(), false, "Missing Payload/*.app/Info.plist in .ipa archive");
        }
        if (plist.getSize() > MAX_PLIST_BYTES) {
            return new AppInspectionResult(false, "ios", "ipa", null, null, null,
                    List.of(), false, "Info.plist exceeds 2 MB limit");
        }
        byte[] bytes;
        try (InputStream is = zip.getInputStream(plist)) {
            bytes = is.readNBytes((int) MAX_PLIST_BYTES);
        }
        String text = new String(bytes, StandardCharsets.ISO_8859_1);
        Map<String, String> xmlKv = parseXmlPlistPairs(text);
        String platform = detectApplePlatform(text, xmlKv);
        String bundleId = xmlKv.get("CFBundleIdentifier");
        String version = xmlKv.get("CFBundleShortVersionString");
        return validateIpaTarget(expectedOs, forCloudDevice, platform, bundleId, version);
    }

    private static AppInspectionResult validateIpaTarget(
            String expectedOs,
            boolean forCloudDevice,
            @Nullable String platform,
            @Nullable String bundleId,
            @Nullable String version) {
        if (!expectedOs.isEmpty() && !"ios".equals(expectedOs)) {
            return new AppInspectionResult(false, "ios", "ipa", platform, bundleId, version,
                    List.of(), false, "Expected " + expectedOs + " build but got iOS .ipa");
        }
        if (forCloudDevice && "iphonesimulator".equalsIgnoreCase(platform)) {
            return new AppInspectionResult(false, "ios", "ipa", platform, bundleId, version,
                    List.of(), false, "iphonesimulator .ipa cannot run on cloud real devices");
        }
        if (!forCloudDevice && "iphoneos".equalsIgnoreCase(platform)) {
            return new AppInspectionResult(false, "ios", "ipa", platform, bundleId, version,
                    List.of(), false, "iphoneos .ipa cannot run on local iOS Simulator");
        }
        String platformLabel = platform == null ? "unknown platform" : platform;
        return new AppInspectionResult(true, "ios", "ipa", platform, bundleId, version,
                List.of(), false, "Valid iOS .ipa (" + platformLabel + ")");
    }

    private static boolean hasPayloadApp(ZipFile zip) {
        return findTopLevelAppInfoPlist(zip) != null;
    }

    private static @Nullable ZipEntry findTopLevelAppInfoPlist(ZipFile zip) {
        var entries = zip.entries();
        while (entries.hasMoreElements()) {
            ZipEntry entry = entries.nextElement();
            String name = entry.getName();
            if (!entry.isDirectory() && name != null && name.startsWith("Payload/") && name.endsWith(".app/Info.plist")) {
                return entry;
            }
        }
        return null;
    }

    private static Map<String, String> parseXmlPlistPairs(String text) {
        Map<String, String> kv = new LinkedHashMap<>();
        Matcher m = XML_KEY_VAL.matcher(text);
        while (m.find()) {
            kv.put(m.group(1).trim(), m.group(2).trim());
        }
        return kv;
    }

    private static @Nullable String detectApplePlatform(String text, Map<String, String> xmlKv) {
        String dt = xmlKv.get("DTPlatformName");
        if (dt != null && !dt.isBlank()) {
            return dt.trim().toLowerCase(Locale.ROOT);
        }
        String lower = text.toLowerCase(Locale.ROOT);
        int sim = lower.indexOf("iphonesimulator");
        int dev = lower.indexOf("iphoneos");
        if (sim >= 0 && (dev < 0 || sim <= dev)) {
            return "iphonesimulator";
        }
        if (dev >= 0) {
            return "iphoneos";
        }
        return null;
    }
}
