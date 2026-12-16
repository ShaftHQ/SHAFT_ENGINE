package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Resolves Android AVDs compatible with Appium UiAutomator2 ({@code API <= 36}), prefers
 * standard 4 KB {@code google_apis} images over {@code google_apis_ps16k}, skips corrupt/preview
 * AVDs, and self-heals {@code target=android-0} metadata in {@code <AVD>.ini}.
 */
public final class AndroidAvdResolver {

    /** Maximum Appium-verified Android API level. */
    public static final int MAX_COMPATIBLE_API = 36;

    private static final Pattern SYSDIR_API = Pattern.compile("android-(\\d+(?:\\.\\d+)?)");

    /** Discovered AVD candidate with parsed API level and 4 KB image preference. */
    public record AvdCandidate(
            String name,
            double apiLevel,
            boolean fourKbImage,
            boolean healedTarget,
            Path iniFile,
            Path configIni) {}

    private AndroidAvdResolver() {
        throw new IllegalStateException("Utility class");
    }

    /** Resolves {@code ANDROID_AVD_HOME} or {@code ~/.android/avd}. */
    public static Path resolveAvdHome(Map<String, String> env, String userHome) {
        String custom = env.get("ANDROID_AVD_HOME");
        if (custom != null && !custom.isBlank()) {
            return Paths.get(custom.trim());
        }
        return Paths.get(userHome, ".android", "avd");
    }

    /**
     * Scans {@code avdHome}, heals {@code target=android-0} when {@code image.sysdir.1} declares
     * a valid API version, filters out corrupt or {@code API > 36} AVDs, and returns the best
     * candidate (highest {@code API <= 36}, preferring 4 KB {@code google_apis}).
     */
    public static @Nullable AvdCandidate selectBestCompatibleAvd(
            Path avdHome, @Nullable String preferredName) {
        List<AvdCandidate> candidates = listCompatibleAvds(avdHome);
        if (preferredName != null && !preferredName.isBlank()) {
            for (AvdCandidate c : candidates) {
                if (preferredName.equals(c.name())) {
                    return c;
                }
            }
            return null;
        }
        return candidates.isEmpty() ? null : candidates.get(0);
    }

    /** Lists compatible {@code API <= 36} AVDs sorted by preference descending. */
    public static List<AvdCandidate> listCompatibleAvds(Path avdHome) {
        if (!Files.isDirectory(avdHome)) {
            return List.of();
        }
        List<AvdCandidate> valid = new ArrayList<>();
        try (Stream<Path> s = Files.list(avdHome)) {
            List<Path> iniFiles = s.filter(p -> !Files.isSymbolicLink(p)
                            && Files.isRegularFile(p)
                            && DashboardJson.fileNameOf(p).endsWith(".ini"))
                    .sorted()
                    .toList();
            for (Path ini : iniFiles) {
                AvdCandidate candidate = inspectAndHealAvd(avdHome, ini);
                if (candidate != null && candidate.apiLevel() > 0 && candidate.apiLevel() <= MAX_COMPATIBLE_API) {
                    valid.add(candidate);
                }
            }
        } catch (IOException ignored) {
            return List.of();
        }
        valid.sort(Comparator.comparingInt((AvdCandidate c) -> (int) Math.floor(c.apiLevel())).reversed()
                .thenComparing(AvdCandidate::fourKbImage, Comparator.reverseOrder())
                .thenComparing(Comparator.comparingDouble(AvdCandidate::apiLevel).reversed())
                .thenComparing(AvdCandidate::name));
        return valid;
    }

    private static @Nullable AvdCandidate inspectAndHealAvd(Path avdHome, Path iniFile) {
        String fileName = DashboardJson.fileNameOf(iniFile);
        String avdName = fileName.substring(0, fileName.length() - 4);
        Path avdDir = avdHome.resolve(avdName + ".avd");
        Path configIni = avdDir.resolve("config.ini");
        if (!Files.isDirectory(avdDir) || !Files.isRegularFile(configIni)) {
            return null;
        }
        try {
            String iniText = Files.readString(iniFile, StandardCharsets.UTF_8);
            String cfgText = Files.readString(configIni, StandardCharsets.UTF_8);
            String sysDir = extractIniProperty(cfgText, "image.sysdir.1");
            if (sysDir == null || sysDir.isBlank()) {
                return null;
            }
            String apiToken = extractApiToken(sysDir);
            if (apiToken == null) {
                return null;
            }
            double apiLevel = Double.parseDouble(apiToken);
            boolean fourKb = !sysDir.toLowerCase(Locale.ROOT).contains("ps16k");
            boolean healed = false;
            String currentTarget = extractIniProperty(iniText, "target");
            if ("android-0".equalsIgnoreCase(currentTarget)) {
                healed = rewriteTargetAtomically(iniFile, iniText, "android-" + apiToken);
            }
            return new AvdCandidate(avdName, apiLevel, fourKb, healed, iniFile, configIni);
        } catch (IOException | NumberFormatException e) {
            return null;
        }
    }

    static boolean rewriteTargetAtomically(Path iniFile, String iniText, String newTarget) {
        String updated = iniText.replaceAll("(?m)^target=android-0\\s*$", "target=" + newTarget);
        if (updated.equals(iniText)) {
            return false;
        }
        Path parent = iniFile.getParent();
        if (parent == null) {
            return false;
        }
        try {
            Path tmp = Files.createTempFile(parent, "avd-ini-", ".tmp");
            try {
                Files.writeString(tmp, updated, StandardCharsets.UTF_8);
                try {
                    Files.move(tmp, iniFile, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
                } catch (AtomicMoveNotSupportedException ignored) {
                    Files.move(tmp, iniFile, StandardCopyOption.REPLACE_EXISTING);
                }
                return true;
            } finally {
                Files.deleteIfExists(tmp);
            }
        } catch (IOException e) {
            return false;
        }
    }

    private static @Nullable String extractApiToken(String sysDir) {
        Matcher m = SYSDIR_API.matcher(sysDir);
        return m.find() ? m.group(1) : null;
    }

    private static @Nullable String extractIniProperty(String content, String key) {
        String prefix = key + "=";
        for (String line : content.split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.startsWith(prefix)) {
                return trimmed.substring(prefix.length()).trim();
            }
        }
        return null;
    }
}
