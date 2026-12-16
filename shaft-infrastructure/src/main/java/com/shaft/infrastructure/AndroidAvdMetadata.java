package com.shaft.infrastructure;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Shared Android AVD metadata helpers: self-heals dotted minor-API {@code target=android-0}
 * pointers (#8396) and tunes {@code config.ini} storage/RAM/keyboard defaults (#8397).
 */
public final class AndroidAvdMetadata {
    public static final int MIN_DATA_PARTITION_MB = 6144;
    private static final Pattern SAFE_AVD_NAME = Pattern.compile("^[a-zA-Z0-9][a-zA-Z0-9_.-]{0,127}$");
    private static final Pattern TARGET_ZERO_LINE = Pattern.compile("^\\s*target\\s*=\\s*android-0\\s*$");
    private static final Pattern SYSDIR_LINE = Pattern.compile("^\\s*image\\.sysdir\\.1\\s*=\\s*(.+)$");
    private static final Pattern SYSDIR_API_VERSION = Pattern.compile("android-(\\d+(?:\\.\\d+)?)");
    private static final Pattern KEY_VALUE_LINE = Pattern.compile("^\\s*([^#=\\s][^=]*)\\s*=\\s*(.*)$");
    private static final Pattern SIZE_VALUE = Pattern.compile("^(\\d+)\\s*([kKmMgG]?)[bB]?$");

    private AndroidAvdMetadata() {
    }

    /** Result of attempting to heal {@code target=android-0} in an AVD {@code .ini} file. */
    public record AvdTargetHealResult(boolean healed, String resolvedTarget, String warning) {
        static AvdTargetHealResult noOp() {
            return new AvdTargetHealResult(false, "", "");
        }
    }

    /**
     * Repairs {@code target=android-0} in {@code <avdHome>/<avdName>.ini} by parsing
     * {@code android-<major>[.<minor>]} from {@code <avdHome>/<avdName>.avd/config.ini}'s
     * {@code image.sysdir.1=} entry and rewriting the {@code .ini} atomically.
     */
    public static AvdTargetHealResult healTargetZero(Path avdHome, String avdName) throws IOException {
        if (!isSafeAvdName(avdName) || avdHome == null) {
            return AvdTargetHealResult.noOp();
        }
        Path avdIni = avdHome.resolve(avdName + ".ini");
        Path configIni = avdHome.resolve(avdName + ".avd").resolve("config.ini");
        VerifiedArtifactStore.requireUnlinkedAncestors(avdIni);
        VerifiedArtifactStore.requireUnlinkedAncestors(configIni);
        if (!Files.isRegularFile(avdIni, LinkOption.NOFOLLOW_LINKS)) {
            return AvdTargetHealResult.noOp();
        }
        String rawIni = Files.readString(avdIni, StandardCharsets.UTF_8);
        List<String> lines = rawIni.lines().toList();
        if (lines.stream().noneMatch(line -> TARGET_ZERO_LINE.matcher(line).matches())) {
            return AvdTargetHealResult.noOp();
        }
        return rewriteTargetZeroIni(avdIni, configIni, avdName, rawIni, lines);
    }

    private static AvdTargetHealResult rewriteTargetZeroIni(
            Path avdIni, Path configIni, String avdName, String rawIni, List<String> lines) throws IOException {
        if (!Files.isRegularFile(configIni, LinkOption.NOFOLLOW_LINKS)) {
            return new AvdTargetHealResult(false, "",
                    "AVD '" + avdName + "' has target=android-0 in " + avdIni
                            + ", but config.ini is missing; leaving .ini unmodified.");
        }
        String version = extractApiVersion(configIni);
        if (version.isEmpty()) {
            return new AvdTargetHealResult(false, "",
                    "AVD '" + avdName + "' has target=android-0 in " + avdIni
                            + ", but image.sysdir.1 in config.ini could not be parsed; leaving .ini unmodified.");
        }
        String replacementTarget = "android-" + version;
        List<String> updated = new ArrayList<>(lines.size());
        for (String line : lines) {
            updated.add(TARGET_ZERO_LINE.matcher(line).matches() ? "target=" + replacementTarget : line);
        }
        String lineSep = detectLineSeparator(rawIni);
        String suffix = hasTrailingNewline(rawIni) ? lineSep : "";
        writeAtomically(avdIni, String.join(lineSep, updated) + suffix, avdName, ".ini.tmp");
        return new AvdTargetHealResult(true, replacementTarget, "");
    }

    /**
     * Ensures {@code hw.keyboard=yes}, {@code hw.ramSize >= minRamMb}, and
     * {@code disk.dataPartition.size >= minDataPartitionMb} in {@code config.ini} without
     * shrinking larger existing values.
     */
    public static void tuneAvdConfig(Path configIni, int minRamMb, int minDataPartitionMb) throws IOException {
        if (configIni == null) {
            return;
        }
        VerifiedArtifactStore.requireUnlinkedAncestors(configIni);
        if (!Files.isRegularFile(configIni, LinkOption.NOFOLLOW_LINKS)) {
            return;
        }
        String raw = Files.readString(configIni, StandardCharsets.UTF_8);
        String newContent = buildTunedAvdConfig(raw, minRamMb, Math.max(MIN_DATA_PARTITION_MB, minDataPartitionMb));
        if (!newContent.equals(raw)) {
            writeAtomically(configIni, newContent, "config", ".ini.tmp");
        }
    }

    private static String buildTunedAvdConfig(String raw, int minRamMb, int effectiveMinDataMb) {
        List<String> lines = raw.lines().toList();
        List<String> out = new ArrayList<>(lines.size() + 3);
        boolean seenKeyboard = false;
        boolean seenRam = false;
        boolean seenDataPartition = false;
        for (String line : lines) {
            Matcher kv = KEY_VALUE_LINE.matcher(line);
            if (!kv.matches()) {
                out.add(line);
                continue;
            }
            String key = kv.group(1).trim();
            String value = kv.group(2).trim();
            if ("hw.keyboard".equals(key)) {
                seenKeyboard = true;
                out.add("hw.keyboard=yes");
            } else if ("hw.ramSize".equals(key)) {
                seenRam = true;
                out.add(tuneRamLine(line, value, minRamMb));
            } else if ("disk.dataPartition.size".equals(key)) {
                seenDataPartition = true;
                out.add(tuneDataPartitionLine(line, value, effectiveMinDataMb));
            } else {
                out.add(line);
            }
        }
        appendMissingAvdDefaults(out, seenKeyboard, seenRam, seenDataPartition, minRamMb, effectiveMinDataMb);
        String lineSep = detectLineSeparator(raw);
        String suffix = (raw.isEmpty() || hasTrailingNewline(raw)) ? lineSep : "";
        return String.join(lineSep, out) + suffix;
    }

    private static String tuneRamLine(String line, String value, int minRamMb) {
        if (minRamMb > 0 && parseSizeMb(value, 1L) < minRamMb) {
            return "hw.ramSize=" + minRamMb;
        }
        return line;
    }

    private static String tuneDataPartitionLine(String line, String value, int effectiveMinDataMb) {
        if (parseSizeMb(value, 1L / 1024L) < effectiveMinDataMb) {
            return "disk.dataPartition.size=" + effectiveMinDataMb + "M";
        }
        return line;
    }

    private static void appendMissingAvdDefaults(
            List<String> out,
            boolean seenKeyboard,
            boolean seenRam,
            boolean seenDataPartition,
            int minRamMb,
            int effectiveMinDataMb) {
        if (!seenKeyboard) {
            out.add("hw.keyboard=yes");
        }
        if (!seenRam && minRamMb > 0) {
            out.add("hw.ramSize=" + minRamMb);
        }
        if (!seenDataPartition) {
            out.add("disk.dataPartition.size=" + effectiveMinDataMb + "M");
        }
    }

    private static String detectLineSeparator(String raw) {
        return raw.contains("\r\n") ? "\r\n" : "\n";
    }

    private static boolean hasTrailingNewline(String raw) {
        return raw.endsWith("\n") || raw.endsWith("\r");
    }

    /**
     * Returns {@code true} when guest RAM is {@code >= 3072 MB} or {@code config.ini} describes a
     * high-DPI display ({@code > 1080px} wide or {@code >= 480 dpi}).
     */
    public static boolean isHighDpiOrLargeRamAvd(Path avdHome, String avdName, int requestedRamMb) {
        if (requestedRamMb >= 3072) {
            return true;
        }
        if (!isSafeAvdName(avdName) || avdHome == null) {
            return false;
        }
        Path configIni = avdHome.resolve(avdName + ".avd").resolve("config.ini");
        try {
            VerifiedArtifactStore.requireUnlinkedAncestors(configIni);
            if (!Files.isRegularFile(configIni, LinkOption.NOFOLLOW_LINKS)) {
                return false;
            }
            return Files.readAllLines(configIni, StandardCharsets.UTF_8).stream()
                    .anyMatch(AndroidAvdMetadata::isHighDpiOrLargeRamLine);
        } catch (IOException ignored) {
            return false;
        }
    }

    private static boolean isHighDpiOrLargeRamLine(String line) {
        Matcher kv = KEY_VALUE_LINE.matcher(line);
        if (!kv.matches()) {
            return false;
        }
        String key = kv.group(1).trim();
        String value = kv.group(2).trim();
        return switch (key) {
            case "hw.ramSize" -> parseSizeMb(value, 1L) >= 3072L;
            case "hw.lcd.width" -> parsePositiveInt(value) > 1080;
            case "hw.lcd.height" -> parsePositiveInt(value) > 2400;
            case "hw.lcd.density" -> parsePositiveInt(value) >= 480;
            default -> false;
        };
    }

    static boolean isSafeAvdName(String avdName) {
        if (avdName == null || avdName.isBlank()) {
            return false;
        }
        String trimmed = avdName.trim();
        return !trimmed.startsWith("emulator-") && SAFE_AVD_NAME.matcher(trimmed).matches();
    }

    private static String extractApiVersion(Path configIni) throws IOException {
        for (String line : Files.readAllLines(configIni, StandardCharsets.UTF_8)) {
            Matcher sysdir = SYSDIR_LINE.matcher(line);
            if (sysdir.matches()) {
                String value = sysdir.group(1).trim().replace('\\', '/');
                Matcher api = SYSDIR_API_VERSION.matcher(value);
                if (api.find()) {
                    return api.group(1);
                }
            }
        }
        return "";
    }

    private static long parseSizeMb(String raw, long bareUnitMultiplierMb) {
        if (raw == null || raw.isBlank()) {
            return -1L;
        }
        Matcher matcher = SIZE_VALUE.matcher(raw.trim());
        if (!matcher.matches()) {
            return -1L;
        }
        try {
            long number = Long.parseLong(matcher.group(1));
            String unit = matcher.group(2).toLowerCase(Locale.ROOT);
            return switch (unit) {
                case "g" -> number * 1024L;
                case "m" -> number;
                case "k" -> number / 1024L;
                default -> bareUnitMultiplierMb == 0L
                        ? (number >= 1_048_576L ? number / (1024L * 1024L) : number)
                        : number * bareUnitMultiplierMb;
            };
        } catch (NumberFormatException ignored) {
            return -1L;
        }
    }

    private static int parsePositiveInt(String raw) {
        try {
            return Integer.parseInt(raw.trim());
        } catch (NumberFormatException ignored) {
            return -1;
        }
    }

    private static void writeAtomically(Path target, String content, String prefix, String suffix)
            throws IOException {
        Path parent = target.getParent();
        if (parent == null) {
            throw new IOException("Target path has no parent directory: " + target);
        }
        Path tmp = Files.createTempFile(parent, prefix, suffix);
        try {
            Files.writeString(tmp, content, StandardCharsets.UTF_8);
            VerifiedArtifactStore.move(tmp, target);
        } finally {
            Files.deleteIfExists(tmp);
        }
    }
}
