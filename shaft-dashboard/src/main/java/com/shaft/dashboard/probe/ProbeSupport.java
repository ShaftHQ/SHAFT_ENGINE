package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Shared probe formatting, Playwright cache, host memory, and iOS Simulator parsing helpers.
 */
final class ProbeSupport {

    private static final Pattern PAGE_SIZE_PAT = Pattern.compile("page size of (\\d+) bytes");

    private ProbeSupport() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> checkItem(
            String id, String label, boolean applicable, String status, String detail, String hint) {
        return checkItem(id, label, applicable, status, detail, hint, null, null, null);
    }

    static Map<String, Object> checkItem(
            String id,
            String label,
            boolean applicable,
            String status,
            String detail,
            String hint,
            @Nullable String fixAction,
            @Nullable String fixLabel,
            @Nullable String fixCommand) {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("id", id);
        m.put("label", label);
        m.put("applicable", applicable);
        m.put("status", status);
        m.put("detail", detail);
        m.put("hint", hint);
        if (fixAction != null && !fixAction.isBlank()) {
            m.put("fixAction", fixAction);
        }
        if (fixLabel != null && !fixLabel.isBlank()) {
            m.put("fixLabel", fixLabel);
        }
        if (fixCommand != null && !fixCommand.isBlank()) {
            m.put("fixCommand", fixCommand);
        }
        return m;
    }

    static String firstNonEmptyLine(@Nullable String text) {
        if (text == null || text.isBlank()) {
            return "";
        }
        for (String line : text.split("\\R", -1)) {
            if (!line.isBlank()) {
                return line.trim();
            }
        }
        return "";
    }

    static @Nullable Path resolvePlaywrightCache(String osFamily) {
        String override = System.getenv("PLAYWRIGHT_BROWSERS_PATH");
        if (override != null && !override.isBlank()) {
            return Paths.get(override);
        }
        String home = System.getProperty("user.home", "");
        if (home.isBlank()) {
            return null;
        }
        return switch (osFamily) {
            case "macos" -> Paths.get(home, "Library", "Caches", "ms-playwright");
            case "windows" -> Paths.get(home, "AppData", "Local", "ms-playwright");
            default -> Paths.get(home, ".cache", "ms-playwright");
        };
    }

    static List<String> listPlaywrightBrowsers(@Nullable Path cacheDir) {
        if (cacheDir == null || !Files.isDirectory(cacheDir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(cacheDir)) {
            return s.filter(Files::isDirectory)
                    .map(DashboardJson::fileNameOf)
                    .filter(n -> n.startsWith("chromium") || n.startsWith("firefox") || n.startsWith("webkit"))
                    .sorted()
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    static void collectSimulators(String runtimeKey, Object rawList, List<Map<String, Object>> out) {
        if (!(rawList instanceof List<?> list)) {
            return;
        }
        String osVersion = parseRuntimeVersion(runtimeKey);
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> dev = DashboardJson.asObjectMap(m);
            if (!DashboardJson.bool(dev, "isAvailable", true)) {
                continue;
            }
            String name = DashboardJson.str(dev, "name", "");
            if (!name.toLowerCase(Locale.ROOT).contains("iphone")) {
                continue;
            }
            String state = DashboardJson.str(dev, "state", "");
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", name);
            row.put("udid", DashboardJson.str(dev, "udid", ""));
            row.put("state", state);
            row.put("booted", "Booted".equalsIgnoreCase(state));
            row.put("osVersion", osVersion);
            row.put("runtime", runtimeKey);
            out.add(row);
        }
    }

    static void sortSimulators(List<Map<String, Object>> sims) {
        sims.sort(Comparator
                .comparing((Map<String, Object> s) -> Boolean.TRUE.equals(s.get("booted"))).reversed()
                .thenComparing((a, b) -> HostEnvSupport.compareSemverDesc(
                        String.valueOf(a.getOrDefault("osVersion", "")),
                        String.valueOf(b.getOrDefault("osVersion", ""))))
                .thenComparing(s -> String.valueOf(s.getOrDefault("name", ""))));
    }

    private static String parseRuntimeVersion(String runtimeKey) {
        String prefix = "iOS-";
        int idx = runtimeKey.indexOf(prefix);
        if (idx >= 0) {
            return runtimeKey.substring(idx + prefix.length()).replace('-', '.');
        }
        return runtimeKey;
    }

    static long detectFreeRamMb(Path repoRoot, String osFamily) {
        if ("linux".equals(osFamily)) {
            DashboardProcessStreamer.CommandResult r =
                    DashboardProcessStreamer.execCapture(repoRoot, List.of("free", "-m"), 3);
            for (String line : r.output().split("\\R", -1)) {
                if (line.startsWith("Mem:")) {
                    String[] cols = line.trim().split("\\s+", -1);
                    if (cols.length >= 7) {
                        return parseLongSafe(cols[6], 0L);
                    }
                }
            }
        } else if ("macos".equals(osFamily)) {
            DashboardProcessStreamer.CommandResult r =
                    DashboardProcessStreamer.execCapture(repoRoot, List.of("vm_stat"), 3);
            return parseMacVmStatAvailableMb(r.output());
        }
        return 0L;
    }

    static long parseMacVmStatAvailableMb(String output) {
        if (output.isBlank()) {
            return 0L;
        }
        long pageSize = 4096L;
        Matcher pm = PAGE_SIZE_PAT.matcher(output);
        if (pm.find()) {
            pageSize = parseLongSafe(pm.group(1), 4096L);
        }
        long freePages = 0L;
        long inactivePages = 0L;
        long speculativePages = 0L;
        for (String line : output.split("\\R", -1)) {
            String lower = line.toLowerCase(Locale.ROOT);
            if (lower.startsWith("pages free:")) {
                freePages = extractTrailingNumber(line);
            } else if (lower.startsWith("pages inactive:")) {
                inactivePages = extractTrailingNumber(line);
            } else if (lower.startsWith("pages speculative:")) {
                speculativePages = extractTrailingNumber(line);
            }
        }
        return ((freePages + inactivePages + speculativePages) * pageSize) / (1024L * 1024L);
    }

    static long probeQemuRssMb(Path repoRoot, String osFamily) {
        if ("windows".equals(osFamily)) {
            return 0L;
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of("ps", "-axo", "rss=,comm="), 3);
        if (r.exitCode() != 0) {
            return 0L;
        }
        long totalKb = 0L;
        for (String line : r.output().split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.toLowerCase(Locale.ROOT).contains("qemu-system")) {
                String[] parts = trimmed.split("\\s+", 2);
                totalKb += parseLongSafe(parts[0], 0L);
            }
        }
        return totalKb / 1024L;
    }

    private static long extractTrailingNumber(String line) {
        String digits = line.replaceAll("[^0-9]", "");
        return parseLongSafe(digits, 0L);
    }

    private static long parseLongSafe(String raw, long fallback) {
        try {
            return Long.parseLong(raw.trim());
        } catch (NumberFormatException e) {
            return fallback;
        }
    }
}
