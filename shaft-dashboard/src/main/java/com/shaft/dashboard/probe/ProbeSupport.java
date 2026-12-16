package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * Shared probe formatting, Playwright cache, and iOS Simulator parsing helpers.
 */
final class ProbeSupport {

    private ProbeSupport() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> checkItem(
            String id, String label, boolean applicable, String status, String detail, String hint) {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("id", id);
        m.put("label", label);
        m.put("applicable", applicable);
        m.put("status", status);
        m.put("detail", detail);
        m.put("hint", hint);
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
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> dev = DashboardJson.asObjectMap(m);
            if (!DashboardJson.bool(dev, "isAvailable", true)) {
                continue;
            }
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", DashboardJson.str(dev, "name", ""));
            row.put("udid", DashboardJson.str(dev, "udid", ""));
            row.put("state", DashboardJson.str(dev, "state", ""));
            row.put("runtime", runtimeKey);
            out.add(row);
        }
    }
}
