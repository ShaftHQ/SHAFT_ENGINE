package com.shaft.commandline.dashboard;

import com.shaft.commandline.util.Json;
import org.jspecify.annotations.Nullable;
import tools.jackson.core.type.TypeReference;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Shared JSON parsing, serialization, and defensive map-extraction helpers backed by
 * {@link Json#MAPPER}.
 */
final class DashboardJson {

    private static final TypeReference<LinkedHashMap<String, Object>> MAP_TYPE = new TypeReference<>() {};

    private DashboardJson() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> parseObject(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return new LinkedHashMap<>();
        }
        try {
            Map<String, Object> parsed = Json.MAPPER.readValue(raw, MAP_TYPE);
            return parsed != null ? parsed : new LinkedHashMap<>();
        } catch (RuntimeException e) {
            throw new IllegalArgumentException("Invalid JSON object: " + e.getMessage(), e);
        }
    }

    static String fileNameOf(Path path) {
        Path fn = path.getFileName();
        return fn != null ? fn.toString() : "";
    }

    static String stringify(@Nullable Object value) {
        return Json.MAPPER.writeValueAsString(value);
    }

    static String pretty(@Nullable Object value) {
        return Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(value);
    }

    static String str(@Nullable Map<String, Object> map, String key, String fallback) {
        if (map == null) {
            return fallback;
        }
        Object raw = map.get(key);
        return raw == null ? fallback : String.valueOf(raw);
    }

    static boolean bool(@Nullable Map<String, Object> map, String key, boolean fallback) {
        if (map == null) {
            return fallback;
        }
        Object raw = map.get(key);
        if (raw instanceof Boolean b) {
            return b;
        }
        if (raw instanceof String s) {
            if ("true".equalsIgnoreCase(s.trim())) {
                return true;
            }
            if ("false".equalsIgnoreCase(s.trim())) {
                return false;
            }
        }
        return fallback;
    }

    static int intVal(@Nullable Object raw, int fallback) {
        if (raw instanceof Number n) {
            return n.intValue();
        }
        if (raw instanceof String s) {
            try {
                return Integer.parseInt(s.trim());
            } catch (NumberFormatException ignored) {
                return fallback;
            }
        }
        return fallback;
    }

    static long longVal(@Nullable Object raw, long fallback) {
        if (raw instanceof Number n) {
            return n.longValue();
        }
        if (raw instanceof String s) {
            try {
                return Long.parseLong(s.trim());
            } catch (NumberFormatException ignored) {
                return fallback;
            }
        }
        return fallback;
    }

    static Map<String, Object> asObjectMap(@Nullable Object raw) {
        if (!(raw instanceof Map<?, ?> m)) {
            return new LinkedHashMap<>();
        }
        Map<String, Object> out = new LinkedHashMap<>();
        m.forEach((k, v) -> {
            if (k != null) {
                out.put(String.valueOf(k), v);
            }
        });
        return out;
    }

    static Map<String, String> asStringMap(@Nullable Object raw) {
        if (!(raw instanceof Map<?, ?> m)) {
            return Map.of();
        }
        Map<String, String> out = new LinkedHashMap<>();
        m.forEach((k, v) -> {
            if (k != null && v != null) {
                out.put(String.valueOf(k), String.valueOf(v));
            }
        });
        return out;
    }

    static List<String> asStringList(@Nullable Object raw) {
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        return list.stream()
                .filter(v -> v != null && !String.valueOf(v).isBlank())
                .map(v -> String.valueOf(v).trim())
                .toList();
    }
}
