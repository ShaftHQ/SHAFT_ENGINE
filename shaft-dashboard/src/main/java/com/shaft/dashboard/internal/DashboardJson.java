package com.shaft.dashboard.internal;

import org.jspecify.annotations.Nullable;
import tools.jackson.core.type.TypeReference;
import tools.jackson.databind.json.JsonMapper;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Shared Jackson 3 JSON mapper, parsing, serialization, and defensive map helpers.
 */
public final class DashboardJson {

    /** Shared Jackson 3 mapper instance. */
    public static final JsonMapper MAPPER = JsonMapper.builder().build();
    private static final TypeReference<LinkedHashMap<String, Object>> MAP_TYPE = new TypeReference<>() {};

    private DashboardJson() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Parses a JSON object string into a mutable {@link LinkedHashMap}.
     *
     * @param raw JSON string (nullable or blank returns an empty map)
     * @return parsed map
     */
    public static Map<String, Object> parseObject(@Nullable String raw) {
        if (raw == null) {
            return new LinkedHashMap<>();
        }
        String clean = raw.startsWith("\uFEFF") ? raw.substring(1) : raw;
        if (clean.isBlank()) {
            return new LinkedHashMap<>();
        }
        try {
            Map<String, Object> parsed = MAPPER.readValue(clean, MAP_TYPE);
            return parsed != null ? parsed : new LinkedHashMap<>();
        } catch (RuntimeException e) {
            throw new IllegalArgumentException("Invalid JSON object: " + e.getMessage(), e);
        }
    }

    /**
     * Safely extracts the leaf filename of a {@link Path}.
     *
     * @param path file path
     * @return leaf name or empty string
     */
    public static String fileNameOf(Path path) {
        Path fn = path.getFileName();
        return fn != null ? fn.toString() : "";
    }

    /**
     * Serializes a value to compact JSON.
     *
     * @param value arbitrary object
     * @return JSON string
     */
    public static String stringify(@Nullable Object value) {
        return MAPPER.writeValueAsString(value);
    }

    /**
     * Serializes a value to pretty-printed JSON.
     *
     * @param value arbitrary object
     * @return pretty JSON string
     */
    public static String pretty(@Nullable Object value) {
        return MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(value);
    }

    /**
     * Reads a string property from a map with fallback.
     *
     * @param map      source map
     * @param key      property key
     * @param fallback default value
     * @return string value or fallback
     */
    public static String str(@Nullable Map<String, Object> map, String key, String fallback) {
        if (map == null) {
            return fallback;
        }
        Object raw = map.get(key);
        return raw == null ? fallback : String.valueOf(raw);
    }

    /**
     * Reads a boolean property from a map with fallback.
     *
     * @param map      source map
     * @param key      property key
     * @param fallback default value
     * @return boolean value or fallback
     */
    public static boolean bool(@Nullable Map<String, Object> map, String key, boolean fallback) {
        if (map == null) {
            return fallback;
        }
        Object raw = map.get(key);
        if (raw instanceof Boolean b) {
            return b;
        }
        if (raw instanceof String s) {
            String trimmed = s.trim();
            if ("true".equalsIgnoreCase(trimmed)) {
                return true;
            }
            if ("false".equalsIgnoreCase(trimmed)) {
                return false;
            }
        }
        return fallback;
    }

    /**
     * Parses an integer from a number or string with fallback.
     *
     * @param raw      candidate value
     * @param fallback default value
     * @return parsed integer or fallback
     */
    public static int intVal(@Nullable Object raw, int fallback) {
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

    /**
     * Parses a long from a number or string with fallback.
     *
     * @param raw      candidate value
     * @param fallback default value
     * @return parsed long or fallback
     */
    public static long longVal(@Nullable Object raw, long fallback) {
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

    /**
     * Converts a raw map object into a typed {@code Map<String, Object>}.
     *
     * @param raw raw map
     * @return typed map (never null)
     */
    public static Map<String, Object> asObjectMap(@Nullable Object raw) {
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

    /**
     * Converts a raw map object into a typed {@code Map<String, String>}.
     *
     * @param raw raw map
     * @return typed string map (never null)
     */
    public static Map<String, String> asStringMap(@Nullable Object raw) {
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

    /**
     * Converts a raw list object into a trimmed non-blank list of strings.
     *
     * @param raw raw list
     * @return immutable string list
     */
    public static List<String> asStringList(@Nullable Object raw) {
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        return list.stream()
                .filter(v -> v != null && !String.valueOf(v).isBlank())
                .map(v -> String.valueOf(v).trim())
                .toList();
    }
}
