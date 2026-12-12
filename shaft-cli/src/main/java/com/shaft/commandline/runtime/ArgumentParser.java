package com.shaft.commandline.runtime;

import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.util.Json;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import org.jspecify.annotations.Nullable;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Builds a tool-arguments JSON object from either a {@code --args '{...}'} JSON string or repeated
 * {@code key=value} pairs. When both are supplied, {@code --args} provides the base and key=value
 * pairs override individual keys.
 */
public final class ArgumentParser {

    private static final Pattern STRICT_JSON_NUM = Pattern.compile("^-?(?:0|[1-9]\\d*)(?:\\.\\d+)?(?:[eE][+-]?\\d+)?$");
    private static final Pattern STRICT_JSON_INT = Pattern.compile("^-?(?:0|[1-9]\\d*)$");

    private ArgumentParser() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * @param argsJson  the {@code --args} JSON object string, or {@code null}
     * @param keyValues repeated {@code key=value} tokens, or {@code null}
     * @return the assembled arguments object (never {@code null})
     */
    public static ObjectNode parse(@Nullable String argsJson, @Nullable List<String> keyValues) {
        return parse(argsJson, keyValues, Set.of());
    }

    /**
     * Parses {@code --args} JSON and {@code key=value} pairs while keeping schema {@code "string"} parameters textual.
     *
     * @param argsJson     optional JSON object string
     * @param keyValues    optional key=value tokens
     * @param stringParams parameter names declared as string
     * @return assembled ObjectNode
     */
    public static ObjectNode parse(@Nullable String argsJson, @Nullable List<String> keyValues, @Nullable Set<String> stringParams) {
        ObjectNode node = Json.newObject();
        if (argsJson != null && !argsJson.isBlank()) {
            JsonNode parsed;
            try {
                parsed = Json.MAPPER.readTree(argsJson);
            } catch (RuntimeException exception) {
                throw new McpException("--args is not valid JSON: " + exception.getMessage(), exception);
            }
            if (!(parsed instanceof ObjectNode object)) {
                throw new McpException("--args must be a JSON object, e.g. --args '{\"key\":\"value\"}'");
            }
            node = object;
        }
        if (keyValues != null) {
            for (String pair : keyValues) {
                int equals = pair.indexOf('=');
                if (equals < 0) {
                    throw new McpException("Expected key=value but got: " + pair);
                }
                String key = pair.substring(0, equals);
                String value = pair.substring(equals + 1);
                boolean forceText = stringParams != null && stringParams.contains(key);
                node.set(key, forceText ? Json.MAPPER.getNodeFactory().textNode(value) : coerce(value));
            }
        }
        return node;
    }

    private static JsonNode coerce(String value) {
        if ("true".equals(value) || "false".equals(value)) {
            return Json.MAPPER.getNodeFactory().booleanNode(Boolean.parseBoolean(value));
        }
        if (STRICT_JSON_NUM.matcher(value).matches()) {
            try {
                if (STRICT_JSON_INT.matcher(value).matches()) {
                    return Json.MAPPER.getNodeFactory().numberNode(Long.parseLong(value));
                }
                double d = Double.parseDouble(value);
                if (Double.isFinite(d)) {
                    return Json.MAPPER.getNodeFactory().numberNode(d);
                }
            } catch (NumberFormatException ignored) {
                // Overflows numeric type; keep as plain string.
            }
        }
        String trimmed = value.stripLeading();
        if (trimmed.startsWith("{") || trimmed.startsWith("[")) {
            try {
                return Json.MAPPER.readTree(value);
            } catch (RuntimeException ignored) {
                // Fall through to a plain string.
            }
        }
        return Json.MAPPER.getNodeFactory().textNode(value);
    }

}
