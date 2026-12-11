package com.shaft.capture.generate;

import javax.annotation.Nullable;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Generates deterministic copy-paste fluent {@code SHAFT.API} Java snippets from executed or planned
 * REST calls, shared by {@code ApiMcpService} and {@code InProcessStatelessEngine} (#8338).
 */
public final class ApiCodeGenerator {

    private ApiCodeGenerator() {
        throw new IllegalStateException("Utility class");
    }

    /** Renders fluent {@code SHAFT.API} Java code including optional headers, body, status, and JSONPath checks. */
    public static String generateSnippet(
            @Nullable String baseUrl,
            @Nullable String endpoint,
            @Nullable String method,
            @Nullable Map<String, String> headers,
            @Nullable String body,
            @Nullable String contentType,
            @Nullable Integer targetStatusCode,
            @Nullable List<JsonAssertion> assertions) {
        String safeBase = baseUrl == null || baseUrl.isBlank() ? "https://api.example.com" : baseUrl.trim();
        String safeEndpoint = endpoint == null ? "" : endpoint.trim();
        String verb = resolveVerb(method);

        StringBuilder sb = new StringBuilder();
        sb.append("SHAFT.API api = new SHAFT.API(\"").append(escape(safeBase)).append("\");\n");
        sb.append("api.").append(verb).append("(\"").append(escape(safeEndpoint)).append("\")");
        appendHeaders(sb, headers);
        appendBodyAndTarget(sb, contentType, body, targetStatusCode);
        sb.append("\n        .performRequest();\n");
        appendStatusAndJsonAssertions(sb, targetStatusCode, assertions);
        return sb.toString().trim();
    }

    private static void appendHeaders(StringBuilder sb, @Nullable Map<String, String> headers) {
        if (headers == null || headers.isEmpty()) {
            return;
        }
        for (Map.Entry<String, String> header : headers.entrySet()) {
            String k = header.getKey();
            if (k != null && !k.isBlank()) {
                String v = isSensitiveHeader(k)
                        ? "<" + k.trim().toUpperCase(Locale.ROOT) + ">"
                        : String.valueOf(header.getValue());
                sb.append("\n        .addHeader(\"").append(escape(k.trim())).append("\", \"")
                        .append(escape(v)).append("\")");
            }
        }
    }

    private static void appendBodyAndTarget(
            StringBuilder sb, @Nullable String contentType, @Nullable String body, @Nullable Integer targetStatusCode) {
        if (contentType != null && !contentType.isBlank()) {
            sb.append("\n        .setContentType(\"").append(escape(contentType.trim())).append("\")");
        }
        if (body != null && !body.isBlank()) {
            sb.append("\n        .setRequestBody(\"").append(escape(body)).append("\")");
        }
        if (targetStatusCode != null && targetStatusCode > 0) {
            sb.append("\n        .setTargetStatusCode(").append(targetStatusCode).append(')');
        }
    }

    private static void appendStatusAndJsonAssertions(
            StringBuilder sb, @Nullable Integer targetStatusCode, @Nullable List<JsonAssertion> assertions) {
        if (targetStatusCode != null && targetStatusCode > 0) {
            sb.append("api.assertThatResponse().statusCode().isEqualTo(").append(targetStatusCode).append(").perform();\n");
        }
        if (assertions == null) {
            return;
        }
        for (JsonAssertion assertion : assertions) {
            if (assertion.jsonPath() != null && !assertion.jsonPath().isBlank()) {
                String expected = assertion.expectedValue() == null ? "" : assertion.expectedValue();
                sb.append("api.assertThatResponse().extractedJsonValue(\"")
                        .append(escape(assertion.jsonPath().trim()))
                        .append("\").isEqualTo(\"")
                        .append(escape(expected))
                        .append("\").perform();\n");
            }
        }
    }

    /** Parses a single {@code jsonPath=expected} or semicolon-delimited expression list. */
    public static List<JsonAssertion> parseAssertions(@Nullable String expression) {
        if (expression == null || expression.isBlank()) {
            return List.of();
        }
        java.util.ArrayList<JsonAssertion> list = new java.util.ArrayList<>();
        for (String entry : expression.split(";", -1)) {
            String trimmed = entry.trim();
            if (trimmed.isEmpty()) {
                continue;
            }
            int eq = trimmed.indexOf('=');
            if (eq > 0) {
                list.add(new JsonAssertion(trimmed.substring(0, eq).trim(), trimmed.substring(eq + 1).trim()));
            }
        }
        return List.copyOf(list);
    }

    /** Key-value assertion target emitted onto {@code api.assertThatResponse()}. */
    public record JsonAssertion(String jsonPath, String expectedValue) {
    }

    private static String resolveVerb(@Nullable String method) {
        if (method == null || method.isBlank()) {
            return "get";
        }
        return switch (method.trim().toUpperCase(Locale.ROOT)) {
            case "POST" -> "post";
            case "PUT" -> "put";
            case "PATCH" -> "patch";
            case "DELETE" -> "delete";
            default -> "get";
        };
    }

    private static boolean isSensitiveHeader(String name) {
        String lower = name.toLowerCase(Locale.ROOT);
        return lower.contains("authorization") || lower.contains("cookie")
                || lower.contains("token") || lower.contains("secret") || lower.contains("api-key");
    }

    private static String escape(String value) {
        return value.replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replace("\n", "\\n")
                .replace("\r", "\\r");
    }
}
