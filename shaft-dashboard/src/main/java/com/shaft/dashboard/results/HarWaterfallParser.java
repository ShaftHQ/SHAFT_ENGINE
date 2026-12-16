package com.shaft.dashboard.results;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;
import tools.jackson.databind.JsonNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Parses Allure {@code .har} and API request/response {@code .json} captures into structured
 * waterfall timelines, redacting sensitive headers, cookies, API keys, and bearer tokens before
 * returning JSON to the browser.
 */
public final class HarWaterfallParser {

    private static final Set<String> HAR_EXTENSIONS = Set.of(".har", ".json");
    private static final int MAX_ENTRIES = 500;
    private static final int MAX_BODY_PREVIEW_CHARS = 4096;
    private static final String REDACTED = "[REDACTED]";

    private static final Set<String> SENSITIVE_HEADER_NAMES = Set.of(
            "authorization",
            "proxy-authorization",
            "cookie",
            "set-cookie",
            "x-api-key",
            "x-auth-token",
            "x-access-token",
            "api-key",
            "apikey",
            "x-csrf-token",
            "x-xsrf-token");

    private static final Pattern BEARER_PATTERN = Pattern.compile(
            "(?i)\\b(Bearer|Basic)\\s+[A-Za-z0-9._~+/=-]{4,}");
    private static final Pattern QUERY_SECRET_PATTERN = Pattern.compile(
            "(?i)([?&](?:token|access_token|api_key|apikey|secret|password|auth|key)=)([^&#\\s]+)");
    private static final Pattern JSON_SECRET_PATTERN = Pattern.compile(
            "(?i)(\"(?:access_token|refresh_token|id_token|token|password|secret|apiKey|api_key|authorization)\"\\s*:\\s*\")([^\"]+)(\")");

    private final ResultInspector resultInspector;

    /** Creates a HAR waterfall parser rooted at {@code repoRoot}. */
    public HarWaterfallParser(Path repoRoot) {
        this.resultInspector = new ResultInspector(repoRoot);
    }

    /**
     * Resolves and parses a contained {@code .har} or {@code .json} attachment into a redacted waterfall timeline.
     */
    public Map<String, Object> parse(@Nullable String file, @Nullable String archiveFolder) throws IOException {
        Path resolved = resultInspector.resolveContainedResultsFile(file, archiveFolder, HAR_EXTENSIONS);
        String raw = Files.readString(resolved, StandardCharsets.UTF_8);
        return parseContent(DashboardJson.fileNameOf(resolved), raw);
    }

    /**
     * Parses raw HAR 1.2 or SHAFT API transaction JSON into a redacted waterfall map.
     */
    public Map<String, Object> parseContent(String fileName, String rawJson) {
        JsonNode root;
        try {
            root = DashboardJson.MAPPER.readTree(rawJson);
        } catch (RuntimeException e) {
            throw new IllegalArgumentException("Invalid HAR/API JSON in " + fileName + ": " + e.getMessage(), e);
        }
        List<JsonNode> rawEntries = extractEntries(root);
        List<Map<String, Object>> parsedEntries = new ArrayList<>();
        long firstStartMs = -1L;
        int totalRedactions = 0;

        for (int i = 0; i < rawEntries.size() && i < MAX_ENTRIES; i++) {
            ParsedEntry item = parseEntry(rawEntries.get(i), i);
            if (item.epochMs > 0L && (firstStartMs < 0L || item.epochMs < firstStartMs)) {
                firstStartMs = item.epochMs;
            }
            totalRedactions += item.redactions;
            parsedEntries.add(item.payload);
        }

        double maxEndMs = 0.0;
        for (Map<String, Object> entry : parsedEntries) {
            long epoch = DashboardJson.longVal(entry.remove("_epochMs"), 0L);
            double offset = (firstStartMs > 0L && epoch > 0L) ? Math.max(0.0, (double) (epoch - firstStartMs)) : 0.0;
            double dur = entry.get("durationMs") instanceof Number n ? n.doubleValue() : 0.0;
            entry.put("startOffsetMs", offset);
            maxEndMs = Math.max(maxEndMs, offset + dur);
        }

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("file", fileName);
        out.put("format", root.has("log") ? "har" : "api-json");
        out.put("entryCount", parsedEntries.size());
        out.put("totalDurationMs", maxEndMs);
        out.put("redactedCount", totalRedactions);
        out.put("entries", parsedEntries);
        return out;
    }

    private static List<JsonNode> extractEntries(JsonNode root) {
        if (root == null || root.isNull()) {
            return List.of();
        }
        JsonNode harEntries = root.path("log").path("entries");
        if (harEntries.isArray()) {
            return toList(harEntries);
        }
        for (String field : List.of("entries", "transactions", "requests")) {
            if (root.path(field).isArray()) {
                return toList(root.path(field));
            }
        }
        if (root.isArray()) {
            return toList(root);
        }
        if (root.isObject() && (root.has("request") || root.has("url") || root.has("method"))) {
            return List.of(root);
        }
        return List.of();
    }

    private static List<JsonNode> toList(JsonNode arrayNode) {
        List<JsonNode> list = new ArrayList<>(arrayNode.size());
        arrayNode.forEach(list::add);
        return list;
    }

    private static ParsedEntry parseEntry(JsonNode node, int index) {
        JsonNode req = node.has("request") ? node.path("request") : node;
        JsonNode res = node.has("response") ? node.path("response") : node;

        String method = req.path("method").asText("GET").toUpperCase(Locale.ROOT);
        RedactedText cleanUrl = redactText(req.path("url").asText(""));
        int status = res.path("status").asInt(res.path("statusCode").asInt(0));
        String statusText = res.path("statusText").asText("");
        String started = node.path("startedDateTime").asText("");
        long epochMs = parseEpochMillis(started, node.path("timestamp").asLong(0L));
        double durationMs = Math.max(0.0, node.path("time").asDouble(node.path("durationMs").asDouble(0.0)));

        RedactedHeaders reqHeaders = parseAndRedactHeaders(req.path("headers"));
        RedactedHeaders resHeaders = parseAndRedactHeaders(res.path("headers"));
        String reqRawBody = extractBodyText(req.path("postData"), req.path("body"));
        String resRawBody = extractBodyText(res.path("content"), res.path("body"));
        RedactedText reqBody = redactText(truncatePreview(reqRawBody));
        RedactedText resBody = redactText(truncatePreview(resRawBody));

        String mimeType = res.path("content").path("mimeType").asText(res.path("mimeType").asText(""));
        long bodySize = res.path("content").path("size").asLong(res.path("bodySize").asLong(resRawBody.length()));

        Map<String, Object> row = new LinkedHashMap<>();
        row.put("index", index);
        row.put("method", method);
        row.put("url", cleanUrl.text);
        row.put("status", status);
        row.put("statusText", statusText);
        row.put("startedDateTime", started);
        row.put("_epochMs", epochMs);
        row.put("durationMs", durationMs);
        row.put("timings", parseTimings(node.path("timings")));
        row.put("mimeType", mimeType);
        row.put("bodySize", Math.max(0L, bodySize));
        row.put("requestHeaders", reqHeaders.headers);
        row.put("responseHeaders", resHeaders.headers);
        row.put("requestBodyPreview", reqBody.text);
        row.put("responseBodyPreview", resBody.text);

        int redactions = cleanUrl.count + reqHeaders.count + resHeaders.count + reqBody.count + resBody.count;
        return new ParsedEntry(row, epochMs, redactions);
    }

    private static Map<String, Double> parseTimings(JsonNode timings) {
        Map<String, Double> map = new LinkedHashMap<>();
        for (String key : List.of("blocked", "dns", "connect", "ssl", "send", "wait", "receive")) {
            double val = timings.path(key).asDouble(-1.0);
            if (val >= 0.0) {
                map.put(key, val);
            }
        }
        return map;
    }

    private static RedactedHeaders parseAndRedactHeaders(JsonNode node) {
        List<Map<String, String>> out = new ArrayList<>();
        int redactions = 0;
        if (node.isArray()) {
            for (JsonNode h : node) {
                String name = h.path("name").asText("");
                String val = h.path("value").asText("");
                if (!name.isBlank()) {
                    RedactedHeaderEntry entry = redactHeaderEntry(name, val);
                    out.add(Map.of("name", name, "value", entry.value));
                    redactions += entry.redacted ? 1 : 0;
                }
            }
        } else if (node.isObject()) {
            for (Map.Entry<String, JsonNode> e : node.properties()) {
                String val = e.getValue().isArray() ? e.getValue().toString() : e.getValue().asText("");
                RedactedHeaderEntry entry = redactHeaderEntry(e.getKey(), val);
                out.add(Map.of("name", e.getKey(), "value", entry.value));
                redactions += entry.redacted ? 1 : 0;
            }
        }
        return new RedactedHeaders(out, redactions);
    }

    private static RedactedHeaderEntry redactHeaderEntry(String name, String value) {
        if (isSensitiveHeaderName(name)) {
            return new RedactedHeaderEntry(REDACTED, true);
        }
        RedactedText cleaned = redactText(value);
        return new RedactedHeaderEntry(cleaned.text, cleaned.count > 0);
    }

    static boolean isSensitiveHeaderName(String name) {
        String lower = name.trim().toLowerCase(Locale.ROOT);
        if (SENSITIVE_HEADER_NAMES.contains(lower)) {
            return true;
        }
        return lower.contains("secret")
                || lower.contains("token")
                || lower.contains("password")
                || lower.contains("credential")
                || lower.contains("api-key")
                || lower.contains("apikey");
    }

    static RedactedText redactText(@Nullable String raw) {
        if (raw == null || raw.isEmpty()) {
            return new RedactedText("", 0);
        }
        int count = 0;
        String out = raw;

        Matcher bearer = BEARER_PATTERN.matcher(out);
        StringBuilder bearerSb = new StringBuilder();
        while (bearer.find()) {
            count++;
            bearer.appendReplacement(bearerSb, Matcher.quoteReplacement(bearer.group(1) + " " + REDACTED));
        }
        bearer.appendTail(bearerSb);
        out = bearerSb.toString();

        Matcher qp = QUERY_SECRET_PATTERN.matcher(out);
        StringBuilder qpSb = new StringBuilder();
        while (qp.find()) {
            count++;
            qp.appendReplacement(qpSb, Matcher.quoteReplacement(qp.group(1) + REDACTED));
        }
        qp.appendTail(qpSb);
        out = qpSb.toString();

        Matcher jp = JSON_SECRET_PATTERN.matcher(out);
        StringBuilder jpSb = new StringBuilder();
        while (jp.find()) {
            count++;
            jp.appendReplacement(jpSb, Matcher.quoteReplacement(jp.group(1) + REDACTED + jp.group(3)));
        }
        jp.appendTail(jpSb);
        return new RedactedText(jpSb.toString(), count);
    }

    private static String extractBodyText(JsonNode primary, JsonNode fallback) {
        if (primary != null && !primary.isMissingNode() && !primary.isNull()) {
            if (primary.isTextual()) {
                return primary.asText("");
            }
            String text = primary.path("text").asText("");
            if (!text.isEmpty()) {
                return text;
            }
        }
        if (fallback != null && !fallback.isMissingNode() && !fallback.isNull()) {
            return fallback.isTextual() ? fallback.asText("") : fallback.toString();
        }
        return "";
    }

    private static String truncatePreview(String raw) {
        if (raw.length() <= MAX_BODY_PREVIEW_CHARS) {
            return raw;
        }
        return raw.substring(0, MAX_BODY_PREVIEW_CHARS) + "\n...[truncated]";
    }

    private static long parseEpochMillis(String iso, long fallbackMs) {
        if (iso != null && !iso.isBlank()) {
            try {
                return Instant.parse(iso.trim()).toEpochMilli();
            } catch (RuntimeException ignored) {
                // Fall back to numeric timestamp when present.
            }
        }
        return Math.max(0L, fallbackMs);
    }

    private record ParsedEntry(Map<String, Object> payload, long epochMs, int redactions) {}

    private record RedactedHeaders(List<Map<String, String>> headers, int count) {}

    private record RedactedHeaderEntry(String value, boolean redacted) {}

    record RedactedText(String text, int count) {}
}
