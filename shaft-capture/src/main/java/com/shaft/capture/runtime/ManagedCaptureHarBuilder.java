package com.shaft.capture.runtime;

import com.shaft.capture.model.CaptureEvent;
import com.shaft.capture.model.network.BodyRef;
import com.shaft.capture.model.network.NetworkTiming;
import com.shaft.capture.network.CaptureNetworkRecorder;
import com.shaft.capture.storage.NetworkBodyStore;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.json.JsonMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Base64;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.stream.Stream;

/**
 * Package-private HAR assembly and glob-filtering helpers extracted from
 * {@link ManagedCaptureRecorder}.
 */
final class ManagedCaptureHarBuilder {

    private ManagedCaptureHarBuilder() {
    }

    static String fullBodyHarJson(List<CaptureEvent.NetworkEvent> events, Path networkBodiesDirectory) {
        NetworkBodyStore bodyStore = new NetworkBodyStore();
        ObjectMapper mapper = JsonMapper.builder().build();
        ArrayNode entries = mapper.createArrayNode();
        for (CaptureEvent.NetworkEvent event : events) {
            entries.add(harEntry(mapper, bodyStore, networkBodiesDirectory, event));
        }
        ObjectNode creator = mapper.createObjectNode();
        creator.put("name", "SHAFT");
        creator.put("comment", "HAR-like browser network trace emitted by SHAFT observability "
                + "(full-body API capture)");
        ObjectNode log = mapper.createObjectNode();
        log.put("version", "1.2");
        log.set("creator", creator);
        log.set("entries", entries);
        ObjectNode root = mapper.createObjectNode();
        root.set("log", log);
        return mapper.writerWithDefaultPrettyPrinter().writeValueAsString(root) + System.lineSeparator();
    }

    private static ObjectNode harEntry(
            ObjectMapper mapper,
            NetworkBodyStore bodyStore,
            Path networkBodiesDirectory,
            CaptureEvent.NetworkEvent event) {
        var httpRequest = event.request();
        var httpResponse = event.response();
        ObjectNode entry = mapper.createObjectNode();
        entry.put("method", httpRequest.method());
        entry.put("url", httpRequest.url());
        entry.put("status", httpResponse == null ? 0 : httpResponse.statusCode());
        entry.put("durationMs", networkTimingMillis(event.timing()));
        entry.put("requestSizeBytes", httpRequest.body() == null ? 0 : httpRequest.body().sizeBytes());
        entry.put("responseSizeBytes", httpResponse == null || httpResponse.body() == null
                ? 0 : httpResponse.body().sizeBytes());
        entry.set("requestHeaders", headersNode(mapper, httpRequest.headers()));
        entry.set("responseHeaders", headersNode(mapper, httpResponse == null ? Map.of() : httpResponse.headers()));
        entry.put("failureReason", event.failureReason());
        entry.set("requestBody", bodyNode(mapper, bodyStore, networkBodiesDirectory,
                Optional.ofNullable(httpRequest.body())));
        entry.set("responseBody", bodyNode(mapper, bodyStore, networkBodiesDirectory,
                Optional.ofNullable(httpResponse == null ? null : httpResponse.body())));
        return entry;
    }

    private static ObjectNode headersNode(ObjectMapper mapper, Map<String, String> headers) {
        ObjectNode node = mapper.createObjectNode();
        headers.forEach(node::put);
        return node;
    }

    private static ObjectNode bodyNode(
            ObjectMapper mapper,
            NetworkBodyStore bodyStore,
            Path networkBodiesDirectory,
            Optional<BodyRef> optionalBodyRef) {
        ObjectNode node = mapper.createObjectNode();
        if (optionalBodyRef.isEmpty()) {
            node.put("mimeType", "");
            node.put("size", 0L);
            node.put("truncated", false);
            node.put("encoding", "");
            node.put("text", "");
            return node;
        }
        BodyRef bodyRef = optionalBodyRef.get();
        byte[] bytes = bodyStore.readBytes(bodyRef, networkBodiesDirectory);
        node.put("mimeType", bodyRef.encoding());
        node.put("size", bodyRef.sizeBytes());
        node.put("truncated", bodyRef.truncated());
        if (bytes.length == 0) {
            node.put("encoding", "");
            node.put("text", "");
        } else if (isTextualContentType(bodyRef.encoding())) {
            node.put("encoding", "");
            node.put("text", new String(bytes, StandardCharsets.UTF_8));
        } else {
            node.put("encoding", "base64");
            node.put("text", Base64.getEncoder().encodeToString(bytes));
        }
        return node;
    }

    private static boolean isTextualContentType(String contentType) {
        if (contentType == null || contentType.isBlank()) {
            return true;
        }
        String lower = contentType.toLowerCase(Locale.ROOT);
        return lower.startsWith("text/") || lower.contains("json") || lower.contains("xml")
                || lower.contains("javascript") || lower.contains("html") || lower.contains("css")
                || lower.contains("urlencoded") || lower.contains("csv") || lower.contains("yaml");
    }

    private static long networkTimingMillis(NetworkTiming timing) {
        if (timing == null) {
            return 0L;
        }
        return Stream.of(
                        timing.blocked(), timing.dns(), timing.connect(),
                        timing.send(), timing.ttfb(), timing.receive())
                .filter(Objects::nonNull)
                .mapToLong(Duration::toMillis)
                .sum();
    }

    static FilteredHar filterHarByGlob(String harJson, String glob) {
        ObjectMapper mapper = JsonMapper.builder().build();
        JsonNode root = mapper.readTree(harJson);
        JsonNode entriesNode = root.path("log").path("entries");
        if (!(entriesNode instanceof ArrayNode entries) || !(root.path("log") instanceof ObjectNode log)) {
            return new FilteredHar(harJson, 0, 0);
        }
        ArrayNode kept = entries.arrayNode();
        for (JsonNode entry : entries) {
            if (CaptureNetworkRecorder.matchesGlob(entry.path("url").asText(""), glob)) {
                kept.add(entry);
            }
        }
        log.set("entries", kept);
        String json = mapper.writerWithDefaultPrettyPrinter().writeValueAsString(root) + System.lineSeparator();
        return new FilteredHar(json, kept.size(), entries.size() - kept.size());
    }

    record FilteredHar(String json, int kept, int dropped) {
    }
}
