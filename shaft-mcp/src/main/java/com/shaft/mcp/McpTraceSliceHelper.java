package com.shaft.mcp;

import org.jspecify.annotations.Nullable;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Bounded valid-JSON slicing and field-pruning helpers for {@link TraceService#traceRead}.
 */
final class McpTraceSliceHelper {
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final Set<String> CORE_TRACE_FIELDS = Set.of(
            "schemaVersion", "generatedAt", "test", "testId", "exception", "source",
            "actions", "events", "evidence", "session", "timeline", "locatorHealth",
            "truncated", "tailStepsApplied", "omittedLeadingSteps");

    record StructuredTraceSlice(String json, boolean truncated) {
    }

    private McpTraceSliceHelper() {
    }

    static StructuredTraceSlice sliceStructuredTraceJson(
            String redactedContent, int limit, @Nullable Integer tailSteps) {
        int requestedTail = tailSteps == null ? 0 : Math.max(0, tailSteps.intValue());
        if (requestedTail == 0 && redactedContent.length() <= limit) {
            return new StructuredTraceSlice(redactedContent, false);
        }
        JsonNode parsed = tryParseTraceJson(redactedContent);
        if (parsed == null) {
            return fallbackUnparsedTraceSlice(redactedContent, limit);
        }
        if (!(parsed instanceof ObjectNode rootObj)) {
            return sliceNonObjectTraceJson(parsed, redactedContent.length() > limit, limit);
        }
        return sliceObjectTraceJson(rootObj, redactedContent.length() > limit, limit, requestedTail);
    }

    private static @Nullable JsonNode tryParseTraceJson(String content) {
        try {
            return JSON.readTree(content);
        } catch (RuntimeException exception) {
            return null;
        }
    }

    private static StructuredTraceSlice fallbackUnparsedTraceSlice(String content, int limit) {
        String fallback = JSON.writeValueAsString(Map.of(
                "truncated", true,
                "excerpt", clip(content, Math.max(16, limit - 48))));
        return new StructuredTraceSlice(fallback.length() <= limit ? fallback : "{\"truncated\":true}", true);
    }

    private static StructuredTraceSlice sliceNonObjectTraceJson(JsonNode parsed, boolean wasOversized, int limit) {
        String compact = JSON.writeValueAsString(parsed);
        return compact.length() <= limit
                ? new StructuredTraceSlice(compact, wasOversized)
                : new StructuredTraceSlice("{\"truncated\":true}", true);
    }

    private static StructuredTraceSlice sliceObjectTraceJson(
            ObjectNode rootObj, boolean wasOversized, int limit, int requestedTail) {
        ObjectNode working = rootObj.deepCopy();
        boolean slicedByTail = requestedTail > 0 && trimActionArraysToTail(working, requestedTail);
        if (!wasOversized) {
            String serialized = JSON.writeValueAsString(working);
            if (serialized.length() <= limit) {
                return new StructuredTraceSlice(serialized, slicedByTail);
            }
        }
        return shrinkOversizedTraceObject(rootObj, working, limit);
    }

    private static StructuredTraceSlice shrinkOversizedTraceObject(
            ObjectNode rootObj, ObjectNode working, int limit) {
        working.put("truncated", true);
        pruneNonCoreAndHeavyFields(working);
        String passOne = JSON.writeValueAsString(working);
        if (passOne.length() <= limit) {
            return new StructuredTraceSlice(passOne, true);
        }
        pruneSecondaryEvidenceArrays(working);
        String passTwo = JSON.writeValueAsString(working);
        if (passTwo.length() <= limit) {
            return new StructuredTraceSlice(passTwo, true);
        }
        return shrinkTraceActionsToBudget(rootObj, working, limit);
    }

    private static StructuredTraceSlice shrinkTraceActionsToBudget(
            ObjectNode rootObj, ObjectNode working, int limit) {
        for (int keep : new int[]{3, 1, 0}) {
            trimActionArraysToTail(working, keep);
            trimTimelineToTail(working, Math.max(1, keep), Math.max(32, limit / 4));
            String candidate = JSON.writeValueAsString(working);
            if (candidate.length() <= limit) {
                return new StructuredTraceSlice(candidate, true);
            }
        }
        return new StructuredTraceSlice(buildMinimalValidTraceJson(rootObj, limit), true);
    }

    private static void pruneNonCoreAndHeavyFields(ObjectNode working) {
        List<String> extraKeys = new ArrayList<>();
        working.properties().forEach(entry -> {
            if (!CORE_TRACE_FIELDS.contains(entry.getKey())) {
                extraKeys.add(entry.getKey());
            }
        });
        extraKeys.forEach(working::remove);
        if (working.path("source") instanceof ObjectNode src) {
            src.remove("fileContent");
        }
        stripActionDomSnapshots(working.path("actions"));
        if (working.path("evidence") instanceof ObjectNode ev) {
            stripActionDomSnapshots(ev.path("actions"));
        }
    }

    private static void stripActionDomSnapshots(JsonNode actions) {
        if (!actions.isArray()) {
            return;
        }
        for (JsonNode item : actions) {
            if (item instanceof ObjectNode actionObj) {
                actionObj.remove("domSnapshotBefore");
                actionObj.remove("domSnapshotAfter");
                actionObj.remove("screenshot");
            }
        }
    }

    private static void pruneSecondaryEvidenceArrays(ObjectNode working) {
        working.remove("locatorHealth");
        if (working.path("evidence") instanceof ObjectNode ev) {
            ev.remove("network");
            ev.remove("console");
            ev.remove("playwright");
            ev.remove("visualComparisons");
            ev.remove("browserObservability");
        }
        if (working.path("session") instanceof ObjectNode sess) {
            sess.remove("artifacts");
        }
    }

    private static boolean trimActionArraysToTail(ObjectNode working, int keepTail) {
        boolean changed = trimArrayFieldToTail(working, "actions", keepTail);
        changed |= trimArrayFieldToTail(working, "events", keepTail);
        if (working.path("evidence") instanceof ObjectNode ev) {
            changed |= trimArrayFieldToTail(ev, "actions", keepTail);
        }
        if (working.path("session") instanceof ObjectNode sess) {
            changed |= trimArrayFieldToTail(sess, "events", keepTail);
        }
        if (changed && keepTail > 0) {
            working.put("tailStepsApplied", keepTail);
        }
        return changed;
    }

    private static boolean trimArrayFieldToTail(ObjectNode container, String fieldName, int keepTail) {
        JsonNode node = container.get(fieldName);
        if (!(node instanceof ArrayNode arr) || arr.size() <= keepTail) {
            return false;
        }
        int total = arr.size();
        List<JsonNode> retained = new ArrayList<>();
        for (int i = Math.max(0, total - keepTail); i < total; i++) {
            retained.add(arr.get(i));
        }
        arr.removeAll();
        retained.forEach(arr::add);
        container.put("omittedLeadingSteps", total - retained.size());
        return true;
    }

    private static void trimTimelineToTail(ObjectNode working, int keepEntries, int clipEach) {
        if (!(working.get("timeline") instanceof ArrayNode timeline)) {
            return;
        }
        List<String> tail = new ArrayList<>();
        int start = Math.max(0, timeline.size() - keepEntries);
        for (int i = start; i < timeline.size(); i++) {
            tail.add(clip(timeline.get(i).asText(""), clipEach));
        }
        timeline.removeAll();
        tail.forEach(timeline::add);
    }

    private static String buildMinimalValidTraceJson(ObjectNode original, int limit) {
        ObjectNode minimal = JSON.createObjectNode();
        minimal.put("schemaVersion", original.path("schemaVersion").asText("1.0"));
        minimal.put("truncated", true);
        if (original.get("timeline") instanceof ArrayNode timeline && !timeline.isEmpty()) {
            ArrayNode miniTimeline = minimal.putArray("timeline");
            miniTimeline.add(clip(timeline.get(timeline.size() - 1).asText(""), Math.max(24, limit / 3)));
        }
        String candidate = JSON.writeValueAsString(minimal);
        return candidate.length() <= limit ? candidate : "{\"truncated\":true}";
    }

    private static String clip(String value, int maxLength) {
        String safe = value == null ? "" : value;
        return safe.length() <= maxLength ? safe : safe.substring(0, maxLength);
    }
}
