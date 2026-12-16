package com.shaft.dashboard.results;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Parses Allure {@code *-result.json} and {@code *-container.json} artifacts.
 */
final class AllureResultParser {

    private AllureResultParser() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> parse(
            Path dir,
            String statusFilter,
            String query,
            int page,
            int pageSize,
            boolean includeAttachments,
            List<Pattern> customPatterns,
            Predicate<String> safeAttachmentCheck) {
        int[] counts = new int[7]; // total, passed, failed, broken, skipped, classified, unclassified
        List<Map<String, Object>> allItems = new ArrayList<>();
        Map<String, List<Map<String, String>>> containerAtts = includeAttachments
                ? parseContainerAttachments(dir, safeAttachmentCheck)
                : Map.of();

        for (Path file : listAllureResultFiles(dir)) {
            parseSingle(file, counts, allItems, containerAtts, includeAttachments, customPatterns, safeAttachmentCheck);
        }

        List<Map<String, Object>> filtered = ResultParseSupport.filterRows(allItems, statusFilter, query);
        ResultParseSupport.PageSlice slice = ResultParseSupport.paginate(filtered, page, pageSize);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("hasResults", counts[0] > 0);
        out.put("total", counts[0]);
        out.put("passed", counts[1]);
        out.put("failed", counts[2]);
        out.put("broken", counts[3]);
        out.put("skipped", counts[4]);
        out.put("classified", counts[5]);
        out.put("unclassified", counts[6]);
        out.put("filteredTotal", filtered.size());
        out.put("page", slice.page());
        out.put("pageSize", slice.pageSize());
        out.put("totalPages", slice.totalPages());
        out.put("items", slice.items());
        return out;
    }

    private static List<Path> listAllureResultFiles(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(dir)) {
            return s.filter(p -> DashboardJson.fileNameOf(p).endsWith("-result.json")).sorted().toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static void parseSingle(
            Path file,
            int[] counts,
            List<Map<String, Object>> allItems,
            Map<String, List<Map<String, String>>> containerAtts,
            boolean includeAttachments,
            List<Pattern> customPatterns,
            Predicate<String> safeAttachmentCheck) {
        try {
            Map<String, Object> res = DashboardJson.parseObject(Files.readString(file, StandardCharsets.UTF_8));
            counts[0]++;
            String uuid = DashboardJson.str(res, "uuid", "");
            String status = DashboardJson.str(res, "status", "unknown").toLowerCase(Locale.ROOT);
            switch (status) {
                case "passed" -> counts[1]++;
                case "failed" -> counts[2]++;
                case "broken" -> counts[3]++;
                case "skipped" -> counts[4]++;
                default -> { }
            }
            Map<String, Object> details = DashboardJson.asObjectMap(res.get("statusDetails"));
            String msg = DashboardJson.str(details, "message", "");
            String trace = DashboardJson.str(details, "trace", "");
            String name = DashboardJson.str(res, "name", DashboardJson.fileNameOf(file));
            String fullName = DashboardJson.str(res, "fullName", "");
            String labelsText = extractLabelsText(res.get("labels"));
            String blob = name + "\n" + fullName + "\n" + labelsText + "\n" + msg + "\n" + trace;
            List<String> tags = ResultParseSupport.classifyFailureTags(status, blob, customPatterns);
            boolean classified = "passed".equals(status) || !tags.isEmpty();
            if (classified) {
                counts[5]++;
            } else {
                counts[6]++;
            }
            if (allItems.size() < ResultParseSupport.MAX_CASES_RETURNED) {
                List<Map<String, String>> attachments = includeAttachments
                        ? collectResultAttachments(res, containerAtts.get(uuid), safeAttachmentCheck)
                        : List.of();
                allItems.add(buildAllureRow(res, DashboardJson.fileNameOf(file), tags, attachments, safeAttachmentCheck));
            }
        } catch (IOException | RuntimeException ignored) {
            // Skip malformed Allure result JSON cleanly.
        }
    }

    private static Map<String, Object> buildAllureRow(
            Map<String, Object> res,
            String fallbackName,
            List<String> tags,
            List<Map<String, String>> attachments,
            Predicate<String> safeAttachmentCheck) {
        String uuid = DashboardJson.str(res, "uuid", "");
        String status = DashboardJson.str(res, "status", "unknown").toLowerCase(Locale.ROOT);
        Map<String, Object> details = DashboardJson.asObjectMap(res.get("statusDetails"));
        String msg = DashboardJson.str(details, "message", "");
        String trace = DashboardJson.str(details, "trace", "");
        String name = DashboardJson.str(res, "name", fallbackName);
        String fullName = DashboardJson.str(res, "fullName", "");
        boolean classified = "passed".equals(status) || !tags.isEmpty();
        long startMs = DashboardJson.longVal(res.get("start"), 0L);
        long stopMs = DashboardJson.longVal(res.get("stop"), 0L);
        long durationMs = (startMs > 0 && stopMs >= startMs) ? (stopMs - startMs) : 0L;

        Map<String, Object> row = new LinkedHashMap<>();
        row.put("uuid", uuid);
        row.put("historyId", DashboardJson.str(res, "historyId", ""));
        row.put("name", name);
        row.put("fullName", fullName);
        row.put("className", deriveClassName(fullName));
        row.put("status", status);
        row.put("classified", classified);
        row.put("classificationTags", tags);
        row.put("start", startMs);
        row.put("stop", stopMs);
        row.put("durationMs", durationMs);
        row.put("message", ResultParseSupport.truncateSingleLine(msg, ResultParseSupport.MAX_MESSAGE_CHARS));
        row.put("trace", ResultParseSupport.truncateMultiline(trace, ResultParseSupport.MAX_TRACE_CHARS));
        row.put("attachments", attachments);
        row.put("steps", parseSteps(res.get("steps"), safeAttachmentCheck, 0));
        return row;
    }

    private static List<Map<String, Object>> parseSteps(
            @Nullable Object rawSteps, Predicate<String> safeAttachmentCheck, int depth) {
        if (!(rawSteps instanceof List<?> list) || list.isEmpty() || depth >= 8) {
            return List.of();
        }
        List<Map<String, Object>> out = new ArrayList<>();
        int count = 0;
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> sm) || count++ >= 200) {
                continue;
            }
            Map<String, Object> step = DashboardJson.asObjectMap(sm);
            long sStart = DashboardJson.longVal(step.get("start"), 0L);
            long sStop = DashboardJson.longVal(step.get("stop"), 0L);
            long sDur = (sStart > 0 && sStop >= sStart) ? (sStop - sStart) : 0L;
            List<Map<String, String>> stepAtts = new ArrayList<>();
            collectAttachmentsFromList(step.get("attachments"), stepAtts, new LinkedHashSet<>(), safeAttachmentCheck);
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", DashboardJson.str(step, "name", "step"));
            row.put("status", DashboardJson.str(step, "status", "unknown").toLowerCase(Locale.ROOT));
            row.put("start", sStart);
            row.put("stop", sStop);
            row.put("durationMs", sDur);
            row.put("attachments", stepAtts);
            row.put("steps", parseSteps(step.get("steps"), safeAttachmentCheck, depth + 1));
            out.add(row);
        }
        return out;
    }

    private static Map<String, List<Map<String, String>>> parseContainerAttachments(
            Path dir, Predicate<String> safeAttachmentCheck) {
        Map<String, List<Map<String, String>>> byChildUuid = new HashMap<>();
        if (!Files.isDirectory(dir)) {
            return byChildUuid;
        }
        List<Path> containers;
        try (Stream<Path> s = Files.list(dir)) {
            containers = s.filter(p -> DashboardJson.fileNameOf(p).endsWith("-container.json")).sorted().toList();
        } catch (IOException e) {
            return byChildUuid;
        }
        for (Path cfile : containers) {
            parseSingleContainer(cfile, byChildUuid, safeAttachmentCheck);
        }
        return byChildUuid;
    }

    private static void parseSingleContainer(
            Path cfile, Map<String, List<Map<String, String>>> byChildUuid, Predicate<String> safeAttachmentCheck) {
        try {
            Map<String, Object> container = DashboardJson.parseObject(Files.readString(cfile, StandardCharsets.UTF_8));
            if (!(container.get("children") instanceof List<?> children) || children.isEmpty()) {
                return;
            }
            List<Map<String, String>> collected = new ArrayList<>();
            Set<String> seen = new LinkedHashSet<>();
            collectAttachmentsFromStages(container.get("befores"), collected, seen, safeAttachmentCheck);
            collectAttachmentsFromStages(container.get("afters"), collected, seen, safeAttachmentCheck);
            if (collected.isEmpty()) {
                return;
            }
            for (Object ch : children) {
                if (ch != null && !String.valueOf(ch).isBlank()) {
                    byChildUuid.computeIfAbsent(String.valueOf(ch).trim(), k -> new ArrayList<>()).addAll(collected);
                }
            }
        } catch (IOException | RuntimeException ignored) {
            // Skip malformed container JSON.
        }
    }

    private static void collectAttachmentsFromStages(
            @Nullable Object rawStages,
            List<Map<String, String>> out,
            Set<String> seenSources,
            Predicate<String> safeAttachmentCheck) {
        if (!(rawStages instanceof List<?> stages)) {
            return;
        }
        for (Object st : stages) {
            if (st instanceof Map<?, ?> stageMap) {
                collectAttachmentsFromList(stageMap.get("attachments"), out, seenSources, safeAttachmentCheck);
                collectAttachmentsFromStages(stageMap.get("steps"), out, seenSources, safeAttachmentCheck);
            }
        }
    }

    private static List<Map<String, String>> collectResultAttachments(
            Map<String, Object> res,
            @Nullable List<Map<String, String>> containerAtts,
            Predicate<String> safeAttachmentCheck) {
        List<Map<String, String>> out = new ArrayList<>();
        Set<String> seen = new LinkedHashSet<>();
        collectAttachmentsFromList(res.get("attachments"), out, seen, safeAttachmentCheck);
        collectAttachmentsFromStages(res.get("steps"), out, seen, safeAttachmentCheck);
        if (containerAtts != null) {
            for (Map<String, String> att : containerAtts) {
                String src = att.get("source");
                if (src != null && seen.add(src)) {
                    out.add(att);
                }
            }
        }
        return out;
    }

    private static void collectAttachmentsFromList(
            @Nullable Object rawList,
            List<Map<String, String>> out,
            Set<String> seenSources,
            Predicate<String> safeAttachmentCheck) {
        if (!(rawList instanceof List<?> list)) {
            return;
        }
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> am) || am.get("source") == null) {
                continue;
            }
            String source = String.valueOf(am.get("source")).trim();
            if (!safeAttachmentCheck.test(source) || !seenSources.add(source)) {
                continue;
            }
            String name = am.get("name") == null ? source : String.valueOf(am.get("name")).trim();
            Map<String, String> entry = new LinkedHashMap<>();
            entry.put("name", name.isEmpty() ? source : name);
            entry.put("type", am.get("type") == null ? "" : String.valueOf(am.get("type")).trim());
            entry.put("source", source);
            out.add(entry);
        }
    }

    private static String extractLabelsText(@Nullable Object rawLabels) {
        if (!(rawLabels instanceof List<?> list) || list.isEmpty()) {
            return "";
        }
        StringBuilder sb = new StringBuilder();
        for (Object item : list) {
            if (item instanceof Map<?, ?> m) {
                Object val = m.get("value");
                if (val != null) {
                    sb.append(val).append('\n');
                }
            }
        }
        return sb.toString();
    }

    private static String deriveClassName(String fullName) {
        if (fullName.isBlank()) {
            return "";
        }
        int lastDot = fullName.lastIndexOf('.');
        return lastDot > 0 ? fullName.substring(0, lastDot) : "";
    }
}
