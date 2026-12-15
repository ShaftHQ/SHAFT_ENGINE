package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Compares two test run sources ({@code "current"} workspace or an archive folder) by test case key,
 * classifying regressions, fixes, persistent failures, additions, and removals.
 */
final class DashboardResultDiffEngine {

    private DashboardResultDiffEngine() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Diffs two run sources inspected via {@code inspector}.
     *
     * @param inspector  result inspector bound to the repository
     * @param baseSource baseline run ({@code "current"} or archive folder name)
     * @param headSource candidate run ({@code "current"} or archive folder name)
     * @return structured diff payload
     */
    static Map<String, Object> diffRuns(
            DashboardResultInspector inspector, @Nullable String baseSource, @Nullable String headSource) {
        if (baseSource == null || baseSource.isBlank() || headSource == null || headSource.isBlank()) {
            throw new IllegalArgumentException("Both 'base' and 'head' run sources are required");
        }
        String normBase = "current".equalsIgnoreCase(baseSource.trim()) ? "" : baseSource.trim();
        String normHead = "current".equalsIgnoreCase(headSource.trim()) ? "" : headSource.trim();

        Map<String, Map<String, Object>> baseCases = extractCasesByKey(inspector, normBase);
        Map<String, Map<String, Object>> headCases = extractCasesByKey(inspector, normHead);

        DiffAccumulator acc = new DiffAccumulator();
        headCases.forEach((key, headRow) -> classifyHeadCase(key, baseCases.get(key), headRow, acc));
        baseCases.forEach((key, baseRow) -> {
            if (!headCases.containsKey(key)) {
                acc.removed.add(buildDiffItem(key, baseRow, null));
            }
        });

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("base", normBase.isEmpty() ? "current" : normBase);
        out.put("head", normHead.isEmpty() ? "current" : normHead);
        out.put("baseTotal", baseCases.size());
        out.put("headTotal", headCases.size());
        out.put("regressions", acc.regressions);
        out.put("fixed", acc.fixed);
        out.put("stillFailing", acc.stillFailing);
        out.put("newlyAdded", acc.newlyAdded);
        out.put("removed", acc.removed);
        out.put("unchangedCount", acc.unchangedCount);
        return out;
    }

    private static void classifyHeadCase(
            String key,
            @Nullable Map<String, Object> baseRow,
            Map<String, Object> headRow,
            DiffAccumulator acc) {
        if (baseRow == null) {
            acc.newlyAdded.add(buildDiffItem(key, null, headRow));
            return;
        }
        String baseStatus = String.valueOf(baseRow.getOrDefault("status", ""));
        String headStatus = String.valueOf(headRow.getOrDefault("status", ""));
        boolean baseFail = isFailureStatus(baseStatus);
        boolean headFail = isFailureStatus(headStatus);

        if (!baseFail && headFail) {
            acc.regressions.add(buildDiffItem(key, baseRow, headRow));
        } else if (baseFail && "passed".equals(headStatus)) {
            acc.fixed.add(buildDiffItem(key, baseRow, headRow));
        } else if (baseFail && headFail) {
            acc.stillFailing.add(buildDiffItem(key, baseRow, headRow));
        } else if (!baseStatus.equals(headStatus) && "passed".equals(headStatus)) {
            acc.fixed.add(buildDiffItem(key, baseRow, headRow));
        } else {
            acc.unchangedCount++;
        }
    }

    private static Map<String, Map<String, Object>> extractCasesByKey(
            DashboardResultInspector inspector, String archiveFolder) {
        Map<String, Object> data = inspector.inspect(archiveFolder, "all", "", 0, 0);
        Map<String, Object> al = DashboardJson.asObjectMap(data.get("allure"));
        Map<String, Object> sf = DashboardJson.asObjectMap(data.get("surefire"));
        boolean useAllure = Boolean.TRUE.equals(al.get("hasResults")) || !Boolean.TRUE.equals(sf.get("hasResults"));
        Object rawObj = useAllure ? al.get("items") : sf.get("cases");
        List<?> rawList = rawObj instanceof List<?> l ? l : List.of();

        Map<String, Map<String, Object>> byKey = new LinkedHashMap<>();
        for (Object item : rawList) {
            if (!(item instanceof Map<?, ?> row)) {
                continue;
            }
            Map<String, Object> typed = DashboardJson.asObjectMap(row);
            String key = stableTestKey(typed);
            if (!key.isEmpty()) {
                byKey.putIfAbsent(key, typed);
            }
        }
        return byKey;
    }

    private static String stableTestKey(Map<String, Object> row) {
        Object fullName = row.get("fullName");
        if (fullName != null && !String.valueOf(fullName).isBlank()) {
            return String.valueOf(fullName).trim();
        }
        String cls = DashboardJson.str(row, "className", "").trim();
        String name = DashboardJson.str(row, "name", "").trim();
        return cls.isEmpty() ? name : cls + "." + name;
    }

    private static boolean isFailureStatus(@Nullable String status) {
        String s = status == null ? "" : status.toLowerCase(Locale.ROOT);
        return "failed".equals(s) || "broken".equals(s) || "error".equals(s);
    }

    private static Map<String, Object> buildDiffItem(
            String key, @Nullable Map<String, Object> baseRow, @Nullable Map<String, Object> headRow) {
        Map<String, Object> primary = headRow != null ? headRow : (baseRow != null ? baseRow : Map.of());
        Map<String, Object> item = new LinkedHashMap<>();
        item.put("key", key);
        item.put("name", String.valueOf(primary.getOrDefault("name", key)));
        item.put("className", String.valueOf(primary.getOrDefault("className", "")));
        item.put("baseStatus", baseRow == null ? "absent" : String.valueOf(baseRow.getOrDefault("status", "unknown")));
        item.put("headStatus", headRow == null ? "absent" : String.valueOf(headRow.getOrDefault("status", "unknown")));
        item.put("classificationTags",
                primary.get("classificationTags") instanceof List<?> t ? t : List.of());
        item.put("message", truncateSingleLine(String.valueOf(primary.getOrDefault("message", "")), 160));
        return item;
    }

    private static String truncateSingleLine(String s, int max) {
        String clean = s.replace('\n', ' ').replace('\r', ' ').trim();
        return clean.length() <= max ? clean : clean.substring(0, max - 3) + "...";
    }

    private static final class DiffAccumulator {
        final List<Map<String, Object>> regressions = new ArrayList<>();
        final List<Map<String, Object>> fixed = new ArrayList<>();
        final List<Map<String, Object>> stillFailing = new ArrayList<>();
        final List<Map<String, Object>> newlyAdded = new ArrayList<>();
        final List<Map<String, Object>> removed = new ArrayList<>();
        int unchangedCount;
    }
}
