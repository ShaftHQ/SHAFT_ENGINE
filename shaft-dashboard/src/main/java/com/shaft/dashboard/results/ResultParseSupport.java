package com.shaft.dashboard.results;

import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Shared result filtering, pagination, failure classification, and text truncation helpers.
 */
final class ResultParseSupport {

    static final int MAX_CASES_RETURNED = 5000;
    static final int MAX_MESSAGE_CHARS = 1500;
    static final int MAX_TRACE_CHARS = 2500;

    private static final Pattern ISSUE_TAG = Pattern.compile(
            "(?<![A-Za-z0-9])(?:DEF-\\d+|BUG-\\d+|SHAFT#\\d+)(?![A-Za-z0-9])");

    private static final Map<String, List<String>> FAILURE_TAG_KEYWORDS = Map.of(
            "LOCATOR_NOT_FOUND", List.of("nosuchelement", "unable to locate", "locator"),
            "TIMEOUT", List.of("timeout", "timed out"),
            "ASSERTION_MISMATCH", List.of("assert", "expected"),
            "SESSION_ERROR", List.of("nosuchsession", "sessionnotcreated", "webdriverexception"));

    record PageSlice(int page, int pageSize, int totalPages, List<Map<String, Object>> items) {}

    private ResultParseSupport() {
        throw new IllegalStateException("Utility class");
    }

    static List<String> classifyFailureTags(String status, String blob, List<Pattern> customPatterns) {
        if ("passed".equals(status) || blob.isEmpty()) {
            return List.of();
        }
        Set<String> tags = new LinkedHashSet<>();
        Matcher m = ISSUE_TAG.matcher(blob);
        while (m.find()) {
            tags.add(m.group());
        }
        for (Pattern pat : customPatterns) {
            Matcher cm = pat.matcher(blob);
            while (cm.find()) {
                tags.add(cm.group());
            }
        }
        String lower = blob.toLowerCase(Locale.ROOT);
        FAILURE_TAG_KEYWORDS.forEach((tag, terms) -> {
            if (terms.stream().anyMatch(lower::contains)) {
                tags.add(tag);
            }
        });
        return new ArrayList<>(tags);
    }

    static List<Map<String, Object>> filterRows(
            List<Map<String, Object>> rows, String statusFilter, String query) {
        if ("all".equals(statusFilter) && query.isEmpty()) {
            return rows;
        }
        List<Map<String, Object>> out = new ArrayList<>();
        for (Map<String, Object> row : rows) {
            if (matchesStatus(row, statusFilter) && (query.isEmpty() || matchesQuery(row, query))) {
                out.add(row);
            }
        }
        return out;
    }

    private static boolean matchesStatus(Map<String, Object> row, String statusFilter) {
        if ("all".equals(statusFilter)) {
            return true;
        }
        String st = String.valueOf(row.getOrDefault("status", "")).toLowerCase(Locale.ROOT);
        boolean classified = Boolean.TRUE.equals(row.get("classified"));
        return switch (statusFilter) {
            case "passed" -> "passed".equals(st);
            case "failed" -> "failed".equals(st) || "error".equals(st);
            case "broken" -> "broken".equals(st) || "error".equals(st);
            case "skipped" -> "skipped".equals(st);
            case "unclassified" -> !classified;
            default -> true;
        };
    }

    private static boolean matchesQuery(Map<String, Object> row, String query) {
        for (String key : List.of("name", "fullName", "className", "message", "trace")) {
            Object val = row.get(key);
            if (val != null && String.valueOf(val).toLowerCase(Locale.ROOT).contains(query)) {
                return true;
            }
        }
        if (row.get("classificationTags") instanceof List<?> tags
                && tags.stream().anyMatch(t -> t != null && String.valueOf(t).toLowerCase(Locale.ROOT).contains(query))) {
            return true;
        }
        return row.get("attachments") instanceof List<?> atts && atts.stream().anyMatch(a -> {
            if (!(a instanceof Map<?, ?> am)) {
                return false;
            }
            Object n = am.get("name");
            Object s = am.get("source");
            return (n != null && String.valueOf(n).toLowerCase(Locale.ROOT).contains(query))
                    || (s != null && String.valueOf(s).toLowerCase(Locale.ROOT).contains(query));
        });
    }

    static PageSlice paginate(List<Map<String, Object>> items, int page, int pageSize) {
        int total = items.size();
        if (pageSize <= 0) {
            return new PageSlice(1, total, 1, items);
        }
        int totalPages = Math.max(1, (int) Math.ceil((double) total / pageSize));
        int safePage = Math.max(1, Math.min(page <= 0 ? 1 : page, totalPages));
        int from = (safePage - 1) * pageSize;
        int to = Math.min(total, from + pageSize);
        return new PageSlice(safePage, pageSize, totalPages, from < to ? items.subList(from, to) : List.of());
    }

    static String normalizeStatusFilter(@Nullable String s) {
        if (s == null || s.isBlank()) {
            return "all";
        }
        return switch (s.trim().toLowerCase(Locale.ROOT)) {
            case "passed", "failed", "broken", "skipped", "unclassified" -> s.trim().toLowerCase(Locale.ROOT);
            default -> "all";
        };
    }

    static String truncateSingleLine(String s, int max) {
        String clean = s.replace('\n', ' ').replace('\r', ' ').trim();
        return clean.length() <= max ? clean : clean.substring(0, max - 3) + "...";
    }

    static String truncateMultiline(String s, int max) {
        String clean = s.replace("\r\n", "\n").trim();
        return clean.length() <= max ? clean : clean.substring(0, max - 3) + "...";
    }
}
