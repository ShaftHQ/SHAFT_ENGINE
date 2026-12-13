package com.shaft.mcp;

import com.shaft.doctor.retro.DurableStatePaths;
import com.shaft.doctor.retro.RetroModels;
import com.shaft.doctor.retro.RetroStore;
import org.jspecify.annotations.Nullable;
import org.springframework.stereotype.Component;

import java.util.List;
import java.util.Locale;

/**
 * Spring-injected helper executing retrospective query/record/update lifecycle operations
 * delegated from {@link TraceService}.
 */
@Component
class McpRetroHelper {

    record QueryView(
            String schemaVersion,
            String mode,
            String brief,
            int matchCount,
            int totalPersistent,
            int totalEphemeral,
            List<RetroModels.RetroItem> items) {
    }

    QueryView retroQuery(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String mode,
            @Nullable String status,
            @Nullable String surface,
            @Nullable List<String> files,
            @Nullable String query,
            @Nullable Boolean includeEphemeral,
            @Nullable Integer limit) {
        RetroStore store = RetroStore.open(workspacePolicy.root());
        String effectiveMode = resolveRetroMode(mode);
        int cap = resolveRetroLimit(limit, effectiveMode);
        List<String> safeFiles = files == null ? List.of() : files;
        String brief = store.brief(surface, safeFiles, Math.min(cap, 10));
        String needle = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        int queryCap = needle.isEmpty() ? cap : Math.max(cap, 100);
        RetroModels.QueryResult queried = store.query(buildRetroFilter(status, surface, safeFiles, includeEphemeral, queryCap));
        List<RetroModels.RetroItem> matched = needle.isEmpty()
                ? queried.items()
                : queried.items().stream().filter(it -> matchesRetroQuery(it, needle)).limit(cap).toList();
        List<RetroModels.RetroItem> allItems = store.query(
                new RetroModels.QueryFilter("all", "", List.of(), "", true, 100)).items();
        int totalPersistent = (int) allItems.stream().filter(RetroModels.RetroItem::persistent).count();
        int totalEphemeral = allItems.size() - totalPersistent;
        return new QueryView(
                "1.0",
                effectiveMode,
                brief,
                matched.size(),
                totalPersistent,
                totalEphemeral,
                matched);
    }

    RetroModels.MutationResult retroRecord(
            McpWorkspacePolicy workspacePolicy,
            String title,
            @Nullable String signature,
            @Nullable String surface,
            @Nullable String causeCategory,
            @Nullable String severity,
            @Nullable String runId,
            @Nullable String detail,
            @Nullable String testId,
            @Nullable List<String> impactedFiles,
            @Nullable Boolean forcePromote) {
        RetroStore store = RetroStore.open(workspacePolicy.root());
        return store.record(new RetroModels.RecordRequest(
                title,
                signature,
                surface,
                causeCategory,
                severity,
                runId,
                detail,
                testId,
                impactedFiles == null ? List.of() : impactedFiles,
                Boolean.TRUE.equals(forcePromote)));
    }

    RetroModels.MutationResult retroUpdate(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String action,
            @Nullable String id,
            @Nullable String status,
            @Nullable String note,
            @Nullable String testId,
            @Nullable Boolean passed,
            @Nullable String runId) {
        RetroStore store = RetroStore.open(workspacePolicy.root());
        String act = normalizeRetroText(action, "status").toLowerCase(Locale.ROOT);
        String safeId = normalizeRetroText(id, "");
        return switch (act) {
            case "promote" -> store.promote(safeId, note);
            case "resolve" -> store.resolve(safeId, note);
            case "observe" -> observeRetroOutcome(workspacePolicy, store, testId, passed, runId);
            default -> store.update(safeId, normalizeRetroText(status, act), note, null, Boolean.FALSE);
        };
    }

    private RetroModels.MutationResult observeRetroOutcome(
            McpWorkspacePolicy workspacePolicy,
            RetroStore store,
            @Nullable String testId,
            @Nullable Boolean passed,
            @Nullable String runId) {
        if (passed == null) {
            throw new IllegalArgumentException("passed=true|false is required when action=observe");
        }
        List<RetroModels.RetroItem> touched = store.observeTestOutcome(normalizeRetroText(testId, ""), passed, runId);
        return new RetroModels.MutationResult(
                "1.0",
                "ok",
                "Observed test outcome across " + touched.size() + " retrospective item(s).",
                touched.isEmpty() ? null : touched.getFirst(),
                false,
                DurableStatePaths.retroItemsDir(workspacePolicy.root()).toString(),
                DurableStatePaths.retroDigestFile(workspacePolicy.root()).toString(),
                DurableStatePaths.patternsFile(workspacePolicy.root()).toString());
    }

    private static String resolveRetroMode(@Nullable String mode) {
        return mode != null && "brief".equalsIgnoreCase(mode.trim()) ? "brief" : "query";
    }

    private static int resolveRetroLimit(@Nullable Integer limit, String effectiveMode) {
        if (limit != null && limit > 0) {
            return limit;
        }
        return "brief".equals(effectiveMode) ? 3 : 20;
    }

    private static RetroModels.QueryFilter buildRetroFilter(
            @Nullable String status, @Nullable String surface, List<String> safeFiles,
            @Nullable Boolean includeEphemeral, int cap) {
        return new RetroModels.QueryFilter(
                normalizeRetroText(status, "active"),
                surface == null ? "" : surface,
                safeFiles,
                "",
                Boolean.TRUE.equals(includeEphemeral),
                cap);
    }

    private static boolean matchesRetroQuery(RetroModels.RetroItem item, String needle) {
        return containsLower(item.id(), needle)
                || containsLower(item.title(), needle)
                || containsLower(item.signature(), needle)
                || containsLower(item.causeCategory(), needle)
                || containsLower(item.surface(), needle)
                || containsLower(item.resolution(), needle)
                || item.linkedTests().stream().anyMatch(t -> containsLower(t, needle));
    }

    private static boolean containsLower(@Nullable String text, String needle) {
        return text != null && text.toLowerCase(Locale.ROOT).contains(needle);
    }

    private static String normalizeRetroText(@Nullable String value, String fallback) {
        return value == null || value.isBlank() ? fallback : value.trim();
    }
}
