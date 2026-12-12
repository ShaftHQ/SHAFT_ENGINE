package com.shaft.doctor.retro;

import javax.annotation.Nullable;
import java.util.List;
import java.util.Locale;
import java.util.Set;

/**
 * Immutable data models for Smart Trackable Persistent Retrospectives ({@code shaft-retro-item-1.0}).
 */
public final class RetroModels {
    /** Schema version for persistent and ephemeral retrospective items. */
    public static final String ITEM_SCHEMA_VERSION = "shaft-retro-item-1.0";
    /** Schema version for the compact {@code <= 4,096 B} active digest index. */
    public static final String DIGEST_SCHEMA_VERSION = "shaft-retro-digest-1.0";
    /** Maximum evidence entries retained per retrospective item. */
    public static final int MAX_EVIDENCE_ITEMS = 5;
    /** Consecutive passes of a linked test required to transition an item to {@code verified}. */
    public static final int VERIFY_CONSECUTIVE_PASSES = 3;

    /** Allowed lifecycle status values. */
    public static final Set<String> VALID_STATUSES = Set.of(
            "open", "in_progress", "resolved", "verified", "wontfix");
    /** Allowed severity values. */
    public static final Set<String> VALID_SEVERITIES = Set.of(
            "low", "medium", "high", "critical");

    private RetroModels() {
    }

    /**
     * Normalizes a lifecycle status token (`open`, `in_progress`, `resolved`, `verified`, `wontfix`).
     *
     * @param raw status token
     * @return canonical lowercase status token
     */
    public static String normalizeStatus(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return "open";
        }
        String token = raw.trim().toLowerCase(Locale.ROOT).replace('-', '_').replace(' ', '_');
        if (!VALID_STATUSES.contains(token)) {
            throw new IllegalArgumentException(
                    "Unsupported retro status '" + raw + "'. Use open, in_progress, resolved, verified, or wontfix.");
        }
        return token;
    }

    /**
     * Normalizes a severity token (`low`, `medium`, `high`, `critical`).
     *
     * @param raw severity token
     * @return canonical lowercase severity
     */
    public static String normalizeSeverity(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return "medium";
        }
        String token = raw.trim().toLowerCase(Locale.ROOT);
        if (!VALID_SEVERITIES.contains(token)) {
            throw new IllegalArgumentException(
                    "Unsupported retro severity '" + raw + "'. Use low, medium, high, or critical.");
        }
        return token;
    }

    /**
     * Returns whether a lifecycle status is active for pre-flight digests (`open` or `in_progress`).
     *
     * @param status status string
     * @return true when active
     */
    public static boolean isActiveStatus(String status) {
        return "open".equals(status) || "in_progress".equals(status);
    }

    /**
     * One redacted evidence sample attached to a retrospective item (capped at 5 per item).
     *
     * @param runId logical run identifier
     * @param observedAt ISO-8601 UTC timestamp
     * @param summary redacted failure message or observation
     * @param testId linked test identifier (optional)
     */
    public record RetroEvidence(
            String runId,
            String observedAt,
            String summary,
            String testId) {
        /** Creates a normalized evidence entry. */
        public RetroEvidence {
            runId = runId == null ? "" : runId.trim();
            observedAt = observedAt == null ? "" : observedAt.trim();
            summary = RetroRedactor.redact(summary);
            testId = testId == null ? "" : RetroRedactor.redact(testId);
        }
    }

    /**
     * Persistent or ephemeral retrospective item document ({@code shaft-retro-item-1.0}).
     *
     * @param schemaVersion schema version ({@code shaft-retro-item-1.0})
     * @param id deterministic {@code RETRO-<12hex>} identifier
     * @param fingerprint 64-character post-redaction SHA-256 hex fingerprint
     * @param title concise redacted failure/lesson summary
     * @param signature redacted canonical failure signature
     * @param surface subsystem surface (e.g. {@code web}, {@code mobile}, {@code api}, {@code cli}, {@code mcp})
     * @param causeCategory Doctor cause category token
     * @param severity {@code low}, {@code medium}, {@code high}, or {@code critical}
     * @param status {@code open}, {@code in_progress}, {@code resolved}, {@code verified}, or {@code wontfix}
     * @param recurrenceCount total occurrences observed
     * @param distinctRunsCount distinct run identifiers observed
     * @param strikeCount strike level ({@code 1} ephemeral, {@code >= 2} promoted/critical)
     * @param consecutivePasses consecutive passing runs of linked tests since last failure
     * @param firstSeenAt ISO-8601 UTC first-seen timestamp
     * @param lastSeenAt ISO-8601 UTC last-seen timestamp
     * @param impactedFiles redacted workspace-relative file paths
     * @param linkedTests linked test identifiers
     * @param recentRunIds bounded list of distinct run IDs (max 10)
     * @param evidence bounded list of redacted evidence entries (max 5)
     * @param resolution optional fix summary, commit/PR note, or wontfix rationale
     * @param patternRuleId optional rule name written to {@code .shaft/patterns/shaft-patterns.json}
     * @param persistent {@code true} when promoted to {@code .shaft/retrospectives/items/}, {@code false} when Strike-1 ephemeral
     */
    public record RetroItem(
            String schemaVersion,
            String id,
            String fingerprint,
            String title,
            String signature,
            String surface,
            String causeCategory,
            String severity,
            String status,
            int recurrenceCount,
            int distinctRunsCount,
            int strikeCount,
            int consecutivePasses,
            String firstSeenAt,
            String lastSeenAt,
            List<String> impactedFiles,
            List<String> linkedTests,
            List<String> recentRunIds,
            List<RetroEvidence> evidence,
            String resolution,
            String patternRuleId,
            boolean persistent) {
        /** Creates an immutable normalized retrospective item. */
        public RetroItem {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? ITEM_SCHEMA_VERSION : schemaVersion.trim();
            id = id == null ? "" : id.trim();
            fingerprint = fingerprint == null ? "" : fingerprint.trim();
            title = RetroRedactor.redact(title);
            signature = RetroRedactor.redact(signature);
            surface = surface == null || surface.isBlank() ? "general" : surface.trim().toLowerCase(Locale.ROOT);
            causeCategory = causeCategory == null || causeCategory.isBlank()
                    ? "UNKNOWN"
                    : causeCategory.trim().toUpperCase(Locale.ROOT);
            severity = normalizeSeverity(severity);
            status = normalizeStatus(status);
            recurrenceCount = Math.max(1, recurrenceCount);
            distinctRunsCount = Math.max(1, distinctRunsCount);
            strikeCount = Math.max(1, strikeCount);
            consecutivePasses = Math.max(0, consecutivePasses);
            firstSeenAt = firstSeenAt == null ? "" : firstSeenAt.trim();
            lastSeenAt = lastSeenAt == null ? "" : lastSeenAt.trim();
            impactedFiles = impactedFiles == null ? List.of() : List.copyOf(impactedFiles);
            linkedTests = linkedTests == null ? List.of() : List.copyOf(linkedTests);
            recentRunIds = recentRunIds == null ? List.of() : List.copyOf(recentRunIds);
            evidence = evidence == null
                    ? List.of()
                    : List.copyOf(evidence.size() <= MAX_EVIDENCE_ITEMS
                            ? evidence
                            : evidence.subList(evidence.size() - MAX_EVIDENCE_ITEMS, evidence.size()));
            resolution = RetroRedactor.redact(resolution);
            patternRuleId = patternRuleId == null ? "" : patternRuleId.trim();
        }
    }

    /**
     * Ephemeral Strike-1 store container written to {@code .shaft/state/retro/ephemeral.json}.
     *
     * @param schemaVersion schema version
     * @param items Strike-1 ephemeral items awaiting a second distinct run or explicit promotion
     */
    public record EphemeralDocument(String schemaVersion, List<RetroItem> items) {
        /** Creates an immutable ephemeral document. */
        public EphemeralDocument {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? ITEM_SCHEMA_VERSION : schemaVersion;
            items = items == null ? List.of() : List.copyOf(items);
        }
    }

    /**
     * Compact digest row inside {@code .shaft/retrospectives/index.digest.json}.
     *
     * @param id {@code RETRO-<12hex>} identifier
     * @param status {@code open} or {@code in_progress}
     * @param severity severity level
     * @param surface target surface
     * @param causeCategory Doctor cause category token
     * @param strikeCount strike count ({@code >= 2})
     * @param recurrenceCount recurrence count
     * @param title bounded redacted title
     * @param files up to 3 impacted relative file paths
     * @param tests up to 2 linked test IDs
     */
    public record DigestEntry(
            String id,
            String status,
            String severity,
            String surface,
            String causeCategory,
            int strikeCount,
            int recurrenceCount,
            String title,
            List<String> files,
            List<String> tests) {
        /** Creates an immutable digest entry. */
        public DigestEntry {
            id = id == null ? "" : id.trim();
            status = normalizeStatus(status);
            severity = normalizeSeverity(severity);
            surface = surface == null || surface.isBlank() ? "general" : surface.trim().toLowerCase(Locale.ROOT);
            causeCategory = causeCategory == null || causeCategory.isBlank()
                    ? "UNKNOWN"
                    : causeCategory.trim().toUpperCase(Locale.ROOT);
            title = RetroRedactor.redact(title);
            files = files == null ? List.of() : List.copyOf(files);
            tests = tests == null ? List.of() : List.copyOf(tests);
        }
    }

    /**
     * Compact {@code <= 4,096 B} digest document written to {@code .shaft/retrospectives/index.digest.json}.
     *
     * @param schemaVersion digest schema version
     * @param activeCount total active ({@code open}/{@code in_progress} &amp; {@code strikeCount >= 2}) items
     * @param truncated whether entries were trimmed to honor the 4,096-byte budget
     * @param items prioritized active digest entries
     */
    public record DigestDocument(
            String schemaVersion,
            int activeCount,
            boolean truncated,
            List<DigestEntry> items) {
        /** Creates an immutable digest document. */
        public DigestDocument {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? DIGEST_SCHEMA_VERSION : schemaVersion;
            activeCount = Math.max(0, activeCount);
            items = items == null ? List.of() : List.copyOf(items);
        }
    }

    /**
     * Input payload for recording a failure or observation into {@link RetroStore}.
     *
     * @param title concise summary or error headline
     * @param signature optional canonical signature (defaults to {@code title} when blank)
     * @param surface subsystem surface ({@code web}, {@code mobile}, {@code api}, {@code cli}, {@code mcp}, etc.)
     * @param causeCategory Doctor cause category token ({@code LOCATOR}, {@code TIMING}, {@code ENVIRONMENT}, etc.)
     * @param severity {@code low}, {@code medium}, {@code high}, or {@code critical}
     * @param runId optional run identifier for distinct-run Two-Strike tracking
     * @param evidenceSummary optional detailed evidence snippet
     * @param testId optional linked test identifier
     * @param impactedFiles optional workspace-relative file paths
     * @param promote when true, promotes immediately to git-tracked Strike-2 storage
     */
    public record RecordRequest(
            String title,
            @Nullable String signature,
            @Nullable String surface,
            @Nullable String causeCategory,
            @Nullable String severity,
            @Nullable String runId,
            @Nullable String evidenceSummary,
            @Nullable String testId,
            @Nullable List<String> impactedFiles,
            boolean promote) {
        /** Creates a normalized record request. */
        public RecordRequest {
            impactedFiles = impactedFiles == null ? List.of() : List.copyOf(impactedFiles);
        }
    }

    /**
     * Query filter for listing or briefing retrospective items.
     *
     * @param status optional status filter ({@code active} matches {@code open} and {@code in_progress})
     * @param surface optional surface filter
     * @param files optional impacted-file filters
     * @param testId optional linked test filter
     * @param includeEphemeral whether to include Strike-1 ephemeral items
     * @param limit maximum items returned (default 20)
     */
    public record QueryFilter(
            @Nullable String status,
            @Nullable String surface,
            @Nullable List<String> files,
            @Nullable String testId,
            boolean includeEphemeral,
            int limit) {
        /** Creates a normalized query filter. */
        public QueryFilter {
            files = files == null ? List.of() : List.copyOf(files);
        }
    }

    /**
     * Result of a mutation (`record`, `promote`, `resolve`, `update`, `observe`) on {@link RetroStore}.
     *
     * @param schemaVersion schema version
     * @param status {@code ok} or {@code error}
     * @param message human-readable outcome summary
     * @param item updated retrospective item (nullable on error)
     * @param promotedThisCall whether this call transitioned the item into git-tracked Strike-2 storage
     * @param storePath path where the item was persisted
     * @param digestPath path to {@code index.digest.json} when persistent, else empty
     * @param patternFilePath path to {@code .shaft/patterns/shaft-patterns.json} when updated, else empty
     */
    public record MutationResult(
            String schemaVersion,
            String status,
            String message,
            @Nullable RetroItem item,
            boolean promotedThisCall,
            String storePath,
            String digestPath,
            String patternFilePath) {
        /** Creates an immutable mutation result. */
        public MutationResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? ITEM_SCHEMA_VERSION : schemaVersion;
            status = status == null ? "ok" : status;
            message = message == null ? "" : message;
            storePath = storePath == null ? "" : storePath;
            digestPath = digestPath == null ? "" : digestPath;
            patternFilePath = patternFilePath == null ? "" : patternFilePath;
        }
    }

    /**
     * Result of querying {@link RetroStore}.
     *
     * @param schemaVersion schema version
     * @param matchCount number of returned items
     * @param brief compact {@code <= 600 B} text brief ({@code ""} when clean)
     * @param items matching retrospective items
     */
    public record QueryResult(
            String schemaVersion,
            int matchCount,
            String brief,
            List<RetroItem> items) {
        /** Creates an immutable query result. */
        public QueryResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? ITEM_SCHEMA_VERSION : schemaVersion;
            brief = brief == null ? "" : brief;
            items = items == null ? List.of() : List.copyOf(items);
        }
    }
}
