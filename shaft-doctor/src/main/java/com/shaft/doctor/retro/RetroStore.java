package com.shaft.doctor.retro;

import com.shaft.doctor.model.CauseCategory;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import javax.annotation.Nullable;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.UUID;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Persistent two-strike retrospective store ({@code shaft-retro-item-1.0}) backed by:
 * <ul>
 *   <li>Strike 1 (single non-critical run): {@code .shaft/state/retro/ephemeral.json}</li>
 *   <li>Strike 2 ({@code distinctRunsCount >= 2}, {@code severity == critical}, or explicit {@code promote}):
 *       {@code .shaft/retrospectives/items/RETRO-<12hex>.json}, compact {@code <= 4,096 B}
 *       {@code .shaft/retrospectives/index.digest.json}, and additive Doctor pattern rules in
 *       {@code .shaft/patterns/shaft-patterns.json}</li>
 * </ul>
 */
public final class RetroStore {
    private static final ObjectMapper JSON = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT, SerializationFeature.ORDER_MAP_ENTRIES_BY_KEYS)
            .disable(DeserializationFeature.FAIL_ON_UNKNOWN_PROPERTIES)
            .build();
    private static final int MAX_RECENT_RUN_IDS = 10;

    private final Path workspaceRoot;

    private RetroStore(Path workspaceRoot) {
        this.workspaceRoot = DurableStatePaths.normalizeRoot(workspaceRoot);
    }

    /**
     * Opens a retrospective store scoped to {@code workspaceRoot}.
     *
     * @param workspaceRoot project / MCP workspace root
     * @return store handle
     */
    public static RetroStore open(Path workspaceRoot) {
        return new RetroStore(workspaceRoot);
    }

    /**
     * Returns the normalized workspace root backing this store.
     *
     * @return workspace root path
     */
    public Path workspaceRoot() {
        return workspaceRoot;
    }

    /**
     * Records a failure observation using the Two-Strike Rule and post-redaction fingerprinting.
     *
     * @param request observation payload
     * @return mutation result describing ephemeral vs promoted persistence
     */
    public RetroModels.MutationResult record(RetroModels.RecordRequest request) {
        if (request == null || request.title() == null || request.title().isBlank()) {
            return errorResult("Retrospective title or failure summary is required.");
        }
        String severity;
        try {
            severity = RetroModels.normalizeSeverity(request.severity());
        } catch (IllegalArgumentException ex) {
            return errorResult(ex.getMessage());
        }
        return DurableStatePaths.withFileLock(
                DurableStatePaths.locksDir(workspaceRoot),
                "retro-store",
                () -> recordUnderLock(request, severity));
    }

    /**
     * Promotes an existing Strike-1 ephemeral (or persistent) item by ID into git-trackable
     * {@code .shaft/retrospectives/items/<id>.json} and {@code .shaft/patterns/shaft-patterns.json}.
     *
     * @param id {@code RETRO-<12hex>} identifier
     * @param note optional note or resolution annotation
     * @return mutation result
     */
    public RetroModels.MutationResult promote(String id, @Nullable String note) {
        return update(id, null, note, null, true);
    }

    /**
     * Marks a retrospective item as {@code resolved} with an optional resolution note.
     *
     * @param id {@code RETRO-<12hex>} identifier
     * @param resolution fix summary, PR/commit reference, or root-cause note
     * @return mutation result
     */
    public RetroModels.MutationResult resolve(String id, @Nullable String resolution) {
        return update(id, "resolved", resolution, null, false);
    }

    /**
     * Updates status, resolution, severity, or promotion state of a retrospective item.
     *
     * @param id {@code RETRO-<12hex>} identifier
     * @param status optional new status (`open`, `in_progress`, `resolved`, `verified`, `wontfix`)
     * @param resolution optional resolution text
     * @param severity optional updated severity
     * @param promote when true, promotes an ephemeral item into persistent Strike-2 storage
     * @return mutation result
     */
    public RetroModels.MutationResult update(
            String id,
            @Nullable String status,
            @Nullable String resolution,
            @Nullable String severity,
            @Nullable Boolean promote) {
        String cleanId = id == null ? "" : id.trim();
        if (cleanId.isBlank()) {
            return errorResult("Retrospective id (RETRO-<12hex>) is required.");
        }
        String resolvedStatus;
        String resolvedSeverity;
        try {
            resolvedStatus = parseOptionalStatus(status);
            resolvedSeverity = parseOptionalSeverity(severity);
        } catch (IllegalArgumentException ex) {
            return errorResult(ex.getMessage());
        }
        boolean forcePromote = Boolean.TRUE.equals(promote);
        return DurableStatePaths.withFileLock(
                DurableStatePaths.locksDir(workspaceRoot),
                "retro-store",
                () -> updateUnderLock(cleanId, resolvedStatus, resolution, resolvedSeverity, forcePromote));
    }

    private static @Nullable String parseOptionalStatus(@Nullable String status) {
        return (status == null || status.isBlank()) ? null : RetroModels.normalizeStatus(status);
    }

    private static @Nullable String parseOptionalSeverity(@Nullable String severity) {
        return (severity == null || severity.isBlank()) ? null : RetroModels.normalizeSeverity(severity);
    }

    /**
     * Observes a test pass or failure for linked retrospective items; 3 consecutive passes of a
     * linked test automatically transition {@code open}/{@code in_progress}/{@code resolved} items
     * to {@code verified}.
     *
     * @param testId test identifier
     * @param passed {@code true} when the test passed, {@code false} when it failed
     * @param runId optional run identifier
     * @return list of updated retrospective items
     */
    public List<RetroModels.RetroItem> observeTestOutcome(String testId, boolean passed, @Nullable String runId) {
        String cleanTest = testId == null ? "" : RetroRedactor.redact(testId).trim();
        if (cleanTest.isBlank()) {
            return List.of();
        }
        return DurableStatePaths.withFileLock(
                DurableStatePaths.locksDir(workspaceRoot),
                "retro-store",
                () -> observeUnderLock(cleanTest, passed, runId));
    }

    /**
     * Queries retrospective items matching {@code filter} and builds a compact {@code <= 600 B} brief.
     *
     * @param filter query filter (nullable)
     * @return query result
     */
    public RetroModels.QueryResult query(RetroModels.QueryFilter filter) {
        RetroModels.QueryFilter effective = defaultFilterIfNull(filter);
        List<RetroModels.RetroItem> candidates = new ArrayList<>(readPersistentItems());
        if (effective.includeEphemeral()) {
            candidates.addAll(readEphemeralMap().values());
        }
        int cap = effective.limit() <= 0 ? 20 : Math.min(effective.limit(), 100);
        List<RetroModels.RetroItem> matched = candidates.stream()
                .filter(item -> matchesFilter(item, effective))
                .sorted(RetroDigestIndex.itemPriorityComparator())
                .limit(cap)
                .toList();
        List<RetroModels.RetroItem> activeForBrief = matched.stream()
                .filter(item -> RetroModels.isActiveStatus(item.status()))
                .toList();
        String briefText = RetroDigestIndex.formatCompactBrief(activeForBrief, effective.limit());
        return new RetroModels.QueryResult(
                RetroModels.ITEM_SCHEMA_VERSION,
                matched.size(),
                briefText,
                matched);
    }

    private static RetroModels.QueryFilter defaultFilterIfNull(RetroModels.QueryFilter filter) {
        return filter != null ? filter : new RetroModels.QueryFilter("active", "", List.of(), "", false, 20);
    }

    /**
     * Returns a compact pre-flight brief ({@code ""} / 0 bytes when clean, {@code <= 600 B} when
     * matching active Strike-2+ items exist).
     *
     * @param surface optional surface filter
     * @param files optional impacted-file filters
     * @param top maximum items in brief
     * @return compact brief string
     */
    public String brief(@Nullable String surface, @Nullable List<String> files, int top) {
        int cap = top <= 0 ? 3 : top;
        RetroModels.QueryFilter filter = new RetroModels.QueryFilter("active", surface, files, "", false, cap);
        List<RetroModels.RetroItem> active = readPersistentItems().stream()
                .filter(item -> item.strikeCount() >= 2)
                .filter(item -> matchesFilter(item, filter))
                .sorted(RetroDigestIndex.itemPriorityComparator())
                .toList();
        return RetroDigestIndex.formatCompactBrief(active, cap);
    }

    /**
     * Looks up a single persistent or ephemeral item by {@code RETRO-<12hex>} ID.
     *
     * @param id retrospective item ID
     * @return matching item when present
     */
    public Optional<RetroModels.RetroItem> findById(String id) {
        if (id == null || id.isBlank()) {
            return Optional.empty();
        }
        String clean = id.trim();
        Path persistentFile = resolveItemFile(clean);
        if (persistentFile == null) {
            return Optional.empty();
        }
        if (Files.isRegularFile(persistentFile)) {
            return readItemFile(persistentFile);
        }
        return Optional.ofNullable(readEphemeralMap().get(clean));
    }

    private RetroModels.MutationResult recordUnderLock(RetroModels.RecordRequest req, String severity) {
        String surface = normalizeSurface(req.surface());
        String cause = normalizeCause(req.causeCategory());
        String rawSignature = nonBlankOr(req.signature(), req.title());
        String fingerprint = RetroRedactor.fingerprintHex(surface, cause, rawSignature);
        String id = RetroRedactor.retroIdFromFingerprint(fingerprint);
        String now = Instant.now().toString();
        String runToken = resolveRunToken(req.runId());

        Map<String, RetroModels.RetroItem> ephemeral = readEphemeralMap();
        Path itemFile = DurableStatePaths.retroItemsDir(workspaceRoot).resolve(id + ".json");
        RetroModels.RetroItem existing = findExistingItem(itemFile, ephemeral, id);

        RetroModels.RetroItem merged = mergeRecordedItem(
                existing, req, id, fingerprint, surface, cause, severity, runToken, now);
        boolean shouldPersistGit = shouldPromoteToGit(merged, req.promote());
        boolean promotedNow = shouldPersistGit && (existing == null || !existing.persistent());

        try {
            if (shouldPersistGit) {
                return persistPromotedItem(merged, ephemeral, itemFile, promotedNow);
            }
            ephemeral.put(id, merged);
            writeEphemeralMap(ephemeral);
            return new RetroModels.MutationResult(
                    RetroModels.ITEM_SCHEMA_VERSION,
                    "ok",
                    "Recorded Strike-1 ephemeral retrospective " + id + " (promotes on Strike 2).",
                    merged,
                    false,
                    relative(DurableStatePaths.ephemeralRetroFile(workspaceRoot)),
                    "",
                    "");
        } catch (IOException ex) {
            throw new IllegalStateException("Failed to persist retrospective " + id, ex);
        }
    }

    private static boolean shouldPromoteToGit(RetroModels.RetroItem merged, boolean forcePromote) {
        return merged.persistent()
                || forcePromote
                || "critical".equals(merged.severity())
                || merged.distinctRunsCount() >= 2;
    }

    private static String resolveRunToken(@Nullable String runId) {
        if (runId == null || runId.isBlank()) {
            return "run-" + UUID.randomUUID().toString().substring(0, 8);
        }
        return RetroRedactor.redact(runId);
    }

    private static @Nullable RetroModels.RetroItem findExistingItem(
            Path itemFile, Map<String, RetroModels.RetroItem> ephemeral, String id) {
        if (Files.isRegularFile(itemFile)) {
            return readItemFile(itemFile).orElse(null);
        }
        return ephemeral.get(id);
    }

    private RetroModels.MutationResult persistPromotedItem(
            RetroModels.RetroItem candidate,
            Map<String, RetroModels.RetroItem> ephemeral,
            Path itemFile,
            boolean promotedNow) throws IOException {
        ephemeral.remove(candidate.id());
        syncEphemeralRemoval(ephemeral);
        String ruleId = nonBlankOr(candidate.patternRuleId(), "retro-" + candidate.id());
        RetroModels.RetroItem promoted = new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION,
                candidate.id(),
                candidate.fingerprint(),
                candidate.title(),
                candidate.signature(),
                candidate.surface(),
                candidate.causeCategory(),
                candidate.severity(),
                candidate.status(),
                candidate.recurrenceCount(),
                candidate.distinctRunsCount(),
                Math.max(2, candidate.strikeCount()),
                candidate.consecutivePasses(),
                candidate.firstSeenAt(),
                candidate.lastSeenAt(),
                candidate.impactedFiles(),
                candidate.linkedTests(),
                candidate.recentRunIds(),
                candidate.evidence(),
                candidate.resolution(),
                ruleId,
                true);
        writePersistentItem(itemFile, promoted);
        Path patternPath = upsertProjectPatternRule(promoted);
        writeDoctorRetroProposal(promoted);
        Path digestPath = RetroDigestIndex.writeDigest(workspaceRoot, readPersistentItems());
        String msg = promotedMessage(promoted.id(), promotedNow);
        return new RetroModels.MutationResult(
                RetroModels.ITEM_SCHEMA_VERSION,
                "ok",
                msg,
                promoted,
                promotedNow,
                relative(itemFile),
                relative(digestPath),
                relative(patternPath));
    }

    private void syncEphemeralRemoval(Map<String, RetroModels.RetroItem> ephemeral) throws IOException {
        if (!ephemeral.isEmpty() || Files.exists(DurableStatePaths.ephemeralRetroFile(workspaceRoot))) {
            writeEphemeralMap(ephemeral);
        }
    }

    private static String promotedMessage(String id, boolean promotedNow) {
        if (promotedNow) {
            return "Promoted " + id + " to persistent retrospective + project pattern rule.";
        }
        return "Updated persistent retrospective " + id + ".";
    }

    private RetroModels.RetroItem mergeRecordedItem(
            @Nullable RetroModels.RetroItem existing,
            RetroModels.RecordRequest req,
            String id,
            String fingerprint,
            String surface,
            String cause,
            String severity,
            String runToken,
            String now) {
        RetroModels.RetroItem seed = existingOrSeed(existing, req, id, fingerprint, surface, cause, severity, now);
        List<String> files = mergeStrings(seed.impactedFiles(), sanitizeFiles(req.impactedFiles()), 12);
        List<String> tests = mergeStrings(seed.linkedTests(), singleTestList(req.testId()), 12);
        RunUpdate runUpdate = appendRunToken(existing, runToken);
        List<RetroModels.RetroEvidence> evList = appendEvidence(
                existing, runToken, now, nonBlankOr(req.evidenceSummary(), req.title()), req.testId());
        int recurrence = existing == null ? 1 : existing.recurrenceCount() + 1;
        int strikes = Math.max(seed.strikeCount(), runUpdate.distinctRunsCount());
        return new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION,
                id,
                fingerprint,
                seed.title(),
                seed.signature(),
                surface,
                cause,
                higherSeverity(seed.severity(), severity),
                reopenIfRegressed(seed.status()),
                recurrence,
                runUpdate.distinctRunsCount(),
                strikes,
                0,
                seed.firstSeenAt(),
                now,
                files,
                tests,
                runUpdate.recentRuns(),
                evList,
                seed.resolution(),
                seed.patternRuleId(),
                seed.persistent());
    }

    private static RetroModels.RetroItem existingOrSeed(
            @Nullable RetroModels.RetroItem existing,
            RetroModels.RecordRequest req,
            String id,
            String fingerprint,
            String surface,
            String cause,
            String severity,
            String now) {
        if (existing != null) {
            return existing;
        }
        return new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION,
                id,
                fingerprint,
                req.title(),
                nonBlankOr(req.signature(), req.title()),
                surface,
                cause,
                severity,
                "open",
                1,
                1,
                1,
                0,
                now,
                now,
                List.of(),
                List.of(),
                List.of(),
                List.of(),
                "",
                "",
                false);
    }

    private static List<String> singleTestList(@Nullable String testId) {
        if (testId == null || testId.isBlank()) {
            return List.of();
        }
        return List.of(RetroRedactor.redact(testId));
    }

    private static RunUpdate appendRunToken(@Nullable RetroModels.RetroItem existing, String runToken) {
        if (existing == null) {
            return new RunUpdate(1, List.of(runToken));
        }
        List<String> runs = new ArrayList<>(existing.recentRunIds());
        if (runs.contains(runToken)) {
            return new RunUpdate(existing.distinctRunsCount(), List.copyOf(runs));
        }
        runs.add(runToken);
        if (runs.size() > MAX_RECENT_RUN_IDS) {
            runs = new ArrayList<>(runs.subList(runs.size() - MAX_RECENT_RUN_IDS, runs.size()));
        }
        return new RunUpdate(existing.distinctRunsCount() + 1, List.copyOf(runs));
    }

    private static List<RetroModels.RetroEvidence> appendEvidence(
            @Nullable RetroModels.RetroItem existing, String runToken, String now, String evText, @Nullable String testId) {
        List<RetroModels.RetroEvidence> evList = new ArrayList<>(existing == null ? List.of() : existing.evidence());
        evList.add(new RetroModels.RetroEvidence(runToken, now, evText, testId));
        if (evList.size() > RetroModels.MAX_EVIDENCE_ITEMS) {
            return List.copyOf(evList.subList(evList.size() - RetroModels.MAX_EVIDENCE_ITEMS, evList.size()));
        }
        return List.copyOf(evList);
    }

    private record RunUpdate(int distinctRunsCount, List<String> recentRuns) {
    }

    private RetroModels.MutationResult updateUnderLock(
            String id,
            @Nullable String nextStatus,
            @Nullable String resolution,
            @Nullable String nextSeverity,
            boolean forcePromote) {
        Path itemFile = resolveItemFile(id);
        if (itemFile == null) {
            return errorResult("Invalid retrospective item ID: " + id);
        }
        Map<String, RetroModels.RetroItem> ephemeral = readEphemeralMap();
        RetroModels.RetroItem current = findExistingItem(itemFile, ephemeral, id);
        if (current == null) {
            return errorResult("Retrospective item not found: " + id);
        }
        RetroModels.RetroItem updated = buildUpdatedItem(
                current, nextStatus, resolution, nextSeverity, forcePromote);
        boolean promotedNow = updated.persistent() && !current.persistent();
        return persistUpdatedItem(updated, ephemeral, itemFile, promotedNow);
    }

    private @Nullable Path resolveItemFile(String rawId) {
        String clean = rawId == null ? "" : rawId.trim();
        if (clean.isBlank() || clean.contains("/") || clean.contains("\\") || clean.contains("..") || clean.indexOf('\0') >= 0) {
            return null;
        }
        Path retroDir = DurableStatePaths.retroItemsDir(workspaceRoot).toAbsolutePath().normalize();
        Path resolved = retroDir.resolve(clean + ".json").normalize();
        return retroDir.equals(resolved.getParent()) ? resolved : null;
    }

    private static RetroModels.RetroItem buildUpdatedItem(
            RetroModels.RetroItem current,
            @Nullable String nextStatus,
            @Nullable String resolution,
            @Nullable String nextSeverity,
            boolean forcePromote) {
        String status = nonBlankOr(nextStatus, current.status());
        String severity = nonBlankOr(nextSeverity, current.severity());
        String note = nonBlankOr(resolution, current.resolution());
        boolean shouldPersist = current.persistent() || forcePromote || "critical".equals(severity);
        int strikes = shouldPersist ? Math.max(2, current.strikeCount()) : current.strikeCount();
        int passes = "verified".equals(status)
                ? Math.max(RetroModels.VERIFY_CONSECUTIVE_PASSES, current.consecutivePasses())
                : current.consecutivePasses();
        return new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION,
                current.id(),
                current.fingerprint(),
                current.title(),
                current.signature(),
                current.surface(),
                current.causeCategory(),
                severity,
                status,
                current.recurrenceCount(),
                current.distinctRunsCount(),
                strikes,
                passes,
                current.firstSeenAt(),
                Instant.now().toString(),
                current.impactedFiles(),
                current.linkedTests(),
                current.recentRunIds(),
                current.evidence(),
                note,
                current.patternRuleId(),
                shouldPersist);
    }

    private RetroModels.MutationResult persistUpdatedItem(
            RetroModels.RetroItem updated,
            Map<String, RetroModels.RetroItem> ephemeral,
            Path itemFile,
            boolean promotedNow) {
        try {
            if (updated.persistent()) {
                return persistPromotedItem(updated, ephemeral, itemFile, promotedNow);
            }
            ephemeral.put(updated.id(), updated);
            writeEphemeralMap(ephemeral);
            return new RetroModels.MutationResult(
                    RetroModels.ITEM_SCHEMA_VERSION,
                    "ok",
                    "Updated ephemeral retrospective " + updated.id() + ".",
                    updated,
                    false,
                    relative(DurableStatePaths.ephemeralRetroFile(workspaceRoot)),
                    "",
                    "");
        } catch (IOException ex) {
            throw new IllegalStateException("Failed to update retrospective " + updated.id(), ex);
        }
    }

    private List<RetroModels.RetroItem> observeUnderLock(String testId, boolean passed, @Nullable String runId) {
        List<RetroModels.RetroItem> changed = new ArrayList<>();
        try {
            for (RetroModels.RetroItem item : readPersistentItems()) {
                if (!item.linkedTests().contains(testId) || "wontfix".equals(item.status())) {
                    continue;
                }
                RetroModels.RetroItem next = applyPassObservation(item, passed, runId);
                if (!next.equals(item)) {
                    Path file = DurableStatePaths.retroItemsDir(workspaceRoot).resolve(item.id() + ".json");
                    writePersistentItem(file, next);
                    changed.add(next);
                }
            }
            if (!changed.isEmpty()) {
                RetroDigestIndex.writeDigest(workspaceRoot, readPersistentItems());
            }
        } catch (IOException ex) {
            throw new IllegalStateException("Failed to observe test outcome for " + testId, ex);
        }
        return List.copyOf(changed);
    }

    private static RetroModels.RetroItem applyPassObservation(
            RetroModels.RetroItem item, boolean passed, @Nullable String runId) {
        String now = Instant.now().toString();
        if (!passed) {
            return new RetroModels.RetroItem(
                    item.schemaVersion(), item.id(), item.fingerprint(), item.title(), item.signature(),
                    item.surface(), item.causeCategory(), item.severity(), reopenIfRegressed(item.status()),
                    item.recurrenceCount() + 1, item.distinctRunsCount(), item.strikeCount(),
                    0, item.firstSeenAt(), now, item.impactedFiles(), item.linkedTests(),
                    item.recentRunIds(), item.evidence(), item.resolution(), item.patternRuleId(), item.persistent());
        }
        int streak = item.consecutivePasses() + 1;
        String nextStatus = streak >= RetroModels.VERIFY_CONSECUTIVE_PASSES ? "verified" : item.status();
        String note = verificationNote(item, nextStatus, streak, runId);
        return new RetroModels.RetroItem(
                item.schemaVersion(), item.id(), item.fingerprint(), item.title(), item.signature(),
                item.surface(), item.causeCategory(), item.severity(), nextStatus,
                item.recurrenceCount(), item.distinctRunsCount(), item.strikeCount(),
                streak, item.firstSeenAt(), now, item.impactedFiles(), item.linkedTests(),
                item.recentRunIds(), item.evidence(), note, item.patternRuleId(), item.persistent());
    }

    private static String verificationNote(
            RetroModels.RetroItem item, String nextStatus, int streak, @Nullable String runId) {
        if (!"verified".equals(nextStatus) || "verified".equals(item.status()) || !item.resolution().isBlank()) {
            return item.resolution();
        }
        String suffix = (runId == null || runId.isBlank())
                ? "."
                : " (last run " + RetroRedactor.redact(runId) + ").";
        return "Auto-verified after " + streak + " consecutive passing runs" + suffix;
    }

    private Path upsertProjectPatternRule(RetroModels.RetroItem item) throws IOException {
        Path patternsFile = DurableStatePaths.patternsFile(workspaceRoot);
        ObjectNode root = readOrCreatePatternsDocument(patternsFile);
        ArrayNode patterns = root.withArray("patterns");
        String ruleName = nonBlankOr(item.patternRuleId(), "retro-" + item.id());
        String regex = buildSafeMessageRegex(nonBlankOr(item.signature(), item.title()));

        ObjectNode ruleNode = findOrAddRuleNode(patterns, ruleName);
        ruleNode.put("name", ruleName);
        ruleNode.put("retroId", item.id());
        ruleNode.put("causeCategory", mapDoctorCategoryToken(item.causeCategory()));
        ruleNode.put("messageRegex", regex);
        DurableStatePaths.atomicWriteString(
                patternsFile,
                JSON.writerWithDefaultPrettyPrinter().writeValueAsString(root) + "\n");
        return patternsFile;
    }

    private static ObjectNode findOrAddRuleNode(ArrayNode patterns, String ruleName) {
        for (JsonNode existing : patterns) {
            if (existing instanceof ObjectNode obj && ruleName.equals(obj.path("name").asText(""))) {
                return obj;
            }
        }
        return patterns.addObject();
    }

    private void writeDoctorRetroProposal(RetroModels.RetroItem item) throws IOException {
        Path proposalFile = DurableStatePaths.doctorDir(workspaceRoot)
                .resolve("retro-proposals")
                .resolve(item.id() + ".json");
        ObjectNode proposal = JSON.createObjectNode();
        proposal.put("schemaVersion", "1.0");
        proposal.put("retroId", item.id());
        proposal.put("title", item.title());
        proposal.put("causeCategory", item.causeCategory());
        proposal.put("surface", item.surface());
        proposal.put("patternRuleId", item.patternRuleId());
        proposal.put("generatedAt", item.lastSeenAt());
        DurableStatePaths.atomicWriteString(
                proposalFile,
                JSON.writerWithDefaultPrettyPrinter().writeValueAsString(proposal) + "\n");
    }

    private static ObjectNode readOrCreatePatternsDocument(Path patternsFile) throws IOException {
        if (!Files.isRegularFile(patternsFile)) {
            return emptyPatternsDocument();
        }
        String raw = Files.readString(patternsFile, StandardCharsets.UTF_8).strip();
        if (raw.isEmpty()) {
            return emptyPatternsDocument();
        }
        JsonNode parsed = JSON.readTree(raw);
        if (parsed instanceof ObjectNode obj) {
            if (!obj.has("patterns") && obj.has("categories") && obj.get("categories").isArray()) {
                obj.set("patterns", obj.get("categories"));
            }
            return obj;
        }
        if (parsed instanceof ArrayNode arr) {
            ObjectNode wrapped = JSON.createObjectNode();
            wrapped.put("schemaVersion", "1.0");
            wrapped.set("patterns", arr);
            return wrapped;
        }
        throw new IOException("Corrupt project pattern file (refusing to overwrite): " + patternsFile);
    }

    private static ObjectNode emptyPatternsDocument() {
        ObjectNode created = JSON.createObjectNode();
        created.put("schemaVersion", "1.0");
        created.putArray("patterns");
        return created;
    }

    private static String buildSafeMessageRegex(String rawSignature) {
        String redacted = RetroRedactor.redact(rawSignature).replaceAll("\\s+", " ").trim();
        String anchor = redacted.length() <= 64 ? redacted : redacted.substring(0, 64).trim();
        if (anchor.isEmpty()) {
            anchor = "RETRO_UNSPECIFIED_SIGNATURE";
        }
        String regex = ".*" + Pattern.quote(anchor) + ".*";
        Pattern.compile(regex, Pattern.DOTALL);
        return regex;
    }

    private static String mapDoctorCategoryToken(String raw) {
        if (raw == null || raw.isBlank()) {
            return CauseCategory.UNKNOWN.name();
        }
        String token = raw.trim().toUpperCase(Locale.ROOT).replace('-', '_').replace(' ', '_');
        return switch (token) {
            case "ENVIRONMENT", "ENVIRONMENT_CONFIGURATION", "CONFIGURATION" ->
                    CauseCategory.ENVIRONMENT_CONFIGURATION.name();
            case "INFRASTRUCTURE" -> CauseCategory.INFRASTRUCTURE.name();
            case "LOCATOR" -> CauseCategory.LOCATOR.name();
            case "DATA" -> CauseCategory.DATA.name();
            case "TEST" -> CauseCategory.TEST.name();
            case "PRODUCT" -> CauseCategory.PRODUCT.name();
            case "TIMING", "TIMING_SYNCHRONIZATION", "SYNCHRONIZATION" ->
                    CauseCategory.TIMING_SYNCHRONIZATION.name();
            default -> CauseCategory.UNKNOWN.name();
        };
    }

    private Map<String, RetroModels.RetroItem> readEphemeralMap() {
        Path file = DurableStatePaths.ephemeralRetroFile(workspaceRoot);
        Map<String, RetroModels.RetroItem> map = new LinkedHashMap<>();
        if (!Files.isRegularFile(file)) {
            return map;
        }
        try {
            String raw = Files.readString(file, StandardCharsets.UTF_8).strip();
            if (raw.isEmpty()) {
                return map;
            }
            RetroModels.EphemeralDocument doc = JSON.readValue(raw, RetroModels.EphemeralDocument.class);
            if (doc != null && doc.items() != null) {
                for (RetroModels.RetroItem item : doc.items()) {
                    if (item != null && !item.id().isBlank()) {
                        map.put(item.id(), item);
                    }
                }
            }
            return map;
        } catch (IOException | RuntimeException ex) {
            throw new IllegalStateException("Corrupt ephemeral retro store preserved fail-closed: " + file, ex);
        }
    }

    private void writeEphemeralMap(Map<String, RetroModels.RetroItem> map) throws IOException {
        Path file = DurableStatePaths.ephemeralRetroFile(workspaceRoot);
        RetroModels.EphemeralDocument doc = new RetroModels.EphemeralDocument(
                RetroModels.ITEM_SCHEMA_VERSION,
                List.copyOf(map.values()));
        DurableStatePaths.atomicWriteString(
                file,
                JSON.writerWithDefaultPrettyPrinter().writeValueAsString(doc) + "\n");
    }

    private List<RetroModels.RetroItem> readPersistentItems() {
        Path dir = DurableStatePaths.retroItemsDir(workspaceRoot);
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        List<RetroModels.RetroItem> items = new ArrayList<>();
        try (Stream<Path> stream = Files.list(dir)) {
            List<Path> files = stream
                    .filter(Files::isRegularFile)
                    .filter(p -> p.getFileName().toString().endsWith(".json"))
                    .sorted()
                    .toList();
            for (Path file : files) {
                readItemFile(file).ifPresent(items::add);
            }
        } catch (IOException ignored) {
            // Unreadable directory yields empty list without mutating disk.
        }
        return List.copyOf(items);
    }

    private static Optional<RetroModels.RetroItem> readItemFile(Path file) {
        try {
            String raw = Files.readString(file, StandardCharsets.UTF_8).strip();
            if (raw.isEmpty()) {
                return Optional.empty();
            }
            return Optional.ofNullable(JSON.readValue(raw, RetroModels.RetroItem.class));
        } catch (IOException | RuntimeException ignored) {
            return Optional.empty();
        }
    }

    private static void writePersistentItem(Path file, RetroModels.RetroItem item) throws IOException {
        DurableStatePaths.atomicWriteString(
                file,
                JSON.writerWithDefaultPrettyPrinter().writeValueAsString(item) + "\n");
    }

    private boolean matchesFilter(RetroModels.RetroItem item, RetroModels.QueryFilter filter) {
        if (!matchesStatusFilter(item, filter.status())) {
            return false;
        }
        if (!matchesSurfaceFilter(item, filter.surface())) {
            return false;
        }
        if (!matchesTestFilter(item, filter.testId())) {
            return false;
        }
        return matchesFilesFilter(item, filter.files());
    }

    private static boolean matchesSurfaceFilter(RetroModels.RetroItem item, @Nullable String surfaceFilter) {
        if (surfaceFilter == null || surfaceFilter.isBlank() || "all".equalsIgnoreCase(surfaceFilter)) {
            return true;
        }
        String wantedSurface = surfaceFilter.trim().toLowerCase(Locale.ROOT);
        return wantedSurface.equals(item.surface()) || "general".equals(item.surface());
    }

    private static boolean matchesTestFilter(RetroModels.RetroItem item, @Nullable String testFilter) {
        if (testFilter == null || testFilter.isBlank()) {
            return true;
        }
        String needle = testFilter.trim().toLowerCase(Locale.ROOT);
        return item.linkedTests().stream().anyMatch(t -> t.toLowerCase(Locale.ROOT).contains(needle));
    }

    private static boolean matchesStatusFilter(RetroModels.RetroItem item, @Nullable String statusFilter) {
        if (statusFilter == null || statusFilter.isBlank() || "all".equalsIgnoreCase(statusFilter)) {
            return true;
        }
        if ("active".equalsIgnoreCase(statusFilter)) {
            return RetroModels.isActiveStatus(item.status());
        }
        return item.status().equalsIgnoreCase(statusFilter.trim());
    }

    private boolean matchesFilesFilter(RetroModels.RetroItem item, @Nullable List<String> wantedFiles) {
        List<String> cleanWanted = sanitizeFiles(wantedFiles);
        if (cleanWanted.isEmpty() || item.impactedFiles().isEmpty()) {
            return cleanWanted.isEmpty();
        }
        for (String wanted : cleanWanted) {
            if (itemMatchesFile(item.impactedFiles(), wanted)) {
                return true;
            }
        }
        return false;
    }

    private static boolean itemMatchesFile(List<String> itemFiles, String wanted) {
        String wantedBase = baseName(wanted);
        for (String itemFile : itemFiles) {
            if (itemFile.equals(wanted)
                    || itemFile.endsWith("/" + wanted)
                    || wanted.endsWith("/" + itemFile)
                    || (!wantedBase.isEmpty() && wantedBase.equals(baseName(itemFile)))) {
                return true;
            }
        }
        return false;
    }

    private List<String> sanitizeFiles(@Nullable List<String> rawFiles) {
        if (rawFiles == null || rawFiles.isEmpty()) {
            return List.of();
        }
        LinkedHashSet<String> out = new LinkedHashSet<>();
        for (String raw : rawFiles) {
            if (raw == null) {
                continue;
            }
            for (String part : raw.split(",", -1)) {
                String clean = RetroRedactor.sanitizeRelativePath(workspaceRoot, part);
                if (!clean.isBlank()) {
                    out.add(clean);
                }
            }
        }
        return List.copyOf(out);
    }

    private static String nonBlankOr(@Nullable String candidate, String fallback) {
        return (candidate == null || candidate.isBlank()) ? fallback : candidate;
    }

    private static List<String> mergeStrings(List<String> first, List<String> second, int cap) {
        LinkedHashSet<String> merged = new LinkedHashSet<>(first);
        merged.addAll(second);
        List<String> list = new ArrayList<>(merged);
        return list.size() <= cap ? List.copyOf(list) : List.copyOf(list.subList(0, cap));
    }

    private static String reopenIfRegressed(String currentStatus) {
        if ("resolved".equals(currentStatus) || "verified".equals(currentStatus)) {
            return "open";
        }
        return currentStatus;
    }

    private static String higherSeverity(String left, String right) {
        List<String> order = List.of("low", "medium", "high", "critical");
        return order.indexOf(right) > order.indexOf(left) ? right : left;
    }

    private static String normalizeSurface(@Nullable String raw) {
        return raw == null || raw.isBlank() ? "general" : RetroRedactor.redact(raw).toLowerCase(Locale.ROOT).trim();
    }

    private static String normalizeCause(@Nullable String raw) {
        return raw == null || raw.isBlank() ? "UNKNOWN" : RetroRedactor.redact(raw).toUpperCase(Locale.ROOT).trim();
    }

    private static String baseName(String path) {
        int slash = path.lastIndexOf('/');
        return slash >= 0 ? path.substring(slash + 1) : path;
    }

    private String relative(Path path) {
        Path normalized = path.toAbsolutePath().normalize();
        if (normalized.startsWith(workspaceRoot)) {
            return workspaceRoot.relativize(normalized).toString().replace('\\', '/');
        }
        return normalized.toString().replace('\\', '/');
    }

    private static RetroModels.MutationResult errorResult(@Nullable String message) {
        String safe = message == null || message.isBlank() ? "Retrospective operation failed." : message;
        return new RetroModels.MutationResult(
                RetroModels.ITEM_SCHEMA_VERSION, "error", safe, null, false, "", "", "");
    }
}
