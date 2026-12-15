package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * Disk persistence under {@code .shaft-dashboard/schedules.json}, mtime reload synchronization,
 * corrupt-store quarantine, FIFO queue state, and zero-secret Markdown run digests for
 * {@link DashboardScheduleManager}.
 */
final class DashboardScheduleStore {

    private static final Pattern SAFE_DIGEST_ID = Pattern.compile("^[A-Za-z0-9_-]{1,64}$");

    /**
     * Queued pipeline trigger persisted across restarts.
     *
     * @param pipelineId      pipeline identifier
     * @param trigger         trigger source ({@code scheduled}, {@code manual}, or {@code cli})
     * @param enqueuedEpochMs enqueue timestamp in epoch milliseconds
     */
    record PendingTrigger(String pipelineId, String trigger, long enqueuedEpochMs) {}

    /**
     * Result of loading {@code .shaft-dashboard/schedules.json}.
     *
     * @param pipelines       loaded pipeline definitions keyed by ID
     * @param pendingQueue    persisted FIFO pending triggers
     * @param schedulerPaused global maintenance pause state
     * @param lastModifiedMs  file modification timestamp at load time
     * @param storeWarning    non-null quarantine warning if a corrupt file was recovered
     */
    record LoadResult(
            Map<String, Map<String, Object>> pipelines,
            List<PendingTrigger> pendingQueue,
            boolean schedulerPaused,
            long lastModifiedMs,
            @Nullable String storeWarning) {
        /** Creates an immutable view of the loaded schedule state. */
        LoadResult {
            pipelines = Collections.unmodifiableMap(new LinkedHashMap<>(pipelines));
            pendingQueue = List.copyOf(pendingQueue);
        }
    }

    private DashboardScheduleStore() {
        throw new IllegalStateException("Utility class");
    }

    static boolean hasDiskChanged(Path storeFile, long lastLoadedMtimeMs) {
        if (!Files.isRegularFile(storeFile)) {
            return lastLoadedMtimeMs > 0L;
        }
        try {
            return Files.getLastModifiedTime(storeFile).toMillis() != lastLoadedMtimeMs;
        } catch (IOException e) {
            return false;
        }
    }

    /**
     * Loads schedule definitions and pending queue from {@code storeFile}, quarantining
     * unreadable or malformed JSON files instead of crashing.
     *
     * @param storeFile path to {@code schedules.json}
     * @param safeId    allowed pipeline ID pattern
     * @return load outcome including optional quarantine warning
     */
    static LoadResult load(Path storeFile, Pattern safeId) {
        Map<String, Map<String, Object>> loadedPipelines = new LinkedHashMap<>();
        List<PendingTrigger> loadedQueue = new ArrayList<>();
        if (!Files.isRegularFile(storeFile)) {
            return new LoadResult(loadedPipelines, loadedQueue, false, -1L, null);
        }
        try {
            String raw = Files.readString(storeFile, StandardCharsets.UTF_8);
            Map<String, Object> root = DashboardJson.parseObject(raw);
            boolean paused = DashboardJson.bool(root, "schedulerPaused", false);
            loadPipelineEntries(root.get("pipelines"), safeId, loadedPipelines);
            loadQueueEntries(root.get("pendingQueue"), loadedPipelines, loadedQueue);
            long mtime = Files.getLastModifiedTime(storeFile).toMillis();
            return new LoadResult(loadedPipelines, loadedQueue, paused, mtime, null);
        } catch (Exception e) {
            String warning = quarantineCorruptStore(storeFile, e);
            return new LoadResult(new LinkedHashMap<>(), new ArrayList<>(), false, -1L, warning);
        }
    }

    private static void loadPipelineEntries(
            @Nullable Object rawList, Pattern safeId, Map<String, Map<String, Object>> out) {
        if (!(rawList instanceof List<?> list)) {
            return;
        }
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> rec = DashboardJson.asObjectMap(m);
            String id = DashboardJson.str(rec, "id", "");
            if (!id.isEmpty() && safeId.matcher(id).matches()) {
                out.put(id, rec);
            }
        }
    }

    private static void loadQueueEntries(
            @Nullable Object rawList,
            Map<String, Map<String, Object>> pipelines,
            List<PendingTrigger> out) {
        if (!(rawList instanceof List<?> qList)) {
            return;
        }
        for (Object qItem : qList) {
            if (!(qItem instanceof Map<?, ?> qm)) {
                continue;
            }
            Map<String, Object> qMap = DashboardJson.asObjectMap(qm);
            String pid = DashboardJson.str(qMap, "pipelineId", "").trim();
            String trig = DashboardJson.str(qMap, "trigger", "scheduled").trim();
            long ts = DashboardJson.longVal(qMap.get("enqueuedEpochMs"), System.currentTimeMillis());
            if (!pid.isEmpty() && pipelines.containsKey(pid)) {
                out.add(new PendingTrigger(pid, trig.isEmpty() ? "scheduled" : trig, ts));
            }
        }
    }

    private static String quarantineCorruptStore(Path storeFile, Exception err) {
        try {
            Path quarantine = storeFile.resolveSibling("schedules.corrupt-" + System.currentTimeMillis() + ".json");
            Files.move(storeFile, quarantine, StandardCopyOption.REPLACE_EXISTING);
            return "Recovered from unreadable schedules.json (quarantined to "
                    + quarantine.getFileName() + "): " + err.getMessage();
        } catch (IOException moveErr) {
            return "Failed reading schedules.json: " + err.getMessage();
        }
    }

    static long save(
            Path storeFile,
            Map<String, Map<String, Object>> pipelines,
            @Nullable List<PendingTrigger> pendingQueue,
            boolean schedulerPaused) throws IOException {
        Path parent = storeFile.toAbsolutePath().getParent();
        if (parent == null) {
            throw new IOException("Schedule store path has no parent directory: " + storeFile);
        }
        Files.createDirectories(parent);
        List<Map<String, Object>> qOut = new ArrayList<>();
        if (pendingQueue != null) {
            for (PendingTrigger pt : pendingQueue) {
                Map<String, Object> row = new LinkedHashMap<>();
                row.put("pipelineId", pt.pipelineId());
                row.put("trigger", pt.trigger());
                row.put("enqueuedEpochMs", pt.enqueuedEpochMs());
                qOut.add(row);
            }
        }
        Map<String, Object> root = new LinkedHashMap<>();
        root.put("version", 1);
        root.put("updatedAt", Instant.now().toString());
        root.put("schedulerPaused", schedulerPaused);
        root.put("pipelines", new ArrayList<>(pipelines.values()));
        root.put("pendingQueue", qOut);
        String json = DashboardJson.stringify(root);

        Path tmp = Files.createTempFile(parent, "schedules-", ".tmp");
        try {
            Files.writeString(tmp, json, StandardCharsets.UTF_8);
            moveAtomicOrReplace(tmp, storeFile);
        } finally {
            Files.deleteIfExists(tmp);
        }
        try {
            return Files.getLastModifiedTime(storeFile).toMillis();
        } catch (IOException e) {
            return System.currentTimeMillis();
        }
    }

    private static void moveAtomicOrReplace(Path tmp, Path dest) throws IOException {
        try {
            Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        } catch (AtomicMoveNotSupportedException ignored) {
            Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    static @Nullable Path writeRunDigest(
            Path repoRoot, String pipelineId, @Nullable String pipelineName, Map<String, Object> histEntry) {
        if (pipelineId.isBlank()) {
            return null;
        }
        try {
            Path dir = repoRoot.resolve("target/scheduled-reports").normalize();
            Files.createDirectories(dir);
            String cleanId = pipelineId.replaceAll("[^A-Za-z0-9_-]", "");
            if (cleanId.isEmpty()) {
                cleanId = "pipeline";
            }
            Path out = dir.resolve(cleanId + "-latest.md");
            Files.writeString(out, renderDigestMarkdown(cleanId, pipelineName, histEntry), StandardCharsets.UTF_8);
            return out;
        } catch (IOException e) {
            return null;
        }
    }

    private static String renderDigestMarkdown(
            String cleanId, @Nullable String pipelineName, Map<String, Object> histEntry) {
        Map<String, Object> sum = DashboardJson.asObjectMap(histEntry.get("summary"));
        StringBuilder md = new StringBuilder();
        md.append("# Scheduled Pipeline Digest: ")
                .append(pipelineName == null ? cleanId : pipelineName).append('\n');
        md.append("- **Pipeline ID:** `").append(cleanId).append("`\n");
        md.append("- **Run:** #").append(histEntry.getOrDefault("runNumber", "?"))
                .append(" | **Trigger:** `").append(histEntry.getOrDefault("trigger", "scheduled"))
                .append("` | **Status:** **")
                .append(String.valueOf(histEntry.getOrDefault("status", "unknown")).toUpperCase(Locale.ROOT))
                .append("**\n");
        md.append("- **Started:** ").append(histEntry.getOrDefault("startedAt", ""))
                .append(" | **Duration:** ").append(histEntry.getOrDefault("durationSec", 0)).append("s\n");
        md.append("- **Summary:** total=").append(DashboardJson.intVal(sum.get("total"), 0))
                .append(", passed=").append(DashboardJson.intVal(sum.get("passed"), 0))
                .append(", failed=").append(DashboardJson.intVal(sum.get("failed"), 0))
                .append(", broken=").append(DashboardJson.intVal(sum.get("broken"), 0))
                .append(", skipped=").append(DashboardJson.intVal(sum.get("skipped"), 0)).append("\n\n");
        appendStageTable(md, histEntry.get("stages"));
        appendArchiveList(md, histEntry.get("archiveFolders"));
        return md.toString();
    }

    private static void appendStageTable(StringBuilder md, @Nullable Object rawStages) {
        md.append("## Stages\n\n| Stage | Status | Duration (s) |\n| --- | --- | ---: |\n");
        if (!(rawStages instanceof List<?> list)) {
            return;
        }
        for (Object sObj : list) {
            if (sObj instanceof Map<?, ?> sm) {
                md.append("| ").append(sm.get("name"))
                        .append(" | ").append(sm.get("status"))
                        .append(" | ").append(sm.get("durationSec")).append(" |\n");
            }
        }
    }

    private static void appendArchiveList(StringBuilder md, @Nullable Object rawArchives) {
        if (!(rawArchives instanceof List<?> archs) || archs.isEmpty()) {
            return;
        }
        md.append("\n## Archive Folders\n");
        for (Object a : archs) {
            md.append("- `target/run-archive/").append(a).append("/`\n");
        }
    }

    static Map<String, Object> readRunDigest(Path repoRoot, @Nullable String pipelineId) throws IOException {
        if (pipelineId == null || pipelineId.isBlank() || !SAFE_DIGEST_ID.matcher(pipelineId.trim()).matches()) {
            throw new IllegalArgumentException("Invalid pipeline id for digest lookup");
        }
        String cleanId = pipelineId.trim();
        Path reportsDir = repoRoot.toAbsolutePath().normalize().resolve("target/scheduled-reports").normalize();
        Path target = reportsDir.resolve(cleanId + "-latest.md").normalize();
        if (!target.startsWith(reportsDir)) {
            throw new SecurityException("Digest path traversal rejected");
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("pipelineId", cleanId);
        out.put("fileName", cleanId + "-latest.md");
        out.put("path", "target/scheduled-reports/" + cleanId + "-latest.md");
        if (!Files.isRegularFile(target) || Files.isSymbolicLink(target)) {
            out.put("exists", false);
            out.put("content", "");
            out.put("updatedAt", "");
            return out;
        }
        Path realReports = reportsDir.toRealPath();
        Path realTarget = target.toRealPath();
        if (!realTarget.startsWith(realReports)) {
            throw new SecurityException("Digest symlink escape rejected");
        }
        out.put("exists", true);
        out.put("content", Files.readString(realTarget, StandardCharsets.UTF_8));
        out.put("updatedAt", Instant.ofEpochMilli(Files.getLastModifiedTime(realTarget).toMillis()).toString());
        return out;
    }
}
