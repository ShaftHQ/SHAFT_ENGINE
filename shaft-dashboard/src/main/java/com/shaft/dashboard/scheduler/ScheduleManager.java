package com.shaft.dashboard.scheduler;

import com.shaft.dashboard.ci.CiExporter.ExportRequest;
import com.shaft.dashboard.ci.CiExporters;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.ScheduleStore.PendingTrigger;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.setup.SetupManager;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Path;
import java.time.Instant;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Pure-JDK scheduled CI/CD pipeline engine for {@link TestRunner}.
 * Persists schedules and FIFO pending queue state to {@code .shaft-dashboard/schedules.json},
 * evaluates cron/interval triggers, tracks 4-stage pipeline history, and exports OS-native schedules.
 */
public final class ScheduleManager {

    private static final Pattern SAFE_ID = Pattern.compile("^[A-Za-z0-9_-]{1,64}$");
    private static final Pattern HHMM = Pattern.compile("^([01]?\\d|2[0-3]):([0-5]\\d)$");
    private static final Set<String> VALID_MODES = Set.of("nightly", "weekly", "interval", "cron");
    private static final List<String> VALID_DAYS = List.of("MON", "TUE", "WED", "THU", "FRI", "SAT", "SUN");
    private static final int MAX_HISTORY_PER_PIPELINE = 15;
    private static final int MAX_GLOBAL_ACTIVITY = 40;
    private static final int MAX_QUEUE_SIZE = 20;
    private static final long TICK_SECONDS = 15L;
    private static final DateTimeFormatter READABLE_DT = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm z");

    private final Path repoRoot;
    private final Path storeFile;
    private final TestRunner testRunner;
    private final DashboardProcessStreamer streamer;
    private final ZoneId zoneId;
    private final ScheduleEngine engine;

    private final Object lock = new Object();
    private final Map<String, Map<String, Object>> pipelines = new LinkedHashMap<>();
    private final Deque<PendingTrigger> pendingQueue = new ArrayDeque<>();
    private final Map<String, String> lastFiredMinuteKey = new ConcurrentHashMap<>();
    private final AtomicBoolean tickRunning = new AtomicBoolean(false);
    private final AtomicBoolean listenerAttached = new AtomicBoolean(false);
    private volatile boolean stopped;
    private volatile @Nullable ScheduledExecutorService scheduler;
    private volatile @Nullable ScheduledFuture<?> tickTask;
    private volatile @Nullable String storeWarning;
    private boolean schedulerPaused;
    private long lastLoadedMtimeMs = -1L;
    private final Consumer<DashboardProcessStreamer.LogEntry> streamerListener;

    /** Creates a schedule manager using the system default time zone. */
    public ScheduleManager(
            Path repoRoot,
            TestRunner testRunner,
            DashboardProcessStreamer streamer,
            ResultInspector resultInspector) {
        this(repoRoot, testRunner, streamer, resultInspector, ZoneId.systemDefault());
    }

    /** Creates a schedule manager using an explicit {@link ZoneId}. */
    public ScheduleManager(
            Path repoRoot,
            TestRunner testRunner,
            DashboardProcessStreamer streamer,
            ResultInspector resultInspector,
            ZoneId zoneId) {
        this(repoRoot, testRunner, streamer, resultInspector, zoneId, null);
    }

    /** Creates a schedule manager with explicit {@link ZoneId} and optional {@link SetupManager}. */
    public ScheduleManager(
            Path repoRoot,
            TestRunner testRunner,
            DashboardProcessStreamer streamer,
            ResultInspector resultInspector,
            ZoneId zoneId,
            @Nullable SetupManager setupManager) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.storeFile = this.repoRoot.resolve(".shaft-dashboard/schedules.json");
        this.testRunner = testRunner;
        this.streamer = streamer;
        this.zoneId = zoneId;
        this.engine = new ScheduleEngine(this.repoRoot, testRunner, streamer, resultInspector, setupManager);
        this.streamerListener = this::onLogEvent;
        loadLocked();
    }

    /** Starts the background 15-second schedule evaluation loop. */
    public void start() {
        synchronized (lock) {
            if (scheduler != null) {
                return;
            }
            stopped = false;
            if (listenerAttached.compareAndSet(false, true)) {
                streamer.addListener(streamerListener);
            }
            scheduler = Executors.newSingleThreadScheduledExecutor(r -> {
                Thread t = new Thread(r, "shaft-dash-scheduler");
                t.setDaemon(true);
                return t;
            });
            tickTask = scheduler.scheduleAtFixedRate(this::safeTick, TICK_SECONDS, TICK_SECONDS, TimeUnit.SECONDS);
        }
    }

    /** Stops the background scheduler and unregisters listeners. */
    public void stop() {
        ScheduledExecutorService exec;
        ScheduledFuture<?> task;
        synchronized (lock) {
            stopped = true;
            task = tickTask;
            tickTask = null;
            exec = scheduler;
            scheduler = null;
        }
        if (task != null) {
            task.cancel(false);
        }
        if (listenerAttached.compareAndSet(true, false)) {
            streamer.removeListener(streamerListener);
        }
        if (exec != null) {
            exec.shutdownNow();
        }
    }

    /** Lists all configured schedules, summary metrics, queued pipelines, and recent activity. */
    public Map<String, Object> listSchedules() {
        ZonedDateTime now = ZonedDateTime.now(zoneId);
        List<Map<String, Object>> items = new ArrayList<>();
        List<Map<String, Object>> activity = new ArrayList<>();
        synchronized (lock) {
            syncFromDiskLocked();
            for (Map<String, Object> raw : pipelines.values()) {
                Map<String, Object> enriched = enrichPipelineView(raw, now);
                items.add(enriched);
                collectPipelineActivity(enriched, activity);
            }
        }
        activity.sort((a, b) -> String.valueOf(b.getOrDefault("startedAt", ""))
                .compareTo(String.valueOf(a.getOrDefault("startedAt", ""))));
        if (activity.size() > MAX_GLOBAL_ACTIVITY) {
            activity = new ArrayList<>(activity.subList(0, MAX_GLOBAL_ACTIVITY));
        }

        List<Map<String, Object>> queuedViews = snapshotQueuedViews();
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("summary", buildSummaryMetrics(items, queuedViews));
        out.put("pipelines", items);
        out.put("queuedPipelines", queuedViews);
        out.put("recentActivity", activity);
        return out;
    }

    private static void collectPipelineActivity(Map<String, Object> enriched, List<Map<String, Object>> activity) {
        if (!(enriched.get("history") instanceof List<?> hist)) {
            return;
        }
        Map<String, String> runCfg = DashboardJson.asStringMap(enriched.get("runConfig"));
        for (Object hObj : hist) {
            if (hObj instanceof Map<?, ?> hm) {
                Map<String, Object> act = DashboardJson.asObjectMap(hm);
                act.put("pipelineId", enriched.get("id"));
                act.put("pipelineName", enriched.get("name"));
                act.put("testScope", runCfg.getOrDefault("testScope", "all"));
                act.put("targetPlatform", runCfg.getOrDefault("targetPlatform", "web"));
                activity.add(act);
            }
        }
    }

    private Map<String, Object> buildSummaryMetrics(
            List<Map<String, Object>> items, List<Map<String, Object>> queuedViews) {
        int enabledCount = 0;
        String soonestNextAt = null;
        long soonestEpoch = Long.MAX_VALUE;
        int healthSum = 0;
        int healthN = 0;
        int totalRecordedRuns = 0;

        for (Map<String, Object> item : items) {
            if (Boolean.TRUE.equals(item.get("enabled"))) {
                enabledCount++;
                String nAt = DashboardJson.str(item, "nextRunAt", "");
                long ms = parseInstantQuiet(nAt);
                if (ms > 0 && ms < soonestEpoch) {
                    soonestEpoch = ms;
                    soonestNextAt = nAt;
                }
            }
            int health = DashboardJson.intVal(item.get("healthScore"), -1);
            if (health >= 0) {
                healthSum += health;
                healthN++;
            }
            if (item.get("history") instanceof List<?> hist) {
                totalRecordedRuns += hist.size();
            }
        }

        Map<String, Object> summary = new LinkedHashMap<>();
        summary.put("totalPipelines", items.size());
        summary.put("enabledPipelines", enabledCount);
        summary.put("activeRuns", engine.activeRunCount());
        summary.put("queuedCount", queuedViews.size());
        summary.put("nextRunAt", soonestNextAt);
        summary.put("avgHealthScore", healthN > 0 ? Math.round((float) healthSum / healthN) : -1);
        summary.put("totalRecordedRuns", totalRecordedRuns);
        summary.put("schedulerRunning", scheduler != null);
        summary.put("schedulerPaused", schedulerPaused);
        summary.put("timezone", zoneId.getId());
        if (storeWarning != null && !storeWarning.isBlank()) {
            summary.put("storeWarning", storeWarning);
        }
        return summary;
    }

    private static long parseInstantQuiet(String iso) {
        if (iso.isEmpty()) {
            return -1L;
        }
        try {
            return Instant.parse(iso).toEpochMilli();
        } catch (RuntimeException e) {
            return -1L;
        }
    }

    /** Creates or updates a scheduled pipeline after validating cron syntax and run config. */
    public Map<String, Object> upsertSchedule(@Nullable Map<String, Object> body) throws IOException {
        if (body == null) {
            throw new IllegalArgumentException("Schedule payload cannot be empty");
        }
        String name = validatePipelineName(DashboardJson.str(body, "name", "").trim());
        String scheduleType = validateMode(DashboardJson.str(body, "scheduleType", "nightly"));
        String timeOfDay = normalizeTimeOfDay(DashboardJson.str(body, "timeOfDay", "02:00"));
        List<String> daysOfWeek = normalizeDays(body.get("daysOfWeek"));
        int intervalMinutes = DashboardJson.intVal(body.get("intervalMinutes"), 360);
        String cronInput = DashboardJson.str(body, "cronExpression", "").trim();
        validateScheduleTiming(scheduleType, daysOfWeek, intervalMinutes, cronInput);

        Map<String, Object> runConfig = sanitizeRunConfig(DashboardJson.asObjectMap(body.get("runConfig")));
        validateRunConfigPreview(runConfig);

        String resolvedId = resolveOrGenerateId(DashboardJson.str(body, "id", "").trim(), name);
        Map<String, Object> savedView = persistPipelineRecord(
                resolvedId, name, body, scheduleType, timeOfDay, daysOfWeek, intervalMinutes, cronInput, runConfig);
        return Map.of("saved", true, "pipeline", savedView);
    }

    private static String validatePipelineName(String name) {
        if (name.isEmpty()) {
            throw new IllegalArgumentException("Pipeline name is required");
        }
        if (name.length() > 80) {
            throw new IllegalArgumentException("Pipeline name must be <= 80 characters");
        }
        return name;
    }

    private static String validateMode(String raw) {
        String mode = raw.trim().toLowerCase(Locale.ROOT);
        if (!VALID_MODES.contains(mode)) {
            throw new IllegalArgumentException("Invalid scheduleType: " + mode);
        }
        return mode;
    }

    private static void validateScheduleTiming(
            String mode, List<String> daysOfWeek, int intervalMinutes, String cronInput) {
        if ("weekly".equals(mode) && daysOfWeek.isEmpty()) {
            throw new IllegalArgumentException("Weekly schedules require at least one day of the week");
        }
        if ("interval".equals(mode) && (intervalMinutes < 5 || intervalMinutes > 10080)) {
            throw new IllegalArgumentException("intervalMinutes must be between 5 and 10080");
        }
        if ("cron".equals(mode)) {
            CronExpression.parse(cronInput);
        }
    }

    private void validateRunConfigPreview(Map<String, Object> runConfig) {
        boolean batchMode = Boolean.TRUE.equals(runConfig.get("batchMode"));
        Map<String, Object> previewPlan = batchMode ? testRunner.previewBatch(runConfig) : testRunner.preview(runConfig);
        if (!Boolean.TRUE.equals(previewPlan.get("suiteValid"))) {
            throw new IllegalArgumentException("Suite configuration is invalid: " + previewPlan.get("warnings"));
        }
    }

    private String resolveOrGenerateId(String rawId, String name) {
        if (rawId.isEmpty()) {
            return generateUniqueId(name);
        }
        if (!SAFE_ID.matcher(rawId).matches()) {
            throw new IllegalArgumentException("Unsafe pipeline id (only letters, digits, _ and - allowed)");
        }
        return rawId;
    }

    private Map<String, Object> persistPipelineRecord(
            String resolvedId,
            String name,
            Map<String, Object> body,
            String scheduleType,
            String timeOfDay,
            List<String> daysOfWeek,
            int intervalMinutes,
            String cronInput,
            Map<String, Object> runConfig) throws IOException {
        String nowIso = Instant.now().toString();
        int autoPruneKeep = DashboardRunValidator.normalizeAutoPruneKeep(body.get("autoPruneKeep"));
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> existing = pipelines.get(resolvedId);
            String createdAt = existing != null ? DashboardJson.str(existing, "createdAt", nowIso) : nowIso;
            List<Object> history = existing != null && existing.get("history") instanceof List<?> h
                    ? new ArrayList<>(h)
                    : new ArrayList<>();
            int runCounter = existing != null ? DashboardJson.intVal(existing.get("runCounter"), history.size()) : 0;
            long lastSched = existing != null ? DashboardJson.longVal(existing.get("lastScheduledEpochMs"), 0L) : 0L;
            if ("interval".equals(scheduleType) && lastSched == 0L) {
                lastSched = System.currentTimeMillis();
            }

            Map<String, Object> record = new LinkedHashMap<>();
            record.put("id", resolvedId);
            record.put("name", name);
            record.put("description", DashboardJson.str(body, "description", "").trim());
            record.put("enabled", DashboardJson.bool(body, "enabled", true));
            record.put("scheduleType", scheduleType);
            record.put("timeOfDay", timeOfDay);
            record.put("daysOfWeek", daysOfWeek);
            record.put("intervalMinutes", intervalMinutes);
            record.put("cronExpression", "cron".equals(scheduleType)
                    ? cronInput
                    : deriveCronString(scheduleType, timeOfDay, daysOfWeek));
            record.put("autoAllure", DashboardJson.bool(body, "autoAllure", true));
            record.put("autoPrepareDevice", DashboardJson.bool(body, "autoPrepareDevice", false));
            record.put("autoPruneKeep", autoPruneKeep);
            record.put("runConfig", runConfig);
            record.put("createdAt", createdAt);
            record.put("updatedAt", nowIso);
            record.put("runCounter", runCounter);
            record.put("lastScheduledEpochMs", lastSched);
            record.put("history", history);

            pipelines.put(resolvedId, record);
            saveLocked();
            return enrichPipelineView(record, ZonedDateTime.now(zoneId));
        }
    }

    /** Enables or pauses a pipeline. */
    public Map<String, Object> toggleSchedule(@Nullable String id, boolean enabled) throws IOException {
        String cleanId = requireId(id);
        if (!enabled) {
            removeFromQueue(cleanId);
        }
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> record = requirePipelineLocked(cleanId);
            record.put("enabled", enabled);
            record.put("updatedAt", Instant.now().toString());
            saveLocked();
            return Map.of("updated", true, "pipeline", enrichPipelineView(record, ZonedDateTime.now(zoneId)));
        }
    }

    /** Deletes a pipeline definition. */
    public Map<String, Object> deleteSchedule(@Nullable String id) throws IOException {
        String cleanId = requireId(id);
        removeFromQueue(cleanId);
        synchronized (lock) {
            syncFromDiskLocked();
            if (pipelines.remove(cleanId) == null) {
                throw new IllegalArgumentException("Pipeline schedule not found: " + cleanId);
            }
            saveLocked();
        }
        lastFiredMinuteKey.remove(cleanId);
        return Map.of("deleted", true, "id", cleanId);
    }

    /** Clones a pipeline into a paused copy with empty run history. */
    public Map<String, Object> cloneSchedule(@Nullable String id) throws IOException {
        String cleanId = requireId(id);
        Map<String, Object> copyPayload;
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> orig = requirePipelineLocked(cleanId);
            String clonedName = DashboardJson.str(orig, "name", cleanId) + " (Copy)";
            if (clonedName.length() > 80) {
                clonedName = clonedName.substring(0, 80);
            }
            copyPayload = new LinkedHashMap<>(orig);
            copyPayload.remove("id");
            copyPayload.put("name", clonedName);
            copyPayload.put("enabled", false);
            copyPayload.put("history", List.of());
            copyPayload.put("runCounter", 0);
            copyPayload.put("lastScheduledEpochMs", 0L);
        }
        Map<String, Object> saved = upsertSchedule(copyPayload);
        Object pipelineObj = saved.get("pipeline");
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("cloned", true);
        out.put("sourceId", cleanId);
        out.put("pipeline", pipelineObj);
        return out;
    }

    /** Clears recorded run history for a pipeline. */
    public Map<String, Object> clearHistory(@Nullable String id) throws IOException {
        String cleanId = requireId(id);
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> record = requirePipelineLocked(cleanId);
            record.put("history", new ArrayList<>());
            record.put("runCounter", 0);
            record.put("updatedAt", Instant.now().toString());
            saveLocked();
            return Map.of("cleared", true, "pipeline", enrichPipelineView(record, ZonedDateTime.now(zoneId)));
        }
    }

    /** Previews cron syntax and upcoming 5 fire timestamps without saving. */
    public Map<String, Object> previewSchedule(@Nullable Map<String, Object> body) {
        if (body == null) {
            throw new IllegalArgumentException("Preview payload cannot be empty");
        }
        String mode = validateMode(DashboardJson.str(body, "scheduleType", "nightly"));
        String timeOfDay = normalizeTimeOfDay(DashboardJson.str(body, "timeOfDay", "02:00"));
        List<String> daysOfWeek = normalizeDays(body.get("daysOfWeek"));
        int intervalMinutes = DashboardJson.intVal(body.get("intervalMinutes"), 360);
        String cronInput = DashboardJson.str(body, "cronExpression", "").trim();
        validateScheduleTiming(mode, daysOfWeek, intervalMinutes, cronInput);

        Map<String, Object> tmp = new LinkedHashMap<>();
        tmp.put("scheduleType", mode);
        tmp.put("timeOfDay", timeOfDay);
        tmp.put("daysOfWeek", daysOfWeek);
        tmp.put("intervalMinutes", intervalMinutes);
        tmp.put("cronExpression", cronInput);
        tmp.put("enabled", true);
        String effectiveCron = resolveEffectiveCron(tmp);

        ZonedDateTime now = ZonedDateTime.now(zoneId);
        List<String> nextFive = new ArrayList<>();
        String nextRunAt = computePreviewRuns(mode, effectiveCron, intervalMinutes, now, nextFive);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("valid", true);
        out.put("scheduleType", mode);
        out.put("effectiveCron", effectiveCron);
        out.put("scheduleDescription", describeSchedule(mode, effectiveCron, intervalMinutes));
        out.put("nextRunAt", nextRunAt);
        out.put("nextRuns", nextFive);
        out.put("timezone", zoneId.getId());
        return out;
    }

    private static @Nullable String computePreviewRuns(
            String mode, String effectiveCron, int intervalMinutes, ZonedDateTime now, List<String> out) {
        String nextRunAt = null;
        if ("interval".equals(mode)) {
            ZonedDateTime cursor = now;
            for (int i = 0; i < 5; i++) {
                cursor = cursor.plusMinutes(intervalMinutes);
                if (i == 0) {
                    nextRunAt = cursor.toInstant().toString();
                }
                out.add(cursor.format(READABLE_DT));
            }
            return nextRunAt;
        }
        List<ZonedDateTime> slots = CronExpression.parse(effectiveCron).nextN(now, 5);
        if (!slots.isEmpty()) {
            nextRunAt = slots.get(0).toInstant().toString();
            slots.forEach(dt -> out.add(dt.format(READABLE_DT)));
        }
        return nextRunAt;
    }

    /** Sets global maintenance pause mode (persisted in {@code .shaft-dashboard/schedules.json}). */
    public Map<String, Object> setSchedulerPaused(boolean paused) throws IOException {
        synchronized (lock) {
            syncFromDiskLocked();
            this.schedulerPaused = paused;
            saveLocked();
        }
        streamer.logSystem(paused
                ? "Scheduler maintenance mode ENABLED: automatic triggers paused."
                : "Scheduler maintenance mode DISABLED: automatic triggers resumed.");
        return Map.of("ok", true, "schedulerPaused", paused);
    }

    /** Runs an offline dry-run preflight for saved pipeline {@code id}. */
    public Map<String, Object> preflightPipeline(@Nullable String id) {
        String cleanId = requireId(id);
        Map<String, Object> snapshot;
        synchronized (lock) {
            syncFromDiskLocked();
            snapshot = new LinkedHashMap<>(requirePipelineLocked(cleanId));
        }
        return engine.preflightPipeline(cleanId, snapshot);
    }

    /** Exports portable pipeline definitions without execution history. */
    public Map<String, Object> exportBundle() {
        List<Map<String, Object>> defs = new ArrayList<>();
        synchronized (lock) {
            syncFromDiskLocked();
            for (Map<String, Object> raw : pipelines.values()) {
                Map<String, Object> def = new LinkedHashMap<>();
                def.put("id", raw.get("id"));
                def.put("name", raw.get("name"));
                def.put("description", raw.getOrDefault("description", ""));
                def.put("enabled", Boolean.TRUE.equals(raw.get("enabled")));
                def.put("scheduleType", raw.getOrDefault("scheduleType", "nightly"));
                def.put("timeOfDay", raw.getOrDefault("timeOfDay", "02:00"));
                def.put("daysOfWeek", normalizeDays(raw.get("daysOfWeek")));
                def.put("intervalMinutes", DashboardJson.intVal(raw.get("intervalMinutes"), 360));
                def.put("cronExpression", raw.getOrDefault("cronExpression", "0 2 * * *"));
                def.put("autoAllure", DashboardJson.bool(raw, "autoAllure", true));
                def.put("autoPrepareDevice", DashboardJson.bool(raw, "autoPrepareDevice", false));
                def.put("autoPruneKeep", DashboardJson.intVal(raw.get("autoPruneKeep"), 0));
                def.put("runConfig", DashboardJson.asObjectMap(raw.get("runConfig")));
                defs.add(def);
            }
        }
        Map<String, Object> bundle = new LinkedHashMap<>();
        bundle.put("version", 1);
        bundle.put("exportedAt", Instant.now().toString());
        bundle.put("timezone", zoneId.getId());
        bundle.put("pipelines", defs);
        return bundle;
    }

    /** Imports up to 50 pipeline definitions after validating each one. */
    public Map<String, Object> importBundle(@Nullable Map<String, Object> body) throws IOException {
        if (body == null || !(body.get("pipelines") instanceof List<?> rawList) || rawList.isEmpty()) {
            throw new IllegalArgumentException("Import payload must contain a non-empty 'pipelines' array");
        }
        if (rawList.size() > 50) {
            throw new IllegalArgumentException("Cannot import more than 50 pipelines at once");
        }
        boolean overwrite = DashboardJson.bool(body, "overwrite", false);
        List<Object> imported = new ArrayList<>();
        for (Object item : rawList) {
            if (!(item instanceof Map<?, ?> m)) {
                throw new IllegalArgumentException("Each imported pipeline must be a JSON object");
            }
            Map<String, Object> entry = DashboardJson.asObjectMap(m);
            String candidateId = DashboardJson.str(entry, "id", "").trim();
            synchronized (lock) {
                syncFromDiskLocked();
                if (!overwrite && !candidateId.isEmpty() && pipelines.containsKey(candidateId)) {
                    entry.remove("id");
                }
            }
            imported.add(upsertSchedule(entry).get("pipeline"));
        }
        return Map.of("imported", true, "importedCount", imported.size(), "pipelines", imported);
    }

    /** Executes pipeline {@code id} synchronously (used by CLI {@code --run-schedule <id>}). */
    public int runScheduleBlocking(@Nullable String id) throws InterruptedException {
        String cleanId = requireId(id);
        boolean attachedHere = listenerAttached.compareAndSet(false, true);
        if (attachedHere) {
            streamer.addListener(streamerListener);
        }
        CountDownLatch done = new CountDownLatch(1);
        AtomicReference<String> targetTaskId = new AtomicReference<>("");
        AtomicReference<String> finalTaskStatus = new AtomicReference<>("failed");
        Map<String, String> completedStatuses = new ConcurrentHashMap<>();
        Consumer<DashboardProcessStreamer.LogEntry> cliListener = entry ->
                handleBlockingLogEntry(entry, targetTaskId, completedStatuses, finalTaskStatus, done);
        streamer.addListener(cliListener);
        try {
            Map<String, Object> launched = launchPipeline(cleanId, "cli");
            String tid = DashboardJson.str(launched, "taskId", "");
            return awaitBlockingTaskCompletion(tid, targetTaskId, completedStatuses, finalTaskStatus, done);
        } finally {
            detachBlockingListeners(cliListener, attachedHere);
        }
    }

    private static void handleBlockingLogEntry(
            DashboardProcessStreamer.LogEntry entry,
            AtomicReference<String> targetTaskId,
            Map<String, String> completedStatuses,
            AtomicReference<String> finalTaskStatus,
            CountDownLatch done) {
        String endedId = entry.taskId();
        if (!"end".equals(entry.eventType()) || endedId == null) {
            return;
        }
        String status = entry.taskStatus();
        String safeStatus = status == null ? "failed" : status;
        completedStatuses.put(endedId, safeStatus);
        if (endedId.equals(targetTaskId.get())) {
            finalTaskStatus.set(safeStatus);
            done.countDown();
        }
    }

    private static int awaitBlockingTaskCompletion(
            String tid,
            AtomicReference<String> targetTaskId,
            Map<String, String> completedStatuses,
            AtomicReference<String> finalTaskStatus,
            CountDownLatch done) throws InterruptedException {
        if (tid.isEmpty()) {
            return 1;
        }
        targetTaskId.set(tid);
        String earlyStatus = completedStatuses.get(tid);
        if (earlyStatus != null) {
            finalTaskStatus.set(earlyStatus);
            done.countDown();
        }
        if (!done.await(6, TimeUnit.HOURS)) {
            return 1;
        }
        return "succeeded".equalsIgnoreCase(finalTaskStatus.get()) ? 0 : 1;
    }

    private void detachBlockingListeners(
            Consumer<DashboardProcessStreamer.LogEntry> cliListener, boolean attachedHere) {
        streamer.removeListener(cliListener);
        if (attachedHere && listenerAttached.compareAndSet(true, false)) {
            streamer.removeListener(streamerListener);
        }
    }

    /** Manually triggers pipeline {@code id} immediately or places it onto the FIFO pending queue. */
    public Map<String, Object> triggerNow(@Nullable String id) {
        String cleanId = requireId(id);
        if (streamer.hasRunningTestTask()) {
            synchronized (lock) {
                syncFromDiskLocked();
                requirePipelineLocked(cleanId);
            }
            int pos = enqueuePending(cleanId, "manual");
            return Map.of(
                    "triggered", true,
                    "queued", true,
                    "queuePosition", pos,
                    "pipelineId", cleanId,
                    "taskId", "",
                    "trigger", "manual",
                    "message", "Another run is active; queued pipeline '" + cleanId + "' at FIFO position #" + pos);
        }
        return launchPipeline(cleanId, "manual");
    }

    /** Removes a pipeline from the FIFO pending queue or clears the entire queue. */
    public Map<String, Object> dequeuePending(@Nullable String id, boolean clearAll) {
        synchronized (lock) {
            syncFromDiskLocked();
            int removedCount;
            if (clearAll) {
                removedCount = pendingQueue.size();
                pendingQueue.clear();
            } else {
                String cleanId = requireId(id);
                int before = pendingQueue.size();
                pendingQueue.removeIf(p -> cleanId.equals(p.pipelineId()));
                removedCount = before - pendingQueue.size();
            }
            if (removedCount > 0) {
                saveQuietLocked();
            }
            return Map.of("dequeued", true, "removedCount", removedCount, "queuedCount", pendingQueue.size());
        }
    }

    /** Reads the zero-secret Markdown run digest for pipeline {@code id}. */
    public Map<String, Object> getRunDigest(@Nullable String id) throws IOException {
        return ScheduleStore.readRunDigest(repoRoot, id);
    }

    /** Generates OS-native scheduler export definitions for pipeline {@code id}. */
    public Map<String, Object> exportOsSchedule(@Nullable String id) {
        String cleanId = requireId(id);
        Map<String, Object> copy;
        List<String> days;
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> raw = requirePipelineLocked(cleanId);
            copy = enrichPipelineView(raw, ZonedDateTime.now(zoneId));
            days = normalizeDays(copy.get("daysOfWeek"));
        }
        return OsScheduleExporter.export(repoRoot, testRunner, cleanId, copy, days);
    }

    /** Generates a syntax-valid, secret-safe CI workflow export for pipeline {@code id}. */
    public Map<String, Object> exportCiSchedule(
            @Nullable String id, @Nullable String provider, @Nullable SecretsStore secretsStore) {
        String cleanId = requireId(id);
        Map<String, Object> copy;
        List<String> days;
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> raw = requirePipelineLocked(cleanId);
            copy = enrichPipelineView(raw, ZonedDateTime.now(zoneId));
            days = normalizeDays(copy.get("daysOfWeek"));
        }
        Map<String, Object> runCfg = DashboardJson.asObjectMap(copy.get("runConfig"));
        boolean batchMode = Boolean.TRUE.equals(runCfg.get("batchMode"));
        Map<String, Object> plan = batchMode ? testRunner.previewBatch(runCfg) : testRunner.preview(runCfg);
        Set<String> secretKeys = secretsStore != null ? secretsStore.discoverSecretKeys() : Set.of();
        ExportRequest request = new ExportRequest(repoRoot, cleanId, copy, plan, days, secretKeys);
        return CiExporters.exportAndVerify(provider, request, secretsStore);
    }

    private Map<String, Object> launchPipeline(String id, String trigger) {
        Map<String, Object> snapshot;
        synchronized (lock) {
            syncFromDiskLocked();
            snapshot = new LinkedHashMap<>(requirePipelineLocked(id));
        }
        return engine.launchPipeline(id, snapshot, trigger);
    }

    void tickNow(ZonedDateTime now) {
        if (!tickRunning.compareAndSet(false, true)) {
            return;
        }
        try {
            evaluateDuePipelines(now);
        } finally {
            tickRunning.set(false);
        }
    }

    private void safeTick() {
        try {
            tickNow(ZonedDateTime.now(zoneId));
        } catch (RuntimeException e) {
            streamer.logSystem("Scheduler tick warning: " + e.getMessage());
        }
    }

    private void evaluateDuePipelines(ZonedDateTime now) {
        ZonedDateTime minuteTrunc = now.withSecond(0).withNano(0);
        String minuteKey = minuteTrunc.toInstant().toString();
        long nowMs = now.toInstant().toEpochMilli();
        List<String> dueIds = findDuePipelines(minuteTrunc, minuteKey, nowMs);
        boolean busyOrLaunched = streamer.hasRunningTestTask();
        for (String id : dueIds) {
            lastFiredMinuteKey.put(id, minuteKey);
            markScheduledEpoch(id, nowMs);
            if (busyOrLaunched) {
                int pos = enqueuePending(id, "scheduled");
                streamer.logSystem("Scheduled pipeline '" + id + "' queued at FIFO #" + pos + ".");
                continue;
            }
            try {
                launchPipeline(id, "scheduled");
                busyOrLaunched = true;
            } catch (RuntimeException e) {
                streamer.logSystem("Failed to trigger scheduled pipeline '" + id + "': " + e.getMessage());
            }
        }
    }

    private List<String> findDuePipelines(ZonedDateTime minuteTrunc, String minuteKey, long nowMs) {
        List<String> dueIds = new ArrayList<>();
        synchronized (lock) {
            syncFromDiskLocked();
            if (schedulerPaused) {
                return dueIds;
            }
            for (Map<String, Object> raw : pipelines.values()) {
                if (!Boolean.TRUE.equals(raw.get("enabled"))) {
                    continue;
                }
                String id = DashboardJson.str(raw, "id", "");
                if (id.isEmpty() || minuteKey.equals(lastFiredMinuteKey.get(id))) {
                    continue;
                }
                if (isPipelineDueLocked(raw, minuteTrunc, nowMs)) {
                    dueIds.add(id);
                }
            }
        }
        return dueIds;
    }

    private boolean isPipelineDueLocked(Map<String, Object> raw, ZonedDateTime minuteTrunc, long nowMs) {
        String mode = DashboardJson.str(raw, "scheduleType", "nightly");
        if ("interval".equals(mode)) {
            int intervalMin = DashboardJson.intVal(raw.get("intervalMinutes"), 360);
            long lastEpoch = DashboardJson.longVal(raw.get("lastScheduledEpochMs"), 0L);
            if (lastEpoch == 0L) {
                raw.put("lastScheduledEpochMs", nowMs);
                saveQuietLocked();
                return false;
            }
            return nowMs - lastEpoch >= intervalMin * 60_000L;
        }
        try {
            return CronExpression.parse(resolveEffectiveCron(raw)).matches(minuteTrunc);
        } catch (IllegalArgumentException e) {
            return false;
        }
    }

    private void markScheduledEpoch(String id, long nowMs) {
        synchronized (lock) {
            Map<String, Object> raw = pipelines.get(id);
            if (raw != null) {
                raw.put("lastScheduledEpochMs", nowMs);
                saveQuietLocked();
            }
        }
    }

    int enqueuePending(String pipelineId, String trigger) {
        synchronized (lock) {
            syncFromDiskLocked();
            if (engine.isPipelineRunning(pipelineId)) {
                return queuePositionLocked(pipelineId);
            }
            int existingPos = queuePositionLocked(pipelineId);
            if (existingPos > 0) {
                return existingPos;
            }
            if (pendingQueue.size() >= MAX_QUEUE_SIZE) {
                return pendingQueue.size();
            }
            pendingQueue.addLast(new PendingTrigger(pipelineId, trigger, System.currentTimeMillis()));
            saveQuietLocked();
            return pendingQueue.size();
        }
    }

    private void removeFromQueue(String pipelineId) {
        synchronized (lock) {
            if (pendingQueue.removeIf(p -> pipelineId.equals(p.pipelineId()))) {
                saveQuietLocked();
            }
        }
    }

    private int queuePositionLocked(String pipelineId) {
        int idx = 1;
        for (PendingTrigger pt : pendingQueue) {
            if (pipelineId.equals(pt.pipelineId())) {
                return idx;
            }
            idx++;
        }
        return 0;
    }

    private List<Map<String, Object>> snapshotQueuedViews() {
        List<Map<String, Object>> out = new ArrayList<>();
        int pos = 1;
        synchronized (lock) {
            for (PendingTrigger pt : pendingQueue) {
                Map<String, Object> raw = pipelines.get(pt.pipelineId());
                if (raw == null) {
                    continue;
                }
                Map<String, Object> row = new LinkedHashMap<>();
                row.put("pipelineId", pt.pipelineId());
                row.put("name", DashboardJson.str(raw, "name", pt.pipelineId()));
                row.put("trigger", pt.trigger());
                row.put("enqueuedAt", Instant.ofEpochMilli(pt.enqueuedEpochMs()).toString());
                row.put("position", pos++);
                out.add(row);
            }
        }
        return out;
    }

    private void drainQueueAsync() {
        if (stopped) {
            return;
        }
        Thread t = new Thread(() -> {
            if (!stopped) {
                drainNextFromQueue();
            }
        }, "shaft-dash-queue-drain");
        t.setDaemon(true);
        t.start();
    }

    void drainNextFromQueue() {
        if (stopped || streamer.hasRunningTestTask()) {
            return;
        }
        PendingTrigger next = pollNextPending();
        if (next == null) {
            return;
        }
        try {
            launchPipeline(next.pipelineId(), next.trigger());
        } catch (RuntimeException e) {
            streamer.logSystem("Failed to start queued pipeline '" + next.pipelineId() + "': " + e.getMessage());
        }
    }

    private @Nullable PendingTrigger pollNextPending() {
        synchronized (lock) {
            syncFromDiskLocked();
            PendingTrigger candidate;
            while ((candidate = pendingQueue.pollFirst()) != null) {
                if (pipelines.containsKey(candidate.pipelineId())) {
                    saveQuietLocked();
                    return candidate;
                }
            }
            return null;
        }
    }

    private void onLogEvent(DashboardProcessStreamer.LogEntry entry) {
        Map<String, Map<String, Object>> snapshot;
        synchronized (lock) {
            syncFromDiskLocked();
            snapshot = new LinkedHashMap<>(pipelines);
        }
        engine.handleLogEvent(entry, snapshot, this::recordCompletedRun, this::drainQueueAsync);
    }

    private void recordCompletedRun(String pipelineId, Map<String, Object> histEntry) {
        synchronized (lock) {
            syncFromDiskLocked();
            Map<String, Object> raw = pipelines.get(pipelineId);
            if (raw != null) {
                int num = DashboardJson.intVal(raw.get("runCounter"), 0) + 1;
                raw.put("runCounter", num);
                histEntry.put("runNumber", num);
                prependHistory(raw, histEntry);
                raw.put("updatedAt", Instant.now().toString());
                saveQuietLocked();
            }
        }
    }

    private static void prependHistory(Map<String, Object> pipeline, Map<String, Object> entry) {
        List<Object> hist = pipeline.get("history") instanceof List<?> list
                ? new ArrayList<>(list)
                : new ArrayList<>();
        hist.add(0, entry);
        if (hist.size() > MAX_HISTORY_PER_PIPELINE) {
            hist = new ArrayList<>(hist.subList(0, MAX_HISTORY_PER_PIPELINE));
        }
        pipeline.put("history", hist);
    }

    private Map<String, Object> enrichPipelineView(Map<String, Object> raw, ZonedDateTime now) {
        Map<String, Object> out = new LinkedHashMap<>(raw);
        String id = DashboardJson.str(raw, "id", "");
        String mode = DashboardJson.str(raw, "scheduleType", "nightly");
        String effectiveCron = resolveEffectiveCron(raw);
        out.put("effectiveCron", effectiveCron);

        List<String> preview = new ArrayList<>();
        String nextRunAt = Boolean.TRUE.equals(raw.get("enabled"))
                ? computeEnrichedNextRuns(raw, mode, effectiveCron, now, preview)
                : null;
        out.put("nextRunAt", nextRunAt);
        out.put("nextRunPreview", preview);
        out.put("scheduleDescription", describeSchedule(
                mode, effectiveCron, DashboardJson.intVal(raw.get("intervalMinutes"), 360)));

        String activeTid = engine.activeTaskIdFor(id);
        out.put("currentlyRunning", activeTid != null);
        out.put("activeTaskId", activeTid);
        int qPos = queuePositionLocked(id);
        out.put("queued", qPos > 0);
        out.put("queuePosition", qPos);
        out.put("healthScore", computeHealthScore(raw.get("history")));
        out.put("autoPrepareDevice", DashboardJson.bool(raw, "autoPrepareDevice", false));
        return out;
    }

    private @Nullable String computeEnrichedNextRuns(
            Map<String, Object> raw, String mode, String effectiveCron, ZonedDateTime now, List<String> preview) {
        if ("interval".equals(mode)) {
            int min = Math.max(5, DashboardJson.intVal(raw.get("intervalMinutes"), 360));
            long lastEpoch = DashboardJson.longVal(raw.get("lastScheduledEpochMs"), now.toInstant().toEpochMilli());
            ZonedDateTime candidate = ZonedDateTime.ofInstant(Instant.ofEpochMilli(lastEpoch), zoneId).plusMinutes(min);
            while (!candidate.isAfter(now)) {
                candidate = candidate.plusMinutes(min);
            }
            for (int i = 0; i < 3; i++) {
                preview.add(candidate.plusMinutes((long) i * min).format(READABLE_DT));
            }
            return candidate.toInstant().toString();
        }
        try {
            List<ZonedDateTime> nextList = CronExpression.parse(effectiveCron).nextN(now, 3);
            nextList.forEach(dt -> preview.add(dt.format(READABLE_DT)));
            return nextList.isEmpty() ? null : nextList.get(0).toInstant().toString();
        } catch (IllegalArgumentException e) {
            return null;
        }
    }

    private static String describeSchedule(String mode, String effectiveCron, int intervalMinutes) {
        if ("interval".equals(mode)) {
            int min = Math.max(5, intervalMinutes);
            return (min % 60 == 0 && min >= 60)
                    ? "Every " + (min / 60) + " hours"
                    : "Every " + min + " minutes";
        }
        try {
            return CronExpression.describe(effectiveCron);
        } catch (IllegalArgumentException e) {
            return effectiveCron;
        }
    }

    static int computeHealthScore(@Nullable Object rawHistory) {
        if (!(rawHistory instanceof List<?> list) || list.isEmpty()) {
            return -1;
        }
        int checked = 0;
        int passed = 0;
        for (Object item : list) {
            String st = extractCountableStatus(item);
            if (st == null) {
                continue;
            }
            checked++;
            if ("passed".equals(st)) {
                passed++;
            }
            if (checked >= 5) {
                break;
            }
        }
        return checked == 0 ? -1 : Math.round((passed * 100f) / checked);
    }

    private static @Nullable String extractCountableStatus(@Nullable Object item) {
        if (!(item instanceof Map<?, ?> m)) {
            return null;
        }
        String st = String.valueOf(m.get("status"));
        return ("skipped_busy".equals(st) || "stopped".equals(st)) ? null : st;
    }

    private String resolveEffectiveCron(Map<String, Object> raw) {
        String mode = DashboardJson.str(raw, "scheduleType", "nightly");
        if ("cron".equals(mode)) {
            return DashboardJson.str(raw, "cronExpression", "0 2 * * *");
        }
        if ("interval".equals(mode)) {
            int min = Math.max(5, DashboardJson.intVal(raw.get("intervalMinutes"), 360));
            return min < 60 ? "*/" + min + " * * * *" : "0 */" + Math.max(1, min / 60) + " * * *";
        }
        String time = normalizeTimeOfDay(DashboardJson.str(raw, "timeOfDay", "02:00"));
        List<String> days = normalizeDays(raw.get("daysOfWeek"));
        return deriveCronString(mode, time, days);
    }

    private static String deriveCronString(String mode, String timeOfDay, List<String> days) {
        String[] hm = timeOfDay.split(":", -1);
        int hour = Integer.parseInt(hm[0]);
        int minute = Integer.parseInt(hm[1]);
        if ("weekly".equals(mode) || (!days.isEmpty() && days.size() < 7)) {
            String dowCsv = String.join(",", days.isEmpty() ? List.of("SUN") : days);
            return minute + " " + hour + " * * " + dowCsv;
        }
        return minute + " " + hour + " * * *";
    }

    private String generateUniqueId(String name) {
        String slug = name.toLowerCase(Locale.ROOT)
                .replaceAll("[^a-z0-9]+", "-")
                .replaceAll("^-+|-+$", "");
        if (slug.isEmpty()) {
            slug = "pipeline";
        }
        if (slug.length() > 40) {
            slug = slug.substring(0, 40);
        }
        synchronized (lock) {
            String candidate = slug;
            int idx = 2;
            while (pipelines.containsKey(candidate)) {
                candidate = slug + "-" + idx++;
            }
            return candidate;
        }
    }

    private static Map<String, Object> sanitizeRunConfig(Map<String, Object> cfg) {
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("targetPlatform", DashboardJson.str(cfg, "targetPlatform", "web"));
        out.put("target", DashboardJson.str(cfg, "target", "local"));
        out.put("testScope", DashboardJson.str(cfg, "testScope", "all"));
        out.put("scopeId", DashboardJson.str(cfg, "scopeId", ""));
        out.put("customClass", DashboardJson.str(cfg, "customClass", ""));
        out.put("customMethod", DashboardJson.str(cfg, "customMethod", ""));
        out.put("browser", DashboardJson.str(cfg, "browser", "chrome"));
        out.put("headless", DashboardJson.bool(cfg, "headless", true));
        out.put("profile", DashboardJson.str(cfg, "profile", ""));
        out.put("runType", DashboardJson.str(cfg, "runType", "nightly"));
        out.put("autoAllure", DashboardJson.bool(cfg, "autoAllure", true));
        out.put("batchMode", DashboardJson.bool(cfg, "batchMode", false));
        out.put("stopOnFailure", DashboardJson.bool(cfg, "stopOnFailure", false));
        out.put("batchItems", DashboardJson.asStringList(cfg.get("batchItems")));
        out.put("groups", DashboardJson.asStringList(cfg.get("groups")));
        return out;
    }

    private static String normalizeTimeOfDay(String raw) {
        String s = raw.trim();
        Matcher m = HHMM.matcher(s);
        if (!m.matches()) {
            throw new IllegalArgumentException("Invalid timeOfDay '" + s + "' (expected HH:mm)");
        }
        return String.format(Locale.ROOT, "%02d:%02d",
                Integer.parseInt(m.group(1)), Integer.parseInt(m.group(2)));
    }

    private static List<String> normalizeDays(@Nullable Object rawDays) {
        if (!(rawDays instanceof List<?> list)) {
            return List.of();
        }
        Set<String> clean = new LinkedHashSet<>();
        for (Object item : list) {
            if (item == null) {
                continue;
            }
            String d = String.valueOf(item).trim().toUpperCase(Locale.ROOT);
            if (!VALID_DAYS.contains(d)) {
                throw new IllegalArgumentException("Invalid day of week: " + item);
            }
            clean.add(d);
        }
        List<String> ordered = new ArrayList<>();
        for (String d : VALID_DAYS) {
            if (clean.contains(d)) {
                ordered.add(d);
            }
        }
        return ordered;
    }

    private String requireId(@Nullable String id) {
        if (id == null || id.isBlank()) {
            throw new IllegalArgumentException("Missing pipeline id");
        }
        return id.trim();
    }

    private Map<String, Object> requirePipelineLocked(String cleanId) {
        Map<String, Object> raw = pipelines.get(cleanId);
        if (raw == null) {
            throw new IllegalArgumentException("Pipeline schedule not found: " + cleanId);
        }
        return raw;
    }

    private void syncFromDiskLocked() {
        if (ScheduleStore.hasDiskChanged(storeFile, lastLoadedMtimeMs)) {
            loadLocked();
        }
    }

    private void loadLocked() {
        ScheduleStore.LoadResult res = ScheduleStore.load(storeFile, SAFE_ID);
        pipelines.clear();
        pipelines.putAll(res.pipelines());
        pendingQueue.clear();
        pendingQueue.addAll(res.pendingQueue());
        schedulerPaused = res.schedulerPaused();
        lastLoadedMtimeMs = res.lastModifiedMs();
        storeWarning = res.storeWarning();
    }

    private void saveLocked() throws IOException {
        lastLoadedMtimeMs = ScheduleStore.save(
                storeFile, pipelines, new ArrayList<>(pendingQueue), schedulerPaused);
    }

    private void saveQuietLocked() {
        try {
            saveLocked();
        } catch (IOException e) {
            streamer.logSystem("Warning persisting schedule state: " + e.getMessage());
        }
    }
}
