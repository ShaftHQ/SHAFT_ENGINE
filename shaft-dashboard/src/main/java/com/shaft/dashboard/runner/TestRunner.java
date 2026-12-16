package com.shaft.dashboard.runner;

import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.hooks.HookResult;
import com.shaft.dashboard.hooks.PreflightHookRunner;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardProcessStreamer.TaskInfo;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.results.RunArchiver;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.io.BufferedInputStream;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Stream;

/**
 * Builds validated Maven/Gradle execution plans via {@link ExecutionPlanBuilder} and
 * {@link TargetProvider}, enforces the single-run atomic lock, streams secret-redacted logs,
 * supports failed-test reruns, and archives completed results into {@code target/run-archive/}.
 */
public final class TestRunner {

    private static final long PREFLIGHT_CACHE_TTL_MS = 20_000L;

    private record CachedPreflight(long fetchedAtMs, List<HookResult> results) {}

    private final Path repoRoot;
    private final DashboardProcessStreamer streamer;
    private final ResultInspector resultInspector;
    private final RunArchiver runArchiver = new RunArchiver();
    private final TargetProvider targetProvider;
    private final ExecutionPlanBuilder planBuilder;
    private final PreflightHookRunner hookRunner;
    private final Map<String, CachedPreflight> preflightCache = new java.util.concurrent.ConcurrentHashMap<>();
    private volatile Map<String, Object> lastRunParams = Map.of(
            "testScope", "all",
            "targetPlatform", "web",
            "browser", "chrome");

    /** Creates a test runner bound to {@code repoRoot} with default target/plan/hook services. */
    public TestRunner(Path repoRoot, DashboardProcessStreamer streamer) {
        this(repoRoot, streamer, new ResultInspector(repoRoot), new SecretsStore(repoRoot));
    }

    /** Creates a test runner sharing an existing {@link ResultInspector} and {@link SecretsStore}. */
    public TestRunner(
            Path repoRoot,
            DashboardProcessStreamer streamer,
            ResultInspector resultInspector,
            SecretsStore secretsStore) {
        this(repoRoot, streamer, resultInspector,
                new DefaultTargetProvider(new CloudTargetResolver(secretsStore), secretsStore),
                new DefaultExecutionPlanBuilder(resultInspector),
                new PreflightHookRunner(repoRoot, secretsStore));
    }

    /** Creates a test runner with explicit SPI implementations. */
    public TestRunner(
            Path repoRoot,
            DashboardProcessStreamer streamer,
            ResultInspector resultInspector,
            TargetProvider targetProvider,
            ExecutionPlanBuilder planBuilder,
            PreflightHookRunner hookRunner) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.streamer = streamer;
        this.resultInspector = resultInspector;
        this.targetProvider = targetProvider;
        this.planBuilder = planBuilder;
        this.hookRunner = hookRunner;
    }

    /** Returns the run archiver used for archiving and pruning {@code target/run-archive/}. */
    public RunArchiver getRunArchiver() {
        return runArchiver;
    }

    /** Clears cached preflight hook results (e.g., when secrets or session tokens update). */
    public void clearPreflightCache() {
        preflightCache.clear();
    }

    /** Resolves local-first target recommendations for the given platform. */
    public Map<String, Object> resolveRecommendedTarget(@Nullable String rawPlatform) {
        String platform = DashboardRunValidator.normalizePlatform(rawPlatform);
        if (targetProvider instanceof DefaultTargetProvider dtp) {
            return dtp.resolveRecommendedTarget(repoRoot, platform);
        }
        return targetProvider.resolveTarget(repoRoot, platform, "local");
    }

    /** Validates a run configuration and builds the exact Maven/Gradle argv preview. */
    public Map<String, Object> preview(@Nullable Map<String, Object> params) {
        return planBuilder.buildPlan(repoRoot, params, targetProvider);
    }

    private List<HookResult> runPreflightHooksCached(Map<String, Object> params) {
        String cacheKey = DashboardRunValidator.normalizePlatform(DashboardJson.str(params, "targetPlatform", "web"))
                + ":" + DashboardRunValidator.normalizeTarget(DashboardJson.str(params, "target", "local"));
        long now = System.currentTimeMillis();
        CachedPreflight cached = preflightCache.get(cacheKey);
        if (cached != null && (now - cached.fetchedAtMs()) < PREFLIGHT_CACHE_TTL_MS) {
            return cached.results();
        }
        List<HookResult> results = hookRunner.runAll(params);
        if (results.stream().allMatch(HookResult::ok)) {
            preflightCache.put(cacheKey, new CachedPreflight(now, results));
        }
        return results;
    }

    /** Atomically reserves the active run slot and launches an asynchronous test run. */
    public Map<String, Object> startRun(@Nullable Map<String, Object> params) {
        if (!streamer.tryReserveTestRun()) {
            throw new IllegalStateException(
                    "A test run is already active. Wait for it to finish or stop it from Live Console.");
        }
        boolean handedOff = false;
        try {
            Map<String, Object> plan = preview(params);
            if (!Boolean.TRUE.equals(plan.get("suiteValid"))
                    || !Boolean.TRUE.equals(plan.get("canExecuteLocally"))) {
                throw new IllegalArgumentException("Cannot run invalid configuration: " + plan.get("warnings"));
            }
            List<HookResult> hooks = runPreflightHooksCached(params != null ? params : Map.of());
            List<HookResult> blockers = hooks.stream()
                    .filter(h -> !h.ok() && "error".equalsIgnoreCase(h.severity()))
                    .toList();
            if (!blockers.isEmpty()) {
                throw new IllegalArgumentException("Preflight hook failed: " + blockers.get(0).message());
            }
            List<String> execCmd = DashboardRunValidator.validateCommandArgs(
                    DashboardJson.asStringList(plan.get("cmdArgs")));
            String scope = String.valueOf(plan.get("testScope"));
            String scopeId = String.valueOf(plan.getOrDefault("scopeId", ""));
            String platform = String.valueOf(plan.get("targetPlatform"));
            boolean autoAllure = Boolean.TRUE.equals(plan.get("autoAllure"));
            if (!"failed".equals(scope) && params != null) {
                this.lastRunParams = new LinkedHashMap<>(params);
            }
            String label = buildRunLabel(scope, scopeId, platform);
            TaskInfo task = launchSingleTask(label, execCmd, scope, scopeId, platform, autoAllure, hooks);
            handedOff = true;
            return Map.of(
                    "accepted", true,
                    "taskId", task.id,
                    "buildTool", String.valueOf(plan.getOrDefault("buildTool", "maven")),
                    "message", "Started " + label);
        } finally {
            if (!handedOff) {
                streamer.releaseTestRunReservation();
            }
        }
    }

    private TaskInfo launchSingleTask(
            String label,
            List<String> execCmd,
            String scope,
            String scopeId,
            String platform,
            boolean autoAllure,
            List<HookResult> hooks) {
        String archiveTag = "suite".equals(scope) || "group".equals(scope) || "feature".equals(scope)
                ? sanitizeTag(scopeId)
                : scope;
        return streamer.startReservedTestTask(
                label,
                (taskInfo, log) -> executeRunBody(taskInfo, execCmd, log, hooks),
                () -> finalizeSingleRun(archiveTag, platform, autoAllure));
    }

    private int executeRunBody(
            TaskInfo taskInfo, List<String> execCmd, Consumer<String> log, List<HookResult> hooks)
            throws IOException {
        if (isStopped(taskInfo)) {
            return 130;
        }
        long preStart = System.currentTimeMillis();
        for (HookResult hr : hooks) {
            if (!hr.ok()) {
                log.accept("[preflight:" + hr.id() + "] " + hr.severity().toUpperCase(java.util.Locale.ROOT)
                        + ": " + hr.message());
            }
        }
        cleanRunResultDirs(log);
        taskInfo.preflightDurationSec = elapsedSec(preStart);

        long execStart = System.currentTimeMillis();
        int rc = runStreamingProcess(taskInfo, execCmd, "", log);
        taskInfo.execDurationSec = elapsedSec(execStart);
        if (isStopped(taskInfo)) {
            return 130;
        }
        ResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
        recordOutcome(taskInfo, outcome, log);
        return (rc != 0 || outcome.hasFailures()) ? (rc != 0 ? rc : 1) : 0;
    }

    private void finalizeSingleRun(String archiveTag, String platform, boolean autoAllure) {
        TaskInfo latest = findActiveOrLastTestTask();
        if (latest != null && "stopped".equals(latest.status)) {
            return;
        }
        long archStart = System.currentTimeMillis();
        String clsSummary = resultInspector.formatClassificationSummary(
                repoRoot.resolve("target/surefire-reports"),
                resultInspector.resolveWorkspaceAllureDir());
        if (!clsSummary.isBlank()) {
            streamer.logSystem("Result summary: " + clsSummary);
        }
        String archived = runArchiver.archiveRunResults(repoRoot, archiveTag, platform, streamer::logSystem);
        if (latest != null) {
            latest.archiveDurationSec = elapsedSec(archStart);
            if (archived != null && !archived.isEmpty()) {
                latest.addArchivedFolder(archived);
                streamer.logSystem("Archived run results -> target/run-archive/" + archived);
            }
        }
        if (autoAllure) {
            long alStart = System.currentTimeMillis();
            ResultInspector.generateAllureReport(repoRoot, null, streamer::logSystem);
            if (latest != null) {
                latest.allureDurationSec = elapsedSec(alStart);
            }
        }
    }

    private @Nullable TaskInfo findActiveOrLastTestTask() {
        List<Map<String, Object>> recent = streamer.listTasks();
        for (Map<String, Object> m : recent) {
            if ("test-run".equals(m.get("kind"))) {
                return streamer.getTask(String.valueOf(m.get("id")));
            }
        }
        return null;
    }

    /** Re-runs failed tests from {@code target/surefire-reports/testng-failed.xml}. */
    public Map<String, Object> reRunFailed(@Nullable Map<String, Object> overrideParams) {
        if (!resultInspector.hasFailedSuite()) {
            throw new IllegalArgumentException(
                    "No failed suite found at target/surefire-reports/testng-failed.xml — run a suite with failures first.");
        }
        Map<String, Object> merged = new LinkedHashMap<>(this.lastRunParams);
        if (overrideParams != null) {
            merged.putAll(overrideParams);
        }
        merged.put("testScope", "failed");
        return startRun(merged);
    }

    /** Previews a sequential multi-suite/class batch execution plan. */
    public Map<String, Object> previewBatch(@Nullable Map<String, Object> params) {
        List<String> items = DashboardRunValidator.extractBatchItems(params);
        if (items.isEmpty()) {
            throw new IllegalArgumentException("Select at least one suite or class in batchItems.");
        }
        List<Map<String, Object>> itemPlans = new ArrayList<>();
        List<String> allWarnings = new ArrayList<>();
        for (String item : items) {
            Map<String, Object> p = preview(buildBatchItemParams(params, item));
            itemPlans.add(Map.of(
                    "item", item,
                    "suiteValid", Boolean.TRUE.equals(p.get("suiteValid")),
                    "commandPreview", p.getOrDefault("commandPreview", ""),
                    "warnings", p.getOrDefault("warnings", List.of())));
            for (String w : DashboardJson.asStringList(p.get("warnings"))) {
                if (!allWarnings.contains(w)) {
                    allWarnings.add(w);
                }
            }
        }
        boolean allValid = itemPlans.stream().allMatch(it -> Boolean.TRUE.equals(it.get("suiteValid")));
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("batchMode", true);
        out.put("batchItems", items);
        out.put("items", itemPlans);
        out.put("targetPlatform", DashboardRunValidator.normalizePlatform(
                DashboardJson.str(params, "targetPlatform", "web")));
        out.put("suiteValid", allValid);
        out.put("canExecuteLocally", allValid);
        out.put("warnings", allWarnings);
        out.put("commandPreview", "# Sequential Batch Queue (" + items.size() + " items): " + String.join(", ", items));
        return out;
    }

    /** Starts a sequential batch queue run archiving each item independently. */
    public Map<String, Object> startBatchRun(@Nullable Map<String, Object> params) {
        if (!streamer.tryReserveTestRun()) {
            throw new IllegalStateException("A test run is already active.");
        }
        boolean handedOff = false;
        try {
            Map<String, Object> batchPlan = previewBatch(params);
            if (!Boolean.TRUE.equals(batchPlan.get("suiteValid"))) {
                throw new IllegalArgumentException("One or more batch items are invalid: " + batchPlan.get("warnings"));
            }
            List<String> items = DashboardJson.asStringList(batchPlan.get("batchItems"));
            boolean stopOnFailure = DashboardJson.bool(params, "stopOnFailure", false);
            String platform = String.valueOf(batchPlan.get("targetPlatform"));
            String label = "Batch Queue (" + items.size() + " items) [" + platform + "]";

            TaskInfo task = streamer.startReservedTestTask(
                    label,
                    (taskInfo, log) -> executeBatchBody(taskInfo, params, items, platform, stopOnFailure, log),
                    null);
            handedOff = true;
            return Map.of(
                    "accepted", true,
                    "batchMode", true,
                    "taskId", task.id,
                    "batchItems", items,
                    "message", "Started " + label);
        } finally {
            if (!handedOff) {
                streamer.releaseTestRunReservation();
            }
        }
    }

    private int executeBatchBody(
            TaskInfo taskInfo,
            @Nullable Map<String, Object> params,
            List<String> items,
            String platform,
            boolean stopOnFailure,
            Consumer<String> log) throws IOException {
        taskInfo.batchMode = true;
        taskInfo.batchTotal = items.size();
        taskInfo.batchSucceeded.set(0);
        taskInfo.batchFailed.set(0);
        long execAccum = 0L;
        int overallExit = 0;
        for (int idx = 0; idx < items.size(); idx++) {
            String item = items.get(idx);
            if (isStopped(taskInfo)) {
                return 130;
            }
            taskInfo.batchIndex = idx + 1;
            taskInfo.batchCurrentScope = item;
            log.accept("=== Batch [" + (idx + 1) + "/" + items.size() + "] " + item + " ===");

            Map<String, Object> itemPlan = preview(buildBatchItemParams(params, item));
            List<String> execCmd = DashboardRunValidator.validateCommandArgs(
                    DashboardJson.asStringList(itemPlan.get("cmdArgs")));
            cleanRunResultDirs(log);
            long execStart = System.currentTimeMillis();
            int rc = runStreamingProcess(taskInfo, execCmd, "[" + sanitizeTag(item) + "] ", log);
            execAccum += elapsedSec(execStart);
            taskInfo.execDurationSec = execAccum;
            if (isStopped(taskInfo)) {
                return 130;
            }
            ResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
            recordOutcome(taskInfo, outcome, log);
            String archived = runArchiver.archiveRunResults(repoRoot, sanitizeTag(item), platform, log);
            if (archived != null && !archived.isEmpty()) {
                taskInfo.addArchivedFolder(archived);
            }
            if (rc == 0 && !outcome.hasFailures()) {
                taskInfo.batchSucceeded.incrementAndGet();
            } else {
                taskInfo.batchFailed.incrementAndGet();
                overallExit = rc != 0 ? rc : 1;
                if (stopOnFailure) {
                    break;
                }
            }
        }
        return overallExit;
    }

    private static Map<String, Object> buildBatchItemParams(@Nullable Map<String, Object> base, String item) {
        Map<String, Object> single = new LinkedHashMap<>(base != null ? base : Map.of());
        if (item.endsWith(".xml")) {
            single.put("testScope", "suite");
            single.put("scopeId", item);
        } else if (item.endsWith(".feature")) {
            single.put("testScope", "feature");
            single.put("scopeId", item);
        } else {
            single.put("testScope", "class");
            single.put("customClass", item);
        }
        return single;
    }

    static void recordOutcome(TaskInfo taskInfo, ResultInspector.RunOutcome outcome, Consumer<String> log) {
        taskInfo.aggPassed.addAndGet(outcome.passed());
        taskInfo.aggFailed.addAndGet(outcome.failed());
        taskInfo.aggBroken.addAndGet(outcome.broken());
        taskInfo.aggSkipped.addAndGet(outcome.skipped());
        taskInfo.aggTotal.addAndGet(outcome.total());
        if (outcome.total() > 0) {
            log.accept("Run outcome: total=" + outcome.total()
                    + " passed=" + outcome.passed()
                    + " failed=" + outcome.failed()
                    + " broken=" + outcome.broken()
                    + " skipped=" + outcome.skipped());
        }
    }

    int runStreamingProcess(
            TaskInfo taskInfo, List<String> cmd, String prefix, Consumer<String> log) throws IOException {
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(repoRoot.toFile());
        pb.redirectErrorStream(true);
        pb.environment().putAll(HostEnvSupport.buildChildEnv(HostEnvSupport.detectOsFamily()));
        Process proc = pb.start();
        taskInfo.process = proc;
        try {
            readProcessLines(streamer, taskInfo, proc, prefix, log);
            try {
                return proc.waitFor();
            } catch (InterruptedException e) {
                DashboardProcessStreamer.destroyProcessTree(proc);
                Thread.currentThread().interrupt();
                return 130;
            }
        } finally {
            taskInfo.process = null;
        }
    }

    private static void readProcessLines(
            DashboardProcessStreamer streamer,
            TaskInfo taskInfo,
            Process proc,
            String prefix,
            Consumer<String> log) throws IOException {
        try (BufferedInputStream processOutput = new BufferedInputStream(proc.getInputStream())) {
            DashboardProcessStreamer.consumeStreamWithCrCoalescing(
                    processOutput,
                    () -> isStopped(taskInfo),
                    () -> DashboardProcessStreamer.destroyProcessTree(proc),
                    (line, replaceLast) -> {
                        if (replaceLast) {
                            streamer.emitTaskLine(taskInfo, prefix + line, true);
                        } else {
                            log.accept(prefix + line);
                        }
                    });
        } catch (IOException e) {
            if (!isStopped(taskInfo)) {
                throw e;
            }
        }
    }

    void cleanRunResultDirs(Consumer<String> logger) throws IOException {
        clearDirectoryContents(repoRoot.resolve("allure-results"));
        clearDirectoryContents(repoRoot.resolve("target/allure-results"));
        clearDirectoryContents(repoRoot.resolve("target/surefire-reports"));
        logger.accept("Cleared workspace allure-results/ and target/surefire-reports/ before run.");
    }

    private static void clearDirectoryContents(Path dir) throws IOException {
        if (!Files.isDirectory(dir)) {
            return;
        }
        try (Stream<Path> walk = Files.walk(dir)) {
            List<Path> children = walk.filter(p -> !p.equals(dir))
                    .sorted(Comparator.reverseOrder())
                    .toList();
            for (Path child : children) {
                Files.deleteIfExists(child);
            }
        }
    }

    static boolean isStopped(TaskInfo taskInfo) {
        return "stopped".equals(taskInfo.status) || Thread.currentThread().isInterrupted();
    }

    private static String buildRunLabel(String scope, String scopeId, String platform) {
        String detail = scopeId.isBlank() ? "" : " (" + scopeId + ")";
        return "Run " + scope + detail + " [" + platform + "]";
    }

    static String sanitizeTag(String raw) {
        String s = raw.replaceAll("[^A-Za-z0-9_.-]", "");
        if (s.length() > 36) {
            s = s.substring(s.length() - 36);
        }
        return s.isEmpty() ? "run" : s;
    }

    static long elapsedSec(long startMs) {
        return Math.max(0L, (System.currentTimeMillis() - startMs) / 1000L);
    }
}
