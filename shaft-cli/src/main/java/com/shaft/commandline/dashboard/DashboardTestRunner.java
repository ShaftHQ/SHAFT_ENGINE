package com.shaft.commandline.dashboard;

import com.shaft.commandline.dashboard.DashboardProcessStreamer.TaskInfo;
import org.jspecify.annotations.Nullable;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Stream;

/**
 * Builds validated Maven/Gradle execution plans, enforces the single-run atomic lock via
 * {@link DashboardProcessStreamer}, streams test execution logs, supports failed-test reruns,
 * and archives completed results into {@code target/run-archive/}.
 */
final class DashboardTestRunner {

    private final Path repoRoot;
    private final DashboardProcessStreamer streamer;
    private final DashboardResultInspector resultInspector;
    private final DashboardRunArchiver runArchiver = new DashboardRunArchiver();
    private volatile Map<String, Object> lastRunParams = Map.of(
            "testScope", "all",
            "targetPlatform", "web",
            "browser", "chrome",
            "headless", true);

    /**
     * Creates a test runner bound to {@code repoRoot}.
     *
     * @param repoRoot target repository directory
     * @param streamer process/log streamer
     */
    DashboardTestRunner(Path repoRoot, DashboardProcessStreamer streamer) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.streamer = streamer;
        this.resultInspector = new DashboardResultInspector(this.repoRoot);
    }

    /**
     * Returns the run archiver used for archiving and pruning {@code target/run-archive/}.
     *
     * @return run archiver instance
     */
    DashboardRunArchiver getRunArchiver() {
        return runArchiver;
    }

    /**
     * Validates a run configuration and builds the exact Maven/Gradle argv preview.
     *
     * @param params run configuration map
     * @return preview map with {@code suiteValid}, {@code canExecuteLocally}, {@code cmdArgs},
     * {@code commandPreview}, and {@code warnings}
     */
    Map<String, Object> preview(@Nullable Map<String, Object> params) {
        Map<String, Object> cfg = params != null ? params : Map.of();
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);
        String scope = DashboardRunValidator.normalizeScope(DashboardJson.str(cfg, "testScope", "all"));
        String scopeId = DashboardJson.str(cfg, "scopeId", "").trim();
        String platform = DashboardRunValidator.normalizePlatform(DashboardJson.str(cfg, "targetPlatform", "web"));
        String browser = DashboardRunValidator.normalizeBrowser(DashboardJson.str(cfg, "browser", ""));
        String profile = DashboardJson.str(cfg, "profile", "").trim();
        String runType = DashboardRunValidator.normalizeRunType(DashboardJson.str(cfg, "runType", "immediate"));
        boolean headless = DashboardJson.bool(cfg, "headless", true);
        boolean autoAllure = DashboardJson.bool(cfg, "autoAllure", "nightly".equals(runType));

        List<String> warnings = new ArrayList<>();
        if ("none".equals(buildTool)) {
            warnings.add("No pom.xml or Gradle build script found under " + repoRoot);
        }
        List<String> cmdArgs = buildBuildCommand(buildTool, scope, scopeId, cfg, browser, headless, profile, warnings);
        boolean safe = DashboardRunValidator.areCliArgsSafe(cmdArgs);
        if (!safe) {
            warnings.add("Unsafe characters detected in execution parameters.");
        }
        boolean suiteValid = !"none".equals(buildTool) && validateScopeSelection(buildTool, scope, scopeId, cfg, warnings);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("buildTool", buildTool);
        out.put("testScope", scope);
        out.put("scopeId", scopeId);
        out.put("targetPlatform", platform);
        out.put("browser", browser);
        out.put("headless", headless);
        out.put("profile", profile);
        out.put("runType", runType);
        out.put("autoAllure", autoAllure);
        out.put("cmdArgs", cmdArgs);
        out.put("commandPreview", DashboardRunValidator.formatCommand(cmdArgs));
        out.put("suiteValid", suiteValid);
        out.put("canExecuteLocally", safe && suiteValid);
        out.put("warnings", warnings);
        return out;
    }

    private boolean validateScopeSelection(
            String buildTool, String scope, String scopeId, Map<String, Object> cfg, List<String> warnings) {
        if ("gradle".equals(buildTool) && ("suite".equals(scope) || "failed".equals(scope))) {
            warnings.add("Gradle execution supports all, class, or group test scopes.");
            return false;
        }
        return switch (scope) {
            case "suite" -> validateSuitePath(scopeId, warnings);
            case "class" -> validateClassSelection(cfg, warnings);
            case "group" -> validateGroupSelection(scopeId, warnings);
            case "failed" -> validateFailedSelection(warnings);
            default -> true;
        };
    }

    private boolean validateSuitePath(String scopeId, List<String> warnings) {
        Path p = resolveSafeRepoPath(scopeId);
        if (p == null || !Files.isRegularFile(p)) {
            warnings.add("Selected TestNG suite XML does not exist: " + scopeId);
            return false;
        }
        return true;
    }

    private static boolean validateClassSelection(Map<String, Object> cfg, List<String> warnings) {
        String cls = DashboardJson.str(cfg, "customClass", "").trim();
        String method = DashboardJson.str(cfg, "customMethod", "").trim();
        if (cls.isEmpty() || !DashboardRunValidator.SAFE_CLASS.matcher(cls).matches()) {
            warnings.add("Select a valid Java test class.");
            return false;
        }
        if (!DashboardRunValidator.SAFE_METHOD.matcher(method).matches()) {
            warnings.add("Invalid Java test method name.");
            return false;
        }
        return true;
    }

    private static boolean validateGroupSelection(String scopeId, List<String> warnings) {
        if (scopeId.isEmpty() || !DashboardRunValidator.SAFE_TOKEN.matcher(scopeId).matches()) {
            warnings.add("Select a valid TestNG group or JUnit @Tag.");
            return false;
        }
        return true;
    }

    private boolean validateFailedSelection(List<String> warnings) {
        if (!resultInspector.hasFailedSuite()) {
            warnings.add("No failed suite found at target/surefire-reports/testng-failed.xml.");
            return false;
        }
        return true;
    }

    private List<String> buildBuildCommand(
            String buildTool,
            String scope,
            String scopeId,
            Map<String, Object> cfg,
            String browser,
            boolean headless,
            String profile,
            List<String> warnings) {
        String os = DashboardSystemProbe.detectOsFamily();
        List<String> args = new ArrayList<>();
        if ("gradle".equals(buildTool)) {
            args.add(DashboardRunValidator.resolveGradleExecutable(repoRoot, os));
            args.add("test");
            args.add("--no-daemon");
            appendGradleScopeArgs(args, scope, scopeId, cfg);
        } else {
            args.add(DashboardRunValidator.resolveMavenExecutable(repoRoot, os));
            args.add("-B");
            args.add("-ntp");
            args.add("test");
            appendMavenScopeArgs(args, scope, scopeId, cfg);
        }
        args.add("-DheadlessExecution=" + headless);
        args.add("-Dallure.automaticallyOpen=false");
        if (!browser.isEmpty()) {
            args.add("-DtargetBrowserName=" + browser);
        }
        if (!profile.isEmpty()) {
            if (DashboardRunValidator.SAFE_TOKEN.matcher(profile).matches()) {
                Path testProps = repoRoot.resolve("src/test/resources/properties").resolve(profile);
                Path mainProps = repoRoot.resolve("src/main/resources/properties").resolve(profile);
                String folder = (!Files.isDirectory(testProps) && Files.isDirectory(mainProps))
                        ? "src/main/resources/properties/" + profile
                        : "src/test/resources/properties/" + profile;
                args.add("-DpropertiesFolderPath=" + folder);
            } else {
                warnings.add("Ignored invalid properties profile name: " + profile);
            }
        }
        return args;
    }

    private static void appendMavenScopeArgs(
            List<String> args, String scope, String scopeId, Map<String, Object> cfg) {
        switch (scope) {
            case "suite" -> args.add("-Dsurefire.suiteXmlFiles=" + scopeId);
            case "failed" -> args.add("-Dsurefire.suiteXmlFiles=target/surefire-reports/testng-failed.xml");
            case "group" -> args.add("-Dgroups=" + scopeId);
            case "class" -> {
                String cls = DashboardJson.str(cfg, "customClass", "").trim();
                String method = DashboardJson.str(cfg, "customMethod", "").trim();
                args.add("-Dtest=" + (method.isEmpty() ? cls : cls + "#" + method));
            }
            default -> { }
        }
    }

    private static void appendGradleScopeArgs(
            List<String> args, String scope, String scopeId, Map<String, Object> cfg) {
        if ("class".equals(scope)) {
            String cls = DashboardJson.str(cfg, "customClass", "").trim();
            String method = DashboardJson.str(cfg, "customMethod", "").trim();
            args.add("--tests");
            args.add(method.isEmpty() ? cls : cls + "." + method);
        } else if ("group".equals(scope)) {
            args.add("-Dgroups=" + scopeId);
        }
    }

    /**
     * Atomically reserves the active run slot and launches an asynchronous test run.
     *
     * @param params run configuration
     * @return response map with {@code accepted}, {@code taskId}, and {@code message}
     */
    @SuppressWarnings("unchecked")
    Map<String, Object> startRun(@Nullable Map<String, Object> params) {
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
            DashboardProcessStreamer.TaskInfo task = launchSingleTask(label, execCmd, scope, scopeId, platform, autoAllure);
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

    private DashboardProcessStreamer.TaskInfo launchSingleTask(
            String label,
            List<String> execCmd,
            String scope,
            String scopeId,
            String platform,
            boolean autoAllure) {
        String archiveTag = "suite".equals(scope) || "group".equals(scope)
                ? sanitizeTag(scopeId)
                : scope;
        return streamer.startReservedTestTask(
                label,
                (taskInfo, log) -> executeRunBody(taskInfo, execCmd, log),
                () -> finalizeSingleRun(archiveTag, platform, autoAllure));
    }

    private int executeRunBody(
            DashboardProcessStreamer.TaskInfo taskInfo, List<String> execCmd, Consumer<String> log)
            throws IOException {
        if (isStopped(taskInfo)) {
            return 130;
        }
        long preStart = System.currentTimeMillis();
        cleanRunResultDirs(log);
        taskInfo.preflightDurationSec = elapsedSec(preStart);

        long execStart = System.currentTimeMillis();
        int rc = runStreamingProcess(taskInfo, execCmd, "", log);
        taskInfo.execDurationSec = elapsedSec(execStart);
        if (isStopped(taskInfo)) {
            return 130;
        }
        DashboardResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
        recordOutcome(taskInfo, outcome, log);
        return (rc != 0 || outcome.hasFailures()) ? (rc != 0 ? rc : 1) : 0;
    }

    private void finalizeSingleRun(String archiveTag, String platform, boolean autoAllure) {
        DashboardProcessStreamer.TaskInfo latest = findActiveOrLastTestTask();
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
            DashboardResultInspector.generateAllureReport(repoRoot, null, streamer::logSystem);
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

    /**
     * Re-runs failed tests from {@code target/surefire-reports/testng-failed.xml}.
     *
     * @param overrideParams optional parameter overrides
     * @return started task response
     */
    Map<String, Object> reRunFailed(@Nullable Map<String, Object> overrideParams) {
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

    /**
     * Previews a sequential multi-suite/class batch execution plan.
     *
     * @param params batch configuration containing {@code batchItems}
     * @return batch preview map
     */
    Map<String, Object> previewBatch(@Nullable Map<String, Object> params) {
        List<String> items = DashboardRunValidator.extractBatchItems(params);
        if (items.isEmpty()) {
            throw new IllegalArgumentException("Select at least one suite or class in batchItems.");
        }
        List<Map<String, Object>> itemPlans = new ArrayList<>();
        List<String> allWarnings = new ArrayList<>();
        for (String item : items) {
            Map<String, Object> single = buildBatchItemParams(params, item);
            Map<String, Object> p = preview(single);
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
        out.put("targetPlatform", DashboardRunValidator.normalizePlatform(DashboardJson.str(params, "targetPlatform", "web")));
        out.put("suiteValid", allValid);
        out.put("canExecuteLocally", allValid);
        out.put("warnings", allWarnings);
        out.put("commandPreview", "# Sequential Batch Queue (" + items.size() + " items): " + String.join(", ", items));
        return out;
    }

    /**
     * Starts a sequential batch queue run archiving each item independently.
     *
     * @param params batch configuration
     * @return started task response
     */
    @SuppressWarnings("unchecked")
    Map<String, Object> startBatchRun(@Nullable Map<String, Object> params) {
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

            DashboardProcessStreamer.TaskInfo task = streamer.startReservedTestTask(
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

    @SuppressWarnings("unchecked")
    private int executeBatchBody(
            DashboardProcessStreamer.TaskInfo taskInfo,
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
            DashboardResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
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
        } else {
            single.put("testScope", "class");
            single.put("customClass", item);
        }
        return single;
    }

    private static void recordOutcome(
            DashboardProcessStreamer.TaskInfo taskInfo,
            DashboardResultInspector.RunOutcome outcome,
            Consumer<String> log) {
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

    private int runStreamingProcess(
            DashboardProcessStreamer.TaskInfo taskInfo,
            List<String> cmd,
            String prefix,
            Consumer<String> log) throws IOException {
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(repoRoot.toFile());
        pb.redirectErrorStream(true);
        pb.environment().putAll(DashboardSystemProbe.buildChildEnv(DashboardSystemProbe.detectOsFamily()));
        Process proc = pb.start();
        taskInfo.process = proc;
        try {
            readProcessLines(taskInfo, proc, prefix, log);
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
            DashboardProcessStreamer.TaskInfo taskInfo, Process proc, String prefix, Consumer<String> log)
            throws IOException {
        try (BufferedReader reader = new BufferedReader(
                new InputStreamReader(proc.getInputStream(), StandardCharsets.UTF_8))) {
            String line;
            while ((line = reader.readLine()) != null) {
                log.accept(prefix + line);
                if (isStopped(taskInfo)) {
                    DashboardProcessStreamer.destroyProcessTree(proc);
                    break;
                }
            }
        } catch (IOException e) {
            if (!isStopped(taskInfo)) {
                throw e;
            }
        }
    }

    private void cleanRunResultDirs(Consumer<String> logger) throws IOException {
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

    private @Nullable Path resolveSafeRepoPath(String relPath) {
        if (relPath.isBlank() || relPath.contains("..") || relPath.contains("\\") || relPath.indexOf('\0') >= 0) {
            return null;
        }
        Path candidate = repoRoot.resolve(relPath).normalize();
        return candidate.startsWith(repoRoot) ? candidate : null;
    }

    private static boolean isStopped(DashboardProcessStreamer.TaskInfo taskInfo) {
        return "stopped".equals(taskInfo.status) || Thread.currentThread().isInterrupted();
    }

    private static String buildRunLabel(String scope, String scopeId, String platform) {
        String detail = scopeId.isBlank() ? "" : " (" + scopeId + ")";
        return "Run " + scope + detail + " [" + platform + "]";
    }

    private static String sanitizeTag(String raw) {
        String s = raw.replaceAll("[^A-Za-z0-9_.-]", "");
        if (s.length() > 36) {
            s = s.substring(s.length() - 36);
        }
        return s.isEmpty() ? "run" : s;
    }

    private static long elapsedSec(long startMs) {
        return Math.max(0L, (System.currentTimeMillis() - startMs) / 1000L);
    }
}
