package com.shaft.dashboard.runner;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardProcessStreamer.TaskInfo;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.results.ResultInspector;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Executes multi-leg matrix runs (e.g., {@code chrome,firefox x staging} or
 * {@code android,ios x mock,live}), archives each leg independently under {@code target/run-archive/},
 * and merges Allure results into a single consolidated report.
 */
public final class MatrixRunner {

    private static final int MAX_MATRIX_LEGS = 25;

    private final Path repoRoot;
    private final DashboardProcessStreamer streamer;
    private final TestRunner testRunner;
    private final ResultInspector resultInspector;

    /** Creates a matrix runner backed by {@link TestRunner} and {@link ResultInspector}. */
    public MatrixRunner(
            Path repoRoot,
            DashboardProcessStreamer streamer,
            TestRunner testRunner,
            ResultInspector resultInspector) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.streamer = streamer;
        this.testRunner = testRunner;
        this.resultInspector = resultInspector;
    }

    /** Previews all matrix legs and validates their commands. */
    public Map<String, Object> previewMatrix(@Nullable Map<String, Object> params) {
        Map<String, Object> base = params != null ? params : Map.of();
        List<Map<String, Object>> legConfigs = expandLegs(base);
        if (legConfigs.isEmpty()) {
            throw new IllegalArgumentException("Matrix requires at least one leg");
        }
        if (legConfigs.size() > MAX_MATRIX_LEGS) {
            throw new IllegalArgumentException("Matrix exceeds maximum of " + MAX_MATRIX_LEGS + " legs");
        }

        List<Map<String, Object>> legs = new ArrayList<>();
        List<String> allWarnings = new ArrayList<>();
        for (int i = 0; i < legConfigs.size(); i++) {
            Map<String, Object> legCfg = legConfigs.get(i);
            Map<String, Object> plan = testRunner.preview(legCfg);
            String label = buildLegLabel(i + 1, legCfg);
            Map<String, Object> legView = new LinkedHashMap<>();
            legView.put("index", i + 1);
            legView.put("label", label);
            legView.put("config", legCfg);
            legView.put("suiteValid", Boolean.TRUE.equals(plan.get("suiteValid")));
            legView.put("canExecuteLocally", Boolean.TRUE.equals(plan.get("canExecuteLocally")));
            legView.put("cmdArgs", plan.getOrDefault("cmdArgs", List.of()));
            legView.put("commandPreview", plan.getOrDefault("commandPreview", ""));
            legView.put("warnings", plan.getOrDefault("warnings", List.of()));
            legs.add(legView);
            for (String w : DashboardJson.asStringList(plan.get("warnings"))) {
                if (!allWarnings.contains(w)) {
                    allWarnings.add(w);
                }
            }
        }
        boolean allValid = legs.stream().allMatch(l -> Boolean.TRUE.equals(l.get("suiteValid")));
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("matrixMode", true);
        out.put("legCount", legs.size());
        out.put("legs", legs);
        out.put("suiteValid", allValid);
        out.put("canExecuteLocally", allValid);
        out.put("warnings", allWarnings);
        out.put("commandPreview", "# Matrix Execution (" + legs.size() + " leg(s))");
        return out;
    }

    /** Starts an asynchronous multi-leg matrix execution archiving each leg and merging Allure. */
    public Map<String, Object> startMatrix(@Nullable Map<String, Object> params) {
        if (!streamer.tryReserveTestRun()) {
            throw new IllegalStateException("A test run is already active.");
        }
        boolean handedOff = false;
        try {
            Map<String, Object> matrixPlan = previewMatrix(params);
            if (!Boolean.TRUE.equals(matrixPlan.get("suiteValid"))) {
                throw new IllegalArgumentException("One or more matrix legs are invalid: " + matrixPlan.get("warnings"));
            }
            @SuppressWarnings("unchecked")
            List<Map<String, Object>> legs = matrixPlan.get("legs") instanceof List<?> rawLegs
                    ? (List<Map<String, Object>>) rawLegs
                    : List.of();
            boolean stopOnFailure = DashboardJson.bool(params, "stopOnFailure", false);
            boolean mergeAllure = DashboardJson.bool(params, "autoAllure", true);
            String label = "Matrix Run (" + legs.size() + " legs)";

            TaskInfo task = streamer.startReservedTestTask(
                    label,
                    (taskInfo, log) -> executeMatrixBody(taskInfo, legs, stopOnFailure, mergeAllure, log),
                    null);
            handedOff = true;
            return Map.of(
                    "accepted", true,
                    "matrixMode", true,
                    "taskId", task.id,
                    "legCount", legs.size(),
                    "message", "Started " + label);
        } finally {
            if (!handedOff) {
                streamer.releaseTestRunReservation();
            }
        }
    }

    private int executeMatrixBody(
            TaskInfo taskInfo,
            List<Map<String, Object>> legs,
            boolean stopOnFailure,
            boolean mergeAllure,
            Consumer<String> log) throws IOException {
        taskInfo.batchMode = true;
        taskInfo.batchTotal = legs.size();
        taskInfo.batchSucceeded.set(0);
        taskInfo.batchFailed.set(0);
        long execAccum = 0L;
        int overallExit = 0;
        List<Path> archiveDirs = new ArrayList<>();

        for (Map<String, Object> leg : legs) {
            if (TestRunner.isStopped(taskInfo)) {
                return 130;
            }
            int idx = DashboardJson.intVal(leg.get("index"), 1);
            String legLabel = DashboardJson.str(leg, "label", "leg-" + idx);
            Map<String, Object> legCfg = DashboardJson.asObjectMap(leg.get("config"));
            String platform = DashboardJson.str(legCfg, "targetPlatform", "web");

            taskInfo.batchIndex = idx;
            taskInfo.batchCurrentScope = legLabel;
            log.accept("=== Matrix Leg [" + idx + "/" + legs.size() + "] " + legLabel + " ===");

            List<String> execCmd = DashboardRunValidator.validateCommandArgs(
                    DashboardJson.asStringList(leg.get("cmdArgs")));
            testRunner.cleanRunResultDirs(log);
            long start = System.currentTimeMillis();
            int rc = testRunner.runStreamingProcess(taskInfo, execCmd, "[" + TestRunner.sanitizeTag(legLabel) + "] ", log);
            execAccum += TestRunner.elapsedSec(start);
            taskInfo.execDurationSec = execAccum;
            if (TestRunner.isStopped(taskInfo)) {
                return 130;
            }
            int legExit = finalizeLegOutcome(taskInfo, rc, legLabel, platform, archiveDirs, log);
            if (legExit != 0) {
                overallExit = legExit;
                if (stopOnFailure) {
                    break;
                }
            }
        }

        if (mergeAllure && !archiveDirs.isEmpty() && !TestRunner.isStopped(taskInfo)) {
            ResultInspector.generateAllureReport(repoRoot, archiveDirs, log);
        }
        return overallExit;
    }

    private int finalizeLegOutcome(
            TaskInfo taskInfo,
            int rc,
            String legLabel,
            String platform,
            List<Path> archiveDirs,
            Consumer<String> log) throws IOException {
        ResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
        TestRunner.recordOutcome(taskInfo, outcome, log);

        String archived = testRunner.getRunArchiver().archiveRunResults(
                repoRoot, TestRunner.sanitizeTag(legLabel), platform, log);
        if (archived != null && !archived.isEmpty()) {
            taskInfo.addArchivedFolder(archived);
            archiveDirs.add(repoRoot.resolve("target/run-archive").resolve(archived));
        }
        if (rc == 0 && !outcome.hasFailures()) {
            taskInfo.batchSucceeded.incrementAndGet();
            return 0;
        }
        taskInfo.batchFailed.incrementAndGet();
        return rc != 0 ? rc : 1;
    }

    @SuppressWarnings("unchecked")
    private static List<Map<String, Object>> expandLegs(Map<String, Object> base) {
        if (base.get("legs") instanceof List<?> explicit && !explicit.isEmpty()) {
            List<Map<String, Object>> out = new ArrayList<>();
            for (Object item : explicit) {
                if (item instanceof Map<?, ?> m) {
                    Map<String, Object> merged = new LinkedHashMap<>(base);
                    merged.remove("legs");
                    merged.putAll(DashboardJson.asObjectMap(m));
                    out.add(merged);
                }
            }
            return out;
        }
        List<String> platforms = axisOrDefault(base.get("platforms"),
                DashboardJson.str(base, "targetPlatform", "web"));
        List<String> browsers = axisOrDefault(base.get("browsers"),
                DashboardJson.str(base, "browser", ""));
        List<String> profiles = axisOrDefault(base.get("profiles"),
                DashboardJson.str(base, "profile", ""));
        List<String> targets = axisOrDefault(base.get("targets"),
                DashboardJson.str(base, "target", "local"));

        List<Map<String, Object>> out = new ArrayList<>();
        for (String p : platforms) {
            for (String t : targets) {
                for (String b : browsers) {
                    for (String prof : profiles) {
                        Map<String, Object> leg = new LinkedHashMap<>(base);
                        leg.remove("platforms");
                        leg.remove("browsers");
                        leg.remove("profiles");
                        leg.remove("targets");
                        leg.put("targetPlatform", p);
                        leg.put("target", t);
                        leg.put("browser", b);
                        leg.put("profile", prof);
                        out.add(leg);
                    }
                }
            }
        }
        return out;
    }

    private static List<String> axisOrDefault(@Nullable Object rawAxis, String fallback) {
        List<String> items = DashboardJson.asStringList(rawAxis);
        return items.isEmpty() ? List.of(fallback) : items;
    }

    private static String buildLegLabel(int idx, Map<String, Object> cfg) {
        List<String> parts = new ArrayList<>();
        parts.add(DashboardJson.str(cfg, "targetPlatform", "web"));
        String target = DashboardJson.str(cfg, "target", "local");
        if (!"local".equals(target)) {
            parts.add(target);
        }
        String browser = DashboardJson.str(cfg, "browser", "");
        if (!browser.isBlank()) {
            parts.add(browser);
        }
        String profile = DashboardJson.str(cfg, "profile", "");
        if (!profile.isBlank()) {
            parts.add(profile);
        }
        return "leg" + idx + "-" + String.join("-", parts);
    }
}
