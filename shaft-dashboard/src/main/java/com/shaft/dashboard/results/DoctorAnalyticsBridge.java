package com.shaft.dashboard.results;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.doctor.history.AllureHistoryIngestor;
import com.shaft.doctor.history.AllureHistoryModels;
import com.shaft.doctor.history.DualFlakeComputer;
import com.shaft.doctor.history.ErrorClusterModels;
import com.shaft.doctor.history.FlakeModels;
import com.shaft.doctor.history.HealInsightModels;
import com.shaft.doctor.history.HealInsightsAggregator;
import com.shaft.doctor.history.LocalMuteModels;
import com.shaft.doctor.history.LocalMuteStore;
import com.shaft.doctor.history.SmartTagModels;
import com.shaft.doctor.history.SmartTagsComputer;
import com.shaft.doctor.history.UniqueErrorClusterer;
import com.shaft.doctor.label.ConfirmedCauseLabelModels;
import com.shaft.doctor.label.ConfirmedCauseLabelStore;
import org.jspecify.annotations.Nullable;
import tools.jackson.databind.JsonNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Stream;

/**
 * Offline failure-intelligence bridge delegating directly to canonical {@code shaft-doctor} APIs
 * ({@link AllureHistoryIngestor}, {@link DualFlakeComputer}, {@link UniqueErrorClusterer},
 * {@link SmartTagsComputer}, {@link ConfirmedCauseLabelStore}, {@link LocalMuteStore}, and
 * {@link HealInsightsAggregator}). Strictly read-only on {@code src/}.
 */
public final class DoctorAnalyticsBridge {

    private final Path repoRoot;
    private final ResultInspector resultInspector;

    /** Creates a Doctor/Heal analytics bridge rooted at {@code repoRoot}. */
    public DoctorAnalyticsBridge(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.resultInspector = new ResultInspector(this.repoRoot);
    }

    /**
     * Computes unified failure intelligence for the current workspace or an archived run.
     *
     * @param archiveFolder optional archive folder under {@code target/run-archive/}
     * @param window        max newest launches for flake/smart-tag analysis (default 10)
     * @param threshold     minimum pass/fail flips to mark flaky (default 3)
     * @return unified analytics response map
     */
    public Map<String, Object> analyze(@Nullable String archiveFolder, int window, int threshold) {
        int safeWindow = window <= 0 ? DualFlakeComputer.DEFAULT_WINDOW : Math.min(window, 50);
        int safeThreshold = threshold <= 0 ? DualFlakeComputer.DEFAULT_TRANSITION_THRESHOLD : threshold;
        String cleanArchive = archiveFolder == null ? "" : archiveFolder.trim();
        Path allureDir = resultInspector.resolveTargetAllureDir(cleanArchive);
        Path doctorJson = findDoctorJson();

        AllureHistoryModels.HistoryView history = ingestHistoryWithArchiveFallback(
                allureDir, doctorJson, safeWindow);
        FlakeModels.FlakeTable flakes = DualFlakeComputer.compute(history, safeWindow, safeThreshold);
        ErrorClusterModels.ClusterTable clusters = UniqueErrorClusterer.cluster(allureDir, doctorJson);
        SmartTagModels.SmartTagTable smartTags = SmartTagsComputer.compute(history, safeWindow, safeThreshold);
        Map<String, Object> doctorLabels = buildDoctorLabelsView(clusters);
        LocalMuteModels.MuteTable mutes = LocalMuteStore.open(
                LocalMuteStore.defaultStorePath(repoRoot)).list();
        Map<String, Object> healInsights = buildHealInsightsView();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("source", cleanArchive.isEmpty() ? "current" : cleanArchive);
        out.put("window", safeWindow);
        out.put("threshold", safeThreshold);
        out.put("history", Map.of(
                "empty", history.empty(),
                "emptyMessage", history.emptyMessage(),
                "launchCount", history.launchCount(),
                "testCount", history.tests().size(),
                "retryGroupCount", history.retries().size(),
                "warnings", history.warnings()));
        out.put("flakes", flakes);
        out.put("errorClusters", clusters);
        out.put("smartTags", smartTags);
        out.put("doctorLabels", doctorLabels);
        out.put("mutes", mutes);
        out.put("healInsights", healInsights);
        return out;
    }

    /**
     * Persists a user-confirmed Doctor cause category into {@code .shaft/doctor-confirmed-labels.json}.
     */
    public Map<String, Object> confirmLabel(String signature, String causeToken) {
        ConfirmedCauseLabelModels.ConfirmResult result =
                ConfirmedCauseLabelStore.confirm(repoRoot, signature, causeToken, "");
        if (!"ok".equals(result.status())) {
            throw new IllegalArgumentException(result.message());
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("result", result);
        out.put("doctorLabels", readPersistedLabels());
        return out;
    }

    /**
     * Adds, removes, or observes a local test mute via {@link LocalMuteStore}.
     * Never modifies Maven Surefire excludes.
     */
    public Map<String, Object> updateMute(Map<String, Object> body) {
        String action = DashboardJson.str(body, "action", "mute").trim().toLowerCase(Locale.ROOT);
        String testId = DashboardJson.str(body, "testId", "").trim();
        LocalMuteStore store = LocalMuteStore.open(LocalMuteStore.defaultStorePath(repoRoot));
        LocalMuteModels.MuteTable table = switch (action) {
            case "unmute" -> store.unmute(testId);
            case "observe" -> store.observe(testId, DashboardJson.bool(body, "passed", true));
            case "mute" -> {
                String reason = DashboardJson.str(body, "reason", "").trim();
                int recoverAfter = DashboardJson.intVal(
                        body.get("recoverAfterPasses"), LocalMuteModels.DEFAULT_RECOVER_AFTER_PASSES);
                yield store.mute(testId, reason, recoverAfter, Boolean.FALSE);
            }
            default -> throw new IllegalArgumentException("Unsupported mute action: " + action);
        };
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("action", action);
        out.put("mutes", table);
        return out;
    }

    private AllureHistoryModels.HistoryView ingestHistoryWithArchiveFallback(
            Path allureDir, Path doctorJson, int window) {
        Path existingHistory = findExistingHistoryJsonl(allureDir);
        if (existingHistory != null) {
            return AllureHistoryIngestor.ingest(existingHistory, doctorJson, allureDir, window);
        }
        Path tempHistory = synthesizeArchiveHistoryTempFile(allureDir);
        if (tempHistory == null) {
            return AllureHistoryIngestor.ingest(
                    repoRoot.resolve("target/history.jsonl"), doctorJson, allureDir, window);
        }
        try {
            return AllureHistoryIngestor.ingest(tempHistory, doctorJson, allureDir, window);
        } finally {
            try {
                Files.deleteIfExists(tempHistory);
            } catch (IOException ignored) {
                // Best-effort cleanup of temporary synthesized history file.
            }
        }
    }

    private @Nullable Path findExistingHistoryJsonl(Path allureDir) {
        for (Path candidate : List.of(
                repoRoot.resolve("target/history.jsonl"),
                allureDir.resolve("history.jsonl"),
                repoRoot.resolve(".shaft/allure/history.jsonl"))) {
            if (Files.isRegularFile(candidate) && !Files.isSymbolicLink(candidate)) {
                return candidate;
            }
        }
        return null;
    }

    private @Nullable Path synthesizeArchiveHistoryTempFile(Path currentAllureDir) {
        Path archiveRoot = repoRoot.resolve("target/run-archive");
        if (!Files.isDirectory(archiveRoot)) {
            return null;
        }
        List<Path> launchDirs = collectArchiveLaunchDirs(archiveRoot);
        if (launchDirs == null) {
            return null;
        }
        if (Files.isDirectory(currentAllureDir) && hasResultJson(currentAllureDir)
                && !launchDirs.contains(currentAllureDir)) {
            launchDirs.add(currentAllureDir);
        }
        if (launchDirs.isEmpty()) {
            return null;
        }
        return writeHistoryTempFile(launchDirs);
    }

    private @Nullable List<Path> collectArchiveLaunchDirs(Path archiveRoot) {
        List<Path> launchDirs = new ArrayList<>();
        try (Stream<Path> s = Files.list(archiveRoot)) {
            s.filter(p -> Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)
                            && !Files.isSymbolicLink(p)
                            && !DashboardJson.fileNameOf(p).startsWith("."))
                    .sorted(Comparator.comparing(DashboardJson::fileNameOf))
                    .forEach(dir -> {
                        Path nested = dir.resolve("allure-results");
                        Path resolved = Files.isDirectory(nested) ? nested : dir;
                        if (hasResultJson(resolved)) {
                            launchDirs.add(resolved);
                        }
                    });
            return launchDirs;
        } catch (IOException ignored) {
            return null;
        }
    }

    private @Nullable Path writeHistoryTempFile(List<Path> launchDirs) {
        try {
            Path temp = Files.createTempFile("shaft-dash-history-", ".jsonl");
            List<String> lines = new ArrayList<>(launchDirs.size());
            long baseTs = 1_700_000_000_000L;
            for (int i = 0; i < launchDirs.size(); i++) {
                String line = buildHistoryLine(launchDirs.get(i), i, baseTs + (i * 1000L));
                if (line != null) {
                    lines.add(line);
                }
            }
            if (lines.isEmpty()) {
                Files.deleteIfExists(temp);
                return null;
            }
            Files.write(temp, lines, StandardCharsets.UTF_8);
            return temp;
        } catch (IOException ignored) {
            return null;
        }
    }

    private @Nullable String buildHistoryLine(Path resultsDir, int index, long timestamp) {
        Map<String, Map<String, Object>> testResults = new LinkedHashMap<>();
        try (Stream<Path> s = Files.list(resultsDir)) {
            List<Path> files = s.filter(p -> Files.isRegularFile(p) && !Files.isSymbolicLink(p))
                    .filter(p -> DashboardJson.fileNameOf(p).endsWith("-result.json"))
                    .sorted()
                    .toList();
            for (Path file : files) {
                addResultToLaunchMap(file, testResults);
            }
        } catch (IOException ignored) {
            return null;
        }
        if (testResults.isEmpty()) {
            return null;
        }
        Map<String, Object> launch = new LinkedHashMap<>();
        launch.put("uuid", "archive-launch-" + index + "-" + DashboardJson.fileNameOf(resultsDir));
        Path parent = resultsDir.getParent();
        launch.put("name", DashboardJson.fileNameOf(parent != null ? parent : resultsDir));
        launch.put("timestamp", timestamp);
        launch.put("testResults", testResults);
        return DashboardJson.stringify(launch);
    }

    private static void addResultToLaunchMap(Path file, Map<String, Map<String, Object>> testResults) {
        try {
            JsonNode node = DashboardJson.MAPPER.readTree(Files.readString(file, StandardCharsets.UTF_8));
            String name = node.path("name").asText("");
            String fullName = node.path("fullName").asText("");
            String historyId = node.path("historyId").asText("");
            if (historyId.isBlank()) {
                historyId = !fullName.isBlank() ? fullName : name;
            }
            if (historyId.isBlank()) {
                return;
            }
            String status = node.path("status").asText("").toLowerCase(Locale.ROOT);
            long start = node.path("start").asLong(0L);
            long stop = node.path("stop").asLong(0L);
            long duration = Math.max(0L, stop - start);
            Map<String, Object> entry = new LinkedHashMap<>();
            entry.put("historyId", historyId);
            entry.put("name", name);
            entry.put("fullName", fullName);
            entry.put("status", status);
            entry.put("duration", duration);
            String msg = node.path("statusDetails").path("message").asText("");
            if (!msg.isBlank()) {
                entry.put("statusDetails", Map.of("message", msg));
            }
            testResults.put(historyId, entry);
        } catch (IOException | RuntimeException ignored) {
            // Skip malformed Allure result JSON.
        }
    }

    private static boolean hasResultJson(Path dir) {
        try (Stream<Path> s = Files.list(dir)) {
            return s.anyMatch(p -> DashboardJson.fileNameOf(p).endsWith("-result.json"));
        } catch (IOException e) {
            return false;
        }
    }

    private Path findDoctorJson() {
        for (Path candidate : List.of(
                repoRoot.resolve("target/shaft-doctor/doctor-report.json"),
                repoRoot.resolve(".shaft/doctor-report.json"),
                repoRoot.resolve("target/doctor-report.json"))) {
            if (Files.isRegularFile(candidate) && !Files.isSymbolicLink(candidate)) {
                return candidate;
            }
        }
        return repoRoot.resolve("target/shaft-doctor/doctor-report.json");
    }

    private Map<String, Object> buildDoctorLabelsView(ErrorClusterModels.ClusterTable clusters) {
        Map<String, Object> out = readPersistedLabels();
        Map<String, Object> clusterSuggestions = new LinkedHashMap<>();
        for (ErrorClusterModels.ErrorCluster cluster : clusters.clusters()) {
            ConfirmedCauseLabelModels.Suggestion sug =
                    ConfirmedCauseLabelStore.suggest(repoRoot, cluster.signatureKey());
            if (sug.matched()) {
                clusterSuggestions.put(cluster.signatureKey(), sug);
            }
        }
        out.put("suggestions", clusterSuggestions);
        out.put("categories", List.of("PRODUCT", "TEST", "ENVIRONMENT", "LOCATOR", "TIMING"));
        return out;
    }

    private Map<String, Object> readPersistedLabels() {
        Path storePath = ConfirmedCauseLabelStore.storePath(repoRoot);
        ConfirmedCauseLabelModels.StoreDocument doc = ConfirmedCauseLabelModels.StoreDocument.empty();
        if (Files.isRegularFile(storePath) && !Files.isSymbolicLink(storePath)) {
            try {
                String raw = Files.readString(storePath, StandardCharsets.UTF_8).strip();
                if (!raw.isEmpty()) {
                    ConfirmedCauseLabelModels.StoreDocument parsed =
                            DashboardJson.MAPPER.readValue(raw, ConfirmedCauseLabelModels.StoreDocument.class);
                    if (parsed != null) {
                        doc = parsed;
                    }
                }
            } catch (IOException | RuntimeException ignored) {
                // Unreadable label store yields empty view safely.
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("storePath", ConfirmedCauseLabelStore.RELATIVE);
        out.put("labels", doc.labels());
        return out;
    }

    private Map<String, Object> buildHealInsightsView() {
        Path reportsDir = repoRoot.resolve("target/shaft-heal/reports");
        Path proposalsDir = repoRoot.resolve(".shaft/doctor-proposals");
        HealInsightModels.HealInsightsTable table = HealInsightsAggregator.aggregate(reportsDir, proposalsDir);

        List<Map<String, Object>> enriched = new ArrayList<>(table.insights().size());
        for (HealInsightModels.HealInsight insight : table.insights()) {
            enriched.add(enrichInsight(insight));
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", table.schemaVersion());
        out.put("empty", table.empty());
        out.put("emptyMessage", table.emptyMessage());
        out.put("reportsPath", table.reportsPath());
        out.put("proposalsPath", table.proposalsPath());
        out.put("totalReports", table.totalReports());
        out.put("statusCounts", table.statusCounts());
        out.put("insights", enriched);
        out.put("warnings", table.warnings());
        out.put("readOnly", true);
        return out;
    }

    private Map<String, Object> enrichInsight(HealInsightModels.HealInsight insight) {
        Map<String, Object> row = new LinkedHashMap<>();
        row.put("attemptId", insight.attemptId());
        row.put("status", insight.status());
        row.put("originalLocator", insight.originalLocator());
        row.put("proposedLocator", insight.proposedLocator());
        row.put("confidence", insight.confidence());
        row.put("actionOutcome", insight.actionOutcome());
        row.put("postActionVerification", insight.postActionVerification());
        row.put("reason", insight.reason());
        row.put("canProposeSourcePatch", insight.canProposeSourcePatch());
        row.put("primaryAction", insight.primaryAction().name());
        row.put("primaryActionLabel", insight.primaryActionLabel());
        row.put("sourcePatchProposed", insight.sourcePatchProposed());
        row.put("reviewDiff", insight.canProposeSourcePatch() ? buildReadOnlyDiff(insight) : "");
        return row;
    }

    private String buildReadOnlyDiff(HealInsightModels.HealInsight insight) {
        String proposalDiff = readProposalManifestDiff(insight.proposalManifestPath());
        if (!proposalDiff.isBlank()) {
            return proposalDiff;
        }
        String orig = insight.originalLocator();
        String prop = insight.proposedLocator();
        if (orig.isBlank() && prop.isBlank()) {
            return "";
        }
        return "--- original\n+++ healed (review-only; copy to apply manually)\n@@ -1 +1 @@\n-"
                + orig + "\n+" + prop;
    }

    private String readProposalManifestDiff(String manifestPath) {
        if (manifestPath == null || manifestPath.isBlank()) {
            return "";
        }
        try {
            Path p = Path.of(manifestPath).toRealPath();
            if (!p.startsWith(repoRoot.toRealPath()) || Files.isSymbolicLink(p) || !Files.isRegularFile(p)) {
                return "";
            }
            JsonNode node = DashboardJson.MAPPER.readTree(Files.readString(p, StandardCharsets.UTF_8));
            String sourcePath = node.path("sourcePath").asText("source");
            String origExpr = node.path("originalExpression").asText("");
            String propExpr = node.path("proposedExpression").asText("");
            int line = node.path("sourceLine").asInt(1);
            if (origExpr.isBlank() && propExpr.isBlank()) {
                return "";
            }
            return "--- a/" + sourcePath + "\n+++ b/" + sourcePath + "\n@@ -" + line + ",1 +" + line + ",1 @@\n-"
                    + origExpr + "\n+" + propExpr;
        } catch (IOException | RuntimeException ignored) {
            return "";
        }
    }
}
