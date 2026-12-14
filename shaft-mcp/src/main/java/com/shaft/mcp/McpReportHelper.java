package com.shaft.mcp;

import com.shaft.doctor.history.AllureHistoryIngestor;
import com.shaft.doctor.history.AllureHistoryModels;
import com.shaft.doctor.history.DualFlakeComputer;
import com.shaft.doctor.history.ErrorClusterModels;
import com.shaft.doctor.history.FlakeModels;
import com.shaft.doctor.history.HealInsightModels;
import com.shaft.doctor.history.HealInsightsAggregator;
import com.shaft.doctor.history.LocalMuteModels;
import com.shaft.doctor.history.LocalMuteStore;
import com.shaft.doctor.history.ReportSummaryComputer;
import com.shaft.doctor.history.ReportSummaryModels;
import com.shaft.doctor.history.SmartTagModels;
import com.shaft.doctor.history.SmartTagsComputer;
import com.shaft.doctor.history.UniqueErrorClusterer;
import com.shaft.doctor.retro.DurableStatePaths;
import com.shaft.doctor.shard.MergedReport;
import com.shaft.doctor.shard.ShardMerger;
import org.jspecify.annotations.Nullable;
import org.springframework.stereotype.Component;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Objects;

/**
 * Spring-injected helper executing reporting, shard-merge, flake, cluster, heal, and mute
 * operations delegated from {@link TraceService}.
 */
@Component
class McpReportHelper {

    MergedReport reportMergeShards(
            McpWorkspacePolicy workspacePolicy,
            List<String> shardBlobPaths,
            @Nullable String outputDirectory) {
        List<Path> shardRoots = workspacePolicy.existingList(shardBlobPaths, "Shard blob path");
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("target/shaft-merged-report", "Merged report output directory")
                : workspacePolicy.output(outputDirectory, "Merged report output directory");
        return ShardMerger.merge(shardRoots, output);
    }

    AllureHistoryModels.HistoryView reportHistory(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String historyPath,
            @Nullable String doctorReportPath,
            @Nullable String allureResultsPath,
            @Nullable Integer limitPerHistoryId) {
        Path history = resolveOptionalReadable(workspacePolicy, historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(workspacePolicy, doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        return AllureHistoryIngestor.ingest(history, doctor, results, limit);
    }

    FlakeModels.FlakeTable reportFlake(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String historyPath,
            @Nullable String doctorReportPath,
            @Nullable String allureResultsPath,
            @Nullable Integer limitPerHistoryId,
            @Nullable Integer transitionThreshold) {
        Path history = resolveOptionalReadable(workspacePolicy, historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(workspacePolicy, doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        int threshold = transitionThreshold == null ? 3 : transitionThreshold;
        AllureHistoryModels.HistoryView view = AllureHistoryIngestor.ingest(history, doctor, results, limit);
        return DualFlakeComputer.compute(view, limit, threshold);
    }

    SmartTagModels.SmartTagTable reportSmartTags(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String historyPath,
            @Nullable String doctorReportPath,
            @Nullable String allureResultsPath,
            @Nullable Integer limitPerHistoryId,
            @Nullable Integer flakyTransitionThreshold) {
        Path history = resolveOptionalReadable(workspacePolicy, historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(workspacePolicy, doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        int threshold = flakyTransitionThreshold == null ? 3 : flakyTransitionThreshold;
        AllureHistoryModels.HistoryView view = AllureHistoryIngestor.ingest(history, doctor, results, limit);
        return SmartTagsComputer.compute(view, limit, threshold);
    }

    ErrorClusterModels.ClusterTable reportClusters(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String allureResultsPath,
            @Nullable String doctorReportPath) {
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        Path doctor = resolveOptionalReadable(workspacePolicy, doctorReportPath, null, "Doctor report JSON");
        return UniqueErrorClusterer.cluster(results, doctor);
    }

    HealInsightModels.HealInsightsTable reportHeal(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String reportsPath,
            @Nullable String proposalsPath) {
        Path reports = resolveOptionalReadable(workspacePolicy, reportsPath, "target/shaft-heal/reports", "SHAFT Heal reports directory");
        Path proposals = resolveOptionalReadable(
                workspacePolicy, proposalsPath, "target/shaft-doctor/healing-proposals",
                "SHAFT Heal proposal manifests directory");
        return HealInsightsAggregator.aggregate(reports, proposals);
    }

    ReportSummaryModels.OpenView reportOpen(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String reportPath,
            @Nullable String allureResultsPath,
            @Nullable Boolean openInBrowser) {
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        Path report = resolveExplicitReport(workspacePolicy, reportPath);
        if (report == null) {
            report = McpAllureResultsLocator.latestReport(workspacePolicy.root()).orElse(null);
        }
        if (results == null) {
            results = McpAllureResultsLocator.latest(workspacePolicy.root());
        }
        boolean wantOpen = openInBrowser == null || openInBrowser;
        boolean opened = report != null && wantOpen && browseHtml(report);
        ReportSummaryModels.OpenView view = ReportSummaryComputer.openView(report, results, opened);
        if (!view.empty()) {
            return new ReportSummaryModels.OpenView(
                    view.schemaVersion(),
                    false,
                    "",
                    relativeOrAbsolute(workspacePolicy, report),
                    results == null ? "" : relativeOrAbsolute(workspacePolicy, results),
                    opened,
                    "",
                    view.warnings());
        }
        return view;
    }

    ReportSummaryModels.SummaryView reportSummary(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String allureResultsPath,
            @Nullable String reportPath,
            @Nullable String historyPath,
            @Nullable String doctorReportPath,
            @Nullable String healReportsPath,
            @Nullable String healProposalsPath) {
        Path results = resolveSummaryAllureResults(workspacePolicy, allureResultsPath);
        Path report = resolveSummaryReport(workspacePolicy, reportPath);
        Path history = resolveOptionalReadable(workspacePolicy, historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(workspacePolicy, doctorReportPath, null, "Doctor report JSON");
        Path healReports = resolveOptionalReadable(workspacePolicy, healReportsPath, "target/shaft-heal/reports", "SHAFT Heal reports directory");
        Path healProposals = resolveOptionalReadable(
                workspacePolicy, healProposalsPath, "target/shaft-doctor/healing-proposals",
                "SHAFT Heal proposal manifests directory");
        ReportSummaryModels.SummaryView view = ReportSummaryComputer.compute(
                results, report, history, doctor, healReports, healProposals);
        if (view.empty()) {
            return view;
        }
        return new ReportSummaryModels.SummaryView(
                view.schemaVersion(),
                false,
                "",
                results == null ? view.allureResultsPath() : relativeOrAbsolute(workspacePolicy, results),
                report == null ? view.reportPath() : relativeOrAbsolute(workspacePolicy, report),
                view.counts(),
                view.flakeRetryHiddenCount(),
                view.flakeTransitionsCount(),
                view.healRecoveredCount(),
                view.healAmbiguousCount(),
                view.healNoCandidatesCount(),
                view.engineerSummary(),
                view.stakeholderSummary(),
                view.warnings());
    }

    LocalMuteModels.MuteTable reportMute(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String action,
            @Nullable String testId,
            @Nullable String reason,
            @Nullable String muteStorePath,
            @Nullable Integer recoverAfterPasses,
            @Nullable Boolean passed,
            @Nullable Boolean writeSurefireExcludes) {
        String act = action == null || action.isBlank() ? "list" : action.trim().toLowerCase(Locale.ROOT);
        LocalMuteStore store = LocalMuteStore.open(
                resolveMuteStorePath(workspacePolicy, muteStorePath),
                recoverAfterPasses == null ? LocalMuteModels.DEFAULT_RECOVER_AFTER_PASSES : recoverAfterPasses);
        return dispatchMuteAction(act, store, testId, reason, recoverAfterPasses, passed, writeSurefireExcludes, action);
    }

    private static @Nullable Path resolveSummaryAllureResults(
            McpWorkspacePolicy workspacePolicy, @Nullable String allureResultsPath) {
        Path results = resolveOptionalReadable(workspacePolicy, allureResultsPath, "target/allure-results", "Allure results directory");
        if (results == null || !Files.isDirectory(results)) {
            Path discovered = McpAllureResultsLocator.latest(workspacePolicy.root());
            if (discovered != null) {
                return discovered;
            }
        }
        return results;
    }

    private static @Nullable Path resolveSummaryReport(
            McpWorkspacePolicy workspacePolicy, @Nullable String reportPath) {
        Path report = resolveExplicitReport(workspacePolicy, reportPath);
        return report != null ? report : McpAllureResultsLocator.latestReport(workspacePolicy.root()).orElse(null);
    }

    private static LocalMuteModels.MuteTable dispatchMuteAction(
            String act,
            LocalMuteStore store,
            @Nullable String testId,
            @Nullable String reason,
            @Nullable Integer recoverAfterPasses,
            @Nullable Boolean passed,
            @Nullable Boolean writeSurefireExcludes,
            @Nullable String originalAction) {
        return switch (act) {
            case "mute", "add", "quarantine" -> performMute(store, testId, reason, recoverAfterPasses, writeSurefireExcludes);
            case "unmute", "remove", "clear" -> store.unmute(Objects.requireNonNullElse(testId, ""));
            case "observe", "record", "outcome" -> observeMute(store, Objects.requireNonNullElse(testId, ""), passed);
            case "list", "mutes", "status" -> store.list();
            default -> throw new IllegalArgumentException(
                    "Unknown report_mute action '" + originalAction + "'. Use mute, unmute, list, or observe.");
        };
    }

    private static LocalMuteModels.MuteTable performMute(
            LocalMuteStore store,
            @Nullable String testId,
            @Nullable String reason,
            @Nullable Integer recoverAfterPasses,
            @Nullable Boolean writeSurefireExcludes) {
        return store.mute(
                Objects.requireNonNullElse(testId, ""),
                Objects.requireNonNullElse(reason, ""),
                Objects.requireNonNullElse(recoverAfterPasses, LocalMuteModels.DEFAULT_RECOVER_AFTER_PASSES),
                Boolean.TRUE.equals(writeSurefireExcludes));
    }

    private static LocalMuteModels.MuteTable observeMute(LocalMuteStore store, String testId, @Nullable Boolean passed) {
        if (passed == null) {
            throw new IllegalArgumentException("passed=true|false is required for action=observe");
        }
        return store.observe(testId, passed);
    }

    private static Path resolveMuteStorePath(McpWorkspacePolicy workspacePolicy, @Nullable String muteStorePath) {
        if (muteStorePath == null || muteStorePath.isBlank()) {
            return LocalMuteStore.defaultStorePath(workspacePolicy.root());
        }
        return workspacePolicy.output(muteStorePath.trim(), "Local mute store");
    }

    private static @Nullable Path resolveExplicitReport(McpWorkspacePolicy workspacePolicy, @Nullable String reportPath) {
        if (reportPath == null || reportPath.isBlank()) {
            return null;
        }
        Path candidate = workspacePolicy.output(reportPath.trim(), "Allure HTML report");
        return Files.isRegularFile(candidate) ? candidate : null;
    }

    static String relativeOrAbsolute(McpWorkspacePolicy workspacePolicy, @Nullable Path path) {
        if (path == null) {
            return "";
        }
        try {
            Path root = workspacePolicy.root();
            Path absolute = path.toAbsolutePath().normalize();
            if (absolute.startsWith(root)) {
                return relative(workspacePolicy, absolute);
            }
        } catch (RuntimeException ignored) {
            // fall through to absolute path
        }
        return path.toAbsolutePath().normalize().toString().replace('\\', '/');
    }

    static String relative(McpWorkspacePolicy workspacePolicy, Path path) {
        Path absolute = path.toAbsolutePath().normalize();
        if (absolute.startsWith(workspacePolicy.root())) {
            return workspacePolicy.root().relativize(absolute).toString().replace('\\', '/');
        }
        Path fileName = path.getFileName();
        return fileName != null ? fileName.toString() : absolute.toString();
    }

    private static boolean browseHtml(Path report) {
        try {
            if (!java.awt.Desktop.isDesktopSupported()) {
                return false;
            }
            java.awt.Desktop desktop = java.awt.Desktop.getDesktop();
            if (!desktop.isSupported(java.awt.Desktop.Action.BROWSE)) {
                return false;
            }
            desktop.browse(report.toUri());
            return true;
        } catch (Exception exception) {
            return false;
        }
    }

    private static @Nullable Path resolveOptionalReadable(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String value,
            @Nullable String defaultRelative,
            String label) {
        if (value != null && !value.isBlank()) {
            return workspacePolicy.output(value.trim(), label);
        }
        if (defaultRelative == null || defaultRelative.isBlank()) {
            return null;
        }
        return resolveDefaultReadablePath(workspacePolicy, defaultRelative, label);
    }

    private static Path resolveDefaultReadablePath(
            McpWorkspacePolicy workspacePolicy, String defaultRelative, String label) {
        Path root = workspacePolicy.root();
        Path primary = workspacePolicy.output(defaultRelative, label);
        return switch (defaultRelative) {
            case "target/allure-results" -> resolveAllureResultsDir(root, primary);
            case "target/history.jsonl" ->
                    DurableStatePaths.resolveReadableFile(primary, DurableStatePaths.allureHistoryFile(root));
            case "target/shaft-heal/reports" ->
                    preferDurableDirectory(primary, DurableStatePaths.healReportsDir(root));
            case "target/shaft-doctor/healing-proposals" ->
                    preferDurableDirectory(primary, DurableStatePaths.doctorProposalsDir(root));
            default -> primary;
        };
    }

    private static Path resolveAllureResultsDir(Path root, Path primary) {
        if (Files.isDirectory(primary)) {
            return primary;
        }
        Path discovered = McpAllureResultsLocator.latest(root);
        return discovered != null ? discovered : primary;
    }

    private static Path preferDurableDirectory(Path primary, Path durableFallback) {
        return !Files.isDirectory(primary) && Files.isDirectory(durableFallback) ? durableFallback : primary;
    }
}
