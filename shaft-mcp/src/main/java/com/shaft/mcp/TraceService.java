package com.shaft.mcp;

import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import com.shaft.doctor.history.AllureHistoryModels;
import com.shaft.doctor.history.ErrorClusterModels;
import com.shaft.doctor.history.FlakeModels;
import com.shaft.doctor.history.HealInsightModels;
import com.shaft.doctor.history.LocalMuteModels;
import com.shaft.doctor.history.ReportSummaryModels;
import com.shaft.doctor.history.SmartTagModels;
import com.shaft.doctor.shard.FlakyCluster;
import com.shaft.doctor.shard.MergedReport;
import com.shaft.doctor.shard.ShardIntelligence;
import com.shaft.doctor.retro.DurableStatePaths;
import com.shaft.doctor.retro.RetroModels;
import com.shaft.tools.io.EngineReportingFacade;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

/**
 * MCP tools for persisted SHAFT trace discovery, reading, and deterministic failure analysis.
 */
@Service
public class TraceService {
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final int DEFAULT_LATEST_LIMIT = 5;
    private static final int MAX_LATEST_LIMIT = 50;
    private static final int DEFAULT_MAX_CHARACTERS = 20_000;
    private static final int MAX_CHARACTERS = 100_000;
    private static final int MAX_TRACE_JSON_BYTES = 64 * 1024 * 1024;
    private static final long MAX_VIEWER_BYTES = 64L * 1024 * 1024;

    private final McpWorkspacePolicy workspacePolicy;
    private final McpDoctorRemediationService remediationService;
    private final McpReportHelper reportHelper;
    private final McpRetroHelper retroHelper;
    private final McpTraceAnalysisHelper analysisHelper;

    /**
     * Creates the default local MCP trace service.
     */
    public TraceService() {
        this(McpWorkspacePolicy.current(), new McpDoctorRemediationService());
    }

    @Autowired
    TraceService(McpReportHelper reportHelper, McpRetroHelper retroHelper, McpTraceAnalysisHelper analysisHelper) {
        this(McpWorkspacePolicy.current(), new McpDoctorRemediationService(), reportHelper, retroHelper, analysisHelper);
    }

    TraceService(McpWorkspacePolicy workspacePolicy, McpDoctorRemediationService remediationService) {
        this(workspacePolicy, remediationService, new McpReportHelper(), new McpRetroHelper(), new McpTraceAnalysisHelper());
    }

    TraceService(
            McpWorkspacePolicy workspacePolicy,
            McpDoctorRemediationService remediationService,
            McpReportHelper reportHelper,
            McpRetroHelper retroHelper,
            McpTraceAnalysisHelper analysisHelper) {
        this.workspacePolicy = workspacePolicy;
        this.remediationService = remediationService;
        this.reportHelper = reportHelper;
        this.retroHelper = retroHelper;
        this.analysisHelper = analysisHelper;
    }

    private static final int MAX_TRACE_SCAN_DEPTH = 5;
    private static final Set<String> SKIPPED_SCAN_DIRS = Set.of(
            ".git", ".idea", ".gradle", "node_modules", ".m2", ".venv", "venv");

    /**
     * Lists recent persisted SHAFT trace indexes across {@code .shaft/state/traces} and
     * multi-module {@code <module>/target/shaft-traces} directories (depth {@code <= 5}).
     *
     * @param maxResults optional maximum trace indexes to return (default 5, max 50)
     * @return recent trace index metadata
     */
    @Tool(name = "trace_latest", description = "returns recent persisted SHAFT trace indexes from .shaft/state/traces and **/target/shaft-traces")
    public McpTraceLatestResult traceLatest(@Nullable @ToolParam(required = false) Integer maxResults) {
        return traceLatest(maxResults == null ? DEFAULT_LATEST_LIMIT : maxResults.intValue());
    }

    /**
     * Lists recent persisted SHAFT trace indexes with a primitive limit for binary compatibility.
     *
     * @param maxResults maximum trace indexes to return
     * @return recent trace index metadata
     */
    public McpTraceLatestResult traceLatest(int maxResults) {
        List<String> warnings = new ArrayList<>();
        List<Path> traceRoots = discoverTraceRoots(warnings);
        if (traceRoots.isEmpty() && warnings.isEmpty()) {
            return new McpTraceLatestResult("1.0", List.of(),
                    List.of("No SHAFT traces were found under .shaft/state/traces or target/shaft-traces."));
        }
        Map<String, TraceIndex> deduplicated = new LinkedHashMap<>();
        List<TraceIndex> collected = new ArrayList<>();
        for (Path traceRoot : traceRoots) {
            collectTraceIndexesFromRoot(traceRoot, 0, collected, warnings);
        }
        collected.sort((left, right) -> compareTraceIndexes(left, right));
        for (TraceIndex candidate : collected) {
            String key = candidate.record().testId().isBlank()
                    ? candidate.record().tracePath()
                    : candidate.record().testId();
            deduplicated.putIfAbsent(key, candidate);
        }
        int limit = maxResults <= 0 ? DEFAULT_LATEST_LIMIT : Math.min(maxResults, MAX_LATEST_LIMIT);
        List<McpTraceIndexRecord> traces = deduplicated.values().stream()
                .limit(limit)
                .map(TraceIndex::record)
                .toList();
        if (traces.isEmpty() && warnings.isEmpty()) {
            warnings.add("No SHAFT trace indexes were found under .shaft/state/traces or target/shaft-traces.");
        }
        return new McpTraceLatestResult("1.0", traces, warnings);
    }

    private List<Path> discoverTraceRoots(List<String> warnings) {
        List<Path> roots = new ArrayList<>();
        Path workspaceRoot = workspacePolicy.root();
        Path primaryTarget = workspaceRoot.resolve("target/shaft-traces").normalize();
        if (Files.isDirectory(primaryTarget)) {
            roots.add(primaryTarget);
        }
        Path targetDurableTraces = workspaceRoot.resolve("target/.shaft/state/traces").normalize();
        if (Files.isDirectory(targetDurableTraces)) {
            roots.add(targetDurableTraces);
        }
        Path durableRoot = DurableStatePaths.tracesDir(workspaceRoot);
        if (Files.isDirectory(durableRoot)) {
            roots.add(durableRoot);
        }
        scanForModuleTraceRoots(workspaceRoot, 0, roots, warnings);
        return roots;
    }

    private void scanForModuleTraceRoots(Path dir, int depth, List<Path> roots, List<String> warnings) {
        if (depth > MAX_TRACE_SCAN_DEPTH || !Files.isDirectory(dir)) {
            return;
        }
        try (DirectoryStream<Path> stream = Files.newDirectoryStream(dir)) {
            for (Path child : stream) {
                visitScanChildDirectory(child, depth, roots, warnings);
            }
        } catch (IOException exception) {
            warnings.add("Could not scan " + relativeOrAbsolute(dir) + ": " + exception.getMessage());
        }
    }

    private void visitScanChildDirectory(Path child, int depth, List<Path> roots, List<String> warnings) {
        if (!Files.isDirectory(child)) {
            return;
        }
        Path fn = child.getFileName();
        String name = fn == null ? "" : fn.toString();
        if (shouldSkipScanDir(name)) {
            return;
        }
        if ("shaft-traces".equals(name) && isTargetParent(child)) {
            addUniqueNormalizedRoot(child, roots);
        } else if (depth < MAX_TRACE_SCAN_DEPTH) {
            scanForModuleTraceRoots(child, depth + 1, roots, warnings);
        }
    }

    private static boolean shouldSkipScanDir(String name) {
        return name.isEmpty() || ".shaft".equals(name) || SKIPPED_SCAN_DIRS.contains(name);
    }

    private static void addUniqueNormalizedRoot(Path child, List<Path> roots) {
        Path normalized = child.toAbsolutePath().normalize();
        if (!roots.contains(normalized)) {
            roots.add(normalized);
        }
    }

    private static boolean isTargetParent(Path child) {
        Path parent = child.getParent();
        return parent != null && parent.getFileName() != null
                && "target".equals(parent.getFileName().toString());
    }

    private void collectTraceIndexesFromRoot(
            Path dir, int depth, List<TraceIndex> indexes, List<String> warnings) {
        if (depth > 3 || !Files.isDirectory(dir)) {
            return;
        }
        try (DirectoryStream<Path> stream = Files.newDirectoryStream(dir)) {
            for (Path entry : stream) {
                String name = entry.getFileName() == null ? "" : entry.getFileName().toString();
                if (Files.isRegularFile(entry) && "index.json".equals(name)) {
                    readIndex(entry, warnings).ifPresent(indexes::add);
                } else if (Files.isDirectory(entry) && depth < 3) {
                    collectTraceIndexesFromRoot(entry, depth + 1, indexes, warnings);
                }
            }
        } catch (IOException exception) {
            warnings.add("Could not scan " + relativeOrAbsolute(dir) + ": " + exception.getMessage());
        }
    }

    private static int compareTraceIndexes(TraceIndex left, TraceIndex right) {
        int byTime = right.sortKey().compareTo(left.sortKey());
        if (byTime != 0) {
            return byTime;
        }
        boolean leftTarget = left.record().tracePath().contains("target/shaft-traces");
        boolean rightTarget = right.record().tracePath().contains("target/shaft-traces");
        if (leftTarget != rightTarget) {
            return leftTarget ? -1 : 1;
        }
        return left.record().tracePath().compareTo(right.record().tracePath());
    }

    /**
     * Reads a persisted trace JSON file, trace ZIP, trace directory, or index path with valid
     * structured JSON truncation and optional tail-step pagination.
     *
     * @param tracePath trace path inside the MCP workspace
     * @param maxCharacters optional maximum characters to return (default 20000, max 100000)
     * @param tailSteps optional count of trailing action/event steps to keep
     * @return bounded redacted valid-JSON trace content
     */
    @Tool(name = "trace_read", description = "returns redacted valid-JSON SHAFT trace output with structured maxCharacters truncation and optional tailSteps pagination")
    public McpTraceReadResult traceRead(
            String tracePath,
            @Nullable @ToolParam(required = false) Integer maxCharacters,
            @Nullable @ToolParam(required = false) Integer tailSteps) {
        McpTraceAnalysisHelper.TraceDocument trace = readTrace(tracePath);
        String redacted = McpTraceAnalysisHelper.redact(trace.content());
        int limit = characterLimit(maxCharacters == null ? 0 : maxCharacters.intValue());
        McpTraceSliceHelper.StructuredTraceSlice slice =
                McpTraceSliceHelper.sliceStructuredTraceJson(redacted, limit, tailSteps);
        List<String> warnings = new ArrayList<>();
        if (slice.truncated()) {
            warnings.add("Trace output was truncated as valid JSON within maxCharacters=" + limit + ".");
        }
        return new McpTraceReadResult(
                "1.0",
                relative(trace.path()),
                slice.json(),
                limit,
                slice.truncated(),
                warnings);
    }

    /**
     * Reads a persisted trace with a primitive character limit for binary compatibility.
     *
     * @param tracePath trace path inside the MCP workspace
     * @param maxCharacters maximum characters to return
     * @return bounded redacted valid-JSON trace content
     */
    public McpTraceReadResult traceRead(String tracePath, int maxCharacters) {
        return traceRead(tracePath, Integer.valueOf(maxCharacters), null);
    }

    /**
     * Summarizes a persisted SHAFT trace deterministically without provider calls.
     *
     * @param tracePath trace path inside the MCP workspace
     * @return deterministic failure summary
     */
    @Tool(name = "trace_summarize", description = "returns a deterministic summary of a persisted SHAFT trace without AI")
    public McpTraceSummary traceSummarize(String tracePath) {
        return toTraceSummary(analysisHelper.summarize(workspacePolicy, readTrace(tracePath)));
    }

    /**
     * Resolves (extracting from the trace ZIP if needed) the static offline "SHAFT Trace Report.html"
     * viewer for a persisted trace -- the same time-travel timeline / action-list / DOM-snapshot /
     * network / console viewer produced at trace-generation time, so callers (an IDE panel, a CI
     * step, or a human) can open a real file path without re-deriving the HTML themselves.
     *
     * @param tracePath trace path inside the MCP workspace (directory, index.json, or ZIP)
     * @return the resolved viewer HTML path and whether it had to be freshly extracted
     */
    @Tool(name = "trace_open_viewer", description = "resolves (extracting from the trace ZIP if needed) the offline SHAFT Trace Report HTML viewer for a persisted trace")
    public McpTraceViewerResult traceOpenViewer(String tracePath) {
        Path path = workspacePolicy.existing(tracePath, "Trace path");
        Path directory = Files.isDirectory(path) ? path : path.getParent();
        Path htmlPath = directory.resolve("SHAFT Trace Report.html");
        if (Files.isRegularFile(htmlPath)) {
            return new McpTraceViewerResult("1.0", relative(htmlPath), false, List.of());
        }
        Path archive = resolveArchiveForViewer(path, directory);
        if (archive == null) {
            return new McpTraceViewerResult("1.0", "", false,
                    List.of("No SHAFT Trace Report.html or trace ZIP was found for " + relative(path) + "."));
        }
        try {
            EngineReportingFacade.extractTraceArchiveEntry(
                    archive, "SHAFT Trace Report.html", htmlPath, MAX_VIEWER_BYTES);
            return new McpTraceViewerResult("1.0", relative(htmlPath), true, List.of());
        } catch (IOException exception) {
            String message = exception.getMessage() == null ? "" : exception.getMessage();
            if (message.toLowerCase(Locale.ROOT).contains("limit")) {
                return new McpTraceViewerResult("1.0", "", false,
                        List.of("Trace viewer exceeds the 64 MiB extraction limit."));
            }
            if (message.contains("does not contain") || message.contains("unsafe")) {
                return new McpTraceViewerResult("1.0", "", false,
                        List.of("Trace ZIP " + relative(archive) + " does not contain SHAFT Trace Report.html."));
            }
            return new McpTraceViewerResult("1.0", "", false,
                    List.of("Trace ZIP could not be read."));
        }
    }

    private static void copyBounded(InputStream input, OutputStream output, long maxBytes) throws IOException {
        byte[] buffer = new byte[16 * 1024];
        long retained = 0;
        int read;
        while ((read = input.read(buffer)) != -1) {
            if (retained > maxBytes - read) {
                throw new EntryTooLargeException();
            }
            output.write(buffer, 0, read);
            retained += read;
        }
    }

    private static final class EntryTooLargeException extends IOException {
    }

    /**
     * Merges N per-shard blobs (raw Allure results + optional traces + optional doctor
     * {@code ExecutionIntelligence}, produced by independent {@code -Dshaft.shard=N/M} runs) into
     * one Allure result set plus a timeline "speedboard" HTML and a cross-shard flaky-clustering
     * summary. See {@link com.shaft.doctor.shard.ShardMerger} for the merge semantics.
     *
     * @param shardBlobPaths shard blob root directories inside the MCP workspace, in merge order
     * @param outputDirectory merged output directory inside the MCP workspace; blank selects
     *                        {@code target/shaft-merged-report}
     * @return merged Allure results directory, speedboard path, and flaky-clustering summary
     */
    @Tool(name = "report_merge_shards", description = "merges N per-shard Allure/trace/doctor-intelligence blobs into one Allure result set plus a flaky-clustering speedboard HTML")
    public McpMergeShardsResult reportMergeShards(List<String> shardBlobPaths, @Nullable @ToolParam(required = false) String outputDirectory) {
        MergedReport merged = reportHelper.reportMergeShards(workspacePolicy, shardBlobPaths, outputDirectory);
        return new McpMergeShardsResult(
                "1.0",
                merged.mergedAllureResultsDirectory() == null ? "" : relative(merged.mergedAllureResultsDirectory()),
                merged.speedboardHtmlPath() == null ? "" : relative(merged.speedboardHtmlPath()),
                merged.shardCount(),
                merged.totalResults(),
                merged.flakyClusters(),
                merged.shardIntelligence(),
                merged.warnings());
    }

    /**
     * Ingests Allure {@code history.jsonl} plus optional Doctor JSON for the Reporting canvas
     * (issue #5967 / S3-01). Never replaces the {@code allure-results} root; missing history is an
     * empty state. Distinguishes cross-run {@code HISTORY} launches from intra-launch {@code RETRY}
     * attempts discovered in the current allure-results tree.
     *
     * @param historyPath optional path to history.jsonl; blank defaults to {@code target/history.jsonl}
     * @param doctorReportPath optional Doctor JSON path inside the workspace
     * @param allureResultsPath optional allure-results directory for retry detection; blank defaults to
     *                          {@code target/allure-results} when present
     * @param limitPerHistoryId max launches retained per historyId (default 10, max 50)
     * @return append-only history view for the IDE Reporting canvas / CLI
     */
    @Tool(name = "report_history", description = "ingests Allure history.jsonl and optional Doctor JSON for cross-run history; missing history is an empty state, not a failure")
    public AllureHistoryModels.HistoryView reportHistory(
            @ToolParam(required = false) String historyPath,
            @ToolParam(required = false) String doctorReportPath,
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) Integer limitPerHistoryId) {
        return reportHelper.reportHistory(workspacePolicy, historyPath, doctorReportPath, allureResultsPath, limitPerHistoryId);
    }

    /**
     * Dual flake table: retry-hidden (intra-run) and cross-launch transitions as separate columns
     * (issue #5968 / S3-02). Never collapses into one score. CI commit metadata is optional.
     * Insufficient history is {@code unknown}, not a fabricated 0% rate; 100% failing is not flaky.
     *
     * @param historyPath optional history.jsonl; blank defaults to {@code target/history.jsonl}
     * @param doctorReportPath optional Doctor JSON
     * @param allureResultsPath optional allure-results for retry-hidden detection
     * @param limitPerHistoryId max launches in the transition window (default 10, max 50)
     * @param transitionThreshold min flips to tag transitions (default 3)
     * @return flake table with independent retry-hidden and transition assessments
     */
    @Tool(name = "report_flake", description = "builds separate intra-run and cross-launch flake tables; unknown history stays explicit, and CI commit metadata is optional")
    public FlakeModels.FlakeTable reportFlake(
            @ToolParam(required = false) String historyPath,
            @ToolParam(required = false) String doctorReportPath,
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) Integer limitPerHistoryId,
            @ToolParam(required = false) Integer transitionThreshold) {
        return reportHelper.reportFlake(
                workspacePolicy, historyPath, doctorReportPath, allureResultsPath, limitPerHistoryId, transitionThreshold);
    }

    /**
     * Smart tags: New / Always-failing / Flaky / Regressed / Fixed from Allure history
     * (issue #5975 / S3-09). First-seen failure is New, not Regressed. Insufficient history
     * never invents Flaky. Duration-anomaly is optional when timings exist.
     *
     * @param historyPath optional history.jsonl; blank defaults to {@code target/history.jsonl}
     * @param doctorReportPath optional Doctor JSON
     * @param allureResultsPath optional allure-results (unused for tags; accepted for path parity)
     * @param limitPerHistoryId max launches in the window (default 10, max 50)
     * @param flakyTransitionThreshold min flips to tag Flaky (default 3)
     * @return smart-tag table for Reporting / SHAFT Tests
     */
    @Tool(name = "report_smart_tags", description = "tags Allure history as New, Always-failing, Flaky, Regressed, or Fixed; a first failure is New, and thin history is not Flaky")
    public SmartTagModels.SmartTagTable reportSmartTags(
            @ToolParam(required = false) String historyPath,
            @ToolParam(required = false) String doctorReportPath,
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) Integer limitPerHistoryId,
            @ToolParam(required = false) Integer flakyTransitionThreshold) {
        return reportHelper.reportSmartTags(
                workspacePolicy, historyPath, doctorReportPath, allureResultsPath, limitPerHistoryId, flakyTransitionThreshold);
    }

    /**
     * Unique-error clusters keyed by Doctor historical-signature / clusterFingerprint
     * (issue #5969 / S3-03). Groups failed/broken Allure results into error → impacted tests.
     * Deterministic — no cloud ML. Empty results yield empty-state.
     *
     * @param allureResultsPath optional allure-results directory; blank defaults to
     *                          {@code target/allure-results} when present
     * @param doctorReportPath optional Doctor JSON that may carry clusterFingerprint evidence
     * @return unique-error cluster table for the IDE Reporting canvas / CLI
     */
    @Tool(name = "report_clusters", description = "clusters failed Allure results by Doctor historical-signature keys into error → impacted tests; deterministic, no cloud ML; empty results are empty-state")
    public ErrorClusterModels.ClusterTable reportClusters(
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) String doctorReportPath) {
        return reportHelper.reportClusters(workspacePolicy, allureResultsPath, doctorReportPath);
    }

    /**
     * Heal insights: counts by HealingDecision status with persist-on-pass review gate
     * (issue #5972 / S3-06). Proposals are never auto-landed; only RECOVERED + passing replay
     * offers a reviewable diff via {@code doctor_propose_healed_locator}. AMBIGUOUS has no
     * apply-to-source primary action. NO_CANDIDATES is shown, not silent. Reuse
     * {@code healer_run_failed_test} for guarded replay. Policy: locator-healing.md / #5454.
     *
     * @param reportsPath optional heal-reports directory; blank defaults to
     *                    {@code target/shaft-heal/reports} when present
     * @param proposalsPath optional proposal-manifests directory; blank defaults to
     *                      {@code target/shaft-doctor/healing-proposals} when present
     * @return heal insights table for the IDE Reporting canvas / CLI
     */
    @Tool(name = "report_heal", description = "dashboards Heal decisions with a persist-on-pass review gate; RECOVERED plus pass is reviewable, and it never writes locators")
    public HealInsightModels.HealInsightsTable reportHeal(
            @ToolParam(required = false) String reportsPath,
            @ToolParam(required = false) String proposalsPath) {
        return reportHelper.reportHeal(workspacePolicy, reportsPath, proposalsPath);
    }

    /**
     * Opens the newest Allure HTML report when present; otherwise returns an empty-state CTA for
     * {@code generate_test_report} (issue #5976 / S3-10). Never rewrites Allure HTML.
     *
     * @param reportPath optional Allure HTML path; blank auto-discovers {@code *AllureReport.html}
     * @param allureResultsPath optional allure-results directory for empty-state context
     * @param openInBrowser when true (default), attempt to open the HTML in the host browser
     * @return open view with path or generate_test_report CTA
     */
    @Tool(name = "report_open", description = "opens the newest Allure HTML report, or names generate_test_report when none exists; never rewrites the HTML")
    public ReportSummaryModels.OpenView reportOpen(
            @ToolParam(required = false) String reportPath,
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) Boolean openInBrowser) {
        return reportHelper.reportOpen(workspacePolicy, reportPath, allureResultsPath, openInBrowser);
    }

    /**
     * Builds engineer + stakeholder summaries with reconciled Allure counts (issue #5976 / S3-10).
     * Reuses shaft-execution-reporting / shaft-stakeholder-reporting playbook shapes. Never secrets.
     *
     * @param allureResultsPath optional allure-results; blank defaults to target/allure-results
     * @param reportPath optional Allure HTML path
     * @param historyPath optional history.jsonl for flake tallies
     * @param doctorReportPath optional Doctor JSON (path only; contents never copied)
     * @param healReportsPath optional heal reports directory
     * @param healProposalsPath optional heal proposals directory
     * @return dual-audience summary with reconciled counts
     */
    @Tool(name = "report_summary", description = "builds engineer and stakeholder report summaries from Allure, flake, and heal counts, and never includes secrets")
    public ReportSummaryModels.SummaryView reportSummary(
            @ToolParam(required = false) String allureResultsPath,
            @ToolParam(required = false) String reportPath,
            @ToolParam(required = false) String historyPath,
            @ToolParam(required = false) String doctorReportPath,
            @ToolParam(required = false) String healReportsPath,
            @ToolParam(required = false) String healProposalsPath) {
        return reportHelper.reportSummary(
                workspacePolicy, allureResultsPath, reportPath, historyPath,
                doctorReportPath, healReportsPath, healProposalsPath);
    }

    /**
     * Local flake mute / quarantine lifecycle for the SHAFT Tests panel and CLI
     * (issue #5974 / S3-08). Mute requires a reason. Recover clears after N consecutive
     * local passes. Never writes Maven Surefire excludes in v1 (FR-002 / SC-002).
     *
     * @param action {@code mute}, {@code unmute}, {@code list}, or {@code observe}
     * @param testId test id (required for mute/unmute/observe)
     * @param reason mute reason (required for mute)
     * @param muteStorePath optional store path; blank uses {@code .shaft/local-mutes.json}
     * @param recoverAfterPasses optional recover threshold for new mutes (default 3)
     * @param passed observe outcome; required when action is observe
     * @param writeSurefireExcludes refused in v1 — warning only
     * @return mute table (active mutes; observe may include a RECOVERED row)
     */
    @Tool(name = "report_mute", description = "mutes a local flake with a required reason until N local passes; the store is gitignored .shaft/local-mutes.json unless a path is set")
    public LocalMuteModels.MuteTable reportMute(
            @ToolParam(required = false) String action,
            @ToolParam(required = false) String testId,
            @ToolParam(required = false) String reason,
            @ToolParam(required = false) String muteStorePath,
            @ToolParam(required = false) Integer recoverAfterPasses,
            @ToolParam(required = false) Boolean passed,
            @ToolParam(required = false) Boolean writeSurefireExcludes) {
        return reportHelper.reportMute(
                workspacePolicy, action, testId, reason, muteStorePath,
                recoverAfterPasses, passed, writeSurefireExcludes);
    }

    private String relativeOrAbsolute(Path path) {
        return McpReportHelper.relativeOrAbsolute(workspacePolicy, path);
    }

    /**
     * Queries active or historical SHAFT retrospectives or renders a compact {@code <= 600 B}
     * brief filtered by surface and impacted files.
     *
     * @param mode optional mode ({@code query} or {@code brief})
     * @param status optional lifecycle status filter ({@code open}, {@code in_progress}, {@code resolved},
     *               {@code verified}, {@code wontfix}, {@code active}, or {@code all})
     * @param surface optional surface filter ({@code web}, {@code mobile}, {@code api}, {@code desktop}, {@code cli})
     * @param files optional impacted file filter list
     * @param query optional substring filter
     * @param includeEphemeral whether to include Strike-1 ephemeral entries
     * @param limit optional maximum items to return
     * @return structured retrospective query result and compact brief
     */
    @Tool(name = "retro_query", description = "queries active or historical SHAFT retrospectives or renders a compact <=600B brief filtered by surface and files")
    public McpRetroQueryView retroQuery(
            @Nullable @ToolParam(required = false) String mode,
            @Nullable @ToolParam(required = false) String status,
            @Nullable @ToolParam(required = false) String surface,
            @Nullable @ToolParam(required = false) List<String> files,
            @Nullable @ToolParam(required = false) String query,
            @Nullable @ToolParam(required = false) Boolean includeEphemeral,
            @Nullable @ToolParam(required = false) Integer limit) {
        McpRetroHelper.QueryView view = retroHelper.retroQuery(workspacePolicy, mode, status, surface, files, query, includeEphemeral, limit);
        return new McpRetroQueryView(
                view.schemaVersion(),
                view.mode(),
                view.brief(),
                view.matchCount(),
                view.totalPersistent(),
                view.totalEphemeral(),
                view.items());
    }

    /**
     * Records a redacted failure signature under the Two-Strike retrospective lifecycle.
     *
     * @param title short human-readable failure title
     * @param signature optional failure signature or exception summary
     * @param surface optional surface ({@code web}, {@code mobile}, {@code api}, {@code desktop}, {@code cli})
     * @param causeCategory optional cause category ({@code LOCATOR}, {@code TIMING}, {@code ENVIRONMENT}, {@code PRODUCT}, {@code TEST})
     * @param severity optional severity ({@code low}, {@code medium}, {@code high}, {@code critical})
     * @param runId optional run identifier for Two-Strike distinct-run counting
     * @param detail optional evidence summary
     * @param testId optional linked test identifier
     * @param impactedFiles optional workspace-relative impacted file paths
     * @param forcePromote optional flag forcing immediate Strike-2 persistence
     * @return mutation result describing ephemeral or persistent item state
     */
    @Tool(name = "retro_record", description = "records a redacted failure signature under the Two-Strike retrospective lifecycle (Strike 1 ephemeral, Strike 2 persistent + pattern rule)")
    public RetroModels.MutationResult retroRecord(
            String title,
            @Nullable @ToolParam(required = false) String signature,
            @Nullable @ToolParam(required = false) String surface,
            @Nullable @ToolParam(required = false) String causeCategory,
            @Nullable @ToolParam(required = false) String severity,
            @Nullable @ToolParam(required = false) String runId,
            @Nullable @ToolParam(required = false) String detail,
            @Nullable @ToolParam(required = false) String testId,
            @Nullable @ToolParam(required = false) List<String> impactedFiles,
            @Nullable @ToolParam(required = false) Boolean forcePromote) {
        return retroHelper.retroRecord(
                workspacePolicy, title, signature, surface, causeCategory,
                severity, runId, detail, testId, impactedFiles, forcePromote);
    }

    /**
     * Updates a retrospective item lifecycle status ({@code promote}, {@code resolve},
     * {@code status}) or observes a linked test pass/fail outcome ({@code observe}).
     *
     * @param action optional action ({@code promote}, {@code resolve}, {@code status}, or {@code observe})
     * @param id optional {@code RETRO-<12hex>} identifier
     * @param status optional target status ({@code open}, {@code in_progress}, {@code resolved}, {@code verified}, {@code wontfix})
     * @param note optional resolution or promotion note
     * @param testId optional linked test identifier when {@code action=observe}
     * @param passed optional pass/fail flag when {@code action=observe}
     * @param runId optional run identifier when {@code action=observe}
     * @return mutation outcome
     */
    @Tool(name = "retro_update", description = "updates a retrospective item lifecycle status (promote, resolve, wontfix, open, in_progress) or observes a linked test pass/fail outcome")
    public RetroModels.MutationResult retroUpdate(
            @Nullable @ToolParam(required = false) String action,
            @Nullable @ToolParam(required = false) String id,
            @Nullable @ToolParam(required = false) String status,
            @Nullable @ToolParam(required = false) String note,
            @Nullable @ToolParam(required = false) String testId,
            @Nullable @ToolParam(required = false) Boolean passed,
            @Nullable @ToolParam(required = false) String runId) {
        return retroHelper.retroUpdate(workspacePolicy, action, id, status, note, testId, passed, runId);
    }

    /**
     * Structured response for {@code retro_query}.
     *
     * @param schemaVersion schema version
     * @param mode query or brief mode
     * @param brief compact {@code <= 600 B} brief text (empty when clean)
     * @param matchCount number of matched items
     * @param totalPersistent total Strike-2 persistent items
     * @param totalEphemeral total Strike-1 ephemeral items
     * @param items matched items
     */
    public record McpRetroQueryView(
            String schemaVersion,
            String mode,
            String brief,
            int matchCount,
            int totalPersistent,
            int totalEphemeral,
            List<RetroModels.RetroItem> items) {
        /** Creates an immutable retrospective query view. */
        public McpRetroQueryView {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            mode = mode == null || mode.isBlank() ? "query" : mode.trim();
            brief = brief == null ? "" : brief;
            items = items == null ? List.of() : List.copyOf(items);
        }
    }

    private Path resolveArchiveForViewer(Path path, Path directory) {
        if (!Files.isDirectory(path) && path.getFileName().toString().endsWith(".zip")) {
            return path;
        }
        String fileName = path.getFileName() == null ? "" : path.getFileName().toString();
        if ("index.json".equals(fileName)) {
            try {
                JsonNode index = JSON.readTree(Files.readString(path, StandardCharsets.UTF_8));
                Path fromIndex = archivePath(path, index);
                if (fromIndex != null && Files.isRegularFile(fromIndex)) {
                    return fromIndex;
                }
            } catch (IOException | RuntimeException ignored) {
                // Fall through to the directory-default archive below.
            }
        }
        Path fallback = directory.resolve("shaft-trace.zip");
        return Files.isRegularFile(fallback) ? fallback : null;
    }

    /**
     * Analyzes a persisted SHAFT trace and returns the existing MCP Doctor remediation report shape.
     *
     * @param tracePath trace path inside the MCP workspace
     * @param backend optional backend label, {@code playwright} or {@code webdriver}
     * @return deterministic MCP Doctor analysis and remediation snippets
     */
    @Tool(name = "doctor_analyze_trace", description = "analyzes a persisted SHAFT trace and returns deterministic Doctor remediation guidance")
    public McpAnalysisReport doctorAnalyzeTrace(String tracePath, @Nullable @ToolParam(required = false) String backend) {
        return analysisHelper.doctorAnalyzeTrace(workspacePolicy, remediationService, readTrace(tracePath), backend);
    }

    private java.util.Optional<TraceIndex> readIndex(Path indexPath, List<String> warnings) {
        try {
            JsonNode index = JSON.readTree(Files.readString(indexPath, StandardCharsets.UTF_8));
            Path archive = archivePath(indexPath, index);
            Map<String, String> entries = entries(index.path("entries"));
            Instant sortKey = generatedAt(textOr(index.path("generatedAt"), ""), indexPath);
            return java.util.Optional.of(new TraceIndex(new McpTraceIndexRecord(
                    text(index.path("testId")),
                    text(index.path("generatedAt")),
                    relative(indexPath),
                    relative(indexPath),
                    archive == null ? "" : relative(archive),
                    entries), sortKey));
        } catch (RuntimeException | IOException exception) {
            warnings.add("Could not read trace index " + relative(indexPath) + ": " + exception.getMessage());
            return java.util.Optional.empty();
        }
    }

    private McpTraceAnalysisHelper.TraceDocument readTrace(String tracePath) {
        Path path = workspacePolicy.existing(tracePath, "Trace path");
        try {
            if (Files.isDirectory(path)) {
                return traceFromDirectory(path);
            }
            String fileName = path.getFileName().toString();
            if ("index.json".equals(fileName)) {
                return traceFromIndex(path);
            }
            if (fileName.endsWith(".zip")) {
                return traceFromZip(path);
            }
            String content = Files.readString(path, StandardCharsets.UTF_8);
            return new McpTraceAnalysisHelper.TraceDocument(path, content, JSON.readTree(content));
        } catch (IOException exception) {
            throw new IllegalArgumentException("Trace path could not be read.", exception);
        }
    }

    private McpTraceAnalysisHelper.TraceDocument traceFromDirectory(Path directory) throws IOException {
        Path index = directory.resolve("index.json");
        if (Files.isRegularFile(index)) {
            return traceFromIndex(index);
        }
        Path json = directory.resolve("shaft-trace.json");
        if (Files.isRegularFile(json)) {
            return readTrace(relative(json));
        }
        Path zip = directory.resolve("shaft-trace.zip");
        if (Files.isRegularFile(zip)) {
            return traceFromZip(workspacePolicy.existing(relative(zip), "Trace archive"));
        }
        throw new IllegalArgumentException("Trace directory does not contain index.json, shaft-trace.json, or shaft-trace.zip.");
    }

    private McpTraceAnalysisHelper.TraceDocument traceFromIndex(Path indexPath) throws IOException {
        JsonNode index = JSON.readTree(Files.readString(indexPath, StandardCharsets.UTF_8));
        Path archive = archivePath(indexPath, index);
        if (archive != null && Files.isRegularFile(archive)) {
            return traceFromZip(archive, indexPath);
        }
        String jsonName = textOr(index.path("entries").path("json"), "shaft-trace.json");
        Path json = indexPath.getParent().resolve(jsonName).normalize();
        if (json.startsWith(workspacePolicy.root()) && Files.isRegularFile(json)) {
            return readTrace(relative(json));
        }
        throw new IllegalArgumentException("Trace index does not point to a readable shaft-trace.json.");
    }

    private McpTraceAnalysisHelper.TraceDocument traceFromZip(Path archive) throws IOException {
        return traceFromZip(archive, archive);
    }

    private McpTraceAnalysisHelper.TraceDocument traceFromZip(Path archive, Path publicPath) throws IOException {
        try (InputStream input = Files.newInputStream(archive);
             ZipInputStream zip = new ZipInputStream(input)) {
            ZipEntry entry;
            while ((entry = zip.getNextEntry()) != null) {
                if ("shaft-trace.json".equals(entry.getName())) {
                    try {
                        String content = readBoundedUtf8(zip, entry, MAX_TRACE_JSON_BYTES, archive.getParent());
                        zip.closeEntry();
                        return new McpTraceAnalysisHelper.TraceDocument(publicPath, content, JSON.readTree(content));
                    } catch (EntryTooLargeException exception) {
                        throw new IllegalArgumentException("Trace JSON exceeds the 64 MiB read limit.");
                    }
                }
            }
        }
        throw new IllegalArgumentException("Trace archive does not contain shaft-trace.json.");
    }

    private static String readBoundedUtf8(InputStream input, ZipEntry entry, int maxBytes, Path stagingDirectory)
            throws IOException {
        if (entry.getSize() > maxBytes) {
            throw new EntryTooLargeException();
        }
        Path staging = Files.createTempFile(stagingDirectory, ".shaft-trace-json-", ".tmp");
        try {
            try (OutputStream output = Files.newOutputStream(staging)) {
                copyBounded(input, output, maxBytes);
            }
            return Files.readString(staging, StandardCharsets.UTF_8);
        } finally {
            Files.deleteIfExists(staging);
        }
    }

    private Path archivePath(Path indexPath, JsonNode index) {
        String archive = textOr(index.path("archive"), "");
        if (archive.isBlank()) {
            Path fallback = indexPath.getParent().resolve("shaft-trace.zip").normalize();
            return fallback.startsWith(workspacePolicy.root()) && Files.exists(fallback)
                    ? workspacePolicy.existing(relative(fallback), "Trace archive")
                    : null;
        }
        return workspacePolicy.existing(archive, "Trace archive");
    }

    private int characterLimit(int maxCharacters) {
        if (maxCharacters <= 0) {
            return DEFAULT_MAX_CHARACTERS;
        }
        return Math.min(maxCharacters, MAX_CHARACTERS);
    }

    private Map<String, String> entries(JsonNode entries) {
        if (!entries.isObject()) {
            return Map.of();
        }
        Map<String, String> result = new LinkedHashMap<>();
        entries.properties().forEach(entry -> result.put(entry.getKey(), McpTraceAnalysisHelper.text(entry.getValue())));
        return Map.copyOf(result);
    }

    private Instant generatedAt(String value, Path path) {
        try {
            return Instant.parse(value);
        } catch (RuntimeException ignored) {
            try {
                FileTime modified = Files.getLastModifiedTime(path);
                return modified.toInstant();
            } catch (IOException exception) {
                return Instant.EPOCH;
            }
        }
    }

    private String relative(Path path) {
        Path absolute = path.toAbsolutePath().normalize();
        if (absolute.startsWith(workspacePolicy.root())) {
            return workspacePolicy.root().relativize(absolute).toString().replace('\\', '/');
        }
        return path.getFileName().toString();
    }

    private static String text(JsonNode node) {
        return McpTraceAnalysisHelper.text(node);
    }

    private static String textOr(JsonNode node, String fallback) {
        return McpTraceAnalysisHelper.textOr(node, fallback);
    }

    private static McpTraceSummary toTraceSummary(McpTraceAnalysisHelper.TraceSummaryData data) {
        McpTraceAnalysisHelper.ActionSummaryData action = data.failedAction();
        return new McpTraceSummary(
                data.schemaVersion(),
                data.tracePath(),
                data.status(),
                data.testClass(),
                data.testMethod(),
                data.displayName(),
                new McpTraceActionSummary(
                        action.id(),
                        action.category(),
                        action.name(),
                        action.status(),
                        action.locator(),
                        action.url(),
                        action.message(),
                        action.exceptionType(),
                        action.exceptionMessage(),
                        action.durationMs()),
                data.exceptionType(),
                data.exceptionMessage(),
                data.sourceFile(),
                data.sourceLine(),
                data.sourceSnippet(),
                data.actionability(),
                data.locatorHealth(),
                data.networkFindings(),
                data.consoleFindings(),
                data.recommendations(),
                data.warnings());
    }

    private record TraceIndex(McpTraceIndexRecord record, Instant sortKey) {
    }

    /**
     * Recent trace index listing result.
     *
     * @param schemaVersion result schema version
     * @param traces trace indexes in newest-first order
     * @param warnings safe warnings
     */
    public record McpTraceLatestResult(String schemaVersion, List<McpTraceIndexRecord> traces, List<String> warnings) {
        /**
         * Creates an immutable latest-trace result.
         */
        public McpTraceLatestResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            traces = traces == null ? List.of() : List.copyOf(traces);
            warnings = warnings == null ? List.of() : List.copyOf(warnings);
        }
    }

    /**
     * One persisted SHAFT trace index.
     *
     * @param testId safe test identifier
     * @param generatedAt trace generation timestamp
     * @param tracePath path to pass to {@code trace_read}, {@code trace_summarize}, or {@code doctor_analyze_trace}
     * @param indexPath persisted index path
     * @param archivePath persisted ZIP path
     * @param entries artifact entries recorded by the index
     */
    public record McpTraceIndexRecord(
            String testId,
            String generatedAt,
            String tracePath,
            String indexPath,
            String archivePath,
            Map<String, String> entries) {
        /**
         * Creates an immutable trace index record.
         */
        public McpTraceIndexRecord {
            testId = testId == null ? "" : testId.trim();
            generatedAt = generatedAt == null ? "" : generatedAt.trim();
            tracePath = tracePath == null ? "" : tracePath.trim();
            indexPath = indexPath == null ? "" : indexPath.trim();
            archivePath = archivePath == null ? "" : archivePath.trim();
            entries = entries == null ? Map.of() : Map.copyOf(entries);
        }
    }

    /**
     * Resolved offline SHAFT Trace Report HTML viewer path.
     *
     * @param schemaVersion result schema version
     * @param viewerPath resolved viewer HTML path, or blank when it could not be resolved
     * @param extracted whether the HTML was freshly extracted from the trace ZIP this call
     * @param warnings safe warnings, non-empty only when {@code viewerPath} is blank
     */
    public record McpTraceViewerResult(
            String schemaVersion,
            String viewerPath,
            boolean extracted,
            List<String> warnings) {
        /**
         * Creates an immutable trace viewer result.
         */
        public McpTraceViewerResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            viewerPath = viewerPath == null ? "" : viewerPath.trim();
            warnings = warnings == null ? List.of() : List.copyOf(warnings);
        }
    }

    /**
     * Merged-shard report result.
     *
     * @param schemaVersion result schema version
     * @param mergedAllureResultsDirectory merged Allure results directory, workspace-relative
     * @param speedboardHtmlPath timeline speedboard HTML path, workspace-relative
     * @param shardCount number of shard blobs merged
     * @param totalResults total Allure result files merged
     * @param flakyClusters tests observed with inconsistent pass/fail outcomes across shards
     * @param shardIntelligence per-shard doctor {@code ExecutionIntelligence} digests, for shards that had one
     * @param warnings safe warnings (e.g. an unreadable shard blob was skipped)
     */
    public record McpMergeShardsResult(
            String schemaVersion,
            String mergedAllureResultsDirectory,
            String speedboardHtmlPath,
            int shardCount,
            int totalResults,
            List<FlakyCluster> flakyClusters,
            List<ShardIntelligence> shardIntelligence,
            List<String> warnings) {
        /**
         * Creates an immutable merge-shards result.
         */
        public McpMergeShardsResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            mergedAllureResultsDirectory = mergedAllureResultsDirectory == null ? "" : mergedAllureResultsDirectory.trim();
            speedboardHtmlPath = speedboardHtmlPath == null ? "" : speedboardHtmlPath.trim();
            flakyClusters = flakyClusters == null ? List.of() : List.copyOf(flakyClusters);
            shardIntelligence = shardIntelligence == null ? List.of() : List.copyOf(shardIntelligence);
            warnings = warnings == null ? List.of() : List.copyOf(warnings);
        }
    }

    /**
     * Bounded trace JSON read result.
     *
     * @param schemaVersion result schema version
     * @param tracePath resolved trace path
     * @param content redacted bounded JSON text
     * @param maxCharacters applied character limit
     * @param truncated whether content was truncated
     * @param warnings safe warnings
     */
    public record McpTraceReadResult(
            String schemaVersion,
            String tracePath,
            String content,
            int maxCharacters,
            boolean truncated,
            List<String> warnings) {
        /**
         * Creates an immutable trace read result.
         */
        public McpTraceReadResult {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            tracePath = tracePath == null ? "" : tracePath.trim();
            content = content == null ? "" : content;
            warnings = warnings == null ? List.of() : List.copyOf(warnings);
        }
    }

    /**
     * Deterministic SHAFT trace summary.
     *
     * @param schemaVersion result schema version
     * @param tracePath resolved trace path
     * @param status test status
     * @param testClass failing test class
     * @param testMethod failing test method
     * @param displayName display name
     * @param failedAction failed structured action
     * @param exceptionType exception type
     * @param exceptionMessage exception message
     * @param sourceFile relevant source file
     * @param sourceLine relevant source line
     * @param sourceSnippet bounded source snippet
     * @param actionability optional actionability diagnostics
     * @param locatorHealth optional locator health summary
     * @param networkFindings optional network findings
     * @param consoleFindings optional console findings
     * @param recommendations deterministic next MCP actions
     * @param warnings safe warnings
     */
    public record McpTraceSummary(
            String schemaVersion,
            String tracePath,
            String status,
            String testClass,
            String testMethod,
            String displayName,
            McpTraceActionSummary failedAction,
            String exceptionType,
            String exceptionMessage,
            String sourceFile,
            String sourceLine,
            String sourceSnippet,
            JsonNode actionability,
            JsonNode locatorHealth,
            List<String> networkFindings,
            List<String> consoleFindings,
            List<String> recommendations,
            List<String> warnings) {
        /**
         * Creates an immutable trace summary.
         */
        public McpTraceSummary {
            schemaVersion = schemaVersion == null || schemaVersion.isBlank() ? "1.0" : schemaVersion.trim();
            tracePath = tracePath == null ? "" : tracePath.trim();
            status = status == null ? "" : status.trim();
            testClass = testClass == null ? "" : testClass.trim();
            testMethod = testMethod == null ? "" : testMethod.trim();
            displayName = displayName == null ? "" : displayName.trim();
            failedAction = failedAction == null ? McpTraceActionSummary.empty() : failedAction;
            exceptionType = exceptionType == null ? "" : exceptionType.trim();
            exceptionMessage = exceptionMessage == null ? "" : exceptionMessage.trim();
            sourceFile = sourceFile == null ? "" : sourceFile.trim();
            sourceLine = sourceLine == null ? "" : sourceLine.trim();
            sourceSnippet = sourceSnippet == null ? "" : sourceSnippet;
            actionability = actionability == null ? JSON.createObjectNode() : actionability;
            locatorHealth = locatorHealth == null ? JSON.createObjectNode() : locatorHealth;
            networkFindings = networkFindings == null ? List.of() : List.copyOf(networkFindings);
            consoleFindings = consoleFindings == null ? List.of() : List.copyOf(consoleFindings);
            recommendations = recommendations == null ? List.of() : List.copyOf(recommendations);
            warnings = warnings == null ? List.of() : List.copyOf(warnings);
        }
    }

    /**
     * Failed action summary from a SHAFT trace.
     *
     * @param id action identifier
     * @param category action category
     * @param name action name
     * @param status action status
     * @param locator action locator
     * @param url current URL
     * @param message action message
     * @param exceptionType action exception type
     * @param exceptionMessage action exception message
     * @param durationMs action duration in milliseconds
     */
    public record McpTraceActionSummary(
            String id,
            String category,
            String name,
            String status,
            String locator,
            String url,
            String message,
            String exceptionType,
            String exceptionMessage,
            long durationMs) {
        /**
         * Creates an immutable action summary.
         */
        public McpTraceActionSummary {
            id = id == null ? "" : id.trim();
            category = category == null ? "" : category.trim();
            name = name == null ? "" : name.trim();
            status = status == null ? "" : status.trim();
            locator = locator == null ? "" : locator.trim();
            url = url == null ? "" : url.trim();
            message = message == null ? "" : message.trim();
            exceptionType = exceptionType == null ? "" : exceptionType.trim();
            exceptionMessage = exceptionMessage == null ? "" : exceptionMessage.trim();
        }

        static McpTraceActionSummary empty() {
            return new McpTraceActionSummary("", "", "", "", "", "", "", "", "", 0);
        }
    }
}
