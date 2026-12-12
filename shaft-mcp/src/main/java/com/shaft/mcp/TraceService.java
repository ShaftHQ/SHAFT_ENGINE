package com.shaft.mcp;

import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;
import com.shaft.capture.generate.CaptureGenerator.CodegenBackend;
import com.shaft.doctor.history.AllureHistoryIngestor;
import com.shaft.doctor.history.AllureHistoryModels;
import com.shaft.doctor.history.DualFlakeComputer;
import com.shaft.doctor.history.SmartTagModels;
import com.shaft.doctor.history.SmartTagsComputer;
import com.shaft.doctor.history.ErrorClusterModels;
import com.shaft.doctor.history.HealInsightModels;
import com.shaft.doctor.history.HealInsightsAggregator;
import com.shaft.doctor.history.ReportSummaryComputer;
import com.shaft.doctor.history.ReportSummaryModels;
import com.shaft.doctor.history.LocalMuteModels;
import com.shaft.doctor.history.LocalMuteStore;
import com.shaft.doctor.history.FlakeModels;
import com.shaft.doctor.history.UniqueErrorClusterer;
import com.shaft.doctor.shard.FlakyCluster;
import com.shaft.doctor.shard.MergedReport;
import com.shaft.doctor.shard.ShardIntelligence;
import com.shaft.doctor.shard.ShardMerger;
import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Confidence;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.model.DoctorAnalysisResult;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.EvidenceCategory;
import com.shaft.doctor.model.EvidenceItem;
import com.shaft.doctor.model.EvidenceProvenance;
import com.shaft.doctor.model.Finding;
import com.shaft.doctor.model.RedactionSummary;
import com.shaft.doctor.model.Remediation;
import com.shaft.doctor.retro.DurableStatePaths;
import com.shaft.doctor.retro.RetroModels;
import com.shaft.doctor.retro.RetroStore;
import com.shaft.pilot.ai.ApprovalPolicy;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Stream;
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
    private static final int MAX_FINDINGS = 10;
    private static final int MAX_TRACE_JSON_BYTES = 64 * 1024 * 1024;
    private static final long MAX_VIEWER_BYTES = 64L * 1024 * 1024;
    private static final Pattern AUTHORIZATION_PATTERN = Pattern.compile("(?i)(authorization\\s*[:=]\\s*)(bearer\\s+)?[^\\s,;]+");
    private static final Pattern COOKIE_PATTERN = Pattern.compile("(?i)(cookie|set-cookie)(\\s*[:=]\\s*)[^\\n\\r]+");
    private static final Pattern URL_CREDENTIAL_PATTERN = Pattern.compile("(?i)(://[^:/\\s]+:)[^@/\\s]+(@)");
    private static final Pattern SECRET_JSON_PATTERN = Pattern.compile(
            "(?i)(\"(?:password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)\"\\s*:\\s*\")[^\"]*(\")");
    private static final Pattern SECRET_ASSIGNMENT_PATTERN = Pattern.compile(
            "(?i)(password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)(\\s*[:=]\\s*)[^\\s,;&\"'<>]+");

    private final McpWorkspacePolicy workspacePolicy;
    private final McpDoctorRemediationService remediationService;

    /**
     * Creates the default local MCP trace service.
     */
    public TraceService() {
        this(McpWorkspacePolicy.current(), new McpDoctorRemediationService());
    }

    TraceService(McpWorkspacePolicy workspacePolicy, McpDoctorRemediationService remediationService) {
        this.workspacePolicy = workspacePolicy;
        this.remediationService = remediationService;
    }


    private static final int MAX_TRACE_SCAN_DEPTH = 5;
    private static final Set<String> SKIPPED_SCAN_DIRS = Set.of(
            ".git", ".idea", ".gradle", "node_modules", ".m2", ".venv", "venv");
    private static final Set<String> CORE_TRACE_FIELDS = Set.of(
            "schemaVersion", "generatedAt", "test", "testId", "exception", "source",
            "actions", "events", "evidence", "session", "timeline", "locatorHealth",
            "truncated", "tailStepsApplied", "omittedLeadingSteps");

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
        TraceDocument trace = readTrace(tracePath);
        String redacted = redact(trace.content());
        int limit = characterLimit(maxCharacters == null ? 0 : maxCharacters.intValue());
        StructuredTraceSlice slice = sliceStructuredTraceJson(redacted, limit, tailSteps);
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

    private static StructuredTraceSlice sliceStructuredTraceJson(
            String redactedContent, int limit, @Nullable Integer tailSteps) {
        int requestedTail = tailSteps == null ? 0 : Math.max(0, tailSteps.intValue());
        if (requestedTail == 0 && redactedContent.length() <= limit) {
            return new StructuredTraceSlice(redactedContent, false);
        }
        JsonNode parsed = tryParseTraceJson(redactedContent);
        if (parsed == null) {
            return fallbackUnparsedTraceSlice(redactedContent, limit);
        }
        if (!(parsed instanceof ObjectNode rootObj)) {
            return sliceNonObjectTraceJson(parsed, redactedContent.length() > limit, limit);
        }
        return sliceObjectTraceJson(rootObj, redactedContent.length() > limit, limit, requestedTail);
    }

    private static @Nullable JsonNode tryParseTraceJson(String content) {
        try {
            return JSON.readTree(content);
        } catch (RuntimeException exception) {
            return null;
        }
    }

    private static StructuredTraceSlice fallbackUnparsedTraceSlice(String content, int limit) {
        String fallback = JSON.writeValueAsString(Map.of(
                "truncated", true,
                "excerpt", clip(content, Math.max(16, limit - 48))));
        return new StructuredTraceSlice(fallback.length() <= limit ? fallback : "{\"truncated\":true}", true);
    }

    private static StructuredTraceSlice sliceNonObjectTraceJson(JsonNode parsed, boolean wasOversized, int limit) {
        String compact = JSON.writeValueAsString(parsed);
        return compact.length() <= limit
                ? new StructuredTraceSlice(compact, wasOversized)
                : new StructuredTraceSlice("{\"truncated\":true}", true);
    }

    private static StructuredTraceSlice sliceObjectTraceJson(
            ObjectNode rootObj, boolean wasOversized, int limit, int requestedTail) {
        ObjectNode working = rootObj.deepCopy();
        boolean slicedByTail = requestedTail > 0 && trimActionArraysToTail(working, requestedTail);
        if (!wasOversized) {
            String serialized = JSON.writeValueAsString(working);
            if (serialized.length() <= limit) {
                return new StructuredTraceSlice(serialized, slicedByTail);
            }
        }
        return shrinkOversizedTraceObject(rootObj, working, limit);
    }

    private static StructuredTraceSlice shrinkOversizedTraceObject(
            ObjectNode rootObj, ObjectNode working, int limit) {
        working.put("truncated", true);
        pruneNonCoreAndHeavyFields(working);
        String passOne = JSON.writeValueAsString(working);
        if (passOne.length() <= limit) {
            return new StructuredTraceSlice(passOne, true);
        }
        pruneSecondaryEvidenceArrays(working);
        String passTwo = JSON.writeValueAsString(working);
        if (passTwo.length() <= limit) {
            return new StructuredTraceSlice(passTwo, true);
        }
        return shrinkTraceActionsToBudget(rootObj, working, limit);
    }

    private static StructuredTraceSlice shrinkTraceActionsToBudget(
            ObjectNode rootObj, ObjectNode working, int limit) {
        for (int keep : new int[]{3, 1, 0}) {
            trimActionArraysToTail(working, keep);
            trimTimelineToTail(working, Math.max(1, keep), Math.max(32, limit / 4));
            String candidate = JSON.writeValueAsString(working);
            if (candidate.length() <= limit) {
                return new StructuredTraceSlice(candidate, true);
            }
        }
        return new StructuredTraceSlice(buildMinimalValidTraceJson(rootObj, limit), true);
    }

    private static void pruneNonCoreAndHeavyFields(ObjectNode working) {
        List<String> extraKeys = new ArrayList<>();
        working.properties().forEach(entry -> {
            if (!CORE_TRACE_FIELDS.contains(entry.getKey())) {
                extraKeys.add(entry.getKey());
            }
        });
        extraKeys.forEach(working::remove);
        if (working.path("source") instanceof ObjectNode src) {
            src.remove("fileContent");
        }
        stripActionDomSnapshots(working.path("actions"));
        if (working.path("evidence") instanceof ObjectNode ev) {
            stripActionDomSnapshots(ev.path("actions"));
        }
    }

    private static void stripActionDomSnapshots(JsonNode actions) {
        if (!actions.isArray()) {
            return;
        }
        for (JsonNode item : actions) {
            if (item instanceof ObjectNode actionObj) {
                actionObj.remove("domSnapshotBefore");
                actionObj.remove("domSnapshotAfter");
                actionObj.remove("screenshot");
            }
        }
    }

    private static void pruneSecondaryEvidenceArrays(ObjectNode working) {
        working.remove("locatorHealth");
        if (working.path("evidence") instanceof ObjectNode ev) {
            ev.remove("network");
            ev.remove("console");
            ev.remove("playwright");
            ev.remove("visualComparisons");
            ev.remove("browserObservability");
        }
        if (working.path("session") instanceof ObjectNode sess) {
            sess.remove("artifacts");
        }
    }

    private static boolean trimActionArraysToTail(ObjectNode working, int keepTail) {
        boolean changed = trimArrayFieldToTail(working, "actions", keepTail);
        changed |= trimArrayFieldToTail(working, "events", keepTail);
        if (working.path("evidence") instanceof ObjectNode ev) {
            changed |= trimArrayFieldToTail(ev, "actions", keepTail);
        }
        if (working.path("session") instanceof ObjectNode sess) {
            changed |= trimArrayFieldToTail(sess, "events", keepTail);
        }
        if (changed && keepTail > 0) {
            working.put("tailStepsApplied", keepTail);
        }
        return changed;
    }

    private static boolean trimArrayFieldToTail(ObjectNode container, String fieldName, int keepTail) {
        JsonNode node = container.get(fieldName);
        if (!(node instanceof ArrayNode arr) || arr.size() <= keepTail) {
            return false;
        }
        int total = arr.size();
        List<JsonNode> retained = new ArrayList<>();
        for (int i = Math.max(0, total - keepTail); i < total; i++) {
            retained.add(arr.get(i));
        }
        arr.removeAll();
        retained.forEach(arr::add);
        container.put("omittedLeadingSteps", total - retained.size());
        return true;
    }

    private static void trimTimelineToTail(ObjectNode working, int keepEntries, int clipEach) {
        if (!(working.get("timeline") instanceof ArrayNode timeline)) {
            return;
        }
        List<String> tail = new ArrayList<>();
        int start = Math.max(0, timeline.size() - keepEntries);
        for (int i = start; i < timeline.size(); i++) {
            tail.add(clip(timeline.get(i).asText(""), clipEach));
        }
        timeline.removeAll();
        tail.forEach(timeline::add);
    }

    private static String buildMinimalValidTraceJson(ObjectNode original, int limit) {
        ObjectNode minimal = JSON.createObjectNode();
        minimal.put("schemaVersion", original.path("schemaVersion").asText("1.0"));
        minimal.put("truncated", true);
        if (original.get("timeline") instanceof ArrayNode timeline && !timeline.isEmpty()) {
            ArrayNode miniTimeline = minimal.putArray("timeline");
            miniTimeline.add(clip(timeline.get(timeline.size() - 1).asText(""), Math.max(24, limit / 3)));
        }
        String candidate = JSON.writeValueAsString(minimal);
        return candidate.length() <= limit ? candidate : "{\"truncated\":true}";
    }

    private record StructuredTraceSlice(String json, boolean truncated) {
    }

    /**
     * Summarizes a persisted SHAFT trace deterministically without provider calls.
     *
     * @param tracePath trace path inside the MCP workspace
     * @return deterministic failure summary
     */
    @Tool(name = "trace_summarize", description = "returns a deterministic summary of a persisted SHAFT trace without AI")
    public McpTraceSummary traceSummarize(String tracePath) {
        return summarize(readTrace(tracePath));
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
            com.shaft.tools.io.internal.TraceArchiveReader.extractNamed(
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
     * summary. See {@link ShardMerger} for the merge semantics.
     *
     * @param shardBlobPaths shard blob root directories inside the MCP workspace, in merge order
     * @param outputDirectory merged output directory inside the MCP workspace; blank selects
     *                        {@code target/shaft-merged-report}
     * @return merged Allure results directory, speedboard path, and flaky-clustering summary
     */
    @Tool(name = "report_merge_shards", description = "merges N per-shard Allure/trace/doctor-intelligence blobs into one Allure result set plus a flaky-clustering speedboard HTML")
    public McpMergeShardsResult reportMergeShards(List<String> shardBlobPaths, @Nullable @ToolParam(required = false) String outputDirectory) {
        List<Path> shardRoots = workspacePolicy.existingList(shardBlobPaths, "Shard blob path");
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("target/shaft-merged-report", "Merged report output directory")
                : workspacePolicy.output(outputDirectory, "Merged report output directory");
        MergedReport report = ShardMerger.merge(shardRoots, output);
        return new McpMergeShardsResult(
                "1.0",
                relative(report.mergedAllureResultsDirectory()),
                relative(report.speedboardHtmlPath()),
                report.shardCount(),
                report.totalResults(),
                report.flakyClusters(),
                report.shardIntelligence(),
                report.warnings());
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
        Path history = resolveOptionalReadable(
                historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        return AllureHistoryIngestor.ingest(history, doctor, results, limit);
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
        Path history = resolveOptionalReadable(
                historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        int threshold = transitionThreshold == null ? 3 : transitionThreshold;
        AllureHistoryModels.HistoryView view =
                AllureHistoryIngestor.ingest(history, doctor, results, limit);
        return DualFlakeComputer.compute(view, limit, threshold);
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
        Path history = resolveOptionalReadable(
                historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(doctorReportPath, null, "Doctor report JSON");
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        int limit = limitPerHistoryId == null ? 10 : limitPerHistoryId;
        int threshold = flakyTransitionThreshold == null ? 3 : flakyTransitionThreshold;
        AllureHistoryModels.HistoryView view =
                AllureHistoryIngestor.ingest(history, doctor, results, limit);
        return SmartTagsComputer.compute(view, limit, threshold);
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
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        Path doctor = resolveOptionalReadable(doctorReportPath, null, "Doctor report JSON");
        return UniqueErrorClusterer.cluster(results, doctor);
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
        Path reports = resolveOptionalReadable(
                reportsPath, "target/shaft-heal/reports", "SHAFT Heal reports directory");
        Path proposals = resolveOptionalReadable(
                proposalsPath, "target/shaft-doctor/healing-proposals",
                "SHAFT Heal proposal manifests directory");
        return HealInsightsAggregator.aggregate(reports, proposals);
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
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        Path report = resolveExplicitReport(reportPath);
        if (report == null) {
            report = McpAllureResultsLocator.latestReport(workspacePolicy.root()).orElse(null);
        }
        if (results == null) {
            results = McpAllureResultsLocator.latest(workspacePolicy.root());
        }
        boolean wantOpen = openInBrowser == null || openInBrowser;
        boolean opened = false;
        if (report != null && wantOpen) {
            opened = browseHtml(report);
        }
        ReportSummaryModels.OpenView view = ReportSummaryComputer.openView(report, results, opened);
        if (!view.empty()) {
            return new ReportSummaryModels.OpenView(
                    view.schemaVersion(),
                    false,
                    "",
                    relativeOrAbsolute(report),
                    results == null ? "" : relativeOrAbsolute(results),
                    opened,
                    "",
                    view.warnings());
        }
        return view;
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
        Path results = resolveOptionalReadable(
                allureResultsPath, "target/allure-results", "Allure results directory");
        if (results == null || !Files.isDirectory(results)) {
            Path discovered = McpAllureResultsLocator.latest(workspacePolicy.root());
            if (discovered != null) {
                results = discovered;
            }
        }
        Path report = resolveExplicitReport(reportPath);
        if (report == null) {
            report = McpAllureResultsLocator.latestReport(workspacePolicy.root()).orElse(null);
        }
        Path history = resolveOptionalReadable(
                historyPath, "target/history.jsonl", "Allure history.jsonl");
        Path doctor = resolveOptionalReadable(doctorReportPath, null, "Doctor report JSON");
        Path healReports = resolveOptionalReadable(
                healReportsPath, "target/shaft-heal/reports", "SHAFT Heal reports directory");
        Path healProposals = resolveOptionalReadable(
                healProposalsPath, "target/shaft-doctor/healing-proposals",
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
                results == null ? view.allureResultsPath() : relativeOrAbsolute(results),
                report == null ? view.reportPath() : relativeOrAbsolute(report),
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
        String act = action == null || action.isBlank() ? "list" : action.trim().toLowerCase(Locale.ROOT);
        LocalMuteStore store = LocalMuteStore.open(
                resolveMuteStorePath(muteStorePath),
                recoverAfterPasses == null ? LocalMuteModels.DEFAULT_RECOVER_AFTER_PASSES : recoverAfterPasses);
        return dispatchMuteAction(act, store, testId, reason, recoverAfterPasses, passed, writeSurefireExcludes, action);
    }

    private static LocalMuteModels.MuteTable dispatchMuteAction(
            String act,
            LocalMuteStore store,
            String testId,
            String reason,
            Integer recoverAfterPasses,
            Boolean passed,
            Boolean writeSurefireExcludes,
            String originalAction) {
        return switch (act) {
            case "mute", "add", "quarantine" -> store.mute(testId, reason, recoverAfterPasses, writeSurefireExcludes);
            case "unmute", "remove", "clear" -> store.unmute(testId);
            case "observe", "record", "outcome" -> observeMute(store, testId, passed);
            case "list", "mutes", "status" -> store.list();
            default -> throw new IllegalArgumentException(
                    "Unknown report_mute action '" + originalAction + "'. Use mute, unmute, list, or observe.");
        };
    }

    private static LocalMuteModels.MuteTable observeMute(LocalMuteStore store, String testId, Boolean passed) {
        if (passed == null) {
            throw new IllegalArgumentException("passed=true|false is required for action=observe");
        }
        return store.observe(testId, passed);
    }

    private Path resolveMuteStorePath(String muteStorePath) {
        if (muteStorePath == null || muteStorePath.isBlank()) {
            return LocalMuteStore.defaultStorePath(workspacePolicy.root());
        }
        return workspacePolicy.output(muteStorePath.trim(), "Local mute store");
    }


    private Path resolveExplicitReport(String reportPath) {
        if (reportPath == null || reportPath.isBlank()) {
            return null;
        }
        Path candidate = workspacePolicy.output(reportPath.trim(), "Allure HTML report");
        return Files.isRegularFile(candidate) ? candidate : null;
    }

    private String relativeOrAbsolute(Path path) {
        if (path == null) {
            return "";
        }
        try {
            Path root = workspacePolicy.root();
            Path absolute = path.toAbsolutePath().normalize();
            if (absolute.startsWith(root)) {
                return relative(absolute);
            }
        } catch (RuntimeException ignored) {
            // fall through to absolute path
        }
        return path.toAbsolutePath().normalize().toString().replace('\\', '/');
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

    private Path resolveOptionalReadable(String value, String defaultRelative, String label) {
        if (value != null && !value.isBlank()) {
            return workspacePolicy.output(value.trim(), label);
        }
        if (defaultRelative == null || defaultRelative.isBlank()) {
            return null;
        }
        return resolveDefaultReadablePath(defaultRelative, label);
    }

    private Path resolveDefaultReadablePath(String defaultRelative, String label) {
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
        RetroStore store = RetroStore.open(workspacePolicy.root());
        String effectiveMode = resolveRetroMode(mode);
        int cap = resolveRetroLimit(limit, effectiveMode);
        List<String> safeFiles = files == null ? List.of() : files;
        String brief = store.brief(surface, safeFiles, Math.min(cap, 10));
        String needle = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        int queryCap = needle.isEmpty() ? cap : Math.max(cap, 100);
        RetroModels.QueryResult queried = store.query(buildRetroFilter(status, surface, safeFiles, includeEphemeral, queryCap));
        List<RetroModels.RetroItem> matched = needle.isEmpty()
                ? queried.items()
                : queried.items().stream().filter(it -> matchesRetroQuery(it, needle)).limit(cap).toList();
        List<RetroModels.RetroItem> allItems = store.query(
                new RetroModels.QueryFilter("all", "", List.of(), "", true, 100)).items();
        int totalPersistent = (int) allItems.stream().filter(RetroModels.RetroItem::persistent).count();
        int totalEphemeral = allItems.size() - totalPersistent;
        return new McpRetroQueryView(
                "1.0",
                effectiveMode,
                brief,
                matched.size(),
                totalPersistent,
                totalEphemeral,
                matched);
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
        RetroStore store = RetroStore.open(workspacePolicy.root());
        return store.record(new RetroModels.RecordRequest(
                title,
                signature,
                surface,
                causeCategory,
                severity,
                runId,
                detail,
                testId,
                impactedFiles == null ? List.of() : impactedFiles,
                Boolean.TRUE.equals(forcePromote)));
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
        RetroStore store = RetroStore.open(workspacePolicy.root());
        String act = normalizeRetroText(action, "status").toLowerCase(Locale.ROOT);
        String safeId = normalizeRetroText(id, "");
        return switch (act) {
            case "promote" -> store.promote(safeId, note);
            case "resolve" -> store.resolve(safeId, note);
            case "observe" -> observeRetroOutcome(store, testId, passed, runId);
            default -> store.update(safeId, normalizeRetroText(status, act), note, null, Boolean.FALSE);
        };
    }

    private RetroModels.MutationResult observeRetroOutcome(
            RetroStore store, @Nullable String testId, @Nullable Boolean passed, @Nullable String runId) {
        if (passed == null) {
            throw new IllegalArgumentException("passed=true|false is required when action=observe");
        }
        List<RetroModels.RetroItem> touched = store.observeTestOutcome(normalizeRetroText(testId, ""), passed, runId);
        return new RetroModels.MutationResult(
                "1.0",
                "ok",
                "Observed test outcome across " + touched.size() + " retrospective item(s).",
                touched.isEmpty() ? null : touched.getFirst(),
                false,
                DurableStatePaths.retroItemsDir(workspacePolicy.root()).toString(),
                DurableStatePaths.retroDigestFile(workspacePolicy.root()).toString(),
                DurableStatePaths.patternsFile(workspacePolicy.root()).toString());
    }

    private static String resolveRetroMode(@Nullable String mode) {
        return mode != null && "brief".equalsIgnoreCase(mode.trim()) ? "brief" : "query";
    }

    private static int resolveRetroLimit(@Nullable Integer limit, String effectiveMode) {
        if (limit != null && limit > 0) {
            return limit;
        }
        return "brief".equals(effectiveMode) ? 3 : 20;
    }

    private static RetroModels.QueryFilter buildRetroFilter(
            @Nullable String status, @Nullable String surface, List<String> safeFiles,
            @Nullable Boolean includeEphemeral, int cap) {
        return new RetroModels.QueryFilter(
                normalizeRetroText(status, "active"),
                surface == null ? "" : surface,
                safeFiles,
                "",
                Boolean.TRUE.equals(includeEphemeral),
                cap);
    }

    private static boolean matchesRetroQuery(RetroModels.RetroItem item, String needle) {
        return containsLower(item.id(), needle)
                || containsLower(item.title(), needle)
                || containsLower(item.signature(), needle)
                || containsLower(item.causeCategory(), needle)
                || containsLower(item.surface(), needle)
                || containsLower(item.resolution(), needle)
                || item.linkedTests().stream().anyMatch(t -> containsLower(t, needle));
    }

    private static boolean containsLower(@Nullable String text, String needle) {
        return text != null && text.toLowerCase(Locale.ROOT).contains(needle);
    }

    private static String normalizeRetroText(@Nullable String value, String fallback) {
        return value == null || value.isBlank() ? fallback : value.trim();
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
        TraceDocument trace = readTrace(tracePath);
        McpTraceSummary summary = summarize(trace);
        CauseCategory cause = cause(summary);
        List<String> evidenceIds = List.of("trace-failed-action", "trace-exception", "trace-source");
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                cause,
                List.of(),
                summary.failedAction().name().isBlank() ? Confidence.MEDIUM : Confidence.HIGH,
                diagnosisSummary(summary),
                "Trace analysis uses the failed structured action, exception, source context, and optional trace evidence.",
                List.of(new Finding(
                        "trace-failure",
                        Finding.Kind.OBSERVATION,
                        cause,
                        Finding.Severity.ERROR,
                        "SHAFT trace captured the failed action",
                        findingDetail(summary),
                        "mcp-trace-failure",
                        evidenceIds)),
                List.of(new Remediation(
                        "trace-next-step",
                        remediationTitle(cause),
                        remediationAction(summary, cause),
                        List.of("trace-failure"),
                        evidenceIds)),
                missingEvidence(summary));
        DoctorAnalysisResult result = new DoctorAnalysisResult(
                evidenceBundle(trace, summary, evidenceIds),
                diagnosis,
                relative(trace.path()),
                relative(trace.path()),
                "");
        return remediationService.build(
                result,
                null,
                List.of(),
                false,
                ApprovalPolicy.denyAll(),
                "driver",
                backend(backend));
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

    private TraceDocument readTrace(String tracePath) {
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
            return new TraceDocument(path, content, JSON.readTree(content));
        } catch (IOException exception) {
            throw new IllegalArgumentException("Trace path could not be read.", exception);
        }
    }

    private TraceDocument traceFromDirectory(Path directory) throws IOException {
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

    private TraceDocument traceFromIndex(Path indexPath) throws IOException {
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

    private TraceDocument traceFromZip(Path archive) throws IOException {
        return traceFromZip(archive, archive);
    }

    private TraceDocument traceFromZip(Path archive, Path publicPath) throws IOException {
        try (InputStream input = Files.newInputStream(archive);
             ZipInputStream zip = new ZipInputStream(input)) {
            ZipEntry entry;
            while ((entry = zip.getNextEntry()) != null) {
                if ("shaft-trace.json".equals(entry.getName())) {
                    try {
                        String content = readBoundedUtf8(zip, entry, MAX_TRACE_JSON_BYTES, archive.getParent());
                        zip.closeEntry();
                        return new TraceDocument(publicPath, content, JSON.readTree(content));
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

    private McpTraceSummary summarize(TraceDocument trace) {
        JsonNode root = trace.root();
        TraceEvidence evidence = traceEvidence(root);
        JsonNode test = evidence.test();
        JsonNode source = evidence.source();
        JsonNode exception = root.path("exception");
        JsonNode actionNode = failedAction(evidence.actions());
        McpTraceActionSummary action = action(actionNode, evidence.publicV2());
        String exceptionType = action.exceptionType().isBlank() ? text(exception.path("type")) : action.exceptionType();
        String exceptionMessage = action.exceptionMessage().isBlank()
                ? text(exception.path("message"))
                : action.exceptionMessage();
        ObjectNode actionability = JSON.createObjectNode();
        if (actionNode.path("actionability").isObject()) {
            actionability.setAll((ObjectNode) redactedJson(actionNode.path("actionability")));
        }
        ObjectNode locatorHealth = JSON.createObjectNode();
        if (root.path("locatorHealth").isObject()) {
            locatorHealth.setAll((ObjectNode) redactedJson(root.path("locatorHealth")));
        }
        return new McpTraceSummary(
                "1.0",
                relative(trace.path()),
                text(test.path("status")),
                text(test.path("className")),
                text(test.path("methodName")),
                text(test.path("displayName")),
                action,
                exceptionType,
                exceptionMessage,
                text(source.path("file")),
                text(source.path("line")),
                text(source.path("snippet")),
                actionability,
                locatorHealth,
                networkFindings(evidence.network()),
                consoleFindings(evidence.console()),
                recommendations(action, exceptionType, exceptionMessage),
                List.of());
    }

    private TraceEvidence traceEvidence(JsonNode root) {
        String schemaVersion = text(root.path("schemaVersion"));
        if (schemaVersion.startsWith("3.")) {
            JsonNode evidence = root.path("evidence");
            if (!evidence.path("actions").isArray()) {
                throw new IllegalArgumentException("Trace v3 evidence.actions must be an array.");
            }
            return new TraceEvidence(root.path("test"), evidence.path("actions"),
                    evidence.path("network"), evidence.path("console"), root.path("source"), false);
        }
        if (schemaVersion.startsWith("2.")) {
            if (!root.path("events").isArray()) {
                throw new IllegalArgumentException("Trace v2 events must be an array.");
            }
            ObjectNode test = JSON.createObjectNode();
            String testId = text(root.path("testId"));
            JsonNode primaryAction = failedAction(root.path("events"));
            test.put("className", "");
            test.put("methodName", "");
            test.put("displayName", testId);
            test.put("status", text(primaryAction.path("status")).toLowerCase(Locale.ROOT));
            return new TraceEvidence(test, root.path("events"), root.path("network"), root.path("console"),
                    source(primaryAction), true);
        }
        if (!schemaVersion.isBlank() && !schemaVersion.startsWith("1.")) {
            throw new IllegalArgumentException("Unsupported trace schema major version "
                    + schemaVersion.split("\\.", 2)[0] + ".");
        }
        return new TraceEvidence(root.path("test"), root.path("actions"), root.path("network"),
                root.path("console"), root.path("source"), false);
    }

    private ObjectNode source(JsonNode action) {
        String frame = text(action.path("source"));
        ObjectNode source = JSON.createObjectNode();
        source.put("frame", frame);
        java.util.regex.Matcher matcher = Pattern.compile("\\(([^():]+):(\\d+)\\)$").matcher(frame);
        boolean matched = matcher.find();
        source.put("file", matched ? matcher.group(1) : "");
        source.put("line", matched ? matcher.group(2) : "");
        source.put("snippet", "");
        return source;
    }

    private record TraceEvidence(JsonNode test, JsonNode actions, JsonNode network, JsonNode console, JsonNode source,
                                 boolean publicV2) { }

    private JsonNode failedAction(JsonNode actions) {
        if (!actions.isArray()) {
            return JSON.createObjectNode();
        }
        for (JsonNode action : actions) {
            if (!"passed".equalsIgnoreCase(textOr(action.path("status"), ""))) {
                return action;
            }
        }
        return actions.isEmpty() ? JSON.createObjectNode() : actions.get(0);
    }

    private McpTraceActionSummary action(JsonNode action, boolean publicV2) {
        JsonNode exception = action.path("exception");
        JsonNode metadata = action.path("metadata");
        return new McpTraceActionSummary(
                text(action.path("id")),
                text(action.path("category")),
                text(action.path("name")),
                text(action.path("status")).toLowerCase(Locale.ROOT),
                publicV2 ? text(action.path("target")) : text(action.path("locator")),
                publicV2 ? text(metadata.path("url")) : text(action.path("url")),
                text(action.path("message")),
                publicV2 ? text(metadata.path("exceptionType")) : text(exception.path("type")),
                publicV2 ? text(metadata.path("exceptionMessage")) : text(exception.path("message")),
                action.path("durationMs").asLong(0L));
    }

    private List<String> networkFindings(JsonNode network) {
        if (!network.isArray()) {
            return List.of();
        }
        List<String> findings = new ArrayList<>();
        for (JsonNode entry : network) {
            int status = entry.path("status").asInt(-1);
            String failureReason = text(entry.path("failureReason"));
            if (status >= 400 || status <= 0 || !failureReason.isBlank()) {
                String method = text(entry.path("method"));
                String url = text(entry.path("url"));
                String suffix = failureReason.isBlank() ? "" : " " + failureReason;
                findings.add((method + " " + status + " " + url + suffix).trim());
            }
            if (findings.size() >= MAX_FINDINGS) {
                break;
            }
        }
        return List.copyOf(findings);
    }

    private List<String> consoleFindings(JsonNode console) {
        if (!console.isArray()) {
            return List.of();
        }
        List<String> findings = new ArrayList<>();
        for (JsonNode entry : console) {
            String level = text(entry.path("level"));
            String message = text(entry.path("message"));
            if (!level.isBlank() || !message.isBlank()) {
                findings.add((level + " " + message).trim());
            }
            if (findings.size() >= MAX_FINDINGS) {
                break;
            }
        }
        return List.copyOf(findings);
    }

    private List<String> recommendations(McpTraceActionSummary action, String exceptionType, String exceptionMessage) {
        LinkedHashSet<String> recommendations = new LinkedHashSet<>();
        recommendations.add("Use trace_read on the returned tracePath for full bounded evidence.");
        recommendations.add("Use doctor_analyze_trace for deterministic remediation guidance.");
        if (!action.locator().isBlank()) {
            recommendations.add("Inspect the current DOM before changing locator: browser_get_page_dom (dispatches to the active engine).");
        }
        String combined = (exceptionType + " " + exceptionMessage).toLowerCase(Locale.ROOT);
        if (combined.contains("timeout") || combined.contains("clickable") || combined.contains("interactable")) {
            recommendations.add("Check page readiness and add an evidence-backed SHAFT wait or assertion before the action.");
        }
        return List.copyOf(recommendations);
    }

    private CauseCategory cause(McpTraceSummary summary) {
        String combined = (summary.failedAction().locator() + " " + summary.exceptionType() + " "
                + summary.exceptionMessage() + " " + summary.failedAction().message()).toLowerCase(Locale.ROOT);
        if (combined.contains("nosuchelement") || combined.contains("no such element")
                || combined.contains("staleelement") || combined.contains("locator")
                || combined.contains("by.cssselector") || combined.contains("by.id")
                || combined.contains("by.xpath")) {
            return CauseCategory.LOCATOR;
        }
        if (combined.contains("timeout") || combined.contains("clickable") || combined.contains("interactable")
                || combined.contains("displayed") || combined.contains("enabled")) {
            return CauseCategory.TIMING_SYNCHRONIZATION;
        }
        if (combined.contains("assert")) {
            return CauseCategory.TEST;
        }
        return CauseCategory.UNKNOWN;
    }

    private EvidenceBundle evidenceBundle(TraceDocument trace, McpTraceSummary summary, List<String> evidenceIds) {
        List<EvidenceItem> evidence = List.of(
                evidence(evidenceIds.get(0), EvidenceCategory.OTHER, trace.path(), failedActionEvidence(summary),
                        Map.of("failureMessage", summary.failedAction().message() + " " + summary.exceptionMessage(),
                                "traceTop", summary.failedAction().locator())),
                evidence(evidenceIds.get(1), EvidenceCategory.EXCEPTION_CHAIN, trace.path(),
                        summary.exceptionType() + ": " + summary.exceptionMessage(), Map.of()),
                evidence(evidenceIds.get(2), EvidenceCategory.OTHER, trace.path(),
                        summary.sourceFile() + ":" + summary.sourceLine() + System.lineSeparator()
                                + summary.sourceSnippet(), Map.of()));
        return new EvidenceBundle(
                EvidenceBundle.CURRENT_SCHEMA_VERSION,
                "trace-" + sha256((relative(trace.path()) + summary.failedAction().id()).getBytes(StandardCharsets.UTF_8)).substring(0, 16),
                evidence,
                new RedactionSummary(List.of("mcp-trace-output-redaction"), List.of(), 0),
                Map.of("tracePath", relative(trace.path())));
    }

    private EvidenceItem evidence(
            String id,
            EvidenceCategory category,
            Path tracePath,
            String content,
            Map<String, String> attributes) {
        String safeContent = clip(redact(content), 8_000);
        String digest = sha256(safeContent.getBytes(StandardCharsets.UTF_8));
        return new EvidenceItem(
                id,
                category,
                "text/plain",
                relative(tracePath),
                digest,
                safeContent.getBytes(StandardCharsets.UTF_8).length,
                safeContent,
                true,
                content.length() > safeContent.length(),
                attributes,
                new EvidenceProvenance("mcp-trace", relative(tracePath), digest));
    }

    private String failedActionEvidence(McpTraceSummary summary) {
        try {
            ObjectNode node = JSON.createObjectNode();
            node.put("action", summary.failedAction().name());
            node.put("status", summary.failedAction().status());
            node.put("locator", summary.failedAction().locator());
            node.put("url", summary.failedAction().url());
            node.put("message", summary.failedAction().message());
            node.put("exceptionType", summary.exceptionType());
            node.put("exceptionMessage", summary.exceptionMessage());
            node.set("actionability", summary.actionability());
            node.set("locatorHealth", summary.locatorHealth());
            node.set("networkFindings", JSON.valueToTree(summary.networkFindings()));
            node.set("consoleFindings", JSON.valueToTree(summary.consoleFindings()));
            return JSON.writeValueAsString(node);
        } catch (RuntimeException exception) {
            return findingDetail(summary);
        }
    }

    private String diagnosisSummary(McpTraceSummary summary) {
        String action = summary.failedAction().name().isBlank() ? "trace action" : summary.failedAction().name();
        String locator = summary.failedAction().locator().isBlank() ? "without locator" : "on " + summary.failedAction().locator();
        String exception = summary.exceptionType().isBlank() ? summary.exceptionMessage() : summary.exceptionType();
        return (action + " failed " + locator + " in " + summary.testClass() + "." + summary.testMethod()
                + (exception.isBlank() ? "." : " with " + exception + ".")).trim();
    }

    private String findingDetail(McpTraceSummary summary) {
        return "Failed action=" + summary.failedAction().name()
                + ", locator=" + summary.failedAction().locator()
                + ", exception=" + summary.exceptionType()
                + ", source=" + summary.sourceFile() + ":" + summary.sourceLine();
    }

    private String remediationTitle(CauseCategory cause) {
        return switch (cause) {
            case LOCATOR -> "Inspect and repair the failing locator";
            case TIMING_SYNCHRONIZATION -> "Add an evidence-backed wait or state assertion";
            default -> "Inspect trace evidence before changing test code";
        };
    }

    private String remediationAction(McpTraceSummary summary, CauseCategory cause) {
        String base = "Start from trace_read, then inspect the failed action and source line "
                + summary.sourceFile() + ":" + summary.sourceLine() + ". ";
        return switch (cause) {
            case LOCATOR -> base + "Use DOM/screenshot evidence before replacing locator "
                    + summary.failedAction().locator() + ".";
            case TIMING_SYNCHRONIZATION -> base + "Add the smallest SHAFT wait or assertion before "
                    + summary.failedAction().name() + ".";
            default -> base + "Classify whether this is product, test data, environment, or locator behavior.";
        };
    }

    private List<String> missingEvidence(McpTraceSummary summary) {
        List<String> missing = new ArrayList<>();
        if (summary.failedAction().locator().isBlank()) {
            missing.add("No failed action locator was present in the trace.");
        }
        if (summary.sourceFile().isBlank()) {
            missing.add("No source context was present in the trace.");
        }
        return List.copyOf(missing);
    }

    private CodegenBackend backend(String value) {
        String backend = value == null ? "" : value.trim();
        return "playwright".equalsIgnoreCase(backend) ? CodegenBackend.PLAYWRIGHT : CodegenBackend.WEBDRIVER;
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
        entries.properties().forEach(entry -> result.put(entry.getKey(), text(entry.getValue())));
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
        return node == null || node.isMissingNode() || node.isNull() ? "" : clip(redact(node.asText()), 2_000);
    }

    private static String textOr(JsonNode node, String fallback) {
        if (node == null || node.isMissingNode() || node.isNull()) {
            return fallback;
        }
        String value = node.asText();
        return value.isBlank() ? fallback : value;
    }

    private static String redact(String value) {
        String redacted = value == null ? "" : value;
        redacted = AUTHORIZATION_PATTERN.matcher(redacted).replaceAll("$1********");
        redacted = COOKIE_PATTERN.matcher(redacted).replaceAll("$1$2********");
        redacted = URL_CREDENTIAL_PATTERN.matcher(redacted).replaceAll("$1********$2");
        redacted = SECRET_JSON_PATTERN.matcher(redacted).replaceAll("$1********$2");
        return SECRET_ASSIGNMENT_PATTERN.matcher(redacted).replaceAll("$1$2********");
    }

    private static JsonNode redactedJson(JsonNode node) {
        try {
            return JSON.readTree(redact(JSON.writeValueAsString(node)));
        } catch (RuntimeException exception) {
            return JSON.createObjectNode();
        }
    }

    private static String clip(String value, int maxLength) {
        String safe = value == null ? "" : value;
        return safe.length() <= maxLength ? safe : safe.substring(0, maxLength);
    }

    private static String sha256(byte[] bytes) {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 is unavailable.", exception);
        }
    }

    private record TraceDocument(Path path, String content, JsonNode root) {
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
