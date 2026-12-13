package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.trace.TraceSession;
import com.shaft.tools.io.trace.TraceArtifactReference;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.WebDriver;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Comparator;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicInteger;

import static com.shaft.tools.io.internal.FailureTraceJsonHelper.*;

/**
 * Builds the failure-scoped SHAFT trace viewer artifacts attached to Allure.
 */
public final class FailureTraceReporter {
    private static final ObjectMapper JSON = new ObjectMapper();
    // Shared with FailureTraceRedactor for reflective registry reset in WebDriverMobileValidationTest.
    @SuppressWarnings({"UnusedVariable", "unused"})
    private static final ThreadLocal<LinkedHashSet<String>> EXACT_SENSITIVE_VALUES =
            FailureTraceRedactor.EXACT_SENSITIVE_VALUES;
    @SuppressWarnings({"UnusedVariable", "unused"})
    private static final ThreadLocal<LinkedHashSet<String>> SOURCE_SENSITIVE_VALUES =
            FailureTraceRedactor.SOURCE_SENSITIVE_VALUES;
    private static final int MAX_SOURCE_FILE_CHARACTERS = 100_000;
    private static final ThreadLocal<String> CURRENT_NETWORK_JSON = ThreadLocal.withInitial(() -> "[]");
    private static final ThreadLocal<Map<String, byte[]>> CURRENT_SCREENSHOTS = ThreadLocal.withInitial(Map::of);
    private static final ThreadLocal<TraceArtifactManifest> CURRENT_ARTIFACT_MANIFEST = new ThreadLocal<>();
    private static final int MAX_PLAYWRIGHT_EVIDENCE_BYTES = 512 * 1024;
    private static final int MAX_PLAYWRIGHT_SNAPSHOT_BYTES = 128 * 1024;
    private static final int MAX_PLAYWRIGHT_SNAPSHOTS = 16;
    private static final ConcurrentMap<String, AtomicInteger> ATTEMPT_COUNTERS = new ConcurrentHashMap<>();
    private static final ConcurrentMap<String, List<AttemptRecord>> ATTEMPT_HISTORY = new ConcurrentHashMap<>();
    private static final ConcurrentMap<String, Object> TRACE_LOCKS = new ConcurrentHashMap<>();
    private static final ConcurrentMap<String, Integer> LATEST_PUBLISHED_ATTEMPT = new ConcurrentHashMap<>();
    private static final ConcurrentMap<String, TraceIndexSnapshot> LATEST_INDEX = new ConcurrentHashMap<>();

    private FailureTraceReporter() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Attaches the trace ZIP bundle when the current trace mode applies.
     *
     * @param info        current test metadata
     * @param logText     current test log
     * @param attachments generated artifact file paths already known to SHAFT
     */
    public static void attachOnFailure(ExecutionMetadata info, String logText, List<String> attachments) {
        if (!shouldAttachTrace(info)) {
            return;
        }
        Path completedArchive = null;
        try {
            stopPlaywrightTraceIfRunning();
            String testId = safeTestId(info);
            int attempt = ATTEMPT_COUNTERS.computeIfAbsent(testId, id -> new AtomicInteger()).incrementAndGet();
            String json = renderTraceJson(info, logText, attachments, attempt);
            Map<String, byte[]> screenshots = CURRENT_SCREENSHOTS.get();
            List<String> omitted = omittedEntries(json, CURRENT_ARTIFACT_MANIFEST.get());
            // In-report trace launcher (issue #3534 P2): the viewer HTML is fully self-contained --
            // it embeds the trace JSON (with base64 screenshots and inline DOM snapshots) and reads
            // everything from that embedded data, referencing no sibling files -- so attach it
            // directly for a one-click, in-report open, alongside the zip kept for full-fidelity
            // offline download.
            completedArchive = completedArchivePath(info, attempt);
            long maxBytes = configuredMaxArtifactBytes();
            TraceArchiveBundle bundle = convergeTraceArchive(completedArchive, json, CURRENT_NETWORK_JSON.get(),
                    screenshots, CURRENT_ARTIFACT_MANIFEST.get(), maxBytes, Math.multiplyExact((long) maxBytes, 4L),
                    aggregateOmissionMarker(), omitted);
            String html = bundle.html();
            omitted = bundle.omitted();
            attach("html", "shaft-trace.html", html.getBytes(StandardCharsets.UTF_8), traceViewerLabel(info, attempt));
            if (persistTraceArtifacts(info, completedArchive, screenshots, attempt, omitted)) {
                AttachmentReporter.attachBasedOnFileType("zip", "shaft-trace.zip", completedArchive,
                        traceAttachmentLabel(info, attempt));
            }
        } catch (RuntimeException e) {
            ReportManagerHelper.logDiscrete("Could not attach SHAFT trace report: " + e.getMessage(), Level.WARN);
        } finally {
            if (completedArchive != null) {
                try {
                    Files.deleteIfExists(completedArchive);
                } catch (IOException e) {
                    ReportManagerHelper.logDiscrete("Could not remove temporary SHAFT trace archive: " + e.getMessage(),
                            Level.WARN);
                }
            }
            CURRENT_NETWORK_JSON.remove();
            CURRENT_SCREENSHOTS.remove();
            closeArtifactManifest();
        }
    }

    private static void stopPlaywrightTraceIfRunning() {
        try {
            RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
            if (playwright != null) {
                playwright.stopTraceIfRunning();
            }
        } catch (RuntimeException e) {
            ReportManagerHelper.logDiscrete("Could not stop Playwright tracing before SHAFT trace generation: "
                    + e.getMessage(), Level.WARN);
        }
    }

    static String renderTraceJson(ExecutionMetadata info, String logText, List<String> attachments) {
        return renderTraceJson(info, logText, attachments, 1);
    }

    private record TraceEvidenceBundle(
            Throwable throwable,
            SourceContext source,
            Snapshot snapshot,
            List<TraceEventRecorder.ActionEvent> actions,
            String observabilityJson,
            String networkJson,
            String consoleJson,
            PlaywrightEvidence playwrightEvidence,
            List<TraceEventRecorder.VisualComparison> visualComparisons) {
    }

    static String renderTraceJson(ExecutionMetadata info, String logText, List<String> attachments, int attempt) {
        Throwable throwable = info == null ? null : info.throwable();
        boolean suppressBrowserArtifacts = shouldOmitSensitiveBrowserEvidence()
                || containsSensitiveThrowable(throwable);
        TraceEvidenceBundle evidence = collectTraceEvidence(info, throwable, suppressBrowserArtifacts);
        TraceSession traceSession = TraceSchemaSerializer.create(safeTestId(info), attempt, evidence.actions(),
                CURRENT_ARTIFACT_MANIFEST.get().references());
        StringBuilder json = new StringBuilder();
        json.append("{\n");
        appendTraceHeaderAndEnv(json, info, throwable, attempt, traceSession, evidence.source());
        appendSnapshotAndEvidence(json, evidence, logText, attachments);
        json.append("}\n");
        return json.toString();
    }

    private static TraceEvidenceBundle collectTraceEvidence(
            ExecutionMetadata info, Throwable throwable, boolean suppressBrowserArtifacts) {
        SourceContext source = sourceContext(info);
        Snapshot snapshot = suppressBrowserArtifacts
                ? new Snapshot("none", "omitted", "omitted-sensitive",
                "Browser snapshot was omitted at the sensitive-data boundary.", "omitted-sensitive", "", 0, false)
                : snapshot();
        List<TraceEventRecorder.ActionEvent> actions = TraceEventRecorder.drain().stream()
                .map(FailureTraceReporter::resanitizeActionDom)
                .toList();
        Map<String, TraceEventRecorder.ActionSnapshots> actionSnapshots = resanitizeActionSnapshots(
                TraceEventRecorder.drainActionSnapshots());
        RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
        Path nativeTrace = suppressBrowserArtifacts || playwright == null ? null : playwright.lastTracePath();
        if (suppressBrowserArtifacts) {
            actions = actions.stream().map(FailureTraceReporter::withoutBrowserEvidence).toList();
            actionSnapshots = Map.of();
        }
        return finalizeTraceEvidence(
                throwable, source, snapshot, actions, actionSnapshots, nativeTrace, suppressBrowserArtifacts);
    }

    private static TraceEvidenceBundle finalizeTraceEvidence(
            Throwable throwable,
            SourceContext source,
            Snapshot snapshot,
            List<TraceEventRecorder.ActionEvent> actions,
            Map<String, TraceEventRecorder.ActionSnapshots> actionSnapshots,
            Path nativeTrace,
            boolean suppressBrowserArtifacts) {
        Map<String, Long> downscaledScreenshots = new LinkedHashMap<>(TraceEventRecorder.drainDownscaledScreenshots());
        List<TraceEventRecorder.VisualComparison> visualComparisons = suppressBrowserArtifacts
                ? List.of() : TraceEventRecorder.drainVisualComparisons();
        List<TraceEventRecorder.ActionEvent> sizedActions = downscaleOversizedScreenshots(
                actions, configuredMaxArtifactBytes(), downscaledScreenshots);
        CURRENT_SCREENSHOTS.set(decodeScreenshots(sizedActions));
        if (suppressBrowserArtifacts) {
            BrowserObservabilityRecorder.clear();
        } else {
            BrowserObservabilityRecorder.collectConsole(RuntimeGuiBridge.activeDriver());
        }
        String observabilityJson = suppressBrowserArtifacts
                ? "{\"warnings\": []}" : BrowserObservabilityRecorder.drainMetadataJson();
        String networkJson = suppressBrowserArtifacts ? "[]" : BrowserObservabilityRecorder.drainNetworkJson();
        CURRENT_NETWORK_JSON.set(networkJson);
        String consoleJson = suppressBrowserArtifacts ? "[]" : BrowserObservabilityRecorder.drainConsoleJson();
        closeArtifactManifest();
        String omissionMarker = "Omitted because artifact exceeded shaft.trace.maxArtifactMb="
                + Properties.reporting.traceMaxArtifactMb();
        TraceArtifactManifest manifest = TraceArtifactManifest.create(networkJson, CURRENT_SCREENSHOTS.get(),
                snapshotResources(sizedActions, actionSnapshots), nativeTrace, configuredMaxArtifactBytes(),
                omissionMarker, downscaledScreenshots);
        CURRENT_ARTIFACT_MANIFEST.set(manifest);
        PlaywrightEvidence playwrightEvidence = importPlaywrightEvidence(sizedActions, manifest.stagedNativeTrace(),
                nativeTrace != null, suppressBrowserArtifacts);
        List<TraceEventRecorder.ActionEvent> finalActions = stripOmittedScreenshots(
                playwrightEvidence.actions(), manifest);
        return new TraceEvidenceBundle(throwable, source, snapshot, finalActions, observabilityJson,
                networkJson, consoleJson, playwrightEvidence, visualComparisons);
    }

    private static List<TraceEventRecorder.ActionEvent> stripOmittedScreenshots(
            List<TraceEventRecorder.ActionEvent> actions, TraceArtifactManifest manifest) {
        Set<String> omittedScreenshotIds = manifest.references().stream()
                .filter(TraceArtifactReference::omitted)
                .filter(reference -> "screenshot".equals(reference.kind()))
                .map(reference -> reference.id().replaceFirst("^screenshot-", ""))
                .collect(java.util.stream.Collectors.toUnmodifiableSet());
        if (omittedScreenshotIds.isEmpty()) {
            return actions;
        }
        return actions.stream().map(action -> omittedScreenshotIds.contains(action.id())
                ? withoutScreenshot(action) : action).toList();
    }

    private static void appendTraceHeaderAndEnv(
            StringBuilder json, ExecutionMetadata info, Throwable throwable, int attempt,
            TraceSession traceSession, SourceContext source) {
        field(json, 1, "schemaVersion", "3.0", true);
        field(json, 1, "generatedAt", traceSession.generatedAt().toString(), true);
        rawObject(json, 1, "session", TraceSchemaSerializer.toJson(traceSession), true);
        appendTestObject(json, info, throwable, attempt);
        objectStart(json, 1, "environment");
        field(json, 2, "shaftVersion", safeProperty(() -> Properties.internal.shaftEngineVersion()), true);
        field(json, 2, "os", System.getProperty("os.name", ""), true);
        field(json, 2, "osVersion", System.getProperty("os.version", ""), true);
        field(json, 2, "javaVersion", System.getProperty("java.version", ""), true);
        field(json, 2, "targetPlatform", safeProperty(() -> Properties.platform.targetPlatform()), true);
        field(json, 2, "browser", reportedBrowser(), true);
        field(json, 2, "executionAddress", safeProperty(() -> Properties.platform.executionAddress()), true);
        field(json, 2, "headless", safeProperty(() -> String.valueOf(Properties.web.headlessExecution())), true);
        field(json, 2, "thread", Thread.currentThread().getName(), false);
        objectEnd(json, 1, true);
        appendExceptionObject(json, throwable);
        objectStart(json, 1, "source");
        field(json, 2, "frame", source.frame(), true);
        field(json, 2, "file", source.file(), true);
        field(json, 2, "line", source.line(), true);
        field(json, 2, "snippet", source.snippet(), true);
        field(json, 2, "fileContent", source.fileContent(), false);
        objectEnd(json, 1, true);
    }

    private static void appendSnapshotAndEvidence(
            StringBuilder json, TraceEvidenceBundle evidence, String logText, List<String> attachments) {
        Snapshot snapshot = evidence.snapshot();
        objectStart(json, 1, "snapshot");
        field(json, 2, "provider", snapshot.provider(), true);
        field(json, 2, "fidelity", snapshot.fidelity(), true);
        field(json, 2, "status", snapshot.status(), true);
        field(json, 2, "reason", snapshot.reason(), true);
        field(json, 2, "type", snapshot.type(), true);
        field(json, 2, "content", snapshot.content(), true);
        field(json, 2, "byteCount", String.valueOf(snapshot.byteCount()), true);
        field(json, 2, "truncated", String.valueOf(snapshot.truncated()), false);
        objectEnd(json, 1, true);
        rawObject(json, 1, "locatorHealth", locatorHealthJson(), true);
        objectStart(json, 1, "evidence");
        rawObject(json, 2, "browserObservability", evidence.observabilityJson(), true);
        rawArray(json, 2, "network", evidence.networkJson(), true);
        rawArray(json, 2, "console", evidence.consoleJson(), true);
        rawObject(json, 2, "playwright", evidence.playwrightEvidence().json(), true);
        rawArray(json, 2, "visualComparisons", JSON.writeValueAsString(evidence.visualComparisons()), true);
        rawArray(json, 2, "actions", TraceEventRecorder.toJson(evidence.actions()), false);
        objectEnd(json, 1, true);
        array(json, 1, "timeline", timeline(evidence.throwable(), logText), true);
        array(json, 1, "attachments", attachmentEntries(attachments), false);
    }

    private static PlaywrightEvidence importPlaywrightEvidence(List<TraceEventRecorder.ActionEvent> actions,
                                                                Path nativeTrace,
                                                                boolean nativeTraceAdvertised,
                                                                boolean suppressBrowserArtifacts) {
        if (suppressBrowserArtifacts) {
            return new PlaywrightEvidence(actions, playwrightEvidenceJson("suppressed-sensitive", ""));
        }
        if (nativeTrace == null) {
            String reason = nativeTraceAdvertised ? "Playwright native trace was unavailable for import." : "";
            return new PlaywrightEvidence(actions, playwrightEvidenceJson("unavailable", reason));
        }
        try {
            PlaywrightTraceArchiveLoader.LoadedArchive loaded = PlaywrightTraceArchiveLoader.load(nativeTrace);
            PlaywrightTraceImporter.ImportedTrace imported = PlaywrightTraceImporter.importTrace(loaded, actions);
            String json = availablePlaywrightEvidenceJson(imported, loaded);
            if (json == null) {
                return new PlaywrightEvidence(actions, playwrightEvidenceJson("omitted-budget",
                        "Playwright action evidence exceeded its bounded report budget."));
            }
            return new PlaywrightEvidence(imported.correlatedActions(), json);
        } catch (PlaywrightTraceImporter.UnsupportedTraceVersionException exception) {
            return new PlaywrightEvidence(actions,
                    playwrightEvidenceJson("unsupported", "Playwright native trace version is unsupported."));
        } catch (IOException | RuntimeException exception) {
            return new PlaywrightEvidence(actions,
                    playwrightEvidenceJson("malformed", "Playwright native trace is malformed."));
        }
    }

    private static String playwrightEvidenceJson(String status, String reason) {
        ObjectNode root = JSON.createObjectNode();
        root.put("status", status);
        root.put("reason", reason);
        root.putArray("actions");
        root.putArray("correlations");
        return JSON.writeValueAsString(root);
    }

    private static String availablePlaywrightEvidenceJson(PlaywrightTraceImporter.ImportedTrace imported,
                                                           PlaywrightTraceArchiveLoader.LoadedArchive archive) {
        BoundedJson json = new BoundedJson(MAX_PLAYWRIGHT_EVIDENCE_BYTES);
        if (!json.append("{\"status\":\"available\",\"reason\":\"\",\"actions\":[")) {
            return null;
        }
        for (int index = 0; index < imported.actions().size(); index++) {
            PlaywrightTraceImporter.NativeAction action = imported.actions().get(index);
            ObjectNode node = JSON.createObjectNode();
            node.put("callId", action.callId());
            node.put("stepId", action.stepId());
            node.put("className", action.className());
            node.put("method", action.method());
            node.put("title", action.title());
            node.put("startEpochMillis", action.startEpochMillis());
            node.put("endEpochMillis", action.endEpochMillis());
            node.put("beforeSnapshot", action.beforeSnapshot());
            node.put("inputSnapshot", action.inputSnapshot());
            node.put("afterSnapshot", action.afterSnapshot());
            node.put("pageId", action.pageId());
            node.put("source", action.source());
            boolean sourceAvailable = !action.source().isBlank();
            node.put("sourceStatus", sourceAvailable ? "available" : "unavailable");
            node.put("sourceReason", sourceAvailable ? ""
                    : "The native Playwright trace did not provide a source stack for this action.");
            var logs = node.putArray("logs");
            action.logs().forEach(logs::add);
            node.put("error", action.error());
            if (!json.append((index == 0 ? "" : ",") + JSON.writeValueAsString(node))) {
                return null;
            }
        }
        if (!json.append("],\"correlations\":[")) {
            return null;
        }
        for (int index = 0; index < imported.correlations().size(); index++) {
            PlaywrightTraceImporter.Correlation correlation = imported.correlations().get(index);
            ObjectNode node = JSON.createObjectNode();
            node.put("shaftActionId", correlation.shaftActionId());
            node.put("playwrightCallId", correlation.playwrightCallId());
            node.put("basis", correlation.basis());
            if (!json.append((index == 0 ? "" : ",") + JSON.writeValueAsString(node))) {
                return null;
            }
        }
        List<String> allSnapshotNames = imported.actions().stream()
                .flatMap(action -> java.util.stream.Stream.of(
                        action.beforeSnapshot(), action.inputSnapshot(), action.afterSnapshot()))
                .filter(name -> name != null && !name.isBlank())
                .distinct()
                .toList();
        List<String> snapshotNames = allSnapshotNames.stream().limit(MAX_PLAYWRIGHT_SNAPSHOTS).toList();
        int omittedSnapshotCount = allSnapshotNames.size() - snapshotNames.size();
        if (!json.append("],\"snapshotOmission\":{\"status\":\""
                + (omittedSnapshotCount > 0 ? "omitted-budget" : "available")
                + "\",\"omittedCount\":" + omittedSnapshotCount + "},\"snapshots\":{")) {
            return null;
        }
        Map<String, PlaywrightTraceOfflineAdapter.SnapshotDocument> documents;
        try {
            documents = PlaywrightTraceOfflineAdapter.snapshotDocuments(
                    archive, snapshotNames, MAX_PLAYWRIGHT_SNAPSHOT_BYTES);
        } catch (IllegalArgumentException exception) {
            documents = Map.of();
        }
        for (int index = 0; index < snapshotNames.size(); index++) {
            String snapshotName = snapshotNames.get(index);
            ObjectNode snapshot = JSON.createObjectNode();
            PlaywrightTraceOfflineAdapter.SnapshotDocument document = documents.get(snapshotName);
            if (document == null || !"available".equals(document.status())) {
                snapshot.put("status", document == null ? "unavailable" : document.status());
                snapshot.put("fidelity", "omitted");
                snapshot.put("content", "");
            } else {
                snapshot.put("status", "available");
                snapshot.put("fidelity", "native-offline");
                snapshot.put("content", document.content());
            }
            String property = (index == 0 ? "" : ",") + JSON.writeValueAsString(snapshotName)
                    + ":" + JSON.writeValueAsString(snapshot);
            if (!json.append(property)) {
                ObjectNode omitted = JSON.createObjectNode();
                omitted.put("status", "omitted-budget");
                omitted.put("fidelity", "omitted");
                omitted.put("content", "");
                String fallback = (index == 0 ? "" : ",") + JSON.writeValueAsString(snapshotName)
                        + ":" + JSON.writeValueAsString(omitted);
                if (!json.append(fallback)) {
                    return null;
                }
            }
        }
        return json.append("}}") ? json.toString() : null;
    }

    private static final class BoundedJson {
        private final int maximumBytes;
        private final StringBuilder value = new StringBuilder();
        private int bytes;

        private BoundedJson(int maximumBytes) {
            this.maximumBytes = maximumBytes;
        }

        private boolean append(String fragment) {
            int fragmentBytes = fragment.getBytes(StandardCharsets.UTF_8).length;
            if (fragmentBytes > maximumBytes - bytes) {
                return false;
            }
            value.append(fragment);
            bytes += fragmentBytes;
            return true;
        }

        @Override
        public String toString() {
            return value.toString();
        }
    }

    private record PlaywrightEvidence(List<TraceEventRecorder.ActionEvent> actions, String json) {
        private PlaywrightEvidence {
            actions = List.copyOf(actions);
        }
    }

    private static TraceEventRecorder.ActionEvent withoutBrowserEvidence(TraceEventRecorder.ActionEvent action) {
        Map<String, String> safeMetadata = new LinkedHashMap<>();
        action.metadata().forEach((key, value) -> safeMetadata.put(key, redactSourceText(value)));
        return new TraceEventRecorder.ActionEvent(action.id(), action.backend(), action.category(), action.name(),
                action.status(), action.startTime(), action.durationMs(), redactSourceText(action.locator()),
                redactSourceText(action.url()), action.caller(), redactSourceText(action.message()),
                action.exceptionType(), redactSourceText(action.exceptionMessage()),
                action.attachments().stream().map(FailureTraceReporter::redactSourceText).toList(),
                safeMetadata, Map.of(), "", "", "");
    }

    private static void appendTestObject(StringBuilder json, ExecutionMetadata info, Throwable throwable, int attempt) {
        objectStart(json, 1, "test");
        field(json, 2, "className", value(info == null ? null : info.className()), true);
        field(json, 2, "methodName", value(info == null ? null : info.methodName()), true);
        field(json, 2, "displayName", value(info == null ? null : info.displayName()), true);
        field(json, 2, "description", value(info == null ? null : info.description()), true);
        field(json, 2, "status", throwable == null ? "passed" : "failed", true);
        field(json, 2, "attempt", String.valueOf(attempt), true);
        field(json, 2, "retried", String.valueOf(info != null && info.retried()), true);
        field(json, 2, "traceMode", effectiveTraceMode(), false);
        objectEnd(json, 1, true);
    }

    private static void appendExceptionObject(StringBuilder json, Throwable throwable) {
        objectStart(json, 1, "exception");
        field(json, 2, "type", throwable == null ? "" : throwable.getClass().getName(), true);
        field(json, 2, "message", redactThrowableText(throwable,
                throwable == null ? "" : throwable.getMessage()), true);
        field(json, 2, "stacktrace", redactThrowableText(throwable,
                ReportManagerHelper.formatStackTraceToLogEntry(throwable)), false);
        objectEnd(json, 1, true);
    }

    /**
     * Decodes the base64 {@code screenshot} field each drained {@link TraceEventRecorder.ActionEvent}
     * may carry back into raw PNG bytes, keyed by action id, so they can be persisted as standalone
     * files alongside the trace zip/directory. Invalid entries are skipped rather than failing trace
     * generation.
     */
    private static Map<String, byte[]> decodeScreenshots(List<TraceEventRecorder.ActionEvent> actions) {
        Map<String, byte[]> screenshots = new LinkedHashMap<>();
        for (TraceEventRecorder.ActionEvent action : actions) {
            if (action.screenshot().isEmpty()) {
                continue;
            }
            try {
                screenshots.put(action.id(), Base64.getDecoder().decode(action.screenshot()));
            } catch (IllegalArgumentException ignored) {
                // Corrupt base64 must never fail trace generation; just skip persisting that file.
            }
        }
        return screenshots;
    }

    private static TraceEventRecorder.ActionEvent resanitizeActionDom(TraceEventRecorder.ActionEvent action) {
        return new TraceEventRecorder.ActionEvent(action.id(), action.backend(), action.category(), action.name(),
                action.status(), action.startTime(), action.durationMs(), action.locator(), action.url(), action.caller(),
                action.message(), action.exceptionType(), action.exceptionMessage(), action.attachments(),
                action.metadata(), action.actionability(), redactSourceText(action.domSnapshotBefore()),
                redactSourceText(action.domSnapshotAfter()), action.screenshot());
    }

    private static Map<String, TraceEventRecorder.ActionSnapshots> resanitizeActionSnapshots(
            Map<String, TraceEventRecorder.ActionSnapshots> snapshots) {
        Map<String, TraceEventRecorder.ActionSnapshots> sanitized = new LinkedHashMap<>();
        snapshots.forEach((actionId, phases) -> sanitized.put(actionId, new TraceEventRecorder.ActionSnapshots(
                resanitizeSnapshot(phases.before()), resanitizeSnapshot(phases.after()))));
        return Map.copyOf(sanitized);
    }

    private static SeleniumTraceCapture.Result resanitizeSnapshot(SeleniumTraceCapture.Result result) {
        if (result == null || result.content().isEmpty()) {
            return result;
        }
        SeleniumTraceCapture.Result sanitized = SeleniumTraceCapture.fromContent(
                result.provider(), result.fidelity(), result.type(), result.content(),
                FailureTraceReporter::redactSourceText);
        boolean preserveTruncation = result.truncated() && "available".equals(sanitized.status());
        return new SeleniumTraceCapture.Result(sanitized.provider(),
                preserveTruncation ? result.fidelity() : sanitized.fidelity(),
                preserveTruncation ? result.status() : sanitized.status(),
                preserveTruncation ? result.reason() : sanitized.reason(), sanitized.type(), sanitized.content(),
                result.truncated() || sanitized.truncated());
    }

    private static List<TraceArtifactManifest.SnapshotResource> snapshotResources(
            List<TraceEventRecorder.ActionEvent> actions,
            Map<String, TraceEventRecorder.ActionSnapshots> snapshotsByAction) {
        List<TraceArtifactManifest.SnapshotResource> resources = new ArrayList<>();
        Map<String, byte[]> canonicalBytes = new java.util.HashMap<>();
        for (TraceEventRecorder.ActionEvent action : actions) {
            TraceEventRecorder.ActionSnapshots snapshots = snapshotsByAction.get(action.id());
            addSnapshotResource(resources, canonicalBytes, action.id(), "before",
                    snapshots == null ? null : snapshots.before());
            addSnapshotResource(resources, canonicalBytes, action.id(), "after",
                    snapshots == null ? null : snapshots.after());
        }
        return List.copyOf(resources);
    }

    private static void addSnapshotResource(List<TraceArtifactManifest.SnapshotResource> resources,
                                            Map<String, byte[]> canonicalBytes, String actionId, String phase,
                                            SeleniumTraceCapture.Result snapshot) {
        if (snapshot == null) {
            return;
        }
        byte[] bytes = canonicalBytes.computeIfAbsent(snapshot.content(),
                content -> content.getBytes(StandardCharsets.UTF_8));
        resources.add(new TraceArtifactManifest.SnapshotResource(
                "snapshot-" + actionId + "-" + phase, actionId, phase, snapshot, bytes));
    }

    static boolean shouldAttachTrace(ExecutionMetadata info) {
        if (Properties.reporting == null || !Properties.reporting.traceEnabled() || info == null) {
            return false;
        }
        return switch (effectiveTraceMode()) {
            case "always" -> true;
            case "retry" -> info.throwable() != null || info.retried();
            default -> info.throwable() != null;
        };
    }

    /**
     * Resolves the effective trace mode. The default {@code auto} promotes itself to {@code retry}
     * when test retries are configured ({@code retryMaximumNumberOfAttempts > 0}) so flaky-test
     * investigations always keep a timeline, and falls back to {@code failure} otherwise.
     * Explicit {@code always} / {@code retry} / {@code failure} values are honored unchanged.
     */
    static String effectiveTraceMode() {
        String mode = Properties.reporting == null ? "auto"
                : Properties.reporting.traceMode().toLowerCase(Locale.ROOT).trim();
        if (!"auto".equals(mode)) {
            return mode;
        }
        return retriesConfigured() ? "retry" : "failure";
    }

    private static boolean retriesConfigured() {
        try {
            return Properties.flags != null && Properties.flags.retryMaximumNumberOfAttempts() > 0;
        } catch (RuntimeException e) {
            return false;
        }
    }

    private static String traceAttachmentLabel(ExecutionMetadata info, int attempt) {
        return traceLabel("SHAFT Trace Report", info, attempt);
    }

    /**
     * Label for the one-click, in-report trace viewer HTML attachment (issue #3534 P2), distinct
     * from the "SHAFT Trace Report" zip label so the two are unambiguous in the report.
     */
    private static String traceViewerLabel(ExecutionMetadata info, int attempt) {
        return traceLabel("SHAFT Trace Viewer", info, attempt);
    }

    private static String traceLabel(String prefix, ExecutionMetadata info, int attempt) {
        String label = prefix + " - " + safeTestId(info);
        return attempt > 1 || (info != null && info.retried()) ? label + " (attempt " + attempt + ")" : label;
    }

    /**
     * Names of trace bundle entries whose payload exceeds {@code shaft.trace.maxArtifactMb} and will
     * therefore carry an omission marker inside the zip. Surfaced in the viewer and index so
     * truncation is never silent.
     */
    private static List<String> omittedEntries(String json, TraceArtifactManifest manifest) {
        long maxBytes = configuredMaxArtifactBytes();
        List<String> omitted = new ArrayList<>();
        if (json.getBytes(StandardCharsets.UTF_8).length > maxBytes) {
            omitted.add("shaft-trace.json");
        }
        if (manifest != null) {
            omitted.addAll(manifest.omittedPaths());
        }
        return omitted;
    }

    static long configuredMaxArtifactBytes() {
        int configuredMiB = Properties.reporting.traceMaxArtifactMb();
        return Math.multiplyExact((long) Math.max(1, configuredMiB), 1024L * 1024L);
    }

    private static String renderTraceHtml(String json, List<String> omitted) {
        return TraceViewerHtml.render(json, omitted);
    }

    static List<String> renderTraceZip(Path target, String json, String html, String networkJson,
                                        Map<String, byte[]> screenshots, Path nativeTrace, long maxBytes,
                                        String omissionMarker) {
        TraceArchiveWriter.Entry nativeEntry = nativeTrace == null
                ? null
                : TraceArchiveWriter.Entry.optionalFile(nativeTrace.getFileName().toString(), nativeTrace);
        return renderTraceZip(target, json, html, networkJson, screenshots, nativeEntry, null,
                maxBytes, maxBytes, omissionMarker, aggregateOmissionMarker());
    }

    @SuppressWarnings({"PMD.ExcessiveParameterList", "PMD.NPathComplexity"})
    private static List<String> renderTraceZip(Path target, String json, String html, String networkJson,
                                                Map<String, byte[]> screenshots,
                                                TraceArchiveWriter.Entry nativeEntry,
                                                TraceArtifactManifest manifest,
                                                long maxBytes, long maxTotalBytes, String omissionMarker,
                                                String aggregateReason) {
        List<TraceArchiveWriter.Entry> entries = new ArrayList<>();
        Map<String, String> omittedReasons = manifest == null ? Map.of() : manifest.references().stream()
                        .filter(TraceArtifactReference::omitted)
                        .collect(java.util.stream.Collectors.toUnmodifiableMap(TraceArtifactReference::path,
                                reference -> reference.metadata().getOrDefault("omissionReason", aggregateReason),
                                FailureTraceReporter::mergeSharedOmissionReason));
        entries.add(TraceArchiveWriter.Entry.requiredText("shaft-trace.json", json));
        entries.add(TraceArchiveWriter.Entry.requiredText("SHAFT Trace Report.html", html));
        entries.add(omittedReasons.containsKey("shaft-network.har")
                ? TraceArchiveWriter.Entry.omitted("shaft-network.har", omittedReasons.get("shaft-network.har"))
                : TraceArchiveWriter.Entry.optionalBytes("shaft-network.har",
                BrowserObservabilityRecorder.networkHarJson(networkJson).getBytes(StandardCharsets.UTF_8)));
        Map<String, TraceArtifactReference> screenshotReferences = new LinkedHashMap<>();
        if (manifest != null) {
            manifest.references().stream().filter(reference -> "screenshot".equals(reference.kind()))
                    .forEach(reference -> screenshotReferences.put(reference.id().replaceFirst("^screenshot-", ""),
                            reference));
        }
        Set<String> addedScreenshotPaths = new LinkedHashSet<>();
        for (Map.Entry<String, byte[]> entry : screenshots.entrySet()) {
            TraceArtifactReference reference = screenshotReferences.get(entry.getKey());
            String path = reference == null ? "screenshots/" + entry.getKey() + ".png" : reference.path();
            if (!addedScreenshotPaths.add(path)) {
                continue;
            }
            entries.add(omittedReasons.containsKey(path)
                    ? TraceArchiveWriter.Entry.omitted(path, omittedReasons.get(path))
                    : TraceArchiveWriter.Entry.optionalBytes(path, entry.getValue()));
        }
        if (manifest != null) {
            manifest.resourceBytes().forEach((path, bytes) -> entries.add(omittedReasons.containsKey(path)
                    ? TraceArchiveWriter.Entry.omitted(path, omittedReasons.get(path))
                    : TraceArchiveWriter.Entry.optionalBytes(path, bytes)));
        }
        if (nativeEntry != null) {
            entries.add(omittedReasons.containsKey(nativeEntry.name())
                    ? TraceArchiveWriter.Entry.omitted(nativeEntry.name(), omittedReasons.get(nativeEntry.name()))
                    : nativeEntry);
        }
        try {
            return TraceArchiveWriter.write(target, entries, maxBytes, maxTotalBytes, omissionMarker).omittedPaths();
        } catch (IOException e) {
            throw new IllegalStateException("Could not create SHAFT trace zip.", e);
        }
    }

    static TraceArchiveBundle convergeTraceArchive(Path target, String json, String networkJson,
                                                    Map<String, byte[]> screenshots,
                                                    TraceArtifactManifest manifest,
                                                    long maxEntryBytes, long maxTotalBytes,
                                                    String omissionMarker, List<String> plannedOmissions) {
        List<String> omitted = List.copyOf(plannedOmissions);
        String currentJson = json;
        String html = renderTraceHtml(currentJson, omitted);
        Map<String, byte[]> currentScreenshots = screenshots;
        int optionalEntries = manifest == null ? 0 : manifest.references().size();
        for (int pass = 0; pass <= optionalEntries; pass++) {
            if (hasVisualComparisons(currentJson)
                    && (utf8Size(currentJson) > maxEntryBytes || utf8Size(html) > maxEntryBytes)) {
                currentJson = omitVisualComparisonsForBudget(currentJson);
                html = renderTraceHtml(currentJson, omitted);
            }
            if (hasSnapshotContent(currentJson)
                    && (utf8Size(currentJson) > maxEntryBytes || utf8Size(html) > maxEntryBytes)) {
                currentJson = omitSnapshotForBudget(currentJson);
                html = renderTraceHtml(currentJson, omitted);
            }
            if (hasInlineActionSnapshots(currentJson)
                    && (utf8Size(currentJson) > maxEntryBytes || utf8Size(html) > maxEntryBytes)) {
                currentJson = omitInlineActionSnapshotsForBudget(currentJson, manifest);
                html = renderTraceHtml(currentJson, omitted);
            }
            if (hasAvailablePlaywrightEvidence(currentJson)
                    && (utf8Size(currentJson) > maxEntryBytes || utf8Size(html) > maxEntryBytes)) {
                currentJson = omitPlaywrightEvidenceForBudget(currentJson);
                html = renderTraceHtml(currentJson, omitted);
            }
            if (hasActionEvidence(currentJson)
                    && (utf8Size(currentJson) > maxEntryBytes || utf8Size(html) > maxEntryBytes)) {
                ActionCompaction compacted = compactActionEvidenceForBudget(currentJson, omitted, maxEntryBytes);
                currentJson = compacted.json();
                omitted = omitted.stream().filter(path -> !compacted.removedArtifactPaths().contains(path)).toList();
                if (manifest != null) {
                    manifest.retainActionArtifacts(compacted.retainedArtifactIds());
                }
                currentScreenshots = filterScreenshots(currentScreenshots, compacted.retainedArtifactIds());
                html = renderTraceHtml(currentJson, omitted);
            }
            TraceArchiveWriter.Entry nativeEntry = manifest == null ? null : manifest.nativeEntry();
            List<String> actual = renderTraceZip(target, currentJson, html, networkJson, currentScreenshots,
                    nativeEntry, manifest, maxEntryBytes, maxTotalBytes, omissionMarker, omissionMarker);
            List<String> merged = mergeOmitted(omitted, actual);
            if (merged.equals(omitted)) {
                return new TraceArchiveBundle(currentJson, html, omitted,
                        manifest == null ? List.of() : manifest.references());
            }
            omitted = merged;
            if (manifest != null) {
                manifest.markOmitted(actual, omissionMarker);
                currentJson = reconcileArtifactOmissions(currentJson, manifest.references());
            }
            html = renderTraceHtml(currentJson, omitted);
        }
        throw new IllegalStateException("Trace archive omissions did not stabilize within the bounded pass count.");
    }

    private static boolean hasAvailablePlaywrightEvidence(String json) {
        try {
            return "available".equals(JSON.readTree(json).path("evidence").path("playwright")
                    .path("status").asText());
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static boolean hasVisualComparisons(String json) {
        try {
            return !JSON.readTree(json).path("evidence").path("visualComparisons").isEmpty();
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static String omitVisualComparisonsForBudget(String json) {
        JsonNode parsed = JSON.readTree(json);
        if (!(parsed instanceof ObjectNode root) || !(root.path("evidence") instanceof ObjectNode evidence)) {
            return json;
        }
        evidence.putArray("visualComparisons");
        return JSON.writeValueAsString(root);
    }

    private static boolean hasSnapshotContent(String json) {
        try {
            return !JSON.readTree(json).path("snapshot").path("content").asText().isEmpty();
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static boolean hasInlineActionSnapshots(String json) {
        try {
            for (JsonNode action : JSON.readTree(json).path("evidence").path("actions")) {
                if (!action.path("domSnapshotBefore").asText().isEmpty()
                        || !action.path("domSnapshotAfter").asText().isEmpty()) {
                    return true;
                }
            }
            return false;
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static boolean hasActionEvidence(String json) {
        try {
            JsonNode root = JSON.readTree(json);
            return !root.path("evidence").path("actions").isEmpty()
                    || !root.path("session").path("events").isEmpty();
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static long utf8Size(String value) {
        return value.getBytes(StandardCharsets.UTF_8).length;
    }

    private static String omitPlaywrightEvidenceForBudget(String json) {
        JsonNode parsed = JSON.readTree(json);
        if (!(parsed instanceof ObjectNode root) || !(root.path("evidence") instanceof ObjectNode evidence)) {
            return json;
        }
        ObjectNode omitted = JSON.createObjectNode();
        omitted.put("status", "omitted-budget");
        omitted.put("reason", "Playwright action evidence exceeded its bounded report budget.");
        omitted.putArray("actions");
        omitted.putArray("correlations");
        evidence.set("playwright", omitted);
        removePlaywrightCorrelationMetadata(evidence.path("actions"));
        removePlaywrightCorrelationMetadata(root.path("session").path("events"));
        return JSON.writeValueAsString(root);
    }

    private static String omitSnapshotForBudget(String json) {
        JsonNode parsed = JSON.readTree(json);
        if (!(parsed instanceof ObjectNode root) || !(root.path("snapshot") instanceof ObjectNode snapshot)) {
            return json;
        }
        snapshot.put("fidelity", "omitted");
        snapshot.put("status", "omitted-budget");
        snapshot.put("reason", "Browser snapshot exceeded the bounded report budget.");
        snapshot.put("type", "omitted-budget");
        snapshot.put("content", "");
        snapshot.put("byteCount", "0");
        snapshot.put("truncated", "false");
        return JSON.writeValueAsString(root);
    }

    private static String omitInlineActionSnapshotsForBudget(String json, TraceArtifactManifest manifest) {
        JsonNode parsed = JSON.readTree(json);
        if (!(parsed instanceof ObjectNode root)) {
            return json;
        }
        JsonNode actions = root.path("evidence").path("actions");
        if (!actions.isArray()) {
            return json;
        }
        Set<String> resourceActions = manifest == null ? Set.of() : manifest.references().stream()
                .filter(reference -> "dom-snapshot".equals(reference.kind()))
                .filter(reference -> !reference.omitted())
                .map(reference -> reference.metadata().getOrDefault("actionId", ""))
                .filter(actionId -> !actionId.isEmpty())
                .collect(java.util.stream.Collectors.toUnmodifiableSet());
        actions.forEach(action -> {
            if (!(action instanceof ObjectNode object)) {
                return;
            }
            boolean hadSnapshot = !object.path("domSnapshotBefore").asText().isEmpty()
                    || !object.path("domSnapshotAfter").asText().isEmpty();
            if (!hadSnapshot) {
                return;
            }
            object.put("domSnapshotBefore", "");
            object.put("domSnapshotAfter", "");
            object.put("domSnapshotInlineStatus",
                    resourceActions.contains(object.path("id").asText()) ? "resource-only" : "omitted-budget");
            object.put("domSnapshotInlineReason",
                    "Inline DOM snapshots exceeded the bounded report entry budget.");
        });
        return JSON.writeValueAsString(root);
    }

    private static ActionCompaction compactActionEvidenceForBudget(String json, List<String> omitted,
                                                                    long maxEntryBytes) {
        JsonNode parsed = JSON.readTree(json);
        if (!(parsed instanceof ObjectNode root)) {
            return new ActionCompaction(json, Set.of(), Set.of());
        }
        List<JsonNode> actions = withoutOmissionMarker(copyNodes(root.path("evidence").path("actions")));
        List<JsonNode> events = withoutOmissionMarker(copyNodes(root.path("session").path("events")));
        int priorOmitted = Math.max(omittedActionCount(root.path("evidence").path("actions")),
                omittedActionCount(root.path("session").path("events")));
        int total = Math.max(actions.size(), events.size());
        int low = 0;
        int high = total;
        ActionCompaction best = null;
        while (low <= high) {
            int retained = low + (high - low) / 2;
            ActionCompaction candidate = compactedActionJson(root, actions, events, retained, total, priorOmitted);
            List<String> candidateOmissions = omitted.stream()
                    .filter(path -> !candidate.removedArtifactPaths().contains(path)).toList();
            String candidateHtml = renderTraceHtml(candidate.json(), candidateOmissions);
            if (utf8Size(candidate.json()) <= maxEntryBytes && utf8Size(candidateHtml) <= maxEntryBytes) {
                best = candidate;
                low = retained + 1;
            } else {
                high = retained - 1;
            }
        }
        if (best == null) {
            throw new IllegalStateException("Trace action metadata exceeded the required entry budget after bounded compaction.");
        }
        return best;
    }

    private static List<JsonNode> withoutOmissionMarker(List<JsonNode> values) {
        if (values.isEmpty() || !isActionOmissionMarker(values.getLast())) {
            return values;
        }
        return List.copyOf(values.subList(0, values.size() - 1));
    }

    private static int omittedActionCount(JsonNode values) {
        if (!values.isArray() || values.isEmpty()) {
            return 0;
        }
        JsonNode last = values.get(values.size() - 1);
        return isActionOmissionMarker(last)
                ? last.path("metadata").path("omittedCount").asInt(0) : 0;
    }

    private static boolean isActionOmissionMarker(JsonNode value) {
        String id = value.path("id").asText();
        boolean ownedId = "action-limit".equals(id) || "action-budget".equals(id)
                || id.endsWith("/action-limit") || id.endsWith("/action-budget");
        return ownedId && "omitted-actions".equals(value.path("name").asText())
                && positiveInteger(value.path("metadata").path("omittedCount").asText());
    }

    private static boolean positiveInteger(String value) {
        try {
            return Integer.parseInt(value) > 0;
        } catch (NumberFormatException exception) {
            return false;
        }
    }

    private static List<JsonNode> copyNodes(JsonNode array) {
        if (!array.isArray()) {
            return List.of();
        }
        List<JsonNode> values = new ArrayList<>();
        array.forEach(value -> values.add(value.deepCopy()));
        return List.copyOf(values);
    }

    private static ActionCompaction compactedActionJson(ObjectNode original, List<JsonNode> actions,
                                                        List<JsonNode> events, int retained, int total,
                                                        int priorOmitted) {
        ObjectNode copy = original.deepCopy();
        var compactActions = copy.withObject("evidence").putArray("actions");
        for (int index = 0; index < Math.min(retained, actions.size()); index++) {
            compactActions.add(actions.get(index));
        }
        var compactEvents = copy.withObject("session").putArray("events");
        for (int index = 0; index < Math.min(retained, events.size()); index++) {
            compactEvents.add(events.get(index));
        }
        Set<String> retainedArtifactIds = new LinkedHashSet<>();
        compactEvents.forEach(event -> event.path("artifactIds").forEach(id -> retainedArtifactIds.add(id.asText())));
        Set<String> originalActionArtifactPaths = new LinkedHashSet<>();
        Set<String> retainedActionArtifactPaths = new LinkedHashSet<>();
        if (copy.path("session").path("artifacts") instanceof ArrayNode artifacts) {
            List<JsonNode> originalArtifacts = copyNodes(artifacts);
            originalArtifacts.stream().filter(FailureTraceReporter::isActionArtifact)
                    .forEach(artifact -> originalActionArtifactPaths.add(artifact.path("path").asText()));
            List<JsonNode> kept = originalArtifacts.stream().filter(artifact -> {
                String kind = artifact.path("kind").asText();
                return !("dom-snapshot".equals(kind) || "screenshot".equals(kind))
                        || retainedArtifactIds.contains(artifact.path("id").asText());
            }).toList();
            kept.stream().filter(FailureTraceReporter::isActionArtifact)
                    .forEach(artifact -> retainedActionArtifactPaths.add(artifact.path("path").asText()));
            artifacts.removeAll();
            kept.forEach(artifacts::add);
        }
        if (retained < total) {
            int omittedCount = priorOmitted + total - retained;
            compactActions.add(actionOmissionNode(omittedCount));
            compactEvents.add(eventOmissionNode(copy.path("session").path("id").asText(), omittedCount));
        }
        originalActionArtifactPaths.removeAll(retainedActionArtifactPaths);
        return new ActionCompaction(JSON.writeValueAsString(copy), Set.copyOf(retainedArtifactIds),
                Set.copyOf(originalActionArtifactPaths));
    }

    private static boolean isActionArtifact(JsonNode artifact) {
        String kind = artifact.path("kind").asText();
        return "dom-snapshot".equals(kind) || "screenshot".equals(kind);
    }

    private static ObjectNode actionOmissionNode(int omittedCount) {
        ObjectNode marker = JSON.createObjectNode();
        marker.put("id", "action-budget");
        marker.put("category", "trace");
        marker.put("name", "omitted-actions");
        marker.put("status", "skipped");
        marker.put("message", omittedCount + " newest actions were omitted to fit the trace report budget.");
        marker.putObject("metadata").put("omittedCount", String.valueOf(omittedCount));
        return marker;
    }

    private static ObjectNode eventOmissionNode(String sessionId, int omittedCount) {
        ObjectNode marker = JSON.createObjectNode();
        marker.put("id", (sessionId == null || sessionId.isBlank() ? "session" : sessionId) + "/action-budget");
        marker.put("backend", "UNKNOWN");
        marker.put("category", "trace");
        marker.put("name", "omitted-actions");
        marker.put("status", "SKIPPED");
        marker.put("startedAt", Instant.EPOCH.toString());
        marker.put("durationMs", 0L);
        marker.put("source", "");
        marker.put("target", "");
        marker.put("message", omittedCount + " newest actions were omitted to fit the trace report budget.");
        marker.putArray("artifactIds");
        marker.putObject("metadata").put("omittedCount", String.valueOf(omittedCount));
        return marker;
    }

    private static Map<String, byte[]> filterScreenshots(Map<String, byte[]> screenshots,
                                                         Set<String> retainedArtifactIds) {
        Map<String, byte[]> retained = new LinkedHashMap<>();
        screenshots.forEach((id, bytes) -> {
            if (retainedArtifactIds.contains("screenshot-" + id)) {
                retained.put(id, bytes);
            }
        });
        return Map.copyOf(retained);
    }

    private record ActionCompaction(String json, Set<String> retainedArtifactIds, Set<String> removedArtifactPaths) {
    }

    private static void removePlaywrightCorrelationMetadata(JsonNode actions) {
        if (!actions.isArray()) {
            return;
        }
        actions.values().forEach(action -> {
            if (action.path("metadata") instanceof ObjectNode metadata) {
                metadata.remove("playwrightCallId");
                metadata.remove("playwrightStepId");
                metadata.remove("playwrightCorrelation");
            }
        });
    }

    /**
     * Replaces each screenshot larger than the per-artifact budget with a downscaled copy that fits, recording
     * the original size by action id. Screenshots that cannot be decoded or shrunk enough are left for the
     * manifest to omit.
     */
    private static List<TraceEventRecorder.ActionEvent> downscaleOversizedScreenshots(
            List<TraceEventRecorder.ActionEvent> actions, long maxBytes, Map<String, Long> downscaled) {
        return actions.stream().map(action -> {
            if (action.screenshot().isEmpty() || action.screenshot().length() * 3L / 4L <= maxBytes) {
                return action;
            }
            byte[] original;
            try {
                original = Base64.getDecoder().decode(action.screenshot());
            } catch (IllegalArgumentException ignored) {
                return action;
            }
            byte[] fitted = original.length > maxBytes ? TraceScreenshotDownscaler.fit(original, maxBytes) : null;
            if (fitted == null) {
                return action;
            }
            downscaled.put(action.id(), (long) original.length);
            return withScreenshot(action, Base64.getEncoder().encodeToString(fitted));
        }).toList();
    }

    private static TraceEventRecorder.ActionEvent withoutScreenshot(TraceEventRecorder.ActionEvent action) {
        return withScreenshot(action, "");
    }

    private static TraceEventRecorder.ActionEvent withScreenshot(TraceEventRecorder.ActionEvent action,
                                                                 String screenshot) {
        return new TraceEventRecorder.ActionEvent(action.id(), action.backend(), action.category(), action.name(),
                action.status(), action.startTime(), action.durationMs(), action.locator(), action.url(), action.caller(),
                action.message(), action.exceptionType(), action.exceptionMessage(), action.attachments(),
                action.metadata(), action.actionability(), action.domSnapshotBefore(), action.domSnapshotAfter(),
                screenshot);
    }

    private static List<String> mergeOmitted(List<String> planned, List<String> actual) {
        LinkedHashSet<String> paths = new LinkedHashSet<>(planned);
        paths.addAll(actual);
        return List.copyOf(paths);
    }

    private static String mergeSharedOmissionReason(String first, String second) {
        if (!first.equals(second)) {
            throw new IllegalStateException("Shared trace artifact has conflicting omission reasons.");
        }
        return first;
    }

    private static String aggregateOmissionMarker() {
        return "Omitted because the trace archive exceeded its aggregate shaft.trace.maxArtifactMb="
                + Properties.reporting.traceMaxArtifactMb() + " budget";
    }

    static String reconcileArtifactOmissions(String json, List<TraceArtifactReference> artifacts) {
        return FailureTraceJsonHelper.reconcileArtifactOmissions(json, artifacts);
    }

    private static void closeArtifactManifest() {
        TraceArtifactManifest manifest = CURRENT_ARTIFACT_MANIFEST.get();
        if (manifest != null) {
            manifest.close();
        }
        CURRENT_ARTIFACT_MANIFEST.remove();
    }

    private static void attach(String type, String name, byte[] bytes, String description) {
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try {
            output.write(bytes);
        } catch (IOException e) {
            throw new IllegalStateException("Could not buffer trace attachment.", e);
        }
        AttachmentReporter.attachBasedOnFileType(type, name, output, description);
    }

    static boolean persistTraceArtifacts(ExecutionMetadata info, Path completedArchive, Map<String, byte[]> screenshots,
                                      int attempt, List<String> omitted) {
        try {
            Path directory = traceDirectory(info);
            Files.createDirectories(directory);
            boolean failed = info != null && info.throwable() != null;
            long archiveBytes = Files.size(completedArchive);
            if (!TraceSessionBudget.tryReserve(archiveBytes)) {
                persistSessionOmission(info, directory, attempt, failed, omitted);
                return false;
            }
            String archiveName = "shaft-trace.zip";
            // Retain failed-attempt bundles under attempt-indexed names so a later passing retry
            // (which rewrites shaft-trace.zip) never erases the flake evidence.
            if (failed && retriesConfigured() && Properties.reporting.traceRetainFailedAttempts()
                    && TraceSessionBudget.tryReserve(archiveBytes)) {
                archiveName = "shaft-trace-attempt-" + attempt + ".zip";
                TraceArchiveWriter.copy(completedArchive, directory.resolve(archiveName));
            }
            String testId = safeTestId(info);
            synchronized (TRACE_LOCKS.computeIfAbsent(testId, id -> new Object())) {
                recordAttempt(info, attempt, failed ? "failed" : "passed", archiveName);
                if (publishLatest(testId, attempt, completedArchive, directory.resolve("shaft-trace.zip"))) {
                    boolean persistScreenshots = persistSidecarScreenshots(directory, screenshots);
                    TraceArtifactManifest manifest = CURRENT_ARTIFACT_MANIFEST.get();
                    List<TraceArtifactReference> artifacts = manifest == null ? List.of() : manifest.references();
                    LATEST_INDEX.put(testId, new TraceIndexSnapshot(info, persistScreenshots, attempt,
                            List.copyOf(omitted), artifacts, ""));
                    Files.deleteIfExists(directory.resolve("SHAFT Trace Report.html"));
                    Files.deleteIfExists(directory.resolve("shaft-trace.json"));
                }
                writeLatestIndex(testId, directory);
                mirrorTraceDirectoryToDurable(testId, directory);
            }
            return true;
        } catch (IOException e) {
            ReportManagerHelper.logDiscrete("Could not persist SHAFT trace artifacts: " + e.getMessage(), Level.WARN);
            return false;
        }
    }

    private static void mirrorTraceDirectoryToDurable(String testId, Path directory) {
        FailureTraceJsonHelper.mirrorTraceDirectoryToDurable(testId, directory);
    }

    private static boolean persistSidecarScreenshots(Path directory, Map<String, byte[]> screenshots)
            throws IOException {
        if (screenshots == null || screenshots.isEmpty()) {
            return false;
        }
        long screenshotBytes = 0;
        for (byte[] bytes : screenshots.values()) {
            screenshotBytes = Math.addExact(screenshotBytes, bytes.length);
        }
        if (!TraceSessionBudget.tryReserve(screenshotBytes)) {
            return false;
        }
        Path screenshotsDirectory = directory.resolve("screenshots");
        Files.createDirectories(screenshotsDirectory);
        for (Map.Entry<String, byte[]> entry : screenshots.entrySet()) {
            Files.write(screenshotsDirectory.resolve(entry.getKey() + ".png"), entry.getValue());
        }
        return true;
    }

    private static void persistSessionOmission(ExecutionMetadata info, Path directory, int attempt, boolean failed,
                                               List<String> omitted) throws IOException {
        String testId = safeTestId(info);
        List<String> sessionOmitted = new ArrayList<>(omitted);
        if (!sessionOmitted.contains("shaft-trace.zip")) {
            sessionOmitted.add("shaft-trace.zip");
        }
        synchronized (TRACE_LOCKS.computeIfAbsent(testId, id -> new Object())) {
            recordAttempt(info, attempt, failed ? "failed" : "passed", "");
            TraceArtifactManifest manifest = CURRENT_ARTIFACT_MANIFEST.get();
            List<TraceArtifactReference> artifacts = manifest == null ? List.of() : manifest.references();
            LATEST_INDEX.put(testId, new TraceIndexSnapshot(info, false, attempt, List.copyOf(sessionOmitted),
                    artifacts, TraceSessionBudget.omissionReason()));
            writeLatestIndex(testId, directory);
        }
        ReportManagerHelper.logDiscrete(TraceSessionBudget.omissionReason(), Level.WARN);
    }

    private static void writeLatestIndex(String testId, Path directory) throws IOException {
        TraceIndexSnapshot latest = LATEST_INDEX.get(testId);
        if (latest == null) {
            return;
        }
        byte[] index = renderTraceIndexJson(latest.info(), directory.resolve("shaft-trace.zip"),
                latest.hasScreenshots(), latest.attempt(), latest.omitted(), latest.artifacts(),
                latest.sessionOmission()).getBytes(StandardCharsets.UTF_8);
        TraceArchiveWriter.writeBytes(directory.resolve("index.json"), index);
    }

    private static void recordAttempt(ExecutionMetadata info, int attempt, String status, String archiveName) {
        ATTEMPT_HISTORY.computeIfAbsent(safeTestId(info), id -> Collections.synchronizedList(new ArrayList<>()))
                .add(new AttemptRecord(attempt, status, archiveName, Instant.now().toString()));
    }

    static Path traceDirectory(ExecutionMetadata info) {
        return Path.of("target", "shaft-traces", safeTestId(info));
    }

    static Path completedArchivePath(ExecutionMetadata info, int attempt) {
        return traceDirectory(info).resolve(".shaft-trace-" + attempt + "-" + UUID.randomUUID() + ".zip");
    }

    static boolean publishLatest(String testId, int attempt, Path completedArchive, Path target) throws IOException {
        synchronized (TRACE_LOCKS.computeIfAbsent(testId, id -> new Object())) {
            int latestAttempt = LATEST_PUBLISHED_ATTEMPT.getOrDefault(testId, 0);
            if (attempt < latestAttempt) {
                return false;
            }
            TraceArchiveWriter.copy(completedArchive, target);
            LATEST_PUBLISHED_ATTEMPT.put(testId, attempt);
            return true;
        }
    }

    static String safeTestId(ExecutionMetadata info) {
        String id = info == null ? "" : value(info.stableId());
        if (id.isBlank() && info != null) {
            id = value(info.className()) + "." + value(info.methodName());
        }
        String safeId = id.replaceAll("[^A-Za-z0-9._-]+", "_");
        while (safeId.startsWith("_")) {
            safeId = safeId.substring(1);
        }
        while (safeId.endsWith("_")) {
            safeId = safeId.substring(0, safeId.length() - 1);
        }
        if (safeId.isBlank()) {
            safeId = "unknown";
        }
        boolean unsafeComponent = safeId.equals(".") || safeId.equals("..") || safeId.endsWith(".")
                || isWindowsReservedName(safeId);
        boolean lossy = !id.isBlank() && (!safeId.equals(id) || safeId.length() > 120 || unsafeComponent);
        if (!lossy) {
            return safeId;
        }
        String suffix = "-" + shortHash(id);
        int prefixLength = Math.min(safeId.length(), 120 - suffix.length());
        return safeId.substring(0, prefixLength) + suffix;
    }

    private static boolean isWindowsReservedName(String value) {
        String baseName = value.contains(".") ? value.substring(0, value.indexOf('.')) : value;
        return baseName.matches("(?i)CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9]");
    }

    private static String shortHash(String value) {
        try {
            byte[] digest = MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8));
            return java.util.HexFormat.of().formatHex(digest, 0, 6);
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException("SHA-256 is required by the Java platform.", e);
        }
    }

    static String renderTraceIndexJson(ExecutionMetadata info, Path zipPath, boolean hasScreenshots,
                                               int attempt, List<String> omitted,
                                               List<TraceArtifactReference> artifacts) {
        return renderTraceIndexJson(info, zipPath, hasScreenshots, attempt, omitted, artifacts, "");
    }

    static String renderTraceIndexJson(ExecutionMetadata info, Path zipPath, boolean hasScreenshots,
                                               int attempt, List<String> omitted,
                                               List<TraceArtifactReference> artifacts, String sessionOmission) {
        boolean failed = info != null && info.throwable() != null;
        StringBuilder json = new StringBuilder();
        json.append("{\n");
        field(json, 1, "testId", safeTestId(info), true);
        field(json, 1, "generatedAt", Instant.now().toString(), true);
        field(json, 1, "archive", relative(zipPath), true);
        field(json, 1, "attempt", String.valueOf(attempt), true);
        field(json, 1, "status", failed ? "failed" : "passed", true);
        field(json, 1, "retried", String.valueOf(info != null && info.retried()), true);
        field(json, 1, "traceMode", effectiveTraceMode(), true);
        field(json, 1, "sessionOmission", sessionOmission == null ? "" : sessionOmission, true);
        array(json, 1, "omittedEntries", omitted, true);
        rawArray(json, 1, "artifacts", TraceSchemaSerializer.artifactsToJson(artifacts), true);
        appendAttemptHistory(json, safeTestId(info));
        objectStart(json, 1, "entries");
        field(json, 2, "html", "SHAFT Trace Report.html", true);
        field(json, 2, "json", "shaft-trace.json", true);
        field(json, 2, "network", "shaft-network.har", hasScreenshots);
        if (hasScreenshots) {
            field(json, 2, "screenshots", "screenshots", false);
        }
        objectEnd(json, 1, false);
        json.append("}\n");
        return json.toString();
    }

    private static void appendAttemptHistory(StringBuilder json, String testId) {
        List<AttemptRecord> history = ATTEMPT_HISTORY.getOrDefault(testId, List.of());
        indent(json, 1).append("\"attempts\": [");
        synchronized (history) {
            List<AttemptRecord> orderedHistory = history.stream()
                    .sorted(Comparator.comparingInt(AttemptRecord::attempt))
                    .toList();
            for (int i = 0; i < orderedHistory.size(); i++) {
                AttemptRecord record = orderedHistory.get(i);
                json.append(i > 0 ? "," : "").append("\n");
                indent(json, 2).append("{\"attempt\": ").append(record.attempt())
                        .append(", \"status\": \"").append(escapeJson(record.status()))
                        .append("\", \"archive\": \"").append(escapeJson(record.archive()))
                        .append("\", \"generatedAt\": \"").append(escapeJson(record.generatedAt())).append("\"}");
            }
            if (!history.isEmpty()) {
                json.append("\n");
                indent(json, 1);
            }
        }
        json.append("],\n");
    }

    private static List<String> attachmentEntries(List<String> attachments) {
        List<String> entries = new ArrayList<>();
        if (attachments != null) {
            attachments.stream()
                    .filter(attachment -> attachment != null && !attachment.isBlank())
                    .map(FailureTraceReporter::redactInvocationText)
                    .forEach(entries::add);
        }
        return entries;
    }

    static String redact(String value) {
        return FailureTraceRedactor.redact(value);
    }

    static String redactThrowableText(String value) {
        return redactThrowableText(null, value);
    }

    static String redactThrowableText(Throwable throwable, String value) {
        return FailureTraceRedactor.redactThrowableText(throwable, value);
    }

    /** Registers an exact value for current-invocation trace redaction. */
    public static void registerSensitiveValue(String value) {
        FailureTraceRedactor.registerSensitiveValue(value);
    }

    /** Registers a credential that must be removed from later source-code evidence in this invocation. */
    public static void registerSensitiveSourceValue(String value) {
        FailureTraceRedactor.registerSensitiveSourceValue(value);
    }

    static String redactSourceText(String value) {
        return FailureTraceRedactor.redactSourceText(value);
    }

    /** Redacts current-invocation exact and source-sensitive values for downstream failure consumers. */
    public static String redactInvocationText(String value) {
        return redactThrowableText(value);
    }

    /** Redacts one throwable's identity-sensitive text plus current-invocation exact and source values. */
    public static String redactInvocationText(Throwable throwable, String value) {
        return redactThrowableText(throwable, value);
    }

    /** Registers string values recursively reachable from a script or structured argument. */
    public static void registerSensitiveValues(Object value) {
        FailureTraceRedactor.registerSensitiveValues(value);
    }

    /** Marks one provider failure's text as sensitive while retaining its type and object identity. */
    public static void registerSensitiveThrowable(Throwable throwable) {
        FailureTraceRedactor.registerSensitiveThrowable(throwable);
    }

    /**
     * Omits browser snapshots and backend-native traces for the rest of this test invocation.
     * Use when an otherwise successful browser operation submits values that must not enter later evidence.
     */
    public static void suppressSensitiveBrowserArtifacts() {
        FailureTraceRedactor.suppressSensitiveBrowserArtifacts();
    }

    /** @return whether the current test invocation owns a sensitive browser-artifact boundary */
    public static boolean shouldSuppressSensitiveBrowserArtifacts() {
        return FailureTraceRedactor.shouldSuppressSensitiveBrowserArtifacts();
    }

    /** @return whether browser-derived evidence may still contain active or stale sensitive state */
    public static boolean shouldOmitSensitiveBrowserEvidence() {
        return FailureTraceRedactor.shouldOmitSensitiveBrowserEvidence();
    }

    /** Selects the browser/session whose persistent emulation state owns later browser evidence. */
    public static void activateBrowserEvidenceOwner(Object owner) {
        FailureTraceRedactor.activateBrowserEvidenceOwner(owner);
    }

    /** Records sensitive browser state until its matching override is cleared or the session closes. */
    public static void registerPersistentSensitiveBrowserState(Object owner, String channel, Object... values) {
        FailureTraceRedactor.registerPersistentSensitiveBrowserState(owner, channel, values);
    }

    /** Clears one persistent sensitive browser-state channel after its provider override is cleared. */
    public static void clearPersistentSensitiveBrowserState(Object owner, String channel) {
        FailureTraceRedactor.clearPersistentSensitiveBrowserState(owner, channel);
    }

    /** Clears every persistent sensitive browser-state channel owned by the supplied session. */
    public static void clearPersistentSensitiveBrowserState(Object owner) {
        FailureTraceRedactor.clearPersistentSensitiveBrowserState(owner);
    }

    static boolean containsSensitiveThrowable(Throwable root) {
        return FailureTraceRedactor.containsSensitiveThrowable(root);
    }

    static void clearSensitiveValues() {
        FailureTraceRedactor.clearSensitiveValues();
    }

    static void clearInvocationSensitiveValues() {
        FailureTraceRedactor.clearInvocationSensitiveValues();
    }

    private record AttemptRecord(int attempt, String status, String archive, String generatedAt) {
    }

    private record TraceIndexSnapshot(ExecutionMetadata info, boolean hasScreenshots, int attempt,
                                      List<String> omitted, List<TraceArtifactReference> artifacts,
                                      String sessionOmission) {
        private TraceIndexSnapshot {
            omitted = List.copyOf(omitted);
            artifacts = List.copyOf(artifacts);
            sessionOmission = sessionOmission == null ? "" : sessionOmission;
        }
    }

    record TraceArchiveBundle(String json, String html, List<String> omitted,
                              List<TraceArtifactReference> artifacts) {
        TraceArchiveBundle {
            omitted = List.copyOf(omitted);
            artifacts = List.copyOf(artifacts);
        }
    }
}
