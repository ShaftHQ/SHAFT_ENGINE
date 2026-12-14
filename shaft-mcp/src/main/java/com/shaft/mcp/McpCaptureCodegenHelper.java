package com.shaft.mcp;

import com.shaft.capture.control.CaptureControlFiles;
import com.shaft.capture.control.PickedLocatorSnippetBuilder;
import com.shaft.capture.generate.CaptureGenerationReport;
import com.shaft.capture.generate.CaptureGenerationRequest;
import com.shaft.capture.generate.CaptureGenerationResult;
import com.shaft.capture.generate.CaptureGenerator;
import com.shaft.capture.generate.CaptureGenerator.CodegenBackend;
import com.shaft.capture.generate.CapturePageObjectEmitter;
import com.shaft.capture.generate.api.ApiCaptureGenerationRequest;
import com.shaft.capture.generate.api.ApiCaptureGenerationResult;
import com.shaft.capture.generate.api.ApiCaptureGenerator;
import com.shaft.capture.generate.api.ApiCodegenStyle;
import com.shaft.capture.generate.api.ApiValidationDepth;
import com.shaft.capture.model.LocatorCandidate;
import com.shaft.capture.runtime.CaptureTeamPolicy;
import com.shaft.pilot.ai.ApprovalPolicy;
import com.shaft.pilot.ai.EvidenceCategory;
import org.jspecify.annotations.Nullable;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.function.BiConsumer;
import java.util.stream.Stream;

/**
 * Spring-injected helper executing Capture codegen, locator picking, hybrid bundle assembly,
 * and recording discovery delegated from {@link CaptureService}.
 */
@Component
class McpCaptureCodegenHelper {

    enum CodegenTarget { WEB, PLAYWRIGHT, PLAYWRIGHT_STEP_RECORDING, MOBILE }

    record CandidateInput(String strategy, String expression, int uniquenessCount, boolean visible, boolean stable) {
    }

    record PickedCandidate(String strategy, String expression, int uniquenessCount, int score, String snippet) {
    }

    record PickLocatorPayload(String snippet, List<PickedCandidate> ranked) {
    }

    record BackendBlockPayload(
            String backend, Path sourcePath, boolean successful, List<String> blockIds, List<String> warnings) {
    }

    record ComparisonPayload(String schemaVersion, List<BackendBlockPayload> backends, List<String> warnings) {
    }

    String noSessionGuidance(McpWorkspacePolicy workspacePolicy) {
        List<String> recent = recentRecordings(workspacePolicy);
        StringBuilder guidance = new StringBuilder("No active capture session, and none is needed to generate code: "
                + "pass a persisted recording JSON path to capture_generate_replay (replay-proven locators) "
                + "or capture_code_blocks (faster, generate-only draft).");
        if (recent.isEmpty()) {
            guidance.append(" No recordings were found under ")
                    .append(workspacePolicy.root().resolve("target/shaft-capture/recordings"))
                    .append(". If the user described a scenario instead of providing a recording, start a fresh "
                            + "session with capture_start, perform the described actions, call capture_stop, "
                            + "then generate code from the persisted outputPath.");
        } else {
            guidance.append(" Recent recordings in this workspace: ").append(String.join(", ", recent));
        }
        return guidance.toString();
    }

    List<String> recentRecordings(McpWorkspacePolicy workspacePolicy) {
        CaptureTeamPolicy teamPolicy = CaptureTeamPolicy.load(workspacePolicy.root());
        if (!teamPolicy.outputDirectory().isBlank()) {
            List<String> policyRecordings = listRecordingsIn(workspacePolicy.root().resolve(teamPolicy.outputDirectory()));
            if (!policyRecordings.isEmpty()) {
                return policyRecordings;
            }
        }
        List<String> defaultRecordings = listRecordingsIn(workspacePolicy.root().resolve("target/shaft-capture/recordings"));
        if (!defaultRecordings.isEmpty()) {
            return defaultRecordings;
        }
        return listRecordingsIn(workspacePolicy.root().resolve("recordings"));
    }

    String resolveSessionPath(McpWorkspacePolicy workspacePolicy, @Nullable String sessionPath) {
        if (sessionPath != null && !sessionPath.isBlank()) {
            return sessionPath;
        }
        List<String> recent = recentRecordings(workspacePolicy);
        return recent.isEmpty() ? Objects.requireNonNullElse(sessionPath, "") : recent.getFirst();
    }

    McpCaptureReplayResult generateApi(
            McpWorkspacePolicy workspacePolicy,
            McpCaptureCodeBlockService codeBlocks,
            String sessionPath,
            @Nullable String outputDirectory,
            String packageName,
            String className,
            String style,
            String validationDepth,
            boolean overwrite,
            boolean replay,
            @Nullable String openApiSpecPath,
            List<String> excludedTransactionIds,
            @Nullable List<String> pinnedJsonPaths) {
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("generated-tests", "Capture generation output directory")
                : workspacePolicy.output(outputDirectory, "Capture generation output directory");
        Path openApiSpec = openApiSpecPath == null || openApiSpecPath.isBlank()
                ? null
                : workspacePolicy.existing(openApiSpecPath, "OpenAPI spec path");
        ApiCaptureGenerationResult result = new ApiCaptureGenerator().generate(new ApiCaptureGenerationRequest(
                workspacePolicy.existing(sessionPath, "Capture session path"),
                output,
                packageName,
                className,
                parseStyle(style),
                parseValidationDepth(validationDepth),
                true,
                replay,
                overwrite,
                openApiSpec,
                CaptureGenerationRequest.EnrichmentMode.NONE,
                null,
                false,
                null,
                excludedTransactionIds,
                pinnedJsonPaths == null ? List.of() : pinnedJsonPaths));
        boolean successful = result.report().status() == CaptureGenerationReport.Status.SUCCESS;
        List<McpCodeBlock> blocks = sourceUsable(result.sourcePath(), result.report())
                ? codeBlocks.fromGeneratedSource(result.sourcePath(), "api", result.report())
                : List.of();
        return new McpCaptureReplayResult(
                result.sourcePath(),
                result.testDataDirectory(),
                result.reportPath(),
                null,
                successful,
                blocks,
                result.report(),
                result.report() == null ? List.of() : result.report().warnings());
    }

    PickLocatorPayload pickLocator(
            Path runtimeDirectory,
            @Nullable List<CandidateInput> candidates) {
        List<LocatorCandidate> parsed = parseCandidates(candidates);
        if (parsed.isEmpty()) {
            return persistedPick(runtimeDirectory);
        }
        List<LocatorCandidate> ranked = parsed.stream().sorted(LocatorCandidate.BEST_FIRST).toList();
        List<PickedCandidate> rankedResult = ranked.stream()
                .map(candidate -> new PickedCandidate(
                        candidate.strategy().name(), candidate.expression(),
                        candidate.uniquenessCount(), candidate.score(),
                        PickedLocatorSnippetBuilder.snippet(candidate)))
                .toList();
        return new PickLocatorPayload(rankedResult.getFirst().snippet(), rankedResult);
    }

    ComparisonPayload compareCodeBlocks(
            McpWorkspacePolicy workspacePolicy,
            McpCaptureCodeBlockService codeBlocks,
            String sessionPath,
            String outputDirectory,
            String packageName,
            String className,
            boolean overwrite,
            String driverVariableName) {
        Path baseOutput = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("generated-comparison", "Capture backend comparison output directory")
                : workspacePolicy.output(outputDirectory, "Capture backend comparison output directory");
        String baseClass = className == null || className.isBlank() ? "ComparedCaptureTest" : className;
        CaptureGenerationResult webdriver = generateInternal(
                workspacePolicy, sessionPath, baseOutput.resolve("webdriver").toString(),
                packageName, baseClass, overwrite, false, false, false, false, false, false,
                CodegenBackend.WEBDRIVER, (f, m) -> { });
        CaptureGenerationResult playwright = generateInternal(
                workspacePolicy, sessionPath, baseOutput.resolve("playwright").toString(),
                packageName, "Playwright" + baseClass, overwrite, false, false, false, false, false, false,
                CodegenBackend.PLAYWRIGHT, (f, m) -> { });
        return new ComparisonPayload(
                "1.0",
                List.of(
                        backendBlocks(codeBlocks, "WEBDRIVER", webdriver, driverVariableName),
                        backendBlocks(codeBlocks, "PLAYWRIGHT", playwright, driverVariableName)),
                comparisonWarnings(webdriver, playwright));
    }

    CodegenTarget resolveCodegenTarget(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String backend,
            @Nullable String sessionPath) {
        CodegenTarget requested;
        if (backend != null && !backend.isBlank()) {
            requested = switch (backend.trim().toUpperCase(Locale.ROOT)) {
                case "PLAYWRIGHT" -> CodegenTarget.PLAYWRIGHT;
                case "MOBILE" -> CodegenTarget.MOBILE;
                default -> CodegenTarget.WEB;
            };
        } else {
            requested = switch (McpEngineSessionState.activeEngine()) {
                case PLAYWRIGHT -> CodegenTarget.PLAYWRIGHT;
                case MOBILE_NATIVE, MOBILE_WEB -> CodegenTarget.MOBILE;
                case WEB, NONE, DESKTOP -> CodegenTarget.WEB;
            };
        }
        return requested == CodegenTarget.PLAYWRIGHT && looksLikeStepRecording(workspacePolicy, sessionPath)
                ? CodegenTarget.PLAYWRIGHT_STEP_RECORDING
                : requested;
    }

    CaptureGenerationResult generateInternal(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String sessionPath,
            @Nullable String outputDirectory,
            @Nullable String packageName,
            @Nullable String className,
            boolean overwrite,
            boolean replay,
            boolean aiPreview,
            boolean applyEnrichment,
            boolean approveEnrichment,
            boolean allowLocalAi,
            boolean allowRemoteAi,
            CodegenBackend backend,
            BiConsumer<Double, String> progress) {
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("generated-tests", "Capture generation output directory")
                : workspacePolicy.output(outputDirectory, "Capture generation output directory");
        Path preview = output.resolve("target/shaft-capture/enrichment-preview.json");
        CaptureGenerationRequest.EnrichmentMode mode = applyEnrichment
                ? CaptureGenerationRequest.EnrichmentMode.APPLY
                : aiPreview
                ? CaptureGenerationRequest.EnrichmentMode.PREVIEW
                : CaptureGenerationRequest.EnrichmentMode.NONE;
        return new CaptureGenerator().generate(new CaptureGenerationRequest(
                workspacePolicy.existing(resolveSessionPath(workspacePolicy, sessionPath), "Capture session path"),
                output,
                packageName,
                className,
                overwrite,
                true,
                replay,
                Duration.ofMinutes(5),
                mode,
                preview,
                approveEnrichment,
                new ApprovalPolicy(
                        allowLocalAi || aiPreview || applyEnrichment,
                        allowRemoteAi || aiPreview || applyEnrichment,
                        EnumSet.of(EvidenceCategory.TEXT))),
                backend,
                progress);
    }

    McpCaptureReplayResult replayResult(
            McpCaptureCodeBlockService codeBlocks,
            CaptureGenerationResult result,
            String driverVariableName,
            @Nullable Path targetSource,
            String insertAfter) {
        var blocks = generatedCodeUsable(result)
                ? codeBlocks.fromGeneratedSource(
                        result.sourcePath(), driverVariableName, result.report(), targetSource, insertAfter)
                : List.<McpCodeBlock>of();
        return new McpCaptureReplayResult(
                result.sourcePath(),
                result.testDataPath(),
                result.reportPath(),
                result.reviewPath(),
                result.successful(),
                blocks,
                result.report(),
                result.report() == null ? List.of() : result.report().warnings());
    }

    McpCaptureReplayResult dispatchStepReplay(
            MobileService mobileService,
            PlaywrightService playwrightService,
            CodegenTarget t,
            @Nullable String sp,
            String dv,
            boolean rp,
            @Nullable String ts,
            @Nullable String ia) {
        boolean ht = ts != null && !ts.isBlank();
        if (t == CodegenTarget.MOBILE) {
            return rp ? fromMobileResult(mobileService.replayRecording(sp, dv))
                    : fromMobileResult(ht ? mobileService.recordAtTargetCodeBlocks(sp, dv, ts, ia)
                            : mobileService.recordingCodeBlocks(sp, dv));
        }
        return rp ? fromMobileResult(playwrightService.replayRecording(sp, dv))
                : fromMobileResult(ht ? playwrightService.recordAtTargetCodeBlocks(sp, dv, ts, ia)
                        : playwrightService.recordingCodeBlocks(sp, dv));
    }

    void maybeEmitPo(
            McpWorkspacePolicy workspacePolicy,
            CaptureGenerationResult r,
            @Nullable String out,
            @Nullable Boolean emit,
            @Nullable String pkg) {
        if (Boolean.TRUE.equals(emit) && r.sourcePath() != null && Files.isRegularFile(r.sourcePath())) {
            Path root = (out == null || out.isBlank())
                    ? workspacePolicy.output("generated-tests", "Capture generation output directory")
                    : workspacePolicy.output(out, "Capture generation output directory");
            CapturePageObjectEmitter.emit(r.sourcePath(), root, pkg == null ? "" : pkg);
        }
    }

    Map<String, Object> buildHybridBundle(
            McpWorkspacePolicy workspacePolicy,
            @Nullable String uiRecordingPath,
            @Nullable String apiTransactionsJson,
            @Nullable String backendStepsJson,
            @Nullable String outputPath,
            @Nullable Boolean replayProven) {
        Path dest = workspacePolicy.output(
                (outputPath == null || outputPath.isBlank()) ? "target/shaft-capture/capture-bundle.json" : outputPath,
                "hybrid capture bundle output");
        List<Object> timeline = new ArrayList<>();
        var mapper = new tools.jackson.databind.ObjectMapper();
        if (uiRecordingPath != null && !uiRecordingPath.isBlank()) {
            appendUiEvents(workspacePolicy, mapper, uiRecordingPath, timeline);
        }
        appendJsonArray(mapper, apiTransactionsJson, timeline);
        appendJsonArray(mapper, backendStepsJson, timeline);

        boolean verified = Boolean.TRUE.equals(replayProven);
        Map<String, Object> bundle = new LinkedHashMap<>();
        bundle.put("schemaVersion", "2.0");
        bundle.put("status", verified ? "REPLAY_PROVEN" : "UNCONFIRMED");
        bundle.put("successful", verified);
        bundle.put("eventCount", timeline.size());
        bundle.put("timeline", timeline);
        writeBundle(dest, mapper, bundle);
        bundle.put("bundlePath", dest.toString());
        return bundle;
    }

    static McpCaptureReplayResult fromMobileResult(McpMobileReplayResult mobile) {
        return new McpCaptureReplayResult(
                mobile.sourcePath(),
                mobile.testDataPath(),
                mobile.reportPath(),
                mobile.reviewPath(),
                mobile.successful(),
                mobile.codeBlocks(),
                mobile.report(),
                mobile.warnings());
    }

    private static void appendUiEvents(
            McpWorkspacePolicy workspacePolicy,
            tools.jackson.databind.ObjectMapper mapper,
            String uiRecordingPath,
            List<Object> timeline) {
        Path uiPath = workspacePolicy.existing(uiRecordingPath, "UI capture recording");
        try {
            var uiTree = mapper.readTree(Files.readString(uiPath, StandardCharsets.UTF_8));
            var events = uiTree.has("events") ? uiTree.get("events") : uiTree.path("actions");
            if (events.isArray()) {
                events.forEach(timeline::add);
            }
        } catch (IOException ex) {
            throw new IllegalArgumentException("Unable to read UI recording file.", ex);
        }
    }

    private static void writeBundle(Path dest, tools.jackson.databind.ObjectMapper mapper, Map<String, Object> bundle) {
        try {
            Path parent = dest.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Files.writeString(dest, mapper.writerWithDefaultPrettyPrinter().writeValueAsString(bundle),
                    StandardCharsets.UTF_8);
        } catch (IOException ex) {
            throw new IllegalStateException("Could not write capture-bundle.json", ex);
        }
    }

    private static void appendJsonArray(tools.jackson.databind.ObjectMapper mapper, @Nullable String rawJson, List<Object> out) {
        if (rawJson == null || rawJson.isBlank()) {
            return;
        }
        var node = mapper.readTree(rawJson);
        if (node.isArray()) {
            node.forEach(out::add);
        }
    }

    private static List<String> listRecordingsIn(Path recordings) {
        if (!Files.isDirectory(recordings)) {
            return List.of();
        }
        try (Stream<Path> files = Files.list(recordings)) {
            return files.filter(file -> {
                        Path fileName = file.getFileName();
                        return fileName != null && fileName.toString().endsWith(".json");
                    })
                    .filter(Files::isRegularFile)
                    .sorted(Comparator.comparing(McpCaptureCodegenHelper::lastModified).reversed())
                    .limit(5)
                    .map(Path::toString)
                    .toList();
        } catch (IOException exception) {
            return List.of();
        }
    }

    private static FileTime lastModified(Path file) {
        try {
            return Files.getLastModifiedTime(file);
        } catch (IOException exception) {
            return FileTime.fromMillis(0);
        }
    }

    private static ApiCodegenStyle parseStyle(@Nullable String value) {
        if (value == null || value.isBlank()) {
            return ApiCodegenStyle.SCENARIO;
        }
        try {
            return ApiCodegenStyle.valueOf(value.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException invalid) {
            return ApiCodegenStyle.SCENARIO;
        }
    }

    private static ApiValidationDepth parseValidationDepth(@Nullable String value) {
        if (value == null || value.isBlank()) {
            return ApiValidationDepth.SCHEMA;
        }
        try {
            return ApiValidationDepth.valueOf(value.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException invalid) {
            return ApiValidationDepth.SCHEMA;
        }
    }

    private static PickLocatorPayload persistedPick(Path runtimeDirectory) {
        CaptureControlFiles.LastPick lastPick = new CaptureControlFiles(runtimeDirectory).readLastPick();
        if (lastPick == null) {
            return new PickLocatorPayload("", List.of());
        }
        List<PickedCandidate> ranked = lastPick.candidates().stream()
                .map(candidate -> new PickedCandidate(
                        candidate.strategy(), candidate.expression(),
                        candidate.uniquenessCount(), candidate.score(), candidate.snippet()))
                .toList();
        return new PickLocatorPayload(lastPick.snippet(), ranked);
    }

    private static List<LocatorCandidate> parseCandidates(@Nullable List<CandidateInput> candidates) {
        if (candidates == null) {
            return List.of();
        }
        List<LocatorCandidate> parsed = new ArrayList<>();
        for (CandidateInput candidate : candidates) {
            LocatorCandidate.LocatorStrategy strategy;
            try {
                strategy = LocatorCandidate.LocatorStrategy.valueOf(
                        (candidate.strategy() == null ? "" : candidate.strategy()).trim().toUpperCase(Locale.ROOT));
            } catch (IllegalArgumentException invalidStrategy) {
                continue;
            }
            parsed.add(new LocatorCandidate(
                    strategy, candidate.expression(), candidate.uniquenessCount(),
                    candidate.visible(), candidate.stable(), java.util.Set.of()));
        }
        return parsed;
    }

    private boolean looksLikeStepRecording(McpWorkspacePolicy workspacePolicy, @Nullable String sessionPath) {
        if (sessionPath == null || sessionPath.isBlank()) {
            return false;
        }
        try {
            Path resolved = workspacePolicy.existing(sessionPath, "Capture session path");
            String content = Files.readString(resolved);
            return content.contains("\"actions\"") && !content.contains("\"events\"");
        } catch (RuntimeException | IOException ignored) {
            return false;
        }
    }

    private static boolean generatedCodeUsable(CaptureGenerationResult result) {
        return sourceUsable(result.sourcePath(), result.report());
    }

    private static boolean sourceUsable(@Nullable Path sourcePath, @Nullable CaptureGenerationReport report) {
        return sourcePath != null
                && Files.isRegularFile(sourcePath)
                && report != null
                && (report.status() == CaptureGenerationReport.Status.SUCCESS
                || report.compilation().status() == CaptureGenerationReport.Validation.ValidationStatus.PASSED);
    }

    private BackendBlockPayload backendBlocks(
            McpCaptureCodeBlockService codeBlocks,
            String backend,
            CaptureGenerationResult result,
            String driverVariableName) {
        List<McpCodeBlock> blocks = generatedCodeUsable(result)
                ? codeBlocks.fromGeneratedSource(result.sourcePath(), driverVariableName, result.report())
                : List.of();
        return new BackendBlockPayload(
                backend,
                result.sourcePath(),
                result.successful(),
                blocks.stream().map(McpCodeBlock::id).toList(),
                result.report() == null ? List.of() : result.report().warnings());
    }

    private static List<String> comparisonWarnings(
            CaptureGenerationResult webdriver,
            CaptureGenerationResult playwright) {
        List<String> warnings = new ArrayList<>();
        if (!webdriver.successful()) {
            warnings.add("WebDriver Capture generation did not complete successfully.");
        }
        if (!playwright.successful()) {
            warnings.add("Playwright Capture generation did not complete successfully.");
        }
        return List.copyOf(warnings);
    }
}
