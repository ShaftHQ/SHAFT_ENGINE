package com.shaft.capture.generate;

import com.shaft.capture.format.CaptureJsonCodec;
import com.shaft.capture.generate.CaptureGeneratorModels.ArtifactPaths;
import com.shaft.capture.generate.CaptureGeneratorModels.GenerationState;
import com.shaft.capture.generate.CaptureGeneratorModels.TargetPlan;
import com.shaft.capture.guardrail.GeneratedCodeGuardrails;
import com.shaft.capture.guardrail.GuardrailViolation;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.LocatorCandidate;
import org.openqa.selenium.By;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.BiConsumer;

/**
 * Deterministic pipeline that validates, renders, compiles, replays, and reports generated SHAFT tests.
 */
public final class CaptureGenerator {
    private static final BiConsumer<Double, String> NO_OP_PROGRESS = (fraction, message) -> { };
    // The deterministic-source render is fingerprinted (SHA-256) to detect drift between a
    // control-flow/enrichment PREVIEW and its later APPLY (issue #4172).
    private static final Path FINGERPRINT_HEALING_HISTORY_PATH =
            Path.of("fingerprint-placeholder", ".shaft-heal", "history.json");

    private final CaptureJsonCodec codec;
    private final LocatorRanker locatorRanker;
    private final GeneratedTestValidator validator;
    private final CaptureEnrichmentService enrichmentService;

    /**
     * Creates the default generation pipeline.
     */
    public CaptureGenerator() {
        this(new CaptureJsonCodec(), new LocatorRanker(), new GeneratedTestValidator(),
                new CaptureEnrichmentService());
    }

    /**
     * Creates an injectable generation pipeline.
     *
     * @param codec Capture session codec
     * @param locatorRanker deterministic locator ranker
     * @param validator generated test validator
     * @param enrichmentService optional enrichment preview service
     */
    public CaptureGenerator(
            CaptureJsonCodec codec,
            LocatorRanker locatorRanker,
            GeneratedTestValidator validator,
            CaptureEnrichmentService enrichmentService) {
        this.codec = Objects.requireNonNull(codec, "codec");
        this.locatorRanker = Objects.requireNonNull(locatorRanker, "locatorRanker");
        this.validator = Objects.requireNonNull(validator, "validator");
        this.enrichmentService = Objects.requireNonNull(enrichmentService, "enrichmentService");
    }

    /**
     * Generates, validates, and reports one SHAFT TestNG test.
     *
     * @param request generation options
     * @return generated artifacts and report
     */
    public CaptureGenerationResult generate(CaptureGenerationRequest request) {
        return generate(request, CodegenBackend.WEBDRIVER);
    }

    /**
     * Generates, validates, and reports one SHAFT TestNG test for a selected GUI backend.
     *
     * @param request generation options
     * @param backend generated SHAFT GUI backend
     * @return generated artifacts and report
     */
    public CaptureGenerationResult generate(CaptureGenerationRequest request, CodegenBackend backend) {
        return generate(request, backend, NO_OP_PROGRESS);
    }

    /**
     * Generates, validates, and reports one SHAFT TestNG test for a selected GUI backend, reporting
     * best-effort milestone progress as generation advances.
     *
     * @param request generation options
     * @param backend generated SHAFT GUI backend
     * @param progress receives (fraction 0.0-1.0, milestone message) callbacks; never invoked with
     *                 a null argument, safe to pass a no-op consumer
     * @return generated artifacts and report
     */
    public CaptureGenerationResult generate(
            CaptureGenerationRequest request, CodegenBackend backend, BiConsumer<Double, String> progress) {
        Objects.requireNonNull(request, "request");
        BiConsumer<Double, String> reporter = progress == null ? NO_OP_PROGRESS : progress;
        CodegenBackend targetBackend = backend == null ? CodegenBackend.WEBDRIVER : backend;
        Path sessionPath = request.sessionPath().toAbsolutePath().normalize();
        Path outputRoot = request.outputDirectory().toAbsolutePath().normalize();
        Path healingHistoryPath = outputRoot.resolve(".shaft-heal/history.json").normalize();
        Path privacyRoot = privacyAllowedRoot(sessionPath, outputRoot);
        Path reportPath = outputRoot.resolve("target/shaft-capture/generation-report.json");
        PipelineContext ctx = new PipelineContext(
                request, reporter, targetBackend, targetBackend == CodegenBackend.PLAYWRIGHT,
                sessionPath, outputRoot, healingHistoryPath, privacyRoot, reportPath);
        try {
            return runPipeline(ctx);
        } catch (RuntimeException exception) {
            return handleUnexpectedFailure(ctx, exception);
        }
    }

    private CaptureGenerationResult runPipeline(PipelineContext ctx) {
        ctx.stage = "reading the capture session";
        ctx.session = codec.read(ctx.sessionPath);
        ctx.reporter.accept(0.1, "Read capture session " + ctx.sessionPath.getFileName());

        ctx.stage = "validating generation request inputs";
        CaptureGeneratorReportSupport.validatePackage(ctx.request.packageName());
        String deterministicClass = ctx.request.className().isBlank()
                ? CaptureGeneratorAnalysis.defaultClassName(ctx.session)
                : ctx.request.className();
        CaptureGeneratorReportSupport.validateJavaIdentifier(deterministicClass, "Generated class name");
        String deterministicMethod = CaptureGeneratorAnalysis.defaultMethodName(ctx.session);
        ctx.paths = CaptureGeneratorReportSupport.artifactPaths(
                ctx.outputRoot, ctx.request.packageName(), deterministicClass);

        ctx.stage = "analyzing captured events";
        GenerationState state = CaptureGeneratorAnalysis.analyze(
                ctx.session, ctx.sessionPath, ctx.playwright, locatorRanker);
        ctx.reporter.accept(0.3, "Analyzed " + ctx.session.events().size() + " captured event(s)");
        Map<String, String> elementNames = CaptureGeneratorAnalysis.defaultElementNames(state.targets());
        if (!state.unsupported().isEmpty()) {
            return CaptureGeneratorReportSupport.failedBeforeCompilation(ctx.session, ctx.paths, state,
                    CaptureGenerationReport.Enrichment.notRequested(), ctx.reportPath, ctx.request, ctx.reporter);
        }

        ctx.stage = "rendering deterministic test source";
        String deterministicSource = CaptureGeneratorRenderer.renderSource(
                ctx.session, ctx.request.packageName(), deterministicClass, deterministicMethod,
                state.targets(), state.data(), List.of(), ctx.playwright,
                ctx.targetBackend.driverClassName(), ctx.request.fallbackLocators(),
                Set.of(), FINGERPRINT_HEALING_HISTORY_PATH);
        ctx.reporter.accept(0.5, "Generated deterministic test source for " + deterministicClass);

        ctx.stage = "computing the drift-detection fingerprint";
        String fingerprint = CaptureGeneratorReportSupport.fingerprint(codec.write(ctx.session), deterministicSource);

        ctx.stage = "processing the control-flow preview/apply request";
        Set<Long> appliedControlFlowGuards = new java.util.HashSet<>();
        state = processControlFlowMode(ctx.request, ctx.session, state, fingerprint, appliedControlFlowGuards);

        ctx.stage = "processing the enrichment preview/apply request";
        EnrichmentOutcome enrichmentOutcome = processEnrichmentMode(
                ctx, state, fingerprint, deterministicClass, deterministicMethod, elementNames);

        return renderCheckCompileAndReport(ctx, state, elementNames,
                deterministicClass, deterministicMethod, appliedControlFlowGuards, enrichmentOutcome);
    }

    private GenerationState processControlFlowMode(
            CaptureGenerationRequest request,
            CaptureSession session,
            GenerationState state,
            String fingerprint,
            Set<Long> appliedGuardsOut) {
        if (request.controlFlowMode() == CaptureGenerationRequest.ControlFlowMode.PREVIEW) {
            CaptureGeneratorReportSupport.writeControlFlowPreview(
                    request.controlFlowPreviewPath().toAbsolutePath().normalize(),
                    new CaptureControlFlowPreview(
                            CaptureControlFlowPreview.CURRENT_SCHEMA_VERSION,
                            session.sessionId(),
                            fingerprint,
                            state.controlFlow()),
                    request.overwrite());
            return state;
        }
        if (request.controlFlowMode() == CaptureGenerationRequest.ControlFlowMode.APPLY) {
            CaptureControlFlowPreview preview =
                    CaptureGeneratorReportSupport.readControlFlowPreview(request.controlFlowPreviewPath());
            List<String> errors = CaptureGeneratorReportSupport.validateControlFlowPreview(
                    preview, session.sessionId(), fingerprint, state.controlFlow());
            if (!errors.isEmpty()) {
                state.unsupported().addAll(errors);
                return state;
            }
            Set<Long> approved = CaptureGeneratorReportSupport.approvedOptionalGuardSequences(preview);
            appliedGuardsOut.addAll(approved);
            return state.withControlFlow(CaptureGeneratorReportSupport.appliedControlFlow(
                    state.controlFlow(), approved));
        }
        return state;
    }

    private EnrichmentOutcome processEnrichmentMode(
            PipelineContext ctx,
            GenerationState state,
            String fingerprint,
            String deterministicClass,
            String deterministicMethod,
            Map<String, String> elementNames) {
        if (ctx.request.enrichmentMode() == CaptureGenerationRequest.EnrichmentMode.PREVIEW) {
            return previewEnrichment(ctx, fingerprint, deterministicClass, deterministicMethod, elementNames);
        }
        if (ctx.request.enrichmentMode() == CaptureGenerationRequest.EnrichmentMode.APPLY) {
            return applyEnrichment(ctx, state, fingerprint);
        }
        return new EnrichmentOutcome(CaptureGenerationReport.Enrichment.notRequested(),
                CaptureEnrichmentPreview.Proposal.empty());
    }

    private EnrichmentOutcome previewEnrichment(
            PipelineContext ctx,
            String fingerprint,
            String deterministicClass,
            String deterministicMethod,
            Map<String, String> elementNames) {
        String previewRelative = CaptureGeneratorModels.relative(
                ctx.outputRoot, ctx.request.enrichmentPreviewPath().toAbsolutePath().normalize());
        try {
            CaptureEnrichmentPreview preview = enrichmentService.preview(
                    ctx.session, fingerprint, deterministicClass, deterministicMethod,
                    elementNames, ctx.request.aiApprovalPolicy());
            List<String> privacy = CaptureGeneratorReportSupport.privacyFindings(
                    CaptureGeneratorModels.writeJson(preview), ctx.privacyRoot);
            if (!privacy.isEmpty()) {
                return new EnrichmentOutcome(new CaptureGenerationReport.Enrichment(
                        CaptureGenerationReport.Enrichment.EnrichmentStatus.REJECTED,
                        previewRelative, preview.diff(), preview.provider()),
                        CaptureEnrichmentPreview.Proposal.empty());
            }
            Path normalizedPreview = ctx.request.enrichmentPreviewPath().toAbsolutePath().normalize();
            CaptureGeneratorReportSupport.ensureWritable(normalizedPreview, ctx.request.overwrite());
            CaptureGeneratorModels.atomicWrite(normalizedPreview, CaptureGeneratorModels.writeJson(preview));
            return new EnrichmentOutcome(new CaptureGenerationReport.Enrichment(
                    CaptureGenerationReport.Enrichment.EnrichmentStatus.PREVIEWED,
                    previewRelative, preview.diff(), preview.provider()),
                    CaptureEnrichmentPreview.Proposal.empty());
        } catch (RuntimeException exception) {
            return new EnrichmentOutcome(new CaptureGenerationReport.Enrichment(
                    CaptureGenerationReport.Enrichment.EnrichmentStatus.REJECTED,
                    previewRelative, List.of(), "none"),
                    CaptureEnrichmentPreview.Proposal.empty());
        }
    }

    private EnrichmentOutcome applyEnrichment(
            PipelineContext ctx, GenerationState state, String fingerprint) {
        String previewRelative = CaptureGeneratorModels.relative(
                ctx.outputRoot, ctx.request.enrichmentPreviewPath().toAbsolutePath().normalize());
        CaptureEnrichmentPreview preview = CaptureGeneratorReportSupport.readPreview(
                ctx.request.enrichmentPreviewPath());
        List<String> proposalErrors = CaptureGeneratorReportSupport.validateProposal(
                preview, fingerprint, state.targets());
        if (!proposalErrors.isEmpty()) {
            state.unsupported().addAll(proposalErrors);
            return new EnrichmentOutcome(new CaptureGenerationReport.Enrichment(
                    CaptureGenerationReport.Enrichment.EnrichmentStatus.REJECTED,
                    previewRelative, preview.diff(), preview.provider()),
                    CaptureEnrichmentPreview.Proposal.empty());
        }
        return new EnrichmentOutcome(new CaptureGenerationReport.Enrichment(
                CaptureGenerationReport.Enrichment.EnrichmentStatus.APPLIED,
                previewRelative, preview.diff(), preview.provider()),
                preview.proposal());
    }

    private CaptureGenerationResult renderCheckCompileAndReport(
            PipelineContext ctx,
            GenerationState state,
            Map<String, String> elementNames,
            String deterministicClass,
            String deterministicMethod,
            Set<Long> appliedControlFlowGuards,
            EnrichmentOutcome enrichment) {
        String className = enrichment.proposal().className().isBlank()
                ? deterministicClass : enrichment.proposal().className();
        String methodName = enrichment.proposal().methodName().isBlank()
                ? deterministicMethod : enrichment.proposal().methodName();
        CaptureGeneratorAnalysis.mergeElementNames(elementNames, enrichment.proposal().elementNames());
        if (!className.equals(deterministicClass)) {
            ctx.paths = CaptureGeneratorReportSupport.artifactPaths(
                    ctx.outputRoot, ctx.request.packageName(), className);
        }

        ctx.stage = "rendering the final test source";
        String source = CaptureGeneratorRenderer.renderSource(
                ctx.session, ctx.request.packageName(), className, methodName,
                state.targets(), state.data(), enrichment.proposal().assertions(),
                ctx.playwright, ctx.targetBackend.driverClassName(),
                ctx.request.fallbackLocators(), appliedControlFlowGuards, ctx.healingHistoryPath);
        String dataJson = CaptureGeneratorModels.writeJson(state.data().root());

        ctx.stage = "checking generated artifacts for privacy findings and validating output paths";
        collectPrivacyAndGuardrailFindings(ctx, state, source, dataJson);
        CaptureGeneratorReportSupport.validateOutputs(ctx.paths, ctx.request.overwrite(), state.unsupported());
        if (!state.unsupported().isEmpty()) {
            return CaptureGeneratorReportSupport.failedBeforeCompilation(ctx.session, ctx.paths, state,
                    enrichment.enrichment(), ctx.reportPath, ctx.request, ctx.reporter);
        }

        return stageValidateAndWriteReport(ctx, state, className, source, dataJson, enrichment.enrichment());
    }

    private void collectPrivacyAndGuardrailFindings(
            PipelineContext ctx, GenerationState state, String source, String dataJson) {
        List<String> privacy = new ArrayList<>();
        privacy.addAll(CaptureGeneratorReportSupport.privacyFindings(codec.write(ctx.session), ctx.privacyRoot));
        privacy.addAll(CaptureGeneratorReportSupport.privacyFindings(source, ctx.privacyRoot));
        privacy.addAll(CaptureGeneratorReportSupport.privacyFindings(dataJson, ctx.privacyRoot));
        privacy.stream().distinct().forEach(state.unsupported()::add);
        guardrailUnsupportedFindings(source).forEach(state.unsupported()::add);
    }

    private CaptureGenerationResult stageValidateAndWriteReport(
            PipelineContext ctx,
            GenerationState state,
            String className,
            String source,
            String dataJson,
            CaptureGenerationReport.Enrichment enrichment) {
        ctx.stage = "writing generated artifacts to disk";
        ctx.stagedSource = CaptureGeneratorReportSupport.stagingSourcePath(
                ctx.outputRoot, ctx.request.packageName(), className);
        CaptureGeneratorModels.atomicWrite(ctx.stagedSource, source);
        ctx.previousDataBytes = CaptureGeneratorReportSupport.readDataSnapshot(ctx.paths.data());
        CaptureGeneratorModels.atomicWrite(ctx.paths.data(), dataJson);
        ctx.dataWritePendingValidation = true;

        ctx.stage = "compiling the generated test";
        CaptureGenerationReport.Validation compilation = ctx.request.compile()
                ? validator.compile(ctx.stagedSource, ctx.paths.classes())
                : CaptureGenerationReport.Validation.skipped("Compilation was not requested.");
        ctx.reporter.accept(ctx.request.replay() ? 0.75 : 0.9,
                "Compiled generated test: " + compilation.status());

        ctx.stage = "replaying the generated test";
        CaptureGenerationReport.Validation replay = runReplayIfRequested(ctx, state, className, compilation);
        boolean generationOk = compilation.status() != CaptureGenerationReport.Validation.ValidationStatus.FAILED
                && replay.status() != CaptureGenerationReport.Validation.ValidationStatus.FAILED;
        CaptureGenerationReport.Status status = deriveGenerationStatus(generationOk, replay);
        ctx.dataWritePendingValidation = false;
        promoteOrRollback(ctx, state, source, generationOk);
        CaptureGeneratorReportSupport.deleteStagedSourceQuietly(ctx.stagedSource);

        return writeFinalReport(ctx, state, status, compilation, replay, enrichment);
    }

    private CaptureGenerationReport.Validation runReplayIfRequested(
            PipelineContext ctx,
            GenerationState state,
            String className,
            CaptureGenerationReport.Validation compilation) {
        if (!ctx.request.replay()) {
            return CaptureGenerationReport.Validation.skipped("Replay was not requested.");
        }
        if (compilation.status() != CaptureGenerationReport.Validation.ValidationStatus.PASSED) {
            ctx.reporter.accept(0.9, "Replay skipped: compilation failed");
            return CaptureGenerationReport.Validation.skipped("Replay was skipped because compilation failed.");
        }
        CaptureGenerationReport.Validation replay = validator.replay(
                ctx.request.packageName() + "." + className,
                ctx.paths.classes(),
                ctx.outputRoot.resolve("src/test/resources"),
                ctx.outputRoot,
                ctx.request.replayTimeout());
        ctx.reporter.accept(0.9, "Replayed generated test: " + replay.status());
        if (replay.status() == CaptureGenerationReport.Validation.ValidationStatus.PASSED) {
            CaptureGeneratorReportSupport.seedHealingHistory(state.targets(), ctx.healingHistoryPath,
                    ctx.request.fallbackLocators() && CaptureGeneratorRenderer.hasFallbackTargets(state.targets()));
        }
        return replay;
    }

    private static CaptureGenerationReport.Status deriveGenerationStatus(
            boolean generationOk, CaptureGenerationReport.Validation replay) {
        if (!generationOk) {
            return CaptureGenerationReport.Status.FAILED;
        }
        return replay.status() == CaptureGenerationReport.Validation.ValidationStatus.PASSED
                ? CaptureGenerationReport.Status.SUCCESS
                : CaptureGenerationReport.Status.UNCONFIRMED;
    }

    private static void promoteOrRollback(
            PipelineContext ctx, GenerationState state, String source, boolean generationOk) {
        if (generationOk) {
            ctx.stage = "promoting the validated generated source to its final path";
            CaptureGeneratorModels.atomicWrite(ctx.paths.source(), source);
            return;
        }
        if (Files.exists(ctx.paths.source())) {
            state.warnings().add("Generated test source was not written: compilation or replay failed, "
                    + "so the existing file at "
                    + CaptureGeneratorModels.relative(ctx.paths.root(), ctx.paths.source())
                    + " was left unchanged.");
        }
        CaptureGeneratorReportSupport.restoreOrRemoveDataFile(
                ctx.paths.data(), ctx.previousDataBytes, ctx.paths.root(), state.warnings());
    }

    private CaptureGenerationResult writeFinalReport(
            PipelineContext ctx,
            GenerationState state,
            CaptureGenerationReport.Status status,
            CaptureGenerationReport.Validation compilation,
            CaptureGenerationReport.Validation replay,
            CaptureGenerationReport.Enrichment enrichment) {
        ctx.stage = "writing the generation report";
        CaptureGenerationReport report = CaptureGeneratorReportSupport.report(
                ctx.session, ctx.paths, state, status, compilation, replay, enrichment);
        String reportJson = CaptureGeneratorModels.writeJson(report);
        List<String> reportPrivacy = CaptureGeneratorReportSupport.privacyFindings(reportJson, ctx.privacyRoot);
        if (!reportPrivacy.isEmpty()) {
            CaptureGenerationReport privacyFailure = CaptureGeneratorReportSupport.report(
                    ctx.session, ctx.paths, state.withUnsupported(reportPrivacy),
                    CaptureGenerationReport.Status.FAILED, compilation, replay, enrichment);
            CaptureGeneratorModels.atomicWrite(ctx.reportPath, CaptureGeneratorModels.writeJson(privacyFailure));
            ctx.reporter.accept(1.0, "Generation complete: FAILED");
            return CaptureGeneratorReportSupport.result(ctx.paths.source(), ctx.paths.data(),
                    ctx.reportPath, ctx.request.enrichmentPreviewPath(), privacyFailure);
        }
        CaptureGeneratorModels.atomicWrite(ctx.reportPath, reportJson);
        ctx.reporter.accept(1.0, "Generation complete: " + status);
        return CaptureGeneratorReportSupport.result(ctx.paths.source(), ctx.paths.data(),
                ctx.reportPath, ctx.request.enrichmentPreviewPath(), report);
    }

    private CaptureGenerationResult handleUnexpectedFailure(PipelineContext ctx, RuntimeException exception) {
        String sessionId = ctx.session == null ? "" : ctx.session.sessionId();
        ArtifactPaths safePaths = ctx.paths == null
                ? CaptureGeneratorReportSupport.artifactPaths(ctx.outputRoot, "generated.capture", "CapturedJourneyTest")
                : ctx.paths;
        GenerationState failure = GenerationState.failure(
                "Generation failed while " + ctx.stage + ": " + CaptureGeneratorModels.safeMessage(exception));
        if (ctx.stagedSource != null) {
            CaptureGeneratorReportSupport.deleteStagedSourceQuietly(ctx.stagedSource);
        }
        if (ctx.dataWritePendingValidation && ctx.paths != null) {
            CaptureGeneratorReportSupport.restoreOrRemoveDataFile(
                    ctx.paths.data(), ctx.previousDataBytes, ctx.paths.root(), failure.warnings());
        }
        CaptureGenerationReport report = CaptureGeneratorReportSupport.report(
                sessionId,
                safePaths,
                failure,
                CaptureGenerationReport.Status.FAILED,
                CaptureGenerationReport.Validation.skipped("Generation failed before compilation."),
                CaptureGenerationReport.Validation.skipped("Generation failed before replay."),
                CaptureGenerationReport.Enrichment.notRequested());
        CaptureGeneratorReportSupport.writeReportIfPossible(ctx.reportPath, report);
        ctx.reporter.accept(1.0, "Generation complete: FAILED");
        return CaptureGeneratorReportSupport.result(safePaths.source(), safePaths.data(), ctx.reportPath,
                ctx.request.enrichmentPreviewPath(), report);
    }

    static List<String> guardrailUnsupportedFindings(String source) {
        return GeneratedCodeGuardrails.check(source).violations().stream()
                .filter(violation -> "ERROR".equals(violation.severity()))
                .map(CaptureGenerator::guardrailUnsupportedMessage)
                .toList();
    }

    private static String guardrailUnsupportedMessage(GuardrailViolation violation) {
        return "guardrail-" + violation.kind() + " (line " + violation.line() + "): " + violation.message()
                + " -- " + violation.snippet();
    }

    static By runtimeLocator(ElementSnapshot target, LocatorCandidate candidate) {
        return CaptureGeneratorReportSupport.runtimeLocator(target, candidate);
    }

    static String locatorExpression(ElementSnapshot target, LocatorCandidate candidate) {
        return CaptureGeneratorReportSupport.locatorExpression(target, candidate);
    }

    static Path privacyAllowedRoot(Path sessionPath, Path outputRoot) {
        return CaptureGeneratorReportSupport.privacyAllowedRoot(sessionPath, outputRoot);
    }

    /**
     * SHAFT GUI backend used by generated capture replay code.
     */
    public enum CodegenBackend {
        WEBDRIVER("WebDriver"),
        PLAYWRIGHT("Playwright");

        private final String driverClassName;

        CodegenBackend(String driverClassName) {
            this.driverClassName = driverClassName;
        }

        String driverClassName() {
            return driverClassName;
        }

        /**
         * Parses a backend name, defaulting to WebDriver.
         *
         * @param value backend name
         * @return parsed backend
         */
        public static CodegenBackend from(String value) {
            if (value == null || value.isBlank()) {
                return WEBDRIVER;
            }
            String normalized = value.trim().toLowerCase(Locale.ROOT);
            if ("playwright".equals(normalized) || "shaft-playwright".equals(normalized)) {
                return PLAYWRIGHT;
            }
            return WEBDRIVER;
        }
    }

    private record EnrichmentOutcome(
            CaptureGenerationReport.Enrichment enrichment,
            CaptureEnrichmentPreview.Proposal proposal) {
    }

    private static final class PipelineContext {
        final CaptureGenerationRequest request;
        final BiConsumer<Double, String> reporter;
        final CodegenBackend targetBackend;
        final boolean playwright;
        final Path sessionPath;
        final Path outputRoot;
        final Path healingHistoryPath;
        final Path privacyRoot;
        final Path reportPath;
        CaptureSession session;
        ArtifactPaths paths;
        Optional<byte[]> previousDataBytes = Optional.empty();
        boolean dataWritePendingValidation;
        Path stagedSource;
        String stage = "";

        PipelineContext(
                CaptureGenerationRequest request,
                BiConsumer<Double, String> reporter,
                CodegenBackend targetBackend,
                boolean playwright,
                Path sessionPath,
                Path outputRoot,
                Path healingHistoryPath,
                Path privacyRoot,
                Path reportPath) {
            this.request = request;
            this.reporter = reporter;
            this.targetBackend = targetBackend;
            this.playwright = playwright;
            this.sessionPath = sessionPath;
            this.outputRoot = outputRoot;
            this.healingHistoryPath = healingHistoryPath;
            this.privacyRoot = privacyRoot;
            this.reportPath = reportPath;
        }
    }
}
