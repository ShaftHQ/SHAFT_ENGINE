package com.shaft.capture.generate;

import com.shaft.pilot.ai.ApprovalPolicy;

import java.nio.file.Path;
import java.time.Duration;

/**
 * Immutable options for converting a persisted Capture session into a SHAFT TestNG test.
 *
 * @param sessionPath persisted Capture session
 * @param outputDirectory generated project root
 * @param packageName generated Java package
 * @param className optional generated class name
 * @param overwrite whether existing generated artifacts may be replaced
 * @param compile whether to compile the generated source
 * @param replay whether to execute the compiled TestNG test
 * @param replayTimeout maximum replay duration
 * @param enrichmentMode optional AI enrichment phase
 * @param enrichmentPreviewPath preview path to write or apply
 * @param enrichmentApproved whether a reviewed preview may be applied
 * @param aiApprovalPolicy explicit evidence and processing-location approval for preview generation
 * @param fallbackLocators whether generated WebDriver replay should try captured fallback locators (default {@code true}; issue #5961)
 * @param controlFlowMode deterministic control-flow suggestion lifecycle
 * @param controlFlowPreviewPath control-flow preview path to write or apply
 */
public record CaptureGenerationRequest(
        Path sessionPath,
        Path outputDirectory,
        String packageName,
        String className,
        boolean overwrite,
        boolean compile,
        boolean replay,
        Duration replayTimeout,
        EnrichmentMode enrichmentMode,
        Path enrichmentPreviewPath,
        boolean enrichmentApproved,
        ApprovalPolicy aiApprovalPolicy,
        boolean fallbackLocators,
        ControlFlowMode controlFlowMode,
        Path controlFlowPreviewPath,
        boolean emitPageObject,
        String pagesPackage) {
    /**
     * AI enrichment lifecycle.
     */
    public enum EnrichmentMode {
        NONE,
        PREVIEW,
        APPLY
    }

    /**
     * Deterministic control-flow suggestion lifecycle.
     */
    public enum ControlFlowMode {
        NONE,
        PREVIEW,
        APPLY
    }

    /**
     * Creates normalized generation options.
     */
    public CaptureGenerationRequest {
        if (sessionPath == null) {
            throw new IllegalArgumentException("Capture session path is required.");
        }
        outputDirectory = outputDirectory == null ? Path.of("generated-tests") : outputDirectory;
        packageName = packageName == null || packageName.isBlank()
                ? "generated.capture"
                : packageName.trim();
        className = className == null ? "" : className.trim();
        compile = compile || replay;
        replayTimeout = replayTimeout == null ? Duration.ofMinutes(5) : replayTimeout;
        if (replayTimeout.isNegative() || replayTimeout.isZero()) {
            throw new IllegalArgumentException("Replay timeout must be positive.");
        }
        enrichmentMode = enrichmentMode == null ? EnrichmentMode.NONE : enrichmentMode;
        enrichmentPreviewPath = enrichmentPreviewPath == null
                ? outputDirectory.resolve("target/shaft-capture/enrichment-preview.json")
                : enrichmentPreviewPath;
        aiApprovalPolicy = aiApprovalPolicy == null ? ApprovalPolicy.denyAll() : aiApprovalPolicy;
        controlFlowMode = controlFlowMode == null ? ControlFlowMode.NONE : controlFlowMode;
        controlFlowPreviewPath = controlFlowPreviewPath == null
                ? outputDirectory.resolve("target/shaft-capture/control-flow-preview.json")
                : controlFlowPreviewPath;
        if (enrichmentMode == EnrichmentMode.APPLY && !enrichmentApproved) {
            throw new IllegalArgumentException("Applying AI enrichment requires explicit approval.");
        }
        pagesPackage = pagesPackage == null || pagesPackage.isBlank() ? "pages" : pagesPackage.trim();
    }

    /** Compatibility constructor omitting Page Object emission (defaults {@code emitPageObject=false}). */
    public CaptureGenerationRequest(
            Path sessionPath,
            Path outputDirectory,
            String packageName,
            String className,
            boolean overwrite,
            boolean compile,
            boolean replay,
            Duration replayTimeout,
            EnrichmentMode enrichmentMode,
            Path enrichmentPreviewPath,
            boolean enrichmentApproved,
            ApprovalPolicy aiApprovalPolicy,
            boolean fallbackLocators,
            ControlFlowMode controlFlowMode,
            Path controlFlowPreviewPath) {
        this(sessionPath, outputDirectory, packageName, className, overwrite, compile, replay, replayTimeout,
                enrichmentMode, enrichmentPreviewPath, enrichmentApproved, aiApprovalPolicy, fallbackLocators,
                controlFlowMode, controlFlowPreviewPath, false, "pages");
    }

    /**
     * Compatibility constructor with control-flow suggestions disabled.
     *
     * @param sessionPath persisted Capture session
     * @param outputDirectory generated project root
     * @param packageName generated Java package
     * @param className optional generated class name
     * @param overwrite whether existing generated artifacts may be replaced
     * @param compile whether to compile the generated source
     * @param replay whether to execute the compiled TestNG test
     * @param replayTimeout maximum replay duration
     * @param enrichmentMode optional AI enrichment phase
     * @param enrichmentPreviewPath preview path to write or apply
     * @param enrichmentApproved whether a reviewed preview may be applied
     * @param aiApprovalPolicy explicit evidence and processing-location approval for preview generation
     * @param fallbackLocators whether generated WebDriver replay should try captured fallback locators
     */
    public CaptureGenerationRequest(
            Path sessionPath,
            Path outputDirectory,
            String packageName,
            String className,
            boolean overwrite,
            boolean compile,
            boolean replay,
            Duration replayTimeout,
            EnrichmentMode enrichmentMode,
            Path enrichmentPreviewPath,
            boolean enrichmentApproved,
            ApprovalPolicy aiApprovalPolicy,
            boolean fallbackLocators) {
        this(sessionPath, outputDirectory, packageName, className, overwrite, compile, replay, replayTimeout,
                enrichmentMode, enrichmentPreviewPath, enrichmentApproved, aiApprovalPolicy, fallbackLocators,
                ControlFlowMode.NONE, defaultPreviewPath(outputDirectory, "control-flow-preview.json"));
    }

    /**
     * Compatibility constructor with fallback locator replay default-on (issue #5961).
     * Pass {@code false} via the full constructor or {@code --disable-fallback-locators} to override off.
     *
     * @param sessionPath persisted Capture session
     * @param outputDirectory generated project root
     * @param packageName generated Java package
     * @param className optional generated class name
     * @param overwrite whether existing generated artifacts may be replaced
     * @param compile whether to compile the generated source
     * @param replay whether to execute the compiled TestNG test
     * @param replayTimeout maximum replay duration
     * @param enrichmentMode optional AI enrichment phase
     * @param enrichmentPreviewPath preview path to write or apply
     * @param enrichmentApproved whether a reviewed preview may be applied
     * @param aiApprovalPolicy explicit evidence and processing-location approval for preview generation
     */
    public CaptureGenerationRequest(
            Path sessionPath,
            Path outputDirectory,
            String packageName,
            String className,
            boolean overwrite,
            boolean compile,
            boolean replay,
            Duration replayTimeout,
            EnrichmentMode enrichmentMode,
            Path enrichmentPreviewPath,
            boolean enrichmentApproved,
            ApprovalPolicy aiApprovalPolicy) {
        this(sessionPath, outputDirectory, packageName, className, overwrite, compile, replay, replayTimeout,
                enrichmentMode, enrichmentPreviewPath, enrichmentApproved, aiApprovalPolicy, true,
                ControlFlowMode.NONE, defaultPreviewPath(outputDirectory, "control-flow-preview.json"));
    }

    /**
     * Creates deterministic defaults for one session (fallback locators default-on; issue #5961).
     *
     * @param sessionPath persisted session
     * @return default request
     */
    public static CaptureGenerationRequest defaults(Path sessionPath) {
        Path defaultDir = Path.of("generated-tests");
        return new CaptureGenerationRequest(
                sessionPath,
                defaultDir,
                "generated.capture",
                "",
                false,
                true,
                false,
                Duration.ofMinutes(5),
                EnrichmentMode.NONE,
                defaultPreviewPath(defaultDir, "enrichment-preview.json"),
                false,
                ApprovalPolicy.denyAll(),
                true,
                ControlFlowMode.NONE,
                defaultPreviewPath(defaultDir, "control-flow-preview.json"));
    }

    private static Path defaultPreviewPath(Path outputDirectory, String filename) {
        Path dir = outputDirectory == null ? Path.of("generated-tests") : outputDirectory;
        return dir.resolve("target/shaft-capture/" + filename);
    }
}
