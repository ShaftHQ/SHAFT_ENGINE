package com.shaft.capture.generate;

import com.shaft.capture.generate.CaptureGeneratorModels.ArtifactPaths;
import com.shaft.capture.generate.CaptureGeneratorModels.GenerationState;
import com.shaft.capture.generate.CaptureGeneratorModels.TargetPlan;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.LocatorCandidate;
import com.shaft.capture.privacy.CapturePrivacyClassifier;
import com.shaft.driver.SHAFT;
import com.shaft.gui.internal.healing.HealingFingerprintObservation;
import com.shaft.gui.internal.healing.HealingFingerprintSeed;
import com.shaft.gui.internal.healing.HealingManager;
import org.openqa.selenium.By;
import tools.jackson.databind.JsonNode;

import java.io.IOException;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.function.BiConsumer;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static com.shaft.capture.generate.CaptureGeneratorModels.JAVA_IDENTIFIER;
import static com.shaft.capture.generate.CaptureGeneratorModels.JSON;
import static com.shaft.capture.generate.CaptureGeneratorModels.atomicWrite;
import static com.shaft.capture.generate.CaptureGeneratorModels.dataFileName;
import static com.shaft.capture.generate.CaptureGeneratorModels.relative;
import static com.shaft.capture.generate.CaptureGeneratorModels.writeJson;

/**
 * Package-private preview/proposal validation, report assembly, privacy scanning, staging, and
 * healing-seeding helpers for {@link CaptureGenerator}.
 */
final class CaptureGeneratorReportSupport {
    private static final Pattern WINDOWS_PERSONAL_PATH = Pattern.compile(
            "(?i)(?:file:/+)?[A-Z]:[/\\\\](?:Users|Documents and Settings)[/\\\\][^/\\\\\\s\"']+");
    private static final Pattern UNIX_PERSONAL_PATH = Pattern.compile(
            "(?:file:/+)?/(?:Users|home)/[^/\\s\"']+");
    private static final Pattern BEARER_SECRET = Pattern.compile("(?i)Bearer\\s+[A-Za-z0-9._~+/-]{8,}");
    private static final Pattern JWT_SECRET = Pattern.compile(
            "eyJ[A-Za-z0-9_-]{6,}\\.[A-Za-z0-9_-]{6,}\\.[A-Za-z0-9_-]{6,}");
    private static final Pattern API_KEY_SECRET = Pattern.compile(
            "(?i)(?:sk|api|token)[-_][A-Za-z0-9_-]{12,}");
    private static final Pattern NAMED_SECRET = Pattern.compile(
            "(?i)(?:password|authorization|cookie|api[-_]?key|access[-_]?token)"
                    + "\\s*[:=]\\s*[\"']?[^\\s\"']{6,}");
    private static final Pattern EVIDENCE_ID = Pattern.compile(
            "\\b(?:event-\\d+|checkpoint-[A-Za-z0-9._-]+|action-\\d+)\\b");

    private CaptureGeneratorReportSupport() {
    }

    static List<String> validateProposal(
            CaptureEnrichmentPreview preview,
            String fingerprint,
            List<TargetPlan> targets) {
        List<String> errors = new ArrayList<>();
        if (!CaptureEnrichmentPreview.CURRENT_SCHEMA_VERSION.equals(preview.schemaVersion())) {
            errors.add("AI enrichment preview uses an unsupported schema version.");
        }
        if (!fingerprint.equals(preview.deterministicFingerprint())) {
            errors.add("AI enrichment preview does not match the deterministic source.");
        }
        validateOptionalIdentifier(preview.proposal().className(), "AI class name", errors);
        validateOptionalIdentifier(preview.proposal().methodName(), "AI method name", errors);
        validateProposalElementNames(preview, targets, errors);
        validateProposalAssertions(preview, targets, errors);
        return List.copyOf(errors);
    }

    private static void validateProposalElementNames(
            CaptureEnrichmentPreview preview, List<TargetPlan> targets, List<String> errors) {
        Map<String, TargetPlan> byId = targets.stream()
                .collect(java.util.stream.Collectors.toMap(TargetPlan::logicalElementId, item -> item));
        Set<String> names = new HashSet<>();
        preview.proposal().elementNames().forEach((id, name) -> {
            if (!byId.containsKey(id)) {
                errors.add("AI element name references unknown target " + id + ".");
            }
            if (!JAVA_IDENTIFIER.matcher(name).matches()) {
                errors.add("AI element name for " + id + " is not a Java identifier.");
            }
            if (!names.add(name)) {
                errors.add("AI element names must be unique.");
            }
        });
    }

    private static Optional<Long> parseEventSequence(String eventId) {
        if (eventId == null || !eventId.startsWith("event-")) {
            return Optional.empty();
        }
        try {
            return Optional.of(Long.parseLong(eventId.substring("event-".length())));
        } catch (NumberFormatException ignored) {
            return Optional.empty();
        }
    }

    private static void validateProposalAssertions(
            CaptureEnrichmentPreview preview, List<TargetPlan> targets, List<String> errors) {
        Map<Long, TargetPlan> bySequence = new HashMap<>();
        for (TargetPlan target : targets) {
            for (String eventId : target.eventIds()) {
                parseEventSequence(eventId).ifPresent(seq -> bySequence.put(seq, target));
            }
        }
        for (CaptureEnrichmentPreview.AssertionSuggestion assertion : preview.proposal().assertions()) {
            TargetPlan target = bySequence.get(assertion.eventSequence());
            if (target == null) {
                errors.add("AI assertion references an event without captured target state: event-"
                        + assertion.eventSequence() + ".");
                continue;
            }
            boolean observed = switch (assertion.verification()) {
                case "ELEMENT_PRESENT" -> true;
                case "ELEMENT_VISIBLE" -> target.target().visible();
                case "ELEMENT_ENABLED" -> target.target().enabled();
                case "ELEMENT_SELECTED" -> target.target().selected();
                default -> false;
            };
            if (observed == assertion.negated()) {
                errors.add("AI assertion contradicts captured state at event-"
                        + assertion.eventSequence() + ".");
            }
        }
    }

    static CaptureEnrichmentPreview readPreview(Path path) {
        try {
            return JSON.readValue(Files.readString(path, StandardCharsets.UTF_8),
                    CaptureEnrichmentPreview.class);
        } catch (IOException exception) {
            throw new IllegalStateException("AI enrichment preview could not be read.", exception);
        }
    }

    static void writeControlFlowPreview(Path path, CaptureControlFlowPreview preview, boolean overwrite) {
        ensureWritable(path, overwrite);
        atomicWrite(path, writeJson(preview));
    }

    static CaptureControlFlowPreview readControlFlowPreview(Path path) {
        try {
            return JSON.readValue(Files.readString(path, StandardCharsets.UTF_8),
                    CaptureControlFlowPreview.class);
        } catch (IOException exception) {
            throw new IllegalStateException("Control-flow preview could not be read.", exception);
        }
    }

    static List<String> validateControlFlowPreview(
            CaptureControlFlowPreview preview,
            String sessionId,
            String fingerprint,
            List<CaptureGenerationReport.ControlFlowSuggestion> current) {
        List<String> errors = new ArrayList<>();
        if (!CaptureControlFlowPreview.CURRENT_SCHEMA_VERSION.equals(preview.schemaVersion())) {
            errors.add("Control-flow preview uses an unsupported schema version.");
        }
        if (!sessionId.equals(preview.sessionId())) {
            errors.add("Control-flow preview does not match the Capture session.");
        }
        if (!fingerprint.equals(preview.deterministicFingerprint())) {
            errors.add("Control-flow preview does not match the deterministic source.");
        }
        Set<String> currentIds = current.stream()
                .map(CaptureGenerationReport.ControlFlowSuggestion::id)
                .collect(java.util.stream.Collectors.toSet());
        for (CaptureGenerationReport.ControlFlowSuggestion suggestion : preview.suggestions()) {
            if (!currentIds.contains(suggestion.id())) {
                errors.add("Control-flow preview references unknown suggestion " + suggestion.id() + ".");
            }
        }
        return List.copyOf(errors);
    }

    static Set<Long> approvedOptionalGuardSequences(CaptureControlFlowPreview preview) {
        Set<Long> sequences = new HashSet<>();
        for (CaptureGenerationReport.ControlFlowSuggestion suggestion : preview.suggestions()) {
            if (suggestion.kind() == CaptureGenerationReport.ControlFlowKind.OPTIONAL_GUARD) {
                suggestion.evidenceIds().stream()
                        .map(CaptureGeneratorReportSupport::parseEventSequence)
                        .flatMap(Optional::stream)
                        .forEach(sequences::add);
            }
        }
        return Set.copyOf(sequences);
    }

    static List<CaptureGenerationReport.ControlFlowSuggestion> appliedControlFlow(
            List<CaptureGenerationReport.ControlFlowSuggestion> suggestions,
            Set<Long> appliedSequences) {
        List<CaptureGenerationReport.ControlFlowSuggestion> result = new ArrayList<>();
        for (CaptureGenerationReport.ControlFlowSuggestion suggestion : suggestions) {
            boolean applied = suggestion.kind() == CaptureGenerationReport.ControlFlowKind.OPTIONAL_GUARD
                    && suggestion.evidenceIds().stream()
                    .map(CaptureGeneratorReportSupport::parseEventSequence)
                    .flatMap(Optional::stream)
                    .anyMatch(appliedSequences::contains);
            result.add(new CaptureGenerationReport.ControlFlowSuggestion(
                    suggestion.id(), suggestion.kind(), suggestion.evidenceIds(),
                    suggestion.summary(), suggestion.recommendation(), applied));
        }
        return List.copyOf(result);
    }

    static CaptureGenerationReport report(
            CaptureSession session,
            ArtifactPaths paths,
            GenerationState state,
            CaptureGenerationReport.Status status,
            CaptureGenerationReport.Validation compilation,
            CaptureGenerationReport.Validation replay,
            CaptureGenerationReport.Enrichment enrichment) {
        return report(session == null ? "" : session.sessionId(), paths, state, status,
                compilation, replay, enrichment);
    }

    static CaptureGenerationReport report(
            String sessionId,
            ArtifactPaths paths,
            GenerationState state,
            CaptureGenerationReport.Status status,
            CaptureGenerationReport.Validation compilation,
            CaptureGenerationReport.Validation replay,
            CaptureGenerationReport.Enrichment enrichment) {
        List<CaptureGenerationReport.LocatorDecision> decisions = state.targets().stream()
                .map(target -> new CaptureGenerationReport.LocatorDecision(
                        target.eventIds(),
                        target.logicalElementId(),
                        target.selection().selected().candidate().strategy().name(),
                        target.selection().selected().candidate().expression(),
                        target.selection().selected().score(),
                        target.selection().selected().breakdown(),
                        target.selection().alternatives().stream()
                                .map(item -> item.candidate().strategy() + " "
                                        + item.candidate().expression() + " (score " + item.score() + ")")
                                .toList()))
                .toList();
        CaptureReadiness readiness = reportReadiness(state);
        return new CaptureGenerationReport(
                CaptureGenerationReport.CURRENT_SCHEMA_VERSION,
                sessionId,
                status,
                relative(paths.root(), paths.source()),
                relative(paths.root(), paths.data()),
                readiness.state(),
                readiness.warnings(),
                decisions,
                state.unsupported().stream().distinct().sorted().toList(),
                state.flaky().stream().distinct().sorted().toList(),
                state.fallback().stream().distinct().sorted().toList(),
                state.controlFlow().stream()
                        .sorted(Comparator.comparing(CaptureGenerationReport.ControlFlowSuggestion::id))
                        .toList(),
                state.required().stream().distinct().sorted().toList(),
                reportWarnings(paths, state, replay),
                compilation,
                replay,
                enrichment);
    }

    private static List<String> reportWarnings(
            ArtifactPaths paths,
            GenerationState state,
            CaptureGenerationReport.Validation replay) {
        List<String> warnings = new ArrayList<>(state.warnings());
        warnings.addAll(controlFlowReviewWarnings(state.controlFlow()));
        warnings.addAll(replayReviewWarnings(paths.root(), paths.source(), replay));
        return warnings.stream().distinct().sorted().toList();
    }

    private static List<String> controlFlowReviewWarnings(
            List<CaptureGenerationReport.ControlFlowSuggestion> suggestions) {
        List<String> warnings = new ArrayList<>();
        for (CaptureGenerationReport.ControlFlowSuggestion suggestion : suggestions) {
            String severity = suggestion.kind() == CaptureGenerationReport.ControlFlowKind.RECOVERY_REVIEW
                    ? "WARNING"
                    : "INFO";
            warnings.add(reviewWarning(
                    "CONTROL_FLOW",
                    severity,
                    String.join(",", suggestion.evidenceIds()),
                    suggestion.summary(),
                    suggestion.recommendation()));
        }
        return warnings;
    }

    private static CaptureReadiness reportReadiness(GenerationState state) {
        List<String> warnings = new ArrayList<>(state.readiness().warnings());
        warnings.addAll(state.unsupported());
        warnings.addAll(state.required());
        warnings.addAll(state.flaky());
        warnings.addAll(state.fallback());
        CaptureReadiness.State stateValue = state.unsupported().isEmpty() && state.required().isEmpty()
                ? state.readiness().state()
                : CaptureReadiness.State.BLOCKED;
        if (stateValue == CaptureReadiness.State.READY && !warnings.isEmpty()) {
            stateValue = CaptureReadiness.State.RISKY;
        }
        return new CaptureReadiness(stateValue, warnings.stream().distinct().sorted().toList());
    }

    static void validateOutputs(ArtifactPaths paths, boolean overwrite, List<String> unsupported) {
        for (Path path : List.of(paths.source(), paths.data())) {
            if (Files.exists(path) && !overwrite) {
                unsupported.add("output: " + relative(paths.root(), path)
                        + " already exists. Supply an explicit output directory and overwrite approval.");
            }
        }
    }

    static void ensureWritable(Path path, boolean overwrite) {
        if (Files.exists(path) && !overwrite) {
            throw new IllegalStateException("Enrichment preview already exists and overwrite was not approved.");
        }
    }

    static CaptureGenerationResult failedBeforeCompilation(
            CaptureSession session,
            ArtifactPaths paths,
            GenerationState state,
            CaptureGenerationReport.Enrichment enrichment,
            Path reportPath,
            CaptureGenerationRequest request,
            BiConsumer<Double, String> reporter) {
        CaptureGenerationReport report = report(
                session,
                paths,
                state,
                CaptureGenerationReport.Status.FAILED,
                CaptureGenerationReport.Validation.skipped("Generation failed before compilation."),
                CaptureGenerationReport.Validation.skipped("Generation failed before replay."),
                enrichment);
        writeReportIfPossible(reportPath, report);
        reporter.accept(1.0, "Generation complete: FAILED");
        return result(paths.source(), paths.data(), reportPath, request.enrichmentPreviewPath(), report);
    }

    static void writeReportIfPossible(Path reportPath, CaptureGenerationReport report) {
        try {
            atomicWrite(reportPath, writeJson(report));
        } catch (RuntimeException ignored) {
            // The returned in-memory report remains available when the filesystem is not writable.
        }
    }

    static CaptureGenerationResult result(
            Path sourcePath,
            Path testDataPath,
            Path reportPath,
            Path enrichmentPreviewPath,
            CaptureGenerationReport report) {
        CaptureGenerationResult result = new CaptureGenerationResult(
                sourcePath, testDataPath, reportPath, enrichmentPreviewPath, report);
        CaptureReview review = review(report);
        writeReviewIfPossible(result.reviewPath(), review);
        writeWorkbenchIfPossible(result.reviewUiPath(), sourcePath, report, review);
        return result;
    }

    private static void writeReviewIfPossible(Path reviewPath, CaptureReview review) {
        try {
            atomicWrite(reviewPath, writeJson(review));
        } catch (RuntimeException ignored) {
            // Review output is additive; generation result remains authoritative.
        }
    }

    private static void writeWorkbenchIfPossible(
            Path workbenchPath,
            Path sourcePath,
            CaptureGenerationReport report,
            CaptureReview review) {
        try {
            CaptureWorkbenchHtml.write(workbenchPath, sourcePath, report, review, true);
        } catch (RuntimeException ignored) {
            // Workbench output is additive; generation result remains authoritative.
        }
    }

    private static CaptureReview review(CaptureGenerationReport report) {
        List<String> blockers = new ArrayList<>();
        blockers.addAll(report.unsupportedEvents());
        blockers.addAll(report.requiredUserInputs());
        addValidationBlocker(blockers, "compilation", report.compilation());
        addValidationBlocker(blockers, "replay", report.replay());

        List<String> risks = new ArrayList<>(report.flakySteps());
        risks.addAll(report.fallbackLocators());
        risks.addAll(report.warnings());
        List<CaptureReviewFinding> findings = reviewFindings(report.warnings());
        List<String> suggestions = reviewSuggestions(report, findings);
        int score = 100
                - blockers.size() * 25
                - report.flakySteps().size() * 10
                - report.fallbackLocators().size() * 5
                - report.controlFlowSuggestions().size() * 3
                - report.warnings().size() * 5
                - findings.size() * 5;
        return new CaptureReview(
                CaptureReview.CURRENT_SCHEMA_VERSION,
                report.sessionId(),
                score,
                blockers.stream().distinct().sorted().toList(),
                risks.stream().distinct().sorted().toList(),
                findings,
                suggestions,
                report.enrichment().provider());
    }

    private static List<String> reviewSuggestions(
            CaptureGenerationReport report, List<CaptureReviewFinding> findings) {
        List<String> suggestions = new ArrayList<>();
        if (!report.unsupportedEvents().isEmpty()) {
            suggestions.add("Re-record unsupported events before committing generated source.");
        }
        if (!report.requiredUserInputs().isEmpty()) {
            suggestions.add("Provide the listed external inputs before replay.");
        }
        if (!report.flakySteps().isEmpty() || !report.fallbackLocators().isEmpty()) {
            suggestions.add("Review weak locator and replay-risk diagnostics.");
        }
        if (!report.controlFlowSuggestions().isEmpty()) {
            suggestions.add("Review deterministic control-flow suggestions before applying optional guards.");
        }
        if (!findings.isEmpty()) {
            suggestions.add("Resolve deterministic generated-code review findings before committing the test.");
        }
        if (suggestions.isEmpty()) {
            suggestions.add("Generated test is ready for review.");
        }
        return suggestions;
    }

    private static void addValidationBlocker(
            List<String> blockers, String label, CaptureGenerationReport.Validation validation) {
        if (validation.status() == CaptureGenerationReport.Validation.ValidationStatus.FAILED) {
            blockers.add(label + ": " + String.join("; ", validation.diagnostics()));
        }
    }

    private static List<String> replayReviewWarnings(
            Path outputRoot, Path sourcePath, CaptureGenerationReport.Validation replay) {
        if (replay.status() != CaptureGenerationReport.Validation.ValidationStatus.FAILED) {
            return List.of();
        }
        Path traceRoot = outputRoot.resolve("target/shaft-traces").toAbsolutePath().normalize();
        if (!Files.isDirectory(traceRoot)) {
            return List.of();
        }
        try (java.util.stream.Stream<Path> paths = Files.walk(traceRoot, 4)) {
            List<String> warnings = new ArrayList<>();
            for (Path trace : paths
                    .filter(Files::isRegularFile)
                    .filter(path -> path.getFileName() != null
                            && "shaft-trace.json".equals(path.getFileName().toString()))
                    .sorted(Comparator.comparing(Path::toString))
                    .toList()) {
                warnings.addAll(traceReviewWarnings(sourcePath, trace));
            }
            return warnings.stream().distinct().toList();
        } catch (IOException exception) {
            return List.of();
        }
    }

    private static List<String> traceReviewWarnings(Path sourcePath, Path tracePath) {
        try {
            JsonNode trace = JSON.readTree(Files.readString(tracePath, StandardCharsets.UTF_8));
            List<String> warnings = new ArrayList<>();
            failedAction(trace.path("actions")).ifPresent(action -> warnings.add(reviewWarning(
                    "REPLAY_TRACE",
                    "ERROR",
                    "trace action " + text(action.path("id")),
                    "Replay failure maps to generated step " + sourceStep(sourcePath, trace.path("source"))
                            + " and trace action " + text(action.path("id")) + " "
                            + text(action.path("name")) + " using " + text(action.path("locator")) + ".",
                    "Inspect the mapped generated step and trace action before committing the replay.")));
            warnings.addAll(networkDependencyWarnings(trace.path("network")));
            return warnings;
        } catch (IOException | RuntimeException exception) {
            return List.of();
        }
    }

    private static Optional<JsonNode> failedAction(JsonNode actions) {
        if (!actions.isArray()) {
            return Optional.empty();
        }
        for (JsonNode action : actions) {
            if ("failed".equalsIgnoreCase(text(action.path("status")))) {
                return Optional.of(action);
            }
        }
        return Optional.empty();
    }

    private static List<String> networkDependencyWarnings(JsonNode network) {
        if (!network.isArray()) {
            return List.of();
        }
        List<String> warnings = new ArrayList<>();
        for (JsonNode entry : network) {
            int status = entry.path("status").asInt(-1);
            String failure = text(entry.path("failureReason"));
            if (status >= 400 || status <= 0 || !failure.isBlank()) {
                String detail = (text(entry.path("method")) + " " + status + " " + text(entry.path("url"))
                        + (failure.isBlank() ? "" : " " + failure)).trim();
                warnings.add(reviewWarning(
                        "NETWORK_DEPENDENCY",
                        "WARNING",
                        "network",
                        "Network/API dependency failed during replay: " + detail + ".",
                        "Record/replay this dependency through #3065 HTTP contract replay."));
            }
        }
        return warnings;
    }

    private static String sourceStep(Path sourcePath, JsonNode source) {
        String lineText = text(source.path("line"));
        String snippet = text(source.path("snippet"));
        if (!lineText.isBlank() && Files.isRegularFile(sourcePath)) {
            try {
                int line = Integer.parseInt(lineText);
                List<String> lines = Files.readAllLines(sourcePath, StandardCharsets.UTF_8);
                if (line > 0 && line <= lines.size()) {
                    snippet = lines.get(line - 1).trim();
                }
            } catch (IOException | NumberFormatException ignored) {
                // Trace source snippets are best-effort.
            }
        }
        return lineText.isBlank()
                ? safeReviewText(snippet)
                : "line " + lineText + (snippet.isBlank() ? "" : " (" + safeReviewText(snippet) + ")");
    }

    private static List<CaptureReviewFinding> reviewFindings(List<String> warnings) {
        List<CaptureReviewFinding> findings = new ArrayList<>();
        for (String warning : warnings) {
            parseReviewFinding(warning, findings.size() + 1).ifPresent(findings::add);
        }
        return List.copyOf(findings);
    }

    private static Optional<CaptureReviewFinding> parseReviewFinding(String warning, int ordinal) {
        if (warning == null || !warning.startsWith("review/")) {
            return Optional.empty();
        }
        int space = warning.indexOf(' ');
        if (space < 0) {
            return Optional.empty();
        }
        String[] header = warning.substring("review/".length(), space).split("/");
        String category = header.length > 0 ? header[0] : "";
        String severity = header.length > 1 ? header[1] : "WARNING";
        String body = warning.substring(space + 1);
        int colon = body.indexOf(':');
        if (category.isBlank() || colon < 0) {
            return Optional.empty();
        }
        String evidence = body.substring(0, colon).trim();
        String summary = body.substring(colon + 1).trim();
        String recommendation = "";
        int recommendationIndex = summary.indexOf(" Recommendation: ");
        if (recommendationIndex >= 0) {
            recommendation = summary.substring(recommendationIndex + " Recommendation: ".length()).trim();
            summary = summary.substring(0, recommendationIndex).trim();
        }
        return Optional.of(new CaptureReviewFinding(
                category.toLowerCase(Locale.ROOT) + "-" + ordinal,
                category,
                severity,
                summary,
                evidenceIds(evidence),
                recommendation));
    }

    private static List<String> evidenceIds(String evidence) {
        List<String> ids = new ArrayList<>();
        Matcher matcher = EVIDENCE_ID.matcher(evidence == null ? "" : evidence);
        while (matcher.find()) {
            ids.add(matcher.group());
        }
        return ids.stream().distinct().toList();
    }

    static String reviewWarning(
            String category,
            String severity,
            String evidence,
            String summary,
            String recommendation) {
        return "review/" + safeReviewText(category).toUpperCase(Locale.ROOT)
                + "/" + safeReviewText(severity).toUpperCase(Locale.ROOT)
                + " " + safeReviewText(evidence)
                + ": " + safeReviewText(summary)
                + " Recommendation: " + safeReviewText(recommendation);
    }

    private static String text(JsonNode node) {
        return node == null || node.isMissingNode() || node.isNull() ? "" : node.asText("");
    }

    static String safeReviewText(String value) {
        String normalized = value == null ? "" : value.replaceAll("\\s+", " ").trim();
        return normalized.length() <= 240 ? normalized : normalized.substring(0, 237) + "...";
    }

    static Path privacyAllowedRoot(Path sessionPath, Path outputRoot) {
        Path sessionDirectory = sessionPath.getParent();
        if (sessionDirectory == null) {
            return outputRoot;
        }
        Path home = Path.of(System.getProperty("user.home", "")).toAbsolutePath().normalize();
        return commonAncestor(sessionDirectory, outputRoot)
                .filter(common -> common.getNameCount() > 0 && !home.startsWith(common))
                .orElse(outputRoot);
    }

    private static Optional<Path> commonAncestor(Path first, Path second) {
        Path candidate = first.toAbsolutePath().normalize();
        Path target = second.toAbsolutePath().normalize();
        while (candidate != null && !target.startsWith(candidate)) {
            candidate = candidate.getParent();
        }
        return Optional.ofNullable(candidate);
    }

    static List<String> privacyFindings(String content, Path allowedRoot) {
        List<String> findings = new ArrayList<>();
        if (content == null || content.isBlank()) {
            return findings;
        }
        addPersonalPathFinding(findings, WINDOWS_PERSONAL_PATH, content, allowedRoot,
                "privacy: generated artifacts contain an absolute personal Windows path.");
        addPersonalPathFinding(findings, UNIX_PERSONAL_PATH, content, allowedRoot,
                "privacy: generated artifacts contain an absolute personal POSIX path.");
        addFinding(findings, BEARER_SECRET, content,
                "privacy: generated artifacts contain a bearer credential.");
        addFinding(findings, JWT_SECRET, content,
                "privacy: generated artifacts contain a JWT-like credential.");
        addFinding(findings, API_KEY_SECRET, content,
                "privacy: generated artifacts contain an API-key-like value.");
        addFinding(findings, NAMED_SECRET, content,
                "privacy: generated artifacts contain a named secret value.");
        var sanitized = new CapturePrivacyClassifier().sanitizeText(content);
        if (!sanitized.value().equals(content)) {
            findings.add("privacy: generated artifacts contain a configured secret-pattern match.");
        }
        return findings.stream().distinct().toList();
    }

    private static void addFinding(List<String> findings, Pattern pattern, String content, String message) {
        if (pattern.matcher(content).find()) {
            findings.add(message);
        }
    }

    private static void addPersonalPathFinding(
            List<String> findings,
            Pattern pattern,
            String content,
            Path allowedRoot,
            String message) {
        Matcher matcher = pattern.matcher(content);
        while (matcher.find()) {
            if (!withinAllowedRoot(pathToken(content, matcher.start()), allowedRoot)) {
                findings.add(message);
                return;
            }
        }
    }

    private static String pathToken(String content, int start) {
        int end = start;
        while (end < content.length() && "\"' \t\r\n".indexOf(content.charAt(end)) < 0) {
            end++;
        }
        return content.substring(start, end);
    }

    private static boolean withinAllowedRoot(String token, Path allowedRoot) {
        if (allowedRoot == null) {
            return false;
        }
        String candidate = percentDecode(token.replaceFirst("(?i)^file:/*", ""));
        if (!candidate.matches("(?i)^[A-Z]:.*")) {
            candidate = "/" + candidate.replaceFirst("^/+", "");
        }
        try {
            return Path.of(candidate).toAbsolutePath().normalize()
                    .startsWith(allowedRoot.toAbsolutePath().normalize());
        } catch (InvalidPathException exception) {
            return false;
        }
    }

    private static String percentDecode(String value) {
        if (value.indexOf('%') < 0) {
            return value;
        }
        try {
            return URLDecoder.decode(value.replace("+", "%2B"), StandardCharsets.UTF_8);
        } catch (IllegalArgumentException malformedEscape) {
            return value;
        }
    }

    static Path stagingSourcePath(Path outputRoot, String packageName, String className) {
        return outputRoot.resolve("target/shaft-capture/staging")
                .resolve(packageName.replace('.', '/'))
                .resolve(className + ".java")
                .normalize();
    }

    static void deleteStagedSourceQuietly(Path stagedSource) {
        try {
            Files.deleteIfExists(stagedSource);
        } catch (IOException ignored) {
            // Best-effort cleanup under target/.
        }
    }

    static Optional<byte[]> readDataSnapshot(Path dataPath) {
        try {
            return Files.exists(dataPath) ? Optional.of(Files.readAllBytes(dataPath)) : Optional.empty();
        } catch (IOException exception) {
            throw new IllegalStateException("Previous generated test data could not be read.", exception);
        }
    }

    static void restoreOrRemoveDataFile(
            Path dataPath, Optional<byte[]> previousBytes, Path root, List<String> warnings) {
        try {
            if (previousBytes.isPresent()) {
                Files.write(dataPath, previousBytes.get());
                warnings.add("Generated test data was not written: compilation or replay failed, "
                        + "so the existing file at " + relative(root, dataPath) + " was left unchanged.");
            } else {
                Files.deleteIfExists(dataPath);
                warnings.add("Generated test data was not written: compilation or replay failed, and no "
                        + "previous data file existed, so the unvalidated file at " + relative(root, dataPath)
                        + " was removed.");
            }
        } catch (IOException exception) {
            String message = exception.getMessage();
            warnings.add("Generated test data could not be restored after a failed compile or replay: "
                    + (message == null || message.isBlank() ? exception.getClass().getSimpleName() : message));
        }
    }

    static ArtifactPaths artifactPaths(Path root, String packageName, String className) {
        Path source = root.resolve("src/test/java")
                .resolve(packageName.replace('.', '/'))
                .resolve(className + ".java")
                .normalize();
        Path data = root.resolve("src/test/resources/testDataFiles")
                .resolve(dataFileName(className))
                .normalize();
        Path classes = root.resolve("target/shaft-capture/classes").normalize();
        ensureWithin(root, source);
        ensureWithin(root, data);
        ensureWithin(root, classes);
        return new ArtifactPaths(root, source, data, classes);
    }

    private static void ensureWithin(Path root, Path target) {
        if (!target.toAbsolutePath().normalize().startsWith(root.toAbsolutePath().normalize())) {
            throw new IllegalArgumentException("Generated artifact path escapes the output directory.");
        }
    }

    static String fingerprint(String sessionJson, String source) {
        try {
            MessageDigest digest = MessageDigest.getInstance("SHA-256");
            byte[] bytes = digest.digest((sessionJson + "\n" + source).getBytes(StandardCharsets.UTF_8));
            return HexFormat.of().formatHex(bytes);
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 is unavailable.", exception);
        }
    }

    static void seedHealingHistory(List<TargetPlan> targets, Path healingHistoryPath, boolean fallbackReplay) {
        SHAFT.Properties.healing.set().historyPath(healingHistoryPath.toString());
        for (TargetPlan target : targets) {
            HealingFingerprintSeed seed = fingerprintSeed(target.target());
            HealingManager.observeFingerprint(new HealingFingerprintObservation(
                    target.context().page().url(),
                    selectedPlan(target).runtimeLocator(),
                    "ELEMENT_RESOLUTION",
                    seed));
            if (fallbackReplay) {
                for (LocatorRanker.ScoredLocator alternative : target.selection().alternatives()) {
                    HealingManager.observeFingerprint(new HealingFingerprintObservation(
                            target.context().page().url(),
                            runtimeLocator(target.target(), alternative.candidate()),
                            "ELEMENT_RESOLUTION",
                            seed));
                }
            }
        }
    }

    private static HealingFingerprintSeed fingerprintSeed(ElementSnapshot target) {
        Map<String, String> attributes = target.normalizedAttributes();
        Map<String, String> testIds = new LinkedHashMap<>();
        for (String attribute : SHAFT.Properties.healing.testIdAttributes().split(",")) {
            String key = attribute.trim();
            String value = attributes.getOrDefault(key, "");
            if (!key.isEmpty() && !value.isBlank()) {
                testIds.put(key, value);
            }
        }
        Map<String, String> semanticAttributes = new LinkedHashMap<>();
        for (String key : List.of("aria-label", "aria-labelledby", "alt", "autocomplete")) {
            String value = attributes.getOrDefault(key, "");
            if (!value.isBlank()) {
                semanticAttributes.put(key, value);
            }
        }
        return new HealingFingerprintSeed(
                target.tagName(),
                target.accessibleName(),
                target.label(),
                "",
                attributes.getOrDefault("id", ""),
                attributes.getOrDefault("name", ""),
                target.role(),
                attributes.getOrDefault("type", ""),
                attributes.getOrDefault("placeholder", ""),
                attributes.getOrDefault("title", ""),
                testIds,
                semanticAttributes,
                target.visible(),
                target.enabled(),
                target.selected());
    }

    static LocatorPolicy.LocatorPlan selectedPlan(TargetPlan plan) {
        return plan.selection().selected().plan().orElseThrow(() -> unplannable(
                plan.target(), plan.selection().selected().candidate()));
    }

    static By runtimeLocator(ElementSnapshot target, LocatorCandidate candidate) {
        return LocatorPolicy.plan(target, candidate)
                .map(LocatorPolicy.LocatorPlan::runtimeLocator)
                .orElseThrow(() -> unplannable(target, candidate));
    }

    static String locatorExpression(ElementSnapshot target, LocatorCandidate candidate) {
        return LocatorPolicy.plan(target, candidate)
                .map(LocatorPolicy.LocatorPlan::source)
                .orElseThrow(() -> unplannable(target, candidate));
    }

    private static IllegalStateException unplannable(ElementSnapshot target, LocatorCandidate candidate) {
        return new IllegalStateException(
                "No LocatorPolicy plan for element " + target.logicalElementId() + " candidate "
                        + candidate.strategy() + " '" + candidate.expression() + "'. Generation must "
                        + "refuse an unplannable element before rendering; this is a SHAFT codegen defect.");
    }

    static void validatePackage(String packageName) {
        if (!CaptureGeneratorModels.JAVA_PACKAGE.matcher(packageName).matches()) {
            throw new IllegalArgumentException("Generated package name is invalid.");
        }
    }

    static void validateJavaIdentifier(String value, String label) {
        if (!JAVA_IDENTIFIER.matcher(value).matches()) {
            throw new IllegalArgumentException(label + " is not a valid Java identifier.");
        }
    }

    private static void validateOptionalIdentifier(String value, String label, List<String> errors) {
        if (value != null && !value.isBlank() && !JAVA_IDENTIFIER.matcher(value).matches()) {
            errors.add(label + " is not a Java identifier.");
        }
    }
}
