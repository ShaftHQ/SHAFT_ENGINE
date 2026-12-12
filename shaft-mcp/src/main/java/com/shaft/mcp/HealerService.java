package com.shaft.mcp;

import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import com.shaft.capture.generate.CaptureGenerator.CodegenBackend;
import com.shaft.doctor.internal.DoctorRedactor;
import com.shaft.doctor.model.CauseCategory;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.stream.Stream;

/**
 * MCP healer loop for guarded SHAFT/Selenium reruns and review-only repair suggestions.
 */
@Service
public class HealerService {
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final Duration COMMAND_TIMEOUT = Duration.ofMinutes(15);
    private static final int MAX_OUTPUT_CHARS = 24_000;
    private static final int MAX_ATTEMPTS = 5;
    private static final Set<String> ALLOWED_GOALS = Set.of(
            "compile", "test-compile", "test", "verify", "package", "install",
            "surefire:test", "failsafe:integration-test", "failsafe:verify",
            "check", "testclasses", "compilejava", "compiletestjava");

    private final McpWorkspacePolicy workspacePolicy;
    private final ProcessExecutor executor;

    /**
     * Creates the default local MCP healer service.
     */
    public HealerService() {
        this(McpWorkspacePolicy.current());
    }

    HealerService(McpWorkspacePolicy workspacePolicy) {
        this(workspacePolicy, HealerService::runProcess);
    }

    HealerService(McpWorkspacePolicy workspacePolicy, ProcessExecutor executor) {
        this.workspacePolicy = workspacePolicy;
        this.executor = executor == null ? HealerService::runProcess : executor;
    }

    /**
     * Reruns a failing SHAFT/Selenium test and returns evidence-backed repair suggestions.
     *
     * @param repositoryRoot Git/Maven project root inside the MCP workspace
     * @param testCommand tokenized Maven command for the failing test
     * @param outputDirectory healer and Doctor output directory inside the MCP workspace
     * @param maxAttempts maximum rerun attempts, clamped to 1..5
     * @param includeScreenshots explicit approval to retain screenshot evidence
     * @param includePageSnapshots explicit approval to retain page-source evidence
     * @param allowedSourcePaths optional repository-relative source paths approved for provider evidence
     * @param networkValidationApproved whether Maven may run without offline mode
     * @param useConfiguredAi whether to request configured SHAFT provider snippets in addition to agent handoff
     * @param allowLocalAi explicit local provider consent when configured AI is requested
     * @param allowRemoteAi explicit remote provider consent when configured AI is requested
     * @param driverVariableName Java driver variable name used in snippets
     * @param backend optional codegen target ("web" default | "playwright")
     * @return guarded rerun attempts plus review-only remediation (MCP {@code @Tool} on nullable wrapper below)
     */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpHealerRunResult runFailedTest(
            String repositoryRoot,
            List<String> testCommand,
            String outputDirectory,
            int maxAttempts,
            boolean includeScreenshots,
            boolean includePageSnapshots,
            List<String> allowedSourcePaths,
            boolean networkValidationApproved,
            boolean useConfiguredAi,
            boolean allowLocalAi,
            boolean allowRemoteAi,
            String driverVariableName,
            @Nullable String backend) {
        CodegenBackend resolved = DoctorService.isPlaywrightBackend(backend)
                ? CodegenBackend.PLAYWRIGHT
                : CodegenBackend.WEBDRIVER;
        return runFailedTestInternal(
                repositoryRoot,
                testCommand,
                outputDirectory,
                maxAttempts,
                includeScreenshots,
                includePageSnapshots,
                allowedSourcePaths,
                networkValidationApproved,
                useConfiguredAi,
                allowLocalAi,
                allowRemoteAi,
                driverVariableName,
                resolved);
    }

    /** Proposes verified 3-tier SHAFT locator repairs and unified diffs across all surfaces. */
    @Tool(name = "healer_heal_target", description = "proposes verified 3-tier SHAFT locator repairs and unified diffs across Web, Android, iOS, Desktop, API, and DB targets")
    public java.util.Map<String, Object> healTarget(
            String platform,
            String failingLocator,
            String liveSourceOrSnapshot,
            @ToolParam(required = false, description = "workspace-relative Java test/POM path for unified diff") String targetSourcePath,
            @ToolParam(required = false, description = "exact failing line number (default 1)") Integer lineNumber,
            @ToolParam(required = false, description = "exact old source line to replace") String oldLine,
            @ToolParam(required = false, description = "optional candidate text or label hint") String targetHint,
            @ToolParam(required = false, description = "true to apply patch in workspace ONLY when RECOVERED with 1/1 match") Boolean applyPatch) {
        com.shaft.heal.model.HealingPlatform resolvedPlatform = parseHealingPlatform(platform);
        McpElementInspector.InspectionBundle bundle = inspectSourceBundle(resolvedPlatform, liveSourceOrSnapshot);
        List<McpElementInspector.InspectedNode> candidates = filterHealingCandidates(bundle, failingLocator, targetHint);
        boolean hittable = candidates.stream().findFirst().map(McpElementInspector.InspectedNode::hittable).orElse(false);
        com.shaft.heal.model.HealerPatchGenerator.Outcome outcome =
                com.shaft.heal.model.HealerPatchGenerator.classify(
                        candidates.size(), !candidates.isEmpty(), resolvedPlatform, hittable);
        String recommended = candidates.isEmpty() ? "" : candidates.get(0).recommendedLocator();
        String newLine = buildReplacementLine(oldLine, failingLocator, recommended);
        String diff = com.shaft.heal.model.HealerPatchGenerator.unifiedDiff(
                targetSourcePath, lineNumber == null ? 1 : lineNumber, oldLine == null ? failingLocator : oldLine, newLine);
        boolean applied = Boolean.TRUE.equals(applyPatch)
                && outcome == com.shaft.heal.model.HealerPatchGenerator.Outcome.RECOVERED
                && applyPatchToFile(targetSourcePath, oldLine, newLine);
        return buildHealResponse(resolvedPlatform, outcome, candidates.size(), recommended, hittable, diff, applied);
    }

    private static McpElementInspector.InspectionBundle inspectSourceBundle(
            com.shaft.heal.model.HealingPlatform resolvedPlatform, String liveSourceOrSnapshot) {
        String sourceText = liveSourceOrSnapshot == null ? "" : liveSourceOrSnapshot;
        boolean nativeTree = resolvedPlatform == com.shaft.heal.model.HealingPlatform.ANDROID
                || resolvedPlatform == com.shaft.heal.model.HealingPlatform.IOS
                || resolvedPlatform == com.shaft.heal.model.HealingPlatform.DESKTOP;
        return nativeTree
                ? McpElementInspector.inspectNativeXml(sourceText, resolvedPlatform.name())
                : McpElementInspector.inspectHtmlDom(sourceText, "main");
    }

    private static List<McpElementInspector.InspectedNode> filterHealingCandidates(
            McpElementInspector.InspectionBundle bundle, String failingLocator, String targetHint) {
        String hint = (targetHint == null || targetHint.isBlank()) ? failingLocator : targetHint.trim();
        String normalizedHint = hint == null ? "" : hint.toLowerCase(Locale.ROOT);
        List<McpElementInspector.InspectedNode> candidates = new ArrayList<>();
        for (McpElementInspector.InspectedNode node : bundle.nodes()) {
            String hay = (node.name() + " " + node.selector() + " " + node.recommendedLocator()).toLowerCase(Locale.ROOT);
            if (normalizedHint.isBlank() || hay.contains(normalizedHint)) {
                candidates.add(node);
            }
        }
        return candidates;
    }

    private static String buildReplacementLine(String oldLine, String failingLocator, String recommended) {
        if (oldLine != null && !oldLine.isBlank() && !recommended.isBlank() && failingLocator != null) {
            return oldLine.replace(failingLocator, recommended);
        }
        return recommended;
    }

    private boolean applyPatchToFile(String targetSourcePath, String oldLine, String newLine) {
        if (targetSourcePath == null || targetSourcePath.isBlank() || oldLine == null || oldLine.isBlank()) {
            return false;
        }
        Path file = workspacePolicy.existing(targetSourcePath, "heal patch target source");
        try {
            String content = Files.readString(file, StandardCharsets.UTF_8);
            if (!content.contains(oldLine)) {
                return false;
            }
            Files.writeString(file, content.replaceFirst(java.util.regex.Pattern.quote(oldLine),
                    java.util.regex.Matcher.quoteReplacement(newLine)), StandardCharsets.UTF_8);
            return true;
        } catch (IOException ex) {
            throw new IllegalStateException("Failed applying verified healer patch.", ex);
        }
    }

    private static java.util.Map<String, Object> buildHealResponse(
            com.shaft.heal.model.HealingPlatform resolvedPlatform,
            com.shaft.heal.model.HealerPatchGenerator.Outcome outcome,
            int candidateCount, String recommended, boolean hittable, String diff, boolean applied) {
        java.util.Map<String, Object> out = new java.util.LinkedHashMap<>();
        out.put("platform", resolvedPlatform.name());
        out.put("outcome", outcome.name());
        out.put("candidateCount", candidateCount);
        out.put("recommendedLocator", recommended);
        out.put("hittable", hittable);
        out.put("unifiedDiff", diff);
        out.put("applied", applied);
        return out;
    }

    private static com.shaft.heal.model.HealingPlatform parseHealingPlatform(String raw) {
        if (raw == null || raw.isBlank()) {
            return com.shaft.heal.model.HealingPlatform.WEB;
        }
        String norm = raw.trim().toUpperCase(Locale.ROOT);
        if ("MOBILE_WEB".equals(norm) || "PLAYWRIGHT".equals(norm)) {
            return com.shaft.heal.model.HealingPlatform.WEB;
        }
        if ("MOBILE_NATIVE".equals(norm)) {
            return com.shaft.heal.model.HealingPlatform.ANDROID;
        }
        return com.shaft.heal.model.HealingPlatform.valueOf(norm);
    }

    @SuppressWarnings({"PMD.ExcessiveParameterList", "PMD.NPathComplexity"})
    private McpHealerRunResult runFailedTestInternal(
            String repositoryRoot,
            List<String> testCommand,
            String outputDirectory,
            int maxAttempts,
            boolean includeScreenshots,
            boolean includePageSnapshots,
            List<String> allowedSourcePaths,
            boolean networkValidationApproved,
            boolean useConfiguredAi,
            boolean allowLocalAi,
            boolean allowRemoteAi,
            String driverVariableName,
            CodegenBackend backend) {
        Path repository = workspacePolicy.existing(repositoryRoot, "Repository root");
        if (!Files.isDirectory(repository)) {
            throw new IllegalArgumentException("Repository root must be a directory.");
        }
        List<String> command = validationCommand(testCommand, networkValidationApproved, false);
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("target/shaft-healer", "Healer output directory")
                : workspacePolicy.output(outputDirectory, "Healer output directory");
        int attemptsLimit = Math.max(1, Math.min(maxAttempts <= 0 ? 2 : maxAttempts, MAX_ATTEMPTS));
        boolean expectsAllure = expectsAllure(command);
        if (expectsAllure && !ShaftProjectMarker.isShaftRepository(repository)) {
            return result(McpHealerRunResult.Status.GUARDRAIL_STOPPED, List.of(), null, backend, List.of(
                    "This directory does not look like a SHAFT project (no SHAFT dependency in"
                            + " pom.xml/build.gradle), so a guarded rerun cannot produce SHAFT Allure evidence.",
                    "Add SHAFT to the project (io.github.shafthq / shaft-engine) and run the failing test with"
                            + " SHAFT reporting enabled, then call the healer again."));
        }
        List<McpHealerAttemptResult> attempts = new ArrayList<>();
        McpAnalysisReport latestAnalysis = null;
        for (int attempt = 1; attempt <= attemptsLimit; attempt++) {
            AllureSnapshot before = allureSnapshot(repository);
            ProcessResult process = executor.run(command, repository, COMMAND_TIMEOUT);
            AllureSnapshot after = allureSnapshot(repository);
            List<AllureFile> changed = after.changedSince(before);
            int failed = failedCount(changed);
            boolean passed = process.successful() && (!expectsAllure || (!changed.isEmpty() && failed == 0));
            attempts.add(new McpHealerAttemptResult(
                    attempt,
                    command,
                    process.exitCode(),
                    process.timedOut(),
                    passed,
                    changed.size(),
                    failed,
                    concise(process.output()),
                    changed.stream().map(file -> file.path().toString()).toList()));
            if (passed) {
                return result(McpHealerRunResult.Status.PASSED, attempts, null, backend, List.of(
                        "The guarded rerun passed; no source change was proposed."));
            }
            if (!changed.isEmpty()) {
                latestAnalysis = analyze(
                        changed,
                        output.resolve("attempt-" + attempt),
                        repository,
                        allowedSourcePaths,
                        includeScreenshots,
                        includePageSnapshots,
                        useConfiguredAi,
                        allowLocalAi,
                        allowRemoteAi,
                        driverVariableName,
                        backend);
            }
        }
        if (latestAnalysis == null) {
            return result(McpHealerRunResult.Status.GUARDRAIL_STOPPED, attempts, null, backend, List.of(
                    "No populated Allure result files changed during the guarded rerun.",
                    "Run the failing test with SHAFT reporting enabled, then call the healer again."));
        }
        McpHealerRunResult.Status status = latestAnalysis.primaryCause() == CauseCategory.PRODUCT
                ? McpHealerRunResult.Status.PRODUCT_BUG_SUSPECTED
                : McpHealerRunResult.Status.FAILED_WITH_SUGGESTIONS;
        return result(status, attempts, latestAnalysis, backend, List.of(
                "Review the suggested snippets before editing source.",
                replayGuidance(backend)));
    }

    private McpAnalysisReport analyze(
            List<AllureFile> changed,
            Path output,
            Path repository,
            List<String> allowedSourcePaths,
            boolean includeScreenshots,
            boolean includePageSnapshots,
            boolean useConfiguredAi,
            boolean allowLocalAi,
            boolean allowRemoteAi,
            String driverVariableName,
            CodegenBackend backend) {
        DoctorService doctor = new DoctorService(workspacePolicy, new McpDoctorRemediationService());
        List<String> paths = changed.stream().map(file -> file.path().toString()).toList();
        return doctor.analyzeFailedAllure(
                paths,
                List.of(),
                output.toString(),
                includeScreenshots,
                includePageSnapshots,
                1,
                repository.toString(),
                allowedSourcePaths,
                useConfiguredAi,
                allowLocalAi,
                allowRemoteAi,
                driverVariableName,
                backend == CodegenBackend.PLAYWRIGHT ? "playwright" : null);
    }

    private static McpHealerRunResult result(
            McpHealerRunResult.Status status,
            List<McpHealerAttemptResult> attempts,
            @Nullable McpAnalysisReport analysis,
            CodegenBackend backend,
            List<String> warnings) {
        List<McpActionRecord> actions = new ArrayList<>();
        List<McpCodeBlock> blocks = new ArrayList<>();
        if (analysis != null) {
            actions.addAll(analysis.actions());
            blocks.addAll(analysis.codeBlocks());
            blocks.add(agentHandoffBlock(analysis, backend));
            actions.add(new McpActionRecord(
                    "agent-replay-flow",
                    "Replay and inspect the failing " + backendLabel(backend) + " flow",
                    "AGENT_REPLAY",
                    "Use the calling agent's own LLM and SHAFT MCP tools to replay the failed "
                            + backendLabel(backend) + " flow,"
                            + " inspect DOM/screenshot/current UI state, and propose the smallest evidence-backed fix.",
                    List.of(),
                    List.of("agent-healer-handoff"),
                    McpActionRecord.Status.PROVIDER_ADVISORY));
        }
        LinkedHashSet<String> mergedWarnings = new LinkedHashSet<>();
        if (analysis != null) {
            mergedWarnings.addAll(analysis.warnings());
        }
        mergedWarnings.addAll(warnings);
        return new McpHealerRunResult(
                McpHealerRunResult.CURRENT_SCHEMA_VERSION,
                status,
                attempts,
                analysis == null ? noAnalysis() : analysis,
                actions,
                blocks,
                List.copyOf(mergedWarnings));
    }

    @SuppressWarnings("NullAway")
    private static McpAnalysisReport noAnalysis() {
        return null;
    }

    private static McpCodeBlock agentHandoffBlock(McpAnalysisReport analysis, CodegenBackend backend) {
        return new McpCodeBlock(
                "agent-healer-handoff",
                "Agent " + backendLabel(backend) + " healer handoff",
                McpCodeBlock.Kind.PROVIDER_ADVISORY,
                "text",
                List.of(),
                """
                        This healer call is an implicit agent approval boundary. The calling agent may use its own
                        LLM and the available SHAFT MCP tools to replay the failed %s flow, inspect DOM,
                        screenshots, element state, and current browser behavior, then suggest a minimal fix for
                        user confirmation. No SHAFT provider API key is required for this agent-side reasoning.

                        Keep changes review-only until the user approves them. Prefer locator, wait, test data,
                        assertion, or product-bug evidence supported by the Doctor report.

                        Diagnosis: %s
                        """.formatted(backendLabel(backend), analysis.summary()),
                "Agent: replay with SHAFT MCP browser tools when needed, then propose the smallest supported fix.",
                true,
                analysis.actions().stream()
                        .flatMap(action -> action.evidenceIds().stream())
                        .distinct()
                        .toList(),
                List.of());
    }

    /**
     * Runs a guarded, tokenized Maven or Gradle verification command and returns a bounded pass/fail summary.
     *
     * <p>Reuses the healer command allowlist: only compile/test-compile/test/check/verify/package/install goals run,
     * release and deploy goals are rejected, {@code -Dallure.report.open=false} is added by default for test runs,
     * and offline mode is added unless network validation is explicitly approved.</p>
     *
     * @param repositoryRoot Maven or Gradle project root inside the MCP workspace; blank uses the workspace root
     * @param command tokenized verification command, for example {@code ["mvn","-q","test-compile"]} or {@code ["./gradlew","test"]}
     * @param networkValidationApproved whether the build tool may resolve dependencies online instead of offline
     * @return guarded verification result (MCP {@code @Tool} on nullable wrapper below)
     */

    public McpVerificationResult verifyFocused(
            @Nullable String repositoryRoot,
            List<String> command,
            boolean networkValidationApproved) {
        Path directory = repositoryRoot == null || repositoryRoot.isBlank()
                ? workspacePolicy.root()
                : workspacePolicy.existing(repositoryRoot, "Verification working directory");
        List<String> validated = validationCommand(command, networkValidationApproved, true);
        ProcessResult result = executor.run(validated, directory, COMMAND_TIMEOUT);
        String status = result.timedOut() ? "TIMED_OUT" : result.exitCode() == 0 ? "PASSED" : "FAILED";
        List<String> warnings = new ArrayList<>();
        warnings.add("Verification executes an allowlisted Maven/Gradle goal; review the output before acting.");
        if (result.timedOut()) {
            warnings.add("Command timed out after " + COMMAND_TIMEOUT.toMinutes() + " minutes.");
        }
        return new McpVerificationResult(
                "1.0",
                status,
                result.exitCode(),
                result.timedOut(),
                validated,
                result.output(),
                List.copyOf(warnings));
    }

    private static String replayGuidance(CodegenBackend backend) {
        return backend == CodegenBackend.PLAYWRIGHT
                ? "Use the SHAFT MCP browser_*/element_*/capture_generate_replay tools (they dispatch to the "
                + "active Playwright engine) when more UI evidence is needed."
                : "Use the existing SHAFT MCP browser, DOM, screenshot, and element tools to replay"
                + " the failing Selenium/WebDriver flow when more UI evidence is needed.";
    }

    private static String backendLabel(CodegenBackend backend) {
        return backend == CodegenBackend.PLAYWRIGHT ? "Playwright" : "Selenium/WebDriver";
    }

    private static List<String> validationCommand(
            List<String> requested, boolean networkApproved, boolean allowFlexibleFocusedMode) {
        List<String> command = requested == null ? List.of() : new ArrayList<>(requested);
        if (command.isEmpty()) {
            throw new IllegalArgumentException("Validation command arguments are required.");
        }
        boolean gradle = validateBuildExecutable(command.getFirst(), allowFlexibleFocusedMode);
        CommandFlagSummary summary = inspectCommandFlags(command, allowFlexibleFocusedMode);
        if (!summary.hasGoal()) {
            throw new IllegalArgumentException("Validation command requires an allowlisted build goal.");
        }
        appendDefaultFlags(command, summary, networkApproved, gradle, allowFlexibleFocusedMode);
        return List.copyOf(command);
    }

    private record CommandFlagSummary(
            boolean hasGoal, boolean runsTests, boolean explicitHeadlessSet, boolean explicitAllureOpenSet) {
    }

    private static CommandFlagSummary inspectCommandFlags(List<String> command, boolean allowFlexibleFocusedMode) {
        boolean hasGoal = false;
        boolean runsTests = false;
        boolean explicitHeadlessSet = false;
        boolean explicitAllureOpenSet = false;
        for (int index = 1; index < command.size(); index++) {
            String argument = command.get(index);
            String normalized = validateCommandArgument(argument, allowFlexibleFocusedMode);
            explicitHeadlessSet |= normalized.startsWith("-dheadlessexecution=");
            explicitAllureOpenSet |= normalized.startsWith("-dallure.report.open=")
                    || normalized.startsWith("-dallure.automaticallyopen=");
            if (!argument.startsWith("-")) {
                hasGoal |= recordGoalArgument(command, index, argument, normalized);
                runsTests |= isTestGoal(normalized);
            }
        }
        return new CommandFlagSummary(hasGoal, runsTests, explicitHeadlessSet, explicitAllureOpenSet);
    }

    private static boolean recordGoalArgument(
            List<String> command, int index, String argument, String normalized) {
        if (ALLOWED_GOALS.contains(normalized)) {
            return true;
        }
        if (!previousOptionTakesValue(command, index)) {
            throw new IllegalArgumentException("Build validation goal is not allowlisted: " + argument);
        }
        return false;
    }

    private static void appendDefaultFlags(
            List<String> command,
            CommandFlagSummary summary,
            boolean networkApproved,
            boolean gradle,
            boolean allowFlexibleFocusedMode) {
        if (summary.runsTests() && !summary.explicitHeadlessSet()) {
            command.add("-DheadlessExecution=true");
        }
        if (allowFlexibleFocusedMode && summary.runsTests() && !summary.explicitAllureOpenSet()) {
            command.add("-Dallure.report.open=false");
        }
        if (!networkApproved && !containsAnyFlag(command, "-o", "--offline")) {
            command.add("--offline");
        }
        if (gradle && allowFlexibleFocusedMode && !containsAnyFlag(command, "--no-daemon")) {
            command.add("--no-daemon");
        }
    }

    private static boolean containsAnyFlag(List<String> command, String... flags) {
        Set<String> target = Set.of(flags);
        return command.stream().anyMatch(target::contains);
    }

    private static boolean validateBuildExecutable(String firstArgument, boolean allowGradle) {
        String requestedExecutable = firstArgument.replace('\\', '/').toLowerCase(Locale.ROOT);
        Path executableName = Path.of(firstArgument).getFileName();
        String executable = executableName == null ? "" : executableName.toString().toLowerCase(Locale.ROOT);
        boolean maven = Set.of("mvn", "mvn.cmd", "mvnw", "mvnw.cmd").contains(executable);
        boolean gradle = allowGradle && Set.of("gradle", "gradlew", "gradlew.bat", "gradlew.cmd").contains(executable);
        if (!maven && !gradle) {
            throw new IllegalArgumentException(allowGradle
                    ? "Only tokenized Maven or Gradle validation commands are allowed."
                    : "Only tokenized Maven validation commands are allowed.");
        }
        if (requestedExecutable.contains("/")
                && !Set.of("./mvnw", "./mvnw.cmd", "./gradlew", "./gradlew.bat", "./gradlew.cmd")
                        .contains(requestedExecutable)) {
            throw new IllegalArgumentException("Build validation executable paths must use the repository wrapper.");
        }
        return gradle;
    }

    private static String validateCommandArgument(String argument, boolean allowHeadedOverride) {
        if (argument == null || argument.isBlank() || argument.length() > 2_000
                || containsShellSyntax(argument)) {
            throw new IllegalArgumentException("Validation command contains an unsafe argument.");
        }
        String normalized = argument.toLowerCase(Locale.ROOT);
        validateOptionRestrictions(normalized, allowHeadedOverride);
        if (!argument.startsWith("-") && isForbiddenGoal(normalized)) {
            throw new IllegalArgumentException("Release and destructive build goals are forbidden.");
        }
        return normalized;
    }

    private static void validateOptionRestrictions(String normalized, boolean allowHeadedOverride) {
        if (redirectsMavenOutsideWorktree(normalized)) {
            throw new IllegalArgumentException(
                    "Validation commands cannot redirect Maven outside the approved worktree.");
        }
        if (normalized.startsWith("-p") && normalized.contains("release")) {
            throw new IllegalArgumentException("Release build profiles are forbidden.");
        }
        if (!allowHeadedOverride
                && normalized.startsWith("-dheadlessexecution=")
                && !"-dheadlessexecution=true".equals(normalized)) {
            throw new IllegalArgumentException("Doctor browser validation must run headlessly.");
        }
    }

    private static boolean redirectsMavenOutsideWorktree(String normalized) {
        return normalized.equals("-f") || normalized.startsWith("--file")
                || normalized.equals("-s") || normalized.startsWith("--settings")
                || normalized.equals("-gs") || normalized.startsWith("--global-settings")
                || normalized.equals("-t") || normalized.startsWith("--toolchains")
                || normalized.startsWith("-dmaven.ext.class.path")
                || normalized.startsWith("-dmaven.multimoduleprojectdirectory");
    }

    private static boolean isForbiddenGoal(String normalized) {
        return normalized.contains("deploy") || normalized.contains("release")
                || normalized.startsWith("scm:") || normalized.startsWith("versions:");
    }

    private static boolean isTestGoal(String normalized) {
        return normalized.contains("test") || Set.of("verify", "package", "install").contains(normalized);
    }

    private static boolean expectsAllure(List<String> command) {
        boolean skipped = command.stream()
                .map(value -> value.toLowerCase(Locale.ROOT))
                .anyMatch(value -> value.equals("-dskiptests")
                        || value.equals("-dskiptests=true")
                        || value.equals("-dmaven.test.skip=true"));
        return !skipped && command.stream()
                .map(value -> value.toLowerCase(Locale.ROOT))
                .anyMatch(value -> value.equals("test") || value.equals("verify")
                        || value.equals("package") || value.equals("install")
                        || value.equals("surefire:test")
                        || value.equals("failsafe:integration-test")
                        || value.equals("failsafe:verify"));
    }

    private static boolean previousOptionTakesValue(List<String> command, int index) {
        if (index <= 1) {
            return false;
        }
        String option = command.get(index - 1).toLowerCase(Locale.ROOT);
        if (Set.of("-pl", "--projects").contains(option)
                && (command.get(index).contains("..")
                || Path.of(command.get(index)).isAbsolute())) {
            throw new IllegalArgumentException("Maven project selection must remain repository-relative.");
        }
        return Set.of("-pl", "--projects", "-p", "--activate-profiles", "--tests").contains(option);
    }

    private static boolean containsShellSyntax(String value) {
        return value.contains(";") || value.contains("&&") || value.contains("||")
                || value.contains("|") || value.contains(">") || value.contains("<")
                || value.contains("`") || value.contains("$(")
                || value.contains("\r") || value.contains("\n");
    }

    private static ProcessResult runProcess(List<String> command, Path directory, Duration timeout) {
        Path output = null;
        try {
            output = Files.createTempFile("shaft-mcp-healer-command-", ".log");
            Process process = new ProcessBuilder(command)
                    .directory(directory.toAbsolutePath().normalize().toFile())
                    .redirectErrorStream(true)
                    .redirectOutput(output.toFile())
                    .start();
            boolean finished = process.waitFor(timeout.toMillis(), TimeUnit.MILLISECONDS);
            if (!finished) {
                process.destroyForcibly();
                process.waitFor(5, TimeUnit.SECONDS);
            }
            String diagnostics = new DoctorRedactor().redact(Files.readString(output, StandardCharsets.UTF_8));
            if (diagnostics.length() > MAX_OUTPUT_CHARS) {
                diagnostics = diagnostics.substring(diagnostics.length() - MAX_OUTPUT_CHARS);
            }
            return new ProcessResult(finished ? process.exitValue() : -1, !finished, diagnostics);
        } catch (IOException exception) {
            throw new IllegalStateException("MCP healer command could not be launched.", exception);
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException("MCP healer command was interrupted.", exception);
        } finally {
            if (output != null) {
                try {
                    Files.deleteIfExists(output);
                } catch (IOException ignored) {
                    // Best-effort cleanup of bounded process output.
                }
            }
        }
    }

    private static AllureSnapshot allureSnapshot(Path root) {
        List<AllureFile> files = new ArrayList<>();
        try (Stream<Path> paths = Files.walk(root)) {
            for (Path path : paths
                    .filter(Files::isRegularFile)
                    .filter(value -> {
                        Path fileName = value.getFileName();
                        return fileName != null && fileName.toString().endsWith("-result.json");
                    })
                    .toList()) {
                try {
                    JsonNode result = JSON.readTree(Files.readString(path, StandardCharsets.UTF_8));
                    if (result.path("status").asText().isBlank()
                            || result.path("name").asText().isBlank()) {
                        continue;
                    }
                    files.add(new AllureFile(
                            path.toRealPath(),
                            Files.size(path),
                            Files.getLastModifiedTime(path).toMillis(),
                            result.path("status").asText()));
                } catch (IOException ignored) {
                    // Malformed files are not populated Allure evidence.
                }
            }
        } catch (IOException exception) {
            throw new IllegalStateException("Allure validation outputs could not be inspected.", exception);
        }
        return new AllureSnapshot(List.copyOf(files));
    }

    private static int failedCount(List<AllureFile> files) {
        return Math.toIntExact(files.stream()
                .filter(file -> !"passed".equalsIgnoreCase(file.status()))
                .count());
    }

    private static String concise(String value) {
        String normalized = value == null ? "" : value.replaceAll("\\s+", " ").trim();
        return normalized.substring(0, Math.min(2_000, normalized.length()));
    }

    @FunctionalInterface
    interface ProcessExecutor {
        ProcessResult run(List<String> command, Path directory, Duration timeout);
    }

    record ProcessResult(int exitCode, boolean timedOut, String output) {
        boolean successful() {
            return !timedOut && exitCode == 0;
        }
    }

    private record AllureFile(Path path, long size, long modified, String status) {
    }

    private record AllureSnapshot(List<AllureFile> files) {
        List<AllureFile> changedSince(AllureSnapshot before) {
            Set<AllureFile> previous = new HashSet<>(before.files());
            return files.stream().filter(file -> !previous.contains(file)).toList();
        }
    }

    /**
     * Nullable-parameter MCP entry point for {@link #runFailedTest(String, List, String, int, boolean, boolean, List, boolean, boolean, boolean, boolean, String, String)}.
     *
     * @param repositoryRoot workspace repository root
     * @param testCommand failing test command
     * @param outputDirectory report output directory
     * @param maxAttempts maximum heal attempts
     * @param includeScreenshots whether to include screenshots
     * @param includePageSnapshots whether to include page snapshots
     * @param allowedSourcePaths allowlisted editable paths
     * @param networkValidationApproved explicit network approval
     * @param useConfiguredAi whether to use configured AI
     * @param allowLocalAi local AI consent
     * @param allowRemoteAi remote AI consent
     * @param driverVariableName Java driver variable name
     * @param backend codegen target
     * @return healer run result
     */
    @Tool(name = "healer_run_failed_test", description = "reruns a failing SHAFT test across web, playwright, android, ios, desktop, api, or db and returns evidence-backed fixes")
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpHealerRunResult runFailedTest(
            @ToolParam(required = false) @Nullable String repositoryRoot,
            List<String> testCommand,
            @ToolParam(required = false) @Nullable String outputDirectory,
            @ToolParam(required = false) @Nullable Integer maxAttempts,
            @ToolParam(required = false) @Nullable Boolean includeScreenshots,
            @ToolParam(required = false) @Nullable Boolean includePageSnapshots,
            @ToolParam(required = false) @Nullable List<String> allowedSourcePaths,
            @ToolParam(required = false) @Nullable Boolean networkValidationApproved,
            @ToolParam(required = false) @Nullable Boolean useConfiguredAi,
            @ToolParam(required = false) @Nullable Boolean allowLocalAi,
            @ToolParam(required = false) @Nullable Boolean allowRemoteAi,
            @ToolParam(required = false) @Nullable String driverVariableName,
            @ToolParam(required = false) @Nullable String backend) {
        return runFailedTest(java.util.Objects.requireNonNullElse(repositoryRoot, "."), testCommand, orEmpty(outputDirectory),
                orInt(maxAttempts, 2), Boolean.TRUE.equals(includeScreenshots), Boolean.TRUE.equals(includePageSnapshots),
                orList(allowedSourcePaths), Boolean.TRUE.equals(networkValidationApproved),
                Boolean.TRUE.equals(useConfiguredAi), Boolean.TRUE.equals(allowLocalAi),
                Boolean.TRUE.equals(allowRemoteAi), orDriver(driverVariableName), backend);
    }

    /**
     * Nullable-parameter MCP entry point for {@link #verifyFocused(String, List, boolean)}.
     *
     * @param repositoryRoot workspace repository root
     * @param command verification command tokens
     * @param networkValidationApproved explicit network approval
     * @return verification result
     */
    @Tool(name = "verify_run_focused", description = "runs guarded Maven or Gradle compile, test, check, or verify in the workspace (supporting --headed and --online) and returns a bounded pass/fail summary")
    public McpVerificationResult verifyFocused(
            @ToolParam(required = false) @Nullable String repositoryRoot,
            List<String> command,
            @ToolParam(required = false) @Nullable Boolean networkValidationApproved) {
        return verifyFocused(repositoryRoot, command, Boolean.TRUE.equals(networkValidationApproved));
    }

    private static String orEmpty(@Nullable String v) { return java.util.Objects.requireNonNullElse(v, ""); }
    private static int orInt(@Nullable Integer v, int d) { return java.util.Objects.requireNonNullElse(v, d); }
    private static <T> List<T> orList(@Nullable List<T> v) { return v == null ? List.of() : v; }
    private static String orDriver(@Nullable String v) { return (v == null || v.isBlank()) ? "driver" : v; }
}
