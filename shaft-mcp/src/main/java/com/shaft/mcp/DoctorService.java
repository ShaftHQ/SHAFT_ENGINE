package com.shaft.mcp;








import java.util.regex.Pattern;
import java.util.function.Predicate;
import java.util.function.Function;
import java.util.Map;
import java.util.Locale;
import java.util.ArrayList;
import com.shaft.doctor.DoctorAiAnalysisRequest;
import com.shaft.doctor.DoctorAnalysisRequest;
import com.shaft.doctor.DoctorAnalyzer;
import com.shaft.doctor.label.ConfirmedCauseLabelStore;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.DoctorAnalysisResult;
import com.shaft.doctor.model.DoctorAnalysisSummary;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.repair.DoctorRepairAiRequest;
import com.shaft.doctor.repair.DoctorRepairAiService;
import com.shaft.doctor.repair.DoctorRepairPatchResult;
import com.shaft.doctor.repair.DoctorRepairProposalResult;
import com.shaft.doctor.repair.DoctorRepairPublicationRequest;
import com.shaft.doctor.repair.DoctorRepairRequest;
import com.shaft.doctor.repair.DoctorRepairService;
import com.shaft.doctor.repair.HealingLocatorProposal;
import com.shaft.doctor.repair.HealingLocatorProposalRequest;
import com.shaft.doctor.repair.HealingLocatorProposalService;
import com.shaft.doctor.repair.RepairPublicationResult;
import com.shaft.ai.local.ManagedLocalAiService;
import com.shaft.ai.local.ManagedLocalAiSnapshot;
import com.shaft.pilot.ai.ApprovalPolicy;
import com.shaft.pilot.ai.EvidenceCategory;
import com.shaft.pilot.config.PilotConfiguration;
import tools.jackson.core.JacksonException;
import tools.jackson.databind.ObjectMapper;
import com.shaft.capture.generate.CaptureGenerator.CodegenBackend;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.EnumSet;
import java.util.Objects;
import java.util.function.Supplier;

/**
 * MCP adapter for deterministic SHAFT Doctor analysis with optional configured provider advisory.
 */
@Service
public class DoctorService {
    private static final ObjectMapper JSON = new ObjectMapper();
    private final McpWorkspacePolicy workspacePolicy;
    private final McpDoctorRemediationService remediationService;
    private final Supplier<ManagedLocalAiSnapshot> managedLocalAiStatus;
    private final Function<String, @Nullable String> envReader;
    private final Predicate<String> binProbe;

    /** Creates the default local MCP Doctor service. */
    public DoctorService() {
        this(McpWorkspacePolicy.current(), new McpDoctorRemediationService(),
                () -> new ManagedLocalAiService().inspect(), System::getenv, DoctorService::onPath);
    }

    DoctorService(McpWorkspacePolicy workspacePolicy, McpDoctorRemediationService remediationService) {
        this(workspacePolicy, remediationService, () -> new ManagedLocalAiService().inspect(), System::getenv, DoctorService::onPath);
    }

    DoctorService(McpWorkspacePolicy workspacePolicy, McpDoctorRemediationService remediationService,
                  Supplier<ManagedLocalAiSnapshot> managedLocalAiStatus) {
        this(workspacePolicy, remediationService, managedLocalAiStatus, System::getenv, DoctorService::onPath);
    }

    DoctorService(McpWorkspacePolicy workspacePolicy, McpDoctorRemediationService remediationService,
                  Supplier<ManagedLocalAiSnapshot> managedLocalAiStatus,
                  Function<String, @Nullable String> envReader, Predicate<String> binProbe) {
        this.workspacePolicy = workspacePolicy;
        this.remediationService = remediationService;
        this.managedLocalAiStatus = Objects.requireNonNull(managedLocalAiStatus, "managedLocalAiStatus");
        this.envReader = Objects.requireNonNull(envReader, "envReader");
        this.binProbe = Objects.requireNonNull(binProbe, "binProbe");
    }

    /**
     * Returns the effective, credential-free managed local AI lifecycle status without provisioning or inference.
     *
     * @return a privacy-safe projection of the shared lifecycle snapshot
     */
    @Tool(name = "doctor_managed_local_ai_status", description = "returns read-only managed local AI configuration, eligibility, cache health, runtime and model diagnostics")
    public McpManagedLocalAiStatus managedLocalAiStatus() {
        return McpManagedLocalAiStatus.from(
                Objects.requireNonNull(managedLocalAiStatus.get(), "managed local AI status"));
    }

    /** Runs 6-surface preflight diagnostics across JDK/AppCDS, Web/Playwright, Mobile, JDBC, Desktop, and AI. */
    @Tool(name = "doctor_env_preflight", description = "runs 6-surface preflight diagnostics across JDK/AppCDS, Web/Playwright, Android/iOS emulators, JDBC, Desktop A11y/Xvfb, and Allure CLI")
    public Map<String, Object> envPreflight(
            @ToolParam(required = false, description = "surface filter: all (default), web, mobile, db, desktop, ai") @Nullable String surface) {
        String filter = surface == null || surface.isBlank() ? "all" : surface.trim().toLowerCase(Locale.ROOT);
        List<Map<String, Object>> checks = new ArrayList<>();
        if (matchesSurface(filter, "web", "jdk")) {
            appendWebAndJdkChecks(checks);
        }
        if (matchesSurface(filter, "mobile")) {
            appendMobileCheck(checks);
        }
        if (matchesSurface(filter, "db")) {
            appendDbCheck(checks);
        }
        if (matchesSurface(filter, "desktop")) {
            appendDesktopCheck(checks);
        }
        if (matchesSurface(filter, "ai")) {
            appendAiCheck(checks);
        }
        return Map.of("surface", filter, "checkCount", checks.size(), "checks", checks);
    }

    private static boolean matchesSurface(String filter, String... names) {
        if ("all".equals(filter)) {
            return true;
        }
        for (String name : names) {
            if (name.equals(filter)) {
                return true;
            }
        }
        return false;
    }

    private void appendWebAndJdkChecks(List<Map<String, Object>> checks) {
        int javaMajor = Runtime.version().feature();
        Path appCdsDir = Path.of(System.getProperty("user.home"), ".shaft", "cache", "appcds");
        checks.add(Map.of(
                "surface", "jdk-appcds",
                "status", javaMajor >= 25 ? "PASS" : "WARN",
                "detail", "Java " + javaMajor + ", appcdsDirExists=" + Files.isDirectory(appCdsDir),
                "fixCommand", "python3 scripts/mcp/install_shaft_agentic_tools.py --regenerate-appcds"));
        boolean sel = classPresent("org.openqa.selenium.WebDriver");
        boolean pw = classPresent("com.microsoft.playwright.Playwright");
        boolean npx = binProbe.test("npx") || binProbe.test("playwright") || hasPwCache();
        boolean browsers = anyBin("google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "firefox", "msedge") || hasPwCache();
        boolean allure = binProbe.test("allure");
        String st = (!sel && !pw) ? "FAIL" : (sel && pw && npx && browsers && allure ? "PASS" : "WARN");
        checks.add(Map.of(
                "surface", "web-playwright",
                "status", st,
                "detail", "selenium=" + sel + ", playwright=" + pw + ", npxOrPw=" + npx + ", browsers=" + browsers + ", allure=" + allure,
                "fixCommand", "npx playwright install chromium && shaft-cli setup verify --profile REPORTING"));
    }

    private void appendMobileCheck(List<Map<String, Object>> checks) {
        String ah = envReader.apply("ANDROID_HOME");
        String sr = envReader.apply("ANDROID_SDK_ROOT");
        boolean ok = nonBlank(ah) || nonBlank(sr) || binProbe.test("adb");
        checks.add(Map.of(
                "surface", "mobile",
                "status", ok ? "PASS" : "WARN",
                "detail", "ANDROID_HOME=" + (nonBlank(ah) ? "set" : "unset") + ", ANDROID_SDK_ROOT=" + (nonBlank(sr) ? "set" : "unset")
                        + ", memoryWarnings=" + McpEmulatorMemoryProbe.currentWarnings().size(),
                "fixCommand", "shaft-cli mobile emulator-list"));
    }

    private static void appendDbCheck(List<Map<String, Object>> checks) {
        boolean pgPresent = classPresent("org.postgresql.Driver");
        boolean mysqlPresent = classPresent("com.mysql.cj.jdbc.Driver");
        boolean sqlitePresent = classPresent("org.sqlite.JDBC");
        checks.add(Map.of(
                "surface", "db",
                "status", (pgPresent || mysqlPresent || sqlitePresent) ? "PASS" : "WARN",
                "detail", "JDBC drivers postgres=" + pgPresent + ", mysql=" + mysqlPresent + ", sqlite=" + sqlitePresent,
                "fixCommand", "Add required JDBC driver dependency or pass explicit jdbcUrl"));
    }

    private void appendDesktopCheck(List<Map<String, Object>> checks) {
        String os = System.getProperty("os.name", "");
        boolean linux = os.toLowerCase(Locale.ROOT).contains("linux");
        boolean disp = nonBlank(envReader.apply("DISPLAY")) || nonBlank(envReader.apply("WAYLAND_DISPLAY"));
        boolean xvfb = binProbe.test("xvfb-run") || binProbe.test("Xvfb");
        boolean headless = java.awt.GraphicsEnvironment.isHeadless();
        String st = linux ? (disp ? "PASS" : (xvfb ? "WARN" : "FAIL")) : (!headless ? "PASS" : "WARN");
        checks.add(Map.of(
                "surface", "desktop",
                "status", st,
                "detail", "OS=" + os + ", display=" + disp + ", xvfb=" + xvfb + ", headlessEnv=" + headless,
                "fixCommand", "shaft-cli desktop start executionMode=HEADLESS"));
    }

    private boolean anyBin(String... names) {
        for (String n : names) {
            if (binProbe.test(n)) {
                return true;
            }
        }
        return false;
    }

    private boolean hasPwCache() {
        String custom = envReader.apply("PLAYWRIGHT_BROWSERS_PATH");
        if (nonBlank(custom) && Files.isDirectory(Path.of(custom.trim()))) {
            return true;
        }
        String h = System.getProperty("user.home", "");
        return !h.isBlank() && (Files.isDirectory(Path.of(h, ".cache", "ms-playwright"))
                || Files.isDirectory(Path.of(h, "Library", "Caches", "ms-playwright"))
                || Files.isDirectory(Path.of(h, "AppData", "Local", "ms-playwright")));
    }

    private static boolean nonBlank(@Nullable String v) { return v != null && !v.isBlank(); }

    static boolean onPath(String bin) {
        boolean win = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        return resolveExecutableInPath(win, bin, System.getenv("PATH")) != null;
    }

    static @Nullable Path resolveExecutableInPath(boolean windows, @Nullable String bin, @Nullable String pathEnv) {
        if (bin == null || bin.isBlank() || pathEnv == null || pathEnv.isBlank()) {
            return null;
        }
        String separator = windows ? ";" : ":";
        List<String> exts = windows ? List.of(".exe", ".cmd", ".bat", "") : List.of("");
        for (String dir : pathEnv.split(Pattern.quote(separator), -1)) {
            String trimmedDir = stripQuotes(dir.trim());
            if (!trimmedDir.isEmpty()) {
                for (String ext : exts) {
                    Path candidate = safeResolve(trimmedDir, bin + ext);
                    if (candidate != null && Files.isRegularFile(candidate) && (windows || Files.isExecutable(candidate))) {
                        return candidate;
                    }
                }
            }
        }
        return null;
    }

    private static String stripQuotes(String value) {
        if (value.length() >= 2 && value.startsWith("\"") && value.endsWith("\"")) {
            return value.substring(1, value.length() - 1).trim();
        }
        return value;
    }

    private static @Nullable Path safeResolve(String dir, String fileName) {
        try {
            return Path.of(dir, fileName);
        } catch (java.nio.file.InvalidPathException ignored) {
            return null;
        }
    }

    private void appendAiCheck(List<Map<String, Object>> checks) {
        var ai = managedLocalAiStatus();
        checks.add(Map.of(
                "surface", "ai",
                "status", ai.enabled() ? "PASS" : "INFO",
                "detail", "enabled=" + ai.enabled() + ", state=" + ai.state() + ", eligibleModels=" + ai.eligibleModels(),
                "fixCommand", "shaft-cli doctor local-ai-status"));
    }

    private static boolean classPresent(String name) {
        try {
            Class.forName(name, false, DoctorService.class.getClassLoader());
            return true;
        } catch (ClassNotFoundException ignored) {
            return false;
        }
    }

    /**
     * Analyzes failed Allure evidence and returns deterministic remediation plus optional AI advisory snippets.
     *
     * @param allureResultPaths Allure result directories or files inside the MCP workspace
     * @param historicalBundlePaths optional older Doctor bundles inside the MCP workspace
     * @param outputDirectory output directory inside the MCP workspace
     * @param includeScreenshots explicit approval to retain local screenshot evidence
     * @param includePageSnapshots explicit approval to retain local page-snapshot evidence
     * @param minimumAllureResults minimum populated Allure result count
     * @param repositoryRoot optional repository root inside the MCP workspace
     * @param allowedSourcePaths optional repository-relative source paths approved for AI SOURCE evidence
     * @param useAi whether to request optional provider snippet fallback
     * @param allowLocalAi local provider consent for this request
     * @param allowRemoteAi remote provider consent for this request
     * @param driverVariableName Java driver variable name used in snippets
     * @param backend optional codegen target ("web" default | "playwright")
     * @return deterministic diagnosis, action records, code blocks, report paths, and provider metadata
     */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    @Tool(name = "doctor_analyze_failed_allure", description = "analyzes failed Allure evidence into actions and copy-paste fixes; empty paths use the newest workspace evidence; backend web or playwright")
    public McpAnalysisReport analyzeFailedAllure(
            @ToolParam(required = false) @Nullable List<String> allureResultPaths,
            @ToolParam(required = false) @Nullable List<String> historicalBundlePaths,
            @ToolParam(required = false) @Nullable String outputDirectory,
            @ToolParam(required = false) @Nullable Boolean includeScreenshots,
            @ToolParam(required = false) @Nullable Boolean includePageSnapshots,
            @ToolParam(required = false) @Nullable Integer minimumAllureResults,
            @ToolParam(required = false) @Nullable String repositoryRoot,
            @ToolParam(required = false) @Nullable List<String> allowedSourcePaths,
            @ToolParam(required = false) @Nullable Boolean useAi,
            @ToolParam(required = false) @Nullable Boolean allowLocalAi,
            @ToolParam(required = false) @Nullable Boolean allowRemoteAi,
            @ToolParam(required = false) @Nullable String driverVariableName,
            @ToolParam(required = false) @Nullable String backend) {
        return analyzeFailedAllure(orList(allureResultPaths), orList(historicalBundlePaths), orEmpty(outputDirectory),
                Boolean.TRUE.equals(includeScreenshots), Boolean.TRUE.equals(includePageSnapshots),
                orInt(minimumAllureResults, 1), repositoryRoot, orList(allowedSourcePaths),
                Boolean.TRUE.equals(useAi), Boolean.TRUE.equals(allowLocalAi), Boolean.TRUE.equals(allowRemoteAi),
                orDriver(driverVariableName), backend);
    }

    /** Java-caller primitive overload for {@link #analyzeFailedAllure}. */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpAnalysisReport analyzeFailedAllure(
            List<String> allureResultPaths, List<String> historicalBundlePaths, String outputDirectory,
            boolean includeScreenshots, boolean includePageSnapshots, int minimumAllureResults,
            @Nullable String repositoryRoot, List<String> allowedSourcePaths,
            boolean useAi, boolean allowLocalAi, boolean allowRemoteAi,
            String driverVariableName, @Nullable String backend) {
        Path repository = repositoryRoot == null || repositoryRoot.isBlank()
                ? null
                : workspacePolicy.existing(repositoryRoot, "Repository root");
        List<String> sourceAllowlist = repository == null
                ? List.of()
                : workspacePolicy.sourceAllowlist(repository, allowedSourcePaths);
        DoctorAnalysisRequest request = new DoctorAnalysisRequest(
                effectiveAllureResultPaths(allureResultPaths),
                workspacePolicy.existingList(historicalBundlePaths, "Historical Doctor bundle path"),
                List.of(workspacePolicy.root()),
                outputDirectory == null || outputDirectory.isBlank()
                        ? workspacePolicy.output("target/shaft-doctor", "Doctor output directory")
                        : workspacePolicy.output(outputDirectory, "Doctor output directory"),
                includeScreenshots,
                includePageSnapshots,
                minimumAllureResults <= 0 ? 1 : minimumAllureResults,
                DoctorAnalysisRequest.DEFAULT_MAX_ITEM_BYTES,
                DoctorAnalysisRequest.DEFAULT_MAX_BUNDLE_BYTES,
                true);
        DoctorAnalysisResult result = new DoctorAnalyzer().analyze(request);
        McpAnalysisReport report = isPlaywrightBackend(backend)
                ? remediationService.build(
                        result,
                        repository,
                        sourceAllowlist,
                        useAi,
                        approvalPolicy(allowLocalAi || useAi, allowRemoteAi || useAi, !sourceAllowlist.isEmpty()),
                        driverVariableName,
                        CodegenBackend.PLAYWRIGHT)
                : remediationService.build(
                        result,
                        repository,
                        sourceAllowlist,
                        useAi,
                        approvalPolicy(allowLocalAi || useAi, allowRemoteAi || useAi, !sourceAllowlist.isEmpty()),
                        driverVariableName);
        return enrichWithNoiseCollapsedFirstError(report);
    }

    private static McpAnalysisReport enrichWithNoiseCollapsedFirstError(McpAnalysisReport report) {
        String first = firstRealError(report.summary());
        if (first.isBlank()) {
            return report;
        }
        List<String> warnings = new ArrayList<>(report.warnings());
        String marker = "FIRST_ERROR: " + first;
        if (!warnings.contains(marker)) {
            warnings.add(0, marker);
        }
        return new McpAnalysisReport(
                report.schemaVersion(),
                report.status(),
                report.bundleId(),
                report.primaryCause(),
                report.confidence(),
                report.summary(),
                report.diagnosis(),
                report.actions(),
                report.codeBlocks(),
                report.providerFallback(),
                report.bundlePath(),
                report.jsonReportPath(),
                report.markdownReportPath(),
                List.copyOf(warnings));
    }

    /**
     * Extracts the first non-noise Exception/Assertion error line from verbose triage output (#8339).
     *
     * @param log raw failure summary or log text
     * @return first meaningful error line, or empty string
     */
    public static String firstRealError(@Nullable String log) {
        if (log == null || log.isBlank()) {
            return "";
        }
        for (String line : log.split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || isNoiseLine(trimmed)) {
                continue;
            }
            if (trimmed.contains("Exception") || trimmed.contains("Error")
                    || trimmed.contains("Failure") || trimmed.contains("expected:")
                    || trimmed.contains("but was:")) {
                return trimmed;
            }
        }
        return "";
    }

    /**
     * Collapses SLF4J/Maven noise lines to surface primary root-cause failure lines (#8339).
     *
     * @param log raw failure summary or log text
     * @param maxLines maximum kept lines
     * @return bounded list of meaningful failure lines
     */
    public static List<String> collapseFailureNoise(@Nullable String log, int maxLines) {
        List<String> kept = new ArrayList<>();
        if (log == null || log.isBlank()) {
            return kept;
        }
        String first = firstRealError(log);
        if (!first.isBlank()) {
            kept.add("FIRST_ERROR: " + first);
        }
        int limit = Math.max(1, maxLines);
        for (String line : log.split("\\R", -1)) {
            if (kept.size() >= limit) {
                break;
            }
            String trimmed = line.trim();
            if (!trimmed.isEmpty() && !isNoiseLine(trimmed) && !kept.contains(trimmed)) {
                kept.add(trimmed);
            }
        }
        return List.copyOf(kept);
    }

    private static boolean isNoiseLine(String line) {
        String lower = line.toLowerCase(Locale.ROOT);
        return lower.contains("slf4j") || lower.contains("downloading from")
                || lower.contains("progress (") || lower.startsWith("[info]") || lower.startsWith("[debug]");
    }

    /**
     * Resolves whether a codegen backend override string requests the Playwright engine (design doc
     * Decision 2 absorption of the {@code playwright_doctor_*}/{@code playwright_healer_*} twins).
     *
     * @param backend explicit override ("web"/"playwright"), or blank for the web default
     * @return true when the caller requested the Playwright engine
     */
    static boolean isPlaywrightBackend(@Nullable String backend) {
        return backend != null && backend.trim().equalsIgnoreCase("playwright");
    }

    /**
     * Users rarely know where Allure wrote its results; an empty request must analyze the most
     * recent results in the workspace instead of failing. Discovery is bounded (depth and heavy
     * directories) so it stays cheap even in large projects.
     */
    private List<Path> effectiveAllureResultPaths(List<String> allureResultPaths) {
        if (allureResultPaths != null && !allureResultPaths.isEmpty()) {
            return workspacePolicy.existingList(allureResultPaths, "Allure result path");
        }
        Path latest = McpAllureResultsLocator.latestEvidence(workspacePolicy.root()).orElse(null);
        if (latest == null) {
            throw new IllegalArgumentException("No Allure results were found in this workspace ("
                    + workspacePolicy.root() + "). Run the failing test with SHAFT reporting enabled first, "
                    + "or pass allureResultPaths explicitly.");
        }
        return List.of(latest);
    }

    /** Builds a consolidated Allure HTML report from one or more allure-results directories (#8369). */
    @Tool(name = "allure_generate_report", description = "generates an Allure HTML report from allure-results directories and returns report path plus summary")
    public Map<String, Object> generateAllureReport(
            @ToolParam(required = false, description = "allure-results directories; empty uses latest in workspace") @Nullable List<String> allureResultPaths,
            @ToolParam(required = false, description = "optional destination directory for the generated report") @Nullable String outputDirectory,
            @ToolParam(required = false, description = "generate single-file HTML report (default true)") @Nullable Boolean singleFile) {
        List<Path> dirs = resolveAllureResultDirectories(allureResultPaths);
        Path outDir = (outputDirectory == null || outputDirectory.isBlank())
                ? null
                : workspacePolicy.output(outputDirectory, "Allure report output directory");
        return McpAllureEvidenceHelper.generateReport(dirs, outDir, singleFile == null || singleFile);
    }

    /** Inspects Allure step trees and step-level attachment paths without scraping HTML (#8369). */
    @Tool(name = "allure_inspect_evidence", description = "inspects Allure test step trees and attachment paths (screenshots, assertion-evidence.html) without scraping HTML")
    public McpAllureEvidenceHelper.AllureEvidenceSummary inspectAllureEvidence(
            @ToolParam(required = false, description = "allure-results directory; blank uses latest in workspace") @Nullable String allureResultsPath,
            @ToolParam(required = false, description = "optional test name/fullName substring filter") @Nullable String testNameFilter,
            @ToolParam(required = false, description = "optional status filter: passed, failed, broken, skipped") @Nullable String statusFilter,
            @ToolParam(required = false, description = "optional attachment name/source substring filter") @Nullable String attachmentPattern) {
        Path resultsDir = (allureResultsPath == null || allureResultsPath.isBlank())
                ? resolveAllureResultDirectories(null).getFirst()
                : workspacePolicy.existing(allureResultsPath, "Allure results directory");
        return McpAllureEvidenceHelper.inspectResults(resultsDir, testNameFilter, statusFilter, attachmentPattern);
    }

    private List<Path> resolveAllureResultDirectories(@Nullable List<String> allureResultPaths) {
        if (allureResultPaths != null && !allureResultPaths.isEmpty()) {
            return workspacePolicy.existingList(allureResultPaths, "Allure results directory");
        }
        Path latest = McpAllureResultsLocator.latest(workspacePolicy.root());
        if (latest == null) {
            throw new IllegalArgumentException("No populated allure-results directory was found in workspace ("
                    + workspacePolicy.root() + "). Run tests or pass allureResultPaths/allureResultsPath explicitly.");
        }
        return List.of(latest);
    }

    /** Confirms or suggests a persisted Doctor defect label keyed by historical signature
     * (issue #5971 / S3-05). Local gitignored workspace store; no cloud ML. Evidence paths
     * are redacted and never written. Override replaces the stored label.
     *
     * @param action {@code confirm} to persist, {@code suggest} to look up
     * @param signature Doctor historical-signature / clusterFingerprint key
     * @param causeCategory PRODUCT/TEST/ENVIRONMENT/LOCATOR/TIMING (confirm)
     * @param evidencePath optional evidence path — ignored/redacted, never stored
     * @return confirm or suggest projection
     */
    @Tool(name = "doctor_cause_label", description = "confirms or suggests a persisted Doctor defect label for a signature; the store is local, and evidence paths are redacted")
    public McpCauseLabelResult causeLabel(
            String action,
            String signature,
            @ToolParam(required = false) @Nullable String causeCategory,
            @ToolParam(required = false) @Nullable String evidencePath) {
        Path workspace = workspacePolicy.root();
        String normalizedAction = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        if ("suggest".equals(normalizedAction)) {
            return McpCauseLabelResult.fromSuggest(
                    ConfirmedCauseLabelStore.suggest(workspace, signature));
        }
        if ("confirm".equals(normalizedAction)) {
            return McpCauseLabelResult.fromConfirm(
                    ConfirmedCauseLabelStore.confirm(
                            workspace,
                            signature,
                            causeCategory == null ? "" : causeCategory,
                            evidencePath == null ? "" : evidencePath));
        }
        return new McpCauseLabelResult(
                McpCauseLabelResult.CURRENT_SCHEMA_VERSION,
                normalizedAction.isBlank() ? "unknown" : normalizedAction,
                "error",
                "action must be confirm or suggest.",
                signature == null ? "" : signature.trim(),
                com.shaft.doctor.model.CauseCategory.UNKNOWN,
                "",
                false,
                false,
                ConfirmedCauseLabelStore.storePath(workspace).toString(),
                List.of());
    }

    /**
     * Rebuilds MCP remediation actions and code blocks from an existing Doctor JSON report.
     *
     * @param jsonReportPath Doctor JSON report path inside the MCP workspace
     * @param repositoryRoot optional repository root inside the MCP workspace
     * @param allowedSourcePaths optional repository-relative source paths approved for AI SOURCE evidence
     * @param useAi whether to request optional provider snippet fallback
     * @param allowLocalAi local provider consent for this request
     * @param allowRemoteAi remote provider consent for this request
     * @param driverVariableName Java driver variable name used in snippets
     * @param backend optional codegen target ("web" default | "playwright"); absorbs playwright_doctor_suggest_fix
     * @return deterministic diagnosis, action records, code blocks, report paths, and provider metadata
     */
    @Tool(name = "doctor_suggest_fix", description = "returns copy-paste remediation blocks from an existing Doctor report; backend web or playwright selects the snippet engine")
    public McpAnalysisReport suggestFix(
            String jsonReportPath,
            @ToolParam(required = false) @Nullable String repositoryRoot,
            @ToolParam(required = false) @Nullable List<String> allowedSourcePaths,
            @ToolParam(required = false) @Nullable Boolean useAi,
            @ToolParam(required = false) @Nullable Boolean allowLocalAi,
            @ToolParam(required = false) @Nullable Boolean allowRemoteAi,
            @ToolParam(required = false) @Nullable String driverVariableName,
            @ToolParam(required = false) @Nullable String backend) {
        return suggestFix(jsonReportPath, repositoryRoot, orList(allowedSourcePaths),
                Boolean.TRUE.equals(useAi), Boolean.TRUE.equals(allowLocalAi), Boolean.TRUE.equals(allowRemoteAi),
                orDriver(driverVariableName), backend);
    }

    /** Java-caller primitive overload for {@link #suggestFix}. */
    public McpAnalysisReport suggestFix(
            String jsonReportPath, @Nullable String repositoryRoot, List<String> allowedSourcePaths,
            boolean useAi, boolean allowLocalAi, boolean allowRemoteAi,
            String driverVariableName, @Nullable String backend) {
        Path report = workspacePolicy.existing(jsonReportPath, "Doctor JSON report");
        Path repository = repositoryRoot == null || repositoryRoot.isBlank()
                ? null
                : workspacePolicy.existing(repositoryRoot, "Repository root");
        List<String> sourceAllowlist = repository == null
                ? List.of()
                : workspacePolicy.sourceAllowlist(repository, allowedSourcePaths);
        DoctorAnalysisResult result = readReport(report);
        return isPlaywrightBackend(backend)
                ? remediationService.build(
                        result,
                        repository,
                        sourceAllowlist,
                        useAi,
                        approvalPolicy(allowLocalAi || useAi, allowRemoteAi || useAi, !sourceAllowlist.isEmpty()),
                        driverVariableName,
                        CodegenBackend.PLAYWRIGHT)
                : remediationService.build(
                        result,
                        repository,
                        sourceAllowlist,
                        useAi,
                        approvalPolicy(allowLocalAi || useAi, allowRemoteAi || useAi, !sourceAllowlist.isEmpty()),
                        driverVariableName);
    }

    /**
     * Analyzes explicitly allowed local evidence and optionally appends a configured provider advisory.
     *
     * @param inputPaths explicit evidence files or directories
     * @param historicalBundlePaths optional older Doctor bundle files
     * @param allowedRoots roots that all readable inputs must remain within
     * @param outputDirectory report destination inside an allowed root
     * @param includeScreenshots explicit screenshot retention approval
     * @param includePageSnapshots explicit page-source or snapshot retention approval
     * @param minimumAllureResults minimum valid Allure result count expected
     * @return deterministic diagnosis and local report paths
     */
    public DoctorAnalysisSummary analyze(
            List<String> inputPaths,
            List<String> historicalBundlePaths,
            List<String> allowedRoots,
            String outputDirectory,
            boolean includeScreenshots,
            boolean includePageSnapshots,
            int minimumAllureResults) {
        List<Path> inputs = paths(inputPaths);
        List<Path> history = paths(historicalBundlePaths);
        List<Path> roots = paths(allowedRoots);
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? Path.of("target", "shaft-doctor")
                : Path.of(outputDirectory);
        DoctorAnalysisRequest request = new DoctorAnalysisRequest(
                inputs,
                history,
                roots,
                output,
                includeScreenshots,
                includePageSnapshots,
                minimumAllureResults <= 0 ? 1 : minimumAllureResults,
                DoctorAnalysisRequest.DEFAULT_MAX_ITEM_BYTES,
                DoctorAnalysisRequest.DEFAULT_MAX_BUNDLE_BYTES,
                true);
        DoctorAnalyzer analyzer = new DoctorAnalyzer();
        DoctorAnalysisResult result;
        PilotConfiguration configuration = currentConfiguration();
        if (configuration != null && configuration.enabled()) {
            result = analyzer.analyzeWithAi(
                    request,
                    DoctorAiAnalysisRequest.defaults(configuration.approvalPolicy()))
                    .deterministic();
        } else {
            result = analyzer.analyze(request);
        }
        return DoctorAnalysisSummary.from(result);
    }

    /**
     * Creates a repair proposal in an isolated worktree without writing to GitHub.
     *
     * @param repositoryRoot approved Git repository root
     * @param baseSha exact approved base commit
     * @param diagnosisPath Doctor diagnosis or combined report JSON
     * @param evidenceBundlePath optional evidence bundle
     * @param issueReference linked issue or session
     * @param allowedPaths approved repository-relative repair scope
     * @param patches reviewed structured patches
     * @param validationCommands tokenized Maven validation commands
     * @param networkValidationApproved whether Maven validation may use the network
     * @param outputDirectory proposal manifest directory
     * @param useAi whether to request an optional provider-generated patch instead
     * @return complete proposal and optional provider status
     */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    @Tool(name = "doctor_propose_fix", description = "creates and validates an isolated Git worktree repair proposal from a Doctor diagnosis without mutating the caller branch or publishing to GitHub")
    public DoctorRepairProposalResult proposeFix(
            String repositoryRoot,
            String baseSha,
            String diagnosisPath,
            @ToolParam(required = false) @Nullable String evidenceBundlePath,
            @ToolParam(required = false) @Nullable String issueReference,
            List<String> allowedPaths,
            @ToolParam(required = false) @Nullable List<DoctorRepairRequest.FilePatch> patches,
            @ToolParam(required = false) @Nullable List<List<String>> validationCommands,
            @ToolParam(required = false) @Nullable Boolean networkValidationApproved,
            @ToolParam(required = false) @Nullable String outputDirectory,
            @ToolParam(required = false) @Nullable Boolean useAi) {
        return proposeFix(repositoryRoot, baseSha, diagnosisPath, evidenceBundlePath, issueReference,
                allowedPaths, patches, validationCommands,
                Boolean.TRUE.equals(networkValidationApproved), outputDirectory, Boolean.TRUE.equals(useAi));
    }

    /** Java-caller primitive overload for {@link #proposeFix}. */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public DoctorRepairProposalResult proposeFix(
            String repositoryRoot, String baseSha, String diagnosisPath,
            @Nullable String evidenceBundlePath, @Nullable String issueReference, List<String> allowedPaths,
            @Nullable List<DoctorRepairRequest.FilePatch> patches, @Nullable List<List<String>> validationCommands,
            boolean networkValidationApproved, @Nullable String outputDirectory, boolean useAi) {
        @Nullable DoctorRepairPatchResult providerPatch = useAi
                ? generateProviderPatch(repositoryRoot, diagnosisPath, allowedPaths)
                : null;
        if (providerPatch != null && !providerPatch.successful()) {
            return new DoctorRepairProposalResult(null, providerPatch);
        }
        List<DoctorRepairRequest.FilePatch> resolvedPatches = providerPatch != null
                ? providerPatch.patches()
                : safeFilePatches(patches);
        DoctorRepairRequest request = new DoctorRepairRequest(
                Path.of(repositoryRoot),
                baseSha,
                Path.of(diagnosisPath),
                optionalPath(evidenceBundlePath),
                safeText(issueReference),
                allowedPaths,
                resolvedPatches,
                validationCommands(validationCommands),
                networkValidationApproved,
                resolveRepairOutputDirectory(outputDirectory),
                DoctorRepairRequest.DEFAULT_MAX_PATCH_BYTES,
                DoctorRepairRequest.DEFAULT_COMMAND_TIMEOUT);
        return new DoctorRepairProposalResult(
                new DoctorRepairService().propose(request), providerPatch);
    }

    private static DoctorRepairPatchResult generateProviderPatch(
            String repositoryRoot, String diagnosisPath, List<String> allowedPaths) {
        PilotConfiguration configuration = currentConfiguration();
        return new DoctorRepairAiService().generate(
                Path.of(repositoryRoot),
                readDiagnosis(Path.of(diagnosisPath)),
                allowedPaths,
                DoctorRepairAiRequest.defaults(configuration == null
                        ? ApprovalPolicy.denyAll()
                        : configuration.approvalPolicy()));
    }

    private static List<DoctorRepairRequest.FilePatch> safeFilePatches(
            @Nullable List<DoctorRepairRequest.FilePatch> patches) {
        return patches == null ? List.of() : List.copyOf(patches);
    }

    private static @Nullable Path optionalPath(@Nullable String raw) {
        return raw == null || raw.isBlank() ? null : Path.of(raw);
    }

    private static String safeText(@Nullable String raw) {
        return raw == null ? "" : raw;
    }

    private static List<DoctorRepairRequest.ValidationCommand> validationCommands(
            @Nullable List<List<String>> commands) {
        return commands == null ? List.of()
                : commands.stream().map(DoctorRepairRequest.ValidationCommand::new).toList();
    }

    private static Path resolveRepairOutputDirectory(@Nullable String outputDirectory) {
        return outputDirectory == null || outputDirectory.isBlank()
                ? Path.of("target", "shaft-doctor", "repairs")
                : Path.of(outputDirectory);
    }

    /**
     * Creates a proposal-only locator patch from a verified SHAFT Heal report.
     *
     * @param repositoryRoot approved Git repository root
     * @param healingReportPath verified SHAFT Heal report JSON
     * @param sourcePath repository-relative Java source file
     * @param sourcePatchConsent explicit proposal consent
     * @param outputDirectory proposal artifact directory
     * @return reviewable locator proposal and structured Doctor patch
     */
    @Tool(name = "doctor_propose_healed_locator", description = "maps a verified SHAFT Heal report to one reviewable locator patch without editing source or publishing")
    public HealingLocatorProposal proposeHealedLocator(
            String repositoryRoot, String healingReportPath, String sourcePath,
            @ToolParam(required = false) @Nullable Boolean sourcePatchConsent,
            @ToolParam(required = false) @Nullable String outputDirectory) {
        return proposeHealedLocator(repositoryRoot, healingReportPath, sourcePath, Boolean.TRUE.equals(sourcePatchConsent), orEmpty(outputDirectory));
    }

    /** Java-caller primitive overload for {@link #proposeHealedLocator}. */
    public HealingLocatorProposal proposeHealedLocator(String repositoryRoot, String healingReportPath, String sourcePath, boolean sourcePatchConsent, String outputDirectory) {
        Path repository = workspacePolicy.existing(repositoryRoot, "Repository root");
        Path healingReport = workspacePolicy.existing(healingReportPath, "Healing report path");
        String approvedSourcePath = workspacePolicy.sourceAllowlist(repository, List.of(sourcePath)).getFirst();
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("target/shaft-doctor/healing-proposals",
                        "Doctor healing proposal output directory")
                : workspacePolicy.output(outputDirectory, "Doctor healing proposal output directory");
        return new HealingLocatorProposalService().propose(new HealingLocatorProposalRequest(
                repository,
                healingReport,
                approvedSourcePath,
                sourcePatchConsent,
                output));
    }

    /**
     * Creates an advisory-only, unconfirmed locator patch proposal from a low-trust
     * ({@code BELOW_THRESHOLD}) SHAFT Heal report (issue #4194).
     *
     * <p>Unlike {@link #proposeHealedLocator}, this never requires a confirmed recovery -- a
     * low-confidence best candidate is exactly the signal this exists for. The resulting patch
     * only adds a review comment; it never replaces the existing locator.</p>
     *
     * @param repositoryRoot approved Git repository root
     * @param healingReportPath low-trust SHAFT Heal report JSON
     * @param sourcePath repository-relative Java source file
     * @param sourcePatchConsent explicit proposal consent
     * @param outputDirectory proposal artifact directory
     * @return reviewable advisory proposal and structured Doctor patch
     */
    @Tool(name = "doctor_propose_advisory_locator", description = "maps a low-trust SHAFT Heal report to one reviewable advisory locator comment proposal without editing, replacing, or publishing")
    public HealingLocatorProposal proposeAdvisoryLocator(
            String repositoryRoot, String healingReportPath, String sourcePath,
            @ToolParam(required = false) @Nullable Boolean sourcePatchConsent,
            @ToolParam(required = false) @Nullable String outputDirectory) {
        return proposeAdvisoryLocator(repositoryRoot, healingReportPath, sourcePath, Boolean.TRUE.equals(sourcePatchConsent), orEmpty(outputDirectory));
    }

    /** Java-caller primitive overload for {@link #proposeAdvisoryLocator}. */
    public HealingLocatorProposal proposeAdvisoryLocator(String repositoryRoot, String healingReportPath, String sourcePath, boolean sourcePatchConsent, String outputDirectory) {
        Path repository = workspacePolicy.existing(repositoryRoot, "Repository root");
        Path healingReport = workspacePolicy.existing(healingReportPath, "Healing report path");
        String approvedSourcePath = workspacePolicy.sourceAllowlist(repository, List.of(sourcePath)).getFirst();
        Path output = outputDirectory == null || outputDirectory.isBlank()
                ? workspacePolicy.output("target/shaft-doctor/healing-proposals",
                        "Doctor healing proposal output directory")
                : workspacePolicy.output(outputDirectory, "Doctor healing proposal output directory");
        return new HealingLocatorProposalService().proposeAdvisory(new HealingLocatorProposalRequest(
                repository,
                healingReport,
                approvedSourcePath,
                sourcePatchConsent,
                output));
    }

    /**
     * Publishes an approved proposal as a draft pull request only.
     *
     * @param manifestPath persisted proposal manifest
     * @param approved explicit publication approval
     * @param approvalToken exact proposal token
     * @param overrideFailedValidation explicit failed-validation override
     * @param overrideRationale required override rationale
     * @param title optional draft pull-request title
     * @return draft publication details
     */
    public RepairPublicationResult publishDraftPr(
            String manifestPath,
            boolean approved,
            String approvalToken,
            boolean overrideFailedValidation,
            String overrideRationale,
            String title) {
        return new DoctorRepairService().publishDraft(new DoctorRepairPublicationRequest(
                Path.of(manifestPath),
                approved,
                approvalToken,
                overrideFailedValidation,
                overrideRationale,
                title));
    }

    private static List<Path> paths(List<String> values) {
        return values == null ? List.of() : values.stream().map(Path::of).toList();
    }

    private static ApprovalPolicy approvalPolicy(boolean allowLocalAi, boolean allowRemoteAi, boolean sourceEvidence) {
        EnumSet<EvidenceCategory> categories = EnumSet.of(EvidenceCategory.TEXT);
        if (sourceEvidence) {
            categories.add(EvidenceCategory.SOURCE);
        }
        return new ApprovalPolicy(allowLocalAi, allowRemoteAi, categories);
    }

    private static @Nullable PilotConfiguration currentConfiguration() {
        try {
            return PilotConfiguration.current();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static Diagnosis readDiagnosis(Path path) {
        try {
            var root = JSON.readTree(Files.readString(path, StandardCharsets.UTF_8));
            return JSON.treeToValue(root.has("diagnosis") ? root.path("diagnosis") : root, Diagnosis.class);
        } catch (IOException | JacksonException exception) {
            throw new IllegalArgumentException("Doctor diagnosis could not be read.", exception);
        }
    }

    private static DoctorAnalysisResult readReport(Path path) {
        try {
            var root = JSON.readTree(Files.readString(path, StandardCharsets.UTF_8));
            EvidenceBundle bundle = JSON.treeToValue(root.path("bundle"), EvidenceBundle.class);
            Diagnosis diagnosis = JSON.treeToValue(root.path("diagnosis"), Diagnosis.class);
            Path parent = path.toAbsolutePath().normalize().getParent();
            String bundlePath = parent == null
                    ? ""
                    : parent.resolve("doctor-evidence.json").toString();
            return new DoctorAnalysisResult(
                    bundle,
                    diagnosis,
                    bundlePath,
                    path.toString(),
                    parent == null ? "" : parent.resolve("doctor-report.md").toString());
        } catch (IOException | JacksonException exception) {
            throw new IllegalArgumentException("Doctor report could not be read.", exception);
        }
    }

    private static String orEmpty(@Nullable String v) { return Objects.requireNonNullElse(v, ""); }
    private static int orInt(@Nullable Integer v, int d) { return Objects.requireNonNullElse(v, d); }
    private static <T> List<T> orList(@Nullable List<T> v) { return v == null ? List.of() : v; }
    private static String orDriver(@Nullable String v) { return (v == null || v.isBlank()) ? "driver" : v; }
}
