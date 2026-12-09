package com.shaft.tools.io.internal;

import com.shaft.cli.FileActions;
import com.shaft.driver.SHAFT;
import com.shaft.tools.internal.support.HTMLHelper;
import com.shaft.tools.internal.support.ReportHtmlTheme;
import lombok.Getter;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.text.DecimalFormat;
import java.time.Instant;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class ExecutionSummaryReport {
    private static final List<ArrayList<String>> casesDetails = new CopyOnWriteArrayList<>();
    private static final List<CaseSummaryRecord> caseRecords = new CopyOnWriteArrayList<>();
    private static final List<HealedLocatorRecord> healedLocators = new CopyOnWriteArrayList<>();
    private static final Map<String, Long> caseStartTimesMs = new ConcurrentHashMap<>();
    private static final Map<String, AtomicInteger> caseHealedCounts = new ConcurrentHashMap<>();
    private static final ThreadLocal<String> activeCaseKey = new ThreadLocal<>();
    private static final AtomicInteger passedValidations = new AtomicInteger(0);
    private static final AtomicInteger failedValidations = new AtomicInteger(0);
    private static final DateTimeFormatter FILENAME_FORMATTER = DateTimeFormatter.ofPattern("dd-MM-yyyy_HH-mm-ss-SSS").withZone(ZoneId.systemDefault());
    private static final DateTimeFormatter DATE_FORMATTER = DateTimeFormatter.ofPattern("dd/MM/yyyy").withZone(ZoneId.systemDefault());
    private static final DateTimeFormatter TIME_FORMATTER = DateTimeFormatter.ofPattern("HH:mm:ss").withZone(ZoneId.systemDefault());
    private static final ObjectMapper JSON = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT)
            .build();
    private static final Pattern EXPECTED_BUT_FOUND_PATTERN = Pattern.compile(
            "(?is)(?:expected\\s*[:<]*\\s*([^\\n\\r>]+)[>]?\\s*but\\s*(?:found|was)\\s*[:<]*\\s*([^\\n\\r>]+)[>]?)");
    private static final List<Map.Entry<String, List<String>>> CAUSE_KEYWORD_RULES = List.of(
            Map.entry("LOCATOR_NOT_FOUND", List.of("nosuchelementexception", "unable to locate", "locator")),
            Map.entry("TIMEOUT_NETWORK_5XX", List.of("timeout", "timed out", "502", "503", "504", "429", "http status:")),
            Map.entry("ASSERTION_MISMATCH", List.of("assertionerror", "expected", "validation", "assert")),
            Map.entry("DRIVER_SESSION_CRASH", List.of("nosuchsession", "sessionnotcreated", "webdriverexception", "target closed", "crash")),
            Map.entry("ENVIRONMENT_CONFIG", List.of("illegalstateexception", "configuration", "properties", "environment", "permission denied")));

    /**
     * Structured per-test telemetry rendered into Execution Summary v2 HTML, JSON, and Markdown.
     */
    public record CaseSummaryRecord(
            String tmsLink,
            String suite,
            String className,
            String methodName,
            String displayName,
            String status,
            long durationMs,
            String issue,
            String errorMessage,
            String failureHeadline,
            String expectedVsActualDiff,
            String doctorCauseCategory,
            List<String> lastActionSteps,
            String traceViewerRelPath,
            int healedLocatorsCount,
            String rerunCommand) {

        public CaseSummaryRecord {
            tmsLink = nonNull(tmsLink);
            suite = nonNull(suite);
            className = nonNull(className);
            methodName = nonNull(methodName);
            displayName = nonNull(displayName);
            status = nonNull(status);
            durationMs = Math.max(0L, durationMs);
            issue = nonNull(issue);
            errorMessage = nonNull(errorMessage);
            failureHeadline = nonNull(failureHeadline);
            expectedVsActualDiff = nonNull(expectedVsActualDiff);
            doctorCauseCategory = nonNull(doctorCauseCategory);
            lastActionSteps = lastActionSteps == null ? List.of() : List.copyOf(lastActionSteps);
            traceViewerRelPath = nonNull(traceViewerRelPath);
            healedLocatorsCount = Math.max(0, healedLocatorsCount);
            rerunCommand = nonNull(rerunCommand);
        }
    }

    /**
     * Captured self-healed locator entry surfaced for proactive test maintenance.
     */
    public record HealedLocatorRecord(
            String sourceLocation,
            String originalLocator,
            String healedLocator,
            double confidence,
            String javaPatchDiff) {

        public HealedLocatorRecord {
            sourceLocation = nonNull(sourceLocation);
            originalLocator = nonNull(originalLocator);
            healedLocator = nonNull(healedLocator);
            javaPatchDiff = nonNull(javaPatchDiff);
        }
    }

    /** Resets in-memory report telemetry between isolated executions or unit-test fixtures. */
    public static void reset() {
        casesDetails.clear();
        caseRecords.clear();
        healedLocators.clear();
        caseStartTimesMs.clear();
        caseHealedCounts.clear();
        activeCaseKey.remove();
        passedValidations.set(0);
        failedValidations.set(0);
    }

    /** Records the wall-clock start of a test method so case latency can be computed without listener API breaks. */
    public static void recordCaseStart(String className, String methodName) {
        if (className == null && methodName == null) {
            return;
        }
        String key = caseKey(className, methodName);
        caseStartTimesMs.put(key, System.currentTimeMillis());
        activeCaseKey.set(key);
    }

    /** Records a successful self-healing recovery event for inclusion in HTML/Markdown/JSON/CLI summaries. */
    public static void recordHealedLocator(String sourceLocation, String originalLocator, String healedLocator, double confidence) {
        String safeOrig = nonNull(originalLocator);
        String safeHealed = nonNull(healedLocator);
        if (safeOrig.isBlank() || safeHealed.isBlank()) {
            return;
        }
        String diff = "- By.locator: " + safeOrig + System.lineSeparator() + "+ By.locator: " + safeHealed;
        healedLocators.add(new HealedLocatorRecord(nonNull(sourceLocation), safeOrig, safeHealed, confidence, diff));
        String currentKey = activeCaseKey.get();
        if (currentKey != null && !currentKey.isBlank()) {
            caseHealedCounts.computeIfAbsent(currentKey, ignored -> new AtomicInteger(0)).incrementAndGet();
        }
    }

    /** Legacy 7-arg test case recorder retained for 100% listener and unit-test compatibility. */
    public static void casesDetailsIncrement(String tmsLink, String caseSuite, String caseName, String caseDescription, String errorMessage, String status, String issue) {
        String displayedName = (caseDescription != null && !caseDescription.isEmpty()) ? caseDescription : caseName;
        ArrayList<String> entry = new ArrayList<>();
        entry.add(tmsLink);
        entry.add(caseSuite);
        entry.add(displayedName);
        entry.add(errorMessage);
        entry.add(status);
        entry.add(issue);
        casesDetails.add(entry);

        long elapsedMs = consumeElapsedDurationMs(caseSuite, caseName);
        String normalizedStatus = normalizeStatusLabel(status);
        String redactedError = FailureTraceReporter.redactInvocationText(nonNull(errorMessage));
        String headline = firstLine(redactedError);
        String diff = extractExpectedVsActualDiff(redactedError);
        String cause = classifyFailureCategory(normalizedStatus, redactedError);
        String rerun = buildRerunCommand(caseSuite, caseName);
        int caseHealedCount = countMatchingHeals(caseSuite, caseName);

        caseRecords.add(new CaseSummaryRecord(
                nonNull(tmsLink),
                nonNull(caseSuite),
                nonNull(caseSuite),
                nonNull(caseName),
                nonNull(displayedName),
                normalizedStatus,
                elapsedMs,
                nonNull(issue),
                redactedError,
                headline,
                diff,
                cause,
                List.of(),
                "",
                caseHealedCount,
                rerun));
    }

    /** Structured v2 overload recording full forensics alongside the legacy row structure. */
    public static void casesDetailsIncrement(CaseSummaryRecord record) {
        if (record == null) {
            return;
        }
        ArrayList<String> entry = new ArrayList<>();
        entry.add(record.tmsLink());
        entry.add(record.suite());
        entry.add(record.displayName());
        entry.add(record.errorMessage());
        entry.add(toLegacyStatusWithIcon(record.status()));
        entry.add(record.issue());
        casesDetails.add(entry);
        caseRecords.add(record);
    }

    public static List<CaseSummaryRecord> getCaseRecordsSnapshot() {
        return List.copyOf(caseRecords);
    }

    public static List<HealedLocatorRecord> getHealedLocatorsSnapshot() {
        return List.copyOf(healedLocators);
    }

    public static void validationsIncrement(CheckpointStatus status) {
        if (status == CheckpointStatus.PASS) {
            passedValidations.incrementAndGet();
        } else {
            failedValidations.incrementAndGet();
        }
    }

    public static void generateExecutionSummaryReport(int passed, int failed, int skipped, long startTime, long endTime) {
        int total = passed + failed + skipped;
        List<CaseSummaryRecord> snapshot = new ArrayList<>(caseRecords);
        List<HealedLocatorRecord> healsSnapshot = new ArrayList<>(healedLocators);

        long p50Ms = percentileDurationMs(snapshot, 50);
        long p95Ms = percentileDurationMs(snapshot, 95);

        RenderedRows rendered = renderCaseRows(snapshot, healsSnapshot);
        String folderPath = SHAFT.Properties.paths.executionSummaryReport();
        var fileActionsSession = FileActions.getInstance(true);
        fileActionsSession.createFolder(folderPath);

        RunCounts counts = new RunCounts(passed, failed, skipped, startTime, endTime);
        LatencyAndCauses telemetry = new LatencyAndCauses(p50Ms, p95Ms, rendered.causes, rendered.healedCasesCount);

        String reportFileName = "ExecutionSummaryReport_" + FILENAME_FORMATTER.format(Instant.ofEpochMilli(System.currentTimeMillis())) + ".html";
        String htmlContent = createReportMessage(counts, rendered.detailsBuilder, telemetry, healsSnapshot, snapshot);

        fileActionsSession.writeToFile(folderPath, reportFileName, htmlContent);
        fileActionsSession.writeToFile(folderPath, "latest.html", htmlContent);
        fileActionsSession.writeToFile(folderPath, "execution-summary.json",
                buildSummaryJson(counts, p50Ms, p95Ms, reportFileName, snapshot, healsSnapshot));

        String mdContent = buildSummaryMarkdown(passed, failed, skipped, startTime, endTime, p50Ms, p95Ms, snapshot, healsSnapshot);
        fileActionsSession.writeToFile(folderPath, "execution-summary.md", mdContent);
        appendToGithubStepSummaryIfConfigured(mdContent);

        ReportManagerHelper.openExecutionSummaryReportAfterExecution();
        ReportManagerHelper.logExecutionSummary(String.valueOf(total), String.valueOf(passed), String.valueOf(failed), String.valueOf(skipped));
    }

    private record RenderedRows(StringBuilder detailsBuilder, Set<String> causes, long healedCasesCount) {}

    private static RenderedRows renderCaseRows(List<CaseSummaryRecord> snapshot, List<HealedLocatorRecord> healsSnapshot) {
        StringBuilder detailsBuilder = new StringBuilder();
        Set<String> causes = new LinkedHashSet<>();
        int caseId = 0;
        long healedCasesCount = 0;
        for (int i = 0; i < snapshot.size(); i++) {
            CaseSummaryRecord rec = snapshot.get(i);
            int effectiveHealed = effectiveHealedCount(rec, i, snapshot.size(), healsSnapshot.size());
            healedCasesCount += effectiveHealed > 0 ? 1 : 0;
            if (!rec.doctorCauseCategory().isBlank() && !"NONE".equals(rec.doctorCauseCategory())) {
                causes.add(rec.doctorCauseCategory());
            }
            detailsBuilder.append(formatCaseRow(++caseId, rec, effectiveHealed));
        }
        return new RenderedRows(detailsBuilder, causes, healedCasesCount);
    }

    private static int effectiveHealedCount(CaseSummaryRecord rec, int index, int totalCases, int globalHeals) {
        if (rec.healedLocatorsCount() > 0) {
            return rec.healedLocatorsCount();
        }
        return (index == 0 && totalCases == 1 && globalHeals > 0) ? globalHeals : 0;
    }

    private static String formatCaseRow(int caseId, CaseSummaryRecord rec, int effectiveHealed) {
        String rawStatusWithIcon = toLegacyStatusWithIcon(rec.status());
        String headline = rec.failureHeadline().isBlank()
                ? ""
                : "<div class=\"kpi-sub\" style=\"margin-top:4px;color:var(--shaft-fail);\">"
                        + ReportHtmlTheme.escapeHtml(truncate(rec.failureHeadline(), 160)) + "</div>";
        String titleCell = "<strong>" + ReportHtmlTheme.escapeHtml(rec.displayName()) + "</strong>" + headline;
        String issueCell = rec.issue().isBlank() ? "—" : ReportHtmlTheme.escapeHtml(rec.issue());
        return String.format(
                HTMLHelper.EXECUTION_SUMMARY_DETAILS_FORMAT.getValue(),
                caseId,
                ReportHtmlTheme.escapeHtml(rec.suite()),
                rec.durationMs(),
                ReportHtmlTheme.escapeHtml(rec.status()),
                ReportHtmlTheme.escapeHtml(rec.doctorCauseCategory()),
                effectiveHealed > 0 ? "true" : "false",
                caseId,
                ReportHtmlTheme.escapeHtml(rec.suite()),
                titleCell,
                buildForensicsDrawerHtml(rec, effectiveHealed),
                ReportHtmlTheme.escapeHtml(formatDurationMs(rec.durationMs())),
                ReportHtmlTheme.statusClass(rawStatusWithIcon),
                ReportHtmlTheme.escapeHtml(rec.status()),
                formatCauseBadge(rec.doctorCauseCategory(), effectiveHealed),
                issueCell);
    }

    private record RunCounts(int passed, int failed, int skipped, long startTime, long endTime) {}

    private record LatencyAndCauses(long p50Ms, long p95Ms, Set<String> causes, long healedCasesCount) {}

    private static String createReportMessage(RunCounts counts,
                                              StringBuilder detailsBuilder,
                                              LatencyAndCauses telemetry,
                                              List<HealedLocatorRecord> healsSnapshot,
                                              List<CaseSummaryRecord> cases) {
        int passed = counts.passed();
        int failed = counts.failed();
        int skipped = counts.skipped();
        long startTime = counts.startTime();
        long endTime = counts.endTime();
        float total = passed + failed + skipped;
        StringBuilder causeOptions = new StringBuilder();
        for (String cause : telemetry.causes()) {
            String escaped = ReportHtmlTheme.escapeHtml(cause);
            causeOptions.append("<option value=\"").append(escaped).append("\">").append(escaped).append("</option>");
        }

        String batchRerun = buildBatchRerunHtml(cases);
        String allureLinkHtml = "<a class=\"filter-pill\" href=\"../allure-report/index.html\" target=\"_blank\" rel=\"noopener\">Open Allure Report ↗</a>";
        String healedActionLabel = healsSnapshot.isEmpty()
                ? "No locator drift detected"
                : "Action recommended — apply locator patch diff";

        var report = HTMLHelper.EXECUTION_SUMMARY.getValue()
                .replace("${DATE}", DATE_FORMATTER.format(Instant.ofEpochMilli(endTime)))
                .replace("${START_TIME}", TIME_FORMATTER.format(Instant.ofEpochMilli(startTime)))
                .replace("${END_TIME}", TIME_FORMATTER.format(Instant.ofEpochMilli(endTime)))
                .replace("${TOTAL_TIME}", ReportManagerHelper.getExecutionDuration(startTime, endTime))
                .replace("${DURATION_P50}", formatDurationMs(telemetry.p50Ms()))
                .replace("${DURATION_P95}", formatDurationMs(telemetry.p95Ms()))
                .replace("${CASES_TOTAL}", String.valueOf((int) total))
                .replace("${CASES_PASSED}", String.valueOf(passed))
                .replace("${CASES_FAILED}", String.valueOf(failed))
                .replace("${CASES_SKIPPED}", String.valueOf(skipped))
                .replace("${VALIDATION_PASSED}", String.valueOf(passedValidations.get()))
                .replace("${VALIDATION_FAILED}", String.valueOf(failedValidations.get()))
                .replace("${TOTAL_ISSUES}", String.valueOf(ReportManagerHelper.getIssueCounter()))
                .replace("${NO_OPEN_ISSUES_FAILED}", String.valueOf(ReportManagerHelper.getFailedTestsWithoutOpenIssuesCounter()))
                .replace("${OPEN_ISSUES_PASSED}", String.valueOf(ReportManagerHelper.getOpenIssuesForPassedTestsCounter()))
                .replace("${OPEN_ISSUES_FAILED}", String.valueOf(ReportManagerHelper.getOpenIssuesForFailedTestsCounters()))
                .replace("${HEALED_COUNT}", String.valueOf(healsSnapshot.size()))
                .replace("${HEALED_CASE_COUNT}", String.valueOf(telemetry.healedCasesCount()))
                .replace("${HEALED_ACTION_LABEL}", healedActionLabel)
                .replace("${ALLURE_LINK_HTML}", allureLinkHtml)
                .replace("${BATCH_RERUN_HTML}", batchRerun)
                .replace("${CAUSE_OPTIONS}", causeOptions.toString())
                .replace("${PASSED_DROPDOWN_OPTION}", StatusIcon.PASSED.getValue() + Status.PASSED.name())
                .replace("${FAILED_DROPDOWN_OPTION}", StatusIcon.FAILED.getValue() + Status.FAILED.name())
                .replace("${SKIPPED_DROPDOWN_OPTION}", StatusIcon.SKIPPED.getValue() + Status.SKIPPED.name())
                .replace("${CASES_DETAILS}", detailsBuilder)
                .replace("${HEALED_LOCATORS_SECTION}", buildHealedLocatorsSectionHtml(healsSnapshot));

        if (total > 0) {
            report = report
                    .replace("${CASES_PASSED_PERCENTAGE}", new DecimalFormat("0.00").format((float) passed * 100 / total))
                    .replace("${CASES_PASSED_PERCENTAGE_PIE}", String.valueOf(passed * 100 / total))
                    .replace("${CASES_FAILED_PERCENTAGE_PIE}", String.valueOf((failed * 100 / total) + (passed * 100 / total)));
        } else {
            report = report.replace("${CASES_PASSED_PERCENTAGE}", "0.00")
                    .replace("${CASES_PASSED_PERCENTAGE_PIE}", "0")
                    .replace("${CASES_FAILED_PERCENTAGE_PIE}", "0");
        }
        int totalValidations = passedValidations.get() + failedValidations.get();
        if (totalValidations > 0) {
            report = report
                    .replace("${VALIDATION_PASSED_PERCENTAGE_PIE}", String.valueOf(passedValidations.get() * 360d / totalValidations))
                    .replace("${VALIDATION_PASSED_PERCENTAGE}", new DecimalFormat("0.00").format((float) passedValidations.get() * 100 / totalValidations))
                    .replace("${VALIDATION_TOTAL}", String.valueOf(totalValidations));
        } else {
            report = report
                    .replace("${VALIDATION_PASSED_PERCENTAGE_PIE}", "0")
                    .replace("${VALIDATION_PASSED_PERCENTAGE}", "0.00")
                    .replace("${VALIDATION_TOTAL}", "0");
        }
        return report;
    }

    private static String buildSummaryJson(RunCounts counts, long p50Ms, long p95Ms, String htmlFileName,
                                           List<CaseSummaryRecord> cases, List<HealedLocatorRecord> heals) {
        int passed = counts.passed();
        int failed = counts.failed();
        int skipped = counts.skipped();
        long startTime = counts.startTime();
        long endTime = counts.endTime();
        int total = passed + failed + skipped;
        int valPassed = passedValidations.get();
        int valFailed = failedValidations.get();
        int valTotal = valPassed + valFailed;
        double passRate = total > 0 ? Math.round((passed * 10000.0) / total) / 100.0 : 0.0;

        ObjectNode root = JSON.createObjectNode();
        root.put("schemaVersion", "2.0");
        root.put("generatedAt", Instant.ofEpochMilli(endTime).toString());

        ObjectNode summary = root.putObject("summary");
        summary.put("total", total);
        summary.put("passed", passed);
        summary.put("failed", failed);
        summary.put("skipped", skipped);
        summary.put("passRatePercent", passRate);
        summary.put("durationMs", Math.max(0L, endTime - startTime));
        summary.put("durationLabel", ReportManagerHelper.getExecutionDuration(startTime, endTime));
        summary.put("p50DurationMs", p50Ms);
        summary.put("p95DurationMs", p95Ms);
        summary.put("healedCount", heals.size());

        ObjectNode validations = root.putObject("validations");
        validations.put("total", valTotal);
        validations.put("passed", valPassed);
        validations.put("failed", valFailed);

        ObjectNode issues = root.putObject("issues");
        issues.put("total", ReportManagerHelper.getIssueCounter());
        issues.put("failedWithoutOpenIssue", ReportManagerHelper.getFailedTestsWithoutOpenIssuesCounter());
        issues.put("passedWithOpenIssue", ReportManagerHelper.getOpenIssuesForPassedTestsCounter());
        issues.put("failedWithOpenIssue", ReportManagerHelper.getOpenIssuesForFailedTestsCounters());

        ArrayNode casesNode = root.putArray("cases");
        for (CaseSummaryRecord rec : cases) {
            ObjectNode item = casesNode.addObject();
            item.put("tmsLink", rec.tmsLink());
            item.put("suite", rec.suite());
            item.put("className", rec.className());
            item.put("methodName", rec.methodName());
            item.put("displayName", rec.displayName());
            item.put("status", rec.status());
            item.put("durationMs", rec.durationMs());
            item.put("issue", rec.issue());
            item.put("doctorCauseCategory", rec.doctorCauseCategory());
            item.put("failureHeadline", rec.failureHeadline());
            item.put("expectedVsActualDiff", rec.expectedVsActualDiff());
            item.put("traceViewerRelPath", rec.traceViewerRelPath());
            item.put("healedLocatorsCount", rec.healedLocatorsCount());
            item.put("rerunCommand", rec.rerunCommand());
        }

        ArrayNode healsNode = root.putArray("healedLocators");
        for (HealedLocatorRecord heal : heals) {
            ObjectNode h = healsNode.addObject();
            h.put("sourceLocation", heal.sourceLocation());
            h.put("originalLocator", heal.originalLocator());
            h.put("healedLocator", heal.healedLocator());
            h.put("confidence", heal.confidence());
            h.put("javaPatchDiff", heal.javaPatchDiff());
        }

        ObjectNode artifacts = root.putObject("artifacts");
        artifacts.put("html", htmlFileName);
        artifacts.put("latestHtml", "latest.html");
        artifacts.put("json", "execution-summary.json");
        artifacts.put("markdown", "execution-summary.md");

        return root.toPrettyString();
    }

    static String buildSummaryMarkdown(int passed, int failed, int skipped, long startTime, long endTime,
                                       long p50Ms, long p95Ms,
                                       List<CaseSummaryRecord> cases, List<HealedLocatorRecord> heals) {
        int total = passed + failed + skipped;
        StringBuilder md = new StringBuilder();
        md.append("## SHAFT Execution Summary").append(System.lineSeparator()).append(System.lineSeparator());
        md.append("| Metric | Value |").append(System.lineSeparator());
        md.append("| :--- | :--- |").append(System.lineSeparator());
        md.append("| Total Cases | ").append(total).append(" (")
                .append(passed).append(" passed, ")
                .append(failed).append(" failed, ")
                .append(skipped).append(" skipped) |").append(System.lineSeparator());
        md.append("| Duration | ").append(ReportManagerHelper.getExecutionDuration(startTime, endTime))
                .append(" (p50 ").append(formatDurationMs(p50Ms))
                .append(", p95 ").append(formatDurationMs(p95Ms)).append(") |").append(System.lineSeparator());
        md.append("| Validations | ").append(passedValidations.get()).append(" passed, ")
                .append(failedValidations.get()).append(" failed |").append(System.lineSeparator());
        md.append("| Healed Locators | ").append(heals.size()).append(" |").append(System.lineSeparator());
        md.append(System.lineSeparator());

        List<CaseSummaryRecord> failures = cases.stream()
                .filter(c -> "FAILED".equalsIgnoreCase(c.status()))
                .toList();
        if (!failures.isEmpty()) {
            md.append("### Failures & Focused Reruns").append(System.lineSeparator()).append(System.lineSeparator());
            md.append("| Test | Cause | Headline | Rerun |").append(System.lineSeparator());
            md.append("| :--- | :--- | :--- | :--- |").append(System.lineSeparator());
            for (CaseSummaryRecord fail : failures) {
                md.append("| `").append(escapeMdCell(fail.suite())).append('.').append(escapeMdCell(fail.displayName())).append('`')
                        .append(" | `").append(escapeMdCell(fail.doctorCauseCategory())).append('`')
                        .append(" | ").append(escapeMdCell(truncate(fail.failureHeadline(), 120)))
                        .append(" | `").append(escapeMdCell(fail.rerunCommand())).append("` |")
                        .append(System.lineSeparator());
            }
            md.append(System.lineSeparator());
        }

        if (!heals.isEmpty()) {
            md.append("### Healed Locators (Action Recommended)").append(System.lineSeparator()).append(System.lineSeparator());
            md.append("| Location | Original | Healed | Confidence |").append(System.lineSeparator());
            md.append("| :--- | :--- | :--- | :--- |").append(System.lineSeparator());
            for (HealedLocatorRecord h : heals) {
                md.append("| `").append(escapeMdCell(h.sourceLocation().isBlank() ? "page-object" : h.sourceLocation())).append('`')
                        .append(" | `").append(escapeMdCell(h.originalLocator())).append('`')
                        .append(" | `").append(escapeMdCell(h.healedLocator())).append('`')
                        .append(" | ").append(h.confidence() >= 0 ? String.format(Locale.ROOT, "%.0f%%", h.confidence() * 100.0) : "n/a")
                        .append(" |").append(System.lineSeparator());
            }
            md.append(System.lineSeparator());
        }
        return md.toString();
    }

    private static String buildForensicsDrawerHtml(CaseSummaryRecord rec, int effectiveHealed) {
        boolean hasDetails = !rec.errorMessage().isBlank()
                || !rec.expectedVsActualDiff().isBlank()
                || !rec.lastActionSteps().isEmpty()
                || !rec.traceViewerRelPath().isBlank()
                || !rec.rerunCommand().isBlank()
                || effectiveHealed > 0;
        if (!hasDetails) {
            return "";
        }
        StringBuilder html = new StringBuilder();
        html.append("<details class=\"forensics-drawer\"><summary>Forensics &amp; Rerun</summary><div class=\"forensics-body\">");
        if (!rec.expectedVsActualDiff().isBlank()) {
            html.append("<div><strong>Expected vs Actual:</strong> <code>")
                    .append(ReportHtmlTheme.escapeHtml(rec.expectedVsActualDiff()))
                    .append("</code></div>");
        }
        if (!rec.errorMessage().isBlank()) {
            html.append("<pre style=\"margin:0;max-height:180px;\">")
                    .append(ReportHtmlTheme.escapeHtml(truncate(rec.errorMessage(), 1500)))
                    .append("</pre>");
        }
        if (!rec.lastActionSteps().isEmpty()) {
            html.append("<div><strong>Last Steps:</strong><ol class=\"step-list\">");
            int limit = Math.min(5, rec.lastActionSteps().size());
            for (int i = 0; i < limit; i++) {
                html.append("<li>").append(ReportHtmlTheme.escapeHtml(rec.lastActionSteps().get(i))).append("</li>");
            }
            html.append("</ol></div>");
        }
        if (!rec.rerunCommand().isBlank()) {
            String escapedCmd = ReportHtmlTheme.escapeHtml(rec.rerunCommand());
            html.append("<div class=\"code-inline\"><span>").append(escapedCmd).append("</span>")
                    .append("<button type=\"button\" class=\"copy-btn\" data-copy=\"").append(escapedCmd)
                    .append("\" onclick=\"shaftCopy(this.getAttribute('data-copy'), this)\">Copy Rerun</button></div>");
        }
        if (isSafeHref(rec.traceViewerRelPath())) {
            String safePath = ReportHtmlTheme.escapeHtml(rec.traceViewerRelPath());
            html.append("<div><a href=\"").append(safePath).append("\" target=\"_blank\" rel=\"noopener\">Open Failure Trace Viewer ↗</a></div>");
        }
        html.append("</div></details>");
        return html.toString();
    }

    private static String buildHealedLocatorsSectionHtml(List<HealedLocatorRecord> heals) {
        StringBuilder html = new StringBuilder();
        html.append("<section class=\"panel\" id=\"healed-panel\" aria-labelledby=\"healed-heading\">")
                .append("<h2 id=\"healed-heading\">Healed Locators (Action Recommended)</h2>");
        if (heals.isEmpty()) {
            html.append("<p class=\"muted\" style=\"margin-top:8px;\">No self-healing overrides triggered in this run.</p></section>");
            return html.toString();
        }
        html.append("<div class=\"healed-grid\" style=\"margin-top:12px;\">");
        for (HealedLocatorRecord heal : heals) {
            String loc = heal.sourceLocation().isBlank() ? "locator site" : heal.sourceLocation();
            String conf = heal.confidence() >= 0
                    ? String.format(Locale.ROOT, "%.0f%% confidence", heal.confidence() * 100.0)
                    : "confidence recorded";
            String safePatch = ReportHtmlTheme.escapeHtml(heal.javaPatchDiff());
            html.append("<div class=\"healed-card\">")
                    .append("<div style=\"display:flex;align-items:center;justify-content:space-between;gap:8px;flex-wrap:wrap;\">")
                    .append("<span class=\"status-chip healed\">HEALED · ").append(ReportHtmlTheme.escapeHtml(conf)).append("</span>")
                    .append("<span class=\"kpi-sub\">").append(ReportHtmlTheme.escapeHtml(loc)).append("</span>")
                    .append("<button type=\"button\" class=\"copy-btn\" data-copy=\"").append(safePatch)
                    .append("\" onclick=\"shaftCopy(this.getAttribute('data-copy'), this)\">Copy Patch</button>")
                    .append("</div>")
                    .append("<pre style=\"margin:8px 0 0;\">").append(safePatch).append("</pre>")
                    .append("</div>");
        }
        html.append("</div></section>");
        return html.toString();
    }

    private static String buildBatchRerunHtml(List<CaseSummaryRecord> cases) {
        List<String> selectors = new ArrayList<>();
        for (CaseSummaryRecord rec : cases) {
            if ("FAILED".equalsIgnoreCase(rec.status())) {
                String sel = formatSelector(rec.className(), rec.methodName());
                if (!sel.isBlank() && !selectors.contains(sel)) {
                    selectors.add(sel);
                }
            }
        }
        if (selectors.isEmpty()) {
            return "";
        }
        String cmd = "mvn test -Dtest=" + String.join(",", selectors);
        String safeCmd = ReportHtmlTheme.escapeHtml(cmd);
        return "<button type=\"button\" class=\"secondary copy-btn\" data-copy=\"" + safeCmd
                + "\" onclick=\"shaftCopy(this.getAttribute('data-copy'), this)\">Copy Batch Rerun (" + selectors.size() + " failed)</button>";
    }

    private static String formatCauseBadge(String cause, int healedCount) {
        StringBuilder out = new StringBuilder();
        if (cause != null && !cause.isBlank() && !"NONE".equals(cause)) {
            out.append("<span class=\"status-chip neutral\">").append(ReportHtmlTheme.escapeHtml(cause)).append("</span>");
        } else {
            out.append("<span class=\"kpi-sub\">—</span>");
        }
        if (healedCount > 0) {
            out.append(" <span class=\"status-chip healed\">HEALED (").append(healedCount).append(")</span>");
        }
        return out.toString();
    }

    private static void appendToGithubStepSummaryIfConfigured(String markdown) {
        try {
            if (SHAFT.Properties.reporting == null || !SHAFT.Properties.reporting.appendGithubStepSummary()) {
                return;
            }
            String stepSummaryPath = System.getenv("GITHUB_STEP_SUMMARY");
            if (stepSummaryPath == null || stepSummaryPath.isBlank()) {
                return;
            }
            Files.writeString(Path.of(stepSummaryPath), markdown + System.lineSeparator(), StandardCharsets.UTF_8,
                    StandardOpenOption.CREATE, StandardOpenOption.APPEND);
        } catch (IOException | RuntimeException ignored) {
            // Never fail report generation because of optional CI step summary I/O.
        }
    }

    static String classifyFailureCategory(String normalizedStatus, String errorMessage) {
        if (!"FAILED".equalsIgnoreCase(normalizedStatus) && !"RETRIED_PASSED".equalsIgnoreCase(normalizedStatus)) {
            return "NONE";
        }
        String lower = nonNull(errorMessage).toLowerCase(Locale.ROOT);
        for (Map.Entry<String, List<String>> rule : CAUSE_KEYWORD_RULES) {
            if (rule.getValue().stream().anyMatch(lower::contains)) {
                return rule.getKey();
            }
        }
        return "UNKNOWN";
    }

    static String extractExpectedVsActualDiff(String errorMessage) {
        if (errorMessage == null || errorMessage.isBlank()) {
            return "";
        }
        Matcher matcher = EXPECTED_BUT_FOUND_PATTERN.matcher(errorMessage);
        if (matcher.find()) {
            return "Expected: " + matcher.group(1).trim() + " | Actual: " + matcher.group(2).trim();
        }
        return "";
    }

    static long percentileDurationMs(List<CaseSummaryRecord> records, int percentile) {
        if (records == null || records.isEmpty()) {
            return 0L;
        }
        long[] durations = records.stream().mapToLong(CaseSummaryRecord::durationMs).sorted().toArray();
        int idx = (int) Math.ceil((percentile / 100.0) * durations.length) - 1;
        idx = Math.max(0, Math.min(durations.length - 1, idx));
        return durations[idx];
    }

    private static long consumeElapsedDurationMs(String className, String methodName) {
        String key = caseKey(className, methodName);
        if (key.equals(activeCaseKey.get())) {
            activeCaseKey.remove();
        }
        Long started = caseStartTimesMs.remove(key);
        if (started == null) {
            return 0L;
        }
        return Math.max(0L, System.currentTimeMillis() - started);
    }

    private static String caseKey(String className, String methodName) {
        return nonNull(className) + "#" + nonNull(methodName);
    }

    private static boolean isSafeHref(String href) {
        if (href == null || href.isBlank()) {
            return false;
        }
        StringBuilder normalized = new StringBuilder();
        for (int i = 0; i < href.length(); i++) {
            char ch = href.charAt(i);
            if (!Character.isISOControl(ch) && !Character.isWhitespace(ch)) {
                normalized.append(Character.toLowerCase(ch));
            }
        }
        String check = normalized.toString();
        return !check.startsWith("javascript:")
                && !check.startsWith("data:")
                && !check.startsWith("vbscript:");
    }

    private static int countMatchingHeals(String suite, String caseName) {
        AtomicInteger direct = caseHealedCounts.remove(caseKey(suite, caseName));
        int tracked = direct == null ? 0 : direct.get();
        if (healedLocators.isEmpty()) {
            return tracked;
        }
        int matches = 0;
        for (HealedLocatorRecord h : healedLocators) {
            String loc = h.sourceLocation();
            if ((!suite.isBlank() && loc.contains(suite)) || (!caseName.isBlank() && loc.contains(caseName))) {
                matches++;
            }
        }
        return Math.max(tracked, matches);
    }

    private static String buildRerunCommand(String className, String methodName) {
        String sel = formatSelector(className, methodName);
        return sel.isBlank() ? "" : "mvn test -Dtest=" + sel;
    }

    private static String formatSelector(String className, String methodName) {
        String c = nonNull(className).trim();
        String m = nonNull(methodName).trim();
        if (c.isBlank() && m.isBlank()) {
            return "";
        }
        if (c.isBlank()) {
            return m;
        }
        if (m.isBlank() || m.contains(" ")) {
            return c;
        }
        return c + "#" + m;
    }

    private static String formatDurationMs(long ms) {
        if (ms < 1000) {
            return ms + " ms";
        }
        double sec = ms / 1000.0;
        if (sec < 60.0) {
            return String.format(Locale.ROOT, "%.2fs", sec);
        }
        long mins = ms / 60_000;
        long remSec = (ms % 60_000) / 1000;
        return mins + "m " + remSec + "s";
    }

    private static String normalizeStatusLabel(String rawStatus) {
        String upper = nonNull(rawStatus).toUpperCase(Locale.ROOT);
        if (upper.contains("RETRIED")) {
            return "RETRIED_PASSED";
        }
        if (upper.contains("FAIL")) {
            return "FAILED";
        }
        if (upper.contains("SKIP")) {
            return "SKIPPED";
        }
        if (upper.contains("PASS")) {
            return "PASSED";
        }
        return upper.isBlank() ? "UNKNOWN" : upper;
    }

    private static String toLegacyStatusWithIcon(String status) {
        String norm = normalizeStatusLabel(status);
        return switch (norm) {
            case "FAILED" -> StatusIcon.FAILED.getValue() + Status.FAILED.name();
            case "SKIPPED" -> StatusIcon.SKIPPED.getValue() + Status.SKIPPED.name();
            default -> StatusIcon.PASSED.getValue() + Status.PASSED.name();
        };
    }

    private static String firstLine(String value) {
        if (value == null || value.isBlank()) {
            return "";
        }
        int nl = value.indexOf('\n');
        String head = nl >= 0 ? value.substring(0, nl) : value;
        return head.replace("\r", "").trim();
    }

    private static String truncate(String value, int maxLen) {
        if (value == null || value.length() <= maxLen) {
            return nonNull(value);
        }
        return value.substring(0, Math.max(0, maxLen - 3)) + "...";
    }

    private static String escapeMdCell(String value) {
        return nonNull(value).replace("|", "\\|").replace("\n", " ").replace("\r", "");
    }

    private static String nonNull(String value) {
        return value == null ? "" : value;
    }

    public enum Status {
        PASSED, FAILED, SKIPPED
    }

    @Getter
    public enum StatusIcon {
        PASSED("&#9989; "), FAILED("&#10060; "), SKIPPED("&#128679; ");

        private final String value;

        StatusIcon(String type) {
            this.value = type;
        }
    }
}
