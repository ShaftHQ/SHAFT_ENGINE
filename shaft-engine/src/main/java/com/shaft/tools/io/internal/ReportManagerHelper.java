package com.shaft.tools.io.internal;

import com.shaft.properties.internal.PropertyFileManager;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import io.qameta.allure.Allure;
import io.qameta.allure.AllureExternalKey;
import io.qameta.allure.Step;
import io.qameta.allure.model.Status;
import io.qameta.allure.model.StatusDetails;
import io.qameta.allure.model.StepResult;
import lombok.Getter;
import org.apache.commons.lang3.SystemUtils;
import org.apache.log4j.BasicConfigurator;
import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.apache.logging.log4j.core.appender.AsyncAppender;
import org.apache.logging.log4j.core.LoggerContext;
import org.apache.logging.log4j.core.config.Configurator;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.locks.LockSupport;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;


//@Getter
@SuppressWarnings("unused")
public class ReportManagerHelper {
    private static final DateTimeFormatter TIMESTAMP_FORMATTER = DateTimeFormatter.ofPattern("dd-MM-yyyy HH:mm:ss.SSS");
    private static final String REPORT_MANAGER_PREFIX = "[ReportManager] ";
    private static final String SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE = "SHAFT Engine Logs";
    private static final String LOG4J_LOG_FILE_SYSTEM_PROPERTY = "shaft.log.file";
    private static final String ASYNC_LOGFILE_APPENDER_NAME = "ASYNC_LOGFILE";
    private static final long ASYNC_LOG_DRAIN_TIMEOUT_MILLIS = 2_000L;
    private static final String LINE_SEPARATOR = System.lineSeparator();
    private static final int SEPARATOR_WIDTH = 144;
    // Debug-mode echo of attachment content into the engine log is capped so huge
    // payloads (page sources, API bodies) cannot balloon the log or the heap.
    private static final int MAX_ATTACHMENT_DEBUG_ECHO_BYTES = 32 * 1024;
    private static final String SEPARATOR_DOUBLE_LINE = "═".repeat(SEPARATOR_WIDTH);
    // ANSI escape code constants for consistent console coloring
    private static final String ANSI_RESET = "\033[0m";
    private static final String ANSI_BOLD = "\033[1m";
    private static final String ANSI_BOLD_OFF = "\033[22m";
    private static final String ANSI_UNDERLINE = "\033[4m";
    private static final String ANSI_UNDERLINE_OFF = "\033[24m";
    private static final String ANSI_BOLD_UNDERLINE = "\033[1;4m";
    private static final String ANSI_BOLD_UNDERLINE_OFF = "\033[22;24m";
    private static final String ANSI_BOLD_MAGENTA = "\033[1;35m";
    private static final String ANSI_BOLD_MAGENTA_OFF = "\033[22;39m";
    private static final String ANSI_GREEN = "\033[32m";
    private static final String ANSI_RED = "\033[31m";
    private static final String ANSI_YELLOW = "\033[33m";
    private static final String ANSI_FG_DEFAULT = "\033[39m";
    private static final String ANSI_BOLD_CYAN = "\033[1;36m";
    private static final String ANSI_BOLD_YELLOW = "\033[1;33m";
    private static final java.util.regex.Pattern ANSI_ESCAPE_PATTERN = java.util.regex.Pattern.compile("\\u001B\\[[0-9;]*m");
    private static final String ANSI_BOLD_RED = "\033[1;31m";
    private static final AtomicReference<String> issuesLog = new AtomicReference<>("");
    private static final AtomicInteger issueCounter = new AtomicInteger(1);
    private static volatile boolean discreteLogging = false;
    @Getter
    private static volatile int totalNumberOfTests = 0;
    private static final AtomicInteger testCasesCounter = new AtomicInteger(0);
    private static volatile boolean debugMode = false;
    private static final AtomicInteger openIssuesForFailedTestsCounter = new AtomicInteger(0);
    private static final AtomicInteger openIssuesForPassedTestsCounter = new AtomicInteger(0);
    private static final AtomicInteger failedTestsWithoutOpenIssuesCounter = new AtomicInteger(0);
    private static final StackWalker STACK_WALKER = StackWalker.getInstance(StackWalker.Option.RETAIN_CLASS_REFERENCE);
    private static final Object RETRY_DIAGNOSTIC_LOGGING_LOCK = new Object();
    private static final Set<Long> retryDiagnosticSessionThreads = ConcurrentHashMap.newKeySet();
    private static volatile boolean debugFileLoggingEnabled = false;
    private static volatile Level previousRootLogLevel;
    private static final AtomicBoolean legacyLog4jConfigured = new AtomicBoolean(false);
    private static final AtomicReference<String> configuredLogFilePath = new AtomicReference<>("");
    // TODO: refactor to regular class that can be instantiated within the test
    private static List<List<String>> listOfOpenIssuesForFailedTests = Collections.synchronizedList(new ArrayList<>());
    private static List<List<String>> listOfOpenIssuesForPassedTests = Collections.synchronizedList(new ArrayList<>());
    private static List<List<String>> listOfNewIssuesForFailedTests = Collections.synchronizedList(new ArrayList<>());
    private static volatile String featureName = "";
    private static volatile Logger logger;

    private ReportManagerHelper() {
        throw new IllegalStateException("Utility class");
    }

    public static void setOpenIssuesForFailedTestsCounter(int openIssuesForFailedTestsCounter) {
        ReportManagerHelper.openIssuesForFailedTestsCounter.set(openIssuesForFailedTestsCounter);
    }

    public static void setOpenIssuesForPassedTestsCounter(int openIssuesForPassedTestsCounter) {
        ReportManagerHelper.openIssuesForPassedTestsCounter.set(openIssuesForPassedTestsCounter);
    }

    public static void setFailedTestsWithoutOpenIssuesCounter(int failedTestsWithoutOpenIssuesCounter) {
        ReportManagerHelper.failedTestsWithoutOpenIssuesCounter.set(failedTestsWithoutOpenIssuesCounter);
    }

    public static int getOpenIssuesForPassedTestsCounter() {
        return openIssuesForPassedTestsCounter.get();
    }

    public static int getFailedTestsWithoutOpenIssuesCounter() {
        return failedTestsWithoutOpenIssuesCounter.get();
    }

    public static void setListOfOpenIssuesForFailedTests(List<List<String>> listOfOpenIssuesForFailedTests) {
        ReportManagerHelper.listOfOpenIssuesForFailedTests = listOfOpenIssuesForFailedTests;
    }

    public static void setListOfOpenIssuesForPassedTests(List<List<String>> listOfOpenIssuesForPassedTests) {
        ReportManagerHelper.listOfOpenIssuesForPassedTests = listOfOpenIssuesForPassedTests;
    }

    public static void setListOfNewIssuesForFailedTests(List<List<String>> listOfNewIssuesForFailedTests) {
        ReportManagerHelper.listOfNewIssuesForFailedTests = listOfNewIssuesForFailedTests;
    }

    public static int getIssueCounter() {
        return (issueCounter.get() - 1);
    }

    public static int getOpenIssuesForFailedTestsCounters() {
        return openIssuesForFailedTestsCounter.get();
    }

    public static void logIssue(String issue) {
        String entry = issueCounter.get() + ", " + issue.trim();
        issuesLog.accumulateAndGet(entry, (current, newEntry) ->
                current.trim().isEmpty() ? newEntry : current + System.lineSeparator() + newEntry);
        issueCounter.incrementAndGet();
    }

    public static String prepareIssuesLog() {
        if (!listOfNewIssuesForFailedTests.isEmpty()) {
            listOfNewIssuesForFailedTests.forEach(issue -> logIssue("Test Method '" + issue.get(0) + "." + issue.get(1)
                    + "' failed. Please investigate and open a new Issue if needed.\n"));
        }
        if (!listOfOpenIssuesForPassedTests.isEmpty()) {
            listOfOpenIssuesForPassedTests.forEach(issue -> {
                if (issue.get(3) != null && !issue.get(3).trim().isEmpty()) {
                    logIssue("Test Method '" + issue.get(0) + "." + issue.get(1)
                            + "' passed. Please validate and close this open issue '" + issue.get(2) + "': '"
                            + issue.get(3) + "'.\n");
                } else {
                    logIssue("Test Method '" + issue.get(0) + "." + issue.get(1)
                            + "' passed. Please validate and close this open issue '" + issue.get(2) + "'.\n");
                }

            });
        }
        if (!listOfOpenIssuesForFailedTests.isEmpty()) {
            listOfOpenIssuesForFailedTests.forEach(issue -> {
                if (issue.get(3) != null && !issue.get(3).trim().isEmpty()) {
                    logIssue("Test Method '" + issue.get(0) + "." + issue.get(1) + "' failed with open issue '"
                            + issue.get(2) + "': '" + issue.get(3) + "'.\n");
                } else {
                    logIssue("Test Method '" + issue.get(0) + "." + issue.get(1) + "' failed with open issue '"
                            + issue.get(2) + "'.\n");
                }
            });
        }

        if (!issuesLog.get().trim().isEmpty()) {
            return "Issue Summary: Total Issues = " + (issueCounter.get() - 1) + ", New issues for Failed Tests = "
                    + failedTestsWithoutOpenIssuesCounter.get() + ", Open issues for Passed Tests = "
                    + openIssuesForPassedTestsCounter.get() + ", Open issues for Failed Tests = "
                    + openIssuesForFailedTestsCounter.get() + ". See the attached issue details.";
        } else {
            return "";
        }
    }

    /**
     * @return the discreteLogging
     */
    public static boolean getDiscreteLogging() {
        return discreteLogging;
    }

    /**
     * @param discreteLogging the discreteLogging to set
     */
    public static void setDiscreteLogging(boolean discreteLogging) {
        if (debugMode) {
            ReportManager.logDiscrete("Set discrete logging to '" + discreteLogging + "'.");
        }
        ReportManagerHelper.discreteLogging = discreteLogging;
    }

    public static void setTotalNumberOfTests(int totalNumberOfTests) {
        ReportManagerHelper.totalNumberOfTests = totalNumberOfTests;
    }

    public static void setDebugMode(Boolean debugMode) {
        ReportManagerHelper.debugMode = debugMode;
    }

    private static void initializeLogger() {
        configureLogger(true);
    }

    private static void ensureLoggerConfiguredForCurrentLogFile() {
        if (!Objects.equals(configuredLogFilePath.get(), getLogFilePath())) {
            configureLogger(false);
        }
    }

    private static synchronized void configureLogger(boolean deletePreviousLog) {
        String logFilePath = getLogFilePath();
        if (deletePreviousLog) {
            InternalCliBridge.files().deleteFile(logFilePath);
        }
        System.setProperty(LOG4J_LOG_FILE_SYSTEM_PROPERTY, logFilePath);
        String log4jConfigPath = PropertyFileManager.getLog4jConfigPath();
        if (new File(log4jConfigPath).isFile()) {
            Configurator.initialize(null, log4jConfigPath);
        } else if (legacyLog4jConfigured.compareAndSet(false, true)) {
            BasicConfigurator.configure();
        }
        configuredLogFilePath.set(logFilePath);
        logger = LogManager.getLogger(ReportManager.class.getName());
    }

    /**
     * Enables debug-level file logging for diagnostic retry evidence.
     */
    public static void enableDebugFileLogging() {
        synchronized (RETRY_DIAGNOSTIC_LOGGING_LOCK) {
            if (logger == null) {
                initializeLogger();
            } else {
                ensureLoggerConfiguredForCurrentLogFile();
            }
            if (!ensureLogFileExists()) {
                return;
            }
            if (!debugFileLoggingEnabled) {
                previousRootLogLevel = getCurrentRootLogLevel();
            }
            retryDiagnosticSessionThreads.add(Thread.currentThread().threadId());
            debugFileLoggingEnabled = true;
            Configurator.setRootLevel(Level.DEBUG);
        }
        writeToDebugLogFile("Enabled debug-level file logging for retry diagnostics.", Level.DEBUG);
        logger.debug("Enabled debug-level file logging for retry diagnostics.");
    }

    private static String getLogFilePath() {
        return PropertyFileManager.getLogFilePath();
    }

    private static Level getCurrentRootLogLevel() {
        try {
            return ((LoggerContext) LogManager.getContext(false)).getConfiguration().getRootLogger().getLevel();
        } catch (Exception e) {
            return Level.INFO;
        }
    }

    private static void resetRetryDiagnosticLogging() {
        synchronized (RETRY_DIAGNOSTIC_LOGGING_LOCK) {
            retryDiagnosticSessionThreads.remove(Thread.currentThread().threadId());
            if (retryDiagnosticSessionThreads.isEmpty()) {
                debugFileLoggingEnabled = false;
                if (previousRootLogLevel != null) {
                    Configurator.setRootLevel(previousRootLogLevel);
                    previousRootLogLevel = null;
                }
            }
        }
    }

    private static boolean completeRetryDiagnosticLoggingSession() {
        synchronized (RETRY_DIAGNOSTIC_LOGGING_LOCK) {
            if (!debugFileLoggingEnabled) {
                return false;
            }
            retryDiagnosticSessionThreads.remove(Thread.currentThread().threadId());
            if (!retryDiagnosticSessionThreads.isEmpty()) {
                return true;
            }
            debugFileLoggingEnabled = false;
            if (previousRootLogLevel != null) {
                Configurator.setRootLevel(previousRootLogLevel);
                previousRootLogLevel = null;
            }
            return true;
        }
    }

    private static boolean isRetryDiagnosticLoggingEnabledForCurrentThread() {
        return retryDiagnosticSessionThreads.contains(Thread.currentThread().threadId());
    }

    private static boolean ensureLogFileExists() {
        File logFile = new File(getLogFilePath());
        if (logFile.exists() && !logFile.isFile()) {
            logDebugFileSetupFailure("Debug log path exists but is not a regular file: " + logFile);
            return false;
        }
        File parent = logFile.getParentFile();
        if (parent != null && !parent.exists() && !parent.mkdirs()) {
            logDebugFileSetupFailure("Could not create debug log directory: " + parent);
            return false;
        }
        try {
            if (!logFile.exists() && !logFile.createNewFile()) {
                logDebugFileSetupFailure("Could not create debug log file: " + logFile);
                return false;
            }
            return true;
        } catch (IOException e) {
            logDebugFileSetupFailure("Could not create debug log file: " + logFile, e);
            return false;
        }
    }

    private static void logDebugFileSetupFailure(String message) {
        logDebugFileSetupFailure(message, null);
    }

    private static void logDebugFileSetupFailure(String message, Throwable throwable) {
        if (com.shaft.properties.internal.Properties.reporting != null && com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            return;
        }
        if (logger != null) {
            if (throwable != null) {
                logger.warn(message, throwable);
            } else {
                logger.warn(message);
            }
        }
    }

    private static void writeToDebugLogFile(String logText, Level logLevel) {
        if (!debugFileLoggingEnabled || !isRetryDiagnosticLoggingEnabledForCurrentThread() || !ensureLogFileExists()) {
            return;
        }
        String line = "[" + logLevel.name() + "] "
                + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS"))
                + " [" + Thread.currentThread().getName() + "] "
                + ReportManager.class.getName()
                + " - " + normalizeLogText(logText)
                + System.lineSeparator();
        try {
            Files.writeString(Path.of(getLogFilePath()), line, StandardCharsets.UTF_8,
                    StandardOpenOption.CREATE, StandardOpenOption.APPEND);
        } catch (IOException e) {
            logDebugFileSetupFailure("Could not write retry diagnostics debug log entry: " + getLogFilePath(), e);
        }
    }

    private static void writeToDebugLogFileIfEnabled(String logText, Level logLevel) {
        writeToDebugLogFile(logText, logLevel);
    }

    public static void logImportantEntry(String logText, Level logLevel) {
        createImportantReportEntry(logText, logLevel);
    }

    public static void logEngineVersion() {
        if (logger == null) {
            initializeLogger();
        }
        System.setOut(new PrintStream(new LogRedirector(logger, Level.INFO)));
        System.setErr(new PrintStream(new LogRedirector(logger, Level.WARN)));
        String engineVersion = "⚡ Powered by " + ANSI_BOLD_MAGENTA + "SHAFT Engine" + ANSI_BOLD_MAGENTA_OFF
                + " v." + ANSI_BOLD + com.shaft.properties.internal.Properties.internal.shaftEngineVersion() + ANSI_BOLD_OFF
                + " by Automatest (https://www.automatest.org/)";
        createImportantReportEntry(engineVersion + "\n" + "Visit SHAFT's user guide "
                + ANSI_UNDERLINE + "https://shafthq.github.io/" + ANSI_UNDERLINE_OFF + " to learn more");
    }

    public static void logEngineClosure() {
        // https://stackoverflow.com/questions/4842424/list-of-ansi-color-escape-sequences
        String copyrights = "⚡ This test run was powered by "
                + ANSI_BOLD_MAGENTA + "SHAFT Engine" + ANSI_BOLD_MAGENTA_OFF
                + " v." + ANSI_BOLD + com.shaft.properties.internal.Properties.internal.shaftEngineVersion() + ANSI_BOLD_OFF
                + " by Automatest (https://www.automatest.org/)\n"
                + "SHAFT " + ANSI_BOLD_UNDERLINE + "is and will always be 100% FREE" + ANSI_BOLD_UNDERLINE_OFF + " for commercial and private use\n"
                + "in compliance with the " + ANSI_BOLD + "MIT license" + ANSI_BOLD_OFF + "\n"
                + "Visit SHAFT's user guide " + ANSI_UNDERLINE + "https://shafthq.github.io/" + ANSI_UNDERLINE_OFF + " to learn more";
        createImportantReportEntry(copyrights);
    }

    public static void logTestInformation(String className, String testMethodName,
                                          String testDescription) {
        int currentCount = testCasesCounter.incrementAndGet();
        StringBuilder reportMessage = new StringBuilder();

        if (totalNumberOfTests > 0) {
            reportMessage.append("▶ Starting Execution: '");
            reportMessage.append(currentCount);
            reportMessage.append(" of ");
            reportMessage.append(totalNumberOfTests);
            reportMessage.append("' test cases in the current suite");
        } else {
            //it should never be ZERO
            reportMessage.append("▶ Starting Dynamic Test Suite Execution: ");
        }
        reportMessage.append("\nTest Method: '").append(className).append(".").append(testMethodName).append("'");

        if (!testDescription.isEmpty()) {
            reportMessage.append("\nTest Description: '").append(testDescription).append("'");
        }

        createImportantReportEntry(reportMessage.toString());
    }

    public static void logScenarioInformation(String keyword, String name, String steps) {
        int currentCount = testCasesCounter.incrementAndGet();
        createImportantReportEntry("▶ Starting Execution: \"" + currentCount + " of " + totalNumberOfTests
                + "\" scenarios in the \"" + featureName + "\" feature"
                + System.lineSeparator() + keyword + " Name: \"" + name
                + "\"" + System.lineSeparator() + keyword + " Steps:" + System.lineSeparator() + steps);
    }

    public static void logConfigurationMethodInformation(String className, String testMethodName, String configurationMethodType) {
        // In TestNG Reporter, this log entry is logged at the end of the previous test
        // (or null for the first test)
        createImportantReportEntry("⚙ Starting " + JavaHelper.convertToSentenceCase(configurationMethodType).toLowerCase() + " configuration\n'"
                + className + "." + testMethodName + "'");
    }

    static boolean isNoColor() {
        String noColorEnv = System.getenv("NO_COLOR");
        return (noColorEnv != null && !noColorEnv.isBlank()) || Boolean.getBoolean("shaft.noColor");
    }

    static String stripAnsi(String value) {
        return value == null ? "" : ANSI_ESCAPE_PATTERN.matcher(value).replaceAll("");
    }

    static String consoleVerbosityMode() {
        try {
            String raw = com.shaft.properties.internal.Properties.reporting == null ? null : com.shaft.properties.internal.Properties.reporting.consoleVerbosity();
            return raw == null || raw.isBlank() ? "standard" : raw.trim().toLowerCase(Locale.ROOT);
        } catch (RuntimeException ignored) {
            return "standard";
        }
    }

    public static String prepareExecutionSummaryMessage(String total, String passed, String failed, String skipped) {
        return prepareExecutionSummaryMessage(total, passed, failed, skipped, isNoColor());
    }

    public static String prepareExecutionSummaryMessage(String total, String passed, String failed, String skipped, boolean noColor) {
        String summary = "Test Execution Summary Results" + "\n"
                + "Total: " + total
                + "  ·  " + ANSI_GREEN + "✓ Passed: " + passed + ANSI_FG_DEFAULT
                + "  ·  " + ANSI_RED + "✗ Failed: " + failed + ANSI_FG_DEFAULT
                + "  ·  " + ANSI_YELLOW + "⊘ Skipped: " + skipped + ANSI_FG_DEFAULT;
        String trimmedPassed = passed == null ? "" : passed.trim();
        String trimmedFailed = failed == null ? "" : failed.trim();
        if (!"0".equals(trimmedPassed) && "0".equals(trimmedFailed)) {
            summary += "\n⭐ Enjoyed a clean run? Star SHAFT on GitHub: "
                    + ANSI_UNDERLINE + "https://github.com/AutomatestHQ/shaft" + ANSI_UNDERLINE_OFF;
        }
        return noColor ? stripAnsi(summary) : summary;
    }

    /**
     * Builds a bounded, {@code NO_COLOR}-aware End-of-Run Triage Digest surfacing root causes,
     * rerun commands, report location, and self-healed locator patches.
     */
    public static String prepareEndOfRunTriageDigest(
            List<ExecutionSummaryReport.CaseSummaryRecord> cases,
            List<ExecutionSummaryReport.HealedLocatorRecord> heals,
            String summaryLatestHtmlPath,
            boolean noColor) {
        List<ExecutionSummaryReport.CaseSummaryRecord> failures = cases == null ? List.of()
                : cases.stream().filter(c -> "FAILED".equalsIgnoreCase(c.status())).toList();
        List<ExecutionSummaryReport.HealedLocatorRecord> healedList = heals == null ? List.of() : heals;
        if (failures.isEmpty() && healedList.isEmpty()) {
            return "";
        }
        StringBuilder sb = new StringBuilder();
        appendFailureDigest(sb, failures, summaryLatestHtmlPath);
        appendHealedDigest(sb, healedList);
        String raw = sb.toString();
        return noColor ? stripAnsi(raw) : raw;
    }

    private static void appendFailureDigest(
            StringBuilder sb, List<ExecutionSummaryReport.CaseSummaryRecord> failures, String summaryLatestHtmlPath) {
        if (failures.isEmpty()) {
            return;
        }
        sb.append("End-of-Run Triage Digest")
                .append(" (showing up to 5 of ").append(failures.size()).append(" failed)");
        failures.stream().limit(5).forEach(fail -> appendSingleFailure(sb, fail));
        if (summaryLatestHtmlPath != null && !summaryLatestHtmlPath.isBlank()) {
            sb.append("\nReport: ").append(summaryLatestHtmlPath);
        }
    }

    private static void appendSingleFailure(StringBuilder sb, ExecutionSummaryReport.CaseSummaryRecord fail) {
        sb.append("\n• [").append(fail.doctorCauseCategory()).append("] ")
                .append(fail.suite()).append('.').append(fail.displayName());
        if (!fail.failureHeadline().isBlank()) {
            String headline = fail.failureHeadline().length() > 140
                    ? fail.failureHeadline().substring(0, 137) + "..."
                    : fail.failureHeadline();
            sb.append("\n  Cause: ").append(headline);
        }
        if (!fail.expectedVsActualDiff().isBlank()) {
            sb.append("\n  Diff:  ").append(fail.expectedVsActualDiff());
        }
        if (!fail.rerunCommand().isBlank()) {
            sb.append("\n  Rerun: ").append(fail.rerunCommand());
        }
    }

    private static void appendHealedDigest(
            StringBuilder sb, List<ExecutionSummaryReport.HealedLocatorRecord> healedList) {
        if (healedList.isEmpty()) {
            return;
        }
        if (!sb.isEmpty()) {
            sb.append("\n");
        }
        sb.append("Healed Locators (Action Recommended): ").append(healedList.size());
        healedList.stream().limit(5).forEach(h -> {
            String site = h.sourceLocation().isBlank() ? "locator site" : h.sourceLocation();
            sb.append("\n• [HEALED] ").append(site)
                    .append(": ").append(h.originalLocator())
                    .append(" -> ").append(h.healedLocator());
        });
    }

    public static void logExecutionSummary(String total, String passed, String failed, String skipped) {
        createImportantReportEntry(prepareExecutionSummaryMessage(total, passed, failed, skipped));
        String latestPath = "";
        try {
            if (com.shaft.properties.internal.Properties.paths != null && com.shaft.properties.internal.Properties.paths.executionSummaryReport() != null) {
                latestPath = Path.of(com.shaft.properties.internal.Properties.paths.executionSummaryReport(), "latest.html").toAbsolutePath().normalize().toUri().toString();
            }
        } catch (RuntimeException ignored) {
            latestPath = "";
        }
        String triageDigest = prepareEndOfRunTriageDigest(
                ExecutionSummaryReport.getCaseRecordsSnapshot(),
                ExecutionSummaryReport.getHealedLocatorsSnapshot(),
                latestPath,
                isNoColor());
        if (!triageDigest.isBlank()) {
            createImportantReportEntry(triageDigest, "0".equals(failed == null ? "" : failed.trim()) ? Level.WARN : Level.ERROR);
        }
        if ("0".equals(total == null ? "" : total.trim())) {
            // A zero-test run is almost always a silent Surefire provider mismatch, not a real
            // empty suite: SHAFT ships the JUnit Platform, so a bare consumer pom auto-detects
            // the JUnit provider and never discovers TestNG classes. Say so loudly instead of
            // letting the build "pass" with nothing executed.
            createImportantReportEntry(ANSI_YELLOW
                    + "⚠ No tests were executed. If you expected TestNG tests to run, your build "
                    + "tool most likely picked the JUnit Platform test provider (SHAFT ships it), "
                    + "which does not discover TestNG classes.\n"
                    + "Fix for Maven: configure maven-surefire-plugin (3.5+) with an explicit "
                    + "org.apache.maven.surefire:surefire-testng plugin dependency, or generate a "
                    + "ready-made project with SHAFT's project creator.\n"
                    + "See https://docs.automatest.org/shaft/start/installation for a working pom.xml."
                    + ANSI_FG_DEFAULT);
        }
    }

    public static void logFinishedTestInformation(String className, String testMethodName, String testDescription, String testStatus) {
        logFinishedTestInformation(className, testMethodName, testDescription, testStatus, null);
    }

    public static void logFinishedTestInformation(String className, String testMethodName, String testDescription, String testStatus, Throwable failureReason) {
        StringBuilder reportMessage = new StringBuilder();

        String statusIndicator = switch (testStatus.toUpperCase()) {
            case "PASSED" -> "✓";
            case "FAILED", "FAILED (RETRIED)" -> "✗";
            case "SKIPPED" -> "⊘";
            default -> "●";
        };

        Level logLevel = switch (testStatus.toUpperCase()) {
            case "FAILED", "FAILED (RETRIED)" -> Level.ERROR;
            case "SKIPPED" -> Level.WARN;
            default -> Level.INFO;
        };

        reportMessage.append(statusIndicator).append(" Finished test method '").append(className).append(".").append(testMethodName).append("'.");
        if (!testDescription.isEmpty()) {
            reportMessage.append("\nDescription: '").append(testDescription).append("'");
        }
        reportMessage.append("\nStatus: ").append(testStatus);
        if (failureReason != null) {
            reportMessage.append("\n").append(FailureTraceReporter.redactThrowableText(failureReason,
                    FailureReporter.getRootCause(failureReason).trim()));
        }

        createImportantReportEntry(reportMessage.toString(), logLevel);
    }

    public static String formatStackTraceToLogEntry(Throwable t) {
        return formatStackTraceToLogEntry(t, false);
    }


    /**
     * Adds a new attachment using the input parameters provided. The attachment is
     * displayed as a step in the execution report. Used for Screenshots.
     *
     * @param attachmentType    the type of this attachment
     * @param attachmentName    the name of this attachment
     * @param attachmentContent the content of this attachment
     */
    public static void attach(String attachmentType, String attachmentName, InputStream attachmentContent) {
        createAttachment(attachmentType, attachmentName, attachmentContent);
    }

    /**
     * Adds a new attachment using the input parameters provided. The attachment is
     * displayed as a step in the execution report. Used for Screenshots.
     *
     * @param attachmentType    the type of this attachment
     * @param attachmentName    the name of this attachment
     * @param attachmentContent the content of this attachment
     */
    public static void attach(String attachmentType, String attachmentName, String attachmentContent) {
        if (!attachmentContent.trim().isEmpty()) {
            createAttachment(attachmentType, attachmentName,
                    new ByteArrayInputStream(ReportSecrets.redact(attachmentContent).getBytes(StandardCharsets.UTF_8)));
        } else {
            createLogEntry("Skipped report attachment '" + attachmentType + " - " + attachmentName + "' because its content was empty.", Level.DEBUG);
        }
    }

    /**
     * Returns the log of the current test, and attaches it in the end of the test
     * execution report.
     *
     * @param currentMethodName name of the current test method to be used in the attachment name
     * @param testLog           content of the text log to be used as the attachment value
     */
    public static void attachTestLog(String currentMethodName, String testLog) {
        if (!testLog.isBlank()) {
            createAttachment(SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE, "Current Method log: " + currentMethodName,
                    new ByteArrayInputStream(testLog.getBytes(StandardCharsets.UTF_8)));
        }
    }

    public static void attachEngineLog(String executionEndTimestamp) {
        String logFilePath = getLogFilePath();
        Path logFile = Path.of(logFilePath);
        boolean shouldAttachRetryDiagnostics = isRetryDiagnosticLoggingEnabledForCurrentThread();
        boolean shouldAttachFullLog = com.shaft.properties.internal.Properties.reporting != null && com.shaft.properties.internal.Properties.reporting.attachFullLog();
        if (shouldAttachFullLog || shouldAttachRetryDiagnostics) {
            var initialLoggingState = ReportManagerHelper.getDiscreteLogging();
            ReportManagerHelper.setDiscreteLogging(true);
            Path snapshot = null;
            try {
                if (logger == null) {
                    initializeLogger();
                } else {
                    ensureLoggerConfiguredForCurrentLogFile();
                }
                awaitAsyncLogDrain();
                if (!Files.isRegularFile(logFile) || Files.size(logFile) == 0) {
                    logDebugFileSetupFailure("Skipping engine log attachment because the log file is missing or empty: " + logFilePath);
                    return;
                }
                snapshot = createDeduplicatedLogSnapshot(logFile);
                AttachmentReporter.attachBasedOnFileType(SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE,
                        "Execution log: " + executionEndTimestamp,
                        snapshot,
                        SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE + " - Execution log: " + executionEndTimestamp);
                createLogEntry("Attached SHAFT engine execution log.", Level.DEBUG);
            } catch (Exception throwable) {
                logDebugFileSetupFailure("Could not read engine log attachment: " + logFilePath, throwable);
            } finally {
                if (shouldAttachRetryDiagnostics) {
                    completeRetryDiagnosticLoggingSession();
                }
                ReportManagerHelper.setDiscreteLogging(initialLoggingState);
                if (snapshot != null) {
                    try {
                        Files.deleteIfExists(snapshot);
                    } catch (IOException e) {
                        logDebugFileSetupFailure("Could not delete temporary engine log snapshot: " + snapshot, e);
                    }
                }
            }
        }
    }

    private static void awaitAsyncLogDrain() {
        long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(ASYNC_LOG_DRAIN_TIMEOUT_MILLIS);
        AsyncAppender asyncLogFileAppender = getAsyncLogFileAppender();
        while (asyncLogFileAppender != null && asyncLogFileAppender.getQueueSize() > 0 && System.nanoTime() < deadline) {
            LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(5));
        }
    }

    private static AsyncAppender getAsyncLogFileAppender() {
        try {
            LoggerContext context = (LoggerContext) LogManager.getContext(false);
            org.apache.logging.log4j.core.Appender appender =
                    context.getConfiguration().getAppender(ASYNC_LOGFILE_APPENDER_NAME);
            return appender instanceof AsyncAppender asyncAppender ? asyncAppender : null;
        } catch (Exception e) {
            return null;
        }
    }

    private static Path createDeduplicatedLogSnapshot(Path logFile) throws IOException {
        Path snapshot = Files.createTempFile("shaft-engine-log-", ".txt");
        try (BufferedReader reader = Files.newBufferedReader(logFile, StandardCharsets.UTF_8);
             BufferedWriter writer = Files.newBufferedWriter(snapshot, StandardCharsets.UTF_8)) {
            String previousLine = null;
            String currentLine;
            while ((currentLine = reader.readLine()) != null) {
                if (!currentLine.equals(previousLine)) {
                    writer.write(currentLine);
                    writer.newLine();
                    previousLine = currentLine;
                }
            }
        }
        return snapshot;
    }

    /**
     * Removes only immediately repeated lines from the engine log before attaching it to Allure.
     * Non-consecutive repeated lines are preserved because they can represent distinct events.
     *
     * @param engineLog raw engine log bytes
     * @return processed log bytes with consecutive duplicate lines collapsed
     */
    private static byte[] deduplicateConsecutiveLogLines(byte[] engineLog) {
        if (engineLog.length == 0) {
            return new byte[0];
        }
        var deduplicated = new StringBuilder(engineLog.length);
        String previousLine = null;
        for (String currentLine : new String(engineLog, StandardCharsets.UTF_8).split("\\R", -1)) {
            if (!currentLine.equals(previousLine)) {
                deduplicated.append(currentLine).append(System.lineSeparator());
                previousLine = currentLine;
            }
        }
        return deduplicated.toString().getBytes(StandardCharsets.UTF_8);
    }

    public static void attachIssuesLog(String executionEndTimestamp) {
        String issueSummary = prepareIssuesLog();
        if (!issuesLog.get().trim().isEmpty()) {
            boolean hasFailingTestIssues = failedTestsWithoutOpenIssuesCounter.get() > 0
                    || openIssuesForFailedTestsCounter.get() > 0;
            log(issueSummary,
                    Collections.singletonList(
                            Arrays.asList(SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE, "Issues log CSV: " + executionEndTimestamp,
                                    new ByteArrayInputStream(issuesLog.get().trim().getBytes(StandardCharsets.UTF_8)))),
                    hasFailingTestIssues ? CheckpointStatus.FAIL : CheckpointStatus.PASS);
        }
    }

    /**
     * Framework frames contain {@code shaft} in the class name. Deliberate test packages under
     * {@code com.shaft.test.} must still count as callers after the unit-test package migration (#7625).
     */
    private static boolean isFrameworkInternalClass(String className) {
        if (className.startsWith("com.shaft.test.")) {
            return false;
        }
        return className.contains("shaft");
    }

    public static String getCallingMethodFullName() {
        return STACK_WALKER.walk(frames -> frames
                .filter(frame -> !isFrameworkInternalClass(frame.getClassName()))
                .findFirst()
                .map(frame -> frame.getMethodName().isEmpty()
                        ? frame.getClassName()
                        : frame.getClassName() + "." + frame.getMethodName())
                .orElse(""));
    }

    public static String getCallingClassFullName() {
        StackTraceElement[] callingStack = Thread.currentThread().getStackTrace();
        var getCallingClassFullName = new StringBuilder();
        for (var i = 1; i < callingStack.length; i++) {
            String className = callingStack[i].getClassName();
            if (!isFrameworkInternalClass(className)
                    && !className.equals("org.openqa.selenium.support.ui.FluentWait")) {
                getCallingClassFullName.append(className);
                break;
            }
        }
        return getCallingClassFullName.toString();
    }

    public static String getTestClassName() {
        return ReportContext.getTestClassName();
    }

    public static String getTestMethodName() {
        String methodName = ReportContext.getTestMethodName();
        if (!methodName.isBlank()) {
            return methodName;
        } else if (TestFrameworkBridge.getCucumberLastScenarioName() != null) {
            // this happens in case of native cucumber execution without TestNG Test Runner
            return JavaHelper.removeSpecialCharacters(TestFrameworkBridge.getCucumberLastScenarioName());
        } else {
            // this happens in case of JUnit Test Runner
            return TestFrameworkBridge.getJunitTestName();
        }
    }

    public static void setTestCaseName(String scenarioName) {
        Allure.getLifecycle().updateTest(testResult -> testResult.setName(scenarioName));
        if (!"".equals(featureName)) {
            Allure.getLifecycle().updateTest(testResult -> testResult.setFullName(featureName + ": " + scenarioName));
        }
    }

    public static void setTestCaseDescription(String scenarioSteps) {
        if (scenarioSteps.contains("و")) {
            Allure.getLifecycle().updateTest(testResult -> testResult.setDescriptionHtml("<p dir='rtl'>" + scenarioSteps + "</p>"));
        } else {
            Allure.getLifecycle().updateTest(testResult -> testResult.setDescriptionHtml("<p dir='ltr'>" + scenarioSteps + "</p>"));
        }
    }

    public static Boolean isCurrentTestPassed() {
        Status currentStatus = ReportContext.getStatus();
        if (currentStatus != null) {
            return Status.PASSED.equals(currentStatus);
        } else if (TestFrameworkBridge.getCucumberLastStepOk() != null) {
            // this happens in case of native cucumber execution without TestNG Test Runner
            return TestFrameworkBridge.getCucumberLastStepOk();
        } else {
            // this happens in case of JUnit Test Runner
            return TestFrameworkBridge.getJunitLastTestOk();
        }
    }

    public static void setFeatureName(String featureName) {
        ReportManagerHelper.featureName = featureName;
    }

    private static String formatStackTraceToLogEntry(Throwable t, boolean isCause) {
        var logBuilder = new StringBuilder();
        if (t != null) {
            StackTraceElement[] trace = t.getStackTrace();
            if (isCause) {
                logBuilder.append(System.lineSeparator()).append("Caused by: ");
            }
            logBuilder.append(t.getClass().getName()).append(":").append(" ").append(t.getMessage()).append(System.lineSeparator());
            for (StackTraceElement stackTraceElement : trace) {
                logBuilder.append(" ").append(stackTraceElement.toString()).append(System.lineSeparator());
            }
            logBuilder.append(formatStackTraceToLogEntry(t.getCause(), true));
        }
        return logBuilder.toString();
    }

    private static String normalizeLogText(String logText) {
        return logText == null ? "null" : sanitizeControlCharacters(ReportSecrets.redact(logText.trim()));
    }

    /**
     * Escapes raw ASCII control bytes (NUL and friends) that occasionally leak into log
     * text from JDK exception messages -- e.g. {@link java.nio.file.InvalidPathException}
     * echoes an offending path verbatim, embedded NUL byte and all (#3807). A literal NUL
     * reaching the console/log file flips log-scraping tools like ripgrep into binary mode
     * and silently truncates every search past that point, so control bytes are replaced
     * with a visible {@code \xNN} escape here -- the single sink every console/log-file log
     * line passes through -- rather than at each call site. Tab, newline, and carriage
     * return are real formatting and are left untouched.
     *
     * @param text the trimmed log text to sanitize
     * @return the same text with unsafe control bytes replaced by visible escapes
     */
    private static String sanitizeControlCharacters(String text) {
        StringBuilder sanitized = null;
        for (int i = 0; i < text.length(); i++) {
            char character = text.charAt(i);
            boolean isUnsafeControlCharacter = character < 0x20 && character != '\t' && character != '\n' && character != '\r'
                    || character == 0x7F;
            if (isUnsafeControlCharacter) {
                if (sanitized == null) {
                    sanitized = new StringBuilder(text.length() + 16).append(text, 0, i);
                }
                sanitized.append(String.format("\\x%02X", (int) character));
            } else if (sanitized != null) {
                sanitized.append(character);
            }
        }
        return sanitized == null ? text : sanitized.toString();
    }

    public static void createLogEntry(String logText, Level loglevel) {
        if (com.shaft.properties.internal.Properties.reporting != null && !com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            String timestamp = TIMESTAMP_FORMATTER.format(ZonedDateTime.now());
            String normalizedLogText = normalizeLogText(logText);
            String log = REPORT_MANAGER_PREFIX + normalizedLogText + " @" + timestamp;
            ReportContext.append(log);
            if (logger == null && com.shaft.properties.internal.Properties.isInitialized()) {
                initializeLogger();
            }
            boolean emitToConsole = !"minimal".equals(consoleVerbosityMode())
                    || (loglevel != null && loglevel.isMoreSpecificThan(Level.WARN));
            if (emitToConsole && logger != null) {
                logger.log(loglevel, normalizedLogText);
            }
            createDebugCompanionLogEntry(normalizedLogText, loglevel);
            writeToDebugLogFileIfEnabled(normalizedLogText, loglevel);
        }
    }

    private static void createLogEntry(String logText, boolean addToConsoleLog) {
        if (!com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            String timestamp = TIMESTAMP_FORMATTER.format(ZonedDateTime.now());
            String normalizedLogText = normalizeLogText(logText);
            String log = REPORT_MANAGER_PREFIX + normalizedLogText + " @" + timestamp;
            ReportContext.append(log);
            if (addToConsoleLog) {
                if (logger == null && com.shaft.properties.internal.Properties.isInitialized()) {
                    initializeLogger();
                }
                if (logger != null && !"minimal".equals(consoleVerbosityMode())) {
                    logger.log(Level.INFO, normalizedLogText);
                }
                createDebugCompanionLogEntry(normalizedLogText, Level.INFO);
                writeToDebugLogFileIfEnabled(normalizedLogText, Level.INFO);
            }
        }
    }

    private static String addSpacing(String log) {
        StringBuilder augmentedText = new StringBuilder();

        augmentedText.append(LINE_SEPARATOR);
        for (String line : log.split("\n")) {
            String trimmed = line.trim();
            var spaces = Math.round((float) (SEPARATOR_WIDTH - trimmed.length()) / 2);
            if (spaces > 0) {
                String padding = " ".repeat(spaces);
                augmentedText.append(padding).append(trimmed).append(padding);
            } else {
                augmentedText.append(trimmed);
            }
            augmentedText.append(LINE_SEPARATOR);
        }
        return augmentedText.toString();
    }

    private static String createSeparator(char ch) {
        if (ch == '═') {
            return SEPARATOR_DOUBLE_LINE;
        }
        return String.valueOf(ch).repeat(SEPARATOR_WIDTH);
    }

    private static void createImportantReportEntry(String logText) {
        createImportantReportEntry(logText, Level.INFO);
    }

    private static void createImportantReportEntry(String logText, Level loglevel) {
        if (com.shaft.properties.internal.Properties.reporting != null && com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            return;
        }
        boolean noColor = isNoColor();
        String color = noColor ? "" : switch (loglevel.name()) {
            case "WARN" -> ANSI_BOLD_YELLOW;
            case "ERROR" -> ANSI_BOLD_RED;
            default -> ANSI_BOLD_CYAN;
        };
        String reset = noColor ? "" : ANSI_RESET;
        String rawBody = noColor ? stripAnsi(logText.trim()) : logText.trim();

        String log = System.lineSeparator() +
                color +
                createSeparator('═') +
                addSpacing(rawBody) +
                color +
                createSeparator('═') +
                System.lineSeparator() +
                reset;

        ReportContext.append(log);
        if (logger == null) {
            initializeLogger();
        }
        logger.log(loglevel, log);
        createDebugCompanionLogEntry(logText.trim(), loglevel);
        writeToDebugLogFileIfEnabled(logText.trim(), loglevel);
    }

    /**
     * Emits the DEBUG companion entry required for each SHAFT action log without
     * creating a duplicate DEBUG entry when the original log is already DEBUG level.
     *
     * @param logText     the action log text to include in the diagnostic entry
     * @param sourceLevel the level of the original action log entry
     */
    private static void createDebugCompanionLogEntry(String logText, Level sourceLevel) {
        if (!Level.DEBUG.equals(sourceLevel)) {
            boolean debugLoggingEnabled = logger != null && logger.isDebugEnabled();
            if (!debugLoggingEnabled && !debugFileLoggingEnabled) {
                return;
            }
            String caller = getCallingMethodFullName();
            String debugLogText = caller == null || caller.isBlank()
                    ? "Debug action details: " + logText
                    : "Debug action details [caller=" + caller + "]: " + logText;
            if (debugLoggingEnabled) {
                logger.debug(debugLogText);
            }
            writeToDebugLogFileIfEnabled(debugLogText, Level.DEBUG);
        }
    }

    /**
     * Formats logText and adds timestamp, then logs it as a step in the execution
     * report.
     *
     * @param logText the text that needs to be logged in this action
     */
    public static void writeStepToReport(String logText) {
        Status stepStatus = getStepStatus();
        if (shouldSuppressStep(stepStatus)) {
            return;
        }
        createLogEntry(logText, true);
        writeOrReuseAllureStep(logText, stepStatus, null);
    }

    /**
     * Formats logText and adds timestamp at the specified log level, then logs it as a step in the execution
     * report.
     *
     * @param logText  the text that needs to be logged in this action
     * @param logLevel the log level to use for the console log entry
     */
    public static void writeStepToReport(String logText, Level logLevel) {
        Status stepStatus = getStepStatus();
        if (shouldSuppressStep(stepStatus)) {
            return;
        }
        createLogEntry(logText, logLevel);
        writeOrReuseAllureStep(logText, stepStatus, null);
    }

    /**
     * Formats logText and adds timestamp, then logs it as a step in the execution
     * report with an explicitly provided step status.
     *
     * @param logText    the text that needs to be logged in this action
     * @param logLevel   the log level to use for the console log entry
     * @param stepStatus the exact status to render for this step in the execution report
     */
    public static void writeStepToReport(String logText, Level logLevel, Status stepStatus) {
        if (shouldSuppressStep(stepStatus)) {
            return;
        }
        createLogEntry(logText, logLevel);
        writeOrReuseAllureStep(logText, stepStatus, null);
    }

    /**
     * Formats logText and adds timestamp, then logs it as a step in the execution
     * report with an explicitly provided step status and a real start timestamp, so
     * the step reflects the actual duration of the work it summarizes instead of
     * rendering as a zero-duration entry.
     *
     * @param logText         the text that needs to be logged in this action
     * @param logLevel        the log level to use for the console log entry
     * @param stepStatus      the exact status to render for this step in the execution report
     * @param stepStartMillis epoch milliseconds at which the summarized work started
     */
    public static void writeStepToReport(String logText, Level logLevel, Status stepStatus, long stepStartMillis) {
        if (shouldSuppressStep(stepStatus)) {
            return;
        }
        createLogEntry(logText, logLevel);
        if (isInsideOpenAllureStep()) {
            updateCurrentStepStatus(stepStatus);
            return;
        }
        var lifecycle = Allure.getLifecycle();
        var stepKey = AllureExternalKey.of(ReportManagerHelper.class, UUID.randomUUID().toString());
        lifecycle.startStep(stepKey, new StepResult().setName(logText).setStatus(stepStatus));
        lifecycle.updateStep(stepKey, step -> step.setStart(stepStartMillis));
        lifecycle.stopStep();
    }

    private static Status getStepStatus() {
        Status currentStatus = ReportContext.getStatus();
        return currentStatus == null ? Status.PASSED : currentStatus;
    }

    static void writeStepToReport(String logText, List<List<Object>> attachments, CheckpointStatus status) {
        Status stepStatus = status == CheckpointStatus.FAIL ? Status.FAILED : Status.PASSED;
        if (shouldSuppressStep(stepStatus)) {
            return;
        }
        createLogEntry(logText, true);
        writeOrReuseAllureStep(logText, stepStatus, attachments);
    }

    private static boolean shouldSuppressStep(Status stepStatus) {
        if (com.shaft.properties.internal.Properties.reporting == null || !com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            return false;
        }
        return stepStatus != Status.FAILED && stepStatus != Status.BROKEN;
    }

    private static boolean isInsideOpenAllureStep() {
        var lifecycle = Allure.getLifecycle();
        var current = lifecycle.getCurrentExecutableKey();
        var testCase = lifecycle.getCurrentRootKey();
        return current.isPresent() && testCase.isPresent() && !current.get().equals(testCase.get());
    }

    private static void updateCurrentStepStatus(Status stepStatus) {
        if (stepStatus != Status.FAILED && stepStatus != Status.BROKEN) {
            return;
        }
        Allure.getLifecycle().updateStep(update -> update.setStatus(stepStatus));
    }

    private static void writeOrReuseAllureStep(String logText, Status stepStatus, List<List<Object>> attachments) {
        var lifecycle = Allure.getLifecycle();
        if (isInsideOpenAllureStep()) {
            attach(attachments);
            updateCurrentStepStatus(stepStatus);
            return;
        }
        var stepKey = AllureExternalKey.of(ReportManagerHelper.class, UUID.randomUUID().toString());
        lifecycle.startStep(stepKey, new StepResult().setName(logText).setStatus(stepStatus));
        try {
            attach(attachments);
            if (stepStatus == Status.FAILED || stepStatus == Status.BROKEN) {
                lifecycle.updateStep(stepKey, update -> {
                    update.setStatus(stepStatus);
                    if (attachments != null) {
                        for (List<Object> attachment : attachments) {
                            if (attachment != null && attachment.size() > 2 && attachment.get(2) != null) {
                                String trace = update.getStatusDetails() == null
                                        ? attachment.get(2).toString()
                                        : update.getStatusDetails().getTrace() + System.lineSeparator() + attachment.get(2).toString();
                                StatusDetails details = update.getStatusDetails() == null ? new StatusDetails() : update.getStatusDetails();
                                details.setTrace(trace.trim());
                                update.setStatusDetails(details);
                            }
                        }
                    }
                });
            }
        } finally {
            lifecycle.stopStep();
        }
    }

    private static void createAttachment(String attachmentType, String attachmentName, InputStream attachmentContent) {
        if (attachmentContent == null) {
            return;
        }
        var byteArrayOutputStream = new ByteArrayOutputStream();
        try (InputStream in = attachmentContent) {
            in.transferTo(byteArrayOutputStream);
        } catch (IOException e) {
            var error = "Could not create report attachment.";
            if (logger == null) {
                initializeLogger();
            }
            logger.error(error, e);
            ReportContext.append(error);
            return;
        }
        String attachmentDescription = attachmentType + " - " + attachmentName;
        AttachmentReporter.attachBasedOnFileType(attachmentType, attachmentName, byteArrayOutputStream, attachmentDescription);
        logAttachmentAction(attachmentType, attachmentName, byteArrayOutputStream);
    }

    private static void logAttachmentAction(String attachmentType, String attachmentName, ByteArrayOutputStream attachmentContent) {
        if (attachmentType.contains(SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE)) {
            return;
        }
        createLogEntry("Attached report artifact '" + attachmentType + " - " + attachmentName + "'.", Level.DEBUG);
        if (debugMode && !attachmentType.contains(SHAFT_ENGINE_LOGS_ATTACHMENT_TYPE)
                && !attachmentType.equalsIgnoreCase("Selenium WebDriver Logs")
                && !attachmentType.toLowerCase().contains("screenshot")
                && !attachmentType.toLowerCase().contains("recording") && !attachmentType.toLowerCase().contains("gif")
                && !attachmentType.toLowerCase().contains("engine logs")) {
            String timestamp = TIMESTAMP_FORMATTER.format(ZonedDateTime.now());

            byte[] contentBytes = attachmentContent.toByteArray();
            int echoedLength = Math.min(contentBytes.length, MAX_ATTACHMENT_DEBUG_ECHO_BYTES);
            String theString = new String(contentBytes, 0, echoedLength, StandardCharsets.UTF_8);
            if (contentBytes.length > echoedLength) {
                theString += System.lineSeparator() + "... [truncated attachment debug echo at "
                        + MAX_ATTACHMENT_DEBUG_ECHO_BYTES + " of " + contentBytes.length + " bytes]";
            }
            if (!theString.isEmpty()) {
                String logEntry = REPORT_MANAGER_PREFIX + "Attachment debug content @" + timestamp
                        + System.lineSeparator() + theString + System.lineSeparator();
                if (logger == null) {
                    initializeLogger();
                }
                logger.debug(logEntry);
            }
        }
    }

    public static boolean isInternalStep() {
        return STACK_WALKER.walk(frames -> frames.skip(2).findFirst()
                .map(frame -> frame.getClassName().contains("shaft"))
                .orElse(false));
    }

    /**
     * Adds a new attachment using the input parameters provided. The attachment is
     * displayed as a step in the execution report. Used for Screenshots.
     *
     * @param attachmentType    the type of this attachment
     * @param attachmentName    the name of this attachment
     * @param attachmentContent the content of this attachment
     */
    @Step("Attachment: {attachmentType} - {attachmentName}")
    public static void attachAsStep(String attachmentType, String attachmentName, InputStream attachmentContent) {
        createAttachment(attachmentType, attachmentName, attachmentContent);
    }

    public static void cleanExecutionSummaryReportDirectory() {
        if (com.shaft.properties.internal.Properties.reporting.cleanSummaryReportsDirectoryBeforeExecution()) {
            ReportManager.logDiscrete("Preparing the execution summary report directory.");
            String normalizedFolderPath = normalizeConfiguredFolderPath(com.shaft.properties.internal.Properties.paths.executionSummaryReport());
            if (normalizedFolderPath.isBlank()) {
                return;
            }
            InternalCliBridge.files().deleteFolder(normalizedFolderPath);
        }
    }

    private static String normalizeConfiguredFolderPath(String folderPath) {
        if (folderPath == null || folderPath.isBlank()) {
            return "";
        }
        char lastCharacter = folderPath.charAt(folderPath.length() - 1);
        if (lastCharacter == '/' || lastCharacter == '\\') {
            return folderPath.substring(0, folderPath.length() - 1);
        }
        return folderPath;
    }

    public static void openExecutionSummaryReportAfterExecution() {
        if (com.shaft.properties.internal.Properties.reporting.openExecutionSummaryReportAfterExecution()) {
            if (SystemUtils.IS_OS_WINDOWS) {
                InternalCliBridge.terminal().performTerminalCommand(".\\" + com.shaft.properties.internal.Properties.paths.executionSummaryReport() + "ExecutionSummaryReport_*.html");
            } else {
                InternalCliBridge.terminal().performTerminalCommand("open ./" + com.shaft.properties.internal.Properties.paths.executionSummaryReport() + "ExecutionSummaryReport_*.html");
            }
        }
    }

    public static void log(String logText, List<List<Object>> attachments, CheckpointStatus status) {
        if (!com.shaft.properties.internal.Properties.reporting.disableLogging()) {
            boolean hasAttachments = attachments != null && !attachments.isEmpty()
                    && (attachments.size() > 1 || (attachments.getFirst() != null && !attachments.getFirst().isEmpty()));
            if (hasAttachments) {
                writeStepToReport(logText, attachments, status);
            } else {
                writeStepToReport(logText,
                        status == CheckpointStatus.FAIL ? Level.ERROR : Level.INFO,
                        status == CheckpointStatus.FAIL ? Status.FAILED : Status.PASSED);
            }
        }
    }

    public static void logNestedSteps(String logText, List<String> customLogMessages, List<List<Object>> attachments,
                                      CheckpointStatus status, CheckpointType type) {
        boolean shouldLog = (type.equals(CheckpointType.VERIFICATION) && status.equals(CheckpointStatus.FAIL))
                || !com.shaft.properties.internal.Properties.reporting.disableLogging();
        if (!shouldLog) {
            return;
        }
        String customMessage = customLogMessages != null && !customLogMessages.isEmpty()
                ? customLogMessages.getFirst().trim() : "";
        if (!customMessage.isEmpty()) {
            logCustomCheckpoint(logText, customLogMessages.getFirst(), attachments, status, type);
        } else {
            logDefaultCheckpoint(logText, attachments, status, type);
        }
    }

    private static void logCustomCheckpoint(
            String logText, String rawCustom, List<List<Object>> attachments,
            CheckpointStatus status, CheckpointType type) {
        String prefix = (type == CheckpointType.VERIFICATION ? "Verification " : "Assertion ")
                + (status == CheckpointStatus.PASS ? "Passed: " : "Failed: ");
        String customLogText = prefix + rawCustom;
        ReportManager.logDiscrete(logText);
        if (attachments != null && !attachments.isEmpty()) {
            writeNestedStepsToReport(customLogText, attachments);
        } else {
            writeNestedStepsToReport(customLogText);
        }
        CheckpointCounter.increment(type, rawCustom, status);
        ExecutionSummaryReport.validationsIncrement(status);
    }

    private static void logDefaultCheckpoint(
            String logText, List<List<Object>> attachments, CheckpointStatus status, CheckpointType type) {
        if (attachments != null && !attachments.isEmpty() && !attachments.getFirst().isEmpty()) {
            writeStepToReport(logText, attachments, status);
        } else {
            writeStepToReport(logText,
                    status == CheckpointStatus.FAIL ? Level.ERROR : Level.INFO,
                    status == CheckpointStatus.FAIL ? Status.FAILED : Status.PASSED);
        }
        CheckpointCounter.increment(type, logText, status);
        ExecutionSummaryReport.validationsIncrement(status);
    }

    public static void logNestedSteps(String logText, List<List<Object>> attachments) {
        writeNestedStepsToReport(logText, attachments);
    }

    public static void attach(List<List<Object>> attachments) {
        if (attachments != null && !attachments.isEmpty()) {
            attachments.forEach(attachment -> {
                if (attachment != null && !attachment.isEmpty() && attachment.get(2)!=null && attachment.get(2).getClass().toString().toLowerCase().contains("string")
                        && !attachment.get(2).getClass().toString().contains("StringInputStream")) {
                    if (!attachment.get(2).toString().isEmpty()) {
                        attach(attachment.get(0).toString(), attachment.get(1).toString(),
                                attachment.get(2).toString());
                    }
                } else if (attachment != null && !attachment.isEmpty()) {
                    if (attachment.get(2) instanceof byte[]) {
                        attach(attachment.get(0).toString(), attachment.get(1).toString(), new ByteArrayInputStream((byte[]) attachment.get(2)));
                    } else {
                        attach(attachment.get(0).toString(), attachment.get(1).toString(), (InputStream) attachment.get(2));
                    }
                }
            });
        }
    }

    @Step("{customLog}")
    private static void writeNestedStepsToReport(String customLog, List<List<Object>> attachments) {
        createLogEntry(customLog, false);
        attach(attachments);
    }

    @Step("{customLog}")
    private static void writeNestedStepsToReport(String customLog) {
        createLogEntry(customLog, false);
    }

    /**
     * Format an exception message and stack trace, and calls attach to add it as a
     * log entry.
     *
     * @param throwable the throwable (exception or error) that will be logged in this
     *                  action
     */
    public static void log(Throwable throwable) {
        String logText;
        logText = formatStackTraceToLogEntry(throwable);
        if (throwable.getMessage() != null) {
            log("Exception occurred with message: " + throwable.getMessage().split("\n")[0].trim() + ".",
                    Collections.singletonList(Arrays.asList("Exception Stack Trace", throwable.getClass().getName(), logText)),
                    CheckpointStatus.FAIL);
        } else {
            log("Exception occurred.",
                    Collections.singletonList(Arrays.asList("Exception Stack Trace", throwable.getClass().getName(), logText)),
                    CheckpointStatus.FAIL);
        }
    }

    public static void logDiscrete(Throwable t) {
        createLogEntry(formatStackTraceToLogEntry(t), Level.ERROR);
    }

    public static void logDiscrete(Throwable t, org.apache.logging.log4j.Level logLevel) {
        createLogEntry(formatStackTraceToLogEntry(t), logLevel);
    }

    /**
     * Creates a custom log entry that will not be added as a step in the execution report, but you can see it in the attached execution log txt file
     *
     * @param logText  the text that will be logged by action
     * @param logLevel Level.ERROR, TRACE, INFO, WARN, DEBUG, FATAL
     */
    public static void logDiscrete(String logText, org.apache.logging.log4j.Level logLevel) {
        createLogEntry(logText, logLevel);
    }

    public static String getExecutionDuration(long startTime, long endTime) {
        long durationWithMillis = Math.max(0, endTime - startTime);

        String duration = "";
        if (durationWithMillis < 1000) {
            duration = durationWithMillis + " millis";
        } else if (durationWithMillis >= 1000 && durationWithMillis < 60000) {
            duration = String.format("%02d sec, %02d millis",
                    TimeUnit.MILLISECONDS.toSeconds(durationWithMillis),
                    TimeUnit.MILLISECONDS.toMillis(durationWithMillis) - TimeUnit.SECONDS.toMillis(TimeUnit.MILLISECONDS.toSeconds(durationWithMillis))
            );
        } else if (durationWithMillis >= 60000 && durationWithMillis < 3600000) {
            duration = String.format("%02d min, %02d sec",
                    TimeUnit.MILLISECONDS.toMinutes(durationWithMillis),
                    TimeUnit.MILLISECONDS.toSeconds(durationWithMillis) - TimeUnit.MINUTES.toSeconds(TimeUnit.MILLISECONDS.toMinutes(durationWithMillis))
            );
        } else if (durationWithMillis >= 3600000) {
            duration = String.format("%02d hr, %02d min",
                    TimeUnit.MILLISECONDS.toHours(durationWithMillis),
                    TimeUnit.MILLISECONDS.toMinutes(durationWithMillis) - TimeUnit.HOURS.toMinutes(TimeUnit.MILLISECONDS.toHours(durationWithMillis))
            );
        }
        return duration;
    }
}
