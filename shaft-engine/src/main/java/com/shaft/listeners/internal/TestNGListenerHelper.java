package com.shaft.listeners.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.enums.internal.Screenshots;
import com.shaft.gui.internal.image.AnimatedGifManager;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.video.RecordManager;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import com.shaft.tools.io.internal.ExecutionSummaryReport;
import com.shaft.tools.io.internal.FailureDiagnosticsReporter;
import com.shaft.tools.io.internal.FailureTraceReporter;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.validation.internal.ValidationsExecutor;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.TestFrameworkBridge;
import io.qameta.allure.Issue;
import io.qameta.allure.Issues;
import org.openqa.selenium.Platform;
import org.openqa.selenium.remote.Browser;
import org.testng.*;
import org.testng.internal.ConfigurationMethod;
import org.testng.xml.XmlClass;
import org.testng.xml.XmlSuite;
import org.testng.xml.XmlTest;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.ConcurrentModificationException;
import java.util.List;
import java.util.Map;

/**
 * Provides TestNG lifecycle helper operations for logging, artifact attachment, and suite shaping.
 */
public class TestNGListenerHelper {

    private static XmlTest xmlTest;

    static {
        TestFrameworkBridge.registerTestNgProbes(
                () -> getXmlTest() != null,
                () -> {
                    XmlTest active = getXmlTest();
                    return active == null ? Map.of() : active.getAllParameters();
                },
                () -> getTestName());
    }

    /**
     * Returns the active TestNG XML test definition when available.
     *
     * @return current {@link XmlTest}, or {@code null} outside TestNG method execution
     */
    public static XmlTest getXmlTest() {
        return xmlTest;
    }

    /**
     * Stores the active TestNG XML test definition for suite parameter lookups.
     *
     * @param activeXmlTest current {@link XmlTest}
     */
    public static void setXmlTest(XmlTest activeXmlTest) {
        xmlTest = activeXmlTest;
        TestFrameworkBridge.setTestNgXmlParameters(activeXmlTest == null ? null : activeXmlTest.getAllParameters());
    }

    private static final List<ITestResult> beforeMethods = Collections.synchronizedList(new ArrayList<>());
    private static final List<ITestResult> afterMethods = Collections.synchronizedList(new ArrayList<>());
    private static final ThreadLocal<String> testName = new ThreadLocal<>();

    /**
     * Stores the total number of tests in the current suite when applicable.
     *
     * @param testSuite current TestNG suite
     */
    public static void setTotalNumberOfTests(ISuite testSuite) {
        setTotalNumberOfTests(testSuite.getAllMethods());
    }

    private static void setTotalNumberOfTests(List<ITestNGMethod> testSuiteMethods) {
        // This condition checks to confirm that this is not a cucumber test runner instance
        // If this condition is removed the total number of tests will be zero because the cucumber
        // test runner doesn't have any test methods
        if (!(testSuiteMethods.size() == 1 && testSuiteMethods.getFirst().getMethodName().equals("runScenario"))) {
            ReportManagerHelper.setTotalNumberOfTests(testSuiteMethods.size());
        }
    }

    /**
     * Attaches any pending before/after configuration artifacts.
     */
    public static void attachConfigurationMethods() {
        attachBeforeConfigurationMethods();
        attachAfterConfigurationMethods();
    }

    /**
     * Updates cached configuration results for later artifact attachment.
     *
     * @param iTestResult current TestNG result
     */
    public static void updateConfigurationMethods(ITestResult iTestResult) {
        updateBeforeConfigurationMethods(iTestResult);
        updateAfterConfigurationMethods(iTestResult);
    }

    private static void attachBeforeConfigurationMethods() {
        synchronized (beforeMethods) {
            if (!beforeMethods.isEmpty()) {
                TestNGListenerHelper.attachTestArtifacts(beforeMethods.get(beforeMethods.size() > 1 ? beforeMethods.size() - 1 : 0));
                beforeMethods.clear();
            }
        }
    }

    private static void updateBeforeConfigurationMethods(ITestResult iTestResult) {
        if (iTestResult != null) {
            if (iTestResult.getMethod().isBeforeMethodConfiguration() || iTestResult.getMethod().isBeforeTestConfiguration()
                    || iTestResult.getMethod().isBeforeClassConfiguration() || iTestResult.getMethod().isBeforeSuiteConfiguration()) {
                // get test result and store it for later processing
                beforeMethods.add(iTestResult);
            }
        }
    }

    private static void attachAfterConfigurationMethods() {
        synchronized (afterMethods) {
            if (!afterMethods.isEmpty()) {
                TestNGListenerHelper.attachTestArtifacts(afterMethods.get(afterMethods.size() > 1 ? afterMethods.size() - 1 : 0));
                afterMethods.clear();
            }
        }
    }

    private static void updateAfterConfigurationMethods(ITestResult iTestResult) {
        if (iTestResult != null) {
            if (iTestResult.getMethod().isAfterMethodConfiguration() || iTestResult.getMethod().isAfterTestConfiguration()
                    || iTestResult.getMethod().isAfterClassConfiguration() || iTestResult.getMethod().isAfterSuiteConfiguration()) {
                // get test result and store it for later processing
                afterMethods.add(iTestResult);
            }
        }
    }

    public static void updateTestMethods(ITestResult iTestResult) {
        if (iTestResult.getMethod().isTest()) {
            // get test result and store it for later processing
            TestNGListenerHelper.attachTestArtifacts(iTestResult);
        }
    }

    /**
     * Gets the current logical test name for the active thread.
     *
     * @return the current test name, or {@code null} if not set
     */
    public static String getTestName() {
        return testName.get();
    }

    /**
     * Stores the throwable from the most recent configuration method (e.g. {@code @BeforeMethod})
     * failure on this thread, so that the Allure lifecycle listener can later promote a SKIPPED
     * test result to BROKEN when the skip was caused by this failure.
     *
     * @param throwable the exception thrown by the failing configuration method, or {@code null}
     *                  to clear any previously stored failure
     */
    public static void setPendingConfigFailure(Throwable throwable) {
        ExecutionFailureContext.setPendingConfigFailure(throwable);
    }

    /**
     * Returns and clears the configuration-method failure throwable stored for the current thread.
     *
     * @return the throwable set by the most recent {@link #setPendingConfigFailure} call, or
     *         {@code null} if none is pending
     */
    public static Throwable getAndClearPendingConfigFailure() {
        return ExecutionFailureContext.getAndClearPendingConfigFailure();
    }

    /**
     * Stores the current XML test name for the active thread.
     *
     * @param iTestContext current TestNG context
     */
    public static void setTestName(ITestContext iTestContext) {
        String name = iTestContext.getCurrentXmlTest().getName();
        testName.set(name);
        TestFrameworkBridge.setTestNgTestName(name);
    }

    /**
     * Removes thread-local state held by this helper, preventing memory leaks
     * in pooled thread environments.
     */
    public static void cleanup() {
        testName.remove();
        TestFrameworkBridge.clearTestNgTestName();
        LocatorBuilder.cleanup();
    }

    /**
     * Expands suites for cross-browser execution according to configured mode.
     *
     * @param suites mutable list of TestNG suites
     */
    public static void configureCrossBrowserExecution(List<XmlSuite> suites) {
        String crossBrowserMode = Properties.platform.crossBrowserMode();
        List<Browser> supportedBrowsers = Arrays.asList(Browser.CHROME, Browser.SAFARI, Browser.FIREFOX, Browser.EDGE);
        if (!"off".equals(crossBrowserMode)) {
            suites.forEach(suite -> {
                supportedBrowsers.forEach(supportedBrowser -> createTestSuite((XmlTest) suite.getTests().getFirst().clone(), supportedBrowser));
                // removing first test which is now a duplicate
                suite.getTests().removeFirst();

                if (crossBrowserMode.equals("parallelized")) {
                    suite.setParallel(XmlSuite.ParallelMode.TESTS);
                    suite.setThreadCount(supportedBrowsers.size());
                    Properties.visuals.set().videoParamsRecordVideo(true);
                    Properties.visuals.set().screenshotParamsScreenshotType(String.valueOf(Screenshots.VIEWPORT));
                }
            });
        }
    }

    private static void createTestSuite(XmlTest xmlTest, Browser browser) {
        xmlTest.setParameters(Map.of(
                "executionAddress", "dockerized",
                "targetOperatingSystem", Platform.LINUX.name(),
                "targetBrowserName", browser.browserName()
        ));
        double threadCount = Properties.testNG.threadCount();
        if ("DYNAMIC".equals(Properties.testNG.parallelMode())) {
            threadCount = threadCount * Runtime.getRuntime().availableProcessors();
            xmlTest.setThreadCount((int) Math.floor(threadCount));
        } else {
            xmlTest.setThreadCount((int) Math.floor(threadCount));
        }
        xmlTest.setParallel(XmlSuite.ParallelMode.valueOf(Properties.testNG.parallel()));
        xmlTest.setName(xmlTest.getName() + " - " + browser);
    }

    public static void configureTestNGProperties(List<XmlSuite> suites) {
        suites.forEach(suite -> {
            suite.setVerbose(Properties.testNG.verbose());
            suite.setDataProviderThreadCount(Properties.testNG.dataProviderThreadCount());
            suite.getTests().forEach(xmlTest -> {
                xmlTest.setPreserveOrder(Properties.testNG.preserveOrder());
                xmlTest.setGroupByInstances(Properties.testNG.groupByInstances());
                xmlTest.setVerbose(Properties.testNG.verbose());
                double threadCount = Properties.testNG.threadCount();
                if ("DYNAMIC".equals(Properties.testNG.parallelMode())) {
                    threadCount = threadCount * Runtime.getRuntime().availableProcessors();
                    xmlTest.setThreadCount((int) Math.floor(threadCount));
                } else {
                    xmlTest.setThreadCount((int) Math.floor(threadCount));
                }
                xmlTest.setParallel(XmlSuite.ParallelMode.valueOf(Properties.testNG.parallel()));
            });
        });
    }

    /**
     * Appends configuration helper classes to all XML tests in the provided suites.
     *
     * @param suites mutable list of TestNG suites
     */
    public static void attachConfigurationHelperClass(List<XmlSuite> suites) {
        suites.forEach(xmlSuite ->
                xmlSuite.getTests().forEach(xmlTest ->
                        xmlTest.getClasses().add(new XmlClass(ConfigurationHelper.class.getName()))));
    }

    /**
     * Configures JVM-level proxy settings when enabled.
     */
    public static void configureJVMProxy() {
        String PROXY_SERVER_SETTINGS = Properties.platform.proxy();
        if (Properties.platform.jvmProxySettings() && !PROXY_SERVER_SETTINGS.isEmpty()) {
            String[] proxyHostPort = PROXY_SERVER_SETTINGS.split(":");
            ThreadLocalPropertiesManager.setGlobalProperty("http.proxyHost", proxyHostPort[0]);
            System.setProperty("http.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("http.proxyPort", proxyHostPort[1]);
            System.setProperty("http.proxyPort", proxyHostPort[1]);
            ThreadLocalPropertiesManager.setGlobalProperty("https.proxyHost", proxyHostPort[0]);
            System.setProperty("https.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("https.proxyPort", proxyHostPort[1]);
            System.setProperty("https.proxyPort", proxyHostPort[1]);
            ThreadLocalPropertiesManager.setGlobalProperty("ftp.proxyHost", proxyHostPort[0]);
            System.setProperty("ftp.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("ftp.proxyPort", proxyHostPort[1]);
            System.setProperty("ftp.proxyPort", proxyHostPort[1]);
        }
    }

    /**
     * Attaches generated artifacts and logs for a test result.
     *
     * @param iTestResult current TestNG result
     */
    public static void attachTestArtifacts(ITestResult iTestResult) {
        ITestNGMethod iTestNGMethod = iTestResult.getMethod();

        if (!Arrays.asList("suiteSetup", "suiteTeardown", "classTeardown").contains(iTestNGMethod.getMethodName())) {
            List<String> attachments = new ArrayList<>();
            String attachment;
            if (Properties.visuals.videoParamsScope().equals("TestMethod")) {
                RecordManager.attachVideoRecording();
                attachment = RecordManager.getVideoRecordingFilePath();
                if (!attachment.isEmpty())
                    attachments.add(attachment);
            }
            attachment = AnimatedGifManager.attachAnimatedGif();
            if (!attachment.isEmpty())
                attachments.add(attachment);

            String logText = TestNGListenerHelper.createTestLog(getReporterOutput(iTestResult));
            ReportManagerHelper.attachTestLog(iTestNGMethod.getMethodName(), logText);
            TestExecutionInfo info = toTestExecutionInfo(iTestResult);
            ValidationsExecutor.drainPendingDeferredWarnings();
            FlakeProfiler.finishTest(info, testStatus(iTestResult));
            FailureTraceReporter.attachOnFailure(info, logText, attachments);
            FailureDiagnosticsReporter.attachOnFailure(info, logText, attachments);
            JiraHelper.reportBugsToJIRA(attachments, logText, iTestResult, iTestNGMethod);
        }
    }

    private static TestExecutionInfo toTestExecutionInfo(ITestResult testResult) {
        if (testResult == null || testResult.getMethod() == null) {
            return new TestExecutionInfo("unknown", "", "", "", "", null, null, false);
        }
        ITestNGMethod testMethod = testResult.getMethod();
        Method javaMethod = testMethod.getConstructorOrMethod() == null
                ? null
                : testMethod.getConstructorOrMethod().getMethod();
        String className = testMethod.getTestClass() == null ? "" : testMethod.getTestClass().getName();
        String methodName = testMethod.getMethodName();
        return new TestExecutionInfo(className + "." + methodName, className, methodName, methodName,
                testMethod.getDescription(), javaMethod, testResult.getThrowable(), testResult.wasRetried());
    }

    /**
     * Creates a single test-log string from TestNG reporter output entries.
     *
     * @param output reporter output lines
     * @return aggregated log text
     */
    public static String createTestLog(List<String> output) {
        List<String> reporterOutput = snapshotReporterOutput(output);
        StringBuilder builder = new StringBuilder();
        for (String each : reporterOutput) {
            builder.append(each).append(System.lineSeparator());
        }
        String testLog = builder.toString();
        if (testLog.length() >= 2) {
            // Removing the last ","
            return testLog.substring(0, builder.length() - 2);
        } else {
            return testLog;
        }
    }

    private static List<String> snapshotReporterOutput(List<String> output) {
        if (output == null || output.isEmpty()) {
            return Collections.emptyList();
        }
        for (int attempt = 0; attempt < 3; attempt++) {
            try {
                synchronized (output) {
                    return new ArrayList<>(output);
                }
            } catch (ConcurrentModificationException | IndexOutOfBoundsException e) {
                Thread.yield();
            }
        }

        List<String> snapshot = new ArrayList<>();
        int outputSize = output.size();
        for (int index = 0; index < outputSize; index++) {
            try {
                snapshot.add(output.get(index));
            } catch (IndexOutOfBoundsException | ConcurrentModificationException e) {
                break;
            }
        }
        return snapshot;
    }

    private static List<String> getReporterOutput(ITestResult testResult) {
        for (int attempt = 0; attempt < 3; attempt++) {
            try {
                return Reporter.getOutput(testResult);
            } catch (ConcurrentModificationException | IndexOutOfBoundsException e) {
                Thread.yield();
            }
        }

        try {
            return Reporter.getOutput(testResult);
        } catch (ConcurrentModificationException | IndexOutOfBoundsException e) {
            ReportManagerHelper.logDiscrete(e);
            return Collections.emptyList();
        }
    }

    /**
     * Skips tests that are linked to known issues when that flag is enabled.
     *
     * @param iTestResult current TestNG result
     */
    public static void skipTestsWithLinkedIssues(ITestResult iTestResult) {
        if (Properties.flags.skipTestsWithLinkedIssues()) {
            var method = iTestResult.getMethod().getConstructorOrMethod().getMethod();
            Issue issue = method.getAnnotation(Issue.class);
            if (issue != null) {
                SkipException ex = new SkipException("Skipping Test as it's expected to fail due to open issue: [" + issue.value() + "]");
                ReportManagerHelper.logDiscrete(ex);
                throw ex;
            }
            Issues issues = method.getAnnotation(Issues.class);
            if (issues != null) {
                StringBuilder issueNames = new StringBuilder();
                Arrays.stream(issues.value()).iterator().forEachRemaining(issueI -> issueNames.append(issueI.value()).append(" ,"));
                SkipException ex = new SkipException("Skipping Test as it's expected to fail due to open issues: [" + issueNames.substring(0, issueNames.length() - 2) + "]");
                ReportManagerHelper.logDiscrete(ex);
                throw ex;
            }
        }
    }

    /**
     * Extracts issue annotation values from a test method.
     *
     * @param iTestResult current TestNG result
     * @return issue value(s), or empty string if none exist
     */
    public static String getIssueAnnotationValue(ITestResult iTestResult) {
        return ExecutionLifecycleHelper.getIssueAnnotationValue(getJavaMethod(iTestResult));
    }

    /**
     * Extracts TMS link annotation values from a test method.
     *
     * @param iTestResult current TestNG result
     * @return TMS link value(s), or empty string if none exist
     */
    public static String getTmsLinkAnnotationValue(ITestResult iTestResult) {
        return ExecutionLifecycleHelper.getTmsLinkAnnotationValue(getJavaMethod(iTestResult));
    }

    private static Method getJavaMethod(ITestResult iTestResult) {
        if (iTestResult == null || iTestResult.getMethod() == null || iTestResult.getMethod().getConstructorOrMethod() == null) {
            return null;
        }
        return iTestResult.getMethod().getConstructorOrMethod().getMethod();
    }

    public static void failFast(ITestResult iTestResult) {
        // implementing the new kill switch at the start of every test method
        if (DriverFactoryHelper.isKillSwitch()) {
            SkipException ex = new SkipException("Skipping Test: " + iTestResult.getName());
            ReportManagerHelper.logDiscrete(ex);
            throw ex;
        }
    }

    public static void logTestInformation(ITestResult iTestResult) {
        ITestNGMethod iTestNGMethod = iTestResult.getMethod();
        String className;
        String methodName;
        String methodDescription = "";

        if (!iTestNGMethod.getQualifiedName().contains("AbstractTestNGCucumberTests")) {
            if (iTestNGMethod.isTest()) {
                FlakeProfiler.startTest(toTestExecutionInfo(iTestResult));
                className = ReportManagerHelper.getTestClassName();
                methodName = ReportManagerHelper.getTestMethodName();
                ExecutionSummaryReport.recordCaseStart(className, methodName);
                if (iTestNGMethod.getDescription() != null) {
                    methodDescription = iTestNGMethod.getDescription();
                }
                ReportManagerHelper.logTestInformation(className, methodName, methodDescription);
            } else if (iTestNGMethod instanceof ConfigurationMethod configurationMethod) {
                className = configurationMethod.getTestClass().getName();
                methodName = configurationMethod.getMethodName();
                var configurationMethodType = configurationMethod.getMethodName();

                ReportManagerHelper.logConfigurationMethodInformation(className, methodName, configurationMethodType);
            }
        }
    }

    public static void logFinishedTestInformation(ITestResult iTestResult) {
        ITestNGMethod iTestNGMethod = iTestResult.getMethod();
        String className;
        String methodName;
        String methodDescription = "";
        String methodStatus = "";

        if (!iTestNGMethod.getQualifiedName().contains("AbstractTestNGCucumberTests")) {
            if (iTestNGMethod.isTest()) {
                className = ReportManagerHelper.getTestClassName();
                methodName = ReportManagerHelper.getTestMethodName();
                ExecutionSummaryReport.recordCaseStart(className, methodName);
                if (iTestNGMethod.getDescription() != null) {
                    methodDescription = iTestNGMethod.getDescription();
                }
                if (iTestResult.getStatus() == ITestResult.SUCCESS) {
                    methodStatus = "Passed";
                } else if (iTestResult.getStatus() == ITestResult.FAILURE) {
                    methodStatus = "Failed";
                } else if (iTestResult.getStatus() == ITestResult.SKIP) {
                    // TestNG's TestInvoker forces the status to SKIP (and sets wasRetried=true) for every
                    // failed attempt that RetryAnalyzer chooses to retry; only the terminal attempt keeps
                    // its real FAILURE/SUCCESS status. Reporting one of these retry-suppressed attempts as
                    // "Skipped" is factually wrong -- it actually failed and is being retried -- so the live
                    // console line is annotated instead of parroting the misleading SKIP status.
                    methodStatus = iTestResult.wasRetried() ? "Failed (retried)" : "Skipped";
                }
                ReportManagerHelper.logFinishedTestInformation(className, methodName, methodDescription, methodStatus, iTestResult.getThrowable());
            }
        }
    }

    private static String testStatus(ITestResult testResult) {
        return switch (testResult.getStatus()) {
            case ITestResult.SUCCESS -> "Passed";
            case ITestResult.FAILURE -> "Failed";
            case ITestResult.SKIP -> "Skipped";
            default -> "";
        };
    }
}
