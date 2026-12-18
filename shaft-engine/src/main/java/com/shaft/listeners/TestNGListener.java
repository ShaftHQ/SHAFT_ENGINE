package com.shaft.listeners;

import com.epam.reportportal.listeners.ItemStatus;
import com.epam.reportportal.service.ReportPortal;
import com.epam.reportportal.testng.ITestNGService;
import com.epam.reportportal.testng.TestNGService;
import com.epam.reportportal.utils.MemoizingSupplier;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.browser.internal.BrowserConsoleErrorGate;
import com.shaft.listeners.internal.*;
import com.shaft.listeners.internal.SameCauseCircuitBreaker;
import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.*;
import lombok.Getter;
import org.apache.logging.log4j.Level;
import org.testng.*;
import org.testng.annotations.ITestAnnotation;
import org.testng.internal.IResultListener2;
import org.testng.internal.RuntimeBehavior;
import org.testng.xml.XmlSuite;

import javax.annotation.Nullable;

import java.lang.reflect.Constructor;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * Central TestNG listener that orchestrates SHAFT's engine lifecycle, test
 * execution tracking, reporting integration, and suite-level configuration.
 *
 * <p>This listener is automatically registered via the Maven Surefire plugin
 * configuration and implements multiple TestNG listener interfaces to hook
 * into every phase of the test lifecycle:
 * <ul>
 *   <li>{@link IAlterSuiteListener} &ndash; Modifies suite XML before execution.</li>
 *   <li>{@link IAnnotationTransformer} &ndash; Applies retry analyzers and adjusts annotations.</li>
 *   <li>{@link IExecutionListener} &ndash; Engine setup on start, telemetry/reporting on finish.</li>
 *   <li>{@link ISuiteListener} &ndash; Suite-level setup and teardown.</li>
 *   <li>{@link IInvokedMethodListener} &ndash; Before/after each test method invocation.</li>
 *   <li>{@link ITestListener} &amp; {@link IResultListener2} &ndash; Test result tracking.</li>
 *   <li>{@link IMethodInterceptor} &ndash; Test method ordering/filtering.</li>
 * </ul>
 *
 * <p>Thread safety: Shared state (e.g., passed/failed/skipped lists) is
 * protected with synchronized collections or {@link java.util.concurrent.atomic.AtomicInteger}.
 * Per-thread state uses {@link ThreadLocal} variables.
 *
 * @see com.shaft.listeners.internal.TestNGListenerHelper
 */
public class TestNGListener implements IAlterSuiteListener, IAnnotationTransformer,
        IExecutionListener, ISuiteListener, IInvokedMethodListener, ITestListener, IResultListener2, IMethodInterceptor, IClassListener {

    static {
        com.shaft.tools.io.internal.TestFrameworkBridge.registerReportPortalProbe(
                () -> isReportPortalEnabled());
    }

    public static final Supplier<ITestNGService> REPORT_PORTAL_SERVICE = new MemoizingSupplier<>(() -> new TestNGService(ReportPortal.builder().build()));
    private static final List<ITestNGMethod> passedTests = Collections.synchronizedList(new ArrayList<>());
    private static final List<ITestNGMethod> failedTests = Collections.synchronizedList(new ArrayList<>());
    private static final List<ITestNGMethod> skippedTests = Collections.synchronizedList(new ArrayList<>());
    // ReportPortal
    private static final AtomicInteger REPORT_PORTAL_INSTANCES = new AtomicInteger(0);
    /** Tracks the test class currently active on each thread to detect class boundaries. */
    private static final ThreadLocal<Class<?>> activeTestClass = new ThreadLocal<>();
    // Not a static ITestResult: EI_EXPOSE_STATIC_REP2 flags a static store of the caller's instance.
    private static final BoundResult BOUND_RESULT = new BoundResult();
    private static final String JUNIT_PLATFORM_EXECUTION_LISTENER =
            "org.junit.support.testng.engine.ExecutionListener";

    /**
     * Binds the result tests read through {@code getITestResult()}.
     * {@code beforeInvocation} writes through this method for real runs.
     *
     * @param result current result, or {@code null} to clear it
     */
    public static void bindITestResult(ITestResult result) {
        BOUND_RESULT.store(result);
    }

    /** Returns the result bound by {@link #bindITestResult(ITestResult)}, or null when none is bound. */
    @Nullable
    public static ITestResult getITestResult() {
        return BOUND_RESULT.current();
    }

    private static final class BoundResult {
        private ITestResult result;

        private void store(ITestResult value) {
            result = value;
        }

        private ITestResult current() {
            return result;
        }
    }

    private static long executionStartTime;
    @Getter
    private static volatile boolean isReportPortalEnabled;
    private ITestNGService reportPortalTestNGService;
    private boolean isReportPortalEnabledForListener;
    private volatile boolean startedDry;
    private volatile boolean engineStarted;
    private volatile boolean inJunitPlan;
    @Nullable
    private volatile ISuite pendingSuite;
    @Nullable
    private final Runnable testEngineSetupHook;
    @Nullable
    private final Runnable testPreflightHook;

    /**
     * Creates a TestNG listener with default SHAFT lifecycle and remote-grid preflight hooks.
     */
    public TestNGListener() {
        this(null, null);
    }

    TestNGListener(@Nullable Runnable testEngineSetupHook, @Nullable Runnable testPreflightHook) {
        this.testEngineSetupHook = testEngineSetupHook;
        this.testPreflightHook = testPreflightHook;
    }

    private record TestExecutionCounts(int passed, int failed, int skipped, int flaky) {
        // Invoked reflectively by TestNGListenerCoverageUnitTest.
        @SuppressWarnings("UnusedMethod")
        int finalPassed() {
            return passed + flaky;
        }
    }

    /**
     * Detects how the tests are being run, such as from Maven, an IDE or a generated runner.
     */
    public static ProjectStructureManager.RunType identifyRunType() {
        return ProjectStructureManager.identifyRunType();
    }

    /**
     * Prepares the engine (properties, reporting and project structure) for the given run type.
     */
    public static void engineSetup(ProjectStructureManager.RunType runType) {
        ExecutionLifecycleHelper.engineSetup(runType);
    }

    /** Public facade entrypoint for AI-agent / MCP engine initialization without exposing {@code ProjectStructureManager}. */
    public static void engineSetupAiAgent() {
        ExecutionLifecycleHelper.engineSetup(ProjectStructureManager.RunType.AI_AGENT);
    }

    /**
     * gets invoked before TestNG proceeds with invoking any other listener.
     */
    @Override
    public void onExecutionStart() {
        Reporter.setEscapeHtml(false);
        resetTrackedResultState();
        resetThreadLocalLifecycleState(false);
        startedDry = RuntimeBehavior.isDryRun();
        engineStarted = false;
        inJunitPlan = false;
        pendingSuite = null;
        if (startedDry) {
            if (Properties.testNG == null) {
                PropertiesHelper.initialize();
            }
            return;
        }
        startEngineExecution();
        engineStarted = true;
    }

    private void startEngineExecution() {
        inJunitPlan = JunitListener.isNonTestNgPlanActive();
        if (testEngineSetupHook != null) {
            testEngineSetupHook.run();
            return;
        }
        if (!inJunitPlan) {
            engineSetup(ProjectStructureManager.RunType.TESTNG);
        } else if (Properties.testNG == null) {
            PropertiesHelper.initialize();
        }
        initializeReportPortalIfEnabled();
    }

    private static void setReportPortalEnabled(boolean enabled) {
        isReportPortalEnabled = enabled;
        com.shaft.tools.io.internal.TestFrameworkBridge.setReportPortalEnabled(enabled);
    }

    private void initializeReportPortalIfEnabled() {
        String rpEnableValue = ThreadLocalPropertiesManager.getProperty("rp.enable");
        boolean rpEnabled = rpEnableValue != null && Boolean.parseBoolean(rpEnableValue.trim());
        setReportPortalEnabled(rpEnabled);
        this.isReportPortalEnabledForListener = rpEnabled;
        if (this.isReportPortalEnabledForListener) {
            this.reportPortalTestNGService = REPORT_PORTAL_SERVICE.get();
            if (REPORT_PORTAL_INSTANCES.incrementAndGet() > 1) {
                String warning = "More than one ReportPortal listener is configured.";
                ReportManagerHelper.logDiscrete(warning, Level.WARN);
            }
            ReportManagerHelper.logDiscrete("Starting ReportPortal reporting.", Level.DEBUG);
            this.reportPortalTestNGService.startLaunch();
        }
    }

    /**
     * Implementations of this interface will gain access to the {@link XmlSuite} object and thus let
     * users be able to alter a suite or a test based on their own needs.
     *
     * @param suites - The list of {@link XmlSuite}s that are part of the current execution.
     */
    @Override
    public void alter(List<XmlSuite> suites) {
        // Not TestNGListener.identifyRunType(): that overload's stack probe cannot see Cucumber
        // here (no io.cucumber.core.runner.Runner frame exists this early), which would leave the
        // CUCUMBER branch below unreachable for a Cucumber-over-TestNG run (see #4078). This
        // overload inspects the suites themselves instead, which is available at this call site.
        TestNGListenerHelper.configureTestNGProperties(suites);
        if (ProjectStructureManager.RunType.CUCUMBER.equals(ProjectStructureManager.identifyRunType(suites))) {
            CucumberHelper.configureCucumberProperties(suites);
        }
        TestNGListenerHelper.attachConfigurationHelperClass(suites);
        //All alterations should be finalized before duplicating the
        //test suites for cross browser execution
        TestNGListenerHelper.configureCrossBrowserExecution(suites);
    }

    /**
     * This method is invoked before the SuiteRunner starts.
     *
     * @param suite The suite
     */
    @Override
    public void onStart(ISuite suite) {
        if (RuntimeBehavior.isDryRun()) {
            pendingSuite = suite;
            return;
        }
        startSuiteExecution(suite);
    }
    private void startSuiteExecution(@Nullable ISuite suite) {
        SameCauseCircuitBreaker.reset();
        if (suite != null) TestNGListenerHelper.setTotalNumberOfTests(suite);
        if (testPreflightHook != null) {
            testPreflightHook.run();
        } else {
            DriverFactoryHelper.preflightRemoteGridIfConfigured();
        }
        executionStartTime = System.currentTimeMillis();
        if (this.isReportPortalEnabledForListener && suite != null) this.reportPortalTestNGService.startTestSuite(suite);
    }

    @Override
    public void onFinish(ISuite suite) {
        if (RuntimeBehavior.isDryRun()) return;
        if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishTestSuite(suite);
    }

    private synchronized void ensureStartedAfterDryRun() {
        if (startedDry && !engineStarted) {
            startEngineExecution();
            startSuiteExecution(pendingSuite);
            pendingSuite = null;
            engineStarted = true;
        }
    }

    @Override
    public void onStart(ITestContext testContext) {
        releaseLeakedTestNgDryRun(testContext);
        if (RuntimeBehavior.isDryRun()) return;
        if (startedDry && !engineStarted) {
            ensureStartedAfterDryRun();
        }
        // Defensive assignment: in some Surefire/TestNG execution paths (for example,
        // method-filtered runs) annotation transformation may not attach the retry analyzer.
        // Binding here ensures all discovered test methods in this context carry retries.
        Arrays.stream(testContext.getAllTestMethods())
                .filter(ITestNGMethod::isTest)
                .forEach(method -> method.setRetryAnalyzerClass(RetryAnalyzer.class));
        if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.startTest(testContext);
    }

    @Override
    public void onFinish(ITestContext testContext) {
        if (RuntimeBehavior.isDryRun()) return;
        if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishTest(testContext);
    }

    @Override
    public void beforeConfiguration(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.startConfiguration(testResult);
    }

    @Override
    public void onConfigurationFailure(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            InfraFailureGuard.onConfigurationFailure(testResult.getThrowable());
            if (testResult.getThrowable() != null && canSuppressFollowingTest(testResult.getMethod())) {
                TestNGListenerHelper.setPendingConfigFailure(testResult.getThrowable());
            }
            if (this.isReportPortalEnabledForListener) {
                ITestResult reportPortalResult = reportPortalSafeResult(testResult);
                this.reportPortalTestNGService.sendReportPortalMsg(reportPortalResult);
                this.reportPortalTestNGService.finishTestMethod(ItemStatus.FAILED, reportPortalResult);
            }
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    /**
     * Drops a leaked {@code testng.mode.dryrun} flag for the JUnit Platform execution phase.
     * Discovery runs do not register {@code ExecutionListener}, so they stay dry and do not
     * invoke browser tests a second time.
     */
    private static void releaseLeakedTestNgDryRun(ITestContext context) {
        if (!RuntimeBehavior.isDryRun() || !(context instanceof TestRunner runner)) {
            return;
        }
        if (!hasJUnitPlatformExecutionListener(runner.getTestListeners())) {
            return;
        }
        System.clearProperty(RuntimeBehavior.TESTNG_MODE_DRYRUN);
    }

    private static boolean hasJUnitPlatformExecutionListener(List<ITestListener> listeners) {
        if (listeners == null) {
            return false;
        }
        for (ITestListener listener : listeners) {
            if (isJUnitPlatformExecutionListener(listener)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isJUnitPlatformExecutionListener(ITestListener listener) {
        Class<?> type = listener == null ? null : listener.getClass();
        while (type != null && type != Object.class) {
            if (JUNIT_PLATFORM_EXECUTION_LISTENER.equals(type.getName())) {
                return true;
            }
            type = type.getSuperclass();
        }
        return false;
    }

    private static boolean canSuppressFollowingTest(ITestNGMethod method) {
        return method == null || !(method.isAfterMethodConfiguration()
                || method.isAfterClassConfiguration()
                || method.isAfterTestConfiguration()
                || method.isAfterSuiteConfiguration()
                || method.isAfterGroupsConfiguration());
    }

    @Override
    public void onConfigurationSuccess(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            InfraFailureGuard.onConfigurationSuccess();
            if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishTestMethod(ItemStatus.PASSED, testResult);
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    @Override
    public void onConfigurationSkip(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.startConfiguration(testResult);
            if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishTestMethod(ItemStatus.SKIPPED, testResult);
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    @Override
    public void onTestFailedButWithinSuccessPercentage(ITestResult result) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            if (this.isReportPortalEnabledForListener) {
                this.reportPortalTestNGService.finishTestMethod(ItemStatus.FAILED, reportPortalSafeResult(result));
            }
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    /**
     * This method will be invoked by TestNG to give you a chance to modify a TestNG annotation read
     * from your test classes. You can change the values you need by calling any of the setters on the
     * ITest interface.
     *
     * <p>Note that only one of the three parameters testClass, testConstructor and testMethod will be
     * non-null.
     *
     * @param annotation      The annotation that was read from your test class.
     * @param testClass       If the annotation was found on a class, this parameter represents this class
     *                        (null otherwise).
     * @param testConstructor If the annotation was found on a constructor, this parameter represents
     *                        this constructor (null otherwise).
     * @param testMethod      If the annotation was found on a method, this parameter represents this
     *                        method (null otherwise).
     */
    @Override
    public void transform(ITestAnnotation annotation, Class testClass, Constructor testConstructor, Method testMethod) {
        annotation.setRetryAnalyzer(RetryAnalyzer.class);
    }

    @Override
    public List<IMethodInstance> intercept(List<IMethodInstance> methods, ITestContext context) {
        // Additional safety net: method interception runs right before invocation ordering.
        // Keeping this hook alongside onStart() guarantees retries even when methods are
        // dynamically filtered/reordered by TestNG or other interceptors.
        methods.stream()
                .map(IMethodInstance::getMethod)
                .filter(ITestNGMethod::isTest)
                .forEach(method -> method.setRetryAnalyzerClass(RetryAnalyzer.class));
        return shardFilter(methods);
    }

    /**
     * Deterministically partitions test classes by {@code -Dshaft.shard=N/M} (see
     * {@link ShardPartitioner}), leaving every non-test (configuration) method untouched so
     * {@code @BeforeSuite}/{@code @BeforeClass}/etc. still run normally for the methods that do
     * remain. Class-level partitioning keeps TestNG method dependencies together. A blank,
     * malformed, or absent {@code shaft.shard} property disables filtering entirely and returns
     * {@code methods} unchanged.
     */
    private static List<IMethodInstance> shardFilter(List<IMethodInstance> methods) {
        ShardPartitioner.Spec spec = ShardPartitioner.parse(System.getProperty("shaft.shard", ""));
        if (!spec.enabled()) {
            return methods;
        }
        return methods.stream()
                .filter(instance -> {
                    ITestNGMethod method = instance.getMethod();
                    if (!method.isTest()) {
                        return true;
                    }
                    String className = method.getTestClass() == null
                            ? method.getRealClass().getName()
                            : method.getTestClass().getName();
                    return spec.includes(className, "");
                })
                .collect(Collectors.toList());
    }

    /**
     * A listener that gets invoked before a method is invoked by TestNG. This listener will
     * be invoked for configuration and test methods irrespective of whether they pass/fail or get
     * skipped. This listener invocation can be disabled for SKIPPED tests through one of the below
     * mechanisms:
     *
     * <ul>
     *   <li>Command line parameter <code>alwaysRunListeners</code>
     *   <li>Build tool
     *   <li>Via {@code TestNG.alwaysRunListeners(false)}
     * </ul>
     */
    @Override
    public void beforeInvocation(IInvokedMethod method, ITestResult iTestResult, ITestContext iTestContext) {
        // testng-engine sets testng.mode.dryrun around discovery and must clear it before
        // execution. A leaked true value skips the method body, then ExpectedExceptionsHolder
        // fails @Test(expectedExceptions=...) with noException. Clear it only when the JUnit
        // execution listener is attached, so discovery itself stays dry.
        releaseLeakedTestNgDryRun(iTestContext);
        if (RuntimeBehavior.isDryRun()) return;
        ReportContext.start(toTestExecutionInfo(iTestResult));
        ReportContext.setLogSink(log -> Reporter.log(log, false));
        ReportContext.setStatus(io.qameta.allure.model.Status.PASSED);
        var elapsedTime = System.currentTimeMillis() - executionStartTime;
        if (Properties.reporting.debugMode()) {
            ReportManager.logDiscrete("elapsedTime: " + elapsedTime + "ms");
        }
        if (elapsedTime >= Properties.testNG.testSuiteTimeout() * 60000) {
            throw new SkipException("Skipping method as the test suite has exceeded the defined timeout of " + Properties.testNG.testSuiteTimeout() + " minutes.");
        }
        // Clear per-thread property overrides when a new test class begins on a pooled
        // thread before evaluating class-level execution guards.
        Class<?> incomingClass = method.getTestMethod().getRealClass();
        if (incomingClass != null && !incomingClass.equals(activeTestClass.get())) {
            Properties.clearForCurrentThread();
            activeTestClass.set(incomingClass);
        }
        if (method.isTestMethod()) {
            var infraStopReason = InfraFailureGuard.stopReason();
            if (infraStopReason.isPresent()) {
                throw new SkipException(infraStopReason.get());
            }
            var breakerStopReason = SameCauseCircuitBreaker.stopReason();
            if (breakerStopReason.isPresent()) {
                throw new SkipException(breakerStopReason.get());
            }
            RetryAnalyzer.activateSupportingEvidenceCaptureForRetryAttempt();
        }
        TestNGListenerHelper.setXmlTest(method.getTestMethod().getXmlTest());
        JiraHelper.prepareTestResultAttributes(method, iTestResult);
        TestNGListenerHelper.setTestName(iTestContext);
        TestNGListenerHelper.logTestInformation(iTestResult);
        TestNGListenerHelper.failFast(iTestResult);
        TestNGListenerHelper.skipTestsWithLinkedIssues(iTestResult);
        TestNGListener.bindITestResult(iTestResult);
    }

    /**
     * A listener that gets invoked after a method is invoked by TestNG. This listener will
     * be invoked for configuration and test methods irrespective of whether they pass/fail or get
     * skipped. This listener invocation can be disabled for SKIPPED tests through one of the below
     * mechanisms:
     *
     * <ul>
     *   <li>Command line parameter <code>alwaysRunListeners</code>
     *   <li>Build tool
     *   <li>Via {@code TestNG.alwaysRunListeners(false)}
     * </ul>
     */
    @Override
    public void afterInvocation(IInvokedMethod iInvokedMethod, ITestResult iTestResult, ITestContext iTestContext) {
        if (RuntimeBehavior.isDryRun()) return;
        if (iInvokedMethod.isTestMethod() && iTestResult.getStatus() == ITestResult.SUCCESS) {
            AssertionError consoleFailure = BrowserConsoleErrorGate.checkCurrentTest();
            if (consoleFailure != null) {
                iTestResult.setStatus(ITestResult.FAILURE);
                iTestResult.setThrowable(consoleFailure);
            }
        }
        ReportContext.setStatus(toAllureStatus(iTestResult));
        IssueReporter.updateTestStatusInCaseOfVerificationFailure(iTestResult);
        ReportContext.setStatus(toAllureStatus(iTestResult));
        IssueReporter.updateIssuesLog(iTestResult);
        TestNGListenerHelper.updateTestMethods(iTestResult);
//            TestNGListenerHelper.updateConfigurationMethodLogs(iTestResult);
        TestNGListenerHelper.logFinishedTestInformation(iTestResult);
        ReportManagerHelper.setDiscreteLogging(Properties.reporting.alwaysLogDiscreetly());
        if (iInvokedMethod.isTestMethod()) {
            if (iTestResult.getStatus() == ITestResult.SUCCESS) {
                SameCauseCircuitBreaker.onTestSuccess();
            } else if (iTestResult.getStatus() == ITestResult.FAILURE) {
                SameCauseCircuitBreaker.onTestFailure(iTestResult.getThrowable());
            }
            RetryAnalyzer.restoreSupportingEvidenceCaptureForRetryAttempt();
        }
        // Clean up thread-local state when the last after-class config method finishes
        if (iInvokedMethod.isConfigurationMethod() && iInvokedMethod.getTestMethod().isAfterClassConfiguration()) {
            activeTestClass.remove();
            TestNGListenerHelper.cleanup();
        }
    }

    /**
     * gets invoked at the very last (after attachTestArtifacts generation phase), before TestNG exits the JVM.
     */
    /**
     * Quits browsers kept alive by {@code reuseBrowserSession} once their class finishes.
     *
     * @param testClass the finished test class
     */
    @Override
    public void onAfterClass(ITestClass testClass) {
        if (RuntimeBehavior.isDryRun()) return;
        com.shaft.driver.internal.BrowserSessionReuse.closeForClass(testClass.getName());
    }

    @Override
    public void onExecutionFinish() {
        if (RuntimeBehavior.isDryRun() || (startedDry && !engineStarted)) {
            pendingSuite = null;
            resetTrackedResultState();
            resetThreadLocalLifecycleState(false);
            return;
        }
        com.shaft.driver.internal.BrowserSessionReuse.closeAll();
        try {
            TestExecutionCounts counts = getDeduplicatedTestExecutionCounts();
            Throwable engineTearDownFailure = null;
            try {
                if (inJunitPlan && JunitListener.isNonTestNgPlanActive()) JunitListener.addDelegatedCounts(counts.passed(), counts.failed(), counts.skipped(), counts.flaky());
                else ExecutionLifecycleHelper.engineTearDown(executionStartTime,
                        new ExecutionCountsTracker.Counts(counts.passed(), counts.failed(), counts.skipped(), counts.flaky()));
            } catch (Throwable throwable) {
                engineTearDownFailure = throwable;
            }
            try {
                if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishLaunch();
            } catch (Throwable throwable) {
                if (engineTearDownFailure == null) {
                    engineTearDownFailure = throwable;
                } else {
                    engineTearDownFailure.addSuppressed(throwable);
                }
            }
            if (engineTearDownFailure != null) {
                rethrow(engineTearDownFailure);
            }
        } finally {
            AttachmentReporter.cleanupReportPortalDeferredFiles();
            resetTrackedResultState();
            resetThreadLocalLifecycleState(true);
        }
    }

    private static void rethrow(Throwable throwable) {
        if (throwable instanceof Error error) {
            throw error;
        }
        if (throwable instanceof RuntimeException runtimeException) {
            throw runtimeException;
        }
        throw new IllegalStateException(throwable);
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
        String stableId = className + "." + methodName;
        return new TestExecutionInfo(stableId, className, methodName, methodName,
                testMethod.getDescription(), javaMethod, testResult.getThrowable(), testResult.wasRetried());
    }

    private static io.qameta.allure.model.Status toAllureStatus(ITestResult testResult) {
        if (testResult == null) {
            return io.qameta.allure.model.Status.PASSED;
        }
        return switch (testResult.getStatus()) {
            case ITestResult.FAILURE -> io.qameta.allure.model.Status.FAILED;
            case ITestResult.SKIP -> io.qameta.allure.model.Status.SKIPPED;
            default -> io.qameta.allure.model.Status.PASSED;
        };
    }

    private static TestExecutionCounts getDeduplicatedTestExecutionCounts() {
        return getDeduplicatedTestExecutionCounts(passedTests, failedTests, skippedTests);
    }

    private static void resetTrackedResultState() {
        synchronized (passedTests) {
            passedTests.clear();
        }
        synchronized (failedTests) {
            failedTests.clear();
        }
        synchronized (skippedTests) {
            skippedTests.clear();
        }
    }

    private static void resetThreadLocalLifecycleState(boolean clearProperties) {
        activeTestClass.remove();
        TestNGListenerHelper.cleanup();
        ReportContext.clear();
        if (clearProperties) {
            Properties.clearForCurrentThread();
        }
    }

    private static TestExecutionCounts getDeduplicatedTestExecutionCounts(
            List<ITestNGMethod> passedMethods,
            List<ITestNGMethod> failedMethods,
            List<ITestNGMethod> skippedMethods) {
        // Deduplicate test method counts to remove retry-inflated numbers.
        // A method that failed on early attempts but eventually passed is counted as FLAKY.
        // Categories are mutually exclusive: passed | failed | skipped | flaky.
        Set<ITestNGMethod> passedSet = new HashSet<>(passedMethods);
        Set<ITestNGMethod> flakySet = failedMethods.stream()
                .filter(passedSet::contains)
                .collect(Collectors.toCollection(HashSet::new));
        Set<ITestNGMethod> failedSet = failedMethods.stream()
                .filter(m -> !passedSet.contains(m))
                .collect(Collectors.toCollection(HashSet::new));
        int uniquePassed = passedSet.size() - flakySet.size();
        int uniqueFailed = failedSet.size();
        int uniqueFlaky = flakySet.size();
        Set<ITestNGMethod> resolvedSet = new HashSet<>();
        resolvedSet.addAll(passedSet);
        resolvedSet.addAll(failedSet);
        int uniqueSkipped = (int) skippedMethods.stream().filter(m -> !resolvedSet.contains(m)).distinct().count();
        return new TestExecutionCounts(uniquePassed, uniqueFailed, uniqueSkipped, uniqueFlaky);
    }

    @Override
    public void onTestStart(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.startTestMethod(testResult);
    }

    @Override
    public void onTestSuccess(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            passedTests.add(testResult.getMethod());
            ExecutionSummaryReport.casesDetailsIncrement(TestNGListenerHelper.getTmsLinkAnnotationValue(testResult), testResult.getMethod().getQualifiedName().replace("." + testResult.getMethod().getMethodName(), ""),
                    testResult.getMethod().getMethodName(), testResult.getMethod().getDescription(), "",
                    ExecutionSummaryReport.StatusIcon.PASSED.getValue() + ExecutionSummaryReport.Status.PASSED.name(), TestNGListenerHelper.getIssueAnnotationValue(testResult));
            if (this.isReportPortalEnabledForListener) this.reportPortalTestNGService.finishTestMethod(ItemStatus.PASSED, testResult);
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    @Override
    public void onTestFailure(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            failedTests.add(testResult.getMethod());
            ExecutionSummaryReport.casesDetailsIncrement(TestNGListenerHelper.getTmsLinkAnnotationValue(testResult), testResult.getMethod().getQualifiedName().replace("." + testResult.getMethod().getMethodName(), ""),
                    testResult.getMethod().getMethodName(), testResult.getMethod().getDescription(),
                    FailureTraceReporter.redactInvocationText(testResult.getThrowable(), testResult.getThrowable().getMessage()),
                    ExecutionSummaryReport.StatusIcon.FAILED.getValue() + ExecutionSummaryReport.Status.FAILED.name(), TestNGListenerHelper.getIssueAnnotationValue(testResult));
            if (this.isReportPortalEnabledForListener) {
                ITestResult reportPortalResult = reportPortalSafeResult(testResult);
                this.reportPortalTestNGService.sendReportPortalMsg(reportPortalResult);
                this.reportPortalTestNGService.finishTestMethod(ItemStatus.FAILED, reportPortalResult);
            }
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    @Override
    public void onTestSkipped(ITestResult testResult) {
        if (RuntimeBehavior.isDryRun()) return;
        try {
            skippedTests.add(testResult.getMethod());
            // TestNG's TestInvoker forces the status to SKIP (and sets wasRetried=true) for every failed
            // attempt that RetryAnalyzer chooses to retry; only the terminal attempt keeps its real
            // FAILURE/SUCCESS status and fires onTestFailure/onTestSuccess. Recording a report row for
            // one of these retry-suppressed attempts is what makes deterministic failures render as a
            // misleading multi-run PASS/PASS/failure shape (#3810) instead of a single final outcome.
            if (!testResult.wasRetried()) {
                String throwableMessage = testResult.getThrowable() != null
                        ? FailureTraceReporter.redactInvocationText(testResult.getThrowable(), testResult.getThrowable().getMessage())
                        : "";
                ExecutionSummaryReport.casesDetailsIncrement(TestNGListenerHelper.getTmsLinkAnnotationValue(testResult), testResult.getMethod().getQualifiedName().replace("." + testResult.getMethod().getMethodName(), ""),
                        testResult.getMethod().getMethodName(), testResult.getMethod().getDescription(), throwableMessage,
                        ExecutionSummaryReport.StatusIcon.SKIPPED.getValue() + ExecutionSummaryReport.Status.SKIPPED.name(), TestNGListenerHelper.getIssueAnnotationValue(testResult));
            }
            if (this.isReportPortalEnabledForListener) {
                this.reportPortalTestNGService.finishTestMethod(ItemStatus.SKIPPED, reportPortalSafeResult(testResult));
            }
        } finally {
            ReportContext.clearPreservingSensitiveEvidence();
        }
    }

    private static ITestResult reportPortalSafeResult(ITestResult result) {
        Throwable original = result == null ? null : result.getThrowable();
        if (original == null) {
            return result;
        }
        String safeMessage = FailureTraceReporter.redactInvocationText(original, original.getMessage());
        String originalStack = ReportManagerHelper.formatStackTraceToLogEntry(original);
        String safeStack = FailureTraceReporter.redactInvocationText(original, originalStack);
        if (java.util.Objects.equals(safeMessage, original.getMessage())
                && java.util.Objects.equals(safeStack, originalStack)) {
            return result;
        }
        Throwable safeThrowable = new ReportPortalSafeThrowable(original, safeMessage);
        return (ITestResult) Proxy.newProxyInstance(ITestResult.class.getClassLoader(),
                new Class<?>[]{ITestResult.class}, (proxy, method, arguments) -> {
                    if (method.getName().equals("getThrowable") && method.getParameterCount() == 0) {
                        return safeThrowable;
                    }
                    try {
                        return method.invoke(result, arguments);
                    } catch (InvocationTargetException exception) {
                        throw exception.getCause();
                    }
                });
    }

    private static final class ReportPortalSafeThrowable extends Throwable {
        private final String originalType;

        private ReportPortalSafeThrowable(Throwable original, String safeMessage) {
            super(safeMessage);
            originalType = original.getClass().getName();
            setStackTrace(original.getStackTrace());
        }

        // Report the original exception class name instead of ReportPortalSafeThrowable.
        @SuppressWarnings("OverrideThrowableToString")
        @Override
        public String toString() {
            return originalType + (getMessage() == null || getMessage().isBlank() ? "" : ": " + getMessage());
        }
    }
}
