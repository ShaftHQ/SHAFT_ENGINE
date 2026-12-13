package com.shaft.tools.io.internal;

import org.openqa.selenium.support.events.WebDriverListener;

import javax.annotation.Nullable;
import java.util.Map;
import java.util.function.BooleanSupplier;
import java.util.function.Supplier;

/**
 * Lightweight listener and validation state bridge owned by {@code com.shaft.tools.io.internal}
 * so reporting utilities do not import {@code com.shaft.listeners.*} or
 * {@code com.shaft.validation.*}.
 */
public final class TestFrameworkBridge {
    private static volatile boolean reportPortalEnabled;
    private static volatile @Nullable String cucumberLastScenarioName;
    private static volatile @Nullable Boolean cucumberLastStepOk;
    private static volatile @Nullable Boolean junitLastTestOk = Boolean.TRUE;
    private static final ThreadLocal<String> junitTestName = new ThreadLocal<>();
    private static volatile @Nullable VerificationFailureHook verificationHook;
    private static volatile Map<String, String> testNgXmlParameters = Map.of();
    private static volatile boolean testNgXmlTestActive;
    private static final ThreadLocal<String> testNgTestName = new ThreadLocal<>();
    private static volatile @Nullable Supplier<WebDriverListener> webDriverListenerSupplier;
    private static volatile @Nullable BooleanSupplier reportPortalEnabledProbe;
    private static volatile @Nullable BooleanSupplier testNgXmlActiveProbe;
    private static volatile @Nullable Supplier<Map<String, String>> testNgXmlParametersProbe;
    private static volatile @Nullable Supplier<String> testNgTestNameProbe;

    private TestFrameworkBridge() {
        throw new IllegalStateException("Utility class");
    }

    /** Callback used by {@link IssueReporter} to apply soft-verification failures. */
    public interface VerificationFailureHook {
        /** Returns the pending verification error, or {@code null} when none is pending. */
        @Nullable Throwable pendingFailure();

        /** Attaches the verification summary for the failing test. */
        void attachSummary();

        /** Resets verification tracking state after applying the failure. */
        void resetAfterFail();
    }

    /** Updates whether ReportPortal reporting is enabled. */
    public static void setReportPortalEnabled(boolean enabled) {
        reportPortalEnabled = enabled;
    }

    /** Registers a live probe for {@code TestNGListener.isReportPortalEnabled()}. */
    public static void registerReportPortalProbe(@Nullable BooleanSupplier probe) {
        reportPortalEnabledProbe = probe;
    }

    /** Returns whether ReportPortal reporting is enabled. */
    public static boolean isReportPortalEnabled() {
        BooleanSupplier probe = ensureReportPortalProbe();
        return probe != null ? probe.getAsBoolean() : reportPortalEnabled;
    }

    private static @Nullable BooleanSupplier ensureReportPortalProbe() {
        BooleanSupplier probe = reportPortalEnabledProbe;
        if (probe == null) {
            initializeOptionalClass("com.shaft.listeners.TestNGListener");
            probe = reportPortalEnabledProbe;
        }
        return probe;
    }

    /** Records the latest Cucumber scenario name. */
    public static void setCucumberLastScenarioName(@Nullable String scenarioName) {
        cucumberLastScenarioName = scenarioName;
    }

    /** Returns the latest Cucumber scenario name, if any. */
    public static @Nullable String getCucumberLastScenarioName() {
        return cucumberLastScenarioName;
    }

    /** Records whether the latest Cucumber step passed. */
    public static void setCucumberLastStepOk(@Nullable Boolean ok) {
        cucumberLastStepOk = ok;
    }

    /** Returns whether the latest Cucumber step passed, if recorded. */
    public static @Nullable Boolean getCucumberLastStepOk() {
        return cucumberLastStepOk;
    }

    /** Records whether the latest JUnit test passed. */
    public static void setJunitLastTestOk(@Nullable Boolean ok) {
        junitLastTestOk = ok;
    }

    /** Returns whether the latest JUnit test passed. */
    public static @Nullable Boolean getJunitLastTestOk() {
        return junitLastTestOk;
    }

    /** Sets the current JUnit test display name for the active thread. */
    public static void setJunitTestName(@Nullable String name) {
        if (name == null) {
            junitTestName.remove();
        } else {
            junitTestName.set(name);
        }
    }

    /** Returns the current JUnit test display name for the active thread. */
    public static @Nullable String getJunitTestName() {
        return junitTestName.get();
    }

    /** Clears the current thread's JUnit test display name. */
    public static void clearJunitTestName() {
        junitTestName.remove();
    }

    /** Registers the validation module's soft-verification hook. */
    public static void registerVerificationHook(@Nullable VerificationFailureHook hook) {
        verificationHook = hook;
    }

    /** Returns the registered soft-verification hook, if any. */
    public static @Nullable VerificationFailureHook verificationHook() {
        return verificationHook;
    }

    /** Registers live probes backed by {@code TestNGListenerHelper} for mock/reflective compatibility. */
    public static void registerTestNgProbes(
            @Nullable BooleanSupplier xmlActiveProbe,
            @Nullable Supplier<Map<String, String>> xmlParametersProbe,
            @Nullable Supplier<String> testNameProbe) {
        testNgXmlActiveProbe = xmlActiveProbe;
        testNgXmlParametersProbe = xmlParametersProbe;
        testNgTestNameProbe = testNameProbe;
    }

    /** Records active TestNG XML suite parameters without coupling {@code driver} to {@code listeners}. */
    public static void setTestNgXmlParameters(@Nullable Map<String, String> parameters) {
        testNgXmlTestActive = parameters != null;
        testNgXmlParameters = parameters == null ? Map.of() : Map.copyOf(parameters);
    }

    /** Returns whether an active TestNG XML test context is present. */
    public static boolean hasTestNgXmlTest() {
        ensureTestNgProbes();
        BooleanSupplier probe = testNgXmlActiveProbe;
        return probe != null ? probe.getAsBoolean() : testNgXmlTestActive;
    }

    /** Returns the active TestNG XML suite parameters. */
    public static Map<String, String> getTestNgXmlParameters() {
        ensureTestNgProbes();
        Supplier<Map<String, String>> probe = testNgXmlParametersProbe;
        return probe != null ? probe.get() : testNgXmlParameters;
    }

    /** Records the current TestNG XML test name for the active thread. */
    public static void setTestNgTestName(@Nullable String name) {
        if (name == null) {
            testNgTestName.remove();
        } else {
            testNgTestName.set(name);
        }
    }

    /** Returns the current TestNG XML test name for the active thread. */
    public static @Nullable String getTestNgTestName() {
        ensureTestNgProbes();
        Supplier<String> probe = testNgTestNameProbe;
        return probe != null ? probe.get() : testNgTestName.get();
    }

    private static void ensureTestNgProbes() {
        if (testNgXmlActiveProbe == null) {
            initializeOptionalClass("com.shaft.listeners.internal.TestNGListenerHelper");
        }
    }

    private static void initializeOptionalClass(String className) {
        try {
            Class.forName(className, true, TestFrameworkBridge.class.getClassLoader());
        } catch (ClassNotFoundException | LinkageError ignored) {
            // Listener classes are optional when running outside TestNG.
        }
    }

    /** Clears the current thread's TestNG XML test name. */
    public static void clearTestNgTestName() {
        testNgTestName.remove();
    }

    /** Registers the WebDriver listener factory from {@code com.shaft.listeners.internal}. */
    public static void registerWebDriverListenerSupplier(@Nullable Supplier<WebDriverListener> supplier) {
        webDriverListenerSupplier = supplier;
    }

    /** Creates a {@link WebDriverListener} instance without importing {@code com.shaft.listeners.*}. */
    public static WebDriverListener createWebDriverListener() {
        Supplier<WebDriverListener> supplier = webDriverListenerSupplier;
        if (supplier == null) {
            try {
                Class.forName("com.shaft.listeners.internal.WebDriverListener",
                        true, TestFrameworkBridge.class.getClassLoader());
                supplier = webDriverListenerSupplier;
            } catch (ClassNotFoundException | LinkageError ignored) {
                // Fall back to a no-op Selenium listener if listener classes are absent.
            }
        }
        return supplier != null ? supplier.get() : new WebDriverListener() { };
    }
}
