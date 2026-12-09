package com.shaft.test.unittests;

import com.shaft.driver.SHAFT;
import com.shaft.listeners.internal.RetryAnalyzer;
import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.PropertyFileManager;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import org.testng.ITestNGMethod;
import org.testng.ITestResult;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.io.File;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.concurrent.TimeUnit;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Unit tests to verify that SHAFT configuration properties are correctly
 * resolved through {@link ThreadLocalPropertiesManager} rather than
 * relying solely on {@code System.getProperties()}.
 */
@Test(singleThreaded = true)
public class ThreadLocalPropertiesTest {

    private static final long THREAD_JOIN_TIMEOUT_MS = 5000;

    @AfterMethod(alwaysRun = true)
    public void cleanup() {
        // Clear thread-local overrides after each test to avoid cross-test contamination
        resetRetryDiagnosticLoggingForCurrentThread();
        Properties.clearForCurrentThread();
    }

    @Test(description = "getEffectiveProperties merges system and thread-local properties with thread-local winning")
    public void testGetEffectivePropertiesMergesCorrectly() {
        String key = "shaft.test.effective.merge";
        String threadLocalValue = "threadLocalWins";

        // Set via System property
        System.setProperty(key, "systemValue");
        try {
            // Set via thread-local (should override)
            ThreadLocalPropertiesManager.setProperty(key, threadLocalValue);

            java.util.Properties effective = ThreadLocalPropertiesManager.getEffectiveProperties();
            Assert.assertEquals(effective.getProperty(key), threadLocalValue,
                    "Thread-local override should take precedence over system property");
        } finally {
            System.clearProperty(key);
        }
    }

    @Test(description = "getEffectiveProperties returns system properties when no thread-local override exists")
    public void testGetEffectivePropertiesFallsBackToSystem() {
        String key = "shaft.test.effective.fallback";
        String systemValue = "fromSystem";

        System.setProperty(key, systemValue);
        try {
            java.util.Properties effective = ThreadLocalPropertiesManager.getEffectiveProperties();
            Assert.assertEquals(effective.getProperty(key), systemValue,
                    "Should fall back to system property when no thread-local override exists");
        } finally {
            System.clearProperty(key);
        }
    }

    @Test(description = "compatibility aliases populate canonical properties only when canonical keys are missing")
    public void testCompatibilityAliasesPopulateCanonicalKeysWithCanonicalPrecedence() {
        ThreadLocalPropertiesManager.setProperty("targetPlatform", "ANDROID");
        ThreadLocalPropertiesManager.setProperty("browserStack.user", "legacyUser");
        ThreadLocalPropertiesManager.setProperty("browserStack.key", "legacyKey");

        java.util.Properties aliasOnlyProperties = ThreadLocalPropertiesManager.getEffectiveProperties();

        Assert.assertEquals(aliasOnlyProperties.getProperty("targetOperatingSystem"), "ANDROID",
                "targetPlatform should populate targetOperatingSystem when canonical key is absent");
        Assert.assertEquals(aliasOnlyProperties.getProperty("browserStack.userName"), "legacyUser",
                "browserStack.user should populate browserStack.userName when canonical key is absent");
        Assert.assertEquals(aliasOnlyProperties.getProperty("browserStack.accessKey"), "legacyKey",
                "browserStack.key should populate browserStack.accessKey when canonical key is absent");

        ThreadLocalPropertiesManager.setProperty("lazyLoadingTimeout", "9");
        java.util.Properties timeoutAliasProperties = ThreadLocalPropertiesManager.getEffectiveProperties();
        Assert.assertEquals(timeoutAliasProperties.getProperty("waitForLazyLoadingTimeout"), "9",
                "lazyLoadingTimeout should populate waitForLazyLoadingTimeout when canonical key is absent");

        ThreadLocalPropertiesManager.setProperty("targetOperatingSystem", "IOS");
        ThreadLocalPropertiesManager.setProperty("browserStack.userName", "canonicalUser");
        ThreadLocalPropertiesManager.setProperty("browserStack.accessKey", "canonicalKey");
        ThreadLocalPropertiesManager.setProperty("waitForLazyLoadingTimeout", "12");

        java.util.Properties canonicalProperties = ThreadLocalPropertiesManager.getEffectiveProperties();

        Assert.assertEquals(canonicalProperties.getProperty("targetOperatingSystem"), "IOS",
                "Canonical targetOperatingSystem should take precedence over targetPlatform");
        Assert.assertEquals(canonicalProperties.getProperty("browserStack.userName"), "canonicalUser",
                "Canonical browserStack.userName should take precedence over browserStack.user");
        Assert.assertEquals(canonicalProperties.getProperty("browserStack.accessKey"), "canonicalKey",
                "Canonical browserStack.accessKey should take precedence over browserStack.key");
        Assert.assertEquals(canonicalProperties.getProperty("waitForLazyLoadingTimeout"), "12",
                "Canonical waitForLazyLoadingTimeout should take precedence over lazyLoadingTimeout");
    }

    @Test(description = "getAppiumDesiredCapabilities picks up thread-local mobile_ properties")
    public void testGetAppiumDesiredCapabilitiesReadsThreadLocal() {
        String testAppUrl = "https://example.com/test-thread-local.apk";

        // Set a mobile_ property via thread-local only (not in System properties)
        ThreadLocalPropertiesManager.setProperty("mobile_app", testAppUrl);

        Map<String, String> caps = PropertyFileManager.getAppiumDesiredCapabilities();
        Assert.assertEquals(caps.get("mobile_app"), testAppUrl,
                "getAppiumDesiredCapabilities should read mobile_ properties from thread-local overrides");
    }

    @Test(description = "getCustomWebDriverDesiredCapabilities picks up thread-local capabilities.* properties")
    public void testGetCustomWebDriverDesiredCapabilitiesReadsThreadLocal() {
        String capKey = "capabilities.goog:loggingPrefs";
        String capValue = "{\"browser\":\"ALL\"}";

        ThreadLocalPropertiesManager.setProperty(capKey, capValue);

        var caps = PropertyFileManager.getCustomWebDriverDesiredCapabilities();
        Assert.assertEquals(caps.getCapability("goog:loggingPrefs"), capValue,
                "getCustomWebDriverDesiredCapabilities should read capabilities.* from thread-local overrides");
    }

    @Test(description = "getCustomBrowserstackCapabilities picks up thread-local browserStack.* properties")
    public void testGetCustomBrowserstackCapabilitiesReadsThreadLocal() {
        String capKey = "browserStack.sessionName";
        String capValue = "ThreadLocalTest";

        ThreadLocalPropertiesManager.setProperty(capKey, capValue);

        var caps = PropertyFileManager.getCustomBrowserstackCapabilities();
        Assert.assertEquals(caps.get("sessionName"), capValue,
                "getCustomBrowserstackCapabilities should read browserStack.* from thread-local overrides");
    }

    @Test(description = "API swagger validation enabled property is accessible through SHAFT.Properties.api")
    public void testApiSwaggerValidationPropertyAccessible() {
        // Verify the default value is false
        boolean enabled = SHAFT.Properties.api.swaggerValidationEnabled();
        Assert.assertFalse(enabled, "swagger.validation.enabled should default to false");

        // Set via the SHAFT property API (thread-local)
        SHAFT.Properties.api.set().swaggerValidationEnabled(true);
        Assert.assertTrue(SHAFT.Properties.api.swaggerValidationEnabled(),
                "swagger.validation.enabled should be true after thread-local set");
    }

    @Test(description = "getProperty returns thread-local override when set")
    public void testGetPropertyReturnsThreadLocalOverride() {
        String key = "shaft.test.getProperty.override";
        String systemValue = "systemValue";
        String threadLocalValue = "threadLocalValue";

        System.setProperty(key, systemValue);
        try {
            ThreadLocalPropertiesManager.setProperty(key, threadLocalValue);
            Assert.assertEquals(ThreadLocalPropertiesManager.getProperty(key), threadLocalValue,
                    "getProperty should return thread-local override when set");
        } finally {
            System.clearProperty(key);
        }
    }

    @Test(description = "getProperty falls back to system property when no thread-local override exists")
    public void testGetPropertyFallsBackToSystem() {
        String key = "shaft.test.getProperty.fallback";
        String systemValue = "fromSystem";

        System.setProperty(key, systemValue);
        try {
            Assert.assertEquals(ThreadLocalPropertiesManager.getProperty(key), systemValue,
                    "getProperty should fall back to system property when no thread-local override exists");
        } finally {
            System.clearProperty(key);
        }
    }

    @Test(description = "getProperty returns null when neither thread-local nor system property is set")
    public void testGetPropertyReturnsNullWhenUnset() {
        String key = "shaft.test.getProperty.unset." + System.nanoTime();
        Assert.assertNull(ThreadLocalPropertiesManager.getProperty(key),
                "getProperty should return null when neither thread-local nor system property is set");
    }

    @Test(description = "getProperty thread-local override does not leak to other threads")
    public void testGetPropertyThreadIsolation() throws InterruptedException {
        String key = "shaft.test.getProperty.isolation";
        String threadLocalValue = "onlyForThisThread";

        ThreadLocalPropertiesManager.setProperty(key, threadLocalValue);

        // Verify current thread sees the override
        Assert.assertEquals(ThreadLocalPropertiesManager.getProperty(key), threadLocalValue,
                "Current thread should see its own thread-local override");

        // Verify another thread does NOT see the override
        final String[] otherThreadValue = {null};
        Thread otherThread = new Thread(() -> {
            otherThreadValue[0] = ThreadLocalPropertiesManager.getProperty(key);
        });
        otherThread.start();
        otherThread.join(THREAD_JOIN_TIMEOUT_MS);

        Assert.assertNull(otherThreadValue[0],
                "Other thread should NOT see the current thread's thread-local override");
    }

    @Test(description = "Flags configuration is engine-global even when set from another thread")
    public void testFlagsConfigurationIsSharedAcrossThreads() throws InterruptedException {
        int originalRetryCount = SHAFT.Properties.flags.retryMaximumNumberOfAttempts();
        try {
            Thread otherThread = new Thread(() -> SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(4));
            otherThread.start();
            otherThread.join(THREAD_JOIN_TIMEOUT_MS);
            Assert.assertFalse(otherThread.isAlive(), "Flags configuration thread should finish within timeout");

            Assert.assertEquals(SHAFT.Properties.flags.retryMaximumNumberOfAttempts(), 4,
                    "retryMaximumNumberOfAttempts should be shared across threads");
        } finally {
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(originalRetryCount);
        }
    }

    @Test(description = "Thread-scoped flag overrides are isolated per thread and win over global flags (#6395)")
    public void testThreadScopedFlagsAreIsolatedAcrossThreads() throws InterruptedException {
        boolean original = SHAFT.Properties.flags.clickUsingJavascriptWhenWebDriverClickFails();
        try {
            SHAFT.Properties.flags.setForCurrentThread().clickUsingJavascriptWhenWebDriverClickFails(!original);
            final Boolean[] otherThreadValue = {null};
            Thread otherThread = new Thread(() -> otherThreadValue[0] =
                    SHAFT.Properties.flags.clickUsingJavascriptWhenWebDriverClickFails());
            otherThread.start();
            otherThread.join(THREAD_JOIN_TIMEOUT_MS);

            Assert.assertEquals(SHAFT.Properties.flags.clickUsingJavascriptWhenWebDriverClickFails(), !original,
                    "Current thread should see its thread-scoped flag");
            Assert.assertEquals(otherThreadValue[0], Boolean.valueOf(original),
                    "Other threads must not see a thread-scoped flag");

            int retry = SHAFT.Properties.flags.retryMaximumNumberOfAttempts();
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(retry + 1);
            Assert.assertEquals(SHAFT.Properties.flags.retryMaximumNumberOfAttempts(), retry + 1,
                    "Global flag changes stay visible on a thread that has thread-scoped flags");
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(retry);
        } finally {
            com.shaft.properties.internal.Properties.clearForCurrentThread();
        }
    }

    @Test(description = "Global overrides should take precedence over system properties")
    public void testGlobalOverridesTakePrecedenceOverSystemProperties() {
        String key = "shaft.test.global.override";
        String systemValue = "fromSystem";
        String globalValue = "fromGlobal";

        System.setProperty(key, systemValue);
        try {
            ThreadLocalPropertiesManager.setGlobalProperty(key, globalValue);

            Assert.assertEquals(ThreadLocalPropertiesManager.getProperty(key), globalValue,
                    "Global override should take precedence over system property");
            Assert.assertEquals(ThreadLocalPropertiesManager.getEffectiveProperties().getProperty(key), globalValue,
                    "Effective properties should expose the global override value");
        } finally {
            System.clearProperty(key);
        }
    }

    @Test(description = "Flags setters should update SHAFT global properties without mutating JVM system properties")
    public void testFlagsSetterDoesNotMutateJvmSystemProperties() {
        int originalRetryCount = SHAFT.Properties.flags.retryMaximumNumberOfAttempts();
        String originalSystemRetryValue = System.getProperty("retryMaximumNumberOfAttempts");
        int updatedRetryCount = originalRetryCount == 7 ? 6 : 7;

        try {
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(updatedRetryCount);
            Assert.assertEquals(SHAFT.Properties.flags.retryMaximumNumberOfAttempts(), updatedRetryCount,
                    "Flag setter should update the effective SHAFT flag value");
            Assert.assertEquals(System.getProperty("retryMaximumNumberOfAttempts"), originalSystemRetryValue,
                    "Flag setter should not mutate JVM system properties");
        } finally {
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(originalRetryCount);
        }
    }

    @Test(description = "Reporting logging remains enabled by default on fresh worker threads")
    public void testReportingDisableLoggingDefaultsToFalseOnFreshThread() throws InterruptedException {
        final boolean[] disableLoggingInWorkerThread = {true};

        Thread workerThread = new Thread(() -> {
            try {
                Properties.clearForCurrentThread();
                disableLoggingInWorkerThread[0] = SHAFT.Properties.reporting.disableLogging();
            } finally {
                Properties.clearForCurrentThread();
            }
        });
        workerThread.start();
        workerThread.join(THREAD_JOIN_TIMEOUT_MS);

        Assert.assertFalse(workerThread.isAlive(), "Worker thread should finish within timeout");
        Assert.assertFalse(disableLoggingInWorkerThread[0],
                "Fresh worker threads should inherit logging enabled by default");
    }

    @Test(description = "Failed-test retry enables debug file logging diagnostics")
    public void testRetryDiagnosticsLoggingLifecycle() throws Exception {
        int originalRetryCount = SHAFT.Properties.flags.retryMaximumNumberOfAttempts();
        String originalLogFilePath = SHAFT.Properties.log4j.appenderFile_FileName();
        Path tempDirectory = Files.createTempDirectory("shaft-retry-diagnostics");
        Path isolatedLogPath = tempDirectory.resolve("engine.log");
        ThreadLocalPropertiesManager.setProperty("appender.file.fileName", isolatedLogPath.toString());
        File logFile = isolatedLogPath.toFile();
        resetRetryDiagnosticLoggingForCurrentThread();
        if (logFile.exists()) {
            Files.deleteIfExists(logFile.toPath());
        }

        ITestNGMethod testMethod = mock(ITestNGMethod.class);
        when(testMethod.getMethodName()).thenReturn("retryLoggingTest");
        ITestResult testResult = mock(ITestResult.class);
        when(testResult.getMethod()).thenReturn(testMethod);

        try {
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(1);
            Assert.assertFalse(isRetryDebugFileLoggingEnabled(),
                    "Retry diagnostics should start disabled before the retry analyzer runs");
            Assert.assertTrue(new RetryAnalyzer().retry(testResult), "Retry should be scheduled for the first failure");
            Assert.assertTrue(isRetryDebugFileLoggingEnabled(),
                    "Retry diagnostics should enable debug file logging while retry evidence is active");
            Assert.assertTrue(logFile.isFile(), "Retry diagnostics should ensure the log file exists");
            waitForFileToContain(logFile.toPath(), "Retry #1/1 for test: retryLoggingTest");
            String retryLog = Files.readString(logFile.toPath(), StandardCharsets.UTF_8);
            Assert.assertTrue(retryLog.contains("[DEBUG"),
                    "Retry diagnostics should include at least one debug-level entry");
            Assert.assertTrue(retryLog.contains("Retry #1/1 for test: retryLoggingTest"),
                    "Retry diagnostics should include the retry attempt context");
            ReportManagerHelper.attachEngineLog("retry-diagnostics-test");
            Assert.assertFalse(isRetryDebugFileLoggingEnabled(),
                    "Retry diagnostics should be disabled after engine log attachment completes");
            Assert.assertTrue(logFile.exists(), "Engine log attachment should preserve the live log file");
            waitForFileToContain(logFile.toPath(), "Retry #1/1 for test: retryLoggingTest");
        } finally {
            SHAFT.Properties.flags.set().retryMaximumNumberOfAttempts(originalRetryCount);
            ThreadLocalPropertiesManager.setProperty("appender.file.fileName", originalLogFilePath);
            Files.deleteIfExists(logFile.toPath());
            Files.deleteIfExists(tempDirectory);
            Properties.clearForCurrentThread();
        }
    }

    @Test(description = "Retry evidence enables GIF capture without changing screenshot policy and restores values afterward")
    public void testRetrySupportingEvidenceCaptureRestoresVisualOverrides() {
        int originalRetryCount = SHAFT.Properties.flags.retryMaximumNumberOfAttempts();
        boolean originalForceEvidence = SHAFT.Properties.flags.forceCaptureSupportingEvidenceOnRetry();

        ITestNGMethod testMethod = mock(ITestNGMethod.class);
        when(testMethod.getMethodName()).thenReturn("retryEvidenceTest");
        ITestResult testResult = mock(ITestResult.class);
        when(testResult.getMethod()).thenReturn(testMethod);

        try {
            SHAFT.Properties.flags.set()
                    .retryMaximumNumberOfAttempts(1)
                    .forceCaptureSupportingEvidenceOnRetry(true);
            SHAFT.Properties.visuals.set()
                    .videoParamsRecordVideo(false)
                    .createAnimatedGif(false)
                    .screenshotParamsWhenToTakeAScreenshot("ValidationPointsOnly")
                    .whenToTakePageSourceSnapshot("Never");
            SHAFT.Properties.reporting.set().captureWebDriverLogs(false);

            Assert.assertTrue(new RetryAnalyzer().retry(testResult), "Retry should be scheduled for the first failure");
            Assert.assertTrue(SHAFT.Properties.visuals.videoParamsRecordVideo());
            Assert.assertTrue(SHAFT.Properties.visuals.createAnimatedGif());
            Assert.assertEquals(SHAFT.Properties.visuals.screenshotParamsWhenToTakeAScreenshot(), "ValidationPointsOnly");
            Assert.assertEquals(SHAFT.Properties.visuals.whenToTakePageSourceSnapshot(), "FailuresOnly");
            Assert.assertTrue(SHAFT.Properties.reporting.captureWebDriverLogs());

            RetryAnalyzer.activateSupportingEvidenceCaptureForRetryAttempt();
            RetryAnalyzer.restoreSupportingEvidenceCaptureForRetryAttempt();

            Assert.assertFalse(SHAFT.Properties.visuals.videoParamsRecordVideo());
            Assert.assertFalse(SHAFT.Properties.visuals.createAnimatedGif());
            Assert.assertEquals(SHAFT.Properties.visuals.screenshotParamsWhenToTakeAScreenshot(), "ValidationPointsOnly");
            Assert.assertEquals(SHAFT.Properties.visuals.whenToTakePageSourceSnapshot(), "Never");
            Assert.assertFalse(SHAFT.Properties.reporting.captureWebDriverLogs());
        } finally {
            RetryAnalyzer.activateSupportingEvidenceCaptureForRetryAttempt();
            RetryAnalyzer.restoreSupportingEvidenceCaptureForRetryAttempt();
            SHAFT.Properties.flags.set()
                    .retryMaximumNumberOfAttempts(originalRetryCount)
                    .forceCaptureSupportingEvidenceOnRetry(originalForceEvidence);
            Properties.clearForCurrentThread();
        }
    }

    @Test(description = "Retry diagnostics should reject a directory path as the debug log target")
    public void testRetryDiagnosticsRejectsDirectoryLogPath() throws Exception {
        String originalLogFilePath = SHAFT.Properties.log4j.appenderFile_FileName();
        Path nonFileLogPath = Files.createTempDirectory("shaft-debug-log-directory");

        Method ensureLogFileExists = ReportManagerHelper.class.getDeclaredMethod("ensureLogFileExists");
        ensureLogFileExists.setAccessible(true);

        try {
            ThreadLocalPropertiesManager.setProperty("appender.file.fileName", nonFileLogPath.toString());
            SHAFT.Properties.reporting.set().disableLogging(true);
            boolean isLogFileReady = (boolean) ensureLogFileExists.invoke(null);
            Assert.assertFalse(isLogFileReady,
                    "Retry diagnostics should reject non-regular log file paths");
        } finally {
            ThreadLocalPropertiesManager.setProperty("appender.file.fileName", originalLogFilePath);
            Files.deleteIfExists(nonFileLogPath);
            Properties.clearForCurrentThread();
        }
    }

    @Test(description = "Retry diagnostics debug log writer should preserve unicode content")
    public void testRetryDiagnosticsDebugLogWriterPreservesUnicodeCharacters() throws Exception {
        String originalLogFilePath = SHAFT.Properties.log4j.appenderFile_FileName();
        Path tempDirectory = Files.createTempDirectory("shaft-debug-log-utf8");
        Path logFilePath = tempDirectory.resolve("retry-diagnostics.log");
        String unicodeLogEntry = "Retry diagnostics UTF-8 check - مرحبا 🌍";

        Method enableDebugFileLogging = ReportManagerHelper.class.getDeclaredMethod("enableDebugFileLogging");
        enableDebugFileLogging.setAccessible(true);
        Method writeToDebugLogFile = ReportManagerHelper.class
                .getDeclaredMethod("writeToDebugLogFile", String.class, Level.class);
        writeToDebugLogFile.setAccessible(true);
        try {
            ThreadLocalPropertiesManager.setProperty("appender.file.fileName", logFilePath.toString());
            ReportManager.logDiscrete("Initialize logger for UTF-8 retry diagnostics test");
            enableDebugFileLogging.invoke(null);
            writeToDebugLogFile.invoke(null, unicodeLogEntry, Level.DEBUG);

            waitForFileToContain(logFilePath, unicodeLogEntry);
            String writtenLog = Files.readString(logFilePath, StandardCharsets.UTF_8);
            Assert.assertTrue(writtenLog.contains(unicodeLogEntry),
                    "Retry debug log writer should preserve Unicode characters when written/read as UTF-8");
        } finally {
            resetRetryDiagnosticLoggingForCurrentThread();
            ThreadLocalPropertiesManager.setProperty("appender.file.fileName", originalLogFilePath);
            Files.deleteIfExists(logFilePath);
            Files.deleteIfExists(tempDirectory);
            Properties.clearForCurrentThread();
        }
    }

    private void resetRetryDiagnosticLoggingForCurrentThread() {
        try {
            Method method = ReportManagerHelper.class.getDeclaredMethod("resetRetryDiagnosticLogging");
            method.setAccessible(true);
            method.invoke(null);
        } catch (ReflectiveOperationException e) {
            throw new AssertionError("Could not reset retry diagnostics debug logging state", e);
        }
    }

    private boolean isRetryDebugFileLoggingEnabled() {
        try {
            Method method = ReportManagerHelper.class
                    .getDeclaredMethod("isRetryDiagnosticLoggingEnabledForCurrentThread");
            method.setAccessible(true);
            return (boolean) method.invoke(null);
        } catch (ReflectiveOperationException e) {
            throw new AssertionError("Could not inspect retry diagnostics debug logging state", e);
        }
    }

    private void waitForFileToContain(Path file, String expectedContent) throws Exception {
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
        while (System.nanoTime() < deadline) {
            if (Files.isRegularFile(file)
                    && Files.readString(file, StandardCharsets.UTF_8).contains(expectedContent)) {
                return;
            }
            Thread.sleep(50);
        }
        Assert.fail("Timed out waiting for '" + file + "' to contain: " + expectedContent);
    }

    @Test(description = "Engine log attachment should collapse consecutive duplicate lines")
    public void testConsecutiveDuplicateLinesAreCollapsed() throws Exception {
        String duplicatedLog = String.join(System.lineSeparator(),
                "[INFO] action-one",
                "[INFO] action-one",
                "[DEBUG] action-one details",
                "[DEBUG] action-one details",
                "[INFO] action-two");

        Method deduplicateMethod = ReportManagerHelper.class
                .getDeclaredMethod("deduplicateConsecutiveLogLines", byte[].class);
        deduplicateMethod.setAccessible(true);

        byte[] processed = (byte[]) deduplicateMethod.invoke(null, duplicatedLog.getBytes(StandardCharsets.UTF_8));
        String processedLog = new String(processed, StandardCharsets.UTF_8);

        long actionOneInfoCount = processedLog.lines().filter(line -> line.equals("[INFO] action-one")).count();
        long actionOneDebugCount = processedLog.lines().filter(line -> line.equals("[DEBUG] action-one details")).count();
        Assert.assertEquals(actionOneInfoCount, 1,
                "Consecutive duplicate INFO lines should be collapsed before attachment");
        Assert.assertEquals(actionOneDebugCount, 1,
                "Consecutive duplicate DEBUG lines should be collapsed before attachment");
    }

    @Test(description = "Engine log attachment should preserve non-consecutive repeated lines")
    public void testNonConsecutiveRepeatedLinesArePreserved() throws Exception {
        String duplicatedLog = String.join(System.lineSeparator(),
                "[INFO] action-one",
                "[DEBUG] context",
                "[INFO] action-one");

        Method deduplicateMethod = ReportManagerHelper.class
                .getDeclaredMethod("deduplicateConsecutiveLogLines", byte[].class);
        deduplicateMethod.setAccessible(true);

        byte[] processed = (byte[]) deduplicateMethod.invoke(null, duplicatedLog.getBytes(StandardCharsets.UTF_8));
        String processedLog = new String(processed, StandardCharsets.UTF_8);

        long actionOneInfoCount = processedLog.lines().filter(line -> line.equals("[INFO] action-one")).count();
        Assert.assertEquals(actionOneInfoCount, 2,
                "Non-consecutive repeated INFO lines represent different events and should remain");
    }

    @Test(description = "Thread-local mobile_ properties do not leak to other threads")
    public void testMobilePropertiesThreadIsolation() throws InterruptedException {
        String testAppUrl = "https://example.com/thread-isolation-test.apk";

        // Set mobile_app in current thread's thread-local
        ThreadLocalPropertiesManager.setProperty("mobile_app", testAppUrl);

        // Verify current thread sees it
        Map<String, String> currentThreadCaps = PropertyFileManager.getAppiumDesiredCapabilities();
        Assert.assertEquals(currentThreadCaps.get("mobile_app"), testAppUrl,
                "Current thread should see its own thread-local mobile_app");

        // Verify another thread does NOT see it
        final Map<String, String>[] otherThreadCaps = new Map[]{null};
        Thread otherThread = new Thread(() -> {
            otherThreadCaps[0] = PropertyFileManager.getAppiumDesiredCapabilities();
        });
        otherThread.start();
        otherThread.join(THREAD_JOIN_TIMEOUT_MS);

        String otherThreadApp = otherThreadCaps[0] != null ? otherThreadCaps[0].get("mobile_app") : null;
        Assert.assertNotEquals(otherThreadApp, testAppUrl,
                "Other thread should NOT see the current thread's thread-local mobile_app override");
    }

    @Test(description = "ThreadLocalPropertiesManager.snapshot/restore and PlaywrightSessionManager.detachSession/bindSession isolate thread state")
    public void testSnapshotRestoreAndPlaywrightSessionDetachBind() {
        ThreadLocalPropertiesManager.clear();
        Assert.assertTrue(ThreadLocalPropertiesManager.snapshot().isEmpty(),
                "Empty thread-local map should snapshot as empty Properties");

        ThreadLocalPropertiesManager.setProperty("shaft.test.snap", "v1");
        java.util.Properties snap = ThreadLocalPropertiesManager.snapshot();
        Assert.assertEquals(snap.getProperty("shaft.test.snap"), "v1");

        ThreadLocalPropertiesManager.clear();
        ThreadLocalPropertiesManager.restore(null);
        Assert.assertTrue(ThreadLocalPropertiesManager.snapshot().isEmpty());

        ThreadLocalPropertiesManager.restore(new java.util.Properties());
        Assert.assertTrue(ThreadLocalPropertiesManager.snapshot().isEmpty());

        ThreadLocalPropertiesManager.restore(snap);
        Assert.assertEquals(ThreadLocalPropertiesManager.snapshot().getProperty("shaft.test.snap"), "v1");
        ThreadLocalPropertiesManager.clear();

        com.shaft.gui.playwright.internal.PlaywrightSession prev = com.shaft.gui.playwright.internal.PlaywrightSessionManager.detachSession();
        com.shaft.gui.playwright.internal.PlaywrightSession fakeSession = mock(com.shaft.gui.playwright.internal.PlaywrightSession.class);
        try {
            com.shaft.gui.playwright.internal.PlaywrightSessionManager.bindSession(fakeSession);
            Assert.assertSame(com.shaft.gui.playwright.internal.PlaywrightSessionManager.detachSession(), fakeSession);
            Assert.assertTrue(com.shaft.gui.playwright.internal.PlaywrightSessionManager.currentSession() == null);
            com.shaft.gui.playwright.internal.PlaywrightSessionManager.bindSession(null);
            Assert.assertFalse(com.shaft.gui.playwright.internal.PlaywrightSessionManager.currentSession() != null);
        } finally {
            com.shaft.gui.playwright.internal.PlaywrightSessionManager.bindSession(prev);
        }
    }
}
