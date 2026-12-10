package com.shaft.gui.element.internal;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.shaft.driver.SHAFT;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.driver.MobileLogError;
import com.shaft.gui.driver.MobileLogMessage;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.gui.mobile.internal.MobileLogSource;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.FlakeProfiler;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.appmanagement.ApplicationState;
import org.openqa.selenium.By;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.logging.LogEntries;
import org.openqa.selenium.logging.LogEntry;
import org.openqa.selenium.logging.Logs;
import org.openqa.selenium.remote.DesiredCapabilities;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.logging.Level;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

/**
 * #8296: mobile AUT crash detection fast-fail and forensics without a device.
 */
@Test(singleThreaded = true)
public class MobileCrashDetectorTest {
    private static final By LOCATOR = By.id("login_submit");
    private static final String APP_ID = "com.example.aut";
    private static final byte[] PNG = new byte[]{(byte) 0x89, 'P', 'N', 'G'};
    private static final ObjectMapper MAPPER = new ObjectMapper();

    @BeforeMethod
    public void configure() {
        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        SHAFT.Properties.mobile.set().browserName("").automationName("UiAutomator2").appPackage(APP_ID);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.setForCurrentThread().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.visuals.set().createAnimatedGif(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("ValidationPointsOnly");
        SHAFT.Properties.visuals.set().screenshotParamsWatermark(false);
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(8);
        LocatorBuilder.cleanup();
        ShadowLocatorBuilder.cleanup();
        FlakeProfiler.reset();
    }

    @AfterMethod(alwaysRun = true)
    public void cleanup() {
        LocatorBuilder.cleanup();
        ShadowLocatorBuilder.cleanup();
        FlakeProfiler.reset();
        Properties.clearForCurrentThread();
    }

    @Test(description = "#8296: Actions fast-fails on AUT NOT_RUNNING well before element identification timeout")
    public void fastFailsOnNotRunningBeforeElementTimeout() {
        AndroidDriver driver = mockAndroidDriver(
                ApplicationState.NOT_RUNNING,
                "com.google.android.apps.nexuslauncher",
                "com.android.launcher3.Launcher",
                List.of("FATAL EXCEPTION: main Process: com.example.aut, PID: 4210"));
        AtomicInteger finds = new AtomicInteger();
        when(driver.findElements(LOCATOR)).thenAnswer(invocation -> {
            finds.incrementAndGet();
            return List.of();
        });

        long started = System.nanoTime();
        try (var ignored = org.mockito.Mockito.mockStatic(JavaScriptWaitManager.class)) {
            RuntimeException failure = Assert.expectThrows(RuntimeException.class,
                    () -> new Actions(driver, true).click(LOCATOR));
            Assert.assertTrue(hasCause(failure, MobileCrashDetector.AutCrashException.class), failure.toString());
            Assert.assertTrue(failure.getMessage().contains(APP_ID), failure.getMessage());
            Assert.assertTrue(failure.getMessage().contains("NOT_RUNNING"), failure.getMessage());
        }
        long elapsedMillis = (System.nanoTime() - started) / 1_000_000L;
        Assert.assertTrue(elapsedMillis < 3_000L, "Crash fast-fail took " + elapsedMillis + "ms");
        Assert.assertEquals(finds.get(), 3, "Expected probe on 3rd empty lookup and immediate abort");
        verify(driver, org.mockito.Mockito.times(1)).queryAppState(APP_ID);
        verify(driver.manage().logs(), org.mockito.Mockito.times(1)).get("logcat");
    }

    @Test(description = "#8296: Logs keep newest fatal crash lines and ignore benign AndroidRuntime noise; foreground waits skip logcat")
    public void keepsNewestFatalLinesAndSkipsLogcatWhileInForeground() {
        List<String> noisyLogcat = List.of(
                "D AndroidRuntime: Calling main entry com.example.aut",
                "D AndroidRuntime: Shutting down VM",
                "FATAL EXCEPTION: old-1",
                "FATAL EXCEPTION: old-2",
                "FATAL EXCEPTION: old-3",
                "FATAL EXCEPTION: old-4",
                "FATAL EXCEPTION: newest-5",
                "FATAL EXCEPTION: newest-6");
        AndroidDriver driver = mockAndroidDriver(
                ApplicationState.RUNNING_IN_FOREGROUND,
                APP_ID,
                ".MainActivity",
                noisyLogcat);
        AtomicInteger finds = new AtomicInteger();
        WebElement ready = mock(WebElement.class);
        when(ready.isDisplayed()).thenReturn(true);
        when(driver.findElements(LOCATOR)).thenAnswer(invocation ->
                finds.incrementAndGet() >= 4 ? List.of(ready) : List.of());

        List<Object> resolved = new ElementActionsHelper(true).waitForElementPresence(driver, LOCATOR, false);
        Assert.assertFalse(resolved.isEmpty());
        verify(driver, org.mockito.Mockito.never()).manage();
        verify(driver, org.mockito.Mockito.never()).getCurrentPackage();

        MobileCrashDetector.MobileForensics forensics = MobileCrashDetector.collect(driver);
        Assert.assertEquals(forensics.fatalLogLines().size(), 5);
        Assert.assertTrue(forensics.fatalLogLines().getFirst().contains("newest-6"),
                forensics.fatalLogLines().toString());
        Assert.assertFalse(String.join("\n", forensics.fatalLogLines()).contains("Calling main entry"));
    }

    @Test(description = "#8296: Wait fast-fails on RUNNING_IN_BACKGROUND on launcher with fatal logcat lines")
    public void fastFailsOnBackgroundedToLauncherWithFatalLogcat() {
        AndroidDriver driver = mockAndroidDriver(
                ApplicationState.RUNNING_IN_BACKGROUND,
                "com.sec.android.app.launcher",
                ".activities.LauncherActivity",
                List.of("E AndroidRuntime: FATAL EXCEPTION: RenderThread"));
        when(driver.findElements(LOCATOR)).thenReturn(List.of());

        long started = System.nanoTime();
        RuntimeException failure = Assert.expectThrows(RuntimeException.class,
                () -> new ElementActionsHelper(true).waitForElementPresence(driver, LOCATOR, false));
        long elapsedMillis = (System.nanoTime() - started) / 1_000_000L;

        Assert.assertTrue(hasCause(failure, MobileCrashDetector.AutCrashException.class), failure.toString());
        Assert.assertTrue(failure.getMessage().contains("com.sec.android.app.launcher"), failure.getMessage());
        Assert.assertTrue(failure.getMessage().contains("AndroidRuntime"), failure.getMessage());
        Assert.assertTrue(elapsedMillis < 3_000L, "Background launcher crash fast-fail took " + elapsedMillis + "ms");
    }

    @Test(description = "#8296: Does not false-positive when permission controller or OAuth browser is in foreground")
    public void doesNotFalsePositiveOnPermissionOrBrowserTransition() {
        AndroidDriver permissionDriver = mockAndroidDriver(
                ApplicationState.RUNNING_IN_BACKGROUND,
                "com.google.android.permissioncontroller",
                "com.android.permissioncontroller.permission.ui.GrantPermissionsActivity",
                List.of());
        WebElement ready = mock(WebElement.class);
        when(ready.isDisplayed()).thenReturn(true);
        AtomicInteger finds = new AtomicInteger();
        when(permissionDriver.findElements(LOCATOR)).thenAnswer(invocation ->
                finds.incrementAndGet() >= 4 ? List.of(ready) : List.of());

        List<Object> resolved = new ElementActionsHelper(true).waitForElementPresence(permissionDriver, LOCATOR, false);
        Assert.assertFalse(resolved.isEmpty(), "Expected presence resolution metadata for recovered locator");
        Assert.assertEquals(finds.get(), 4);

        Assert.assertFalse(MobileCrashDetector.isAutCrashed(new MobileCrashDetector.MobileForensics(
                APP_ID, "com.android.chrome", "org.chromium.chrome.browser.ChromeTabbedActivity",
                "RUNNING_IN_BACKGROUND", List.of("FATAL EXCEPTION stale"))));
        Assert.assertFalse(MobileCrashDetector.isAutCrashed(new MobileCrashDetector.MobileForensics(
                APP_ID, "com.google.android.apps.nexuslauncher", "Launcher",
                "RUNNING_IN_BACKGROUND", List.of())));
    }

    @Test(description = "#8296: FailureEvidence captures mobile foreground state and fatal logcat on native runs")
    public void failureEvidenceCapturesMobileForensicsWhenNative() throws Exception {
        AndroidDriver driver = mockAndroidDriver(
                ApplicationState.NOT_RUNNING,
                "com.google.android.apps.nexuslauncher",
                "com.android.launcher3.Launcher",
                List.of("FATAL EXCEPTION: main Process: com.example.aut", "normal debug log line"));

        String json = FailureEvidence.render(
                LOCATOR, driver, List.of(), new RuntimeException("timeout"), Map.of("matchCount", 0), false);
        JsonNode root = MAPPER.readTree(json);

        Assert.assertEquals(root.path("expectedAppId").asText(), APP_ID);
        Assert.assertEquals(root.path("foregroundPackage").asText(), "com.google.android.apps.nexuslauncher");
        Assert.assertEquals(root.path("foregroundActivity").asText(), "com.android.launcher3.Launcher");
        Assert.assertEquals(root.path("applicationState").asText(), "NOT_RUNNING");
        Assert.assertEquals(root.path("androidRuntimeFatalLogs").size(), 1);
        Assert.assertTrue(root.path("androidRuntimeFatalLogs").get(0).asText().contains("FATAL EXCEPTION"));
    }

    @Test(description = "#8296: Monitor throttles probes, tolerates blank/failing capabilities/logs, and reads MobileLogSource snapshots")
    public void coversMonitorThrottlingBlankCapsLogSourcesAndHelpers() {
        WebDriver nonAppium = mock(WebDriver.class);
        MobileCrashDetector.Monitor monitor = new MobileCrashDetector.Monitor();
        monitor.checkOnEmptyLookup(nonAppium, LOCATOR);
        MobileCrashDetector.MobileForensics empty = MobileCrashDetector.collect(nonAppium);
        Assert.assertEquals(empty.expectedAppId(), "");
        Assert.assertEquals(MobileCrashDetector.formatTimeoutContext(empty), "");

        Assert.assertFalse(MobileCrashDetector.isAutCrashed(empty));
        Assert.assertFalse(MobileCrashDetector.isLauncherPackage(null));
        Assert.assertFalse(MobileCrashDetector.isLauncherPackage("   "));
        Assert.assertTrue(MobileCrashDetector.isAutCrashed(new MobileCrashDetector.MobileForensics(
                APP_ID, "", "", "NOT_RUNNING", List.of())));
        Assert.assertTrue(MobileCrashDetector.formatTimeoutContext(new MobileCrashDetector.MobileForensics(
                APP_ID, "com.sec.android.app.launcher", ".Launcher", "RUNNING_IN_BACKGROUND", List.of("FATAL"))).startsWith(" || mobileState="));
        Assert.assertTrue(MobileCrashDetector.formatCrashMessage(null, empty).contains("<unknown>"));
        Assert.assertNull(new MobileCrashDetector.AutCrashException("crashed").forensics());

        // Throttled repeated calls only probe once within 1s, and tolerate failing logcat + "null" caps.
        AndroidDriver flakyDriver = mock(AndroidDriver.class);
        Capabilities throwingCaps = mock(Capabilities.class);
        when(throwingCaps.getCapability("appium:appPackage")).thenThrow(new RuntimeException("cap error"));
        when(throwingCaps.getCapability("appPackage")).thenReturn("null");
        when(throwingCaps.getCapability("appium:bundleId")).thenReturn(null);
        when(throwingCaps.getCapability("bundleId")).thenReturn(" ");
        when(flakyDriver.getCapabilities()).thenReturn(throwingCaps);
        when(flakyDriver.queryAppState(APP_ID)).thenReturn(ApplicationState.RUNNING_IN_FOREGROUND);
        when(flakyDriver.manage()).thenThrow(new RuntimeException("logcat disabled"));

        MobileCrashDetector.Monitor throttledMonitor = new MobileCrashDetector.Monitor();
        throttledMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        throttledMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        throttledMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        throttledMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        verify(flakyDriver, org.mockito.Mockito.times(1)).queryAppState(APP_ID);

        // Blank expectedAppId skips queryAppState completely; throwing getCapabilities is safely ignored.
        SHAFT.Properties.mobile.set().appPackage("");
        when(flakyDriver.getCapabilities()).thenThrow(new RuntimeException("caps unavailable"));
        MobileCrashDetector.Monitor noAppMonitor = new MobileCrashDetector.Monitor();
        noAppMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        noAppMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        noAppMonitor.checkOnEmptyLookup(flakyDriver, LOCATOR);
        verify(flakyDriver, org.mockito.Mockito.times(1)).queryAppState(APP_ID);

        // MobileLogSource snapshot errors + messages populate fatalLogLines and truncate > 400-char lines.
        SHAFT.Properties.mobile.set().appPackage(APP_ID);
        String oversized = "AndroidRuntime crash details: " + "z".repeat(450);
        MobileLogSource.Snapshot snapshot = new MobileLogSource.Snapshot(
                true,
                List.of(
                        new MobileLogMessage(Instant.now(), "logcat", "   "),
                        new MobileLogMessage(Instant.now(), "logcat", "E/AndroidRuntime: process: com.example.aut"),
                        new MobileLogMessage(Instant.now(), "logcat", "AndroidRuntime uncaught exception"),
                        new MobileLogMessage(Instant.now(), "logcat", "E AndroidRuntime fatal")),
                List.of(new MobileLogError(Instant.now(), "logcat", "RuntimeException", oversized)));
        try (var mockedLogs = org.mockito.Mockito.mockStatic(MobileLogSource.class)) {
            mockedLogs.when(() -> MobileLogSource.snapshotIfPresent(flakyDriver)).thenReturn(Optional.of(snapshot));
            MobileCrashDetector.MobileForensics snapForensics = MobileCrashDetector.collect(flakyDriver);
            Assert.assertEquals(snapForensics.fatalLogLines().size(), 4);
            Assert.assertTrue(snapForensics.fatalLogLines().getFirst().endsWith("…"),
                    snapForensics.fatalLogLines().toString());
        }
    }

    private static AndroidDriver mockAndroidDriver(
            ApplicationState appState,
            String foregroundPackage,
            String foregroundActivity,
            List<String> logMessages) {
        AndroidDriver driver = mock(AndroidDriver.class, withSettings().extraInterfaces(TakesScreenshot.class));
        DesiredCapabilities caps = new DesiredCapabilities();
        caps.setCapability("appium:appPackage", APP_ID);
        when(driver.getCapabilities()).thenReturn(caps);
        when(driver.getCurrentPackage()).thenReturn(foregroundPackage);
        when(driver.currentActivity()).thenReturn(foregroundActivity);
        when(driver.queryAppState(APP_ID)).thenReturn(appState);

        WebDriver.Options options = mock(WebDriver.Options.class);
        Logs logs = mock(Logs.class);
        List<LogEntry> entries = logMessages.stream()
                .map(msg -> new LogEntry(Level.SEVERE, 1L, msg))
                .toList();
        when(logs.get("logcat")).thenReturn(new LogEntries(entries));
        when(options.logs()).thenReturn(logs);
        when(driver.manage()).thenReturn(options);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(PNG);
        return driver;
    }

    private static boolean hasCause(Throwable failure, Class<? extends Throwable> type) {
        for (Throwable cursor = failure; cursor != null; cursor = cursor.getCause()) {
            if (type.isInstance(cursor)) {
                return true;
            }
        }
        return false;
    }
}
