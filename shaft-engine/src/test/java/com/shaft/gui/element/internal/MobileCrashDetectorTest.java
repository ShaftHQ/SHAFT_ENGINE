package com.shaft.gui.element.internal;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.shaft.driver.SHAFT;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.FlakeProfiler;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.appmanagement.ApplicationState;
import org.openqa.selenium.By;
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

import java.util.List;
import java.util.Map;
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
