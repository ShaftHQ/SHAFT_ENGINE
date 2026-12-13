package com.shaft.driver.internal.DriverFactory;

import com.shaft.driver.DriverFactory.DriverType;
import com.shaft.gui.browser.internal.BidiConsoleLogSource;
import com.shaft.gui.browser.internal.BidiNetworkActivitySource;
import com.shaft.gui.browser.internal.BidiPermissionState;
import com.shaft.gui.browser.internal.BrowserEmulationManager;
import com.shaft.gui.browser.internal.BrowserNetworkInterceptor;
import com.shaft.gui.browser.internal.BrowserStorageStateManager;
import com.shaft.gui.browser.internal.CdpWebSocketTraceSource;
import com.shaft.gui.browser.internal.LegacyConsoleLogSource;
import com.shaft.gui.internal.healing.HealingManager;
import com.shaft.gui.internal.video.RecordManager;
import com.shaft.gui.mobile.internal.MobileLogSource;
import com.shaft.gui.mobile.internal.MobilePerformanceState;
import com.shaft.gui.mobile.internal.MobileRecordingState;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureTraceReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.Setting;
import io.appium.java_client.remote.AutomationName;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.HasAuthentication;
import org.openqa.selenium.Platform;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.bidi.BiDiProvider;
import org.openqa.selenium.devtools.HasDevTools;
import org.openqa.selenium.remote.Augmenter;
import org.openqa.selenium.remote.RemoteWebDriver;
import org.openqa.selenium.remote.http.ClientConfig;
import tools.jackson.databind.json.JsonMapper;

import java.net.MalformedURLException;
import java.net.URI;
import java.net.URL;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;

/**
 * Package-private augmentation, capability detection, failure classification, URL/timeout helpers,
 * session cleanup, and log-collection helpers extracted from {@link DriverFactoryHelper}.
 */
final class DriverFactoryHelperSupport {

    private DriverFactoryHelperSupport() {
    }

    static RuntimeException createSessionInitializationTimeoutFailure(
            String sessionDescription, long timeoutInSeconds, long startTimeInMillis,
            Throwable primaryCause, List<Throwable> priorFailures, String targetEndpoint) {
        var message = "BS-TIMEOUT. Timed out while " + sessionDescription + ".";
        var failureCategory = RemoteGridPreflight.classifyRemoteSessionFailure(primaryCause);
        if (isActionableRemoteFailureCategory(failureCategory)) {
            message = message + " Category: " + failureCategory + ".";
        }
        if (timeoutInSeconds > 0) {
            message = message + " Configured timeout: " + timeoutInSeconds + "s.";
        }
        message = message + " Elapsed time: " + (System.currentTimeMillis() - startTimeInMillis) + "ms.";
        var redactedTarget = redactUriCredentials(targetEndpoint);
        if (!redactedTarget.isBlank()) {
            message = message + " Target: `" + redactedTarget + "`.";
        }
        var timeoutException = new java.util.concurrent.TimeoutException(message);
        if (primaryCause != null) {
            timeoutException.initCause(primaryCause);
        }
        addSuppressedFailures(timeoutException, priorFailures, primaryCause);
        var initializationFailure = new RuntimeException(
                "Failed to initialize session before timeout. " + message, timeoutException);
        addSuppressedFailures(initializationFailure, priorFailures, primaryCause);
        return initializationFailure;
    }

    static RuntimeException createSessionInitializationFailure(
            String sessionDescription, long startTimeInMillis,
            Throwable primaryCause, List<Throwable> priorFailures, String targetEndpoint) {
        var message = "Failed to initialize " + sessionDescription + " session. Elapsed time: "
                + (System.currentTimeMillis() - startTimeInMillis) + "ms.";
        var failureCategory = RemoteGridPreflight.classifyRemoteSessionFailure(primaryCause);
        if (isActionableRemoteFailureCategory(failureCategory)) {
            message = message + " Category: " + failureCategory + ".";
        }
        var redactedTarget = redactUriCredentials(targetEndpoint);
        if (!redactedTarget.isBlank()) {
            message = message + " Target: `" + redactedTarget + "`.";
        }
        var initializationFailure = (primaryCause == null)
                ? new RuntimeException(message)
                : new RuntimeException(message, primaryCause);
        addSuppressedFailures(initializationFailure, priorFailures, primaryCause);
        return initializationFailure;
    }

    private static void addSuppressedFailures(
            Throwable failureTarget, List<Throwable> candidateFailures, Throwable rootCause) {
        if (failureTarget == null || candidateFailures == null) {
            return;
        }
        for (var candidateFailure : candidateFailures) {
            if (candidateFailure == null || candidateFailure == failureTarget || candidateFailure == rootCause) {
                continue;
            }
            var alreadySuppressed = false;
            for (var suppressedFailure : failureTarget.getSuppressed()) {
                if (suppressedFailure == candidateFailure) {
                    alreadySuppressed = true;
                    break;
                }
            }
            if (!alreadySuppressed) {
                failureTarget.addSuppressed(candidateFailure);
            }
        }
    }

    private static boolean isActionableRemoteFailureCategory(String failureCategory) {
        return failureCategory != null
                && !failureCategory.isBlank()
                && !"unclassified remote failure".equals(failureCategory);
    }

    static boolean isCausedBy(Throwable throwable, Class<? extends Throwable> expectedCauseType) {
        var currentThrowable = throwable;
        while (currentThrowable != null) {
            if (expectedCauseType.isInstance(currentThrowable)) {
                return true;
            }
            currentThrowable = currentThrowable.getCause();
        }
        return false;
    }

    static String normalizeRemoteServerPingBaseUrl(String remoteServerUrl) throws MalformedURLException {
        if (remoteServerUrl == null || remoteServerUrl.isBlank()) {
            throw new MalformedURLException("Remote server URL must not be null or blank.");
        }
        var normalizedUrl = remoteServerUrl.trim();
        if (!normalizedUrl.toLowerCase(Locale.ROOT).startsWith("http")) {
            normalizedUrl = "http://" + normalizedUrl;
        }
        URI uri;
        try {
            uri = URI.create(normalizedUrl);
        } catch (IllegalArgumentException illegalArgumentException) {
            var malformedURLException = new MalformedURLException("Invalid remote server URL `" + remoteServerUrl + "`.");
            malformedURLException.addSuppressed(illegalArgumentException);
            throw malformedURLException;
        }
        var path = uri.getPath();
        String normalizedPath = (path == null || path.isBlank()) ? "/" : (path.endsWith("/") ? path : path + "/");
        return uri.resolve(normalizedPath).toString();
    }

    static String redactUriCredentials(String url) {
        if (url == null) {
            return "";
        }
        try {
            URI uri = URI.create(url);
            String userInfo = uri.getUserInfo();
            if (userInfo != null && !userInfo.isEmpty()) {
                return url.replace(userInfo + "@", "***:***@");
            }
        } catch (IllegalArgumentException ignored) {
            // Fall through and return raw URL.
        }
        return url;
    }

    static ClientConfig createRemoteWebDriverClientConfig(URL targetExecutionUrl) {
        var timeout = Duration.ofSeconds(Properties.timeouts.remoteServerConnectionAttemptTimeout());
        return ClientConfig.defaultConfig()
                .baseUrl(targetExecutionUrl)
                .connectionTimeout(timeout)
                .readTimeout(timeout);
    }

    static void quitLeakedRemoteDriverBestEffort(WebDriver driver, Throwable originalFailure) {
        if (driver == null) {
            return;
        }
        try {
            driver.quit();
        } catch (Throwable quitFailure) {
            if (originalFailure != null) {
                originalFailure.addSuppressed(quitFailure);
            }
            ReportManagerHelper.logDiscrete(quitFailure, Level.DEBUG);
        }
    }

    static String formatLocalDriverStartLog(DriverType driverType) {
        String targetPlatform = Properties.platform.targetPlatform().toLowerCase();
        String initialLog = "Starting local WebDriver session: \"" + targetPlatform + " | "
                + JavaHelper.convertToSentenceCase(driverType.getValue()) + "\"";
        if (Properties.web.headlessExecution()) {
            initialLog = initialLog + ", headless";
        }
        return initialLog.replace(targetPlatform, JavaHelper.convertToSentenceCase(targetPlatform));
    }

    static boolean isSafariSessionRecoveryError(DriverType driverType, String message) {
        return driverType == DriverType.SAFARI && message != null
                && (message.contains("The Safari instance is already paired")
                || message.contains("The session timed out while connecting to a Safari instance"));
    }

    static void killStaleSafariProcesses() {
        try {
            new com.shaft.cli.TerminalActions().performTerminalCommands(Arrays.asList(
                    "osascript -e 'quit app \"Safari\"'", "osascript -e 'quit app \"safaridriver\"'",
                    "pkill -x Safari", "pkill -x safaridriver",
                    "killall Safari", "killall safaridriver"));
        } catch (Throwable throwable) {
            ReportManagerHelper.logDiscrete(throwable, Level.DEBUG);
        }
    }

    static void sleepQuietly(long millis) {
        try {
            Thread.sleep(millis);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            ReportManagerHelper.logDiscrete(e, Level.DEBUG);
        }
    }

    static WebDriver augmentRemoteWebDriver(RemoteWebDriver driver, boolean enableBiDi) {
        var augmenter = new Augmenter();
        if (enableBiDi) {
            augmenter = augmenter.addDriverAugmentation(new BiDiProvider());
        }
        var augmentedDriver = augmenter.augment(driver);
        ReportManagerHelper.logDiscrete("Remote session capabilities after augmentation: `" + driver.getCapabilities()
                + "`. HasAuthentication=" + (augmentedDriver instanceof HasAuthentication)
                + ", HasDevTools=" + (augmentedDriver instanceof HasDevTools) + ".", Level.DEBUG);
        return augmentedDriver;
    }

    static boolean isWindowsPlatform() {
        return Platform.WINDOWS.toString().equalsIgnoreCase(Properties.platform.targetPlatform())
                || "windows".equalsIgnoreCase(Properties.platform.targetPlatform());
    }

    static boolean isWindowsAppiumExecution(Capabilities capabilities) {
        if (!isWindowsPlatform()) {
            return false;
        }
        String automationName = firstCapabilityValue(
                capabilities, "appium:automationName", "automationName", Properties.mobile.automationName());
        String app = firstCapabilityValue(capabilities, "appium:app", "app", Properties.mobile.app());
        return "windows".equalsIgnoreCase(automationName)
                || (DriverType.APPIUM_WINDOWS.getValue().equalsIgnoreCase(Properties.web.targetBrowserName())
                && !app.isBlank());
    }

    static boolean isFlutterAppiumExecution(Capabilities capabilities) {
        String automationName = firstCapabilityValue(
                capabilities, "appium:automationName", "automationName", Properties.mobile.automationName());
        return AutomationName.FLUTTER_INTEGRATION.equalsIgnoreCase(automationName);
    }

    static String firstCapabilityValue(
            Capabilities capabilities, String firstName, String secondName, String fallback) {
        Object first = capabilities == null ? null : capabilities.getCapability(firstName);
        if (first != null && !String.valueOf(first).isBlank()) {
            return String.valueOf(first);
        }
        Object second = capabilities == null ? null : capabilities.getCapability(secondName);
        if (second != null && !String.valueOf(second).isBlank()) {
            return String.valueOf(second);
        }
        return fallback == null ? "" : fallback;
    }

    static boolean isAppiumDriverType(DriverType driverType) {
        return switch (driverType) {
            case APPIUM_BROWSER, APPIUM_CHROME, APPIUM_CHROMIUM, APPIUM_FLUTTER,
                 APPIUM_MOBILE_NATIVE, APPIUM_SAMSUNG_BROWSER, APPIUM_WINDOWS -> true;
            default -> false;
        };
    }

    static void releaseSessionTrackers(WebDriver driver) {
        HealingManager.clear(driver);
        BrowserNetworkInterceptor.closeAndRemove(driver);
        BidiNetworkActivitySource.closeAndRemove(driver);
        CdpWebSocketTraceSource.closeAndRemove(driver);
        BidiConsoleLogSource.closeAndRemove(driver);
        LegacyConsoleLogSource.closeAndRemove(driver);
        MobileLogSource.closeAndRemove(driver);
        MobilePerformanceState.closeAndRemove(driver);
        MobileRecordingState.closeAndRemove(driver);
        RecordManager.clearVideoRecordingState(driver);
        BidiPermissionState.clearAndRemove(driver);
        BrowserEmulationManager.clearAndRemove(driver);
        FailureTraceReporter.clearPersistentSensitiveBrowserState(driver);
    }

    static void applyAndroidUiAutomatorSettings(AppiumDriver appiumDriver) {
        appiumDriver.setSetting(Setting.WAIT_FOR_IDLE_TIMEOUT, 5000);
        appiumDriver.setSetting(Setting.ALLOW_INVISIBLE_ELEMENTS, true);
        appiumDriver.setSetting(Setting.IGNORE_UNIMPORTANT_VIEWS, false);
        appiumDriver.setSetting("enableMultiWindows", true);
        appiumDriver.setSetting(Setting.MJPEG_SCALING_FACTOR, 25);
        appiumDriver.setSetting(Setting.MJPEG_SERVER_SCREENSHOT_QUALITY, 100);
        appiumDriver.setSetting("mjpegBilinearFiltering", true);
        if (Properties.mobile.verifyRunningLocale()) {
            RunningLocaleCheck.verify(appiumDriver, Properties.mobile.language(), Properties.mobile.locale());
        }
    }

    static String formatRemoteSessionStartLog(DriverType driverType, String redactedHubUrl) {
        String targetPlatform = Properties.platform.targetPlatform();
        boolean isMobile = Platform.ANDROID.toString().equalsIgnoreCase(targetPlatform)
                || Platform.IOS.toString().equalsIgnoreCase(targetPlatform);
        var initialLog = new StringBuilder("Starting remote WebDriver session: \"")
                .append(Properties.platform.targetPlatform());
        if (!isMobile) {
            initialLog.append(" | ").append(JavaHelper.convertToSentenceCase(driverType.getValue()));
        }
        initialLog.append(" | ").append(redactedHubUrl).append("\"");
        if (Properties.web.headlessExecution() && !isMobile) {
            initialLog.append(", headless");
        }
        return initialLog + ".";
    }

    static void attachWebDriverLogs(WebDriver driverToCollectLogsFrom) {
        if (!Properties.reporting.captureWebDriverLogs() || driverToCollectLogsFrom == null) {
            return;
        }
        try {
            var driverLogs = driverToCollectLogsFrom.manage().logs();
            driverLogs.getAvailableLogTypes().forEach(logType -> {
                var logBuilder = new StringBuilder();
                driverLogs.get(logType).getAll().forEach(
                        logEntry -> logBuilder.append(logEntry).append(System.lineSeparator()));
                ReportManagerHelper.attach("Selenium WebDriver Logs", logType, logBuilder.toString());
            });
        } catch (Exception e) {
            ReportManagerHelper.logDiscrete(e, Level.DEBUG);
        }
    }

    static String peekStorageStateOrigin(String filePath) {
        try {
            var mapper = JsonMapper.builder().build();
            BrowserStorageStateManager.StorageState state = mapper.readValue(
                    Path.of(filePath).toFile(), BrowserStorageStateManager.StorageState.class);
            return state.origin == null ? "" : state.origin;
        } catch (RuntimeException exception) {
            return "";
        }
    }
}
