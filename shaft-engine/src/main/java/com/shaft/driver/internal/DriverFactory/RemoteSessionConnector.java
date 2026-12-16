package com.shaft.driver.internal.DriverFactory;

import com.shaft.api.RestActions;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.ReportManagerHelper;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.flutter.android.FlutterAndroidDriver;
import io.appium.java_client.flutter.ios.FlutterIOSDriver;
import io.appium.java_client.ios.IOSDriver;
import io.appium.java_client.windows.WindowsDriver;
import lombok.SneakyThrows;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.SessionNotCreatedException;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.remote.LocalFileDetector;
import org.openqa.selenium.remote.RemoteWebDriver;
import org.openqa.selenium.remote.http.ConnectionFailedException;

import java.net.MalformedURLException;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.URL;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Package-private remote server ping, retry, and WebDriver/Appium session instantiation helpers.
 */
final class RemoteSessionConnector {
    private static final int APPIUM_SERVER_INITIALIZATION_POLLING_INTERVAL_SECONDS = 1;
    private static final int APPIUM_SERVER_PREPARATION_POLLING_INTERVAL_SECONDS = 1;

    private RemoteSessionConnector() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Polls the remote server {@code status/} endpoint until it returns a 2xx response or times out.
     *
     * @param targetHubUrl configured remote server hub URL
     * @return HTTP status code from the successful {@code status/} probe
     */
    @SneakyThrows({InterruptedException.class, MalformedURLException.class})
    static int attemptRemoteServerPing(@javax.annotation.Nullable String targetHubUrl) {
        // Read live (not cached in a static field, issue #3826) so runtime timeout overrides apply.
        long appiumServerInitializationTimeout = TimeUnit.MINUTES.toSeconds(Properties.timeouts.timeoutForRemoteServerToBeUp());
        boolean serverReady = false;
        var session = new RestActions(DriverFactoryHelperSupport.normalizeRemoteServerPingBaseUrl(targetHubUrl));
        var statusCode = 500;
        var pingFailures = new ArrayList<Throwable>();
        var startTime = System.currentTimeMillis();
        do {
            try {
                statusCode = session.buildNewRequest("status/", RestActions.RequestType.GET)
                        .perform().getResponse().andReturn().statusCode();
                if (statusCode >= 200 && statusCode < 300) {
                    serverReady = true;
                }
            } catch (Throwable throwable) {
                pingFailures.add(throwable);
                ReportManagerHelper.logDiscrete(throwable, Level.DEBUG);
            }
            if (!serverReady) {
                //noinspection BusyWait
                Thread.sleep(TimeUnit.SECONDS.toMillis(APPIUM_SERVER_INITIALIZATION_POLLING_INTERVAL_SECONDS));
            }
        } while (!serverReady && (System.currentTimeMillis() - startTime < TimeUnit.SECONDS.toMillis(appiumServerInitializationTimeout)));
        if (!serverReady) {
            var primaryFailure = pingFailures.isEmpty() ? null : pingFailures.getLast();
            throw DriverFactoryHelperSupport.createSessionInitializationTimeoutFailure(
                    "checking the remote server status endpoint",
                    appiumServerInitializationTimeout,
                    startTime,
                    primaryFailure,
                    pingFailures,
                    targetHubUrl);
        }
        return statusCode;
    }

    /**
     * Retries remote WebDriver/Appium session creation until it succeeds, hits a non-retryable
     * capability/plan error, or exhausts the configured creation timeout.
     *
     * @param capabilities desired session capabilities
     * @param targetHubUrl configured remote hub URL
     * @param mobileWebExecution whether the current run targets mobile web
     * @return established WebDriver session
     */
    @SneakyThrows({InterruptedException.class, MalformedURLException.class})
    static WebDriver attemptRemoteServerConnection(
            Capabilities capabilities,
            @javax.annotation.Nullable String targetHubUrl,
            boolean mobileWebExecution) {
        // Read live (not cached in a static field, issue #3826) so runtime timeout overrides apply.
        long timeoutSeconds = TimeUnit.MINUTES.toSeconds(Properties.timeouts.remoteServerInstanceCreationTimeout());
        long timeoutMillis = TimeUnit.SECONDS.toMillis(timeoutSeconds);
        long startTime = System.currentTimeMillis();
        Throwable primaryFailure = null;
        var connectionFailures = new ArrayList<Throwable>();
        do {
            try {
                return connectToRemoteServer(capabilities, targetHubUrl, mobileWebExecution);
            } catch (URISyntaxException uriSyntaxException) {
                // URL is malformed -- retrying will not help; break immediately.
                primaryFailure = uriSyntaxException;
                connectionFailures.add(uriSyntaxException);
                ReportManagerHelper.logDiscrete(uriSyntaxException, Level.DEBUG);
                break;
            } catch (SessionNotCreatedException | ConnectionFailedException sessionFailure) {
                primaryFailure = sessionFailure;
                connectionFailures.add(sessionFailure);
                if (isNonRetryableSessionFailure(sessionFailure.getMessage())) {
                    break;
                }
                ReportManagerHelper.logDiscrete(sessionFailure, Level.DEBUG);
            } catch (TimeoutException timeoutException) {
                primaryFailure = timeoutException;
                connectionFailures.add(timeoutException);
                ReportManagerHelper.logDiscrete(timeoutException, Level.DEBUG);
            } catch (WebDriverException webDriverException) {
                if (!DriverFactoryHelperSupport.isCausedBy(
                        webDriverException, java.util.concurrent.TimeoutException.class)) {
                    throw webDriverException;
                }
                primaryFailure = webDriverException;
                connectionFailures.add(webDriverException);
                ReportManagerHelper.logDiscrete(webDriverException, Level.DEBUG);
            }
            //noinspection BusyWait
            Thread.sleep(TimeUnit.SECONDS.toMillis(APPIUM_SERVER_PREPARATION_POLLING_INTERVAL_SECONDS));
        } while (System.currentTimeMillis() - startTime < timeoutMillis);
        throw buildRemoteConnectionFailure(
                timeoutSeconds, timeoutMillis, startTime, primaryFailure, connectionFailures, targetHubUrl);
    }

    /**
     * Opens a single remote WebDriver/Appium session against the resolved execution URL.
     *
     * @param capabilities desired session capabilities
     * @param targetHubUrl configured remote hub URL
     * @param mobileWebExecution whether the current run targets mobile web
     * @return established WebDriver session
     * @throws URISyntaxException when URI parsing fails
     * @throws MalformedURLException when the hub URL is missing or invalid
     */
    static WebDriver connectToRemoteServer(
            Capabilities capabilities,
            @javax.annotation.Nullable String targetHubUrl,
            boolean mobileWebExecution) throws URISyntaxException, MalformedURLException {
        String targetExecutionUrl = resolveTargetExecutionUrl(targetHubUrl, mobileWebExecution);
        ReportManagerHelper.logDiscrete(
                "Target Execution URI used for remote connection: `"
                        + DriverFactoryHelperSupport.redactUriCredentials(targetExecutionUrl) + "`.",
                Level.DEBUG);
        ReportManagerHelper.logDiscrete("Capabilities after processing: `" + capabilities + "`.", Level.DEBUG);
        try {
            URL targetExecutionUrlObject = URI.create(targetExecutionUrl).toURL();
            return instantiateRemoteDriver(targetExecutionUrlObject, capabilities);
        } catch (Throwable throwable) {
            ReportManagerHelper.logDiscrete(throwable, Level.DEBUG);
            throw throwable;
        }
    }

    private static boolean isNonRetryableSessionFailure(@javax.annotation.Nullable String message) {
        return message != null
                && (message.contains("missing in the capabilities")
                || message.contains("not allowed on your current plan")
                || message.contains("has been exhausted"));
    }

    private static RuntimeException buildRemoteConnectionFailure(
            long timeoutSeconds,
            long timeoutMillis,
            long startTime,
            @javax.annotation.Nullable Throwable primaryFailure,
            List<Throwable> connectionFailures,
            @javax.annotation.Nullable String targetHubUrl) {
        if (System.currentTimeMillis() - startTime >= timeoutMillis) {
            return DriverFactoryHelperSupport.createSessionInitializationTimeoutFailure(
                    "creating a remote WebDriver session",
                    timeoutSeconds,
                    startTime,
                    primaryFailure,
                    connectionFailures,
                    targetHubUrl);
        }
        return DriverFactoryHelperSupport.createSessionInitializationFailure(
                "creating a remote WebDriver session",
                startTime,
                primaryFailure,
                connectionFailures,
                targetHubUrl);
    }

    private static String resolveTargetExecutionUrl(
            @javax.annotation.Nullable String targetHubUrl, boolean mobileWebExecution)
            throws MalformedURLException {
        if (targetHubUrl == null || targetHubUrl.isBlank()) {
            throw new MalformedURLException("Remote server URL must not be null or blank.");
        }
        if (!Properties.platform.executionAddress().contains("lambdatest")) {
            return targetHubUrl;
        }
        if (!mobileWebExecution) {
            String targetMobileHubUrl = targetHubUrl.replace("@", "@mobile-");
            return targetMobileHubUrl.startsWith("http://")
                    ? targetMobileHubUrl.replaceFirst("^http://", "https://")
                    : targetMobileHubUrl;
        }
        return targetHubUrl.startsWith("https://")
                ? targetHubUrl
                : targetHubUrl.replaceFirst("^http://", "https://");
    }

    private static WebDriver instantiateRemoteDriver(URL targetExecutionUrlObject, Capabilities capabilities) {
        var resolvedPlatform = MobilePlatformResolver.resolve(capabilities);
        if (resolvedPlatform == MobilePlatformResolver.MobilePlatform.ANDROID) {
            return DriverFactoryHelperSupport.isFlutterAppiumExecution(capabilities)
                    ? new FlutterAndroidDriver(targetExecutionUrlObject, capabilities)
                    : new AndroidDriver(targetExecutionUrlObject, capabilities);
        }
        if (resolvedPlatform == MobilePlatformResolver.MobilePlatform.IOS) {
            return DriverFactoryHelperSupport.isFlutterAppiumExecution(capabilities)
                    ? new FlutterIOSDriver(targetExecutionUrlObject, capabilities)
                    : new IOSDriver(targetExecutionUrlObject, capabilities);
        }
        if (DriverFactoryHelperSupport.isWindowsAppiumExecution(capabilities)) {
            return new WindowsDriver(targetExecutionUrlObject, capabilities);
        }
        return createAugmentedRemoteWebDriver(targetExecutionUrlObject, capabilities);
    }

    private static WebDriver createAugmentedRemoteWebDriver(URL targetExecutionUrlObject, Capabilities capabilities) {
        var driver = new RemoteWebDriver(
                targetExecutionUrlObject,
                capabilities,
                DriverFactoryHelperSupport.createRemoteWebDriverClientConfig(targetExecutionUrlObject));
        try {
            driver.setFileDetector(new LocalFileDetector());
            return DriverFactoryHelperSupport.augmentRemoteWebDriver(driver, Properties.platform.enableBiDi());
        } catch (Throwable postCreationFailure) {
            // Quit the already-created grid session so a post-creation failure never leaks a slot (#3811).
            DriverFactoryHelperSupport.quitLeakedRemoteDriverBestEffort(driver, postCreationFailure);
            throw postCreationFailure;
        }
    }
}
