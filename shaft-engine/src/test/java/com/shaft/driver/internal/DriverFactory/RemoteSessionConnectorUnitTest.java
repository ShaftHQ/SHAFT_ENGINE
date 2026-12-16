package com.shaft.driver.internal.DriverFactory;

import com.shaft.driver.SHAFT;
import com.sun.net.httpserver.HttpServer;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.flutter.ios.FlutterIOSDriver;
import io.appium.java_client.ios.IOSDriver;
import io.appium.java_client.remote.AutomationName;
import io.appium.java_client.windows.WindowsDriver;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.ImmutableCapabilities;
import org.openqa.selenium.MutableCapabilities;
import org.openqa.selenium.SessionNotCreatedException;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.remote.LocalFileDetector;
import org.openqa.selenium.remote.RemoteWebDriver;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.MalformedURLException;
import java.net.URISyntaxException;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

public class RemoteSessionConnectorUnitTest {

    @Test
    public void pingCoversReadyNon2xxAndEmptyFailureTimeoutBranches() throws Exception {
        int originalPingTimeout = SHAFT.Properties.timeouts.timeoutForRemoteServerToBeUp();
        AtomicInteger responseStatus = new AtomicInteger(200);
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
        server.createContext("/wd/hub/status/", exchange -> {
            byte[] payload = "{\"value\":{\"ready\":true}}".getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(responseStatus.get(), payload.length);
            exchange.getResponseBody().write(payload);
            exchange.close();
        });
        server.start();
        String hubUrl = "http://127.0.0.1:" + server.getAddress().getPort() + "/wd/hub";
        try {
            SHAFT.Properties.timeouts.set().timeoutForRemoteServerToBeUp(1);
            Assert.assertEquals(RemoteSessionConnector.attemptRemoteServerPing(hubUrl), 200);

            responseStatus.set(503);
            SHAFT.Properties.timeouts.set().timeoutForRemoteServerToBeUp(0);
            RuntimeException err = Assert.expectThrows(RuntimeException.class,
                    () -> RemoteSessionConnector.attemptRemoteServerPing(hubUrl));
            Assert.assertTrue(String.valueOf(err.getMessage()).contains("BS-TIMEOUT"));

            // Also cover null cause on DriverFactoryHelperSupport failure builders directly.
            RuntimeException initFailure = DriverFactoryHelperSupport.createSessionInitializationFailure(
                    "remote ping", 0L, null, null, null);
            Assert.assertTrue(String.valueOf(initFailure.getMessage()).contains("Failed to initialize"));
        } finally {
            SHAFT.Properties.timeouts.set().timeoutForRemoteServerToBeUp(originalPingTimeout);
            server.stop(0);
        }
    }

    @Test
    public void nonRetryableAndNullMessageSessionFailuresAreHandled() {
        String originalPlatform = SHAFT.Properties.platform.targetPlatform();
        String originalAddress = SHAFT.Properties.platform.executionAddress();
        int originalTimeout = SHAFT.Properties.timeouts.remoteServerInstanceCreationTimeout();
        try {
            SHAFT.Properties.platform.set().targetPlatform("Linux").executionAddress("http://127.0.0.1:4444/wd/hub");
            SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(1);
            for (String reason : List.of(
                    "platformName missing in the capabilities",
                    "feature is not allowed on your current plan",
                    "parallel limit has been exhausted")) {
                try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                        RemoteWebDriver.class,
                        (mock, context) -> Mockito.doThrow(new SessionNotCreatedException(reason))
                                .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                    long startNanos = System.nanoTime();
                    RuntimeException failure = Assert.expectThrows(RuntimeException.class,
                            () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                    new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                    long elapsedMs = (System.nanoTime() - startNanos) / 1_000_000L;
                    Assert.assertTrue(elapsedMs < 5_000L, "Expected fast break for non-retryable error: " + reason);
                    Assert.assertTrue(String.valueOf(failure.getMessage()).contains("Failed to initialize"));
                }
            }

            // Null message branch in isNonRetryableSessionFailure plus Thread interrupt during retry sleep.
            SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(0);
            SessionNotCreatedException nullMessageFailure = new SessionNotCreatedException("ignored") {
                @Override
                @javax.annotation.Nullable
                public String getMessage() {
                    return null;
                }
            };
            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.doThrow(nullMessageFailure)
                            .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                RuntimeException failure = Assert.expectThrows(RuntimeException.class,
                        () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Assert.assertTrue(String.valueOf(failure.getMessage()).contains("BS-TIMEOUT"));
            }

            // URISyntaxException immediate break branch + non-timeout buildRemoteConnectionFailure.
            try (MockedStatic<RemoteSessionConnector> mocked = Mockito.mockStatic(
                    RemoteSessionConnector.class, Mockito.CALLS_REAL_METHODS)) {
                mocked.when(() -> RemoteSessionConnector.connectToRemoteServer(
                                Mockito.any(), Mockito.anyString(), Mockito.anyBoolean()))
                        .thenThrow(new URISyntaxException("bad://uri", "invalid"));
                SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(1);
                RuntimeException uriFailure = Assert.expectThrows(RuntimeException.class,
                        () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Assert.assertTrue(String.valueOf(uriFailure.getMessage()).contains("Failed to initialize"));
            }
        } finally {
            SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(originalTimeout);
            SHAFT.Properties.platform.set().targetPlatform(originalPlatform).executionAddress(originalAddress);
        }
    }

    @Test
    public void handlesTimeoutInterruptedAndDirectWebDriverExceptionBranches() {
        String originalPlatform = SHAFT.Properties.platform.targetPlatform();
        String originalAddress = SHAFT.Properties.platform.executionAddress();
        int originalTimeout = SHAFT.Properties.timeouts.remoteServerInstanceCreationTimeout();
        try {
            SHAFT.Properties.platform.set().targetPlatform("Linux").executionAddress("http://127.0.0.1:4444/wd/hub");
            SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(0);

            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.doThrow(new TimeoutException("timed out"))
                            .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                RuntimeException err = Assert.expectThrows(RuntimeException.class,
                        () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Assert.assertTrue(String.valueOf(err.getMessage()).contains("BS-TIMEOUT"));
            }

            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.doThrow(
                                    new WebDriverException("outer", new java.util.concurrent.TimeoutException("inner")))
                            .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                RuntimeException err = Assert.expectThrows(RuntimeException.class,
                        () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Assert.assertTrue(String.valueOf(err.getMessage()).contains("BS-TIMEOUT"));
            }

            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.doThrow(new WebDriverException("non-timeout failure"))
                            .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                WebDriverException err = Assert.expectThrows(WebDriverException.class,
                        () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Assert.assertTrue(String.valueOf(err.getMessage()).contains("non-timeout failure"));
            }

            // Cover @SneakyThrows InterruptedException propagation during retry sleep.
            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.doThrow(new TimeoutException("retryable"))
                            .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class)))) {
                Thread.currentThread().interrupt();
                try {
                    Throwable thrown = Assert.expectThrows(Throwable.class,
                            () -> RemoteSessionConnector.attemptRemoteServerConnection(
                                    new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                    Assert.assertTrue(thrown instanceof InterruptedException);
                } finally {
                    Thread.interrupted();
                }
            }
        } finally {
            SHAFT.Properties.timeouts.set().remoteServerInstanceCreationTimeout(originalTimeout);
            SHAFT.Properties.platform.set().targetPlatform(originalPlatform).executionAddress(originalAddress);
        }
    }

    @Test
    public void validatesNullBlankUrlsRewritesLambdaTestAndQuitsLeakedDriver() throws Exception {
        String originalPlatform = SHAFT.Properties.platform.targetPlatform();
        String originalAddress = SHAFT.Properties.platform.executionAddress();
        try {
            Assert.expectThrows(MalformedURLException.class,
                    () -> RemoteSessionConnector.connectToRemoteServer(new ImmutableCapabilities(), null, false));
            Assert.expectThrows(MalformedURLException.class,
                    () -> RemoteSessionConnector.connectToRemoteServer(new ImmutableCapabilities(), "   ", false));

            SHAFT.Properties.platform.set().targetPlatform("Linux").executionAddress("hub.lambdatest.com");
            try (MockedConstruction<RemoteWebDriver> mocked = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> Mockito.when(mock.getCapabilities()).thenReturn(new ImmutableCapabilities()))) {
                Assert.assertNotNull(RemoteSessionConnector.connectToRemoteServer(
                        new ImmutableCapabilities(), "http://user:key@hub.lambdatest.com/wd/hub", false));
                Assert.assertNotNull(RemoteSessionConnector.connectToRemoteServer(
                        new ImmutableCapabilities(), "https://user:key@hub.lambdatest.com/wd/hub", false));
                Assert.assertNotNull(RemoteSessionConnector.connectToRemoteServer(
                        new ImmutableCapabilities(), "http://user:key@hub.lambdatest.com/wd/hub", true));
                Assert.assertNotNull(RemoteSessionConnector.connectToRemoteServer(
                        new ImmutableCapabilities(), "https://user:key@hub.lambdatest.com/wd/hub", true));
                Assert.assertEquals(mocked.constructed().size(), 4);
            }

            SHAFT.Properties.platform.set().executionAddress("http://127.0.0.1:4444/wd/hub");
            AtomicReference<RemoteWebDriver> leaked = new AtomicReference<>();
            try (MockedConstruction<RemoteWebDriver> ignored = Mockito.mockConstruction(
                    RemoteWebDriver.class,
                    (mock, context) -> {
                        leaked.set(mock);
                        Mockito.doThrow(new IllegalStateException("post-creation fail"))
                                .when(mock).setFileDetector(Mockito.any(LocalFileDetector.class));
                    })) {
                Assert.expectThrows(IllegalStateException.class,
                        () -> RemoteSessionConnector.connectToRemoteServer(
                                new ImmutableCapabilities(), "http://127.0.0.1:4444/wd/hub", false));
                Mockito.verify(leaked.get()).quit();
            }
        } finally {
            SHAFT.Properties.platform.set().targetPlatform(originalPlatform).executionAddress(originalAddress);
        }
    }

    @Test
    public void routesAndroidIosFlutterAndWindowsAppiumDrivers() throws Exception {
        String originalPlatform = SHAFT.Properties.platform.targetPlatform();
        String originalAddress = SHAFT.Properties.platform.executionAddress();
        try {
            SHAFT.Properties.platform.set().targetPlatform("Windows").executionAddress("http://127.0.0.1:4723");
            MutableCapabilities winCaps = new MutableCapabilities();
            winCaps.setCapability("appium:automationName", "Windows");
            try (MockedConstruction<WindowsDriver> mocked = Mockito.mockConstruction(WindowsDriver.class)) {
                WebDriver driver = RemoteSessionConnector.connectToRemoteServer(
                        winCaps, "http://127.0.0.1:4723", false);
                Assert.assertSame(driver, mocked.constructed().getFirst());
            }

            SHAFT.Properties.platform.set().targetPlatform("Android");
            MutableCapabilities androidCaps = new MutableCapabilities();
            androidCaps.setCapability("platformName", "Android");
            try (MockedConstruction<AndroidDriver> mocked = Mockito.mockConstruction(AndroidDriver.class)) {
                WebDriver driver = RemoteSessionConnector.connectToRemoteServer(
                        androidCaps, "http://127.0.0.1:4723", false);
                Assert.assertSame(driver, mocked.constructed().getFirst());
            }

            SHAFT.Properties.platform.set().targetPlatform("iOS");
            MutableCapabilities iosCaps = new MutableCapabilities();
            iosCaps.setCapability("platformName", "iOS");
            try (MockedConstruction<IOSDriver> mocked = Mockito.mockConstruction(IOSDriver.class)) {
                WebDriver driver = RemoteSessionConnector.connectToRemoteServer(
                        iosCaps, "http://127.0.0.1:4723", false);
                Assert.assertSame(driver, mocked.constructed().getFirst());
            }

            iosCaps.setCapability("appium:automationName", AutomationName.FLUTTER_INTEGRATION);
            try (MockedConstruction<FlutterIOSDriver> mocked = Mockito.mockConstruction(FlutterIOSDriver.class)) {
                WebDriver driver = RemoteSessionConnector.connectToRemoteServer(
                        iosCaps, "http://127.0.0.1:4723", false);
                Assert.assertSame(driver, mocked.constructed().getFirst());
            }
        } finally {
            SHAFT.Properties.platform.set().targetPlatform(originalPlatform).executionAddress(originalAddress);
        }
    }
}
