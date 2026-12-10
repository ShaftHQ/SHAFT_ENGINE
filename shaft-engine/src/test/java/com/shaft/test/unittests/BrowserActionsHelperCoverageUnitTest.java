package com.shaft.test.unittests;

import com.shaft.driver.SHAFT;
import com.shaft.gui.browser.internal.BrowserActionsHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.properties.internal.Properties;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.*;
import org.openqa.selenium.chromium.ChromiumDriver;
import org.openqa.selenium.chromium.HasCdp;
import org.openqa.selenium.devtools.DevToolsException;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.awt.HeadlessException;
import java.nio.file.Path;
import java.util.Map;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.anyMap;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

@Test(singleThreaded = true)
public class BrowserActionsHelperCoverageUnitTest {
    private BrowserActionsHelper helper;
    private WebDriver driver;
    private WebDriver.Navigation navigation;
    private WebDriver.Options options;
    private WebDriver.Window window;

    @BeforeMethod(alwaysRun = true)
    public void setUp() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");

        helper = new BrowserActionsHelper(true);
        driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(JavascriptExecutor.class, TakesScreenshot.class));
        navigation = mock(WebDriver.Navigation.class);
        options = mock(WebDriver.Options.class);
        window = mock(WebDriver.Window.class);

        when(driver.navigate()).thenReturn(navigation);
        when(driver.manage()).thenReturn(options);
        when(options.window()).thenReturn(window);
        when(window.getSize()).thenReturn(new Dimension(1200, 800));
        doNothing().when(navigation).to(anyString());
    }

    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        Properties.clearForCurrentThread();
    }

    @Test
    public void shouldCoverNavigationAndUrlValidationPaths() {
        when(driver.getCurrentUrl()).thenReturn("https://example.com/start", "https://example.com/target", "https://example.com/target");
        helper.checkNavigationWasSuccessful(driver, "https://example.com/start", "https://example.com/target", "https://example.com/target");

        when(driver.getCurrentUrl()).thenReturn("https://example.com/initial", "https://example.com/final");
        helper.checkNavigationWasSuccessful(driver, "https://example.com/initial", "https://example.com/source", "https://example.com/final");

        String targetFixture = SHAFT.Properties.paths.testData() + "/dummy.html";
        helper.navigateToNewUrl(driver, "about:blank", targetFixture, "");
        verify(navigation).to(Path.of(targetFixture).toAbsolutePath().normalize().toUri().toString());

        SHAFT.Properties.web.set().targetBrowserName("safari");
        org.openqa.selenium.safari.SafariDriver safari = mock(org.openqa.selenium.safari.SafariDriver.class);
        WebDriver.Navigation safariNavigation = mock(WebDriver.Navigation.class);
        when(safari.navigate()).thenReturn(safariNavigation);
        helper.navigateToNewUrl(safari, "about:blank", "https://www.selenium.dev/selenium/web/xhtmlTest.html",
                "https://www.selenium.dev/selenium/web/xhtmlTest.html");
        verify(safariNavigation).to("https://www.selenium.dev/selenium/web/xhtmlTest.html");
    }

    @Test
    public void safariNavigateTimeoutShouldFailActionInsteadOfSoftPassing() {
        // Regression for #5827: classic Safari path must not swallow pageLoadTimeout and
        // soft-pass; hang proofs (never-respond) require navigateToURL to fail.
        // #5876: Allure step must use navigateToUrl, not stack-derived navigateToNewUrl.
        org.openqa.selenium.safari.SafariDriver safari = mock(org.openqa.selenium.safari.SafariDriver.class,
                Mockito.withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Navigation safariNavigation = mock(WebDriver.Navigation.class);
        when(safari.navigate()).thenReturn(safariNavigation);
        org.mockito.Mockito.doThrow(new TimeoutException("page load timeout"))
                .when(safariNavigation).to("https://example.com/hang");
        when(((JavascriptExecutor) safari).executeScript(anyString())).thenReturn("complete");

        RuntimeException thrown = Assert.expectThrows(RuntimeException.class,
                () -> helper.navigateToNewUrl(safari, "about:blank", "https://example.com/hang",
                        "https://example.com/hang"));
        String message = thrown.getMessage() == null ? "" : thrown.getMessage().toLowerCase();
        Assert.assertTrue(message.contains("navigate to url"),
                "Safari timeout Allure/fail name must be navigateToUrl, was: " + thrown.getMessage());
        Assert.assertFalse(message.contains("navigate to new url"),
                "Safari timeout must not report stack-derived navigateToNewUrl, was: " + thrown.getMessage());
    }

    @Test
    public void shouldCoverWebsiteDownAndFailureReportingBranches() {
        when(driver.getPageSource()).thenReturn("<html>healthy page</html>", "This site can’t be reached");

        helper.confirmThatWebsiteIsNotDown(driver, "https://example.com");

        Assert.assertThrows(RuntimeException.class,
                () -> helper.confirmThatWebsiteIsNotDown(driver, "https://example.com"));
        Assert.assertThrows(RuntimeException.class, helper::failAction);
        Assert.assertThrows(RuntimeException.class,
                () -> helper.failAction(new RuntimeException("forced")));
        Assert.assertThrows(RuntimeException.class,
                () -> helper.failAction(driver, "forced"));
        Assert.assertThrows(RuntimeException.class,
                () -> helper.failAction(driver, "forced", new RuntimeException("forced")));
        Assert.assertThrows(RuntimeException.class,
                () -> helper.failAction(driver, "customAction", "forced"));
        Assert.assertThrows(RuntimeException.class,
                () -> helper.failAction(driver, "customAction", "forced", new RuntimeException("forced")));
    }

    @Test
    public void shouldReportBrowserActionsHelperClassOnFailAction() {
        try (MockedStatic<FailureReporter> failureReporter = mockStatic(FailureReporter.class)) {
            helper.failAction(driver, "customAction", "forced", new RuntimeException("root"));

            failureReporter.verify(() -> FailureReporter.fail(eq(BrowserActionsHelper.class), anyString(), any(Throwable.class)));
        }
    }

    @Test
    public void shouldCoverCaptureSnapshotFallbackBranches() {
        when(driver.getPageSource()).thenReturn("<html>fallback source</html>");
        Assert.assertTrue(helper.capturePageSnapshot(driver).contains("fallback source"));

        WebDriver failingDriver = mock(WebDriver.class);
        when(failingDriver.getPageSource()).thenThrow(new WebDriverException("forced"));
        Assert.assertThrows(RuntimeException.class, () -> helper.capturePageSnapshot(failingDriver));

        ChromiumDriver chromiumDriver = mock(ChromiumDriver.class);
        when(chromiumDriver.executeCdpCommand(eq("Page.captureSnapshot"), anyMap()))
                .thenThrow(new DevToolsException("temporary issue"))
                .thenReturn(Map.of("data", "snapshot-data"));
        Assert.assertEquals(helper.capturePageSnapshot(chromiumDriver), "snapshot-data");
    }

    @Test
    public void augmentedRemoteCdpSessionShouldCaptureResourceCompleteMhtml() {
        WebDriver augmentedRemote = mock(WebDriver.class,
                Mockito.withSettings().extraInterfaces(HasCdp.class));
        when(((HasCdp) augmentedRemote).executeCdpCommand(eq("Page.captureSnapshot"), anyMap()))
                .thenReturn(Map.of("data", "From: <Saved by Blink>\nresource-complete"));
        when(augmentedRemote.getPageSource()).thenReturn("<html>structural fallback only</html>");

        String snapshot = helper.capturePageSnapshot(augmentedRemote);

        Assert.assertEquals(snapshot, "From: <Saved by Blink>\nresource-complete");
        verify((HasCdp) augmentedRemote).executeCdpCommand(eq("Page.captureSnapshot"), anyMap());
        verify(augmentedRemote, Mockito.never()).getPageSource();
    }

    @Test
    public void exhaustedRemoteCdpCaptureShouldUseStructuralPageSourceOnce() {
        WebDriver augmentedRemote = mock(WebDriver.class,
                Mockito.withSettings().extraInterfaces(HasCdp.class));
        when(((HasCdp) augmentedRemote).executeCdpCommand(eq("Page.captureSnapshot"), anyMap()))
                .thenThrow(new WebDriverException("first CDP failure"))
                .thenThrow(new WebDriverException("second CDP failure"));
        when(augmentedRemote.getPageSource()).thenReturn("<html>structural fallback</html>");

        String snapshot = helper.capturePageSnapshot(augmentedRemote);

        Assert.assertEquals(snapshot, "<html>structural fallback</html>");
        verify((HasCdp) augmentedRemote, Mockito.times(2))
                .executeCdpCommand(eq("Page.captureSnapshot"), anyMap());
        verify(augmentedRemote).getPageSource();
    }

    @Test
    public void shouldCoverBasicAuthHttpAndDomainExtractionPaths() {
        String httpAuthUrl = helper.formatUrlForBasicAuthentication("user", "pass", "http://example.com/secure");
        String httpsAuthUrl = helper.formatUrlForBasicAuthentication("user", "pass", "https://example.com/secure");
        Assert.assertTrue(httpAuthUrl.startsWith("http://user:pass@example.com"));
        Assert.assertTrue(httpsAuthUrl.startsWith("https://user:pass@example.com"));

        Assert.assertEquals(helper.getDomainNameFromUrl("https://www.sub.example.co.uk/path"), "example.co.uk");
        Assert.assertEquals(helper.getDomainNameFromUrl("http://127.0.0.1:8080/__basic_auth"), "127.0.0.1");
        Assert.assertEquals(helper.getDomainNameFromUrl("http://localhost:8080/"), "localhost");
        Assert.assertEquals(helper.getDomainNameFromUrl("http://host.docker.internal:8080/"), "host.docker.internal");
    }

    @Test
    public void shouldCoverWindowMaximizeFallbackBranches() {
        Assert.assertEquals(helper.attemptMaximizeUsingSeleniumWebDriver(driver, "remote", "firefox", "Linux"),
                new Dimension(1200, 800));

        Mockito.doThrow(new WebDriverException("forced")).when(window).maximize();
        Assert.assertEquals(helper.attemptMaximizeUsingSeleniumWebDriver(driver, "remote", "firefox", "Linux"),
                new Dimension(1200, 800));

        Mockito.doThrow(new HeadlessException()).when(window).setPosition(Mockito.any(org.openqa.selenium.Point.class));
        when(((JavascriptExecutor) driver).executeScript(anyString())).thenReturn(null);
        Assert.assertEquals(helper.attemptMaximizeUsingToolkitAndJavascript(driver, 1024, 768),
                new Dimension(1200, 800));
    }

    @Test
    public void shouldCoverNonSilentReportingBranches() {
        BrowserActionsHelper nonSilentHelper = new BrowserActionsHelper(false);
        nonSilentHelper.passAction((WebDriver) null, "customAction", "<html></html>");
        nonSilentHelper.passAction((WebDriver) null, "customAction", "short value");

        try (MockedStatic<com.shaft.tools.io.internal.ReportManagerHelper> reportManagerHelper =
                     Mockito.mockStatic(com.shaft.tools.io.internal.ReportManagerHelper.class)) {
            nonSilentHelper.passAction((WebDriver) null, "navigateToUrl", "https://example.com/path");
            reportManagerHelper.verify(() -> com.shaft.tools.io.internal.ReportManagerHelper.log(
                    "Navigate to url \"https://example.com/path\".", null, com.shaft.tools.io.internal.CheckpointStatus.PASS));
        }
    }

    // Regression for issue #3732: navigateToURLWithBasicAuthentication used to gate the native
    // HasAuthentication path solely on `executionAddress == "local"`, so remote executions always
    // silently fell back to URL-embedded credentials even when BiDi was enabled. The decision is
    // extracted here so local/remote x bidi-on/off -> expected strategy is unit-testable headlessly.
    @Test
    public void shouldSelectNativeAuthenticationForLocalExecutionRegardlessOfBiDi() {
        Assert.assertEquals(helper.determineBasicAuthenticationStrategy("local", false),
                BrowserActionsHelper.BasicAuthenticationStrategy.NATIVE_HAS_AUTHENTICATION);
        Assert.assertEquals(helper.determineBasicAuthenticationStrategy("local", true),
                BrowserActionsHelper.BasicAuthenticationStrategy.NATIVE_HAS_AUTHENTICATION);
    }

    @Test
    public void shouldSelectNativeAuthenticationForRemoteExecutionWhenBiDiIsEnabled() {
        Assert.assertEquals(helper.determineBasicAuthenticationStrategy("http://grid:4444/wd/hub", true),
                BrowserActionsHelper.BasicAuthenticationStrategy.NATIVE_HAS_AUTHENTICATION);
    }

    @Test
    public void shouldFallBackToUrlEmbeddedCredentialsForRemoteExecutionWhenBiDiIsDisabled() {
        Assert.assertEquals(helper.determineBasicAuthenticationStrategy("http://grid:4444/wd/hub", false),
                BrowserActionsHelper.BasicAuthenticationStrategy.URL_EMBEDDED_CREDENTIALS);
    }
}
