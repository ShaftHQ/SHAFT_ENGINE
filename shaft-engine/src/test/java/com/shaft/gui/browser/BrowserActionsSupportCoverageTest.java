package com.shaft.gui.browser;

import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.browser.internal.BrowserActionsHelper;
import io.appium.java_client.android.AndroidDriver;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoAlertPresentException;
import org.openqa.selenium.Point;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WindowType;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class BrowserActionsSupportCoverageTest {

    private interface JsWebDriver extends WebDriver, JavascriptExecutor {
    }

    @TempDir
    Path temp;

    @Test
    void emulationStorageDownloadsAndDialogGuardsCoverPassAndErrorBranches() {
        DriverFactoryHelper helper = mock(DriverFactoryHelper.class);
        JsWebDriver driver = mock(JsWebDriver.class);
        when(helper.getDriver()).thenReturn(driver);
        when(driver.getCurrentUrl()).thenReturn("https://example.test/");

        BrowserActionsSupport.performEmulation(helper, "geo", "set-geolocation", "loc",
                d -> { }, "secretLat");
        BrowserActionsSupport.performEmulation(helper, "geo", "clear-geolocation", "", d -> { });
        BrowserActionsSupport.performEmulation(helper, "ua", "clear-user-agent", "", d -> { });
        assertThrows(IllegalStateException.class, () -> BrowserActionsSupport.performEmulation(
                helper, "geo", "set-geolocation", "loc", d -> {
                    throw new IllegalStateException("geo fail");
                }, "secretVal"));

        assertThrows(UnsupportedOperationException.class,
                () -> BrowserActionsSupport.requireDownloadsSupport(helper, "list"));

        WebDriver.TargetLocator locator = mock(WebDriver.TargetLocator.class);
        when(driver.switchTo()).thenReturn(locator);
        when(locator.alert()).thenReturn(mock(org.openqa.selenium.Alert.class))
                .thenThrow(new NoAlertPresentException());
        assertTrue(BrowserActionsSupport.isCurrentAlertPresent(helper));
        assertFalse(BrowserActionsSupport.isCurrentAlertPresent(helper));

        when(driver.executeScript(contains("getItem"), any(), any())).thenReturn("stored-val").thenReturn(null);
        assertEquals("stored-val", BrowserActionsSupport.getStorageValue(helper, "localStorage", "k1"));
        assertNull(BrowserActionsSupport.getStorageValue(helper, "localStorage", "k2"));
        BrowserActionsSupport.setStorageValue(helper, "localStorage", "k1", "secret");
        BrowserActionsSupport.removeStorageValue(helper, "sessionStorage", "k1");
        BrowserActionsSupport.clearStorage(helper, "localStorage");
        BrowserActionsSupport.requireStorageSupport(helper, "check");

        assertThrows(IllegalArgumentException.class, () -> BrowserActionsSupport.performNamespace(
                helper, "cookies", "op", () -> {
                    throw new IllegalArgumentException("bad");
                }));

        DriverFactoryHelper appiumHelper = mock(DriverFactoryHelper.class);
        AndroidDriver appiumDriver = mock(AndroidDriver.class);
        when(appiumHelper.getDriver()).thenReturn(appiumDriver);
        when(appiumDriver.getContext()).thenReturn("NATIVE_APP");
        assertEquals("NATIVE_APP", BrowserActionsSupport.currentMobileContext(appiumHelper));
        assertThrows(UnsupportedOperationException.class,
                () -> BrowserActionsSupport.requireStorageSupport(appiumHelper, "read"));
        assertEquals("unsupported by active driver", BrowserActionsSupport.currentMobileContext(helper));

        assertThrows(UnsupportedOperationException.class,
                () -> BrowserActionsSupport.clearAuthenticationNamespace(helper));
        assertThrows(UnsupportedOperationException.class,
                () -> BrowserActionsSupport.setPermissionsNamespace(helper, "granted", null, "geolocation"));
    }

    @Test
    void windowSizingNewTabStorageStateAndNetworkProfilesCoverFallbackBranches() throws Exception {
        DriverFactoryHelper helper = mock(DriverFactoryHelper.class);
        BrowserActionsHelper browserHelper = mock(BrowserActionsHelper.class);
        JsWebDriver driver = mock(JsWebDriver.class);
        when(helper.getDriver()).thenReturn(driver);
        when(driver.getCurrentUrl()).thenReturn("https://example.test/");

        WebDriver.Options options = mock(WebDriver.Options.class);
        WebDriver.Window window = mock(WebDriver.Window.class);
        when(driver.manage()).thenReturn(options);
        when(options.window()).thenReturn(window);
        when(window.getSize()).thenReturn(new Dimension(800, 600));
        when(browserHelper.attemptMaximizeUsingSeleniumWebDriver(any(), any(), any(), any()))
                .thenReturn(new Dimension(800, 600));
        when(browserHelper.attemptMaximizeUsingToolkitAndJavascript(driver, 1920, 1080))
                .thenReturn(new Dimension(800, 600));
        when(browserHelper.attemptMaximizeUsingSeleniumWebDriverManageWindow(driver, 1920, 1080))
                .thenReturn(new Dimension(800, 600));
        AtomicBoolean fullScreenCalled = new AtomicBoolean(false);
        BrowserActionsSupport.maximizeWindow(helper, browserHelper, () -> fullScreenCalled.set(true));
        assertTrue(fullScreenCalled.get());
        verify(browserHelper).passAction(any(), contains("New screen size is now"));

        when(driver.executeScript(contains("resizeTo"), any(), any())).thenReturn(null);
        BrowserActionsSupport.setWindowSize(helper, browserHelper, 1024, 768);
        verify(window).setPosition(new Point(0, 0));

        when(driver.getWindowHandle()).thenReturn("h1");
        WebDriver.TargetLocator locator = mock(WebDriver.TargetLocator.class);
        WebDriver.Navigation nav = mock(WebDriver.Navigation.class);
        when(driver.switchTo()).thenReturn(locator);
        when(locator.newWindow(WindowType.TAB)).thenReturn(driver);
        when(driver.navigate()).thenReturn(nav);
        BrowserActionsSupport.navigateToNewWindow(helper, browserHelper, "https://example.test/tab", WindowType.TAB);
        verify(browserHelper).failAction(driver, "https://example.test/tab");

        when(locator.newWindow(WindowType.WINDOW)).thenThrow(new WebDriverException("no win"));
        BrowserActionsSupport.navigateToNewWindow(helper, browserHelper, "https://example.test/win", WindowType.WINDOW);

        Path stateFile = temp.resolve("state.json");
        BrowserActionsSupport.saveStorageState(helper, browserHelper, stateFile.toString());
        assertTrue(Files.exists(stateFile));
        BrowserActionsSupport.loadStorageState(helper, browserHelper, stateFile.toString());
        BrowserActionsSupport.loadStorageState(helper, browserHelper, temp.resolve("missing.json").toString());

        BrowserActionsSupport.goOffline(helper, browserHelper);
        BrowserActionsSupport.restoreNetwork(helper, browserHelper);
        BrowserActionsSupport.throttleNetwork(helper, browserHelper, 50, 500, 200);
        BrowserActionsSupport.blockNetworkResources(helper, browserHelper, "*.png");
        verify(browserHelper).passAction(driver, "Block Network Resources",
                "Network resource blocking is unsupported.");
    }
}
