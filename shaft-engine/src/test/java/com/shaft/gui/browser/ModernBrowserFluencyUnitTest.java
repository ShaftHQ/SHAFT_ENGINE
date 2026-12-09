package com.shaft.gui.browser;

import com.microsoft.playwright.Page;
import com.shaft.gui.browser.internal.BidiNetworkActivitySource;
import com.shaft.gui.capabilities.AutomationCapabilities;
import com.shaft.gui.capabilities.AutomationFeature;
import com.shaft.gui.driver.NetworkTransaction;
import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.gui.playwright.validation.PlaywrightBrowserValidationsBuilder;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.internal.WebDriverBrowserValidationsBuilder;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentMatchers;
import org.mockito.Mockito;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;

import java.util.List;

class ModernBrowserFluencyUnitTest {

    @Test
    void webDriverBrowserValidationsExposeW3cTimingMetrics() {
        // assert-justified: SHAFT browser validation assertions and Mockito call count assert W3C timing execution.
        WebDriver driver = Mockito.mock(WebDriver.class, Mockito.withSettings().extraInterfaces(JavascriptExecutor.class));
        JavascriptExecutor js = (JavascriptExecutor) driver;
        Mockito.when(js.executeScript(ArgumentMatchers.anyString())).thenReturn(350L);

        WebDriverBrowserValidationsBuilder builder = new WebDriverBrowserValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT,
                driver,
                new StringBuilder("Assert "));

        builder.firstContentfulPaintUnder(500)
                .domInteractiveUnder(500)
                .responseEndUnder(500);
        Mockito.verify(js, Mockito.times(3)).executeScript(ArgumentMatchers.anyString());
    }

    @Test
    void bidiNetworkActivitySourceSnapshotReturnsImmutableTransactionsList() {
        List<NetworkTransaction> empty = BidiNetworkActivitySource.snapshotTransactions(null);
        Assertions.assertNotNull(empty);
        Assertions.assertTrue(empty.isEmpty());

        BrowserActions browserActions = Mockito.mock(BrowserActions.class, Mockito.CALLS_REAL_METHODS);
        List<NetworkTransaction> captured = browserActions.capturedNetworkTransactions();
        Assertions.assertTrue(captured.isEmpty());

        NetworkActions networkActions = new NetworkActions(browserActions);
        Mockito.doNothing().when(browserActions).performNetworkAction(ArgumentMatchers.anyString(), ArgumentMatchers.any(Runnable.class));
        Assertions.assertSame(networkActions, networkActions.mockResponse("/health", 200, "{\"ok\":true}"));
        Assertions.assertSame(networkActions, networkActions.blockUrls("*.png"));
        Assertions.assertTrue(networkActions.capturedTransactions().isEmpty());

        ThreadLocal<com.shaft.driver.SHAFT.GUI.WebDriver> holder = new ThreadLocal<>();
        holder.set(Mockito.mock(com.shaft.driver.SHAFT.GUI.WebDriver.class));
        new com.shaft.cucumber.BrowserSteps(holder).cleanupThreadLocalDriver();
        Assertions.assertNull(holder.get());
    }

    @Test
    void playwrightBrowserValidationsSupportTimingAndAccessibility() {
        PlaywrightSession session = Mockito.mock(PlaywrightSession.class);
        Page page = Mockito.mock(Page.class);
        Mockito.when(session.page()).thenReturn(page);
        Mockito.when(page.evaluate(ArgumentMatchers.anyString())).thenReturn(240);
        Mockito.when(page.evaluate(ArgumentMatchers.anyString(), ArgumentMatchers.any())).thenReturn(
                java.util.Map.of(
                        "violations", List.of(),
                        "passes", List.of(java.util.Map.of("id", "document-title", "nodes", List.of())),
                        "incomplete", List.of(),
                        "inapplicable", List.of()));

        PlaywrightBrowserValidationsBuilder pwBuilder = new PlaywrightBrowserValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT, session);
        pwBuilder.isAccessible()
                .isAccessible("wcag2a")
                .firstContentfulPaintUnder(500)
                .domInteractiveUnder(500)
                .responseEndUnder(500);

        Mockito.verify(page, Mockito.times(3)).evaluate(ArgumentMatchers.anyString());
        Mockito.verify(page, Mockito.times(2)).evaluate(ArgumentMatchers.anyString(), ArgumentMatchers.any());

        Mockito.when(page.evaluate(ArgumentMatchers.anyString())).thenReturn(-1);
        Assertions.assertThrows(AssertionError.class, () -> pwBuilder.firstContentfulPaintUnder(500));
    }
}
