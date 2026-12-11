package com.shaft.test.unittests;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.ShaftLocator;
import com.shaft.gui.element.ElementActions;
import com.shaft.gui.element.internal.PageSourcePresence;
import com.shaft.gui.element.internal.PresenceProbe;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.internal.locator.Locator;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.InvalidSelectorException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.SearchContext;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.time.Duration;
import java.util.List;
import java.util.Optional;

import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/** Issue #6842: report-free presence checks with an explicit timeout. */
@Test(singleThreaded = true)
public class PresenceCheckUnitTest {
    private static final By PROMPT = By.id("update-prompt");
    private static final By HOME = By.id("home");

    private WebDriver driver() {
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(JavascriptExecutor.class));
        when(((JavascriptExecutor) driver).executeScript(anyString())).thenReturn("complete");
        when(driver.findElements(Mockito.any(By.class))).thenReturn(List.of());
        return driver;
    }

    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        Properties.clearForCurrentThread();
    }

    @Test
    public void absentElementReturnsFalseWithinTheExplicitTimeout() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        ElementActions actions = new ElementActions(driver(), true);
        long start = System.nanoTime();
        Assert.assertFalse(actions.isPresent(PROMPT, Duration.ofMillis(300)));
        Assert.assertTrue(Duration.ofNanos(System.nanoTime() - start).toMillis() < 3_000);
    }

    @Test
    public void waitUntilAnyPresentReturnsWhicheverLocatorAppeared() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        WebDriver driver = driver();
        when(driver.findElements(HOME)).thenReturn(List.of()).thenReturn(List.of(mock(WebElement.class)));
        ElementActions actions = new ElementActions(driver, true);
        Assert.assertEquals(actions.waitUntilAnyPresent(Duration.ofSeconds(5), PROMPT, HOME), Optional.of(HOME));
    }

    @Test
    public void transientLookupFailuresKeepPollingButInvalidLocatorsFail() {
        WebDriver driver = driver();
        when(driver.findElements(PROMPT)).thenThrow(new StaleElementReferenceException("mid-transition"))
                .thenReturn(List.of(mock(WebElement.class)));
        Assert.assertEquals(PresenceProbe.firstPresent(driver, Duration.ofSeconds(5), PROMPT), Optional.of(PROMPT));
        when(driver.findElements(HOME)).thenThrow(new InvalidSelectorException("bad"));
        Assert.assertThrows(InvalidSelectorException.class, () -> PresenceProbe.firstPresent(driver, Duration.ZERO, HOME));
        Assert.assertThrows(IllegalArgumentException.class, () -> PresenceProbe.firstPresent(driver, Duration.ZERO));
    }

    /** A {@code findElements} hit is present and counts as one even when {@code isDisplayed()} is false. */
    @Test
    public void hiddenFindElementsMatchIsPresentAndCountsAsOne() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        WebElement hidden = mock(WebElement.class);
        doReturn(false).when(hidden).isDisplayed();
        Mockito.clearInvocations(hidden); // the stubbing call must not count as a production call
        WebDriver driver = driver();
        when(driver.findElements(PROMPT)).thenReturn(List.of(hidden));
        ElementActions actions = new ElementActions(driver, true);

        Assert.assertTrue(actions.isPresent(PROMPT, Duration.ZERO));
        Assert.assertEquals(actions.getElementsCount(PROMPT), 1);
        verify(hidden, never()).isDisplayed();
    }

    /** A page-source node with {@code displayed=false} counts only on the page-source path. */
    @Test
    public void displayedFalsePageSourceNodeCountsWithoutFindElements() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        By checkbox = Locator.accessibilityId("generic_termsAndConditions_checkBox");
        WebDriver driver = driver();
        when(driver.getPageSource()).thenReturn("""
                <?xml version="1.0" encoding="UTF-8"?>
                <hierarchy>
                  <android.widget.CheckBox resource-id="com.example:id/generic_termsAndConditions_checkBox" content-desc="generic_termsAndConditions_checkBox" displayed="false" clickable="true"/>
                  <android.view.View resource-id="com.example:id/other" displayed="false"/>
                </hierarchy>
                """);
        ElementActions actions = new ElementActions(driver, true);

        Assert.assertFalse(actions.isPresent(checkbox, Duration.ZERO));
        Assert.assertEquals(actions.getElementsCount(checkbox), 0);
        Assert.assertTrue(actions.isPresentInPageSource(checkbox));
        Assert.assertEquals(actions.getPageSourceElementsCount(checkbox), 1);
        Assert.assertEquals(actions.getPageSourceElementsCount(By.id("generic_termsAndConditions_checkBox")), 1);
        Assert.assertEquals(actions.getPageSourceElementsCount(
                By.xpath("//*[@displayed='false' and @clickable='true']")), 1);
        Assert.assertThrows(IllegalArgumentException.class,
                () -> actions.getPageSourceElementsCount(By.cssSelector(".missing")));
    }

    /** A null page source is an empty document on the page-source path. */
    @Test
    public void nullPageSourceCountsAsZero() {
        WebDriver driver = driver();
        when(driver.getPageSource()).thenReturn(null);
        ElementActions actions = new ElementActions(driver, true);

        Assert.assertFalse(actions.isPresentInPageSource(By.id("any")));
        Assert.assertEquals(actions.getPageSourceElementsCount(By.id("any")), 0);
    }

    /** Blank documents, name and resource-id branches, and rejected locators. */
    @Test
    public void pageSourceCountCoversNameResourceIdAndRejections() {
        Assert.assertEquals(PageSourcePresence.count(null, By.id("a")), 0);
        Assert.assertEquals(PageSourcePresence.count("   ", By.id("a")), 0);
        Assert.assertThrows(IllegalArgumentException.class, () -> PageSourcePresence.count("<a/>", null));
        Assert.assertThrows(IllegalArgumentException.class, () -> PageSourcePresence.count("<a/>", By.id("")));
        Assert.assertThrows(IllegalArgumentException.class, () -> PageSourcePresence.count("<a/>", locator("By.custom")));
        Assert.assertThrows(IllegalArgumentException.class, () -> PageSourcePresence.count("not xml", By.id("a")));
        Assert.assertThrows(IllegalArgumentException.class, () -> PageSourcePresence.count("<a/>", By.xpath("(((")));

        String xml = """
                <?xml version="1.0"?>
                <hierarchy>
                  <node name="only-name"/>
                  <node name="other" text="only-text"/>
                  <node name="other" text="other" content-desc="only-desc"/>
                  <node id="plain"/>
                  <node resource-id="exact-id"/>
                  <node resource-id="com.example:id/short"/>
                  <node resource-id="com.example:id/only-access"/>
                </hierarchy>
                """;
        Assert.assertEquals(PageSourcePresence.count(xml, By.name("only-name")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.name("only-text")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.name("only-desc")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.name("missing")), 0);
        Assert.assertEquals(PageSourcePresence.count(xml, By.id("plain")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.id("exact-id")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.id("short")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, By.id("com.example:id/missing")), 0);
        Assert.assertEquals(PageSourcePresence.count(xml, locator("id: plain")), 1);
        Assert.assertEquals(PageSourcePresence.count(xml, Locator.accessibilityId("only-access")), 1);
    }

    @Test
    public void waitUntilEnabledAndDisabledHandleWebAriaAndMobileNativeStates() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        SHAFT.Properties.platform.set().targetPlatform("WINDOWS");
        SHAFT.Properties.mobile.set().browserName("");

        WebElement webControl = mock(WebElement.class);
        when(webControl.isEnabled()).thenReturn(true, true, true, false);
        when(webControl.getDomAttribute("aria-disabled")).thenReturn("true", "false", "false", "false");
        when(webControl.getDomAttribute("disabled")).thenReturn(null, "disabled", null);

        WebDriver webDriver = driver();
        when(webDriver.findElements(HOME)).thenReturn(List.of(), List.of(webControl));
        ElementActions webActions = new ElementActions(webDriver, true);

        Assert.assertTrue(webActions.waitUntilEnabled(HOME, Duration.ofSeconds(2)));
        Assert.assertFalse(webActions.waitUntilEnabled(HOME, Duration.ZERO));
        Assert.assertTrue(webActions.waitUntilDisabled(HOME, Duration.ZERO));

        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        WebElement mobileControl = mock(WebElement.class);
        when(mobileControl.getDomAttribute("enabled")).thenReturn("false", "true", "false");
        when(mobileControl.isEnabled()).thenReturn(true);
        WebDriver mobileDriver = driver();
        when(mobileDriver.findElements(HOME)).thenReturn(List.of(mobileControl));
        ElementActions mobileActions = new ElementActions(mobileDriver, true);

        Assert.assertTrue(mobileActions.waitUntilEnabled(HOME, Duration.ofSeconds(2)));
        Assert.assertTrue(mobileActions.waitUntilDisabled(HOME, Duration.ZERO));
        Assert.assertThrows(InvalidSelectorException.class, () -> {
            when(mobileDriver.findElements(PROMPT)).thenThrow(new InvalidSelectorException("bad"));
            mobileActions.waitUntilEnabled(PROMPT, Duration.ZERO);
        });
    }

    @Test
    public void waitUntilEnabledOverloadsWhitespaceStaleAndReportFree() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(1);
        SHAFT.Properties.platform.set().targetPlatform("WINDOWS");
        SHAFT.Properties.mobile.set().browserName("");

        Assert.assertFalse(ElementClassifier.isElementEnabled(null));

        WebElement staleThenReady = mock(WebElement.class);
        when(staleThenReady.isEnabled()).thenReturn(true);
        when(staleThenReady.getDomAttribute("aria-disabled"))
                .thenReturn(" true ")
                .thenThrow(new StaleElementReferenceException("detached"))
                .thenReturn(" false ");
        when(staleThenReady.getDomAttribute("disabled")).thenReturn(null);

        WebDriver webDriver = driver();
        ShaftLocator saveLocator = SHAFT.GUI.Locator.role("button", "Save");
        when(webDriver.findElements(HOME)).thenReturn(List.of(staleThenReady));
        when(webDriver.findElements(saveLocator.toBy())).thenReturn(List.of(staleThenReady));

        ElementActions actions = new ElementActions(webDriver, true);
        try (MockedStatic<ReportManagerHelper> reporter = Mockito.mockStatic(ReportManagerHelper.class)) {
            Assert.assertFalse(ElementClassifier.isElementEnabled(staleThenReady),
                    "aria-disabled with surrounding whitespace should still count as disabled");
            Assert.assertTrue(actions.waitUntilEnabled(HOME),
                    "Should retry past StaleElementReferenceException during aria-disabled read");
            Assert.assertTrue(actions.waitUntilEnabled(saveLocator));
            Assert.assertTrue(actions.waitUntilEnabled(saveLocator, Duration.ofSeconds(1)));

            when(staleThenReady.getDomAttribute("aria-disabled")).thenReturn(" true ");
            Assert.assertTrue(actions.waitUntilDisabled(HOME));
            Assert.assertTrue(actions.waitUntilDisabled(saveLocator));
            Assert.assertTrue(actions.waitUntilDisabled(saveLocator, Duration.ofSeconds(1)));
            reporter.verifyNoInteractions();
        }
    }

    @Test
    public void isPresentImmediatelySuspendsImplicitWaitAndSafeViewportRejectsOccludedRows() {
        WebDriver webDriver = driver();
        WebDriver.Options options = mock(WebDriver.Options.class);
        WebDriver.Timeouts timeouts = mock(WebDriver.Timeouts.class);
        WebDriver.Window window = mock(WebDriver.Window.class);
        when(webDriver.manage()).thenReturn(options);
        when(options.timeouts()).thenReturn(timeouts);
        when(options.window()).thenReturn(window);
        when(timeouts.getImplicitWaitTimeout()).thenReturn(Duration.ofSeconds(8));
        when(window.getSize()).thenReturn(new org.openqa.selenium.Dimension(393, 852));

        WebElement safeRow = mock(WebElement.class);
        when(safeRow.isDisplayed()).thenReturn(true);
        when(safeRow.getRect()).thenReturn(new org.openqa.selenium.Rectangle(16, 300, 60, 360));
        WebElement occludedRow = mock(WebElement.class);
        when(occludedRow.isDisplayed()).thenReturn(true);
        when(occludedRow.getRect()).thenReturn(new org.openqa.selenium.Rectangle(16, 700, 60, 360)); // centerY=730 >= 83% of 852
        WebElement offscreenRow = mock(WebElement.class);
        when(offscreenRow.isDisplayed()).thenReturn(true);
        when(offscreenRow.getRect()).thenReturn(new org.openqa.selenium.Rectangle(16, 900, 60, 360));

        By safeLocator = By.id("safe");
        By occludedLocator = By.id("occluded");
        By offscreenLocator = By.id("offscreen");
        when(webDriver.findElements(safeLocator)).thenReturn(List.of(safeRow));
        when(webDriver.findElements(occludedLocator)).thenReturn(List.of(occludedRow));
        when(webDriver.findElements(offscreenLocator)).thenReturn(List.of(offscreenRow));

        ElementActions actions = new ElementActions(webDriver, true);
        Assert.assertTrue(actions.isPresentImmediately(safeLocator));
        Assert.assertTrue(actions.isDisplayedInViewport(safeLocator));
        Assert.assertTrue(actions.isDisplayedInViewport(safeLocator, 0.25, 0.50));
        Assert.assertFalse(actions.isDisplayedInViewport(safeLocator, 0.45, 0.80));
        Assert.assertTrue(actions.isDisplayedInViewport(occludedLocator, 0.50, 0.90));
        Assert.assertFalse(actions.isDisplayedInViewport(occludedLocator));
        Assert.assertFalse(actions.isDisplayedInViewport(offscreenLocator));

        var inOrder = Mockito.inOrder(timeouts, webDriver);
        inOrder.verify(timeouts).implicitlyWait(Duration.ZERO);
        inOrder.verify(webDriver).findElements(safeLocator);
        inOrder.verify(timeouts).implicitlyWait(Duration.ofSeconds(8));
    }

    @Test
    public void safeViewportAndImplicitWaitHandleFailuresAndEdgeBoundaries() {
        SHAFT.Properties.timeouts.set().waitForLazyLoading(false);

        // Non-WebDriver SearchContext bypasses manage().timeouts() lookup cleanly
        SearchContext rawContext = mock(SearchContext.class);
        when(rawContext.findElements(HOME)).thenReturn(List.of(mock(WebElement.class)));
        Assert.assertTrue(PresenceProbe.isPresentImmediately(rawContext, HOME));

        // Zero implicit wait avoids redundant implicitlyWait calls; WebDriverException/empty/invisible return false
        WebDriver webDriver = driver();
        WebDriver.Options options = mock(WebDriver.Options.class);
        WebDriver.Timeouts timeouts = mock(WebDriver.Timeouts.class);
        when(webDriver.manage()).thenReturn(options);
        when(options.timeouts()).thenReturn(timeouts);
        when(timeouts.getImplicitWaitTimeout()).thenReturn(Duration.ZERO);

        By invalidLocator = By.id("invalid");
        By throwsLocator = By.id("throws");
        By emptyLocator = By.id("empty");
        By hiddenLocator = By.id("hidden");
        By throwingRectLocator = By.id("rect-throws");
        when(webDriver.findElements(invalidLocator)).thenThrow(new InvalidSelectorException("bad"));
        when(webDriver.findElements(throwsLocator)).thenThrow(new WebDriverException("transient"));
        when(webDriver.findElements(emptyLocator)).thenReturn(List.of());
        WebElement hidden = mock(WebElement.class);
        when(hidden.isDisplayed()).thenReturn(false);
        when(webDriver.findElements(hiddenLocator)).thenReturn(List.of(hidden));
        WebElement rectThrows = mock(WebElement.class);
        when(rectThrows.isDisplayed()).thenReturn(true);
        when(rectThrows.getRect()).thenThrow(new WebDriverException("stale"));
        when(webDriver.findElements(throwingRectLocator)).thenReturn(List.of(rectThrows));

        Assert.assertThrows(InvalidSelectorException.class,
                () -> PresenceProbe.isDisplayedInSafeViewport(webDriver, invalidLocator));
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(webDriver, throwsLocator));
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(webDriver, emptyLocator));
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(webDriver, hiddenLocator));
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(webDriver, throwingRectLocator));
        verify(timeouts, never()).implicitlyWait(Mockito.any());

        // Null manage/window and restore throwing RuntimeException stay safe and report-free
        WebDriver brokenManage = driver();
        when(brokenManage.manage()).thenThrow(new RuntimeException("unsupported"));
        Assert.assertFalse(PresenceProbe.isPresentImmediately(brokenManage, HOME));

        WebDriver brokenRestore = driver();
        WebDriver.Options rOpts = mock(WebDriver.Options.class);
        WebDriver.Timeouts rTimeouts = mock(WebDriver.Timeouts.class);
        when(brokenRestore.manage()).thenReturn(rOpts);
        when(rOpts.timeouts()).thenReturn(rTimeouts);
        when(rOpts.window()).thenReturn(null);
        when(rTimeouts.getImplicitWaitTimeout()).thenReturn(Duration.ofSeconds(3));
        Mockito.doThrow(new RuntimeException("closing")).when(rTimeouts).implicitlyWait(Duration.ofSeconds(3));
        when(brokenRestore.findElements(HOME)).thenReturn(List.of(mock(WebElement.class)));
        Assert.assertTrue(PresenceProbe.isPresentImmediately(brokenRestore, HOME));

        // Direct boundary checks for invalid or off-screen geometries
        var win = new org.openqa.selenium.Dimension(400, 800);
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));
        WebDriver.Window zeroWindow = mock(WebDriver.Window.class);
        when(rOpts.window()).thenReturn(zeroWindow);
        when(zeroWindow.getSize()).thenReturn(new org.openqa.selenium.Dimension(0, 800));
        WebElement tiny = mock(WebElement.class);
        when(tiny.isDisplayed()).thenReturn(true);
        when(tiny.getRect()).thenReturn(new org.openqa.selenium.Rectangle(10, 100, 20, 20));
        when(brokenRestore.findElements(HOME)).thenReturn(List.of(tiny));
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));

        when(zeroWindow.getSize()).thenReturn(win);
        when(tiny.getRect()).thenReturn(new org.openqa.selenium.Rectangle(-30, 100, 20, 20)); // right <= 0
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));
        when(tiny.getRect()).thenReturn(new org.openqa.selenium.Rectangle(400, 100, 20, 20)); // x >= win.width
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));
        when(tiny.getRect()).thenReturn(new org.openqa.selenium.Rectangle(10, -25, 20, 20)); // bottom <= 0
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));
        when(tiny.getRect()).thenReturn(new org.openqa.selenium.Rectangle(10, 10, 0, 20)); // zero height
        Assert.assertFalse(PresenceProbe.isDisplayedInSafeViewport(brokenRestore, HOME));
    }

    @Test
    public void waitUntilEnabledRetriesTransientWebDriverExceptionAndPollHandlesInterrupt() {
        WebDriver webDriver = driver();
        when(webDriver.findElements(HOME))
                .thenThrow(new WebDriverException("transient"))
                .thenReturn(List.of());
        Assert.assertFalse(PresenceProbe.waitUntilEnabled(webDriver, HOME, Duration.ZERO));

        Thread.currentThread().interrupt();
        try {
            Assert.assertFalse(PresenceProbe.pollUntil(Duration.ofSeconds(1), () -> false));
            Assert.assertTrue(Thread.currentThread().isInterrupted());
        } finally {
            Thread.interrupted();
        }
    }

    private static By locator(String rendered) {
        return new By() {
            @Override
            public List<WebElement> findElements(SearchContext context) {
                return List.of();
            }

            @Override
            public String toString() {
                return rendered;
            }
        };
    }
}
