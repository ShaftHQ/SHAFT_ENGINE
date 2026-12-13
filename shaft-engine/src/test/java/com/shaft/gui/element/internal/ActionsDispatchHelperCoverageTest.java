package com.shaft.gui.element.internal;

import com.shaft.driver.SHAFT;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.FlakeProfiler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.ElementNotInteractableException;
import org.openqa.selenium.JavascriptException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;

import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ActionsDispatchHelperCoverageTest {

    private interface JsWebDriver extends WebDriver, JavascriptExecutor, TakesScreenshot {
    }

    private static final By TARGET = By.id("field");

    private boolean prevCaptureElementName;
    private boolean prevForceUnique;
    private String prevClearMode = "";
    private boolean prevForceCheckTyped;
    private boolean prevHandleNonSelect;
    private String prevWhenScreenshot = "";
    private double prevIdentTimeout;
    private String prevTargetPlatform = "";
    private String prevMobileBrowser = "";

    @BeforeEach
    void setFastProperties() {
        prevCaptureElementName = Properties.reporting.captureElementName();
        prevForceUnique = Properties.flags.forceCheckElementLocatorIsUnique();
        prevClearMode = Properties.flags.clearBeforeTypingMode();
        prevForceCheckTyped = Properties.flags.forceCheckTextWasTypedCorrectly();
        prevHandleNonSelect = Properties.flags.handleNonSelectDropDown();
        prevWhenScreenshot = Properties.visuals.screenshotParamsWhenToTakeAScreenshot();
        prevIdentTimeout = Properties.timeouts.defaultElementIdentificationTimeout();
        prevTargetPlatform = Properties.platform.targetPlatform();
        prevMobileBrowser = Properties.mobile.browserName();

        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.flags.set().clearBeforeTypingMode("off");
        SHAFT.Properties.flags.set().forceCheckTextWasTypedCorrectly(false);
        SHAFT.Properties.flags.set().handleNonSelectDropDown(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("ValidationPointsOnly");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(0);
        SHAFT.Properties.platform.set().targetPlatform("LINUX");
        SHAFT.Properties.mobile.set().browserName("chrome");
        LocatorBuilder.cleanup();
        ShadowLocatorBuilder.cleanup();
        FlakeProfiler.reset();
    }

    @AfterEach
    void cleanup() {
        try {
            SHAFT.Properties.reporting.set().captureElementName(prevCaptureElementName);
            SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(prevForceUnique);
            SHAFT.Properties.flags.set().clearBeforeTypingMode(prevClearMode);
            SHAFT.Properties.flags.set().forceCheckTextWasTypedCorrectly(prevForceCheckTyped);
            SHAFT.Properties.flags.set().handleNonSelectDropDown(prevHandleNonSelect);
            SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot(prevWhenScreenshot);
            SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(prevIdentTimeout);
            SHAFT.Properties.platform.set().targetPlatform(prevTargetPlatform);
            SHAFT.Properties.mobile.set().browserName(prevMobileBrowser);
        } finally {
            LocatorBuilder.cleanup();
            ShadowLocatorBuilder.cleanup();
            FlakeProfiler.reset();
            Properties.clearForCurrentThread();
        }
    }

    private static DriverFactoryHelper mockHelper(WebDriver driver) {
        DriverFactoryHelper helper = mock(DriverFactoryHelper.class);
        when(helper.getDriver()).thenReturn(driver);
        return helper;
    }

    @Test
    void dispatchHelperCoversFormIframeClearSelectAndUploadBranches() {
        JsWebDriver driver = mock(JsWebDriver.class);
        WebElement element = mock(WebElement.class);
        when(driver.findElements(TARGET)).thenReturn(List.of(element));
        when(element.getTagName()).thenReturn("div");
        when(element.getText()).thenReturn("");
        when(element.getDomProperty("value")).thenReturn("residual");
        when(element.getDomProperty("style")).thenReturn("display:none;");
        when(driver.getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[]{(byte) 0x89, 'P', 'N', 'G'});
        WebDriver.TargetLocator targetLocator = mock(WebDriver.TargetLocator.class);
        when(driver.switchTo()).thenReturn(targetLocator);
        when(targetLocator.frame(element)).thenReturn(driver);

        try (MockedStatic<JavaScriptWaitManager> ignored = Mockito.mockStatic(JavaScriptWaitManager.class)) {
            DriverFactoryHelper helper = mockHelper(driver);
            ElementActionsHelper elementHelper = new ElementActionsHelper(true);
            AtomicLong evidence = new AtomicLong();
            AtomicInteger stale = new AtomicInteger();

            // Submit form fallback to element.submit() on JavascriptException
            when(driver.executeScript(contains("submit()"), any()))
                    .thenThrow(new JavascriptException("no js submit"));
            ActionsDispatchHelper.performAction(helper, elementHelper, evidence, stale,
                    "SUBMIT_FORM_USING_JAVASCRIPT", TARGET, null, IllegalStateException::new,
                    IllegalStateException::new, () -> { });
            verify(element).submit();

            // JS set value
            ActionsDispatchHelper.performAction(helper, elementHelper, evidence, stale,
                    "JAVASCRIPT_SET_VALUE", TARGET, "abc", IllegalStateException::new,
                    IllegalStateException::new, () -> { });

            // Switch to iframe
            ActionsDispatchHelper.performAction(helper, elementHelper, evidence, stale,
                    "SWITCH_TO_IFRAME", TARGET, null, IllegalStateException::new,
                    IllegalStateException::new, () -> { });
            verify(targetLocator).frame(element);
            LocatorBuilder.cleanup();

            // Clear with residual value triggers backspace branch
            ActionsDispatchHelper.performAction(helper, elementHelper, evidence, stale,
                    "CLEAR", TARGET, null, IllegalStateException::new,
                    IllegalStateException::new, () -> { });

            // File upload falls back to making input visible on ElementNotInteractableException
            doThrow(new ElementNotInteractableException("hidden")).doNothing()
                    .when(element).sendKeys(anyString());
            ActionsDispatchHelper.performAction(helper, elementHelper, evidence, stale,
                    "TYPE_FILE_LOCATION_FOR_UPLOAD", TARGET, "pom.xml", IllegalStateException::new,
                    IllegalStateException::new, () -> { });

            // Non-select element rejected when handleNonSelectDropDown=false
            assertThrows(IllegalStateException.class, () -> ActionsDispatchHelper.performAction(
                    helper, elementHelper, evidence, stale, "SELECT", TARGET, "opt",
                    IllegalStateException::new, IllegalStateException::new, () -> { }));

            // Unsupported action throws via failure handler
            assertThrows(IllegalStateException.class, () -> ActionsDispatchHelper.performAction(
                    helper, elementHelper, evidence, stale, "NO_SUCH_ACTION", TARGET, null,
                    IllegalStateException::new, IllegalStateException::new, () -> { }));
        }
    }

    @Test
    void dispatchHelperCoversSelectOptionsAndGetSelectedText() {
        JsWebDriver driver = mock(JsWebDriver.class);
        WebElement selectEl = mock(WebElement.class);
        WebElement option1 = mock(WebElement.class);
        when(driver.findElements(TARGET)).thenReturn(List.of(selectEl));
        when(selectEl.getTagName()).thenReturn("select");
        when(selectEl.findElements(any())).thenReturn(List.of(option1));
        when(option1.isSelected()).thenReturn(true);
        when(option1.getText()).thenReturn("First Option");
        when(option1.getDomProperty("value")).thenReturn("v1");

        try (MockedStatic<JavaScriptWaitManager> ignored = Mockito.mockStatic(JavaScriptWaitManager.class)) {
            DriverFactoryHelper helper = mockHelper(driver);
            ElementActionsHelper elementHelper = new ElementActionsHelper(true);
            String selected = ActionsDispatchHelper.performAction(
                    helper, elementHelper, new AtomicLong(), new AtomicInteger(),
                    "GET_SELECTED_TEXT", TARGET, null, IllegalStateException::new,
                    IllegalStateException::new, () -> { });
            assertEquals("First Option", selected);

            assertThrows(IllegalStateException.class, () -> ActionsDispatchHelper.performAction(
                    helper, elementHelper, new AtomicLong(), new AtomicInteger(),
                    "SELECT", TARGET, "missing-opt", IllegalStateException::new,
                    IllegalStateException::new, () -> { }));
            assertTrue(selected.contains("First"));
        }
    }
}
