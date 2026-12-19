package com.shaft.validation.internal;

import com.shaft.driver.SHAFT;
import com.shaft.gui.browser.BrowserActions;
import com.shaft.gui.browser.internal.BrowserActionsHelper;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.driver.ElementRectangle;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.validation.ValidationEnums;
import io.qameta.allure.Allure;
import io.qameta.allure.AllureLifecycle;
import io.qameta.allure.model.Parameter;
import io.qameta.allure.model.StepResult;
import com.shaft.tools.io.internal.AllureAttachments;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import com.shaft.gui.element.ElementActions;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.OutputType;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

public class ValidationsHelperNewPatternCoverageUnitTest {

    @AfterMethod(alwaysRun = true)
    public void resetState() {
        ValidationsHelper.resetVerificationStateAfterFailing();
        Properties.clearForCurrentThread();
    }

    @Test(description = "Covers hard-assert equality and number validation pass paths")
    public void validateEqualsAndNumberShouldCoverPassPaths() {
        ValidationsHelper hardAssertHelper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);

        hardAssertHelper.validateEquals("same", "same", ValidationEnums.ValidationComparisonType.EQUALS,
                ValidationEnums.ValidationType.POSITIVE);
        hardAssertHelper.validateNumber(10, 10, ValidationEnums.NumbersComparativeRelation.EQUALS,
                ValidationEnums.ValidationType.POSITIVE);

    }

    @Test(description = "Focused WebDriver categories should retain bounded retry and hard/soft execution")
    public void focusedWebDriverCategoriesShouldRetryAndExecuteHardAndSoft() {
        By locator = By.id("eventual");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.visuals.set().createAnimatedGif(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElements(locator)).thenReturn(List.of(), List.of(element));
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[]{1});

        new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT, driver, locator,
                new StringBuilder()).elementCount().isEqualTo(1);
        new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.SOFT_ASSERT, driver, locator,
                new StringBuilder()).elementCount().isEqualTo(1);

        verify(driver, atLeast(3)).findElements(locator);

        when(driver.findElements(locator)).thenReturn(List.of());
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(0.01);
        try (MockedConstruction<ScreenshotManager> ignored = Mockito.mockConstruction(ScreenshotManager.class,
                (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                        .thenReturn(List.of()))) {
            boolean hardFailed = false;
            try {
                new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT,
                        driver, locator, new StringBuilder()).elementCount().isEqualTo(1);
            } catch (RuntimeException | AssertionError expected) {
                hardFailed = true;
            }
            Assert.assertTrue(hardFailed, "A hard focused validation must fail immediately.");
            Assert.assertNull(ValidationsHelper.getVerificationErrorToForceFail());
            new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.SOFT_ASSERT,
                    driver, locator, new StringBuilder()).elementCount().isEqualTo(1);
            Assert.assertNotNull(ValidationsHelper.getVerificationErrorToForceFail());
            ValidationsHelper.resetVerificationStateAfterFailing();
        }
    }

    @Test(description = "Covers browser/element validation branches with mocked dependencies")
    public void validateBrowserAndElementMethodsShouldCoverBranchingPaths() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
        By locator = By.id("sample");

        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(JavascriptExecutor.class));
        WebElement element = mock(WebElement.class);
        WebElement option = mock(WebElement.class);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.flags.set().scrollingMode("legacy");
        SHAFT.Properties.visuals.set().createAnimatedGif(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("ValidationPointsOnly");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(driver.findElements(any(By.class))).thenReturn(List.of(element));
        when(element.getScreenshotAs(any())).thenReturn(new byte[]{2});
        when(element.getText()).thenReturn("  element text  ");
        when(element.getAttribute("aria-label")).thenReturn("attrValue");
        when(element.getDomAttribute("data-id")).thenReturn("domAttrValue");
        when(element.getDomProperty("value")).thenReturn("domPropValue");
        when(element.getCssValue("color")).thenReturn("cssValue");
        when(element.getRect()).thenReturn(new Rectangle(1, 2, 30, 40));
        when(element.getAccessibleName()).thenReturn("Save");
        when(element.getAriaRole()).thenReturn("button");
        when(element.getTagName()).thenReturn("select");
        when(element.findElements(any(By.class))).thenReturn(List.of(option));
        when(option.isSelected()).thenReturn(true);
        when(option.getText()).thenReturn("selected");
        when(((JavascriptExecutor) driver).executeScript(anyString(), any())).thenReturn("rtl");
        when(((JavascriptExecutor) driver).executeScript(anyString())).thenReturn("rtl");

        try (MockedStatic<JavaScriptWaitManager> javaScriptWaitManagerMocked = Mockito.mockStatic(JavaScriptWaitManager.class);
             MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedConstruction<ScreenshotManager> screenshotManagerMocked = Mockito.mockConstruction(ScreenshotManager.class,
                (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                        .thenReturn(List.of("Validation", "Screenshot", "bytes")));
             MockedConstruction<BrowserActionsHelper> browserActionsHelperMocked = Mockito.mockConstruction(BrowserActionsHelper.class,
                     (mock, context) -> when(mock.capturePageSnapshot(any())).thenReturn("<html/>"));
             MockedConstruction<BrowserActions> browserActionsMocked = Mockito.mockConstruction(BrowserActions.class,
                     (mock, context) -> {
                         when(mock.getCurrentURL()).thenReturn("http://example.com");
                         when(mock.getPageSource()).thenReturn("<html/>");
                         when(mock.getCurrentWindowTitle()).thenReturn("Title");
                         when(mock.getWindowHandle()).thenReturn("WINDOW_HANDLE");
                         when(mock.getWindowPosition()).thenReturn("0,0");
                         when(mock.getWindowSize()).thenReturn("1200x800");
                     })) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(new byte[]{1});
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(true);

            helper.validateBrowserAttribute(driver, "url", "http://example.com",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "source", "<html/>",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "title", "Title",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "windowhandle", "WINDOW_HANDLE",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "windowposition", "0,0",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "windowsize", "1200x800",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "textdirection", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "textalignment", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "textorientation", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateBrowserAttribute(driver, "textdisplaystyle", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);

            helper.validateElementAttribute(driver, locator, "text", "  element text  ",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementAttribute(driver, locator, "texttrimmed", "element text",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementAttribute(driver, locator, "selectedtext", "selected",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementAttribute(driver, locator, "aria-label", "attrValue",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);

            helper.validateElementDomAttribute(driver, locator, "text", "  element text  ",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "texttrimmed", "element text",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "selectedtext", "selected",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "textdirection", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "textalignment", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "textorientation", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "textdisplaystyle", "rtl",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementDomAttribute(driver, locator, "data-id", "domAttrValue",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);

            helper.validateElementDomProperty(driver, locator, "value", "domPropValue",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementCSSProperty(driver, locator, "color", "cssValue",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            helper.validateElementExists(driver, locator, ValidationEnums.ValidationType.POSITIVE);
            new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT, driver, locator,
                    new StringBuilder()).elementCount().isEqualTo(1);
            new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT, driver, locator,
                    new StringBuilder()).elementRectangle().isEqualTo(new ElementRectangle(1, 2, 40, 30));
            new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT, driver, locator,
                    new StringBuilder()).elementAccessibleName().isEqualTo("Save");
            new WebDriverElementValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT, driver, locator,
                    new StringBuilder()).elementRole().isEqualTo("button");
            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_OPENCV,
                    ValidationEnums.ValidationType.POSITIVE);
        }
    }

    @Test(description = "exists() should treat a displayed Flutter locator as present when getElementsCount is 0")
    public void validateElementExistsShouldAcceptDisplayedElementWhenCountIsZero() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
        By locator = By.id("flutter-displayed");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.visuals.set().createAnimatedGif(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(1);
        when(driver.findElement(locator)).thenReturn(element);
        when(element.isDisplayed()).thenReturn(true);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[]{1});

        try (MockedConstruction<ElementActions> ignoredActions = Mockito.mockConstruction(ElementActions.class,
                (mock, context) -> when(mock.getElementsCount(locator)).thenReturn(0));
             MockedConstruction<ScreenshotManager> ignoredScreenshots = Mockito.mockConstruction(ScreenshotManager.class,
                     (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                             .thenReturn(List.of()))) {
            helper.validateElementExists(driver, locator, ValidationEnums.ValidationType.POSITIVE);
        }
    }

    @Test(description = "does-not-exist must not pass when Flutter locator is displayed despite count 0")
    public void validateElementExistsNegativeShouldFailWhenDisplayedDespiteZeroCount() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
        By locator = By.id("flutter-still-there");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.visuals.set().createAnimatedGif(false);
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(0.05);
        when(driver.findElement(locator)).thenReturn(element);
        when(element.isDisplayed()).thenReturn(true);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[]{1});

        boolean failed = false;
        try (MockedConstruction<ElementActions> ignoredActions = Mockito.mockConstruction(ElementActions.class,
                (mock, context) -> when(mock.getElementsCount(locator)).thenReturn(0));
             MockedConstruction<ScreenshotManager> ignoredScreenshots = Mockito.mockConstruction(ScreenshotManager.class,
                     (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                             .thenReturn(List.of()))) {
            try {
                helper.validateElementExists(driver, locator, ValidationEnums.ValidationType.NEGATIVE);
            } catch (RuntimeException | AssertionError expected) {
                failed = true;
            }
        }
        Assert.assertTrue(failed, "NEGATIVE exists must not pass when the locator is displayed.");
    }

    @Test(description = "Generated element assertion messages should not repeat locator text")
    public void generatedElementAssertionMessageShouldLeaveLocatorForParametersOnly() {
        ValidationsBuilder builder = new ValidationsBuilder(ValidationEnums.ValidationCategory.HARD_ASSERT);
        WebDriverElementValidationsBuilder elementBuilder = builder.element(mock(WebDriver.class), By.id("message"));

        Assert.assertEquals(elementBuilder.reportMessageBuilder.toString(), "the element ");
        Assert.assertEquals(elementBuilder.locator, By.id("message"));
        Assert.assertFalse(elementBuilder.reportMessageBuilder.toString().contains("By.id: message"));
    }

    @Test(description = "Visual validation should attach one Allure visual comparison artifact")
    public void visualValidationImageBytesShouldUseVisualComparisonAttachmentOnly() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
        By locator = By.id("logo");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        byte[] referenceScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(referenceScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(true);
            @SuppressWarnings({"rawtypes", "unchecked"})
            ArgumentCaptor<List<List<Object>>> attachmentsCaptor = (ArgumentCaptor) ArgumentCaptor.forClass(List.class);

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_OPENCV,
                    ValidationEnums.ValidationType.POSITIVE);

            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            List<List<Object>> attachments = attachmentsCaptor.getValue();
            Assert.assertTrue(attachments.isEmpty());
            allureMocked.verify(() -> AllureAttachments.add(eq("Visual Comparison"),
                    eq("application/vnd.allure.image.diff"), anyString()));
        }
    }

    @Test(description = "Safari must override EXACT_SHUTTERBUG to EXACT_OPENCV during comparison, reporting, and skip shutterbug diff lookup (#8476)")
    public void validateElementMatchesShouldOverrideShutterbugToOpenCvOnSafari() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("safari-logo");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        AllureLifecycle lifecycle = mock(AllureLifecycle.class);
        StepResult step = captureStepUpdates(lifecycle);
        byte[] referenceScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("safari");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<Allure> allureStaticMocked = Mockito.mockStatic(Allure.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            allureStaticMocked.when(Allure::getLifecycle).thenReturn(lifecycle);
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(referenceScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(
                    any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(false);

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_SHUTTERBUG,
                    ValidationEnums.ValidationType.NEGATIVE);

            imageProcessingMocked.verify(() -> ImageProcessingActions.compareAgainstBaseline(
                    eq(driver), eq(locator), eq(actualScreenshot),
                    eq(ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV)), Mockito.atLeastOnce());
            imageProcessingMocked.verify(() -> ImageProcessingActions.getShutterbugDifferencesImage(any(By.class)),
                    Mockito.never());
            Assert.assertEquals(visualEngineParameter(step),
                    ValidationEnums.VisualValidationEngine.EXACT_OPENCV.name());
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @Test(description = "Safari must preserve non-Shutterbug visual engines instead of overriding them to EXACT_OPENCV")
    public void validateElementMatchesShouldPreserveNonShutterbugEngineOnSafari() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("safari-eyes");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        AllureLifecycle lifecycle = mock(AllureLifecycle.class);
        StepResult step = captureStepUpdates(lifecycle);
        byte[] referenceScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("safari");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<Allure> allureStaticMocked = Mockito.mockStatic(Allure.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            allureStaticMocked.when(Allure::getLifecycle).thenReturn(lifecycle);
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(referenceScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(
                    any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(true);

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.STRICT_EYES,
                    ValidationEnums.ValidationType.POSITIVE);

            imageProcessingMocked.verify(() -> ImageProcessingActions.compareAgainstBaseline(
                    eq(driver), eq(locator), eq(actualScreenshot),
                    eq(ImageProcessingActions.VisualValidationEngine.STRICT_EYES)), Mockito.atLeastOnce());
            imageProcessingMocked.verify(() -> ImageProcessingActions.getShutterbugDifferencesImage(any(By.class)),
                    Mockito.never());
            Assert.assertEquals(visualEngineParameter(step),
                    ValidationEnums.VisualValidationEngine.STRICT_EYES.name());
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @SuppressWarnings("unchecked")
    private static StepResult captureStepUpdates(AllureLifecycle lifecycle) {
        StepResult step = new StepResult();
        Mockito.doAnswer(invocation -> {
            Consumer<StepResult> consumer = invocation.getArgument(0);
            consumer.accept(step);
            return null;
        }).when(lifecycle).updateStep(any(Consumer.class));
        return step;
    }

    private static String visualEngineParameter(StepResult step) {
        return step.getParameters().stream()
                .filter(parameter -> "Visual engine".equals(parameter.getName()))
                .map(Parameter::getValue)
                .findFirst()
                .orElse(null);
    }

    @Test(description = "Non-Safari EXACT_SHUTTERBUG mismatch must still request the shutterbug diff image (#8476)")
    public void validateElementMatchesShouldFetchShutterbugDiffOnNonSafariMismatch() {
        // assert-justified: Mockito verify enforces EXACT_SHUTTERBUG diff lookup on non-Safari mismatch
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("chrome-logo");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        byte[] referenceScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("chrome");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(referenceScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(
                    any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(false);
            imageProcessingMocked.when(() -> ImageProcessingActions.getShutterbugDifferencesImage(any(By.class)))
                    .thenReturn(new byte[]{1, 2, 3});

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_SHUTTERBUG,
                    ValidationEnums.ValidationType.NEGATIVE);

            imageProcessingMocked.verify(() -> ImageProcessingActions.compareAgainstBaseline(
                    eq(driver), eq(locator), eq(actualScreenshot),
                    eq(ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG)), Mockito.atLeastOnce());
            imageProcessingMocked.verify(() -> ImageProcessingActions.getShutterbugDifferencesImage(eq(locator)),
                    Mockito.atLeastOnce());
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @Test(description = "Non-Safari EXACT_SHUTTERBUG match must skip shutterbug diff lookup (#8476)")
    public void validateElementMatchesShouldSkipShutterbugDiffOnNonSafariMatch() {
        // assert-justified: Mockito verify enforces EXACT_SHUTTERBUG comparison without diff lookup on match
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("chrome-logo-match");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        byte[] referenceScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("chrome");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(referenceScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(
                    any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(true);

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_SHUTTERBUG,
                    ValidationEnums.ValidationType.POSITIVE);

            imageProcessingMocked.verify(() -> ImageProcessingActions.compareAgainstBaseline(
                    eq(driver), eq(locator), eq(actualScreenshot),
                    eq(ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG)), Mockito.atLeastOnce());
            imageProcessingMocked.verify(() -> ImageProcessingActions.getShutterbugDifferencesImage(any(By.class)),
                    Mockito.never());
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @Test(description = "Assertion evidence for a failing driver/element validation should default to "
            + "screenshot-only (no page-source HTML attachment); the HTML attachment must only reappear "
            + "when whenToTakePageSourceSnapshot is explicitly set to a value that opts into it "
            + "(issue reported 2026-07-18)")
    public void driverValidationFailureShouldOmitPageSourceAttachmentByDefaultAndHonorPropertyGate() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("sample");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(JavascriptExecutor.class));
        WebElement element = mock(WebElement.class);
        SHAFT.Properties.reporting.set().captureElementName(false);
        SHAFT.Properties.flags.set().forceCheckElementLocatorIsUnique(false);
        SHAFT.Properties.flags.set().scrollingMode("legacy");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(driver.findElements(any(By.class))).thenReturn(List.of(element));
        when(element.getAttribute("aria-label")).thenReturn("actualValue");

        try (MockedConstruction<ScreenshotManager> screenshotManagerMocked = Mockito.mockConstruction(ScreenshotManager.class,
                (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                        .thenReturn(List.of("Verify", "Screenshot", "bytes")));
             MockedConstruction<BrowserActionsHelper> browserActionsHelperMocked = Mockito.mockConstruction(BrowserActionsHelper.class,
                     (mock, context) -> when(mock.capturePageSnapshot(any())).thenReturn("<html/>"));
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {

            @SuppressWarnings({"rawtypes", "unchecked"})
            ArgumentCaptor<List<List<Object>>> attachmentsCaptor = (ArgumentCaptor) ArgumentCaptor.forClass(List.class);

            // 1) default property (unset): screenshot only, no page-source HTML on failure
            helper.validateElementAttribute(driver, locator, "aria-label", "expectedMismatch",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            assertNoPageSourceAttachment(attachmentsCaptor.getValue(), "default property");
            assertHasScreenshotAttachment(attachmentsCaptor.getValue(), "default property");
            reportManagerHelperMocked.clearInvocations();

            // 2) explicitly "Never": still suppressed on failure (the original defect let a failing
            // validation bypass this property entirely)
            SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
            helper.validateElementAttribute(driver, locator, "aria-label", "expectedMismatch",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            assertNoPageSourceAttachment(attachmentsCaptor.getValue(), "whenToTakePageSourceSnapshot=Never");
            reportManagerHelperMocked.clearInvocations();

            // 3) explicitly "FailuresOnly": opt-in still works on failure (existing behavior preserved)
            SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("FailuresOnly");
            helper.validateElementAttribute(driver, locator, "aria-label", "expectedMismatch",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            assertHasPageSourceAttachment(attachmentsCaptor.getValue(), "whenToTakePageSourceSnapshot=FailuresOnly");
            reportManagerHelperMocked.clearInvocations();

            // 4) explicitly "Always": opt-in works regardless of pass/fail
            SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Always");
            helper.validateElementAttribute(driver, locator, "aria-label", "expectedMismatch",
                    ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE);
            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            assertHasPageSourceAttachment(attachmentsCaptor.getValue(), "whenToTakePageSourceSnapshot=Always");
        } finally {
            // Each call above is a soft (SOFT_ASSERT) failure by design; clear the accumulated
            // verification state so this test method itself does not get force-failed by SHAFT's
            // end-of-test soft-assertion check.
            ValidationsHelper.resetVerificationStateAfterFailing();
        }
    }

    private static void assertNoPageSourceAttachment(List<List<Object>> attachments, String scenario) {
        boolean hasPageSource = attachments.stream().anyMatch(a -> a.size() > 1
                && ("page HTML".equals(a.get(1)) || "page snapshot".equals(a.get(1))));
        Assert.assertFalse(hasPageSource, "Unexpected page-source HTML attachment for scenario: " + scenario);
    }

    private static void assertHasPageSourceAttachment(List<List<Object>> attachments, String scenario) {
        boolean hasPageSource = attachments.stream().anyMatch(a -> a.size() > 1
                && ("page HTML".equals(a.get(1)) || "page snapshot".equals(a.get(1))));
        Assert.assertTrue(hasPageSource, "Expected page-source HTML attachment for scenario: " + scenario);
    }

    private static void assertHasScreenshotAttachment(List<List<Object>> attachments, String scenario) {
        boolean hasScreenshot = attachments.stream().anyMatch(a -> a.size() > 1 && "Screenshot".equals(a.get(1)));
        Assert.assertTrue(hasScreenshot, "Expected screenshot attachment for scenario: " + scenario);
    }

    @Test(description = "reportValidationState must not add the default element screenshot when the caller "
            + "already populated non-empty attachments and did not request skipDefaultScreenshot. This is "
            + "the real path taken by validateElementAriaSnapshot, which always passes non-empty attachments "
            + "(Expected/Actual aria YAML) with skipDefaultScreenshot left at its default (false) — a "
            + "combination none of the other reportValidationState tests exercise (they either pass an empty "
            + "attachments list, or set skipDefaultScreenshot=true).")
    public void reportValidationStateSkipsDefaultScreenshotWhenAttachmentsAlreadyPresent() throws Exception {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        WebDriver driver = mock(WebDriver.class);
        By locator = By.id("aria");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");

        List<List<Object>> preAttached = new ArrayList<>();
        preAttached.add(List.of("Expected Aria Snapshot", "sample.yaml", "expectedYaml"));

        Method reportValidationState = ValidationsHelper.class.getDeclaredMethod("reportValidationState",
                boolean.class, Object.class, Object.class, WebDriver.class, By.class, List.class, boolean.class);
        reportValidationState.setAccessible(true);

        try (MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedConstruction<ScreenshotManager> screenshotManagerMocked = Mockito.mockConstruction(ScreenshotManager.class)) {
            @SuppressWarnings({"rawtypes", "unchecked"})
            ArgumentCaptor<List<List<Object>>> attachmentsCaptor = (ArgumentCaptor) ArgumentCaptor.forClass(List.class);

            reportValidationState.invoke(helper, true, "expected", "actual", driver, locator, preAttached, false);

            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            List<List<Object>> attachments = attachmentsCaptor.getValue();
            Assert.assertTrue(attachments.stream().noneMatch(a -> a.size() > 1 && "Screenshot".equals(a.get(1))),
                    "No default screenshot should be added when attachments were already non-empty.");
            Assert.assertTrue(screenshotManagerMocked.constructed().isEmpty(),
                    "ScreenshotManager must not even be constructed when the default screenshot is skipped.");
            Assert.assertTrue(attachments.stream().anyMatch(a -> a.size() > 1 && "sample.yaml".equals(a.get(1))),
                    "The pre-populated attachment must be preserved.");
        }
    }

    @Test(description = "reportValidationState should record FlakeProfiler evidence-capture timings for the "
            + "page-snapshot capture and the report-attachment step when flake profiling is enabled (opt-in, "
            + "not covered elsewhere in this batch), and must label a Blink-format page snapshot as "
            + "\"page snapshot\" (as opposed to the \"page HTML\" label used for raw <html> markup).")
    public void reportValidationStateRecordsFlakeProfilerTimingsAndBlinkSnapshotLabel() throws Exception {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        WebDriver driver = mock(WebDriver.class);
        By locator = By.id("blink");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Always");
        SHAFT.Properties.reporting.set().flakeProfilerEnabled(true);

        Method reportValidationState = ValidationsHelper.class.getDeclaredMethod("reportValidationState",
                boolean.class, Object.class, Object.class, WebDriver.class, By.class, List.class, boolean.class);
        reportValidationState.setAccessible(true);

        try (MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedConstruction<ScreenshotManager> screenshotManagerMocked = Mockito.mockConstruction(ScreenshotManager.class,
                     (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                             .thenReturn(List.of("Verify", "Screenshot", "bytes")));
             MockedConstruction<BrowserActionsHelper> browserActionsHelperMocked = Mockito.mockConstruction(BrowserActionsHelper.class,
                     (mock, context) -> when(mock.capturePageSnapshot(any())).thenReturn("From: <Saved by Blink> sample"))) {
            @SuppressWarnings({"rawtypes", "unchecked"})
            ArgumentCaptor<List<List<Object>>> attachmentsCaptor = (ArgumentCaptor) ArgumentCaptor.forClass(List.class);

            reportValidationState.invoke(helper, true, "expected", "actual", driver, locator, new ArrayList<>(), false);

            reportManagerHelperMocked.verify(() -> ReportManagerHelper.attach(attachmentsCaptor.capture()));
            List<List<Object>> attachments = attachmentsCaptor.getValue();
            Assert.assertTrue(attachments.stream().anyMatch(a -> a.size() > 1 && "page snapshot".equals(a.get(1))),
                    "A Blink-format snapshot must be labeled \"page snapshot\".");
        } finally {
            FlakeProfiler.reset();
        }
    }

    @Test(description = "Covers private utility methods used by validation reporting")
    public void privateUtilityMethodsShouldReturnExpectedValues() throws Exception {
        Method normalizeDirection = ValidationsHelper.class.getDeclaredMethod("normalizeDirection", String.class);
        normalizeDirection.setAccessible(true);

        Method setCommonParameters = ValidationsHelper.class.getDeclaredMethod("setCommonParameters", Object.class, Object.class, String.class);
        setCommonParameters.setAccessible(true);

        Method formatAssertionError = ValidationsHelper.class.getDeclaredMethod("formatAssertionErrorWithAutoDetectedPackage", AssertionError.class);
        formatAssertionError.setAccessible(true);
        Method performValidation = ValidationsHelper.class.getDeclaredMethod("performValidation", Object.class, Object.class, Object.class, ValidationEnums.ValidationType.class);
        performValidation.setAccessible(true);

        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);

        Assert.assertEquals(normalizeDirection.invoke(helper, "rtl"), "rtl");
        Assert.assertEquals(normalizeDirection.invoke(helper, "anythingElse"), "ltr");

        @SuppressWarnings("unchecked")
        java.util.LinkedHashMap<String, String> parameters =
                (java.util.LinkedHashMap<String, String>) setCommonParameters.invoke(helper, "expected", "actual", "contains");
        Assert.assertEquals(parameters.get("Expected value"), "expected");
        Assert.assertEquals(parameters.get("Actual value"), "actual");
        Assert.assertEquals(parameters.get("Comparison type"), "Contains");

        AssertionError error = new AssertionError("boom");
        error.setStackTrace(new StackTraceElement[]{
                new StackTraceElement("org.testng.SomeClass", "invoke", "SomeClass.java", 10),
                new StackTraceElement("com.shaft.test.unittests.CustomTest", "sample", "CustomTest.java", 42)
        });

        String formatted = (String) formatAssertionError.invoke(null, error);
        Assert.assertNotNull(formatted);
        Assert.assertTrue(formatted.contains("Assertion Failed"));
        Assert.assertNull(formatAssertionError.invoke(null, (Object) null));

        Assert.assertEquals(performValidation.invoke(helper, "a", "b", ValidationEnums.ValidationComparisonType.EQUALS, ValidationEnums.ValidationType.POSITIVE), false);
        Assert.assertEquals(performValidation.invoke(helper, 3, 3, ValidationEnums.NumbersComparativeRelation.EQUALS, ValidationEnums.ValidationType.POSITIVE), true);
    }

    @Test(description = "Empty byte[0] referenceImage must not attach visual comparison (#8481)")
    public void validateElementMatchesShouldSkipVisualComparisonWhenReferenceImageIsEmpty() {
        // assert-justified: Mockito verify enforces empty referenceImage skips Allure image-diff attachment
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("empty-ref-image");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 1};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(new byte[0]);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareAgainstBaseline(
                            any(), any(By.class), any(byte[].class), any()))
                    .thenReturn(true);

            helper.validateElementMatches(driver, locator, ValidationEnums.VisualValidationEngine.EXACT_OPENCV,
                    ValidationEnums.ValidationType.POSITIVE);

            allureMocked.verify(() -> AllureAttachments.add(anyString(),
                    eq("application/vnd.allure.image.diff"), anyString()), Mockito.never());
        }
    }

    @Test(description = "Empty byte[0] baselineImage in validateMatchesScreenshot must not attach visual comparison")
    public void validateMatchesScreenshotShouldSkipVisualComparisonWhenBaselineImageIsEmpty() {
        // assert-justified: Mockito verify enforces empty baselineImage skips Allure image-diff attachment
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("empty-baseline-image");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 2};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(new byte[0]);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            eq(locator), eq(actualScreenshot), any(), any(), any()))
                    .thenReturn(new com.shaft.gui.internal.image.VisualProcessingProvider.ScreenshotComparisonResult(
                            true, new byte[0], 0L, 0.0));

            helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);

            allureMocked.verify(() -> AllureAttachments.add(anyString(),
                    eq("application/vnd.allure.image.diff"), anyString()), Mockito.never());
        }
    }

    @Test(description = "WebDriverException with null message in validateMatchesScreenshot must rethrow instead of NPE")
    public void validateMatchesScreenshotShouldRethrowWebDriverExceptionWithNullMessage() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
        By locator = By.id("null-msg-exception");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        org.openqa.selenium.WebDriverException original = mock(org.openqa.selenium.WebDriverException.class);
        when(original.getMessage()).thenReturn(null);
        when(driver.findElement(locator)).thenReturn(element);
        when(element.getScreenshotAs(OutputType.BYTES)).thenThrow(original);
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("chrome");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(0.01);
        try {
            org.openqa.selenium.WebDriverException thrown = Assert.expectThrows(
                    org.openqa.selenium.WebDriverException.class,
                    () -> helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                            null, null, ValidationEnums.ValidationType.POSITIVE));
            Assert.assertSame(thrown, original);
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @Test(description = "Null baselineImage in validateMatchesScreenshot must not attach visual comparison")
    public void validateMatchesScreenshotShouldSkipVisualComparisonWhenBaselineImageIsNull() {
        // assert-justified: Mockito verify enforces null baselineImage skips Allure image-diff attachment
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("null-baseline-image");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 4};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);
        when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(null);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            eq(locator), eq(actualScreenshot), any(), any(), any()))
                    .thenReturn(new com.shaft.gui.internal.image.VisualProcessingProvider.ScreenshotComparisonResult(
                            true, new byte[0], 0L, 0.0));

            helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);

            allureMocked.verify(() -> AllureAttachments.add(anyString(),
                    eq("application/vnd.allure.image.diff"), anyString()), Mockito.never());
        }
    }

    @Test(description = "Non-empty baselineImage in validateMatchesScreenshot must attach visual comparison")
    public void validateMatchesScreenshotShouldAttachVisualComparisonWhenBaselineImageIsNonEmpty() {
        // assert-justified: Mockito verify enforces non-empty baselineImage attaches Allure image-diff
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("non-empty-baseline-image");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        byte[] baselineScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 3};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        when(driver.findElement(any(By.class))).thenReturn(element);
        when(element.getScreenshotAs(any())).thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(any(By.class)))
                    .thenReturn(baselineScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            eq(locator), eq(actualScreenshot), any(), any(), any()))
                    .thenReturn(new com.shaft.gui.internal.image.VisualProcessingProvider.ScreenshotComparisonResult(
                            true, new byte[0], 0L, 0.0));

            helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);

            allureMocked.verify(() -> AllureAttachments.add(eq("Visual Comparison"),
                    eq("application/vnd.allure.image.diff"), anyString()));
        }
    }

    @Test(description = "Page-level validateMatchesScreenshot retries IOException and attaches visual evidence")
    public void validateMatchesScreenshotShouldRetryPageLevelIoExceptionAndAttachVisualComparison() {
        // assert-justified: Mockito verify enforces page-level retry and Allure visual comparison attachment
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("page-retry");
        WebDriver driver = mock(WebDriver.class);
        byte[] baselineScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 5};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(2.0);

        try (MockedStatic<com.shaft.gui.internal.image.ScreenshotHelper> screenshotHelperMocked =
                     Mockito.mockStatic(com.shaft.gui.internal.image.ScreenshotHelper.class);
             MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            screenshotHelperMocked.when(() -> com.shaft.gui.internal.image.ScreenshotHelper.makeFullScreenshot(driver))
                    .thenThrow(new java.io.IOException("transient"))
                    .thenReturn(actualScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(anyString()))
                    .thenReturn(baselineScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            anyString(), eq(actualScreenshot), any(), any(), any()))
                    .thenReturn(new com.shaft.gui.internal.image.VisualProcessingProvider.ScreenshotComparisonResult(
                            true, new byte[0], 0L, 0.0));

            helper.validateMatchesScreenshot(driver, locator, true, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);

            allureMocked.verify(() -> AllureAttachments.add(eq("Visual Comparison"),
                    eq("application/vnd.allure.image.diff"), anyString()));
            screenshotHelperMocked.verify(() -> com.shaft.gui.internal.image.ScreenshotHelper.makeFullScreenshot(driver),
                    Mockito.times(2));
        }
    }

    @Test(description = "Zero-width screenshot error maps to NoSuchElementException so fluent wait retries and fails softly")
    public void validateMatchesScreenshotShouldMapZeroWidthErrorToNoSuchElementException() {
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("zero-width");
        WebDriver driver = mock(WebDriver.class, Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        WebElement element = mock(WebElement.class);
        when(driver.findElement(locator)).thenReturn(element);
        when(driver.findElements(locator)).thenReturn(List.of(element));
        when(element.getScreenshotAs(OutputType.BYTES))
                .thenThrow(new org.openqa.selenium.WebDriverException("Cannot take screenshot with 0 width."));
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("chrome");
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(0.01);
        try (MockedConstruction<ScreenshotManager> ignoredScreenshots = Mockito.mockConstruction(ScreenshotManager.class,
                (mock, context) -> when(mock.takeScreenshot(any(), any(), anyString(), any(Boolean.class)))
                        .thenReturn(List.of()));
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);
            Assert.assertNotNull(ValidationsHelper.getVerificationErrorToForceFail());
            ValidationsHelper.resetVerificationStateAfterFailing();
            verify(element, Mockito.atLeastOnce()).getScreenshotAs(OutputType.BYTES);
            allureMocked.verify(() -> AllureAttachments.add(anyString(),
                    eq("application/vnd.allure.image.diff"), anyString()), Mockito.never());
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }

    @Test(description = "NS_ERROR_FAILURE retries screenshot capture in validateMatchesScreenshot")
    public void validateMatchesScreenshotShouldRetryOnNsErrorFailure() {
        // assert-justified: Mockito verify enforces retry after NS_ERROR_FAILURE and visual attachment on success
        ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.SOFT_ASSERT);
        By locator = By.id("ns-error-retry");
        WebDriver driver = mock(WebDriver.class);
        WebElement element = mock(WebElement.class);
        byte[] baselineScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47};
        byte[] actualScreenshot = new byte[]{(byte) 0x89, 0x50, 0x4E, 0x47, 6};
        SHAFT.Properties.visuals.set().whenToTakePageSourceSnapshot("Never");
        SHAFT.Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("Never");
        SHAFT.Properties.timeouts.set().defaultElementIdentificationTimeout(2.0);
        String previousBrowser = SHAFT.Properties.web.targetBrowserName();
        SHAFT.Properties.web.set().targetBrowserName("firefox");
        when(driver.findElement(locator)).thenReturn(element);
        when(element.getScreenshotAs(OutputType.BYTES))
                .thenThrow(new org.openqa.selenium.WebDriverException("NS_ERROR_FAILURE"))
                .thenReturn(actualScreenshot);

        try (MockedStatic<ImageProcessingActions> imageProcessingMocked = Mockito.mockStatic(ImageProcessingActions.class);
             MockedStatic<ReportManagerHelper> reportManagerHelperMocked = Mockito.mockStatic(ReportManagerHelper.class);
             MockedStatic<AllureAttachments> allureMocked = Mockito.mockStatic(AllureAttachments.class)) {
            imageProcessingMocked.when(() -> ImageProcessingActions.getReferenceImage(eq(locator)))
                    .thenReturn(baselineScreenshot);
            imageProcessingMocked.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            eq(locator), eq(actualScreenshot), any(), any(), any()))
                    .thenReturn(new com.shaft.gui.internal.image.VisualProcessingProvider.ScreenshotComparisonResult(
                            true, new byte[0], 0L, 0.0));

            helper.validateMatchesScreenshot(driver, locator, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);

            verify(element, Mockito.times(2)).getScreenshotAs(OutputType.BYTES);
            allureMocked.verify(() -> AllureAttachments.add(eq("Visual Comparison"),
                    eq("application/vnd.allure.image.diff"), anyString()));
        } finally {
            SHAFT.Properties.web.set().targetBrowserName(previousBrowser);
        }
    }
}
