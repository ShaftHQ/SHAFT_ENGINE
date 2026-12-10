package com.shaft.validation.internal;

import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.VisualProcessingProvider;
import com.shaft.gui.internal.locator.SmartLocators;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.VisualComparisonOptions;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.Point;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.time.Duration;
import java.util.List;
import javax.imageio.ImageIO;

/**
 * Coverage-focused unit tests for {@link WebDriverElementValidationsBuilder}.
 * These tests exercise builder configuration paths without requiring a live browser session.
 */
public class WebDriverElementValidationsBuilderCoverageUnitTest {
    private static final By SAMPLE_LOCATOR = By.id("sample");

    @AfterMethod(alwaysRun = true)
    public void resetState() {
        ValidationsHelper.resetVerificationStateAfterFailing();
    }

    @Test(description = "attribute/dom/css/text builder entry points should set expected state")
    public void nativeBuilderEntryPointsShouldSetExpectedState() {
        assertNativeState(newBuilder().attribute("type"), "elementAttributeEquals", "type", null);
        assertNativeState(newBuilder().domAttribute("aria-label"), "elementDomAttributeEquals", "aria-label", null);
        assertNativeState(newBuilder().domProperty("value"), "elementDomPropertyEquals", "value", null);
        assertNativeState(newBuilder().property("checked"), "elementPropertyEquals", "checked", null);
        assertNativeState(newBuilder().text(), "elementDomAttributeEquals", "text", null);
        assertNativeState(newBuilder().textTrimmed(), "elementDomAttributeEquals", "textTrimmed", null);
        assertNativeState(newBuilder().cssProperty("color"), "elementCssPropertyEquals", null, "color");
        assertNativeState(newBuilder().elementCount(), "elementCountEquals", null, null);
        assertNativeState(newBuilder().elementRectangle(), "elementRectangleEquals", null, null);
        assertNativeState(newBuilder().elementAccessibleName(), "elementAccessibleNameEquals", null, null);
        assertNativeState(newBuilder().elementRole(), "elementRoleEquals", null, null);
    }

    @Test(description = "existence and image methods should configure state before execution")
    public void executorExistenceAndImageMethodsShouldConfigureStateBeforeExecution() {
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::exists,
                ValidationEnums.ValidationType.POSITIVE, "elementExists", null, null, "exists.");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::doesNotExist,
                ValidationEnums.ValidationType.NEGATIVE, "elementExists", null, null, "does not exist.");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::matchesReferenceImage,
                ValidationEnums.ValidationType.POSITIVE, "elementMatches",
                ValidationEnums.VisualValidationEngine.EXACT_OPENCV, null, "matches the reference image.");
        assertExecutorInvocationState(newBuilder(),
                builder -> builder.matchesReferenceImage(ValidationEnums.VisualValidationEngine.EXACT_OPENCV),
                ValidationEnums.ValidationType.POSITIVE, "elementMatches",
                ValidationEnums.VisualValidationEngine.EXACT_OPENCV, null, "matches the reference image.");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::doesNotMatchReferenceImage,
                ValidationEnums.ValidationType.NEGATIVE, "elementMatches",
                ValidationEnums.VisualValidationEngine.EXACT_OPENCV, null, "does not match the reference image.");
        assertExecutorInvocationState(newBuilder(),
                builder -> builder.doesNotMatchReferenceImage(ValidationEnums.VisualValidationEngine.EXACT_EYES),
                ValidationEnums.ValidationType.NEGATIVE, "elementMatches",
                ValidationEnums.VisualValidationEngine.EXACT_EYES, null, "does not match the reference image.");
    }

    @Test(description = "visual assertion messages should include smart locator names but not visual engines")
    public void visualAssertionMessagesShouldUseSmartLocatorNameWithoutEngine() {
        WebDriverElementValidationsBuilder builder = new WebDriverElementValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT,
                null,
                SmartLocators.clickableField("Login"),
                new StringBuilder("the element "));

        try {
            builder.matchesReferenceImage(ValidationEnums.VisualValidationEngine.EXACT_OPENCV);
            Assert.fail("Expected invocation to fail without a live WebDriver session.");
        } catch (Throwable ignored) {
            // expected in unit context without a browser session
        }

        Assert.assertEquals(builder.reportMessageBuilder.toString(),
                "the element \"Login\" matches the reference image.");
        Assert.assertFalse(builder.reportMessageBuilder.toString().contains("EXACT_OPENCV"));
    }

    @Test(description = "boolean-like element helpers should configure selected/checked/hidden/disabled assertions")
    public void executorBooleanLikeHelpersShouldConfigureStateBeforeExecution() {
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isSelected,
                null, "elementDomAttributeEquals", null, "selected", "is selected; selected attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isChecked,
                null, "elementDomAttributeEquals", null, "checked", "is checked; checked attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isVisible,
                null, "elementDomAttributeEquals", null, "hidden", "is visible; hidden attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isEnabled,
                null, "elementDomAttributeEquals", null, "disabled", "is enabled; disabled attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isNotSelected,
                null, "elementDomAttributeEquals", null, "selected", "is not selected; selected attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isNotChecked,
                null, "elementDomAttributeEquals", null, "checked", "is not checked; checked attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isHidden,
                null, "elementDomAttributeEquals", null, "hidden", "is hidden; hidden attribute");
        assertExecutorInvocationState(newBuilder(), WebDriverElementValidationsBuilder::isDisabled,
                null, "elementDomAttributeEquals", null, "disabled", "is disabled; disabled attribute");
    }

    @Test(description = "Issue #6821: native mobile sessions validate enabled/visible state through the element, not web-only DOM attributes")
    public void nativeMobileStateAssertionsAvoidWebOnlyDomAttributes() {
        String originalPlatform = originalPlatform();
        com.shaft.driver.SHAFT.Properties.platform.set().targetPlatform("Android");
        com.shaft.driver.SHAFT.Properties.mobile.set().browserName("");
        try {
            assertNativeStateAssertion(WebDriverElementValidationsBuilder::isEnabled, "elementEnabledEquals", "is enabled; enabled state is TRUE.");
            assertNativeStateAssertion(WebDriverElementValidationsBuilder::isDisabled, "elementEnabledEquals", "is disabled; enabled state is FALSE.");
            assertNativeStateAssertion(WebDriverElementValidationsBuilder::isVisible, "elementDisplayedEquals", "is visible; displayed state is TRUE.");
            assertNativeStateAssertion(WebDriverElementValidationsBuilder::isHidden, "elementDisplayedEquals", "is hidden; displayed state is FALSE.");
        } finally {
            com.shaft.driver.SHAFT.Properties.platform.set().targetPlatform(originalPlatform);
        }
    }

    private static String originalPlatform() {
        return com.shaft.driver.SHAFT.Properties.platform.targetPlatform();
    }

    private void assertNativeStateAssertion(ThrowingInvocation invocation, String expectedMethod, String reportSnippet) {
        var builder = newBuilder();
        try {
            invocation.invoke(builder);
        } catch (Throwable ignored) {
            // no live driver in a unit context; only the configured state is asserted
        }
        Assert.assertEquals(builder.validationMethod, expectedMethod);
        Assert.assertNull(builder.elementAttribute, "native state must not read a DOM attribute");
        Assert.assertTrue(builder.reportMessageBuilder.toString().contains(reportSnippet), builder.reportMessageBuilder.toString());
    }

    private WebDriverElementValidationsBuilder newBuilder() {
        return new WebDriverElementValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT,
                null,
                SAMPLE_LOCATOR,
                new StringBuilder());
    }

    private void assertNativeState(NativeValidationsBuilder nativeBuilder, String expectedMethod,
                                   String expectedElementAttribute, String expectedCssProperty) {
        Assert.assertEquals(nativeBuilder.validationMethod, expectedMethod);
        Assert.assertEquals(nativeBuilder.elementAttribute, expectedElementAttribute);
        Assert.assertEquals(nativeBuilder.elementCssProperty, expectedCssProperty);
    }

    private void assertExecutorInvocationState(WebDriverElementValidationsBuilder builder, ThrowingInvocation invocation,
                                               ValidationEnums.ValidationType expectedType, String expectedMethod,
                                               ValidationEnums.VisualValidationEngine expectedVisualEngine,
                                               String expectedElementAttribute, String expectedReportSnippet) {
        try {
            invocation.invoke(builder);
            Assert.fail("Expected invocation to fail without a live WebDriver session.");
        } catch (Throwable ignored) {
            // expected in unit context without a browser session
        }

        Assert.assertEquals(builder.validationType, expectedType);
        Assert.assertEquals(builder.validationMethod, expectedMethod);
        Assert.assertEquals(builder.visualValidationEngine, expectedVisualEngine);
        Assert.assertEquals(builder.elementAttribute, expectedElementAttribute);
        Assert.assertTrue(builder.reportMessageBuilder.toString().contains(expectedReportSnippet));
        Assert.assertFalse(builder.reportMessageBuilder.toString().contains("EXACT_"));
    }

    @Test(description = "Issue #8280: VisualComparisonOptions baselineKey resolution and element overloads delegate cleanly")
    public void visualComparisonBaselineKeyAndOptionsOverloadsWorkCleanly() {
        Assert.assertEquals(ValidationsHelper.resolveScreenshotBaselineKey(true, "  custom_key  "), "custom_key");
        Assert.assertNull(ValidationsHelper.resolveScreenshotBaselineKey(false, "   "));
        String pageKey = ValidationsHelper.resolveScreenshotBaselineKey(true, null);
        Assert.assertNotNull(pageKey);
        Assert.assertTrue(pageKey.startsWith("page_"), pageKey);

        WebDriverElementValidationsBuilder builder = new WebDriverElementValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT,
                null,
                SAMPLE_LOCATOR,
                new StringBuilder("the element ")) {
            @Override
            boolean waitForVisualStability(Duration timeout, Duration interval) {
                return true;
            }
        };
        VisualComparisonOptions options = VisualComparisonOptions.create().baselineKey("locale_AR").maxDiffPixels(4);
        try {
            builder.matchesReferenceImageWhenStable(options);
            Assert.fail("Expected invocation to fail without a live WebDriver session.");
        } catch (Throwable ignored) {
            // expected without live browser session; verifies VisualComparisonOptions wiring
        }
        Assert.assertTrue(builder.reportMessageBuilder.toString().contains("visual regression baseline screenshot"),
                builder.reportMessageBuilder.toString());

        WebDriver mockDriver = Mockito.mock(WebDriver.class,
                Mockito.withSettings().extraInterfaces(TakesScreenshot.class));
        Mockito.when(mockDriver.getPageSource()).thenReturn("<html></html>");
        WebElement mockEl = Mockito.mock(WebElement.class);
        Mockito.when(mockEl.getRect()).thenReturn(new Rectangle(0, 0, 2, 2));
        Mockito.when(mockEl.getLocation()).thenReturn(new Point(0, 0));
        Mockito.when(mockEl.getSize()).thenReturn(new Dimension(2, 2));
        ByteArrayOutputStream pngOut = new ByteArrayOutputStream();
        try {
            ImageIO.write(new BufferedImage(10, 10, BufferedImage.TYPE_INT_ARGB), "png", pngOut);
        } catch (IOException e) {
            throw new IllegalStateException(e);
        }
        byte[] fakePng = pngOut.toByteArray();
        Mockito.when(mockDriver.findElement(SAMPLE_LOCATOR)).thenReturn(mockEl);
        Mockito.when(mockDriver.findElements(SAMPLE_LOCATOR)).thenReturn(List.of(mockEl));
        Mockito.when(mockEl.getScreenshotAs(OutputType.BYTES)).thenReturn(fakePng);
        Mockito.when(((TakesScreenshot) mockDriver).getScreenshotAs(OutputType.BYTES)).thenReturn(fakePng);
        try (MockedStatic<ImageProcessingActions> imgMock = Mockito.mockStatic(ImageProcessingActions.class)) {
            imgMock.when(() -> ImageProcessingActions.getReferenceImage("explicit_key")).thenReturn(null);
            imgMock.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            "explicit_key", fakePng, List.of(), null, null))
                    .thenReturn(new VisualProcessingProvider.ScreenshotComparisonResult(
                            true, null, 0L, 0.0));
            ValidationsHelper helper = new ValidationsHelper(ValidationEnums.ValidationCategory.HARD_ASSERT);
            helper.validateMatchesScreenshot(mockDriver, SAMPLE_LOCATOR, false, List.of(),
                    null, null, "explicit_key", ValidationEnums.ValidationType.POSITIVE);
            imgMock.when(() -> ImageProcessingActions.getReferenceImage(SAMPLE_LOCATOR)).thenReturn(null);
            imgMock.when(() -> ImageProcessingActions.compareScreenshotAgainstBaseline(
                            SAMPLE_LOCATOR, fakePng, List.of(), null, null))
                    .thenReturn(new VisualProcessingProvider.ScreenshotComparisonResult(
                            true, null, 0L, 0.0));
            helper.validateMatchesScreenshot(mockDriver, SAMPLE_LOCATOR, false, List.of(),
                    null, null, ValidationEnums.ValidationType.POSITIVE);
        }
    }

    @FunctionalInterface
    private interface ThrowingInvocation {
        void invoke(WebDriverElementValidationsBuilder builder);
    }
}
