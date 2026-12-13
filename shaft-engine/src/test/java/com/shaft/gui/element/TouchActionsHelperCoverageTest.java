package com.shaft.gui.element;

import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.element.internal.ElementActionsHelper;
import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageMatchingAlgorithm;
import com.shaft.gui.image.ImageMatchingMode;
import com.shaft.gui.image.ImageRectangle;
import com.shaft.gui.image.ImageTarget;
import io.appium.java_client.AppiumDriver;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.UnsupportedCommandException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Interactive;

import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class TouchActionsHelperCoverageTest {

    private interface JsWebDriver extends WebDriver, JavascriptExecutor, Interactive {
    }

    private static byte[] pngBytes(int width, int height) throws Exception {
        BufferedImage img = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        ImageIO.write(img, "png", out);
        return out.toByteArray();
    }

    @Test
    void visualHelperCoversViewportMappingAppiumImagesAndDisplayedText() throws Exception {
        byte[] screenshot = pngBytes(200, 100);
        ImageMatch match = new ImageMatch(new ImageRectangle(20, 10, 40, 20), 0.99, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());

        DriverFactoryHelper webHelper = mock(DriverFactoryHelper.class);
        JsWebDriver jsDriver = mock(JsWebDriver.class);
        when(webHelper.getDriver()).thenReturn(jsDriver);
        when(jsDriver.executeScript(anyString())).thenReturn(List.of(200, 100));
        assertEquals(List.of(40, 20),
                TouchActionsVisualHelper.mapImageCoordinates(webHelper, match, screenshot));

        when(jsDriver.executeScript(anyString())).thenReturn("invalid");
        WebDriver.Options options = mock(WebDriver.Options.class);
        WebDriver.Window window = mock(WebDriver.Window.class);
        when(jsDriver.manage()).thenReturn(options);
        when(options.window()).thenReturn(window);
        when(window.getSize()).thenReturn(new Dimension(200, 100));
        assertEquals(List.of(40, 20),
                TouchActionsVisualHelper.mapImageCoordinates(webHelper, match, screenshot));

        assertThrows(IllegalArgumentException.class,
                () -> TouchActionsVisualHelper.mapImageCoordinates(webHelper, match, new byte[]{1, 2, 3}));

        assertFalse(TouchActionsVisualHelper.displayedExactText(webHelper, "   "));
        WebElement displayedElement = mock(WebElement.class);
        when(displayedElement.isDisplayed()).thenReturn(true);
        when(jsDriver.findElements(any())).thenReturn(List.of(displayedElement));
        assertTrue(TouchActionsVisualHelper.displayedExactText(webHelper, "O'Brien\\"));

        when(jsDriver.findElements(any())).thenThrow(new WebDriverException("boom"));
        assertFalse(TouchActionsVisualHelper.displayedExactText(webHelper, "text"));

        byte[] png = pngBytes(10, 10);
        ImageTarget autoTarget = ImageTarget.fromBytes(png);
        assertEquals(Optional.empty(),
                TouchActionsVisualHelper.findUsingAppiumImages(webHelper, () -> true, v -> { }, autoTarget));

        AppiumDriver appiumDriver = mock(AppiumDriver.class);
        DriverFactoryHelper appiumHelper = mock(DriverFactoryHelper.class);
        when(appiumHelper.getDriver()).thenReturn(appiumDriver);
        assertEquals(Optional.empty(),
                TouchActionsVisualHelper.findUsingAppiumImages(appiumHelper, () -> false, v -> { }, autoTarget));

        ImageTarget constrainedTarget = autoTarget.within(new ImageRectangle(0, 0, 5, 5));
        assertEquals(Optional.empty(),
                TouchActionsVisualHelper.findUsingAppiumImages(appiumHelper, () -> true, v -> { }, constrainedTarget));

        ImageTarget strictTarget = autoTarget.matchingMode(ImageMatchingMode.TEMPLATE);
        assertEquals(Optional.empty(),
                TouchActionsVisualHelper.findUsingAppiumImages(appiumHelper, () -> true, v -> { }, strictTarget));

        when(appiumDriver.getSettings()).thenReturn(Map.of());
        when(appiumDriver.findElements(any())).thenThrow(new UnsupportedCommandException("no images"));
        AtomicBoolean supported = new AtomicBoolean(true);
        assertEquals(Optional.empty(),
                TouchActionsVisualHelper.findUsingAppiumImages(appiumHelper, supported::get, supported::set, autoTarget));
        assertFalse(supported.get());
    }

    @Test
    void visualHelperAppiumImageViewportAndAmbiguityBranches() throws Exception {
        byte[] screenshot = pngBytes(120, 80);
        ImageMatch match = new ImageMatch(new ImageRectangle(10, 10, 20, 20), 0.99, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());

        AppiumDriver appiumDriver = mock(AppiumDriver.class);
        DriverFactoryHelper appiumHelper = mock(DriverFactoryHelper.class);
        when(appiumHelper.getDriver()).thenReturn(appiumDriver);
        WebDriver.Options opts = mock(WebDriver.Options.class);
        WebDriver.Window win = mock(WebDriver.Window.class);
        when(appiumDriver.manage()).thenReturn(opts);
        when(opts.window()).thenReturn(win);
        when(win.getSize()).thenReturn(new Dimension(0, 0)).thenThrow(new WebDriverException("no win"));
        assertEquals(List.of(20, 20),
                TouchActionsVisualHelper.mapImageCoordinates(appiumHelper, match, screenshot));
        assertEquals(List.of(20, 20),
                TouchActionsVisualHelper.mapImageCoordinates(appiumHelper, match, screenshot));

        when(appiumDriver.getSettings()).thenReturn(Map.of());
        WebElement el1 = mock(WebElement.class);
        WebElement el2 = mock(WebElement.class);
        when(appiumDriver.findElements(any())).thenReturn(List.of(el1, el2));
        ImageTarget autoTarget = ImageTarget.fromBytes(screenshot);
        assertThrows(IllegalStateException.class,
                () -> TouchActionsVisualHelper.findUsingAppiumImages(appiumHelper, () -> true, v -> { }, autoTarget));
    }

    @Test
    void scrollHelperCoversWebViewportJsAndWheelDirections() {
        JsWebDriver driver = mock(JsWebDriver.class);
        WebDriver.Options options = mock(WebDriver.Options.class);
        WebDriver.Window window = mock(WebDriver.Window.class);
        when(driver.manage()).thenReturn(options);
        when(options.window()).thenReturn(window);
        when(window.getSize()).thenReturn(new Dimension(800, 600));
        when(driver.executeScript(anyString(), any(), any(), any())).thenReturn(true);

        ElementActionsHelper elementHelper = mock(ElementActionsHelper.class);
        TouchActionsScrollHelper.SwipeBridge bridge = mock(TouchActionsScrollHelper.SwipeBridge.class);
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, null, "DOWN", true));
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, null, "UP", false));
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, null, "LEFT", false));
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, null, "RIGHT", false));
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, null, "OTHER", false));

        WebElement containerEl = mock(WebElement.class);
        when(elementHelper.identifyUniqueElement(driver, By.id("box"))).thenReturn(List.of("1", containerEl));
        when(driver.executeScript(anyString(), any(), any(), any())).thenThrow(new WebDriverException("no js scroll"));
        assertTrue(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, By.id("box"), "DOWN", true));
        org.mockito.Mockito.doThrow(new WebDriverException("wheel fail")).when(driver).perform(any());
        assertFalse(TouchActionsScrollHelper.performImageScrollStep(
                () -> driver, elementHelper, bridge, By.id("box"), "UP", true));
    }
}
