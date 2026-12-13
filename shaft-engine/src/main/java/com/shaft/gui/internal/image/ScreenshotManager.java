package com.shaft.gui.internal.image;

import com.shaft.properties.internal.Properties;
import com.epam.healenium.SelfHealingDriver;
import com.shaft.tools.io.internal.RuntimeGuiBridge;
import com.shaft.enums.internal.Screenshots;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.element.internal.ElementInformation;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.ReportManagerHelper;
import lombok.SneakyThrows;
import org.openqa.selenium.*;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.support.locators.RelativeLocator;

import javax.annotation.Nullable;
import javax.imageio.ImageIO;
import java.awt.*;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.function.BiFunction;
import java.util.function.Supplier;
import java.util.regex.Pattern;

public class ScreenshotManager {
    private static final Pattern VALIDATION_ACTION_PATTERN = Pattern.compile("(.*validation.*)|(.*verify.*)|(.*assert.*)");
    private static final DateTimeFormatter ATTACHMENT_FILENAME_FORMATTER = DateTimeFormatter.ofPattern("HH-mm-ss-SSS_ddMMyyyy");
    private static volatile Supplier<ElementLookupBridge> elementLookupFactory;
    private static volatile BiFunction<WebDriver, By, List<Object>> matchingElementsLookup;
    private static volatile BiFunction<WebDriver, By, List<Object>> uniqueElementLookup;
    private final ElementLookupBridge elementLookupBridge;

    /** Callback bridge decoupled from {@code ElementActionsHelper} to preserve MockedConstruction semantics. */
    public interface ElementLookupBridge {
        List<Object> findMatchingElements(WebDriver driver, By targetElementLocator);

        List<Object> identifyUniqueElement(WebDriver driver, By elementLocator);
    }

    /** Registers per-instance element lookup factory from {@code ElementActionsHelper}. */
    public static void registerElementLookupFactory(Supplier<ElementLookupBridge> factory) {
        elementLookupFactory = factory;
    }

    /** Registers element lookup callbacks from {@code ElementActionsHelper} without an import cycle. */
    public static void registerElementLookup(
            BiFunction<WebDriver, By, List<Object>> matchingLookup,
            BiFunction<WebDriver, By, List<Object>> uniqueLookup) {
        matchingElementsLookup = matchingLookup;
        uniqueElementLookup = uniqueLookup;
    }

    private static void ensureElementLookup() {
        if (elementLookupFactory == null && (matchingElementsLookup == null || uniqueElementLookup == null)) {
            try {
                Class.forName("com.shaft.gui.element.internal.ElementActionsHelper",
                        true, ScreenshotManager.class.getClassLoader());
            } catch (ClassNotFoundException | LinkageError ignored) {
                // Best-effort lazy SPI initialization.
            }
        }
    }

    private static ElementLookupBridge createElementLookupBridge() {
        ensureElementLookup();
        Supplier<ElementLookupBridge> factory = elementLookupFactory;
        return factory != null ? factory.get() : null;
    }

    private List<Object> findMatchingElements(WebDriver driver, By targetElementLocator) {
        if (elementLookupBridge != null) {
            return elementLookupBridge.findMatchingElements(driver, targetElementLocator);
        }
        ensureElementLookup();
        BiFunction<WebDriver, By, List<Object>> lookup = matchingElementsLookup;
        return lookup != null ? lookup.apply(driver, targetElementLocator) : List.of(0);
    }

    private List<Object> identifyUniqueElement(WebDriver driver, By elementLocator) {
        if (elementLookupBridge != null) {
            return elementLookupBridge.identifyUniqueElement(driver, elementLocator);
        }
        ensureElementLookup();
        BiFunction<WebDriver, By, List<Object>> lookup = uniqueElementLookup;
        return lookup != null ? lookup.apply(driver, elementLocator) : List.of(0);
    }

    public ScreenshotManager() {
        this.elementLookupBridge = createElementLookupBridge();
    }

    public List<Object> takeScreenshot(WebDriver driver, By elementLocator, String actionName,
                                       boolean passFailStatus) {
        return internalCaptureScreenShot(driver, elementLocator, actionName, shouldAttachScreenshot(actionName, passFailStatus), shouldCaptureAnimatedGifFrame(actionName), passFailStatus);
    }

    protected byte[] takeScreenshot(WebDriver driver, By targetElementLocator, Screenshots type) {
        return switch (type) {
            case ELEMENT -> takeElementScreenshot(driver, targetElementLocator, false);
            case VIEWPORT -> takeViewportScreenshot(driver);
            case FULL -> takeFullPageScreenshot(driver);
        };
    }

    public byte[] takeScreenshot(WebDriver driver, By targetElementLocator) {
        if (driver instanceof SelfHealingDriver selfHealingDriver) {
            driver = selfHealingDriver.getDelegate();
        }

        byte[] screenshot;
        if (RuntimeGuiBridge.isNotMobileExecution()) {
            screenshot = switch (Screenshots.getType()) {
                case FULL -> {
                    try {
                        yield takeFullPageScreenshot(driver);
                    } catch (Throwable throwable) {
                        ReportManagerHelper.logDiscrete(throwable);
                        Properties.visuals.set().screenshotParamsScreenshotType(String.valueOf(Screenshots.VIEWPORT));
                        yield takeScreenshot(driver, null);
                    }
                }
                case ELEMENT -> takeElementScreenshot(driver, targetElementLocator, true);
                default -> this.takeViewportScreenshot(driver);
            };
        } else {
            if (Screenshots.getType().equals(Screenshots.ELEMENT)) {
                screenshot = takeElementScreenshot(driver, targetElementLocator, true);
            } else {
                screenshot = this.takeViewportScreenshot(driver);
            }
        }
        return screenshot;
    }

    public String generateAttachmentFileName(String actionName) {
        return actionName + "_" + ATTACHMENT_FILENAME_FORMATTER.format(ZonedDateTime.now());
    }

    public List<Object> prepareImageForReport(byte[] image, String actionName) {
        if (image != null && image.length > 0) {
            /*
             * Adding Screenshot to the Report.
             *
             */
            try {
                if (Boolean.TRUE.equals(Properties.visuals.screenshotParamsWatermark())) {
                    // Watermark enabled: decode → overlay → re-encode
                    BufferedImage screenshotImage = ImageIO.read(new ByteArrayInputStream(image));
                    ScreenshotHelper.overlayShaftEngineLogo(screenshotImage);
                    ByteArrayOutputStream screenshotOutputStream = new ByteArrayOutputStream();
                    ImageIO.write(screenshotImage, "png", screenshotOutputStream);
                    return Arrays.asList("Screenshot", generateAttachmentFileName(actionName),
                            new ByteArrayInputStream(screenshotOutputStream.toByteArray()));
                } else {
                    // Watermark disabled: skip expensive decode/encode, pass raw bytes directly
                    return Arrays.asList("Screenshot", generateAttachmentFileName(actionName),
                            new ByteArrayInputStream(image));
                }
            } catch (IOException e) {
                ReportManagerHelper.logDiscrete(e);
                return null;
            }
        } else {
            //empty image byte array
            return null;
        }
    }

    private boolean shouldAttachScreenshot(String actionName, boolean passFailStatus) {
        if (!passFailStatus) {
            return true;
        }
        var whenToTakeAScreenshot = Properties.visuals.screenshotParamsWhenToTakeAScreenshot();
        if ("Always".equalsIgnoreCase(whenToTakeAScreenshot)) {
            return true;
        } else if ("FailuresOnly".equalsIgnoreCase(whenToTakeAScreenshot)) {
            return !passFailStatus;
        } else if ("Never".equalsIgnoreCase(whenToTakeAScreenshot)) {
            return false;
        }
        return isValidationAction(actionName);
    }

    private boolean shouldCaptureAnimatedGifFrame(String actionName) {
        return Properties.visuals.createAnimatedGif()
                && (AnimatedGifManager.DETAILED_GIF || AnimatedGifManager.LIGHTWEIGHT_GIF_PATTERN.matcher(actionName.toLowerCase()).matches());
    }

    private boolean isValidationAction(String actionName) {
        return VALIDATION_ACTION_PATTERN.matcher(actionName.toLowerCase()).matches();
    }

    /**
     * Captures the current viewport screenshot.
     *
     * @param driver the active WebDriver instance
     * @return encoded screenshot bytes for the current viewport
     */
    public byte[] takeViewportScreenshot(WebDriver driver) {
        return ScreenshotHelper.takeViewportScreenshot(driver, 6);
    }

    @SneakyThrows
    private byte[] takeFullPageScreenshot(WebDriver driver) {
        if (!Properties.testNG.parallel().equals("NONE")) {
            //in case of parallel execution, force regular screenshots
            return takeViewportScreenshot(driver);
        } else if (!Properties.visuals.screenshotParamsSkippedElementsFromScreenshot().isEmpty()) {
            List<WebElement> skippedElementsList = new ArrayList<>();
            String[] skippedElementLocators = Properties.visuals.screenshotParamsSkippedElementsFromScreenshot().split(";");
            for (String locator : skippedElementLocators) {
                WebElement skippedElement = findUniqueElementIgnoringVisibility(driver, By.xpath(locator));
                if (skippedElement != null) {
                    skippedElementsList.add(skippedElement);
                }
            }
            WebElement[] skippedElementsArray = new WebElement[skippedElementsList.size()];
            skippedElementsArray = skippedElementsList.toArray(skippedElementsArray);
            return ScreenshotHelper.makeFullScreenshot(driver, skippedElementsArray);
        } else {
            return ScreenshotHelper.makeFullScreenshot(driver);
        }
    }

    public byte[] takeElementScreenshot(WebDriver driver, By targetElementLocator) {
        return takeElementScreenshot(driver, targetElementLocator, false);
    }

    private byte[] takeElementScreenshot(WebDriver driver, By targetElementLocator, Boolean
            returnRegularScreenshotInCaseOfFailure) {
        try {
            WebElement targetElement = findUniqueElementIgnoringVisibility(driver, targetElementLocator);
            if (targetElement != null) {
                return SecretScreenMask.maskedElement(driver, () -> targetElement.getScreenshotAs(OutputType.BYTES));
            } else {
                if (returnRegularScreenshotInCaseOfFailure) {
                    return this.takeViewportScreenshot(driver);
                } else {
                    return new byte[]{};
                }
            }
        } catch (Exception e) {
            ReportManagerHelper.logDiscrete(e);
            if (returnRegularScreenshotInCaseOfFailure) {
                return this.takeViewportScreenshot(driver);
            } else {
                return new byte[]{};
            }
        }
    }

    private WebElement findUniqueElementIgnoringVisibility(WebDriver driver, By targetElementLocator) {
        if (targetElementLocator == null) {
            return null;
        }
        List<Object> elementInformation = findMatchingElements(driver, targetElementLocator);
        if (Integer.parseInt(elementInformation.getFirst().toString()) == 1) {
            return (WebElement) elementInformation.get(1);
        }
        return null;
    }

    private List<Object> internalCaptureScreenShot(WebDriver driver, By elementLocator, String actionName, boolean shouldAttachScreenshot, boolean shouldCaptureAnimatedGifFrame, boolean isPass) {
        long profilerStart = (shouldAttachScreenshot || shouldCaptureAnimatedGifFrame) && FlakeProfiler.isEnabled()
                ? System.nanoTime()
                : 0L;
        if (shouldAttachScreenshot || shouldCaptureAnimatedGifFrame) {
            try {
                byte[] src = internalCaptureScreenshot(driver, elementLocator, isPass);
                if (shouldAttachScreenshot) {
                    return prepareImageForReport(src, actionName);
                }
            } finally {
                if (profilerStart != 0L) {
                    FlakeProfiler.recordEvidenceCapture("screenshot", actionName,
                            TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerStart));
                }
            }
        }
        return new ArrayList<>();
    }

    public byte[] internalCaptureScreenshot(WebDriver driver, By elementLocator, boolean isPass) {
        if ("JavaScript".equals(Properties.visuals.screenshotParamsHighlightMethod())) {
            return takeJavaScriptHighlightedScreenshot(driver, elementLocator, isPass);
        } else {
            return takeAIHighlightedScreenshot(driver, elementLocator, isPass);
        }
    }

    private byte[] takeAIHighlightedScreenshot(WebDriver driver, By elementLocator, boolean isPass) {
        Rectangle elementLocation = resolveHighlightElementLocation(driver, elementLocator, isPass);
        byte[] src;
        try {
            src = takeScreenshot(driver, elementLocator);
        } catch (WebDriverException e) {
            // we genuinely failed to capture a screenshot — nothing to report
            ReportManagerHelper.logDiscrete(e);
            return new byte[0];
        }
        if (elementLocation != null) {
            src = applyBestEffortAIHighlight(driver, src, elementLocation, isPass);
        }
        AnimatedGifManager.startOrAppendToAnimatedGif(src);
        return src;
    }

    @Nullable
    private Rectangle resolveHighlightElementLocation(WebDriver driver, By elementLocator, boolean isPass) {
        if ((!Boolean.TRUE.equals(Properties.visuals.screenshotParamsHighlightElements()) && isPass)
                || elementLocator == null) {
            return null;
        }
        var elementInformation = ElementInformation.fromList(
                identifyUniqueElement(driver, elementLocator));
        int elementCount = elementInformation.getNumberOfFoundElements();
        boolean isRelativeLocator = elementLocator instanceof RelativeLocator.RelativeBy;
        if ((!isRelativeLocator && elementCount == 1) || (isRelativeLocator && elementCount >= 1)) {
            return elementInformation.getElementRect();
        }
        return null;
    }

    private static byte[] applyBestEffortAIHighlight(WebDriver driver, byte[] src, Rectangle elementLocation, boolean isPass) {
        // Highlighting is best-effort: failures or empty outputs must never discard the captured screenshot.
        try {
            Color color = isPass ? new Color(67, 176, 42) : new Color(255, 0, 0);
            Dimension windowSize = safeWindowSize(driver);
            byte[] highlighted = windowSize != null
                    ? ImageProcessingActions.highlightElementInScreenshot(src, elementLocation, color, windowSize)
                    : ImageProcessingActions.highlightElementInScreenshot(src, elementLocation, color);
            if (highlighted != null && highlighted.length > 0) {
                return highlighted;
            }
        } catch (Exception highlightFailure) {
            ReportManagerHelper.logDiscrete(highlightFailure);
        }
        return src;
    }

    @Nullable
    private static Dimension safeWindowSize(WebDriver driver) {
        try {
            var manage = driver == null ? null : driver.manage();
            var window = manage == null ? null : manage.window();
            return window == null ? null : window.getSize();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private byte[] takeJavaScriptHighlightedScreenshot(WebDriver driver, By elementLocator, boolean isPass) {
        String regularElementStyle = "";
        JavascriptExecutor js = null;
        WebElement element = null;
        // get & highlight Element
        if ((Boolean.TRUE.equals(Properties.visuals.screenshotParamsHighlightElements()) || !isPass) && elementLocator != null) {
            var elementInformation = ElementInformation.fromList(identifyUniqueElement(driver, elementLocator));
            int elementCount = elementInformation.getNumberOfFoundElements();
            boolean isRelativeLocator = elementLocator instanceof RelativeLocator.RelativeBy;
            if ((!isRelativeLocator && elementCount == 1) || (isRelativeLocator && elementCount >= 1)) {
                //getElement
                element = elementInformation.getFirstElement();
                //highlightElement
                js = (JavascriptExecutor) driver;
                regularElementStyle = highlightElementAndReturnDefaultStyle(driver, element, js,
                        setHighlightedElementStyle(isPass));
            }
        }
        try {
            byte[] src = takeScreenshot(driver, elementLocator);
            //append highlighted element to GIF
            AnimatedGifManager.startOrAppendToAnimatedGif(src);
            //resetElementStyle
            if (Properties.visuals.screenshotParamsHighlightMethod().equals("JavaScript") && js != null) {
                js.executeScript("arguments[0].setAttribute('style', arguments[1]);", element, regularElementStyle);
            }
            return src;
        } catch (WebDriverException e) {
            // in case we failed to take a screenshot
            ReportManagerHelper.logDiscrete(e);
        }
        //return an empty byteArray if no screenshot was needed or if we failed to take it
        return new byte[0];
    }

    private String highlightElementAndReturnDefaultStyle(WebDriver driver, WebElement element, JavascriptExecutor js,
                                                         String highlightedElementStyle) {
        String regularElementStyle = element.getDomProperty("style");
        if (regularElementStyle != null && !regularElementStyle.isEmpty()) {
            js.executeScript("arguments[0].style.cssText = arguments[1];", element,
                    regularElementStyle + highlightedElementStyle);
        } else {
            js.executeScript("arguments[0].setAttribute('style', arguments[1]);", element, highlightedElementStyle);
        }

        try {
            JavaScriptWaitManager.waitForLazyLoading(driver);
        } catch (Exception e) {
            ReportManagerHelper.logDiscrete(e);
        }
        return regularElementStyle;
    }

    private String setHighlightedElementStyle(boolean isPass) {
        String background;
        String backgroundColor;

        if (isPass) {
            background = "#46aad2";
            backgroundColor = "#A5D2A5";
        } else {
            background = "#FF0000";
            backgroundColor = "#FF0000";
        }
        return "outline-offset:-3px !important; outline:3px solid #808080 !important; background:" + background
                + " !important; background-color:" + backgroundColor
                + " !important; color:#000000 !important; -webkit-transition: none !important; -moz-transition: none !important; -o-transition: none !important; transition: none !important;";

    }
}
