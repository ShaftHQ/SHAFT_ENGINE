package com.shaft.gui.element;

import com.google.common.collect.ImmutableList;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.gui.element.internal.ElementActionsHelper;
import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageTarget;
import com.shaft.gui.internal.image.ImageCoordinateMapper;
import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.internal.ocr.OcrProcessingActions;
import com.shaft.gui.ocr.OcrRectangle;
import com.shaft.gui.ocr.OcrTarget;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.ReportManager;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.Setting;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.UnsupportedCommandException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Interactive;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;

import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.time.Duration;
import java.util.Arrays;
import java.util.Base64;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import java.util.function.Supplier;

/**
 * Package-private image and OCR swipe-search helpers extracted from {@link TouchActions}.
 */
final class TouchActionsVisualHelper {

    private TouchActionsVisualHelper() {
    }

    static boolean swipeImageOrTextIntoView(DriverFactoryHelper driverFactoryHelper,
                                            ElementActionsHelper elementActionsHelper,
                                            TouchActionsScrollHelper.SwipeBridge bridge,
                                            Supplier<Boolean> appiumImagesReader,
                                            Consumer<Boolean> appiumImagesWriter,
                                            By scrollableElementLocator,
                                            ImageTarget imageTarget,
                                            OcrTarget ocrTarget,
                                            String direction) {
        ImageSearchCursor cursor = new ImageSearchCursor(direction, ocrTarget != null);
        for (int attempt = 0; attempt < cursor.maxAttempts; attempt++) {
            if (imageSearchFound(driverFactoryHelper, elementActionsHelper,
                    appiumImagesReader, appiumImagesWriter, scrollableElementLocator, imageTarget, ocrTarget, direction, cursor)) {
                return true;
            }
            if (advanceImageSearch(driverFactoryHelper, elementActionsHelper, bridge,
                    scrollableElementLocator, imageTarget, ocrTarget, cursor)) {
                break;
            }
        }
        throw new IllegalStateException(imageSearchMiss(cursor.lastOcrMiss));
    }

    private static boolean imageSearchFound(DriverFactoryHelper driverFactoryHelper,
                                            ElementActionsHelper elementActionsHelper,
                                            Supplier<Boolean> appiumImagesReader,
                                            Consumer<Boolean> appiumImagesWriter,
                                            By scrollableElementLocator,
                                            ImageTarget imageTarget,
                                            OcrTarget ocrTarget,
                                            String direction,
                                            ImageSearchCursor cursor) {
        ContainerSearchFrame frame = captureSwipeSearchFrame(driverFactoryHelper, elementActionsHelper, scrollableElementLocator);
        cursor.remember(driverFactoryHelper, elementActionsHelper, frame, scrollableElementLocator);
        if (imageTarget != null) {
            return imageTargetInFrame(driverFactoryHelper, elementActionsHelper,
                    appiumImagesReader, appiumImagesWriter, frame, scrollableElementLocator, imageTarget);
        }
        return ocrTargetInFrame(driverFactoryHelper, elementActionsHelper, frame, scrollableElementLocator, ocrTarget, direction, cursor);
    }

    private static boolean imageTargetInFrame(DriverFactoryHelper driverFactoryHelper,
                                              ElementActionsHelper elementActionsHelper,
                                              Supplier<Boolean> appiumImagesReader,
                                              Consumer<Boolean> appiumImagesWriter,
                                              ContainerSearchFrame frame,
                                              By scrollableElementLocator,
                                              ImageTarget imageTarget) {
        byte[] screenshot = frame.screenshot();
        ImageTarget effective = frame.containerLocal()
                ? imageTarget
                : constrainToContainer(driverFactoryHelper, elementActionsHelper, imageTarget, scrollableElementLocator, screenshot);
        if (ImageProcessingActions.isUniqueImageTargetInView(effective, screenshot)) {
            return true;
        }
        return !frame.containerLocal()
                && findUsingAppiumImages(driverFactoryHelper, appiumImagesReader, appiumImagesWriter, effective).isPresent();
    }

    private static boolean ocrTargetInFrame(DriverFactoryHelper driverFactoryHelper,
                                            ElementActionsHelper elementActionsHelper,
                                            ContainerSearchFrame frame,
                                            By scrollableElementLocator,
                                            OcrTarget ocrTarget,
                                            String direction,
                                            ImageSearchCursor cursor) {
        byte[] screenshot = frame.screenshot();
        OcrTarget effective = frame.containerLocal()
                ? ocrTarget
                : constrainToContainer(driverFactoryHelper, elementActionsHelper, ocrTarget, scrollableElementLocator, screenshot);
        cursor.lastOcrMiss = ocrFindMiss(effective, screenshot, direction);
        if (cursor.lastOcrMiss != null) {
            return false;
        }
        if (displayedExactText(driverFactoryHelper, ocrTarget.expectedText())) {
            return true;
        }
        cursor.lastOcrMiss = "OCR matched \"" + ocrTarget.expectedText()
                + "\" but no displayed element has that exact text.";
        return false;
    }

    private static boolean advanceImageSearch(DriverFactoryHelper driverFactoryHelper,
                                              ElementActionsHelper elementActionsHelper,
                                              TouchActionsScrollHelper.SwipeBridge bridge,
                                              By scrollableElementLocator,
                                              ImageTarget imageTarget,
                                              OcrTarget ocrTarget,
                                              ImageSearchCursor cursor) {
        if (cursor.noteStableFrame()) {
            return true;
        }
        boolean moved = TouchActionsScrollHelper.performImageScrollStep(driverFactoryHelper::getDriver, elementActionsHelper, bridge,
                scrollableElementLocator, cursor.activeDirection, cursor.firstAttempt);
        if (cursor.recordMotion(bridge, moved, imageTarget, ocrTarget)) {
            return true;
        }
        cursor.firstAttempt = false;
        return !ImageSearchCursor.pauseForViewport();
    }

    private static String imageSearchMiss(String lastOcrMiss) {
        String miss = "Target was not found before the view reached its scroll boundary.";
        if (lastOcrMiss != null && !lastOcrMiss.isBlank()) {
            miss += " " + lastOcrMiss;
        }
        return miss;
    }

    private static final class ImageSearchCursor {
        private int[] previousPixels;
        private int[] currentPixels;
        private int stableFrames;
        private String lastOcrMiss;
        private String activeDirection;
        private boolean movedEarlier;
        private boolean oppositeTried;
        private boolean firstAttempt = true;
        private final int maxAttempts;
        private final int maxStableFrames;

        private ImageSearchCursor(String direction, boolean ocr) {
            activeDirection = direction;
            maxAttempts = ocr ? 50 : 30;
            maxStableFrames = ocr ? 8 : 2;
        }

        private void remember(DriverFactoryHelper driverFactoryHelper, ElementActionsHelper elementActionsHelper,
                              ContainerSearchFrame frame, By scrollableElementLocator) {
            byte[] screenshot = frame.screenshot();
            currentPixels = frame.containerLocal()
                    ? screenshotPixels(screenshot)
                    : stablePixels(driverFactoryHelper, elementActionsHelper, screenshot, scrollableElementLocator);
        }

        private boolean noteStableFrame() {
            stableFrames = previousPixels != null && Arrays.equals(previousPixels, currentPixels) ? stableFrames + 1 : 0;
            if (stableFrames >= maxStableFrames) {
                return true;
            }
            previousPixels = currentPixels;
            return false;
        }

        private boolean recordMotion(TouchActionsScrollHelper.SwipeBridge bridge,
                                     boolean moved,
                                     ImageTarget imageTarget,
                                     OcrTarget ocrTarget) {
            String stop = bridge.classifyStop().classify(moved, movedEarlier, oppositeTried);
            if (moved) {
                movedEarlier = true;
            }
            if ("TRY_OPPOSITE".equals(stop)) {
                activeDirection = bridge.oppositeDirection().apply(activeDirection);
                oppositeTried = true;
                return false;
            }
            return !moved && imageTarget == null && (ocrTarget == null || lastOcrMiss == null);
        }

        private static boolean pauseForViewport() {
            try {
                Thread.sleep(1000);
                return true;
            } catch (InterruptedException interrupted) {
                Thread.currentThread().interrupt();
                return false;
            }
        }
    }

    private static ContainerSearchFrame captureSwipeSearchFrame(DriverFactoryHelper driverFactoryHelper,
                                                                ElementActionsHelper elementActionsHelper,
                                                                By scrollableElementLocator) {
        if (scrollableElementLocator != null) {
            try {
                Object identified = elementActionsHelper.identifyUniqueElement(
                        driverFactoryHelper.getDriver(), scrollableElementLocator).get(1);
                if (identified instanceof WebElement element) {
                    byte[] elementScreenshot = element.getScreenshotAs(OutputType.BYTES);
                    if (elementScreenshot != null && elementScreenshot.length > 0) {
                        return new ContainerSearchFrame(elementScreenshot, true);
                    }
                }
            } catch (RuntimeException ignored) {
                ReportManager.logDiscrete("Container element screenshot unavailable; using viewport for visual/OCR swipe search.");
            }
        }
        return new ContainerSearchFrame(
                new ScreenshotManager().takeViewportScreenshot(driverFactoryHelper.getDriver()), false);
    }

    private static int[] screenshotPixels(byte[] screenshotBytes) {
        try {
            BufferedImage screenshot = ImageIO.read(new ByteArrayInputStream(screenshotBytes));
            if (screenshot == null) {
                throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.");
            }
            return screenshot.getRGB(0, 0, screenshot.getWidth(), screenshot.getHeight(), null, 0, screenshot.getWidth());
        } catch (IOException exception) {
            throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.", exception);
        }
    }

    private record ContainerSearchFrame(byte[] screenshot, boolean containerLocal) {
    }

    @SuppressWarnings("unchecked")
    static List<Object> attemptToSwipeElementIntoViewByImage(DriverFactoryHelper driverFactoryHelper,
                                                             ElementActionsHelper elementActionsHelper,
                                                             TouchActionsScrollHelper.SwipeBridge bridge,
                                                             By scrollableElementLocator,
                                                             String targetElementImage,
                                                             String direction) {
        AtomicReference<List<Object>> visualIdentificationObjects = new AtomicReference<>(
                elementActionsHelper.findElementPresence(driverFactoryHelper.getDriver(), targetElementImage));
        AtomicBoolean isFirstAttempt = new AtomicBoolean(true);
        String[] activeDirection = {direction};
        boolean[] movedEarlier = {false};
        boolean[] oppositeTried = {false};
        try {
            new SynchronizationManager(driverFactoryHelper.getDriver()).fluentWait().until(f -> {
                List<Object> currentAttempt = elementActionsHelper.findElementPresence(
                        driverFactoryHelper.getDriver(), targetElementImage);
                visualIdentificationObjects.set(currentAttempt);
                List<Integer> coordinates = (List<Integer>) currentAttempt.get(2);
                if (!Collections.emptyList().equals(coordinates)) {
                    ReportManager.logDiscrete("Element found on screen.");
                    return true;
                }
                boolean moved = TouchActionsScrollHelper.performImageScrollStep(driverFactoryHelper::getDriver, elementActionsHelper,
                        bridge, scrollableElementLocator, activeDirection[0], isFirstAttempt.getAndSet(false));
                return evaluateLegacyImageScrollStop(bridge, moved, activeDirection, movedEarlier, oppositeTried);
            });
        } catch (TimeoutException timeoutException) {
            ReportManager.logDiscrete(timeoutException.getMessage());
        }
        return visualIdentificationObjects.get();
    }

    private static boolean evaluateLegacyImageScrollStop(TouchActionsScrollHelper.SwipeBridge bridge,
                                                         boolean moved,
                                                         String[] activeDirection,
                                                         boolean[] movedEarlier,
                                                         boolean[] oppositeTried) {
        String stop = bridge.classifyStop().classify(moved, movedEarlier[0], oppositeTried[0]);
        if (moved) {
            movedEarlier[0] = true;
        }
        if ("TRY_OPPOSITE".equals(stop)) {
            activeDirection[0] = bridge.oppositeDirection().apply(activeDirection[0]);
            oppositeTried[0] = true;
            return false;
        }
        return !"CONTINUE".equals(stop);
    }

    static void performCoordinateTap(DriverFactoryHelper driverFactoryHelper, List<Integer> coordinates) {
        PointerInput.Kind pointerKind = driverFactoryHelper.getDriver() instanceof AppiumDriver
                ? PointerInput.Kind.TOUCH
                : PointerInput.Kind.MOUSE;
        PointerInput input = new PointerInput(pointerKind, pointerKind == PointerInput.Kind.TOUCH ? "finger1" : "mouse1");
        Sequence tap = new Sequence(input, 0);
        tap.addAction(input.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), coordinates.get(0), coordinates.get(1)));
        tap.addAction(input.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        tap.addAction(new Pause(input, Duration.ofMillis(200)));
        tap.addAction(input.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        ((Interactive) driverFactoryHelper.getDriver()).perform(ImmutableList.of(tap));
    }

    static Optional<ImageMatch> findLocalImage(DriverFactoryHelper driverFactoryHelper, ImageTarget target, byte[] screenshot) {
        try {
            return ImageProcessingActions.findImageWithinCurrentPage(target, screenshot);
        } catch (IllegalStateException missingProvider) {
            if (!(driverFactoryHelper.getDriver() instanceof AppiumDriver)
                    || missingProvider.getMessage() == null
                    || !missingProvider.getMessage().startsWith("Optional visual processing requires")) {
                throw missingProvider;
            }
            ReportManager.logDiscrete("Local visual provider unavailable; attempting Appium Images.");
            return Optional.empty();
        }
    }

    static List<Integer> mapImageCoordinates(DriverFactoryHelper driverFactoryHelper, ImageMatch match, byte[] screenshot) {
        try {
            BufferedImage image = ImageIO.read(new ByteArrayInputStream(screenshot));
            if (image == null) {
                throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.");
            }
            Dimension viewport = imageViewportSize(driverFactoryHelper, image);
            int[] point = ImageCoordinateMapper.toPointerCenter(match, image.getWidth(), image.getHeight(),
                    viewport.getWidth(), viewport.getHeight());
            return List.of(point[0], point[1]);
        } catch (IOException exception) {
            throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.", exception);
        }
    }

    static Optional<WebElement> findUsingAppiumImages(DriverFactoryHelper driverFactoryHelper,
                                                      Supplier<Boolean> appiumImagesReader,
                                                      Consumer<Boolean> appiumImagesWriter,
                                                      ImageTarget target) {
        if (!(driverFactoryHelper.getDriver() instanceof AppiumDriver appiumDriver)) {
            return Optional.empty();
        }
        if (Boolean.FALSE.equals(appiumImagesReader.get())) {
            return Optional.empty();
        }
        if (target.searchRegion().isPresent()
                || target.matchingMode() != com.shaft.gui.image.ImageMatchingMode.AUTO) {
            return Optional.empty();
        }
        return queryAppiumImages(appiumDriver, appiumImagesWriter, target);
    }

    private static Optional<WebElement> queryAppiumImages(AppiumDriver appiumDriver,
                                                          Consumer<Boolean> appiumImagesWriter,
                                                          ImageTarget target) {
        try {
            String encodedTarget = Base64.getEncoder().encodeToString(target.imageBytes());
            double threshold = target.minimumConfidence().orElse(Properties.visuals.visualMatchingThreshold());
            List<WebElement> matches = findAppiumImageElements(appiumDriver, encodedTarget, threshold);
            appiumImagesWriter.accept(true);
            return selectAppiumImageMatch(target, matches);
        } catch (UnsupportedCommandException unsupportedImagesCapability) {
            appiumImagesWriter.accept(false);
            ReportManager.logDiscrete("Appium Images fallback is not available for this session.");
            return Optional.empty();
        }
    }

    private static List<WebElement> findAppiumImageElements(AppiumDriver appiumDriver, String encodedTarget, double threshold) {
        synchronized (appiumDriver) {
            Object previousThreshold = appiumDriver.getSettings().getOrDefault(Setting.IMAGE_MATCH_THRESHOLD.toString(), 0.4);
            try {
                appiumDriver.setSetting(Setting.IMAGE_MATCH_THRESHOLD, threshold);
                return appiumDriver.findElements(AppiumBy.image(encodedTarget));
            } finally {
                appiumDriver.setSetting(Setting.IMAGE_MATCH_THRESHOLD, previousThreshold);
            }
        }
    }

    private static Optional<WebElement> selectAppiumImageMatch(ImageTarget target, List<WebElement> matches) {
        if (target.occurrence().isPresent()) {
            int occurrence = target.occurrence().getAsInt();
            return occurrence < matches.size() ? Optional.of(matches.get(occurrence)) : Optional.empty();
        }
        if (matches.size() > 1) {
            throw new IllegalStateException("Appium Images target is ambiguous: " + matches.size()
                    + " elements matched. Select an occurrence.");
        }
        return matches.stream().findFirst();
    }

    private static Dimension imageViewportSize(DriverFactoryHelper driverFactoryHelper, BufferedImage screenshot) {
        if (driverFactoryHelper.getDriver() instanceof AppiumDriver) {
            try {
                Dimension window = driverFactoryHelper.getDriver().manage().window().getSize();
                if (window != null && window.getWidth() > 0 && window.getHeight() > 0) {
                    return window;
                }
            } catch (RuntimeException ignored) {
                return new Dimension(screenshot.getWidth(), screenshot.getHeight());
            }
            return new Dimension(screenshot.getWidth(), screenshot.getHeight());
        }
        if (driverFactoryHelper.getDriver() instanceof JavascriptExecutor javascriptExecutor) {
            Object dimensions = javascriptExecutor.executeScript("return [window.innerWidth, window.innerHeight];");
            if (dimensions instanceof List<?> values && values.size() == 2
                    && values.get(0) instanceof Number width && values.get(1) instanceof Number height
                    && width.intValue() > 0 && height.intValue() > 0) {
                return new Dimension(width.intValue(), height.intValue());
            }
        }
        return driverFactoryHelper.getDriver().manage().window().getSize();
    }

    private static ImageTarget constrainToContainer(DriverFactoryHelper driverFactoryHelper,
                                                    ElementActionsHelper elementActionsHelper,
                                                    ImageTarget target,
                                                    By container,
                                                    byte[] screenshot) {
        if (container == null) {
            return target;
        }
        ImageRectanglePixels pixels = containerPixels(driverFactoryHelper, elementActionsHelper, container, screenshot);
        com.shaft.gui.image.ImageRectangle containerRegion = new com.shaft.gui.image.ImageRectangle(
                pixels.x(), pixels.y(), pixels.width(), pixels.height());
        com.shaft.gui.image.ImageRectangle intersection = target.searchRegion()
                .map(region -> intersect(region, containerRegion)).orElse(containerRegion);
        return target.within(intersection);
    }

    private static OcrTarget constrainToContainer(DriverFactoryHelper driverFactoryHelper,
                                                  ElementActionsHelper elementActionsHelper,
                                                  OcrTarget target,
                                                  By container,
                                                  byte[] screenshot) {
        if (container == null) {
            return target;
        }
        ImageRectanglePixels pixels = containerPixels(driverFactoryHelper, elementActionsHelper, container, screenshot);
        OcrRectangle containerRegion = new OcrRectangle(pixels.x(), pixels.y(), pixels.width(), pixels.height());
        OcrRectangle configured = target.options().region();
        return target.within(configured == null ? containerRegion : intersect(configured, containerRegion));
    }

    private static com.shaft.gui.image.ImageRectangle intersect(com.shaft.gui.image.ImageRectangle first,
                                                                com.shaft.gui.image.ImageRectangle second) {
        int x = Math.max(first.x(), second.x());
        int y = Math.max(first.y(), second.y());
        int right = Math.min(first.x() + first.width(), second.x() + second.width());
        int bottom = Math.min(first.y() + first.height(), second.y() + second.height());
        if (right <= x || bottom <= y) {
            throw new IllegalArgumentException("Image target region does not intersect the scroll container.");
        }
        return new com.shaft.gui.image.ImageRectangle(x, y, right - x, bottom - y);
    }

    private static OcrRectangle intersect(OcrRectangle first, OcrRectangle second) {
        int x = Math.max(first.x(), second.x());
        int y = Math.max(first.y(), second.y());
        int right = Math.min(first.right(), second.right());
        int bottom = Math.min(first.bottom(), second.bottom());
        if (right <= x || bottom <= y) {
            throw new IllegalArgumentException("OCR target region does not intersect the scroll container.");
        }
        return new OcrRectangle(x, y, right - x, bottom - y);
    }

    private static int[] stablePixels(DriverFactoryHelper driverFactoryHelper,
                                      ElementActionsHelper elementActionsHelper,
                                      byte[] screenshotBytes,
                                      By container) {
        try {
            BufferedImage screenshot = ImageIO.read(new ByteArrayInputStream(screenshotBytes));
            if (screenshot == null) {
                throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.");
            }
            if (container == null) {
                return screenshot.getRGB(0, 0, screenshot.getWidth(), screenshot.getHeight(), null, 0, screenshot.getWidth());
            }
            ImageRectanglePixels pixels = containerPixels(driverFactoryHelper, elementActionsHelper, container, screenshotBytes);
            int x = Math.max(0, Math.min(screenshot.getWidth() - 1, pixels.x()));
            int y = Math.max(0, Math.min(screenshot.getHeight() - 1, pixels.y()));
            int width = Math.min(pixels.width(), screenshot.getWidth() - x);
            int height = Math.min(pixels.height(), screenshot.getHeight() - y);
            return screenshot.getRGB(x, y, width, height, null, 0, width);
        } catch (IOException exception) {
            throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.", exception);
        }
    }

    private static ImageRectanglePixels containerPixels(DriverFactoryHelper driverFactoryHelper,
                                                        ElementActionsHelper elementActionsHelper,
                                                        By container,
                                                        byte[] screenshotBytes) {
        try {
            BufferedImage screenshot = ImageIO.read(new ByteArrayInputStream(screenshotBytes));
            Rectangle rectangle = ((WebElement) elementActionsHelper.identifyUniqueElement(
                    driverFactoryHelper.getDriver(), container).get(1)).getRect();
            Dimension viewport = imageViewportSize(driverFactoryHelper, screenshot);
            double xScale = (double) screenshot.getWidth() / viewport.getWidth();
            double yScale = (double) screenshot.getHeight() / viewport.getHeight();
            return new ImageRectanglePixels((int) Math.round(rectangle.getX() * xScale),
                    (int) Math.round(rectangle.getY() * yScale),
                    Math.max(1, (int) Math.round(rectangle.getWidth() * xScale)),
                    Math.max(1, (int) Math.round(rectangle.getHeight() * yScale)));
        } catch (IOException exception) {
            throw new IllegalArgumentException("WebDriver returned an unreadable screenshot.", exception);
        }
    }

    private record ImageRectanglePixels(int x, int y, int width, int height) {
    }

    static boolean displayedExactText(DriverFactoryHelper driverFactoryHelper, String text) {
        if (text == null || text.isBlank()) {
            return false;
        }
        String escaped = text.replace("\\", "\\\\").replace("'", "\\'");
        try {
            for (WebElement element : driverFactoryHelper.getDriver().findElements(
                    By.xpath("//*[@text='" + escaped + "' or @content-desc='" + escaped + "']"))) {
                if (isElementDisplayed(element)) {
                    return true;
                }
            }
        } catch (RuntimeException ignored) {
            return false;
        }
        return false;
    }

    private static boolean isElementDisplayed(WebElement element) {
        try {
            return element.isDisplayed();
        } catch (RuntimeException ignored) {
            return false;
        }
    }

    private static String ocrFindMiss(OcrTarget target, byte[] screenshot, String direction) {
        try {
            var match = OcrProcessingActions.find(screenshot, target);
            if (ocrMatchClippedAtIncomingEdge(match, screenshot, direction)) {
                return "OCR match clipped at incoming edge: " + match;
            }
            return null;
        } catch (IllegalStateException noMatch) {
            if (noMatch.getMessage() != null && (noMatch.getMessage().startsWith("No OCR match")
                    || noMatch.getMessage().contains("OCR occurrence"))) {
                return noMatch.getMessage();
            }
            throw noMatch;
        }
    }

    private static boolean ocrMatchClippedAtIncomingEdge(com.shaft.gui.ocr.OcrMatch match,
                                                         byte[] screenshot,
                                                         String direction) {
        if (match == null || direction == null || screenshot == null || screenshot.length == 0) {
            return false;
        }
        try {
            BufferedImage image = ImageIO.read(new ByteArrayInputStream(screenshot));
            if (image == null) {
                return false;
            }
            var bounds = match.bounds();
            return switch (direction) {
                case "LEFT" -> bounds.right() >= image.getWidth();
                case "RIGHT" -> bounds.x() <= 0;
                case "UP" -> bounds.bottom() >= image.getHeight();
                case "DOWN" -> bounds.y() <= 0;
                default -> false;
            };
        } catch (IOException ignored) {
            return false;
        }
    }
}
