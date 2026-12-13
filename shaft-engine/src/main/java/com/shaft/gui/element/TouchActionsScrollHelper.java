package com.shaft.gui.element;

import com.google.common.collect.ImmutableMap;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.gui.element.internal.AndroidNestedScroll;
import com.shaft.gui.element.internal.ElementActionsHelper;
import com.shaft.gui.internal.healing.HealingManager;
import com.shaft.gui.internal.healing.HealingResolution;
import com.shaft.tools.io.ReportManager;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.flutter.FlutterIntegrationTestDriver;
import io.appium.java_client.flutter.commands.ScrollParameter;
import io.appium.java_client.ios.IOSDriver;
import io.appium.java_client.remote.AppiumWebElement;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Point;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.UnsupportedCommandException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Actions;
import org.openqa.selenium.interactions.Interactive;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;
import org.openqa.selenium.interactions.WheelInput;
import org.openqa.selenium.remote.RemoteWebElement;

import javax.annotation.Nullable;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.BiFunction;
import java.util.function.Supplier;
import java.util.function.UnaryOperator;

import static java.util.Arrays.asList;

/**
 * Package-private W3C/Android/iOS/Flutter scroll and pinch gesture helpers extracted from TouchActions.
 */
final class TouchActionsScrollHelper {

    @FunctionalInterface
    interface NullContainerBoxFn {
        int[] compute(String direction, int width, int height);
    }

    @FunctionalInterface
    interface MotionClassifierFn {
        String classify(boolean moved, boolean movedEarlier, boolean oppositeTried);
    }

    @FunctionalInterface
    interface PickTallestFn {
        @Nullable
        WebElement pick(List<WebElement> candidates, int screenWidth, int screenHeight);
    }

    record SwipeBridge(
            NullContainerBoxFn nullContainerBox,
            UnaryOperator<String> oppositeDirection,
            BiFunction<String, Rectangle, Map<String, Object>> iosDragParameters,
            By iosScrollViewLocator,
            double iosDragDurationSeconds,
            PickTallestFn pickTallestIosScrollView,
            MotionClassifierFn classifyStop,
            MotionClassifierFn classifyStep
    ) {
    }

    private TouchActionsScrollHelper() {
    }

    static boolean performImageScrollStep(Supplier<WebDriver> driverSupplier,
                                          ElementActionsHelper elementActionsHelper,
                                          SwipeBridge bridge,
                                          By scrollableElementLocator,
                                          String direction,
                                          boolean isFirstAttempt) {
        if (driverSupplier.get() instanceof AppiumDriver) {
            return performW3cCompliantScroll(driverSupplier,
                    prepareParameters(driverSupplier, elementActionsHelper, bridge, direction, scrollableElementLocator, null),
                    isFirstAttempt);
        }
        int[] delta = scrollDelta(driverSupplier.get().manage().window().getSize(), direction);
        if (driverSupplier.get() instanceof JavascriptExecutor javascriptExecutor) {
            Boolean jsMoved = scrollWebContainerViaJs(driverSupplier, elementActionsHelper,
                    javascriptExecutor, scrollableElementLocator, delta[0], delta[1]);
            if (jsMoved != null) {
                return jsMoved;
            }
        }
        return scrollWebViaWheelInput(driverSupplier, elementActionsHelper, scrollableElementLocator, delta[0], delta[1]);
    }

    private static int[] scrollDelta(Dimension screenSize, String direction) {
        return switch (direction) {
            case "DOWN" -> new int[]{0, screenSize.getHeight()};
            case "UP" -> new int[]{0, -screenSize.getHeight()};
            case "RIGHT" -> new int[]{screenSize.getWidth(), 0};
            case "LEFT" -> new int[]{-screenSize.getWidth(), 0};
            default -> new int[]{0, 0};
        };
    }

    @Nullable
    private static Boolean scrollWebContainerViaJs(Supplier<WebDriver> driverSupplier,
                                                   ElementActionsHelper elementActionsHelper,
                                                   JavascriptExecutor javascriptExecutor,
                                                   By scrollableElementLocator,
                                                   int deltaX,
                                                   int deltaY) {
        Object scrollableElement = scrollableElementLocator == null
                ? null
                : elementActionsHelper.identifyUniqueElement(driverSupplier.get(), scrollableElementLocator).get(1);
        try {
            Object moved = javascriptExecutor.executeScript("""
                    const target = arguments[0] || document.scrollingElement || document.documentElement;
                    const beforeLeft = target.scrollLeft;
                    const beforeTop = target.scrollTop;
                    target.scrollBy(arguments[1], arguments[2]);
                    return target.scrollLeft !== beforeLeft || target.scrollTop !== beforeTop;
                    """, scrollableElement, deltaX, deltaY);
            return Boolean.TRUE.equals(moved);
        } catch (WebDriverException webDriverException) {
            ReportManager.logDiscrete(webDriverException.getMessage());
            return null;
        }
    }

    private static boolean scrollWebViaWheelInput(Supplier<WebDriver> driverSupplier,
                                                  ElementActionsHelper elementActionsHelper,
                                                  By scrollableElementLocator,
                                                  int deltaX,
                                                  int deltaY) {
        try {
            WheelInput.ScrollOrigin origin = scrollableElementLocator == null
                    ? WheelInput.ScrollOrigin.fromViewport()
                    : WheelInput.ScrollOrigin.fromElement((WebElement) elementActionsHelper
                            .identifyUniqueElement(driverSupplier.get(), scrollableElementLocator).get(1));
            new Actions(driverSupplier.get()).scrollFromOrigin(origin, deltaX, deltaY).perform();
            return true;
        } catch (WebDriverException webDriverException) {
            return false;
        }
    }

    static Map<Object, Object> prepareParameters(Supplier<WebDriver> driverSupplier,
                                                 ElementActionsHelper elementActionsHelper,
                                                 SwipeBridge bridge,
                                                 String direction,
                                                 @Nullable By scrollableElementLocator,
                                                 @Nullable By targetElementLocator) {
        logScrollParameters(direction, scrollableElementLocator, targetElementLocator);
        Dimension screenSize = driverSupplier.get().manage().window().getSize();
        var scrollParameters = new HashMap<>();
        if (driverSupplier.get() instanceof IOSDriver) {
            return prepareIosScrollParameters(driverSupplier, elementActionsHelper, direction, scrollableElementLocator);
        }
        if (scrollableElementLocator != null) {
            WebElement scrollableElement = (WebElement) elementActionsHelper.identifyUniqueElement(
                    driverSupplier.get(), scrollableElementLocator).get(1);
            return prepareAndroidElementScrollParameters(direction, scrollableElement);
        }
        int[] box = bridge.nullContainerBox().compute(direction, screenSize.getWidth(), screenSize.getHeight());
        scrollParameters.putAll(ImmutableMap.of(
                "width", box[2], "height", box[3],
                "left", box[0], "top", box[1],
                "percent", 0.8));
        scrollParameters.putAll(ImmutableMap.of("direction", direction.toLowerCase(Locale.ROOT)));
        return scrollParameters;
    }

    private static void logScrollParameters(String direction,
                                            @Nullable By scrollableElementLocator,
                                            @Nullable By targetElementLocator) {
        var logMessage = "Swiping to find Element using W3C Compliant Actions. SwipeDirection \"" + direction + "\"";
        if (targetElementLocator != null) {
            logMessage += ", TargetElementLocator \"" + targetElementLocator + "\"";
        }
        if (scrollableElementLocator != null) {
            logMessage += ", inside ScrollableElement \"" + scrollableElementLocator + "\"";
        }
        ReportManager.logDiscrete(logMessage + ".");
    }

    private static Map<Object, Object> prepareIosScrollParameters(Supplier<WebDriver> driverSupplier,
                                                                  ElementActionsHelper elementActionsHelper,
                                                                  String direction,
                                                                  @Nullable By scrollableElementLocator) {
        var scrollParameters = new HashMap<>();
        scrollParameters.put("direction", direction.toLowerCase(Locale.ROOT));
        if (scrollableElementLocator != null) {
            WebElement scrollableElement = (WebElement) elementActionsHelper.identifyUniqueElement(
                    driverSupplier.get(), scrollableElementLocator).get(1);
            String scrollableElementId = appiumElementId(scrollableElement);
            if (scrollableElementId == null) {
                throw new IllegalStateException("iOS container scrolling requires an Appium remote element.");
            }
            scrollParameters.put("elementId", scrollableElementId);
        }
        return scrollParameters;
    }

    static boolean performW3cCompliantScroll(Supplier<WebDriver> driverSupplier,
                                             Map<Object, Object> scrollParameters,
                                             boolean isFirstAttempt) {
        boolean canScrollMore = true;
        var driver = driverSupplier.get();
        if (driver instanceof AndroidDriver androidDriver) {
            var ret = androidDriver.executeScript("mobile: scrollGesture", scrollParameters);
            canScrollMore = ret == null || Boolean.parseBoolean(String.valueOf(ret));
        } else if (driver instanceof IOSDriver iosDriver) {
            var ret = iosDriver.executeScript("mobile: scroll", scrollParameters);
            canScrollMore = ret == null || (Boolean) ret;
        }
        if (isFirstAttempt && !canScrollMore && driver instanceof FlutterIntegrationTestDriver) {
            ReportManager.log("WARNING: scrolling reported no movement on the first attempt against a Flutter "
                    + "integration session. \"mobile: scrollGesture\"/\"mobile: scroll\" only reach native overlays, "
                    + "never the FlutterView itself; if you intended to scroll a Flutter widget, use "
                    + "swipeElementIntoView(scrollableElementLocator, flutterTargetElementLocator, swipeDirection) "
                    + "with an AppiumBy.FlutterBy target instead.", Level.WARN);
        }
        return canScrollMore;
    }

    static void swipeToEndOfViewInternal(Supplier<WebDriver> driverSupplier,
                                         ElementActionsHelper elementActionsHelper,
                                         SwipeBridge bridge,
                                         By scrollableElementLocator,
                                         String direction) {
        if (!(driverSupplier.get() instanceof AppiumDriver)) {
            throw new UnsupportedCommandException("swipeToEndOfView is supported only for Appium drivers.");
        }
        if (scrollableElementLocator instanceof AppiumBy.FlutterBy) {
            throw new UnsupportedCommandException("swipeToEndOfView has no scroll-to-end primitive for Flutter "
                    + "locators; use swipeElementIntoView(scrollableElementLocator, flutterTargetElementLocator, "
                    + "swipeDirection) with an AppiumBy.FlutterBy target instead.");
        }
        var scrollParameters = prepareParameters(driverSupplier, elementActionsHelper, bridge, direction, scrollableElementLocator, null);
        AtomicBoolean canScrollMore = new AtomicBoolean(true);
        AtomicBoolean isFirstAttempt = new AtomicBoolean(true);
        new SynchronizationManager(driverSupplier.get()).fluentWait().until(f -> {
            elementActionsHelper.takeScreenshot(driverSupplier.get(), null, "swipeToEndOfView", null, true);
            canScrollMore.set(performW3cCompliantScroll(driverSupplier, scrollParameters, isFirstAttempt.getAndSet(false)));
            return !canScrollMore.get();
        });
    }

    static boolean attemptW3cCompliantActionsScroll(Supplier<WebDriver> driverSupplier,
                                                    ElementActionsHelper elementActionsHelper,
                                                    SwipeBridge bridge,
                                                    String direction,
                                                    By scrollableElementLocator,
                                                    By targetElementLocator) {
        AtomicBoolean isFirstAttempt = new AtomicBoolean(true);
        String[] activeDirection = {direction};
        boolean[] movedEarlier = {false};
        boolean[] oppositeTried = {false};
        boolean[] windowDragPending = {false};
        WebElement[] recoveredScrollable = {null};
        try {
            new SynchronizationManager(driverSupplier.get()).fluentWait().until(f ->
                    w3cScrollIteration(driverSupplier, elementActionsHelper, bridge,
                            scrollableElementLocator, targetElementLocator, direction,
                            isFirstAttempt, activeDirection, movedEarlier, oppositeTried,
                            windowDragPending, recoveredScrollable));
        } catch (RuntimeException exception) {
            recoverWithHealingOrRethrow(driverSupplier, targetElementLocator, exception);
        }
        ReportManager.logDiscrete("Element found on screen.");
        return true;
    }

    private static boolean w3cScrollIteration(Supplier<WebDriver> driverSupplier,
                                              ElementActionsHelper elementActionsHelper,
                                              SwipeBridge bridge,
                                              By scrollableElementLocator,
                                              By targetElementLocator,
                                              String originalDirection,
                                              AtomicBoolean isFirstAttempt,
                                              String[] activeDirection,
                                              boolean[] movedEarlier,
                                              boolean[] oppositeTried,
                                              boolean[] windowDragPending,
                                              WebElement[] recoveredScrollable) {
        elementActionsHelper.takeScreenshot(driverSupplier.get(), null, "swipeElementIntoView", null, true);
        if (isTargetVisibleInViewport(driverSupplier, targetElementLocator)) {
            return true;
        }
        boolean moved = performSwipeIntoViewGesture(driverSupplier, elementActionsHelper, bridge,
                scrollableElementLocator, targetElementLocator, isFirstAttempt, activeDirection, windowDragPending, recoveredScrollable);
        if (isTargetVisibleInViewport(driverSupplier, targetElementLocator)) {
            return true;
        }
        String step = bridge.classifyStep().classify(moved, movedEarlier[0], oppositeTried[0]);
        movedEarlier[0] = moved || movedEarlier[0];
        return handleScrollStepOutcome(driverSupplier, bridge, step, scrollableElementLocator,
                targetElementLocator, originalDirection, activeDirection, movedEarlier, oppositeTried,
                isFirstAttempt, recoveredScrollable);
    }

    private static boolean handleScrollStepOutcome(Supplier<WebDriver> driverSupplier,
                                                   SwipeBridge bridge,
                                                   String step,
                                                   By scrollableElementLocator,
                                                   By targetElementLocator,
                                                   String originalDirection,
                                                   String[] activeDirection,
                                                   boolean[] movedEarlier,
                                                   boolean[] oppositeTried,
                                                   AtomicBoolean isFirstAttempt,
                                                   WebElement[] recoveredScrollable) {
        switch (step) {
            case "CONTINUE":
                return false;
            case "FLIP":
                activeDirection[0] = bridge.oppositeDirection().apply(activeDirection[0]);
                oppositeTried[0] = true;
                return false;
            case "FAIL_END":
                throw new IllegalStateException("Element not found after scrolling to the end of the page.");
            case "FAIL_NO_MOVEMENT":
                if (tryRecoverAndroidNestedScrollable(driverSupplier, scrollableElementLocator,
                        recoveredScrollable, activeDirection, movedEarlier, oppositeTried, isFirstAttempt, originalDirection)) {
                    return false;
                }
                throw new IllegalStateException(noMovementFailureMessage(driverSupplier, targetElementLocator));
            default:
                throw new IllegalStateException("Unsupported scroll step state: " + step);
        }
    }

    private static void recoverWithHealingOrRethrow(Supplier<WebDriver> driverSupplier,
                                                    By targetElementLocator,
                                                    RuntimeException exception) {
        HealingResolution resolution = targetElementLocator == null
                ? null
                : HealingManager.resolve(driverSupplier.get(), targetElementLocator,
                "SWIPE_ELEMENT_INTO_VIEW", true, null, null, null).orElse(null);
        if (resolution == null) {
            throw exception;
        }
        HealingManager.recordOutcome(driverSupplier.get(), resolution,
                targetElementLocator, "SWIPE_ELEMENT_INTO_VIEW", true, "");
    }

    private static boolean performSwipeIntoViewGesture(Supplier<WebDriver> driverSupplier,
                                                       ElementActionsHelper elementActionsHelper,
                                                       SwipeBridge bridge,
                                                       By scrollableElementLocator,
                                                       By targetElementLocator,
                                                       AtomicBoolean isFirstAttempt,
                                                       String[] activeDirection,
                                                       boolean[] windowDragPending,
                                                       WebElement[] recoveredScrollable) {
        if (driverSupplier.get() instanceof IOSDriver iosDriver) {
            return performIosSwipeIntoViewGesture(driverSupplier, elementActionsHelper, bridge, iosDriver,
                    scrollableElementLocator, targetElementLocator, isFirstAttempt, activeDirection,
                    windowDragPending, recoveredScrollable);
        }
        if (driverSupplier.get() instanceof AndroidDriver androidDriver) {
            return performAndroidSwipeIntoViewGesture(driverSupplier, elementActionsHelper, bridge, androidDriver,
                    scrollableElementLocator, targetElementLocator, isFirstAttempt, activeDirection, recoveredScrollable);
        }
        var scrollParameters = recoveredScrollable[0] != null
                ? prepareAndroidElementScrollParameters(activeDirection[0], recoveredScrollable[0])
                : prepareParameters(driverSupplier, elementActionsHelper, bridge,
                        activeDirection[0], scrollableElementLocator, targetElementLocator);
        return performW3cCompliantScroll(driverSupplier, scrollParameters, isFirstAttempt.getAndSet(false));
    }

    private static boolean performAndroidSwipeIntoViewGesture(Supplier<WebDriver> driverSupplier,
                                                              ElementActionsHelper elementActionsHelper,
                                                              SwipeBridge bridge,
                                                              AndroidDriver androidDriver,
                                                              By scrollableElementLocator,
                                                              By targetElementLocator,
                                                              AtomicBoolean isFirstAttempt,
                                                              String[] activeDirection,
                                                              WebElement[] recoveredScrollable) {
        if (!isFirstAttempt.get()) {
            String towardTarget = androidOffscreenDirection(androidDriver, targetElementLocator);
            if (towardTarget != null) {
                activeDirection[0] = towardTarget;
            }
        }
        String beforeSource = androidPageFingerprint(androidDriver);
        var scrollParameters = recoveredScrollable[0] != null
                ? prepareAndroidElementScrollParameters(activeDirection[0], recoveredScrollable[0])
                : prepareParameters(driverSupplier, elementActionsHelper, bridge,
                        activeDirection[0], scrollableElementLocator, targetElementLocator);
        boolean gestureMoved = performW3cCompliantScroll(driverSupplier, scrollParameters, isFirstAttempt.getAndSet(false));
        String afterSource = androidPageFingerprint(androidDriver);
        if (beforeSource == null || afterSource == null) {
            return gestureMoved;
        }
        if (AndroidNestedScroll.hasViewportMoved(beforeSource, afterSource, 80)) {
            return true;
        }
        boolean pointerMoved = performAndroidPointerDrag(
                androidDriver, activeDirection[0], scrollableElementLocator, recoveredScrollable, beforeSource);
        return pointerMoved || (gestureMoved
                && !"UP".equals(activeDirection[0])
                && !"DOWN".equals(activeDirection[0]));
    }

    private static boolean performAndroidPointerDrag(AndroidDriver androidDriver,
                                                     String direction,
                                                     By scrollableElementLocator,
                                                     WebElement[] recoveredScrollable,
                                                     @Nullable String beforeSource) {
        Rectangle bounds = resolveAndroidDragBounds(androidDriver, scrollableElementLocator, recoveredScrollable);
        if (bounds == null || bounds.getWidth() <= 0 || bounds.getHeight() <= 0) {
            return false;
        }
        int[] coords = computeAndroidDragCoordinates(bounds, direction);
        try {
            PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "shaft-android-scroll-finger");
            Sequence swipe = new Sequence(finger, 1);
            swipe.addAction(finger.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), coords[0], coords[1]));
            swipe.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
            swipe.addAction(finger.createPointerMove(Duration.ofMillis(380), PointerInput.Origin.viewport(), coords[2], coords[3]));
            swipe.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
            androidDriver.perform(List.of(swipe));
        } catch (RuntimeException ignored) {
            return false;
        }
        String afterDrag = androidPageFingerprint(androidDriver);
        return afterDrag != null && beforeSource != null
                && AndroidNestedScroll.hasViewportMoved(beforeSource, afterDrag, 80);
    }

    private static int[] computeAndroidDragCoordinates(Rectangle bounds, String direction) {
        if ("LEFT".equals(direction) || "RIGHT".equals(direction)) {
            int insetLeft = bounds.getX() + bounds.getWidth() * 15 / 100;
            int insetWidth = Math.max(bounds.getWidth() * 70 / 100, 1);
            int midY = bounds.getY() + Math.max(bounds.getHeight() / 2, 1);
            int startPct = "RIGHT".equals(direction) ? 80 : 20;
            int endPct = "RIGHT".equals(direction) ? 20 : 80;
            return new int[]{insetLeft + insetWidth * startPct / 100, midY, insetLeft + insetWidth * endPct / 100, midY};
        }
        int insetTop = bounds.getY() + bounds.getHeight() * 15 / 100;
        int insetHeight = Math.max(bounds.getHeight() * 70 / 100, 1);
        int midX = bounds.getX() + Math.max(bounds.getWidth() / 2, 1);
        int startPct = "DOWN".equals(direction) ? 80 : 20;
        int endPct = "DOWN".equals(direction) ? 20 : 80;
        return new int[]{midX, insetTop + insetHeight * startPct / 100, midX, insetTop + insetHeight * endPct / 100};
    }

    @Nullable
    private static Rectangle resolveAndroidDragBounds(AndroidDriver androidDriver,
                                                      By scrollableElementLocator,
                                                      WebElement[] recoveredScrollable) {
        Dimension window = safeWindowSize(androidDriver);
        WebElement container = selectAndroidDragContainer(androidDriver, scrollableElementLocator, recoveredScrollable, window);
        Rectangle containerRect = positiveElementRect(container);
        if (containerRect != null) {
            return containerRect;
        }
        return window == null ? null : new Rectangle(0, 0, window.getHeight(), window.getWidth());
    }

    @Nullable
    private static WebElement selectAndroidDragContainer(AndroidDriver androidDriver,
                                                         By scrollableElementLocator,
                                                         WebElement[] recoveredScrollable,
                                                         @Nullable Dimension window) {
        if (recoveredScrollable[0] != null) {
            return recoveredScrollable[0];
        }
        if (scrollableElementLocator != null) {
            List<WebElement> matches = ElementActionsHelper.safeFindElements(androidDriver, scrollableElementLocator);
            return (matches == null || matches.isEmpty()) ? null : matches.getFirst();
        }
        if (window != null) {
            List<WebElement> scrollables = ElementActionsHelper.safeFindElements(androidDriver, AndroidNestedScroll.SCROLLABLE);
            WebElement picked = AndroidNestedScroll.pickScrollable(scrollables, window.getWidth(), window.getHeight());
            if (picked != null) {
                recoveredScrollable[0] = picked;
                return picked;
            }
        }
        return null;
    }

    @Nullable
    private static Rectangle positiveElementRect(@Nullable WebElement element) {
        if (element == null) {
            return null;
        }
        try {
            Rectangle rect = element.getRect();
            return (rect != null && rect.getWidth() > 0 && rect.getHeight() > 0) ? rect : null;
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    @Nullable
    private static String androidOffscreenDirection(AndroidDriver androidDriver, By targetElementLocator) {
        if (targetElementLocator == null) {
            return null;
        }
        Dimension window = safeWindowSize(androidDriver);
        if (window == null) {
            return null;
        }
        Rectangle rect = firstAndroidTargetRect(androidDriver, targetElementLocator);
        if (rect == null) {
            return null;
        }
        if (rect.getY() < 0) {
            return "UP";
        }
        return (long) rect.getY() + rect.getHeight() > window.getHeight() ? "DOWN" : null;
    }

    @Nullable
    private static Rectangle firstAndroidTargetRect(AndroidDriver androidDriver, By targetElementLocator) {
        List<WebElement> matches = ElementActionsHelper.safeFindElements(androidDriver, targetElementLocator);
        return (matches == null || matches.isEmpty()) ? null : positiveElementRect(matches.getFirst());
    }

    @Nullable
    private static Dimension safeWindowSize(WebDriver driver) {
        try {
            WebDriver.Options manage = driver.manage();
            if (manage == null || manage.window() == null) {
                return null;
            }
            return manage.window().getSize();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    @Nullable
    private static String androidPageFingerprint(AndroidDriver androidDriver) {
        try {
            return androidDriver.getPageSource();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static boolean performIosSwipeIntoViewGesture(Supplier<WebDriver> driverSupplier,
                                                          ElementActionsHelper elementActionsHelper,
                                                          SwipeBridge bridge,
                                                          IOSDriver iosDriver,
                                                          By scrollableElementLocator,
                                                          By targetElementLocator,
                                                          AtomicBoolean isFirstAttempt,
                                                          String[] activeDirection,
                                                          boolean[] windowDragPending,
                                                          WebElement[] recoveredScrollable) {
        if (!isFirstAttempt.get()) {
            String towardTarget = iosOffscreenDirection(driverSupplier, targetElementLocator);
            if (towardTarget != null) {
                activeDirection[0] = towardTarget;
            }
        }
        Integer yBefore = iosTargetTop(driverSupplier, targetElementLocator);
        boolean windowDrag = windowDragPending[0];
        boolean moved = executeIosDragStep(driverSupplier, elementActionsHelper, bridge, iosDriver,
                scrollableElementLocator, targetElementLocator, activeDirection[0], windowDragPending, recoveredScrollable, windowDrag);
        isFirstAttempt.set(false);
        return evaluateIosVerticalProgress(driverSupplier, targetElementLocator,
                activeDirection[0], yBefore, windowDragPending, recoveredScrollable, windowDrag, moved);
    }

    private static boolean executeIosDragStep(Supplier<WebDriver> driverSupplier,
                                              ElementActionsHelper elementActionsHelper,
                                              SwipeBridge bridge,
                                              IOSDriver iosDriver,
                                              By scrollableElementLocator,
                                              By targetElementLocator,
                                              String direction,
                                              boolean[] windowDragPending,
                                              WebElement[] recoveredScrollable,
                                              boolean windowDrag) {
        if (windowDrag) {
            performIosWindowClampedDrag(driverSupplier, bridge, iosDriver, direction, targetElementLocator);
            windowDragPending[0] = false;
            return false;
        }
        return performIosSwipeIntoViewStep(driverSupplier, elementActionsHelper, bridge,
                direction, scrollableElementLocator, recoveredScrollable);
    }

    private static boolean evaluateIosVerticalProgress(Supplier<WebDriver> driverSupplier,
                                                       By targetElementLocator,
                                                       String direction,
                                                       Integer yBefore,
                                                       boolean[] windowDragPending,
                                                       WebElement[] recoveredScrollable,
                                                       boolean windowDrag,
                                                       boolean moved) {
        Integer yAfter = iosTargetTop(driverSupplier, targetElementLocator);
        if (yBefore != null && yAfter != null && !yBefore.equals(yAfter)) {
            return true;
        }
        if (("UP".equals(direction) || "DOWN".equals(direction))
                && yBefore != null && yBefore.equals(yAfter)
                && (windowDrag || recoveredScrollable[0] != null)) {
            if (!windowDrag) {
                windowDragPending[0] = true;
            }
            return false;
        }
        return moved;
    }

    private static boolean performIosSwipeIntoViewStep(Supplier<WebDriver> driverSupplier,
                                                       ElementActionsHelper elementActionsHelper,
                                                       SwipeBridge bridge,
                                                       String direction,
                                                       By scrollableElementLocator,
                                                       WebElement[] recoveredScrollable) {
        IOSDriver iosDriver = (IOSDriver) driverSupplier.get();
        WebElement container = resolveIosScrollContainer(elementActionsHelper, bridge, iosDriver,
                scrollableElementLocator, recoveredScrollable);
        if (container == null) {
            return performW3cCompliantScroll(driverSupplier,
                    prepareParameters(driverSupplier, elementActionsHelper, bridge, direction, scrollableElementLocator, null),
                    false);
        }
        return performIosDragFromTo(bridge, iosDriver, direction, container);
    }

    @Nullable
    private static WebElement resolveIosScrollContainer(ElementActionsHelper elementActionsHelper,
                                                        SwipeBridge bridge,
                                                        IOSDriver iosDriver,
                                                        @Nullable By scrollableElementLocator,
                                                        WebElement[] recoveredScrollable) {
        if (recoveredScrollable[0] != null) {
            return recoveredScrollable[0];
        }
        if (scrollableElementLocator != null) {
            WebElement identified = resolveExplicitIosContainer(elementActionsHelper, iosDriver, scrollableElementLocator);
            if (identified != null) {
                recoveredScrollable[0] = identified;
                return identified;
            }
        }
        Dimension screen = iosDriver.manage().window().getSize();
        List<WebElement> candidates = ElementActionsHelper.safeFindElements(iosDriver, bridge.iosScrollViewLocator());
        WebElement tallest = bridge.pickTallestIosScrollView().pick(candidates, screen.getWidth(), screen.getHeight());
        if (tallest != null) {
            recoveredScrollable[0] = tallest;
            ReportManager.logDiscrete("iOS swipe-into-view using tallest XCUIElementTypeScrollView (#7680).");
        }
        return tallest;
    }

    @Nullable
    private static WebElement resolveExplicitIosContainer(ElementActionsHelper elementActionsHelper,
                                                          IOSDriver iosDriver,
                                                          By scrollableElementLocator) {
        try {
            Object resolved = elementActionsHelper.identifyUniqueElement(iosDriver, scrollableElementLocator).get(1);
            return resolved instanceof WebElement webElement ? webElement : null;
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static boolean performIosDragFromTo(SwipeBridge bridge, IOSDriver iosDriver,
                                                String direction, WebElement container) {
        Rectangle rect;
        try {
            rect = container.getRect();
        } catch (RuntimeException ignored) {
            return false;
        }
        Map<String, Object> drag = bridge.iosDragParameters().apply(direction, rect);
        String before = iosPageFingerprint(iosDriver);
        iosDriver.executeScript("mobile: dragFromToForDuration", drag);
        String after = iosPageFingerprint(iosDriver);
        return before == null || after == null || !before.equals(after);
    }

    private static void performIosWindowClampedDrag(Supplier<WebDriver> driverSupplier,
                                                    SwipeBridge bridge,
                                                    IOSDriver iosDriver,
                                                    String direction,
                                                    By targetElementLocator) {
        Dimension window = iosDriver.manage().window().getSize();
        int windowWidth = Math.max(window.getWidth(), 1);
        int windowHeight = Math.max(window.getHeight(), 1);
        Rectangle rect = iosTargetRect(driverSupplier, targetElementLocator);
        Map<String, Object> drag;
        if (rect == null || "LEFT".equals(direction) || "RIGHT".equals(direction)) {
            drag = bridge.iosDragParameters().apply(direction, new Rectangle(0, 0, windowHeight, windowWidth));
        } else {
            drag = iosVerticalWindowDrag(bridge.iosDragDurationSeconds(), direction, rect, windowWidth, windowHeight);
        }
        iosDriver.executeScript("mobile: dragFromToForDuration", drag);
    }

    private static Map<String, Object> iosVerticalWindowDrag(double durationSeconds,
                                                             String direction,
                                                             Rectangle rect,
                                                             int windowWidth,
                                                             int windowHeight) {
        int bottom = rect.getY() + Math.max(rect.getHeight(), 0);
        int gap = rect.getY() < 0 ? -rect.getY() : Math.max(0, bottom - windowHeight);
        int limit = Math.max(windowHeight - 1, 0);
        int travel = Math.min(Math.max(gap, 1), Math.max(limit, 1));
        int fromY = windowHeight / 2;
        int toY = "UP".equals(direction) ? fromY + travel : fromY - travel;
        if (fromY < 0 || fromY > limit || toY < 0 || toY > limit) {
            fromY = "UP".equals(direction) ? 0 : Math.min(travel, limit);
            toY = "UP".equals(direction) ? Math.min(travel, limit) : 0;
        }
        int x = Math.min(Math.max(windowWidth / 2, 0), Math.max(windowWidth - 1, 0));
        Map<String, Object> drag = new HashMap<>();
        drag.put("duration", durationSeconds);
        drag.put("fromX", x);
        drag.put("fromY", fromY);
        drag.put("toX", x);
        drag.put("toY", toY);
        return drag;
    }

    @Nullable
    private static String iosOffscreenDirection(Supplier<WebDriver> driverSupplier, By targetElementLocator) {
        Rectangle rect = iosTargetRect(driverSupplier, targetElementLocator);
        if (rect == null) {
            return null;
        }
        Dimension window = driverSupplier.get().manage().window().getSize();
        if (rect.getY() < 0) {
            return "UP";
        }
        if ((long) rect.getY() + rect.getHeight() > window.getHeight()) {
            return "DOWN";
        }
        return null;
    }

    @Nullable
    private static Integer iosTargetTop(Supplier<WebDriver> driverSupplier, By targetElementLocator) {
        Rectangle rect = iosTargetRect(driverSupplier, targetElementLocator);
        return rect == null ? null : rect.getY();
    }

    @Nullable
    private static Rectangle iosTargetRect(Supplier<WebDriver> driverSupplier, By targetElementLocator) {
        if (targetElementLocator == null) {
            return null;
        }
        var matches = ElementActionsHelper.safeFindElements(driverSupplier.get(), targetElementLocator);
        if (matches == null || matches.isEmpty()) {
            return null;
        }
        try {
            return matches.get(0).getRect();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    @Nullable
    private static String iosPageFingerprint(IOSDriver iosDriver) {
        try {
            return iosDriver.getPageSource();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static boolean tryRecoverAndroidNestedScrollable(Supplier<WebDriver> driverSupplier,
                                                             By scrollableElementLocator,
                                                             WebElement[] recoveredScrollable,
                                                             String[] activeDirection,
                                                             boolean[] movedEarlier,
                                                             boolean[] oppositeTried,
                                                             AtomicBoolean isFirstAttempt,
                                                             String originalDirection) {
        if (recoveredScrollable[0] != null || scrollableElementLocator != null) {
            return false;
        }
        if (!(driverSupplier.get() instanceof AndroidDriver androidDriver)) {
            return false;
        }
        Dimension screen = androidDriver.manage().window().getSize();
        List<WebElement> candidates = ElementActionsHelper.safeFindElements(androidDriver, AndroidNestedScroll.SCROLLABLE);
        WebElement picked = AndroidNestedScroll.pickScrollable(candidates, screen.getWidth(), screen.getHeight());
        if (picked == null || appiumElementId(picked) == null) {
            return false;
        }
        ReportManager.logDiscrete("Null-container scroll did not move; recovering via Android scrollable "
                + AndroidNestedScroll.resourceId(picked) + " (#7623).");
        recoveredScrollable[0] = picked;
        activeDirection[0] = originalDirection;
        movedEarlier[0] = false;
        oppositeTried[0] = false;
        isFirstAttempt.set(true);
        return true;
    }

    private static String noMovementFailureMessage(Supplier<WebDriver> driverSupplier, By targetElementLocator) {
        String diagnosis = describeClippedSwipeTarget(driverSupplier, targetElementLocator);
        if (diagnosis != null) {
            return "Element not found; " + diagnosis + "; scrolling did not move the scrollable.";
        }
        if (driverSupplier.get() instanceof AndroidDriver) {
            return "Element not found; scrolling did not move the scrollable (verify Jetpack Compose layout-only Column wrappers were not flattened out of the accessibility hierarchy).";
        }
        return "Element not found; scrolling did not move the scrollable.";
    }

    @Nullable
    private static String describeClippedSwipeTarget(Supplier<WebDriver> driverSupplier,
                                                     @Nullable By targetElementLocator) {
        if (targetElementLocator == null) {
            return null;
        }
        var matches = ElementActionsHelper.safeFindElements(driverSupplier.get(), targetElementLocator);
        if (matches == null || matches.isEmpty()) {
            return null;
        }
        return AndroidNestedScroll.inspect(matches.get(0)).diagnosis();
    }

    private static Map<Object, Object> prepareAndroidElementScrollParameters(String direction,
                                                                             WebElement scrollableElement) {
        Rectangle elementRectangle = scrollableElement.getRect();
        var scrollParameters = new HashMap<>();
        String scrollableElementId = appiumElementId(scrollableElement);
        if (scrollableElementId != null) {
            scrollParameters.put("elementId", scrollableElementId);
        }
        switch (direction) {
            case "UP", "DOWN" -> scrollParameters.putAll(ImmutableMap.of("percent", 0.8,
                    "height", elementRectangle.getHeight() * 90 / 100,
                    "width", elementRectangle.getWidth(),
                    "left", elementRectangle.getX(),
                    "top", elementRectangle.getY()));
            case "RIGHT" -> scrollParameters.putAll(ImmutableMap.of("percent", 1,
                    "height", elementRectangle.getHeight(),
                    "width", elementRectangle.getWidth() * 70 / 100,
                    "left", elementRectangle.getX(),
                    "top", elementRectangle.getY()));
            case "LEFT" -> scrollParameters.putAll(ImmutableMap.of("percent", 1,
                    "height", elementRectangle.getHeight(),
                    "width", elementRectangle.getWidth() * 70 / 100,
                    "left", elementRectangle.getX() + (elementRectangle.getWidth() * 30 / 100),
                    "top", elementRectangle.getY()));
            default -> {
            }
        }
        scrollParameters.put("direction", direction.toLowerCase(Locale.ROOT));
        return scrollParameters;
    }

    private static boolean isTargetVisibleInViewport(Supplier<WebDriver> driverSupplier, By targetElementLocator) {
        var matches = ElementActionsHelper.safeFindElements(driverSupplier.get(), targetElementLocator);
        if (matches == null || matches.isEmpty()) {
            return false;
        }
        try {
            return elementIntersectsViewport(driverSupplier, matches.get(0));
        } catch (RuntimeException ignored) {
            return false;
        }
    }

    private static boolean elementIntersectsViewport(Supplier<WebDriver> driverSupplier, WebElement element) {
        boolean displayed = element.isDisplayed();
        boolean ios = driverSupplier.get() instanceof IOSDriver;
        if (!displayed && !ios) {
            return false;
        }
        Rectangle rect = element.getRect();
        if (rect.getWidth() <= 0 || rect.getHeight() <= 0) {
            return false;
        }
        Dimension window = driverSupplier.get().manage().window().getSize();
        if (ios && rectFullyInsideWindow(rect, window)) {
            return true;
        }
        if (!displayed) {
            return false;
        }
        int left = Math.max(rect.getX(), 0);
        int top = Math.max(rect.getY(), 0);
        int right = Math.min(rect.getX() + rect.getWidth(), window.getWidth());
        int bottom = Math.min(rect.getY() + rect.getHeight(), window.getHeight());
        return right > left && bottom > top;
    }

    private static boolean rectFullyInsideWindow(Rectangle rect, Dimension window) {
        long right = (long) rect.getX() + rect.getWidth();
        long bottom = (long) rect.getY() + rect.getHeight();
        return rect.getX() >= 0
                && rect.getY() >= 0
                && right <= window.getWidth()
                && bottom <= window.getHeight();
    }

    static boolean attemptFlutterScrollTillVisible(AppiumDriver appiumDriver,
                                                 AppiumBy.FlutterBy targetElementLocator,
                                                 By scrollableElementLocator,
                                                 String direction) {
        var scrollParameter = new ScrollParameter(targetElementLocator, mapToFlutterScrollDirection(direction));
        if (scrollableElementLocator instanceof AppiumBy.FlutterBy flutterScrollView) {
            scrollParameter.setScrollView(flutterScrollView);
        } else if (scrollableElementLocator != null) {
            ReportManager.logDiscrete("Ignoring non-Flutter scrollable element locator \"" + scrollableElementLocator
                    + "\" for the Flutter integration driver; a native container cannot scroll inside a FlutterView.");
        }
        ReportManager.logDiscrete("Swiping to find Element using the Flutter integration driver. SwipeDirection \""
                + direction + "\", TargetElementLocator \"" + targetElementLocator + "\".");
        appiumDriver.executeScript("flutter: scrollTillVisible", scrollParameter.toJson());
        return true;
    }

    static ScrollParameter.ScrollDirection mapToFlutterScrollDirection(String direction) {
        return switch (direction) {
            case "UP" -> ScrollParameter.ScrollDirection.UP;
            case "DOWN" -> ScrollParameter.ScrollDirection.DOWN;
            case "LEFT" -> ScrollParameter.ScrollDirection.LEFT;
            case "RIGHT" -> ScrollParameter.ScrollDirection.RIGHT;
            default -> throw new IllegalArgumentException("Unsupported swipe direction: " + direction);
        };
    }

    static void attemptPinchToZoomIn(Supplier<WebDriver> driverSupplier) {
        performPinch(driverSupplier, true);
    }

    static void attemptPinchToZoomOut(Supplier<WebDriver> driverSupplier) {
        performPinch(driverSupplier, false);
    }

    private static void performPinch(Supplier<WebDriver> driverSupplier, boolean zoomIn) {
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        PointerInput finger2 = new PointerInput(PointerInput.Kind.TOUCH, "finger2");
        Dimension size = driverSupplier.get().manage().window().getSize();
        Point source = new Point(size.getWidth(), size.getHeight());
        PinchGeometry g = pinchGeometry(source, zoomIn);
        Sequence pinchAndZoom1 = pinchSequence(finger, g.startA(), g.startAY(), g.endA(), g.endAY(), 110);
        Sequence pinchAndZoom2 = pinchSequence(finger2, g.startB(), g.startBY(), g.endB(), g.endBY(), zoomIn ? -1 : 100);
        ((Interactive) driverSupplier.get()).perform(asList(pinchAndZoom1, pinchAndZoom2));
    }

    private record PinchGeometry(int startA, int startAY, int endA, int endAY,
                                 int startB, int startBY, int endB, int endBY) {
    }

    private static PinchGeometry pinchGeometry(Point source, boolean zoomIn) {
        if (zoomIn) {
            return new PinchGeometry(
                    source.x / 2, source.y / 2, source.x / 3, source.y / 3,
                    source.x / 2, source.y / 2, source.x * 3 / 4, source.y * 3 / 4);
        }
        return new PinchGeometry(
                source.x / 3, source.y / 3, source.x / 2, source.y / 2,
                source.x * 3 / 4, source.y * 3 / 4, source.x / 2, source.y / 2);
    }

    private static Sequence pinchSequence(PointerInput finger, int startX, int startY, int endX, int endY, long pauseMs) {
        Sequence seq = new Sequence(finger, 0);
        seq.addAction(finger.createPointerMove(Duration.ofMillis(0), PointerInput.Origin.viewport(), startX, startY))
                .addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        if (pauseMs >= 0) {
            seq.addAction(new Pause(finger, Duration.ofMillis(pauseMs)));
        }
        return seq.addAction(finger.createPointerMove(Duration.ofMillis(600), PointerInput.Origin.viewport(), endX, endY))
                .addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
    }

    @Nullable
    static String appiumElementId(WebElement element) {
        if (element instanceof AppiumWebElement appiumElement) {
            return appiumElement.getId();
        }
        if (element instanceof RemoteWebElement remoteElement) {
            return remoteElement.getId();
        }
        return null;
    }
}
