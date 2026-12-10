package com.shaft.gui.element.internal.interaction;

import com.shaft.tools.io.ReportManager;
import io.appium.java_client.AppiumDriver;
import org.openqa.selenium.InvalidElementStateException;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;
import io.appium.java_client.remote.AppiumWebElement;
import org.openqa.selenium.remote.RemoteWebElement;

import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.annotation.Nullable;

/**
 * Selenium click ladder: native click → optional scroll/stabilize retry → flagged JS fallback.
 * Mobile native (#5732 Wave D): native click → W3C touch tap when WebDriver click flakes
 * (does not change desktop/web defaults; JS fallback stays web-oriented).
 * Windows desktop (#5732 Wave E): native click → {@code windows: click} when WebDriver click flakes
 * (Invoke-equivalent for Button/Hyperlink; JS fallback stays off the desktop path).
 */
public final class ClickStrategies {

    private static final String JS_CLICK = "arguments[0].click();";
    private static final String JS_SCROLL_CENTER = """
            arguments[0].scrollIntoView({behavior: "auto", block: "center", inline: "center"});""";
    private static final Duration TOUCH_PAUSE = Duration.ofMillis(100);

    private ClickStrategies() {
    }

    public static void click(WebDriver driver, WebElement element, ElementKind kind, boolean javascriptFallbackEnabled) {
        click(driver, element, kind, javascriptFallbackEnabled, false, false);
    }

    /**
     * Clicks an element with mobile native touch fallback option.
     *
     * @param mobileNativeTouchFallback when true (mobile native only), retry failed clicks with a W3C
     *                                  touch tap instead of JavaScript click
     */
    public static void click(WebDriver driver, WebElement element, ElementKind kind,
                             boolean javascriptFallbackEnabled, boolean mobileNativeTouchFallback) {
        click(driver, element, kind, javascriptFallbackEnabled, mobileNativeTouchFallback, false);
    }

    /**
     * Fast-fail exception thrown once an element remains {@link ElementKind#DISABLED} across consecutive
     * polls (#8289). Extends {@link WebDriverException} rather than {@link InvalidElementStateException}
     * so element waits do not swallow the refusal for the full 25s timeout.
     */
    public static final class DisabledElementClickException extends WebDriverException {
        public DisabledElementClickException(String message) {
            super(message);
        }
    }

    public static String disabledClickMessage(@Nullable ElementSignals signals) {
        return "Refusing to click a disabled/readonly/aria-disabled element"
                + ElementClassifier.describeDisabledSignals(signals) + ".";
    }

    /**
     * Clicks an element using pre-classified {@link ElementClassifier.Classification} signals.
     *
     * @param driver                    active WebDriver or AppiumDriver
     * @param element                   resolved target element
     * @param classification            paired element kind and diagnostic signals
     * @param javascriptFallbackEnabled whether web JS click fallback is enabled
     * @param mobileNativeTouchFallback when true, retry failed mobile clicks via W3C touch tap
     * @param windowsDesktop            when true, retry failed Windows clicks via {@code windows: click}
     */
    public static void click(WebDriver driver, WebElement element,
                             ElementClassifier.Classification classification,
                             boolean javascriptFallbackEnabled, boolean mobileNativeTouchFallback,
                             boolean windowsDesktop) {
        ElementKind kind = classification == null ? ElementKind.UNKNOWN : classification.kind();
        ElementSignals signals = classification == null ? null : classification.signals();
        if (kind == ElementKind.DISABLED) {
            throw new InvalidElementStateException(disabledClickMessage(signals));
        }
        click(driver, element, kind, javascriptFallbackEnabled, mobileNativeTouchFallback, windowsDesktop);
    }

    /**
     * Clicks an element using a resolved {@link ElementKind} and platform fallbacks.
     *
     * @param mobileNativeTouchFallback when true (mobile native only), retry failed clicks with a W3C
     *                                  touch tap instead of JavaScript click
     * @param windowsDesktop            when true (WinAppDriver / Appium Windows only), retry failed
     *                                  clicks with {@code windows: click} instead of JavaScript click
     */
    public static void click(WebDriver driver, WebElement element, ElementKind kind,
                             boolean javascriptFallbackEnabled, boolean mobileNativeTouchFallback,
                             boolean windowsDesktop) {
        if (kind == ElementKind.DISABLED) {
            throw new InvalidElementStateException(disabledClickMessage(null));
        }
        // Pre-tap XCUI tree: afterReportedClick compares this to the post-click source so a
        // sheet/modal the click already opened is not treated as IosTapHadNoEffect (#7571).
        String iosPageBefore = IosNonHittableTap.isIosXcui(driver)
                ? IosNonHittableTap.snapshotPageSource(driver)
                : null;
        try {
            element.click();
        } catch (InvalidElementStateException firstFailure) {
            if (mobileNativeTouchFallback) {
                retryMobileNativeClick(driver, element);
            } else if (windowsDesktop) {
                retryWindowsDesktopClick(driver, element);
            } else {
                stabilize(driver, element);
                try {
                    element.click();
                } catch (InvalidElementStateException retryFailure) {
                    if (javascriptFallbackEnabled && driver instanceof JavascriptExecutor executor) {
                        executor.executeScript(JS_CLICK, element);
                        ReportManager.logDiscrete(
                                "Performed Click using JavaScript; If the report is showing that the click passed but you observe that no action was taken, we recommend trying a different element locator.");
                    } else {
                        throw retryFailure;
                    }
                }
            }
        } catch (RuntimeException firstFailure) {
            // Broader than web: Appium often wraps click flakes outside InvalidElementStateException.
            if (mobileNativeTouchFallback) {
                retryMobileNativeClick(driver, element);
            } else if (windowsDesktop) {
                retryWindowsDesktopClick(driver, element);
            } else {
                throw firstFailure;
            }
        }
        // iOS XCUITest can return from element.click() while hittable=false and the control never runs.
        IosNonHittableTap.afterReportedClick(driver, element, iosPageBefore);
    }

    private static void retryMobileNativeClick(WebDriver driver, WebElement element) {
        for (int attempt = 0; attempt < AndroidTransientOverlay.MAX_DISMISSALS; attempt++) {
            if (AndroidTransientOverlay.dismissOnce(driver) == 0) {
                break;
            }
        }
        stabilizeMobile(driver, element);
        try {
            element.click();
        } catch (RuntimeException retryFailure) {
            tapWithTouch(driver, element);
            ReportManager.logDiscrete(
                    "Performed Click using W3C touch tap after WebDriver click failed on mobile native.");
        }
    }

    /**
     * Best-effort focus tap for mobile typing: WebDriver click, then W3C touch if needed.
     */
    public static void focusTap(WebDriver driver, WebElement element) {
        try {
            element.click();
        } catch (RuntimeException ignored) {
            tapWithTouch(driver, element);
        }
    }

    /**
     * Best-effort focus / foreground for Windows desktop typing: WebDriver click, then
     * {@code windows: click}. Helps Window/Pane sessions receive keys before Edit SendKeys.
     */
    public static void focusWindows(WebDriver driver, WebElement element) {
        try {
            element.click();
        } catch (RuntimeException ignored) {
            windowsClick(driver, element);
        }
    }

    private static void retryWindowsDesktopClick(WebDriver driver, WebElement element) {
        try {
            element.click();
        } catch (RuntimeException retryFailure) {
            windowsClick(driver, element);
            ReportManager.logDiscrete(
                    "Performed Click using windows: click after WebDriver click failed on Windows desktop.");
        }
    }

    static void windowsClick(WebDriver driver, WebElement element) {
        if (!(driver instanceof JavascriptExecutor executor)) {
            throw new InvalidElementStateException(
                    "Windows click fallback requires a driver that executes scripts.");
        }
        String elementId = elementId(element);
        if (elementId == null) {
            throw new InvalidElementStateException(
                    "Windows click fallback requires an Appium or remote element with an element id.");
        }
        Map<String, Object> params = new LinkedHashMap<>();
        params.put("elementId", elementId);
        executor.executeScript("windows: click", params);
    }

    static void tapWithTouch(WebDriver driver, WebElement element) {
        if (!(driver instanceof AppiumDriver appiumDriver)) {
            throw new InvalidElementStateException(
                    "Mobile touch tap fallback requires an AppiumDriver session.");
        }
        Rectangle rect = element.getRect();
        int x = rect.getX() + Math.max(rect.getWidth() / 2, 1);
        int y = rect.getY() + Math.max(rect.getHeight() / 2, 1);
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "shaft-mobile-finger");
        Sequence tap = new Sequence(finger, 0);
        PointerInput.Origin view = PointerInput.Origin.viewport();
        tap.addAction(finger.createPointerMove(Duration.ZERO, view, x, y));
        tap.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        tap.addAction(new Pause(finger, TOUCH_PAUSE));
        tap.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        appiumDriver.perform(List.of(tap));
    }

    private static void stabilize(WebDriver driver, WebElement element) {
        if (driver instanceof JavascriptExecutor executor) {
            try {
                executor.executeScript(JS_SCROLL_CENTER, element);
            } catch (RuntimeException ignored) {
                // Best-effort scroll before retry; native exception still drives fallback/fail.
            }
        }
    }

    private static void stabilizeMobile(WebDriver driver, WebElement element) {
        // Native contexts rarely support DOM scrollIntoView; keep a no-op hook for symmetry.
        if (driver instanceof JavascriptExecutor executor) {
            try {
                executor.executeScript(JS_SCROLL_CENTER, element);
            } catch (RuntimeException ignored) {
                // Ignore — touch fallback follows.
            }
        }
    }

    @Nullable
    private static String elementId(WebElement element) {
        if (element instanceof AppiumWebElement appiumElement) {
            return appiumElement.getId();
        }
        if (element instanceof RemoteWebElement remote) {
            return remote.getId();
        }
        return null;
    }
}
