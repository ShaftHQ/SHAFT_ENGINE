package com.shaft.gui.element.internal;

import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.enums.internal.Screenshots;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.element.internal.interaction.ClickStrategies;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.element.internal.interaction.ElementKind;
import com.shaft.gui.element.internal.interaction.TypeStrategies;
import com.shaft.gui.internal.exceptions.MultipleElementsFoundException;
import com.shaft.gui.internal.healing.HealingManager;
import com.shaft.gui.internal.healing.HealingResolution;
import com.shaft.gui.internal.image.AnimatedGifManager;
import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.ScreenshotHelper;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.MobilePlatformLocator;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.AllureAttachments;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.MobileTraceMetadata;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.TraceEventRecorder;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.remote.AppiumWebElement;
import io.qameta.allure.Allure;
import io.qameta.allure.model.Parameter;
import io.qameta.allure.model.Status;
import io.qameta.allure.model.StatusDetails;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.InvalidElementStateException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Keys;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.NoSuchFrameException;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.UnhandledAlertException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;

import javax.annotation.Nullable;
import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.time.Duration;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BiFunction;
import java.util.function.Function;

/**
 * Package-private screenshot, typing, reporting, healing, and drag/drop support extracted from {@link Actions}.
 */
final class ActionsSupport {
    static final Duration DEFAULT_PAUSE_DURATION = Duration.ofMillis(500);
    private static final DateTimeFormatter SCREENSHOT_ATTACHMENT_FORMATTER = DateTimeFormatter.ofPattern("yyyyMMdd_HHmmss");
    private static final int TYPED_VALUE_STEP_TEXT_LIMIT = 120;
    static final String MASKED_TYPED_VALUE = "********";
    private static final MobilePlatformLocator MOBILE_EDITABLE_DESCENDANT = new MobilePlatformLocator(
            By.xpath(".//android.widget.EditText | .//android.widget.AutoCompleteTextView"
                    + " | .//android.widget.MultiAutoCompleteTextView"),
            By.xpath(".//XCUIElementTypeTextField | .//XCUIElementTypeSecureTextField"
                    + " | .//XCUIElementTypeTextView | .//XCUIElementTypeSearchField"));

    record ElementLookup(List<WebElement> elements, HealingResolution healingResolution, boolean healingAttempted) {
    }

    static final class FlakeProfileContext {
        final String actionName;
        final By locator;
        final long startNanos;
        final AtomicReference<List<WebElement>> foundElements;
        final AtomicInteger waitLoops = new AtomicInteger();
        final AtomicInteger locatorLookups = new AtomicInteger();
        final AtomicLong locateNanos = new AtomicLong();
        final AtomicLong actionNanos = new AtomicLong();
        final AtomicBoolean healingAttempted = new AtomicBoolean(false);
        final AtomicBoolean secondaryHealingAttempted = new AtomicBoolean(false);

        FlakeProfileContext(String actionName, By locator, long startNanos,
                            AtomicReference<List<WebElement>> foundElements) {
            this.actionName = actionName;
            this.locator = locator;
            this.startNanos = startNanos;
            this.foundElements = foundElements;
        }
    }

    record ActionReportContext(String locator, String stepValue, String elementName, boolean reportsStepValue) {
        static ActionReportContext empty() {
            return new ActionReportContext("", "", "", false);
        }

        static ActionReportContext from(String actionName, By locator, Object data, String elementName) {
            String value = shouldUseDataInStepName(actionName)
                    ? ("TYPE_SECURELY".equals(actionName) ? MASKED_TYPED_VALUE : stringifyActionValue(data))
                    : "";
            String singleLineValue = value.replaceAll("\\R+", " ").trim();
            return new ActionReportContext(
                    JavaHelper.formatLocatorToString(locator),
                    abbreviate(singleLineValue, TYPED_VALUE_STEP_TEXT_LIMIT),
                    elementName == null ? "" : elementName.trim(),
                    !value.isBlank());
        }

        boolean hasLocator() {
            return !locator.isEmpty();
        }

        boolean hasStepValue() {
            return reportsStepValue;
        }

        boolean hasElementName() {
            return !elementName.isBlank()
                    && !elementName.equals(locator)
                    && !locator.equals("Smart Locator: \"" + elementName + "\"");
        }

        boolean hasStepTarget() {
            return !elementName.isBlank() && !elementName.equals(locator);
        }

        private static boolean shouldUseDataInStepName(String actionName) {
            return "TYPE".equals(actionName)
                    || "TYPE_APPEND".equals(actionName)
                    || "TYPE_SECURELY".equals(actionName)
                    || "JAVASCRIPT_SET_VALUE".equals(actionName)
                    || "SELECT".equals(actionName);
        }

        private static String stringifyActionValue(Object value) {
            if (value instanceof CharSequence[] sequences) {
                StringBuilder text = new StringBuilder();
                for (CharSequence sequence : sequences) {
                    text.append(sequence);
                }
                return text.toString();
            }
            return value == null ? "" : String.valueOf(value);
        }

        private static String abbreviate(String value, int limit) {
            if (value.length() <= limit) {
                return value;
            }
            return value.substring(0, limit - 3) + "...";
        }
    }

    private ActionsSupport() {
    }

    static void recordFlakeProfile(AtomicLong actionEvidenceNanos,
                                   AtomicInteger actionStaleRetries,
                                   FlakeProfileContext profile,
                                   boolean successful) {
        if (profile.startNanos == 0L) {
            return;
        }
        long evidenceNanos = actionEvidenceNanos.get();
        long waitNanos = Math.max(0L, System.nanoTime() - profile.startNanos
                - evidenceNanos
                - profile.locateNanos.get()
                - profile.actionNanos.get());
        List<WebElement> elements = profile.foundElements.get();
        int matchCount = elements == null ? 0 : elements.size();
        int healingAttempts = (profile.healingAttempted.get() ? 1 : 0)
                + (profile.secondaryHealingAttempted.get() ? 1 : 0);
        String target = JavaHelper.formatLocatorToString(profile.locator);
        int staleRetries = actionStaleRetries.get();
        FlakeProfiler.recordAction(FlakeProfiler.ActionSample.of("locate", profile.actionName)
                .target(target)
                .durationMillis(TimeUnit.NANOSECONDS.toMillis(profile.locateNanos.get()))
                .locatorLookupCount(profile.locatorLookups.get())
                .matchCount(matchCount)
                .staleElementRetries(staleRetries)
                .healingAttempts(healingAttempts)
                .successful(successful));
        FlakeProfiler.recordAction(FlakeProfiler.ActionSample.of("wait", profile.actionName)
                .target(target)
                .durationMillis(TimeUnit.NANOSECONDS.toMillis(waitNanos))
                .waitLoopCount(profile.waitLoops.get())
                .successful(successful));
        FlakeProfiler.recordAction(FlakeProfiler.ActionSample.of("action", profile.actionName)
                .target(target)
                .durationMillis(TimeUnit.NANOSECONDS.toMillis(profile.actionNanos.get()))
                .locatorLookupCount(profile.locatorLookups.get())
                .matchCount(matchCount)
                .staleElementRetries(staleRetries)
                .healingAttempts(healingAttempts)
                .waitLoopCount(profile.waitLoops.get())
                .successful(successful));
    }

    static WebElement resolveMobileEditableTarget(WebDriver driver, WebElement targetElement,
                                                  boolean isMobileNativeExecution,
                                                  Function<String, RuntimeException> ambiguousDescendantFactory) {
        if (!isMobileNativeExecution
                || targetElement == null
                || "FlutterIntegration".equalsIgnoreCase(Properties.mobile.automationName())
                || ElementClassifier.classify(targetElement) != ElementKind.UNKNOWN) {
            return targetElement;
        }
        List<WebElement> descendants;
        try {
            descendants = targetElement.findElements(MOBILE_EDITABLE_DESCENDANT.resolveFor(driver));
        } catch (WebDriverException ignored) {
            return targetElement;
        }
        return selectUniqueEditableDescendant(descendants, targetElement, ambiguousDescendantFactory);
    }

    private static WebElement selectUniqueEditableDescendant(List<WebElement> descendants,
                                                             WebElement fallback,
                                                             Function<String, RuntimeException> ambiguousDescendantFactory) {
        if (descendants == null || descendants.isEmpty()) {
            return fallback;
        }
        if (descendants.size() == 1) {
            ReportManager.logDiscrete("Resolved editable descendant of mobile container wrapper before typing.");
            return descendants.getFirst();
        }
        List<WebElement> actionable = descendants.stream().filter(ActionsSupport::isDisplayedAndEnabled).toList();
        if (actionable.size() == 1) {
            ReportManager.logDiscrete(
                    "Resolved single displayed and enabled editable descendant of mobile container wrapper before typing.");
            return actionable.getFirst();
        }
        if (actionable.size() > 1) {
            throw ambiguousDescendantFactory.apply("Mobile container matched " + actionable.size()
                    + " displayed and enabled editable descendants (" + descendants.size()
                    + " total); narrow the locator to target one input field.");
        }
        throw new InvalidElementStateException("Mobile container matched " + descendants.size()
                + " editable descendants, none of which are currently displayed and enabled.");
    }

    private static boolean isDisplayedAndEnabled(WebElement element) {
        try {
            return element.isDisplayed() && element.isEnabled();
        } catch (WebDriverException ignored) {
            return false;
        }
    }

    static void performMobileNativeType(WebDriver d, WebElement targetElement, ElementKind kind,
                                        CharSequence[] text, String actionName) {
        TypeStrategies.MobileTypeRoute mobileRoute = TypeStrategies.mobileRouteFor(kind);
        if (mobileRoute == TypeStrategies.MobileTypeRoute.REJECT) {
            TypeStrategies.rejectUnsupported(kind);
            return;
        }
        if (mobileRoute == TypeStrategies.MobileTypeRoute.TOGGLE_CLICK) {
            TypeStrategies.toggleMobileInsteadOfTyping(d, targetElement, kind);
            return;
        }
        String clearMode = Properties.flags.clearBeforeTypingMode();
        String typedText = stringifyTypedValue(text);
        boolean shouldValidateTypedText = shouldValidateTypedText(text);
        String expectedText = shouldValidateTypedText && "off".equals(clearMode)
                ? readElementValueForTyping(targetElement) + typedText
                : typedText;
        ClickStrategies.focusTap(d, targetElement);
        clearTargetWithFallback(targetElement, clearMode);
        boolean replaceAllowed = !"off".equals(clearMode);
        if (mobileRoute == TypeStrategies.MobileTypeRoute.MOBILE_TEXT
                || mobileRoute == TypeStrategies.MobileTypeRoute.LEGACY_SEND_KEYS) {
            TypeStrategies.typeMobileText(d, targetElement, text, replaceAllowed);
        } else {
            targetElement.sendKeys(text);
        }
        TypeStrategies.hideKeyboardIfConfigured(d, Properties.flags.hideKeyboardAfterTyping());
        validateTypedTextIfConfigured(targetElement, actionName, expectedText, shouldValidateTypedText);
    }

    static void performWindowsDesktopType(WebDriver d, WebElement targetElement, ElementKind kind,
                                          CharSequence[] text, String actionName) {
        if (ElementClassifier.isWindowsFocusSurface(targetElement)) {
            ClickStrategies.focusWindows(d, targetElement);
            ReportManager.logDiscrete("type() on UIA Window/Pane ensured foreground focus; sendKeys skipped on focus surface.");
            return;
        }
        TypeStrategies.DesktopTypeRoute desktopRoute = TypeStrategies.desktopRouteFor(kind);
        if (handleNonTextDesktopRoute(d, targetElement, kind, text, actionName, desktopRoute)) {
            return;
        }
        String clearMode = Properties.flags.clearBeforeTypingMode();
        String typedText = stringifyTypedValue(text);
        boolean shouldValidateTypedText = shouldValidateTypedText(text);
        String expectedText = shouldValidateTypedText && "off".equals(clearMode)
                ? readElementValueForTyping(targetElement) + typedText
                : typedText;
        ClickStrategies.focusWindows(d, targetElement);
        clearTargetWithFallback(targetElement, clearMode);
        TypeStrategies.typeDesktopText(d, targetElement, text);
        validateTypedTextIfConfigured(targetElement, actionName, expectedText, shouldValidateTypedText);
    }

    private static boolean handleNonTextDesktopRoute(WebDriver d, WebElement targetElement, ElementKind kind,
                                                     CharSequence[] text, String actionName,
                                                     TypeStrategies.DesktopTypeRoute desktopRoute) {
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.REJECT) {
            TypeStrategies.rejectUnsupported(kind);
            return true;
        }
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.TOGGLE_CLICK) {
            TypeStrategies.toggleDesktopInsteadOfTyping(d, targetElement, kind);
            return true;
        }
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.COMBOBOX) {
            TypeStrategies.typeDesktopCombobox(d, targetElement, text);
            validateTypedTextIfConfigured(targetElement, actionName, stringifyTypedValue(text), shouldValidateTypedText(text));
            return true;
        }
        return false;
    }

    private static void clearTargetWithFallback(WebElement targetElement, String clearMode) {
        if (!"native".equals(clearMode)) {
            executeClearBasedOnClearMode(targetElement, clearMode);
            return;
        }
        try {
            targetElement.clear();
        } catch (RuntimeException ignored) {
            executeClearBasedOnClearMode(targetElement, "backspace");
        }
    }

    static boolean performWindowsDesktopTypeAppend(WebDriver d, WebElement targetElement, CharSequence[] text) {
        if (ElementClassifier.isWindowsFocusSurface(targetElement)) {
            ClickStrategies.focusWindows(d, targetElement);
            ReportManager.logDiscrete("typeAppend() on UIA Window/Pane ensured foreground focus; sendKeys skipped on focus surface.");
            return false;
        }
        ElementKind kind = ElementClassifier.classify(targetElement);
        TypeStrategies.DesktopTypeRoute desktopRoute = TypeStrategies.desktopRouteFor(kind);
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.REJECT) {
            TypeStrategies.rejectUnsupported(kind);
            return false;
        }
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.TOGGLE_CLICK) {
            TypeStrategies.toggleDesktopInsteadOfTyping(d, targetElement, kind);
            return false;
        }
        if (desktopRoute == TypeStrategies.DesktopTypeRoute.COMBOBOX) {
            TypeStrategies.typeDesktopCombobox(d, targetElement, text);
            return true;
        }
        ClickStrategies.focusWindows(d, targetElement);
        TypeStrategies.typeDesktopText(d, targetElement, text);
        return true;
    }

    static void executeClearBasedOnClearMode(WebElement elem, String clearMode) {
        switch (clearMode) {
            case "native" -> {
                elem.click();
                elem.clear();
            }
            case "backspace" -> {
                String text = parseElementText(elem);
                if (!text.isEmpty()) {
                    elem.sendKeys(String.valueOf(Keys.BACK_SPACE).repeat(text.length()));
                }
            }
            default -> {
            }
        }
    }

    static String parseElementText(WebElement element) {
        String text = element.getText();
        if (!text.isEmpty()) {
            return text;
        }
        for (String property : List.of("value", "textContent")) {
            String candidate = safeDomProperty(element, property);
            if (candidate != null && !candidate.isEmpty()) {
                return candidate;
            }
        }
        String innerHtml = safeDomProperty(element, "innerHTML");
        return innerHtml != null && !innerHtml.isEmpty() && !innerHtml.contains("<") ? innerHtml : "";
    }

    static void validateTypedTextIfConfigured(WebElement element, String actionName,
                                              String expectedText, boolean shouldValidateTypedText) {
        if (!Properties.flags.forceCheckTextWasTypedCorrectly() || !shouldValidateTypedText) {
            return;
        }
        String actualText = readElementValueForTyping(element);
        if (!expectedText.equals(actualText)) {
            boolean secure = "TYPE_SECURELY".equals(actionName);
            throw new IllegalStateException("Expected typed text \""
                    + (secure ? MASKED_TYPED_VALUE : expectedText)
                    + "\" but found \""
                    + (secure ? MASKED_TYPED_VALUE : actualText)
                    + "\".");
        }
    }

    static boolean shouldValidateTypedText(CharSequence[] text) {
        return !stringifyTypedValue(text).chars().anyMatch(character -> character >= 0xE000 && character <= 0xF8FF);
    }

    static String stringifyTypedValue(CharSequence[] text) {
        if (text == null) {
            return "";
        }
        StringBuilder value = new StringBuilder();
        for (CharSequence sequence : text) {
            value.append(sequence == null ? "" : sequence);
        }
        return value.toString();
    }

    static String readElementValueForTyping(WebElement element) {
        String text = safeDomProperty(element, "value");
        if (text != null && !text.isEmpty()) {
            return text;
        }
        text = safeDomProperty(element, "textContent");
        if (text != null && !text.isEmpty()) {
            return text;
        }
        text = element.getText();
        return text != null && !text.isEmpty() ? text : "";
    }

    static WebElement firstFound(AtomicReference<List<WebElement>> foundElements) {
        return Objects.requireNonNull(Objects.requireNonNull(foundElements.get()).getFirst());
    }

    static void readOrDropStale(AtomicReference<List<WebElement>> foundElements, Runnable read) {
        try {
            read.run();
        } catch (StaleElementReferenceException stale) {
            foundElements.set(List.of());
            throw stale;
        } catch (RuntimeException exception) {
            if (!isRetryableStale(exception)) {
                throw exception;
            }
            foundElements.set(List.of());
            String message = exception.getMessage();
            throw new StaleElementReferenceException(
                    message == null || message.isBlank() ? "stale element reference" : message,
                    exception);
        }
    }

    private static boolean isRetryableStale(Throwable exception) {
        Throwable current = exception;
        int depth = 0;
        while (current != null && depth < 5) {
            if (current instanceof StaleElementReferenceException) {
                return true;
            }
            if (current instanceof WebDriverException
                    && xcuiStaleText(Objects.requireNonNullElse(current.getMessage(), ""))) {
                return true;
            }
            current = current.getCause();
            depth++;
        }
        return false;
    }

    private static boolean xcuiStaleText(String message) {
        String lower = message.toLowerCase(Locale.ROOT);
        return lower.contains("previously found element") || lower.contains("fb_uid");
    }

    static String safeDomProperty(WebElement element, String propertyName) {
        try {
            return element.getDomProperty(propertyName);
        } catch (StaleElementReferenceException | NoSuchElementException stillMissing) {
            throw stillMissing;
        } catch (WebDriverException unsupportedProperty) {
            ReportManagerHelper.logDiscrete(unsupportedProperty, Level.DEBUG);
            return "";
        }
    }

    static ElementLookup findAllElements(DriverFactoryHelper driverFactoryHelper,
                                         AtomicInteger actionStaleRetries,
                                         By locator,
                                         String action) {
        By shadowDomLocator = ShadowLocatorBuilder.shadowDomLocator.get();
        By cssSelector = ShadowLocatorBuilder.cssSelector.get();
        List<WebElement> foundElements = queryElementsOnce(
                driverFactoryHelper, actionStaleRetries, locator, shadowDomLocator, cssSelector);
        if (!foundElements.isEmpty()) {
            return new ElementLookup(foundElements, null, false);
        }
        HealingResolution resolution = HealingManager.resolve(
                driverFactoryHelper.getDriver(), locator, action, true,
                LocatorBuilder.getIFrameLocator().get(), shadowDomLocator, cssSelector).orElse(null);
        return resolution == null
                ? new ElementLookup(foundElements, null, true)
                : new ElementLookup(resolution.elements(), resolution, true);
    }

    private static List<WebElement> queryElementsOnce(DriverFactoryHelper driverFactoryHelper,
                                                      AtomicInteger actionStaleRetries,
                                                      By locator,
                                                      By shadowDomLocator,
                                                      By cssSelector) {
        try {
            if (shadowDomLocator != null && cssSelector == locator) {
                driverFactoryHelper.getDriver().switchTo().defaultContent();
                return driverFactoryHelper.getDriver().findElement(shadowDomLocator)
                        .getShadowRoot().findElements(cssSelector);
            }
            if (LocatorBuilder.getIFrameLocator().get() != null) {
                driverFactoryHelper.getDriver().switchTo().defaultContent();
                return driverFactoryHelper.getDriver().switchTo()
                        .frame(driverFactoryHelper.getDriver().findElement(LocatorBuilder.getIFrameLocator().get()))
                        .findElements(locator);
            }
            return ElementActionsHelper.safeFindElements(driverFactoryHelper.getDriver(), locator);
        } catch (StaleElementReferenceException exception) {
            if (FlakeProfiler.isEnabled()) {
                actionStaleRetries.incrementAndGet();
            }
            return List.of();
        } catch (NoSuchElementException | NoSuchFrameException exception) {
            return List.of();
        }
    }

    static byte[] takeActionScreenshot(DriverFactoryHelper driverFactoryHelper,
                                         ElementActionsHelper elementActionsHelper,
                                         AtomicLong actionEvidenceNanos,
                                         WebElement element) {
        if ("Always".equalsIgnoreCase(Properties.visuals.screenshotParamsWhenToTakeAScreenshot())) {
            return captureScreenshot(driverFactoryHelper, elementActionsHelper, actionEvidenceNanos, element, true);
        }
        if (Properties.visuals.createAnimatedGif()) {
            captureScreenshot(driverFactoryHelper, elementActionsHelper, actionEvidenceNanos, element, true);
        }
        return null;
    }

    static byte[] takeFailureScreenshot(DriverFactoryHelper driverFactoryHelper,
                                          ElementActionsHelper elementActionsHelper,
                                          AtomicLong actionEvidenceNanos,
                                          BiFunction<String, Throwable, RuntimeException> failureWrapperFactory,
                                          WebElement element) {
        try {
            return captureScreenshot(driverFactoryHelper, elementActionsHelper, actionEvidenceNanos, element, false);
        } catch (RuntimeException failure) {
            String message = failure.getMessage();
            if (message == null || message.isBlank()) {
                message = "Failure screenshot could not be captured.";
            }
            throw failureWrapperFactory.apply(message, failure);
        }
    }

    static byte[] captureScreenshot(DriverFactoryHelper driverFactoryHelper,
                                    ElementActionsHelper elementActionsHelper,
                                    AtomicLong actionEvidenceNanos,
                                    WebElement element,
                                    boolean isPass) {
        long profilerStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        try {
            byte[] screenshot = captureScreenshotBytes(driverFactoryHelper, elementActionsHelper, element, isPass);
            if (!"JavaScript".equals(Properties.visuals.screenshotParamsHighlightMethod())
                    || element == null || (!Properties.visuals.screenshotParamsHighlightElements() && isPass)) {
                AnimatedGifManager.startOrAppendToAnimatedGif(screenshot, Properties.visuals.screenshotParamsWatermark());
            }
            return screenshot;
        } finally {
            if (profilerStart != 0L) {
                long evidenceNanos = System.nanoTime() - profilerStart;
                actionEvidenceNanos.addAndGet(evidenceNanos);
                FlakeProfiler.recordEvidenceCapture("screenshot", isPass ? "action" : "failure",
                        TimeUnit.NANOSECONDS.toMillis(evidenceNanos));
            }
        }
    }

    private static byte[] captureScreenshotBytes(DriverFactoryHelper driverFactoryHelper,
                                                 ElementActionsHelper elementActionsHelper,
                                                 WebElement element,
                                                 boolean isPass) {
        if (element == null || (!Properties.visuals.screenshotParamsHighlightElements() && isPass)) {
            return takeScreenshot(driverFactoryHelper, elementActionsHelper, element);
        }
        return "JavaScript".equals(Properties.visuals.screenshotParamsHighlightMethod())
                ? takeJavaScriptHighlightedScreenshot(driverFactoryHelper, elementActionsHelper, element, isPass)
                : takeAIHighlightedScreenshot(driverFactoryHelper, elementActionsHelper, element, isPass);
    }

    static byte[] appendShaftWatermark(byte[] screenshot) {
        if (!Boolean.TRUE.equals(Properties.visuals.screenshotParamsWatermark())) {
            return screenshot;
        }
        try {
            BufferedImage screenshotImage = ImageIO.read(new ByteArrayInputStream(screenshot));
            ScreenshotHelper.overlayShaftEngineLogo(screenshotImage);
            ByteArrayOutputStream screenshotOutputStream = new ByteArrayOutputStream();
            ImageIO.write(screenshotImage, "png", screenshotOutputStream);
            return screenshotOutputStream.toByteArray();
        } catch (IOException e) {
            ReportManagerHelper.logDiscrete(e);
            return screenshot;
        }
    }

    static void registerIfSecret(WebDriver driver, WebElement element, String actionName, CharSequence... text) {
        if ("TYPE_SECURELY".equals(actionName) || com.shaft.gui.internal.image.SecretScreenMask.isSecret(text)) {
            com.shaft.gui.internal.image.SecretScreenMask.register(driver, element);
        }
    }

    private static byte[] takeScreenshot(DriverFactoryHelper driverFactoryHelper,
                                         ElementActionsHelper elementActionsHelper,
                                         WebElement element) {
        WebDriver driver = driverFactoryHelper.getDriver();
        byte[] screenshot = Screenshots.getType() == Screenshots.ELEMENT
                ? com.shaft.gui.internal.image.SecretScreenMask.maskedElement(driver,
                        () -> captureRawScreenshot(driverFactoryHelper, elementActionsHelper, element))
                : com.shaft.gui.internal.image.SecretScreenMask.masked(driver,
                        () -> captureRawScreenshot(driverFactoryHelper, elementActionsHelper, element));
        return appendShaftWatermark(screenshot);
    }

    private static byte[] captureRawScreenshot(DriverFactoryHelper driverFactoryHelper,
                                               ElementActionsHelper elementActionsHelper,
                                               WebElement element) {
        if (Screenshots.getType() == Screenshots.FULL) {
            return captureFullPageScreenshot(driverFactoryHelper, elementActionsHelper);
        }
        if (Screenshots.getType() == Screenshots.ELEMENT) {
            return captureElementOnlyScreenshot(driverFactoryHelper, element);
        }
        return ((TakesScreenshot) driverFactoryHelper.getDriver()).getScreenshotAs(OutputType.BYTES);
    }

    private static byte[] captureFullPageScreenshot(DriverFactoryHelper driverFactoryHelper,
                                                    ElementActionsHelper elementActionsHelper) {
        try {
            String skipped = Properties.visuals.screenshotParamsSkippedElementsFromScreenshot();
            if (skipped.isEmpty()) {
                return ScreenshotHelper.makeFullScreenshot(driverFactoryHelper.getDriver());
            }
            List<WebElement> skippedElements = new ArrayList<>();
            for (String locator : skipped.split(";")) {
                WebElement skippedElement = findUniqueElementIgnoringVisibility(
                        driverFactoryHelper, elementActionsHelper, By.xpath(locator));
                if (skippedElement != null) {
                    skippedElements.add(skippedElement);
                }
            }
            return ScreenshotHelper.makeFullScreenshot(
                    driverFactoryHelper.getDriver(), skippedElements.toArray(new WebElement[0]));
        } catch (Throwable throwable) {
            ReportManagerHelper.logDiscrete(throwable);
            return ((TakesScreenshot) driverFactoryHelper.getDriver()).getScreenshotAs(OutputType.BYTES);
        }
    }

    private static byte[] captureElementOnlyScreenshot(DriverFactoryHelper driverFactoryHelper, WebElement element) {
        try {
            return element.getScreenshotAs(OutputType.BYTES);
        } catch (Throwable throwable) {
            ReportManagerHelper.logDiscrete(throwable);
            return ((TakesScreenshot) driverFactoryHelper.getDriver()).getScreenshotAs(OutputType.BYTES);
        }
    }

    private static WebElement findUniqueElementIgnoringVisibility(DriverFactoryHelper driverFactoryHelper,
                                                                ElementActionsHelper elementActionsHelper,
                                                                By targetElementLocator) {
        List<Object> elementInformation = elementActionsHelper.getMatchingElementsInformation(
                driverFactoryHelper.getDriver(), targetElementLocator, false);
        return Integer.parseInt(elementInformation.getFirst().toString()) == 1
                ? (WebElement) elementInformation.get(1)
                : null;
    }

    private static byte[] takeAIHighlightedScreenshot(DriverFactoryHelper driverFactoryHelper,
                                                      ElementActionsHelper elementActionsHelper,
                                                      WebElement element,
                                                      boolean isPass) {
        Rectangle elementLocation;
        try {
            elementLocation = element.getRect();
        } catch (ClassCastException stringRect) {
            ReportManagerHelper.logDiscrete(stringRect);
            elementLocation = null;
        } catch (UnhandledAlertException unhandledAlertException) {
            ReportManagerHelper.logDiscrete(unhandledAlertException);
            return null;
        }
        byte[] src = takeScreenshot(driverFactoryHelper, elementActionsHelper, element);
        if (elementLocation == null) {
            return src;
        }
        return overlayAiHighlight(driverFactoryHelper, src, elementLocation, isPass);
    }

    private static byte[] overlayAiHighlight(DriverFactoryHelper driverFactoryHelper, byte[] src,
                                             Rectangle elementLocation, boolean isPass) {
        Color color = isPass ? new Color(67, 176, 42) : new Color(255, 0, 0);
        try {
            Dimension windowSize = safeDriverWindowSize(driverFactoryHelper);
            byte[] highlighted = windowSize != null
                    ? ImageProcessingActions.highlightElementInScreenshot(src, elementLocation, color, windowSize)
                    : ImageProcessingActions.highlightElementInScreenshot(src, elementLocation, color);
            return highlighted != null && highlighted.length > 0 ? highlighted : src;
        } catch (Exception highlightFailure) {
            ReportManagerHelper.logDiscrete(highlightFailure);
            return src;
        }
    }

    @Nullable
    private static Dimension safeDriverWindowSize(DriverFactoryHelper driverFactoryHelper) {
        try {
            var driver = driverFactoryHelper.getDriver();
            var manage = driver == null ? null : driver.manage();
            var window = manage == null ? null : manage.window();
            return window == null ? null : window.getSize();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static byte[] takeJavaScriptHighlightedScreenshot(DriverFactoryHelper driverFactoryHelper,
                                                              ElementActionsHelper elementActionsHelper,
                                                              WebElement element,
                                                              boolean isPass) {
        JavascriptExecutor js = (JavascriptExecutor) driverFactoryHelper.getDriver();
        String regularElementStyle = highlightElementAndReturnDefaultStyle(
                driverFactoryHelper.getDriver(), element, js, setHighlightedElementStyle(isPass));
        byte[] src = takeScreenshot(driverFactoryHelper, elementActionsHelper, element);
        AnimatedGifManager.startOrAppendToAnimatedGif(src, Properties.visuals.screenshotParamsWatermark());
        if (Properties.visuals.screenshotParamsHighlightMethod().equals("JavaScript") && js != null) {
            js.executeScript("arguments[0].setAttribute('style', arguments[1]);", element, regularElementStyle);
        }
        return src;
    }

    private static String highlightElementAndReturnDefaultStyle(WebDriver driver, WebElement element,
                                                                JavascriptExecutor js, String highlightedElementStyle) {
        String regularElementStyle = element.getDomProperty("style");
        if (regularElementStyle != null && !regularElementStyle.isEmpty()) {
            js.executeScript("arguments[0].style.cssText = arguments[1];", element,
                    regularElementStyle + highlightedElementStyle);
        } else {
            js.executeScript("arguments[0].setAttribute('style', arguments[1]);", element, highlightedElementStyle);
        }
        JavaScriptWaitManager.waitForLazyLoading(driver);
        return regularElementStyle;
    }

    static String setHighlightedElementStyle(boolean isPass) {
        String background = isPass ? "#46aad2" : "#FF0000";
        String backgroundColor = isPass ? "#A5D2A5" : "#FF0000";
        return "outline-offset:-3px !important; outline:3px solid #808080 !important; background:" + background
                + " !important; background-color:" + backgroundColor
                + " !important; color:#000000 !important; -webkit-transition: none !important; -moz-transition: none !important; -o-transition: none !important; transition: none !important;";
    }

    static void reportPass(DriverFactoryHelper driverFactoryHelper, ElementActionsHelper elementActionsHelper,
                           TraceEventRecorder.Event traceEvent, String action, String elementName,
                           ActionReportContext context, byte[] screenshot,
                           BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        report(driverFactoryHelper, elementActionsHelper, traceEvent, action, elementName,
                context, Status.PASSED, screenshot, null, Map.of(), failureWrapperFactory);
    }

    static void reportBroken(DriverFactoryHelper driverFactoryHelper, ElementActionsHelper elementActionsHelper,
                             TraceEventRecorder.Event traceEvent, String action, String elementName,
                             ActionReportContext context, byte[] screenshot, RuntimeException exception,
                             Map<String, Object> actionability,
                             BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        report(driverFactoryHelper, elementActionsHelper, traceEvent, action, elementName,
                context, Status.BROKEN, screenshot, exception, actionability, failureWrapperFactory);
    }

    static void report(DriverFactoryHelper driverFactoryHelper, ElementActionsHelper elementActionsHelper,
                       TraceEventRecorder.Event traceEvent, String action, String elementName,
                       ActionReportContext context, Status status, byte[] screenshot,
                       RuntimeException exception, Map<String, Object> actionability,
                       BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        TraceEventRecorder.Event event = traceEvent == null && !elementActionsHelper.isSilent()
                ? TraceEventRecorder.start("element", action, context.locator(), driverFactoryHelper.getDriver())
                : traceEvent;
        StringBuilder stepName = new StringBuilder(createStepName(action, elementName, context));
        String traceMessage = createTraceMessage(action, elementName, context);
        if (!status.equals(Status.PASSED)) {
            stepName.append(" is ").append(status.name().toLowerCase());
        }
        if (elementActionsHelper.isSilent()) {
            reportSilentAction(driverFactoryHelper, event, stepName, traceMessage, action, elementName,
                    context, status, screenshot, exception, actionability, failureWrapperFactory);
            return;
        }
        updateAllureStepForAction(action, elementName, context, stepName.toString(), event, screenshot);
        finishAllureAndTrace(driverFactoryHelper, event, stepName.toString(), traceMessage, action,
                elementName, context, status, screenshot, exception, actionability, failureWrapperFactory);
    }

    private static void reportSilentAction(DriverFactoryHelper driverFactoryHelper, TraceEventRecorder.Event event,
                                           StringBuilder stepName, String traceMessage, String action,
                                           String elementName, ActionReportContext context, Status status,
                                           byte[] screenshot, RuntimeException exception,
                                           Map<String, Object> actionability,
                                           BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        ReportManager.logDiscrete(stepName.toString(), Status.PASSED.equals(status) ? Level.DEBUG : Level.ERROR);
        TraceEventRecorder.finish(event, Status.PASSED.equals(status) ? "passed" : "failed", traceMessage, exception,
                traceMetadata(driverFactoryHelper, elementName, context, status), screenshotSummary(screenshot, action),
                Status.PASSED.equals(status) ? Map.of() : actionability);
        if (exception != null) {
            throw failureWrapperFactory.apply(createFailureMessageWithCausedBy(exception), exception);
        }
    }

    private static void updateAllureStepForAction(String action, String elementName, ActionReportContext context,
                                                  String stepName, TraceEventRecorder.Event event, byte[] screenshot) {
        Allure.getLifecycle().updateStep(update -> update.setName(stepName));
        if (context.hasLocator()) {
            updateActionStepMetadata(context);
        }
        if ("TYPE_SECURELY".equals(action)) {
            maskSecureTypingParameter();
        }
        if (screenshot != null) {
            attachScreenshotToAllureAndTrace(event, action, elementName, screenshot);
        }
    }

    private static void maskSecureTypingParameter() {
        Allure.getLifecycle().updateStep(update -> {
            var params = update.getParameters();
            params.forEach(parameter -> {
                if ("text".equals(parameter.getName())) {
                    parameter.setValue("********");
                }
            });
            update.setParameters(params);
        });
    }

    private static void attachScreenshotToAllureAndTrace(TraceEventRecorder.Event event, String action,
                                                         String elementName, byte[] screenshot) {
        long profilerStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        AllureAttachments.add(SCREENSHOT_ATTACHMENT_FORMATTER.format(ZonedDateTime.now()) + "_"
                        + JavaHelper.convertToSentenceCase(action) + "_" + JavaHelper.removeSpecialCharacters(elementName),
                "image/png", new ByteArrayInputStream(screenshot), ".png");
        TraceEventRecorder.recordScreenshot(event, screenshot);
        if (profilerStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("report attachment", action,
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerStart));
        }
    }

    private static void finishAllureAndTrace(DriverFactoryHelper driverFactoryHelper, TraceEventRecorder.Event event,
                                             String stepName, String traceMessage, String action,
                                             String elementName, ActionReportContext context, Status status,
                                             byte[] screenshot, RuntimeException exception,
                                             Map<String, Object> actionability,
                                             BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        if (Status.PASSED.equals(status)) {
            ReportManager.logDiscrete(stepName);
            TraceEventRecorder.finish(event, "passed", traceMessage, null,
                    traceMetadata(driverFactoryHelper, elementName, context, status), screenshotSummary(screenshot, action));
            return;
        }
        ReportManager.logDiscrete(stepName, Level.ERROR);
        Allure.getLifecycle().updateStep(update -> update.setStatus(status));
        Allure.getLifecycle().updateTest(update -> update.setStatus(Status.FAILED));
        RuntimeException reportedException = buildReportedException(exception, failureWrapperFactory);
        TraceEventRecorder.finish(event, "failed", traceMessage, exception,
                traceMetadata(driverFactoryHelper, elementName, context, status),
                screenshotSummary(screenshot, action), actionability);
        if (reportedException != null) {
            throw reportedException;
        }
    }

    @Nullable
    private static RuntimeException buildReportedException(RuntimeException exception,
                                                           BiFunction<String, Throwable, RuntimeException> failureWrapperFactory) {
        if (exception == null) {
            return null;
        }
        Allure.getLifecycle().updateStep(update -> {
            StatusDetails details = update.getStatusDetails() == null ? new StatusDetails() : update.getStatusDetails();
            details.setTrace(mergeStatusTrace(details, exception));
            update.setStatusDetails(details);
        });
        return failureWrapperFactory.apply(createFailureMessageWithCausedBy(exception), exception);
    }

    private static String createStepName(String action, String elementName, ActionReportContext context) {
        String actionName = JavaHelper.convertToSentenceCase(action).replaceAll("\\s+", " ");
        String value = context.stepValue();
        if (context.hasStepValue() && !value.isBlank()) {
            String stepName = actionName + " \"" + value + "\"";
            if (shouldAppendElementNameToTypedStep(action) && context.hasStepTarget()) {
                stepName += " into \"" + context.elementName() + "\"";
            }
            return stepName;
        }
        return actionName + " \"" + elementName + "\"";
    }

    private static boolean shouldAppendElementNameToTypedStep(String action) {
        return "TYPE".equals(action)
                || "TYPE_APPEND".equals(action)
                || "TYPE_SECURELY".equals(action)
                || "JAVASCRIPT_SET_VALUE".equals(action);
    }

    private static String createTraceMessage(String action, String elementName, ActionReportContext context) {
        String actionName = JavaHelper.convertToSentenceCase(action).replaceAll("\\s+", " ");
        if (shouldAppendElementNameToTypedStep(action) && context.hasStepTarget()) {
            return actionName + " into \"" + context.elementName() + "\"";
        }
        if (elementName == null || elementName.isBlank()) {
            return actionName;
        }
        return actionName + " \"" + elementName + "\"";
    }

    private static Map<String, String> traceMetadata(DriverFactoryHelper driverFactoryHelper, String elementName,
                                                     ActionReportContext context, Status status) {
        Map<String, String> metadata = new LinkedHashMap<>();
        metadata.put("allureStatus", status.name().toLowerCase());
        if (elementName != null && !elementName.isBlank()) {
            metadata.put("elementName", elementName);
        }
        if (context.hasElementName()) {
            metadata.put("resolvedElementName", context.elementName());
        }
        metadata.putAll(MobileTraceMetadata.mobileMetadata(driverFactoryHelper.getDriver(), !Status.PASSED.equals(status)));
        return metadata;
    }

    private static List<String> screenshotSummary(byte[] screenshot, String action) {
        if (screenshot == null) {
            return List.of();
        }
        return List.of("screenshot - " + JavaHelper.convertToSentenceCase(action) + " (" + screenshot.length + " bytes)");
    }

    private static void updateActionStepMetadata(ActionReportContext context) {
        Allure.getLifecycle().updateStep(update -> {
            List<Parameter> parameters = update.getParameters() == null
                    ? new ArrayList<>() : new ArrayList<>(update.getParameters());
            parameters.removeIf(parameter -> "locator".equals(parameter.getName())
                    || "elementLocator".equals(parameter.getName())
                    || "elementName".equals(parameter.getName())
                    || "txt".equals(parameter.getName())
                    || "element name".equals(parameter.getName()));
            parameters.add(new Parameter().setName("locator").setValue(context.locator()));
            if (context.hasElementName()) {
                parameters.add(new Parameter().setName("element name").setValue(context.elementName()));
            }
            update.setParameters(parameters);
            update.setDescription("locator: " + context.locator()
                    + (context.hasElementName() ? System.lineSeparator() + "element name: " + context.elementName() : ""));
        });
    }

    static String reportingAccessibleName(WebElement element, boolean mobileNative) {
        if (mobileNative) {
            String name = element.getAttribute("name");
            return name == null ? "" : name;
        }
        try {
            String name = element.getAccessibleName();
            return name == null ? "" : name;
        } catch (WebDriverException ignored) {
            return "";
        }
    }

    static NoSuchElementException createDragAndDropDestinationNotFoundException(By destinationLocator,
                                                                               NoSuchElementException rootCauseException) {
        return new NoSuchElementException("Failed to perform drag and drop because the destination element could not be located using "
                + JavaHelper.formatLocatorToString(destinationLocator) + ".", rootCauseException);
    }

    static WebElement chooseDragAndDropElement(List<WebElement> elements, By locator, String role) {
        if (elements == null || elements.isEmpty()) {
            throw createDragAndDropElementNotFoundException(locator, role,
                    new NoSuchElementException("No " + role + " element was found."));
        }
        for (WebElement element : elements) {
            if (isDisplayedSafely(element)) {
                return element;
            }
        }
        throw createDragAndDropElementNotFoundException(locator, role,
                new NoSuchElementException("Found " + elements.size() + " " + role + " element(s), but none are displayed."));
    }

    static WebElement chooseBestEffortDisplayedElement(List<WebElement> elements) {
        if (elements == null || elements.isEmpty()) {
            throw new NoSuchElementException("No elements were found.");
        }
        for (WebElement element : elements) {
            if (isDisplayedSafely(element)) {
                return element;
            }
        }
        return elements.getFirst();
    }

    static boolean hasDisplayedElement(List<WebElement> elements) {
        if (elements == null || elements.isEmpty()) {
            return false;
        }
        for (WebElement element : elements) {
            if (isDisplayedSafely(element)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isDisplayedSafely(WebElement element) {
        try {
            return element.isDisplayed();
        } catch (WebDriverException ignored) {
            return false;
        }
    }

    static Optional<WebElement> uniqueDisplayedAndEnabledElement(List<WebElement> elements) {
        return ElementActionsHelper.uniqueDisplayedAndEnabledElement(elements);
    }

    static void narrowOrHealOrThrowWhenAmbiguous(WebDriver driver, By locator, String action,
                                                 AtomicReference<List<WebElement>> foundElements,
                                                 AtomicReference<HealingResolution> healingResolution,
                                                 boolean lastResortNarrowingAllowed,
                                                 String settledSuffix) {
        int matchCountBeforeNarrowing = foundElements.get().size();
        Optional<WebElement> uniqueActionable = lastResortNarrowingAllowed
                ? uniqueDisplayedAndEnabledElement(foundElements.get())
                : Optional.empty();
        if (uniqueActionable.isPresent()) {
            ReportManager.logDiscrete("Locator " + JavaHelper.formatLocatorToString(locator)
                    + " matched " + matchCountBeforeNarrowing + " elements" + settledSuffix
                    + "; auto-resolved to the only displayed and enabled one after the identification timeout was exhausted.");
            foundElements.set(List.of(uniqueActionable.get()));
            return;
        }
        if (lastResortNarrowingAllowed && tryHealAmbiguousLocator(
                driver, locator, action, matchCountBeforeNarrowing, settledSuffix, foundElements, healingResolution)) {
            return;
        }
        throw new MultipleElementsFoundException();
    }

    private static boolean tryHealAmbiguousLocator(WebDriver driver, By locator, String action,
                                                   int matchCountBeforeNarrowing, String settledSuffix,
                                                   AtomicReference<List<WebElement>> foundElements,
                                                   AtomicReference<HealingResolution> healingResolution) {
        Optional<HealingResolution> healed = HealingManager.resolve(
                driver, locator, action, true,
                LocatorBuilder.getIFrameLocator().get(),
                ShadowLocatorBuilder.shadowDomLocator.get(),
                ShadowLocatorBuilder.cssSelector.get());
        if (healed.isEmpty()) {
            return false;
        }
        ReportManager.logDiscrete("Locator " + JavaHelper.formatLocatorToString(locator)
                + " matched " + matchCountBeforeNarrowing + " elements" + settledSuffix
                + " and could not be narrowed to a single displayed and enabled match;"
                + " SHAFT Heal resolved it from prior history instead.");
        healingResolution.set(healed.get());
        foundElements.set(healed.get().elements());
        return true;
    }

    static boolean isCausedByAmbiguousLocator(Throwable exception) {
        return ElementActionsHelper.isCausedByAmbiguousLocator(exception);
    }

    private static NoSuchElementException createDragAndDropElementNotFoundException(By locator, String role,
                                                                                    NoSuchElementException rootCauseException) {
        return new NoSuchElementException("Failed to perform drag and drop because the " + role + " element could not be located using "
                + JavaHelper.formatLocatorToString(locator) + ".", rootCauseException);
    }

    static Sequence buildTouchDragAndDropSequence(Rectangle sourceElementRectangle, Rectangle destinationElementRectangle) {
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        Sequence dragAndDrop = new Sequence(finger, 0);
        PointerInput.Origin VIEW = PointerInput.Origin.viewport();
        dragAndDrop.addAction(finger.createPointerMove(Duration.ZERO, VIEW,
                sourceElementRectangle.getX() + sourceElementRectangle.getWidth() / 2,
                sourceElementRectangle.getY() + sourceElementRectangle.getHeight() / 2));
        dragAndDrop.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        dragAndDrop.addAction(new Pause(finger, DEFAULT_PAUSE_DURATION));
        dragAndDrop.addAction(finger.createPointerMove(DEFAULT_PAUSE_DURATION, VIEW,
                destinationElementRectangle.getX() + destinationElementRectangle.getWidth() / 2,
                destinationElementRectangle.getY() + destinationElementRectangle.getHeight() / 2));
        dragAndDrop.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        return dragAndDrop;
    }

    static void executeMobileDragAndDrop(AppiumDriver appiumDriver, WebElement sourceElement, WebElement destinationElement) {
        try {
            String sourceElementId = mobileElementId(sourceElement);
            if (sourceElementId != null) {
                appiumDriver.executeScript("mobile: dragGesture",
                        createDragGestureParameters(sourceElementId, destinationElement.getRect()));
                return;
            }
        } catch (WebDriverException ignored) {
            // fallback to W3C actions sequence
        }
        appiumDriver.perform(List.of(buildTouchDragAndDropSequence(sourceElement.getRect(), destinationElement.getRect())));
    }

    static Map<String, Object> createDragGestureParameters(String sourceElementId, Rectangle destinationElementRectangle) {
        return Map.of(
                "elementId", sourceElementId,
                "endX", destinationElementRectangle.getX() + destinationElementRectangle.getWidth() / 2,
                "endY", destinationElementRectangle.getY() + destinationElementRectangle.getHeight() / 2
        );
    }

    static void logDragAndDropTrace(String details) {
        ReportManager.logDiscrete("[DRAG_AND_DROP_TRACE] " + details);
    }

    static String mergeStatusTrace(StatusDetails details, RuntimeException exception) {
        String formattedExceptionTrace = ReportManagerHelper.formatStackTraceToLogEntry(exception).trim();
        String existingTrace = details.getTrace();
        if (existingTrace == null || existingTrace.isBlank()) {
            return formattedExceptionTrace;
        }
        return (existingTrace + System.lineSeparator() + formattedExceptionTrace).trim();
    }

    static String createFailureMessageWithCausedBy(RuntimeException exception) {
        String rootCause = FailureReporter.getRootCause(exception).trim();
        Throwable cause = exception.getCause();
        if (cause == null) {
            return rootCause;
        }
        String causeMessage = cause.getMessage() == null ? "" : cause.getMessage().trim();
        String causedBySection = "Caused by: " + cause.getClass().getName() + (causeMessage.isEmpty() ? "" : ": " + causeMessage);
        return (rootCause + System.lineSeparator() + causedBySection).trim();
    }

    @Nullable
    private static String mobileElementId(WebElement element) {
        if (element instanceof AppiumWebElement appiumElement) {
            return appiumElement.getId();
        }
        if (element instanceof org.openqa.selenium.remote.RemoteWebElement remote) {
            return remote.getId();
        }
        return null;
    }
}
