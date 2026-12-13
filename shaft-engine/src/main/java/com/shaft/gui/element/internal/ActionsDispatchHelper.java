package com.shaft.gui.element.internal;

import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.element.internal.interaction.ClickStrategies;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.element.internal.interaction.ElementKind;
import com.shaft.gui.element.internal.interaction.IosXcuiAttributeNames;
import com.shaft.gui.element.internal.interaction.TypeStrategies;
import com.shaft.gui.internal.healing.HealingManager;
import com.shaft.gui.internal.healing.HealingResolution;
import com.shaft.gui.internal.locator.Locator;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.properties.internal.Properties;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.internal.support.JavaScriptHelper;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.TraceEventRecorder;
import io.appium.java_client.AppiumDriver;
import org.openqa.selenium.By;
import org.openqa.selenium.ElementNotInteractableException;
import org.openqa.selenium.InvalidArgumentException;
import org.openqa.selenium.InvalidElementStateException;
import org.openqa.selenium.JavascriptException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Keys;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Locatable;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;
import org.openqa.selenium.support.locators.RelativeLocator;
import org.openqa.selenium.support.pagefactory.ByAll;
import org.openqa.selenium.support.ui.Select;

import java.io.File;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.AtomicReferenceArray;
import java.util.function.BiFunction;
import java.util.function.Function;

/**
 * Package-private decomposed dispatcher for {@link Actions#performAction}.
 */
final class ActionsDispatchHelper {

    @FunctionalInterface
    private interface ActionHandler {
        void execute(ActionContext ctx);
    }

    private static final class ActionContext {
        final DriverFactoryHelper driverFactoryHelper;
        final ElementActionsHelper elementActionsHelper;
        final AtomicLong actionEvidenceNanos;
        final AtomicInteger actionStaleRetries;
        final String actionName;
        final By locator;
        final Object data;
        final long profilerStart;
        final TraceEventRecorder.Event traceEvent;
        final BiFunction<String, Throwable, RuntimeException> failureWrapperFactory;
        final Function<String, RuntimeException> ambiguousDescendantFactory;
        final Runnable mobileScrollIntoViewCallback;

        final AtomicReference<String> output = new AtomicReference<>("");
        final AtomicReference<String> accessibleName;
        final AtomicReference<ActionsSupport.ActionReportContext> reportContext;
        final AtomicReferenceArray<byte[]> screenshot = new AtomicReferenceArray<>(1);
        final AtomicReference<List<WebElement>> foundElements = new AtomicReference<>();
        final AtomicReference<WebElement> resolvedTargetElement = new AtomicReference<>();
        final ActionsSupport.FlakeProfileContext flakeProfile;
        final AtomicReference<HealingResolution> healingResolution = new AtomicReference<>();
        final AtomicReference<HealingResolution> secondaryHealingResolution = new AtomicReference<>();
        final AtomicReference<By> secondaryLocator = new AtomicReference<>();
        final AtomicBoolean lastResortNarrowingAllowed = new AtomicBoolean(false);
        final AtomicInteger consecutiveDisabledClicks = new AtomicInteger(0);
        final MobileCrashDetector.Monitor crashMonitor = new MobileCrashDetector.Monitor();
        WebDriver driver;
        boolean mobileNativeExecution;
        boolean windowsDesktopExecution;
        boolean lazyLoadingActivityObserved;

        ActionContext(DriverFactoryHelper driverFactoryHelper,
                      ElementActionsHelper elementActionsHelper,
                      AtomicLong actionEvidenceNanos,
                      AtomicInteger actionStaleRetries,
                      String actionName,
                      By locator,
                      Object data,
                      long profilerStart,
                      TraceEventRecorder.Event traceEvent,
                      BiFunction<String, Throwable, RuntimeException> failureWrapperFactory,
                      Function<String, RuntimeException> ambiguousDescendantFactory,
                      Runnable mobileScrollIntoViewCallback) {
            this.driverFactoryHelper = driverFactoryHelper;
            this.elementActionsHelper = elementActionsHelper;
            this.actionEvidenceNanos = actionEvidenceNanos;
            this.actionStaleRetries = actionStaleRetries;
            this.actionName = actionName;
            this.locator = locator;
            this.data = data;
            this.profilerStart = profilerStart;
            this.traceEvent = traceEvent;
            this.failureWrapperFactory = failureWrapperFactory;
            this.ambiguousDescendantFactory = ambiguousDescendantFactory;
            this.mobileScrollIntoViewCallback = mobileScrollIntoViewCallback;
            String initialName = JavaHelper.formatLocatorToString(locator);
            this.accessibleName = new AtomicReference<>(initialName);
            this.reportContext = new AtomicReference<>(
                    ActionsSupport.ActionReportContext.from(actionName, locator, data, initialName));
            this.flakeProfile = new ActionsSupport.FlakeProfileContext(
                    actionName, locator, profilerStart, foundElements);
        }

        WebElement firstElement() {
            return foundElements.get().getFirst();
        }
    }

    private static final Map<String, ActionHandler> HANDLERS = Map.ofEntries(
            Map.entry("HOVER", ctx -> new org.openqa.selenium.interactions.Actions(ctx.driver)
                    .pause(ActionsSupport.DEFAULT_PAUSE_DURATION).moveToElement(ctx.firstElement()).perform()),
            Map.entry("CLICK", ActionsDispatchHelper::executeClassifiedClick),
            Map.entry("JAVASCRIPT_CLICK", ActionsDispatchHelper::executeJavascriptClick),
            Map.entry("CLICK_AND_HOLD", ActionsDispatchHelper::executeClickAndHold),
            Map.entry("DOUBLE_CLICK", ActionsDispatchHelper::executeDoubleClick),
            Map.entry("TYPE", ActionsDispatchHelper::executeType),
            Map.entry("TYPE_SECURELY", ActionsDispatchHelper::executeType),
            Map.entry("TYPE_APPEND", ActionsDispatchHelper::executeTypeAppend),
            Map.entry("JAVASCRIPT_SET_VALUE", ActionsDispatchHelper::executeJavascriptSetValue),
            Map.entry("CLEAR", ActionsDispatchHelper::executeClear),
            Map.entry("SCROLL_TO_ELEMENT", ActionsDispatchHelper::executeScrollToElement),
            Map.entry("SELECT", ctx -> selectValue(ctx, ctx.firstElement(), ctx.locator, String.valueOf(ctx.data))),
            Map.entry("SUBMIT_FORM_USING_JAVASCRIPT", ActionsDispatchHelper::executeSubmitForm),
            Map.entry("SWITCH_TO_IFRAME", ActionsDispatchHelper::executeSwitchToIframe),
            Map.entry("TYPE_FILE_LOCATION_FOR_UPLOAD",
                    ctx -> typeFileLocationForUpload(ctx, ctx.firstElement(), ctx.locator, String.valueOf(ctx.data))),
            Map.entry("DRAG_AND_DROP", ActionsDispatchHelper::executeDragAndDrop),
            Map.entry("DRAG_AND_DROP_BY_OFFSET", ActionsDispatchHelper::executeDragAndDropByOffset),
            Map.entry("DROP_FILE_TO_UPLOAD", ActionsDispatchHelper::executeDropFileToUpload),
            Map.entry("GET_ATTRIBUTE", ctx -> ActionsSupport.readOrDropStale(ctx.foundElements,
                    () -> ctx.output.set(IosXcuiAttributeNames.readAttribute(
                            ActionsSupport.firstFound(ctx.foundElements), String.valueOf(ctx.data))))),
            Map.entry("GET_DOM_ATTRIBUTE", ctx -> ActionsSupport.readOrDropStale(ctx.foundElements,
                    () -> ctx.output.set(IosXcuiAttributeNames.readDomAttribute(
                            ActionsSupport.firstFound(ctx.foundElements), String.valueOf(ctx.data))))),
            Map.entry("GET_DOM_PROPERTY", ctx -> ctx.output.set(ctx.firstElement().getDomProperty((String) ctx.data))),
            Map.entry("GET_CSS_VALUE", ctx -> ctx.output.set(ctx.firstElement().getCssValue((String) ctx.data))),
            Map.entry("GET_NAME", ctx -> ctx.output.set(ctx.firstElement().getAccessibleName())),
            Map.entry("GET_IS_DISPLAYED", ctx -> ActionsSupport.readOrDropStale(ctx.foundElements,
                    () -> ctx.output.set(String.valueOf(ActionsSupport.firstFound(ctx.foundElements).isDisplayed())))),
            Map.entry("GET_IS_ENABLED", ctx -> ActionsSupport.readOrDropStale(ctx.foundElements,
                    () -> ctx.output.set(String.valueOf(ActionsSupport.firstFound(ctx.foundElements).isEnabled())))),
            Map.entry("GET_IS_SELECTED", ctx -> ActionsSupport.readOrDropStale(ctx.foundElements,
                    () -> ctx.output.set(String.valueOf(ActionsSupport.firstFound(ctx.foundElements).isSelected())))),
            Map.entry("GET_TEXT", ActionsDispatchHelper::executeGetText),
            Map.entry("GET_SELECTED_TEXT", ActionsDispatchHelper::executeGetSelectedText),
            Map.entry("CLIPBOARD_COPY",
                    ctx -> ctx.firstElement().sendKeys(Keys.chord(Keys.CONTROL, "a"), Keys.chord(Keys.CONTROL, "c"), Keys.ARROW_RIGHT)),
            Map.entry("CLIPBOARD_CUT",
                    ctx -> ctx.firstElement().sendKeys(Keys.chord(Keys.CONTROL, "a"), Keys.chord(Keys.CONTROL, "x"), Keys.ARROW_RIGHT)),
            Map.entry("CLIPBOARD_PASTE",
                    ctx -> ctx.firstElement().sendKeys(Keys.chord(Keys.CONTROL, "v"), Keys.ARROW_RIGHT)),
            Map.entry("CLIPBOARD_DELETE",
                    ctx -> ctx.firstElement().sendKeys(Keys.chord(Keys.CONTROL, "a"), Keys.BACK_SPACE, Keys.ARROW_RIGHT))
    );

    private ActionsDispatchHelper() {
    }

    static String performAction(DriverFactoryHelper driverFactoryHelper,
                                ElementActionsHelper elementActionsHelper,
                                AtomicLong actionEvidenceNanos,
                                AtomicInteger actionStaleRetries,
                                String actionName,
                                By locator,
                                Object data,
                                BiFunction<String, Throwable, RuntimeException> failureWrapperFactory,
                                Function<String, RuntimeException> ambiguousDescendantFactory,
                                Runnable mobileScrollIntoViewCallback) {
        long profilerStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        if (profilerStart != 0L) {
            actionEvidenceNanos.set(0L);
            actionStaleRetries.set(0);
        }
        TraceEventRecorder.Event traceEvent = elementActionsHelper.isSilent()
                ? null
                : TraceEventRecorder.start("element", actionName, locator, driverFactoryHelper.getDriver());
        ActionContext ctx = new ActionContext(driverFactoryHelper, elementActionsHelper,
                actionEvidenceNanos, actionStaleRetries, actionName, locator, data, profilerStart,
                traceEvent, failureWrapperFactory, ambiguousDescendantFactory, mobileScrollIntoViewCallback);
        try {
            waitWithLastResortNarrowing(ctx);
        } catch (RuntimeException exception) {
            handleActionFailure(ctx, exception);
        }
        ActionsSupport.recordFlakeProfile(actionEvidenceNanos, actionStaleRetries, ctx.flakeProfile, true);
        ActionsSupport.reportPass(driverFactoryHelper, elementActionsHelper, traceEvent,
                actionName, ctx.accessibleName.get(), ctx.reportContext.get(), ctx.screenshot.get(0),
                failureWrapperFactory);
        return ctx.output.get();
    }

    private static void waitWithLastResortNarrowing(ActionContext ctx) {
        try {
            new SynchronizationManager(ctx.driverFactoryHelper.getDriver())
                    .fluentWait(true).until(d -> attemptOnce(ctx, d));
        } catch (RuntimeException timeoutFailure) {
            if (!ActionsSupport.isCausedByAmbiguousLocator(timeoutFailure)) {
                throw timeoutFailure;
            }
            ctx.lastResortNarrowingAllowed.set(true);
            try {
                attemptOnce(ctx, ctx.driverFactoryHelper.getDriver());
            } catch (RuntimeException lastResortFailure) {
                lastResortFailure.addSuppressed(timeoutFailure);
                throw lastResortFailure;
            }
        }
    }

    private static boolean attemptOnce(ActionContext ctx, WebDriver d) {
        ctx.driver = d;
        ctx.resolvedTargetElement.set(null);
        ctx.flakeProfile.waitLoops.incrementAndGet();
        locateAndValidateTarget(ctx);
        prepareElementContext(ctx);
        runActionHandler(ctx);
        recordSuccessHealing(ctx);
        return true;
    }

    private static void locateAndValidateTarget(ActionContext ctx) {
        ctx.flakeProfile.locatorLookups.incrementAndGet();
        long profilerLocateStart = ctx.profilerStart != 0L ? System.nanoTime() : 0L;
        ActionsSupport.ElementLookup lookup = ActionsSupport.findAllElements(
                ctx.driverFactoryHelper, ctx.actionStaleRetries, ctx.locator, ctx.actionName);
        if (profilerLocateStart != 0L) {
            ctx.flakeProfile.locateNanos.addAndGet(System.nanoTime() - profilerLocateStart);
        }
        ctx.foundElements.set(lookup.elements());
        ctx.healingResolution.set(lookup.healingResolution());
        if (lookup.healingAttempted()) {
            ctx.flakeProfile.healingAttempted.set(true);
        }
        if (ctx.foundElements.get().isEmpty()) {
            ctx.crashMonitor.checkOnEmptyLookup(ctx.driver, ctx.locator);
            throw new NoSuchElementException("Cannot locate an element using " + JavaHelper.formatLocatorToString(ctx.locator));
        }
        enforceUniqueness(ctx, ctx.actionName, "");
        if (ctx.healingResolution.get() == null) {
            HealingManager.observe(ctx.driver, ctx.locator, ctx.foundElements.get(), ctx.actionName,
                    LocatorBuilder.getIFrameLocator().get(), ShadowLocatorBuilder.shadowDomLocator.get(),
                    ShadowLocatorBuilder.cssSelector.get());
        }
    }

    private static void enforceUniqueness(ActionContext ctx, String lookupActionName, String settledSuffix) {
        if (ctx.foundElements.get().size() > 1
                && Properties.flags.forceCheckElementLocatorIsUnique()
                && !(ctx.locator instanceof RelativeLocator.RelativeBy)
                && !(ctx.locator instanceof ByAll)) {
            ActionsSupport.narrowOrHealOrThrowWhenAmbiguous(ctx.driver, ctx.locator, lookupActionName,
                    ctx.foundElements, ctx.healingResolution, ctx.lastResortNarrowingAllowed.get(), settledSuffix);
        }
    }

    private static void prepareElementContext(ActionContext ctx) {
        ctx.mobileNativeExecution = DriverFactoryHelper.isMobileNativeExecution();
        ctx.windowsDesktopExecution = DriverFactoryHelper.isWindowsAppiumExecution();
        if (Properties.reporting.captureElementName()) {
            String fetched = ActionsSupport.reportingAccessibleName(ctx.firstElement(), ctx.mobileNativeExecution);
            if (fetched != null && !fetched.isEmpty()) {
                ctx.accessibleName.set(fetched.trim());
            }
        }
        ctx.reportContext.set(ActionsSupport.ActionReportContext.from(
                ctx.actionName, ctx.locator, ctx.data, ctx.accessibleName.get()));
        scrollBeforeAction(ctx);
        ctx.lazyLoadingActivityObserved = probeLazyLoadingActivity(ctx.driver);
        refreshIfLazyLoadingActive(ctx);
        if (ctx.lazyLoadingActivityObserved && !ctx.mobileNativeExecution
                && shouldCheckNativeActionability(ctx.actionName, ctx.locator)) {
            ensureNativeActionTargetIsReady(ctx.firstElement(), ctx.actionName);
        }
    }

    private static void scrollBeforeAction(ActionContext ctx) {
        if (ctx.mobileNativeExecution) {
            return;
        }
        WebElement scrollTarget = ctx.firstElement();
        if (ctx.driver instanceof JavascriptExecutor) {
            com.shaft.gui.element.internal.WebScroll.scrollIntoView(ctx.driver, scrollTarget);
        } else if (ctx.driver instanceof Locatable locatable) {
            try {
                locatable.getCoordinates().inViewPort();
            } catch (Throwable ignored) {
                // Best-effort pre-action scroll. The action still runs.
            }
        }
    }

    private static boolean probeLazyLoadingActivity(WebDriver driver) {
        try {
            return JavaScriptWaitManager.waitForLazyLoadingAndDetectActivity(driver);
        } catch (RuntimeException ignored) {
            return false;
        }
    }

    private static void refreshIfLazyLoadingActive(ActionContext ctx) {
        if (!ctx.lazyLoadingActivityObserved || ctx.mobileNativeExecution
                || !shouldRefreshElementAfterLazyLoading(ctx.actionName, ctx.locator)) {
            return;
        }
        ctx.flakeProfile.locatorLookups.incrementAndGet();
        long profilerRefreshLocateStart = ctx.profilerStart != 0L ? System.nanoTime() : 0L;
        ActionsSupport.ElementLookup refreshed = ActionsSupport.findAllElements(
                ctx.driverFactoryHelper, ctx.actionStaleRetries, ctx.locator, ctx.actionName + "_READY");
        if (profilerRefreshLocateStart != 0L) {
            ctx.flakeProfile.locateNanos.addAndGet(System.nanoTime() - profilerRefreshLocateStart);
        }
        ctx.foundElements.set(refreshed.elements());
        if (refreshed.healingResolution() != null) {
            ctx.healingResolution.set(refreshed.healingResolution());
        }
        if (refreshed.healingAttempted()) {
            ctx.flakeProfile.healingAttempted.set(true);
        }
        if (ctx.foundElements.get().isEmpty()) {
            throw new NoSuchElementException("Cannot locate an element using " + JavaHelper.formatLocatorToString(ctx.locator));
        }
        enforceUniqueness(ctx, ctx.actionName + "_READY", " after lazy-loading settled");
    }

    private static void runActionHandler(ActionContext ctx) {
        long profilerActionStart = ctx.profilerStart != 0L ? System.nanoTime() : 0L;
        long profilerEvidenceBefore = ctx.profilerStart != 0L ? ctx.actionEvidenceNanos.get() : 0L;
        try {
            ActionHandler handler = HANDLERS.get(ctx.actionName);
            if (handler == null) {
                throw new IllegalArgumentException("Unsupported element action: " + ctx.actionName);
            }
            handler.execute(ctx);
            if (ctx.screenshot.get(0) == null) {
                WebElement resolved = ctx.resolvedTargetElement.get();
                WebElement target = resolved != null ? resolved : ctx.firstElement();
                ctx.screenshot.set(0, takeActionScreenshot(ctx, target));
            }
        } finally {
            if (profilerActionStart != 0L) {
                long evidenceDuringAction = ctx.actionEvidenceNanos.get() - profilerEvidenceBefore;
                ctx.flakeProfile.actionNanos.addAndGet(
                        Math.max(0L, System.nanoTime() - profilerActionStart - evidenceDuringAction));
            }
        }
    }

    private static void recordSuccessHealing(ActionContext ctx) {
        HealingManager.recordOutcome(ctx.driver, ctx.healingResolution.get(), ctx.locator, ctx.actionName, true, "");
        HealingManager.recordOutcome(ctx.driver, ctx.secondaryHealingResolution.get(),
                ctx.secondaryLocator.get(), ctx.actionName + "_DESTINATION", true, "");
    }

    private static void handleActionFailure(ActionContext ctx, RuntimeException exception) {
        WebDriver driver = ctx.driverFactoryHelper.getDriver();
        String causeName = exception.getClass().getSimpleName();
        HealingManager.recordOutcome(driver, ctx.healingResolution.get(), ctx.locator, ctx.actionName, false, causeName);
        HealingManager.recordOutcome(driver, ctx.secondaryHealingResolution.get(),
                ctx.secondaryLocator.get(), ctx.actionName + "_DESTINATION", false, causeName);
        WebElement resolved = ctx.resolvedTargetElement.get();
        List<WebElement> diagnosticElements = resolved != null ? List.of(resolved) : ctx.foundElements.get();
        Map<String, Object> actionability = ctx.traceEvent != null && ctx.traceEvent.enabled()
                ? ElementActionabilityDiagnostics.collect(ctx.locator, driver, diagnosticElements, exception)
                : Map.of();
        captureFailureScreenshotBestEffort(ctx, diagnosticElements, exception);
        FailureEvidence.attach(ctx.locator, driver, diagnosticElements, exception,
                actionability, ctx.screenshot.get(0) != null);
        ActionsSupport.recordFlakeProfile(ctx.actionEvidenceNanos, ctx.actionStaleRetries, ctx.flakeProfile, false);
        reportBrokenPreservingOriginalFailure(ctx, exception, actionability);
    }

    private static void captureFailureScreenshotBestEffort(ActionContext ctx,
                                                           List<WebElement> diagnosticElements,
                                                           RuntimeException exception) {
        WebElement primaryTarget = (diagnosticElements != null && diagnosticElements.size() == 1)
                ? diagnosticElements.getFirst() : null;
        try {
            ctx.screenshot.set(0, ActionsSupport.takeFailureScreenshot(
                    ctx.driverFactoryHelper, ctx.elementActionsHelper, ctx.actionEvidenceNanos,
                    ctx.failureWrapperFactory, primaryTarget));
        } catch (RuntimeException screenshotException) {
            try {
                ctx.screenshot.set(0, ActionsSupport.takeFailureScreenshot(
                        ctx.driverFactoryHelper, ctx.elementActionsHelper, ctx.actionEvidenceNanos,
                        ctx.failureWrapperFactory, null));
            } catch (RuntimeException viewportScreenshotException) {
                screenshotException.addSuppressed(viewportScreenshotException);
                ctx.screenshot.set(0, null);
            }
            exception.addSuppressed(screenshotException);
        }
    }

    private static void reportBrokenPreservingOriginalFailure(ActionContext ctx,
                                                              RuntimeException exception,
                                                              Map<String, Object> actionability) {
        try {
            ActionsSupport.reportBroken(ctx.driverFactoryHelper, ctx.elementActionsHelper, ctx.traceEvent,
                    ctx.actionName, ctx.accessibleName.get(), ctx.reportContext.get(),
                    ctx.screenshot.get(0), exception, actionability, ctx.failureWrapperFactory);
        } catch (RuntimeException reportedException) {
            if (Objects.equals(reportedException.getCause(), exception)) {
                throw reportedException;
            }
            exception.addSuppressed(reportedException);
            throw exception;
        }
    }

    private static byte[] takeActionScreenshot(ActionContext ctx, WebElement element) {
        return ActionsSupport.takeActionScreenshot(
                ctx.driverFactoryHelper, ctx.elementActionsHelper, ctx.actionEvidenceNanos, element);
    }

    private static void executeClassifiedClick(ActionContext ctx) {
        List<WebElement> candidates = ctx.foundElements.get();
        WebElement targetElement = ctx.mobileNativeExecution
                ? ActionsSupport.chooseBestEffortDisplayedElement(candidates)
                : candidates.getFirst();
        KeyboardCoverGuard.hideIfCovering(ctx.driver, targetElement, ctx.mobileNativeExecution);
        ElementClassifier.Classification classification = ElementClassifier.classifyDetailed(targetElement);
        recordPreClickScreenshotAndGuardDisabled(ctx, targetElement, classification);
        ClickStrategies.click(ctx.driver, targetElement, classification,
                Properties.flags.clickUsingJavascriptWhenWebDriverClickFails(),
                ctx.mobileNativeExecution, ctx.windowsDesktopExecution);
    }

    private static void recordPreClickScreenshotAndGuardDisabled(ActionContext ctx,
                                                                 WebElement targetElement,
                                                                 ElementClassifier.Classification classification) {
        boolean disabled = classification.kind() == ElementKind.DISABLED;
        if (!disabled || ctx.screenshot.get(0) == null) {
            ctx.screenshot.set(0, takeActionScreenshot(ctx, targetElement));
        }
        if (!disabled) {
            ctx.consecutiveDisabledClicks.set(0);
            return;
        }
        if (ctx.consecutiveDisabledClicks.incrementAndGet() >= 2) {
            throw new ClickStrategies.DisabledElementClickException(
                    ClickStrategies.disabledClickMessage(classification.signals()));
        }
    }

    private static void executeJavascriptClick(ActionContext ctx) {
        ctx.screenshot.set(0, takeActionScreenshot(ctx, ctx.firstElement()));
        ((JavascriptExecutor) ctx.driver).executeScript("arguments[0].click();", ctx.firstElement());
    }

    private static void executeClickAndHold(ActionContext ctx) {
        ctx.screenshot.set(0, takeActionScreenshot(ctx, ctx.firstElement()));
        new org.openqa.selenium.interactions.Actions(ctx.driver)
                .pause(ActionsSupport.DEFAULT_PAUSE_DURATION).clickAndHold(ctx.firstElement()).perform();
    }

    private static void executeDoubleClick(ActionContext ctx) {
        WebElement targetElement = ctx.firstElement();
        ctx.screenshot.set(0, takeActionScreenshot(ctx, targetElement));
        if (ctx.driver instanceof AppiumDriver appiumDriver) {
            PointerInput.Origin VIEW = PointerInput.Origin.viewport();
            Rectangle rect = targetElement.getRect();
            PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
            Sequence doubleTap = new Sequence(finger, 0);
            doubleTap.addAction(finger.createPointerMove(ActionsSupport.DEFAULT_PAUSE_DURATION, VIEW,
                    rect.getWidth() / 2, rect.getHeight() / 2));
            doubleTap.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
            doubleTap.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
            doubleTap.addAction(new Pause(finger, ActionsSupport.DEFAULT_PAUSE_DURATION));
            doubleTap.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
            doubleTap.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
            appiumDriver.perform(List.of(doubleTap));
            return;
        }
        new org.openqa.selenium.interactions.Actions(ctx.driver)
                .pause(ActionsSupport.DEFAULT_PAUSE_DURATION).doubleClick(targetElement).perform();
    }

    private static void executeType(ActionContext ctx) {
        WebElement targetElement = ActionsSupport.resolveMobileEditableTarget(
                ctx.driver, ctx.firstElement(), ctx.mobileNativeExecution, ctx.ambiguousDescendantFactory);
        ctx.resolvedTargetElement.set(targetElement);
        CharSequence[] text = (CharSequence[]) ctx.data;
        ActionsSupport.registerIfSecret(ctx.driver, targetElement, ctx.actionName, text);
        ElementKind kind = ElementClassifier.classify(targetElement);
        if (ctx.mobileNativeExecution) {
            ActionsSupport.performMobileNativeType(ctx.driver, targetElement, kind, text, ctx.actionName);
        } else if (ctx.windowsDesktopExecution) {
            ActionsSupport.performWindowsDesktopType(ctx.driver, targetElement, kind, text, ctx.actionName);
        } else {
            typeWebTarget(ctx, targetElement, kind, text);
        }
    }

    private static void typeWebTarget(ActionContext ctx, WebElement targetElement, ElementKind kind, CharSequence[] text) {
        TypeStrategies.TypeRoute route = TypeStrategies.routeFor(kind);
        switch (route) {
            case REJECT -> TypeStrategies.rejectUnsupported(kind);
            case TOGGLE_CLICK -> TypeStrategies.toggleInsteadOfTyping(targetElement, kind);
            case SELECT_OPTION -> selectValue(ctx, targetElement, ctx.locator, ActionsSupport.stringifyTypedValue(text));
            case SET_FILES -> typeFileLocationForUpload(ctx, targetElement, ctx.locator, ActionsSupport.stringifyTypedValue(text));
            case SET_VALUE_WITH_EVENTS ->
                    TypeStrategies.setValueWithEvents(ctx.driver, targetElement, ActionsSupport.stringifyTypedValue(text));
            case CONTENTEDITABLE ->
                    TypeStrategies.typeContentEditable(ctx.driver, targetElement, text,
                            !"off".equals(Properties.flags.clearBeforeTypingMode()));
            default -> typeWebTextLike(ctx, targetElement, text);
        }
    }

    private static void typeWebTextLike(ActionContext ctx, WebElement targetElement, CharSequence[] text) {
        String clearMode = Properties.flags.clearBeforeTypingMode();
        String typedText = ActionsSupport.stringifyTypedValue(text);
        boolean shouldValidate = ActionsSupport.shouldValidateTypedText(text);
        String expectedText = shouldValidate && "off".equals(clearMode)
                ? ActionsSupport.readElementValueForTyping(targetElement) + typedText
                : typedText;
        if (Properties.flags.attemptToClickBeforeTyping() && !"native".equals(clearMode)) {
            targetElement.click();
        }
        ActionsSupport.executeClearBasedOnClearMode(targetElement, clearMode);
        targetElement.sendKeys(text);
        ActionsSupport.validateTypedTextIfConfigured(targetElement, ctx.actionName, expectedText, shouldValidate);
    }

    private static void executeTypeAppend(ActionContext ctx) {
        WebElement targetElement = ActionsSupport.resolveMobileEditableTarget(
                ctx.driver, ctx.firstElement(), ctx.mobileNativeExecution, ctx.ambiguousDescendantFactory);
        ctx.resolvedTargetElement.set(targetElement);
        CharSequence[] text = (CharSequence[]) ctx.data;
        ActionsSupport.registerIfSecret(ctx.driver, targetElement, ctx.actionName, text);
        boolean shouldValidate = ActionsSupport.shouldValidateTypedText(text);
        String expectedText = shouldValidate
                ? ActionsSupport.readElementValueForTyping(targetElement) + ActionsSupport.stringifyTypedValue(text)
                : "";
        boolean textWasTyped = true;
        if (ctx.mobileNativeExecution) {
            ClickStrategies.focusTap(ctx.driver, targetElement);
            TypeStrategies.typeMobileText(ctx.driver, targetElement, text, false);
            TypeStrategies.hideKeyboardIfConfigured(ctx.driver, Properties.flags.hideKeyboardAfterTyping());
        } else if (ctx.windowsDesktopExecution) {
            textWasTyped = ActionsSupport.performWindowsDesktopTypeAppend(ctx.driver, targetElement, text);
        } else {
            targetElement.sendKeys(text);
        }
        if (textWasTyped) {
            ActionsSupport.validateTypedTextIfConfigured(targetElement, ctx.actionName, expectedText, shouldValidate);
        }
    }

    private static void executeJavascriptSetValue(ActionContext ctx) {
        ActionsSupport.registerIfSecret(ctx.driver, ctx.firstElement(), ctx.actionName, String.valueOf(ctx.data));
        ((JavascriptExecutor) ctx.driver).executeScript("""
                arguments[0].value = arguments[1];
                arguments[0].dispatchEvent(new Event('input', {bubbles: true}));
                arguments[0].dispatchEvent(new Event('change', {bubbles: true}));
                """, ctx.firstElement(), ctx.data);
    }

    private static void executeClear(ActionContext ctx) {
        WebElement targetElement = ActionsSupport.resolveMobileEditableTarget(
                ctx.driver, ctx.firstElement(), ctx.mobileNativeExecution, ctx.ambiguousDescendantFactory);
        ctx.resolvedTargetElement.set(targetElement);
        ActionsSupport.executeClearBasedOnClearMode(targetElement, "native");
        String remainingValue = ActionsSupport.safeDomProperty(targetElement, "value");
        if (remainingValue != null && !remainingValue.isEmpty()) {
            ActionsSupport.executeClearBasedOnClearMode(targetElement, "backspace");
        }
    }

    private static void executeScrollToElement(ActionContext ctx) {
        if (ctx.mobileNativeExecution) {
            ctx.mobileScrollIntoViewCallback.run();
            return;
        }
        boolean inView = ctx.driver instanceof JavascriptExecutor
                && com.shaft.gui.element.internal.WebScroll.scrollIntoView(ctx.driver, ctx.firstElement());
        if (!inView) {
            throw new IllegalStateException("Element is still outside the viewport after scrolling.");
        }
    }

    private static void executeSubmitForm(ActionContext ctx) {
        try {
            ((JavascriptExecutor) ctx.driver).executeScript("arguments[0].submit();", ctx.firstElement());
        } catch (JavascriptException javascriptException) {
            ctx.firstElement().submit();
        }
    }

    private static void executeSwitchToIframe(ActionContext ctx) {
        LocatorBuilder.getIFrameLocator().set(ctx.locator);
        ctx.driver.switchTo().frame(ctx.firstElement());
    }

    private static void executeDragAndDrop(ActionContext ctx) {
        String currentSubstep = "resolve source element";
        WebElement sourceElement = ActionsSupport.chooseDragAndDropElement(ctx.foundElements.get(), ctx.locator, "source");
        try {
            ActionsSupport.logDragAndDropTrace("substep=resolveSourceElement, locator="
                    + JavaHelper.formatLocatorToString(ctx.locator) + ", matchedElements=" + ctx.foundElements.get().size());
            currentSubstep = "capture pre-action screenshot";
            ctx.screenshot.set(0, takeActionScreenshot(ctx, sourceElement));
            ActionsSupport.logDragAndDropTrace("substep=capturePreActionScreenshot, screenshotCaptured=" + (ctx.screenshot.get(0) != null));
            currentSubstep = "resolve destination element";
            WebElement destinationElement = resolveDragAndDropDestination(ctx, (By) ctx.data);
            currentSubstep = performDragAndDropBetween(ctx, sourceElement, destinationElement);
        } catch (RuntimeException traceException) {
            ActionsSupport.logDragAndDropTrace("substepFailure=" + currentSubstep + ", exception="
                    + traceException.getClass().getSimpleName() + ", message=" + traceException.getMessage());
            throw traceException;
        }
    }

    private static WebElement resolveDragAndDropDestination(ActionContext ctx, By destinationLocator) {
        ctx.flakeProfile.locatorLookups.incrementAndGet();
        long profilerDestStart = ctx.profilerStart != 0L ? System.nanoTime() : 0L;
        ActionsSupport.ElementLookup lookup = ActionsSupport.findAllElements(
                ctx.driverFactoryHelper, ctx.actionStaleRetries, destinationLocator, ctx.actionName + "_DESTINATION");
        if (profilerDestStart != 0L) {
            ctx.flakeProfile.locateNanos.addAndGet(System.nanoTime() - profilerDestStart);
        }
        ctx.secondaryHealingResolution.set(lookup.healingResolution());
        if (lookup.healingAttempted()) {
            ctx.flakeProfile.secondaryHealingAttempted.set(true);
        }
        ctx.secondaryLocator.set(destinationLocator);
        if (lookup.healingResolution() == null) {
            HealingManager.observe(ctx.driver, destinationLocator, lookup.elements(),
                    ctx.actionName + "_DESTINATION", LocatorBuilder.getIFrameLocator().get(),
                    ShadowLocatorBuilder.shadowDomLocator.get(), ShadowLocatorBuilder.cssSelector.get());
        }
        ActionsSupport.logDragAndDropTrace("substep=resolveDestinationElements, locator="
                + JavaHelper.formatLocatorToString(destinationLocator) + ", matchedElements=" + lookup.elements().size());
        return ActionsSupport.chooseDragAndDropElement(lookup.elements(), destinationLocator, "destination");
    }

    private static String performDragAndDropBetween(ActionContext ctx, WebElement sourceElement, WebElement destinationElement) {
        if (ctx.mobileNativeExecution && ctx.driver instanceof AppiumDriver appiumDriver) {
            ActionsSupport.logDragAndDropTrace("substep=executeMobileDragAndDrop, sourceRect="
                    + sourceElement.getRect() + ", destinationRect=" + destinationElement.getRect());
            ActionsSupport.executeMobileDragAndDrop(appiumDriver, sourceElement, destinationElement);
            return "execute mobile drag and drop";
        }
        if (ctx.lazyLoadingActivityObserved) {
            ensureNativeActionTargetIsReady(destinationElement, ctx.actionName);
        }
        ActionsSupport.logDragAndDropTrace("substep=executeSeleniumDragAndDrop");
        new org.openqa.selenium.interactions.Actions(ctx.driver)
                .pause(ActionsSupport.DEFAULT_PAUSE_DURATION).dragAndDrop(sourceElement, destinationElement).perform();
        return "execute selenium drag and drop";
    }

    private static void executeDragAndDropByOffset(ActionContext ctx) {
        ctx.screenshot.set(0, takeActionScreenshot(ctx, ctx.firstElement()));
        new org.openqa.selenium.interactions.Actions(ctx.driver).pause(ActionsSupport.DEFAULT_PAUSE_DURATION)
                .dragAndDropBy(ctx.firstElement(), (int) ((ArrayList<?>) ctx.data).get(0),
                        (int) ((ArrayList<?>) ctx.data).get(1))
                .perform();
    }

    private static void executeDropFileToUpload(ActionContext ctx) {
        File file = new File((String) ctx.data);
        if (!file.exists()) {
            throw new RuntimeException("File not found: " + ctx.data);
        }
        WebElement input = (WebElement) ((JavascriptExecutor) ctx.driver).executeScript(
                JavaScriptHelper.INJECT_INPUT_TO_UPLOAD_FILE_VIA_DROP_ACTION.getValue(),
                ctx.firstElement(), 0.0, 0.0);
        assert input != null;
        input.sendKeys(file.getAbsoluteFile().toString());
    }

    private static void executeGetText(ActionContext ctx) {
        String text = ctx.firstElement().getText();
        if ((text == null || text.isBlank()) && !DriverFactoryHelper.isMobileNativeExecution()) {
            text = ctx.firstElement().getDomProperty(ElementActionsHelper.TextDetectionStrategy.CONTENT.getValue());
            if (text == null || text.isBlank()) {
                text = ctx.firstElement().getDomProperty(ElementActionsHelper.TextDetectionStrategy.VALUE.getValue());
            }
        }
        ctx.output.set(text == null ? "" : text);
    }

    private static void executeGetSelectedText(ActionContext ctx) {
        StringBuilder selected = new StringBuilder();
        new Select(ctx.firstElement()).getAllSelectedOptions().forEach(option -> selected.append(option.getText()));
        ctx.output.set(selected.toString());
    }

    private static void selectValue(ActionContext ctx, WebElement targetElement, By locator, String valueOrVisibleText) {
        if (!"select".equalsIgnoreCase(targetElement.getTagName())) {
            if (!Properties.flags.handleNonSelectDropDown()) {
                throw new InvalidElementStateException(
                        "Tag should be <select>, yet it was found to be <" + targetElement.getTagName() + ">.");
            }
            targetElement.click();
            By optionLocator = Locator.hasAnyTagName().and().containsText(valueOrVisibleText).byRelation().below(locator);
            ActionsSupport.chooseBestEffortDisplayedElement(
                    ActionsSupport.findAllElements(ctx.driverFactoryHelper, ctx.actionStaleRetries,
                            optionLocator, "SELECT_OPTION").elements()).click();
            return;
        }
        Select selectElement = new Select(targetElement);
        for (int index = 0; index < selectElement.getOptions().size(); index++) {
            WebElement option = selectElement.getOptions().get(index);
            String visibleText = option.getText();
            String value = option.getDomProperty("value");
            if (visibleText.trim().equals(valueOrVisibleText)
                    || (value != null && value.trim().equals(valueOrVisibleText))) {
                selectElement.selectByIndex(index);
                return;
            }
        }
        throw new NoSuchElementException("Cannot locate option with Value or Visible text =" + valueOrVisibleText);
    }

    private static void typeFileLocationForUpload(ActionContext ctx, WebElement targetElement,
                                                  By locator, String absoluteFilePath) {
        try {
            targetElement.sendKeys(absoluteFilePath);
        } catch (InvalidArgumentException exception) {
            throw exception;
        } catch (ElementNotInteractableException | NoSuchElementException firstFailure) {
            uploadViaTemporaryVisibleStyle(ctx, locator, absoluteFilePath, firstFailure);
        }
    }

    private static void uploadViaTemporaryVisibleStyle(ActionContext ctx, By locator, String absoluteFilePath,
                                                       RuntimeException firstFailure) {
        List<WebElement> uploadElements = ActionsSupport.findAllElements(
                ctx.driverFactoryHelper, ctx.actionStaleRetries, locator, "TYPE_FILE_LOCATION_FOR_UPLOAD").elements();
        if (uploadElements.isEmpty()) {
            throw new NoSuchElementException("Cannot locate an element using " + JavaHelper.formatLocatorToString(locator));
        }
        WebElement visibleElement = uploadElements.getFirst();
        String originalStyle = visibleElement.getDomProperty("style");
        try {
            ((JavascriptExecutor) ctx.driverFactoryHelper.getDriver()).executeScript(
                    "arguments[0].setAttribute('style', 'display:block !important;');", visibleElement);
            visibleElement.sendKeys(absoluteFilePath);
        } catch (WebDriverException secondFailure) {
            secondFailure.addSuppressed(firstFailure);
            throw secondFailure;
        } finally {
            restoreUploadInputStyle(ctx.driverFactoryHelper, visibleElement, originalStyle);
        }
    }

    private static void restoreUploadInputStyle(DriverFactoryHelper driverFactoryHelper,
                                                WebElement visibleElement, String originalStyle) {
        try {
            ((JavascriptExecutor) driverFactoryHelper.getDriver()).executeScript(
                    "arguments[0].setAttribute('style', arguments[1]);",
                    visibleElement, originalStyle == null ? "" : originalStyle);
        } catch (WebDriverException restoreFailure) {
            ReportManagerHelper.logDiscrete(restoreFailure);
        }
    }

    private static boolean shouldRefreshElementAfterLazyLoading(String actionName, By locator) {
        return locator != null && !locator.equals(By.tagName("html")) && shouldCheckNativeActionability(actionName, locator);
    }

    private static final Set<String> ACTIONABLE_ACTIONS = Set.of(
            "HOVER", "CLICK", "CLICK_AND_HOLD", "DOUBLE_CLICK", "TYPE", "TYPE_SECURELY", "TYPE_APPEND",
            "CLEAR", "SELECT", "DRAG_AND_DROP", "DRAG_AND_DROP_BY_OFFSET", "CLIPBOARD_DELETE",
            "CLIPBOARD_COPY", "CLIPBOARD_CUT", "CLIPBOARD_PASTE");

    private static boolean shouldCheckNativeActionability(String actionName, By locator) {
        return !isFileInputLocator(locator) && ACTIONABLE_ACTIONS.contains(actionName);
    }

    private static boolean isFileInputLocator(By locator) {
        if (locator == null) {
            return false;
        }
        var locatorString = JavaHelper.formatLocatorToString(locator).toLowerCase();
        return locatorString.contains("type='file'") || locatorString.contains("type=\"file\"");
    }

    private static void ensureNativeActionTargetIsReady(WebElement targetElement, String actionName) {
        if (!targetElement.isDisplayed() || !targetElement.isEnabled()) {
            throw new ElementNotInteractableException(actionName + " target is not displayed and enabled yet.");
        }
    }
}
