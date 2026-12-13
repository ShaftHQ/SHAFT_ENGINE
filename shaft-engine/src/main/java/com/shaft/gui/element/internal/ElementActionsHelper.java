package com.shaft.gui.element.internal;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.google.common.base.Throwables;
import com.shaft.tools.io.internal.RuntimeGuiBridge;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.enums.internal.ClipboardAction;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.internal.exceptions.MultipleElementsFoundException;
import com.shaft.gui.internal.healing.HealingManager;
import com.shaft.gui.internal.healing.HealingResolution;
import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.ScreenshotHelper;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.LocatorHealthReporter;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.ReportManagerHelper;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.AppiumDriver;
import lombok.Getter;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.*;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.interactions.Actions;
import org.openqa.selenium.interactions.Locatable;
import org.openqa.selenium.remote.DriverCommand;
import org.openqa.selenium.support.locators.RelativeLocator;

import java.awt.*;
import java.util.*;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BiFunction;
import java.util.function.Function;

/**
 * Helper utilities for low-level element discovery, interaction, and reporting.
 */
public class ElementActionsHelper {
    /** Masking character used when obfuscating sensitive values in logs and reports. */
    public static final String OBFUSCATED_STRING = "•";
    private static final boolean GET_ELEMENT_HTML = true; //TODO: expose parameter
    private static final int ELEMENT_IDENTIFICATION_POLLING_DELAY = 100; // milliseconds
    private static final String PAGE_SNAPSHOT_ATTACHMENT_TYPE = "Page Snapshot";
    private static final String PAGE_HTML_ATTACHMENT_TYPE = "Page HTML";
    private static volatile BiFunction<String, Throwable, RuntimeException> failureWrapperFactory;
    private final boolean isSilent;

    static {
        ScreenshotManager.registerElementLookupFactory(() -> {
            ElementActionsHelper screenshotLookupHelper = new ElementActionsHelper(false);
            return new ScreenshotManager.ElementLookupBridge() {
                @Override
                public List<Object> findMatchingElements(WebDriver driver, By locator) {
                    return screenshotLookupHelper.getMatchingElementsInformation(driver, locator, false);
                }

                @Override
                public List<Object> identifyUniqueElement(WebDriver driver, By locator) {
                    return screenshotLookupHelper.identifyUniqueElementIgnoringVisibility(driver, locator);
                }
            };
        });
    }

    /** Registers the failure exception wrapper factory from {@code Actions} without coupling helpers to it. */
    public static void registerFailureWrapperFactory(BiFunction<String, Throwable, RuntimeException> factory) {
        failureWrapperFactory = factory;
    }

    /** Creates the element-action failure wrapper exception with lazy provider initialization. */
    static RuntimeException createFailureWrapper(String message, Throwable cause) {
        BiFunction<String, Throwable, RuntimeException> factory = failureWrapperFactory;
        if (factory == null) {
            try {
                Class.forName("com.shaft.gui.element.internal.Actions", true, ElementActionsHelper.class.getClassLoader());
                factory = failureWrapperFactory;
            } catch (ClassNotFoundException | LinkageError ignored) {
                // Fall back to standard RuntimeException when running without Actions on classpath.
            }
        }
        return factory != null ? factory.apply(message, cause) : new RuntimeException(message, cause);
    }

    static Optional<WebElement> uniqueDisplayedAndEnabledElement(List<WebElement> elements) {
        if (elements == null || elements.isEmpty()) {
            return Optional.empty();
        }
        WebElement match = null;
        for (WebElement element : elements) {
            try {
                if (element.isDisplayed() && element.isEnabled()) {
                    if (match != null) {
                        return Optional.empty();
                    }
                    match = element;
                }
            } catch (WebDriverException ignored) {
                // try next match
            }
        }
        return Optional.ofNullable(match);
    }

    static boolean isCausedByAmbiguousLocator(Throwable exception) {
        for (Throwable cause = exception; cause != null; cause = cause.getCause()) {
            if (cause instanceof MultipleElementsFoundException) {
                return true;
            }
        }
        return false;
    }

    /**
     * Creates a new element actions helper.
     *
     * @param isSilent {@code true} to suppress non-critical report logs; {@code false} otherwise
     */
    public ElementActionsHelper(boolean isSilent) {
        this.isSilent = isSilent;
    }

    boolean isSilent() {
        return isSilent;
    }

    /**
     * Safely calls {@code driver.findElements(locator)}, handling the infinite recursion
     * between Selenium 4.41.0's {@code ElementLocation} and Appium java-client 10.0.0's
     * {@code AppiumBy.findElements(SearchContext)}.
     *
     * <p>The normal {@code driver.findElements()} path is attempted first. If a
     * {@code StackOverflowError} occurs (caused by Appium 3.x returning
     * {@code InvalidArgumentException} for non-W3C locator strategies, triggering
     * {@code ElementLocation} ↔ {@code AppiumBy} infinite recursion), the method
     * falls back to sending the find command directly via {@code AppiumDriver.execute()}.
     *
     * @param driver  the WebDriver instance
     * @param locator the element locator
     * @return the list of found elements, or an empty list if none found or an error occurs
     */
    public static List<WebElement> safeFindElements(WebDriver driver, By locator) {
        try {
            return driver.findElements(locator);
        } catch (StackOverflowError e) {
            // Fallback for Selenium 4.41.0 + Appium 3.x recursion bug
            if (locator instanceof AppiumBy && driver instanceof AppiumDriver appiumDriver) {
                try {
                    var params = ((By.Remotable) locator).getRemoteParameters();
                    var response = appiumDriver.execute(
                            DriverCommand.FIND_ELEMENTS,
                            Map.of("using", params.using(), "value", String.valueOf(params.value())));
                    @SuppressWarnings("unchecked")
                    List<WebElement> result = (List<WebElement>) response.getValue();
                    return result != null ? result : Collections.emptyList();
                } catch (WebDriverException ex) {
                    return Collections.emptyList();
                }
            }
            return Collections.emptyList();
        }
    }

    /**
     * Safely calls {@code driver.findElement(locator)}, handling the infinite recursion
     * between Selenium 4.41.0's {@code ElementLocation} and Appium java-client 10.0.0's
     * {@code AppiumBy.findElements(SearchContext)}.
     *
     * @param driver  the WebDriver instance
     * @param locator the element locator
     * @return the found element
     * @throws NoSuchElementException if the element cannot be found
     * @see #safeFindElements(WebDriver, By) for details on the recursion issue
     */
    public static WebElement safeFindElement(WebDriver driver, By locator) {
        try {
            return driver.findElement(locator);
        } catch (StackOverflowError e) {
            // Fallback for Selenium 4.41.0 + Appium 3.x recursion bug
            if (locator instanceof AppiumBy && driver instanceof AppiumDriver appiumDriver) {
                try {
                    var params = ((By.Remotable) locator).getRemoteParameters();
                    var response = appiumDriver.execute(
                            DriverCommand.FIND_ELEMENT,
                            Map.of("using", params.using(), "value", String.valueOf(params.value())));
                    WebElement element = (WebElement) response.getValue();
                    if (element == null) {
                        throw new NoSuchElementException("Cannot locate an element using " + locator);
                    }
                    return element;
                } catch (NoSuchElementException ex) {
                    throw ex;
                } catch (WebDriverException ex) {
                    throw new NoSuchElementException("Cannot locate an element using " + locator, ex);
                }
            }
            throw new NoSuchElementException("Element not found due to locator incompatibility (StackOverflowError): " + locator, e);
        }
    }

    /**
     * Waits for an on-screen image reference to appear within the current viewport.
     *
     * @param driver the active WebDriver instance
     * @param elementReferenceScreenshot path to the reference image file
     * @return list containing current screenshot, reference screenshot bytes, and matched coordinates
     */
    public List<Object> waitForElementPresence(WebDriver driver, String elementReferenceScreenshot) {
        long startTime = System.currentTimeMillis();
        long elapsedTime;
        boolean isFound = false;

        List<Object> returnedValue;
        if (InternalCliBridge.files().doesFileExist(elementReferenceScreenshot)) {
            do {
                try {
                    //noinspection BusyWait
                    Thread.sleep(ELEMENT_IDENTIFICATION_POLLING_DELAY);
                } catch (InterruptedException e) {
                    ReportManagerHelper.logDiscrete(e);
                }
                returnedValue = findElementPresence(driver, elementReferenceScreenshot);
                @SuppressWarnings("unchecked")
                List<Integer> coordinates = (List<Integer>) returnedValue.get(2);
                if (!Collections.emptyList().equals(coordinates)) {
                    isFound = true;
                }
                elapsedTime = System.currentTimeMillis() - startTime;
            } while (!isFound && elapsedTime < com.shaft.properties.internal.Properties.timeouts.defaultElementIdentificationTimeout() * 1000L);
        } else {
            returnedValue = findElementPresence(driver, elementReferenceScreenshot);
        }
        return returnedValue;
    }

    /**
     * Checks once whether an on-screen image reference appears in the current viewport.
     *
     * @param driver the active WebDriver instance
     * @param elementReferenceScreenshot path to the reference image file
     * @return list containing current viewport screenshot, reference screenshot bytes, and matched coordinates
     */
    public List<Object> findElementPresence(WebDriver driver, String elementReferenceScreenshot) {
        return findElementByReferenceImage(driver, elementReferenceScreenshot, Collections.emptyList());
    }

    /**
     * Waits for an on-screen image reference to disappear from the current viewport.
     *
     * @param driver the active WebDriver instance
     * @param elementReferenceScreenshot path to the reference image file
     * @return list containing current screenshot, reference screenshot bytes, and matched coordinates
     */
    public List<Object> waitForElementInvisibility(WebDriver driver, String elementReferenceScreenshot) {
        long startTime = System.currentTimeMillis();
        long elapsedTime;
        List<Integer> coordinates = Collections.emptyList();

        List<Object> returnedValue;
        if (InternalCliBridge.files().doesFileExist(elementReferenceScreenshot)) {
            do {
                try {
                    //noinspection BusyWait
                    Thread.sleep(ELEMENT_IDENTIFICATION_POLLING_DELAY);
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    ReportManagerHelper.logDiscrete(e);
                }
                returnedValue = findElementByReferenceImage(driver, elementReferenceScreenshot, List.of(-1));
                @SuppressWarnings("unchecked")
                List<Integer> detectedCoordinates = (List<Integer>) returnedValue.get(2);
                coordinates = detectedCoordinates;
                elapsedTime = System.currentTimeMillis() - startTime;
            } while (!Collections.emptyList().equals(coordinates)
                    && elapsedTime < com.shaft.properties.internal.Properties.timeouts.defaultElementIdentificationTimeout() * 1000L);
        } else {
            returnedValue = findElementByReferenceImage(driver, elementReferenceScreenshot, List.of(-1));
        }
        return returnedValue;
    }

    private List<Object> findElementByReferenceImage(WebDriver driver, String elementReferenceScreenshot,
                                                     List<Integer> missingReferenceCoordinates) {
        List<Object> returnedValue = new LinkedList<>();
        byte[] currentScreenImage = new ScreenshotManager().takeViewportScreenshot(driver);
        if (InternalCliBridge.files().doesFileExist(elementReferenceScreenshot)) {
            returnedValue.add(currentScreenImage);
            returnedValue.add(InternalCliBridge.files().readFileAsByteArray(elementReferenceScreenshot));
            returnedValue.add(ImageProcessingActions.findImageWithinCurrentPage(elementReferenceScreenshot, currentScreenImage));
        } else {
            ReportManager.log("Reference screenshot not found. Kindly confirm the image exists under this path: \"" + elementReferenceScreenshot + "\"");
            returnedValue.add(currentScreenImage);
            returnedValue.add(new byte[0]);
            returnedValue.add(missingReferenceCoordinates);
        }
        return returnedValue;
    }

    private boolean isValidToCheckForVisibility(By elementLocator, boolean checkForVisibility) {
        var locatorString = JavaHelper.formatLocatorToString(elementLocator).toLowerCase();
        return checkForVisibility && !locatorString.contains("type='file'") && !locatorString.contains("type=\"file\"") && !locatorString.contains("frame") && !elementLocator.equals(By.tagName("html"));
    }

    //TODO: keep enhancing this method until we only need to make ONE WebDriver call per element in case of Type and Click (including element name)
    /**
     * Waits for an element to be present (and optionally visible), then returns collected metadata.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param checkForVisibility whether visibility must be validated
     * @return element information payload used by downstream action methods
     */
    public List<Object> waitForElementPresence(WebDriver driver, By elementLocator, boolean checkForVisibility) {
        return waitForElementPresence(driver, elementLocator, checkForVisibility, false);
    }

    /**
     * Waits for an element to be present (and optionally visible), then returns collected metadata,
     * optionally enforcing that the locator resolves to a single element.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param checkForVisibility whether visibility must be validated
     * @param enforceElementUniqueness when {@code true}, a locator matching more than one element is
     *                                 retried for the full identification-timeout window (issue #4332,
     *                                 mirroring {@code Actions.performAction}'s #4321 fix), then given
     *                                 exactly one last-resort attempt narrowing to the single
     *                                 displayed-and-enabled match if there is one; used only by
     *                                 {@link #identifyUniqueElement(WebDriver, By, boolean)} -- other
     *                                 callers (e.g. {@link #getElementsCount}) pass {@code false} and
     *                                 keep the original permissive raw-count behavior
     * @return element information payload used by downstream action methods
     */
    private List<Object> waitForElementPresence(WebDriver driver, By elementLocator, boolean checkForVisibility, boolean enforceElementUniqueness) {
        boolean isValidToCheckForVisibility = isValidToCheckForVisibility(elementLocator, checkForVisibility);
        var isMobileExecution = RuntimeGuiBridge.isMobileNativeExecution() || RuntimeGuiBridge.isMobileWebExecution();
        LocateHealth locatorHealth = new LocateHealth(LocatorHealthReporter.isEnabled());
        // issue #4332: false on every poll of the primary fluentWait below -- disambiguation must stay
        // a strict LAST RESORT, applied only once the full identification-timeout retry window is
        // exhausted, mirroring Actions.performAction's #4321 lastResortNarrowingAllowed flag.
        AtomicBoolean lastResortNarrowingAllowed = new AtomicBoolean(false);
        MobileCrashDetector.Monitor crashMonitor = new MobileCrashDetector.Monitor();
        Function<WebDriver, List<Object>> attemptLocate = f -> {
            try {
                return locatePresentElement(
                        driver,
                        elementLocator,
                        isValidToCheckForVisibility,
                        isMobileExecution,
                        enforceElementUniqueness,
                        lastResortNarrowingAllowed,
                        locatorHealth.polls,
                        locatorHealth.staleRetries);
            } catch (NoSuchElementException missing) {
                crashMonitor.checkOnEmptyLookup(driver, elementLocator);
                throw missing;
            }
        };
        try {
            List<Object> locatedElement = new SynchronizationManager(driver).fluentWait(isValidToCheckForVisibility)
                    .until(attemptLocate::apply);
            recordLocatorHealthLookup(
                    elementLocator,
                    locatorHealth.start,
                    locatorHealth.polls,
                    resolvedElementCount(locatedElement),
                    false,
                    locatorHealth.staleRetries);
            return locatedElement;
        } catch (TimeoutException timeoutException) {
            return elementMissingAfterTimeout(
                    driver,
                    elementLocator,
                    isValidToCheckForVisibility,
                    enforceElementUniqueness,
                    lastResortNarrowingAllowed,
                    attemptLocate,
                    locatorHealth,
                    timeoutException);
        } catch (InvalidSelectorException invalidSelectorException) {
            return invalidSelectorInformation(elementLocator, locatorHealth, invalidSelectorException);
        }
    }

    private List<Object> locatePresentElement(
            WebDriver driver,
            By elementLocator,
            boolean isValidToCheckForVisibility,
            boolean isMobileExecution,
            boolean enforceElementUniqueness,
            AtomicBoolean lastResortNarrowingAllowed,
            AtomicInteger locatorHealthPollingAttempts,
            AtomicInteger locatorHealthStaleRetries) {
        if (locatorHealthPollingAttempts != null) {
            locatorHealthPollingAttempts.incrementAndGet();
        }
        try {
            ElementInformation elementInformation = new ElementInformation();
            List<WebElement> targetElements = narrowAmbiguousMatch(
                    elementLocator,
                    findLocatedElements(driver, elementLocator),
                    enforceElementUniqueness,
                    lastResortNarrowingAllowed);
            WebElement targetElement = targetElements.getFirst();
            readElementRect(elementInformation, targetElement);
            scrollLocatedElement(driver, targetElement, isValidToCheckForVisibility, isMobileExecution);
            elementInformation.setNumberOfFoundElements(targetElements.size());
            readElementHtml(elementInformation, targetElement, isMobileExecution);
            readElementName(elementInformation, targetElement, elementLocator);
            elementInformation.setFirstElement(targetElement);
            elementInformation.setLocator(elementLocator);
            HealingManager.observe(
                    driver,
                    elementLocator,
                    targetElements,
                    "ELEMENT_RESOLUTION",
                    LocatorBuilder.getIFrameLocator().get(),
                    ShadowLocatorBuilder.shadowDomLocator.get(),
                    ShadowLocatorBuilder.cssSelector.get());
            return elementInformation.toList();
        } catch (StaleElementReferenceException staleElementReferenceException) {
            if (locatorHealthStaleRetries != null) {
                locatorHealthStaleRetries.incrementAndGet();
            }
            throw staleElementReferenceException;
        }
    }

    private List<WebElement> findLocatedElements(WebDriver driver, By elementLocator) {
        By shadowDomLocator = ShadowLocatorBuilder.shadowDomLocator.get();
        By cssSelector = ShadowLocatorBuilder.cssSelector.get();
        if (shadowDomLocator != null && cssSelector == elementLocator) {
            SearchContext shadowRoot = driver.findElement(shadowDomLocator).getShadowRoot();
            List<WebElement> targetElements = shadowRoot.findElements(cssSelector);
            ensureElementListIsNotEmpty(targetElements, cssSelector);
            return targetElements;
        }
        if (LocatorBuilder.getIFrameLocator().get() != null) {
            return findElementsInFrame(driver, elementLocator);
        }
        try {
            return resolveMatchingElements(driver, elementLocator);
        } catch (InvalidSelectorException invalidSelectorException) {
            reportActionResult(driver, null, null, null, null, null, false);
            FailureReporter.fail(ElementActionsHelper.class, "Failed to identify unique element", invalidSelectorException);
            throw invalidSelectorException;
        }
    }

    private List<WebElement> findElementsInFrame(WebDriver driver, By elementLocator) {
        try {
            List<WebElement> targetElements = driver.switchTo()
                    .frame(driver.findElement(LocatorBuilder.getIFrameLocator().get()))
                    .findElements(elementLocator);
            ensureElementListIsNotEmpty(targetElements, elementLocator);
            return targetElements;
        } catch (NoSuchElementException exception) {
            return resolveMatchingElements(driver, elementLocator);
        }
    }

    private static boolean ambiguousMatchNeedsNarrowing(By elementLocator, List<WebElement> targetElements,
                                                        boolean enforceElementUniqueness) {
        return enforceElementUniqueness
                && targetElements.size() > 1
                && com.shaft.properties.internal.Properties.flags.forceCheckElementLocatorIsUnique()
                && !(elementLocator instanceof RelativeLocator.RelativeBy);
    }

    private List<WebElement> narrowAmbiguousMatch(By elementLocator, List<WebElement> targetElements,
                                                  boolean enforceElementUniqueness,
                                                  AtomicBoolean lastResortNarrowingAllowed) {
        if (!ambiguousMatchNeedsNarrowing(elementLocator, targetElements, enforceElementUniqueness)) {
            return targetElements;
        }
        if (!lastResortNarrowingAllowed.get()) {
            throw new MultipleElementsFoundException();
        }
        int matchCountBeforeNarrowing = targetElements.size();
        Optional<WebElement> uniqueActionable =
                uniqueDisplayedAndEnabledElement(targetElements);
        if (uniqueActionable.isEmpty()) {
            return targetElements;
        }
        ReportManager.logDiscrete("Locator " + JavaHelper.formatLocatorToString(elementLocator)
                + " matched " + matchCountBeforeNarrowing
                + " elements; auto-resolved to the only displayed and enabled one"
                + " after the identification timeout was exhausted.");
        return List.of(uniqueActionable.get());
    }

    private static void readElementRect(ElementInformation elementInformation, WebElement targetElement) {
        try {
            elementInformation.setElementRect(targetElement.getRect());
        } catch (ClassCastException | WebDriverException ignored) {
            // Flutter Integration Driver can return String sizes from getRect.
            // Optional metadata must not fail an otherwise successful locate.
        }
    }

    private static void scrollLocatedElement(WebDriver driver, WebElement targetElement,
                                             boolean isValidToCheckForVisibility, boolean isMobileExecution) {
        if (!isValidToCheckForVisibility) {
            return;
        }
        if (isMobileExecution) {
            targetElement.isDisplayed();
            return;
        }
        try {
            if (!WebScroll.scrollIntoView(driver, targetElement)) {
                scrollWithSeleniumActions(driver, targetElement);
            }
        } catch (Throwable ignored) {
            // Locate-time scroll is best-effort. Visibility is still confirmed below.
        }
    }

    private static void scrollWithSeleniumActions(WebDriver driver, WebElement targetElement) {
        try {
            new Actions(driver).scrollToElement(targetElement).perform();
        } catch (Throwable throwable2) {
            if (driver instanceof Locatable locatable) {
                locatable.getCoordinates().inViewPort();
            }
        }
    }

    private static void readElementHtml(ElementInformation elementInformation, WebElement targetElement,
                                        boolean isMobileExecution) {
        if (isMobileExecution || !GET_ELEMENT_HTML) {
            return;
        }
        elementInformation.setOuterHTML(targetElement.getDomProperty("outerHTML"));
        elementInformation.setInnerHTML(targetElement.getDomProperty("innerHTML"));
    }

    private void readElementName(ElementInformation elementInformation, WebElement targetElement, By elementLocator) {
        if (!com.shaft.properties.internal.Properties.reporting.captureElementName()) {
            return;
        }
        elementInformation.setElementName(accessibleElementName(targetElement, elementLocator));
    }

    private static String accessibleElementName(WebElement targetElement, By elementLocator) {
        var elementName = JavaHelper.formatLocatorToString(elementLocator);
        if (RuntimeGuiBridge.isMobileNativeExecution()) {
            return elementName;
        }
        try {
            var accessibleName = targetElement.getAccessibleName();
            if (accessibleName != null && !accessibleName.isBlank()) {
                return accessibleName;
            }
        } catch (Throwable throwable) {
            // Older Selenium Grid builds throw on computedlabel. The locator text remains the name.
        }
        return elementName;
    }

    private List<Object> elementMissingAfterTimeout(
            WebDriver driver,
            By elementLocator,
            boolean isValidToCheckForVisibility,
            boolean enforceElementUniqueness,
            AtomicBoolean lastResortNarrowingAllowed,
            Function<WebDriver, List<Object>> attemptLocate,
            LocateHealth locatorHealth,
            TimeoutException timeoutException) {
        if (enforceElementUniqueness && isCausedByAmbiguousLocator(timeoutException)) {
            lastResortNarrowingAllowed.set(true);
            try {
                List<Object> locatedElement = attemptLocate.apply(driver);
                recordLocatorHealthLookup(
                        elementLocator,
                        locatorHealth.start,
                        locatorHealth.polls,
                        resolvedElementCount(locatedElement),
                        false,
                        locatorHealth.staleRetries);
                return locatedElement;
            } catch (RuntimeException stillUnresolvable) {
                // fall through to the ordinary timeout handling below, using the ORIGINAL
                // timeoutException so the reported failure is unchanged from before this fix.
            }
        }
        java.util.Optional<List<Object>> recoveredAfterOverlay = java.util.Optional.empty();
        if (driver instanceof AppiumDriver) {
            recoveredAfterOverlay =
                com.shaft.gui.element.internal.interaction.AndroidTransientOverlay.recheck(
                () -> {
                    try {
                        List<Object> located = attemptLocate.apply(driver);
                        return resolvedElementCount(located) > 0
                                ? java.util.Optional.of(located)
                                : java.util.Optional.empty();
                    } catch (MobileCrashDetector.AutCrashException crash) {
                        throw crash;
                    } catch (RuntimeException stillMissing) {
                        return java.util.Optional.empty();
                    }
                },
                () -> {
                    try {
                        return driver.findElements(
                                com.shaft.gui.element.internal.interaction.AndroidTransientOverlay.APP_CRASH_CLOSE);
                    } catch (RuntimeException ignored) {
                        return java.util.List.of();
                    }
                });
        }
        if (recoveredAfterOverlay.isPresent()) {
            List<Object> locatedElement = recoveredAfterOverlay.get();
            recordLocatorHealthLookup(
                    elementLocator,
                    locatorHealth.start,
                    locatorHealth.polls,
                    resolvedElementCount(locatedElement),
                    false,
                    locatorHealth.staleRetries);
            return locatedElement;
        }
        recordLocatorHealthLookup(
                elementLocator,
                locatorHealth.start,
                locatorHealth.polls,
                0,
                true,
                locatorHealth.staleRetries);
        HealingResolution resolution = HealingManager.resolve(
                        driver,
                        elementLocator,
                        "ELEMENT_RESOLUTION",
                        isValidToCheckForVisibility,
                        LocatorBuilder.getIFrameLocator().get(),
                        ShadowLocatorBuilder.shadowDomLocator.get(),
                        ShadowLocatorBuilder.cssSelector.get())
                .orElse(null);
        if (resolution != null) {
            return recoveredElementInformation(driver, elementLocator, resolution);
        }
        ReportManager.logDiscrete(locateTimeoutMessage(driver, timeoutException));
        var elementInformation = new ArrayList<>();
        elementInformation.add(0);
        elementInformation.add(null);
        elementInformation.add(timeoutException);
        return elementInformation;
    }

    private static String locateTimeoutMessage(WebDriver driver, TimeoutException timeoutException) {
        var cause = timeoutException.getCause();
        var causeMessage = cause == null ? null : cause.getMessage();
        String baseMessage = causeMessage != null && !causeMessage.isBlank() && causeMessage.contains("\n")
                ? timeoutException.getMessage() + " || " + causeMessage.substring(0, causeMessage.indexOf("\n"))
                : timeoutException.getMessage();
        if (!RuntimeGuiBridge.isMobileNativeExecution()) {
            return baseMessage;
        }
        return baseMessage + MobileCrashDetector.formatTimeoutContext(MobileCrashDetector.collect(driver));
    }

    private List<Object> invalidSelectorInformation(
            By elementLocator,
            LocateHealth locatorHealth,
            InvalidSelectorException invalidSelectorException) {
        recordLocatorHealthLookup(
                elementLocator,
                locatorHealth.start,
                locatorHealth.polls,
                0,
                false,
                locatorHealth.staleRetries);
        ReportManager.logDiscrete(invalidSelectorException.getMessage());
        var elementInformation = new ArrayList<>();
        elementInformation.add(0);
        elementInformation.add(null);
        elementInformation.add(invalidSelectorException);
        return elementInformation;
    }

    private static final class LocateHealth {
        private final long start;
        private final AtomicInteger polls;
        private final AtomicInteger staleRetries;

        private LocateHealth(boolean collect) {
            start = collect ? System.nanoTime() : 0L;
            polls = collect ? new AtomicInteger() : null;
            staleRetries = collect ? new AtomicInteger() : null;
        }
    }

    private static void recordLocatorHealthLookup(
            By elementLocator,
            long locatorHealthStart,
            AtomicInteger pollingAttempts,
            int foundElementCount,
            boolean timedOut,
            AtomicInteger staleRetries) {
        if (pollingAttempts == null || staleRetries == null) {
            return;
        }
        LocatorHealthReporter.recordLookup(
                elementLocator,
                TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - locatorHealthStart),
                pollingAttempts.get(),
                foundElementCount,
                timedOut,
                staleRetries.get());
    }

    private static int resolvedElementCount(List<Object> locatedElement) {
        if (locatedElement == null || locatedElement.isEmpty()) {
            return 0;
        }
        Object elementCount = locatedElement.getFirst();
        if (elementCount instanceof Number number) {
            return number.intValue();
        }
        try {
            return Integer.parseInt(String.valueOf(elementCount));
        } catch (NumberFormatException exception) {
            return 0;
        }
    }

    private static List<WebElement> resolveMatchingElements(WebDriver driver, By elementLocator) {
        List<WebElement> targetElements = safeFindElements(driver, elementLocator);
        ensureElementListIsNotEmpty(targetElements, elementLocator);
        return targetElements;
    }

    private static void ensureElementListIsNotEmpty(List<WebElement> elements, By elementLocator) {
        if (elements.isEmpty()) {
            throw new NoSuchElementException("Cannot locate an element using " + JavaHelper.formatLocatorToString(elementLocator));
        }
    }

    private List<Object> recoveredElementInformation(
            WebDriver driver,
            By originalLocator,
            HealingResolution resolution) {
        WebElement element = resolution.elements().getFirst();
        ElementInformation information = new ElementInformation();
        information.setNumberOfFoundElements(1);
        information.setFirstElement(element);
        information.setLocator(resolution.selectedLocator());
        try {
            information.setElementRect(element.getRect());
        } catch (ClassCastException | WebDriverException ignored) {
            // Optional metadata must not invalidate an otherwise safe recovery.
        }
        if (!RuntimeGuiBridge.isMobileNativeExecution() && GET_ELEMENT_HTML) {
            information.setOuterHTML(Objects.requireNonNullElse(element.getDomProperty("outerHTML"), ""));
            information.setInnerHTML(Objects.requireNonNullElse(element.getDomProperty("innerHTML"), ""));
        }
        if (com.shaft.properties.internal.Properties.reporting.captureElementName()) {
            try {
                information.setElementName(Objects.requireNonNullElse(element.getAccessibleName(), ""));
            } catch (WebDriverException ignored) {
                information.setElementName(JavaHelper.formatLocatorToString(resolution.selectedLocator()));
            }
        }
        HealingManager.recordOutcome(
                driver,
                resolution,
                originalLocator,
                "ELEMENT_RESOLUTION",
                true,
                "");
        return information.toList();
    }

    /**
     * Scrolls through the page until the target element is found or timeout is reached.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @return element information including match count and first matched element
     */
    public List<Object> scrollToFindElement(WebDriver driver, By elementLocator) {
        var elementInformation = new ArrayList<>();
        try {
            boolean elementFound = new SynchronizationManager(driver).fluentWait().until(f -> {
                List<WebElement> targetElements = safeFindElements(driver, elementLocator);
                if (!targetElements.isEmpty()) {
                    ReportManagerHelper.logDiscrete("Element found.", Level.DEBUG);
                    elementInformation.add(targetElements.size());
                    elementInformation.add(targetElements.getFirst());
                    return true;
                }
                try {
                    new Actions(driver).scrollByAmount(0, driver.manage().window().getSize().getHeight()).perform();
                } catch (WebDriverException webDriverException) {
                    // this can happen on firefox or if any browser isn't using the actions API properly
                    ((JavascriptExecutor) driver).executeScript("return window.scrollBy(0, arguments[0]);", driver.manage().window().getSize().getHeight());
                }
                return false;
            });
            if (!elementFound) {
                elementInformation.add(0);
                elementInformation.add(null);
            }
        } catch (org.openqa.selenium.TimeoutException timeoutException) {
            // In case the element was not found / not visible and the timeout expired
            ReportManager.logDiscrete(timeoutException.getMessage() + " || " + timeoutException.getCause().getMessage().substring(0, timeoutException.getCause().getMessage().indexOf("\n")));
            elementInformation.add(0);
            elementInformation.add(null);
            elementInformation.add(timeoutException);
        }
        return elementInformation;
    }


    /**
     * Waits until an element is clickable (displayed and enabled) and optionally performs a follow-up action.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param actionToExecute optional action name to execute after clickability is confirmed
     * @return {@code true} when the element is clickable; otherwise {@code false}
     * @deprecated Prefer {@link com.shaft.gui.element.ElementActions#waitUntilEnabled(By, java.time.Duration)}
     *             for report-free readiness waits.
     */
    @Deprecated(forRemoval = true)
    public boolean waitForElementToBeClickable(WebDriver driver, By elementLocator, String actionToExecute) {
        try {
            return new SynchronizationManager(driver).fluentWait(true)
                    .until(f -> {
                        WebElement targetElement = safeFindElement(driver, elementLocator);
                        boolean clickable = targetElement.isDisplayed()
                                && ElementClassifier.isElementEnabled(targetElement);
                        if (clickable
                                && "ClickAndHold".equalsIgnoreCase(actionToExecute)
                                && !RuntimeGuiBridge.isMobileNativeExecution()) {
                            (new Actions(driver)).clickAndHold(targetElement).build().perform();
                        }
                        return clickable;
                    });
        } catch (org.openqa.selenium.TimeoutException e) {
            ReportManagerHelper.logDiscrete(e);
            return false;
        }
    }

    /**
     * Waits until the element text differs from the specified value.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param textShouldNotBe text value that must no longer be present
     * @return {@code true} when the condition is met; otherwise {@code false}
     */
    public boolean waitForElementTextToBeNot(WebDriver driver, By elementLocator, String textShouldNotBe) {
        try {
            new SynchronizationManager(driver).fluentWait()
                    .until(f -> !safeFindElement(driver, elementLocator).getText().equals(textShouldNotBe));
        } catch (org.openqa.selenium.TimeoutException e) {
            ReportManagerHelper.logDiscrete(e);
            return false;
        }
        return true;
    }

    /**
     * Executes a native mobile JavaScript command through the driver.
     *
     * @param driver the active WebDriver instance
     * @param command mobile command expression (for example, {@code mobile: scroll})
     * @param parameters command parameters map
     */
    public void executeNativeMobileCommandUsingJavascript(WebDriver driver, String command, Map<String, String> parameters) {
        ((JavascriptExecutor) driver).executeScript(command, parameters);
    }

    /**
     * Submits a form element using JavaScript in non-mobile executions.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the form element to submit
     */
    public void submitFormUsingJavascript(WebDriver driver, By elementLocator) {
        if (RuntimeGuiBridge.isNotMobileExecution()) {
            ((JavascriptExecutor) driver).executeScript("arguments[0].submit();", this.identifyUniqueElement(driver, elementLocator).get(1));
        }
    }

    /**
     * Changes a web element visibility state by setting inline style via JavaScript.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param desiredIsVisibleState {@code true} to show element; {@code false} to hide it
     */
    public void changeWebElementVisibilityUsingJavascript(WebDriver driver, By elementLocator, boolean desiredIsVisibleState) {
        if (RuntimeGuiBridge.isNotMobileExecution()) {

            if (Boolean.TRUE.equals(desiredIsVisibleState)) {
                ((JavascriptExecutor) driver).executeScript("arguments[0].setAttribute('style', 'display:block !important;');", this.identifyUniqueElement(driver, elementLocator).get(1));
            } else {
                ((JavascriptExecutor) driver).executeScript("arguments[0].setAttribute('style', 'display:none');", this.identifyUniqueElement(driver, elementLocator).get(1));
            }
        }
    }

    /**
     * Captures an action screenshot for reporting, with pass/fail aware behavior.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element, or {@code null} for full page
     * @param actionName current action name
     * @param testData current action test data
     * @param passFailStatus current action status
     * @return screenshot attachment payload
     */
    public List<Object> takeScreenshot(WebDriver driver, By elementLocator, String actionName, String testData, boolean passFailStatus) {
        if (passFailStatus) {
            try {
                if (elementLocator != null) {
                    return new ScreenshotManager().takeScreenshot(driver, elementLocator, actionName, true);
                } else if (testData != null) {
                    return new ScreenshotManager().takeScreenshot(driver, null, actionName, true);
                }
                // else only happens when switching to default content so there is no need to
                // take a screenshot
            } catch (Exception e) {
                ReportManagerHelper.logDiscrete(e);
                ReportManager.logDiscrete("Could not take an element screenshot because the element is no longer available. Capturing the full page instead.");
                return new ScreenshotManager().takeScreenshot(driver, null, actionName, true);
            }
        } else {
            return new ScreenshotManager().takeScreenshot(driver, null, actionName, false);
        }
        return new ArrayList<>();
    }

    /**
     * Resolves a human-readable element name for reporting purposes.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @return accessible name when available; otherwise formatted locator text
     */
    public String getElementName(WebDriver driver, By elementLocator) {
        if (com.shaft.properties.internal.Properties.reporting.captureElementName()) {
            try {
                // getAccessibleName() triggers GET .../computedlabel which is
                // unsupported by Appium native sessions (returns 404)
                if (!RuntimeGuiBridge.isMobileNativeExecution()) {
                    var accessibleName = ((WebElement) identifyUniqueElementIgnoringVisibility(driver, elementLocator).get(1)).getAccessibleName();
                    if (accessibleName != null && !accessibleName.isBlank()) {
                        return accessibleName;
                    }
                }
            } catch (Throwable throwable) {
                var rootCause = Throwables.getRootCause(throwable).getClass();

                if (rootCause.equals(NoSuchElementException.class) || rootCause.equals(InvalidSelectorException.class) || rootCause.equals(MultipleElementsFoundException.class)) {

                    throw throwable;
                }
                //happens on some elements that show unhandled inspector error
                //this exception is thrown on some older selenium grid instances, I saw it with firefox running over selenoid
                //ignore
            }
        }
        return JavaHelper.formatLocatorToString(elementLocator);
    }

    /**
     * Performs a keyboard-based clipboard action on the active element.
     *
     * @param driver the active WebDriver instance
     * @param action clipboard action to execute
     * @return {@code true} when action succeeds; otherwise {@code false}
     */
    public boolean performClipboardActions(WebDriver driver, ClipboardAction action) {
        try {
            Keys cmdCtrl = com.shaft.properties.internal.Properties.platform.targetPlatform().equalsIgnoreCase(Platform.MAC.name()) ? Keys.COMMAND : Keys.CONTROL;
            switch (action) {
                case COPY -> (new Actions(driver)).keyDown(cmdCtrl).sendKeys("c").keyUp(cmdCtrl).perform();
                case PASTE -> (new Actions(driver)).keyDown(cmdCtrl).sendKeys("v").keyUp(cmdCtrl).perform();
                case CUT -> (new Actions(driver)).keyDown(cmdCtrl).sendKeys("x").keyUp(cmdCtrl).perform();
                case SELECT_ALL -> (new Actions(driver)).keyDown(cmdCtrl).sendKeys("a").keyUp(cmdCtrl).perform();
                case UNSELECT_ALL -> (new Actions(driver)).sendKeys(Keys.ESCAPE).perform();
                default -> {
                    return false;
                }
            }
            return true;
        } catch (HeadlessException e) {
            ReportManagerHelper.logDiscrete(e);
            return false;
        }
    }

    /**
     * Checks whether a target class appears in the provided throwable stack trace.
     *
     * @param classObject class to search for
     * @param throwable throwable containing stack trace frames
     * @return {@code true} when class is found in the stack trace; otherwise {@code false}
     */
    public boolean isFoundInStacktrace(Class<?> classObject, Throwable throwable) {
        var targetClassName = classObject.getName();
        for (StackTraceElement element : throwable.getStackTrace()) {
            if (element.getClassName().equals(targetClassName)) {
                return true;
            }
        }
        return false;
    }

    /**
     * Identifies a unique matching element while enforcing visibility checks.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @return element information payload for the matched element
     */
    public List<Object> identifyUniqueElement(WebDriver driver, By elementLocator) {
        return identifyUniqueElement(driver, elementLocator, true);
    }

    /**
     * Identifies a unique matching element without visibility checks.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @return element information payload for the matched element
     */
    public List<Object> identifyUniqueElementIgnoringVisibility(WebDriver driver, By elementLocator) {
        return identifyUniqueElement(driver, elementLocator, false);
    }

    private List<Object> identifyUniqueElement(WebDriver driver, By elementLocator, boolean checkForVisibility) {
        // issue #4332: unlike getMatchingElementsInformation's other callers (e.g. getElementsCount,
        // which needs the raw ambiguous count), identifyUniqueElement's whole purpose is uniqueness --
        // it opts into the last-resort disambiguation retry inside waitForElementPresence.
        var matchingElementsInformation = getMatchingElementsInformation(driver, elementLocator, checkForVisibility, true);

        if (elementLocator != null) {
            // in case of regular locator
            switch (Integer.parseInt(matchingElementsInformation.get(0).toString())) {
                case 0 -> {
                    reportActionResult(driver, null, null, null, null, null, false);
                    String uniqueElementMessage = "Failed to identify unique element using this locator \""
                            + JavaHelper.formatLocatorToString(elementLocator) + "\"";
                    Throwable uniqueElementCause = (matchingElementsInformation.size() > 2
                            && matchingElementsInformation.get(2) instanceof Throwable throwable)
                            ? throwable
                            : new RuntimeException(uniqueElementMessage);
                    FailureReporter.fail(ElementActionsHelper.class, uniqueElementMessage, uniqueElementCause);
                }
                case 1 -> {
                    return matchingElementsInformation;
                }
                default -> {
                    if (com.shaft.properties.internal.Properties.flags.forceCheckElementLocatorIsUnique() && !(elementLocator instanceof RelativeLocator.RelativeBy)) {
                        reportActionResult(driver, null, null, null, null, null, false);
                        FailureReporter.fail(ElementActionsHelper.class, "Failed to identify unique element", new MultipleElementsFoundException("Multiple elements found matching this locator \"" + JavaHelper.formatLocatorToString(elementLocator) + "\""));
                    }
                    return matchingElementsInformation;
                }
            }
        } else {
            // in case locator is null
            failAction(driver, "element locator is NULL.", null);
        }
        //unreachable code
        return matchingElementsInformation;
    }

    /**
     * Collects element-match metadata for the supplied locator.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param checkForVisibility whether visibility must be validated
     * @return list containing count and resolved element details
     */
    public List<Object> getMatchingElementsInformation(WebDriver driver, By elementLocator, boolean checkForVisibility) {
        return getMatchingElementsInformation(driver, elementLocator, checkForVisibility, false);
    }

    private List<Object> getMatchingElementsInformation(WebDriver driver, By elementLocator, boolean checkForVisibility, boolean enforceElementUniqueness) {
        if (elementLocator == null) {
            var elementInformation = new ArrayList<>();
            elementInformation.add(0);
            elementInformation.add(null);
            return elementInformation;
        }
        if (!elementLocator.equals(By.tagName("html"))) {
            return this.waitForElementPresence(driver, elementLocator, checkForVisibility, enforceElementUniqueness);
        } else {
            //if locator is just tag-name html
            var elementInformation = new ArrayList<>();
            elementInformation.add(1);
            elementInformation.add(null);
            return elementInformation;
        }
    }

    /**
     * Returns the number of elements that match a certain elementLocator
     *
     * @param driver         the current instance of Selenium WebDriver
     * @param elementLocator the locator of the webElement under test (By xpath, id,
     *                       selector, name ...etc.)
     * @return integer value that represents the number of elements that match the
     * desired elementLocator
     */
    public int getElementsCount(WebDriver driver, By elementLocator) {
        return Integer.parseInt(this.getMatchingElementsInformation(driver, elementLocator, false).getFirst().toString());
    }

    /**
     * Reports a successful element action with a single screenshot attachment.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param testData test data associated with the action
     * @param screenshot screenshot attachment payload
     * @param elementName resolved element name for reporting
     */
    public void passAction(WebDriver driver, By elementLocator, String testData, List<Object> screenshot, String elementName) {
        //TODO: open calling methods, and test if Appium can also fetch the element name instead of passing null
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        List<List<Object>> attachments = new LinkedList<>();
        attachments.add(screenshot);
        passAction(driver, elementLocator, actionName, testData, attachments, elementName);
    }

    /**
     * Reports a successful element action with optional attachments.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param actionName action name to report
     * @param testData test data associated with the action
     * @param screenshots screenshot attachments payload
     * @param elementName resolved element name for reporting
     */
    public void passAction(WebDriver driver, By elementLocator, String actionName, String testData, List<List<Object>> screenshots, String elementName) {
        reportActionResult(driver, actionName, testData, elementLocator, screenshots, elementName, true);
    }

    /**
     * Reports a failed element action using inferred action name and optional root cause.
     *
     * @param driver the active WebDriver instance
     * @param elementLocator locator of the target element
     * @param rootCauseException optional root cause exceptions
     */
    public void failAction(WebDriver driver, By elementLocator, Throwable... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(driver, actionName, null, elementLocator, null, rootCauseException);
    }

    /**
     * Reports a failed element action with test data and optional root cause.
     *
     * @param driver the active WebDriver instance
     * @param testData test data associated with the action
     * @param elementLocator locator of the target element
     * @param rootCauseException optional root cause exceptions
     */
    public void failAction(WebDriver driver, String testData, By elementLocator, Throwable... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(driver, actionName, testData, elementLocator, null, rootCauseException);
    }

    /**
     * Reports a failed element action with explicit attachments and optional root cause.
     *
     * @param driver the active WebDriver instance
     * @param testData test data associated with the action
     * @param elementLocator locator of the target element
     * @param attachments pre-collected attachments
     * @param rootCauseException optional root cause exceptions
     */
    public void failAction(WebDriver driver, String testData, By elementLocator, List<List<Object>> attachments, Throwable... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(driver, actionName, testData, elementLocator, attachments, rootCauseException);
    }

    /**
     * Reports a failed element action using explicit action metadata and optional root cause.
     *
     * @param driver the active WebDriver instance
     * @param actionName action name to report
     * @param testData test data associated with the action
     * @param elementLocator locator of the target element
     * @param screenshots optional screenshot attachments
     * @param rootCauseException optional root cause exceptions
     */
    @SuppressWarnings({"PMD.CompareObjectsWithEquals", "PMD.UnnecessaryFullyQualifiedName"})
    public void failAction(WebDriver driver, String actionName, String testData, By elementLocator, List<List<Object>> screenshots, Throwable... rootCauseException) {
        String elementName = resolveFailureElementName(driver, elementLocator, rootCauseException);
        String message = reportFailureMessage(driver, actionName, testData, elementLocator, screenshots, elementName, rootCauseException);
        if (rootCauseException.length >= 1) {
            throw createFailureWrapper(message, rootCauseException[0]);
        }
        throw new RuntimeException(message);
    }

    @SuppressWarnings("PMD.CompareObjectsWithEquals")
    private String resolveFailureElementName(WebDriver driver, By elementLocator, Throwable... rootCauseException) {
        if (elementLocator == null) {
            return "";
        }
        String elementName = JavaHelper.formatLocatorToString(elementLocator);
        if (rootCauseException.length < 1 || !isAccessibleNameLookupAllowed(rootCauseException[0])) {
            return elementName;
        }
        try {
            if (!RuntimeGuiBridge.isMobileNativeExecution()) {
                var accessibleName = ((WebElement) this.identifyUniqueElement(driver, elementLocator).get(1)).getAccessibleName();
                if (accessibleName != null && !accessibleName.isBlank()) {
                    return accessibleName;
                }
            }
        } catch (RuntimeException evidenceFailure) {
            if (evidenceFailure != rootCauseException[0]) {
                rootCauseException[0].addSuppressed(evidenceFailure);
            }
        }
        return elementName;
    }

    @SuppressWarnings("PMD.CompareObjectsWithEquals")
    private static boolean isAccessibleNameLookupAllowed(Throwable failure) {
        Class<?> rootClass = Throwables.getRootCause(failure).getClass();
        return rootClass != MultipleElementsFoundException.class
                && rootClass != NoSuchElementException.class
                && rootClass != InvalidSelectorException.class;
    }

    private String reportFailureMessage(
            WebDriver driver, String actionName, String testData, By elementLocator,
            List<List<Object>> screenshots, String elementName, Throwable... rootCauseException) {
        try {
            if (rootCauseException.length >= 1) {
                return reportActionResult(driver, actionName, testData, elementLocator, screenshots, elementName, false, rootCauseException[0]);
            }
            return reportActionResult(driver, actionName, testData, null, screenshots, elementName, false);
        } catch (RuntimeException reportingFailure) {
            if (rootCauseException.length < 1) {
                throw reportingFailure;
            }
            RuntimeException actionFailure = createFailureWrapper(
                    "Action failed and failure evidence could not be captured.", rootCauseException[0]);
            actionFailure.addSuppressed(reportingFailure);
            throw actionFailure;
        }
    }

    /**
     * Builds a user-facing report message for element actions.
     *
     * @param actionName action name
     * @param testData action test data
     * @param elementName resolved element name
     * @param passFailStatus action status flag
     * @return formatted report message
     */
    public String createReportMessage(String actionName, String testData, String elementName, Boolean passFailStatus) {
        String message = "";

        if (Boolean.FALSE.equals(passFailStatus)) {
            message = message + "Failed to ";
        }

        actionName = JavaHelper.convertToSentenceCase(actionName);

        message = message + actionName;

        if (testData != null && !testData.isEmpty() && testData.length() < 500) {
            message = message + " \"" + testData.trim() + "\"";
        }

        if ((elementName != null && !elementName.isEmpty())) {
            var preposition = getPreposition(actionName);
            message = message + preposition + "\"" + elementName.trim() + "\"";
        }

        message = message + ".";
        return message;
    }

    private String getPreposition(String actionName) {
        var preposition = " ";
        if (actionName.toLowerCase().contains("type") || actionName.toLowerCase().contains("setproperty value using javascript")) {
            preposition = " into ";
        } else if (actionName.toLowerCase().contains("get") || actionName.toLowerCase().contains("select")) {
            preposition = " from ";
        } else if (actionName.toLowerCase().contains("clipboard")) {
            preposition = " on ";
        } else if (actionName.toLowerCase().contains("drag and drop") || actionName.toLowerCase().contains("key press") || actionName.toLowerCase().contains("wait") || actionName.toLowerCase().contains("submit") || actionName.toLowerCase().contains("switch")) {
            preposition = " against ";
        } else if (actionName.toLowerCase().contains("hover")) {
            preposition = " over ";
        }
        return preposition;
    }

    private List<List<Object>> createReportAttachments(WebDriver driver, String actionName, String testData, By elementLocator, List<List<Object>> screenshots, Boolean passFailStatus, Throwable... rootCauseException) {
        String formattedAction = JavaHelper.convertToSentenceCase(actionName);
        List<List<Object>> attachments = new ArrayList<>();
        if (testData != null && testData.length() >= 500) {
            attachments.add(Arrays.asList("Element Action Test Data - " + formattedAction, "Actual Value", testData));
        }
        appendScreenshotAttachments(attachments, driver, formattedAction, testData, elementLocator, screenshots, passFailStatus);
        appendPageSnapshotAttachment(attachments, driver, formattedAction, passFailStatus);
        if (rootCauseException != null && rootCauseException.length >= 1) {
            attachments.add(Arrays.asList("Element Action Exception - " + formattedAction, "Stacktrace",
                    ReportManagerHelper.formatStackTraceToLogEntry(rootCauseException[0])));
        }
        if (attachments.isEmpty() || (attachments.size() == 1 && attachments.getFirst().isEmpty())) {
            return null;
        }
        return attachments;
    }

    private void appendScreenshotAttachments(
            List<List<Object>> attachments, WebDriver driver, String formattedAction, String testData,
            By elementLocator, List<List<Object>> screenshots, Boolean passFailStatus) {
        if (screenshots != null && !screenshots.isEmpty()) {
            attachments.addAll(screenshots);
            return;
        }
        if (driver == null) {
            return;
        }
        By screenshotTarget = formattedAction.equals("Identify unique element") ? null : elementLocator;
        List<Object> newScreenshot = takeScreenshot(driver, screenshotTarget, formattedAction, testData, passFailStatus);
        if (newScreenshot != null && !newScreenshot.isEmpty()) {
            attachments.add(newScreenshot);
        }
    }

    private void appendPageSnapshotAttachment(
            List<List<Object>> attachments, WebDriver driver, String formattedAction, Boolean passFailStatus) {
        boolean capturePageSource = Boolean.FALSE.equals(passFailStatus)
                || com.shaft.properties.internal.Properties.visuals.whenToTakePageSourceSnapshot().equalsIgnoreCase("always");
        if (driver == null || !capturePageSource) {
            return;
        }
        long profilerStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        var pageSnapshot = ScreenshotHelper.capturePageSnapshot(driver, cause -> {
            ReportManagerHelper.logDiscrete(cause);
            FailureReporter.fail(ElementActionsHelper.class, "Failed to capture page snapshot.", cause);
        });
        if (profilerStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("page snapshot", formattedAction,
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerStart));
        }
        String attachmentType = resolveSnapshotAttachmentType(pageSnapshot);
        attachments.add(Arrays.asList(attachmentType, formattedAction, pageSnapshot));
    }

    private static String resolveSnapshotAttachmentType(String pageSnapshot) {
        if (pageSnapshot == null) {
            return "";
        }
        if (pageSnapshot.startsWith("From: <Saved by Blink>")) {
            return PAGE_SNAPSHOT_ATTACHMENT_TYPE;
        }
        if (pageSnapshot.startsWith("<html")) {
            return PAGE_HTML_ATTACHMENT_TYPE;
        }
        return "";
    }

    /**
     * Finalizes action reporting by logging formatted message and attachments.
     *
     * @param driver the active WebDriver instance
     * @param actionName action name, or {@code null} to infer from stack trace
     * @param testData action test data
     * @param elementLocator locator of the target element
     * @param screenshots pre-collected screenshots
     * @param elementName resolved element name
     * @param passFailStatus action status flag
     * @param rootCauseException optional root cause exceptions
     * @return final report message
     */
    public String reportActionResult(WebDriver driver, String actionName, String testData, By elementLocator, List<List<Object>> screenshots, String elementName, Boolean passFailStatus, Throwable... rootCauseException) {
        if (actionName == null) {
            actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        }
        String message = createReportMessage(actionName, testData, elementName, passFailStatus);
        List<List<Object>> attachments = createReportAttachments(driver, actionName, testData, elementLocator, screenshots, passFailStatus, rootCauseException);

        if (!Boolean.TRUE.equals(passFailStatus) && rootCauseException != null && rootCauseException.length > 0) {
            var rootCauseThrowable = Throwables.getRootCause(rootCauseException[0]);
            var rootCauseMessage = rootCauseThrowable.getLocalizedMessage();
            String rootCause = " Root cause: \"" + rootCauseThrowable.getClass().getName() + ": " + (rootCauseMessage != null ? rootCauseMessage.split("\n")[0] : "No message") + "\"";
            message += rootCause;
        }
        CheckpointStatus status = Boolean.TRUE.equals(passFailStatus) ? CheckpointStatus.PASS : CheckpointStatus.FAIL;
        if (!isSilent || actionName.equals("identifyUniqueElement")) {
            if (attachments != null && !attachments.isEmpty()) {
                long profilerStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
                ReportManagerHelper.log(message, attachments, status);
                if (profilerStart != 0L) {
                    FlakeProfiler.recordEvidenceCapture("report attachment", actionName,
                            TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerStart));
                }
            } else {
                ReportManagerHelper.log(message, null, status);
            }
        }
        if (!isSilent) {
            ElementTraceHelper.recordElementTrace(driver, actionName, testData, elementLocator,
                    message, elementName, passFailStatus, attachments, rootCauseException);
        }
        return message;
    }

    /**
     * Strategies used to extract textual content from a web element.
     */
    @Getter
    public enum TextDetectionStrategy {
        /** Reads text via WebElement#getText(). */
        TEXT("text"),
        /** Reads text via DOM textContent property. */
        CONTENT("textContent"),
        /** Reads text via DOM value property. */
        VALUE("value"),
        /** Represents an unresolved text strategy. */
        UNDEFINED("undefined");
        private final String value;

        TextDetectionStrategy(String strategy) {
            this.value = strategy;
        }

    }
}
