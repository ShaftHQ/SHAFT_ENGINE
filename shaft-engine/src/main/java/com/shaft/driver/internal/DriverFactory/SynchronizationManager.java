package com.shaft.driver.internal.DriverFactory;

import com.shaft.properties.internal.Properties;
import com.shaft.gui.internal.exceptions.MultipleElementsFoundException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.remote.Browser;
import org.openqa.selenium.support.ui.FluentWait;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ExecutionException;

/**
 * Builds configured {@link FluentWait} instances used by SHAFT element actions.
 *
 * <p>Thread safety: instances are stateful per driver session and should not be shared
 * across different WebDriver sessions.</p>
 */
public class SynchronizationManager {
    private static final int ELEMENT_IDENTIFICATION_POLLING_DELAY = 100; // milliseconds

    // Pre-built immutable exception lists to avoid re-allocation per FluentWait call
    private static final List<Class<? extends Exception>> BASE_EXCEPTIONS = List.of(
            ClassCastException.class,
            org.openqa.selenium.NoSuchElementException.class,
            org.openqa.selenium.StaleElementReferenceException.class,
            org.openqa.selenium.JavascriptException.class,
            org.openqa.selenium.ElementClickInterceptedException.class,
            MultipleElementsFoundException.class,
            ExecutionException.class,
            InterruptedException.class
    );

    private static final List<Class<? extends Exception>> VISIBILITY_EXCEPTIONS = List.of(
            org.openqa.selenium.ElementNotInteractableException.class,
            org.openqa.selenium.InvalidElementStateException.class,
            org.openqa.selenium.interactions.MoveTargetOutOfBoundsException.class
    );

    private final WebDriver driver;
    private final boolean isSafari;

    /**
     * Creates a synchronization manager bound to a specific driver session.
     *
     * @param driver the target {@link WebDriver} instance
     */
    public SynchronizationManager(WebDriver driver) {
        this.driver = driver;
        this.isSafari = Properties.web.targetBrowserName().equalsIgnoreCase(Browser.SAFARI.browserName());
    }

    /**
     * Creates a fluent wait using default expected exceptions.
     *
     * @return a configured {@link FluentWait} instance
     */
    public FluentWait<WebDriver> fluentWait() {
        return fluentWait(false);
    }

    /**
     * Creates a fluent wait using default expected exceptions and a custom timeout.
     *
     * @param timeout maximum wait duration
     * @return a configured {@link FluentWait} instance
     */
    public FluentWait<WebDriver> fluentWait(Duration timeout) {
        return fluentWait(false, timeout);
    }

    /**
     * Creates a fluent wait and optionally includes visibility-related exceptions.
     *
     * @param isValidToCheckForVisibility {@code true} to include visibility exceptions,
     *                                    {@code false} otherwise
     * @return a configured {@link FluentWait} instance
     */
    public FluentWait<WebDriver> fluentWait(boolean isValidToCheckForVisibility) {
        return fluentWait(
                isValidToCheckForVisibility,
                Duration.ofSeconds((long) (Properties.timeouts.defaultElementIdentificationTimeout())));
    }

    /**
     * Creates a fluent wait and optionally includes visibility-related exceptions.
     *
     * @param isValidToCheckForVisibility {@code true} to include visibility exceptions,
     *                                    {@code false} otherwise
     * @param timeout maximum wait duration
     * @return a configured {@link FluentWait} instance
     */
    public FluentWait<WebDriver> fluentWait(boolean isValidToCheckForVisibility, Duration timeout) {
        return new FluentWait<>(driver)
                .withTimeout(timeout)
                .pollingEvery(Duration.ofMillis(ELEMENT_IDENTIFICATION_POLLING_DELAY))
                .ignoreAll(getExpectedExceptions(isValidToCheckForVisibility));
    }

    private List<Class<? extends Exception>> getExpectedExceptions(boolean isValidToCheckForVisibility) {
        // Fast path: no visibility check and no Safari — return cached base list directly
        if (!isValidToCheckForVisibility && !isSafari) {
            return BASE_EXCEPTIONS;
        }

        // Build a composite list only when extra exceptions are needed
        ArrayList<Class<? extends Exception>> expectedExceptions = new ArrayList<>(BASE_EXCEPTIONS);

        if (isValidToCheckForVisibility) {
            expectedExceptions.addAll(VISIBILITY_EXCEPTIONS);
        }

        // Safari/WebKit often omits a typed cause, so web (and mobile-web) waits ignore
        // generic WebDriverException. Mobile-native XCUI/UiAutomator sessions must not:
        // #7456 fail-fast for non-stale driver errors would otherwise wait out as TimeoutException
        // when CI leaves -DtargetBrowserName=safari set (Local E2E Safari jobs / #7530).
        if (isSafari && !DriverFactoryHelper.isMobileNativeExecution()) {
            expectedExceptions.add(org.openqa.selenium.WebDriverException.class);
        }

        return expectedExceptions;
    }
}
