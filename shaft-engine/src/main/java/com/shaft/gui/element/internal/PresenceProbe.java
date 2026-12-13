package com.shaft.gui.element.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.InvalidSelectorException;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.SearchContext;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;

import javax.annotation.Nullable;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.BooleanSupplier;
import java.util.function.Supplier;

/**
 * Report-free presence and state polling for optional or async controls (issues #6842, #8298).
 * Uses only {@code findElements} and element state reads, so it behaves consistently across web
 * and mobile native sessions without failing or logging a report step.
 */
public final class PresenceProbe {
    static final Duration POLL_INTERVAL = Duration.ofMillis(250);

    private PresenceProbe() {
    }

    /**
     * Polls until any locator matches at least one element or the timeout elapses.
     *
     * @param context  the driver (or element) to search in
     * @param timeout  the maximum time to wait; {@link Duration#ZERO} checks exactly once
     * @param locators the candidate locators, checked in order on every poll
     * @return the first locator that matched, or empty when none appeared in time
     */
    public static Optional<By> firstPresent(SearchContext context, Duration timeout, By... locators) {
        return firstPresent(context, timeout, POLL_INTERVAL, locators);
    }

    static Optional<By> firstPresent(SearchContext context, Duration timeout, Duration poll, By... locators) {
        if (locators == null || locators.length == 0) {
            throw new IllegalArgumentException("At least one locator is required.");
        }
        return withZeroImplicitWait(context, () -> pollUntil(timeout, poll, () -> matchOnce(context, locators)));
    }

    /**
     * Polls until the located element exists and reports enabled across web and mobile native sessions.
     *
     * @param context        the driver (or element) to search in
     * @param elementLocator the target element locator
     * @param timeout        the maximum time to wait; {@link Duration#ZERO} checks once
     * @return {@code true} when the element became enabled within {@code timeout}; {@code false} otherwise
     */
    public static boolean waitUntilEnabled(SearchContext context, By elementLocator, Duration timeout) {
        return waitUntilEnabledState(context, elementLocator, timeout, POLL_INTERVAL, true);
    }

    /**
     * Polls until the located element exists and reports disabled across web and mobile native sessions.
     *
     * @param context        the driver (or element) to search in
     * @param elementLocator the target element locator
     * @param timeout        the maximum time to wait; {@link Duration#ZERO} checks once
     * @return {@code true} when the element became disabled within {@code timeout}; {@code false} otherwise
     */
    public static boolean waitUntilDisabled(SearchContext context, By elementLocator, Duration timeout) {
        return waitUntilEnabledState(context, elementLocator, timeout, POLL_INTERVAL, false);
    }

    static boolean waitUntilEnabledState(SearchContext context, By elementLocator, Duration timeout,
                                         Duration poll, boolean expectedEnabled) {
        Objects.requireNonNull(context, "context");
        Objects.requireNonNull(elementLocator, "elementLocator");
        return withZeroImplicitWait(context,
                () -> pollUntil(timeout, poll, () -> matchEnabledState(context, elementLocator, expectedEnabled)))
                .isPresent();
    }

    /**
     * Resolves the default wait duration from {@code defaultElementIdentificationTimeout}.
     */
    public static Duration defaultWaitDuration() {
        return Duration.ofMillis(Math.max(
                0L, Math.round(Properties.timeouts.defaultElementIdentificationTimeout() * 1000.0)));
    }

    /**
     * Polls until {@code condition} returns {@code true} or {@code timeout} elapses.
     */
    public static boolean pollUntil(Duration timeout, BooleanSupplier condition) {
        Objects.requireNonNull(condition, "condition");
        return pollUntil(timeout, POLL_INTERVAL,
                () -> condition.getAsBoolean() ? Optional.of(Boolean.TRUE) : Optional.empty())
                .isPresent();
    }

    private static <T> Optional<T> pollUntil(Duration timeout, Duration poll, Supplier<Optional<T>> probe) {
        Objects.requireNonNull(timeout, "timeout");
        long deadline = System.nanoTime() + Math.max(0L, timeout.toNanos());
        while (true) {
            Optional<T> found = probe.get();
            if (found.isPresent() || System.nanoTime() >= deadline) {
                return found;
            }
            try {
                Thread.sleep(Math.max(1L, Math.min(poll.toMillis(), (deadline - System.nanoTime()) / 1_000_000L)));
            } catch (InterruptedException interrupted) {
                Thread.currentThread().interrupt();
                return Optional.empty();
            }
        }
    }

    /**
     * Checks once whether {@code elementLocator} matches with WebDriver implicit wait temporarily set
     * to {@link Duration#ZERO} (#8336).
     */
    public static boolean isPresentImmediately(SearchContext context, By elementLocator) {
        Objects.requireNonNull(context, "context");
        Objects.requireNonNull(elementLocator, "elementLocator");
        return firstPresent(context, Duration.ZERO, elementLocator).isPresent();
    }

    /**
     * Checks whether the element exists, reports displayed, and its vertical center lies within
     * safe viewport bounds clear of top system chrome and bottom floating nav bars (#8336).
     */
    public static boolean isDisplayedInSafeViewport(WebDriver driver, By elementLocator) {
        return isDisplayedInSafeViewport(driver, elementLocator, 0.0, 0.83);
    }

    /**
     * Checks whether the element exists, reports displayed, and its vertical center lies within
     * {@code [topInsetFraction, bottomMaxFraction]} of the viewport height (plus horizontal overlap) (#8336).
     */
    public static boolean isDisplayedInSafeViewport(WebDriver driver, By elementLocator,
                                                    double topInsetFraction, double bottomMaxFraction) {
        Objects.requireNonNull(driver, "driver");
        Objects.requireNonNull(elementLocator, "elementLocator");
        return withZeroImplicitWait(driver, () -> {
            List<WebElement> matches;
            try {
                matches = driver.findElements(elementLocator);
            } catch (InvalidSelectorException invalidLocator) {
                throw invalidLocator;
            } catch (WebDriverException transientFailure) {
                return false;
            }
            if (matches == null || matches.isEmpty()) {
                return false;
            }
            try {
                WebElement element = matches.getFirst();
                if (!element.isDisplayed()) {
                    return false;
                }
                Rectangle rect = element.getRect();
                var manage = driver.manage();
                var window = manage == null ? null : manage.window();
                Dimension size = window == null ? null : window.getSize();
                return isWithinSafeViewport(rect, size, topInsetFraction, bottomMaxFraction);
            } catch (RuntimeException ignored) {
                return false;
            }
        });
    }

    static boolean isWithinSafeViewport(@Nullable Rectangle rect, @Nullable Dimension window,
                                        double topInsetFraction, double bottomMaxFraction) {
        if (rect == null || window == null
                || rect.getWidth() <= 0 || rect.getHeight() <= 0
                || window.getWidth() <= 0 || window.getHeight() <= 0) {
            return false;
        }
        int right = rect.getX() + rect.getWidth();
        int bottom = rect.getY() + rect.getHeight();
        if (right <= 0 || rect.getX() >= window.getWidth()
                || bottom <= 0 || rect.getY() >= window.getHeight()) {
            return false;
        }
        double centerY = rect.getY() + rect.getHeight() / 2.0;
        double minY = window.getHeight() * Math.max(0.0, topInsetFraction);
        double maxY = window.getHeight() * Math.min(1.0, bottomMaxFraction);
        return centerY >= minY && centerY < maxY;
    }

    private static Optional<Boolean> matchEnabledState(SearchContext context, By elementLocator, boolean expectedEnabled) {
        try {
            List<WebElement> matches = context.findElements(elementLocator);
            if (matches.isEmpty()) {
                return Optional.empty();
            }
            return ElementClassifier.isElementEnabled(matches.getFirst()) == expectedEnabled
                    ? Optional.of(Boolean.TRUE)
                    : Optional.empty();
        } catch (InvalidSelectorException invalidLocator) {
            throw invalidLocator;
        } catch (WebDriverException transientLookupFailure) {
            // A stale or mid-transition node is not ready yet; keep polling.
            return Optional.empty();
        }
    }

    private static Optional<By> matchOnce(SearchContext context, By... locators) {
        for (By locator : locators) {
            if (isLocatorMatch(context, locator)) {
                return Optional.of(locator);
            }
        }
        return Optional.empty();
    }

    private static boolean isLocatorMatch(SearchContext context, By locator) {
        try {
            return !context.findElements(locator).isEmpty();
        } catch (InvalidSelectorException invalidLocator) {
            throw invalidLocator;
        } catch (WebDriverException transientLookupFailure) {
            // A stale or mid-transition page is "not present yet"; keep polling.
            return false;
        }
    }

    private static <T> T withZeroImplicitWait(SearchContext context, Supplier<T> probe) {
        WebDriver.Timeouts timeouts = null;
        Duration previousWait = null;
        if (context instanceof WebDriver webDriver) {
            try {
                var manage = webDriver.manage();
                timeouts = manage == null ? null : manage.timeouts();
                if (timeouts != null) {
                    previousWait = timeouts.getImplicitWaitTimeout();
                    if (previousWait != null && !previousWait.isZero()) {
                        timeouts.implicitlyWait(Duration.ZERO);
                    } else {
                        timeouts = null;
                    }
                }
            } catch (RuntimeException ignored) {
                timeouts = null;
            }
        }
        try {
            return probe.get();
        } finally {
            if (timeouts != null && previousWait != null) {
                try {
                    timeouts.implicitlyWait(previousWait);
                } catch (RuntimeException ignored) {
                    // Best-effort restore on closing/mocked sessions.
                }
            }
        }
    }
}
