package com.shaft.gui.element.internal;

import com.shaft.driver.SHAFT;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import org.openqa.selenium.By;
import org.openqa.selenium.InvalidSelectorException;
import org.openqa.selenium.SearchContext;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;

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
        return pollUntil(timeout, poll, () -> matchOnce(context, locators));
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
        return pollUntil(timeout, poll, () -> matchEnabledState(context, elementLocator, expectedEnabled))
                .isPresent();
    }

    /**
     * Resolves the default wait duration from {@code defaultElementIdentificationTimeout}.
     */
    public static Duration defaultWaitDuration() {
        return Duration.ofMillis(Math.max(
                0L, Math.round(SHAFT.Properties.timeouts.defaultElementIdentificationTimeout() * 1000.0)));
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
            try {
                if (!context.findElements(locator).isEmpty()) {
                    return Optional.of(locator);
                }
            } catch (InvalidSelectorException invalidLocator) {
                throw invalidLocator;
            } catch (WebDriverException transientLookupFailure) {
                // A stale or mid-transition page is "not present yet"; keep polling.
            }
        }
        return Optional.empty();
    }
}
