package com.shaft.gui.internal.locator;

import com.shaft.properties.internal.Properties;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.ios.IOSDriver;
import lombok.NonNull;
import org.openqa.selenium.By;
import org.openqa.selenium.SearchContext;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.WrapsDriver;

import javax.annotation.Nullable;
import java.io.Serial;
import java.io.Serializable;
import java.util.List;
import java.util.Locale;
import java.util.Objects;

/**
 * Platform-scoped mobile {@link By} that dispatches exclusively to the Android or iOS locator at
 * lookup time so deep Android Jetpack Compose hierarchies never pay 10-55s multi-predicate XPath
 * union costs for iOS {@code @name}/{@code @label} branches (#8283).
 */
public final class MobilePlatformLocator extends By implements Serializable {
    @Serial
    private static final long serialVersionUID = 1L;

    private final By androidLocator;
    private final By iosLocator;

    public MobilePlatformLocator(@NonNull By androidLocator, @NonNull By iosLocator) {
        this.androidLocator = androidLocator;
        this.iosLocator = iosLocator;
    }

    public By androidLocator() {
        return androidLocator;
    }

    public By iosLocator() {
        return iosLocator;
    }

    /**
     * Resolves the active platform branch for the given {@link SearchContext}.
     *
     * @param context active driver or element search context
     * @return {@link #iosLocator()} on iOS sessions, otherwise {@link #androidLocator()}
     */
    public By resolveFor(SearchContext context) {
        WebDriver unwrapped = unwrapDriver(context);
        if (unwrapped instanceof IOSDriver) {
            return iosLocator;
        }
        if (unwrapped instanceof AndroidDriver) {
            return androidLocator;
        }
        String configured = Properties.platform != null
                ? Properties.platform.targetPlatform()
                : "";
        if (configured != null && configured.toLowerCase(Locale.ROOT).contains("ios")) {
            return iosLocator;
        }
        return androidLocator;
    }

    @Override
    public List<WebElement> findElements(SearchContext context) {
        return resolveFor(context).findElements(context);
    }

    @Override
    public boolean equals(@Nullable Object o) {
        if (this == o) {
            return true;
        }
        if (!(o instanceof MobilePlatformLocator that)) {
            return false;
        }
        return Objects.equals(androidLocator, that.androidLocator)
                && Objects.equals(iosLocator, that.iosLocator);
    }

    @Override
    public int hashCode() {
        return Objects.hash(androidLocator, iosLocator);
    }

    @Override
    public String toString() {
        return "By.mobilePlatform(android=" + androidLocator + ", ios=" + iosLocator + ")";
    }

    @Nullable
    private static WebDriver unwrapDriver(SearchContext context) {
        SearchContext current = context;
        while (current instanceof WrapsDriver wraps) {
            WebDriver inner = wraps.getWrappedDriver();
            if (inner == null || inner.equals(current)) {
                break;
            }
            if (inner instanceof IOSDriver || inner instanceof AndroidDriver) {
                return inner;
            }
            current = inner;
        }
        return current instanceof WebDriver webDriver ? webDriver : null;
    }

    /**
     * Fluent builder for {@link MobilePlatformLocator}.
     */
    public static final class Builder {
        @Nullable
        private By android;
        @Nullable
        private By ios;

        /**
         * Sets the Android-only locator branch.
         *
         * @param locator Android locator (prefer {@code AppiumBy.androidUIAutomator} or narrow {@code @resource-id})
         * @return this builder
         */
        public Builder android(@NonNull By locator) {
            this.android = locator;
            return this;
        }

        /**
         * Sets the iOS-only locator branch.
         *
         * @param locator iOS locator (prefer {@code AppiumBy.accessibilityId} or {@code iOSNsPredicateString})
         * @return this builder
         */
        public Builder ios(@NonNull By locator) {
            this.ios = locator;
            return this;
        }

        /**
         * Builds the immutable platform-scoped mobile locator.
         *
         * @return configured {@link MobilePlatformLocator}
         */
        public MobilePlatformLocator build() {
            if (android == null || ios == null) {
                throw new IllegalStateException("Both android(...) and ios(...) locators must be specified.");
            }
            return new MobilePlatformLocator(android, ios);
        }
    }
}
