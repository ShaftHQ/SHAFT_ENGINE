package com.shaft.tools.io.internal;

import com.shaft.tools.io.trace.TraceEvent;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.WebDriver;

import javax.annotation.Nullable;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.BooleanSupplier;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.function.Supplier;

/**
 * Runtime SPI bridge owned by {@code com.shaft.tools.io.internal} so reporting and trace
 * recorders can query active driver, Playwright, console, and locator-health providers without
 * importing {@code com.shaft.driver.*} or {@code com.shaft.gui.*}.
 */
public final class RuntimeGuiBridge {
    /** Emulated device metrics snapshot mirrored from driver emulation configuration. */
    public record EmulatedDeviceSnapshot(String deviceName, String viewport, double pixelRatio, String userAgent) {
    }

    /** Active Playwright session summary needed by trace/observability collectors. */
    public interface PlaywrightAccess {
        /** Drains console messages from the active Playwright session, returning {@code true} if active. */
        boolean drainConsoleIfActive();

        /** Stops active Playwright tracing if running. */
        void stopTraceIfRunning();

        /** Returns the active Playwright page HTML content when available. */
        @Nullable String currentPageContent();

        /** Returns the active Playwright browser name when available. */
        @Nullable String runtimeBrowserName();

        /** Returns {@code true} if a Playwright session is currently active. */
        boolean hasActiveSession();

        /** Returns the backend resolved for the active Playwright session. */
        com.shaft.gui.capabilities.AutomationBackend activeBackend();

        /** Returns the most recently written Playwright native trace path, if any. */
        @Nullable Path lastTracePath();

        /** Clears the remembered Playwright native trace path. */
        void clearLastTracePath();
    }

    private static volatile Supplier<WebDriver> activeDriverSupplier = () -> null;
    private static volatile BooleanSupplier mobileNativeSupplier = () -> false;
    private static volatile BooleanSupplier mobileWebSupplier = () -> false;
    private static volatile BooleanSupplier notMobileSupplier = () -> true;
    private static volatile Function<String, Optional<EmulatedDeviceSnapshot>> emulatedDeviceLookup = s -> Optional.empty();
    private static volatile Function<WebDriver, Capabilities> capabilitiesLookup = d -> null;
    private static volatile Function<WebDriver, com.shaft.gui.capabilities.AutomationBackend> webDriverBackendLookup =
            d -> com.shaft.gui.capabilities.AutomationBackend.UNKNOWN;
    private static volatile Predicate<WebDriver> bidiHealthyCheck = d -> false;
    private static volatile Consumer<WebDriver> bidiDrainer = d -> { };
    private static volatile java.util.function.BiConsumer<WebDriver, List<?>> legacyRetainer =
            (d, entries) -> { };
    private static volatile BooleanSupplier locatorHealthEnabled = () -> false;
    private static volatile Supplier<String> locatorHealthJson = () -> "{\"enabled\": false}";
    @Nullable
    private static volatile PlaywrightAccess playwrightAccess;
    private static volatile Consumer<WebDriver> lighthouseGenerator;
    private static volatile Consumer<Object> windowMaximizer;

    private RuntimeGuiBridge() {
        throw new IllegalStateException("Utility class");
    }

    /** Registers active WebDriver and mobile-mode suppliers from {@code DriverFactoryHelper}. */
    public static void registerDriverAccess(
            Supplier<WebDriver> activeDriver,
            BooleanSupplier mobileNative,
            BooleanSupplier mobileWeb,
            BooleanSupplier notMobile) {
        activeDriverSupplier = activeDriver;
        mobileNativeSupplier = mobileNative;
        mobileWebSupplier = mobileWeb;
        notMobileSupplier = notMobile;
        driverAccessRegistered = true;
    }

    /** Registers emulated device profile lookup. */
    public static void registerEmulatedDeviceLookup(Function<String, Optional<EmulatedDeviceSnapshot>> lookup) {
        emulatedDeviceLookup = lookup;
        emulatedDeviceRegistered = true;
    }

    /** Registers live capability lookup. */
    public static void registerCapabilityLookup(Function<WebDriver, Capabilities> capabilities) {
        capabilitiesLookup = capabilities;
        capabilityRegistered = true;
    }

    /** Registers WebDriver automation backend resolver. */
    public static void registerWebDriverBackendLookup(
            Function<WebDriver, com.shaft.gui.capabilities.AutomationBackend> backend) {
        webDriverBackendLookup = backend;
        backendRegistered = true;
    }

    /** Registers capability and backend resolvers. */
    public static void registerCapabilityAccess(
            Function<WebDriver, Capabilities> capabilities,
            Function<WebDriver, com.shaft.gui.capabilities.AutomationBackend> backend) {
        registerCapabilityLookup(capabilities);
        registerWebDriverBackendLookup(backend);
    }

    /** Registers BiDi console health and drain callbacks. */
    public static void registerBidiConsoleAccess(
            Predicate<WebDriver> bidiHealthy,
            Consumer<WebDriver> drainBidi) {
        bidiHealthyCheck = bidiHealthy;
        bidiDrainer = drainBidi;
        bidiRegistered = true;
    }

    /** Registers legacy console snapshot retainer callback. */
    public static void registerLegacyConsoleRetainer(
            java.util.function.BiConsumer<WebDriver, List<?>> retainLegacy) {
        legacyRetainer = retainLegacy;
        legacyConsoleRegistered = true;
    }

    /** Registers console log source callbacks. */
    public static void registerConsoleAccess(
            Predicate<WebDriver> bidiHealthy,
            Consumer<WebDriver> drainBidi,
            java.util.function.BiConsumer<WebDriver, List<?>> retainLegacy) {
        registerBidiConsoleAccess(bidiHealthy, drainBidi);
        registerLegacyConsoleRetainer(retainLegacy);
    }

    /** Registers locator health summary callbacks. */
    public static void registerLocatorHealthAccess(BooleanSupplier enabled, Supplier<String> summaryJson) {
        locatorHealthEnabled = enabled;
        locatorHealthJson = summaryJson;
        locatorHealthRegistered = true;
    }

    /** Registers Playwright session/trace access. */
    public static void registerPlaywrightAccess(@Nullable PlaywrightAccess access) {
        playwrightAccess = access;
    }

    /** Registers browser window maximizer callback without coupling {@code driver} to {@code browser}. */
    public static void registerWindowMaximizer(Consumer<Object> maximizer) {
        windowMaximizer = maximizer;
    }

    /** Maximizes the browser window for the supplied {@code DriverFactoryHelper} without direct dependency. */
    public static void maximizeWindow(@Nullable Object driverFactoryHelper) {
        Consumer<Object> maximizer = windowMaximizer;
        if (maximizer == null) {
            ensureInitialized("com.shaft.gui.browser.BrowserActions");
            maximizer = windowMaximizer;
        }
        if (maximizer != null && driverFactoryHelper != null) {
            maximizer.accept(driverFactoryHelper);
        }
    }

    /** Registers the performance Lighthouse generator without coupling {@code gui} to {@code performance}. */
    public static void registerLighthouseGenerator(Consumer<WebDriver> generator) {
        lighthouseGenerator = generator;
    }

    /** Runs Lighthouse report generation for the active driver. */
    public static void generateLighthouseReport(@Nullable WebDriver driver) {
        Consumer<WebDriver> generator = lighthouseGenerator;
        if (generator == null) {
            ensureInitialized("com.shaft.performance.internal.LightHouseGenerateReport");
            generator = lighthouseGenerator;
        }
        if (generator != null) {
            generator.accept(driver);
        }
    }

    private static volatile boolean driverAccessRegistered;
    private static volatile boolean emulatedDeviceRegistered;
    private static volatile boolean capabilityRegistered;
    private static volatile boolean backendRegistered;
    private static volatile boolean bidiRegistered;
    private static volatile boolean legacyConsoleRegistered;
    private static volatile boolean locatorHealthRegistered;

    private static void ensureDriverAccess() {
        if (!driverAccessRegistered) {
            ensureInitialized("com.shaft.driver.internal.DriverFactory.DriverFactoryHelper");
        }
    }

    private static void ensureBidiAccess() {
        if (!bidiRegistered) {
            ensureInitialized("com.shaft.gui.browser.internal.BidiConsoleLogSource");
        }
    }

    private static void ensureInitialized(String className) {
        try {
            Class.forName(className, true, RuntimeGuiBridge.class.getClassLoader());
        } catch (ClassNotFoundException | LinkageError ignored) {
            // Best-effort lazy initialization when callers invoke reporting directly in unit tests.
        }
    }

    public static @Nullable WebDriver activeDriver() {
        ensureDriverAccess();
        return activeDriverSupplier.get();
    }

    public static boolean isMobileNativeExecution() {
        ensureDriverAccess();
        return mobileNativeSupplier.getAsBoolean();
    }

    public static boolean isMobileWebExecution() {
        ensureDriverAccess();
        return mobileWebSupplier.getAsBoolean();
    }

    public static boolean isNotMobileExecution() {
        ensureDriverAccess();
        return notMobileSupplier.getAsBoolean();
    }

    public static Optional<EmulatedDeviceSnapshot> emulatedDeviceProfile(String deviceName) {
        if (!emulatedDeviceRegistered) {
            ensureInitialized("com.shaft.driver.internal.DriverFactory.EmulatedDeviceProfiles");
        }
        return emulatedDeviceLookup.apply(deviceName);
    }

    public static @Nullable Capabilities capabilities(@Nullable WebDriver driver) {
        if (!capabilityRegistered) {
            ensureInitialized("com.shaft.gui.capabilities.internal.LiveSessionSupport");
        }
        return capabilitiesLookup.apply(driver);
    }

    public static com.shaft.gui.capabilities.AutomationBackend webDriverBackend(@Nullable WebDriver driver) {
        if (!backendRegistered) {
            ensureInitialized("com.shaft.gui.capabilities.internal.AutomationCapabilityResolver");
        }
        return driver == null
                ? com.shaft.gui.capabilities.AutomationBackend.UNKNOWN
                : webDriverBackendLookup.apply(driver);
    }

    public static boolean isBidiConsoleHealthy(@Nullable WebDriver driver) {
        ensureBidiAccess();
        return bidiHealthyCheck.test(driver);
    }

    public static void drainBidiConsole(WebDriver driver) {
        ensureBidiAccess();
        bidiDrainer.accept(driver);
    }

    public static void retainLegacyConsole(WebDriver driver, List<?> retained) {
        if (!legacyConsoleRegistered) {
            ensureInitialized("com.shaft.gui.browser.internal.LegacyConsoleLogSource");
        }
        legacyRetainer.accept(driver, retained);
    }

    public static boolean isLocatorHealthEnabled() {
        if (!locatorHealthRegistered) {
            ensureInitialized("com.shaft.gui.internal.locator.LocatorHealthReporter");
        }
        return locatorHealthEnabled.getAsBoolean();
    }

    public static String locatorHealthSummaryJson() {
        if (!locatorHealthRegistered) {
            ensureInitialized("com.shaft.gui.internal.locator.LocatorHealthReporter");
        }
        return locatorHealthJson.get();
    }

    public static @Nullable PlaywrightAccess playwright() {
        if (playwrightAccess == null) {
            ensureInitialized("com.shaft.gui.playwright.internal.PlaywrightSessionManager");
        }
        return playwrightAccess;
    }
}
