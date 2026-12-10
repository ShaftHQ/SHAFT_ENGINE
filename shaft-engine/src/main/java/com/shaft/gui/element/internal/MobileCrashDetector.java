package com.shaft.gui.element.internal;

import com.shaft.driver.SHAFT;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.driver.MobileLogError;
import com.shaft.gui.driver.MobileLogMessage;
import com.shaft.gui.mobile.internal.MobileLogSource;
import com.shaft.tools.internal.support.JavaHelper;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.InteractsWithApps;
import io.appium.java_client.android.AndroidDriver;
import org.openqa.selenium.By;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.logging.LogEntry;

import javax.annotation.Nullable;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;

/**
 * Detects mobile AUT crashes to the OS launcher and captures bounded foreground/logcat forensics
 * for {@link FailureEvidence} and {@code shaft-doctor} (#8296).
 */
public final class MobileCrashDetector {
    private static final int MIN_EMPTY_POLLS = 3;
    private static final long PROBE_THROTTLE_NANOS = TimeUnit.SECONDS.toNanos(1);
    private static final int MAX_FATAL_LINES = 5;
    private static final int MAX_LINE_CHARS = 400;
    private static final Set<String> LAUNCHER_MARKERS = Set.of(
            "nexuslauncher",
            "launcher3",
            "sec.android.app.launcher",
            "miui.home",
            "oneplus.launcher",
            "oppo.launcher",
            "huawei.android.launcher",
            "pixel.launcher",
            ".launcher");

    private MobileCrashDetector() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Fast-fail exception thrown when the target mobile AUT process is no longer running or crashed
     * back to the device launcher during an element wait (#8296). Extends {@link WebDriverException}
     * so mobile-native {@code FluentWait} aborts immediately instead of waiting out the full timeout.
     */
    public static final class AutCrashException extends WebDriverException {
        private final transient @Nullable MobileForensics forensics;

        public AutCrashException(String message) {
            this(message, null);
        }

        AutCrashException(String message, @Nullable MobileForensics forensics) {
            super(message);
            this.forensics = forensics;
        }

        @Nullable
        MobileForensics forensics() {
            return forensics;
        }
    }

    @Nullable
    static MobileForensics forensicsFrom(@Nullable Throwable failure) {
        for (Throwable cursor = failure; cursor != null; cursor = cursor.getCause()) {
            if (cursor instanceof AutCrashException crash && crash.forensics() != null) {
                return crash.forensics();
            }
        }
        return null;
    }

    record MobileForensics(
            String expectedAppId,
            String foregroundPackage,
            String foregroundActivity,
            String applicationState,
            List<String> fatalLogLines) {

        void putInto(Map<String, Object> target) {
            putIfNotBlank(target, "expectedAppId", expectedAppId);
            putIfNotBlank(target, "foregroundPackage", foregroundPackage);
            putIfNotBlank(target, "foregroundActivity", foregroundActivity);
            putIfNotBlank(target, "applicationState", applicationState);
            if (!fatalLogLines.isEmpty()) {
                target.put("androidRuntimeFatalLogs", fatalLogLines);
            }
        }
    }

    static final class Monitor {
        private int emptyPolls;
        private long lastProbeNanos;

        void checkOnEmptyLookup(WebDriver driver, By locator) {
            emptyPolls++;
            if (!DriverFactoryHelper.isMobileNativeExecution()
                    || !(driver instanceof AppiumDriver appiumDriver)
                    || emptyPolls < MIN_EMPTY_POLLS) {
                return;
            }
            long now = System.nanoTime();
            if (lastProbeNanos != 0L && (now - lastProbeNanos) < PROBE_THROTTLE_NANOS) {
                return;
            }
            lastProbeNanos = now;
            probeCrashIfExited(appiumDriver, driver, locator);
        }

        private static void probeCrashIfExited(AppiumDriver appiumDriver, WebDriver driver, By locator) {
            String expectedAppId = resolveExpectedAppId(appiumDriver);
            if (expectedAppId.isBlank()) {
                return;
            }
            String applicationState = queryAppState(driver, expectedAppId);
            if ("NOT_RUNNING".equalsIgnoreCase(applicationState)) {
                MobileForensics forensics = collectRemainingForensics(appiumDriver, driver, expectedAppId, applicationState, null);
                throw new AutCrashException(formatCrashMessage(locator, forensics), forensics);
            }
            if (!"RUNNING_IN_BACKGROUND".equalsIgnoreCase(applicationState)) {
                return;
            }
            String foregroundPackage = readForegroundPackage(driver);
            if (!isLauncherPackage(foregroundPackage)) {
                return;
            }
            MobileForensics forensics = collectRemainingForensics(appiumDriver, driver, expectedAppId, applicationState, foregroundPackage);
            if (!forensics.fatalLogLines().isEmpty()) {
                throw new AutCrashException(formatCrashMessage(locator, forensics), forensics);
            }
        }
    }

    static MobileForensics collect(@Nullable WebDriver driver) {
        if (!(driver instanceof AppiumDriver appiumDriver)) {
            return new MobileForensics("", "", "", "", List.of());
        }
        String expectedAppId = resolveExpectedAppId(appiumDriver);
        String applicationState = expectedAppId.isBlank() ? "" : queryAppState(driver, expectedAppId);
        return collectRemainingForensics(appiumDriver, driver, expectedAppId, applicationState, null);
    }

    private static MobileForensics collectRemainingForensics(
            AppiumDriver appiumDriver,
            WebDriver driver,
            String expectedAppId,
            String applicationState,
            @Nullable String resolvedPackage) {
        String foregroundPackage = resolvedPackage != null ? resolvedPackage : readForegroundPackage(driver);
        String foregroundActivity = driver instanceof AndroidDriver androidDriver
                ? safeString(androidDriver::currentActivity)
                : "";
        List<String> fatalLogLines = collectFatalLogLines(appiumDriver);
        return new MobileForensics(
                expectedAppId, foregroundPackage, foregroundActivity, applicationState, fatalLogLines);
    }

    private static String readForegroundPackage(WebDriver driver) {
        return driver instanceof AndroidDriver androidDriver ? safeString(androidDriver::getCurrentPackage) : "";
    }

    private static String queryAppState(WebDriver driver, String expectedAppId) {
        return driver instanceof InteractsWithApps apps && !expectedAppId.isBlank()
                ? safeString(() -> String.valueOf(apps.queryAppState(expectedAppId)))
                : "";
    }

    static boolean isAutCrashed(MobileForensics forensics) {
        if (forensics.expectedAppId().isBlank()) {
            return false;
        }
        if ("NOT_RUNNING".equalsIgnoreCase(forensics.applicationState())) {
            return true;
        }
        return "RUNNING_IN_BACKGROUND".equalsIgnoreCase(forensics.applicationState())
                && isLauncherPackage(forensics.foregroundPackage())
                && !forensics.fatalLogLines().isEmpty();
    }

    static boolean isLauncherPackage(@Nullable String packageName) {
        if (packageName == null || packageName.isBlank()) {
            return false;
        }
        String lower = packageName.toLowerCase(Locale.ROOT);
        for (String marker : LAUNCHER_MARKERS) {
            if (lower.contains(marker)) {
                return true;
            }
        }
        return false;
    }

    static String formatCrashMessage(@Nullable By locator, MobileForensics forensics) {
        StringBuilder message = new StringBuilder("AUT crashed or exited foreground while locating ")
                .append(locator == null ? "<unknown>" : JavaHelper.formatLocatorToString(locator))
                .append(" (expectedApp=").append(forensics.expectedAppId());
        appendDetail(message, "applicationState", forensics.applicationState());
        appendDetail(message, "currentPackage", forensics.foregroundPackage());
        appendDetail(message, "currentActivity", forensics.foregroundActivity());
        if (!forensics.fatalLogLines().isEmpty()) {
            message.append(", fatalLog=").append(String.join(" | ", forensics.fatalLogLines()));
        }
        return message.append(')').toString();
    }

    static String formatTimeoutContext(MobileForensics forensics) {
        Map<String, Object> fields = new LinkedHashMap<>();
        forensics.putInto(fields);
        if (fields.isEmpty()) {
            return "";
        }
        return " || mobileState=" + fields;
    }

    private static String resolveExpectedAppId(AppiumDriver driver) {
        Capabilities capabilities = safeCapabilities(driver);
        String fromCaps = firstNonBlank(
                capability(capabilities, "appium:appPackage"),
                capability(capabilities, "appPackage"),
                capability(capabilities, "appium:bundleId"),
                capability(capabilities, "bundleId"));
        if (!fromCaps.isBlank()) {
            return fromCaps;
        }
        return firstNonBlank(SHAFT.Properties.mobile.appPackage(), SHAFT.Properties.mobile.bundleId());
    }

    private static List<String> collectFatalLogLines(AppiumDriver driver) {
        List<String> lines = new ArrayList<>();
        MobileLogSource.snapshotIfPresent(driver).ifPresent(snapshot -> {
            List<MobileLogError> errors = snapshot.errors();
            for (int index = errors.size() - 1; index >= 0 && lines.size() < MAX_FATAL_LINES; index--) {
                addFatalLineIfMatched(lines, errors.get(index).message());
            }
            List<MobileLogMessage> messages = snapshot.messages();
            for (int index = messages.size() - 1; index >= 0 && lines.size() < MAX_FATAL_LINES; index--) {
                addFatalLineIfMatched(lines, messages.get(index).text());
            }
        });
        if (!lines.isEmpty() || !(driver instanceof AndroidDriver)) {
            return List.copyOf(lines);
        }
        try {
            List<LogEntry> entries = driver.manage().logs().get("logcat").getAll();
            int start = Math.max(0, entries.size() - 200);
            for (int index = entries.size() - 1; index >= start && lines.size() < MAX_FATAL_LINES; index--) {
                addFatalLineIfMatched(lines, entries.get(index).getMessage());
            }
        } catch (RuntimeException ignored) {
            // Logcat buffer access may be unsupported or disabled on cloud/mocked sessions.
        }
        return List.copyOf(lines);
    }

    private static void addFatalLineIfMatched(List<String> lines, @Nullable String raw) {
        if (lines.size() >= MAX_FATAL_LINES || raw == null || raw.isBlank()) {
            return;
        }
        String lower = raw.toLowerCase(Locale.ROOT);
        boolean isFatalAndroidRuntime = lower.contains("androidruntime")
                && (lower.contains("exception")
                || lower.contains("fatal")
                || lower.contains("process:")
                || lower.contains("uncaught")
                || lower.contains("crash")
                || lower.contains("e androidruntime")
                || lower.contains("e/androidruntime"));
        if (!lower.contains("fatal exception") && !isFatalAndroidRuntime) {
            return;
        }
        String singleLine = raw.replace('\r', ' ').replace('\n', ' ').trim();
        lines.add(singleLine.length() > MAX_LINE_CHARS
                ? singleLine.substring(0, MAX_LINE_CHARS) + "…"
                : singleLine);
    }

    @Nullable
    private static Capabilities safeCapabilities(AppiumDriver driver) {
        try {
            return driver.getCapabilities();
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static String capability(@Nullable Capabilities capabilities, String key) {
        if (capabilities == null) {
            return "";
        }
        try {
            Object value = capabilities.getCapability(key);
            if (value == null) {
                return "";
            }
            String text = String.valueOf(value).trim();
            return "null".equalsIgnoreCase(text) ? "" : text;
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    private static String safeString(java.util.function.Supplier<String> supplier) {
        try {
            String value = supplier.get();
            return value == null || "null".equalsIgnoreCase(value) ? "" : value.trim();
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    private static String firstNonBlank(@Nullable String first, @Nullable String second) {
        if (first != null && !first.isBlank()) {
            return first.trim();
        }
        return second != null && !second.isBlank() ? second.trim() : "";
    }

    private static String firstNonBlank(
            @Nullable String first,
            @Nullable String second,
            @Nullable String third,
            @Nullable String fourth) {
        return firstNonBlank(firstNonBlank(first, second), firstNonBlank(third, fourth));
    }

    private static void putIfNotBlank(Map<String, Object> target, String key, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            target.put(key, value);
        }
    }

    private static void appendDetail(StringBuilder out, String key, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            out.append(", ").append(key).append('=').append(value);
        }
    }
}
