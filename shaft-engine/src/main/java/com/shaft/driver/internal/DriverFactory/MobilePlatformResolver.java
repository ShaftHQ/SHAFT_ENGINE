package com.shaft.driver.internal.DriverFactory;

import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.PropertyFileManager;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import io.appium.java_client.remote.AutomationName;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.Platform;
import org.openqa.selenium.remote.CapabilityType;
import org.openqa.selenium.remote.DesiredCapabilities;

import javax.annotation.Nullable;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * Canonical mobile platform resolver (#8414) across {@code customDriverOptions},
 * {@code mobile_platformName}, {@code platformName}, {@code mobile_automationName},
 * {@code mobile_bundleId}, {@code mobile_app}, and {@code targetOperatingSystem}.
 */
public final class MobilePlatformResolver {
    static final String MIRRORED_PLATFORM_NAME_KEY = "shaft.internal.mirroredPlatformName";

    private static final Set<String> IOS_ALIASES = Set.of(
            "ios", "iphone", "ipad", "tvos", "ios simulator", "iphonesimulator", "iphone simulator");
    private static final List<String> IOS_HINT_KEYS = List.of(
            "appium:bundleId", "bundleId", "appium:xcodeOrgId", "xcodeOrgId",
            "appium:xcodeSigningId", "xcodeSigningId", "appium:updatedWDABundleId", "updatedWDABundleId");
    private static final List<String> ANDROID_HINT_KEYS = List.of(
            "appium:appPackage", "appPackage", "appium:appActivity", "appActivity",
            "appium:appWaitActivity", "appWaitActivity", "appium:appWaitPackage", "appWaitPackage",
            "appium:avd", "avd");

    public enum MobilePlatform {
        IOS,
        ANDROID,
        NONE
    }

    private MobilePlatformResolver() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Resolves the effective mobile platform from {@code customDriverOptions} and SHAFT properties,
     * failing fast when explicit iOS and Android capabilities conflict.
     */
    public static MobilePlatform resolve(@Nullable Capabilities customDriverOptions) {
        if (isExplicitDesktopCustomOptions(customDriverOptions)) {
            return MobilePlatform.NONE;
        }
        return firstResolved(
                resolveFromCustomOptions(customDriverOptions),
                resolveFromCustomOptions(PropertyFileManager.getCustomWebDriverDesiredCapabilities()),
                resolveFromExplicitPropertyPlatforms(),
                resolveFromAutomationNameProperty(),
                resolveFromTargetOsAndHints());
    }

    private static boolean isExplicitDesktopCustomOptions(@Nullable Capabilities customOptions) {
        if (customOptions == null) {
            return false;
        }
        Object rawPlatform = customOptions.getCapability(CapabilityType.PLATFORM_NAME);
        if (rawPlatform != null) {
            String text = String.valueOf(rawPlatform).trim();
            if (!text.isEmpty() && !"any".equalsIgnoreCase(text) && parsePlatform(rawPlatform) == MobilePlatform.NONE) {
                return true;
            }
        }
        String automation = firstNonBlankCap(customOptions, "appium:automationName", "automationName");
        return "windows".equalsIgnoreCase(automation);
    }

    private static MobilePlatform firstResolved(MobilePlatform... candidates) {
        for (MobilePlatform candidate : candidates) {
            if (candidate != MobilePlatform.NONE) {
                return candidate;
            }
        }
        return MobilePlatform.NONE;
    }

    private static MobilePlatform resolveFromExplicitPropertyPlatforms() {
        String mobilePlatformNameRaw = readProperty("mobile_platformName");
        String explicitPlatformNameRaw = readExplicitPlatformNameProperty();
        MobilePlatform mobilePlatformName = parsePlatform(mobilePlatformNameRaw);
        MobilePlatform explicitPlatformName = parsePlatform(explicitPlatformNameRaw);
        if (mobilePlatformName != MobilePlatform.NONE
                && explicitPlatformName != MobilePlatform.NONE
                && mobilePlatformName != explicitPlatformName) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting mobile_platformName ('" + mobilePlatformNameRaw
                            + "') and platformName ('" + explicitPlatformNameRaw + "').");
        }
        return firstResolved(mobilePlatformName, explicitPlatformName);
    }

    private static MobilePlatform resolveFromAutomationNameProperty() {
        return AutomationName.IOS_XCUI_TEST.equalsIgnoreCase(readAutomationNameProperty())
                ? MobilePlatform.IOS
                : MobilePlatform.NONE;
    }

    private static MobilePlatform resolveFromTargetOsAndHints() {
        MobilePlatform targetOs = parsePlatform(readTargetPlatformProperty());
        boolean hasIosHint = hasPropertyIosHint();
        boolean hasAndroidHint = hasPropertyAndroidHint();
        if (targetOs == MobilePlatform.IOS) {
            return MobilePlatform.IOS;
        }
        if (targetOs == MobilePlatform.ANDROID) {
            return (!hasAndroidHint && hasIosHint) ? MobilePlatform.IOS : MobilePlatform.ANDROID;
        }
        if (hasIosHint && !hasAndroidHint) {
            return MobilePlatform.IOS;
        }
        return (hasAndroidHint && !hasIosHint) ? MobilePlatform.ANDROID : MobilePlatform.NONE;
    }

    /**
     * Resolves the effective mobile platform and synchronizes {@code targetOperatingSystem} and
     * {@code platformName} properties to that canonical truth.
     */
    public static MobilePlatform synchronize(@Nullable Capabilities customDriverOptions) {
        MobilePlatform resolved = resolve(customDriverOptions);
        if (resolved == MobilePlatform.IOS) {
            Properties.platform.set().targetPlatform(Platform.IOS.name());
            syncMirroredPlatformName("iOS");
        } else if (resolved == MobilePlatform.ANDROID) {
            Properties.platform.set().targetPlatform(Platform.ANDROID.name());
            syncMirroredPlatformName("android");
        }
        return resolved;
    }

    private static void syncMirroredPlatformName(String canonicalPlatformName) {
        if (readExplicitPlatformNameProperty().isEmpty()) {
            ThreadLocalPropertiesManager.setProperty(MIRRORED_PLATFORM_NAME_KEY, canonicalPlatformName);
            Properties.mobile.set().platformName(canonicalPlatformName);
        }
    }

    /**
     * Returns {@code true} when current properties resolve to either iOS or Android.
     */
    public static boolean isMobileTargetConfigured() {
        return resolve(null) != MobilePlatform.NONE;
    }

    /**
     * Returns {@code true} when {@code targetOperatingSystem} or raw value represents iOS.
     */
    static boolean isIosAlias(@Nullable String value) {
        if (value == null || value.isBlank()) {
            return false;
        }
        String normalized = value.trim().toLowerCase(Locale.ROOT);
        return IOS_ALIASES.contains(normalized)
                || normalized.startsWith("ios ")
                || normalized.startsWith("ios-");
    }

    static MobilePlatform parsePlatform(@Nullable Object rawValue) {
        if (rawValue == null) {
            return MobilePlatform.NONE;
        }
        if (rawValue instanceof Platform platform) {
            if (platform == Platform.IOS) {
                return MobilePlatform.IOS;
            }
            if (platform == Platform.ANDROID) {
                return MobilePlatform.ANDROID;
            }
        }
        String text = String.valueOf(rawValue).trim();
        if (text.isEmpty()) {
            return MobilePlatform.NONE;
        }
        if (isIosAlias(text)) {
            return MobilePlatform.IOS;
        }
        if ("android".equalsIgnoreCase(text)) {
            return MobilePlatform.ANDROID;
        }
        return MobilePlatform.NONE;
    }

    static DesiredCapabilities normalizeAppiumCapabilities(
            @Nullable DesiredCapabilities capabilities, MobilePlatform resolvedPlatform) {
        Map<String, Object> cleaned = new LinkedHashMap<>();
        if (capabilities != null) {
            for (Map.Entry<String, Object> entry : capabilities.asMap().entrySet()) {
                if (!"appium:platformName".equalsIgnoreCase(entry.getKey())) {
                    cleaned.put(entry.getKey(), entry.getValue());
                }
            }
        }
        DesiredCapabilities normalized = new DesiredCapabilities(cleaned);
        if (resolvedPlatform == MobilePlatform.IOS) {
            normalized.setPlatform(Platform.IOS);
        } else if (resolvedPlatform == MobilePlatform.ANDROID) {
            normalized.setPlatform(Platform.ANDROID);
        }
        return normalized;
    }

    private static MobilePlatform resolveFromCustomOptions(@Nullable Capabilities customOptions) {
        if (customOptions == null) {
            return MobilePlatform.NONE;
        }
        MobilePlatform explicitPlatform = resolveExplicitCustomPlatform(customOptions);
        MobilePlatform automationPlatform = parseAutomationPlatform(
                firstNonBlankCap(customOptions, "appium:automationName", "automationName"));
        boolean hasIosHint = hasCapabilityHint(customOptions, true);
        boolean hasAndroidHint = hasCapabilityHint(customOptions, false);
        validateCustomOptionConflicts(explicitPlatform, automationPlatform, hasIosHint, hasAndroidHint);
        return firstResolved(
                explicitPlatform,
                automationPlatform,
                hasIosHint ? MobilePlatform.IOS : MobilePlatform.NONE,
                hasAndroidHint ? MobilePlatform.ANDROID : MobilePlatform.NONE);
    }

    private static MobilePlatform resolveExplicitCustomPlatform(Capabilities customOptions) {
        MobilePlatform topLevel = parsePlatform(customOptions.getCapability(CapabilityType.PLATFORM_NAME));
        MobilePlatform appiumPrefixed = parsePlatform(customOptions.getCapability("appium:platformName"));
        if (topLevel != MobilePlatform.NONE && appiumPrefixed != MobilePlatform.NONE && topLevel != appiumPrefixed) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting platformName and appium:platformName capabilities in customDriverOptions.");
        }
        return firstResolved(topLevel, appiumPrefixed);
    }

    private static void validateCustomOptionConflicts(
            MobilePlatform explicitPlatform,
            MobilePlatform automationPlatform,
            boolean hasIosHint,
            boolean hasAndroidHint) {
        if (explicitPlatform != MobilePlatform.NONE
                && automationPlatform != MobilePlatform.NONE
                && explicitPlatform != automationPlatform) {
            throw new IllegalArgumentException("Preflight: Conflicting platformName (" + explicitPlatform
                    + ") and automationName (" + automationPlatform + ") in customDriverOptions.");
        }
        if (hasIosHint && hasAndroidHint) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting iOS and Android capabilities in customDriverOptions.");
        }
        if ((explicitPlatform == MobilePlatform.IOS || automationPlatform == MobilePlatform.IOS) && hasAndroidHint) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting Android capabilities with iOS target in customDriverOptions.");
        }
        if ((explicitPlatform == MobilePlatform.ANDROID || automationPlatform == MobilePlatform.ANDROID) && hasIosHint) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting iOS capabilities with Android target in customDriverOptions.");
        }
    }

    private static MobilePlatform parseAutomationPlatform(String automationName) {
        if (automationName.isEmpty()) {
            return MobilePlatform.NONE;
        }
        if (AutomationName.IOS_XCUI_TEST.equalsIgnoreCase(automationName)) {
            return MobilePlatform.IOS;
        }
        if (AutomationName.ANDROID_UIAUTOMATOR2.equalsIgnoreCase(automationName)
                || AutomationName.ESPRESSO.equalsIgnoreCase(automationName)) {
            return MobilePlatform.ANDROID;
        }
        return MobilePlatform.NONE;
    }

    private static boolean hasCapabilityHint(Capabilities capabilities, boolean ios) {
        List<String> keys = ios ? IOS_HINT_KEYS : ANDROID_HINT_KEYS;
        for (String key : keys) {
            Object val = capabilities.getCapability(key);
            if (val != null && !String.valueOf(val).isBlank()) {
                return true;
            }
        }
        String app = firstNonBlankCap(capabilities, "appium:app", "app");
        return ios ? isIosAppReference(app) : isAndroidAppReference(app);
    }

    private static boolean hasPropertyIosHint() {
        if (!readProperty("mobile_bundleId").isEmpty() || !Properties.mobile.bundleId().isBlank()) {
            return true;
        }
        String app = firstNonBlank(readProperty("mobile_app"), Properties.mobile.app());
        return isIosAppReference(app);
    }

    private static boolean hasPropertyAndroidHint() {
        for (String key : List.of("mobile_appPackage", "mobile_appActivity", "mobile_avd")) {
            if (!readProperty(key).isEmpty()) {
                return true;
            }
        }
        if (!Properties.mobile.appPackage().isBlank() || !Properties.mobile.appActivity().isBlank()) {
            return true;
        }
        String app = firstNonBlank(readProperty("mobile_app"), Properties.mobile.app());
        return isAndroidAppReference(app);
    }

    static boolean isIosAppReference(@Nullable String app) {
        String normalized = normalizeAppLeaf(app);
        return normalized.endsWith(".app") || normalized.endsWith(".ipa");
    }

    static boolean isAndroidAppReference(@Nullable String app) {
        String normalized = normalizeAppLeaf(app);
        return normalized.endsWith(".apk") || normalized.endsWith(".aab");
    }

    private static String normalizeAppLeaf(@Nullable String app) {
        if (app == null || app.isBlank()) {
            return "";
        }
        String trimmed = app.trim().split("\\?", 2)[0];
        return trimmed.replaceAll("[/\\\\]+$", "").toLowerCase(Locale.ROOT);
    }

    private static String readExplicitPlatformNameProperty() {
        String raw = firstNonBlank(readProperty("platformName"), Properties.mobile.platformName());
        if (raw.isEmpty()) {
            return "";
        }
        String mirrored = readProperty(MIRRORED_PLATFORM_NAME_KEY);
        if (!mirrored.isEmpty() && mirrored.equals(raw)) {
            return "";
        }
        return raw;
    }

    private static String readAutomationNameProperty() {
        return firstNonBlank(readProperty("mobile_automationName"), Properties.mobile.automationName());
    }

    private static String readTargetPlatformProperty() {
        return firstNonBlank(readProperty("targetOperatingSystem"), Properties.platform.targetPlatform());
    }

    private static String readProperty(String key) {
        String value = ThreadLocalPropertiesManager.getProperty(key);
        return value == null ? "" : value.trim();
    }

    private static String firstNonBlankCap(Capabilities capabilities, String firstKey, String secondKey) {
        Object first = capabilities.getCapability(firstKey);
        if (first != null && !String.valueOf(first).isBlank()) {
            return String.valueOf(first).trim();
        }
        Object second = capabilities.getCapability(secondKey);
        if (second != null && !String.valueOf(second).isBlank()) {
            return String.valueOf(second).trim();
        }
        return "";
    }

    private static String firstNonBlank(@Nullable String first, @Nullable String second) {
        if (first != null && !first.isBlank()) {
            return first.trim();
        }
        return second != null && !second.isBlank() ? second.trim() : "";
    }
}
