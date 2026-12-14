package com.shaft.properties;

import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.properties.internal.PropertyCatalogService;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;

import javax.annotation.Nullable;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Properties;

/**
 * Public facade over {@code shaft-engine} property catalog, validation, precedence resolution,
 * and thread-local property management so downstream modules do not import {@code com.shaft.properties.internal.*}.
 */
public final class PropertyCatalog {
    /** Public projection of one cataloged SHAFT property definition. */
    public record Entry(
            String key,
            String ownerInterface,
            String category,
            String type,
            String defaultValue,
            List<String> enumValues,
            boolean secret,
            String description) {
        public Entry {
            enumValues = enumValues == null ? List.of() : List.copyOf(enumValues);
        }
    }

    /** Public projection of default mobile toolchain versions and emulator settings. */
    public record MobileToolchainDefaults(
            String nodeLtsVersion,
            String appiumServerVersion,
            String appiumInspectorPluginVersion,
            String appiumUiAutomator2DriverVersion,
            String appiumXcuitestDriverVersion,
            String androidCommandLineToolsVersion,
            int androidEmulatorApiLevel,
            String androidEmulatorDeviceProfile,
            String androidEmulatorImageTag,
            int androidEmulatorRamMb,
            int androidEmulatorCores) {
    }

    private PropertyCatalog() {
        throw new IllegalStateException("Utility class");
    }

    /** Lists valid SHAFT property definitions filtered by optional category and query substring. */
    public static List<Entry> list(@Nullable String category, @Nullable String query) {
        return PropertyCatalogService.list(category, query).stream()
                .map(e -> new Entry(e.key(), e.ownerInterface(), e.category(), e.type(),
                        e.defaultValue(), e.enumValues(), e.secret(), e.description()))
                .toList();
    }

    /** Statically lints properties, secret hygiene, and Platform x Execution target matrix. */
    public static Map<String, Object> validate(
            @Nullable Path projectRoot,
            @Nullable String profile,
            @Nullable String platform,
            @Nullable String execution,
            @Nullable String deviceOs,
            @Nullable String appAlias) {
        return PropertyCatalogService.validate(projectRoot, profile, platform, execution, deviceOs, appAlias);
    }

    /** Computes resolved effective properties with precedence provenance and redacted secrets. */
    public static Map<String, Object> effective(
            @Nullable Path projectRoot,
            @Nullable String profile,
            @Nullable Map<String, String> jvmOverrides) {
        return PropertyCatalogService.effective(projectRoot, profile, jvmOverrides);
    }

    /** Discovers multi-environment property profile directories and overridden keys. */
    public static Map<String, Object> profiles(@Nullable Path projectRoot) {
        return PropertyCatalogService.profiles(projectRoot);
    }

    /** Initializes gitignored secrets template and guardrails in the workspace. */
    public static Map<String, Object> initSecrets(@Nullable Path projectRoot) {
        return PropertyCatalogService.initSecrets(projectRoot);
    }

    /** Ensures global SHAFT properties are initialized on the current runtime. */
    public static void initializeProperties() {
        PropertiesHelper.initialize();
    }

    /** Captures a snapshot of thread-local property overrides for the current worker thread. */
    public static Properties snapshotThreadLocal() {
        return ThreadLocalPropertiesManager.snapshot();
    }

    /** Clears thread-local property overrides on the current worker thread. */
    public static void clearThreadLocal() {
        ThreadLocalPropertiesManager.clear();
    }

    /** Clears all thread-local {@code Properties} overrides and restores pristine flags for the current thread. */
    public static void clearForCurrentThread() {
        com.shaft.properties.internal.Properties.clearForCurrentThread();
    }

    /** Restores a previously captured snapshot of thread-local property overrides. */
    public static void restoreThreadLocal(@Nullable Properties snapshot) {
        ThreadLocalPropertiesManager.restore(snapshot);
    }

    /** Configures pilot AI provider consent and optional model without exposing internal property interfaces. */
    public static void configureAiProvider(String provider, @Nullable String model) {
        boolean localProvider = "ollama".equals(provider) || "lmstudio".equals(provider);
        var properties = com.shaft.properties.internal.Properties.pilot.set()
                .enabled(true)
                .provider(provider)
                .localConsent(localProvider)
                .remoteConsent(!localProvider)
                .allowedEvidenceCategories("TEXT");
        if (model == null || model.isBlank()) {
            return;
        }
        switch (provider) {
            case "openai" -> properties.openAiModel(model);
            case "anthropic" -> properties.anthropicModel(model);
            case "gemini" -> properties.geminiModel(model);
            case "github" -> properties.githubModel(model);
            case "ollama" -> properties.ollamaModel(model);
            case "lmstudio" -> properties.lmStudioModel(model);
            default -> {
            }
        }
    }

    /** Returns the configured mobile platform name. */
    public static String mobilePlatformName() {
        return com.shaft.properties.internal.Properties.mobile.platformName();
    }

    /** Returns whether headless execution is currently configured for web sessions. */
    public static boolean webHeadlessExecution() {
        return com.shaft.properties.internal.Properties.web.headlessExecution();
    }

    /** Updates the thread-local web headless execution setting. */
    public static void setWebHeadlessExecution(boolean headless) {
        com.shaft.properties.internal.Properties.web.set().headlessExecution(headless);
    }

    /** Returns the configured target browser name for web sessions. */
    public static String webTargetBrowserName() {
        return com.shaft.properties.internal.Properties.web.targetBrowserName();
    }

    /** Updates the thread-local target browser name for web sessions. */
    public static void setWebTargetBrowserName(String browserName) {
        com.shaft.properties.internal.Properties.web.set().targetBrowserName(browserName);
    }

    /** Updates the global cache-disable flag. */
    public static void setDisableCache(boolean disableCache) {
        com.shaft.properties.internal.Properties.flags.set().disableCache(disableCache);
    }

    /** Updates the thread-local Playwright browser name. */
    public static void setPlaywrightBrowserName(String browserName) {
        com.shaft.properties.internal.Properties.playwright.set().browserName(browserName);
    }

    /** Configures thread-local properties for mobile web emulation. */
    public static void configureMobileWebEmulation(
            String browserName,
            boolean headless,
            boolean customDevice,
            String deviceName,
            int width,
            int height,
            double pixelRatio,
            String userAgent) {
        com.shaft.properties.internal.Properties.platform.set().targetPlatform("Linux");
        com.shaft.properties.internal.Properties.mobile.set().browserName("");
        com.shaft.properties.internal.Properties.web.set()
                .targetBrowserName(browserName)
                .headlessExecution(headless)
                .isMobileEmulation(true)
                .mobileEmulationIsCustomDevice(customDevice)
                .mobileEmulationDeviceName(customDevice ? "" : deviceName)
                .mobileEmulationWidth(customDevice ? width : 0)
                .mobileEmulationHeight(customDevice ? height : 0)
                .mobileEmulationPixelRatio(pixelRatio > 0 ? pixelRatio : 1.0)
                .mobileEmulationUserAgent(userAgent);
    }

    /** Configures thread-local properties for native Appium mobile execution. */
    public static void configureMobileNative(
            String platform,
            String executionAddress,
            String platformVersion,
            String deviceName,
            String automationName,
            String udid,
            String app,
            String appPackage,
            String appActivity,
            String bundleId) {
        com.shaft.properties.internal.Properties.platform.set()
                .targetPlatform(platform)
                .executionAddress(executionAddress);
        com.shaft.properties.internal.Properties.web.set().isMobileEmulation(false);
        com.shaft.properties.internal.Properties.mobile.set()
                .platformName(platform)
                .platformVersion(platformVersion)
                .deviceName(deviceName)
                .automationName(automationName)
                .udid(udid)
                .browserName("")
                .app(app)
                .appPackage(appPackage)
                .appActivity(appActivity)
                .bundleId(bundleId);
    }

    /** Initializes properties if needed and returns the internal mobile toolchain defaults. */
    public static MobileToolchainDefaults mobileToolchainDefaults() {
        if (com.shaft.properties.internal.Properties.internal == null) {
            PropertiesHelper.initialize();
        }
        var internal = com.shaft.properties.internal.Properties.internal;
        return new MobileToolchainDefaults(
                internal.nodeLtsVersion(),
                internal.appiumServerVersion(),
                internal.appiumInspectorPluginVersion(),
                internal.appiumUiAutomator2DriverVersion(),
                internal.appiumXcuitestDriverVersion(),
                internal.androidCommandLineToolsVersion(),
                internal.androidEmulatorApiLevel(),
                internal.androidEmulatorDeviceProfile(),
                internal.androidEmulatorImageTag(),
                internal.androidEmulatorRamMb(),
                internal.androidEmulatorCores());
    }
}
