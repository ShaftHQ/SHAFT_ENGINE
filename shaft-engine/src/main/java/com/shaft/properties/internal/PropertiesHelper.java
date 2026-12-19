package com.shaft.properties.internal;

import com.shaft.tools.internal.security.GoogleTink;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.AllureManager;
import com.shaft.tools.io.internal.ProjectStructureManager;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.aeonbits.owner.ConfigFactory;
import org.apache.commons.io.FileUtils;
import org.apache.commons.lang3.SystemUtils;
import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.openqa.selenium.remote.Browser;

import java.awt.*;
import java.io.File;
import java.io.IOException;
import java.net.URL;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Arrays;
import java.util.Locale;
import java.util.Set;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Initializes and post-processes framework configuration properties for runtime.
 *
 * <p>This helper loads default/custom property files, configures typed OWNER interfaces,
 * and applies platform-specific overrides after initialization.</p>
 *
 * <p>Thread safety: this class uses static state and should be initialized during engine
 * startup before parallel execution begins.</p>
 */
public class PropertiesHelper {
    /**
     * Where the bundled default property files get materialized for the user's project. The
     * conventional location is inside the project sources ({@code src/main/resources/properties}),
     * but that is wrong for SHAFT's own module test suites: bootstrap copies would rewrite
     * repo-tracked property files with EOL-only churn on every run. Setting the
     * {@code shaft.properties.bootstrapDirectory} system property (e.g. to a {@code target/}
     * folder in surefire) redirects every bootstrap write without changing user-facing behavior.
     */
    static final String BOOTSTRAP_DIRECTORY_PROPERTY = "shaft.properties.bootstrapDirectory";
    private static final String CONVENTIONAL_TARGET_PROPERTIES_FOLDER_PATH = "src/main/resources/properties";
    private static final AtomicBoolean postProcessingDone = new AtomicBoolean(false);
    private static final Logger logger = LogManager.getLogger(PropertiesHelper.class);
    private static final String VIEWPORT_SCREENSHOT_TYPE = "VIEWPORT";
    private static final int DOWNLOAD_MAX_ATTEMPTS = 3;
    private static final Duration DOWNLOAD_BASE_DELAY = Duration.ofMillis(500);
    private static final Duration DOWNLOAD_MAX_DELAY = Duration.ofSeconds(2);

    /**
     * Ensures SHAFT properties are bootstrapped when invoked outside a listener lifecycle.
     *
     * @return {@code true} once properties are ready for use
     */
    public static boolean ensurePropertiesInitialized() {
        if (!Properties.isInitialized()) {
            logger.warn("SHAFT listeners are not initialized. Starting a minimal test runtime.");
            var runType = ProjectStructureManager.identifyRunType();
            if (runType.equals(ProjectStructureManager.RunType.CUCUMBER)) {
                logger.warn("Configure SHAFT's Cucumber plugin to enable the full listener lifecycle:");
                logger.warn("https://docs.automatest.org/shaft/reference/guides/Cucumber_BDD_Steps");
            }
            bootstrapEngine(runType);
        }
        return true;
    }

    /**
     * Initializes framework properties for standard execution.
     */
    public static void initialize() {
        //initialize default properties
        initializeDefaultProperties(false);
        //attach property files
        attachPropertyFiles();
        //load properties
        loadProperties();
        // Reset post-processing guard so next postProcessing() call re-evaluates overrides
        postProcessingDone.set(false);
    }

    /**
     * Initializes framework properties for AI-agent execution mode.
     */
    public static void initializeAiAgent() {
        //initialize default properties
        initializeDefaultProperties(true);
        //attach property files
        attachPropertyFiles();
        //load properties
        loadProperties();
        // Reset post-processing guard so next postProcessing() call re-evaluates overrides
        postProcessingDone.set(false);
    }

    private static void loadProperties() {
        //read custom property files (if any) into system properties
        PropertyFileManager.readCustomPropertyFiles();
        // Clear any stale per-thread overrides from before the load (e.g., during re-initialization).
        Properties.clearForCurrentThread();
        //load base property objects - these are the global defaults inherited by all test threads.
        Properties.basePaths = ConfigFactory.create(Paths.class); //reload paths in case the user changed something
        Properties.basePlatform = ConfigFactory.create(Platform.class);
        Properties.baseWeb = ConfigFactory.create(Web.class);
        Properties.baseMobile = ConfigFactory.create(Mobile.class);
        Properties.baseBrowserStack = ConfigFactory.create(BrowserStack.class);
        Properties.internal = ConfigFactory.create(Internal.class);
        Properties.baseFlags = ConfigFactory.create(Flags.class);
        // Snapshot the just-loaded, override-free instance so clearForCurrentThread() can restore
        // Flags to this pristine state at test-class lifecycle boundaries (see Properties.pristineBaseFlags).
        Properties.pristineBaseFlags = Properties.baseFlags;
        Properties.cucumber = ConfigFactory.create(Cucumber.class);
        Properties.baseHealenium = ConfigFactory.create(Healenium.class);
        Properties.baseHealing = ConfigFactory.create(Healing.class);
        Properties.baseJira = ConfigFactory.create(Jira.class);
        Properties.basePattern = ConfigFactory.create(Pattern.class);
        Properties.baseReporting = ConfigFactory.create(Reporting.class);
        Properties.baseAllure = ConfigFactory.create(Allure.class);
        Properties.baseTinkey = ConfigFactory.create(Tinkey.class);
        Properties.testNG = ConfigFactory.create(TestNG.class);
        Properties.log4j = ConfigFactory.create(Log4j.class);
        Properties.baseVisuals = ConfigFactory.create(Visuals.class);
        Properties.baseTimeouts = ConfigFactory.create(Timeouts.class);
        Properties.basePerformance = ConfigFactory.create(Performance.class);
        Properties.baseLambdaTest = ConfigFactory.create(LambdaTest.class);
        Properties.baseApi = ConfigFactory.create(API.class);
        Properties.basePilot = ConfigFactory.create(Pilot.class);
        Properties.baseManagedLocalAi = ConfigFactory.create(ManagedLocalAi.class);
        Properties.baseNaturalActions = ConfigFactory.create(NaturalActions.class);
        Properties.basePlaywright = ConfigFactory.create(Playwright.class);
        Properties.baseCapture = ConfigFactory.create(Capture.class);
        Properties.baseOcr = ConfigFactory.create(Ocr.class);
        Properties.baseInfrastructure = ConfigFactory.create(Infrastructure.class);
        Properties.initialized = true;
    }

    /**
     * Loads the paths configuration and publishes the system properties that Selenium, Log4j and ReportPortal read directly from {@link System}.
     */
    public static void setKeySystemProperties() {
        //load paths as the default properties path is needed for the next step
        Properties.basePaths = ConfigFactory.create(Paths.class);
        // Selenium, Log4j, and ReportPortal read these from System; keep global copy for SHAFT too
        String propertiesPath = Properties.paths.properties();
        ThreadLocalPropertiesManager.setGlobalProperty("rp.properties.path", propertiesPath);
        System.setProperty("rp.properties.path", propertiesPath);
        ThreadLocalPropertiesManager.setGlobalProperty("webdriver.http.factory", "jdk-http-client");
        System.setProperty("webdriver.http.factory", "jdk-http-client");
        String configuredLog4jPath = System.getProperty("log4j.configurationFile");
        String log4jConfigPath = (configuredLog4jPath != null && !configuredLog4jPath.isBlank())
                ? configuredLog4jPath
                : PropertyFileManager.getLog4jConfigPath();
        ThreadLocalPropertiesManager.setGlobalProperty("log4j.configurationFile", log4jConfigPath);
        System.setProperty("log4j.configurationFile", log4jConfigPath);
        ThreadLocalPropertiesManager.setGlobalProperty("allure.testng.hide.configuration.failures", "true");
        System.setProperty("allure.testng.hide.configuration.failures", "true");
        ThreadLocalPropertiesManager.setGlobalProperty("allure.testng.hide.disabled.tests", "true");
        System.setProperty("allure.testng.hide.disabled.tests", "true");
    }

    /**
     * Initializes SHAFT engine services without loading TestNG listener types.
     *
     * @param runType current execution framework mode
     */
    public static void bootstrapEngine(ProjectStructureManager.RunType runType) {
        setKeySystemProperties();
        io.qameta.allure.Allure.getLifecycle();
        ReportManagerHelper.setDiscreteLogging(true);
        if (runType == ProjectStructureManager.RunType.AI_AGENT) {
            initializeAiAgent();
        } else {
            initialize();
        }
        ReportManager.logDiscrete("Initializing Engine Setup...");
        if (!ProjectStructureManager.RunType.AI_AGENT.equals(runType))
            Properties.reporting.set().disableLogging(true);
        switch (runType) {
            case TESTNG ->
                    Thread.ofVirtual().start(() -> ProjectStructureManager.initialize(ProjectStructureManager.RunType.TESTNG));
            case CUCUMBER ->
                    Thread.ofVirtual().start(() -> ProjectStructureManager.initialize(ProjectStructureManager.RunType.CUCUMBER));
            case JUNIT ->
                    Thread.ofVirtual().start(() -> ProjectStructureManager.initialize(ProjectStructureManager.RunType.JUNIT));
            case AI_AGENT -> {
                ProjectStructureManager.initialize(ProjectStructureManager.RunType.AI_AGENT);
                Properties.web.set().forceBrowserDownload(true);
            }
            default -> throw new IllegalStateException("Unsupported run type: " + runType);
        }
        configureJVMProxy();
        // #6871: crypto setup and native OpenCV loading hold a carrier; keep them off virtual threads.
        com.shaft.tools.internal.support.PlatformThreads.startDaemon("shaft-tink-init", () -> {
            GoogleTink.initialize();
            GoogleTink.decrypt();
        });
        Properties.reporting.set().disableLogging(false);
        ReportManagerHelper.logEngineVersion();
        Thread.ofVirtual().start(() -> invokeOptionalStatic("com.shaft.listeners.internal.UpdateChecker", "check"));
        com.shaft.tools.internal.support.PlatformThreads.startDaemon("shaft-opencv-load",
                () -> invokeOptionalStatic("com.shaft.gui.internal.image.ImageProcessingActions", "loadOpenCVIfAvailable"));
        AllureManager.initializeAllureReportingEnvironment();
        Thread.ofVirtual().start(ReportManagerHelper::cleanExecutionSummaryReportDirectory);
        ReportManagerHelper.setDiscreteLogging(Properties.reporting.alwaysLogDiscreetly());
        ReportManagerHelper.setDebugMode(Properties.reporting.debugMode());
    }

    private static void invokeOptionalStatic(String className, String methodName) {
        try {
            Class.forName(className).getMethod(methodName).invoke(null);
        } catch (Throwable ignored) {
            // Optional subsystem initialization when running decoupled modules or minimal classpaths.
        }
    }

    private static void configureJVMProxy() {
        String proxyServerSettings = Properties.platform.proxy();
        if (Properties.platform.jvmProxySettings() && !proxyServerSettings.isEmpty()) {
            String[] proxyHostPort = proxyServerSettings.split(":");
            ThreadLocalPropertiesManager.setGlobalProperty("http.proxyHost", proxyHostPort[0]);
            System.setProperty("http.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("http.proxyPort", proxyHostPort[1]);
            System.setProperty("http.proxyPort", proxyHostPort[1]);
            ThreadLocalPropertiesManager.setGlobalProperty("https.proxyHost", proxyHostPort[0]);
            System.setProperty("https.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("https.proxyPort", proxyHostPort[1]);
            System.setProperty("https.proxyPort", proxyHostPort[1]);
            ThreadLocalPropertiesManager.setGlobalProperty("ftp.proxyHost", proxyHostPort[0]);
            System.setProperty("ftp.proxyHost", proxyHostPort[0]);
            ThreadLocalPropertiesManager.setGlobalProperty("ftp.proxyPort", proxyHostPort[1]);
            System.setProperty("ftp.proxyPort", proxyHostPort[1]);
        }
    }

    /**
     * Applies runtime overrides based on platform and execution context.
     */
    public static void postProcessing() {
        if (!postProcessingDone.compareAndSet(false, true)) {
            return;
        }
        ReportManager.logDiscrete("Post processing some properties to support platforms-specific restrictions.");
        overrideScreenShotTypeForMacPlatform();
        overrideForcedFlagsForMobilePlatforms();
        overrideTargetOperatingSystemForLocalExecution();
        overrideScreenScalingFactorForWindows();
        overrideScreenMaximizationForRemoteExecution();
        overridePropertiesForMaximumPerformanceMode();
        overridePropertiesForEvidenceLevel();
        setMobilePlatform();
        overrideScreenShotTypeForAnimatedGIF();
        overrideScreenshotTypeForSafariBrowser();
        overrideScreenshotTypeForParallelExecution();
    }

    private static void overrideScreenshotTypeForParallelExecution() {
        if (!Properties.testNG.parallel().equals("NONE"))
            Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
    }

    private static void overrideScreenScalingFactorForWindows() {
        if (Properties.platform.targetPlatform().equalsIgnoreCase(org.openqa.selenium.Platform.WINDOWS.toString())) {
            try {
                int res = Toolkit.getDefaultToolkit().getScreenResolution();
                double scale = (double) res / 96;
                Properties.visuals.set().screenshotParamsScalingFactor(scale);
            } catch (java.awt.HeadlessException headlessException) {
                //ignore the exception if running in headless OS => used by claude
            }
        }
    }

    private static final String MIRRORED_PLATFORM_NAME_KEY = "shaft.internal.mirroredPlatformName";
    private static final Set<String> IOS_PLATFORM_ALIASES = Set.of(
            "ios", "iphone", "ipad", "tvos", "ios simulator", "iphonesimulator", "iphone simulator");

    private static void overrideForcedFlagsForMobilePlatforms() {
        if (!resolveMobilePlatformFromProperties().isEmpty()) {
            Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
            Properties.flags.set().clearBeforeTypingMode("off");
            Properties.flags.set().clickUsingJavascriptWhenWebDriverClickFails(false);
            Properties.flags.set().enableTrueNativeMode(true);
            Properties.flags.set().forceCheckTextWasTypedCorrectly(false);
            Properties.flags.set().respectBuiltInWaitsInNativeMode(false);
            Properties.flags.set().handleNonSelectDropDown(false);
            Properties.flags.set().validateSwipeToElement(false);
            Properties.flags.set().scrollingMode("w3c");
        }
    }

    private static void overrideScreenShotTypeForMacPlatform() {
        if (Properties.platform.targetPlatform().equalsIgnoreCase(org.openqa.selenium.Platform.MAC.toString())) {
            Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
        }
    }

    private static void overrideScreenMaximizationForRemoteExecution() {
        if (!Properties.platform.executionAddress().equalsIgnoreCase("local")) {
            Properties.flags.set().autoMaximizeBrowserWindow(false);
        }
    }

    private static void overrideScreenShotTypeForAnimatedGIF() {
        if (Properties.visuals.createAnimatedGif()) {
            Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
        }
    }

    private static void overrideTargetOperatingSystemForLocalExecution() {
        var executionAddress = Properties.platform.executionAddress();
        if ("local".equalsIgnoreCase(executionAddress) && resolveMobilePlatformFromProperties().isEmpty()) {
            if (SystemUtils.IS_OS_WINDOWS) {
                Properties.platform.set().targetPlatform(org.openqa.selenium.Platform.WINDOWS.toString());
            } else if (SystemUtils.IS_OS_LINUX) {
                Properties.platform.set().targetPlatform(org.openqa.selenium.Platform.LINUX.toString());
            } else if (SystemUtils.IS_OS_MAC) {
                Properties.platform.set().targetPlatform(org.openqa.selenium.Platform.MAC.toString());
            }
        }
    }

    private static void overrideScreenshotTypeForSafariBrowser() {
        if (Properties.web.targetBrowserName().equalsIgnoreCase(Browser.SAFARI.browserName())) {
            Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
        }
    }

    /**
     * Copies the resolved mobile target platform into {@code platformName} and synchronizes
     * {@code targetOperatingSystem} when the target is Android or iOS (including iOS aliases and
     * mobile capability signals).
     */
    public static void setMobilePlatform() {
        String resolved = resolveMobilePlatformFromProperties();
        if (resolved.isEmpty()) {
            return;
        }
        String canonicalOs = "ios".equals(resolved) ? "IOS" : "ANDROID";
        if (!canonicalOs.equals(Properties.platform.targetPlatform())) {
            Properties.platform.set().targetPlatform(canonicalOs);
        }
        String existingPlatformName = readEffectiveProperty("platformName", Properties.mobile.platformName());
        String mirrored = readEffectiveProperty(MIRRORED_PLATFORM_NAME_KEY, "");
        if (existingPlatformName.isEmpty() || existingPlatformName.equals(mirrored)) {
            ThreadLocalPropertiesManager.setProperty(MIRRORED_PLATFORM_NAME_KEY, resolved);
            Properties.mobile.set().platformName(resolved);
        } else if (!resolved.equalsIgnoreCase(existingPlatformName)) {
            Properties.mobile.set().platformName(resolved);
        }
    }

    private static String resolveMobilePlatformFromProperties() {
        String explicit = resolveExplicitPlatformTokenFromProperties();
        if (!explicit.isEmpty()) {
            return explicit;
        }
        String automationName = readEffectiveProperty("mobile_automationName", Properties.mobile.automationName());
        if ("xcuitest".equalsIgnoreCase(automationName)) {
            return "ios";
        }
        return resolvePlatformFromTargetOsAndHints();
    }

    private static String resolveExplicitPlatformTokenFromProperties() {
        String mobilePlatformNameRaw = readEffectiveProperty("mobile_platformName", "");
        String rawPlatformName = readEffectiveProperty("platformName", Properties.mobile.platformName());
        String mobilePlatformName = parseMobilePlatformToken(mobilePlatformNameRaw);
        String explicitPlatformName = readNonMirroredPlatformNameToken(rawPlatformName);
        validateNoExplicitPlatformConflict(mobilePlatformNameRaw, mobilePlatformName, rawPlatformName, explicitPlatformName);
        return !mobilePlatformName.isEmpty() ? mobilePlatformName : explicitPlatformName;
    }

    private static String readNonMirroredPlatformNameToken(String rawPlatformName) {
        String mirrored = readEffectiveProperty(MIRRORED_PLATFORM_NAME_KEY, "");
        if (rawPlatformName.isEmpty() || rawPlatformName.equals(mirrored)) {
            return "";
        }
        return parseMobilePlatformToken(rawPlatformName);
    }

    private static void validateNoExplicitPlatformConflict(
            String mobilePlatformNameRaw,
            String mobilePlatformName,
            String rawPlatformName,
            String explicitPlatformName) {
        if (!mobilePlatformName.isEmpty()
                && !explicitPlatformName.isEmpty()
                && !mobilePlatformName.equals(explicitPlatformName)) {
            throw new IllegalArgumentException(
                    "Preflight: Conflicting mobile_platformName='" + mobilePlatformNameRaw
                            + "' and platformName='" + rawPlatformName
                            + "'. Specify one platform consistently.");
        }
    }

    private static String resolvePlatformFromTargetOsAndHints() {
        String parsedTargetOs = parseMobilePlatformToken(
                readEffectiveProperty("targetOperatingSystem", Properties.platform.targetPlatform()));
        boolean hasIosHint = hasIosPropertyHint();
        boolean hasAndroidHint = hasAndroidPropertyHint();
        if ("ios".equals(parsedTargetOs)) {
            return "ios";
        }
        if ("android".equals(parsedTargetOs)) {
            return (!hasAndroidHint && hasIosHint) ? "ios" : "android";
        }
        if (hasIosHint && !hasAndroidHint) {
            return "ios";
        }
        return (hasAndroidHint && !hasIosHint) ? "android" : "";
    }

    private static String parseMobilePlatformToken(String raw) {
        if (raw == null || raw.isBlank()) {
            return "";
        }
        String normalized = raw.trim().toLowerCase(Locale.ROOT);
        if ("android".equals(normalized)) {
            return "android";
        }
        if (IOS_PLATFORM_ALIASES.contains(normalized)
                || normalized.startsWith("ios ")
                || normalized.startsWith("ios-")) {
            return "ios";
        }
        return "";
    }

    private static boolean hasIosPropertyHint() {
        if (!readEffectiveProperty("mobile_bundleId", Properties.mobile.bundleId()).isEmpty()) {
            return true;
        }
        String leaf = normalizeAppLeaf(readEffectiveProperty("mobile_app", Properties.mobile.app()));
        return leaf.endsWith(".app") || leaf.endsWith(".ipa");
    }

    private static boolean hasAndroidPropertyHint() {
        if (!readEffectiveProperty("mobile_appPackage", Properties.mobile.appPackage()).isEmpty()
                || !readEffectiveProperty("mobile_appActivity", Properties.mobile.appActivity()).isEmpty()
                || !readEffectiveProperty("mobile_avd", "").isEmpty()) {
            return true;
        }
        String leaf = normalizeAppLeaf(readEffectiveProperty("mobile_app", Properties.mobile.app()));
        return leaf.endsWith(".apk") || leaf.endsWith(".aab");
    }

    private static String normalizeAppLeaf(String app) {
        if (app == null || app.isBlank()) {
            return "";
        }
        String withoutQuery = app.trim().split("\\?", 2)[0];
        return withoutQuery.replaceAll("[/\\\\]+$", "").toLowerCase(Locale.ROOT);
    }

    private static String readEffectiveProperty(String key, String fallback) {
        String value = ThreadLocalPropertiesManager.getProperty(key);
        if (value != null && !value.isBlank()) {
            return value.trim();
        }
        return fallback != null && !fallback.isBlank() ? fallback.trim() : "";
    }

    private static void downloadDefaultProperties() {
        ReportManager.logDiscrete("Downloading default properties to AI-agent runtime workspace...");

        var propertiesFolderPath = resolveAiAgentPath("target" + File.separator + "temp" + File.separator + "properties");
        Properties.paths.set().properties(propertiesFolderPath);

        Arrays.asList(
                "TestNG.properties",
                "cucumber.properties",
                "custom.properties",
                "customWebdriverCapabilities.properties",
                "junit-platform.properties",
                "log4j2.properties",
                "reportportal.properties").forEach(PropertiesHelper::downloadPropertiesFile);
    }

    private static String targetPropertiesFolderPath() {
        String override = System.getProperty(BOOTSTRAP_DIRECTORY_PROPERTY, "").trim();
        return override.isBlank() ? CONVENTIONAL_TARGET_PROPERTIES_FOLDER_PATH : override.replace('\\', '/');
    }

    static String defaultPropertiesFolderPath() {
        String override = System.getProperty(BOOTSTRAP_DIRECTORY_PROPERTY, "").trim();
        if (override.isBlank()) {
            return "target/resources/properties/default";
        }
        return override.replace('\\', '/') + "/default";
    }

    private static void initializeDefaultProperties(boolean forceDownload) {
        if (forceDownload){
            downloadDefaultProperties();
        } else {
            // The classpath entry name is fixed by the bundled jar layout and is deliberately not
            // affected by the bootstrap-directory override, which only redirects local writes.
            URL propertiesFolder = PropertyFileManager.class.getResource(
                    CONVENTIONAL_TARGET_PROPERTIES_FOLDER_PATH.replace("src/main", "") + "/default/");
            var propertiesFolderPath = propertiesFolder != null
                    ? PropertyFileManager.resolveClasspathResourceLocation(propertiesFolder)
                    : defaultPropertiesFolderPath();

            boolean isExternalRun = propertiesFolderPath.contains("file:") && propertiesFolderPath.contains(".jar!");

            var fileActions = InternalCliBridge.files();

            // always override default properties
            if (isExternalRun) {
                try {
                    if (propertiesFolderPath.contains("file:")) {
                        String destinationFolderPath = defaultPropertiesFolderPath();
                        fileActions.copyFolderFromJar(propertiesFolderPath, destinationFolderPath);
                        ThreadLocalPropertiesManager.setProperty("defaultPropertiesFolderPath", destinationFolderPath);
                    } else {
                        throw new IOException("Properties folder path does not contain 'file:' protocol, indicating it is not running from a jar file.");
                    }
                } catch (Throwable ignored) {
                    ReportManager.logDiscrete("Could not copy default properties from the jar. Downloading defaults instead.");
                    downloadDefaultProperties();
                }
            }
        }
        // override target properties only if they do not exist
        overrideTargetProperties(forceDownload);
    }

    private static void overrideTargetProperties(boolean aiAgentMode) {
        var fileActions = InternalCliBridge.files();
        var propertiesFolderPath = PropertyFileManager.resolveBundledDefaultPropertiesFolderPath();
        boolean isExternalRun = propertiesFolderPath.contains("file:") && propertiesFolderPath.contains(".jar!");
        var targetPropertiesFolderPath = aiAgentMode
                ? resolveAiAgentPath(targetPropertiesFolderPath())
                : targetPropertiesFolderPath();

        Arrays.asList("/custom.properties")
                .forEach(file -> {
                    if (!fileActions.doesFileExist(targetPropertiesFolderPath + file)) {
                        if (isExternalRun) {
                            try {
                                if (propertiesFolderPath.contains("file:")) {
                                    // propertiesFolderPath already points inside the bundled "default"
                                    // jar entry, which is where the template file actually lives --
                                    // stripping "/default" here breaks the entry-name match in
                                    // copyFileFromJar and silently mis-copies to a nested
                                    // "default/<file>" destination instead of the intended target path.
                                    fileActions.copyFileFromJar(propertiesFolderPath, targetPropertiesFolderPath, file.replace("/", ""));
                                } else {
                                    throw new IOException("Properties folder path does not contain 'file:' protocol, indicating it is not running from a jar file.");
                                }
                            } catch (Throwable ignored) {
                                downloadPropertiesFile(targetPropertiesFolderPath, file.replace("/", ""));
                            }
                        } else {
                            fileActions.copyFile(PropertyFileManager.resolveCustomPropertiesTemplatePath(),
                                    targetPropertiesFolderPath + file);
                        }
                    }
                });
        Properties.paths.set().properties(targetPropertiesFolderPath);
    }

    private static void downloadPropertiesFile(String fileName) {
        downloadPropertiesFile(Properties.paths.properties(), fileName);
    }

    static void downloadPropertiesFile(String targetFolderPath, String fileName) {
        var baseURI = "https://raw.githubusercontent.com/AutomatestHQ/shaft/refs/heads/main/shaft-engine/src/main/resources/properties/default/";
        downloadWithRetry(() -> InternalCliBridge.files().downloadFile(baseURI + fileName,
                        targetFolderPath + File.separator + fileName),
                DOWNLOAD_MAX_ATTEMPTS, DOWNLOAD_BASE_DELAY, DOWNLOAD_MAX_DELAY);
    }

    /**
     * Retries a download attempt with full-jittered exponential backoff. GitHub's raw-content CDN
     * rate-limits (HTTP 429) anonymous requests, and several downloads can land in the same
     * throttling window (e.g. concurrent CI matrix jobs); a few short, jittered retries let the
     * probe recover without exhausting the installer's overall startup deadline.
     *
     * @param attempt      the download action to retry
     * @param maxAttempts  total attempts, including the first
     * @param baseDelay    delay before the first retry
     * @param maxDelay     upper bound for the backoff delay
     */
    static void downloadWithRetry(Runnable attempt, int maxAttempts, Duration baseDelay, Duration maxDelay) {
        for (int attemptNumber = 1; attemptNumber <= maxAttempts; attemptNumber++) {
            try {
                attempt.run();
                return;
            } catch (RuntimeException | Error retryable) {
                if (attemptNumber == maxAttempts) {
                    throw retryable;
                }
                ReportManager.logDiscrete("Properties download failed (attempt " + attemptNumber + "/" + maxAttempts
                        + "). Retrying...", Level.DEBUG);
                var bound = baseDelay.multipliedBy(1L << (attemptNumber - 1));
                if (bound.compareTo(maxDelay) > 0) {
                    bound = maxDelay;
                }
                try {
                    Thread.sleep(ThreadLocalRandom.current().nextLong(bound.toMillis() + 1));
                } catch (InterruptedException interruptedException) {
                    Thread.currentThread().interrupt();
                    throw retryable;
                }
            }
        }
    }

    private static void attachPropertyFiles() {
        var targetPropertiesFolderPath = Properties.paths.properties();
        ReportManager.logDiscrete("Reading properties directory: " + targetPropertiesFolderPath, Level.DEBUG);
        FileUtils.listFiles(new File(targetPropertiesFolderPath), new String[]{"properties"},
                false).forEach(propertyFile -> ReportManager.logDiscrete("Loading properties file: " + propertyFile, Level.DEBUG));
    }

    private static String resolveAiAgentPath(String path) {
        String workspaceRoot = Properties.paths.aiAgentWorkspaceRoot();
        if (workspaceRoot == null || workspaceRoot.isBlank()) {
            return path;
        }
        Path configuredPath = Path.of(path);
        if (configuredPath.isAbsolute()) {
            return configuredPath.normalize().toString();
        }
        return Path.of(workspaceRoot).resolve(configuredPath).normalize().toString();
    }

    private static void overridePropertiesForMaximumPerformanceMode() {
        int maximumPerformanceMode = Properties.flags.maximumPerformanceMode();
        switch (maximumPerformanceMode) {
            case 1, 2 -> {
                Properties.healenium.set().healEnabled(false);
                Properties.healing.set().strategy("disabled");
                Properties.flags.set().autoMaximizeBrowserWindow(false);
                Properties.visuals.set().screenshotParamsWhenToTakeAScreenshot("ValidationPointsOnly");
                Properties.visuals.set().screenshotParamsHighlightElements(false);
                Properties.visuals.set().screenshotParamsHighlightMethod("AI");
                Properties.visuals.set().screenshotParamsScreenshotType(VIEWPORT_SCREENSHOT_TYPE);
                Properties.visuals.set().screenshotParamsWatermark(true);
                Properties.visuals.set().createAnimatedGif(false);
                Properties.visuals.set().videoParamsRecordVideo(false);
                Properties.reporting.set().debugMode(false);
                Properties.reporting.set().captureElementName(false);
                Properties.reporting.set().captureWebDriverLogs(false);
                Properties.reporting.set().attachFullLog(false);
                Properties.performance.set().generatePerformanceReport(false);
                Properties.flags.set().telemetryEnabled(false);
                Properties.web.set().headlessExecution(false);
                if (maximumPerformanceMode == 2 && !Browser.SAFARI.browserName().equals(Properties.web.targetBrowserName())) {
                    Properties.web.set().headlessExecution(true);
                }
            }
            case 0 -> {
                // do nothing
            }
        }
    }

    static void overridePropertiesForEvidenceLevel() {
        switch (normalizeEvidenceLevel(Properties.reporting.evidenceLevel())) {
            case "CUSTOM" -> {
                // respect granular evidence properties
            }
            // "auto" keeps the retry-aware trace default: it resolves to retry mode when
            // retryMaximumNumberOfAttempts > 0 and to plain failure mode otherwise.
            // Page-source/HTML snapshots stay off at this (default) level — screenshots are the
            // default assertion evidence; opt into page source via BALANCED/FULL or the granular
            // property directly (issue reported 2026-07-18).
            case "FAILURE_ONLY" -> applyEvidenceLevel("FailuresOnly", "Never", false, false,
                    false, false, true, true, "auto");
            case "BALANCED" -> applyEvidenceLevel("ValidationPointsOnly", "FailuresOnly", false, false,
                    false, false, true, true, "auto");
            case "FAST" -> applyEvidenceLevel("Never", "Never", false, false,
                    false, false, false, false, "auto");
            case "FULL" -> applyEvidenceLevel("Always", "Always", true, true,
                    true, true, true, true, "always");
            default -> throw new IllegalArgumentException("Unsupported evidenceLevel \""
                    + Properties.reporting.evidenceLevel()
                    + "\". Supported values: CUSTOM, FAILURE_ONLY, BALANCED, FAST, FULL.");
        }
    }

    private static String normalizeEvidenceLevel(String evidenceLevel) {
        if (evidenceLevel == null || evidenceLevel.isBlank()) {
            return "FAILURE_ONLY";
        }
        return evidenceLevel.trim().replace('-', '_').replace(' ', '_').toUpperCase();
    }

    private static void applyEvidenceLevel(String screenshots, String pageSource, boolean gif, boolean video,
                                           boolean webDriverLogs, boolean fullLog, boolean diagnostics,
                                           boolean trace, String traceMode) {
        Properties.visuals.set()
                .screenshotParamsWhenToTakeAScreenshot(screenshots)
                .whenToTakePageSourceSnapshot(pageSource)
                .createAnimatedGif(gif)
                .videoParamsRecordVideo(video);
        Properties.reporting.set()
                .captureWebDriverLogs(webDriverLogs)
                .attachFullLog(fullLog)
                .diagnosticsBundleEnabled(diagnostics)
                .traceEnabled(trace)
                .traceMode(traceMode);
    }
}
