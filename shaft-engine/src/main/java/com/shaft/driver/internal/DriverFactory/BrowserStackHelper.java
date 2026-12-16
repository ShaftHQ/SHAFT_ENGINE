package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.shaft.api.RequestBuilder;
import com.shaft.api.RestActions;
import com.shaft.cli.FileActions;
import com.shaft.driver.DriverFactory;
import com.shaft.driver.internal.BrowserStackAppPlatform;
import com.shaft.driver.internal.CloudAppBinary;
import com.shaft.driver.internal.CloudAppUploadCache;
import com.shaft.properties.internal.PropertyFileManager;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ProgressBarLogger;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.openqa.selenium.MutableCapabilities;

import java.io.File;
import java.nio.file.Path;
import java.util.*;

/**
 * BrowserStack integration helper for preparing capabilities and creating remote sessions.
 */
public class BrowserStackHelper {

    /**
     * Creates a new BrowserStack helper instance.
     */
    public BrowserStackHelper() {
        super();
    }
    private static final String hubUrl = "hub-cloud.browserstack.com/wd/hub";
    private static final String serviceUri = "https://api-cloud.browserstack.com/";
    private static final String appUploadServiceName = "app-automate/upload";

    /**
     * Creates a new Selenium WebDriver instance using BrowserStack, use this to test Native Mobile apps over BrowserStack.
     * Before creating the driver, this method generates a {@code browserstack.yml} configuration
     * file from SHAFT's properties. When the BrowserStack SDK Java agent is active, the SDK
     * uses this file to intercept and manage the BrowserStack session.
     *
     * @param browserStackOptions custom browserstack options to be merged with the default in the browserStack.properties file
     * @return a new Selenium WebDriver instance using BrowserStack
     */
    public static DriverFactoryHelper getBrowserStackDriver(MutableCapabilities browserStackOptions) {
        String appUrl = resolveBrowserStackAppUrl();
        var helper = new DriverFactoryHelper();
        if (appUrl.isEmpty()) {
            // new native app OR web execution
            String appRelativeFilePath = com.shaft.properties.internal.Properties.browserStack.appRelativeFilePath();
            if (appRelativeFilePath == null || appRelativeFilePath.isBlank()) {
                // this means it's a web execution (desktop or mobile)
                if (DriverFactoryHelper.isMobileWebExecution()) {
                    browserStackOptions = mergeCapabilities(setupMobileWebExecution(), browserStackOptions);
                } else {
                    // desktop web
                    browserStackOptions = mergeCapabilities(setupDesktopWebExecution(), browserStackOptions);
                }
                // Generate browserstack.yml from the final resolved SHAFT properties for SDK integration
                BrowserStackSdkHelper.generateBrowserStackYml();
                helper.initializeDriver(browserStackOptions);
            } else {
                // this is the new native app scenario
                requireNativeAppMatchesTargetOs(appRelativeFilePath);
                browserStackOptions = withNativeLocal(mergeCapabilities(
                        setupNativeAppExecution(com.shaft.properties.internal.Properties.browserStack.userName(), com.shaft.properties.internal.Properties.browserStack.accessKey(),
                                com.shaft.properties.internal.Properties.browserStack.deviceName(), com.shaft.properties.internal.Properties.browserStack.platformVersion(),
                                appRelativeFilePath, com.shaft.properties.internal.Properties.browserStack.appName()),
                        browserStackOptions));
                // Generate browserstack.yml after app upload updates app capability property
                BrowserStackSdkHelper.generateBrowserStackYml();
                helper.initializeDriver(DriverFactory.DriverType.APPIUM_MOBILE_NATIVE, browserStackOptions);
            }
        } else {
            // this is the existing version from a native app scenario
            requireNativeAppMatchesTargetOs(appUrl);
            browserStackOptions = withNativeLocal(mergeCapabilities(
                    setupNativeAppExecution(com.shaft.properties.internal.Properties.browserStack.userName(), com.shaft.properties.internal.Properties.browserStack.accessKey(),
                            com.shaft.properties.internal.Properties.browserStack.deviceName(), com.shaft.properties.internal.Properties.browserStack.platformVersion(), appUrl),
                    browserStackOptions));
            // Generate browserstack.yml from the final resolved SHAFT properties for SDK integration
            BrowserStackSdkHelper.generateBrowserStackYml();
            helper.initializeDriver(DriverFactory.DriverType.APPIUM_MOBILE_NATIVE, browserStackOptions);
        }
        return helper;
    }

    /**
     * Rejects a native app whose binary does not match {@code targetOperatingSystem} before upload
     * or session creation. A {@code bs://} id is classified from cached session uploads first,
     * falling back to recent apps only for uncached ids. Web sessions are not checked.
     *
     * @param appReference local path or remote app URL
     */
    private static void requireNativeAppMatchesTargetOs(String appReference) {
        String target = com.shaft.properties.internal.Properties.platform.targetPlatform();
        if (!BrowserStackAppPlatform.isMobileTarget(target)) {
            return;
        }
        String resolvedName = "";
        if (appReference != null && appReference.startsWith("bs://")) {
            Optional<CloudAppUploadCache.UploadedApp> cached = CloudAppUploadCache.findByAppUrl(
                    CloudAppUploadCache.Provider.BROWSERSTACK, appReference);
            if (cached.isPresent()) {
                resolvedName = cached.get().resolvedFileName();
                if (BrowserStackAppPlatform.platformFromName(resolvedName).isEmpty()) {
                    return;
                }
            } else {
                resolvedName = BrowserStackAppPlatform.lookupAppName(appReference,
                        com.shaft.properties.internal.Properties.browserStack.userName(), com.shaft.properties.internal.Properties.browserStack.accessKey());
            }
        }
        BrowserStackAppPlatform.requireMatch(appReference, target, resolvedName);
    }

    private static String resolveBrowserStackAppUrl() {
        String browserStackAppUrl = com.shaft.properties.internal.Properties.browserStack.appUrl();
        if (browserStackAppUrl != null && !browserStackAppUrl.isBlank()) {
            return browserStackAppUrl;
        }
        String appRelativeFilePath = com.shaft.properties.internal.Properties.browserStack.appRelativeFilePath();
        if (appRelativeFilePath == null || appRelativeFilePath.isBlank()) {
            String mobileApp = com.shaft.properties.internal.Properties.mobile.app();
            if (mobileApp != null && !mobileApp.isBlank() && isRemoteAppUrl(mobileApp)) {
                return mobileApp;
            }
        }
        return "";
    }

    private static boolean isRemoteAppUrl(String appUrl) {
        return appUrl.startsWith("bs://") || appUrl.startsWith("http://") || appUrl.startsWith("https://");
    }

    /**
     * Use this method to set up all the needed capabilities to be able to upload and test the latest version of your native application.
     * You can refer to the getting started guide for BrowserStack App Automate to get all the needed information here <a href="https://app-automate.browserstack.com/dashboard/v2/getting-started">BrowserStack: Getting Started</a>
     *
     * @param username              Your BrowserStack username
     * @param password              Your BrowserStack password
     * @param deviceName            Name of the Target device
     * @param osVersion             Version of the Target operating system
     * @param relativePathToAppFile Relative path to your app file inside the project directory
     * @param appName               Name of your APK (excluding version number). This will be used as your CustomID so that you can keep uploading new versions of the same app and run your tests against them.
     * @return appURL for the newly uploaded app file on BrowserStack to be used for future tests
     */
    private static MutableCapabilities setupNativeAppExecution(String username, String password, String deviceName, String osVersion, String relativePathToAppFile, String appName) {
        ReportManager.logDiscrete("Configuring BrowserStack native-app execution with a new app upload.");
        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Device Name: " + deviceName + ", OS Version: " + osVersion + ", Relative Path to App File: " + relativePathToAppFile + ", App Name: " + appName;

        // Resolve local binary and reject simulator/emulator-only builds before checking or populating the upload cache.
        String appPath = FileActions.getInstance(true).getAbsolutePath(relativePathToAppFile);
        ReportManager.logDiscrete("BrowserStack app upload path: " + appPath);
        Path binaryPath = Path.of(appPath);
        CloudAppBinary.rejectSimulatorBinaryForRealDevice(binaryPath);

        String userProvidedCustomID = com.shaft.properties.internal.Properties.browserStack.customID();
        String custom_id = (userProvidedCustomID == null || userProvidedCustomID.isBlank())
                ? "shaft-engine_" + (appName == null ? "" : appName.replaceAll(" ", "_"))
                : userProvidedCustomID;
        ReportManager.logDiscrete("BrowserStack app custom ID: " + custom_id);

        CloudAppUploadCache.UploadedApp uploaded = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.BROWSERSTACK,
                username,
                custom_id,
                binaryPath,
                () -> uploadBrowserStackApp(username, password, appPath, custom_id, testData));

        String appUrl = uploaded.appUrl();
        com.shaft.properties.internal.Properties.browserStack.set().appUrl(appUrl);
        // set properties
        MutableCapabilities browserStackCapabilities = setBrowserStackProperties(username, password, deviceName, osVersion, appUrl);
        passAction(testData + ", App URL: " + appUrl);
        return browserStackCapabilities;
    }

    private static String uploadBrowserStackApp(String username, String password, String appPath, String customId, String testData) {
        com.shaft.properties.internal.Properties.timeouts.set().apiSocketTimeout(600); //increasing socket timeout to 10 minutes to upload a new app file
        Map<String, Object> parameters = new LinkedHashMap<>();
        parameters.put("file", new File(appPath));
        parameters.put("custom_id", customId);
        try (ProgressBarLogger ignored = new ProgressBarLogger("Uploading app to BrowserStack...")) {
            var api = new RestActions(serviceUri);
            api.buildNewRequest(appUploadServiceName, RestActions.RequestType.POST)
                    .setParameters(parameters, RestActions.ParametersType.FORM)
                    .setAuthentication(username, password, RequestBuilder.AuthenticationType.BASIC)
                    .performRequest();
            var response = api.getResponse();
            var tempAppUrl = RestActions.getResponseJSONValue(response, "app_url");
            String appUrl = CloudAppBinary.sessionBuildId(Objects.requireNonNull(tempAppUrl), customId);
            ReportManager.logDiscrete("BrowserStack uploaded app URL: " + appUrl);
            return appUrl;
        } catch (NullPointerException exception) {
            failAction(testData, exception);
            throw new IllegalStateException("BrowserStack app upload failed.", exception);
        }
    }

    /**
     * Use this method to set up all the needed capabilities to be able to test an already uploaded version of your native application.
     * You can refer to the getting started guide for BrowserStack App Automate to get all the needed information here <a href="https://app-automate.browserstack.com/dashboard/v2/getting-started">BrowserStack: Getting Started</a>
     *
     * @param username   Your BrowserStack username
     * @param password   Your BrowserStack password
     * @param deviceName Name of the Target device
     * @param osVersion  Version of the Target operating system
     * @param appUrl     Url of the target app that was previously uploaded to be tested via BrowserStack
     * @return native app capabilities
     */
    private static MutableCapabilities setupNativeAppExecution(String username, String password, String deviceName, String osVersion, String appUrl) {
        ReportManager.logDiscrete("Configuring BrowserStack native-app execution with an existing app URL.");
        String pinnedAppUrl = CloudAppBinary.sessionBuildId(appUrl, com.shaft.properties.internal.Properties.browserStack.customID());
        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Device Name: " + deviceName + ", OS Version: " + osVersion + ", App URL: " + pinnedAppUrl;
        // set properties
        MutableCapabilities browserStackCapabilities = setBrowserStackProperties(username, password, deviceName, osVersion, pinnedAppUrl);
        passAction(testData);
        return browserStackCapabilities;
    }

    private static MutableCapabilities setupMobileWebExecution() {
        ReportManager.logDiscrete("Configuring BrowserStack mobile-web execution.");
        String username = com.shaft.properties.internal.Properties.browserStack.userName();
        String password = com.shaft.properties.internal.Properties.browserStack.accessKey();
        String os = com.shaft.properties.internal.Properties.platform.targetPlatform();
        String osVersion = com.shaft.properties.internal.Properties.browserStack.osVersion();

        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Operating System: " + os + ", Operating System Version: " + osVersion;
        // set properties
        com.shaft.properties.internal.Properties.platform.set().executionAddress(constructExecutionAddress(username, password));

        MutableCapabilities browserStackCapabilities = new MutableCapabilities();
        HashMap<String, Object> browserstackOptions = new HashMap<>();
        browserstackOptions.put("osVersion", osVersion);
        browserstackOptions.put("local", com.shaft.properties.internal.Properties.browserStack.local());
        browserstackOptions.put("appiumVersion", com.shaft.properties.internal.Properties.browserStack.appiumVersion());
        browserstackOptions.put("seleniumVersion", com.shaft.properties.internal.Properties.browserStack.seleniumVersion());
        browserstackOptions.put("deviceName", com.shaft.properties.internal.Properties.browserStack.deviceName());

        browserstackOptions.put("projectName", BrowserStackSdkHelper.resolveProjectName());
        browserstackOptions.put("buildName", BrowserStackSdkHelper.resolveBuildName());

        browserStackCapabilities.setCapability("bstack:options", browserstackOptions);

        browserStackCapabilities.setCapability("webSocketUrl", com.shaft.properties.internal.Properties.platform.enableBiDi());


        passAction(testData);
        return browserStackCapabilities;
    }

    private static MutableCapabilities setupDesktopWebExecution() {
        ReportManager.logDiscrete("Configuring BrowserStack desktop-web execution.");
        String username = com.shaft.properties.internal.Properties.browserStack.userName();
        String password = com.shaft.properties.internal.Properties.browserStack.accessKey();
        String os = com.shaft.properties.internal.Properties.platform.targetPlatform();
        String osVersion = com.shaft.properties.internal.Properties.browserStack.osVersion();

        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Operating System: " + os + ", Operating System Version: " + osVersion;
        // set properties
        com.shaft.properties.internal.Properties.platform.set().executionAddress(constructExecutionAddress(username, password));
        com.shaft.properties.internal.Properties.mobile.set().browserName(com.shaft.properties.internal.Properties.web.targetBrowserName());

        MutableCapabilities browserStackCapabilities = new MutableCapabilities();
        var browserVersion = com.shaft.properties.internal.Properties.browserStack.browserVersion();
        if (browserVersion != null && !browserVersion.trim().isEmpty()) {
            browserStackCapabilities.setCapability("browserVersion", com.shaft.properties.internal.Properties.browserStack.browserVersion());
        }
        HashMap<String, Object> browserstackOptions = new HashMap<>();
        if (os.toLowerCase().contains("mac")) {
            browserstackOptions.put("os", "OS X");
        } else if (os.toLowerCase().contains("windows")) {
            browserstackOptions.put("os", "Windows");
        }
        browserstackOptions.put("osVersion", osVersion);
        browserstackOptions.put("local", com.shaft.properties.internal.Properties.browserStack.local());
        browserstackOptions.put("seleniumVersion", com.shaft.properties.internal.Properties.browserStack.seleniumVersion());
        String geoLocation = com.shaft.properties.internal.Properties.browserStack.geoLocation();
        if (geoLocation != null && !geoLocation.isEmpty()) {
            browserstackOptions.put("geoLocation", com.shaft.properties.internal.Properties.browserStack.geoLocation());
        }

        browserstackOptions.put("projectName", BrowserStackSdkHelper.resolveProjectName());
        browserstackOptions.put("buildName", BrowserStackSdkHelper.resolveBuildName());

        browserStackCapabilities.setCapability("bstack:options", browserstackOptions);

        passAction(testData);
        return browserStackCapabilities;
    }

    private static MutableCapabilities setBrowserStackProperties(String username, String password, String deviceName, String osVersion, String appUrl) {
        suppressLocalOnlyMobileProperties();
        com.shaft.properties.internal.Properties.platform.set().executionAddress(constructExecutionAddress(username, password));
        com.shaft.properties.internal.Properties.mobile.set().deviceName(deviceName);
        com.shaft.properties.internal.Properties.mobile.set().platformVersion(osVersion);
        com.shaft.properties.internal.Properties.mobile.set().app(appUrl);
        MutableCapabilities browserStackCapabilities = new MutableCapabilities();
        HashMap<String, Object> browserstackOptions = PropertyFileManager.getCustomBrowserstackCapabilities();
        browserstackOptions.put("appiumVersion", com.shaft.properties.internal.Properties.browserStack.appiumVersion());
        browserstackOptions.put("acceptInsecureCerts", com.shaft.properties.internal.Properties.browserStack.acceptInsecureCerts());
        browserstackOptions.put("debug", com.shaft.properties.internal.Properties.browserStack.debug());
        browserstackOptions.put("interactiveDebugging", com.shaft.properties.internal.Properties.browserStack.debug());
        browserstackOptions.put("networkLogs", com.shaft.properties.internal.Properties.browserStack.networkLogs());

        browserstackOptions.put("projectName", BrowserStackSdkHelper.resolveProjectName());
        browserstackOptions.put("buildName", BrowserStackSdkHelper.resolveBuildName());
        // A custom browserStack.* map can omit local. The tunnel flag still has to be attached.
        browserstackOptions.put("local", com.shaft.properties.internal.Properties.browserStack.local());

        browserStackCapabilities.setCapability("bstack:options", browserstackOptions);
        return browserStackCapabilities;
    }

    private static void suppressLocalOnlyMobileProperties() {
        java.util.Properties effective = ThreadLocalPropertiesManager.getEffectiveProperties();
        for (String key : List.of("mobile_udid", "mobile_avd", "mobile_avdLaunchTimeout",
                "mobile_avdReadyTimeout", "mobile_wdaLocalPort", "mobile_chromedriverExecutable")) {
            String value = effective.getProperty(key, "");
            if (!value.isBlank()) {
                ReportManager.logDiscrete("Suppressing local-only property '" + key
                        + "' for BrowserStack cloud session.", org.apache.logging.log4j.Level.INFO);
                ThreadLocalPropertiesManager.setProperty(key, "");
            }
        }
    }

    /**
     * Deep-merges {@code bstack:options} from {@code custom} onto {@code base} so caller overrides
     * extend SHAFT-populated options ({@code local}, {@code debug}, {@code projectName}, {@code buildName})
     * instead of wiping them (#8336).
     */
    static MutableCapabilities mergeCapabilities(MutableCapabilities base, MutableCapabilities custom) {
        if (custom == null) {
            return base;
        }
        Map<String, Object> mergedBstack = new LinkedHashMap<>();
        Object baseBstack = base.getCapability("bstack:options");
        if (baseBstack instanceof Map<?, ?> baseMap) {
            baseMap.forEach((key, value) -> mergedBstack.put(String.valueOf(key), value));
        }
        Object customBstack = custom.getCapability("bstack:options");
        if (customBstack instanceof Map<?, ?> customMap) {
            customMap.forEach((key, value) -> {
                if (value != null) {
                    mergedBstack.put(String.valueOf(key), value);
                }
            });
        }
        MutableCapabilities merged = base.merge(custom);
        if (!mergedBstack.isEmpty()) {
            merged.setCapability("bstack:options", mergedBstack);
        }
        return merged;
    }

    /**
     * Puts {@code browserStack.local} back after a caller replaces {@code bstack:options} as a whole.
     * Web paths already set {@code local} themselves and are left unchanged.
     */
    private static MutableCapabilities withNativeLocal(MutableCapabilities capabilities) {
        Object raw = capabilities.getCapability("bstack:options");
        if (!(raw instanceof Map<?, ?> existing)) {
            return capabilities;
        }
        Map<String, Object> options = new LinkedHashMap<>();
        existing.forEach((key, value) -> options.put(String.valueOf(key), value));
        options.put("local", com.shaft.properties.internal.Properties.browserStack.local());
        capabilities.setCapability("bstack:options", options);
        return capabilities;
    }

    private static void passAction(String testData) {
        reportActionResult(Thread.currentThread().getStackTrace()[2].getMethodName(), testData, true);
    }

    /**
     * Builds the BrowserStack remote execution address using explicit HTTPS and hub path.
     *
     * @param username BrowserStack username used for authentication
     * @param password BrowserStack access key used for authentication
     * @return execution address in the format {@code https://<username>:<password>@hub-cloud.browserstack.com/wd/hub}
     */
    static String constructExecutionAddress(String username, String password) {
        return "https://" + username + ":" + password + "@" + hubUrl;
    }

    private static void failAction(String testData, Throwable... rootCauseException) {
        String message = reportActionResult(Thread.currentThread().getStackTrace()[2].getMethodName(), testData, false, rootCauseException);
        FailureReporter.fail(BrowserStackHelper.class, message, rootCauseException[0]);
    }

    private static String reportActionResult(String actionName, String testData, Boolean passFailStatus, Throwable... rootCauseException) {
        actionName = actionName.substring(0, 1).toUpperCase() + actionName.substring(1);
        String message;
        if (Boolean.TRUE.equals(passFailStatus)) {
            message = "BrowserStack API action \"" + actionName + "\" completed.";
        } else {
            message = "BrowserStack API action \"" + actionName + "\" failed.";
        }
        if (testData != null && !testData.isEmpty()) {
            message = message + " Input: \"" + testData + "\".";
        }

        if (rootCauseException != null && rootCauseException.length >= 1) {
            List<List<Object>> attachments = new ArrayList<>();
            List<Object> actualValueAttachment = Arrays.asList("BrowserStack Action Exception - " + actionName,
                    "Stacktrace", ReportManagerHelper.formatStackTraceToLogEntry(rootCauseException[0]));
            attachments.add(actualValueAttachment);
            ReportManagerHelper.log(message, attachments,
                    Boolean.TRUE.equals(passFailStatus) ? CheckpointStatus.PASS : CheckpointStatus.FAIL);
        } else {
            ReportManager.logDiscrete(message);
        }

        return message;
    }

    private static String maskSecret(String secret) {
        return secret == null || secret.isEmpty() ? "" : "********";
    }
}
