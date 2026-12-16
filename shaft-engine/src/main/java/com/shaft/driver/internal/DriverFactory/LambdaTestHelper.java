package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.shaft.api.RequestBuilder;
import com.shaft.api.RestActions;
import com.shaft.cli.FileActions;
import com.shaft.driver.DriverFactory;
import com.shaft.driver.internal.CloudAppBinary;
import com.shaft.driver.internal.CloudAppUploadCache;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ProgressBarLogger;
import com.shaft.tools.io.internal.ReportManagerHelper;
import io.restassured.response.Response;
import org.openqa.selenium.MutableCapabilities;
import org.openqa.selenium.Platform;

import javax.annotation.Nullable;

import java.io.File;
import java.nio.file.Path;
import java.util.*;

public class LambdaTestHelper {
    private static final String hubUrl = "hub.lambdatest.com/wd/hub";
    private static final String serviceUri = "https://manual-api.lambdatest.com/";
    private static final String appUploadServiceName = "app/upload/realDevice";

    /**
     * Creates a new Selenium WebDriver instance using lambdaTest, use this to test Native Mobile apps over lambdaTest
     *
     * @param lambdaTestOptions custom lambdaTest options to be merged with the default in the lambdaTest.properties file
     * @return a new Selenium WebDriver instance using lambdaTest
     */
    public static DriverFactoryHelper getLambdaTestDriver(MutableCapabilities lambdaTestOptions) {
        String appUrl = resolveLambdaTestAppUrl();
        var helper = new DriverFactoryHelper();
        if (appUrl.isEmpty()) {
            // new native app OR web execution
            String appRelativeFilePath = com.shaft.properties.internal.Properties.lambdaTest.appRelativeFilePath();
            if (appRelativeFilePath == null || appRelativeFilePath.isBlank()) {
                // this means it's a web execution (desktop or mobile)
                if (DriverFactoryHelper.isMobileWebExecution()) {
                    lambdaTestOptions = setupMobileWebExecution().merge(lambdaTestOptions);
                } else {
                    // desktop web
                    lambdaTestOptions = setupDesktopWebExecution().merge(lambdaTestOptions);
                }
                helper.initializeDriver(lambdaTestOptions);
            } else {
                // this is the new native app scenario
                lambdaTestOptions = setupNativeAppExecution(com.shaft.properties.internal.Properties.lambdaTest.username(), com.shaft.properties.internal.Properties.lambdaTest.accessKey(), com.shaft.properties.internal.Properties.lambdaTest.deviceName(), com.shaft.properties.internal.Properties.lambdaTest.platformVersion(), appRelativeFilePath, com.shaft.properties.internal.Properties.lambdaTest.appName()).merge(lambdaTestOptions);
                helper.initializeDriver(DriverFactory.DriverType.APPIUM_MOBILE_NATIVE, lambdaTestOptions);
            }
        } else {
            // this is the existing version from a native app scenario
            lambdaTestOptions = setupNativeAppExecution(com.shaft.properties.internal.Properties.lambdaTest.username(), com.shaft.properties.internal.Properties.lambdaTest.accessKey(), com.shaft.properties.internal.Properties.lambdaTest.deviceName(), com.shaft.properties.internal.Properties.lambdaTest.platformVersion(), appUrl).merge(lambdaTestOptions);
            helper.initializeDriver(DriverFactory.DriverType.APPIUM_MOBILE_NATIVE, lambdaTestOptions);
        }
        return helper;
    }

    private static String resolveLambdaTestAppUrl() {
        String lambdaTestAppUrl = com.shaft.properties.internal.Properties.lambdaTest.appUrl();
        if (lambdaTestAppUrl != null && !lambdaTestAppUrl.isBlank()) {
            return lambdaTestAppUrl;
        }
        String appRelativeFilePath = com.shaft.properties.internal.Properties.lambdaTest.appRelativeFilePath();
        if (appRelativeFilePath == null || appRelativeFilePath.isBlank()) {
            String mobileApp = com.shaft.properties.internal.Properties.mobile.app();
            if (mobileApp != null && !mobileApp.isBlank() && isRemoteAppUrl(mobileApp)) {
                return mobileApp;
            }
        }
        return "";
    }

    private static boolean isRemoteAppUrl(String appUrl) {
        return appUrl.startsWith("lt://") || appUrl.startsWith("http://") || appUrl.startsWith("https://");
    }

    /**
     * Use this method to set up all the needed capabilities to be able to upload and test the latest version of your native application.
     * You can refer to the getting started guide for LambdaTest App Automate to get all the needed information here <a href="https://app-automate..com/dashboard/v2/getting-started">LambdaTest: Getting Started</a>
     *
     * @param username              Your LambdaTest username
     * @param password              Your LambdaTest password
     * @param deviceName            Name of the Target device
     * @param osVersion             Version of the Target operating system
     * @param relativePathToAppFile Relative path to your app file inside the project directory
     * @param appName               Name of your APK (excluding version number). This will be used as your CustomID so that you can keep uploading new versions of the same app and run your tests against them.
     * @return appURL for the newly uploaded app file on LambdaTest to be used for future tests
     */
    private static MutableCapabilities setupNativeAppExecution(String username, String password, String deviceName, String osVersion, String relativePathToAppFile, String appName) {
        ReportManager.logDiscrete("Configuring LambdaTest native-app execution with a new app upload.");
        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Device Name: " + deviceName + ", OS Version: " + osVersion + ", Relative Path to App File: " + relativePathToAppFile + ", App Name: " + appName;
        // Resolve local binary and reject simulator/emulator-only builds before checking or populating the upload cache.
        String appPath = FileActions.getInstance(true).getAbsolutePath(relativePathToAppFile);
        ReportManager.logDiscrete("LambdaTest app upload path: " + appPath);
        Path binaryPath = Path.of(appPath);
        if (com.shaft.properties.internal.Properties.lambdaTest.isRealMobile()) {
            CloudAppBinary.rejectSimulatorBinaryForRealDevice(binaryPath);
        }

        String userProvidedCustomID = com.shaft.properties.internal.Properties.lambdaTest.customID();
        String custom_id = (userProvidedCustomID == null || userProvidedCustomID.isBlank())
                ? "shaft-engine_" + (appName == null ? "" : appName.replaceAll(" ", "_"))
                : userProvidedCustomID;
        ReportManager.logDiscrete("LambdaTest app custom ID: " + custom_id);

        CloudAppUploadCache.UploadedApp uploaded = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.LAMBDATEST,
                username,
                custom_id,
                binaryPath,
                () -> uploadLambdaTestApp(username, password, appPath, custom_id, testData));

        String appUrl = uploaded.appUrl();
        com.shaft.properties.internal.Properties.lambdaTest.set().appUrl(appUrl);
        passAction(testData + ", App URL: " + appUrl);
        return buildNativeCapabilities(username, password, deviceName, osVersion, appUrl);
    }

    private static String uploadLambdaTestApp(String username, String password, String appPath, String customId, String testData) {
        com.shaft.properties.internal.Properties.timeouts.set().apiSocketTimeout(600); //increasing socket timeout to 10 minutes to upload a new app file
        Map<String, Object> parameters = new LinkedHashMap<>();
        parameters.put("appFile", new File(appPath));
        parameters.put("name", customId);
        try (ProgressBarLogger ignored = new ProgressBarLogger("Uploading app to LambdaTest...")) {
            Response response = new RestActions(serviceUri)
                    .buildNewRequest(appUploadServiceName, RestActions.RequestType.POST)
                    .setContentType("multipart/form-data")
                    .setParameters(parameters, RestActions.ParametersType.FORM)
                    .setAuthentication(username, password, RequestBuilder.AuthenticationType.BASIC)
                    .executeRequest();
            String tempAppUrl = extractUploadedAppUrl(response);
            String appUrl = CloudAppBinary.sessionBuildId(Objects.requireNonNull(tempAppUrl), customId);
            ReportManager.logDiscrete("LambdaTest uploaded app URL: " + appUrl);
            return appUrl;
        } catch (NullPointerException exception) {
            failAction(testData, exception);
            throw new IllegalStateException("LambdaTest app upload failed.", exception);
        }
    }

    @Nullable
    private static String extractUploadedAppUrl(Response response) {
        String candidate = null;
        try {
            candidate = RestActions.getResponseJSONValue(response, "app_url");
        } catch (RuntimeException ignored) {
            // LambdaTest real-device upload responses may nest app_url under data.app_url.
        }
        if (isBlankOrNullLiteral(candidate)) {
            candidate = RestActions.getResponseJSONValue(response, "data.app_url");
        }
        return isBlankOrNullLiteral(candidate) ? null : candidate;
    }

    private static boolean isBlankOrNullLiteral(@Nullable String value) {
        return value == null || value.isBlank() || "null".equalsIgnoreCase(value.trim());
    }

    /**
     * Use this method to set up all the needed capabilities to be able to test an already uploaded version of your native application.
     * You can refer to the getting started guide for LambdaTest App Automate to get all the needed information here <a href="https://app-automate.LambdaTest.com/dashboard/v2/getting-started">LambdaTest: Getting Started</a>
     *
     * @param username   Your LambdaTest username
     * @param password   Your LambdaTest password
     * @param deviceName Name of the Target device
     * @param osVersion  Version of the Target operating system
     * @param appUrl     Url of the target app that was previously uploaded to be tested via LambdaTest
     * @return native app capabilities
     */
    private static MutableCapabilities setupNativeAppExecution(String username, String password, String deviceName, String osVersion, String appUrl) {
        ReportManager.logDiscrete("Configuring LambdaTest native-app execution with an existing app URL.");
        String pinnedAppUrl = CloudAppBinary.sessionBuildId(appUrl, com.shaft.properties.internal.Properties.lambdaTest.customID());
        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Device Name: " + deviceName + ", OS Version: " + osVersion + ", App URL: " + pinnedAppUrl;
        passAction(testData);
        return buildNativeCapabilities(username, password, deviceName, osVersion, pinnedAppUrl);
    }

    private static MutableCapabilities buildNativeCapabilities(String username, String password, String deviceName, String osVersion, String appUrl) {
        MutableCapabilities lambdaTestCapabilities = new MutableCapabilities();
        HashMap<String, Object> lambdaTestOptions = setLambdaTestProperties(username, password, deviceName, osVersion, appUrl);
        lambdaTestOptions.put("w3c", com.shaft.properties.internal.Properties.lambdaTest.w3c());
        if (Platform.ANDROID.toString().equalsIgnoreCase(com.shaft.properties.internal.Properties.platform.targetPlatform())) {
            lambdaTestOptions.put("platformName", Platform.ANDROID);
        } else {
            lambdaTestOptions.put("platformName", Platform.IOS);
        }
        lambdaTestOptions.put("deviceName", deviceName);
        lambdaTestOptions.put("platformVersion", osVersion);
        lambdaTestOptions.put("isRealMobile", com.shaft.properties.internal.Properties.lambdaTest.isRealMobile());
        lambdaTestOptions.put("appProfiling", com.shaft.properties.internal.Properties.lambdaTest.appProfiling());
        lambdaTestOptions.put("app", appUrl);
        String geoLocation = com.shaft.properties.internal.Properties.lambdaTest.geoLocation();
        if (geoLocation != null && !geoLocation.isBlank()) {
            lambdaTestOptions.put("geoLocation", geoLocation);
        }
        lambdaTestCapabilities.setCapability("lt:options", lambdaTestOptions);
        return lambdaTestCapabilities;
    }

    private static MutableCapabilities setupMobileWebExecution() {
        ReportManager.logDiscrete("Configuring LambdaTest mobile-web execution.");
        String username = com.shaft.properties.internal.Properties.lambdaTest.username();
        String password = com.shaft.properties.internal.Properties.lambdaTest.accessKey();
        String os = com.shaft.properties.internal.Properties.platform.targetPlatform();
        String osVersion = com.shaft.properties.internal.Properties.lambdaTest.osVersion();

        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Operating System: " + os + ", Operating System Version: " + osVersion;

        // set properties
        com.shaft.properties.internal.Properties.platform.set().executionAddress(username + ":" + password + "@mobile-" + hubUrl);
        com.shaft.properties.internal.Properties.mobile.set().browserName(com.shaft.properties.internal.Properties.web.targetBrowserName());
        MutableCapabilities lambdaTestCapabilities = new MutableCapabilities();
        var browserVersion = com.shaft.properties.internal.Properties.lambdaTest.browserVersion();
        if (browserVersion != null && !browserVersion.trim().isEmpty()) {
            lambdaTestCapabilities.setCapability("browserVersion", com.shaft.properties.internal.Properties.lambdaTest.browserVersion());
        }
        lambdaTestCapabilities.setCapability("browserName", com.shaft.properties.internal.Properties.web.targetBrowserName());
        HashMap<String, Object> lambdaTestOptions = new HashMap<>();
        lambdaTestOptions.put("project", com.shaft.properties.internal.Properties.lambdaTest.project());
        lambdaTestOptions.put("build", com.shaft.properties.internal.Properties.lambdaTest.build());
        lambdaTestOptions.put("w3c", com.shaft.properties.internal.Properties.lambdaTest.w3c());
        if (Platform.ANDROID.toString().equalsIgnoreCase(com.shaft.properties.internal.Properties.platform.targetPlatform())) {
            lambdaTestOptions.put("platformName", Platform.ANDROID);
        } else {
            lambdaTestOptions.put("platformName", Platform.IOS);
        }
        lambdaTestOptions.put("deviceName", com.shaft.properties.internal.Properties.lambdaTest.deviceName());
        lambdaTestOptions.put("platformVersion", com.shaft.properties.internal.Properties.lambdaTest.platformVersion());
        lambdaTestOptions.put("selenium_version", com.shaft.properties.internal.Properties.lambdaTest.selenium_version());
        lambdaTestOptions.put("tunnel", com.shaft.properties.internal.Properties.lambdaTest.tunnel());
        lambdaTestOptions.put("tunnelName", com.shaft.properties.internal.Properties.lambdaTest.tunnelName());
        lambdaTestOptions.put("video", com.shaft.properties.internal.Properties.lambdaTest.video());
        lambdaTestOptions.put("name", com.shaft.properties.internal.Properties.lambdaTest.buildName());
        lambdaTestOptions.put("visual", com.shaft.properties.internal.Properties.lambdaTest.visual());
        lambdaTestOptions.put("autoGrantPermissions", com.shaft.properties.internal.Properties.lambdaTest.autoGrantPermissions());
        lambdaTestOptions.put("autoAcceptAlerts", com.shaft.properties.internal.Properties.lambdaTest.autoAcceptAlerts());
        lambdaTestOptions.put("isRealMobile", com.shaft.properties.internal.Properties.lambdaTest.isRealMobile());
        lambdaTestOptions.put("console", com.shaft.properties.internal.Properties.lambdaTest.console());
        String geoLocation = com.shaft.properties.internal.Properties.lambdaTest.geoLocation();
        if (geoLocation != null && !Objects.equals(geoLocation, "")) {
            lambdaTestOptions.put("geoLocation", com.shaft.properties.internal.Properties.lambdaTest.geoLocation());
        }
        lambdaTestCapabilities.setCapability("lt:options", lambdaTestOptions);
        passAction(testData);
        return lambdaTestCapabilities;
    }

    private static MutableCapabilities setupDesktopWebExecution() {
        ReportManager.logDiscrete("Configuring LambdaTest desktop-web execution.");
        String username = com.shaft.properties.internal.Properties.lambdaTest.username();
        String password = com.shaft.properties.internal.Properties.lambdaTest.accessKey();
        String os = com.shaft.properties.internal.Properties.platform.targetPlatform();
        String osVersion = com.shaft.properties.internal.Properties.lambdaTest.osVersion();

        String testData = "Username: " + username + ", Access Key: " + maskSecret(password) + ", Operating System: " + os + ", Operating System Version: " + osVersion;

        // set properties
        com.shaft.properties.internal.Properties.platform.set().executionAddress(username + ":" + password + "@" + hubUrl);
        MutableCapabilities lambdaTestCapabilities = new MutableCapabilities();
        var browserVersion = com.shaft.properties.internal.Properties.lambdaTest.browserVersion();
        if (browserVersion != null && !browserVersion.trim().isEmpty()) {
            lambdaTestCapabilities.setCapability("browserVersion", com.shaft.properties.internal.Properties.lambdaTest.browserVersion());
        }
        lambdaTestCapabilities.setCapability("browserName", com.shaft.properties.internal.Properties.web.targetBrowserName());
        if (os.toLowerCase().contains("mac")) {
            lambdaTestCapabilities.setCapability("platformName", "MacOS " + com.shaft.properties.internal.Properties.lambdaTest.osVersion());
        } else if (os.toLowerCase().contains("windows")) {
            lambdaTestCapabilities.setCapability("platformName", "Windows " + com.shaft.properties.internal.Properties.lambdaTest.osVersion());
        }
        HashMap<String, Object> lambdaTestOptions = new HashMap<>();
        lambdaTestOptions.put("project", com.shaft.properties.internal.Properties.lambdaTest.project());
        lambdaTestOptions.put("build", com.shaft.properties.internal.Properties.lambdaTest.build());
        lambdaTestOptions.put("w3c", com.shaft.properties.internal.Properties.lambdaTest.w3c());
        lambdaTestOptions.put("selenium_version", com.shaft.properties.internal.Properties.lambdaTest.selenium_version());
        lambdaTestOptions.put("tunnel", com.shaft.properties.internal.Properties.lambdaTest.tunnel());
        lambdaTestOptions.put("tunnelName", com.shaft.properties.internal.Properties.lambdaTest.tunnelName());
        lambdaTestOptions.put("video", com.shaft.properties.internal.Properties.lambdaTest.video());
        lambdaTestOptions.put("visual", com.shaft.properties.internal.Properties.lambdaTest.visual());
        lambdaTestOptions.put("name", com.shaft.properties.internal.Properties.lambdaTest.buildName());
        lambdaTestOptions.put("autoGrantPermissions", com.shaft.properties.internal.Properties.lambdaTest.autoGrantPermissions());
        lambdaTestOptions.put("autoAcceptAlerts", com.shaft.properties.internal.Properties.lambdaTest.autoAcceptAlerts());
        lambdaTestOptions.put("isRealMobile", com.shaft.properties.internal.Properties.lambdaTest.isRealMobile());
        lambdaTestOptions.put("console", com.shaft.properties.internal.Properties.lambdaTest.console());
        String geoLocation = com.shaft.properties.internal.Properties.lambdaTest.geoLocation();
        if (geoLocation != null && !Objects.equals(geoLocation, "")) {
            lambdaTestOptions.put("geoLocation", com.shaft.properties.internal.Properties.lambdaTest.geoLocation());
        }
        lambdaTestCapabilities.setCapability("lt:options", lambdaTestOptions);
        passAction(testData);
        return lambdaTestCapabilities;
    }

    private static HashMap<String, Object> setLambdaTestProperties(String username, String password, String deviceName, String osVersion, String appUrl) {
        com.shaft.properties.internal.Properties.platform.set().executionAddress(username + ":" + password + "@" + hubUrl);
        com.shaft.properties.internal.Properties.mobile.set().deviceName(deviceName);
        com.shaft.properties.internal.Properties.mobile.set().platformVersion(osVersion);
        com.shaft.properties.internal.Properties.mobile.set().app(appUrl);
        HashMap<String, Object> lambdaTestOptions = new HashMap<>();
        lambdaTestOptions.put("appiumVersion", com.shaft.properties.internal.Properties.lambdaTest.appiumVersion());
        lambdaTestOptions.put("acceptInsecureCerts", com.shaft.properties.internal.Properties.lambdaTest.acceptInsecureCerts());
        lambdaTestOptions.put("debug", com.shaft.properties.internal.Properties.lambdaTest.debug());
        lambdaTestOptions.put("networkLogs", com.shaft.properties.internal.Properties.lambdaTest.networkLogs());
        return lambdaTestOptions;
    }

    private static void passAction(String testData) {
        reportActionResult(Thread.currentThread().getStackTrace()[2].getMethodName(), testData, true);
    }

    private static void failAction(String testData, Throwable... rootCauseException) {
        String message = reportActionResult(Thread.currentThread().getStackTrace()[2].getMethodName(), testData, false, rootCauseException);
        FailureReporter.fail(LambdaTestHelper.class, message, rootCauseException[0]);
    }

    private static String
    reportActionResult(String actionName, String testData, Boolean passFailStatus, Throwable... rootCauseException) {
        actionName = actionName.substring(0, 1).toUpperCase() + actionName.substring(1);
        String message;
        if (Boolean.TRUE.equals(passFailStatus)) {
            message = "LambdaTest API action \"" + actionName + "\" completed.";
        } else {
            message = "LambdaTest API action \"" + actionName + "\" failed.";
        }
        if (testData != null && !testData.isEmpty()) {
            message = message + " Input: \"" + testData + "\".";
        }

        if (rootCauseException != null && rootCauseException.length >= 1) {
            List<List<Object>> attachments = new ArrayList<>();
            List<Object> actualValueAttachment = Arrays.asList("LambdaTest Action Exception - " + actionName, "Stacktrace", ReportManagerHelper.formatStackTraceToLogEntry(rootCauseException[0]));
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
