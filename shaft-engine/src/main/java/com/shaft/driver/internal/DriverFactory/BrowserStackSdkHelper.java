package com.shaft.driver.internal.DriverFactory;
import com.shaft.driver.internal.BrowserStackAppPlatform;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import org.yaml.snakeyaml.DumperOptions;
import org.yaml.snakeyaml.Yaml;

import java.io.File;
import java.io.FileWriter;
import java.io.IOException;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.*;
import java.util.regex.Pattern;

import org.json.JSONArray;

/**
 * Utility class for generating a {@code browserstack.yml} configuration file from SHAFT's
 * BrowserStack property system. This enables integration with the BrowserStack SDK, which
 * reads the YAML file at runtime to configure test execution on BrowserStack's cloud platform.
 *
 * <p>The generated file maps SHAFT's {@code browserStack.*} properties to the SDK's expected
 * YAML format, supporting desktop web, mobile web, and native mobile app scenarios.
 *
 * <p>Usage: Call {@link #generateBrowserStackYml()} before driver creation to produce a
 * {@code browserstack.yml} file in the project root directory. When the BrowserStack SDK
 * Java agent is active, it reads this file and intercepts WebDriver creation accordingly.
 *
 * @see <a href="https://www.browserstack.com/docs/automate/selenium/how-sdk-works">How BrowserStack SDK Works</a>
 * @see <a href="https://www.browserstack.com/docs/automate/selenium/sdk-params">SDK Configuration Parameters</a>
 */
public class BrowserStackSdkHelper {

    private BrowserStackSdkHelper() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Generates a {@code browserstack.yml} configuration file in the project root directory
     * by mapping SHAFT's BrowserStack properties to the SDK's expected YAML format.
     *
     * <p>If the {@code browserStack.customBrowserStackYmlPath} property is set to a non-empty
     * value, the specified file is copied to the project root as {@code browserstack.yml} and
     * SHAFT's property-to-YAML mapping is skipped entirely. This allows users to provide their
     * own SDK configuration file and override SHAFT's properties.
     *
     * <p>The generated file never contains credentials (#6826); the SDK reads them from
     * {@code BROWSERSTACK_USERNAME} / {@code BROWSERSTACK_ACCESS_KEY}. It includes platform configuration,
     * build/project naming, and optional settings like local testing, debugging, and
     * geo-location.
     *
     * @return the absolute path to the {@code browserstack.yml} file (generated or copied)
     * @throws IllegalStateException if the file cannot be written or the custom file is not found
     */
    public static String generateBrowserStackYml() {
        var customYmlPath = com.shaft.properties.internal.Properties.browserStack.customBrowserStackYmlPath();
        if (customYmlPath != null && !customYmlPath.isEmpty()) {
            return useCustomBrowserStackYml(customYmlPath);
        }
        ReportManager.logDiscrete("Generating BrowserStack SDK configuration from SHAFT properties.");
        var config = buildConfiguration();
        var yamlPath = writeYamlFile(config);
        ReportManager.logDiscrete("Generated BrowserStack SDK configuration: " + yamlPath);
        return yamlPath;
    }

    /**
     * Copies a user-provided {@code browserstack.yml} file to the project root directory,
     * overriding any SHAFT-generated configuration. The user's file is used as-is by the
     * BrowserStack SDK.
     *
     * @param customYmlPath the path to the custom YAML file (absolute or relative to project root)
     * @return the absolute path to the copied {@code browserstack.yml} file in the project root
     * @throws IllegalStateException if the custom file does not exist or cannot be copied
     */
    private static String useCustomBrowserStackYml(String customYmlPath) {
        var sourceFile = new File(customYmlPath);
        if (!sourceFile.isAbsolute()) {
            sourceFile = new File(System.getProperty("user.dir"), customYmlPath);
        }
        if (!sourceFile.exists()) {
            throw new IllegalStateException("Custom browserstack.yml not found at: " + sourceFile.getAbsolutePath());
        }

        var targetPath = System.getProperty("user.dir") + File.separator + "browserstack.yml";
        var targetFile = new File(targetPath);

        // If source is already at the target location, no copy needed
        if (sourceFile.getAbsolutePath().equals(targetFile.getAbsolutePath())) {
            ReportManager.logDiscrete("Using custom BrowserStack SDK configuration at project root: " + targetPath);
            return targetPath;
        }

        try {
            java.nio.file.Files.copy(sourceFile.toPath(), targetFile.toPath(),
                    java.nio.file.StandardCopyOption.REPLACE_EXISTING);
        } catch (IOException e) {
            throw new IllegalStateException("Could not copy custom BrowserStack SDK configuration from: "
                    + sourceFile.getAbsolutePath() + " to: " + targetPath, e);
        }

        ReportManager.logDiscrete("Using custom BrowserStack SDK configuration from: " + sourceFile.getAbsolutePath());
        return targetPath;
    }

    /**
     * Builds the complete SDK configuration map from SHAFT's BrowserStack properties.
     * The map structure follows the BrowserStack SDK YAML format with root-level
     * capabilities and platform-specific settings.
     *
     * @return an ordered map representing the {@code browserstack.yml} structure
     */
    static Map<String, Object> buildConfiguration() {
        var config = new LinkedHashMap<String, Object>();

        // Credentials are deliberately never written: this file lands in the project root where a plain
        // `git add -A` would stage them (#6826). The SDK reads BROWSERSTACK_USERNAME / BROWSERSTACK_ACCESS_KEY.

        // Platform configuration — multi-platform takes precedence over single-platform
        var platformsList = parsePlatformsList();
        if (platformsList != null && !platformsList.isEmpty()) {
            config.put("platforms", platformsList);
        } else {
            var platform = buildPlatformEntry();
            if (!platform.isEmpty()) {
                config.put("platforms", Collections.singletonList(platform));
            }
        }

        // Build and project naming
        config.put("buildName", resolveBuildName());
        config.put("projectName", resolveProjectName());
        config.put("buildIdentifier", "${BUILD_NUMBER}");

        // BrowserStack Automation flag
        config.put("browserstackAutomation", com.shaft.properties.internal.Properties.browserStack.browserstackAutomation());

        // Parallelization
        var parallels = com.shaft.properties.internal.Properties.browserStack.parallelsPerPlatform();
        if (parallels > 0) {
            config.put("parallelsPerPlatform", parallels);
        }

        // Local testing
        config.put("browserstackLocal", com.shaft.properties.internal.Properties.browserStack.local());

        // Debugging and logging
        config.put("debug", com.shaft.properties.internal.Properties.browserStack.debug());
        config.put("networkLogs", com.shaft.properties.internal.Properties.browserStack.networkLogs());

        // Session capabilities
        config.put("acceptInsecureCerts", com.shaft.properties.internal.Properties.browserStack.acceptInsecureCerts());

        // Selenium/Appium versions
        addIfNotEmpty(config, "seleniumVersion", com.shaft.properties.internal.Properties.browserStack.seleniumVersion());
        addIfNotEmpty(config, "appiumVersion", com.shaft.properties.internal.Properties.browserStack.appiumVersion());

        // Geo-location
        addIfNotEmpty(config, "geoLocation", com.shaft.properties.internal.Properties.browserStack.geoLocation());

        // App configuration for native mobile testing
        addAppConfiguration(config);

        // Any other SDK option (testObservability, accessibility, percy, testReporting, ...)
        addSdkPassThroughOptions(config, System.getProperties());

        return config;
    }

    /** Prefix for BrowserStack SDK options SHAFT passes through to {@code browserstack.yml} unchanged. */
    static final String SDK_OPTION_PREFIX = "browserStack.sdk.";
    private static final Set<String> CREDENTIAL_KEYS = Set.of("username", "accesskey");

    /**
     * Copies every {@code browserStack.sdk.<key>} property into the SDK configuration, so the full
     * BrowserStack SDK feature set is reachable without SHAFT re-implementing each option.
     * Dots in {@code <key>} nest maps ({@code browserStack.sdk.accessibilityOptions.wcagVersion}).
     * Values {@code true}/{@code false}, integers, and JSON objects/arrays are typed; anything else
     * stays a string. Pass-through values override generated ones. Credentials are refused
     * (the SDK reads them from the environment).
     *
     * @param config     the configuration map to extend
     * @param properties the property source, normally {@link System#getProperties()}
     */
    static void addSdkPassThroughOptions(Map<String, Object> config, Properties properties) {
        var keys = new TreeSet<String>();
        for (var name : properties.stringPropertyNames()) {
            if (name.startsWith(SDK_OPTION_PREFIX) && name.length() > SDK_OPTION_PREFIX.length()) {
                keys.add(name);
            }
        }
        for (var name : keys) {
            var path = name.substring(SDK_OPTION_PREFIX.length()).split("\\.");
            if (CREDENTIAL_KEYS.contains(path[0].toLowerCase(Locale.ROOT))) {
                ReportManager.logDiscrete("Ignoring BrowserStack SDK credential property " + name
                        + "; set BROWSERSTACK_USERNAME / BROWSERSTACK_ACCESS_KEY instead.");
                continue;
            }
            Map<String, Object> target = config;
            for (int index = 0; index < path.length - 1; index++) {
                var child = target.get(path[index]);
                if (!(child instanceof Map)) {
                    child = new LinkedHashMap<String, Object>();
                    target.put(path[index], child);
                }
                @SuppressWarnings("unchecked")
                var next = (Map<String, Object>) child;
                target = next;
            }
            target.put(path[path.length - 1], typedSdkValue(properties.getProperty(name)));
        }
    }

    private static Object typedSdkValue(String raw) {
        var value = raw.trim();
        if ("true".equalsIgnoreCase(value) || "false".equalsIgnoreCase(value)) {
            return Boolean.parseBoolean(value);
        }
        if (value.matches("-?\\d{1,9}")) {
            try {
                return Integer.parseInt(value);
            } catch (NumberFormatException ignored) {
                return raw;
            }
        }
        if (value.startsWith("{") || value.startsWith("[")) {
            try {
                return value.startsWith("{")
                        ? new org.json.JSONObject(value).toMap()
                        : new JSONArray(value).toList();
            } catch (org.json.JSONException ignored) {
                return raw;
            }
        }
        return raw;
    }

    /**
     * Parses the {@code browserStack.platformsList} property as a JSON array of platform entries.
     * Each entry in the array becomes a platform map in the BrowserStack SDK YAML configuration,
     * enabling parallel test execution across multiple devices or browsers.
     *
     * <p>Expected JSON format:
     * <pre>{@code
     * [
     *   {"deviceName": "Samsung Galaxy S22", "osVersion": "12.0", "platformName": "android"},
     *   {"deviceName": "Google Pixel 6", "osVersion": "12.0", "platformName": "android"}
     * ]
     * }</pre>
     *
     * @return a list of platform maps parsed from the JSON, or {@code null} if the property is empty
     *         or the JSON is invalid
     */
    private static List<Map<String, Object>> parsePlatformsList() {
        var platformsJson = com.shaft.properties.internal.Properties.browserStack.platformsList();
        if (platformsJson == null || platformsJson.trim().isEmpty()) {
            return null;
        }

        try {
            var jsonArray = new JSONArray(platformsJson.trim());
            var platforms = new ArrayList<Map<String, Object>>();
            for (int i = 0; i < jsonArray.length(); i++) {
                var jsonObj = jsonArray.getJSONObject(i);
                var platformMap = new LinkedHashMap<String, Object>();
                @SuppressWarnings("unchecked")
                Iterator<String> keys = jsonObj.keys();
                while (keys.hasNext()) {
                    var key = keys.next();
                    platformMap.put(key, jsonObj.get(key));
                }
                if (!platformMap.isEmpty()) {
                    platforms.add(platformMap);
                }
            }
            return platforms.isEmpty() ? null : platforms;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not parse browserStack.platformsList JSON: " + e.getMessage()
                    + ". Falling back to single-platform configuration.", Level.WARN);
            return null;
        }
    }

    /**
     * Builds a platform entry map based on the current execution scenario
     * (desktop web, mobile web, or native mobile app).
     *
     * @return a map representing a single platform entry for the SDK configuration
     */
    private static Map<String, Object> buildPlatformEntry() {
        var platform = new LinkedHashMap<String, Object>();

        if (isNativeAppExecution()) {
            // Native mobile app execution
            addIfNotEmpty(platform, "deviceName", com.shaft.properties.internal.Properties.browserStack.deviceName());
            addIfNotEmpty(platform, "osVersion", com.shaft.properties.internal.Properties.browserStack.platformVersion());
        } else if (DriverFactoryHelper.isMobileWebExecution()) {
            // Mobile web execution
            addIfNotEmpty(platform, "deviceName", com.shaft.properties.internal.Properties.browserStack.deviceName());
            addIfNotEmpty(platform, "osVersion", com.shaft.properties.internal.Properties.browserStack.osVersion());
            addIfNotEmpty(platform, "browserName", com.shaft.properties.internal.Properties.web.targetBrowserName());
        } else {
            // Desktop web execution
            var os = com.shaft.properties.internal.Properties.platform.targetPlatform();
            if (os != null && !os.isEmpty()) {
                if (os.toLowerCase().contains("mac")) {
                    platform.put("os", "OS X");
                } else if (os.toLowerCase().contains("windows")) {
                    platform.put("os", "Windows");
                } else {
                    platform.put("os", os);
                }
            }
            addIfNotEmpty(platform, "osVersion", com.shaft.properties.internal.Properties.browserStack.osVersion());
            addIfNotEmpty(platform, "browserName", com.shaft.properties.internal.Properties.web.targetBrowserName());
            addIfNotEmpty(platform, "browserVersion", com.shaft.properties.internal.Properties.browserStack.browserVersion());
        }

        return platform;
    }

    /**
     * Adds app-related configuration to the SDK config for native mobile app testing.
     * Supports pre-uploaded apps via URL and new app uploads via relative file path.
     *
     * @param config the configuration map to add app settings to
     */
    private static void addAppConfiguration(Map<String, Object> config) {
        var appUrl = com.shaft.properties.internal.Properties.browserStack.appUrl();
        var appRelativePath = com.shaft.properties.internal.Properties.browserStack.appRelativeFilePath();
        var customId = com.shaft.properties.internal.Properties.browserStack.customID();

        if (!appUrl.isEmpty()) {
            config.put("app", appUrl);
        } else if (!appRelativePath.isEmpty()) {
            // Local .apk/.aab/.ipa only. A bs:// id is classified in BrowserStackHelper before the
            // session starts, so writing this file does not call BrowserStack.
            BrowserStackAppPlatform.requireMatch(appRelativePath, com.shaft.properties.internal.Properties.platform.targetPlatform(), null);
            config.put("app", appRelativePath);
            if (!customId.isEmpty()) {
                config.put("appStoreConfiguration", Map.of("customId", customId));
            }
        }
    }

    /**
     * Resolves the build name from SHAFT properties. If no custom build name is configured,
     * generates one from the project directory name and current date.
     *
     * @return the resolved build name
     */
    static String resolveBuildName() {
        var customBuildName = com.shaft.properties.internal.Properties.browserStack.buildName();
        if (!customBuildName.isEmpty()) {
            return customBuildName;
        }
        var pathItems = System.getProperty("user.dir").split(Pattern.quote(File.separator));
        return pathItems[pathItems.length - 1] + "_" + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyyMMdd"));
    }

    /**
     * Resolves the project name from SHAFT properties. If no custom project name is configured,
     * uses the current test class name.
     *
     * @return the resolved project name
     */
    static String resolveProjectName() {
        var customProjectName = com.shaft.properties.internal.Properties.browserStack.projectName();
        if (!customProjectName.isEmpty()) {
            return customProjectName;
        }
        return ReportManagerHelper.getTestClassName();
    }

    /**
     * Determines whether the current execution scenario is a native mobile app test.
     *
     * @return {@code true} if an app URL or app file path is configured
     */
    private static boolean isNativeAppExecution() {
        return !com.shaft.properties.internal.Properties.browserStack.appUrl().isEmpty()
                || !com.shaft.properties.internal.Properties.browserStack.appRelativeFilePath().isEmpty();
    }

    /**
     * Adds a key-value pair to the map only if the value is non-null and non-empty.
     *
     * @param map   the map to add the entry to
     * @param key   the key
     * @param value the value to add if non-empty
     */
    private static void addIfNotEmpty(Map<String, Object> map, String key, String value) {
        if (value != null && !value.isEmpty()) {
            map.put(key, value);
        }
    }

    /**
     * Writes the configuration map to a {@code browserstack.yml} file in the project root
     * directory using SnakeYAML with block-style formatting.
     *
     * @param config the configuration map to write
     * @return the absolute path to the written file
     * @throws IllegalStateException if the file cannot be written
     */
    private static String writeYamlFile(Map<String, Object> config) {
        var dumperOptions = new DumperOptions();
        dumperOptions.setDefaultFlowStyle(DumperOptions.FlowStyle.BLOCK);
        dumperOptions.setPrettyFlow(true);
        dumperOptions.setIndent(2);
        dumperOptions.setIndicatorIndent(0);

        var yaml = new Yaml(dumperOptions);
        var filePath = System.getProperty("user.dir") + File.separator + "browserstack.yml";

        try (var writer = new FileWriter(filePath)) {
            yaml.dump(config, writer);
        } catch (IOException e) {
            throw new IllegalStateException("Failed to write browserstack.yml at: " + filePath, e);
        }

        return filePath;
    }
}
