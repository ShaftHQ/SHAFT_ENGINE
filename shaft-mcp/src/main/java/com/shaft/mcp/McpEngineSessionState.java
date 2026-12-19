package com.shaft.mcp;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.DriverContract;
import com.shaft.gui.driver.ElementActionsContract;
import com.shaft.gui.driver.LocatorChainFacade;
import com.shaft.listeners.TestNGListener;
import io.appium.java_client.AppiumBy;
import org.jspecify.annotations.Nullable;
import org.openqa.selenium.By;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.EnumMap;
import java.util.Map;
import java.util.function.Function;
import java.util.function.Supplier;

/**
 * Shared MCP session state and driver/locator lifecycle extracted from {@link EngineService}
 * so sibling services ({@link PlaywrightService}, {@link MobileService}, {@link BrowserService},
 * {@link ElementService}, {@link CaptureService}, {@link PlannerService}) do not form a cycle
 * through {@link EngineService}.
 */
class McpEngineSessionState {
    private static final Logger logger = LoggerFactory.getLogger(McpEngineSessionState.class);
    private static final McpEngineSessionState SHARED = new McpEngineSessionState();
    private static final String[][] MCP_PATH_PROPERTIES = {
            {"allureResultsFolderPath", "allure-results/"},
            {"propertiesFolderPath", "src/main/resources/properties/"},
            {"downloadsFolderPath", "target/downloadedFiles"},
            {"video.folder", "allure-results/videos"},
            {"servicesFolderPath", "target/generated-test-services/META-INF/services/"},
            {"dynamicObjectRepositoryPath", "src/main/resources/dynamicObjectRepository/"},
            {"testDataFolderPath", "src/test/resources/testDataFiles/"},
            {"extentReportsFolderPath", "extent-reports/"},
            {"executionSummaryReportFolderPath", "execution-summary/"},
            {"PerformanceReportFolderPath", "performanceReport/"}
    };
    private static final Map<locatorStrategy, Function<String, By>> LOCATOR_FACTORIES = buildLocatorFactories();

    private static volatile boolean engineInitialized = false;
    private static volatile @Nullable Supplier<SHAFT.GUI.WebDriver> captureDriverSupplier;

    static McpEngineSessionState shared() {
        return SHARED;
    }

    private static Map<locatorStrategy, Function<String, By>> buildLocatorFactories() {
        EnumMap<locatorStrategy, Function<String, By>> map = new EnumMap<>(locatorStrategy.class);
        map.put(locatorStrategy.ID, By::id);
        map.put(locatorStrategy.CSSSELECTOR, By::cssSelector);
        map.put(locatorStrategy.CSS, By::cssSelector);
        map.put(locatorStrategy.SELECTOR, By::cssSelector);
        map.put(locatorStrategy.XPATH, By::xpath);
        map.put(locatorStrategy.NAME, value -> LocatorChainFacade.build(
                java.util.List.of(java.util.List.of("hasAnyTagName"), java.util.List.of("hasAttribute", "name", value))));
        map.put(locatorStrategy.TAGNAME, value -> LocatorChainFacade.build(
                java.util.List.of(java.util.List.of("hasTagName", value))));
        map.put(locatorStrategy.CLASSNAME, value -> LocatorChainFacade.build(
                java.util.List.of(java.util.List.of("hasAnyTagName"), java.util.List.of("hasAttribute", "class", value))));
        map.put(locatorStrategy.ACCESSIBILITY_ID, AppiumBy::accessibilityId);
        map.put(locatorStrategy.ANDROID_UIAUTOMATOR, AppiumBy::androidUIAutomator);
        map.put(locatorStrategy.IOS_PREDICATE, AppiumBy::iOSNsPredicateString);
        map.put(locatorStrategy.IOS_CLASS_CHAIN, AppiumBy::iOSClassChain);
        map.put(locatorStrategy.SHAFT_LOCATOR, ShaftLocatorChain::build);
        return Map.copyOf(map);
    }

    static ActiveEngine activeEngine() {
        return McpSessionRegistry.currentSession().activeEngine();
    }

    static void setActiveEngine(@Nullable ActiveEngine engine) {
        McpSessionRegistry.currentSession().setActiveEngine(engine == null ? ActiveEngine.NONE : engine);
    }

    static void registerCaptureDriverSupplier(@Nullable Supplier<SHAFT.GUI.WebDriver> supplier) {
        captureDriverSupplier = supplier;
    }

    static SHAFT.GUI.WebDriver getDriver() {
        SHAFT.GUI.WebDriver current = McpSessionRegistry.currentSession().webDriver();
        if (current != null) {
            return current;
        }
        SHAFT.GUI.WebDriver captureDriver = activeCaptureDriver();
        if (captureDriver != null) {
            return captureDriver;
        }
        logger.error("No active browser session found. Please initialize a browser session first.");
        throw new IllegalStateException("No active browser session. Start one with driver_initialize, "
                + "or start a capture session (capture_start) whose recorded browser these "
                + "element tools can drive directly.");
    }

    static DriverContract driverContract() {
        return getDriver();
    }

    static ElementActionsContract elementActions() {
        return driverContract().element();
    }

    private static SHAFT.GUI.@Nullable WebDriver activeCaptureDriver() {
        Supplier<SHAFT.GUI.WebDriver> supplier = captureDriverSupplier;
        if (supplier == null) {
            return null;
        }
        try {
            return supplier.get();
        } catch (RuntimeException unavailable) {
            return null;
        }
    }

    static By getLocator(locatorStrategy strategy, String value) {
        Function<String, By> factory = LOCATOR_FACTORIES.get(strategy);
        if (factory == null) {
            throw new IllegalArgumentException("Unsupported locator strategy: " + strategy);
        }
        return factory.apply(value);
    }

    static void ensureEngineInitialized() {
        if (!engineInitialized) {
            logger.info("Initializing SHAFT Engine for AI Agent mode...");
            configureRuntimePaths();
            TestNGListener.engineSetupAiAgent();
            engineInitialized = true;
        }
    }

    static Path configureRuntimePaths() {
        Path workspaceRoot = McpRuntimePaths.currentRoot();
        Path artifactRoot = McpRuntimePaths.resolveArtifactRoot(workspaceRoot);
        return configureRuntimePaths(workspaceRoot, artifactRoot);
    }

    static Path configureRuntimePaths(Path runtimeRoot) {
        return configureRuntimePaths(runtimeRoot, runtimeRoot);
    }

    static Path configureRuntimePaths(Path workspaceRoot, Path artifactRoot) {
        Path artifacts = artifactRoot.toAbsolutePath().normalize();
        createDirectory(artifacts.toString(), "MCP runtime root");
        System.setProperty("user.dir", artifacts.toString());
        // PropertiesHelper.resolveAiAgentPath resolves relative properties/temp dirs against
        // aiAgentWorkspaceRoot, so keep it on artifacts to avoid writing into non-project roots.
        setPathProperty("aiAgentWorkspaceRoot", artifacts, artifacts.toString());
        for (String[] pathProperty : MCP_PATH_PROPERTIES) {
            setPathProperty(pathProperty[0], artifacts, pathProperty[1]);
        }
        for (String[] pathProperty : MCP_PATH_PROPERTIES) {
            createDirectory(System.getProperty(pathProperty[0]), pathProperty[0]);
        }
        return artifacts;
    }

    private static void setPathProperty(String key, Path root, String defaultValue) {
        String configured = System.getProperty(key);
        String value = configured == null || configured.isBlank() ? defaultValue : configured;
        Path path = Path.of(value);
        if (!path.isAbsolute()) {
            path = root.resolve(path).normalize();
        }
        System.setProperty(key, path.toString());
    }

    private static void createDirectory(String configuredPath, String propertyKey) {
        try {
            Files.createDirectories(Path.of(configuredPath));
        } catch (IOException exception) {
            throw new IllegalStateException(
                    "Could not create MCP runtime directory for " + propertyKey + ": " + configuredPath,
                    exception);
        }
    }

    void initializeConfiguredDriver(String sessionName, ActiveEngine engine) {
        ensureEngineInitialized();
        McpSessionContext session = McpSessionRegistry.currentSession();
        session.setWebDriver(new SHAFT.GUI.WebDriver());
        setActiveEngine(engine);
        logger.info("Driver initialized successfully: {} (session: {})", sessionName, session.sessionId);
    }

    void quitWebDriver() {
        McpSessionContext session = McpSessionRegistry.currentSession();
        try {
            logger.info("Active driver will be closed for session {}", session.sessionId);
            SHAFT.GUI.WebDriver current = session.webDriver();
            if (current == null) {
                setActiveEngine(ActiveEngine.NONE);
                return;
            }
            current.quit();
            session.setWebDriver(null);
        } catch (Exception e) {
            logger.error("Failed to close driver.", e);
            throw e;
        } finally {
            setActiveEngine(ActiveEngine.NONE);
        }
    }
}
