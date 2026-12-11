package com.shaft.mcp;

import com.shaft.driver.SHAFT;
import com.shaft.listeners.TestNGListener;
import com.shaft.tools.io.internal.AllureManager;
import com.shaft.tools.io.internal.ProjectStructureManager;
import io.appium.java_client.AppiumBy;
import jakarta.annotation.PostConstruct;
import org.jspecify.annotations.Nullable;
import org.openqa.selenium.By;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

@Service
public class EngineService {
    private static final Logger logger = LoggerFactory.getLogger(EngineService.class);
    private static boolean engineInitialized = false;
    private final PlaywrightService playwrightService;

    /**
     * Creates the default engine service, wiring a default {@link PlaywrightService} for direct
     * Java callers and tests that construct this class without Spring.
     */
    public EngineService() {
        this(new PlaywrightService());
    }

    @Autowired
    EngineService(PlaywrightService playwrightService) {
        this.playwrightService = playwrightService;
    }

    /**
     * Returns the MCP session's currently active automation engine.
     *
     * @return the active engine; {@link ActiveEngine#NONE} when no session has been initialized
     */
    static ActiveEngine activeEngine() {
        return McpSessionRegistry.currentSession().activeEngine();
    }

    /**
     * Sets the MCP session's currently active automation engine. Called by {@code driver_initialize},
     * {@code driver_quit}, and the Playwright/mobile init and quit tools so engine-dispatching tools
     * (for example {@code element_click}) always route to whichever engine is really active.
     *
     * @param engine the new active engine; {@code null} normalizes to {@link ActiveEngine#NONE}
     */
    static void setActiveEngine(ActiveEngine engine) {
        McpSessionRegistry.currentSession().setActiveEngine(engine == null ? ActiveEngine.NONE : engine);
    }
    // Folder values keep the engine defaults' trailing slash: several engine call sites join
    // folder + file by concatenation, and a missing slash wrote files like
    // "allure-resultsenvironment.xml" into every consumer project root.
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

    /**
     * Called by Spring after this bean is constructed.
     * Applies remote WebDriver configuration from the {@code REMOTE_DRIVER_ADDRESS}
     * environment variable so that ALL WebDriver instances — including those created
     * directly by tests without going through {@link #initializeDriver} — connect to
     * the remote Selenium Server rather than trying to launch a local browser.
     */
    @PostConstruct
    void configureRemoteExecution() {
        // Set default ReportPortal property to prevent NPE in shaft-engine
        if (System.getProperty("rp.enable") == null) {
            System.setProperty("rp.enable", "false");
        }
        configureRuntimePaths();

        // Configure remote WebDriver if REMOTE_DRIVER_ADDRESS environment variable is set.
        // SHAFT Engine uses a single "executionAddress" property:
        //   - "local"          → launch a browser on this machine
        //   - "<selenium URL>" → connect to an existing Selenium/Grid server
        // Setting REMOTE_DRIVER_ADDRESS to a Selenium Grid URL (e.g.
        // http://localhost:4444/wd/hub) makes SHAFT Engine connect remotely.
        // The env var is only applied when the system property is not already set,
        // so an explicit -DexecutionAddress=... JVM flag always takes precedence.
        String remoteDriverAddress = System.getenv("REMOTE_DRIVER_ADDRESS");
        if (remoteDriverAddress != null && !remoteDriverAddress.isEmpty()
                && System.getProperty("executionAddress") == null) {
            System.setProperty("executionAddress", remoteDriverAddress);
            logger.info("Remote WebDriver configured (address redacted for security)");
        }
    }

    /**
     * Retrieves the current WebDriver instance.
     *
     * @return The current WebDriver instance.
     * @throws IllegalStateException if no active browser session is found.
     */
    static SHAFT.GUI.WebDriver getDriver() {
        SHAFT.GUI.WebDriver current = McpSessionRegistry.currentSession().webDriver();
        if (current == null) {
            SHAFT.GUI.WebDriver captureDriver = activeCaptureDriver();
            if (captureDriver != null) {
                return captureDriver;
            }
            logger.error("No active browser session found. Please initialize a browser session first.");
            throw new IllegalStateException("No active browser session. Start one with driver_initialize, "
                    + "or start a capture session (capture_start) whose recorded browser these "
                    + "element tools can drive directly.");
        }
        return current;
    }

    /**
     * Bridge to the active SHAFT Capture session's browser, registered by {@link CaptureService}.
     * With it, element tools drive the recorded browser when no driver_initialize session exists —
     * the agent-performed codegen flow (capture_start, perform actions, capture_stop, generate)
     * documented in the tool guidance (issue #3429).
     */
    private static volatile java.util.function.@Nullable Supplier<SHAFT.GUI.WebDriver> captureDriverBridge;

    static void registerCaptureDriverBridge(java.util.function.@Nullable Supplier<SHAFT.GUI.WebDriver> bridge) {
        captureDriverBridge = bridge;
    }

    private static SHAFT.GUI.@Nullable WebDriver activeCaptureDriver() {
        java.util.function.Supplier<SHAFT.GUI.WebDriver> bridge = captureDriverBridge;
        if (bridge == null) {
            return null;
        }
        try {
            return bridge.get();
        } catch (RuntimeException unavailable) {
            return null;
        }
    }

    /**
     * Bridge to {@link MobileService}'s native/web-emulation initializers, registered by
     * {@link MobileService} itself. {@code driver_initialize} routes {@code engine=MOBILE_NATIVE}/
     * {@code MOBILE_WEB} requests through this static functional bridge -- mirroring
     * {@link #captureDriverBridge} -- instead of holding a direct {@link MobileService} field, since
     * {@link MobileService} already depends on {@link EngineService} and a direct field would form a
     * constructor-injection cycle (design doc amendment A9).
     */
    private static volatile java.util.function.@Nullable BiConsumer<ActiveEngine, McpMobileInitOptions> mobileInitBridge;

    static void registerMobileInitBridge(java.util.function.@Nullable BiConsumer<ActiveEngine, McpMobileInitOptions> bridge) {
        mobileInitBridge = bridge;
    }

    /**
     * Finds a web element using the specified locator strategy and value.
     *
     * @param locatorStrategy The strategy to locate the element (e.g., ID, XPATH, CSSSELECTOR).
     * @param locatorValue    The value used with the locator strategy to find the element.
     * @return The located web element.
     */
    static By getLocator(locatorStrategy locatorStrategy, String locatorValue) {
        return switch (locatorStrategy) {
            case ID -> By.id(locatorValue);
            case CSSSELECTOR, CSS, SELECTOR -> By.cssSelector(locatorValue);
            case XPATH -> By.xpath(locatorValue);
            case NAME -> SHAFT.GUI.Locator.hasAnyTagName().hasAttribute("name", locatorValue).build();
            case TAGNAME -> SHAFT.GUI.Locator.hasTagName(locatorValue).build();
            case CLASSNAME -> SHAFT.GUI.Locator.hasAnyTagName().hasAttribute("class", locatorValue).build();
            case ACCESSIBILITY_ID -> AppiumBy.accessibilityId(locatorValue);
            case ANDROID_UIAUTOMATOR -> AppiumBy.androidUIAutomator(locatorValue);
            case IOS_PREDICATE -> AppiumBy.iOSNsPredicateString(locatorValue);
            case IOS_CLASS_CHAIN -> AppiumBy.iOSClassChain(locatorValue);
            case SHAFT_LOCATOR -> ShaftLocatorChain.build(locatorValue);
        };
    }

    /**
     * Initializes the WebDriver for the specified browser type, or another engine session when
     * {@code engine} selects one.
     *
     * @param targetBrowser The type of browser to initialize (e.g., CHROME, FIREFOX).
     * @param engine which engine to start; blank/omitted defaults to {@link ActiveEngine#WEB}.
     *               {@link ActiveEngine#PLAYWRIGHT} starts a SHAFT Playwright session instead of a
     *               WebDriver session. {@link ActiveEngine#MOBILE_NATIVE}/{@link ActiveEngine#MOBILE_WEB}
     *               start an Appium native or Chrome/Edge mobile-emulation session using
     *               {@code mobileOptions} (design doc amendment A9).
     * @param mobileOptions optional nested request carrying the union of the former
     *                      {@code mobile_initialize_native}/{@code mobile_initialize_web_emulation}
     *                      parameters; only read when {@code engine} is a mobile engine; unset fields
     *                      resolve from {@code SHAFT.Properties} exactly as those tools did
     */
    @SuppressWarnings("PMD.ExcessiveParameterList") // MCP @Tool parameters define the flat JSON tool schema.
    @Tool(name = "driver_initialize", description = "launches a web, Playwright, mobile, or desktop session with explicit headless/headed and multi-session support")
    public void initializeDriver(
            @ToolParam(required = false, description = "browser to launch on the WEB engine; blank/omitted "
                    + "defers to the configured targetBrowserName property (default chrome); PLAYWRIGHT/MOBILE "
                    + "engines resolve their own default independently")
            @Nullable BrowserType targetBrowser,
            @ToolParam(required = false) @Nullable ActiveEngine engine,
            @ToolParam(required = false) @Nullable McpMobileInitOptions mobileOptions,
            @ToolParam(required = false, description = "explicit headless mode; defaults to configured headlessExecution property") @Nullable Boolean headless,
            @ToolParam(required = false, description = "optional viewport dimensions such as 1440x900") @Nullable String viewport,
            @ToolParam(required = false, description = "optional CSS color scheme preference (light or dark)") @Nullable String colorScheme,
            @ToolParam(required = false, description = "optional locale tag such as en-US") @Nullable String locale,
            @ToolParam(required = false, description = "optional timezone ID such as UTC") @Nullable String timezoneId,
            @ToolParam(required = false, description = "enable W3C BiDi when supported (default true)") @Nullable Boolean bidi,
            @ToolParam(required = false, description = "record video frames for this session (default false)") @Nullable Boolean recordVideo,
            @ToolParam(required = false, description = "named session ID (defaults to 'default')") @Nullable String sessionId) {
        McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            boolean resolvedHeadless = headless != null ? headless : SHAFT.Properties.web.headlessExecution();
            configureSessionDefaults(session, targetBrowser, resolvedHeadless, viewport, colorScheme, locale, timezoneId, bidi, recordVideo);
            dispatchInitialize(session, targetBrowser, engine, mobileOptions, headless, resolvedHeadless, recordVideo);
        });
    }

    private static void configureSessionDefaults(
            McpSessionContext session, @Nullable BrowserType targetBrowser, boolean resolvedHeadless,
            @Nullable String viewport, @Nullable String colorScheme, @Nullable String locale, @Nullable String timezoneId,
            @Nullable Boolean bidi, @Nullable Boolean recordVideo) {
        session.setExecutionMode(resolvedHeadless ? ExecutionMode.HEADLESS : ExecutionMode.HEADED);
        session.setBrowserType(targetBrowser);
        session.setViewport(viewport);
        session.setColorScheme(colorScheme);
        session.setLocale(locale);
        session.setTimezoneId(timezoneId);
        if (bidi != null) {
            session.setBidiEnabled(bidi);
        }
        if (recordVideo != null) {
            session.setRecordVideo(recordVideo);
        }
    }

    private void dispatchInitialize(
            McpSessionContext session, @Nullable BrowserType targetBrowser, @Nullable ActiveEngine engine,
            @Nullable McpMobileInitOptions mobileOptions, @Nullable Boolean headless, boolean resolvedHeadless, @Nullable Boolean recordVideo) {
        ActiveEngine resolvedEngine = engine == null ? ActiveEngine.WEB : engine;
        if (resolvedEngine == ActiveEngine.MOBILE_NATIVE || resolvedEngine == ActiveEngine.MOBILE_WEB) {
            launchMobileSession(resolvedEngine, mobileOptions, headless);
            return;
        }
        if (resolvedEngine == ActiveEngine.PLAYWRIGHT) {
            playwrightService.initialize(targetBrowser == null ? null : targetBrowser.name(), resolvedHeadless);
            return;
        }
        if (resolvedEngine == ActiveEngine.DESKTOP) {
            ensureEngineInitialized();
            session.setActiveDesktopBackend(System.getProperty("os.name", "desktop"));
            setActiveEngine(ActiveEngine.DESKTOP);
            logger.info("Desktop session prepared (headless: {}, sessionId: {})", resolvedHeadless, session.sessionId);
            return;
        }
        launchWebSession(session, targetBrowser, resolvedHeadless, recordVideo);
    }

    private void launchMobileSession(ActiveEngine resolvedEngine, @Nullable McpMobileInitOptions mobileOptions, @Nullable Boolean headless) {
        java.util.function.BiConsumer<ActiveEngine, McpMobileInitOptions> bridge = mobileInitBridge;
        if (bridge == null) {
            throw new IllegalStateException("driver_initialize cannot start a mobile session: no MobileService "
                    + "bridge is registered (this indicates the shaft-mcp Spring context did not construct a "
                    + "MobileService bean).");
        }
        McpMobileInitOptions effective = mobileOptions == null ? McpMobileInitOptions.EMPTY : mobileOptions;
        if (headless != null && effective.headless() == null) {
            effective = new McpMobileInitOptions(
                    effective.targetUrl(), effective.browser(), effective.deviceName(),
                    effective.width(), effective.height(), effective.pixelRatio(),
                    effective.userAgent(), headless, effective.platformName(),
                    effective.appiumServerUrl(), effective.automationName(),
                    effective.platformVersion(), effective.udid(), effective.app(),
                    effective.appPackage(), effective.appActivity(), effective.bundleId());
        }
        bridge.accept(resolvedEngine, effective);
    }

    private void launchWebSession(
            McpSessionContext session, @Nullable BrowserType targetBrowser, boolean resolvedHeadless, @Nullable Boolean recordVideo) {
        SHAFT.Properties.web.set().headlessExecution(resolvedHeadless);
        if (recordVideo != null) {
            SHAFT.Properties.flags.set().disableCache(false);
        }
        try {
            initializeConfiguredDriver(resolveBrowserName(targetBrowser), ActiveEngine.WEB);
            applyOptionalViewport(session);
        } catch (Exception e) {
            logger.error("Failed to initialize driver for browser: {}", targetBrowser, e);
            throw new IllegalStateException("Failed to initialize WebDriver: " + e.getMessage(), e);
        }
    }

    /**
     * Java-caller convenience overload matching the 3-argument signature.
     */
    public void initializeDriver(@Nullable BrowserType targetBrowser, @Nullable ActiveEngine engine, @Nullable McpMobileInitOptions mobileOptions) {
        initializeDriver(targetBrowser, engine, mobileOptions, null, null, null, null, null, null, null, null);
    }

    private static void applyOptionalViewport(McpSessionContext session) {
        String viewport = session.viewport();
        if (viewport == null || viewport.isBlank() || !viewport.contains("x")) {
            return;
        }
        String[] parts = viewport.toLowerCase(java.util.Locale.ROOT).split("x", 2);
        try {
            int width = Integer.parseInt(parts[0].trim());
            int height = Integer.parseInt(parts[1].trim());
            SHAFT.GUI.WebDriver active = session.webDriver();
            if (active != null && width > 0 && height > 0) {
                active.browser().setWindowSize(width, height);
            }
        } catch (RuntimeException ignored) {
            // Best-effort viewport sizing; keep initialization resilient.
        }
    }

    /**
     * Resolves the WEB-engine browser name to launch. An explicit {@code targetBrowser} always wins
     * and is written into {@code SHAFT.Properties.web}'s {@code targetBrowserName} so downstream
     * engine bootstrap reads the same value; an omitted (null) {@code targetBrowser} defers entirely
     * to the already-configured {@code targetBrowserName} property (design doc Decision 3: optional
     * only because a deterministic default -- {@code @DefaultValue("chrome")} -- exists) instead of
     * overwriting it.
     *
     * @param targetBrowser the requested browser, or {@code null} to use the configured default
     * @return the browser name to launch
     */
    static String resolveBrowserName(@Nullable BrowserType targetBrowser) {
        if (targetBrowser == null) {
            return SHAFT.Properties.web.targetBrowserName();
        }
        SHAFT.Properties.web.set().targetBrowserName(targetBrowser.name());
        return targetBrowser.name();
    }

    /**
     * Java-caller convenience overload defaulting {@code engine} to {@link ActiveEngine#WEB}; not
     * an MCP tool.
     *
     * @param targetBrowser The type of browser to initialize (e.g., CHROME, FIREFOX).
     */
    public void initializeDriver(@Nullable BrowserType targetBrowser) {
        initializeDriver(targetBrowser, null, null);
    }

    void initializeConfiguredDriver(String sessionName) {
        initializeConfiguredDriver(sessionName, ActiveEngine.WEB);
    }

    void initializeConfiguredDriver(String sessionName, ActiveEngine engine) {
        ensureEngineInitialized();
        McpSessionContext session = McpSessionRegistry.currentSession();
        session.setWebDriver(new SHAFT.GUI.WebDriver());
        setActiveEngine(engine);
        logger.info("Driver initialized successfully: {} (session: {})", sessionName, session.sessionId);
    }

    static void ensureEngineInitialized() {
        // Initialize engine setup only once to avoid repeated initialization warnings
        if (!engineInitialized) {
            logger.info("Initializing SHAFT Engine for AI Agent mode...");
            configureRuntimePaths();
            TestNGListener.engineSetup(ProjectStructureManager.RunType.AI_AGENT);
            engineInitialized = true;
        }
    }

    static Path configureRuntimePaths() {
        return configureRuntimePaths(McpRuntimePaths.currentRoot());
    }

    static Path configureRuntimePaths(Path runtimeRoot) {
        Path root = runtimeRoot.toAbsolutePath().normalize();
        createDirectory(root.toString(), "MCP runtime root");
        System.setProperty("user.dir", root.toString());
        setPathProperty("aiAgentWorkspaceRoot", root, root.toString());
        for (String[] pathProperty : MCP_PATH_PROPERTIES) {
            setPathProperty(pathProperty[0], root, pathProperty[1]);
        }
        for (String[] pathProperty : MCP_PATH_PROPERTIES) {
            createDirectory(System.getProperty(pathProperty[0]), pathProperty[0]);
        }
        return root;
    }

    private static void setPathProperty(String key, Path root, String defaultValue) {
        String configured = System.getProperty(key);
        String value = configured == null || configured.isBlank()
                ? defaultValue
                : configured;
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

    /**
     * Quits whichever engine session is currently active (web, mobile, or Playwright), closing all
     * associated browser windows.
     */
    @Tool(name = "driver_quit", description = "closes whichever engine session (web, mobile, playwright, or desktop) is currently active")
    public void quitDriver() {
        McpSessionRegistry.runInScope(null, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            if (session.activeEngine() == ActiveEngine.PLAYWRIGHT) {
                playwrightService.quit();
                return;
            }
            if (session.activeEngine() == ActiveEngine.DESKTOP) {
                session.stopXvfb();
                setActiveEngine(ActiveEngine.NONE);
                return;
            }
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
        });
    }

    /** Switches the active web or Playwright session between HEADED and HEADLESS while preserving URL and storage state. */
    @Tool(name = "driver_switch_display_mode", description = "switches the active web or Playwright session between HEADED and HEADLESS while preserving URL and storage state")
    public java.util.Map<String, Object> switchDisplayMode(
            ExecutionMode executionMode,
            @ToolParam(required = false, description = "optional named session ID") @Nullable String sessionId) {
        if (executionMode == null) {
            throw new IllegalArgumentException("executionMode must be HEADED or HEADLESS.");
        }
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            boolean targetHeadless = executionMode == ExecutionMode.HEADLESS;
            ActiveEngine currentEngine = session.activeEngine();
            ExecutionMode previousMode = session.executionMode();
            String preservedUrl = "";
            String storageStatePath = "";
            try {
                SHAFT.GUI.Playwright pw = session.playwrightDriver();
                SHAFT.GUI.WebDriver wd = session.webDriver();
                if (currentEngine == ActiveEngine.PLAYWRIGHT && pw != null) {
                    preservedUrl = pw.browser().getCurrentURL();
                    Path tmp = Files.createTempFile("shaft-mcp-state-", ".json");
                    tmp.toFile().deleteOnExit();
                    pw.browser().storage().state().save(tmp.toString());
                    storageStatePath = tmp.toString();
                    BrowserType browserType = session.browserType();
                    playwrightService.initialize(browserType == null ? null : browserType.name(), targetHeadless);
                    SHAFT.GUI.Playwright restartedPw = session.playwrightDriver();
                    if (restartedPw != null && Files.isRegularFile(tmp)) {
                        restartedPw.browser().storage().state().load(tmp.toString());
                        Files.deleteIfExists(tmp);
                    }
                    if (restartedPw != null && !preservedUrl.isBlank() && !"about:blank".equals(preservedUrl)) {
                        restartedPw.browser().navigateToURL(preservedUrl);
                    }
                } else if (currentEngine == ActiveEngine.WEB && wd != null) {
                    preservedUrl = wd.browser().getCurrentURL();
                    Path tmp = Files.createTempFile("shaft-mcp-web-state-", ".json");
                    tmp.toFile().deleteOnExit();
                    try {
                        wd.browser().storage().state().save(tmp.toString());
                        storageStatePath = tmp.toString();
                    } catch (RuntimeException ignored) {
                        // Storage state export may be empty/unavailable on blank pages.
                    }
                    BrowserType browserType = session.browserType();
                    quitDriver();
                    SHAFT.Properties.web.set().headlessExecution(targetHeadless);
                    initializeConfiguredDriver(resolveBrowserName(browserType), ActiveEngine.WEB);
                    applyOptionalViewport(session);
                    SHAFT.GUI.WebDriver restartedWd = session.webDriver();
                    if (restartedWd != null && !storageStatePath.isBlank() && Files.isRegularFile(Path.of(storageStatePath))) {
                        try {
                            restartedWd.browser().storage().state().load(storageStatePath);
                        } catch (RuntimeException ignored) {
                            // Best-effort state restore.
                        }
                        Files.deleteIfExists(Path.of(storageStatePath));
                    }
                    if (restartedWd != null && !preservedUrl.isBlank() && !"about:blank".equals(preservedUrl)) {
                        restartedWd.browser().navigateToURL(preservedUrl);
                    }
                } else {
                    SHAFT.Properties.web.set().headlessExecution(targetHeadless);
                }
            } catch (IOException ioEx) {
                throw new IllegalStateException("Failed to preserve storage state while switching display mode", ioEx);
            }
            session.setExecutionMode(executionMode);
            return java.util.Map.of(
                    "sessionId", session.sessionId,
                    "activeEngine", session.activeEngine().name(),
                    "previousMode", previousMode.name(),
                    "executionMode", session.executionMode().name(),
                    "preservedUrl", preservedUrl);
        });
    }

    /** Lists, creates, selects, closes, or prunes concurrent named MCP automation sessions. */
    @Tool(name = "driver_session_manage", description = "lists, creates, inspects, closes, or prunes concurrent named MCP automation sessions")
    public java.util.Map<String, Object> manageSessions(
            String action,
            @ToolParam(required = false, description = "target session ID") String sessionId,
            @ToolParam(required = false, description = "idle TTL in seconds for newly created/updated session") Integer idleTtlSeconds) {
        String normalizedAction = action == null ? "list" : action.trim().toLowerCase(java.util.Locale.ROOT);
        return switch (normalizedAction) {
            case "list", "status" -> java.util.Map.of(
                    "activeSessionId", McpSessionRegistry.currentSessionId(),
                    "sessions", McpSessionRegistry.listSessions());
            case "create" -> summarizeManagedSession(McpSessionRegistry.session(sessionId), idleTtlSeconds, false);
            case "select", "use" -> summarizeManagedSession(McpSessionRegistry.selectSession(sessionId), idleTtlSeconds, true);
            case "close", "stop" -> java.util.Map.of(
                    "sessionId", sessionId == null ? McpSessionRegistry.DEFAULT_SESSION_ID : sessionId,
                    "closed", McpSessionRegistry.closeSession(sessionId));
            case "prune" -> java.util.Map.of(
                    "prunedCount", McpSessionRegistry.pruneExpired(),
                    "sessions", McpSessionRegistry.listSessions());
            default -> throw new IllegalArgumentException(
                    "Unsupported driver_session_manage action: " + action + ". Use list, create, select, close, or prune.");
        };
    }

    private static java.util.Map<String, Object> summarizeManagedSession(
            McpSessionContext ctx, Integer idleTtlSeconds, boolean selected) {
        if (idleTtlSeconds != null && idleTtlSeconds > 0) {
            ctx.setIdleTtl(java.time.Duration.ofSeconds(idleTtlSeconds));
        }
        java.util.Map<String, Object> result = new java.util.LinkedHashMap<>();
        if (selected) {
            result.put("selected", true);
        }
        result.put("sessionId", ctx.sessionId);
        result.put("activeEngine", ctx.activeEngine().name());
        result.put("executionMode", ctx.executionMode().name());
        result.put("idleTtlSeconds", ctx.idleTtl().toSeconds());
        return result;
    }

    /** Searches registered SHAFT MCP tools by keyword or surface. */
    @Tool(name = "tools_search", description = "searches SHAFT MCP tools by keyword or surface (web, mobile, api, db, desktop, cli, triage, authoring)")
    public java.util.Map<String, Object> searchTools(
            @ToolParam(required = false, description = "search substring matched against tool name and description") String query,
            @ToolParam(required = false, description = "optional surface filter: web, mobile, api, db, desktop, cli, capture, doctor, healer, authoring") String surface,
            @ToolParam(required = false, description = "maximum results to return (default 20)") Integer limit) {
        return McpToolCatalogSearch.search(query, surface, limit == null ? 20 : limit);
    }

    /**
     * Generate a test report for the current session.
     * This method compiles and generates a detailed test report based on the actions performed during the session.
     * It utilizes SHAFT's reporting capabilities to create a comprehensive report that includes
     * information such as test steps, outcomes, screenshots, and logs.
     * The generated report is saved in a predefined location for easy access and review.
     * This method should be called at the end of the test session to ensure all actions are documented.
     */
    @Tool(name = "generate_test_report", description = "generates a test report for the current session")
    public void generateTestReport() {
        try {
            AllureManager.openAllureReportAfterExecution();
            logger.info("Test report generated successfully.");
        } catch (Exception e) {
            logger.error("Failed to generate test report.", e);
            throw e;
        }
    }

    /**
     * Get the source code of the current page.
     * This is a support method for the AI agent to better explore the page.
     * @return The HTML source code of the current page as a string.
     */
    public String getPageSource() {
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            String pageSource = driver.browser().getPageSource();
            logger.info("Retrieved page source for direct Java caller (content redacted from logs).");
            return pageSource;
        } catch (Exception e) {
            logger.error("Failed to retrieve page source.", e);
            throw e;
        }
    }
}
