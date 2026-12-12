package com.shaft.mcp;

import com.deque.html.axecore.results.CheckedNode;
import com.deque.html.axecore.results.Rule;
import com.shaft.capture.generate.LocatorPolicy;
import com.shaft.capture.generate.LocatorRanker;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.EventContext;
import com.shaft.capture.model.LocatorCandidate;
import com.shaft.capture.model.PageContext;
import com.shaft.capture.network.CaptureNetworkRecorder;
import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.BrowserActionsContract;
import com.shaft.gui.internal.locator.Role;
import com.shaft.tools.io.internal.BrowserObservabilityRecorder;
import com.shaft.validation.accessibility.AccessibilityHelper;
import org.jspecify.annotations.Nullable;
import org.jsoup.Jsoup;
import org.jsoup.nodes.Document;
import org.jsoup.nodes.Element;
import org.openqa.selenium.By;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.remote.http.Contents;
import org.openqa.selenium.remote.http.HttpMethod;
import org.openqa.selenium.remote.http.HttpRequest;
import org.openqa.selenium.remote.http.HttpResponse;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Base64;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Predicate;

import static com.shaft.mcp.EngineService.getDriver;
import static com.shaft.mcp.EngineService.getLocator;

@Service
public class BrowserService {
    private static final int DEFAULT_DOM_CHARACTER_LIMIT = 200_000;
    private static final int DEFAULT_ELEMENT_LIMIT = 10;
    private static final int MAX_ELEMENT_LIMIT = 25;
    private static final int MAX_VIOLATION_NODES = 5;
    private static final int MAX_VIOLATION_NODE_HTML_LENGTH = 200;
    private static final int DEFAULT_NETWORK_TRANSACTION_LIMIT = 50;
    private static final int MAX_NETWORK_TRANSACTION_LIMIT = 500;
    private static final Logger logger = LoggerFactory.getLogger(BrowserService.class);
    private static final AtomicInteger ROUTE_SEQUENCE = new AtomicInteger();

    private final McpWorkspacePolicy workspacePolicy;
    private final PlaywrightService playwrightService;

    /**
     * Creates the browser tool service.
     */
    public BrowserService() {
        this(McpWorkspacePolicy.current(), new PlaywrightService());
    }

    BrowserService(McpWorkspacePolicy workspacePolicy) {
        this(workspacePolicy, new PlaywrightService());
    }

    /**
     * Spring-visible constructor: {@link McpWorkspacePolicy} is not itself a Spring bean (it is a
     * package-private static-factory value type), so only {@link PlaywrightService} is autowired
     * here; {@code workspacePolicy} defaults the same way the public no-arg constructor does.
     *
     * @param playwrightService the shared Playwright MCP service bean
     */
    @Autowired
    BrowserService(PlaywrightService playwrightService) {
        this(McpWorkspacePolicy.current(), playwrightService);
    }

    BrowserService(McpWorkspacePolicy workspacePolicy, PlaywrightService playwrightService) {
        this.workspacePolicy = workspacePolicy;
        this.playwrightService = playwrightService;
    }

    /**
     * Returns the active engine's browser-level actions through the shared
     * {@link BrowserActionsContract}: the active Playwright session's browser actions when
     * {@code ActiveEngine.PLAYWRIGHT} is active, or the WebDriver-backed session's browser actions
     * for web and mobile (which share the same underlying driver) otherwise.
     *
     * @return the active engine's browser actions
     */
    private BrowserActionsContract activeBrowser() {
        return EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT
                ? playwrightService.browserActions()
                : getDriver().browser();
    }

    /**
     * Navigates the browser to the specified URL, dispatching to whichever engine is currently
     * active.
     *
     * @param targetUrl The URL to navigate to.
     * @param newWindow when true, opens the URL in a new window instead of navigating the current
     *                  one (absorbs {@code playwright_browser_new_window}'s window-opening behavior
     *                  on the Playwright engine); blank/omitted defaults to false
     */
    @Tool(name = "browser_navigate", description = "opens a URL in the active browser; newWindow=true opens that URL in a new window instead of the current one")
    /**
     * Navigates the current browser to the URL, optionally in a new window.
     */
    public void navigate(String targetUrl, @ToolParam(required = false) Boolean newWindow) {
        try {
            BrowserActionsContract browser = activeBrowser();
            if (Boolean.TRUE.equals(newWindow)) {
                browser.openNewWindow(targetUrl);
            } else {
                browser.navigateToURL(targetUrl);
            }
            logger.info("Navigated to URL (value redacted)");
        } catch (Exception e) {
            logger.error("Failed to navigate to URL (value redacted)", e);
            throw e;
        }
    }

    /**
     * Java-caller convenience overload defaulting {@code newWindow} to false; not an MCP tool.
     *
     * @param targetUrl The URL to navigate to.
     */
    public void navigate(String targetUrl) {
        navigate(targetUrl, null);
    }

    /**
     * Navigates the browser to the specified URL using Basic Authentication.
     *
     * @param targetUrl          The URL to navigate to.
     * @param username           The username for Basic Authentication.
     * @param password           The password for Basic Authentication.
     * @param targetUrlAfterAuth The URL to navigate to after authentication.
     */
    public void navigateWithBasicAuth(String targetUrl, String username, String password, String targetUrlAfterAuth) {
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            driver.browser().navigateToURLWithBasicAuthentication(targetUrl, username, password, targetUrlAfterAuth);
            logger.info("Navigated with Basic Authentication (values redacted)");
        } catch (Exception e) {
            logger.error("Failed to navigate with Basic Authentication (values redacted)", e);
            throw e;
        }
    }

    /**
     * Refreshes the current page in the browser, dispatching to whichever engine is currently active.
     */
    @Tool(name = "browser_refresh", description = "refreshes the current page; dispatches to the active engine")
    public void refreshPage() {
        try {
            activeBrowser().refreshCurrentPage();
            logger.info("Page refreshed successfully.");
        } catch (Exception e) {
            logger.error("Failed to refresh the page.", e);
            throw e;
        }
    }

    /**
     * Navigates back to the previous page in the browser's history, dispatching to whichever engine
     * is currently active.
     */
    @Tool(name = "browser_navigate_back", description = "navigates back to the previous page; dispatches to the "
            + "active engine")
    /**
     * Navigates back in the browser history.
     */
    public void navigateBack() {
        try {
            activeBrowser().navigateBack();
            logger.info("Navigated back to the previous page.");
        } catch (Exception e) {
            logger.error("Failed to navigate back.", e);
            throw e;
        }
    }

    /**
     * Navigates forward to the next page in the browser's history, dispatching to whichever engine is
     * currently active.
     */
    @Tool(name = "browser_navigate_forward", description = "navigates forward to the next page; dispatches to "
            + "the active engine")
    /**
     * Navigates forward in the browser history.
     */
    public void navigateForward() {
        try {
            activeBrowser().navigateForward();
            logger.info("Navigated forward to the next page.");
        } catch (Exception e) {
            logger.error("Failed to navigate forward.", e);
            throw e;
        }
    }

    /**
     * Sets the browser window size, or maximizes/fullscreens it, dispatching to whichever engine is
     * currently active.
     *
     * @param width  The desired width of the browser window; used only when mode is custom.
     * @param height The desired height of the browser window; used only when mode is custom.
     * @param mode   custom (default, uses width/height) | maximize | fullscreen, absorbing
     *               {@code browser_maximize_window}/{@code browser_fullscreen_window}
     */
    // @Tool(name = "browser_set_window_size") lives on the nullable wrapper below.
    /**
     * Resizes the browser window, or maximizes it or switches it to full screen.
     */
    public void setWindowSize(int width, int height, @ToolParam(required = false) @Nullable WindowSizeMode mode) {
        WindowSizeMode resolvedMode = mode == null ? WindowSizeMode.CUSTOM : mode;
        try {
            BrowserActionsContract browser = activeBrowser();
            switch (resolvedMode) {
                case MAXIMIZE -> browser.maximizeWindow();
                case FULLSCREEN -> browser.fullScreenWindow();
                case CUSTOM -> browser.setWindowSize(width, height);
            }
            logger.info("Browser window sized (mode: {}, {}x{}).", resolvedMode, width, height);
        } catch (Exception e) {
            logger.error("Failed to set browser window size to {}x{} (mode: {}).", width, height, resolvedMode, e);
            throw e;
        }
    }

    /**
     * Java-caller convenience overload defaulting {@code mode} to {@link WindowSizeMode#CUSTOM}; not
     * an MCP tool.
     *
     * @param width  The desired width of the browser window.
     * @param height The desired height of the browser window.
     */
    public void setWindowSize(int width, int height) {
        setWindowSize(width, height, null);
    }

    /**
     * Deletes a cookie by name, or every cookie when {@code name} is omitted, dispatching to
     * whichever engine is currently active. Absorbs the former {@code browser_delete_cookie} and
     * {@code browser_delete_all_cookies} tools (design doc Decision 2).
     *
     * @param name cookie name; blank or omitted deletes every cookie
     */
    @Tool(name = "browser_delete_cookies", description = "deletes a cookie by name, or every cookie when name is "
            + "omitted; dispatches to the active engine; absorbs browser_delete_cookie/browser_delete_all_cookies")
    /**
     * Deletes the named cookie, or every cookie when no name is given.
     */
    public void deleteCookies(@ToolParam(required = false) String name) {
        try {
            BrowserActionsContract browser = activeBrowser();
            if (name == null || name.isBlank()) {
                browser.deleteAllCookies();
                logger.info("All cookies deleted.");
            } else {
                browser.deleteCookie(name);
                logger.info("Cookie deleted (name length: {})", name.length());
            }
        } catch (Exception e) {
            logger.error("Failed to delete cookie(s) (name redacted)", e);
            throw e;
        }
    }

    /**
     * Adds a cookie to the current browser session.
     *
     * @param name  The name of the cookie.
     * @param value The value of the cookie.
     */
    public void addCookie(String name, String value) {
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            driver.browser().addCookie(name, value);
            logger.info("Cookie added (name length: {}, value length: {})",
                    name == null ? 0 : name.length(), value == null ? 0 : value.length());
        } catch (Exception e) {
            logger.error("Failed to add cookie (values redacted)", e);
            throw e;
        }
    }

    /**
     * Retrieves a cookie by name from the current browser session.
     *
     * @param cookieName The name of the cookie to retrieve.
     * @return The cookie value as a string, or null if not found.
     */
    public String getCookie(String cookieName) {
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            String cookieValue = driver.browser().getCookie(cookieName).getValue();
            logger.info("Retrieved cookie (name and value redacted)");
            return cookieValue;
        } catch (Exception e) {
            logger.error("Failed to retrieve cookie (name redacted)", e);
            throw e;
        }
    }

    /**
     * Retrieves all cookies from the current browser session.
     *
     * @return A string representation of all cookies.
     */
    public String getAllCookies() {
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            String allCookies = driver.browser().getAllCookies().toString();
            logger.info("Retrieved all cookies (values redacted)");
            return allCookies;
        } catch (Exception e) {
            logger.error("Failed to retrieve all cookies.", e);
            throw e;
        }
    }

    /**
     * Retrieves the current URL of the browser.
     *
     * @return The current URL as a string.
     */
    @Tool(name = "browser_get_current_url", description = "gets current URL; dispatches to the active engine")
    public String getCurrentUrl() {
        try {
            String currentUrl = activeBrowser().getCurrentURL();
            logger.info("Current URL retrieved (value redacted)");
            return currentUrl;
        } catch (Exception e) {
            logger.error("Failed to retrieve current URL.", e);
            throw e;
        }
    }

    /**
     * Retrieves the title of the current page in the browser, dispatching to whichever engine is
     * currently active.
     *
     * @return The page title as a string.
     */
    @Tool(name = "browser_get_title", description = "gets current page title; dispatches to the active engine")
    public String getTitle() {
        try {
            String title = activeBrowser().getCurrentWindowTitle();
            logger.info("Page title retrieved (length: {})", title == null ? 0 : title.length());
            return title;
        } catch (Exception e) {
            logger.error("Failed to retrieve page title.", e);
            throw e;
        }
    }

    /**
     * Captures the current page DOM for MCP browser automation inspection.
     *
     * @param maxCharacters maximum DOM characters to return; uses a safe default when unset or non-positive
     * @return page DOM snapshot and browser context metadata
     */
    // @Tool(name = "browser_get_page_dom") lives on the nullable
    // wrapper below
    // to preserve line alignment.
    /**
     * Returns a trimmed DOM snapshot of the current page.
     */
    public McpPageDomSnapshot getPageDom(int maxCharacters) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            return playwrightService.getPageDom(maxCharacters);
        }
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            WebDriver seleniumDriver = driver.getDriver();
            int limit = maxCharacters <= 0 ? DEFAULT_DOM_CHARACTER_LIMIT : maxCharacters;
            String dom = seleniumDriver.getPageSource();
            String safeDom = dom == null ? "" : dom;
            boolean truncated = safeDom.length() > limit;
            String returnedDom = truncated ? safeDom.substring(0, limit) : safeDom;
            logger.info("Page DOM retrieved (characters: {}, returned: {}, truncated: {})",
                    safeDom.length(), returnedDom.length(), truncated);
            return new McpPageDomSnapshot(
                    seleniumDriver.getCurrentUrl(),
                    seleniumDriver.getTitle(),
                    returnedDom,
                    safeDom.length(),
                    truncated,
                    truncated ? List.of("DOM was truncated; increase maxCharacters for more context.") : List.of());
        } catch (Exception e) {
            logger.error("Failed to retrieve page DOM.", e);
            throw e;
        }
    }

    /**
     * Opens a URL and returns bounded DOM plus capture-ranked locator candidates for the user's intent.
     *
     * @param targetUrl URL to open in the active WebDriver session
     * @param userIntent natural-language action goal, such as click sign in or type email
     * @param maxCharacters maximum DOM characters to return
     * @param maxElements maximum element candidates to return
     * @return JSON-shaped DOM orientation and locator candidates
     */
    // @Tool(name = "browser_open_intent") lives on the nullable
    // wrapper below
    // to preserve line alignment.
    /**
     * Opens the URL and returns the page elements most relevant to the user's intent.
     */
    public Map<String, Object> openForIntent(
            String targetUrl,
            String userIntent,
            int maxCharacters,
            int maxElements) {
        BrowserActionsContract browser = activeBrowser();
        browser.navigateToURL(targetUrl);
        return orientPage(
                browser.getCurrentURL(),
                browser.getCurrentWindowTitle(),
                browser.getPageSource(),
                userIntent,
                maxCharacters,
                maxElements);
    }

    /**
     * Takes a PNG screenshot of the current browser viewport for MCP browser automation inspection.
     *
     * @param outputPath    optional workspace-relative or workspace-contained output file path
     * @param includeBase64 whether to include the PNG bytes as base64 in the response
     * @return screenshot metadata and optional base64 payload
     */
    // @Tool(name = "browser_take_screenshot") lives on the
    // nullable wrapper below.
    /**
     * Saves a screenshot of the current page and optionally returns it as Base64.
     */
    public McpScreenshotResult takeScreenshot(@Nullable String outputPath, boolean includeBase64) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            return playwrightService.takeScreenshot(outputPath, includeBase64);
        }
        try {
            SHAFT.GUI.WebDriver shaftDriver = getDriver();
            WebDriver seleniumDriver = shaftDriver.getDriver();
            if (!(seleniumDriver instanceof TakesScreenshot takesScreenshot)) {
                throw new IllegalStateException("The active browser driver does not support screenshots.");
            }
            byte[] png = takesScreenshot.getScreenshotAs(OutputType.BYTES);
            Path writtenPath = writeScreenshot(outputPath, png);
            logger.info("Browser screenshot captured (bytes: {}, persisted: {}, base64Included: {})",
                    png.length, writtenPath != null, includeBase64);
            return new McpScreenshotResult(
                    "image/png",
                    png.length,
                    includeBase64 ? Base64.getEncoder().encodeToString(png) : null,
                    writtenPath == null ? null : writtenPath.toString(),
                    includeBase64 ? List.of() : List.of("Base64 omitted; set includeBase64=true to return inline PNG bytes."));
        } catch (Exception e) {
            logger.error("Failed to take browser screenshot.", e);
            throw e;
        }
    }

    /**
     * Saves the active browser session's cookies, {@code localStorage}, and {@code sessionStorage} to a
     * JSON file.
     *
     * @param filePath workspace-relative or workspace-contained output file path
     * @return the absolute path the storage state was written to
     */
    @Tool(name = "browser_storage_state_save",
            description = "saves the active browser session's cookies, localStorage, and sessionStorage to a "
                    + "JSON file; dispatches to the active engine")
    /**
     * Saves the browser storage state (cookies and local storage) to a file.
     */
    public String saveStorageState(String filePath) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            return playwrightService.saveStorageState(filePath);
        }
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            Path resolved = workspacePolicy.output(filePath, "Storage state output path");
            driver.browser().saveStorageState(resolved.toString());
            logger.info("Browser storage state saved (path length: {}).", resolved.toString().length());
            return resolved.toString();
        } catch (Exception e) {
            logger.error("Failed to save browser storage state.", e);
            throw e;
        }
    }

    /**
     * Loads cookies, {@code localStorage}, and {@code sessionStorage} from a JSON file into the active
     * browser session.
     *
     * <p>Navigate to the target origin before loading storage state so browser cookie domain rules can
     * apply.
     *
     * @param filePath workspace-contained source JSON file path
     * @return a short confirmation including the resolved path and restored cookie count
     */
    @Tool(name = "browser_storage_state_load",
            description = "loads cookies, localStorage, and sessionStorage from JSON into the active browser; open the target origin first")
    /**
     * Loads browser storage state from a file.
     */
    public String loadStorageState(String filePath) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            return playwrightService.loadStorageState(filePath);
        }
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            Path resolved = workspacePolicy.existing(filePath, "Storage state input path");
            driver.browser().loadStorageState(resolved.toString());
            int cookieCount = driver.browser().getAllCookies().size();
            logger.info("Browser storage state loaded (path length: {}, cookies: {}).",
                    resolved.toString().length(), cookieCount);
            return "Loaded browser storage state from " + resolved + " (cookies restored: " + cookieCount + ")";
        } catch (Exception e) {
            logger.error("Failed to load browser storage state.", e);
            throw e;
        }
    }

    /**
     * Lists the active browser session's observed network transactions without request/response
     * bodies. Backed by {@link BrowserObservabilityRecorder}'s per-thread trace capture, which is
     * active by default ({@code shaft.trace.enabled} and {@code shaft.trace.includeNetwork}) for any
     * DevTools-capable driver started with {@code driver_initialize}.
     *
     * @param urlFilter optional substring the transaction URL must contain
     * @param limit     maximum transactions to return; non-positive selects the default of 50
     * @return matching transactions in observed order, newest last
     */
    // @Tool(name = "browser_network_requests") lives on the
    // nullable wrapper below.
    /**
     * Lists recorded network requests, filtered by URL, or returns one request by id.
     */
    public McpNetworkTransactionList networkRequests(@Nullable String urlFilter, int limit, @ToolParam(required = false) @Nullable Integer id) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            throw new UnsupportedOperationException("browser_network_requests is not supported on the Playwright "
                    + "engine (activeEngine=PLAYWRIGHT); Playwright network traffic is not captured by "
                    + "BrowserObservabilityRecorder.");
        }
        try {
            getDriver();
            String filter = text(urlFilter);
            List<BrowserObservabilityRecorder.NetworkSnapshotEntry> snapshot = BrowserObservabilityRecorder.snapshot();
            List<BrowserObservabilityRecorder.NetworkSnapshotEntry> matchedEntries = snapshot.stream()
                    .filter(entry -> filter.isBlank() || entry.url().contains(filter))
                    .filter(entry -> id == null || entry.id() == id)
                    .toList();
            List<McpNetworkTransaction> matched = matchedEntries.stream()
                    .map(BrowserService::toTransaction)
                    .toList();
            int effectiveLimit = limit <= 0 ? DEFAULT_NETWORK_TRANSACTION_LIMIT : Math.min(limit, MAX_NETWORK_TRANSACTION_LIMIT);
            boolean truncated = matched.size() > effectiveLimit;
            List<McpNetworkTransaction> page = truncated ? matched.subList(0, effectiveLimit) : matched;
            McpNetworkTransactionDetail detail = id != null && matchedEntries.size() == 1
                    ? toTransactionDetail(matchedEntries.get(0))
                    : null;
            logger.info("Network transactions listed (total: {}, returned: {}, truncated: {}, detail: {}).",
                    matched.size(), page.size(), truncated, detail != null);
            return new McpNetworkTransactionList(page, matched.size(), truncated,
                    page.isEmpty()
                            ? List.of("No network transactions observed for this session yet.")
                            : List.of(),
                    detail);
        } catch (Exception e) {
            logger.error("Failed to list network transactions.", e);
            throw e;
        }
    }

    /**
     * Java-caller convenience overload defaulting {@code id} to unset; not an MCP tool.
     *
     * @param urlFilter optional substring the transaction URL must contain
     * @param limit     maximum transactions to return; non-positive selects the default of 50
     * @return matching transactions in observed order, newest last
     */
    public McpNetworkTransactionList networkRequests(String urlFilter, int limit) {
        return networkRequests(urlFilter, limit, null);
    }

    /**
     * Registers a mock network route on the active browser session, reusing the same
     * {@link com.shaft.gui.browser.internal.BrowserNetworkInterceptionRule} mock machinery that backs
     * {@code routeFromHar} and the fluent {@code interceptRequest()} builder.
     *
     * @param method          optional HTTP method to match; blank matches any method
     * @param urlGlob         optional Playwright-style URL glob ({@code *} and {@code ?}); takes
     *                        precedence over {@code url} when both are set
     * @param url             optional exact URL to match; ignored when {@code urlGlob} is set
     * @param responseStatus  mocked response status code; non-positive selects 200
     * @param responseBody    mocked response body
     * @param responseHeaders optional mocked response headers
     * @return a route id for reference in logs and reports
     */
    // @Tool(name = "browser_route") lives on the
    // nullable wrapper below.
    /**
     * Adds a network route that answers matching requests with the given response.
     *
     * @return the id of the new route
     */
    public String route(@Nullable String method, @Nullable String urlGlob, @Nullable String url, int responseStatus, @Nullable String responseBody,
                        @Nullable Map<String, String> responseHeaders) {
        try {
            BrowserActionsContract browser = activeBrowser();
            Predicate<HttpRequest> predicate = routePredicate(method, urlGlob, url);
            HttpResponse response = buildMockResponse(responseStatus, responseBody, responseHeaders);
            browser.mock(predicate, response);
            String routeId = "route-" + ROUTE_SEQUENCE.incrementAndGet();
            logger.info("Browser mock route registered (id: {}, status: {}).", routeId, response.getStatus());
            return routeId;
        } catch (Exception e) {
            logger.error("Failed to register browser mock route.", e);
            throw e;
        }
    }

    /**
     * Clears registered browser mock routes for the active session. SHAFT's browser network
     * interceptor ({@link com.shaft.gui.browser.internal.BrowserNetworkInterceptor}) only supports
     * clearing every rule at once today, so {@code routeId} is accepted for symmetry with
     * {@code browser_route} but every route is cleared regardless of its value.
     *
     * @param routeId optional route id returned by {@link #route}; accepted but not used to select
     *                which route is cleared, since selective removal is not supported
     * @return a confirmation message documenting the clear-all behavior
     */
    @Tool(name = "browser_unroute",
            description = "clears every mock route on the active browser session; routeId is reference-only because a single rule cannot be removed")
    /**
     * Removes the network route with the given id.
     */
    public String unroute(@ToolParam(required = false) @Nullable String routeId) {
        try {
            activeBrowser().clearNetworkInterceptors();
            logger.info("Browser mock routes cleared (requested id length: {}).",
                    routeId == null ? 0 : routeId.length());
            return text(routeId).isBlank()
                    ? "Cleared all browser mock routes."
                    : "Cleared all browser mock routes; individual removal by id is not supported, so \""
                            + routeId + "\" and every other registered route were cleared.";
        } catch (Exception e) {
            logger.error("Failed to clear browser mock routes.", e);
            throw e;
        }
    }

    /**
     * Captures an accessible-name-tree aria snapshot (SHAFT's YAML subset of Playwright's aria snapshot
     * DSL) of the whole page or a single element for MCP browser automation inspection.
     *
     * @param locatorStrategy locator strategy; leave unset together with locatorValue to snapshot the
     *                        whole page
     * @param locatorValue    locator value; leave blank to snapshot the whole page
     * @return the aria snapshot serialized as YAML
     */
    @Tool(name = "browser_aria_snapshot",
            description = "captures an accessible-name-tree aria snapshot (YAML) of the whole page, or of one "
                    + "element when a locator is supplied; dispatches to the active engine")
    /**
     * Returns the ARIA snapshot of the located element.
     */
    public String ariaSnapshot(@ToolParam(required = false) @Nullable locatorStrategy locatorStrategy, @ToolParam(required = false) @Nullable String locatorValue) {
        if (EngineService.activeEngine() == ActiveEngine.PLAYWRIGHT) {
            return playwrightService.ariaSnapshot(locatorStrategy, locatorValue);
        }
        try {
            SHAFT.GUI.WebDriver driver = getDriver();
            boolean wholePage = locatorStrategy == null || locatorValue == null || locatorValue.isBlank();
            By locator = wholePage ? By.tagName("html") : getLocator(locatorStrategy, locatorValue);
            String snapshot = driver.element().ariaSnapshot(locator);
            logger.info("Aria snapshot captured (wholePage: {}, characters: {}).",
                    wholePage, snapshot == null ? 0 : snapshot.length());
            return snapshot;
        } catch (Exception e) {
            logger.error("Failed to capture aria snapshot.", e);
            throw e;
        }
    }

    /**
     * Runs a non-asserting axe-core WCAG accessibility audit on the current page and returns the
     * violations found. Unlike {@code AccessibilityActions.assertIsAccessible}, this tool never fails
     * the call when violations exist; it reports them so the caller can decide what to do.
     *
     * @param wcagTags optional axe-core WCAG tags (e.g. {@code wcag2a}, {@code wcag21aa}) to scope the
     *                 audit to; when empty, SHAFT's default tag set is used
     * @return the audit result, including a violation count and a per-violation summary
     */
    @Tool(name = "browser_accessibility_audit",
            description = "runs a non-failing axe-core WCAG audit of the current page and returns the violations it finds")
    /**
     * Runs an accessibility audit on the current page for the given WCAG tags.
     */
    public McpAccessibilityAuditResult accessibilityAudit(@ToolParam(required = false) String... wcagTags) {
        try {
            BrowserActionsContract browser = activeBrowser();
            AccessibilityHelper.AccessibilityConfig config = new AccessibilityHelper.AccessibilityConfig();
            List<String> tags = wcagTags == null || wcagTags.length == 0
                    ? List.copyOf(config.getTags())
                    : List.of(wcagTags);
            if (wcagTags != null && wcagTags.length > 0) {
                config.setTags(Arrays.asList(wcagTags));
            }
            AccessibilityHelper.AccessibilityResult result =
                    browser.accessibility().analyzeAndReturn("mcp-accessibility-audit", config, false);
            List<McpAccessibilityViolation> violations = result.getViolations().stream()
                    .map(BrowserService::toAccessibilityViolation)
                    .toList();
            logger.info("Accessibility audit completed (violations: {}, score: {}).",
                    result.getViolationsCount(), result.getAccessibilityScore());
            return new McpAccessibilityAuditResult(
                    result.getAccessibilityScore(),
                    result.getViolationsCount(),
                    result.getPassCount(),
                    tags,
                    violations,
                    violations.isEmpty()
                            ? List.of()
                            : List.of("Accessibility violations were found; this tool reports them without "
                                    + "failing the call."));
        } catch (Exception e) {
            logger.error("Failed to run accessibility audit.", e);
            throw e;
        }
    }

    /** Handles a JavaScript alert, confirm, or prompt dialog (accept, dismiss, getText, or type). */
    @Tool(name = "browser_handle_alert", description = "handles a JavaScript alert, confirm, or prompt dialog: accept, dismiss, getText, or type")
    public Map<String, Object> handleAlert(
            @ToolParam(required = false) @Nullable String action,
            @ToolParam(required = false, description = "text to enter for prompt dialogs") String promptText) {
        BrowserActionsContract browser = activeBrowser();
        String op = action == null ? "accept" : action.trim().toLowerCase(Locale.ROOT);
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("activeEngine", EngineService.activeEngine().name());
        result.put("action", op);
        switch (op) {
            case "dismiss" -> browser.dialog().current().dismiss();
            case "gettext", "text" -> result.put("text", browser.dialog().current().text());
            case "type", "sendkeys" -> {
                browser.dialog().current().type(promptText == null ? "" : promptText);
                browser.dialog().current().accept();
            }
            default -> browser.dialog().current().accept();
        }
        return result;
    }

    /** Lists, opens, switches, or closes browser tabs and windows on the active session. */
    @Tool(name = "browser_tabs", description = "lists, opens, switches, or closes browser tabs and windows on the active session")
    public Map<String, Object> manageTabs(
            @ToolParam(required = false, description = "list (default), new, switch, or close") String action,
            @ToolParam(required = false, description = "target URL for new tab or handle/index for switch") String target) {
        BrowserActionsContract browser = activeBrowser();
        String op = action == null || action.isBlank() ? "list" : action.trim().toLowerCase(Locale.ROOT);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("activeEngine", EngineService.activeEngine().name());
        out.put("action", op);
        switch (op) {
            case "new", "open" -> {
                String url = (target == null || target.isBlank()) ? "about:blank" : target;
                browser.openNewTab(url);
                out.put("handles", browser.getWindowHandles());
            }
            case "switch" -> {
                List<String> handles = browser.getWindowHandles();
                String resolved = target;
                if (target != null && target.matches("\\d+")) {
                    try {
                        int idx = Integer.parseInt(target);
                        if (idx >= 0 && idx < handles.size()) {
                            resolved = handles.get(idx);
                        }
                    } catch (NumberFormatException ignored) {
                        // Treat oversized digit string as a literal window handle.
                    }
                }
                browser.switchToWindow(resolved);
                out.put("currentHandle", browser.getWindowHandle());
            }
            case "close" -> {
                if (target != null && !target.isBlank()) {
                    browser.switchToWindow(target);
                }
                browser.closeCurrentWindow();
                out.put("handles", browser.getWindowHandles());
            }
            default -> {
                out.put("currentHandle", safeWindowHandle(browser));
                out.put("handles", browser.getWindowHandles());
            }
        }
        return out;
    }

    /** Returns captured browser console messages and page errors, optionally filtered to errors only. */
    @Tool(name = "browser_console_logs", description = "returns captured browser console messages and page errors, optionally filtered to errors only")
    public Map<String, Object> consoleLogs(
            @ToolParam(required = false, description = "only return errors/pageerrors when true (default false)") Boolean errorsOnly,
            @ToolParam(required = false, description = "clear recorded console messages after reading (default false)") Boolean clear,
            @ToolParam(required = false, description = "maximum messages to return (default 100)") Integer limit) {
        BrowserActionsContract browser = activeBrowser();
        var console = browser.console();
        var messages = Boolean.TRUE.equals(errorsOnly) ? console.errors() : console.messages();
        int cap = Math.max(1, Math.min(limit == null ? 100 : limit, 500));
        var bounded = messages.size() > cap ? messages.subList(messages.size() - cap, messages.size()) : messages;
        List<Map<String, Object>> entries = new ArrayList<>();
        for (var msg : bounded) {
            entries.add(Map.of(
                    "source", text(msg.source()),
                    "level", text(msg.level()),
                    "message", trimTo(msg.message(), 1000),
                    "timestamp", msg.timestamp()));
        }
        if (Boolean.TRUE.equals(clear)) {
            console.clear();
        }
        return Map.of(
                "activeEngine", EngineService.activeEngine().name(),
                "totalCount", messages.size(),
                "hasErrors", console.hasErrors(),
                "messages", entries);
    }

    /** Emulates viewport, geolocation, timezone, locale, CSS color scheme, or user agent. */
    @Tool(name = "browser_emulate", description = "emulates viewport, geolocation, timezone, locale, CSS colorScheme/media, or userAgent on the active session")
    public Map<String, Object> emulate(
            @ToolParam(required = false, description = "viewport width in CSS pixels") Integer width,
            @ToolParam(required = false, description = "viewport height in CSS pixels") Integer height,
            @ToolParam(required = false, description = "latitude for geolocation override") Double latitude,
            @ToolParam(required = false, description = "longitude for geolocation override") Double longitude,
            @ToolParam(required = false, description = "IANA timezone ID e.g. UTC or America/New_York") String timezoneId,
            @ToolParam(required = false, description = "BCP 47 locale e.g. en-US") String locale,
            @ToolParam(required = false, description = "light, dark, or no_preference") String colorScheme,
            @ToolParam(required = false, description = "custom user-agent string") String userAgent) {
        BrowserActionsContract browser = activeBrowser();
        var emulation = browser.emulation();
        List<String> applied = new ArrayList<>();
        applyViewportAndGeo(emulation, width, height, latitude, longitude, applied);
        applyLocaleAndMedia(emulation, timezoneId, locale, colorScheme, userAgent, applied);
        return Map.of("activeEngine", EngineService.activeEngine().name(), "applied", applied);
    }

    private static void applyViewportAndGeo(
            com.shaft.gui.driver.EmulationActionsContract emulation,
            Integer width, Integer height, Double latitude, Double longitude, List<String> applied) {
        if (width != null && height != null && width > 0 && height > 0) {
            emulation.screen().viewport(width, height);
            applied.add("viewport=" + width + "x" + height);
        }
        if (latitude != null && longitude != null) {
            emulation.location().geolocation(latitude, longitude);
            applied.add("geolocation");
        }
    }

    private static void applyLocaleAndMedia(
            com.shaft.gui.driver.EmulationActionsContract emulation,
            String timezoneId, String locale, String colorScheme, String userAgent, List<String> applied) {
        if (timezoneId != null && !timezoneId.isBlank()) {
            emulation.location().timezone(timezoneId.trim());
            applied.add("timezone=" + timezoneId.trim());
        }
        if (locale != null && !locale.isBlank()) {
            emulation.location().locale(locale.trim());
            applied.add("locale=" + locale.trim());
        }
        if (colorScheme != null && !colorScheme.isBlank()) {
            var scheme = com.shaft.gui.driver.EmulatedColorScheme.valueOf(
                    colorScheme.trim().toUpperCase(Locale.ROOT).replace('-', '_'));
            emulation.media().colorScheme(scheme);
            applied.add("colorScheme=" + scheme.name());
        }
        if (userAgent != null && !userAgent.isBlank()) {
            emulation.runtime().userAgent(userAgent);
            applied.add("userAgent");
        }
    }

    /** Lists, gets, sets, or deletes cookies (masking values by default) on the active browser. */
    @Tool(name = "browser_cookies", description = "lists, gets, sets, or deletes cookies (with value masking unless explicitly requested) on the active browser")
    public Map<String, Object> cookies(
            @ToolParam(required = false, description = "list (default), get, set, or delete") String action,
            @ToolParam(required = false, description = "cookie name for get, set, or delete") String name,
            @ToolParam(required = false, description = "cookie value for set") String value) {
        BrowserActionsContract browser = activeBrowser();
        String op = action == null || action.isBlank() ? "list" : action.trim().toLowerCase(Locale.ROOT);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("activeEngine", EngineService.activeEngine().name());
        out.put("action", op);
        switch (op) {
            case "set", "add" -> {
                if (name == null || name.isBlank()) {
                    throw new IllegalArgumentException("cookie name is required for action=set.");
                }
                browser.addCookie(name, value == null ? "" : value);
                out.put("cookie", name);
            }
            case "get" -> {
                if (name == null || name.isBlank()) {
                    throw new IllegalArgumentException("cookie name is required for action=get.");
                }
                var cookie = browser.getCookie(name);
                out.put("found", cookie != null);
                if (cookie != null) {
                    out.put("domain", text(cookie.getDomain()));
                    out.put("path", text(cookie.getPath()));
                    out.put("httpOnly", cookie.isHttpOnly());
                    out.put("secure", cookie.isSecure());
                    out.put("valueRedacted", "***");
                }
            }
            case "delete" -> {
                if (name == null || name.isBlank()) {
                    browser.deleteAllCookies();
                } else {
                    browser.deleteCookie(name);
                }
            }
            default -> {
                var all = browser.getAllCookies();
                List<Map<String, Object>> list = new ArrayList<>();
                for (var cookie : all) {
                    list.add(Map.of(
                            "name", text(cookie.getName()),
                            "domain", text(cookie.getDomain()),
                            "path", text(cookie.getPath()),
                            "secure", cookie.isSecure(),
                            "httpOnly", cookie.isHttpOnly()));
                }
                out.put("count", list.size());
                out.put("cookies", list);
            }
        }
        return out;
    }

    /** Generates a Google Lighthouse audit report for the current page. */
    @Tool(name = "browser_lighthouse_audit", description = "generates a Google Lighthouse performance/accessibility/SEO report for the current page")
    public Map<String, Object> lighthouseAudit() {
        BrowserActionsContract browser = activeBrowser();
        String url = browser.getCurrentURL();
        browser.generateLightHouseReport();
        return Map.of(
                "activeEngine", EngineService.activeEngine().name(),
                "url", text(url),
                "performanceReportFolder", System.getProperty("PerformanceReportFolderPath", "performanceReport/"),
                "generated", true);
    }

    private static String safeWindowHandle(BrowserActionsContract browser) {
        try {
            return browser.getWindowHandle();
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    private static McpAccessibilityViolation toAccessibilityViolation(Rule rule) {
        List<CheckedNode> nodes = rule.getNodes() == null ? List.of() : rule.getNodes();
        List<McpAccessibilityViolationNode> nodeSummaries = nodes.stream()
                .limit(MAX_VIOLATION_NODES)
                .map(node -> new McpAccessibilityViolationNode(
                        String.valueOf(node.getTarget()),
                        trimTo(node.getHtml(), MAX_VIOLATION_NODE_HTML_LENGTH)))
                .toList();
        return new McpAccessibilityViolation(
                rule.getId(),
                rule.getImpact(),
                rule.getDescription(),
                rule.getHelp(),
                rule.getHelpUrl(),
                rule.getTags() == null ? List.of() : List.copyOf(rule.getTags()),
                nodes.size(),
                nodeSummaries);
    }

    private static McpNetworkTransaction toTransaction(BrowserObservabilityRecorder.NetworkSnapshotEntry entry) {
        return new McpNetworkTransaction(
                entry.id(),
                entry.method(),
                entry.url(),
                entry.status(),
                entry.mimeType(),
                entry.durationMs(),
                entry.requestSizeBytes(),
                entry.responseSizeBytes(),
                entry.timestamp(),
                entry.failureReason());
    }

    private static McpNetworkTransactionDetail toTransactionDetail(BrowserObservabilityRecorder.NetworkSnapshotEntry entry) {
        return new McpNetworkTransactionDetail(
                entry.id(),
                entry.method(),
                entry.url(),
                entry.status(),
                entry.mimeType(),
                entry.durationMs(),
                entry.requestSizeBytes(),
                entry.responseSizeBytes(),
                entry.timestamp(),
                entry.failureReason(),
                entry.requestHeaders(),
                entry.responseHeaders(),
                entry.bodyPreview());
    }

    /**
     * Builds the request predicate for {@code browser_route}, requiring at least one of
     * {@code urlGlob}/{@code url} and matching the optional HTTP method.
     *
     * @param method  optional HTTP method; blank matches any method
     * @param urlGlob optional Playwright-style URL glob; takes precedence over {@code url}
     * @param url     optional exact URL; ignored when {@code urlGlob} is set
     * @return the combined request predicate
     */
    static Predicate<HttpRequest> routePredicate(String method, String urlGlob, String url) {
        String glob = text(urlGlob);
        String exact = text(url);
        if (glob.isBlank() && exact.isBlank()) {
            throw new IllegalArgumentException("browser_route requires either urlGlob or url.");
        }
        HttpMethod httpMethod = parseHttpMethod(method);
        Predicate<HttpRequest> urlPredicate = glob.isBlank()
                ? request -> exact.equals(request.getUri())
                : request -> CaptureNetworkRecorder.matchesGlob(request.getUri(), glob);
        return request -> (httpMethod == null || httpMethod == request.getMethod()) && urlPredicate.test(request);
    }

    private static HttpMethod parseHttpMethod(String method) {
        String text = text(method);
        if (text.isBlank()) {
            return null;
        }
        try {
            return HttpMethod.valueOf(text.toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException exception) {
            throw new IllegalArgumentException("Unsupported browser_route method: " + method, exception);
        }
    }

    static HttpResponse buildMockResponse(int responseStatus, String responseBody, Map<String, String> responseHeaders) {
        HttpResponse response = new HttpResponse().setStatus(responseStatus <= 0 ? 200 : responseStatus);
        if (responseHeaders != null) {
            responseHeaders.forEach(response::addHeader);
        }
        if (responseBody != null) {
            response.setContent(Contents.bytes(responseBody.getBytes(StandardCharsets.UTF_8)));
        }
        return response;
    }

    private Path writeScreenshot(String outputPath, byte[] png) {
        if (outputPath == null || outputPath.isBlank()) {
            return null;
        }
        Path resolved = workspacePolicy.output(outputPath, "Screenshot output path");
        try {
            Path parent = resolved.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            return Files.write(resolved, png);
        } catch (IOException exception) {
            throw new IllegalArgumentException("Screenshot output path cannot be written inside the MCP workspace.", exception);
        }
    }

    static Map<String, Object> orientPage(
            String currentUrl,
            String title,
            String dom,
            String userIntent,
            int maxCharacters,
            int maxElements) {
        String safeDom = dom == null ? "" : dom;
        int characterLimit = maxCharacters <= 0 ? DEFAULT_DOM_CHARACTER_LIMIT : maxCharacters;
        int elementLimit = maxElements <= 0 ? DEFAULT_ELEMENT_LIMIT : Math.min(maxElements, MAX_ELEMENT_LIMIT);
        boolean truncated = safeDom.length() > characterLimit;
        List<Map<String, Object>> elements = elements(currentUrl, title, safeDom, userIntent, elementLimit);
        List<String> warnings = new ArrayList<>();
        if (truncated) {
            warnings.add("DOM was truncated; increase maxCharacters for more context.");
        }
        if (elements.isEmpty()) {
            warnings.add("No actionable element candidates matched the DOM and intent.");
        }
        return Map.of(
                "schemaVersion", "1.0",
                "currentUrl", text(currentUrl),
                "title", text(title),
                "userIntent", text(userIntent),
                "dom", truncated ? safeDom.substring(0, characterLimit) : safeDom,
                "characterCount", safeDom.length(),
                "truncated", truncated,
                "elements", elements,
                "nextTools", nextTools(userIntent),
                "warnings", warnings);
    }

    private static List<Map<String, Object>> elements(
            String currentUrl,
            String title,
            String dom,
            String userIntent,
            int maxElements) {
        Document document = Jsoup.parse(dom, currentUrl == null ? "" : currentUrl);
        Set<String> tokens = tokens(userIntent);
        LocatorRanker ranker = new LocatorRanker();
        EventContext context = new EventContext(
                1,
                Instant.EPOCH,
                new PageContext(currentUrl, title, "window-1", List.of(), 0, 0),
                EventContext.ReplayStatus.NOT_REPLAYED,
                List.of(),
                Map.of());
        List<ScoredElement> scored = new ArrayList<>();
        for (Element element : document.select("button, a[href], input, textarea, select, [role], [aria-label],"
                + " [data-testid], [data-test], [data-qa]")) {
            ElementSnapshot snapshot = snapshot(document, element);
            if (snapshot.locatorCandidates().isEmpty()) {
                continue;
            }
            int intentScore = intentScore(tokens, snapshot, element);
            if (!tokens.isEmpty() && intentScore == 0) {
                continue;
            }
            scored.add(new ScoredElement(
                    snapshot,
                    trimTo(element.text(), 120),
                    intentScore,
                    ranker.select(snapshot, context, true)));
        }
        return scored.stream()
                // Issue #4271: intent match stays the primary key, but the tiebreak orders by the
                // ranker's lexicographic (tier, score) comparator rather than raw score. Comparing
                // raw scores across elements whose selections come from different policy tiers is
                // the same defect as the cross-event merge this issue already fixed: an element
                // whose best locator is not emittable at all could outrank one with a unique stable
                // id purely on additive score.
                .sorted(Comparator.comparingInt(ScoredElement::intentScore).reversed()
                        .thenComparing(item -> item.selection().selected(), LocatorRanker.BEST_FIRST))
                .limit(maxElements)
                .map(BrowserService::elementCandidate)
                .toList();
    }

    // Package-private so PlannerService (test_plan_explore) can reuse the same DOM-to-locator-evidence
    // construction instead of duplicating element inspection logic.
    static ElementSnapshot snapshot(Document document, Element element) {
        String tag = element.tagName().toLowerCase(Locale.ROOT);
        String role = role(element);
        String label = label(document, element);
        String accessibleName = firstText(
                element.attr("aria-label"), element.attr("title"), element.attr("alt"),
                label, element.attr("placeholder"), element.text());
        Map<String, String> attributes = attributes(element);
        List<LocatorCandidate> locators = locators(document, element, tag, role, accessibleName, label);
        return new ElementSnapshot(
                logicalId(tag, accessibleName, attributes),
                tag,
                role,
                accessibleName,
                label,
                attributes,
                locators,
                true,
                !element.hasAttr("disabled"),
                element.hasAttr("selected") || element.hasAttr("checked"));
    }

    private static List<LocatorCandidate> locators(
            Document document,
            Element element,
            String tag,
            String role,
            String accessibleName,
            String label) {
        List<LocatorCandidate> candidates = new ArrayList<>();
        if (!role.isBlank() && !accessibleName.isBlank()) {
            candidates.add(locator(LocatorCandidate.LocatorStrategy.ROLE, role + ":" + accessibleName,
                    countName(document, role, accessibleName), true, LocatorCandidate.LocatorSignal.ACCESSIBLE));
        }
        if (!accessibleName.isBlank()) {
            candidates.add(locator(LocatorCandidate.LocatorStrategy.ACCESSIBLE_NAME, accessibleName,
                    countAccessibleName(document, accessibleName), true, LocatorCandidate.LocatorSignal.ACCESSIBLE));
        }
        if (!label.isBlank()) {
            candidates.add(locator(LocatorCandidate.LocatorStrategy.LABEL, label,
                    countLabel(document, label), true, LocatorCandidate.LocatorSignal.LABEL_ASSOCIATED));
        }
        for (String attribute : List.of("data-testid", "data-test", "data-qa")) {
            String value = element.attr(attribute);
            if (!value.isBlank()) {
                candidates.add(locator(LocatorCandidate.LocatorStrategy.TEST_ID, cssAttribute(attribute, value),
                        count(document, cssAttribute(attribute, value)), true,
                        LocatorCandidate.LocatorSignal.TEST_ATTRIBUTE));
                break;
            }
        }
        if (!element.id().isBlank()) {
            candidates.add(locator(LocatorCandidate.LocatorStrategy.ID, element.id(),
                    count(document, cssAttribute("id", element.id())), !dynamic(element.id()),
                    LocatorCandidate.LocatorSignal.STABLE_ATTRIBUTE));
        }
        if (!element.attr("name").isBlank()) {
            candidates.add(locator(LocatorCandidate.LocatorStrategy.NAME, element.attr("name"),
                    count(document, cssAttribute("name", element.attr("name"))), !dynamic(element.attr("name")),
                    LocatorCandidate.LocatorSignal.STABLE_ATTRIBUTE));
        }
        if (!accessibleName.isBlank()) {
            // Issue #4279: uniquenessCount=1 here is not observed, just assumed -- same fabrication
            // smell already fixed for the Playwright capture adapter. Currently harmless: this uses
            // the 6-arg LocatorCandidate constructor, so replayXpath stays "" and LocatorPolicy.plan's
            // tier-3 check (candidate.replayXpath(), not expression()) can never see this XPath, so it
            // can never reach tier 3 either way. Would need fixing if something starts populating
            // replayXpath from this expression.
            candidates.add(locator(LocatorCandidate.LocatorStrategy.XPATH,
                    "//" + tag + "[normalize-space(.)=" + xpathLiteral(accessibleName)
                            + " or @aria-label=" + xpathLiteral(accessibleName) + "]",
                    1, false, LocatorCandidate.LocatorSignal.GENERATED));
        }
        return candidates;
    }

    private static LocatorCandidate locator(
            LocatorCandidate.LocatorStrategy strategy,
            String expression,
            int uniquenessCount,
            boolean stable,
            LocatorCandidate.LocatorSignal signal) {
        EnumSet<LocatorCandidate.LocatorSignal> signals = EnumSet.of(signal);
        if (!stable) {
            signals.add(LocatorCandidate.LocatorSignal.DYNAMIC_VALUE);
        }
        return new LocatorCandidate(strategy, expression, uniquenessCount, true, stable, signals);
    }

    private static Map<String, Object> elementCandidate(ScoredElement item) {
        ElementSnapshot snapshot = item.snapshot();
        // Issue #5818: agent best locator follows engine SemanticLocatorResolver (FR-1),
        // not capture UNIQUE_ID emission preference. Ambiguity never silently picks (SC-2).
        SemanticLocatorAgentBridge.ResolveOutcome semantic = SemanticLocatorAgentBridge.resolve(snapshot);
        Map<String, Object> semanticPayload = SemanticLocatorAgentBridge.toPayload(semantic);
        LocatorRanker.ScoredLocator rankedBest = item.selection().selected();
        Map<String, Object> best = locatorCandidate(rankedBest, snapshot);
        String shaftCode = (String) best.get("shaftLocatorCode");
        if (semantic.resolution().isPresent()) {
            LocatorCandidate preferred = preferredCandidate(snapshot, semantic.resolution().get().strategy().name());
            if (preferred != null) {
                best = locatorCandidateFrom(preferred, snapshot, rankedBest.score(), rankedBest.breakdown());
                shaftCode = (String) best.get("shaftLocatorCode");
            }
        } else if (semantic.ambiguous()) {
            // Do not promote a silent ranked pick as the semantic recommendation.
            best = new LinkedHashMap<>(best);
            best.put("semanticSuppressed", true);
            best.put("reason", "Ambiguous semantic target; explicit review/scope required.");
        }
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("tagName", snapshot.tagName());
        payload.put("role", snapshot.role());
        payload.put("accessibleName", snapshot.accessibleName());
        payload.put("label", snapshot.label());
        payload.put("text", item.text());
        payload.put("intentScore", item.intentScore());
        payload.put("bestLocator", best);
        payload.put("alternativeLocators", item.selection().alternatives().stream()
                .map(alternative -> locatorCandidate(alternative, snapshot))
                .toList());
        payload.put("shaftLocatorCode", shaftCode);
        payload.put("semanticResolution", semanticPayload);
        return Map.copyOf(payload);
    }

    private static LocatorCandidate preferredCandidate(ElementSnapshot snapshot, String engineStrategy) {
        for (LocatorCandidate candidate : snapshot.locatorCandidates()) {
            if (candidate.strategy().name().equalsIgnoreCase(engineStrategy)
                    || ("ACCESSIBLE_NAME".equalsIgnoreCase(engineStrategy)
                    && candidate.strategy() == LocatorCandidate.LocatorStrategy.ACCESSIBLE_NAME)
                    || ("TEST_ID".equalsIgnoreCase(engineStrategy)
                    && candidate.strategy() == LocatorCandidate.LocatorStrategy.TEST_ID)) {
                return candidate;
            }
        }
        // TEXT has no capture enum — fall through to ACCESSIBLE_NAME / LABEL candidates.
        if ("TEXT".equalsIgnoreCase(engineStrategy)) {
            for (LocatorCandidate candidate : snapshot.locatorCandidates()) {
                if (candidate.strategy() == LocatorCandidate.LocatorStrategy.ACCESSIBLE_NAME
                        || candidate.strategy() == LocatorCandidate.LocatorStrategy.LABEL) {
                    return candidate;
                }
            }
        }
        return null;
    }

    private static Map<String, Object> locatorCandidate(LocatorRanker.ScoredLocator scored, ElementSnapshot target) {
        return locatorCandidateFrom(scored.candidate(), target, scored.score(), scored.breakdown());
    }

    private static Map<String, Object> locatorCandidateFrom(
            LocatorCandidate locator, ElementSnapshot target, int score, List<String> breakdown) {
        Map<String, Object> values = new LinkedHashMap<>();
        values.put("strategy", locator.strategy().name());
        values.put("expression", locator.expression());
        values.put("score", score);
        values.put("scoreBreakdown", breakdown);
        values.put("shaftLocatorCode", locatorCode(locator, target));
        return Map.copyOf(values);
    }

    // Package-private so PlannerService (test_plan_explore) can render the same SHAFT.GUI.Locator
    // code snippets for candidate locators discovered while crawling.
    //
    // Issue #4279: priority order per the unified 3-tier generation policy (LocatorPolicy, #4271/
    // #4277) -- a unique/stable/human-authored id first, then a self-verified ARIA role, then a
    // self-verified relative XPath; a plain Selenium By.xpath is a last resort. Intent-based smart
    // locators (SHAFT.GUI.Locator.clickableField/inputField) are never generated here.
    //
    // ID routes through the real LocatorPolicy.plan(...) tier-1 gate (unique, stable, non-
    // autogenerated, no stray quote) instead of unconditionally emitting hasId(...): true reuse, no
    // re-derived copy of that gate. TEST_ID/CSS/NAME never had a tier of their own in the policy, and
    // plan() requires a non-blank candidate.replayXpath() for tier 3, which locators() (below) never
    // sets -- so plan() always returns empty for them and they fall to the same non-banned generic
    // XPath builder used for ACCESSIBLE_NAME/LABEL/unmapped ROLE.
    //
    // ROLE deliberately still renders via this file's own ariaRole()+hasRole() below rather than
    // LocatorPolicy.plan: that requires candidate.roleXpathVerified() (self-verified against a
    // *live* DOM via Selenium), which this class can never truthfully set -- it only inspects a
    // static Jsoup parse (locators(), below), never a live browser session. Routing ROLE through
    // LocatorPolicy would make tier 2 permanently unreachable here, silently downgrading every
    // role-only element (no id) to the generic builder fallback for no safety gain, since hasRole(...)
    // was never a banned raw factory to begin with. This keeps a second copy of the ariaRole mapping
    // (tracked in #4279) rather than fabricate a verification signal BrowserService doesn't have.
    static String locatorCode(LocatorCandidate candidate, ElementSnapshot target) {
        String expression = candidate.expression();
        return switch (candidate.strategy()) {
            case ROLE -> {
                Role ariaRole = ariaRole(target.role());
                yield ariaRole != null
                        ? "SHAFT.GUI.Locator.hasRole(Role." + ariaRole.name() + ").build()"
                        : xpathLocatorCode(candidate.strategy(), target, expression);
            }
            case ACCESSIBLE_NAME, LABEL -> xpathLocatorCode(candidate.strategy(), target, expression);
            case TEST_ID, CSS, ID, NAME -> LocatorPolicy.plan(target, candidate)
                    .map(LocatorPolicy.LocatorPlan::source)
                    .orElseGet(() -> xpathLocatorCode(candidate.strategy(), target, expression));
            case XPATH -> "By.xpath(\"" + javaString(expression) + "\")";
        };
    }

    /**
     * Maps a raw ARIA role string (as captured on {@link ElementSnapshot#role()}) to one of the
     * 14 {@link Role} enum constants, case-insensitively, including the known ARIA-role-name vs.
     * enum-constant-name mismatches ("img" -&gt; IMAGE, "row" -&gt; TABLE_ROW, "cell"/"gridcell"
     * -&gt; TABLE_CELL, "columnheader" -&gt; TABLE_COLUMNHEADER, "grid" -&gt; TABLE). Returns
     * {@code null} when the role has no equivalent (e.g. "searchbox", "" or an unmapped custom
     * role) so callers can fall back to the SHAFT XPath locator builder instead of failing.
     */
    private static Role ariaRole(String rawRole) {
        String normalized = rawRole == null ? "" : rawRole.trim().toLowerCase(Locale.ROOT);
        return switch (normalized) {
            case "button" -> Role.BUTTON;
            case "link" -> Role.LINK;
            case "textbox" -> Role.TEXTBOX;
            case "checkbox" -> Role.CHECKBOX;
            case "radio" -> Role.RADIO;
            case "combobox" -> Role.COMBOBOX;
            case "heading" -> Role.HEADING;
            case "img", "image" -> Role.IMAGE;
            case "list" -> Role.LIST;
            case "listitem" -> Role.LISTITEM;
            case "table", "grid" -> Role.TABLE;
            case "row" -> Role.TABLE_ROW;
            case "cell", "gridcell" -> Role.TABLE_CELL;
            case "columnheader" -> Role.TABLE_COLUMNHEADER;
            default -> null;
        };
    }

    /**
     * Builds a SHAFT XPath {@code LocatorBuilder} chain (second priority after role-based
     * locators) for the {@code ACCESSIBLE_NAME}/{@code LABEL} strategies, and for {@code ROLE}
     * candidates whose raw ARIA role has no {@link Role} enum equivalent. Accessible names are
     * matched via the {@code aria-label} attribute (the same DOM attribute this generator already
     * treats as an accessible-name signal in the {@code XPATH}-strategy fallback candidate built
     * by {@link #locators}); associated {@code <label>} text is matched via {@code containsText}
     * since it is not an attribute of the target element itself.
     */
    private static String xpathLocatorCode(
            LocatorCandidate.LocatorStrategy strategy, ElementSnapshot target, String expression) {
        String tagName = target.tagName().isBlank() ? "*" : target.tagName();
        String name = !target.accessibleName().isBlank() ? target.accessibleName()
                : !target.label().isBlank() ? target.label()
                : expression;
        String predicate = strategy == LocatorCandidate.LocatorStrategy.LABEL
                ? ".containsText(\"" + javaString(name) + "\")"
                : ".hasAttribute(\"aria-label\", \"" + javaString(name) + "\")";
        return "SHAFT.GUI.Locator.hasTagName(\"" + javaString(tagName) + "\")" + predicate + ".build()";
    }

    private static int intentScore(Set<String> tokens, ElementSnapshot snapshot, Element element) {
        if (tokens.isEmpty()) {
            return 1;
        }
        String searchable = String.join(" ", snapshot.tagName(), snapshot.role(), snapshot.accessibleName(),
                snapshot.label(), element.text(), String.join(" ", snapshot.normalizedAttributes().values()))
                .toLowerCase(Locale.ROOT);
        int score = 0;
        for (String token : tokens) {
            if (searchable.contains(token)) {
                score++;
            }
        }
        return score;
    }

    private static List<String> nextTools(String userIntent) {
        LinkedHashSet<String> tools = new LinkedHashSet<>();
        String intent = text(userIntent).toLowerCase(Locale.ROOT);
        tools.add("browser_get_page_dom");
        tools.add("browser_take_screenshot");
        tools.add("shaft_guide_search");
        if (intent.contains("type") || intent.contains("enter") || intent.contains("fill")) {
            tools.add("element_type");
        }
        if (intent.isBlank() || intent.contains("click") || intent.contains("tap") || intent.contains("press")
                || intent.contains("open") || intent.contains("select")) {
            tools.add("element_click");
        }
        tools.add("capture_start");
        tools.add("capture_code_blocks");
        tools.add("test_code_guardrails_check");
        return List.copyOf(tools);
    }

    private static Set<String> tokens(String value) {
        LinkedHashSet<String> tokens = new LinkedHashSet<>();
        for (String word : text(value).toLowerCase(Locale.ROOT).split("[^a-z0-9]+", -1)) {
            if (word.length() > 2) {
                tokens.add(word);
            }
        }
        return tokens;
    }

    private static Map<String, String> attributes(Element element) {
        Map<String, String> values = new LinkedHashMap<>();
        for (String name : List.of("id", "name", "type", "role", "aria-label", "title",
                "placeholder", "data-testid", "data-test", "data-qa")) {
            String value = element.attr(name);
            if (!value.isBlank()) {
                values.put(name, value.trim());
            }
        }
        return values;
    }

    private static String role(Element element) {
        String explicit = element.attr("role").trim();
        if (!explicit.isBlank()) {
            return explicit.toLowerCase(Locale.ROOT);
        }
        return switch (element.tagName().toLowerCase(Locale.ROOT)) {
            case "button" -> "button";
            case "a" -> element.hasAttr("href") ? "link" : "";
            case "textarea" -> "textbox";
            case "select" -> "combobox";
            case "input" -> inputRole(element.attr("type"));
            default -> "";
        };
    }

    private static String inputRole(String type) {
        return switch (type == null ? "" : type.toLowerCase(Locale.ROOT)) {
            case "button", "submit", "reset", "image" -> "button";
            case "checkbox" -> "checkbox";
            case "radio" -> "radio";
            case "search" -> "searchbox";
            default -> "textbox";
        };
    }

    // Package-private so PlannerService (test_plan_explore) can reuse the same label association
    // lookup when describing form fields.
    static String label(Document document, Element element) {
        String id = element.id();
        if (!id.isBlank()) {
            for (Element label : document.select("label[for]")) {
                if (id.equals(label.attr("for"))) {
                    return label.text().trim();
                }
            }
        }
        Element parentLabel = element.closest("label");
        return parentLabel == null ? "" : parentLabel.text().trim();
    }

    private static int count(Document document, String cssSelector) {
        try {
            return document.select(cssSelector).size();
        } catch (RuntimeException exception) {
            return 0;
        }
    }

    private static int countName(Document document, String role, String accessibleName) {
        int count = 0;
        for (Element element : document.select("button, a[href], input, textarea, select, [role], [aria-label]")) {
            if (role(element).equals(role) && firstText(element.attr("aria-label"), element.attr("title"),
                    element.attr("alt"), label(document, element), element.attr("placeholder"), element.text())
                    .equals(accessibleName)) {
                count++;
            }
        }
        return count;
    }

    private static int countAccessibleName(Document document, String accessibleName) {
        int count = 0;
        for (Element element : document.select("button, a[href], input, textarea, select, [role], [aria-label]")) {
            if (firstText(element.attr("aria-label"), element.attr("title"), element.attr("alt"),
                    label(document, element), element.attr("placeholder"), element.text()).equals(accessibleName)) {
                count++;
            }
        }
        return count;
    }

    private static int countLabel(Document document, String label) {
        int count = 0;
        for (Element element : document.select("input, textarea, select")) {
            if (label(document, element).equals(label)) {
                count++;
            }
        }
        return count;
    }

    private static boolean dynamic(String value) {
        String text = text(value).toLowerCase(Locale.ROOT);
        return text.matches(".*[0-9a-f]{8,}.*") || text.matches(".*\\d{5,}.*");
    }

    private static String logicalId(String tag, String accessibleName, Map<String, String> attributes) {
        String seed = firstText(attributes.get("id"), attributes.get("name"), accessibleName, tag);
        return seed.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", "-").replaceAll("(^-|-$)", "");
    }

    private static String firstText(String... values) {
        for (String value : values) {
            String text = text(value);
            if (!text.isBlank()) {
                return text;
            }
        }
        return "";
    }

    private static String trimTo(@Nullable String value, int maxLength) {
        String text = text(value);
        return text.length() <= maxLength ? text : text.substring(0, maxLength);
    }

    private static String text(@Nullable String value) {
        return value == null ? "" : value.trim();
    }

    private static String cssAttribute(String name, String value) {
        return "[" + name + "=\"" + text(value).replace("\\", "\\\\").replace("\"", "\\\"") + "\"]";
    }

    // Package-private so PlannerService (test_plan_explore) can escape fallback locator expressions
    // using the same Java string escaping as the rest of the generated locator code.
    static String javaString(String value) {
        return text(value).replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replace("\r", "\\r")
                .replace("\n", "\\n")
                .replace("\t", "\\t");
    }

    private static String xpathLiteral(String value) {
        String text = text(value);
        if (!text.contains("'")) {
            return "'" + text + "'";
        }
        if (!text.contains("\"")) {
            return "\"" + text + "\"";
        }
        return "concat('" + text.replace("'", "',\"'\",'") + "')";
    }

    private record ScoredElement(
            ElementSnapshot snapshot,
            String text,
            int intentScore,
            LocatorRanker.LocatorSelection selection) {
    }

    /**
     * Nullable-parameter MCP entry point for {@link #setWindowSize(int, int, WindowSizeMode)}.
     *
     * @param width desired window width
     * @param height desired window height
     * @param mode window sizing mode
     */
    @Tool(name = "browser_set_window_size", description = "sets the browser window size; mode is custom with width and height, maximize, or fullscreen")
    public void setWindowSize(@ToolParam(required = false) @Nullable Integer width, @ToolParam(required = false) @Nullable Integer height, @ToolParam(required = false) @Nullable WindowSizeMode mode) {
        setWindowSize(orInt(width, 0), orInt(height, 0), mode);
    }

    /**
     * Nullable-parameter MCP entry point for {@link #getPageDom(int)}.
     *
     * @param maxCharacters maximum DOM characters
     * @return page DOM snapshot
     */
    @Tool(name = "browser_get_page_dom", description = "returns bounded current-page DOM for locator inspection before element_*; dispatches to the active engine")
    public McpPageDomSnapshot getPageDom(@ToolParam(required = false) @Nullable Integer maxCharacters) {
        return getPageDom(orInt(maxCharacters, 0));
    }

    /**
     * Nullable-parameter MCP entry point for {@link #openForIntent(String, String, int, int)}.
     *
     * @param targetUrl URL to open
     * @param userIntent natural-language action goal
     * @param maxCharacters maximum DOM characters
     * @param maxElements maximum element candidates
     * @return DOM orientation and locator candidates
     */
    @Tool(name = "browser_open_intent", description = "opens a URL and returns bounded DOM plus capture-ranked locator candidates for the user intent; dispatches to the active engine")
    public Map<String, Object> openForIntent(
            String targetUrl,
            @ToolParam(required = false) @Nullable String userIntent,
            @ToolParam(required = false) @Nullable Integer maxCharacters,
            @ToolParam(required = false) @Nullable Integer maxElements) {
        return openForIntent(targetUrl, orEmpty(userIntent), orInt(maxCharacters, 0), orInt(maxElements, 0));
    }

    /**
     * Nullable-parameter MCP entry point for {@link #takeScreenshot(String, boolean)}.
     *
     * @param outputPath optional output path
     * @param includeBase64 whether to include base64 PNG bytes
     * @return screenshot result
     */
    @Tool(name = "browser_take_screenshot", description = "takes a PNG screenshot of the current browser viewport; dispatches to the active engine (web, mobile, or Playwright)")
    public McpScreenshotResult takeScreenshot(@ToolParam(required = false) @Nullable String outputPath, @ToolParam(required = false) @Nullable Boolean includeBase64) {
        return takeScreenshot(orEmpty(outputPath), Boolean.TRUE.equals(includeBase64));
    }

    /**
     * Nullable-parameter MCP entry point for {@link #networkRequests(String, int, Integer)}.
     *
     * @param urlFilter optional URL substring filter
     * @param limit maximum transactions
     * @param id optional transaction ID
     * @return transaction list
     */
    @Tool(name = "browser_network_requests", description = "lists the active browser's network transactions without bodies; optional id returns one redacted detail; DevTools trace only, not Playwright")
    public McpNetworkTransactionList networkRequests(@ToolParam(required = false) @Nullable String urlFilter, @ToolParam(required = false) @Nullable Integer limit, @ToolParam(required = false) @Nullable Integer id) {
        return networkRequests(orEmpty(urlFilter), orInt(limit, 0), id);
    }

    /**
     * Nullable-parameter MCP entry point for {@link #route(String, String, String, int, String, Map)}.
     *
     * @param method HTTP method filter
     * @param urlGlob URL glob filter
     * @param url exact URL filter
     * @param responseStatus HTTP status code
     * @param responseBody response payload
     * @param responseHeaders response headers
     * @return route identifier
     */
    @Tool(name = "browser_route", description = "mocks one browser request by method and URL glob and returns the given status, body, and headers; browser_unroute clears every route")
    public String route(
            @ToolParam(required = false) @Nullable String method,
            @ToolParam(required = false) @Nullable String urlGlob,
            @ToolParam(required = false) @Nullable String url,
            @ToolParam(required = false) @Nullable Integer responseStatus,
            @ToolParam(required = false) @Nullable String responseBody,
            @ToolParam(required = false) @Nullable Map<String, String> responseHeaders) {
        return route(orEmpty(method), orEmpty(urlGlob), orEmpty(url), orInt(responseStatus, 200),
                orEmpty(responseBody), orMap(responseHeaders));
    }

    private static String orEmpty(@Nullable String v) { return java.util.Objects.requireNonNullElse(v, ""); }
    private static int orInt(@Nullable Integer v, int d) { return java.util.Objects.requireNonNullElse(v, d); }
    private static <K, V> Map<K, V> orMap(@Nullable Map<K, V> v) { return v == null ? Map.of() : v; }
}
