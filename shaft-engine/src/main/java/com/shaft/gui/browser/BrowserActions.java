package com.shaft.gui.browser;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.shaft.tools.io.internal.FailureTraceReporter;
import com.shaft.driver.SHAFT;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.driver.internal.FluentWebDriverAction;
import com.shaft.driver.internal.WizardHelpers;
import com.shaft.enums.internal.NavigationAction;
import com.shaft.enums.internal.Screenshots;
import com.shaft.gui.browser.internal.BrowserNetworkInterceptionRule;
import com.shaft.gui.browser.internal.BidiNetworkActivitySource;
import com.shaft.gui.browser.internal.BrowserEmulationManager;
import com.shaft.gui.browser.internal.HarReplayRules;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.driver.BrowserConsoleMessage;
import com.shaft.gui.driver.NetworkTransaction;
import com.shaft.tools.io.ReportManager;
import com.shaft.gui.browser.internal.BrowserContractReplay;
import com.shaft.tools.io.internal.HttpContractRecorder;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.RuntimeGuiBridge;
import com.shaft.validation.accessibility.AccessibilityActions;
import com.shaft.validation.internal.WebDriverBrowserValidationsBuilder;
import io.appium.java_client.remote.SupportsContextSwitching;
import io.qameta.allure.Step;
import org.openqa.selenium.*;
import org.openqa.selenium.remote.http.HttpRequest;
import org.openqa.selenium.remote.http.HttpResponse;

import java.util.*;
import java.util.NoSuchElementException;
import java.util.function.Predicate;
import java.util.function.Supplier;

/**
 * Provides a fluent API for performing browser-level actions such as navigation, window management,
 * cookie handling, network interception, and accessibility validation. Instances are typically
 * obtained via {@code driver.browser()} on a {@link com.shaft.driver.SHAFT.GUI.WebDriver} instance.
 *
 * <p>Example usage:
 * <pre>{@code
 * SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver();
 * driver.browser()
 *       .navigateToURL("https://example.com")
 *       .and().maximizeWindow();
 * }</pre>
 */
@SuppressWarnings({"unused", "UnusedReturnValue"})
public class BrowserActions extends FluentWebDriverAction implements com.shaft.gui.driver.BrowserActionsContract {

    static {
        RuntimeGuiBridge.registerWindowMaximizer(helper -> new BrowserActions((DriverFactoryHelper) helper).maximizeWindow());
    }

    /**
     * Creates a new {@code BrowserActions} instance and initializes the underlying driver
     * using the framework's default driver factory configuration.
     */
    public BrowserActions() {
        initialize();
        activateBrowserEvidenceOwner();
    }

    /**
     * Creates a new {@code BrowserActions} instance wrapping the provided {@link WebDriver}.
     *
     * @param driver the {@link WebDriver} instance to use for browser actions
     */
    public BrowserActions(WebDriver driver) {
        initialize(driver);
        FailureTraceReporter.activateBrowserEvidenceOwner(driver);
    }

    /**
     * Creates a new {@code BrowserActions} instance wrapping the provided {@link WebDriver},
     * with control over whether reporting output is suppressed.
     *
     * @param driver   the {@link WebDriver} instance to use for browser actions
     * @param isSilent when {@code true}, step reporting is suppressed for this instance
     */
    public BrowserActions(WebDriver driver, boolean isSilent) {
        initialize(driver, isSilent);
        FailureTraceReporter.activateBrowserEvidenceOwner(driver);
    }

    /**
     * Creates a new {@code BrowserActions} instance backed by an existing {@link DriverFactoryHelper}.
     * Use this constructor when integrating with the internal driver lifecycle management.
     *
     * @param helper the {@link DriverFactoryHelper} that manages the underlying driver instance
     */
    public BrowserActions(DriverFactoryHelper helper) {
        initialize(helper);
        activateBrowserEvidenceOwner();
    }

    @Override
    public BrowserActions and() {
        return this;
    }

    /** @return cohesive network observation, mocking, replay, and emulation actions */
    @Override
    public NetworkActions network() {
        return new NetworkActions(this);
    }

    /** Returns an immutable snapshot of BiDi network transactions captured for this driver session. */
    public List<NetworkTransaction> capturedNetworkTransactions() {
        WebDriver driver = driverFactoryHelper == null ? null : driverFactoryHelper.getDriver();
        return BidiNetworkActivitySource.snapshotTransactions(driver);
    }

    @Override
    public DialogActions dialog() {
        return new DialogActions(this);
    }

    @Override
    public ContextActions context() {
        return new ContextActions(this);
    }

    @Override
    public StorageActions storage() {
        return new StorageActions(this);
    }

    @Override
    public ConsoleActions console() {
        return new ConsoleActions(this);
    }

    @Override
    public ScriptActions script() {
        return new ScriptActions(this);
    }

    @Override
    public PermissionActions permissions() {
        return new PermissionActions(this);
    }

    @Override
    public AuthenticationActions authentication() {
        return new AuthenticationActions(this);
    }

    @Override
    public DownloadActions downloads() {
        return new DownloadActions(this);
    }

    @Override
    public EmulationActions emulation() {
        return new EmulationActions(this);
    }

    void emulateViewportNamespace(int width, int height) {
        performEmulation("screen", "viewport", width + "x" + height,
                driver -> BrowserEmulationManager.setViewport(driver, width, height));
    }

    void clearViewportEmulationNamespace() {
        performEmulation("screen", "clear-viewport", "", BrowserEmulationManager::clearViewport);
    }

    void emulateScreenSizeNamespace(int width, int height) {
        performEmulation("screen", "screen-size", width + "x" + height,
                driver -> BrowserEmulationManager.setScreenSize(driver, width, height));
    }

    void clearScreenSizeEmulationNamespace() {
        performEmulation("screen", "clear-screen-size", "", BrowserEmulationManager::clearScreenSize);
    }

    void emulateGeolocationNamespace(double latitude, double longitude, double accuracy) {
        performEmulation("location", "geolocation", "<geolocation>",
                driver -> BrowserEmulationManager.setGeolocation(driver, latitude, longitude, accuracy),
                latitude, longitude, accuracy);
    }

    void clearGeolocationEmulationNamespace() {
        performEmulation("location", "clear-geolocation", "", BrowserEmulationManager::clearGeolocation);
    }

    void emulateTimezoneNamespace(String timezoneId) {
        performEmulation("location", "timezone", timezoneId, driver -> BrowserEmulationManager.setTimezone(driver, timezoneId));
    }

    void clearTimezoneEmulationNamespace() {
        performEmulation("location", "clear-timezone", "", BrowserEmulationManager::clearTimezone);
    }

    void emulateLocaleNamespace(String locale) {
        performEmulation("location", "locale", locale, driver -> BrowserEmulationManager.setLocale(driver, locale));
    }

    void clearLocaleEmulationNamespace() {
        performEmulation("location", "clear-locale", "", BrowserEmulationManager::clearLocale);
    }

    void emulateUserAgentNamespace(String userAgent) {
        performEmulation("runtime", "user-agent", "", driver -> BrowserEmulationManager.setUserAgent(driver, userAgent),
                userAgent);
    }

    void clearUserAgentEmulationNamespace() {
        performEmulation("runtime", "clear-user-agent", "", BrowserEmulationManager::clearUserAgent);
    }

    void disableScriptingEmulationNamespace() {
        performEmulation("runtime", "disable-scripting", "", BrowserEmulationManager::disableScripting);
    }

    void clearScriptingEmulationNamespace() {
        performEmulation("runtime", "clear-scripting", "", BrowserEmulationManager::clearScriptingOverride);
    }

    void emulateMediaTypeNamespace(com.shaft.gui.driver.EmulatedMediaType mediaType) {
        performEmulation("media", "type", String.valueOf(mediaType),
                driver -> BrowserEmulationManager.setMediaType(driver, mediaType));
    }

    void emulateColorSchemeNamespace(com.shaft.gui.driver.EmulatedColorScheme colorScheme) {
        performEmulation("media", "color-scheme", String.valueOf(colorScheme),
                driver -> BrowserEmulationManager.setColorScheme(driver, colorScheme));
    }

    void emulateReducedMotionNamespace(com.shaft.gui.driver.EmulatedReducedMotion reducedMotion) {
        performEmulation("media", "reduced-motion", String.valueOf(reducedMotion),
                driver -> BrowserEmulationManager.setReducedMotion(driver, reducedMotion));
    }

    void resetMediaEmulationNamespace() {
        performEmulation("media", "reset", "", BrowserEmulationManager::resetMedia);
    }

    private void performEmulation(String category, String operation, String locator,
                                  java.util.function.Consumer<WebDriver> action, Object... sensitiveValues) {
        BrowserActionsSupport.performEmulation(driverFactoryHelper, category, operation, locator, action, sensitiveValues);
    }

    private void activateBrowserEvidenceOwner() {
        BrowserActionsSupport.activateBrowserEvidenceOwner(driverFactoryHelper);
    }

    List<com.shaft.gui.driver.BrowserDownload> downloadedFilesNamespace(DownloadActions owner) {
        return queryDownloads("all", "", () -> downloadedFiles(owner, requireDownloadsSupport("all")));
    }

    private List<com.shaft.gui.driver.BrowserDownload> downloadedFiles(DownloadActions owner, HasDownloads downloads) {
        return downloads.getDownloadedFiles().stream()
                .sorted(Comparator.comparingLong(HasDownloads.DownloadedFile::getCreationTime)
                        .thenComparingLong(HasDownloads.DownloadedFile::getLastModifiedTime)
                        .thenComparing(HasDownloads.DownloadedFile::getName))
                .map(file -> (com.shaft.gui.driver.BrowserDownload) new SeleniumBrowserDownload(file, owner, downloads))
                .toList();
    }

    com.shaft.gui.driver.BrowserDownload waitForDownloadedFileNamespace(DownloadActions owner,
                                                                         Predicate<com.shaft.gui.driver.BrowserDownload> predicate,
                                                                         Runnable trigger) {
        return queryDownloads("wait-for", "", () -> BrowserActionsSupport.waitForDownloadedFile(
                driverFactoryHelper, predicate, trigger,
                downloads -> file -> new SeleniumBrowserDownload(file, owner, downloads)));
    }

    com.shaft.gui.driver.BrowserDownload latestDownloadedFileNamespace(DownloadActions owner) {
        return queryDownloads("latest", "", () -> {
            List<com.shaft.gui.driver.BrowserDownload> files = downloadedFiles(owner, requireDownloadsSupport("latest"));
            if (files.isEmpty()) {
                throw new NoSuchElementException("No completed browser downloads are available.");
            }
            return files.getLast();
        });
    }

    void clearDownloadedFilesNamespace() {
        queryDownloads("clear", "", () -> {
            requireDownloadsSupport("clear").deleteDownloadableFiles();
            return null;
        });
    }

    private HasDownloads requireDownloadsSupport(String operation) {
        return BrowserActionsSupport.requireDownloadsSupport(driverFactoryHelper, operation);
    }

    private <T> T queryDownloads(String operation, String locator, Supplier<T> action) {
        return BrowserActionsSupport.queryDownloads(driverFactoryHelper, operation, locator, action);
    }

    void requireContextSupport(String operation) {
        BrowserActionsSupport.requireContextSupport(driverFactoryHelper, operation);
    }

    boolean isCurrentAlertPresent() {
        return BrowserActionsSupport.isCurrentAlertPresent(driverFactoryHelper);
    }

    void performNamespace(String category, String operation, Runnable action) {
        BrowserActionsSupport.performNamespace(driverFactoryHelper, category, operation, action);
    }

    <T> T queryNamespace(String category, String operation, Supplier<T> action) {
        return BrowserActionsSupport.queryNamespace(driverFactoryHelper, category, operation, "", action);
    }

    <T> T queryNamespace(String category, String operation, String locator, Supplier<T> action) {
        return BrowserActionsSupport.queryNamespace(driverFactoryHelper, category, operation, locator, action);
    }

    void saveStorageStateNamespace(String filePath) {
        queryNamespace("storage", "save-state", filePath, () -> {
            BrowserActionsSupport.requireStorageSupport(driverFactoryHelper, "save state");
            saveStorageState(filePath);
            return null;
        });
    }

    void loadStorageStateNamespace(String filePath) {
        queryNamespace("storage", "load-state", filePath, () -> {
            BrowserActionsSupport.requireStorageSupport(driverFactoryHelper, "load state");
            loadStorageState(filePath);
            return null;
        });
    }

    String getStorageValue(String scope, String key) {
        return BrowserActionsSupport.getStorageValue(driverFactoryHelper, scope, key);
    }

    void setStorageValue(String scope, String key, String value) {
        BrowserActionsSupport.setStorageValue(driverFactoryHelper, scope, key, value);
    }

    void removeStorageValue(String scope, String key) {
        BrowserActionsSupport.removeStorageValue(driverFactoryHelper, scope, key);
    }

    void clearStorage(String scope) {
        BrowserActionsSupport.clearStorage(driverFactoryHelper, scope);
    }

    List<BrowserConsoleMessage> consoleMessages(String operation, boolean errorsOnly) {
        return BrowserActionsSupport.consoleMessages(driverFactoryHelper, operation, errorsOnly);
    }

    void clearConsoleNamespace() {
        BrowserActionsSupport.clearConsoleNamespace(driverFactoryHelper);
    }

    Object evaluateScriptNamespace(boolean asynchronous, boolean hasArgument, String script, Object argument) {
        return BrowserActionsSupport.evaluateScriptNamespace(
                driverFactoryHelper, asynchronous, hasArgument, script, argument);
    }

    void registerBasicAuthenticationNamespace(String origin, String username, String password) {
        BrowserActionsSupport.registerBasicAuthenticationNamespace(driverFactoryHelper, origin, username, password);
    }

    void navigateWithBasicAuthenticationNamespace(String url, String username, String password) {
        BrowserActionsSupport.navigateWithBasicAuthenticationNamespace(
                driverFactoryHelper, url, username, password, this::navigateToURL);
    }

    void clearAuthenticationNamespace() {
        BrowserActionsSupport.clearAuthenticationNamespace(driverFactoryHelper);
    }

    void setPermissionsNamespace(String stateName, String origin, String... permissionNames) {
        BrowserActionsSupport.setPermissionsNamespace(driverFactoryHelper, stateName, origin, permissionNames);
    }

    void clearPermissionsNamespace() {
        BrowserActionsSupport.clearPermissionsNamespace(driverFactoryHelper);
    }

    String currentContextNamespace() {
        return BrowserActionsSupport.queryContext(
                driverFactoryHelper, "current", "", SupportsContextSwitching::getContext);
    }

    List<String> contextHandlesNamespace() {
        return BrowserActionsSupport.queryContext(
                driverFactoryHelper, "handles", "", contextDriver -> new ArrayList<>(contextDriver.getContextHandles()));
    }

    void switchContextNamespace(String requestedContext) {
        BrowserActionsSupport.queryContext(driverFactoryHelper, "switch-to", requestedContext, contextDriver -> {
            contextDriver.context(requestedContext);
            return contextDriver.getContext();
        });
    }

    void requireNetworkNamespaceSupport(String operation) {
        BrowserActionsSupport.requireNetworkNamespaceSupport(driverFactoryHelper, operation);
    }

    void startNetworkContractRecording(String contractFilePath, String... urlContains) {
        BrowserActionsSupport.initializeNetworkContract(driverFactoryHelper, "contract recording",
                () -> HttpContractRecorder.startRecording(contractFilePath, urlContains));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract recording.");
    }

    void startNetworkContractAssertion(String contractFilePath, String... urlContains) {
        BrowserActionsSupport.initializeNetworkContract(driverFactoryHelper, "contract assertion",
                () -> HttpContractRecorder.startAssertMode(contractFilePath, urlContains));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract assertion mode.");
    }

    void startNetworkContractVerification(String contractFilePath, String... urlContains) {
        BrowserActionsSupport.initializeNetworkContract(driverFactoryHelper, "contract verification",
                () -> HttpContractRecorder.startVerifyMode(contractFilePath, urlContains));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract verification mode.");
    }

    void performNetworkAction(String operation, Runnable action) {
        BrowserActionsSupport.performNetworkAction(driverFactoryHelper, operation, action);
    }

    NetworkInterceptionRequestBuilder<BrowserActions> networkInterceptRequest() {
        try {
            requireNetworkNamespaceSupport("interception");
        } catch (RuntimeException exception) {
            BrowserActionsSupport.recordNetworkInterceptFailure(driverFactoryHelper, exception);
            throw exception;
        }
        return new NetworkInterceptionRequestBuilder<>(this, (rule, message) -> {
            performNetworkAction("intercept-request", () -> registerNetworkInterceptionRule(rule, message));
            return this;
        });
    }

    /**
     * Opens a hard-assertion builder scoped to the current browser state. Any assertion failure
     * immediately stops the test.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().assertThat().title().contains("Dashboard");
     * }</pre>
     *
     * @return a {@link WebDriverBrowserValidationsBuilder} for chaining browser assertions
     */
    @Override
    public WebDriverBrowserValidationsBuilder assertThat() {
        return new WizardHelpers.WebDriverAssertions(driverFactoryHelper).browser();
    }

    /**
     * Opens a soft-assertion (verification) builder scoped to the current browser state.
     * Failures are collected and reported at the end of the test rather than stopping it immediately.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().verifyThat().title().contains("Dashboard");
     * }</pre>
     *
     * @return a {@link WebDriverBrowserValidationsBuilder} for chaining browser verifications
     */
    @Override
    public WebDriverBrowserValidationsBuilder verifyThat() {
        return new WizardHelpers.WebDriverVerifications(driverFactoryHelper).browser();
    }

    /**
     * Attempts to capture a page snapshot archive in the format of a .mht file
     * Works only for Chromium based driver instances
     * For other driver types attempts to attach the current page source (for web)
     * or accessibility tree (for mobile)
     *
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions capturePageSnapshot() {
        var serializedPageData = browserActionsHelper.capturePageSnapshot(driverFactoryHelper.getDriver());
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), serializedPageData);
        return this;
    }

    /**
     * Gets the current page URL and returns it as a string
     *
     * @return the URL that's currently open in the current page
     */
    @Override
    public String getCurrentURL() {
        return BrowserActionsSupport.readReportedWindowAttribute(driverFactoryHelper, browserActionsHelper, WebDriver::getCurrentUrl);
    }

    /**
     * Gets the current window title and returns it as a string
     *
     * @return the title of the current window
     */
    @Override
    public String getCurrentWindowTitle() {
        return BrowserActionsSupport.readReportedWindowAttribute(driverFactoryHelper, browserActionsHelper, WebDriver::getTitle);
    }

    /**
     * Gets the current page source and returns it as a string
     *
     * @return the source of the current page
     */
    @Override
    public String getPageSource() {
        var pageSource = "";
        try {
            pageSource = driverFactoryHelper.getDriver().getPageSource();
            browserActionsHelper.passAction(driverFactoryHelper.getDriver(), pageSource);
        } catch (JavascriptException javascriptException) {
            //try again
            JavaScriptWaitManager.waitForLazyLoading(driverFactoryHelper.getDriver());
            return getPageSource();
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driverFactoryHelper.getDriver(), pageSource, rootCauseException);
        }
        return pageSource;
    }

    /**
     * Gets the current window handle and returns it as a string
     *
     * @return the window handle for the current window
     */
    @Override
    public String getWindowHandle() {
        return BrowserActionsSupport.readReportedWindowAttribute(driverFactoryHelper, browserActionsHelper, WebDriver::getWindowHandle);
    }

    /**
     * Gets the current window position and returns it as a string
     *
     * @return the position of the current window
     */
    @Override
    public String getWindowPosition() {
        return BrowserActionsSupport.readReportedWindowAttribute(driverFactoryHelper, browserActionsHelper,
                driver -> driver.manage().window().getPosition().toString());
    }

    /**
     * Gets the current window size and returns it as a string
     *
     * @return the size of the current window
     */
    @Override
    public String getWindowSize() {
        return BrowserActionsSupport.readReportedWindowAttribute(driverFactoryHelper, browserActionsHelper,
                driver -> driver.manage().window().getSize().toString());
    }

    /**
     * Gets the current window size and returns it as a string
     *
     * @return the height of the current window
     */
    @Override
    public String getWindowHeight() {
        return BrowserActionsSupport.readWindowDimension(driverFactoryHelper, browserActionsHelper, Dimension::getHeight);
    }

    /**
     * Gets the current window size and returns it as a string
     *
     * @return the width of the current window
     */
    @Override
    public String getWindowWidth() {
        return BrowserActionsSupport.readWindowDimension(driverFactoryHelper, browserActionsHelper, Dimension::getWidth);
    }

    /**
     * Navigates to targetUrl in case the current URL is different, else refreshes
     * the current page
     *
     * @param targetUrl a string that represents the URL that you wish to navigate
     *                  to
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions navigateToURL(String targetUrl) {
        return navigateToURL(targetUrl, targetUrl);
    }

    /**
     * Navigates to the specified URL by opening it in a new browser tab or a new browser window,
     * depending on the provided {@link WindowType}. The driver focus switches to the newly opened context.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().navigateToURL("https://example.com", WindowType.TAB);
     * }</pre>
     *
     * @param targetUrl  a string representing the URL to navigate to
     * @param windowType the type of new context to open — either {@link WindowType#TAB} or {@link WindowType#WINDOW}
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions navigateToURL(String targetUrl, WindowType windowType) {
        BrowserActionsSupport.navigateToNewWindow(driverFactoryHelper, browserActionsHelper, targetUrl, windowType);
        return this;
    }

    /**
     * Opens the target URL in a new browser tab and switches focus to it.
     *
     * @param targetUrl target URL to open
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions openNewTab(String targetUrl) {
        return navigateToURL(targetUrl, WindowType.TAB);
    }

    /**
     * Opens the target URL in a new browser window and switches focus to it.
     *
     * @param targetUrl target URL to open
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions openNewWindow(String targetUrl) {
        return navigateToURL(targetUrl, WindowType.WINDOW);
    }

    /**
     * Navigates to targetUrl in case the current URL is different, else refreshes
     * the current page. Waits for successfully navigating to the final url after
     * redirection.
     *
     * @param targetUrl                 a string that represents the URL that you
     *                                  wish to navigate to
     * @param targetUrlAfterRedirection a string that represents a part of the url
     *                                  that should be present after redirection,
     *                                  this string is used to confirm successful
     *                                  navigation
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions navigateToURL(String targetUrl, String targetUrlAfterRedirection) {
        BrowserActionsSupport.navigateToURL(driverFactoryHelper, browserActionsHelper, targetUrl, targetUrlAfterRedirection);
        return this;
    }

    private void forceStopCurrentNavigation() {
        BrowserActionsSupport.forceStopCurrentNavigation(driverFactoryHelper);
    }

    /**
     * Navigates to targetUrl using basic authentication in case the current URL
     * is different, else refreshes the current page. Waits for successfully
     * navigating to the final url after redirection.
     * <p>
     * Note: Basic authentication is supported only on Chrome and Firefox browsers,
     * for other browsers the username and password will be embedded in the URL as
     * follows: http://username:password@the_rest_of_the_url and a warning will be
     * logged
     *
     * @param targetUrl                    a string that represents the URL that you
     *                                     wish to navigate to
     * @param username                     the username to be used for basic
     *                                     authentication
     * @param password                     the password to be used for basic
     *                                     authentication
     * @param targetUrlAfterAuthentication a string that represents a part of the
     *                                     url that should be present after
     *                                     redirection, this string is used to confirm successful
     *                                     navigation
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions navigateToURLWithBasicAuthentication(String targetUrl, String username, String password, String targetUrlAfterAuthentication) {
        String resolvedUrl = BrowserActionsSupport.resolveBasicAuthNavigationUrl(
                driverFactoryHelper, browserActionsHelper, targetUrl, username, password);
        return navigateToURL(resolvedUrl, targetUrlAfterAuthentication);
    }

    /**
     * Navigates one step back from the browsers history
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions navigateBack() {
        return performNavigationAction(NavigationAction.BACK);
    }

    /**
     * Navigates one step forward from the browsers history
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions navigateForward() {
        return performNavigationAction(NavigationAction.FORWARD);
    }

    /**
     * Attempts to refresh the current page
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions refreshCurrentPage() {
        return performNavigationAction(NavigationAction.REFRESH);
    }

    private BrowserActions performNavigationAction(NavigationAction navigationAction) {
        BrowserActionsSupport.performNavigationAction(driverFactoryHelper, browserActionsHelper, navigationAction);
        return this;
    }


    /**
     * Closes the current browser window
     */
    @Override
    public void closeCurrentWindow() {
        driverFactoryHelper.closeDriver();
    }

    /**
     * Maximizes current window size based on screen size minus 5%
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions maximizeWindow() {
        BrowserActionsSupport.maximizeWindow(driverFactoryHelper, browserActionsHelper, this::fullScreenWindow);
        return this;
    }

    /**
     * Resizes the current window size based on the provided width and height
     *
     * @param width  the desired new width of the target window
     * @param height the desired new height of the target window
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions setWindowSize(int width, int height) {
        BrowserActionsSupport.setWindowSize(driverFactoryHelper, browserActionsHelper, width, height);
        return this;
    }

    /**
     * Intercepts outgoing HTTP requests matching the given predicate and replaces the actual
     * network response with the provided {@link HttpResponse}. Only supported for drivers that
     * implement {@link org.openqa.selenium.devtools.HasDevTools}.
     *
     * <p>Example:
     * <pre>{@code
     * HttpResponse mocked = new HttpResponse();
     * mocked.setStatus(200);
     * driver.browser().mock(req -> req.getUri().contains("/api/user"), mocked);
     * }</pre>
     *
     * @param requestPredicate a {@link Predicate} that identifies which requests should be intercepted
     * @param mockedResponse   the {@link HttpResponse} to return instead of the real network response
     * @return a self-reference to be used to chain actions
     */
    @Step("Mock HTTP Request")
    @Override
    public BrowserActions mock(Predicate<HttpRequest> requestPredicate, HttpResponse mockedResponse) {
        return internalIntercept(requestPredicate, mockedResponse);
    }

    /**
     * Starts a fluent browser network interception builder.
     *
     * <p>This path is Selenium DevTools, not BiDi {@code network.addIntercept}. It is web and WebView
     * only. A native Appium session needs an out-of-band proxy. A driver that is not
     * {@link org.openqa.selenium.devtools.HasDevTools} is refused.</p>
     *
     * <p>The configured rule is scoped to the current WebDriver session and is cleared automatically
     * when the driver closes. Call {@link #clearNetworkInterceptors()} to remove all active rules
     * earlier. Only drivers that implement {@link org.openqa.selenium.devtools.HasDevTools} support
     * network interception.</p>
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser()
     *       .interceptRequest()
     *       .get()
     *       .urlContains("/api/users")
     *       .respond()
     *       .statusCode(200)
     *       .jsonBody("{\"ok\":true}")
     *       .perform();
     * }</pre>
     *
     * @return a browser network interception request builder
     */
    @Override
    public NetworkInterceptionRequestBuilder<BrowserActions> interceptRequest() {
        return new NetworkInterceptionRequestBuilder<>(this, this::registerNetworkInterceptionRule);
    }

    /**
     * Starts recording selected browser traffic into an HTTP contract.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().startContractRecording("src/test/resources/contracts/checkout.json", "/api/checkout");
     * driver.browser().navigateToURL("https://shop.example/checkout");
     * SHAFT.Contracts.stopRecording();
     * }</pre>
     *
     * @param contractFilePath destination JSON contract path
     * @param urlContains optional URL fragments used to select recorded traffic
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions startContractRecording(String contractFilePath, String... urlContains) {
        if (!driverFactoryHelper.startBrowserNetworkObservation()) {
            browserActionsHelper.passAction(driverFactoryHelper.getDriver(),
                    "HTTP contract recording is unsupported by this driver.");
            return this;
        }
        HttpContractRecorder.startRecording(contractFilePath, urlContains);
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract recording.");
        return this;
    }

    /**
     * Starts hard-assert validation of live browser responses against an HTTP contract.
     *
     * @param contractFilePath source JSON contract path
     * @param urlContains optional URL fragments used to select validated traffic
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions assertContract(String contractFilePath, String... urlContains) {
        if (!driverFactoryHelper.startBrowserNetworkObservation()) {
            browserActionsHelper.passAction(driverFactoryHelper.getDriver(),
                    "HTTP contract assertion is unsupported by this driver.");
            return this;
        }
        HttpContractRecorder.startAssertMode(contractFilePath, urlContains);
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract assertion mode.");
        return this;
    }

    /**
     * Starts soft-verify validation of live browser responses against an HTTP contract.
     *
     * @param contractFilePath source JSON contract path
     * @param urlContains optional URL fragments used to select validated traffic
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions verifyContract(String contractFilePath, String... urlContains) {
        if (!driverFactoryHelper.startBrowserNetworkObservation()) {
            browserActionsHelper.passAction(driverFactoryHelper.getDriver(),
                    "HTTP contract verification is unsupported by this driver.");
            return this;
        }
        HttpContractRecorder.startVerifyMode(contractFilePath, urlContains);
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Started HTTP contract verification mode.");
        return this;
    }

    /**
     * Replays recorded contract responses through the browser network interceptor.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().replayContract("src/test/resources/contracts/checkout.json");
     * driver.browser().navigateToURL("https://shop.example/checkout");
     * }</pre>
     *
     * @param contractFilePath source JSON contract path
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions replayContract(String contractFilePath) {
        BrowserContractReplay.browserReplayRules(contractFilePath)
                .forEach(rule -> driverFactoryHelper.registerBrowserNetworkInterceptionRule(rule));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Loaded HTTP contract replay rules.");
        return this;
    }

    /**
     * Replays recorded HAR (HTTP Archive) responses through the browser network interceptor.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().routeFromHar("src/test/resources/har/checkout.har");
     * driver.browser().navigateToURL("https://shop.example/checkout");
     * }</pre>
     *
     * @param harFilePath path to a HAR 1.2 JSON file
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions routeFromHar(String harFilePath) {
        HarReplayRules.buildRules(harFilePath)
                .forEach(rule -> driverFactoryHelper.registerBrowserNetworkInterceptionRule(rule));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Loaded HAR replay rules.");
        return this;
    }

    /**
     * Intercepts outgoing HTTP requests matching the given predicate and substitutes the real
     * network response with the provided {@link HttpResponse}. Functionally equivalent to
     * {@link #mock(Predicate, HttpResponse)} but semantically named for interception use-cases.
     * Only supported for drivers that implement {@link org.openqa.selenium.devtools.HasDevTools}.
     *
     * <p>Example:
     * <pre>{@code
     * HttpResponse stubbed = new HttpResponse();
     * stubbed.setStatus(503);
     * driver.browser().intercept(req -> req.getUri().contains("/api/search"), stubbed);
     * }</pre>
     *
     * @param requestPredicate a {@link Predicate} that identifies which requests should be intercepted
     * @param mockedResponse   the {@link HttpResponse} to return instead of the real network response
     * @return a self-reference to be used to chain actions
     */
    @Step("Intercept HTTP Request")
    @Override
    public BrowserActions intercept(Predicate<HttpRequest> requestPredicate, HttpResponse mockedResponse) {
        return internalIntercept(requestPredicate, mockedResponse);
    }

    /**
     * Removes all browser network interception rules registered for the current WebDriver session.
     *
     * @return a self-reference to be used to chain actions
     */
    @Step("Clear Network Interceptors")
    @Override
    public BrowserActions clearNetworkInterceptors() {
        BrowserActionsSupport.clearNetworkInterceptors(driverFactoryHelper, browserActionsHelper);
        return this;
    }

    private BrowserActions internalIntercept(Predicate<HttpRequest> requestPredicate, HttpResponse mockedResponse) {
        BrowserActionsSupport.internalIntercept(driverFactoryHelper, browserActionsHelper, requestPredicate, mockedResponse);
        return this;
    }

    BrowserActions registerNetworkInterceptionRule(BrowserNetworkInterceptionRule rule, String successMessage) {
        BrowserActionsSupport.registerNetworkInterceptionRule(driverFactoryHelper, browserActionsHelper, rule, successMessage);
        return this;
    }

    /**
     * Resize the window to fill the current screen
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions fullScreenWindow() {
        BrowserActionsSupport.fullScreenWindow(driverFactoryHelper, browserActionsHelper, this::maximizeWindow);
        return this;
    }

    /**
     * Switches focus to another window
     *
     * @param nameOrHandle The name of the window or the handle as returned by
     *                     ElementActions.getWindowHandle(WebDriver driver)
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions switchToWindow(String nameOrHandle) {
        BrowserActionsSupport.switchToWindow(driverFactoryHelper, browserActionsHelper, nameOrHandle);
        return this;
    }

    /**
     * Checks whether a browser alert, confirm, or prompt dialog is currently present.
     *
     * @return {@code true} when an alert is present; otherwise {@code false}
     */
    @Override
    public boolean isAlertPresent() {
        return new com.shaft.gui.element.AlertActions(driverFactoryHelper).isAlertPresent();
    }

    /**
     * Accepts the current browser alert, confirm, or prompt dialog.
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions acceptAlert() {
        new com.shaft.gui.element.AlertActions(driverFactoryHelper).acceptAlert();
        return this;
    }

    /**
     * Dismisses the current browser alert, confirm, or prompt dialog.
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions dismissAlert() {
        new com.shaft.gui.element.AlertActions(driverFactoryHelper).dismissAlert();
        return this;
    }

    /**
     * Gets the current browser alert, confirm, or prompt dialog text.
     *
     * @return the alert text
     */
    @Override
    public String getAlertText() {
        return new com.shaft.gui.element.AlertActions(driverFactoryHelper).getAlertText();
    }

    /**
     * Types text into the current browser prompt dialog.
     *
     * @param text text to type into the prompt
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions typeIntoPromptAlert(String text) {
        new com.shaft.gui.element.AlertActions(driverFactoryHelper).typeIntoPromptAlert(text);
        return this;
    }

    /**
     * Adds a cookie to the current browsing context.
     *
     * @param key   The cookie's name
     * @param value The cookie's name
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions addCookie(String key, String value) {
        driverFactoryHelper.getDriver().manage().addCookie(new Cookie(key, value));
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Add Cookie", "Key: " + key + " | Value: ********");
        return this;
    }

    /**
     * Imports API session cookies into the current browser context.
     *
     * @param api the API session to read cookies from
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions importCookiesFrom(SHAFT.API api) {
        return importCookiesFrom(api, null, null);
    }

    /**
     * Imports matching API session cookies into the current browser context.
     *
     * @param api          the API session to read cookies from
     * @param domainFilter optional exact cookie domain filter; pass {@code null} or blank to import every domain
     * @param pathFilter   optional exact cookie path filter; pass {@code null} or blank to import every path
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions importCookiesFrom(SHAFT.API api, String domainFilter, String pathFilter) {
        BrowserActionsSupport.importCookiesFrom(driverFactoryHelper, browserActionsHelper, api, domainFilter, pathFilter);
        return this;
    }

    /**
     * Copies a selected API session header into {@code localStorage}.
     *
     * @param api        the API session to read headers from
     * @param headerName the header name to copy
     * @param storageKey the localStorage key to write
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions importHeaderToLocalStorage(SHAFT.API api, String headerName, String storageKey) {
        BrowserActionsSupport.importHeaderToLocalStorage(driverFactoryHelper, browserActionsHelper, api, headerName, storageKey);
        return this;
    }

    /**
     * Saves the current browser cookies, {@code localStorage}, and {@code sessionStorage} to a JSON file.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().saveStorageState("target/auth-state.json");
     * }</pre>
     *
     * @param filePath target JSON file path
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions saveStorageState(String filePath) {
        BrowserActionsSupport.saveStorageState(driverFactoryHelper, browserActionsHelper, filePath);
        return this;
    }

    /**
     * Loads browser cookies, {@code localStorage}, and {@code sessionStorage} from a JSON file.
     *
     * <p>Navigate to the target origin before loading storage so browser cookie domain rules can apply.
     * Example:
     * <pre>{@code
     * driver.browser()
     *       .navigateToURL("https://example.com")
     *       .and().loadStorageState("target/auth-state.json");
     * }</pre>
     *
     * @param filePath source JSON file path
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions loadStorageState(String filePath) {
        BrowserActionsSupport.loadStorageState(driverFactoryHelper, browserActionsHelper, filePath);
        return this;
    }

    /**
     * Enables offline network mode for DevTools-capable browsers.
     *
     * <p>Unsupported drivers keep the test running and add deterministic trace metadata.
     * Example:
     * <pre>{@code
     * driver.browser().goOffline();
     * }</pre>
     *
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions goOffline() {
        BrowserActionsSupport.goOffline(driverFactoryHelper, browserActionsHelper);
        return this;
    }

    /**
     * Restores default network mode and clears blocked URL patterns for DevTools-capable browsers.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().restoreNetwork();
     * }</pre>
     *
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions restoreNetwork() {
        BrowserActionsSupport.restoreNetwork(driverFactoryHelper, browserActionsHelper);
        return this;
    }

    /**
     * Applies fixed latency and throughput limits for DevTools-capable browsers.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().throttleNetwork(250, 64, 32);
     * }</pre>
     *
     * @param latencyMs    network latency in milliseconds
     * @param downloadKbps download throughput in kilobits per second
     * @param uploadKbps   upload throughput in kilobits per second
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions throttleNetwork(long latencyMs, long downloadKbps, long uploadKbps) {
        BrowserActionsSupport.throttleNetwork(driverFactoryHelper, browserActionsHelper, latencyMs, downloadKbps, uploadKbps);
        return this;
    }

    /**
     * Blocks browser requests matching DevTools URL patterns.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().blockNetworkResources("*.png", "*.jpg");
     * }</pre>
     *
     * @param urlPatterns DevTools URL patterns to block
     * @return a self-reference to be used to chain actions
     */
    public BrowserActions blockNetworkResources(String... urlPatterns) {
        BrowserActionsSupport.blockNetworkResources(driverFactoryHelper, browserActionsHelper, urlPatterns);
        return this;
    }

    /**
     * Gets a cookie with a given name.
     *
     * @param cookieName The cookie's name.
     * @return the cookie.
     */
    @Override
    public Cookie getCookie(String cookieName) {
        Cookie cookie = driverFactoryHelper.getDriver().manage().getCookieNamed(cookieName);
        if (cookie == null) {
            browserActionsHelper.failAction(driverFactoryHelper.getDriver(), "Get Cookie: " + cookieName);
        }
        return cookie;
    }

    /**
     * Gets all cookies for the current browsing context.
     *
     * @return A Set of cookies for the current browsing context.
     */
    @Override
    public Set<Cookie> getAllCookies() {
        Set<Cookie> cookies = driverFactoryHelper.getDriver().manage().getCookies();
        browserActionsHelper.passAction("");
        return cookies;
    }

    /**
     * Gets the cookie domain.
     *
     * @param cookieName The cookie's name.
     * @return te cookie domain;
     */
    @Override
    public String getCookieDomain(String cookieName) {
        String cookieDomain = getCookie(cookieName).getDomain();
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Get Cookie Domain with name: " + cookieName, cookieDomain);
        return cookieDomain;
    }

    /**
     * Gets the cookie value.
     *
     * @param cookieName The cookie's name.
     * @return the cookie value;
     */
    @Override
    public String getCookieValue(String cookieName) {
        String cookieValue = getCookie(cookieName).getValue();
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Get Cookie Value with name: " + cookieName, "********");
        return cookieValue;
    }

    /**
     * Gets the cookie path.
     *
     * @param cookieName The cookie's name.
     * @return the cookie path;
     */
    @Override
    public String getCookiePath(String cookieName) {
        String cookiePath = getCookie(cookieName).getPath();
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Get Cookie Path with name: " + cookieName, cookiePath);
        return cookiePath;
    }

    /**
     * Deletes the cookie data matching with the provided cookie name for the current browsing context.
     *
     * @param cookieName The name of the cookie to delete.
     * @return a self-reference to be used to chain actions.
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions deleteCookie(String cookieName) {
        driverFactoryHelper.getDriver().manage().deleteCookieNamed(cookieName);
        browserActionsHelper.passAction(driverFactoryHelper.getDriver(), "Delete Cookie", cookieName);
        return this;
    }

    /**
     * Deletes all the cookies of the current browsing context.
     *
     * @return a self-reference to be used to chain actions.
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions deleteAllCookies() {
        driverFactoryHelper.getDriver().manage().deleteAllCookies();
        browserActionsHelper.passAction("");
        return this;
    }

    /**
     * Use this action to return a full page screenshot. This is a synonym to {@link  BrowserActions#captureScreenshot(Screenshots type)} if you pass `Screenshots.FULL`
     *
     * @return a self-reference for chainable actions
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions captureScreenshot() {
        return this.captureScreenshot(Screenshots.FULL);
    }

    /**
     * Use this action to return a page screenshot. If you want to capture a screenshot then use this method instead {@see FluentBrowserActions#captureSnapshot()}
     *
     * @param type can either be `Screenshots.FULL`, or `Screenshots.VIEWPORT`
     * @return a self-reference for chainable actions
     */
    @Override
    public BrowserActions captureScreenshot(Screenshots type) {
        BrowserActionsSupport.captureScreenshot(driverFactoryHelper, type);
        return this;
    }

    /**
     * Use this action to return a page snapshot. A page snapshot is a single .mht file that contains the full page DOM and any related assets
     * to help you view the page as a whole. If you want to capture a screenshot then use this method instead @see FluentBrowserActions#captureScreenshot()
     *
     * @return a self-reference for chainable actions
     */
    @SuppressWarnings("UnusedReturnValue")
    @Override
    public BrowserActions captureSnapshot() {
        BrowserActionsSupport.captureSnapshot(driverFactoryHelper, browserActionsHelper);
        return this;
    }

    /**
     * Generates a Google Lighthouse performance report for the currently open page.
     * The report is attached to the Allure test report for review after the test run.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().navigateToURL("https://example.com")
     *       .and().generateLightHouseReport();
     * }</pre>
     */
    @Override
    public void generateLightHouseReport() {
        RuntimeGuiBridge.generateLighthouseReport(driverFactoryHelper.getDriver());
    }

    /**
     * Waits for the page to finish lazy-loading by polling JavaScript readiness conditions.
     * Use this after actions that trigger dynamic content loading (e.g., infinite scrolling
     * or deferred script execution).
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().navigateToURL("https://example.com")
     *       .and().waitForLazyLoading();
     * }</pre>
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions waitForLazyLoading() {
        JavaScriptWaitManager.waitForLazyLoadingAfterNavigation(driverFactoryHelper.getDriver());
        return this;
    }

    /**
     * Explicitly sweeps the current page with bounded progressive scrolling (viewport-height
     * steps, up to {@code timeouts.lazyLoadingScrollSweepMaxSteps}, default {@code 20}), waiting
     * for lazy-loading readiness between steps, to force scroll-triggered content (infinite
     * lists, IntersectionObserver sections that only hydrate once visible) to fully load before
     * full-page assertions or screenshots. Stops early once the page stops growing and the
     * viewport bottom has been reached ({@link com.shaft.gui.browser.internal.ScrollSweepPlanner}).
     *
     * <p>Use this right before assertions or screenshots on pages known to lazy-load additional
     * content on scroll -- it is never invoked automatically from any readiness wait, since
     * sweeping the whole page is not a safe default before an arbitrary action.
     *
     * <p><b>Mutates scroll position while it runs</b>: the page is scrolled down step by step,
     * then restored to its original scroll position when the sweep finishes.
     *
     * <p>Example:
     * <pre>{@code
     * driver.browser().navigateToURL("https://example.com/infinite-list")
     *       .and().scrollToLoadAll()
     *       .and().captureScreenshot();
     * }</pre>
     *
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions scrollToLoadAll() {
        BrowserActionsSupport.scrollToLoadAll(driverFactoryHelper, browserActionsHelper);
        return this;
    }

    /**
     * Returns the handle for currently active context. This can be used to switch
     * to this context at a later time.
     *
     * @return The current context handle
     */
    @Override
    public String getContext() {
        String context = "";
        if (driverFactoryHelper.getDriver() instanceof SupportsContextSwitching contextDriver) {
            context = contextDriver.getContext();
        } else {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
        }
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), context, null, null);
        return context;
    }

    /**
     * Switches focus to another context
     *
     * @param context The name of the context or the handle as returned by
     *                ElementActions.getContext(WebDriver driver)
     * @return a self-reference to be used to chain actions
     */
    @Override
    public BrowserActions setContext(String context) {
        String contextBefore = BrowserActionsSupport.currentMobileContext(driverFactoryHelper);
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsContextSwitching contextDriver) {
                contextDriver.context(context);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), context, null);
            }
        } catch (RuntimeException exception) {
            BrowserActionsSupport.recordMobileContextSwitch(driverFactoryHelper, context, contextBefore, "", exception);
            throw exception;
        }
        BrowserActionsSupport.recordMobileContextSwitch(driverFactoryHelper, context, contextBefore,
                BrowserActionsSupport.currentMobileContext(driverFactoryHelper), null);
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), context, null, null);
        return this;
    }

    /**
     * Returns a list of unique handles for all the currently open windows. This can
     * be used to switch to any of these windows at a later time.
     *
     * @return list of window handles
     */
    @Override
    public List<String> getWindowHandles() {
        List<String> windowHandles = new ArrayList<>(driverFactoryHelper.getDriver().getWindowHandles());
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), String.valueOf(windowHandles), null, null);
        return windowHandles;
    }

    /**
     * Returns a list of unique handles for all the currently open contexts. This
     * can be used to switch to any of these contexts at a later time.
     *
     * @return list of context handles
     */
    @Override
    public List<String> getContextHandles() {
        List<String> windowHandles = new ArrayList<>();
        if (driverFactoryHelper.getDriver() instanceof SupportsContextSwitching contextDriver) {
            windowHandles.addAll(contextDriver.getContextHandles());
        } else {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
        }
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), String.valueOf(windowHandles), null, null);
        return windowHandles;
    }

    /**
     * Provides access to accessibility testing actions for the current browser session.
     *
     * <p>This method returns an {@link AccessibilityActions} instance that can be used
     * to perform automated accessibility checks and generate reports for the current page.</p>
     *
     * <p>Example usage:</p>
     * <pre>{@code
     * AccessibilityActions actions = browserActions.accessibility();
     * actions.analyzePageAccessibility("HomePage");
     * }</pre>
     *
     * @return an {@link AccessibilityActions} object tied to the current browser session
     */
    @Override
    public AccessibilityActions accessibility() {
        WebDriver rawDriver = driverFactoryHelper.getDriver();
        return new AccessibilityActions(rawDriver, this);
    }
}
