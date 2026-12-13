package com.shaft.gui.playwright.internal;

import com.shaft.properties.internal.Properties;
import com.microsoft.playwright.Browser;
import com.microsoft.playwright.BrowserContext;
import com.microsoft.playwright.BrowserType;
import com.microsoft.playwright.Page;
import com.microsoft.playwright.Playwright;
import com.shaft.gui.browser.internal.BrowserStorageStateManager;
import com.shaft.gui.browser.internal.PlaywrightStorageStateManager;
import com.shaft.tools.internal.support.InfrastructureOptions;
import com.shaft.tools.io.ReportManager;
import org.apache.logging.log4j.Level;
import tools.jackson.databind.json.JsonMapper;

import java.nio.file.Path;
import java.util.Locale;

/**
 * Creates Playwright sessions from SHAFT web and Playwright properties.
 */
public final class PlaywrightSessionFactory {
    private PlaywrightSessionFactory() {
        throw new IllegalStateException("Utility class");
    }

    public static PlaywrightSession create() {
        var managedEnvironment = PlaywrightManagedRuntime.environment(InfrastructureOptions.current(),
                Properties.playwright.connectionMode(), Properties.playwright.channel(), System.getenv());
        Playwright playwright = managedEnvironment.isEmpty() ? Playwright.create()
                : Playwright.create(new Playwright.CreateOptions().setEnv(managedEnvironment));
        PlaywrightDeviceDescriptor deviceDescriptor =
                PlaywrightDeviceDescriptor.resolve(playwright, Properties.playwright.deviceName()).orElse(null);
        String resolvedBrowserName = browserName(deviceDescriptor);
        BrowserType browserType = resolveBrowserType(playwright, resolvedBrowserName);
        Browser browser = createBrowser(browserType, resolvedBrowserName);
        BrowserContext browserContext = browser.newContext(createContextOptions(deviceDescriptor));
        Page page = browserContext.newPage();
        page.setDefaultTimeout(Properties.playwright.defaultTimeoutMilliseconds());
        page.setDefaultNavigationTimeout(Properties.playwright.navigationTimeoutMilliseconds());

        PlaywrightTraceManager traceManager = PlaywrightTraceManager.startIfEnabled(browserContext, artifactsPath());
        PlaywrightSession session = new PlaywrightSession(playwright, browser, browserContext, page, traceManager);
        PlaywrightSessionManager.setSession(session);
        String device = deviceDescriptor == null ? "" : " and device '" + deviceDescriptor.name() + "'";
        ReportManager.logDiscrete("Created Playwright GUI session using browser '" + resolvedBrowserName + "'" + device + ".", Level.INFO);
        loadInitialStorageState(browserContext, page);
        return session;
    }

    /**
     * Loads {@code SHAFT.Properties.web.storageStatePath()} into the freshly-created session, when configured.
     *
     * <p>Navigates to the origin recorded inside the storage-state file (falling back to
     * {@code SHAFT.Properties.web.baseURL()}) before loading, so origin-scoped {@code localStorage} and
     * {@code sessionStorage} are restored correctly. Failures are logged as warnings and never fail
     * session creation.
     */
    private static void loadInitialStorageState(BrowserContext browserContext, Page page) {
        String storageStatePath = Properties.web.storageStatePath();
        if (storageStatePath.isBlank()) {
            return;
        }
        try {
            String origin = peekStorageStateOrigin(storageStatePath);
            if (origin.isBlank()) {
                origin = Properties.web.baseURL();
            }
            if (!origin.isBlank()) {
                page.navigate(origin);
            }
            PlaywrightStorageStateManager.load(browserContext, page, storageStatePath);
            ReportManager.logDiscrete("Loaded Playwright browser storage state from \"" + storageStatePath + "\".");
        } catch (RuntimeException exception) {
            ReportManager.logDiscrete("Could not load Playwright browser storage state from \"" + storageStatePath
                    + "\". Cause: " + exception.getClass().getSimpleName(), Level.WARN);
        }
    }

    private static String peekStorageStateOrigin(String filePath) {
        try {
            var mapper = JsonMapper.builder().build();
            BrowserStorageStateManager.StorageState state = mapper.readValue(
                    Path.of(filePath).toFile(), BrowserStorageStateManager.StorageState.class);
            return state.origin == null ? "" : state.origin;
        } catch (RuntimeException exception) {
            return "";
        }
    }

    public static PlaywrightSession attach(Playwright playwright, Browser browser, BrowserContext browserContext, Page page) {
        PlaywrightTraceManager traceManager = PlaywrightTraceManager.startIfEnabled(browserContext, artifactsPath());
        PlaywrightSession session = new PlaywrightSession(playwright, browser, browserContext, page, traceManager);
        PlaywrightSessionManager.setSession(session);
        return session;
    }

    private static Browser createBrowser(BrowserType browserType, String resolvedBrowserName) {
        String connectionMode = Properties.playwright.connectionMode().trim().toLowerCase(Locale.ROOT);
        String endpoint = Properties.playwright.endpoint().trim();
        return switch (connectionMode) {
            case "connect" -> browserType.connect(endpoint, new BrowserType.ConnectOptions()
                    .setTimeout(Properties.playwright.launchTimeoutMilliseconds())
                    .setSlowMo(Properties.playwright.slowMo()));
            case "connectovercdp", "cdp" -> {
                if (!isChromium(resolvedBrowserName)) {
                    throw new IllegalArgumentException("Playwright connectOverCDP supports Chromium only.");
                }
                yield browserType.connectOverCDP(endpoint, new BrowserType.ConnectOverCDPOptions()
                        .setTimeout(Properties.playwright.launchTimeoutMilliseconds())
                        .setSlowMo(Properties.playwright.slowMo()));
            }
            case "local", "" -> browserType.launch(createLaunchOptions());
            default -> throw new IllegalArgumentException("Unsupported Playwright connection mode: " + connectionMode);
        };
    }

    private static BrowserType.LaunchOptions createLaunchOptions() {
        BrowserType.LaunchOptions launchOptions = new BrowserType.LaunchOptions()
                .setHeadless(Properties.web.headlessExecution())
                .setTimeout(Properties.playwright.launchTimeoutMilliseconds())
                .setSlowMo(Properties.playwright.slowMo());

        if (!Properties.playwright.channel().isBlank()) {
            launchOptions.setChannel(Properties.playwright.channel());
        }
        if (!Properties.playwright.downloadsDirectory().isBlank()) {
            launchOptions.setDownloadsPath(Path.of(Properties.playwright.downloadsDirectory()));
        }
        return launchOptions;
    }

    private static Browser.NewContextOptions createContextOptions(PlaywrightDeviceDescriptor deviceDescriptor) {
        Browser.NewContextOptions contextOptions = new Browser.NewContextOptions()
                .setAcceptDownloads(Properties.playwright.acceptDownloads());

        if (!Properties.web.baseURL().isBlank()) {
            contextOptions.setBaseURL(Properties.web.baseURL());
        }
        if (deviceDescriptor != null) {
            deviceDescriptor.applyTo(contextOptions);
        } else {
            contextOptions.setViewportSize(Properties.web.browserWindowWidth(), Properties.web.browserWindowHeight());
        }
        if (deviceDescriptor == null && Properties.web.isMobileEmulation()) {
            contextOptions.setIsMobile(true)
                    .setDeviceScaleFactor(Properties.web.mobileEmulationPixelRatio());
            if (!Properties.web.mobileEmulationUserAgent().isBlank()) {
                contextOptions.setUserAgent(Properties.web.mobileEmulationUserAgent());
            }
            if (Properties.web.mobileEmulationWidth() > 0 && Properties.web.mobileEmulationHeight() > 0) {
                contextOptions.setViewportSize(Properties.web.mobileEmulationWidth(), Properties.web.mobileEmulationHeight());
            }
        }
        if (!Properties.playwright.timezoneId().isBlank()) {
            contextOptions.setTimezoneId(Properties.playwright.timezoneId());
        }
        if (!Properties.playwright.locale().isBlank()) {
            contextOptions.setLocale(Properties.playwright.locale());
        }
        if (!Properties.playwright.userAgent().isBlank()) {
            contextOptions.setUserAgent(Properties.playwright.userAgent());
        }
        contextOptions.setJavaScriptEnabled(Properties.playwright.javaScriptEnabled());
        return contextOptions;
    }

    private static BrowserType resolveBrowserType(Playwright playwright, String resolvedBrowserName) {
        return switch (resolvedBrowserName) {
            case "firefox" -> playwright.firefox();
            case "safari", "webkit" -> playwright.webkit();
            default -> playwright.chromium();
        };
    }

    private static String browserName(PlaywrightDeviceDescriptor deviceDescriptor) {
        String playwrightBrowser = Properties.playwright.browserName();
        String browserName;
        if (playwrightBrowser == null || playwrightBrowser.isBlank()) {
            browserName = deviceDescriptor == null || deviceDescriptor.defaultBrowserType().isBlank()
                    ? Properties.web.targetBrowserName()
                    : deviceDescriptor.defaultBrowserType();
        } else {
            browserName = playwrightBrowser;
        }
        return browserName.trim().toLowerCase(Locale.ROOT);
    }

    private static boolean isChromium(String browser) {
        return !("firefox".equals(browser) || "safari".equals(browser) || "webkit".equals(browser));
    }

    private static Path artifactsPath() {
        return Path.of(Properties.playwright.artifactsDirectory());
    }
}
