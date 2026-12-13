package com.shaft.gui.browser;

import com.shaft.driver.SHAFT;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.enums.internal.NavigationAction;
import com.shaft.enums.internal.Screenshots;
import com.shaft.gui.browser.internal.BidiConsoleLogSource;
import com.shaft.gui.browser.internal.BidiPermissionState;
import com.shaft.gui.browser.internal.BrowserActionsHelper;
import com.shaft.gui.browser.internal.BrowserEmulationManager;
import com.shaft.gui.browser.internal.BrowserNetworkInterceptor;
import com.shaft.gui.browser.internal.BrowserNetworkProfileManager;
import com.shaft.gui.browser.internal.BrowserStorageStateManager;
import com.shaft.gui.browser.internal.JavaScriptWaitManager;
import com.shaft.gui.browser.internal.PermissionOrigin;
import com.shaft.gui.browser.internal.ScrollSweepPlanner;
import com.shaft.gui.capabilities.AutomationBackend;
import com.shaft.gui.capabilities.internal.AutomationCapabilityResolver;
import com.shaft.gui.capabilities.internal.LiveSessionSupport;
import com.shaft.gui.driver.BrowserConsoleMessage;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.internal.locator.LocatorBuilder;
import com.shaft.gui.internal.locator.ShadowLocatorBuilder;
import com.shaft.tools.internal.support.JavaScriptHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.BrowserObservabilityRecorder;
import com.shaft.tools.io.internal.CheckpointStatus;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.FailureTraceReporter;
import com.shaft.tools.io.internal.FlakeProfiler;
import com.shaft.tools.io.internal.HttpContractRecorder;
import com.shaft.tools.io.internal.MobileTraceMetadata;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.TraceEventRecorder;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.remote.SupportsContextSwitching;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.Capabilities;
import org.openqa.selenium.Cookie;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.HasAuthentication;
import org.openqa.selenium.HasCapabilities;
import org.openqa.selenium.HasDownloads;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoAlertPresentException;
import org.openqa.selenium.Point;
import org.openqa.selenium.UnsupportedCommandException;
import org.openqa.selenium.UsernameAndPassword;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WindowType;
import org.openqa.selenium.bidi.permissions.PermissionState;
import org.openqa.selenium.devtools.HasDevTools;
import org.openqa.selenium.support.ui.FluentWait;

import java.io.ByteArrayInputStream;
import java.net.URI;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * Package-private execution support extracted from {@link BrowserActions}.
 */
final class BrowserActionsSupport {
    private static final Pattern EMBEDDED_PASSWORD_PATTERN = Pattern.compile(":\\/\\/.*:(.*)@");

    private BrowserActionsSupport() {
    }

    static WebDriver driver(DriverFactoryHelper helper) {
        return helper == null ? null : helper.getDriver();
    }

    static void activateBrowserEvidenceOwner(DriverFactoryHelper helper) {
        FailureTraceReporter.activateBrowserEvidenceOwner(driver(helper));
    }

    static void performEmulation(DriverFactoryHelper helper, String category, String operation, String locator,
                                 Consumer<WebDriver> action, Object... sensitiveValues) {
        WebDriver driver = driver(helper);
        AutomationBackend backend = driver instanceof AppiumDriver
                ? AutomationBackend.APPIUM : AutomationBackend.SELENIUM_WEBDRIVER;
        boolean sensitive = registerEmulationSensitivity(sensitiveValues);
        var event = startEmulationEvent(category, operation, locator, driver, backend, sensitive);
        try {
            action.accept(driver);
            updatePersistentEmulationSensitivity(driver, operation, sensitive, sensitiveValues);
            TraceEventRecorder.finish(event, "passed", "emulation " + category + " " + operation + " completed.",
                    null, Map.of("backend", backend.name()), List.of());
        } catch (RuntimeException exception) {
            registerSensitiveEmulationFailure(exception, sensitive, sensitiveValues);
            TraceEventRecorder.finish(event, "failed", "emulation " + category + " " + operation + " failed.",
                    exception, Map.of("backend", backend.name()), List.of());
            throw exception;
        }
    }

    private static boolean registerEmulationSensitivity(Object... sensitiveValues) {
        boolean sensitive = sensitiveValues != null && sensitiveValues.length > 0;
        if (!sensitive) {
            return false;
        }
        FailureTraceReporter.suppressSensitiveBrowserArtifacts();
        for (Object value : sensitiveValues) {
            if (value != null) {
                FailureTraceReporter.registerSensitiveSourceValue(String.valueOf(value));
            }
        }
        return true;
    }

    private static TraceEventRecorder.Event startEmulationEvent(String category, String operation, String locator,
                                                                WebDriver driver, AutomationBackend backend,
                                                                boolean sensitive) {
        String safeLocator = locator == null ? "" : locator;
        return sensitive
                ? TraceEventRecorder.startForBackend("emulation/" + category, operation, safeLocator, backend)
                : TraceEventRecorder.start("emulation/" + category, operation, safeLocator, driver);
    }

    private static void updatePersistentEmulationSensitivity(WebDriver driver, String operation, boolean sensitive,
                                                             Object... sensitiveValues) {
        if (sensitive) {
            FailureTraceReporter.registerPersistentSensitiveBrowserState(driver, operation, sensitiveValues);
            return;
        }
        if ("clear-geolocation".equals(operation)) {
            FailureTraceReporter.clearPersistentSensitiveBrowserState(driver, "geolocation");
        } else if ("clear-user-agent".equals(operation)) {
            FailureTraceReporter.clearPersistentSensitiveBrowserState(driver, "user-agent");
        }
    }

    private static void registerSensitiveEmulationFailure(RuntimeException exception, boolean sensitive,
                                                          Object... sensitiveValues) {
        if (!sensitive) {
            return;
        }
        FailureTraceReporter.registerSensitiveThrowable(exception);
        FailureTraceReporter.registerSensitiveValues(sensitiveValues);
    }

    static HasDownloads requireDownloadsSupport(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closed = LiveSessionSupport.isClosedRemoteSession(driver);
        if (driver instanceof AppiumDriver || closed || !(driver instanceof HasDownloads downloads)
                || !downloads.isDownloadsEnabled()) {
            throw new UnsupportedOperationException("Browser downloads " + operation
                    + " requires a live Selenium session with se:downloadsEnabled=true.");
        }
        return downloads;
    }

    static <T> T queryDownloads(DriverFactoryHelper helper, String operation, String locator, Supplier<T> action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("downloads", operation, locator, driver);
        try {
            T result = action.get();
            TraceEventRecorder.finish(event, "passed", "downloads " + operation + " completed.", null,
                    Map.of("backend", "SELENIUM_WEBDRIVER"), List.of());
            return result;
        } catch (RuntimeException exception) {
            TraceEventRecorder.finish(event, "failed", "downloads " + operation + " failed.", exception,
                    Map.of("backend", "SELENIUM_WEBDRIVER"), List.of());
            throw exception;
        }
    }

    static <T> T waitForDownloadedFile(DriverFactoryHelper helper, Predicate<T> predicate, Runnable trigger,
                                       Function<HasDownloads, Function<HasDownloads.DownloadedFile, T>> mapper) {
        Objects.requireNonNull(predicate, "predicate");
        Objects.requireNonNull(trigger, "trigger");
        HasDownloads downloads = requireDownloadsSupport(helper, "wait-for");
        Map<DownloadIdentity, Long> baseline = downloads.getDownloadedFiles().stream()
                .collect(Collectors.groupingBy(DownloadIdentity::from, LinkedHashMap::new, Collectors.counting()));
        trigger.run();
        Function<HasDownloads.DownloadedFile, T> toDownload = mapper.apply(downloads);
        return new FluentWait<>(downloads)
                .withTimeout(Duration.ofSeconds(com.shaft.properties.internal.Properties.timeouts.browserNavigationTimeout()))
                .pollingEvery(Duration.ofMillis(100))
                .until(source -> newDownloads(source.getDownloadedFiles(), baseline).stream()
                        .sorted(Comparator.comparingLong(HasDownloads.DownloadedFile::getCreationTime)
                                .thenComparingLong(HasDownloads.DownloadedFile::getLastModifiedTime))
                        .map(toDownload)
                        .filter(predicate)
                        .findFirst()
                        .orElse(null));
    }

    private record DownloadIdentity(String name, long creationTime, long lastModifiedTime, long size) {
        static DownloadIdentity from(HasDownloads.DownloadedFile file) {
            return new DownloadIdentity(file.getName(), file.getCreationTime(), file.getLastModifiedTime(), file.getSize());
        }
    }

    private static List<HasDownloads.DownloadedFile> newDownloads(List<HasDownloads.DownloadedFile> current,
                                                                  Map<DownloadIdentity, Long> baseline) {
        Map<DownloadIdentity, Long> remainingBaseline = new HashMap<>(baseline);
        List<HasDownloads.DownloadedFile> additions = new ArrayList<>();
        for (HasDownloads.DownloadedFile file : current) {
            DownloadIdentity identity = DownloadIdentity.from(file);
            long remaining = remainingBaseline.getOrDefault(identity, 0L);
            if (remaining > 0) {
                decrementBaselineCount(remainingBaseline, identity, remaining);
            } else {
                additions.add(file);
            }
        }
        return additions;
    }

    private static void decrementBaselineCount(Map<DownloadIdentity, Long> remainingBaseline,
                                             DownloadIdentity identity, long remaining) {
        if (remaining == 1) {
            remainingBaseline.remove(identity);
        } else {
            remainingBaseline.put(identity, remaining - 1);
        }
    }

    static void requireContextSupport(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        if (!(driver instanceof SupportsContextSwitching) || closedRemoteSession) {
            throw new UnsupportedOperationException("Appium context " + operation
                    + " is not supported by the live Selenium/Appium session.");
        }
    }

    static boolean isCurrentAlertPresent(DriverFactoryHelper helper) {
        WebDriver driver = driver(helper);
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        if (driver == null || closedRemoteSession) {
            throw new UnsupportedOperationException("Dialog inspection requires a live Selenium/Appium session.");
        }
        try {
            driver.switchTo().alert();
            return true;
        } catch (NoAlertPresentException ignored) {
            return false;
        }
    }

    static void performNamespace(DriverFactoryHelper helper, String category, String operation, Runnable action) {
        queryNamespace(helper, category, operation, "", () -> {
            action.run();
            return null;
        });
    }

    static <T> T queryNamespace(DriverFactoryHelper helper, String category, String operation,
                                String locator, Supplier<T> action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start(category, operation, locator, driver);
        try {
            T result = TraceEventRecorder.withoutNestedEvents(action);
            TraceEventRecorder.finish(event, "passed", category + " " + operation + " completed.", null,
                    Map.of(), List.of());
            return result;
        } catch (RuntimeException exception) {
            TraceEventRecorder.finish(event, "failed", category + " " + operation + " failed.", exception,
                    Map.of(), List.of());
            throw exception;
        }
    }

    static String getStorageValue(DriverFactoryHelper helper, String scope, String key) {
        return queryNamespace(helper, "storage", scope + "/get", key, () -> {
            requireStorageKey(key);
            Object value = storageExecutor(helper, "read " + scope).executeScript(
                    "return window[arguments[0]].getItem(arguments[1]);", scope, key);
            return value == null ? null : String.valueOf(value);
        });
    }

    static void setStorageValue(DriverFactoryHelper helper, String scope, String key, String value) {
        performSensitiveStorageWrite(helper, scope + "/set", key, value, () -> {
            requireStorageKey(key);
            Objects.requireNonNull(value, "value");
            storageExecutor(helper, "write " + scope).executeScript(
                    "window[arguments[0]].setItem(arguments[1], arguments[2]);", scope, key, value);
        });
    }

    static void removeStorageValue(DriverFactoryHelper helper, String scope, String key) {
        queryNamespace(helper, "storage", scope + "/remove", key, () -> {
            requireStorageKey(key);
            storageExecutor(helper, "remove from " + scope).executeScript(
                    "window[arguments[0]].removeItem(arguments[1]);", scope, key);
            return null;
        });
    }

    static void clearStorage(DriverFactoryHelper helper, String scope) {
        queryNamespace(helper, "storage", scope + "/clear", "", () -> {
            storageExecutor(helper, "clear " + scope).executeScript("window[arguments[0]].clear();", scope);
            return null;
        });
    }

    static void requireStorageSupport(DriverFactoryHelper helper, String operation) {
        storageExecutor(helper, operation);
    }

    private static JavascriptExecutor storageExecutor(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        boolean appiumWebContext = !(driver instanceof AppiumDriver) || isAppiumWebStorageContext(driver);
        if (!(driver instanceof JavascriptExecutor executor) || closedRemoteSession || !appiumWebContext) {
            throw new UnsupportedOperationException("Browser storage " + operation
                    + " requires a live JavaScript-capable Selenium or Appium web-context session.");
        }
        return executor;
    }

    private static boolean isAppiumWebStorageContext(WebDriver driver) {
        try {
            if (driver instanceof SupportsContextSwitching contexts) {
                String context = contexts.getContext();
                String normalized = context == null ? "" : context.toUpperCase(Locale.ROOT);
                return normalized.contains("WEB") || normalized.contains("CHROMIUM");
            }
        } catch (RuntimeException ignored) {
            // Fail closed when the provider cannot report the active context.
        }
        return false;
    }

    private static void requireStorageKey(String key) {
        Objects.requireNonNull(key, "key");
    }

    private static void performSensitiveStorageWrite(DriverFactoryHelper helper, String operation, String key,
                                                     String value, Runnable action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("storage", operation, key, driver);
        try {
            TraceEventRecorder.withoutNestedEvents(() -> {
                action.run();
                return null;
            });
            TraceEventRecorder.finish(event, "passed", "storage " + operation + " completed.", null,
                    Map.of(), List.of());
        } catch (RuntimeException exception) {
            FailureTraceReporter.registerSensitiveValue(value);
            TraceEventRecorder.finish(event, "failed", "storage " + operation + " failed.",
                    exception, Map.of(), List.of());
            throw exception;
        }
    }

    static List<BrowserConsoleMessage> consoleMessages(DriverFactoryHelper helper, String operation, boolean errorsOnly) {
        return queryNamespace(helper, "console", operation, "", () -> {
            WebDriver driver = requireLiveConsoleDriver(helper, operation);
            List<BrowserObservabilityRecorder.ConsoleSnapshotEntry> entries;
            if (BidiConsoleLogSource.isHealthy(driver)) {
                entries = BidiConsoleLogSource.snapshot(driver);
            } else if (BrowserObservabilityRecorder.tryCollectConsole(driver)) {
                entries = BrowserObservabilityRecorder.snapshotConsole();
            } else {
                throw unsupportedConsole(operation);
            }
            return entries.stream()
                    .map(entry -> new BrowserConsoleMessage(entry.source(), entry.level(), entry.message(),
                            entry.timestamp()))
                    .filter(message -> !errorsOnly || message.isError())
                    .toList();
        });
    }

    static void clearConsoleNamespace(DriverFactoryHelper helper) {
        queryNamespace(helper, "console", "clear", "", () -> {
            WebDriver driver = requireLiveConsoleDriver(helper, "clear");
            boolean bidiSupported = BidiConsoleLogSource.isHealthy(driver);
            boolean legacySupported = BrowserObservabilityRecorder.tryCollectConsole(driver);
            BrowserObservabilityRecorder.clearConsole();
            if (bidiSupported) {
                BidiConsoleLogSource.clear(driver);
            }
            if (!bidiSupported && !legacySupported) {
                throw unsupportedConsole("clear");
            }
            return null;
        });
    }

    private static WebDriver requireLiveConsoleDriver(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        if (driver == null || LiveSessionSupport.isClosedRemoteSession(driver)) {
            throw unsupportedConsole(operation);
        }
        return driver;
    }

    private static UnsupportedOperationException unsupportedConsole(String operation) {
        return new UnsupportedOperationException("Browser console " + operation
                + " is not supported by the live Selenium/Appium session.");
    }

    static Object evaluateScriptNamespace(DriverFactoryHelper helper, boolean asynchronous, boolean hasArgument,
                                          String script, Object argument) {
        Objects.requireNonNull(script, "script");
        String operation = asynchronous ? "evaluate-async" : "evaluate";
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("script", operation, "", driver);
        try {
            Object result = TraceEventRecorder.withoutNestedEvents(() ->
                    invokeScript(helper, operation, asynchronous, hasArgument, script, argument));
            TraceEventRecorder.finish(event, "passed", "script " + operation + " completed.", null,
                    Map.of(), List.of());
            return result;
        } catch (RuntimeException exception) {
            FailureTraceReporter.registerSensitiveThrowable(exception);
            if (hasArgument) {
                FailureTraceReporter.registerSensitiveValues(argument);
            }
            TraceEventRecorder.finish(event, "failed", "script " + operation + " failed.", exception,
                    Map.of(), List.of());
            throw exception;
        }
    }

    private static Object invokeScript(DriverFactoryHelper helper, String operation, boolean asynchronous,
                                       boolean hasArgument, String script, Object argument) {
        JavascriptExecutor executor = scriptExecutor(helper, operation);
        if (asynchronous) {
            return hasArgument ? executor.executeAsyncScript(script, argument) : executor.executeAsyncScript(script);
        }
        return hasArgument ? executor.executeScript(script, argument) : executor.executeScript(script);
    }

    private static JavascriptExecutor scriptExecutor(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        boolean supportedContext = !(driver instanceof AppiumDriver) || isAppiumWebStorageContext(driver);
        if (!(driver instanceof JavascriptExecutor executor) || closedRemoteSession || !supportedContext) {
            throw new UnsupportedOperationException("Browser script " + operation
                    + " requires a live JavaScript-capable Selenium or Appium web-context session.");
        }
        return executor;
    }

    static void registerBasicAuthenticationNamespace(DriverFactoryHelper helper, String origin,
                                                   String username, String password) {
        queryAuthentication(helper, "register-basic", authenticationOriginTraceLocator(origin), username, password, driver -> {
            registerBasicAuthentication(driver, origin, username, password);
            return null;
        });
    }

    static void navigateWithBasicAuthenticationNamespace(DriverFactoryHelper helper, String url, String username,
                                                         String password, Consumer<String> navigateAction) {
        Objects.requireNonNull(url, "url");
        queryAuthentication(helper, "navigate-basic", authenticationTraceLocator(url), username, password, driver -> {
            URI target = URI.create(url);
            if (target.getRawUserInfo() != null) {
                throw new IllegalArgumentException("Authentication navigation URL must not embed credentials.");
            }
            String origin = PermissionOrigin.normalize(target.getScheme() + "://" + target.getRawAuthority());
            registerBasicAuthentication(driver, origin, username, password);
            navigateAction.accept(url);
            return null;
        });
    }

    private static String authenticationTraceLocator(String url) {
        try {
            URI target = URI.create(url);
            if (target.getRawUserInfo() != null) {
                return "<credential-bearing-url>";
            }
            return PermissionOrigin.normalize(target.getScheme() + "://" + target.getRawAuthority());
        } catch (RuntimeException ignored) {
            return "<invalid-url>";
        }
    }

    private static String authenticationOriginTraceLocator(String origin) {
        if (origin == null) {
            return "<current-origin>";
        }
        try {
            URI target = URI.create(origin);
            if (target.getRawUserInfo() != null) {
                return "<credential-bearing-origin>";
            }
            return PermissionOrigin.normalize(origin);
        } catch (RuntimeException ignored) {
            return "<invalid-origin>";
        }
    }

    static void clearAuthenticationNamespace(DriverFactoryHelper helper) {
        queryAuthentication(helper, "clear", null, "", "", driver -> {
            throw new UnsupportedOperationException(
                    "Selenium HasAuthentication does not provide an unregister operation; recreate the driver session to clear handlers.");
        });
    }

    private static <T> T queryAuthentication(DriverFactoryHelper helper, String operation, String locator,
                                             String username, String password, Function<WebDriver, T> action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("authentication", operation, locator == null ? "" : locator, driver);
        try {
            validateBasicCredentials(username, password);
            WebDriver supported = authenticationDriver(helper, operation);
            T result = TraceEventRecorder.withoutNestedEvents(() -> action.apply(supported));
            TraceEventRecorder.finish(event, "passed", "authentication " + operation + " completed.", null,
                    Map.of(), List.of());
            return result;
        } catch (RuntimeException exception) {
            FailureTraceReporter.registerSensitiveThrowable(exception);
            FailureTraceReporter.registerSensitiveValues(username);
            FailureTraceReporter.registerSensitiveValues(password);
            TraceEventRecorder.finish(event, "failed", "authentication " + operation + " failed.", exception,
                    Map.of(), List.of());
            throw exception;
        }
    }

    private static void validateBasicCredentials(String username, String password) {
        Objects.requireNonNull(username, "username");
        Objects.requireNonNull(password, "password");
        if (username.contains(":")) {
            throw new IllegalArgumentException("HTTP Basic usernames must not contain ':'.");
        }
        FailureTraceReporter.registerSensitiveSourceValue(username);
        FailureTraceReporter.registerSensitiveSourceValue(password);
    }

    private static WebDriver authenticationDriver(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closed = LiveSessionSupport.isClosedRemoteSession(driver);
        boolean devToolsLive = driver instanceof HasDevTools hasDevTools && hasDevTools.maybeGetDevTools().isPresent();
        if (driver instanceof AppiumDriver || closed || !(driver instanceof HasAuthentication) || !devToolsLive) {
            throw new UnsupportedOperationException("Browser authentication " + operation
                    + " requires a live Selenium session with effective CDP-backed HasAuthentication support.");
        }
        return driver;
    }

    private static void registerBasicAuthentication(WebDriver driver, String origin, String username, String password) {
        String candidateOrigin = origin;
        if (candidateOrigin == null) {
            URI current = URI.create(driver.getCurrentUrl());
            candidateOrigin = current.getScheme() + "://" + current.getRawAuthority();
        }
        String normalizedOrigin = PermissionOrigin.normalize(candidateOrigin);
        Predicate<URI> predicate = uri -> matchesOrigin(normalizedOrigin, uri);
        ((HasAuthentication) driver).register(predicate, UsernameAndPassword.of(username, password));
    }

    private static boolean matchesOrigin(String normalizedOrigin, URI uri) {
        try {
            return normalizedOrigin.equals(PermissionOrigin.normalize(uri.getScheme() + "://" + uri.getRawAuthority()));
        } catch (RuntimeException ignored) {
            return false;
        }
    }

    static void setPermissionsNamespace(DriverFactoryHelper helper, String stateName, String origin,
                                        String... permissionNames) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("permissions", stateName, origin == null ? "" : origin, driver);
        try {
            List<String> permissions = validatedPermissionNames(permissionNames);
            if (origin == null) {
                throw new UnsupportedOperationException(
                        "Selenium BiDi permission changes require an explicit origin; use grantFor(origin, ...).");
            }
            String validatedOrigin = PermissionOrigin.normalize(origin);
            PermissionState state = parsePermissionState(stateName);
            HandlePermissionModule permission = bidiPermissions(driver, stateName);
            applyPermissionChanges(driver, permission, permissions, state, validatedOrigin);
            TraceEventRecorder.finish(event, "passed", "permissions " + stateName + " completed.", null,
                    Map.of("permissionCount", Integer.toString(permissions.size())), List.of());
        } catch (RuntimeException exception) {
            TraceEventRecorder.finish(event, "failed", "permissions " + stateName + " failed.", exception,
                    Map.of(), List.of());
            throw exception;
        }
    }

    private static PermissionState parsePermissionState(String stateName) {
        return switch (stateName) {
            case "grant" -> PermissionState.GRANTED;
            case "deny" -> PermissionState.DENIED;
            case "prompt" -> PermissionState.PROMPT;
            default -> throw new IllegalArgumentException("Unknown permission state: " + stateName);
        };
    }

    private static void applyPermissionChanges(WebDriver driver, HandlePermissionModule permission,
                                               List<String> permissions, PermissionState state, String origin) {
        TraceEventRecorder.withoutNestedEvents(() -> BidiPermissionState.exclusively(driver, changes -> {
            permissions.forEach(name -> {
                permission.setPermission(Map.of("name", name), state, origin);
                BidiPermissionState.Change change = new BidiPermissionState.Change(origin, name);
                if (state == PermissionState.PROMPT) {
                    changes.remove(change);
                } else {
                    changes.add(change);
                }
            });
            return null;
        }));
    }

    static void clearPermissionsNamespace(DriverFactoryHelper helper) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("permissions", "clear", "", driver);
        try {
            HandlePermissionModule permission = bidiPermissions(driver, "clear");
            int restored = TraceEventRecorder.withoutNestedEvents(() ->
                    BidiPermissionState.exclusively(driver, changes -> restorePermissionChanges(permission, changes)));
            TraceEventRecorder.finish(event, "passed", "permissions clear completed.", null,
                    Map.of("permissionCount", Integer.toString(restored)), List.of());
        } catch (RuntimeException exception) {
            TraceEventRecorder.finish(event, "failed", "permissions clear failed.", exception, Map.of(), List.of());
            throw exception;
        }
    }

    private static int restorePermissionChanges(HandlePermissionModule permission,
                                                java.util.Collection<BidiPermissionState.Change> changes) {
        List<BidiPermissionState.Change> snapshot = List.copyOf(changes);
        snapshot.forEach(change -> {
            permission.setPermission(Map.of("name", change.permission()), PermissionState.PROMPT, change.origin());
            changes.remove(change);
        });
        return snapshot.size();
    }

    private static HandlePermissionModule bidiPermissions(WebDriver driver, String operation) {
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        Capabilities capabilities = driver instanceof HasCapabilities hasCapabilities
                ? hasCapabilities.getCapabilities() : null;
        Object webSocketUrl = capabilities == null ? null : capabilities.getCapability("webSocketUrl");
        boolean negotiated = AutomationCapabilityResolver.hasNegotiatedBiDi(driver)
                && webSocketUrl instanceof String url && !url.isBlank();
        if (driver instanceof AppiumDriver || closedRemoteSession || !negotiated) {
            throw new UnsupportedOperationException("Browser permissions " + operation
                    + " requires a live Selenium session with negotiated WebDriver BiDi permission support.");
        }
        return new HandlePermissionModule(driver);
    }

    private static final class HandlePermissionModule extends org.openqa.selenium.bidi.Module {
        private HandlePermissionModule(WebDriver driver) {
            super(driver);
        }

        private void setPermission(Map<String, String> descriptor, PermissionState state, String origin) {
            Map<String, Object> parameters = new HashMap<>();
            parameters.put("descriptor", descriptor);
            parameters.put("state", state.toString());
            parameters.put("origin", origin);
            send(new org.openqa.selenium.bidi.Command<>("permissions.setPermission", parameters));
        }
    }

    private static List<String> validatedPermissionNames(String... permissionNames) {
        if (permissionNames == null || permissionNames.length == 0) {
            throw new IllegalArgumentException("At least one permission name is required.");
        }
        return Arrays.stream(permissionNames)
                .map(name -> Objects.requireNonNull(name, "permission name").trim())
                .peek(name -> {
                    if (name.isEmpty()) {
                        throw new IllegalArgumentException("Permission names must not be blank.");
                    }
                }).toList();
    }

    static <T> T queryContext(DriverFactoryHelper helper, String operation, String requestedContext,
                              Function<SupportsContextSwitching, T> action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("context", operation, requestedContext, driver);
        String before = currentMobileContext(helper);
        try {
            requireContextSupport(helper, operation);
            T result = action.apply((SupportsContextSwitching) driver);
            Map<String, String> metadata = contextTraceMetadata(driver, requestedContext, before,
                    currentMobileContext(helper), false);
            metadata.put("result", String.valueOf(result));
            TraceEventRecorder.finish(event, "passed", "Context " + operation + " completed.", null,
                    metadata, List.of());
            return result;
        } catch (RuntimeException exception) {
            Map<String, String> metadata = contextTraceMetadata(driver, requestedContext, before,
                    currentMobileContext(helper), true);
            TraceEventRecorder.finish(event, "failed", "Context " + operation + " failed.", exception,
                    metadata, List.of());
            throw exception;
        }
    }

    private static Map<String, String> contextTraceMetadata(WebDriver driver, String requestedContext,
                                                            String before, String after, boolean failed) {
        Map<String, String> metadata = new LinkedHashMap<>(MobileTraceMetadata.mobileMetadata(driver, failed));
        metadata.put("requestedContext", requestedContext);
        metadata.put("contextBefore", before);
        metadata.put("contextAfter", after);
        return metadata;
    }

    static void requireNetworkNamespaceSupport(DriverFactoryHelper helper, String operation) {
        WebDriver driver = driver(helper);
        boolean closedRemoteSession = LiveSessionSupport.isClosedRemoteSession(driver);
        boolean liveDevTools = driver instanceof HasDevTools hasDevTools && hasDevTools.maybeGetDevTools().isPresent();
        if (!liveDevTools || closedRemoteSession) {
            throw new UnsupportedOperationException("Network " + operation
                    + " is not supported by the live Selenium/Appium session. "
                    + "Use a Selenium driver with DevTools support and query capabilities() before invoking it.");
        }
    }

    private static void requireNetworkObservation(DriverFactoryHelper helper, String operation) {
        requireNetworkNamespaceSupport(helper, operation);
        if (!helper.startBrowserNetworkObservation()) {
            throw new UnsupportedOperationException("Network " + operation
                    + " could not start on the live Selenium session.");
        }
    }

    static void initializeNetworkContract(DriverFactoryHelper helper, String operation, Runnable initializer) {
        requireNetworkObservation(helper, operation);
        try {
            initializer.run();
        } catch (RuntimeException exception) {
            HttpContractRecorder.clear();
            helper.stopBrowserNetworkObservation();
            throw exception;
        }
    }

    static void performNetworkAction(DriverFactoryHelper helper, String operation, Runnable action) {
        WebDriver driver = driver(helper);
        var event = TraceEventRecorder.start("network", operation, "", driver);
        try {
            requireNetworkNamespaceSupport(helper, operation);
            action.run();
            TraceEventRecorder.finish(event, "passed", "Network " + operation + " completed.", null,
                    Map.of(), List.of());
        } catch (RuntimeException exception) {
            TraceEventRecorder.finish(event, "failed", "Network " + operation + " failed.", exception,
                    Map.of(), List.of());
            throw exception;
        }
    }

    static void recordNetworkInterceptFailure(DriverFactoryHelper helper, RuntimeException exception) {
        var event = TraceEventRecorder.start("network", "intercept-request", "", driver(helper));
        TraceEventRecorder.finish(event, "failed", "Network intercept-request failed.", exception,
                Map.of(), List.of());
    }

    static void navigateToURL(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                              String targetUrl, String targetUrlAfterRedirection) {
        LocatorBuilder.getIFrameLocator().remove();
        ShadowLocatorBuilder.shadowDomLocator.remove();
        String modifiedTargetUrl = resolveTargetUrl(targetUrl);
        String modifiedTargetUrlForLogging = obfuscateEmbeddedPassword(modifiedTargetUrl);
        logTargetUrlMessage(targetUrl, targetUrlAfterRedirection, modifiedTargetUrlForLogging);
        forceStopCurrentNavigation(helper);
        NavigationInitialUrl initial = readInitialNavigationUrl(helper, browserActionsHelper, modifiedTargetUrl);
        if (!initial.driverAvailable()) {
            return;
        }
        try {
            performUrlNavigation(helper.getDriver(), browserActionsHelper, initial.url(), modifiedTargetUrl,
                    targetUrl, targetUrlAfterRedirection);
            browserActionsHelper.passAction(helper.getDriver(), "navigateToUrl", modifiedTargetUrlForLogging);
        } catch (Exception rootCauseException) {
            handleNavigationFailure(helper, browserActionsHelper, modifiedTargetUrlForLogging, rootCauseException);
        }
    }

    private static String resolveTargetUrl(String targetUrl) {
        var baseUrl = com.shaft.properties.internal.Properties.web.baseURL();
        if (!baseUrl.isBlank() && targetUrl.startsWith("./")) {
            return baseUrl.endsWith("/")
                    ? baseUrl + targetUrl.replace("./", "")
                    : baseUrl + targetUrl.replace("./", "/");
        }
        return targetUrl;
    }

    private static String obfuscateEmbeddedPassword(String targetUrl) {
        Matcher matcher = EMBEDDED_PASSWORD_PATTERN.matcher(targetUrl);
        if (matcher.find()) {
            return targetUrl.replaceAll(matcher.group(1), "•".repeat(matcher.group(1).length()));
        }
        return targetUrl;
    }

    private static void logTargetUrlMessage(String targetUrl, String targetUrlAfterRedirection,
                                            String modifiedTargetUrlForLogging) {
        String message = targetUrl.equals(targetUrlAfterRedirection)
                ? "Target URL: \"" + modifiedTargetUrlForLogging + "\""
                : "Target URL: \"" + modifiedTargetUrlForLogging + "\", and after redirection: \"" + targetUrlAfterRedirection + "\"";
        ReportManager.logDiscrete(message);
    }

    private record NavigationInitialUrl(boolean driverAvailable, String url) {
    }

    private static NavigationInitialUrl readInitialNavigationUrl(DriverFactoryHelper helper,
                                                                 BrowserActionsHelper browserActionsHelper,
                                                                 String modifiedTargetUrl) {
        try {
            if (helper.getDriver() == null) {
                browserActionsHelper.failAction(null, "navigateToUrl", modifiedTargetUrl,
                        new NullPointerException("WebDriver instance is null; driver initialization may have failed."));
                return new NavigationInitialUrl(false, null);
            }
            return new NavigationInitialUrl(true, trimTrailingSlash(helper.getDriver().getCurrentUrl()));
        } catch (UnsupportedCommandException exception) {
            ReportManager.logDiscrete("Could not read the current URL. Navigating to the target URL.", Level.WARN);
            return new NavigationInitialUrl(true, null);
        }
    }

    private static String trimTrailingSlash(String url) {
        if (url != null && url.endsWith("/")) {
            return url.substring(0, url.length() - 1);
        }
        return url;
    }

    private static void performUrlNavigation(WebDriver driver, BrowserActionsHelper browserActionsHelper,
                                             String initialURL, String modifiedTargetUrl,
                                             String targetUrl, String targetUrlAfterRedirection) {
        if (initialURL == null) {
            browserActionsHelper.navigateToNewUrl(driver, null, modifiedTargetUrl, targetUrlAfterRedirection);
        } else {
            navigateWithExistingUrl(driver, browserActionsHelper, initialURL, modifiedTargetUrl, targetUrlAfterRedirection);
        }
        JavaScriptWaitManager.waitForLazyLoadingAfterNavigation(driver);
        if (!targetUrl.contains("\n")
                && com.shaft.properties.internal.Properties.flags.forceCheckNavigationWasSuccessful()) {
            browserActionsHelper.confirmThatWebsiteIsNotDown(driver, modifiedTargetUrl);
            browserActionsHelper.checkNavigationWasSuccessful(driver, initialURL, targetUrl, targetUrlAfterRedirection);
        }
    }

    private static void navigateWithExistingUrl(WebDriver driver, BrowserActionsHelper browserActionsHelper,
                                                String initialURL, String modifiedTargetUrl,
                                                String targetUrlAfterRedirection) {
        ReportManager.logDiscrete("Initial URL: \"" + initialURL + "\"");
        if (!initialURL.equals(modifiedTargetUrl)) {
            browserActionsHelper.navigateToNewUrl(driver, initialURL, modifiedTargetUrl, targetUrlAfterRedirection);
        } else if (BrowserNetworkInterceptor.pausesRequests(driver)) {
            browserActionsHelper.navigateToNewUrl(driver, initialURL, "about:blank", "about:blank");
            browserActionsHelper.navigateToNewUrl(driver, "about:blank", modifiedTargetUrl, targetUrlAfterRedirection);
        } else {
            driver.navigate().refresh();
        }
    }

    private static void handleNavigationFailure(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                                String modifiedTargetUrlForLogging, Exception rootCauseException) {
        if (alreadyReportedByFailureReporter(rootCauseException)) {
            if (rootCauseException instanceof RuntimeException runtimeException) {
                throw runtimeException;
            }
            throw new RuntimeException(rootCauseException);
        }
        browserActionsHelper.failAction(helper.getDriver(), "navigateToUrl",
                modifiedTargetUrlForLogging, rootCauseException);
    }

    private static boolean alreadyReportedByFailureReporter(Throwable throwable) {
        for (StackTraceElement frame : throwable.getStackTrace()) {
            if (FailureReporter.class.getName().equals(frame.getClassName())) {
                return true;
            }
        }
        return throwable.getCause() != null && alreadyReportedByFailureReporter(throwable.getCause());
    }

    static void forceStopCurrentNavigation(DriverFactoryHelper helper) {
        try {
            JavaScriptWaitManager.waitForLazyLoading(helper.getDriver());
            ((JavascriptExecutor) helper.getDriver()).executeScript("return window.stop;");
        } catch (Exception rootCauseException) {
            ReportManagerHelper.logDiscrete(rootCauseException);
        }
    }

    static String resolveBasicAuthNavigationUrl(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                                String targetUrl, String username, String password) {
        try {
            String domainName = browserActionsHelper.getDomainNameFromUrl(targetUrl);
            var strategy = browserActionsHelper.determineBasicAuthenticationStrategy(
                    com.shaft.properties.internal.Properties.platform.executionAddress(),
                    com.shaft.properties.internal.Properties.platform.enableBiDi());
            var activeDriver = helper.getDriver();
            boolean isLocalExecution = "local".equalsIgnoreCase(com.shaft.properties.internal.Properties.platform.executionAddress());
            boolean nativeHandlerCanActuallyWork = activeDriver instanceof HasAuthentication
                    && (isLocalExecution || activeDriver instanceof HasDevTools);
            if (strategy == BrowserActionsHelper.BasicAuthenticationStrategy.NATIVE_HAS_AUTHENTICATION
                    && nativeHandlerCanActuallyWork) {
                ((HasAuthentication) activeDriver).register(uri -> uri.getHost().contains(domainName),
                        UsernameAndPassword.of(username, password));
                return targetUrl;
            }
            String message = strategy == BrowserActionsHelper.BasicAuthenticationStrategy.NATIVE_HAS_AUTHENTICATION
                    ? "Basic authentication downgraded to URL-embedded credentials: the native HasAuthentication handler is CDP-backed and this remote driver session does not expose a reachable Chrome DevTools Protocol endpoint (no HasDevTools augmentation), so register() would silently do nothing. Falling back to URL-embedded credentials."
                    : "Basic authentication downgraded to URL-embedded credentials: execution is remote and SHAFT.Properties.platform.enableBiDi() is disabled, so no native HasAuthentication handler can be provisioned on the remote driver. Enable BiDi to use the native handler for remote executions.";
            ReportManagerHelper.logDiscrete(message, Level.WARN);
            return browserActionsHelper.formatUrlForBasicAuthentication(username, password, targetUrl);
        } catch (Exception e) {
            ReportManagerHelper.logDiscrete(e);
            return browserActionsHelper.formatUrlForBasicAuthentication(username, password, targetUrl);
        }
    }

    static void performNavigationAction(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                        NavigationAction navigationAction) {
        var newURL = "";
        try {
            WebDriver driver = helper.getDriver();
            String initialURL = driver.getCurrentUrl();
            forceStopCurrentNavigation(helper);
            executeBrowserHistoryNavigation(driver, navigationAction);
            JavaScriptWaitManager.waitForLazyLoadingAfterNavigation(driver);
            reportNavigationActionResult(driver, browserActionsHelper, navigationAction, initialURL);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(helper.getDriver(), newURL, rootCauseException);
        }
    }

    private static void executeBrowserHistoryNavigation(WebDriver driver, NavigationAction navigationAction) {
        if (usesSafariHistoryScriptNavigation(driver)) {
            performSafariHistoryNavigation(driver, navigationAction);
            return;
        }
        switch (navigationAction) {
            case FORWARD -> driver.navigate().forward();
            case BACK -> driver.navigate().back();
            case REFRESH -> driver.navigate().refresh();
        }
    }

    private static void reportNavigationActionResult(WebDriver driver, BrowserActionsHelper browserActionsHelper,
                                                     NavigationAction navigationAction, String initialURL) {
        if (navigationAction.equals(NavigationAction.REFRESH)) {
            browserActionsHelper.passAction(driver, "Navigate " + navigationAction + " to ");
            return;
        }
        browserActionsHelper.waitUntilUrlIsNot(driver, initialURL);
        String newURL = driver.getCurrentUrl();
        if (initialURL != null && !initialURL.equals(newURL)) {
            browserActionsHelper.passAction(driver, "Navigate " + navigationAction + " to " + newURL);
        } else {
            browserActionsHelper.failAction(driver, newURL);
        }
    }

    private static boolean usesSafariHistoryScriptNavigation(WebDriver driver) {
        if (driver instanceof org.openqa.selenium.safari.SafariDriver) {
            return true;
        }
        String browserName = com.shaft.properties.internal.Properties.web.targetBrowserName();
        return browserName != null
                && ("safari".equalsIgnoreCase(browserName) || "webkit".equalsIgnoreCase(browserName));
    }

    private static void performSafariHistoryNavigation(WebDriver driver, NavigationAction navigationAction) {
        if (!(driver instanceof JavascriptExecutor executor)) {
            switch (navigationAction) {
                case FORWARD -> driver.navigate().forward();
                case BACK -> driver.navigate().back();
                case REFRESH -> driver.navigate().refresh();
            }
            return;
        }
        switch (navigationAction) {
            case FORWARD -> executor.executeScript("history.forward();");
            case BACK -> executor.executeScript("history.back();");
            case REFRESH -> executor.executeScript("location.reload();");
        }
        new BrowserActionsHelper(true).settleSafariDocument(driver);
    }

    static void maximizeWindow(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                               Runnable fullScreenCallback) {
        var targetWidth = 1920;
        var targetHeight = 1080;
        Dimension initialWindowSize = helper.getDriver().manage().window().getSize();
        ReportManager.logDiscrete("Initial window size: " + initialWindowSize);
        Dimension currentWindowSize = browserActionsHelper.attemptMaximizeUsingSeleniumWebDriver(
                helper.getDriver(),
                com.shaft.properties.internal.Properties.platform.executionAddress(),
                com.shaft.properties.internal.Properties.web.targetBrowserName(),
                com.shaft.properties.internal.Properties.platform.targetPlatform());
        if (initialWindowSize.height == currentWindowSize.height && initialWindowSize.width == currentWindowSize.width) {
            currentWindowSize = fallbackMaximize(helper, browserActionsHelper, fullScreenCallback, targetWidth, targetHeight);
        }
        browserActionsHelper.passAction(helper.getDriver(), "New screen size is now: " + currentWindowSize);
    }

    private static Dimension fallbackMaximize(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                              Runnable fullScreenCallback, int targetWidth, int targetHeight) {
        Dimension currentWindowSize = browserActionsHelper.attemptMaximizeUsingToolkitAndJavascript(
                helper.getDriver(), targetWidth, targetHeight);
        if (currentWindowSize.height != targetHeight || currentWindowSize.width != targetWidth) {
            currentWindowSize = browserActionsHelper.attemptMaximizeUsingSeleniumWebDriverManageWindow(
                    helper.getDriver(), targetWidth, targetHeight);
        }
        if (currentWindowSize.height != targetHeight || currentWindowSize.width != targetWidth) {
            fullScreenCallback.run();
            currentWindowSize = helper.getDriver().manage().window().getSize();
            ReportManager.logDiscrete("Window size after fullScreenWindow: " + currentWindowSize);
        }
        if (currentWindowSize.height != targetHeight || currentWindowSize.width != targetWidth) {
            ReportManager.logDiscrete("skipping window maximization due to unknown error, marking step as passed.");
        }
        return currentWindowSize;
    }

    static void setWindowSize(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                              int width, int height) {
        Dimension initialWindowSize = helper.getDriver().manage().window().getSize();
        ReportManager.logDiscrete("Initial window size: " + initialWindowSize);
        helper.getDriver().manage().window().setPosition(new Point(0, 0));
        helper.getDriver().manage().window().setSize(new Dimension(width, height));
        Dimension currentWindowSize = helper.getDriver().manage().window().getSize();
        ReportManager.logDiscrete("Window size after SWD: " + currentWindowSize);
        if (initialWindowSize.height == currentWindowSize.height && initialWindowSize.width == currentWindowSize.width) {
            currentWindowSize = resizeViaJavascript(helper.getDriver(), width, height);
        }
        if (initialWindowSize.height == currentWindowSize.height && initialWindowSize.width == currentWindowSize.width) {
            ReportManager.logDiscrete("skipping window resizing due to unknown error, marking step as passed.");
        }
        browserActionsHelper.passAction(helper.getDriver(), "New screen size is now: " + currentWindowSize);
    }

    private static Dimension resizeViaJavascript(WebDriver driver, int width, int height) {
        JavascriptExecutor js = (JavascriptExecutor) driver;
        js.executeScript(JavaScriptHelper.WINDOW_FOCUS.getValue());
        js.executeScript(JavaScriptHelper.WINDOW_RESET_LOCATION.getValue());
        js.executeScript(JavaScriptHelper.WINDOW_RESIZE.getValue()
                .replace("$WIDTH", String.valueOf(width)).replace("$HEIGHT", String.valueOf(height)));
        Dimension currentWindowSize = driver.manage().window().getSize();
        ReportManager.logDiscrete("Window size after JavascriptExecutor: " + currentWindowSize);
        return currentWindowSize;
    }

    static void importCookiesFrom(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                  SHAFT.API api, String domainFilter, String pathFilter) {
        WebDriver driver = helper.getDriver();
        try {
            Objects.requireNonNull(api, "api");
            URI currentUri = requireHttpBrowserUri(driver.getCurrentUrl());
            List<Cookie> cookiesToImport = new ArrayList<>();
            for (io.restassured.http.Cookie apiCookie : api.getCookies().values()) {
                if (matchesApiCookieFilter(apiCookie, domainFilter, pathFilter)) {
                    cookiesToImport.add(toSeleniumCookie(apiCookie, currentUri.getHost()));
                }
            }
            cookiesToImport.forEach(cookie -> driver.manage().addCookie(cookie));
            browserActionsHelper.passAction(driver, "Import Cookies From API", "Imported Cookies: " + cookiesToImport.size());
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Import Cookies From API",
                    "Could not import API cookies. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void importHeaderToLocalStorage(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                           SHAFT.API api, String headerName, String storageKey) {
        WebDriver driver = helper.getDriver();
        try {
            Objects.requireNonNull(api, "api");
            requireNonBlank(headerName, "headerName");
            requireNonBlank(storageKey, "storageKey");
            requireHttpBrowserUri(driver.getCurrentUrl());
            String headerValue = api.getHeaders().get(headerName);
            if (headerValue == null) {
                throw new IllegalArgumentException("API session does not contain header \"" + headerName + "\".");
            }
            if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
                throw new IllegalStateException("The active WebDriver does not support JavaScript execution.");
            }
            javascriptExecutor.executeScript("window.localStorage.setItem(arguments[0], arguments[1]);",
                    storageKey, headerValue);
            browserActionsHelper.passAction(driver, "Import Header To Local Storage",
                    "Header: " + headerName + " | Storage Key: " + storageKey);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Import Header To Local Storage",
                    "Could not import API header to localStorage. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void scrollToLoadAll(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper) {
        var driver = helper.getDriver();
        var js = (JavascriptExecutor) driver;
        long originalScrollY = readLong(js, "return window.pageYOffset || document.documentElement.scrollTop || 0;");
        int maxSteps = Math.max(0, com.shaft.properties.internal.Properties.timeouts.lazyLoadingScrollSweepMaxSteps());
        int completedSteps = 0;
        boolean bottomReached = false;
        try {
            long previousPageHeight = readPageHeight(js);
            while (completedSteps < maxSteps) {
                long viewportHeight = readLong(js, "return window.innerHeight || 0;");
                js.executeScript("window.scrollBy(0, arguments[0]);", viewportHeight);
                JavaScriptWaitManager.waitForLazyLoading(driver);
                completedSteps++;
                long currentPageHeight = readPageHeight(js);
                long scrollY = readLong(js, "return window.pageYOffset || document.documentElement.scrollTop || 0;");
                bottomReached = (scrollY + viewportHeight) >= currentPageHeight;
                if (ScrollSweepPlanner.shouldStop(completedSteps, maxSteps, previousPageHeight, currentPageHeight, bottomReached)) {
                    break;
                }
                previousPageHeight = currentPageHeight;
            }
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "scroll sweep failed after " + completedSteps + " step(s)",
                    rootCauseException);
        } finally {
            restoreScrollPosition(js, originalScrollY);
        }
        browserActionsHelper.passAction(driver, "Scroll sweep completed after " + completedSteps
                + " step(s); bottom reached: " + bottomReached);
    }

    private static void restoreScrollPosition(JavascriptExecutor js, long originalScrollY) {
        try {
            js.executeScript("window.scrollTo(0, arguments[0]);", originalScrollY);
        } catch (Exception ignored) {
            // The driver/session may already be unusable; the sweep outcome was reported above.
        }
    }

    private static long readLong(JavascriptExecutor js, String script) {
        Object value = js.executeScript(script);
        return value instanceof Number number ? number.longValue() : 0L;
    }

    private static long readPageHeight(JavascriptExecutor js) {
        return readLong(js, "return Math.max(document.body.scrollHeight, document.documentElement.scrollHeight, "
                + "document.body.offsetHeight, document.documentElement.offsetHeight, "
                + "document.body.clientHeight, document.documentElement.clientHeight);");
    }

    static String currentMobileContext(DriverFactoryHelper helper) {
        try {
            if (helper.getDriver() instanceof SupportsContextSwitching contextDriver) {
                return contextDriver.getContext();
            }
            return "unsupported by active driver";
        } catch (RuntimeException ignored) {
            return "unsupported by active provider";
        }
    }

    static void recordMobileContextSwitch(DriverFactoryHelper helper, String requestedContext,
                                          String contextBefore, String contextAfter, RuntimeException exception) {
        Map<String, String> metadata = new LinkedHashMap<>(MobileTraceMetadata.mobileMetadata(
                helper.getDriver(), exception != null));
        metadata.put("contextBefore", contextBefore);
        metadata.put("contextAfter", contextAfter == null || contextAfter.isBlank() ? "unavailable" : contextAfter);
        metadata.put("requestedContext", requestedContext == null ? "" : requestedContext);
        TraceEventRecorder.record("mobile-context", "SET_CONTEXT", exception == null ? "passed" : "failed",
                requestedContext, helper.getDriver(), "Switch mobile context to \"" + requestedContext + "\"",
                exception, metadata, List.of());
    }

    private static Cookie toSeleniumCookie(io.restassured.http.Cookie apiCookie, String currentHost) {
        Cookie.Builder builder = new Cookie.Builder(apiCookie.getName(), apiCookie.hasValue() ? apiCookie.getValue() : "");
        if (apiCookie.hasDomain()) {
            String cookieDomain = normalizeDomain(apiCookie.getDomain());
            if (!hostMatchesDomain(currentHost, cookieDomain)) {
                throw new IllegalArgumentException("Current browser host \"" + currentHost
                        + "\" is not compatible with cookie domain \"" + apiCookie.getDomain() + "\".");
            }
            builder.domain(cookieDomain);
        }
        builder.path(apiCookie.hasPath() ? apiCookie.getPath() : "/");
        if (apiCookie.hasExpiryDate()) {
            builder.expiresOn(apiCookie.getExpiryDate());
        }
        builder.isSecure(apiCookie.isSecured());
        builder.isHttpOnly(apiCookie.isHttpOnly());
        if (apiCookie.hasSameSite()) {
            builder.sameSite(apiCookie.getSameSite());
        }
        return builder.build();
    }

    private static URI requireHttpBrowserUri(String currentUrl) {
        if (currentUrl == null || currentUrl.isBlank()) {
            throw new IllegalStateException("Navigate to an HTTP or HTTPS page before importing auth state.");
        }
        URI currentUri = URI.create(currentUrl);
        String scheme = currentUri.getScheme();
        if (currentUri.getHost() == null
                || scheme == null
                || (!scheme.equalsIgnoreCase("http") && !scheme.equalsIgnoreCase("https"))) {
            throw new IllegalStateException("Navigate to an HTTP or HTTPS page before importing auth state.");
        }
        return currentUri;
    }

    private static void requireNonBlank(String value, String fieldName) {
        if (value == null || value.isBlank()) {
            throw new IllegalArgumentException(fieldName + " must not be blank.");
        }
    }

    private static boolean matchesApiCookieFilter(io.restassured.http.Cookie cookie, String domainFilter, String pathFilter) {
        return matchesFilter(cookie.hasDomain() ? cookie.getDomain() : null, domainFilter, true)
                && matchesFilter(cookie.hasPath() ? cookie.getPath() : null, pathFilter, false);
    }

    private static boolean matchesFilter(String actual, String filter, boolean domain) {
        if (filter == null || filter.isBlank()) {
            return true;
        }
        if (actual == null || actual.isBlank()) {
            return false;
        }
        String normalizedActual = domain ? normalizeDomain(actual) : actual;
        String normalizedFilter = domain ? normalizeDomain(filter) : filter;
        return normalizedActual.equals(normalizedFilter);
    }

    private static boolean hostMatchesDomain(String host, String domain) {
        String normalizedHost = normalizeDomain(host);
        return normalizedHost.equals(domain) || normalizedHost.endsWith("." + domain);
    }

    private static String normalizeDomain(String domain) {
        String normalized = domain.toLowerCase(Locale.ROOT);
        while (normalized.startsWith(".")) {
            normalized = normalized.substring(1);
        }
        return normalized;
    }

    static void navigateToNewWindow(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                    String targetUrl, WindowType windowType) {
        var handleBeforeNavigation = helper.getDriver().getWindowHandle();
        try {
            helper.getDriver().switchTo().newWindow(windowType).navigate().to(targetUrl);
            JavaScriptWaitManager.waitForLazyLoadingAfterNavigation(helper.getDriver());
            var handleAfterNavigation = helper.getDriver().getWindowHandle();
            if (!handleBeforeNavigation.equals(handleAfterNavigation)) {
                ReportManager.logDiscrete("Old Tab Handle: \"" + handleBeforeNavigation
                        + "\", New Tab handle : \"" + handleAfterNavigation + "\"");
                browserActionsHelper.passAction(helper.getDriver(), targetUrl);
            } else {
                browserActionsHelper.failAction(helper.getDriver(), targetUrl);
            }
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(helper.getDriver(), targetUrl, rootCauseException);
        }
    }

    static void saveStorageState(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper, String filePath) {
        WebDriver driver = helper.getDriver();
        try {
            BrowserStorageStateManager.save(driver, filePath);
            browserActionsHelper.passAction(driver, "Save Browser Storage State", filePath);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Save Browser Storage State",
                    "Could not save browser storage state. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void loadStorageState(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper, String filePath) {
        WebDriver driver = helper.getDriver();
        try {
            BrowserStorageStateManager.load(driver, filePath);
            browserActionsHelper.passAction(driver, "Load Browser Storage State", filePath);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Load Browser Storage State",
                    "Could not load browser storage state. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void goOffline(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper) {
        WebDriver driver = helper.getDriver();
        try {
            boolean applied = BrowserNetworkProfileManager.goOffline(driver);
            browserActionsHelper.passAction(driver, "Go Offline",
                    applied ? "Offline network profile applied." : "Offline network profile is unsupported.");
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Go Offline",
                    "Could not apply offline network mode. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void restoreNetwork(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper) {
        WebDriver driver = helper.getDriver();
        try {
            boolean applied = BrowserNetworkProfileManager.restore(driver);
            browserActionsHelper.passAction(driver, "Restore Network",
                    applied ? "Network profile restored." : "Network profile restore is unsupported.");
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Restore Network",
                    "Could not restore network mode. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void throttleNetwork(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                long latencyMs, long downloadKbps, long uploadKbps) {
        WebDriver driver = helper.getDriver();
        try {
            boolean applied = BrowserNetworkProfileManager.throttle(driver, latencyMs, downloadKbps, uploadKbps);
            browserActionsHelper.passAction(driver, "Throttle Network",
                    applied ? "Latency: " + latencyMs + "ms | Download: " + downloadKbps + "kbps | Upload: " + uploadKbps + "kbps"
                            : "Network throttling is unsupported.");
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Throttle Network",
                    "Could not apply network throttling. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void blockNetworkResources(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                      String... urlPatterns) {
        WebDriver driver = helper.getDriver();
        try {
            boolean applied = BrowserNetworkProfileManager.blockResources(driver, urlPatterns);
            browserActionsHelper.passAction(driver, "Block Network Resources",
                    applied ? "Blocked URL patterns: " + String.join(", ", urlPatterns == null ? new String[0] : urlPatterns)
                            : "Network resource blocking is unsupported.");
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(driver, "Block Network Resources",
                    "Could not block network resources. Cause: " + rootCauseException.getClass().getSimpleName());
        }
    }

    static void captureScreenshot(DriverFactoryHelper helper, Screenshots type) {
        var logText = "Capture " + type.name().toLowerCase() + " screenshot";
        var screenshotManager = new ScreenshotManager();
        long profilerScreenshotStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        byte[] screenshot = screenshotManager.takeScreenshot(helper.getDriver(), null);
        if (profilerScreenshotStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("screenshot", logText,
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerScreenshotStart));
        }
        long profilerAttachmentStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        ReportManagerHelper.log(logText,
                Collections.singletonList(screenshotManager.prepareImageForReport(screenshot, "captureScreenshot")),
                CheckpointStatus.PASS);
        if (profilerAttachmentStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("report attachment", logText,
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerAttachmentStart));
        }
    }

    static void captureSnapshot(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper) {
        var logMessage = "";
        long profilerSnapshotStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        var pageSnapshot = browserActionsHelper.capturePageSnapshot(helper.getDriver());
        if (profilerSnapshotStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("page snapshot", "Capture page snapshot",
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerSnapshotStart));
        }
        if (pageSnapshot.startsWith("From: <Saved by Blink>")) {
            logMessage = "Capture page snapshot";
        } else if (pageSnapshot.startsWith("<html")) {
            logMessage = "Capture page HTML";
        }
        long profilerAttachmentStart = FlakeProfiler.isEnabled() ? System.nanoTime() : 0L;
        ReportManagerHelper.log(logMessage, List.of(Arrays.asList(
                logMessage,
                new ScreenshotManager().generateAttachmentFileName("captureSnapshot"),
                new ByteArrayInputStream(pageSnapshot.getBytes()))),
                CheckpointStatus.PASS);
        if (profilerAttachmentStart != 0L) {
            FlakeProfiler.recordEvidenceCapture("report attachment", logMessage,
                    TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - profilerAttachmentStart));
        }
    }

    static String readReportedWindowAttribute(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                              Function<WebDriver, String> reader) {
        var value = "";
        try {
            value = reader.apply(helper.getDriver());
            browserActionsHelper.passAction(helper.getDriver(), value);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(helper.getDriver(), value, rootCauseException);
        }
        return value;
    }

    static String readWindowDimension(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                      java.util.function.ToIntFunction<Dimension> dimensionReader) {
        var value = "";
        try {
            value = String.valueOf(dimensionReader.applyAsInt(helper.getDriver().manage().window().getSize()));
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(helper.getDriver(), value, rootCauseException);
        }
        return value;
    }

    static void clearNetworkInterceptors(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper) {
        try {
            helper.clearBrowserNetworkInterceptors();
            browserActionsHelper.passAction(helper.getDriver(), "Cleared network interceptors.");
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(rootCauseException);
        }
    }

    static void internalIntercept(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                  Predicate<org.openqa.selenium.remote.http.HttpRequest> requestPredicate,
                                  org.openqa.selenium.remote.http.HttpResponse mockedResponse) {
        ReportManager.logDiscrete("Configuring network interceptor for \"" + requestPredicate + "\" with a mocked response.");
        ReportManagerHelper.attach("HTTP Response", "Mocked HTTP Response", String.valueOf(mockedResponse));
        registerNetworkInterceptionRule(helper, browserActionsHelper,
                com.shaft.gui.browser.internal.BrowserNetworkInterceptionRule.mock(requestPredicate, request -> mockedResponse),
                "Configured network interceptor.");
    }

    static void registerNetworkInterceptionRule(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                                com.shaft.gui.browser.internal.BrowserNetworkInterceptionRule rule,
                                                String successMessage) {
        try {
            helper.registerBrowserNetworkInterceptionRule(rule);
            browserActionsHelper.passAction(helper.getDriver(), successMessage);
        } catch (Exception rootCauseException) {
            browserActionsHelper.failAction(rootCauseException);
        }
    }

    static void fullScreenWindow(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper,
                                 Runnable maximizeCallback) {
        Dimension initialWindowSize = helper.getDriver().manage().window().getSize();
        ReportManager.logDiscrete("Initial window size: " + initialWindowSize.width + "x" + initialWindowSize.height + ".");
        if (!com.shaft.properties.internal.Properties.platform.executionAddress().equalsIgnoreCase("local")
                && com.shaft.properties.internal.Properties.web.headlessExecution()) {
            maximizeCallback.run();
        } else {
            helper.getDriver().manage().window().fullscreen();
        }
        ReportManager.logDiscrete("Current Windows Size after fullScreen: "
                + helper.getDriver().manage().window().getSize().width + "x"
                + helper.getDriver().manage().window().getSize().height);
        browserActionsHelper.passAction(helper.getDriver(), helper.getDriver().getPageSource());
    }

    static void switchToWindow(DriverFactoryHelper helper, BrowserActionsHelper browserActionsHelper, String nameOrHandle) {
        if (helper.getDriver().getWindowHandles().contains(nameOrHandle)) {
            helper.getDriver().switchTo().window(nameOrHandle);
            browserActionsHelper.passAction(helper.getDriver(), nameOrHandle);
        } else {
            browserActionsHelper.failAction(helper.getDriver(), nameOrHandle);
        }
    }
}
