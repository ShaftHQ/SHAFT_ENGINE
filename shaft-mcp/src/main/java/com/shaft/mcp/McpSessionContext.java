package com.shaft.mcp;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.PlaywrightSessionFacade;
import org.jspecify.annotations.Nullable;

import java.sql.Connection;
import java.sql.SQLException;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Isolated per-session runtime state managed by {@link McpSessionRegistry}.
 * Holds driver handles, active display mode, API cookie/header jars, named DB connections,
 * desktop Xvfb state, and element ref (@eN) snapshots with zero cross-session bleed.
 */
final class McpSessionContext implements AutoCloseable {
    final String sessionId;
    final boolean stateless;
    private final Instant createdAt = Instant.now();
    private volatile Instant lastTouched = createdAt;
    private volatile Duration idleTtl;

    private volatile ActiveEngine activeEngine = ActiveEngine.NONE;
    private volatile ExecutionMode executionMode = ExecutionMode.HEADLESS;
    private volatile @Nullable BrowserType browserType;
    private volatile String viewport = "";
    private volatile String colorScheme = "";
    private volatile String locale = "";
    private volatile String timezoneId = "";
    private volatile boolean bidiEnabled = true;
    private volatile boolean recordVideo = false;
    private volatile boolean demoOverlay = false;
    private volatile long demoOverlayStartedAtEpochMs = 0L;
    private volatile double lastCursorX = 0.0;
    private volatile double lastCursorY = 0.0;
    private final List<McpDemoOverlayHelper.ActionTiming> demoTimings = new ArrayList<>();

    private volatile SHAFT.GUI.@Nullable WebDriver webDriver;
    private volatile SHAFT.GUI.@Nullable Playwright playwrightDriver;
    private volatile PlaywrightSessionFacade.@Nullable SessionHandle detachedPlaywrightSession;
    private final Properties threadLocalProperties = new Properties();
    private volatile String activeDesktopBackend = "";
    private volatile String activeDesktopWindow = "";
    private volatile String xvfbDisplay = "";
    private volatile @Nullable Process xvfbProcess;

    private volatile SHAFT.@Nullable API apiClient;
    private volatile String apiBaseUrl = "";
    private final Map<String, String> apiDefaultHeaders = new LinkedHashMap<>();
    private final Map<String, String> apiCookies = new LinkedHashMap<>();

    private final Map<String, JdbcConnectionHandle> dbConnections = new ConcurrentHashMap<>();
    private final Map<String, ElementRefEntry> elementRefs = new ConcurrentHashMap<>();
    private volatile String lastAriaSnapshotHash = "";
    private volatile String lastAriaSnapshotText = "";

    McpSessionContext(String sessionId, boolean stateless, Duration idleTtl) {
        this.sessionId = sessionId;
        this.stateless = stateless;
        this.idleTtl = idleTtl == null ? Duration.ofMinutes(30) : idleTtl;
    }

    void touch() {
        this.lastTouched = Instant.now();
    }

    Instant createdAt() {
        return createdAt;
    }

    Instant lastTouched() {
        return lastTouched;
    }

    Duration idleTtl() {
        return idleTtl;
    }

    void setIdleTtl(Duration idleTtl) {
        if (idleTtl != null && !idleTtl.isNegative() && !idleTtl.isZero()) {
            this.idleTtl = idleTtl;
        }
    }

    boolean isExpired(Instant now) {
        return !stateless && !"default".equals(sessionId)
                && Duration.between(lastTouched, now).compareTo(idleTtl) > 0;
    }

    ActiveEngine activeEngine() {
        return activeEngine;
    }

    void setActiveEngine(ActiveEngine activeEngine) {
        this.activeEngine = activeEngine == null ? ActiveEngine.NONE : activeEngine;
        touch();
    }

    ExecutionMode executionMode() {
        return executionMode;
    }

    void setExecutionMode(ExecutionMode executionMode) {
        this.executionMode = executionMode == null ? ExecutionMode.HEADLESS : executionMode;
        touch();
    }

    @Nullable BrowserType browserType() {
        return browserType;
    }

    void setBrowserType(@Nullable BrowserType browserType) {
        this.browserType = browserType;
        touch();
    }

    String viewport() {
        return viewport;
    }

    void setViewport(@Nullable String viewport) {
        this.viewport = viewport == null ? "" : viewport;
    }

    String colorScheme() {
        return colorScheme;
    }

    void setColorScheme(@Nullable String colorScheme) {
        this.colorScheme = colorScheme == null ? "" : colorScheme;
    }

    String locale() {
        return locale;
    }

    void setLocale(@Nullable String locale) {
        this.locale = locale == null ? "" : locale;
    }

    String timezoneId() {
        return timezoneId;
    }

    void setTimezoneId(@Nullable String timezoneId) {
        this.timezoneId = timezoneId == null ? "" : timezoneId;
    }

    boolean bidiEnabled() {
        return bidiEnabled;
    }

    void setBidiEnabled(boolean bidiEnabled) {
        this.bidiEnabled = bidiEnabled;
    }

    boolean recordVideo() {
        return recordVideo;
    }

    void setRecordVideo(boolean recordVideo) {
        this.recordVideo = recordVideo;
    }

    boolean demoOverlay() {
        return demoOverlay;
    }

    void setDemoOverlay(boolean demoOverlay) {
        this.demoOverlay = demoOverlay;
        if (demoOverlay && demoOverlayStartedAtEpochMs == 0L) {
            this.demoOverlayStartedAtEpochMs = System.currentTimeMillis();
        }
    }

    long demoOverlayStartedAtEpochMs() {
        return demoOverlayStartedAtEpochMs;
    }

    double[] lastCursorPosition() {
        return new double[]{lastCursorX, lastCursorY};
    }

    void updateCursorPosition(double x, double y) {
        this.lastCursorX = x;
        this.lastCursorY = y;
    }

    void recordDemoTiming(String action, String target, @Nullable Double x, @Nullable Double y, String status) {
        long start = demoOverlayStartedAtEpochMs;
        long offset = start <= 0L ? 0L : Math.max(0L, System.currentTimeMillis() - start);
        synchronized (demoTimings) {
            demoTimings.add(new McpDemoOverlayHelper.ActionTiming(offset, action, target, x, y, status));
        }
        if (x != null && y != null) {
            updateCursorPosition(x, y);
        }
    }

    List<McpDemoOverlayHelper.ActionTiming> demoTimingsSnapshot() {
        synchronized (demoTimings) {
            return List.copyOf(demoTimings);
        }
    }

    void clearDemoTimings() {
        synchronized (demoTimings) {
            demoTimings.clear();
        }
        this.demoOverlayStartedAtEpochMs = 0L;
    }

    SHAFT.GUI.@Nullable WebDriver webDriver() {
        return webDriver;
    }

    void setWebDriver(SHAFT.GUI.@Nullable WebDriver webDriver) {
        this.webDriver = webDriver;
        touch();
    }

    SHAFT.GUI.@Nullable Playwright playwrightDriver() {
        return playwrightDriver;
    }

    void setPlaywrightDriver(SHAFT.GUI.@Nullable Playwright playwrightDriver) {
        this.playwrightDriver = playwrightDriver;
        touch();
    }

    PlaywrightSessionFacade.@Nullable SessionHandle detachedPlaywrightSession() {
        return detachedPlaywrightSession;
    }

    void setDetachedPlaywrightSession(PlaywrightSessionFacade.@Nullable SessionHandle session) {
        this.detachedPlaywrightSession = session;
    }

    Properties snapshotProperties() {
        synchronized (threadLocalProperties) {
            Properties copy = new Properties();
            copy.putAll(threadLocalProperties);
            return copy;
        }
    }

    void saveProperties(Properties props) {
        synchronized (threadLocalProperties) {
            threadLocalProperties.clear();
            if (props != null) {
                threadLocalProperties.putAll(props);
            }
        }
    }

    String activeDesktopBackend() {
        return activeDesktopBackend;
    }

    void setActiveDesktopBackend(String backend) {
        this.activeDesktopBackend = backend == null ? "" : backend;
        touch();
    }

    String activeDesktopWindow() {
        return activeDesktopWindow;
    }

    void setActiveDesktopWindow(String window) {
        this.activeDesktopWindow = window == null ? "" : window;
        touch();
    }

    String xvfbDisplay() {
        return xvfbDisplay;
    }

    void setXvfb(@Nullable String display, @Nullable Process process) {
        stopXvfb();
        this.xvfbDisplay = display == null ? "" : display;
        this.xvfbProcess = process;
        touch();
    }

    void stopXvfb() {
        Process process = this.xvfbProcess;
        this.xvfbProcess = null;
        this.xvfbDisplay = "";
        if (process != null && process.isAlive()) {
            process.destroy();
        }
    }

    SHAFT.@Nullable API apiClient() {
        return apiClient;
    }

    void setApiClient(SHAFT.@Nullable API apiClient, @Nullable String baseUrl) {
        this.apiClient = apiClient;
        this.apiBaseUrl = baseUrl == null ? "" : baseUrl;
        touch();
    }

    String apiBaseUrl() {
        return apiBaseUrl;
    }

    synchronized Map<String, String> apiDefaultHeaders() {
        return new LinkedHashMap<>(apiDefaultHeaders);
    }

    synchronized void putApiHeaders(Map<String, String> headers) {
        if (headers != null) {
            apiDefaultHeaders.putAll(headers);
        }
        touch();
    }

    synchronized Map<String, String> apiCookies() {
        return new LinkedHashMap<>(apiCookies);
    }

    synchronized void putApiCookies(Map<String, String> cookies) {
        if (cookies != null) {
            apiCookies.putAll(cookies);
        }
        touch();
    }

    void putDbConnection(String connectionId, JdbcConnectionHandle handle) {
        JdbcConnectionHandle previous = dbConnections.put(connectionId, handle);
        if (previous != null && !java.util.Objects.equals(previous, handle)) {
            previous.closeQuietly();
        }
        touch();
    }

    @Nullable JdbcConnectionHandle dbConnection(@Nullable String connectionId) {
        String key = (connectionId == null || connectionId.isBlank()) ? "default" : connectionId.trim();
        return dbConnections.get(key);
    }

    @Nullable JdbcConnectionHandle removeDbConnection(@Nullable String connectionId) {
        String key = (connectionId == null || connectionId.isBlank()) ? "default" : connectionId.trim();
        JdbcConnectionHandle handle = dbConnections.remove(key);
        if (handle != null) {
            handle.closeQuietly();
        }
        return handle;
    }

    List<String> dbConnectionIds() {
        return new ArrayList<>(dbConnections.keySet());
    }

    void replaceElementRefs(Map<String, ElementRefEntry> refs, String hash, String rawSnapshot) {
        elementRefs.clear();
        if (refs != null) {
            elementRefs.putAll(refs);
        }
        lastAriaSnapshotHash = hash == null ? "" : hash;
        lastAriaSnapshotText = rawSnapshot == null ? "" : rawSnapshot;
        touch();
    }

    @Nullable ElementRefEntry elementRef(@Nullable String refToken) {
        if (refToken == null) {
            return null;
        }
        String normalized = refToken.trim();
        return elementRefs.get(normalized);
    }

    int elementRefCount() {
        return elementRefs.size();
    }

    String lastAriaSnapshotHash() {
        return lastAriaSnapshotHash;
    }

    String lastAriaSnapshotText() {
        return lastAriaSnapshotText;
    }

    @Override
    public void close() {
        SHAFT.GUI.WebDriver wd = this.webDriver;
        this.webDriver = null;
        if (wd != null) {
            try {
                wd.quit();
            } catch (RuntimeException ignored) {
                // Best-effort cleanup during teardown/reaping.
            }
        }
        SHAFT.GUI.Playwright pw = this.playwrightDriver;
        this.playwrightDriver = null;
        if (pw != null) {
            try {
                pw.quit();
            } catch (RuntimeException ignored) {
                // Best-effort cleanup during teardown/reaping.
            }
        }
        PlaywrightSessionFacade.SessionHandle detached = this.detachedPlaywrightSession;
        this.detachedPlaywrightSession = null;
        if (detached != null) {
            try {
                detached.close();
            } catch (RuntimeException ignored) {
                // Best-effort cleanup during teardown/reaping.
            }
        }
        synchronized (threadLocalProperties) {
            threadLocalProperties.clear();
        }
        stopXvfb();
        for (String id : List.copyOf(dbConnections.keySet())) {
            removeDbConnection(id);
        }
        elementRefs.clear();
        clearDemoTimings();
        demoOverlay = false;
        activeEngine = ActiveEngine.NONE;
    }

    record ElementRefEntry(String ref, String role, String name, String cssSelector, String xpath, String strategy, String value) {
    }

    record JdbcConnectionHandle(
            String connectionId,
            String jdbcUrl,
            String dialect,
            boolean readOnlyDefault,
            Connection connection) {

        void closeQuietly() {
            if (connection != null) {
                try {
                    if (!connection.isClosed()) {
                        connection.close();
                    }
                } catch (SQLException ignored) {
                    // Best-effort cleanup.
                }
            }
        }
    }
}
