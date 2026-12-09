package com.shaft.mcp;

import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.gui.playwright.internal.PlaywrightSessionManager;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;

import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import org.jspecify.annotations.Nullable;

/**
 * Thread-safe registry of concurrent named MCP sessions plus short-lived single-shot stateless scopes.
 * Always cleans up its {@link ThreadLocal} binding via {@link SessionScope#close()} so pooled HTTP
 * worker threads never retain stale session references.
 */
final class McpSessionRegistry {
    static final String DEFAULT_SESSION_ID = "default";
    private static final Duration DEFAULT_IDLE_TTL = Duration.ofMinutes(30);
    private static final ConcurrentHashMap<String, McpSessionContext> SESSIONS = new ConcurrentHashMap<>();
    private static final ThreadLocal<String> ACTIVE_SESSION_ID = new ThreadLocal<>();
    private static final AtomicReference<String> DEFAULT_SELECTED_SESSION_ID = new AtomicReference<>(DEFAULT_SESSION_ID);
    private static final ScheduledExecutorService REAPER = startReaper();

    static {
        SESSIONS.putIfAbsent(DEFAULT_SESSION_ID, new McpSessionContext(DEFAULT_SESSION_ID, false, DEFAULT_IDLE_TTL));
    }

    private McpSessionRegistry() {
    }

    @SuppressWarnings("FutureReturnValueIgnored")
    private static ScheduledExecutorService startReaper() {
        ScheduledExecutorService executor = Executors.newSingleThreadScheduledExecutor(runnable -> {
            Thread thread = new Thread(runnable, "shaft-mcp-session-reaper");
            thread.setDaemon(true);
            return thread;
        });
        executor.scheduleAtFixedRate(McpSessionRegistry::pruneExpired, 60, 60, TimeUnit.SECONDS);
        return executor;
    }

    /** Returns the session bound to the current execution scope, or {@value #DEFAULT_SESSION_ID}. */
    static McpSessionContext currentSession() {
        String id = ACTIVE_SESSION_ID.get();
        McpSessionContext context = session(id == null || id.isBlank() ? DEFAULT_SESSION_ID : id);
        context.touch();
        return context;
    }

    /** Returns or creates the named session (defaults to {@value #DEFAULT_SESSION_ID}). */
    static McpSessionContext session(String sessionId) {
        String resolved = normalizeSessionId(sessionId);
        McpSessionContext context = SESSIONS.computeIfAbsent(
                resolved,
                id -> new McpSessionContext(id, false, DEFAULT_IDLE_TTL));
        context.touch();
        return context;
    }

    /** Returns an existing session if present, without creating a new entry. */
    static @Nullable McpSessionContext existingSession(@Nullable String sessionId) {
        return SESSIONS.get(normalizeSessionId(sessionId));
    }

    static String currentSessionId() {
        String id = ACTIVE_SESSION_ID.get();
        if (id != null && !id.isBlank()) {
            return id;
        }
        String selected = DEFAULT_SELECTED_SESSION_ID.get();
        return (selected == null || selected.isBlank()) ? DEFAULT_SESSION_ID : selected;
    }

    /** Selects the active fallback session for requests that omit sessionId. */
    static McpSessionContext selectSession(String sessionId) {
        McpSessionContext ctx = session(sessionId);
        DEFAULT_SELECTED_SESSION_ID.set(ctx.sessionId);
        return ctx;
    }

    /**
     * Binds either a temporary stateless session (disposed cleanly on {@link SessionScope#close()})
     * or a named stateful session for the lifetime of a try-with-resources block.
     */
    static SessionScope enterScope(String sessionId, Boolean stateless) {
        String previous = ACTIVE_SESSION_ID.get();
        Properties previousProperties = ThreadLocalPropertiesManager.snapshot();
        PlaywrightSession previousPlaywright = PlaywrightSessionManager.detachSession();
        if (Boolean.TRUE.equals(stateless)) {
            String tempId = "stateless-" + UUID.randomUUID();
            McpSessionContext temp = new McpSessionContext(tempId, true, Duration.ofMinutes(5));
            SESSIONS.put(tempId, temp);
            ACTIVE_SESSION_ID.set(tempId);
            ThreadLocalPropertiesManager.clear();
            return new SessionScope(previous, previousProperties, previousPlaywright, temp, true);
        }
        String resolved = (sessionId == null || sessionId.isBlank())
                ? currentSessionId()
                : normalizeSessionId(sessionId);
        McpSessionContext target = session(resolved);
        ACTIVE_SESSION_ID.set(target.sessionId);
        ThreadLocalPropertiesManager.restore(target.snapshotProperties());
        if (target.detachedPlaywrightSession() != null) {
            PlaywrightSessionManager.bindSession(target.detachedPlaywrightSession());
        }
        return new SessionScope(previous, previousProperties, previousPlaywright, target, false);
    }

    static <T> T runInScope(@Nullable String sessionId, @Nullable Boolean stateless, Supplier<T> action) {
        Objects.requireNonNull(action, "action");
        try (SessionScope ignored = enterScope(sessionId, stateless)) {
            return action.get();
        }
    }

    static void runInScope(@Nullable String sessionId, @Nullable Boolean stateless, Runnable action) {
        Objects.requireNonNull(action, "action");
        try (SessionScope ignored = enterScope(sessionId, stateless)) {
            action.run();
        }
    }

    static List<SessionSummary> listSessions() {
        Instant now = Instant.now();
        List<SessionSummary> summaries = new ArrayList<>();
        for (Map.Entry<String, McpSessionContext> entry : SESSIONS.entrySet()) {
            McpSessionContext ctx = entry.getValue();
            if (ctx.stateless) {
                continue;
            }
            summaries.add(new SessionSummary(
                    ctx.sessionId,
                    ctx.activeEngine().name(),
                    ctx.executionMode().name(),
                    ctx.webDriver() != null || ctx.playwrightDriver() != null,
                    ctx.dbConnectionIds(),
                    ctx.elementRefCount(),
                    ctx.idleTtl().toSeconds(),
                    ctx.lastTouched().toString(),
                    ctx.isExpired(now)));
        }
        summaries.sort(Comparator.comparing(SessionSummary::sessionId));
        return summaries;
    }

    static boolean closeSession(String sessionId) {
        String normalized = normalizeSessionId(sessionId);
        if (normalized.equals(DEFAULT_SELECTED_SESSION_ID.get())) {
            DEFAULT_SELECTED_SESSION_ID.set(DEFAULT_SESSION_ID);
        }
        McpSessionContext removed = DEFAULT_SESSION_ID.equals(normalized)
                ? SESSIONS.get(DEFAULT_SESSION_ID)
                : SESSIONS.remove(normalized);
        if (removed == null) {
            return false;
        }
        removed.close();
        return true;
    }

    static int pruneExpired() {
        return pruneExpired(Instant.now());
    }

    static int pruneExpired(Instant now) {
        int closed = 0;
        for (Map.Entry<String, McpSessionContext> entry : List.copyOf(SESSIONS.entrySet())) {
            McpSessionContext ctx = entry.getValue();
            if (ctx.isExpired(now) && SESSIONS.remove(entry.getKey(), ctx)) {
                ctx.close();
                closed++;
            }
        }
        return closed;
    }

    private static String normalizeSessionId(String sessionId) {
        if (sessionId == null || sessionId.isBlank()) {
            return DEFAULT_SESSION_ID;
        }
        return sessionId.trim();
    }

    /** Closes any temporary stateless session and restores the caller thread's prior bindings. */
    static final class SessionScope implements AutoCloseable {
        private final String previousSessionId;
        private final Properties previousProperties;
        private final PlaywrightSession previousPlaywright;
        private final McpSessionContext context;
        private final boolean disposeOnClose;

        private SessionScope(
                String previousSessionId,
                Properties previousProperties,
                PlaywrightSession previousPlaywright,
                McpSessionContext context,
                boolean disposeOnClose) {
            this.previousSessionId = previousSessionId;
            this.previousProperties = previousProperties;
            this.previousPlaywright = previousPlaywright;
            this.context = context;
            this.disposeOnClose = disposeOnClose;
        }

        McpSessionContext context() {
            return context;
        }

        @Override
        public void close() {
            try {
                if (disposeOnClose) {
                    SESSIONS.remove(context.sessionId, context);
                    PlaywrightSessionManager.clearSession();
                    context.close();
                } else {
                    context.saveProperties(ThreadLocalPropertiesManager.snapshot());
                    context.setDetachedPlaywrightSession(PlaywrightSessionManager.detachSession());
                }
            } finally {
                ThreadLocalPropertiesManager.restore(previousProperties);
                PlaywrightSessionManager.bindSession(previousPlaywright);
                if (previousSessionId == null || previousSessionId.isBlank()) {
                    ACTIVE_SESSION_ID.remove();
                } else {
                    ACTIVE_SESSION_ID.set(previousSessionId);
                }
            }
        }
    }

    record SessionSummary(
            String sessionId,
            String activeEngine,
            String executionMode,
            boolean browserOpen,
            List<String> dbConnections,
            int cachedElementRefs,
            long idleTtlSeconds,
            String lastTouched,
            boolean expired) {
    }
}
