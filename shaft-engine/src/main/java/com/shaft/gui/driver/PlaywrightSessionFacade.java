package com.shaft.gui.driver;

import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.gui.playwright.internal.PlaywrightSessionManager;

import javax.annotation.Nullable;

/**
 * Public facade for detaching, binding, and closing thread-local Playwright sessions across
 * pooled callers (such as {@code shaft-mcp}) without exposing {@code com.shaft.gui.playwright.internal.*}.
 */
public final class PlaywrightSessionFacade {
    /** Opaque handle owning a detached Playwright session. */
    public static final class SessionHandle implements AutoCloseable {
        private final PlaywrightSession session;

        private SessionHandle(PlaywrightSession session) {
            this.session = session;
        }

        @Override
        public void close() {
            session.close();
        }
    }

    private PlaywrightSessionFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Detaches the current thread's Playwright session without closing it, or returns {@code null}. */
    public static @Nullable SessionHandle detachSession() {
        PlaywrightSession detached = PlaywrightSessionManager.detachSession();
        return detached == null ? null : new SessionHandle(detached);
    }

    /** Rebinds a previously detached Playwright session to the current thread, or clears if {@code null}. */
    public static void bindSession(@Nullable SessionHandle handle) {
        PlaywrightSessionManager.bindSession(handle == null ? null : handle.session);
    }

    /** Closes and clears any Playwright session bound to the current thread. */
    public static void clearSession() {
        PlaywrightSessionManager.clearSession();
    }
}
