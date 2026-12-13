package com.shaft.gui.playwright.internal;

import com.microsoft.playwright.Browser;
import com.microsoft.playwright.BrowserContext;
import com.microsoft.playwright.Page;
import com.microsoft.playwright.Playwright;
import com.shaft.gui.capabilities.AutomationBackend;
import com.shaft.tools.io.internal.RuntimeGuiBridge;

import java.nio.file.Path;

/**
 * Thread-local access to the active Playwright session.
 */
public final class PlaywrightSessionManager {
    private static final ThreadLocal<PlaywrightSession> SESSION = new ThreadLocal<>();

    static {
        RuntimeGuiBridge.registerPlaywrightAccess(new RuntimeGuiBridge.PlaywrightAccess() {
            @Override
            public boolean drainConsoleIfActive() {
                PlaywrightSession session = currentSession();
                if (session == null) {
                    return false;
                }
                session.drainConsoleToRecorder();
                return true;
            }

            @Override
            public void stopTraceIfRunning() {
                PlaywrightSession session = currentSession();
                if (session != null && session.traceManager() != null && session.traceManager().isTracingStarted()) {
                    session.traceManager().stop();
                }
            }

            @Override
            public String currentPageContent() {
                Page page = currentPage();
                return page == null ? null : page.content();
            }

            @Override
            public String runtimeBrowserName() {
                PlaywrightSession session = currentSession();
                Browser browser = session == null ? null : session.browser();
                return browser == null || browser.browserType() == null ? null : browser.browserType().name();
            }

            @Override
            public boolean hasActiveSession() {
                return currentSession() != null;
            }

            @Override
            public AutomationBackend activeBackend() {
                PlaywrightSession session = currentSession();
                if (session == null || session.browserContext() == null || session.browserContext().isClosed()) {
                    return AutomationBackend.UNKNOWN;
                }
                Browser browser = session.browser();
                return browser != null && browser.isConnected()
                        ? AutomationBackend.MICROSOFT_PLAYWRIGHT : AutomationBackend.UNKNOWN;
            }

            @Override
            public Path lastTracePath() {
                return PlaywrightTraceManager.getLastTracePath();
            }

            @Override
            public void clearLastTracePath() {
                PlaywrightTraceManager.clearLastTracePath();
            }
        });
    }

    private PlaywrightSessionManager() {
        throw new IllegalStateException("Utility class");
    }

    public static boolean hasSession() {
        return SESSION.get() != null;
    }

    public static PlaywrightSession currentSession() {
        return SESSION.get();
    }

    public static Playwright currentPlaywright() {
        PlaywrightSession session = currentSession();
        return session == null ? null : session.playwright();
    }

    public static Browser currentBrowser() {
        PlaywrightSession session = currentSession();
        return session == null ? null : session.browser();
    }

    public static BrowserContext currentBrowserContext() {
        PlaywrightSession session = currentSession();
        return session == null ? null : session.browserContext();
    }

    public static Page currentPage() {
        PlaywrightSession session = currentSession();
        return session == null ? null : session.page();
    }

    static PlaywrightSession setSession(PlaywrightSession session) {
        SESSION.set(session);
        return session;
    }

    /**
     * Detaches the thread-local Playwright session reference without closing its underlying browser/page.
     * Useful when pooled worker threads switch between concurrent MCP sessions.
     *
     * @return previously bound session, or null
     */
    public static PlaywrightSession detachSession() {
        PlaywrightSession existing = SESSION.get();
        SESSION.remove();
        return existing;
    }

    /**
     * Rebinds a detached {@link PlaywrightSession} to the current thread (or clears if null).
     *
     * @param session session to bind, or null to clear
     */
    public static void bindSession(PlaywrightSession session) {
        if (session == null) {
            SESSION.remove();
        } else {
            SESSION.set(session);
        }
    }

    public static void clearSession() {
        PlaywrightSession session = currentSession();
        if (session != null) {
            session.close();
        }
        SESSION.remove();
    }
}
