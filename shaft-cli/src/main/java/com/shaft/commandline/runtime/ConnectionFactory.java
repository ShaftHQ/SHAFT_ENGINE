package com.shaft.commandline.runtime;

import com.shaft.commandline.mcp.HttpMcpClient;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.mcp.StdioMcpClient;
import com.shaft.commandline.session.McpLauncherLocator;
import com.shaft.commandline.session.SessionInfo;
import com.shaft.commandline.session.SessionManager;

import org.jspecify.annotations.Nullable;

import java.net.URI;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * Chooses the MCP transport for a command per the routing rule: if a daemon session is live, connect
 * to it over streamable HTTP (so browser/device state persists); otherwise spawn an ephemeral stdio
 * child. Commands that require live state fail fast when no daemon is running unless {@code --stdio-ok}.
 */
public final class ConnectionFactory implements McpConnector {

    private final SessionManager sessionManager;
    private final McpLauncherLocator locator;

    /**
     * Uses the real session manager and launcher locator.
     */
    public ConnectionFactory() {
        this(new SessionManager(), new McpLauncherLocator());
    }

    /**
     * @param sessionManager the session manager
     * @param locator        the launcher locator
     */
    public ConnectionFactory(SessionManager sessionManager, McpLauncherLocator locator) {
        this.sessionManager = sessionManager;
        this.locator = locator;
    }

    /**
     * @param requiresSession whether the command needs persistent live state (browser/element/capture)
     * @param stdioOk         whether the caller opted in to a throwaway one-shot server
     * @return a connected MCP client the caller must close
     */
    @Override
    public McpClient connect(boolean requiresSession, boolean stdioOk) {
        return connect(requiresSession, stdioOk, null, false, null, null);
    }

    /**
     * Connects to a live named session or starts/spawns a server when allowed.
     *
     * @param requiresSession whether the command requires persistent live state
     * @param stdioOk         whether a throwaway stdio server is permitted
     * @param sessionName     target named session (nullable; defaults to active)
     * @param autoSession     whether to lazily start the named daemon when absent
     * @param toolsets        optional comma-separated toolset selector (nullable)
     * @param headless        optional headless override (nullable)
     * @return a connected MCP client
     */
    public McpClient connect(
            boolean requiresSession,
            boolean stdioOk,
            @Nullable String sessionName,
            boolean autoSession,
            @Nullable String toolsets,
            @Nullable Boolean headless) {
        Optional<SessionInfo> live = sessionManager.liveSession(sessionName);
        if (live.isPresent()) {
            return new HttpMcpClient(URI.create("http://127.0.0.1:" + live.get().port() + "/mcp"));
        }
        if (autoSession) {
            SessionInfo started = sessionManager.start(sessionName, toolsets, headless, null);
            return new HttpMcpClient(URI.create("http://127.0.0.1:" + started.port() + "/mcp"));
        }
        if (sessionName != null && !sessionName.isBlank()) {
            throw new McpException("Named shaft-mcp session '" + sessionName.trim()
                    + "' is not running. Start it with `shaft-cli session start --name " + sessionName.trim() + "` or pass --auto-session.");
        }
        if (requiresSession && !stdioOk) {
            throw new McpException("This command needs a live shaft-mcp session so browser/device "
                    + "state persists across calls. Start one with `shaft-cli session start`, "
                    + "pass --auto-session, or pass --stdio-ok to run a throwaway one-shot server (state is discarded on exit).");
        }
        return StdioMcpClient.spawn(buildStdioCommand(locator.locate().baseCommand(), toolsets));
    }

    static List<String> buildStdioCommand(List<String> base, @Nullable String toolsets) {
        List<String> cmd = new ArrayList<>(base);
        if (cmd.stream().noneMatch(a -> a.startsWith("--shaft.mcp.toolsets="))) {
            cmd.add("--shaft.mcp.toolsets=" + (toolsets == null || toolsets.isBlank() ? "all" : toolsets.trim()));
        }
        return List.copyOf(cmd);
    }

    /**
     * Returns whether a named daemon session is currently alive.
     *
     * @param sessionName target session name (nullable; defaults to active)
     * @return {@code true} if live
     */
    public boolean hasLiveSession(@Nullable String sessionName) {
        return sessionManager.liveSession(sessionName).isPresent();
    }
}
