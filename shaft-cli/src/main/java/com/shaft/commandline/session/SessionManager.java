package com.shaft.commandline.session;

import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.util.Json;
import tools.jackson.databind.node.ObjectNode;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.Socket;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * Orchestrates the shaft-cli HTTP daemon session lifecycle: starting shaft-mcp in its HTTP
 * profile, tracking whether it is still alive, and stopping it.
 */
public final class SessionManager {

    private static final Duration READINESS_TIMEOUT = Duration.ofSeconds(60);
    private static final Duration READINESS_POLL_INTERVAL = Duration.ofMillis(500);
    private static final Duration STOP_GRACE_PERIOD = Duration.ofSeconds(10);
    private static final int LOG_TAIL_LINES = 20;

    private final McpLauncherLocator locator;
    private final SessionStore store;
    private final HttpClient httpClient;

    /**
     * Creates a manager backed by a real launcher locator and the default session store.
     */
    public SessionManager() {
        this(new McpLauncherLocator(), new SessionStore());
    }

    /**
     * Creates a manager with injectable collaborators, for tests.
     *
     * @param locator resolves how to launch shaft-mcp
     * @param store   persists session metadata
     */
    public SessionManager(McpLauncherLocator locator, SessionStore store) {
        this.locator = locator;
        this.store = store;
        this.httpClient = HttpClient.newBuilder()
                .connectTimeout(Duration.ofSeconds(5))
                .build();
    }

    /**
     * Starts the shaft-mcp HTTP daemon, waits for it to become ready, and persists its session
     * metadata.
     *
     * @return the newly started session's metadata
     * @throws McpException if a session is already running, the process fails to launch, or it
     *                       does not become ready within the readiness timeout
     */
    public SessionInfo start() {
        return start("default", null, null, null);
    }

    /**
     * Starts a named MCP session daemon with optional toolsets, headless override, and idle TTL.
     *
     * @param sessionName logical session name (nullable; defaults to {@code "default"})
     * @param toolsets    optional comma-separated toolset selector
     * @param headless    optional headless override
     * @param idleTtl     optional idle timeout before reaping
     * @return live {@link SessionInfo}
     */
    public SessionInfo start(@Nullable String sessionName, @Nullable String toolsets, @Nullable Boolean headless, @Nullable Duration idleTtl) {
        SessionStore targetStore = store.forName(sessionName);
        String resolvedName = SessionStore.sanitizeSessionName(sessionName);
        Optional<SessionInfo> existing = liveSession(resolvedName);
        if (existing.isPresent()) {
            throw new McpException("a shaft-cli session '" + resolvedName + "' is already running on port "
                    + existing.get().port() + "; run `shaft-cli session stop --name " + resolvedName + "` first");
        }

        int port = FreePort.find();
        LaunchSpec spec = locator.locate();
        List<String> command = buildStartCommand(spec, port, toolsets, headless, idleTtl);
        Path logFile = logFile(port);
        Process process = launch(command, logFile);
        waitForReadiness(process, port, logFile);

        SessionInfo info = new SessionInfo(port, process.pid(), spec.jarPath(), Instant.now().toString());
        targetStore.save(info);
        if (!"default".equals(resolvedName)) {
            store.setCurrentSessionName(resolvedName);
        }
        return info;
    }

    List<String> buildStartCommand(
            LaunchSpec spec, int port, @Nullable String toolsets, @Nullable Boolean headless, @Nullable Duration idleTtl) {
        List<String> command = new ArrayList<>(spec.baseCommand());
        if (headless != null && !command.isEmpty()) {
            int insertIdx = Math.max(1, command.indexOf("-jar"));
            command.add(insertIdx, "-DheadlessExecution=" + headless);
        }
        command.add("--spring.profiles.active=http");
        command.add("--server.port=" + port);
        command.add("--shaft.mcp.toolsets=" + (toolsets == null || toolsets.isBlank() ? "all" : toolsets.trim()));
        if (headless != null) {
            command.add("--headlessExecution=" + headless);
        }
        if (idleTtl != null && !idleTtl.isZero() && !idleTtl.isNegative()) {
            command.add("--shaft.mcp.idleTtlSeconds=" + idleTtl.toSeconds());
        }
        return command;
    }

    /** Checks the status of the currently active session. */
    public SessionStatus status() {
        return status(store.currentSessionName());
    }

    /** Checks the status of the named session. */
    public SessionStatus status(@Nullable String sessionName) {
        Optional<SessionInfo> info = store.forName(sessionName).load();
        if (info.isEmpty()) {
            return new SessionStatus(false, null);
        }
        return new SessionStatus(isRunning(info.get()), info.get());
    }

    /** Stops the currently active session daemon if running. */
    public boolean stop() {
        return stop(store.currentSessionName());
    }

    /** Stops the named session daemon if running and clears its marker. */
    public boolean stop(@Nullable String sessionName) {
        SessionStore targetStore = store.forName(sessionName);
        Optional<SessionInfo> info = targetStore.load();
        if (info.isEmpty()) {
            return false;
        }
        try {
            ProcessHandle.of(info.get().pid()).ifPresent(SessionManager::terminate);
        } finally {
            targetStore.clear();
        }
        return true;
    }

    /** Lists all persisted sessions with live status and active-session marker. */
    public List<NamedSessionStatus> list() {
        String active = store.currentSessionName();
        List<NamedSessionStatus> out = new ArrayList<>();
        for (String name : store.listSessionNames()) {
            SessionStatus st = status(name);
            out.add(new NamedSessionStatus(name, name.equals(active), st.running(), st.info()));
        }
        return out;
    }

    /** Selects the named session as active for subsequent CLI invocations. */
    public void use(String sessionName) {
        if (sessionName == null || sessionName.isBlank()) {
            throw new McpException("Session name must not be blank.");
        }
        store.setCurrentSessionName(sessionName.trim());
    }

    /** Removes persisted markers whose background daemon processes are no longer alive. */
    public int prune() {
        int removed = 0;
        for (String name : store.listSessionNames()) {
            SessionStatus st = status(name);
            if (!st.running()) {
                store.forName(name).clear();
                removed++;
            }
        }
        return removed;
    }

    /** Returns live session metadata for the active session, if running. */
    public Optional<SessionInfo> liveSession() {
        return liveSession(store.currentSessionName());
    }

    /** Returns live session metadata for the named session, if running. */
    public Optional<SessionInfo> liveSession(@Nullable String sessionName) {
        String resolved = (sessionName == null || sessionName.isBlank())
                ? store.currentSessionName() : SessionStore.sanitizeSessionName(sessionName);
        return store.forName(resolved).load().filter(SessionManager::isRunning);
    }

    private static boolean isRunning(SessionInfo info) {
        if (!ProcessHandle.of(info.pid()).map(ProcessHandle::isAlive).orElse(false)) {
            return false;
        }
        return info.pid() == ProcessHandle.current().pid() || (info.port() > 0 && canConnect(info.port()));
    }

    /** Named session descriptor with active flag, liveness status, and persisted session metadata. */
    public record NamedSessionStatus(String name, boolean active, boolean running, @Nullable SessionInfo info) {
    }

    private static void terminate(ProcessHandle handle) {
        List<ProcessHandle> descendants = handle.descendants().toList();
        if (handle.isAlive()) {
            descendants.forEach(ProcessHandle::destroy);
            handle.destroy();
            try {
                handle.onExit().get(STOP_GRACE_PERIOD.toMillis(), java.util.concurrent.TimeUnit.MILLISECONDS);
            } catch (Exception ignored) {
                // Force kill below.
            }
        }
        descendants.stream().filter(ProcessHandle::isAlive).forEach(ProcessHandle::destroyForcibly);
        if (handle.isAlive()) {
            handle.destroyForcibly();
        }
    }

    private Process launch(List<String> command, Path logFile) {
        try {
            Path parent = logFile.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            ProcessBuilder builder = new ProcessBuilder(command)
                    .redirectOutput(ProcessBuilder.Redirect.appendTo(logFile.toFile()))
                    .redirectError(ProcessBuilder.Redirect.appendTo(logFile.toFile()));
            return builder.start();
        } catch (IOException exception) {
            throw new McpException("Failed to launch shaft-mcp daemon: " + exception.getMessage(), exception);
        }
    }

    private void waitForReadiness(Process process, int port, Path logFile) {
        Instant deadline = Instant.now().plus(READINESS_TIMEOUT);
        while (Instant.now().isBefore(deadline)) {
            if (!process.isAlive()) {
                throw new McpException("shaft-mcp daemon exited during startup (exit code "
                        + process.exitValue() + "). Last log lines from '" + logFile + "':\n"
                        + tailLog(logFile));
            }
            if (isReady(port)) {
                return;
            }
            sleep(READINESS_POLL_INTERVAL);
        }
        process.destroyForcibly();
        throw new McpException("shaft-mcp daemon did not become ready on port " + port + " within "
                + READINESS_TIMEOUT.getSeconds() + "s. Last log lines from '" + logFile + "':\n" + tailLog(logFile));
    }

    private boolean isReady(int port) {
        if (!canConnect(port)) {
            return false;
        }
        try {
            ObjectNode params = Json.newObject();
            params.putObject("capabilities");
            ObjectNode clientInfo = params.putObject("clientInfo");
            clientInfo.put("name", "shaft-cli");
            clientInfo.put("version", "1.0");
            params.put("protocolVersion", "2025-03-26");

            ObjectNode request = Json.newObject();
            request.put("jsonrpc", "2.0");
            request.put("id", 1);
            request.put("method", "initialize");
            request.set("params", params);

            HttpRequest httpRequest = HttpRequest.newBuilder()
                    .uri(URI.create("http://127.0.0.1:" + port + "/mcp"))
                    .header("Content-Type", "application/json")
                    .header("Accept", "application/json, text/event-stream")
                    .timeout(Duration.ofSeconds(5))
                    .POST(HttpRequest.BodyPublishers.ofString(
                            Json.MAPPER.writeValueAsString(request), StandardCharsets.UTF_8))
                    .build();
            HttpResponse<Void> response = httpClient.send(httpRequest, HttpResponse.BodyHandlers.discarding());
            return response.statusCode() == 200;
        } catch (IOException | RuntimeException exception) {
            return false;
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    private static boolean canConnect(int port) {
        try (Socket socket = new Socket()) {
            socket.connect(new InetSocketAddress("127.0.0.1", port), 500);
            return true;
        } catch (IOException exception) {
            return false;
        }
    }

    private static void sleep(Duration duration) {
        try {
            Thread.sleep(duration.toMillis());
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
            throw new McpException("Interrupted while waiting for shaft-mcp daemon readiness.", exception);
        }
    }

    private static Path logFile(int port) {
        return Path.of(System.getProperty("user.home"), ".shaft", "logs", "daemon-" + port + ".log");
    }

    private static String tailLog(Path logFile) {
        try {
            List<String> lines = Files.readAllLines(logFile, StandardCharsets.UTF_8);
            int fromIndex = Math.max(0, lines.size() - LOG_TAIL_LINES);
            return String.join("\n", lines.subList(fromIndex, lines.size()));
        } catch (IOException exception) {
            return "(log file unavailable: " + exception.getMessage() + ")";
        }
    }
}
