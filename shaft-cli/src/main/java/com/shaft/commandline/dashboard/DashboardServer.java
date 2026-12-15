package com.shaft.commandline.dashboard;

import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import org.jspecify.annotations.Nullable;

import java.awt.Desktop;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.net.BindException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.URLDecoder;
import java.nio.ByteBuffer;
import java.nio.CharBuffer;
import java.nio.charset.CharsetDecoder;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.SecureRandom;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

/**
 * Local-only ({@code 127.0.0.1}) HTTP server serving the SHAFT Execution Dashboard web UI
 * and CSRF-protected JSON/SSE APIs.
 */
public final class DashboardServer {

    private static final int MAX_JSON_BODY_BYTES = 1_048_576;
    private static final int MAX_ATTACHMENT_TEXT_BYTES = 131_072;
    private static final long MAX_ATTACHMENT_IMAGE_BYTES = 25L * 1024L * 1024L;
    private static final String WEB_RESOURCE_ROOT = "/com/shaft/commandline/dashboard/web";
    private static final SecureRandom TOKEN_RNG = new SecureRandom();

    private static final class PayloadTooLargeException extends RuntimeException {
        private static final long serialVersionUID = 1L;

        PayloadTooLargeException(String message) {
            super(message);
        }
    }

    private final Path repoRoot;
    private final String sessionToken;
    private final DashboardProcessStreamer streamer;
    private final DashboardSystemProbe systemProbe;
    private final DashboardSuiteCatalog suiteCatalog;
    private final DashboardTestRunner testRunner;
    private final DashboardResultInspector resultInspector;
    private final DashboardScheduleManager scheduleManager;

    private volatile @Nullable HttpServer server;
    private volatile @Nullable ExecutorService httpExecutor;
    private volatile int boundPort;

    /**
     * Creates a dashboard server bound to {@code repoRoot}.
     *
     * @param repoRoot target repository directory
     */
    public DashboardServer(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.sessionToken = generateToken();
        this.streamer = new DashboardProcessStreamer(this.repoRoot);
        this.systemProbe = new DashboardSystemProbe(this.repoRoot);
        this.suiteCatalog = new DashboardSuiteCatalog(this.repoRoot);
        this.testRunner = new DashboardTestRunner(this.repoRoot, this.streamer);
        this.resultInspector = new DashboardResultInspector(this.repoRoot);
        this.scheduleManager = new DashboardScheduleManager(
                this.repoRoot, this.testRunner, this.streamer, this.resultInspector);
    }

    /**
     * Starts the HTTP server on {@code 127.0.0.1:<preferredPort>}, falling back to an ephemeral
     * port when {@code preferredPort} is already in use, and starts the background scheduler.
     *
     * @param preferredPort preferred TCP port (e.g., {@code 18765}, or {@code 0} for ephemeral)
     * @return actual bound TCP port
     * @throws IOException if binding fails
     */
    public int start(int preferredPort) throws IOException {
        InetAddress loopback = InetAddress.getLoopbackAddress();
        HttpServer created;
        try {
            created = HttpServer.create(new InetSocketAddress(loopback, preferredPort), 0);
        } catch (BindException busy) {
            created = HttpServer.create(new InetSocketAddress(loopback, 0), 0);
        }
        this.server = created;
        this.boundPort = created.getAddress().getPort();
        AtomicInteger threadSeq = new AtomicInteger(0);
        ExecutorService pool = Executors.newCachedThreadPool(r -> {
            Thread t = new Thread(r, "shaft-dash-http-" + threadSeq.incrementAndGet());
            t.setDaemon(true);
            return t;
        });
        this.httpExecutor = pool;
        created.setExecutor(pool);
        created.createContext("/api/", this::handleApi);
        created.createContext("/", this::handleStatic);
        created.start();
        scheduleManager.start();
        return boundPort;
    }

    /** Stops the scheduler, terminates running tasks, and shuts down the HTTP server. */
    public void stop() {
        HttpServer current = this.server;
        this.server = null;
        ExecutorService pool = this.httpExecutor;
        this.httpExecutor = null;
        scheduleManager.stop();
        streamer.stopAllRunningTasks();
        if (current != null) {
            current.stop(0);
        }
        if (pool != null) {
            pool.shutdownNow();
        }
    }

    /**
     * Runs built-in isolated security, scheduler, and diff self-checks for CLI {@code --self-test}.
     *
     * @param repoRoot target repository root
     * @param json     whether to emit JSON output
     * @param out      standard output writer
     * @param err      error output writer
     * @return process exit code ({@code 0} on pass)
     */
    public static int runSelfCheck(Path repoRoot, boolean json, PrintWriter out, PrintWriter err) {
        return DashboardSelfCheck.run(repoRoot, json, out, err);
    }

    /**
     * Generates a single-file Allure HTML report from workspace results for CLI {@code --generate-allure}.
     *
     * @param repoRoot repository root
     * @param lineOut  progress line consumer
     * @return generated HTML path, or {@code null} when no results exist
     */
    public static @Nullable Path generateAllureReport(Path repoRoot, Consumer<String> lineOut) {
        return DashboardResultInspector.generateAllureReport(repoRoot, null, lineOut);
    }

    /**
     * Lists persisted pipeline schedules from {@code .shaft-dashboard/schedules.json}.
     *
     * @param repoRoot repository root
     * @return schedule listing map
     */
    public static Map<String, Object> listSchedules(Path repoRoot) {
        DashboardProcessStreamer localStreamer = new DashboardProcessStreamer(repoRoot);
        DashboardScheduleManager mgr = new DashboardScheduleManager(
                repoRoot, new DashboardTestRunner(repoRoot, localStreamer), localStreamer,
                new DashboardResultInspector(repoRoot));
        return mgr.listSchedules();
    }

    /**
     * Saves or updates a pipeline schedule in {@code .shaft-dashboard/schedules.json}.
     *
     * @param repoRoot repository root
     * @param body     schedule definition payload
     * @return saved pipeline response map
     * @throws IOException if persistence fails
     */
    public static Map<String, Object> upsertSchedule(Path repoRoot, @Nullable Map<String, Object> body)
            throws IOException {
        DashboardProcessStreamer localStreamer = new DashboardProcessStreamer(repoRoot);
        DashboardScheduleManager mgr = new DashboardScheduleManager(
                repoRoot, new DashboardTestRunner(repoRoot, localStreamer), localStreamer,
                new DashboardResultInspector(repoRoot));
        return mgr.upsertSchedule(body);
    }

    /**
     * Runs a persisted schedule synchronously for CLI {@code --run-schedule}.
     *
     * @param repoRoot repository root
     * @param id       pipeline identifier
     * @param lineOut  optional live log line consumer
     * @return {@code 0} on pass, non-zero otherwise
     * @throws InterruptedException if interrupted while waiting
     */
    public static int runScheduleBlocking(
            Path repoRoot, String id, @Nullable Consumer<String> lineOut) throws InterruptedException {
        DashboardProcessStreamer localStreamer = new DashboardProcessStreamer(repoRoot);
        if (lineOut != null) {
            localStreamer.addListener(entry -> lineOut.accept(entry.line()));
        }
        DashboardScheduleManager mgr = new DashboardScheduleManager(
                repoRoot, new DashboardTestRunner(repoRoot, localStreamer), localStreamer,
                new DashboardResultInspector(repoRoot));
        return mgr.runScheduleBlocking(id);
    }

    /**
     * Returns the bound loopback TCP port.
     *
     * @return bound loopback TCP port
     */
    int getPort() {
        return boundPort;
    }

    /**
     * Returns the per-session CSRF token expected in {@code X-SHAFT-Token}.
     *
     * @return per-session CSRF token expected in {@code X-SHAFT-Token}
     */
    String getSessionToken() {
        return sessionToken;
    }

    /**
     * Returns the loopback HTTP base URL.
     *
     * @return loopback HTTP base URL
     */
    public String getUrl() {
        return "http://127.0.0.1:" + boundPort + "/";
    }

    /**
     * Opens a URL in the host default browser unless headless execution is configured.
     *
     * @param url target HTTP or file URI
     */
    public static void openBrowser(String url) {
        if ("true".equalsIgnoreCase(System.getProperty("headlessExecution"))) {
            return;
        }
        Thread t = new Thread(() -> launchBrowserBestEffort(url), "shaft-dash-open-browser");
        t.setDaemon(true);
        t.start();
    }

    private static void launchBrowserBestEffort(String url) {
        URI uri = parseLoopbackBrowserUri(url);
        if (uri == null || tryDesktopBrowse(uri)) {
            return;
        }
        List<String> browserCmd = buildBrowserLaunchCommand(
                DashboardSystemProbe.detectOsFamily(), uri.toASCIIString());
        try {
            new ProcessBuilder(browserCmd).start();
        } catch (IOException ignored) {
            // Headless environments without a browser launcher ignore silently.
        }
    }

    private static @Nullable URI parseLoopbackBrowserUri(String url) {
        try {
            URI uri = URI.create(url);
            String scheme = uri.getScheme();
            String host = uri.getHost();
            boolean validScheme = "http".equalsIgnoreCase(scheme) || "https".equalsIgnoreCase(scheme);
            boolean loopbackHost = "127.0.0.1".equals(host) || "localhost".equalsIgnoreCase(host);
            return (validScheme && loopbackHost) ? uri : null;
        } catch (IllegalArgumentException ignored) {
            return null;
        }
    }

    private static boolean tryDesktopBrowse(URI uri) {
        try {
            if (Desktop.isDesktopSupported() && Desktop.getDesktop().isSupported(Desktop.Action.BROWSE)) {
                Desktop.getDesktop().browse(uri);
                return true;
            }
        } catch (Exception ignored) {
            // Fall back to OS command launcher below.
        }
        return false;
    }

    private static List<String> buildBrowserLaunchCommand(String os, String safeUrl) {
        return switch (os) {
            case "macos" -> List.of("open", safeUrl);
            case "windows" -> List.of("rundll32", "url.dll,FileProtocolHandler", safeUrl);
            default -> List.of("xdg-open", safeUrl);
        };
    }

    private void handleStatic(HttpExchange ex) throws IOException {
        if (!isAllowedHost(ex) || !isAllowedOrigin(ex)) {
            sendText(ex, 403, "text/plain", "Forbidden Host or Origin");
            return;
        }
        if (!"GET".equalsIgnoreCase(ex.getRequestMethod())) {
            sendText(ex, 405, "text/plain", "Method Not Allowed");
            return;
        }
        String path = normalizeStaticPath(ex.getRequestURI().getPath());
        if (path == null) {
            sendText(ex, 400, "text/plain", "Bad path");
            return;
        }
        serveStaticResource(ex, path);
    }

    private static @Nullable String normalizeStaticPath(@Nullable String rawPath) {
        String path = (rawPath == null || rawPath.isEmpty() || "/".equals(rawPath)) ? "/index.html" : rawPath;
        if (path.contains("..") || path.contains("\\") || path.indexOf('\0') >= 0) {
            return null;
        }
        return path;
    }

    private void serveStaticResource(HttpExchange ex, String path) throws IOException {
        String resource = WEB_RESOURCE_ROOT + path;
        try (InputStream is = DashboardServer.class.getResourceAsStream(resource)) {
            if (is == null) {
                sendText(ex, 404, "text/plain", "Not Found");
                return;
            }
            byte[] bytes = is.readAllBytes();
            if ("/index.html".equals(path)) {
                String html = new String(bytes, StandardCharsets.UTF_8).replace("{{SHAFT_TOKEN}}", sessionToken);
                bytes = html.getBytes(StandardCharsets.UTF_8);
            }
            Headers h = ex.getResponseHeaders();
            h.set("Content-Type", contentType(path));
            setSecurityHeaders(h);
            if ("/index.html".equals(path)) {
                h.set("Content-Security-Policy",
                        "default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline'; img-src 'self' data:; connect-src 'self'");
            }
            ex.sendResponseHeaders(200, bytes.length);
            try (OutputStream os = ex.getResponseBody()) {
                os.write(bytes);
            }
        }
    }

    private void handleApi(HttpExchange ex) throws IOException {
        if (!isAllowedHost(ex) || !isAllowedOrigin(ex)) {
            sendJson(ex, 403, Map.of("error", "Forbidden Host or Origin"));
            return;
        }
        String method = ex.getRequestMethod().toUpperCase(Locale.ROOT);
        if (!"GET".equals(method)) {
            String supplied = ex.getRequestHeaders().getFirst("X-SHAFT-Token");
            if (!constantTimeEquals(sessionToken, supplied)) {
                sendJson(ex, 403, Map.of("error", "Missing or invalid X-SHAFT-Token"));
                return;
            }
        }
        String path = ex.getRequestURI().getPath();
        if (path == null) {
            sendJson(ex, 400, Map.of("error", "Bad path"));
            return;
        }
        String query = ex.getRequestURI().getRawQuery();
        try {
            if ("GET".equals(method)) {
                dispatchGet(ex, path, query);
            } else if ("POST".equals(method)) {
                dispatchPost(ex, path);
            } else {
                sendJson(ex, 405, Map.of("error", "Method Not Allowed"));
            }
        } catch (PayloadTooLargeException e) {
            sendJson(ex, 413, Map.of("error", safeErr(e, "Payload too large")));
        } catch (NoSuchFileException e) {
            sendJson(ex, 404, Map.of("error", safeErr(e, "Not found")));
        } catch (IllegalArgumentException | IllegalStateException e) {
            sendJson(ex, 400, Map.of("error", safeErr(e, "Bad request")));
        } catch (SecurityException e) {
            sendJson(ex, 403, Map.of("error", safeErr(e, "Forbidden")));
        } catch (Exception e) {
            sendJson(ex, 500, Map.of("error", safeErr(e, e.getClass().getSimpleName())));
        }
    }

    private void dispatchGet(HttpExchange ex, String path, @Nullable String query) throws IOException {
        if (dispatchCoreGet(ex, path, query)
                || dispatchScheduleGet(ex, path, query)
                || dispatchResultsGet(ex, path, query)) {
            return;
        }
        sendJson(ex, 404, Map.of("error", "Unknown API endpoint: " + path));
    }

    private boolean dispatchCoreGet(HttpExchange ex, String path, @Nullable String query) throws IOException {
        switch (path) {
            case "/api/health" -> {
                sendJson(ex, 200, Map.of(
                        "status", "ok",
                        "port", boundPort,
                        "osFamily", DashboardSystemProbe.detectOsFamily(),
                        "arch", DashboardSystemProbe.detectArch(),
                        "repoRoot", repoRoot.toString()));
                return true;
            }
            case "/api/system" -> {
                boolean fast = query != null && query.contains("fast=1");
                sendJson(ex, 200, systemProbe.probe(fast));
                return true;
            }
            case "/api/catalog" -> {
                sendJson(ex, 200, suiteCatalog.buildCatalog());
                return true;
            }
            case "/api/runner/progress" -> {
                sendJson(ex, 200, streamer.getLiveRunProgress());
                return true;
            }
            case "/api/tasks" -> {
                Map<String, Object> out = new LinkedHashMap<>();
                out.put("tasks", streamer.listTasks());
                out.put("logs", streamer.recentLogs());
                out.put("liveProgress", streamer.getLiveRunProgress());
                sendJson(ex, 200, out);
                return true;
            }
            case "/api/logs/stream" -> {
                streamSse(ex, query);
                return true;
            }
            default -> {
                if (path.startsWith("/api/tasks/")) {
                    serveTaskById(ex, path.substring("/api/tasks/".length()));
                    return true;
                }
                return false;
            }
        }
    }

    private void serveTaskById(HttpExchange ex, String id) throws IOException {
        DashboardProcessStreamer.TaskInfo task = streamer.getTask(id);
        if (task == null) {
            sendJson(ex, 404, Map.of("error", "Task not found"));
            return;
        }
        sendJson(ex, 200, task.toMap(true));
    }

    private boolean dispatchScheduleGet(HttpExchange ex, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = parseQueryParams(query);
        switch (path) {
            case "/api/schedules" -> {
                sendJson(ex, 200, scheduleManager.listSchedules());
                return true;
            }
            case "/api/schedules/export-os" -> {
                sendJson(ex, 200, scheduleManager.exportOsSchedule(qp.get("id")));
                return true;
            }
            case "/api/schedules/export-bundle" -> {
                sendJson(ex, 200, scheduleManager.exportBundle());
                return true;
            }
            case "/api/schedules/digest" -> {
                serveScheduleDigest(ex, qp);
                return true;
            }
            default -> {
                return false;
            }
        }
    }

    private void serveScheduleDigest(HttpExchange ex, Map<String, String> qp) throws IOException {
        Map<String, Object> res = scheduleManager.getRunDigest(qp.get("id"));
        if (!Boolean.TRUE.equals(res.get("exists"))) {
            sendJson(ex, 404, Map.of("error", "No scheduled digest found for pipeline " + res.get("pipelineId")));
            return;
        }
        if ("1".equals(qp.get("download")) || "true".equalsIgnoreCase(qp.get("download"))) {
            Headers h = ex.getResponseHeaders();
            h.set("Content-Disposition", "attachment; filename=\"" + res.get("fileName") + "\"");
            sendText(ex, 200, "text/markdown", String.valueOf(res.getOrDefault("content", "")));
            return;
        }
        sendJson(ex, 200, res);
    }

    private boolean dispatchResultsGet(HttpExchange ex, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = parseQueryParams(query);
        switch (path) {
            case "/api/results" -> {
                sendJson(ex, 200, resultInspector.inspect(
                        qp.get("archive"),
                        qp.getOrDefault("status", "all"),
                        qp.getOrDefault("q", ""),
                        parseIntParam(qp.get("page"), 0),
                        parseIntParam(qp.get("pageSize"), 0)));
                return true;
            }
            case "/api/results/diff" -> {
                sendJson(ex, 200, resultInspector.diffRuns(qp.get("base"), qp.get("head")));
                return true;
            }
            case "/api/results/export" -> {
                DashboardResultInspector.ExportPayload payload = resultInspector.exportSummary(
                        qp.get("archive"), qp.getOrDefault("format", "md"));
                ex.getResponseHeaders().set("Content-Disposition",
                        "attachment; filename=\"" + payload.fileName() + "\"");
                sendText(ex, 200, payload.contentType(), payload.body());
                return true;
            }
            case "/api/results/archives" -> {
                sendJson(ex, 200, resultInspector.listArchives());
                return true;
            }
            case "/api/results/attachment" -> {
                DashboardResultInspector.AttachmentFile att =
                        resultInspector.resolveAttachment(qp.get("file"), qp.get("archive"));
                serveAttachment(ex, att);
                return true;
            }
            case "/api/results/allure-report" -> {
                serveAllureReportHtml(ex);
                return true;
            }
            default -> {
                return false;
            }
        }
    }

    private void dispatchPost(HttpExchange ex, String path) throws IOException {
        Map<String, Object> body = readJsonBody(ex);
        if (dispatchRunnerPost(ex, path, body)
                || dispatchSchedulePost(ex, path, body)
                || dispatchResultsPost(ex, path, body)) {
            return;
        }
        sendJson(ex, 404, Map.of("error", "Unknown API endpoint: " + path));
    }

    private boolean dispatchRunnerPost(HttpExchange ex, String path, Map<String, Object> body) throws IOException {
        switch (path) {
            case "/api/runner/preview" -> {
                sendJson(ex, 200, testRunner.preview(body));
                return true;
            }
            case "/api/runner/start" -> {
                sendJson(ex, 200, testRunner.startRun(body));
                return true;
            }
            case "/api/runner/batch/preview" -> {
                sendJson(ex, 200, testRunner.previewBatch(body));
                return true;
            }
            case "/api/runner/batch/start" -> {
                sendJson(ex, 200, testRunner.startBatchRun(body));
                return true;
            }
            case "/api/runner/stop" -> {
                String taskId = DashboardJson.str(body, "taskId", "");
                sendJson(ex, 200, Map.of("stopped", streamer.stopTask(taskId), "taskId", taskId));
                return true;
            }
            case "/api/runner/rerun-failed" -> {
                sendJson(ex, 200, testRunner.reRunFailed(body));
                return true;
            }
            default -> {
                return false;
            }
        }
    }

    private boolean dispatchSchedulePost(HttpExchange ex, String path, Map<String, Object> body) throws IOException {
        switch (path) {
            case "/api/schedules" -> {
                sendJson(ex, 200, scheduleManager.upsertSchedule(body));
                return true;
            }
            case "/api/schedules/preview" -> {
                sendJson(ex, 200, scheduleManager.previewSchedule(body));
                return true;
            }
            case "/api/schedules/toggle" -> {
                sendJson(ex, 200, scheduleManager.toggleSchedule(
                        DashboardJson.str(body, "id", ""), DashboardJson.bool(body, "enabled", true)));
                return true;
            }
            case "/api/schedules/delete" -> {
                sendJson(ex, 200, scheduleManager.deleteSchedule(DashboardJson.str(body, "id", "")));
                return true;
            }
            case "/api/schedules/clone" -> {
                sendJson(ex, 200, scheduleManager.cloneSchedule(DashboardJson.str(body, "id", "")));
                return true;
            }
            case "/api/schedules/clear-history" -> {
                sendJson(ex, 200, scheduleManager.clearHistory(DashboardJson.str(body, "id", "")));
                return true;
            }
            case "/api/schedules/trigger" -> {
                sendJson(ex, 200, scheduleManager.triggerNow(DashboardJson.str(body, "id", "")));
                return true;
            }
            case "/api/schedules/scheduler-state" -> {
                sendJson(ex, 200, scheduleManager.setSchedulerPaused(DashboardJson.bool(body, "paused", false)));
                return true;
            }
            case "/api/schedules/preflight" -> {
                sendJson(ex, 200, scheduleManager.preflightPipeline(DashboardJson.str(body, "id", "")));
                return true;
            }
            case "/api/schedules/dequeue" -> {
                sendJson(ex, 200, scheduleManager.dequeuePending(
                        DashboardJson.str(body, "id", ""), DashboardJson.bool(body, "clearAll", false)));
                return true;
            }
            case "/api/schedules/import" -> {
                sendJson(ex, 200, scheduleManager.importBundle(body));
                return true;
            }
            default -> {
                return false;
            }
        }
    }

    private boolean dispatchResultsPost(HttpExchange ex, String path, Map<String, Object> body) throws IOException {
        switch (path) {
            case "/api/results/archives/prune" -> {
                int keep = DashboardJson.intVal(body.get("keep"), 10);
                sendJson(ex, 200, testRunner.getRunArchiver().pruneArchives(repoRoot, keep));
                return true;
            }
            case "/api/results/allure-build" -> {
                DashboardProcessStreamer.TaskInfo task = streamer.startJavaTaskWithInfo(
                        "Generate SHAFT Allure Report", "setup",
                        (info, log) -> DashboardResultInspector.generateAllureReport(repoRoot, null, log) != null ? 0 : 1,
                        null);
                sendJson(ex, 200, Map.of("accepted", true, "taskId", task.id, "message", "Building Allure report..."));
                return true;
            }
            case "/api/results/open-allure" -> {
                Path html = resultInspector.findExistingAllureHtml();
                if (html == null) {
                    sendJson(ex, 404, Map.of("error", "No Allure report found yet"));
                    return true;
                }
                openBrowser(getUrl() + "api/results/allure-report");
                sendJson(ex, 200, Map.of("opened", true, "url", getUrl() + "api/results/allure-report"));
                return true;
            }
            default -> {
                return false;
            }
        }
    }

    private void serveAttachment(HttpExchange ex, DashboardResultInspector.AttachmentFile att) throws IOException {
        Headers h = ex.getResponseHeaders();
        setSecurityHeaders(h);
        h.set("Content-Security-Policy", "default-src 'none'; sandbox");

        long size = Files.size(att.path());
        if (att.isImage()) {
            if (size > MAX_ATTACHMENT_IMAGE_BYTES) {
                sendJson(ex, 413, Map.of("error", "Image attachment exceeds 25 MB limit"));
                return;
            }
            h.set("Content-Type", att.contentType());
            ex.sendResponseHeaders(200, size);
            try (InputStream is = Files.newInputStream(att.path()); OutputStream os = ex.getResponseBody()) {
                is.transferTo(os);
            }
            return;
        }
        sendTextAttachment(ex, h, att, size);
    }

    private void sendTextAttachment(
            HttpExchange ex, Headers h, DashboardResultInspector.AttachmentFile att, long size) throws IOException {
        byte[] buf = new byte[MAX_ATTACHMENT_TEXT_BYTES + 1];
        int totalRead = 0;
        try (InputStream is = Files.newInputStream(att.path())) {
            while (totalRead < buf.length) {
                int n = is.read(buf, totalRead, buf.length - totalRead);
                if (n < 0) {
                    break;
                }
                totalRead += n;
            }
        }
        boolean truncated = totalRead > MAX_ATTACHMENT_TEXT_BYTES;
        int len = Math.min(totalRead, MAX_ATTACHMENT_TEXT_BYTES);
        CharsetDecoder dec = StandardCharsets.UTF_8.newDecoder()
                .onMalformedInput(CodingErrorAction.REPLACE)
                .onUnmappableCharacter(CodingErrorAction.REPLACE);
        CharBuffer cb = dec.decode(ByteBuffer.wrap(buf, 0, len));
        String text = cb.toString();
        if (truncated) {
            h.set("X-Attachment-Truncated", "true");
            text = text + "\n\n--- [Preview truncated at 128 KB; full size: " + (size / 1024) + " KB] ---\n";
        }
        byte[] outBytes = text.getBytes(StandardCharsets.UTF_8);
        h.set("Content-Type", att.contentType());
        ex.sendResponseHeaders(200, outBytes.length);
        try (OutputStream os = ex.getResponseBody()) {
            os.write(outBytes);
        }
    }

    private void streamSse(HttpExchange ex, @Nullable String query) throws IOException {
        Map<String, String> qp = parseQueryParams(query);
        long afterSeq = parseLongParam(qp.get("after"), -1L);
        if (afterSeq < 0L) {
            afterSeq = parseLongParam(ex.getRequestHeaders().getFirst("Last-Event-ID"), 0L);
        }
        Headers h = ex.getResponseHeaders();
        setSecurityHeaders(h);
        h.set("Content-Type", "text/event-stream; charset=utf-8");
        h.set("Cache-Control", "no-cache");
        h.set("Connection", "keep-alive");
        ex.sendResponseHeaders(200, 0);

        BlockingQueue<DashboardProcessStreamer.LogEntry> queue = new LinkedBlockingQueue<>(500);
        Consumer<DashboardProcessStreamer.LogEntry> listener = entry -> {
            if (!queue.offer(entry)) {
                queue.poll();
                if (!queue.offer(entry)) {
                    // Drop oldest entry if subscriber fell behind.
                    return;
                }
            }
        };
        streamer.addListener(listener);
        try (OutputStream os = ex.getResponseBody()) {
            pumpSseLoop(os, queue, afterSeq);
        } catch (IOException | InterruptedException e) {
            if (e instanceof InterruptedException) {
                Thread.currentThread().interrupt();
            }
        } finally {
            streamer.removeListener(listener);
        }
    }

    private void pumpSseLoop(
            OutputStream os, BlockingQueue<DashboardProcessStreamer.LogEntry> queue, long afterSeq)
            throws IOException, InterruptedException {
        long lastSentSeq = afterSeq;
        for (DashboardProcessStreamer.LogEntry existing : streamer.recentEntriesAfter(afterSeq)) {
            writeSseEntry(os, existing);
            lastSentSeq = Math.max(lastSentSeq, existing.seq());
        }
        os.flush();
        while (server != null) {
            DashboardProcessStreamer.LogEntry next = queue.poll(15, TimeUnit.SECONDS);
            if (next == null) {
                os.write(": keepalive\n\n".getBytes(StandardCharsets.UTF_8));
                os.flush();
            } else if (next.seq() > lastSentSeq) {
                writeSseEntry(os, next);
                lastSentSeq = next.seq();
                os.flush();
            }
        }
    }

    private void serveAllureReportHtml(HttpExchange ex) throws IOException {
        Path html = resultInspector.findExistingAllureHtml();
        if (html == null || !Files.isRegularFile(html) || Files.isSymbolicLink(html)) {
            sendText(ex, 404, "text/plain", "No Allure report found yet");
            return;
        }
        Path realRoot = repoRoot.toRealPath();
        Path realHtml = html.toRealPath();
        if (!realHtml.startsWith(realRoot)) {
            sendText(ex, 403, "text/plain", "Forbidden report path");
            return;
        }
        byte[] bytes = Files.readAllBytes(realHtml);
        Headers h = ex.getResponseHeaders();
        h.set("Content-Type", "text/html; charset=utf-8");
        setSecurityHeaders(h);
        ex.sendResponseHeaders(200, bytes.length);
        try (OutputStream os = ex.getResponseBody()) {
            os.write(bytes);
        }
    }

    private boolean isAllowedHost(HttpExchange ex) {
        List<String> hosts = ex.getRequestHeaders().get("Host");
        if (hosts == null || hosts.size() != 1) {
            return false;
        }
        String raw = hosts.get(0);
        if (raw == null || raw.isBlank()) {
            return false;
        }
        String h = raw.trim().toLowerCase(Locale.ROOT);
        return "127.0.0.1".equals(h)
                || "localhost".equals(h)
                || "[::1]".equals(h)
                || ("127.0.0.1:" + boundPort).equals(h)
                || ("localhost:" + boundPort).equals(h)
                || ("[::1]:" + boundPort).equals(h);
    }

    private boolean isAllowedOrigin(HttpExchange ex) {
        String sfs = ex.getRequestHeaders().getFirst("Sec-Fetch-Site");
        if (sfs != null && "cross-site".equalsIgnoreCase(sfs.trim())) {
            return false;
        }
        String origin = ex.getRequestHeaders().getFirst("Origin");
        if (origin == null || origin.isBlank()) {
            return true;
        }
        String o = origin.trim().toLowerCase(Locale.ROOT);
        return ("http://127.0.0.1:" + boundPort).equals(o)
                || ("http://localhost:" + boundPort).equals(o)
                || ("http://[::1]:" + boundPort).equals(o)
                || "http://127.0.0.1".equals(o)
                || "http://localhost".equals(o)
                || "http://[::1]".equals(o);
    }

    private static void writeSseEntry(OutputStream os, DashboardProcessStreamer.LogEntry entry) throws IOException {
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("seq", entry.seq());
        data.put("line", entry.line());
        String eventType = entry.eventType();
        if (eventType != null) {
            data.put("eventType", eventType);
        }
        String taskId = entry.taskId();
        if (taskId != null) {
            data.put("taskId", taskId);
        }
        String taskName = entry.taskName();
        if (taskName != null) {
            data.put("taskName", taskName);
        }
        String taskKind = entry.taskKind();
        if (taskKind != null) {
            data.put("taskKind", taskKind);
        }
        String taskStatus = entry.taskStatus();
        if (taskStatus != null) {
            data.put("taskStatus", taskStatus);
        }
        String payload = "id: " + entry.seq() + "\ndata: " + DashboardJson.stringify(data) + "\n\n";
        os.write(payload.getBytes(StandardCharsets.UTF_8));
    }

    private static Map<String, String> parseQueryParams(@Nullable String rawQuery) {
        Map<String, String> map = new LinkedHashMap<>();
        if (rawQuery == null || rawQuery.isBlank()) {
            return map;
        }
        for (String pair : rawQuery.split("&", -1)) {
            if (pair.isEmpty()) {
                continue;
            }
            int idx = pair.indexOf('=');
            String key = idx >= 0 ? pair.substring(0, idx) : pair;
            String val = idx >= 0 ? pair.substring(idx + 1) : "";
            map.put(URLDecoder.decode(key, StandardCharsets.UTF_8), URLDecoder.decode(val, StandardCharsets.UTF_8));
        }
        return map;
    }

    private static int parseIntParam(@Nullable String val, int fallback) {
        if (val == null || val.isBlank()) {
            return fallback;
        }
        try {
            return Integer.parseInt(val.trim());
        } catch (NumberFormatException e) {
            return fallback;
        }
    }

    private static long parseLongParam(@Nullable String val, long fallback) {
        if (val == null || val.isBlank()) {
            return fallback;
        }
        try {
            return Long.parseLong(val.trim());
        } catch (NumberFormatException e) {
            return fallback;
        }
    }

    private static Map<String, Object> readJsonBody(HttpExchange ex) throws IOException {
        byte[] buf = new byte[MAX_JSON_BODY_BYTES + 1];
        int total = 0;
        try (InputStream in = ex.getRequestBody()) {
            while (total < buf.length) {
                int n = in.read(buf, total, buf.length - total);
                if (n < 0) {
                    break;
                }
                total += n;
            }
        }
        if (total > MAX_JSON_BODY_BYTES) {
            throw new PayloadTooLargeException("JSON request body exceeds 1 MB limit");
        }
        return DashboardJson.parseObject(new String(buf, 0, total, StandardCharsets.UTF_8));
    }

    private static void setSecurityHeaders(Headers h) {
        h.set("Cache-Control", "no-store");
        h.set("X-Content-Type-Options", "nosniff");
        h.set("X-Frame-Options", "DENY");
        h.set("Referrer-Policy", "no-referrer");
    }

    private static void sendJson(HttpExchange ex, int status, Object payload) throws IOException {
        byte[] bytes = DashboardJson.stringify(payload).getBytes(StandardCharsets.UTF_8);
        Headers h = ex.getResponseHeaders();
        h.set("Content-Type", "application/json; charset=utf-8");
        setSecurityHeaders(h);
        ex.sendResponseHeaders(status, bytes.length);
        try (OutputStream os = ex.getResponseBody()) {
            os.write(bytes);
        }
    }

    private static void sendText(HttpExchange ex, int status, String contentType, String body) throws IOException {
        byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
        Headers h = ex.getResponseHeaders();
        h.set("Content-Type", contentType + "; charset=utf-8");
        setSecurityHeaders(h);
        ex.sendResponseHeaders(status, bytes.length);
        try (OutputStream os = ex.getResponseBody()) {
            os.write(bytes);
        }
    }

    private static String contentType(String path) {
        if (path.endsWith(".html")) {
            return "text/html; charset=utf-8";
        }
        if (path.endsWith(".css")) {
            return "text/css; charset=utf-8";
        }
        if (path.endsWith(".js")) {
            return "application/javascript; charset=utf-8";
        }
        if (path.endsWith(".svg")) {
            return "image/svg+xml";
        }
        return "application/octet-stream";
    }

    private static String generateToken() {
        byte[] bytes = new byte[24];
        TOKEN_RNG.nextBytes(bytes);
        StringBuilder sb = new StringBuilder(bytes.length * 2);
        for (byte b : bytes) {
            sb.append(String.format(Locale.ROOT, "%02x", b));
        }
        return sb.toString();
    }

    private static boolean constantTimeEquals(String expected, @Nullable String actual) {
        if (actual == null) {
            return false;
        }
        return MessageDigest.isEqual(
                expected.getBytes(StandardCharsets.UTF_8),
                actual.getBytes(StandardCharsets.UTF_8));
    }

    private static String safeErr(Exception e, String fallback) {
        String msg = e.getMessage();
        return (msg == null || msg.isBlank()) ? fallback : msg;
    }
}
