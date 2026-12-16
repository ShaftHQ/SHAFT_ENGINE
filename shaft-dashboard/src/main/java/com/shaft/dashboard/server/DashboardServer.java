package com.shaft.dashboard.server;

import com.shaft.dashboard.ci.CiExporters;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.WorkspaceRegistry;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.server.AuthProvider.AuthPrincipal;
import com.shaft.dashboard.server.AuthProvider.AuthResult;
import com.shaft.dashboard.server.AuthProviderFactory.ValidatedServerConfig;
import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import org.jspecify.annotations.Nullable;

import java.awt.Desktop;
import java.io.IOException;
import java.net.BindException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URI;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Local-first ({@code 127.0.0.1}) or opt-in team-mode HTTP server serving the SHAFT Execution Dashboard
 * web UI and CSRF/RBAC-protected JSON/SSE APIs with multi-workspace isolation and JSONL audit logging.
 */
public final class DashboardServer {

    private final InetAddress bindAddress;
    private final String bindHost;
    private final AuthProvider authProvider;
    private final SecurityGuard guard;
    private final WorkspaceRegistry workspaceRegistry;
    private final AuditLogger auditLogger;
    private final Map<Path, WorkspaceContext> workspaceContexts = new ConcurrentHashMap<>();
    private final Object workspaceLock = new Object();

    private volatile WorkspaceContext activeContext;
    private volatile @Nullable HttpServer server;
    private volatile @Nullable ExecutorService httpExecutor;
    private volatile int boundPort;

    /** Creates a loopback-only dashboard server bound to {@code repoRoot}. */
    public DashboardServer(Path repoRoot) {
        this(repoRoot, AuthProviderFactory.DEFAULT_BIND_ADDRESS,
                AuthProviderFactory.DEFAULT_AUTH_MODE, null, new WorkspaceRegistry());
    }

    /** Creates a loopback-only dashboard server with an explicit {@link WorkspaceRegistry}. */
    public DashboardServer(Path repoRoot, WorkspaceRegistry workspaceRegistry) {
        this(repoRoot, AuthProviderFactory.DEFAULT_BIND_ADDRESS, new LoopbackAuthProvider(), workspaceRegistry);
    }

    /**
     * Creates a dashboard server validating bind address, auth mode, and auth config fail-closed.
     */
    public DashboardServer(
            Path repoRoot,
            @Nullable String bindAddress,
            @Nullable String authMode,
            @Nullable Path authConfigPath) {
        this(repoRoot, bindAddress, authMode, authConfigPath, new WorkspaceRegistry());
    }

    /**
     * Creates a dashboard server with explicit bind/auth validation and {@link WorkspaceRegistry}.
     */
    public DashboardServer(
            Path repoRoot,
            @Nullable String bindAddress,
            @Nullable String authMode,
            @Nullable Path authConfigPath,
            WorkspaceRegistry workspaceRegistry) {
        this(repoRoot,
                AuthProviderFactory.validateAndBuild(bindAddress, authMode, authConfigPath),
                authConfigPath,
                workspaceRegistry);
    }

    /**
     * Creates a dashboard server with an explicit {@link AuthProvider} and {@link WorkspaceRegistry}.
     */
    public DashboardServer(
            Path repoRoot,
            @Nullable String rawBindAddress,
            AuthProvider authProvider,
            WorkspaceRegistry workspaceRegistry) {
        this(repoRoot, validateExplicitProvider(rawBindAddress, authProvider), authProvider, workspaceRegistry);
    }

    private DashboardServer(
            Path repoRoot,
            ValidatedServerConfig validated,
            @Nullable Path authConfigPath,
            WorkspaceRegistry workspaceRegistry) {
        this(repoRoot, validated,
                AuthProviderFactory.createAuthProvider(validated.authMode(), authConfigPath),
                workspaceRegistry);
    }

    private DashboardServer(
            Path repoRoot,
            ValidatedServerConfig validated,
            AuthProvider authProvider,
            WorkspaceRegistry workspaceRegistry) {
        Path normalizedRoot = repoRoot.toAbsolutePath().normalize();
        try {
            if (java.nio.file.Files.exists(normalizedRoot)) {
                normalizedRoot = normalizedRoot.toRealPath();
            }
        } catch (IOException ignored) {
            // Keep normalized path if canonicalization is unavailable.
        }
        this.bindAddress = validated.resolveInetAddress();
        this.bindHost = validated.bindHost();
        this.authProvider = authProvider;
        this.guard = new SecurityGuard();
        this.workspaceRegistry = workspaceRegistry;
        this.auditLogger = new AuditLogger(normalizedRoot);
        WorkspaceContext initial = new WorkspaceContext(normalizedRoot);
        this.workspaceContexts.put(initial.repoRoot, initial);
        this.activeContext = initial;
        try {
            this.workspaceRegistry.ensureInitialWorkspace(normalizedRoot);
        } catch (IOException ignored) {
            // Best-effort initial registration; explicit workspace APIs surface IO errors.
        }
    }

    private static ValidatedServerConfig validateExplicitProvider(
            @Nullable String rawBindAddress, AuthProvider provider) {
        String host = (rawBindAddress == null || rawBindAddress.isBlank())
                ? AuthProviderFactory.DEFAULT_BIND_ADDRESS
                : rawBindAddress.trim();
        try {
            InetAddress addr = InetAddress.getByName(host);
            if (!addr.isLoopbackAddress() && !provider.isTeamMode()) {
                throw new IllegalArgumentException(
                        "FAIL-CLOSED: Refusing non-loopback bind '" + host + "' without team AuthProvider");
            }
            return new ValidatedServerConfig(host, provider.mode(), addr.isLoopbackAddress());
        } catch (IOException e) {
            throw new IllegalArgumentException("Invalid --bind address '" + host + "': " + e.getMessage(), e);
        }
    }

    /** Starts the HTTP server on {@code preferredPort} (falling back to ephemeral if busy). */
    public int start(int preferredPort) throws IOException {
        if (!bindAddress.isLoopbackAddress() && !authProvider.isTeamMode()) {
            throw new IllegalStateException(
                    "Refusing to bind non-loopback address without team authentication");
        }
        HttpServer created;
        try {
            created = HttpServer.create(new InetSocketAddress(bindAddress, preferredPort), 0);
        } catch (BindException busy) {
            created = HttpServer.create(new InetSocketAddress(bindAddress, 0), 0);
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
        activeContext.start();
        return boundPort;
    }

    /** Stops the HTTP server and all active workspace schedulers and tasks. */
    public void stop() {
        HttpServer current = this.server;
        this.server = null;
        ExecutorService pool = this.httpExecutor;
        this.httpExecutor = null;
        for (WorkspaceContext ctx : workspaceContexts.values()) {
            ctx.stop();
        }
        if (current != null) {
            current.stop(0);
        }
        if (pool != null) {
            pool.shutdownNow();
        }
    }

    /** Returns the actual bound TCP port after {@link #start(int)}. */
    public int getBoundPort() {
        return boundPort;
    }

    /** Returns the per-session CSRF token required on mutating loopback requests. */
    public String getSessionToken() {
        return guard.token();
    }

    /** Returns the root HTTP URL of this running dashboard server. */
    public String getUrl() {
        String displayHost = bindAddress.isAnyLocalAddress() ? "127.0.0.1" : bindHost;
        return "http://" + displayHost + ":" + boundPort + "/";
    }

    /** Opens the dashboard URL in the host default browser when on loopback HTTP. */
    public boolean openBrowser(@Nullable String explicitUrl) {
        String target = (explicitUrl == null || explicitUrl.isBlank()) ? getUrl() : explicitUrl.trim();
        if (!isLoopbackHttpUrl(target)) {
            return false;
        }
        if (tryDesktopBrowse(target)) {
            return true;
        }
        String os = HostEnvSupport.detectOsFamily();
        List<String> cmd = buildBrowserLaunchCommand(os, target);
        try {
            new ProcessBuilder(cmd).start();
            return true;
        } catch (IOException e) {
            return false;
        }
    }

    private static boolean isLoopbackHttpUrl(String target) {
        try {
            URI uri = URI.create(target);
            String scheme = uri.getScheme();
            String host = uri.getHost();
            return ("http".equalsIgnoreCase(scheme) || "https".equalsIgnoreCase(scheme))
                    && ("127.0.0.1".equals(host) || "localhost".equalsIgnoreCase(host));
        } catch (IllegalArgumentException e) {
            return false;
        }
    }

    private static boolean tryDesktopBrowse(String target) {
        try {
            if (Desktop.isDesktopSupported() && Desktop.getDesktop().isSupported(Desktop.Action.BROWSE)) {
                Desktop.getDesktop().browse(URI.create(target));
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
        String rejection = authProvider.isTeamMode()
                ? guard.validateTeamRequest(ex)
                : guard.validateRequest(ex, boundPort, false);
        if (rejection != null) {
            ApiRouteSupport.sendText(ex, 403, "text/plain", rejection);
            return;
        }
        if (!"GET".equalsIgnoreCase(ex.getRequestMethod())) {
            ApiRouteSupport.sendText(ex, 405, "text/plain", "Method Not Allowed");
            return;
        }
        String path = ApiRouteSupport.normalizeStaticPath(ex.getRequestURI().getPath());
        if (path == null) {
            ApiRouteSupport.sendText(ex, 400, "text/plain", "Bad path");
            return;
        }
        ShaftDashboardConfig liveConfig = YamlConfigLoader.loadOrDefault(activeContext.repoRoot);
        ApiRouteSupport.serveStaticResource(ex, path, guard.token(), authProvider.mode(), liveConfig.brand());
    }

    private void handleApi(HttpExchange ex) throws IOException {
        String method = ex.getRequestMethod().toUpperCase(Locale.ROOT);
        boolean mutating = !"GET".equals(method);
        String path = ex.getRequestURI().getPath();
        String query = ex.getRequestURI().getRawQuery();
        String action = method + " " + (path == null ? "" : path);

        String guardRejection = authProvider.isTeamMode()
                ? guard.validateTeamRequest(ex)
                : guard.validateRequest(ex, boundPort, mutating);
        if (guardRejection != null) {
            auditLogger.record("anonymous", "NONE", action, path, 403, "DENY");
            ApiRouteSupport.sendJson(ex, 403, Map.of("error", guardRejection));
            return;
        }
        if (path == null) {
            ApiRouteSupport.sendJson(ex, 400, Map.of("error", "Bad path"));
            return;
        }
        AuthPrincipal principal = authenticateAndAuthorize(ex, method, path, action);
        if (principal == null) {
            return;
        }
        dispatchAuthenticatedApi(ex, method, path, query, principal, action);
    }

    private @Nullable AuthPrincipal authenticateAndAuthorize(
            HttpExchange ex, String method, String path, String action) throws IOException {
        AuthResult auth = authProvider.authenticate(ex);
        if (!auth.authenticated() || auth.principal() == null) {
            auditLogger.record("anonymous", "NONE", action, path, 401, "DENY");
            if ("basic".equals(authProvider.mode())) {
                ex.getResponseHeaders().set("WWW-Authenticate", "Basic realm=\"SHAFT Dashboard\"");
            } else if (authProvider.isTeamMode()) {
                ex.getResponseHeaders().set("WWW-Authenticate", "Bearer realm=\"SHAFT Dashboard\"");
            }
            ApiRouteSupport.sendJson(ex, 401, Map.of("error", auth.reason()));
            return null;
        }
        AuthPrincipal principal = auth.principal();
        if (authProvider.isTeamMode() && !RbacPolicy.isAllowed(principal.role(), method, path)) {
            auditLogger.record(principal.actor(), principal.role().name(), action, path, 403, "DENY");
            ApiRouteSupport.sendJson(ex, 403, Map.of(
                    "error", "Forbidden: role " + principal.role() + " cannot invoke " + action));
            return null;
        }
        return principal;
    }

    private void dispatchAuthenticatedApi(
            HttpExchange ex,
            String method,
            String path,
            @Nullable String query,
            AuthPrincipal principal,
            String action) throws IOException {
        int status = 200;
        String decision = "ALLOW";
        try {
            if ("GET".equals(method)) {
                dispatchGet(ex, path, query, principal);
            } else if ("POST".equals(method)) {
                dispatchPost(ex, path);
            } else {
                status = 405;
                decision = "DENY";
                ApiRouteSupport.sendJson(ex, 405, Map.of("error", "Method Not Allowed"));
            }
        } catch (ApiRouteSupport.PayloadTooLargeException e) {
            status = 413;
            decision = "DENY";
            ApiRouteSupport.sendJson(ex, 413, Map.of("error", safeErr(e, "Payload too large")));
        } catch (NoSuchFileException e) {
            status = 404;
            decision = "DENY";
            ApiRouteSupport.sendJson(ex, 404, Map.of("error", safeErr(e, "Not found")));
        } catch (IllegalArgumentException | IllegalStateException e) {
            status = 400;
            decision = "DENY";
            ApiRouteSupport.sendJson(ex, 400, Map.of("error", safeErr(e, "Bad request")));
        } catch (SecurityException e) {
            status = 403;
            decision = "DENY";
            ApiRouteSupport.sendJson(ex, 403, Map.of("error", safeErr(e, "Forbidden")));
        } catch (Exception e) {
            status = 500;
            decision = "DENY";
            ApiRouteSupport.sendJson(ex, 500, Map.of("error", safeErr(e, e.getClass().getSimpleName())));
        } finally {
            if (shouldAudit(method, path, status)) {
                auditLogger.record(
                        principal.actor(), principal.role().name(), action, activeContext.repoRoot.toString(),
                        status, decision);
            }
        }
    }

    private boolean shouldAudit(String method, String path, int status) {
        if (authProvider.isTeamMode()) {
            return true;
        }
        return !"GET".equals(method) || "/api/audit".equals(path) || status >= 400;
    }

    private void dispatchGet(
            HttpExchange ex, String path, @Nullable String query, AuthPrincipal principal) throws IOException {
        WorkspaceContext ctx = activeContext;
        if (dispatchCoreGet(ex, ctx, path, query, principal)
                || dispatchConfigAndCloudGet(ex, ctx, path, query)
                || dispatchScheduleGet(ex, ctx, path, query)
                || dispatchResultsGet(ex, ctx, path, query)
                || dispatchPhase3And4Get(ex, ctx, path, query)) {
            return;
        }
        ApiRouteSupport.sendJson(ex, 404, Map.of("error", "Unknown API endpoint: " + path));
    }

    private boolean dispatchCoreGet(
            HttpExchange ex, WorkspaceContext ctx, String path, @Nullable String query, AuthPrincipal principal)
            throws IOException {
        return switch (path) {
            case "/api/health" -> {
                ApiRouteSupport.sendJson(ex, 200, Map.of(
                        "status", "ok",
                        "port", boundPort,
                        "osFamily", HostEnvSupport.detectOsFamily(),
                        "arch", HostEnvSupport.detectArch(),
                        "repoRoot", ctx.repoRoot.toString(),
                        "authMode", authProvider.mode(),
                        "teamMode", authProvider.isTeamMode()));
                yield true;
            }
            case "/api/auth/status" -> {
                ApiRouteSupport.sendJson(ex, 200, Map.of(
                        "authMode", authProvider.mode(),
                        "teamMode", authProvider.isTeamMode(),
                        "bindAddress", bindHost,
                        "actor", principal.actor(),
                        "role", principal.role().name()));
                yield true;
            }
            case "/api/system" -> {
                boolean fast = query != null && query.contains("fast=1");
                Map<String, Object> sys = new LinkedHashMap<>(ctx.systemProbe.probe(fast));
                Map<String, Object> rec = new LinkedHashMap<>();
                for (String plat : List.of("web", "api", "android", "ios", "desktop")) {
                    rec.put(plat, ctx.testRunner.resolveRecommendedTarget(plat));
                }
                sys.put("recommendedTargets", rec);
                ApiRouteSupport.sendJson(ex, 200, sys);
                yield true;
            }
            case "/api/branches" -> {
                Map<String, String> qp = ApiRouteSupport.parseQueryParams(query);
                ApiRouteSupport.sendJson(ex, 200, listGitBranches(ctx.repoRoot, qp.get("repo")));
                yield true;
            }
            case "/api/catalog" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.suiteCatalog.buildCatalog());
                yield true;
            }
            case "/api/runner/progress" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.streamer.getLiveRunProgress());
                yield true;
            }
            case "/api/tasks" -> {
                Map<String, Object> out = new LinkedHashMap<>();
                out.put("tasks", ctx.streamer.listTasks());
                out.put("logs", ctx.streamer.recentLogs());
                out.put("liveProgress", ctx.streamer.getLiveRunProgress());
                ApiRouteSupport.sendJson(ex, 200, out);
                yield true;
            }
            case "/api/logs/stream" -> {
                ApiRouteSupport.streamSse(ex, query, ctx.streamer, () -> server != null);
                yield true;
            }
            default -> {
                if (path.startsWith("/api/tasks/")) {
                    serveTaskById(ex, ctx, path.substring("/api/tasks/".length()));
                    yield true;
                }
                yield false;
            }
        };
    }

    private boolean dispatchConfigAndCloudGet(
            HttpExchange ex, WorkspaceContext ctx, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = ApiRouteSupport.parseQueryParams(query);
        return switch (path) {
            case "/api/config" -> {
                ShaftDashboardConfig liveConfig = YamlConfigLoader.loadOrDefault(ctx.repoRoot);
                Map<String, Object> out = new LinkedHashMap<>(liveConfig.toPublicConfigMap());
                out.put("providers", ctx.cloudResolver.listProviders());
                out.put("ciProviders", CiExporters.listProviders());
                ApiRouteSupport.sendJson(ex, 200, out);
                yield true;
            }
            case "/api/brand/logo" -> {
                ShaftDashboardConfig liveConfig = YamlConfigLoader.loadOrDefault(ctx.repoRoot);
                ApiRouteSupport.serveBrandLogo(ex, liveConfig.brand());
                yield true;
            }
            case "/api/setup/guide" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.setupManager.getSetupGuide());
                yield true;
            }
            case "/api/runner/resolve-target" -> {
                String platform = qp.getOrDefault("platform", qp.getOrDefault("os", "web"));
                String target = qp.get("target");
                if (target == null || target.isBlank() || "auto".equalsIgnoreCase(target.trim())) {
                    ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.resolveRecommendedTarget(platform));
                } else {
                    ApiRouteSupport.sendJson(ex, 200, ctx.cloudResolver.resolveTarget(platform, target));
                }
                yield true;
            }
            case "/api/cloud/apps" -> {
                boolean refresh = "1".equals(qp.get("refresh")) || "true".equalsIgnoreCase(qp.get("refresh"));
                ApiRouteSupport.sendJson(ex, 200, ctx.cloudResolver.listApps(
                        qp.get("provider"), qp.get("os"), refresh));
                yield true;
            }
            case "/api/secrets" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.secretsStore.getMaskedStatus());
                yield true;
            }
            default -> false;
        };
    }

    private void serveTaskById(HttpExchange ex, WorkspaceContext ctx, String id) throws IOException {
        DashboardProcessStreamer.TaskInfo task = ctx.streamer.getTask(id);
        if (task == null) {
            ApiRouteSupport.sendJson(ex, 404, Map.of("error", "Task not found"));
            return;
        }
        ApiRouteSupport.sendJson(ex, 200, task.toMap(true));
    }

    private boolean dispatchScheduleGet(
            HttpExchange ex, WorkspaceContext ctx, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = ApiRouteSupport.parseQueryParams(query);
        return switch (path) {
            case "/api/schedules" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.listSchedules());
                yield true;
            }
            case "/api/schedules/export-os" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.exportOsSchedule(qp.get("id")));
                yield true;
            }
            case "/api/schedules/export-ci" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.exportCiSchedule(
                        qp.get("id"), qp.get("provider"), ctx.secretsStore));
                yield true;
            }
            case "/api/schedules/export-bundle" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.exportBundle());
                yield true;
            }
            case "/api/schedules/digest" -> {
                serveScheduleDigest(ex, ctx, qp);
                yield true;
            }
            default -> false;
        };
    }

    private void serveScheduleDigest(HttpExchange ex, WorkspaceContext ctx, Map<String, String> qp)
            throws IOException {
        Map<String, Object> res = ctx.scheduleManager.getRunDigest(qp.get("id"));
        if (!Boolean.TRUE.equals(res.get("exists"))) {
            ApiRouteSupport.sendJson(ex, 404,
                    Map.of("error", "No scheduled digest found for pipeline " + res.get("pipelineId")));
            return;
        }
        if ("1".equals(qp.get("download")) || "true".equalsIgnoreCase(qp.get("download"))) {
            Headers h = ex.getResponseHeaders();
            h.set("Content-Disposition", "attachment; filename=\"" + res.get("fileName") + "\"");
            ApiRouteSupport.sendText(ex, 200, "text/markdown", String.valueOf(res.getOrDefault("content", "")));
            return;
        }
        ApiRouteSupport.sendJson(ex, 200, res);
    }

    private boolean dispatchResultsGet(
            HttpExchange ex, WorkspaceContext ctx, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = ApiRouteSupport.parseQueryParams(query);
        return switch (path) {
            case "/api/results" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.resultInspector.inspect(
                        qp.get("archive"),
                        qp.getOrDefault("status", "all"),
                        qp.getOrDefault("q", ""),
                        ApiRouteSupport.parseIntParam(qp.get("page"), 0),
                        ApiRouteSupport.parseIntParam(qp.get("pageSize"), 0)));
                yield true;
            }
            case "/api/results/diff" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.resultInspector.diffRuns(qp.get("base"), qp.get("head")));
                yield true;
            }
            case "/api/results/export" -> {
                ResultInspector.ExportPayload payload = ctx.resultInspector.exportSummary(
                        qp.get("archive"), qp.getOrDefault("format", "md"));
                ex.getResponseHeaders().set("Content-Disposition",
                        "attachment; filename=\"" + payload.fileName() + "\"");
                ApiRouteSupport.sendText(ex, 200, payload.contentType(), payload.body());
                yield true;
            }
            case "/api/results/archives" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.resultInspector.listArchives());
                yield true;
            }
            case "/api/results/attachment" -> {
                ResultInspector.AttachmentFile att =
                        ctx.resultInspector.resolveAttachment(qp.get("file"), qp.get("archive"));
                ApiRouteSupport.serveAttachment(ex, att);
                yield true;
            }
            case "/api/results/allure-report" -> {
                ApiRouteSupport.serveAllureReportHtml(ex, ctx.repoRoot, ctx.resultInspector);
                yield true;
            }
            default -> false;
        };
    }

    private boolean dispatchPhase3And4Get(
            HttpExchange ex, WorkspaceContext ctx, String path, @Nullable String query) throws IOException {
        Map<String, String> qp = ApiRouteSupport.parseQueryParams(query);
        return switch (path) {
            case "/api/results/analytics" -> {
                int window = ApiRouteSupport.parseIntParam(qp.get("window"), 10);
                int threshold = ApiRouteSupport.parseIntParam(qp.get("threshold"), 3);
                ApiRouteSupport.sendJson(ex, 200, ctx.doctorBridge.analyze(qp.get("archive"), window, threshold));
                yield true;
            }
            case "/api/results/media" -> {
                ctx.mediaStreamer.serve(ex, qp.get("file"), qp.get("archive"));
                yield true;
            }
            case "/api/results/har" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.harParser.parse(qp.get("file"), qp.get("archive")));
                yield true;
            }
            case "/api/results/email/status" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.reportMailer.getSmtpStatus());
                yield true;
            }
            case "/api/properties" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.propertiesStudio.listProperties());
                yield true;
            }
            case "/api/workspaces" -> {
                ApiRouteSupport.sendJson(ex, 200, workspaceRegistry.listWorkspaces());
                yield true;
            }
            case "/api/audit" -> {
                int limit = ApiRouteSupport.parseIntParam(qp.get("limit"), 100);
                ApiRouteSupport.sendJson(ex, 200, auditLogger.readRecent(limit));
                yield true;
            }
            default -> false;
        };
    }

    private void dispatchPost(HttpExchange ex, String path) throws IOException {
        Map<String, Object> body = ApiRouteSupport.readJsonBody(ex);
        WorkspaceContext ctx = activeContext;
        if (dispatchRunnerPost(ex, ctx, path, body)
                || dispatchSetupAndSecretsPost(ex, ctx, path, body)
                || dispatchSchedulePost(ex, ctx, path, body)
                || dispatchResultsPost(ex, ctx, path, body)
                || dispatchPhase3And4Post(ex, ctx, path, body)) {
            return;
        }
        ApiRouteSupport.sendJson(ex, 404, Map.of("error", "Unknown API endpoint: " + path));
    }

    private boolean dispatchRunnerPost(
            HttpExchange ex, WorkspaceContext ctx, String path, Map<String, Object> body) throws IOException {
        return switch (path) {
            case "/api/runner/preview" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.preview(body));
                yield true;
            }
            case "/api/runner/start" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.startRun(body));
                yield true;
            }
            case "/api/runner/batch/preview" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.previewBatch(body));
                yield true;
            }
            case "/api/runner/batch/start" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.startBatchRun(body));
                yield true;
            }
            case "/api/runner/matrix/preview" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.matrixRunner.previewMatrix(body));
                yield true;
            }
            case "/api/runner/matrix/start" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.matrixRunner.startMatrix(body));
                yield true;
            }
            case "/api/runner/stop" -> {
                String taskId = DashboardJson.str(body, "taskId", "");
                ApiRouteSupport.sendJson(ex, 200, Map.of("stopped", ctx.streamer.stopTask(taskId), "taskId", taskId));
                yield true;
            }
            case "/api/runner/rerun-failed" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.reRunFailed(body));
                yield true;
            }
            default -> false;
        };
    }

    private boolean dispatchSetupAndSecretsPost(
            HttpExchange ex, WorkspaceContext ctx, String path, Map<String, Object> body) throws IOException {
        return switch (path) {
            case "/api/setup/action" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.setupManager.executeAction(body));
                yield true;
            }
            case "/api/secrets" -> {
                Map<String, Object> updated = ctx.secretsStore.updateSecrets(body);
                ctx.cloudResolver.clearCache();
                ctx.testRunner.clearPreflightCache();
                ApiRouteSupport.sendJson(ex, 200, updated);
                yield true;
            }
            default -> false;
        };
    }

    private boolean dispatchSchedulePost(
            HttpExchange ex, WorkspaceContext ctx, String path, Map<String, Object> body) throws IOException {
        return switch (path) {
            case "/api/schedules" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.upsertSchedule(body));
                yield true;
            }
            case "/api/schedules/preview" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.previewSchedule(body));
                yield true;
            }
            case "/api/schedules/toggle" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.toggleSchedule(
                        DashboardJson.str(body, "id", ""), DashboardJson.bool(body, "enabled", true)));
                yield true;
            }
            case "/api/schedules/delete" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.deleteSchedule(DashboardJson.str(body, "id", "")));
                yield true;
            }
            case "/api/schedules/clone" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.cloneSchedule(DashboardJson.str(body, "id", "")));
                yield true;
            }
            case "/api/schedules/clear-history" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.clearHistory(DashboardJson.str(body, "id", "")));
                yield true;
            }
            case "/api/schedules/trigger" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.triggerNow(DashboardJson.str(body, "id", "")));
                yield true;
            }
            case "/api/schedules/scheduler-state" -> {
                ApiRouteSupport.sendJson(ex, 200,
                        ctx.scheduleManager.setSchedulerPaused(DashboardJson.bool(body, "paused", false)));
                yield true;
            }
            case "/api/schedules/preflight" -> {
                ApiRouteSupport.sendJson(ex, 200,
                        ctx.scheduleManager.preflightPipeline(DashboardJson.str(body, "id", "")));
                yield true;
            }
            case "/api/schedules/dequeue" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.dequeuePending(
                        DashboardJson.str(body, "id", ""), DashboardJson.bool(body, "clearAll", false)));
                yield true;
            }
            case "/api/schedules/import" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.scheduleManager.importBundle(body));
                yield true;
            }
            default -> false;
        };
    }

    private boolean dispatchResultsPost(
            HttpExchange ex, WorkspaceContext ctx, String path, Map<String, Object> body) throws IOException {
        return switch (path) {
            case "/api/results/archives/prune" -> {
                int keep = DashboardJson.intVal(body.get("keep"), 10);
                ApiRouteSupport.sendJson(ex, 200, ctx.testRunner.getRunArchiver().pruneArchives(ctx.repoRoot, keep));
                yield true;
            }
            case "/api/results/allure-build" -> {
                DashboardProcessStreamer.TaskInfo task = ctx.streamer.startJavaTaskWithInfo(
                        "Generate SHAFT Allure Report", "setup",
                        (info, log) -> buildAndBrandAllure(ctx, log),
                        null);
                ApiRouteSupport.sendJson(ex, 200,
                        Map.of("accepted", true, "taskId", task.id, "message", "Building branded Allure report..."));
                yield true;
            }
            case "/api/results/open-allure" -> {
                Path html = ctx.resultInspector.findExistingAllureHtml();
                if (html == null) {
                    ApiRouteSupport.sendJson(ex, 404, Map.of("error", "No Allure report found yet"));
                    yield true;
                }
                openBrowser(getUrl() + "api/results/allure-report");
                ApiRouteSupport.sendJson(ex, 200, Map.of("opened", true, "url", getUrl() + "api/results/allure-report"));
                yield true;
            }
            default -> false;
        };
    }

    private boolean dispatchPhase3And4Post(
            HttpExchange ex, WorkspaceContext ctx, String path, Map<String, Object> body) throws IOException {
        return switch (path) {
            case "/api/results/labels" -> {
                String sig = DashboardJson.str(body, "signature", "").trim();
                String cause = DashboardJson.str(body, "cause",
                        DashboardJson.str(body, "causeCategory", "")).trim();
                ApiRouteSupport.sendJson(ex, 200, ctx.doctorBridge.confirmLabel(sig, cause));
                yield true;
            }
            case "/api/results/mutes" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.doctorBridge.updateMute(body));
                yield true;
            }
            case "/api/results/email" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.reportMailer.sendOrPreview(body));
                yield true;
            }
            case "/api/notifications/webhook/test" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.webhookNotifier.sendTestNotification(body));
                yield true;
            }
            case "/api/properties" -> {
                ApiRouteSupport.sendJson(ex, 200, ctx.propertiesStudio.updateProperties(body));
                yield true;
            }
            case "/api/workspaces/register" -> {
                String wsPath = DashboardJson.str(body, "path", "");
                String wsName = DashboardJson.str(body, "name", "");
                boolean confirmed = DashboardJson.bool(body, "confirmed", false);
                ApiRouteSupport.sendJson(ex, 200, workspaceRegistry.register(wsPath, wsName, confirmed));
                yield true;
            }
            case "/api/workspaces/switch" -> {
                String target = DashboardJson.str(body, "id", DashboardJson.str(body, "path", ""));
                ApiRouteSupport.sendJson(ex, 200, switchActiveWorkspace(target));
                yield true;
            }
            case "/api/workspaces/remove" -> {
                String target = DashboardJson.str(body, "id", DashboardJson.str(body, "path", ""));
                ApiRouteSupport.sendJson(ex, 200, workspaceRegistry.remove(target));
                yield true;
            }
            default -> false;
        };
    }

    private Map<String, Object> switchActiveWorkspace(String idOrPath) throws IOException {
        long startNs = System.nanoTime();
        synchronized (workspaceLock) {
            Map<String, Object> switched = workspaceRegistry.switchTo(idOrPath);
            String activePathStr = DashboardJson.str(switched, "activePath", "");
            Path targetPath = Path.of(activePathStr).toRealPath();
            WorkspaceContext next = workspaceContexts.computeIfAbsent(targetPath, p -> {
                WorkspaceContext created = new WorkspaceContext(p);
                if (server != null) {
                    created.start();
                }
                return created;
            });
            this.activeContext = next;
            long totalMs = Math.max(0L, (System.nanoTime() - startNs) / 1_000_000L);
            Map<String, Object> out = new LinkedHashMap<>(switched);
            out.put("switchMs", totalMs);
            return out;
        }
    }

    private int buildAndBrandAllure(WorkspaceContext ctx, java.util.function.Consumer<String> log) {
        Path report = ResultInspector.generateAllureReport(ctx.repoRoot, null, log);
        if (report == null) {
            return 1;
        }
        try {
            ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(ctx.repoRoot);
            ctx.allureBrander.applyBranding(report, cfg.brand(), cfg.projectName() + " — Allure Report");
        } catch (IOException e) {
            log.accept("[allure] Branding warning: " + e.getMessage());
        }
        return 0;
    }

    private static Map<String, Object> listGitBranches(Path repoRoot, @Nullable String repoFilter) {
        Path targetDir = resolveBranchRepoDir(repoRoot, repoFilter);
        DashboardProcessStreamer.CommandResult res = DashboardProcessStreamer.execCapture(
                targetDir, List.of("git", "for-each-ref", "--format=%(refname:short)", "refs/heads", "refs/remotes/origin"), 5);
        java.util.Set<String> branches = parseBranchRefs(res);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("repo", repoFilter == null ? "" : repoFilter);
        out.put("branches", new java.util.ArrayList<>(branches));
        out.put("defaultBranch", branches.contains("main") ? "main" : branches.iterator().next());
        return out;
    }

    private static Path resolveBranchRepoDir(Path repoRoot, @Nullable String repoFilter) {
        if (repoFilter == null || repoFilter.isBlank()) {
            return repoRoot;
        }
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
        String wanted = repoFilter.trim();
        for (String cand : cfg.siblingRepos()) {
            if (cand.equals(wanted) || cand.endsWith("/" + wanted)) {
                Path resolved = repoRoot.resolve(cand).normalize();
                if (java.nio.file.Files.isDirectory(resolved)) {
                    return resolved;
                }
                break;
            }
        }
        return repoRoot;
    }

    private static java.util.Set<String> parseBranchRefs(DashboardProcessStreamer.CommandResult res) {
        java.util.LinkedHashSet<String> branches = new java.util.LinkedHashSet<>();
        if (res.exitCode() == 0) {
            for (String line : res.output().split("\\R", -1)) {
                String b = line.trim();
                if (!b.isEmpty() && !b.endsWith("/HEAD")
                        && com.shaft.dashboard.internal.DashboardRunValidator.SAFE_BRANCH.matcher(b).matches()) {
                    branches.add(b.startsWith("origin/") ? b.substring("origin/".length()) : b);
                }
            }
        }
        if (branches.isEmpty()) {
            branches.add("main");
        }
        return branches;
    }

    private static String safeErr(Exception e, String fallback) {
        String msg = e.getMessage();
        return (msg == null || msg.isBlank()) ? fallback : msg;
    }
}
