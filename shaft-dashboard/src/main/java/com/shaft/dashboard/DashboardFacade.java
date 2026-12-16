package com.shaft.dashboard;

import com.shaft.dashboard.config.BrandPack;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardSelfCheck;
import com.shaft.dashboard.internal.SwingControlWindow;
import com.shaft.dashboard.reporting.AllureBrander;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.ScheduleManager;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.server.AuthProviderFactory;
import com.shaft.dashboard.server.DashboardServer;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.function.Consumer;

/**
 * Public facade for launching and automating the SHAFT Execution Dashboard from {@code shaft-cli},
 * standalone invocations, and programmatic callers.
 */
public final class DashboardFacade {

    /** Default preferred loopback HTTP port. */
    public static final int DEFAULT_PORT = 18765;

    private DashboardFacade() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Resolves the nearest Maven or Gradle repository root starting from {@code rawRepo}.
     *
     * @param rawRepo raw path string (defaults to current working directory when null/blank)
     * @return resolved repository root path
     */
    public static Path resolveRepoRoot(@Nullable String rawRepo) {
        boolean explicit = rawRepo != null && !rawRepo.isBlank();
        Path requested = Path.of(explicit ? rawRepo : ".").toAbsolutePath().normalize();
        Path fromRequested = walkUpForBuildDescriptor(requested, 6);
        if (fromRequested != null) {
            return fromRequested;
        }
        if (!explicit) {
            Path fromCodeSource = resolveFromCodeSource();
            if (fromCodeSource != null) {
                return fromCodeSource;
            }
        }
        return requested;
    }

    private static @Nullable Path walkUpForBuildDescriptor(Path start, int maxLevels) {
        Path cur = start;
        for (int i = 0; i <= maxLevels && cur != null; i++) {
            if (hasBuildDescriptor(cur)) {
                return cur;
            }
            cur = cur.getParent();
        }
        return null;
    }

    private static @Nullable Path resolveFromCodeSource() {
        try {
            var codeSource = DashboardFacade.class.getProtectionDomain().getCodeSource();
            if (codeSource == null || codeSource.getLocation() == null) {
                return null;
            }
            Path loc = Path.of(codeSource.getLocation().toURI()).toAbsolutePath().normalize();
            Path start = Files.isRegularFile(loc) ? loc.getParent() : loc;
            return start != null ? walkUpForBuildDescriptor(start, 8) : null;
        } catch (Exception ignored) {
            return null;
        }
    }

    private static boolean hasBuildDescriptor(Path dir) {
        return Files.isRegularFile(dir.resolve("pom.xml"))
                || Files.isRegularFile(dir.resolve("build.gradle"))
                || Files.isRegularFile(dir.resolve("build.gradle.kts"));
    }

    /**
     * Runs built-in isolated security, YAML config, secrets, app validator, scheduler, and diff self-checks.
     *
     * @param repoRoot target repository root
     * @param json     when {@code true}, writes JSON summary
     * @param out      standard output writer
     * @param err      error output writer
     * @return exit code ({@code 0} when all checks pass)
     */
    public static int runSelfCheck(Path repoRoot, boolean json, PrintWriter out, PrintWriter err) {
        return DashboardSelfCheck.run(repoRoot, json, out, err);
    }

    /**
     * Generates a single-file Allure HTML report from workspace results.
     *
     * @param repoRoot repository root
     * @param lineOut  progress line consumer
     * @return generated HTML path, or {@code null} when no results exist
     */
    public static @Nullable Path generateAllureReport(Path repoRoot, @Nullable Consumer<String> lineOut) {
        return ResultInspector.generateAllureReport(repoRoot, null, lineOut);
    }

    /**
     * Lists persisted pipeline schedules from {@code .shaft-dashboard/schedules.json}.
     *
     * @param repoRoot repository root
     * @return schedule listing map
     */
    public static Map<String, Object> listSchedules(Path repoRoot) {
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repoRoot);
        ResultInspector inspector = new ResultInspector(repoRoot);
        SecretsStore secrets = new SecretsStore(repoRoot);
        TestRunner runner = new TestRunner(repoRoot, streamer, inspector, secrets);
        ScheduleManager mgr = new ScheduleManager(repoRoot, runner, streamer, inspector);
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
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repoRoot);
        ResultInspector inspector = new ResultInspector(repoRoot);
        SecretsStore secrets = new SecretsStore(repoRoot);
        TestRunner runner = new TestRunner(repoRoot, streamer, inspector, secrets);
        ScheduleManager mgr = new ScheduleManager(repoRoot, runner, streamer, inspector);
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
        SecretsStore secrets = new SecretsStore(repoRoot);
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repoRoot);
        streamer.setRedactor(secrets::redact);
        if (lineOut != null) {
            streamer.addListener(entry -> lineOut.accept(entry.line()));
        }
        ResultInspector inspector = new ResultInspector(repoRoot);
        TestRunner runner = new TestRunner(repoRoot, streamer, inspector, secrets);
        ScheduleManager mgr = new ScheduleManager(repoRoot, runner, streamer, inspector);
        return mgr.runScheduleBlocking(id);
    }

    /**
     * Executes CLI mode for {@code --generate-allure}.
     *
     * @param repoRoot repository root
     * @param json     emit JSON output
     * @param out      standard output writer
     * @param err      error output writer
     * @return exit code ({@code 0} on success, {@code 1} when missing or failed)
     */
    public static int executeGenerateAllure(Path repoRoot, boolean json, PrintWriter out, PrintWriter err) {
        try {
            Path report = generateAllureReport(repoRoot, line -> {
                if (!json) {
                    out.println(line);
                }
            });
            if (report == null) {
                if (json) {
                    out.println(DashboardJson.stringify(Map.of(
                            "status", "missing",
                            "message", "No populated allure-results directory found.")));
                } else {
                    err.println("No populated allure-results directory found under " + repoRoot);
                }
                return 1;
            }
            boolean branded = applyCliAllureBranding(repoRoot, report, err);
            if (json) {
                out.println(DashboardJson.stringify(Map.of(
                        "status", "ok",
                        "branded", branded,
                        "reportPath", report.toAbsolutePath().normalize().toString())));
            } else {
                out.println(report.toAbsolutePath().normalize());
            }
            return 0;
        } catch (RuntimeException e) {
            err.println("Failed to generate Allure report: " + e.getMessage());
            return 1;
        }
    }

    private static boolean applyCliAllureBranding(Path repoRoot, Path report, PrintWriter err) {
        try {
            ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
            BrandPack brand = cfg.brand();
            return new AllureBrander(repoRoot).applyBranding(
                    report, brand, cfg.projectName() + " — Allure Report");
        } catch (IOException e) {
            err.println("Allure branding warning: " + e.getMessage());
            return false;
        }
    }

    /**
     * Executes CLI mode for {@code --list-schedules}.
     *
     * @param repoRoot repository root
     * @param json     emit JSON output
     * @param out      standard output writer
     * @return exit code ({@code 0})
     */
    @SuppressWarnings("unchecked")
    public static int executeListSchedules(Path repoRoot, boolean json, PrintWriter out) {
        Map<String, Object> listing = listSchedules(repoRoot);
        if (json) {
            out.println(DashboardJson.pretty(listing));
            return 0;
        }
        Object rawPipes = listing.get("pipelines");
        List<Map<String, Object>> pipes = rawPipes instanceof List<?> l
                ? (List<Map<String, Object>>) l
                : List.of();
        if (pipes.isEmpty()) {
            out.println("No scheduled pipelines configured under .shaft-dashboard/schedules.json.");
            return 0;
        }
        for (Map<String, Object> p : pipes) {
            out.printf("%s | enabled=%s | cron=%s | %s%n",
                    p.get("id"), p.get("enabled"), p.get("effectiveCron"), p.get("name"));
        }
        return 0;
    }

    /**
     * Executes CLI mode for {@code --run-schedule <id>}.
     *
     * @param repoRoot repository root
     * @param id       pipeline id
     * @param json     emit JSON output
     * @param out      standard output writer
     * @param err      error output writer
     * @return exit code ({@code 0} on pass, {@code 2} on unknown id, non-zero on failure)
     */
    public static int executeRunSchedule(
            Path repoRoot, String id, boolean json, PrintWriter out, PrintWriter err) {
        try {
            int rc = runScheduleBlocking(repoRoot, id, json ? null : out::println);
            if (json) {
                out.println(DashboardJson.stringify(Map.of(
                        "pipelineId", id,
                        "status", rc == 0 ? "passed" : "failed",
                        "exitCode", rc)));
            }
            return rc;
        } catch (IllegalArgumentException e) {
            err.println("ERROR: " + e.getMessage());
            return 2;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            err.println("Schedule execution interrupted.");
            return 1;
        }
    }

    /**
     * Starts the local loopback HTTP dashboard server and blocks until shutdown or interruption.
     *
     * @param repoRoot          repository root
     * @param port              preferred port on {@code 127.0.0.1}
     * @param noOpen            when {@code true}, skips launching browser and mini control window
     * @param showMiniWindow    when {@code true} and interactive, shows lightweight Swing control window
     * @param out               standard output writer
     * @param err               error output writer
     * @return exit code ({@code 0} on clean exit, {@code 1} on startup failure)
     */
    public static int startServerAndBlock(
            Path repoRoot,
            int port,
            boolean noOpen,
            boolean showMiniWindow,
            PrintWriter out,
            PrintWriter err) {
        return startServerAndBlock(
                repoRoot,
                port,
                noOpen,
                showMiniWindow,
                AuthProviderFactory.DEFAULT_BIND_ADDRESS,
                AuthProviderFactory.DEFAULT_AUTH_MODE,
                null,
                out,
                err);
    }

    /**
     * Starts the HTTP dashboard server (loopback or opt-in team mode) and blocks until shutdown or interruption.
     * Refuses non-loopback binds without explicit team authentication with exit code {@code 2} BEFORE opening
     * any listening socket.
     *
     * @param repoRoot       repository root
     * @param port           preferred port
     * @param noOpen         when {@code true}, skips launching browser and mini control window
     * @param showMiniWindow when {@code true} and interactive loopback, shows lightweight Swing control window
     * @param bindAddress    bind IP/host (default {@code 127.0.0.1})
     * @param authMode       authentication mode ({@code loopback|token|basic|oidc})
     * @param authConfig     optional path to auth configuration JSON file
     * @param out            standard output writer
     * @param err            error output writer
     * @return exit code ({@code 0} on clean exit, {@code 1} on bind/IO failure, {@code 2} on fail-closed config error)
     */
    public static int startServerAndBlock(
            Path repoRoot,
            int port,
            boolean noOpen,
            boolean showMiniWindow,
            @Nullable String bindAddress,
            @Nullable String authMode,
            @Nullable Path authConfig,
            PrintWriter out,
            PrintWriter err) {
        AuthProviderFactory.ValidatedServerConfig validated;
        DashboardServer server;
        try {
            validated = AuthProviderFactory.validateAndBuild(bindAddress, authMode, authConfig);
            server = new DashboardServer(repoRoot, validated.bindHost(), validated.authMode(), authConfig);
        } catch (IllegalArgumentException e) {
            err.println(e.getMessage());
            err.flush();
            return 2;
        }
        try {
            server.start(port);
        } catch (IOException e) {
            err.println("Failed to start SHAFT dashboard server: " + e.getMessage());
            err.flush();
            return 1;
        }
        String url = server.getUrl();
        out.println("SHAFT Execution Dashboard running at " + url
                + " (bind=" + validated.bindHost() + ", auth=" + validated.authMode() + ")");
        out.println("Repository root: " + repoRoot);
        out.flush();

        CountDownLatch latch = new CountDownLatch(1);
        SwingControlWindow miniWindow = openInteractiveUi(
                server, repoRoot, url, !validated.isTeamMode(), noOpen, showMiniWindow, latch);
        return awaitServerShutdown(server, miniWindow, latch);
    }

    private static @Nullable SwingControlWindow openInteractiveUi(
            DashboardServer server,
            Path repoRoot,
            String url,
            boolean isLoopback,
            boolean noOpen,
            boolean showMiniWindow,
            CountDownLatch latch) {
        if (!isLoopback || noOpen) {
            return null;
        }
        if (!"true".equalsIgnoreCase(System.getProperty("headlessExecution"))) {
            server.openBrowser(url);
        }
        if (!showMiniWindow) {
            return null;
        }
        return SwingControlWindow.openIfInteractive(
                url, repoRoot, () -> server.openBrowser(url), latch::countDown);
    }

    private static int awaitServerShutdown(
            DashboardServer server, @Nullable SwingControlWindow miniWindow, CountDownLatch latch) {
        Thread hook = new Thread(() -> {
            closeQuietly(miniWindow);
            server.stop();
            latch.countDown();
        }, "shaft-dash-shutdown");
        Runtime.getRuntime().addShutdownHook(hook);
        try {
            latch.await();
            return 0;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return 0;
        } finally {
            closeQuietly(miniWindow);
            server.stop();
            try {
                Runtime.getRuntime().removeShutdownHook(hook);
            } catch (IllegalStateException ignored) {
                // JVM shutdown already in progress.
            }
        }
    }

    private static void closeQuietly(@Nullable SwingControlWindow window) {
        if (window != null) {
            window.close();
        }
    }
}
