package com.shaft.commandline.command;

import com.shaft.commandline.dashboard.DashboardServer;
import com.shaft.commandline.util.Json;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Spec;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;

/**
 * Local SHAFT Execution Dashboard command providing a loopback web UI on {@code 127.0.0.1}
 * as well as headless automation flags ({@code --self-test}, {@code --list-schedules},
 * {@code --run-schedule}, {@code --generate-allure}).
 */
@Command(
        mixinStandardHelpOptions = true,
        name = "dashboard",
        description = "Local execution dashboard: web UI on 127.0.0.1, test runner, environment probe, results diff, and CI/CD scheduler (--self-test | --list-schedules | --run-schedule <id> | --generate-allure).")
public final class DashboardCommand implements Callable<Integer> {

    /** Default preferred loopback HTTP port. */
    public static final int DEFAULT_PORT = 18765;

    @Option(names = "--port", defaultValue = "18765",
            description = "Preferred loopback HTTP port on 127.0.0.1 (falls back to ephemeral if busy).")
    private int port = DEFAULT_PORT;

    @Option(names = "--no-open",
            description = "Start without opening the default web browser.")
    private boolean noOpen;

    @Option(names = "--repo", defaultValue = ".",
            description = "Target SHAFT/Maven/Gradle repository root path (defaults to current directory).")
    private String repo = ".";

    @Option(names = "--self-test",
            description = "Run isolated HTTP security, catalog, scheduler, and diff self-tests and exit.")
    private boolean selfTest;

    @Option(names = "--list-schedules",
            description = "Print configured pipelines from .shaft-dashboard/schedules.json and exit.")
    private boolean listSchedules;

    @Option(names = "--run-schedule",
            description = "Execute a configured scheduled pipeline headlessly by ID and exit.")
    private @Nullable String runScheduleId;

    @Option(names = "--generate-allure",
            description = "Generate single-file Allure HTML report from workspace results and exit.")
    private boolean generateAllure;

    @Option(names = "--json",
            description = "Emit machine-readable JSON output for CLI modes.")
    private boolean json;

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    /** Creates the {@code dashboard} CLI subcommand. */
    public DashboardCommand() {
    }

    @Override
    public Integer call() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        if (port < 0 || port > 65535) {
            err.println("Invalid --port value: " + port + " (expected 0..65535)");
            return 2;
        }
        Path repoRoot = resolveRepoRoot(repo);
        if (selfTest) {
            return DashboardServer.runSelfCheck(repoRoot, json, out, err);
        }
        if (generateAllure) {
            return executeGenerateAllure(repoRoot, out, err);
        }
        if (listSchedules) {
            return executeListSchedules(repoRoot, out);
        }
        if (runScheduleId != null) {
            return executeRunSchedule(repoRoot, runScheduleId, out, err);
        }
        return runServerLoop(repoRoot, out, err);
    }

    private int executeGenerateAllure(Path repoRoot, PrintWriter out, PrintWriter err) {
        try {
            Path report = DashboardServer.generateAllureReport(
                    repoRoot, line -> {
                        if (!json) {
                            out.println(line);
                        }
                    });
            if (report == null) {
                if (json) {
                    out.println(Json.MAPPER.writeValueAsString(Map.of(
                            "status", "missing",
                            "message", "No populated allure-results directory found.")));
                } else {
                    err.println("No populated allure-results directory found under " + repoRoot);
                }
                return 1;
            }
            if (json) {
                out.println(Json.MAPPER.writeValueAsString(Map.of(
                        "status", "ok",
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

    @SuppressWarnings("unchecked")
    private int executeListSchedules(Path repoRoot, PrintWriter out) {
        Map<String, Object> listing = DashboardServer.listSchedules(repoRoot);
        if (json) {
            out.println(Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(listing));
            return 0;
        }
        List<Map<String, Object>> pipes = (List<Map<String, Object>>) listing.getOrDefault("pipelines", List.of());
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

    private int executeRunSchedule(Path repoRoot, String id, PrintWriter out, PrintWriter err) {
        try {
            int rc = DashboardServer.runScheduleBlocking(repoRoot, id, json ? null : out::println);
            if (json) {
                out.println(Json.MAPPER.writeValueAsString(Map.of(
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

    private int runServerLoop(Path repoRoot, PrintWriter out, PrintWriter err) {
        DashboardServer server = new DashboardServer(repoRoot);
        try {
            server.start(port);
        } catch (IOException e) {
            err.println("Failed to start SHAFT dashboard server: " + e.getMessage());
            return 1;
        }
        String url = server.getUrl();
        out.println("SHAFT Execution Dashboard running at " + url);
        out.println("Repository root: " + repoRoot);
        out.flush();

        if (!noOpen && !"true".equalsIgnoreCase(System.getProperty("headlessExecution"))) {
            DashboardServer.openBrowser(url);
        }

        CountDownLatch latch = new CountDownLatch(1);
        Thread hook = new Thread(() -> {
            server.stop();
            latch.countDown();
        }, "shaft-dash-shutdown");
        Runtime.getRuntime().addShutdownHook(hook);
        try {
            latch.await();
            return 0;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            server.stop();
            return 0;
        } finally {
            try {
                Runtime.getRuntime().removeShutdownHook(hook);
            } catch (IllegalStateException ignored) {
                // JVM shutdown already in progress.
            }
        }
    }

    static Path resolveRepoRoot(String rawRepo) {
        Path requested = Path.of(rawRepo == null || rawRepo.isBlank() ? "." : rawRepo)
                .toAbsolutePath().normalize();
        if (Files.isRegularFile(requested.resolve("pom.xml"))
                || Files.isRegularFile(requested.resolve("build.gradle"))
                || Files.isRegularFile(requested.resolve("build.gradle.kts"))) {
            return requested;
        }
        Path cur = requested;
        for (int i = 0; i < 6 && cur != null; i++) {
            if (Files.isRegularFile(cur.resolve("pom.xml"))
                    || Files.isRegularFile(cur.resolve("build.gradle"))
                    || Files.isRegularFile(cur.resolve("build.gradle.kts"))) {
                return cur;
            }
            cur = cur.getParent();
        }
        return requested;
    }
}
