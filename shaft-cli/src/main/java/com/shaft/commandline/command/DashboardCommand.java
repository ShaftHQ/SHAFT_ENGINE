package com.shaft.commandline.command;

import com.shaft.dashboard.DashboardFacade;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Spec;

import java.io.PrintWriter;
import java.nio.file.Path;
import java.util.concurrent.Callable;

/**
 * Thin Picocli bridge for {@code shaft-cli dashboard} delegating execution to
 * {@link com.shaft.dashboard.DashboardFacade}.
 */
@Command(
        mixinStandardHelpOptions = true,
        name = "dashboard",
        description = "Local execution dashboard: web UI on 127.0.0.1, test runner, environment probe, results diff, and CI/CD scheduler (--self-test | --list-schedules | --run-schedule <id> | --generate-allure).")
public final class DashboardCommand implements Callable<Integer> {

    /** Default preferred loopback HTTP port. */
    public static final int DEFAULT_PORT = DashboardFacade.DEFAULT_PORT;

    @Option(names = "--port", defaultValue = "18765",
            description = "Preferred HTTP port (default: 18765; falls back to ephemeral if busy).")
    private int port = DEFAULT_PORT;

    @Option(names = "--bind", defaultValue = "127.0.0.1",
            description = "Bind address (default: 127.0.0.1; non-loopback requires --auth-mode and --auth-config).")
    private String bind = "127.0.0.1";

    @Option(names = "--auth-mode", defaultValue = "loopback",
            description = "Authentication mode: loopback, token, basic, or oidc (default: loopback).")
    private String authMode = "loopback";

    @Option(names = "--auth-config",
            description = "Path to JSON auth configuration file for token, basic, or oidc modes.")
    private @Nullable String authConfig;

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
            return DashboardFacade.runSelfCheck(repoRoot, json, out, err);
        }
        if (generateAllure) {
            return DashboardFacade.executeGenerateAllure(repoRoot, json, out, err);
        }
        if (listSchedules) {
            return DashboardFacade.executeListSchedules(repoRoot, json, out);
        }
        if (runScheduleId != null) {
            return DashboardFacade.executeRunSchedule(repoRoot, runScheduleId, json, out, err);
        }
        Path authCfgPath = (authConfig == null || authConfig.isBlank()) ? null : Path.of(authConfig.trim());
        return DashboardFacade.startServerAndBlock(
                repoRoot, port, noOpen, false, bind, authMode, authCfgPath, out, err);
    }

    static Path resolveRepoRoot(String rawRepo) {
        return DashboardFacade.resolveRepoRoot(rawRepo);
    }
}
