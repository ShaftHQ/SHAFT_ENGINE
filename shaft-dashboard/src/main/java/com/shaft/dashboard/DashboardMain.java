package com.shaft.dashboard;

import com.shaft.dashboard.server.AuthProviderFactory;
import org.jspecify.annotations.Nullable;

import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Objects;

/**
 * Standalone executable entry point for the SHAFT Execution Dashboard JAR
 * ({@code java -jar shaft-dashboard-standalone.jar}).
 */
public final class DashboardMain {

    private DashboardMain() {
    }

    /**
     * Launches the SHAFT Execution Dashboard CLI or loopback web server.
     *
     * @param args CLI flags ({@code --port}, {@code --no-open}, {@code --repo}, {@code --self-test},
     *             {@code --list-schedules}, {@code --run-schedule}, {@code --generate-allure}, {@code --json})
     */
    public static void main(String[] args) {
        PrintWriter out = new PrintWriter(System.out, true, StandardCharsets.UTF_8);
        PrintWriter err = new PrintWriter(System.err, true, StandardCharsets.UTF_8);
        int code = run(args, out, err, true);
        System.exit(code);
    }

    static int run(String[] args, PrintWriter out, PrintWriter err, boolean allowSwingMiniWindow) {
        ParsedArgs parsed;
        try {
            parsed = parseArgs(args);
        } catch (IllegalArgumentException e) {
            err.println(e.getMessage());
            err.flush();
            return 2;
        }
        Integer metaExit = handleMetaFlags(parsed, out, err);
        if (metaExit != null) {
            return metaExit;
        }
        return dispatchCommand(parsed, out, err, allowSwingMiniWindow);
    }

    private static @Nullable Integer handleMetaFlags(ParsedArgs parsed, PrintWriter out, PrintWriter err) {
        if (parsed.help) {
            printUsage(out);
            return 0;
        }
        if (parsed.version) {
            String ver = Objects.requireNonNullElse(DashboardMain.class.getPackage().getImplementationVersion(), "dev");
            out.println("shaft-dashboard " + ver);
            out.flush();
            return 0;
        }
        if (parsed.port < 0 || parsed.port > 65535) {
            err.println("Invalid --port value: " + parsed.port + " (expected 0..65535)");
            err.flush();
            return 2;
        }
        return null;
    }

    private static int dispatchCommand(
            ParsedArgs parsed, PrintWriter out, PrintWriter err, boolean allowSwingMiniWindow) {
        Path repoRoot = DashboardFacade.resolveRepoRoot(parsed.repo);
        if (parsed.selfTest) {
            return DashboardFacade.runSelfCheck(repoRoot, parsed.json, out, err);
        }
        if (parsed.generateAllure) {
            return DashboardFacade.executeGenerateAllure(repoRoot, parsed.json, out, err);
        }
        if (parsed.listSchedules) {
            return DashboardFacade.executeListSchedules(repoRoot, parsed.json, out);
        }
        if (parsed.runScheduleId != null) {
            return DashboardFacade.executeRunSchedule(repoRoot, parsed.runScheduleId, parsed.json, out, err);
        }
        Path authConfigPath = parsed.authConfig != null ? Path.of(parsed.authConfig) : null;
        return DashboardFacade.startServerAndBlock(
                repoRoot, parsed.port, parsed.noOpen, allowSwingMiniWindow,
                parsed.bind, parsed.authMode, authConfigPath, out, err);
    }

    private static ParsedArgs parseArgs(String[] args) {
        ParsedArgs opts = new ParsedArgs();
        for (int i = 0; i < args.length; i++) {
            String arg = args[i];
            if ("-h".equals(arg) || "--help".equals(arg)) {
                opts.help = true;
            } else if ("-V".equals(arg) || "--version".equals(arg)) {
                opts.version = true;
            } else if ("--no-open".equals(arg)) {
                opts.noOpen = true;
            } else if ("--self-test".equals(arg)) {
                opts.selfTest = true;
            } else if ("--list-schedules".equals(arg)) {
                opts.listSchedules = true;
            } else if ("--generate-allure".equals(arg)) {
                opts.generateAllure = true;
            } else if ("--json".equals(arg)) {
                opts.json = true;
            } else if ("--port".equals(arg)) {
                opts.port = parseIntArg(nextArgValue(args, ++i, "--port"), "--port");
            } else if (arg.startsWith("--port=")) {
                opts.port = parseIntArg(arg.substring("--port=".length()), "--port");
            } else if ("--repo".equals(arg)) {
                opts.repo = nextArgValue(args, ++i, "--repo");
            } else if (arg.startsWith("--repo=")) {
                opts.repo = arg.substring("--repo=".length());
            } else if ("--run-schedule".equals(arg)) {
                opts.runScheduleId = nextArgValue(args, ++i, "--run-schedule");
            } else if (arg.startsWith("--run-schedule=")) {
                opts.runScheduleId = arg.substring("--run-schedule=".length());
            } else if ("--bind".equals(arg)) {
                opts.bind = nextArgValue(args, ++i, "--bind");
            } else if (arg.startsWith("--bind=")) {
                opts.bind = arg.substring("--bind=".length());
            } else if ("--auth-mode".equals(arg)) {
                opts.authMode = nextArgValue(args, ++i, "--auth-mode");
            } else if (arg.startsWith("--auth-mode=")) {
                opts.authMode = arg.substring("--auth-mode=".length());
            } else if ("--auth-config".equals(arg)) {
                opts.authConfig = nextArgValue(args, ++i, "--auth-config");
            } else if (arg.startsWith("--auth-config=")) {
                opts.authConfig = arg.substring("--auth-config=".length());
            } else {
                throw new IllegalArgumentException("Unknown option: " + arg);
            }
        }
        return opts;
    }

    private static String nextArgValue(String[] args, int index, String flag) {
        if (index >= args.length) {
            throw new IllegalArgumentException("Missing value for " + flag);
        }
        return args[index];
    }

    private static int parseIntArg(String raw, String flag) {
        try {
            return Integer.parseInt(raw.trim());
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException("Invalid integer for " + flag + ": " + raw);
        }
    }

    private static void printUsage(PrintWriter out) {
        out.println("Usage: shaft-dashboard [options]");
        out.println("  --port <port>           Preferred HTTP port (default: 18765)");
        out.println("  --bind <addr>           Bind address (default: 127.0.0.1; non-loopback requires --auth-mode)");
        out.println("  --auth-mode <mode>      Authentication mode: loopback|token|basic|oidc (default: loopback)");
        out.println("  --auth-config <path>    Path to JSON auth config file for token|basic|oidc modes");
        out.println("  --no-open               Start without opening browser or mini control window");
        out.println("  --repo <path>           Target Maven/Gradle repository root (default: .)");
        out.println("  --self-test             Run isolated security, config, secrets, scheduler, and diff self-tests");
        out.println("  --list-schedules        Print configured pipelines from .shaft-dashboard/schedules.json");
        out.println("  --run-schedule <id>     Execute a configured scheduled pipeline headlessly by ID");
        out.println("  --generate-allure       Generate single-file Allure HTML report from workspace results");
        out.println("  --json                  Emit machine-readable JSON output for CLI modes");
        out.println("  -V, --version           Print version information and exit");
        out.println("  -h, --help              Show this help message and exit");
        out.flush();
    }

    private static final class ParsedArgs {
        int port = DashboardFacade.DEFAULT_PORT;
        String bind = AuthProviderFactory.DEFAULT_BIND_ADDRESS;
        String authMode = AuthProviderFactory.DEFAULT_AUTH_MODE;
        @Nullable String authConfig;
        boolean noOpen;
        String repo = ".";
        boolean selfTest;
        boolean listSchedules;
        @Nullable String runScheduleId;
        boolean generateAllure;
        boolean json;
        boolean version;
        boolean help;
    }
}
