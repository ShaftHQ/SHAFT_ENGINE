package com.shaft.commandline.command;

import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.session.SessionInfo;
import com.shaft.commandline.session.SessionManager;
import com.shaft.commandline.session.SessionStatus;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.io.PrintWriter;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.Callable;

/**
 * Manages named persistent shaft-mcp daemons backing session mode. With no subcommand it prints help.
 */
@Command(mixinStandardHelpOptions = true,
        name = "session",
        description = "Manage named shaft-mcp daemon sessions (start | list | use | status | stop | prune).",
        subcommands = {
                SessionCommand.Start.class,
                SessionCommand.ListCmd.class,
                SessionCommand.Use.class,
                SessionCommand.Status.class,
                SessionCommand.Stop.class,
                SessionCommand.Prune.class})
public final class SessionCommand implements Callable<Integer> {

    @Spec
    private CommandSpec spec;

    @Override
    public Integer call() {
        spec.commandLine().usage(spec.commandLine().getOut());
        return 0;
    }

    /**
     * Starts the daemon and records the session.
     */
    @Command(mixinStandardHelpOptions = true,
        name = "start", description = "Launch the shaft-mcp daemon and record the session.")
    public static final class Start implements Callable<Integer> {

        @Spec
        private CommandSpec spec;

        @Option(names = "--name", description = "Session name (default: default).")
        private String sessionName = "default";

        @Option(names = "--toolsets", description = "Comma-separated SHAFT_MCP_TOOLSETS groups or presets.")
        private String toolsets;

        @Option(names = "--headless", description = "Launch browser/emulator/desktop session headlessly.")
        private Boolean headless;

        @Option(names = "--headed", description = "Launch browser/emulator/desktop session with GUI visible.")
        private boolean headed;

        @Option(names = "--idle-ttl", description = "Idle timeout such as 30m or 600s.")
        private String idleTtl;

        private final SessionManager manager;

        /** Uses the real session manager. */
        public Start() {
            this(new SessionManager());
        }

        /** @param manager the session manager */
        public Start(SessionManager manager) {
            this.manager = manager;
        }

        @Override
        public Integer call() {
            PrintWriter out = spec.commandLine().getOut();
            PrintWriter err = spec.commandLine().getErr();
            try {
                Boolean resolvedHeadless = headed ? Boolean.FALSE : headless;
                Duration ttl = parseDuration(idleTtl);
                SessionInfo info = isDefaultStart(sessionName, toolsets, resolvedHeadless, ttl)
                        ? manager.start()
                        : manager.start(sessionName, toolsets, resolvedHeadless, ttl);
                out.println("shaft-cli session '" + sessionName + "' started on port " + info.port() + " (pid " + info.pid() + ").");
                out.flush();
                return 0;
            } catch (McpException exception) {
                err.println(exception.getMessage());
                err.flush();
                return 1;
            }
        }

        private static boolean isDefaultStart(String name, String toolsets, Boolean headless, Duration ttl) {
            return (name == null || name.isBlank() || "default".equals(name))
                    && (toolsets == null || toolsets.isBlank())
                    && headless == null
                    && ttl == null;
        }

        private static Duration parseDuration(String raw) {
            if (raw == null || raw.isBlank()) {
                return null;
            }
            String text = raw.trim().toLowerCase(java.util.Locale.ROOT);
            try {
                if (text.endsWith("m")) {
                    return Duration.ofMinutes(Long.parseLong(text.substring(0, text.length() - 1)));
                }
                if (text.endsWith("s")) {
                    return Duration.ofSeconds(Long.parseLong(text.substring(0, text.length() - 1)));
                }
                if (text.endsWith("h")) {
                    return Duration.ofHours(Long.parseLong(text.substring(0, text.length() - 1)));
                }
                return Duration.ofSeconds(Long.parseLong(text));
            } catch (NumberFormatException ex) {
                throw new McpException("Invalid --idle-ttl '" + raw + "' (expected e.g. 30s, 5m, 1h).", ex);
            }
        }
    }

    /**
     * Reports whether a recorded session is still running.
     */
    @Command(mixinStandardHelpOptions = true,
        name = "status", description = "Show whether a shaft-mcp session is running.")
    public static final class Status implements Callable<Integer> {

        @Spec
        private CommandSpec spec;

        @Option(names = "--name", description = "Named session to inspect (default: active session).")
        private String sessionName;

        private final SessionManager manager;

        /** Uses the real session manager. */
        public Status() {
            this(new SessionManager());
        }

        /** @param manager the session manager */
        public Status(SessionManager manager) {
            this.manager = manager;
        }

        @Override
        public Integer call() {
            PrintWriter out = spec.commandLine().getOut();
            SessionStatus status = (sessionName == null || sessionName.isBlank())
                    ? manager.status()
                    : manager.status(sessionName);
            SessionInfo info = status.info();
            if (info == null) {
                out.println("No shaft-cli session recorded.");
                out.flush();
                return 0;
            }
            out.println((status.running() ? "running" : "stopped")
                    + " — port " + info.port() + ", pid " + info.pid() + ", started " + info.startedAt());
            out.flush();
            return status.running() ? 0 : 1;
        }
    }

    /**
     * Terminates the recorded session.
     */
    @Command(mixinStandardHelpOptions = true,
        name = "stop", description = "Stop the shaft-mcp daemon and clear the session.")
    public static final class Stop implements Callable<Integer> {

        @Spec
        private CommandSpec spec;

        @Option(names = "--name", description = "Named session to stop (default: active session).")
        private String sessionName;

        private final SessionManager manager;

        /** Uses the real session manager. */
        public Stop() {
            this(new SessionManager());
        }

        /** @param manager the session manager */
        public Stop(SessionManager manager) {
            this.manager = manager;
        }

        @Override
        public Integer call() {
            PrintWriter out = spec.commandLine().getOut();
            boolean stopped = (sessionName == null || sessionName.isBlank())
                    ? manager.stop()
                    : manager.stop(sessionName);
            out.println(stopped ? "shaft-cli session stopped." : "No shaft-cli session to stop.");
            out.flush();
            return 0;
        }
    }

    @Command(mixinStandardHelpOptions = true, name = "list", description = "List recorded named sessions and live status.")
    public static final class ListCmd implements Callable<Integer> {
        @Spec
        private CommandSpec spec;

        @Override
        public Integer call() {
            PrintWriter out = spec.commandLine().getOut();
            List<SessionManager.NamedSessionStatus> entries = new SessionManager().list();
            if (entries.isEmpty()) {
                out.println("No shaft-cli sessions recorded.");
            } else {
                for (SessionManager.NamedSessionStatus entry : entries) {
                    SessionInfo info = entry.info();
                    out.printf("%s %-16s pid=%s port=%s running=%s%n",
                            entry.active() ? "*" : " ",
                            entry.name(),
                            info == null ? "-" : info.pid(),
                            info == null ? "-" : info.port(),
                            entry.running());
                }
            }
            out.flush();
            return 0;
        }
    }

    @Command(mixinStandardHelpOptions = true, name = "use", description = "Switch the default target session name.")
    public static final class Use implements Callable<Integer> {
        @Parameters(index = "0", paramLabel = "NAME", description = "Session name to activate.")
        private String name;

        @Spec
        private CommandSpec spec;

        @Override
        public Integer call() {
            new SessionManager().use(name);
            PrintWriter out = spec.commandLine().getOut();
            out.println("Active shaft-cli session set to '" + name + "'.");
            out.flush();
            return 0;
        }
    }

    @Command(mixinStandardHelpOptions = true, name = "prune", description = "Remove stale dead session records.")
    public static final class Prune implements Callable<Integer> {
        @Spec
        private CommandSpec spec;

        @Override
        public Integer call() {
            int pruned = new SessionManager().prune();
            PrintWriter out = spec.commandLine().getOut();
            out.println("Pruned " + pruned + " stale session(s).");
            out.flush();
            return 0;
        }
    }
}
