package com.shaft.dashboard.hooks;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Built-in command preflight hook executing strictly allowlisted non-shell argv via {@link ProcessBuilder}.
 */
final class CommandPreflightHook implements PreflightHook {

    private static final Set<String> ALLOWED_BINARIES = Set.of(
            "java", "mvn", "mvnw", "gradle", "gradlew", "node", "npm", "npx", "adb", "xcrun", "docker", "git", "sh", "cmd");

    private final String id;
    private final List<String> command;
    private final int timeoutSeconds;
    private final String severity;

    CommandPreflightHook(String id, List<String> command, int timeoutSeconds, String severity) {
        this.id = id;
        this.command = List.copyOf(command);
        this.timeoutSeconds = Math.max(1, timeoutSeconds);
        this.severity = severity;
    }

    @Override
    public String id() {
        return id;
    }

    @Override
    public HookResult check(Path repoRoot, Map<String, Object> context) {
        if (command.isEmpty() || !isAllowedExecutable(command.get(0)) || !DashboardRunValidator.areCliArgsSafe(command)) {
            return new HookResult(id, false, "error", "Rejected unsafe or unallowlisted command hook");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, command, timeoutSeconds);
        boolean ok = r.exitCode() == 0 && !r.timedOut();
        String msg = ok ? "Command succeeded" : (r.timedOut() ? "Command timed out" : "Exit " + r.exitCode());
        return new HookResult(id, ok, ok ? "info" : severity, msg);
    }

    static boolean isAllowedExecutable(String bin) {
        if (bin == null || bin.isBlank() || bin.contains("..") || bin.indexOf('\0') >= 0) {
            return false;
        }
        Path fn = Path.of(bin.trim()).getFileName();
        String leaf = fn == null ? "" : fn.toString().toLowerCase(java.util.Locale.ROOT);
        if (leaf.endsWith(".cmd") || leaf.endsWith(".bat") || leaf.endsWith(".exe")) {
            leaf = leaf.substring(0, leaf.lastIndexOf('.'));
        }
        return ALLOWED_BINARIES.contains(leaf);
    }
}
