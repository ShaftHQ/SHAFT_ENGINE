package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.probe.SystemProbe;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Starts or stops the local Appium server on {@code 127.0.0.1:4723} across Windows and POSIX hosts.
 */
final class AppiumSetupAction implements SetupAction {

    private final boolean start;
    private final SystemProbe systemProbe;

    AppiumSetupAction(boolean start, SystemProbe systemProbe) {
        this.start = start;
        this.systemProbe = systemProbe;
    }

    @Override
    public String actionId() {
        return start ? "start-appium" : "stop-appium";
    }

    @Override
    public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception {
        String osFamily = HostEnvSupport.detectOsFamily();
        return start ? startAppium(repoRoot, osFamily, log) : stopAppium(repoRoot, osFamily, log);
    }

    int startAppium(Path repoRoot, String osFamily, Consumer<String> log) throws IOException, InterruptedException {
        return startAppiumWithUrl(
                repoRoot, osFamily, "http://127.0.0.1:4723", HostEnvSupport.resolveExecutable(osFamily, "appium"), log);
    }

    int startAppiumWithUrl(
            Path repoRoot,
            String osFamily,
            String appiumUrl,
            @org.jspecify.annotations.Nullable String appiumBin,
            Consumer<String> log) throws IOException, InterruptedException {
        Map<String, Object> status = systemProbe.probeAppiumStatus(appiumUrl);
        if (Boolean.TRUE.equals(status.get("ready"))) {
            log.accept("Appium is already listening on 127.0.0.1:4723.");
            return 0;
        }
        if (appiumBin == null) {
            log.accept("Appium executable not found on PATH. Install via `npm install -g appium`.");
            return 1;
        }
        List<String> cmd = buildStartCommand(osFamily, appiumBin);
        Path logFile = repoRoot.resolve("target/shaft-dashboard/appium-4723.log").normalize();
        Path logParent = logFile.getParent();
        if (logParent != null) {
            Files.createDirectories(logParent);
        }
        log.accept("Starting Appium server: " + String.join(" ", cmd) + " (log: target/shaft-dashboard/appium-4723.log)");
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(repoRoot.toFile());
        pb.redirectErrorStream(true);
        pb.redirectOutput(ProcessBuilder.Redirect.appendTo(logFile.toFile()));
        pb.environment().putAll(HostEnvSupport.buildChildEnv(osFamily));
        Process proc = pb.start();
        for (int i = 0; i < 15; i++) {
            if (Boolean.TRUE.equals(systemProbe.probeAppiumStatus(appiumUrl).get("ready"))) {
                log.accept("Appium ready at http://127.0.0.1:4723");
                return 0;
            }
            if (!proc.isAlive()) {
                log.accept("Appium exited early with code " + proc.exitValue());
                return 1;
            }
            Thread.sleep(1000L);
        }
        proc.destroyForcibly();
        log.accept("Timed out waiting for Appium on 127.0.0.1:4723.");
        return 1;
    }

    static int stopAppium(Path repoRoot, String osFamily, Consumer<String> log) {
        List<String> cmd = "windows".equals(osFamily)
                ? List.of("powershell", "-NoProfile", "-Command",
                        "Get-NetTCPConnection -LocalPort 4723 -ErrorAction SilentlyContinue "
                                + "| Select-Object -ExpandProperty OwningProcess -Unique "
                                + "| ForEach-Object { Stop-Process -Id $_ -Force -ErrorAction SilentlyContinue }")
                : List.of("pkill", "-f", "appium.*4723");
        DashboardProcessStreamer.CommandResult res =
                DashboardProcessStreamer.execCapture(repoRoot, cmd, 5);
        log.accept("Stop Appium signal issued (exit=" + res.exitCode() + ").");
        return 0;
    }

    static List<String> buildStartCommand(String osFamily, String appiumBin) {
        String lower = appiumBin.toLowerCase(Locale.ROOT);
        if (lower.endsWith(".js")) {
            String node = HostEnvSupport.resolveExecutable(osFamily, "node");
            return List.of(node != null ? node : "node", appiumBin,
                    "--address", "127.0.0.1", "--port", "4723", "--relaxed-security", "--base-path", "/");
        }
        if ("windows".equals(osFamily) && (lower.endsWith(".cmd") || lower.endsWith(".bat"))) {
            return List.of("cmd", "/c", appiumBin,
                    "--address", "127.0.0.1", "--port", "4723", "--relaxed-security", "--base-path", "/");
        }
        return List.of(appiumBin,
                "--address", "127.0.0.1", "--port", "4723", "--relaxed-security", "--base-path", "/");
    }
}
