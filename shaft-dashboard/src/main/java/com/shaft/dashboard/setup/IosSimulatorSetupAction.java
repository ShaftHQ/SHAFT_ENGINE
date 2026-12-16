package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * macOS {@code xcrun simctl} iOS Simulator boot/shutdown and readiness verification action.
 */
final class IosSimulatorSetupAction implements SetupAction {

    private final boolean boot;

    IosSimulatorSetupAction(boolean boot) {
        this.boot = boot;
    }

    @Override
    public String actionId() {
        return boot ? "boot-simulator" : "shutdown-simulator";
    }

    @Override
    public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) {
        String simDevice = DashboardJson.str(request, "simDevice", "booted").trim();
        if (!simDevice.isEmpty() && !DashboardRunValidator.SAFE_TOKEN.matcher(simDevice).matches()) {
            throw new IllegalArgumentException("Invalid simDevice identifier: " + simDevice);
        }
        if (!"macos".equals(HostEnvSupport.detectOsFamily())) {
            log.accept("Local iOS Simulators require macOS + Xcode (use Cloud iOS target on this host).");
            return 1;
        }
        String target = simDevice.isEmpty() ? "booted" : simDevice;
        return boot ? bootSimulator(repoRoot, target, log) : shutdownSimulator(repoRoot, target, log);
    }

    private static int bootSimulator(Path repoRoot, String target, Consumer<String> log) {
        DashboardProcessStreamer.CommandResult bootRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "boot", target), 20);
        if (bootRes.exitCode() != 0 && !bootRes.output().contains("Booted")) {
            log.accept("simctl boot failed: " + bootRes.output());
            return 1;
        }
        DashboardProcessStreamer.CommandResult statusRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "bootstatus", target, "-b"), 60);
        log.accept("iOS Simulator bootstatus exit=" + statusRes.exitCode());
        return statusRes.exitCode() == 0 ? 0 : 1;
    }

    private static int shutdownSimulator(Path repoRoot, String target, Consumer<String> log) {
        DashboardProcessStreamer.CommandResult shutRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "shutdown", target), 20);
        log.accept("iOS Simulator shutdown exit=" + shutRes.exitCode());
        return shutRes.exitCode() == 0 ? 0 : 1;
    }
}
