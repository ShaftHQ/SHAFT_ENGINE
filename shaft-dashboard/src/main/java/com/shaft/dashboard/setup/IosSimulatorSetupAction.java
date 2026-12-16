package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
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
        return executeForOs(repoRoot, HostEnvSupport.detectOsFamily(), request, log);
    }

    int executeForOs(Path repoRoot, String osFamily, Map<String, Object> request, Consumer<String> log) {
        String simDevice = DashboardJson.str(request, "simDevice", "").trim();
        if (!simDevice.isEmpty() && !DashboardRunValidator.SAFE_DEVICE_NAME.matcher(simDevice).matches()) {
            throw new IllegalArgumentException("Invalid simDevice identifier: " + simDevice);
        }
        if (!"macos".equals(osFamily)) {
            log.accept("Local iOS Simulators require macOS + Xcode (use Cloud iOS target on this host).");
            return 1;
        }
        if (!boot) {
            String target = simDevice.isEmpty() ? "all" : simDevice;
            return shutdownSimulator(repoRoot, target, log);
        }
        String target = resolveBootTarget(repoRoot, simDevice, DashboardJson.str(request, "simOs", "").trim());
        if (target == null) {
            log.accept("No available iPhone simulator found. Download an iOS Simulator runtime first.");
            return 1;
        }
        return bootSimulator(repoRoot, target, log);
    }

    static @Nullable String resolveBootTarget(Path repoRoot, String preferred, String simOs) {
        if (!preferred.isEmpty() && !"booted".equalsIgnoreCase(preferred)) {
            return preferred;
        }
        DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "list", "devices", "available", "--json"), 6);
        if (r.exitCode() != 0 || r.output().isBlank()) {
            return preferred.isEmpty() ? null : preferred;
        }
        Map<String, Object> parsed = DashboardJson.parseObject(r.output());
        Map<String, Object> devices = DashboardJson.asObjectMap(parsed.get("devices"));
        return pickBestIphoneSimulatorUdid(devices, simOs);
    }

    static @Nullable String pickBestIphoneSimulatorUdid(Map<String, Object> devices, String simOs) {
        String firstAvailable = null;
        for (Map.Entry<String, Object> entry : devices.entrySet()) {
            if (!simOs.isEmpty() && !entry.getKey().contains(simOs.replace('.', '-'))) {
                continue;
            }
            if (!(entry.getValue() instanceof List<?> list)) {
                continue;
            }
            String found = scanSimulatorList(list);
            if (found != null && found.startsWith("BOOTED:")) {
                return found.substring("BOOTED:".length());
            }
            if (firstAvailable == null && found != null) {
                firstAvailable = found;
            }
        }
        return firstAvailable;
    }

    private static @Nullable String scanSimulatorList(List<?> list) {
        String firstAvailable = null;
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> dev = DashboardJson.asObjectMap(m);
            if (!isAvailableIphone(dev)) {
                continue;
            }
            String udid = DashboardJson.str(dev, "udid", "");
            if ("Booted".equalsIgnoreCase(DashboardJson.str(dev, "state", ""))) {
                return "BOOTED:" + udid;
            }
            if (firstAvailable == null && !udid.isEmpty()) {
                firstAvailable = udid;
            }
        }
        return firstAvailable;
    }

    private static boolean isAvailableIphone(Map<String, Object> dev) {
        return DashboardJson.bool(dev, "isAvailable", true)
                && DashboardJson.str(dev, "name", "").toLowerCase(Locale.ROOT).contains("iphone");
    }

    static int bootSimulator(Path repoRoot, String target, Consumer<String> log) {
        DashboardProcessStreamer.CommandResult bootRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "boot", target), 20);
        if (bootRes.exitCode() != 0 && !bootRes.output().contains("Booted")) {
            log.accept("simctl boot failed: " + bootRes.output());
            return 1;
        }
        DashboardProcessStreamer.CommandResult statusRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "bootstatus", target, "-b"), 60);
        log.accept("iOS Simulator bootstatus (" + target + ") exit=" + statusRes.exitCode());
        return statusRes.exitCode() == 0 ? 0 : 1;
    }

    private static int shutdownSimulator(Path repoRoot, String target, Consumer<String> log) {
        DashboardProcessStreamer.CommandResult shutRes = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "shutdown", target), 20);
        log.accept("iOS Simulator shutdown exit=" + shutRes.exitCode());
        return shutRes.exitCode() == 0 ? 0 : 1;
    }
}
