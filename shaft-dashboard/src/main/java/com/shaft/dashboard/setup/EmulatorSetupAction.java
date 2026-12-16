package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Boots or terminates an Android Emulator using {@link AndroidAvdResolver} ({@code API <= 36}
 * compatibility and {@code target=android-0} self-heal) with resource-capped quickboot flags.
 */
final class EmulatorSetupAction implements SetupAction {

    private final boolean boot;

    EmulatorSetupAction(boolean boot) {
        this.boot = boot;
    }

    @Override
    public String actionId() {
        return boot ? "boot-emulator" : "kill-emulator";
    }

    @Override
    public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception {
        String osFamily = HostEnvSupport.detectOsFamily();
        return boot ? bootEmulator(repoRoot, osFamily, request, log) : killEmulator(repoRoot, osFamily, log);
    }

    private static int bootEmulator(
            Path repoRoot, String osFamily, Map<String, Object> request, Consumer<String> log)
            throws IOException {
        String requestedAvd = DashboardJson.str(request, "avd", "").trim();
        if (!requestedAvd.isEmpty() && !DashboardRunValidator.SAFE_TOKEN.matcher(requestedAvd).matches()) {
            throw new IllegalArgumentException("Invalid AVD name: " + requestedAvd);
        }
        String emu = HostEnvSupport.resolveExecutable(osFamily, "emulator");
        if (emu == null) {
            log.accept("Android emulator binary not found. Configure ANDROID_HOME first.");
            return 1;
        }
        String avdName = resolveAvdNameForBoot(requestedAvd, log);
        if (avdName == null) {
            return 1;
        }
        boolean headless = resolveEmulatorHeadless(request, osFamily, System.getenv());
        List<String> cmd = buildEmulatorCommand(emu, avdName, osFamily, headless);
        log.accept("Launching AVD '" + avdName + "': " + String.join(" ", cmd));
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(repoRoot.toFile());
        pb.redirectErrorStream(true);
        pb.redirectOutput(ProcessBuilder.Redirect.DISCARD);
        pb.environment().putAll(HostEnvSupport.buildChildEnv(osFamily));
        pb.start();
        return 0;
    }

    private static @Nullable String resolveAvdNameForBoot(String requestedAvd, Consumer<String> log)
            throws IOException {
        Path avdHome = AndroidAvdResolver.resolveAvdHome(
                System.getenv(), System.getProperty("user.home", ""));
        AndroidAvdResolver.AvdCandidate candidate = AndroidAvdResolver.selectBestCompatibleAvd(
                avdHome, requestedAvd.isEmpty() ? null : requestedAvd);
        if (candidate == null && requestedAvd.isEmpty()) {
            log.accept("No API <= 36 compatible AVD found in " + avdHome);
            return null;
        }
        if (candidate != null && candidate.healedTarget()) {
            log.accept("Self-healed target=android-0 in " + candidate.iniFile().getFileName());
        }
        return candidate != null ? candidate.name() : requestedAvd;
    }

    private static int killEmulator(Path repoRoot, String osFamily, Consumer<String> log) {
        String adb = HostEnvSupport.resolveExecutable(osFamily, "adb");
        if (adb == null) {
            log.accept("adb not found on PATH.");
            return 1;
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(adb, "emu", "kill"), 10);
        log.accept("Issued `adb emu kill` (exit=" + r.exitCode() + ").");
        return r.exitCode() == 0 ? 0 : 1;
    }

    static boolean resolveEmulatorHeadless(
            Map<String, Object> request, String osFamily, Map<String, String> env) {
        if (request.containsKey("headless") && request.get("headless") != null) {
            boolean explicit = DashboardJson.bool(request, "headless", false);
            if (!explicit && "linux".equals(osFamily) && noLinuxDisplay(env)) {
                return true;
            }
            return explicit;
        }
        if ("linux".equals(osFamily) && noLinuxDisplay(env)) {
            return true;
        }
        return "true".equalsIgnoreCase(env.get("CI"));
    }

    private static boolean noLinuxDisplay(Map<String, String> env) {
        String d = env.get("DISPLAY");
        String w = env.get("WAYLAND_DISPLAY");
        return (d == null || d.isBlank()) && (w == null || w.isBlank());
    }

    static List<String> buildEmulatorCommand(
            String emulatorBin, String avdName, String osFamily, boolean headless) {
        List<String> cmd = new ArrayList<>();
        cmd.add(emulatorBin);
        cmd.add("-avd");
        cmd.add(avdName);
        cmd.add("-no-audio");
        cmd.add("-no-boot-anim");
        cmd.add("-gpu");
        cmd.add("macos".equals(osFamily) ? "auto" : "swiftshader_indirect");
        if (headless) {
            cmd.add("-no-window");
        }
        return cmd;
    }
}
