package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Probes local mobile toolchains (Android SDK/ADB, macOS Xcode/iOS Simulators, and Appium)
 * with stack-aware applicability so pure Web/API repos hide mobile clutter by default.
 */
final class MobileToolchainProbe implements ProbePlugin {

    @Override
    public String id() {
        return "mobile-toolchain";
    }

    @Override
    public boolean isApplicable(Path repoRoot, Set<String> detectedStacks) {
        return detectedStacks.contains("android")
                || detectedStacks.contains("ios")
                || detectedStacks.contains("mobile");
    }

    @Override
    public List<Map<String, Object>> probe(Path repoRoot, String osFamily, boolean fast) {
        return probeWithApplicability(repoRoot, osFamily, fast, false, false);
    }

    List<Map<String, Object>> probeWithStacks(
            Path repoRoot, String osFamily, boolean fast, Set<String> stacks) {
        boolean androidApp = stacks.contains("android") || stacks.contains("mobile");
        boolean iosApp = stacks.contains("ios") || stacks.contains("mobile");
        return probeWithApplicability(repoRoot, osFamily, fast, androidApp, iosApp);
    }

    private List<Map<String, Object>> probeWithApplicability(
            Path repoRoot, String osFamily, boolean fast, boolean androidApp, boolean iosApp) {
        boolean anyMobile = androidApp || iosApp;
        return List.of(
                checkAndroidSdk(osFamily, androidApp),
                checkIosXcode(repoRoot, osFamily, fast, iosApp),
                checkAppium(repoRoot, osFamily, fast, anyMobile));
    }

    private static Map<String, Object> checkAndroidSdk(String osFamily, boolean applicable) {
        Path sdk = HostEnvSupport.resolveAndroidSdk(osFamily);
        String adb = HostEnvSupport.resolveExecutable(osFamily, "adb");
        boolean hasAdb = adb != null || (sdk != null && Files.isRegularFile(
                sdk.resolve("platform-tools").resolve("windows".equals(osFamily) ? "adb.exe" : "adb")));
        if (sdk != null && hasAdb) {
            return ProbeSupport.checkItem("android", "Android SDK & ADB", applicable, "ok",
                    "SDK: " + sdk, "");
        }
        String status = applicable ? "warn" : "info";
        return ProbeSupport.checkItem("android", "Android SDK & ADB", applicable, status,
                "Android SDK / ADB not detected (only needed for local Android tests)",
                "Set ANDROID_HOME and add platform-tools/emulator to PATH or use Cloud target.");
    }

    private static Map<String, Object> checkIosXcode(
            Path repoRoot, String osFamily, boolean fast, boolean applicable) {
        if (!"macos".equals(osFamily)) {
            return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", false, "info",
                    "Local iOS Simulator requires macOS + Xcode (Cloud iOS remains available)", "");
        }
        if (fast) {
            String devDir = System.getenv("DEVELOPER_DIR");
            Path fsRoot = repoRoot.toAbsolutePath().getRoot();
            boolean hasXcode = (devDir != null && !devDir.isBlank() && Files.isDirectory(Paths.get(devDir)))
                    || (fsRoot != null && Files.isDirectory(fsRoot.resolve("Applications").resolve("Xcode.app")));
            return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable,
                    hasXcode ? "ok" : (applicable ? "warn" : "info"),
                    hasXcode ? "Xcode app present" : "Xcode check deferred", "");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of("xcode-select", "-p"), 4);
        boolean ok = r.exitCode() == 0 && !r.output().contains("CommandLineTools");
        return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable,
                ok ? "ok" : (applicable ? "warn" : "info"),
                ok ? "Active developer dir: " + r.output().trim() : "Full Xcode not selected",
                ok ? "" : "Run: sudo xcode-select -s /Applications/Xcode.app/Contents/Developer");
    }

    private static Map<String, Object> checkAppium(
            Path repoRoot, String osFamily, boolean fast, boolean applicable) {
        String appium = HostEnvSupport.resolveExecutable(osFamily, "appium");
        if (appium == null) {
            return ProbeSupport.checkItem("appium", "Appium Server", applicable,
                    applicable ? "warn" : "info",
                    "Appium CLI not found (only needed for local mobile execution)",
                    "Install with: npm install -g appium");
        }
        if (fast) {
            return ProbeSupport.checkItem("appium", "Appium Server", applicable, "ok",
                    "Installed: " + appium, "");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(appium, "-v"), 5);
        return ProbeSupport.checkItem("appium", "Appium Server", applicable,
                r.exitCode() == 0 ? "ok" : "warn",
                r.exitCode() == 0 ? "Appium " + r.output().trim() : "Appium probe exited " + r.exitCode(), "");
    }
}
