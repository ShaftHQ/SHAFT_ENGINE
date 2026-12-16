package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * Probes local mobile toolchains (Android SDK/ADB/Emulator, macOS Xcode/iOS Simulators, and Appium + drivers)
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

    static Map<String, Object> checkAndroidSdk(String osFamily, boolean applicable) {
        Path sdk = HostEnvSupport.resolveAndroidSdk(osFamily);
        boolean hasAdb = hasSdkTool(osFamily, sdk, "adb", "platform-tools");
        boolean hasEmu = hasSdkTool(osFamily, sdk, "emulator", "emulator");
        if (sdk != null && hasAdb && hasEmu) {
            return ProbeSupport.checkItem("android", "Android SDK, ADB & Emulator", applicable, "ok",
                    "SDK: " + sdk, "");
        }
        String detail = androidMissingDetail(sdk, hasAdb);
        return ProbeSupport.checkItem("android", "Android SDK, ADB & Emulator", applicable,
                applicable ? "warn" : "info", detail,
                "Set ANDROID_HOME and install platform-tools + emulator, or run Create Default AVD.",
                applicable ? "create-default-avd" : null,
                applicable ? "Create / Repair AVD" : null,
                null);
    }

    private static boolean hasSdkTool(String osFamily, @Nullable Path sdk, String tool, String subdir) {
        if (HostEnvSupport.resolveExecutable(osFamily, tool) != null) {
            return true;
        }
        if (sdk == null) {
            return false;
        }
        String binName = "windows".equals(osFamily) ? (tool + ".exe") : tool;
        return Files.isRegularFile(sdk.resolve(subdir).resolve(binName));
    }

    private static String androidMissingDetail(@Nullable Path sdk, boolean hasAdb) {
        if (sdk == null) {
            return "Android SDK not detected (only needed for local Android tests)";
        }
        return "SDK at " + sdk + " missing " + (!hasAdb ? "adb" : "emulator");
    }

    static Map<String, Object> checkIosXcode(
            Path repoRoot, String osFamily, boolean fast, boolean applicable) {
        if (!"macos".equals(osFamily)) {
            return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", false, "info",
                    "Local iOS Simulator requires macOS + Xcode (Cloud iOS remains available)", "");
        }
        return fast ? checkIosXcodeFast(repoRoot, applicable) : checkIosXcodeFull(repoRoot, applicable);
    }

    private static Map<String, Object> checkIosXcodeFast(Path repoRoot, boolean applicable) {
        boolean hasXcode = hasXcodeInstallation(repoRoot);
        String status = hasXcode ? "ok" : iosSeverity(applicable);
        String detail = hasXcode ? "Xcode app present" : "Xcode check deferred";
        return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable, status, detail, "");
    }

    private static boolean hasXcodeInstallation(Path repoRoot) {
        String devDir = System.getenv("DEVELOPER_DIR");
        if (devDir != null && !devDir.isBlank() && Files.isDirectory(Paths.get(devDir))) {
            return true;
        }
        Path fsRoot = repoRoot.toAbsolutePath().getRoot();
        return fsRoot != null && Files.isDirectory(fsRoot.resolve("Applications").resolve("Xcode.app"));
    }

    private static Map<String, Object> checkIosXcodeFull(Path repoRoot, boolean applicable) {
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of("xcode-select", "-p"), 4);
        boolean ok = r.exitCode() == 0 && !r.output().contains("CommandLineTools");
        if (!ok) {
            return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable,
                    iosSeverity(applicable),
                    "Full Xcode not selected",
                    "Run: sudo xcode-select -s /Applications/Xcode.app/Contents/Developer",
                    null, null, "sudo xcode-select -s /Applications/Xcode.app/Contents/Developer");
        }
        DashboardProcessStreamer.CommandResult fl =
                DashboardProcessStreamer.execCapture(repoRoot, List.of("xcodebuild", "-checkFirstLaunchStatus"), 5);
        if (fl.exitCode() != 0) {
            return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable,
                    iosSeverity(applicable),
                    "Xcode first-launch components need approval",
                    "Click Fix or run `xcodebuild -runFirstLaunch`.",
                    "xcode-first-launch", "Run Xcode First Launch", "xcodebuild -runFirstLaunch");
        }
        return ProbeSupport.checkItem("ios", "Xcode & iOS Simulators", applicable, "ok",
                "Active developer dir: " + r.output().trim(), "");
    }

    private static String iosSeverity(boolean applicable) {
        return applicable ? "warn" : "info";
    }

    static Map<String, Object> checkAppium(
            Path repoRoot, String osFamily, boolean fast, boolean applicable) {
        String appium = resolveAppiumExecutable(osFamily);
        if (appium == null) {
            return ProbeSupport.checkItem("appium", "Appium Server & Drivers", applicable,
                    applicable ? "warn" : "info",
                    "Appium CLI not found (only needed for local mobile execution)",
                    "Install with: npm install -g appium",
                    applicable ? "install-appium" : null,
                    applicable ? "Install Appium" : null,
                    "npm install -g appium");
        }
        if (fast) {
            return ProbeSupport.checkItem("appium", "Appium Server & Drivers", applicable, "ok",
                    "Installed: " + appium, "");
        }
        DashboardProcessStreamer.CommandResult ver =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(appium, "-v"), 5);
        if (ver.exitCode() != 0) {
            return ProbeSupport.checkItem("appium", "Appium Server & Drivers", applicable, "warn",
                    "Appium probe exited " + ver.exitCode(), "", "install-appium", "Reinstall Appium", null);
        }
        return checkAppiumDrivers(repoRoot, osFamily, appium, ver.output().trim(), applicable);
    }

    static Map<String, Object> checkAppiumDrivers(
            Path repoRoot, String osFamily, String appium, String version, boolean applicable) {
        DashboardProcessStreamer.CommandResult drv = DashboardProcessStreamer.execCapture(
                repoRoot, List.of(appium, "driver", "list", "--installed", "--json"), 8);
        String lower = drv.output().toLowerCase(Locale.ROOT);
        boolean hasUi2 = lower.contains("uiautomator2");
        boolean hasXcui = !"macos".equals(osFamily) || lower.contains("xcuitest");
        if (drv.exitCode() == 0 && (!hasUi2 || !hasXcui)) {
            String missing = !hasUi2 && !hasXcui ? "uiautomator2, xcuitest" : (!hasUi2 ? "uiautomator2" : "xcuitest");
            return ProbeSupport.checkItem("appium", "Appium Server & Drivers", applicable,
                    applicable ? "warn" : "info",
                    "Appium " + version + " missing driver(s): " + missing,
                    "Click Fix to install required Appium drivers.",
                    applicable ? "install-appium-drivers" : null,
                    applicable ? "Install Drivers" : null,
                    "appium driver install uiautomator2");
        }
        return ProbeSupport.checkItem("appium", "Appium Server & Drivers", applicable, "ok",
                "Appium " + version + " (drivers ready)", "");
    }

    static @Nullable String resolveAppiumExecutable(String osFamily) {
        String onPath = HostEnvSupport.resolveExecutable(osFamily, "appium");
        if (onPath != null) {
            return onPath;
        }
        return resolveAppiumFromRoots(
                osFamily, System.getProperty("user.home", ""), System.getenv("LOCALAPPDATA"));
    }

    static @Nullable String resolveAppiumFromRoots(
            String osFamily, String home, @Nullable String localAppData) {
        List<Path> toolRoots = new ArrayList<>();
        if (!home.isBlank()) {
            toolRoots.add(Paths.get(home, ".local", "share", "shafthq", "shaft", "tools", "appium"));
            toolRoots.add(Paths.get(home, ".local", "share", "shafthq", "shaft-mcp", "tools", "appium"));
        }
        if (localAppData != null && !localAppData.isBlank()) {
            toolRoots.add(Paths.get(localAppData, "ShaftHQ", "SHAFT", "tools", "appium"));
        }
        String binName = "windows".equals(osFamily) ? "appium.cmd" : "appium";
        for (Path root : toolRoots) {
            for (Path verDir : HostEnvSupport.listSubdirsSortedBySemverDesc(root)) {
                Path candidate = verDir.resolve("node_modules").resolve(".bin").resolve(binName);
                if (Files.isRegularFile(candidate)) {
                    return candidate.toString();
                }
            }
        }
        return null;
    }
}
