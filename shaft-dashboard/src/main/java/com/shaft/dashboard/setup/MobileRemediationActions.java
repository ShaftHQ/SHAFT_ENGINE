package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Built-in cross-OS mobile remediation {@link SetupAction}s covering Appium installation,
 * Appium driver provisioning, {@code API <= 36} AVD creation &amp; {@code config.ini} tuning,
 * macOS Xcode first-launch / iOS runtime download, and ADB device reset.
 */
final class MobileRemediationActions {

    private static final String DEFAULT_AVD_NAME = "SHAFT_Pixel_API_36";

    private MobileRemediationActions() {
        throw new IllegalStateException("Utility class");
    }

    static List<SetupAction> createAll() {
        return List.of(
                action("install-appium", MobileRemediationActions::installAppium),
                action("install-appium-drivers", MobileRemediationActions::installAppiumDrivers),
                action("create-default-avd", MobileRemediationActions::createDefaultAvd),
                action("xcode-first-launch", MobileRemediationActions::xcodeFirstLaunch),
                action("download-ios-runtime", MobileRemediationActions::downloadIosRuntime),
                action("device-reset", MobileRemediationActions::deviceReset));
    }

    private static SetupAction action(String id, SetupBody body) {
        return new SetupAction() {
            @Override
            public String actionId() {
                return id;
            }

            @Override
            public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception {
                return body.run(repoRoot, request, log);
            }
        };
    }

    @FunctionalInterface
    private interface SetupBody {
        int run(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception;
    }

    private static int installAppium(Path repoRoot, Map<String, Object> req, Consumer<String> log) {
        String os = HostEnvSupport.detectOsFamily();
        return installAppiumWith(repoRoot, os, HostEnvSupport.resolveExecutable(os, "npm"), log);
    }

    static int installAppiumWith(
            Path repoRoot, String os, @org.jspecify.annotations.Nullable String npm, Consumer<String> log) {
        if (npm == null) {
            log.accept("npm executable not found on PATH. Install Node.js 20+ LTS first.");
            return 1;
        }
        List<String> cmd = "windows".equals(os)
                ? List.of("cmd", "/c", npm, "install", "-g", "appium")
                : List.of(npm, "install", "-g", "appium");
        log.accept("Installing Appium CLI globally...");
        DashboardProcessStreamer.CommandResult res = DashboardProcessStreamer.execCapture(repoRoot, cmd, 180);
        log.accept(res.output());
        return res.exitCode() == 0 ? 0 : 1;
    }

    private static int installAppiumDrivers(Path repoRoot, Map<String, Object> req, Consumer<String> log) {
        String os = HostEnvSupport.detectOsFamily();
        return installAppiumDriversWith(repoRoot, os, HostEnvSupport.resolveExecutable(os, "appium"), log);
    }

    static int installAppiumDriversWith(
            Path repoRoot, String os, @org.jspecify.annotations.Nullable String appium, Consumer<String> log) {
        if (appium == null) {
            log.accept("Appium executable not found. Run install-appium first.");
            return 1;
        }
        int rc1 = installSingleDriver(repoRoot, os, appium, "uiautomator2", log);
        int rc2 = "macos".equals(os) ? installSingleDriver(repoRoot, os, appium, "xcuitest", log) : 0;
        return (rc1 == 0 && rc2 == 0) ? 0 : 1;
    }

    private static int installSingleDriver(
            Path repoRoot, String os, String appium, String driver, Consumer<String> log) {
        List<String> cmd = "windows".equals(os)
                ? List.of("cmd", "/c", appium, "driver", "install", driver)
                : List.of(appium, "driver", "install", driver);
        log.accept("Installing Appium driver: " + driver);
        DashboardProcessStreamer.CommandResult res = DashboardProcessStreamer.execCapture(repoRoot, cmd, 120);
        log.accept(res.output());
        return (res.exitCode() == 0 || res.output().contains("already installed")) ? 0 : 1;
    }

    private static int createDefaultAvd(Path repoRoot, Map<String, Object> req, Consumer<String> log)
            throws IOException {
        String os = HostEnvSupport.detectOsFamily();
        Path avdHome = AndroidAvdResolver.resolveAvdHome(System.getenv(), System.getProperty("user.home", ""));
        return createDefaultAvdWith(
                repoRoot,
                HostEnvSupport.resolveExecutable(os, "sdkmanager"),
                HostEnvSupport.resolveExecutable(os, "avdmanager"),
                avdHome,
                req,
                log);
    }

    static int createDefaultAvdWith(
            Path repoRoot,
            @org.jspecify.annotations.Nullable String sdkMgr,
            @org.jspecify.annotations.Nullable String avdMgr,
            Path avdHome,
            Map<String, Object> req,
            Consumer<String> log) throws IOException {
        String arch = "arm64".equals(HostEnvSupport.detectArch()) ? "arm64-v8a" : "x86_64";
        String sysImg = "system-images;android-35;google_apis;" + arch;
        String avdName = DashboardJson.str(req, "avdName", DEFAULT_AVD_NAME).trim();
        if (avdName.isEmpty()) {
            avdName = DEFAULT_AVD_NAME;
        }
        if (sdkMgr == null || avdMgr == null) {
            log.accept("Android sdkmanager/avdmanager not found. Configure Android SDK cmdline-tools first.");
            return 1;
        }
        DashboardProcessStreamer.CommandResult inst = DashboardProcessStreamer.execCapture(
                repoRoot, List.of(sdkMgr, sysImg), 300);
        log.accept("sdkmanager system-image exit=" + inst.exitCode());
        DashboardProcessStreamer.CommandResult create = DashboardProcessStreamer.execCapture(
                repoRoot, List.of(avdMgr, "create", "avd", "-f", "-n", avdName, "-k", sysImg, "-d", "pixel_7"), 60);
        log.accept("avdmanager create exit=" + create.exitCode());
        tuneAvdConfigIni(avdHome, avdName, log);
        AndroidAvdResolver.selectBestCompatibleAvd(avdHome, avdName);
        return create.exitCode() == 0 ? 0 : 1;
    }

    static void tuneAvdConfigIni(Path avdHome, String avdName, Consumer<String> log) throws IOException {
        Path cfgIni = avdHome.resolve(avdName + ".avd").resolve("config.ini");
        if (!Files.isRegularFile(cfgIni) || Files.isSymbolicLink(cfgIni)) {
            return;
        }
        String text = Files.readString(cfgIni, StandardCharsets.UTF_8);
        String updated = upsertIniKey(text, "hw.keyboard", "yes");
        updated = upsertIniKey(updated, "hw.ramSize", "3072");
        updated = upsertIniKey(updated, "disk.dataPartition.size", "6144M");
        if (!updated.equals(text)) {
            Files.writeString(cfgIni, updated, StandardCharsets.UTF_8);
            log.accept("Tuned AVD config.ini (keyboard=yes, ramSize=3072, dataPartition=6144M) for " + avdName);
        }
    }

    private static String upsertIniKey(String ini, String key, String val) {
        String regex = "(?m)^" + key.replace(".", "\\.") + "=.*$";
        if (ini.matches("(?s).*" + regex + ".*")) {
            return ini.replaceAll(regex, key + "=" + val);
        }
        return ini.endsWith("\n") ? (ini + key + "=" + val + "\n") : (ini + "\n" + key + "=" + val + "\n");
    }

    private static int xcodeFirstLaunch(Path repoRoot, Map<String, Object> req, Consumer<String> log) {
        return xcodeFirstLaunchWith(repoRoot, HostEnvSupport.detectOsFamily(), log);
    }

    static int xcodeFirstLaunchWith(Path repoRoot, String os, Consumer<String> log) {
        if (!"macos".equals(os)) {
            log.accept("Xcode first-launch is macOS-only.");
            return 1;
        }
        DashboardProcessStreamer.CommandResult res = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcodebuild", "-runFirstLaunch"), 120);
        log.accept(res.output());
        return res.exitCode() == 0 ? 0 : 1;
    }

    private static int downloadIosRuntime(Path repoRoot, Map<String, Object> req, Consumer<String> log) {
        return downloadIosRuntimeWith(repoRoot, HostEnvSupport.detectOsFamily(), log);
    }

    static int downloadIosRuntimeWith(Path repoRoot, String os, Consumer<String> log) {
        if (!"macos".equals(os)) {
            log.accept("iOS Simulator runtime download is macOS-only.");
            return 1;
        }
        DashboardProcessStreamer.CommandResult res = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcodebuild", "-downloadPlatform", "iOS"), 600);
        log.accept(res.output());
        return res.exitCode() == 0 ? 0 : 1;
    }

    private static int deviceReset(Path repoRoot, Map<String, Object> req, Consumer<String> log) {
        return deviceResetWith(
                repoRoot, HostEnvSupport.resolveExecutable(HostEnvSupport.detectOsFamily(), "adb"), log);
    }

    static int deviceResetWith(
            Path repoRoot, @org.jspecify.annotations.Nullable String adb, Consumer<String> log) {
        if (adb == null) {
            log.accept("adb not found on PATH.");
            return 1;
        }
        DashboardProcessStreamer.execCapture(repoRoot, List.of(adb, "shell", "settings", "put", "global", "http_proxy", ":0"), 5);
        DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(
                repoRoot, List.of(adb, "shell", "locksettings", "clear"), 5);
        log.accept("ADB device reset completed (locksettings exit=" + r.exitCode() + ").");
        return 0;
    }
}
