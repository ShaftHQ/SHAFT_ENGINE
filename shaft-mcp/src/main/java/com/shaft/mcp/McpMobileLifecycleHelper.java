package com.shaft.mcp;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Pure command builder and process-backed runner for Android Emulator/ADB and iOS Simulator/simctl
 * lifecycle actions exposed by {@link MobileService}. Kept modular for direct unit testing.
 */
final class McpMobileLifecycleHelper {
    private final McpProcessRunner processRunner;
    private final Path workingDirectory;

    McpMobileLifecycleHelper(McpProcessRunner processRunner, Path workingDirectory) {
        this.processRunner = processRunner;
        this.workingDirectory = workingDirectory;
    }

    static List<String> androidStartCommand(String avdName, boolean headless) {
        List<String> cmd = new ArrayList<>();
        cmd.add(resolveAndroidBinary("emulator"));
        cmd.add("-avd");
        cmd.add(avdName);
        if (headless) {
            cmd.add("-no-window");
            cmd.add("-no-audio");
            cmd.add("-gpu");
            cmd.add("swiftshader_indirect");
        }
        return List.copyOf(cmd);
    }

    static List<String> iosStartCommand(String udid, boolean headless) {
        if (headless) {
            return List.of("xcrun", "simctl", "boot", udid);
        }
        return List.of("open", "-a", "Simulator", "--args", "-CurrentDeviceUDID", udid);
    }

    static String resolveAndroidBinary(String name) {
        String sdkRoot = System.getenv("ANDROID_HOME");
        if (sdkRoot == null || sdkRoot.isBlank()) {
            sdkRoot = System.getenv("ANDROID_SDK_ROOT");
        }
        String exe = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win")
                ? name + ".exe"
                : name;
        if (sdkRoot != null && !sdkRoot.isBlank()) {
            Path root = Path.of(sdkRoot);
            for (String sub : List.of("emulator", "platform-tools", "cmdline-tools/latest/bin")) {
                Path candidate = root.resolve(sub).resolve(exe);
                if (Files.isRegularFile(candidate)) {
                    return candidate.toString();
                }
            }
        }
        return name;
    }

    Map<String, Object> listEmulators() {
        List<String> diagnostics = new ArrayList<>();
        List<String> androidAvds = collectAndroidAvds(diagnostics);
        List<String> runningAndroid = collectRunningAndroidDevices();
        List<String> iosSimulators = collectIosSimulators();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("androidAvds", androidAvds);
        out.put("runningAndroidDevices", runningAndroid);
        out.put("iosSimulators", iosSimulators);
        out.put("memoryWarnings", McpEmulatorMemoryProbe.currentWarnings());
        out.put("diagnostics", diagnostics);
        return out;
    }

    private List<String> collectAndroidAvds(List<String> diagnostics) {
        List<String> avds = new ArrayList<>();
        McpProcessRunner.ProcessResult res = runSafe(List.of(resolveAndroidBinary("emulator"), "-list-avds"), Duration.ofSeconds(10));
        if (res.exitCode() == 0 && !res.stdout().isBlank()) {
            res.stdout().lines().filter(l -> !l.isBlank()).map(String::trim).forEach(avds::add);
        } else if (!res.stderr().isBlank()) {
            diagnostics.add("emulator -list-avds: " + firstLine(res.stderr()));
        }
        return avds;
    }

    private List<String> collectRunningAndroidDevices() {
        List<String> devices = new ArrayList<>();
        McpProcessRunner.ProcessResult res = runSafe(List.of(resolveAndroidBinary("adb"), "devices", "-l"), Duration.ofSeconds(10));
        if (res.exitCode() == 0 && !res.stdout().isBlank()) {
            res.stdout().lines().map(String::trim)
                    .filter(trimmed -> !trimmed.isEmpty() && !trimmed.startsWith("List of devices"))
                    .forEach(devices::add);
        }
        return devices;
    }

    private List<String> collectIosSimulators() {
        List<String> simulators = new ArrayList<>();
        if (!System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("mac")) {
            return simulators;
        }
        McpProcessRunner.ProcessResult res = runSafe(List.of("xcrun", "simctl", "list", "devices", "available"), Duration.ofSeconds(10));
        if (res.exitCode() == 0 && !res.stdout().isBlank()) {
            res.stdout().lines().map(String::trim)
                    .filter(trimmed -> trimmed.contains("(") && trimmed.contains("-"))
                    .forEach(simulators::add);
        }
        return simulators;
    }

    Map<String, Object> startEmulator(String platform, String target, boolean headless) {
        String resolvedPlatform = normalizePlatform(platform);
        String name = requireNonBlank(target, "target");
        List<String> memoryWarnings = "Android".equals(resolvedPlatform)
                ? McpEmulatorMemoryProbe.currentWarnings()
                : List.of();
        List<String> command = "Android".equals(resolvedPlatform)
                ? androidStartCommand(name, headless)
                : iosStartCommand(name, headless);

        if ("Android".equals(resolvedPlatform)) {
            try {
                Process process = processRunner.start(command, workingDirectory, Map.of());
                return Map.of(
                        "platform", resolvedPlatform,
                        "target", name,
                        "executionMode", headless ? ExecutionMode.HEADLESS.name() : ExecutionMode.HEADED.name(),
                        "pid", process.pid(),
                        "command", command,
                        "memoryWarnings", memoryWarnings);
            } catch (RuntimeException ex) {
                return Map.of(
                        "platform", resolvedPlatform,
                        "target", name,
                        "started", false,
                        "command", command,
                        "error", ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage(),
                        "memoryWarnings", memoryWarnings);
            }
        }
        McpProcessRunner.ProcessResult res = runSafe(command, Duration.ofSeconds(30));
        return Map.of(
                "platform", resolvedPlatform,
                "target", name,
                "executionMode", headless ? ExecutionMode.HEADLESS.name() : ExecutionMode.HEADED.name(),
                "started", res.exitCode() == 0,
                "exitCode", res.exitCode(),
                "stdout", res.stdout(),
                "stderr", res.stderr(),
                "command", command);
    }

    Map<String, Object> stopEmulator(String platform, String target) {
        String resolvedPlatform = normalizePlatform(platform);
        String name = requireNonBlank(target, "target");
        List<String> command = "Android".equals(resolvedPlatform)
                ? List.of(resolveAndroidBinary("adb"), "-s", name, "emu", "kill")
                : List.of("xcrun", "simctl", "shutdown", name);
        McpProcessRunner.ProcessResult res = runSafe(command, Duration.ofSeconds(15));
        return resultMap(resolvedPlatform, "stop", command, res);
    }

    Map<String, Object> installApp(String platform, String target, String appPath) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "install", "-r", appPath)
                : List.of("xcrun", "simctl", "install", textOrDefault(target, "booted"), appPath);
        return resultMap(resolvedPlatform, "install", cmd, runSafe(cmd, Duration.ofSeconds(60)));
    }

    Map<String, Object> uninstallApp(String platform, String target, String appId) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "uninstall", appId)
                : List.of("xcrun", "simctl", "uninstall", textOrDefault(target, "booted"), appId);
        return resultMap(resolvedPlatform, "uninstall", cmd, runSafe(cmd, Duration.ofSeconds(30)));
    }

    Map<String, Object> resetApp(String platform, String target, String appId) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "shell", "pm", "clear", appId)
                : List.of("xcrun", "simctl", "terminate", textOrDefault(target, "booted"), appId);
        return resultMap(resolvedPlatform, "reset", cmd, runSafe(cmd, Duration.ofSeconds(20)));
    }

    Map<String, Object> openDeepLink(String platform, String target, String url, String appId) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = new ArrayList<>();
        if ("Android".equals(resolvedPlatform)) {
            cmd.addAll(targetedAdb(target, "shell", "am", "start", "-a", "android.intent.action.VIEW", "-d", url));
            if (appId != null && !appId.isBlank()) {
                cmd.add(appId.trim());
            }
        } else {
            cmd.addAll(List.of("xcrun", "simctl", "openurl", textOrDefault(target, "booted"), url));
        }
        return resultMap(resolvedPlatform, "deepLink", cmd, runSafe(cmd, Duration.ofSeconds(15)));
    }

    Map<String, Object> setGeolocation(String platform, String target, double latitude, double longitude) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "emu", "geo", "fix", Double.toString(longitude), Double.toString(latitude))
                : List.of("xcrun", "simctl", "location", textOrDefault(target, "booted"),
                "set", latitude + "," + longitude);
        return resultMap(resolvedPlatform, "geolocation", cmd, runSafe(cmd, Duration.ofSeconds(15)));
    }

    Map<String, Object> setPermissions(String platform, String target, String appId, String permission, boolean grant) {
        String resolvedPlatform = normalizePlatform(platform);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "shell", "pm", grant ? "grant" : "revoke", appId, permission)
                : List.of("xcrun", "simctl", "privacy", textOrDefault(target, "booted"),
                grant ? "grant" : "revoke", permission, appId);
        return resultMap(resolvedPlatform, "permissions", cmd, runSafe(cmd, Duration.ofSeconds(15)));
    }

    Map<String, Object> biometricMatch(String platform, String target, boolean match, String fingerId) {
        String resolvedPlatform = normalizePlatform(platform);
        String finger = textOrDefault(fingerId, "1");
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "emu", "finger", "touch", match ? finger : "0")
                : List.of("xcrun", "simctl", "spawn", textOrDefault(target, "booted"),
                "notifyutil", "-s", "com.apple.BiometricKit.enrollmentChanged", match ? "1" : "0");
        return resultMap(resolvedPlatform, "biometric", cmd, runSafe(cmd, Duration.ofSeconds(15)));
    }

    Map<String, Object> logStream(String platform, String target, int lines) {
        String resolvedPlatform = normalizePlatform(platform);
        int maxLines = Math.max(10, Math.min(lines <= 0 ? 100 : lines, 500));
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, "logcat", "-d", "-t", Integer.toString(maxLines))
                : List.of("xcrun", "simctl", "spawn", textOrDefault(target, "booted"),
                "log", "show", "--last", "1m", "--style", "compact");
        return resultMap(resolvedPlatform, "logStream", cmd, runSafe(cmd, Duration.ofSeconds(15)));
    }

    Map<String, Object> filePushPull(String platform, String target, String direction, String localPath, String remotePath) {
        String resolvedPlatform = normalizePlatform(platform);
        boolean isPush = !"pull".equalsIgnoreCase(direction);
        List<String> cmd = "Android".equals(resolvedPlatform)
                ? targetedAdb(target, isPush ? "push" : "pull", isPush ? localPath : remotePath, isPush ? remotePath : localPath)
                : (isPush
                ? List.of("xcrun", "simctl", "addmedia", textOrDefault(target, "booted"), localPath)
                : List.of("xcrun", "simctl", "get_app_container", textOrDefault(target, "booted"), remotePath));
        return resultMap(resolvedPlatform, isPush ? "push" : "pull", cmd, runSafe(cmd, Duration.ofSeconds(30)));
    }

    private McpProcessRunner.ProcessResult runSafe(List<String> command, Duration timeout) {
        try {
            return processRunner.run(command, workingDirectory, Map.of(), timeout);
        } catch (RuntimeException ex) {
            return new McpProcessRunner.ProcessResult(-1, "", ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage(), false);
        }
    }

    private static List<String> targetedAdb(String target, String... args) {
        List<String> cmd = new ArrayList<>();
        cmd.add(resolveAndroidBinary("adb"));
        if (target != null && !target.isBlank()) {
            cmd.add("-s");
            cmd.add(target.trim());
        }
        cmd.addAll(List.of(args));
        return List.copyOf(cmd);
    }

    private static Map<String, Object> resultMap(
            String platform, String action, List<String> cmd, McpProcessRunner.ProcessResult res) {
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("platform", platform);
        out.put("action", action);
        out.put("successful", res.exitCode() == 0);
        out.put("exitCode", res.exitCode());
        out.put("command", cmd);
        out.put("stdout", res.stdout());
        out.put("stderr", res.stderr());
        return out;
    }

    private static String normalizePlatform(String platform) {
        String normalized = platform == null ? "android" : platform.trim().toLowerCase(Locale.ROOT);
        return switch (normalized) {
            case "android", "" -> "Android";
            case "ios" -> "iOS";
            default -> throw new IllegalArgumentException("platform must be Android or iOS, got: " + platform);
        };
    }

    private static String requireNonBlank(String value, String field) {
        if (value == null || value.isBlank()) {
            throw new IllegalArgumentException(field + " must not be blank.");
        }
        return value.trim();
    }

    private static String textOrDefault(String value, String fallback) {
        return value == null || value.isBlank() ? fallback : value.trim();
    }

    private static String firstLine(String value) {
        int idx = value.indexOf('\n');
        return idx < 0 ? value.trim() : value.substring(0, idx).trim();
    }
}
