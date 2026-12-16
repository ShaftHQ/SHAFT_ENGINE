package com.shaft.mcp;

import com.shaft.infrastructure.AndroidAvdMetadata;
import org.jspecify.annotations.Nullable;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;

/**
 * Pure command builder and process-backed runner for Android Emulator/ADB and iOS Simulator/simctl
 * lifecycle actions exposed by {@link MobileService}. Kept modular for direct unit testing.
 */
final class McpMobileLifecycleHelper {
    private static final Logger LOGGER = LoggerFactory.getLogger(McpMobileLifecycleHelper.class);
    private static final String MEMORY_CAP_PROPERTY = "shaft.android.emulator.memoryMaxGb";
    private static final int DEFAULT_MEMORY_CAP_GB = 8;
    private static final int HEADED_OR_HIGH_DPI_MEMORY_CAP_GB = 10;

    private final McpProcessRunner processRunner;
    private final Path workingDirectory;
    private final Map<String, String> environment;
    private final @Nullable Path userHome;

    McpMobileLifecycleHelper(McpProcessRunner processRunner, Path workingDirectory) {
        this(processRunner, workingDirectory, System.getenv(),
                Path.of(System.getProperty("user.home", ".")));
    }

    McpMobileLifecycleHelper(McpProcessRunner processRunner, Path workingDirectory,
                             @Nullable Map<String, String> environment) {
        this(processRunner, workingDirectory, environment, resolveUserHome(environment));
    }

    McpMobileLifecycleHelper(McpProcessRunner processRunner, Path workingDirectory,
                             @Nullable Map<String, String> environment, @Nullable Path userHome) {
        this.processRunner = processRunner;
        this.workingDirectory = workingDirectory;
        this.environment = environment == null ? Map.of() : Map.copyOf(environment);
        this.userHome = userHome;
    }

    static List<String> androidStartCommand(String avdName, boolean headless) {
        return androidStartCommand(avdName, headless, System.getProperty("os.name", ""), System.getenv(),
                Path.of(System.getProperty("user.home", ".")), probeSystemdRun(),
                System.getProperty(MEMORY_CAP_PROPERTY));
    }

    static List<String> androidStartCommand(
            String avdName,
            boolean headless,
            @Nullable String osName,
            @Nullable Map<String, String> env,
            @Nullable Path userHome,
            Optional<String> systemdRun,
            @Nullable String configuredCapGb) {
        String lowerOs = osName == null ? "" : osName.toLowerCase(Locale.ROOT);
        boolean isLinux = lowerOs.contains("linux");
        boolean effectiveHeadless = resolveEffectiveHeadless(headless, isLinux, env);
        List<String> cmd = new ArrayList<>();
        if (isLinux && systemdRun.isPresent()) {
            appendSystemdMemoryCap(cmd, avdName, effectiveHeadless, env, userHome, systemdRun.get(), configuredCapGb);
        }
        cmd.add(resolveAndroidBinary("emulator", osName, env, userHome));
        cmd.add("-avd");
        cmd.add(avdName);
        if (effectiveHeadless) {
            cmd.add("-no-window");
        }
        cmd.add("-no-audio");
        cmd.add("-no-boot-anim");
        cmd.add("-gpu");
        cmd.add(isLinux ? "swiftshader_indirect" : "auto");
        return List.copyOf(cmd);
    }

    private static boolean resolveEffectiveHeadless(
            boolean headless, boolean isLinux, @Nullable Map<String, String> env) {
        if (!headless && isLinux && !hasLinuxDisplay(env)) {
            LOGGER.info("Headed Android emulator requested on Linux without DISPLAY or WAYLAND_DISPLAY; falling back to -no-window.");
            return true;
        }
        return headless;
    }

    private static void appendSystemdMemoryCap(
            List<String> cmd,
            String avdName,
            boolean effectiveHeadless,
            @Nullable Map<String, String> env,
            @Nullable Path userHome,
            String systemdRunPath,
            @Nullable String configuredCapGb) {
        Path avdHome = resolveAvdHome(env, userHome);
        boolean highDpiOrLargeRam = avdHome != null
                && AndroidAvdMetadata.isHighDpiOrLargeRamAvd(avdHome, avdName, 0);
        int defaultCapGb = (!effectiveHeadless || highDpiOrLargeRam)
                ? HEADED_OR_HIGH_DPI_MEMORY_CAP_GB
                : DEFAULT_MEMORY_CAP_GB;
        int capGb = parseCapGb(configuredCapGb, defaultCapGb);
        if (capGb > 0) {
            cmd.add(systemdRunPath);
            cmd.add("--user");
            cmd.add("--scope");
            cmd.add("--quiet");
            cmd.add("-p");
            cmd.add("MemoryMax=" + capGb + "G");
            cmd.add("-p");
            cmd.add("MemorySwapMax=0");
        }
    }

    static List<String> iosStartCommand(String udid, boolean headless) {
        if (headless) {
            return List.of("xcrun", "simctl", "boot", udid);
        }
        return List.of("open", "-a", "Simulator", "--args", "-CurrentDeviceUDID", udid);
    }

    static String resolveAndroidBinary(String name) {
        return resolveAndroidBinary(name, System.getProperty("os.name", ""), System.getenv(),
                Path.of(System.getProperty("user.home", ".")));
    }

    static String resolveAndroidBinary(
            String name, @Nullable String osName, @Nullable Map<String, String> env, @Nullable Path userHome) {
        String lowerOs = osName == null ? "" : osName.toLowerCase(Locale.ROOT);
        boolean windows = lowerOs.contains("win");
        boolean mac = lowerOs.contains("mac") || lowerOs.contains("darwin");
        Map<String, String> safeEnv = env == null ? Map.of() : env;
        List<Path> directories = collectAndroidBinaryDirectories(windows, mac, safeEnv, userHome);
        for (Path dir : directories) {
            for (Path candidate : binaryCandidates(dir, name, windows)) {
                if (Files.isRegularFile(candidate)) {
                    return candidate.toAbsolutePath().normalize().toString();
                }
            }
        }
        return name;
    }

    private static List<Path> collectAndroidBinaryDirectories(
            boolean windows, boolean mac, Map<String, String> safeEnv, @Nullable Path userHome) {
        List<Path> directories = new ArrayList<>();
        Path sdkRoot = resolveSdkRoot(safeEnv, windows, mac, userHome);
        if (sdkRoot != null) {
            directories.add(sdkRoot.resolve("emulator"));
            directories.add(sdkRoot.resolve("platform-tools"));
            directories.addAll(cmdlineToolsBinDirs(sdkRoot));
        }
        addPathEntries(directories, safeEnv.get("PATH"), windows ? ";" : ":");
        if (mac) {
            addMacHomebrewDirs(directories);
        }
        return directories;
    }

    private static void addPathEntries(List<Path> directories, @Nullable String pathEnv, String separator) {
        if (pathEnv == null || pathEnv.isBlank()) {
            return;
        }
        for (String entry : pathEnv.split(Pattern.quote(separator), -1)) {
            String trimmed = entry.trim();
            if (trimmed.isEmpty()) {
                continue;
            }
            try {
                directories.add(Path.of(trimmed));
            } catch (java.nio.file.InvalidPathException ignored) {
                // Ignore malformed PATH entries.
            }
        }
    }

    private static void addMacHomebrewDirs(List<Path> directories) {
        Path fsRoot = Path.of(java.io.File.separator);
        directories.add(fsRoot.resolve("opt").resolve("homebrew").resolve("bin"));
        directories.add(fsRoot.resolve("opt").resolve("homebrew").resolve("sbin"));
        directories.add(fsRoot.resolve("usr").resolve("local").resolve("bin"));
        directories.add(fsRoot.resolve("usr").resolve("local").resolve("sbin"));
    }

    static List<Path> cmdlineToolsBinDirs(@Nullable Path sdkRoot) {
        if (sdkRoot == null) {
            return List.of();
        }
        Path cmdlineTools = sdkRoot.resolve("cmdline-tools");
        List<Path> bins = new ArrayList<>();
        bins.add(cmdlineTools.resolve("latest").resolve("bin"));
        if (!Files.isDirectory(cmdlineTools)) {
            return List.copyOf(bins);
        }
        try (var stream = Files.list(cmdlineTools)) {
            stream.filter(Files::isDirectory)
                    .filter(dir -> {
                        Path fileName = dir.getFileName();
                        return fileName != null && !"latest".equals(fileName.toString());
                    })
                    .sorted(Comparator.<Path, int[]>comparing(
                            dir -> {
                                Path fileName = dir.getFileName();
                                return parseSemverTokens(fileName == null ? "" : fileName.toString());
                            },
                            McpMobileLifecycleHelper::compareSemverDesc))
                    .map(dir -> dir.resolve("bin"))
                    .forEach(bins::add);
        } catch (IOException ignored) {
            // Best-effort versioned cmdline-tools discovery.
        }
        return List.copyOf(bins);
    }

    private static List<Path> binaryCandidates(Path directory, String name, boolean windows) {
        if (windows) {
            return List.of(directory.resolve(name + ".exe"), directory.resolve(name + ".cmd"),
                    directory.resolve(name + ".bat"), directory.resolve(name));
        }
        return List.of(directory.resolve(name));
    }

    private static @Nullable Path resolveSdkRoot(
            Map<String, String> env, boolean windows, boolean mac, @Nullable Path userHome) {
        String configured = firstNonBlank(env.get("ANDROID_HOME"), env.get("ANDROID_SDK_ROOT"));
        if (configured != null) {
            return Path.of(configured);
        }
        if (windows) {
            return existingDirectory(resolveWindowsSdkCandidate(env, userHome));
        }
        if (userHome == null) {
            return null;
        }
        return existingDirectory(mac ? userHome.resolve("Library/Android/sdk") : userHome.resolve("Android/Sdk"));
    }

    private static @Nullable Path resolveWindowsSdkCandidate(Map<String, String> env, @Nullable Path userHome) {
        String localAppData = env.get("LOCALAPPDATA");
        if (localAppData != null && !localAppData.isBlank()) {
            return Path.of(localAppData).resolve("Android").resolve("Sdk");
        }
        return userHome != null ? userHome.resolve("AppData/Local/Android/Sdk") : null;
    }

    private static @Nullable Path existingDirectory(@Nullable Path candidate) {
        return candidate != null && Files.isDirectory(candidate) ? candidate : null;
    }

    private static @Nullable Path resolveAvdHome(@Nullable Map<String, String> env, @Nullable Path userHome) {
        String configured = env == null ? null : env.get("ANDROID_AVD_HOME");
        if (configured != null && !configured.isBlank()) {
            return Path.of(configured);
        }
        if (userHome != null) {
            return userHome.resolve(".android").resolve("avd");
        }
        return null;
    }

    private static @Nullable Path resolveUserHome(@Nullable Map<String, String> env) {
        if (env == null) {
            return Path.of(System.getProperty("user.home", "."));
        }
        String home = firstNonBlank(env.get("HOME"), env.get("USERPROFILE"));
        return home != null ? Path.of(home) : null;
    }

    private static boolean hasLinuxDisplay(@Nullable Map<String, String> env) {
        if (env == null) {
            return false;
        }
        String display = env.get("DISPLAY");
        String wayland = env.get("WAYLAND_DISPLAY");
        return (display != null && !display.isBlank()) || (wayland != null && !wayland.isBlank());
    }

    private static int parseCapGb(@Nullable String configuredGb, int defaultCapGb) {
        if (configuredGb == null || configuredGb.isBlank()) {
            return defaultCapGb;
        }
        try {
            return Integer.parseInt(configuredGb.trim());
        } catch (NumberFormatException ignored) {
            return defaultCapGb;
        }
    }

    private static Optional<String> probeSystemdRun() {
        if (!System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("linux")) {
            return Optional.empty();
        }
        try {
            Process probe = new ProcessBuilder("systemd-run", "--user", "--scope", "--quiet", "true")
                    .redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start();
            if (probe.waitFor(5, TimeUnit.SECONDS) && probe.exitValue() == 0) {
                return Optional.of("systemd-run");
            }
            probe.destroyForcibly();
        } catch (IOException | RuntimeException ignored) {
            // No systemd user manager available.
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
        }
        return Optional.empty();
    }

    static int[] parseSemverTokens(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return new int[]{0, 0, 0};
        }
        String cleaned = raw.trim();
        if (cleaned.startsWith("v") || cleaned.startsWith("V")) {
            cleaned = cleaned.substring(1);
        }
        int dash = cleaned.indexOf('-');
        if (dash >= 0) {
            cleaned = cleaned.substring(0, dash);
        }
        String[] parts = cleaned.split("\\.", -1);
        int major = parts.length > 0 ? parsePositiveInt(parts[0]) : 0;
        int minor = parts.length > 1 ? parsePositiveInt(parts[1]) : 0;
        int patch = parts.length > 2 ? parsePositiveInt(parts[2]) : 0;
        return new int[]{major, minor, patch};
    }

    static int compareSemverDesc(int[] left, int[] right) {
        for (int i = 0; i < 3; i++) {
            int cmp = Integer.compare(right[i], left[i]);
            if (cmp != 0) {
                return cmp;
            }
        }
        return 0;
    }

    private static int parsePositiveInt(String part) {
        try {
            return Integer.parseInt(part.trim());
        } catch (NumberFormatException ignored) {
            return 0;
        }
    }

    private static @Nullable String firstNonBlank(@Nullable String first, @Nullable String second) {
        if (first != null && !first.isBlank()) {
            return first.trim();
        }
        return second != null && !second.isBlank() ? second.trim() : null;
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
        if ("Android".equals(resolvedPlatform)) {
            healAvdTargetZeroIfPresent(name);
        }
        List<String> command = "Android".equals(resolvedPlatform)
                ? androidStartCommand(name, headless, System.getProperty("os.name", ""), environment,
                        userHome, probeSystemdRun(), System.getProperty(MEMORY_CAP_PROPERTY))
                : iosStartCommand(name, headless);

        if ("Android".equals(resolvedPlatform)) {
            boolean effectiveHeadless = command.contains("-no-window");
            try {
                Process process = processRunner.start(command, workingDirectory, Map.of());
                return Map.of(
                        "platform", resolvedPlatform,
                        "target", name,
                        "executionMode", effectiveHeadless ? ExecutionMode.HEADLESS.name() : ExecutionMode.HEADED.name(),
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

    private void healAvdTargetZeroIfPresent(String avdName) {
        Path avdHome = resolveAvdHome(environment, userHome);
        if (avdHome == null) {
            return;
        }
        try {
            AndroidAvdMetadata.AvdTargetHealResult result = AndroidAvdMetadata.healTargetZero(avdHome, avdName);
            if (result.healed()) {
                LOGGER.info("Self-healed AVD '{}' .ini in {} from target=android-0 to target={}.",
                        avdName, avdHome, result.resolvedTarget());
            } else if (!result.warning().isBlank()) {
                LOGGER.warn("{}", result.warning());
            }
        } catch (IOException ex) {
            LOGGER.warn("Could not inspect/heal AVD '{}' metadata in {}: {}", avdName, avdHome, ex.getMessage());
        }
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
