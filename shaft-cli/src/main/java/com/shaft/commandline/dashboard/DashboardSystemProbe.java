package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Cross-platform workstation readiness probe checking JDK, Maven/Gradle, Allure CLI,
 * Playwright/browsers, Android SDK/{@code adb}, iOS {@code xcrun simctl} (macOS), and Appium.
 */
final class DashboardSystemProbe {

    private static final AtomicInteger PROBE_THREAD_SEQ = new AtomicInteger(0);
    private static final ExecutorService PROBE_POOL = Executors.newFixedThreadPool(8, r -> {
        Thread t = new Thread(r, "shaft-dash-probe-" + PROBE_THREAD_SEQ.incrementAndGet());
        t.setDaemon(true);
        return t;
    });

    private final Path repoRoot;
    private final HttpClient http;

    /**
     * Creates a system probe bound to {@code repoRoot}.
     *
     * @param repoRoot target repository root
     */
    DashboardSystemProbe(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.http = HttpClient.newBuilder().connectTimeout(Duration.ofMillis(1200)).build();
    }

    /**
     * Detects the normalized host OS family ({@code windows}, {@code macos}, or {@code linux}).
     *
     * @return OS family identifier
     */
    static String detectOsFamily() {
        String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
        if (os.contains("win")) {
            return "windows";
        }
        if (os.contains("mac") || os.contains("darwin")) {
            return "macos";
        }
        return "linux";
    }

    /**
     * Detects the normalized CPU architecture ({@code arm64}, {@code x86_64}, or raw {@code os.arch}).
     *
     * @return architecture identifier
     */
    static String detectArch() {
        String arch = System.getProperty("os.arch", "").toLowerCase(Locale.ROOT);
        if (arch.contains("aarch64") || arch.contains("arm64")) {
            return "arm64";
        }
        if (arch.contains("64")) {
            return "x86_64";
        }
        return arch;
    }

    /**
     * Probes host metadata, toolchain checks, and live mobile/browser runtime capabilities.
     *
     * @param fast when {@code true}, skips slow subprocess probes (e.g., {@code simctl}, {@code adb})
     * @return structured probe report
     */
    Map<String, Object> probe(boolean fast) {
        String osFamily = detectOsFamily();
        String arch = detectArch();
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);

        Map<String, Object> host = buildHostMap(osFamily, arch, buildTool);
        List<Map<String, Object>> checks = collectChecks(osFamily, buildTool, fast);
        Map<String, Object> runtime = collectRuntime(osFamily, fast);
        Map<String, Object> capabilities = buildCapabilities(osFamily, fast, checks, runtime);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("host", host);
        out.put("checks", checks);
        out.put("runtime", runtime);
        out.put("capabilities", capabilities);
        out.put("summary", summarizeChecks(checks));
        return out;
    }

    private Map<String, Object> buildHostMap(String osFamily, String arch, String buildTool) {
        Map<String, Object> host = new LinkedHashMap<>();
        host.put("osFamily", osFamily);
        host.put("osName", System.getProperty("os.name", "Unknown"));
        host.put("osVersion", System.getProperty("os.version", ""));
        host.put("arch", arch);
        host.put("currentJvmVersion", Runtime.version().toString());
        host.put("currentJvmMajor", Runtime.version().feature());
        host.put("buildTool", buildTool);
        host.put("repoRoot", repoRoot.toString());
        return host;
    }

    private List<Map<String, Object>> collectChecks(String osFamily, String buildTool, boolean fast) {
        CompletableFuture<Map<String, Object>> fJdk =
                CompletableFuture.supplyAsync(() -> checkJdk(osFamily), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fMaven =
                CompletableFuture.supplyAsync(() -> checkMaven(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fGradle =
                CompletableFuture.supplyAsync(() -> checkGradle(osFamily, buildTool, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fAllure =
                CompletableFuture.supplyAsync(() -> checkAllure(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fPlaywright =
                CompletableFuture.supplyAsync(() -> checkPlaywright(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fAndroid =
                CompletableFuture.supplyAsync(() -> checkAndroidSdk(osFamily), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fIos =
                CompletableFuture.supplyAsync(() -> checkIosXcode(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fAppium =
                CompletableFuture.supplyAsync(() -> checkAppium(osFamily, fast), PROBE_POOL);

        return List.of(
                fJdk.join(), fMaven.join(), fGradle.join(), fAllure.join(),
                fPlaywright.join(), fAndroid.join(), fIos.join(), fAppium.join());
    }

    private Map<String, Object> collectRuntime(String osFamily, boolean fast) {
        CompletableFuture<Map<String, Object>> fAppiumRt =
                CompletableFuture.supplyAsync(this::probeAppiumStatus, PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fAdb =
                CompletableFuture.supplyAsync(() -> fast ? List.of() : probeAdbDevices(osFamily), PROBE_POOL);
        CompletableFuture<List<String>> fAvds =
                CompletableFuture.supplyAsync(() -> fast ? List.of() : probeAvds(osFamily), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fSims =
                CompletableFuture.supplyAsync(
                        () -> (fast || !"macos".equals(osFamily)) ? List.of() : probeIosSimulators(osFamily),
                        PROBE_POOL);

        Map<String, Object> runtime = new LinkedHashMap<>();
        runtime.put("appium", fAppiumRt.join());
        runtime.put("adbDevices", fAdb.join());
        runtime.put("avds", fAvds.join());
        runtime.put("simulators", fSims.join());
        return runtime;
    }

    private Map<String, Object> checkJdk(String osFamily) {
        int current = Runtime.version().feature();
        boolean ok = current >= 21;
        String detail = "Running on JDK " + Runtime.version();
        String hint = ok ? "" : "Install JDK 21+ (JDK 25 recommended for SHAFT Engine).";
        Map<String, Object> item = checkItem("jdk", "Java Development Kit (JDK)", true, ok ? "ok" : "warn", detail, hint);
        if (!ok) {
            item.put("fixCommand", "macos".equals(osFamily)
                    ? "brew install --cask temurin@25"
                    : "Install Eclipse Temurin JDK 25");
        }
        return item;
    }

    private Map<String, Object> checkMaven(String osFamily, boolean fast) {
        Path wrapper = repoRoot.resolve("windows".equals(osFamily) ? "mvnw.cmd" : "mvnw");
        if (Files.isRegularFile(wrapper)) {
            return checkItem("maven", "Apache Maven (Wrapper)", true, "ok",
                    "Maven wrapper detected: " + wrapper.getFileName(), "");
        }
        String exe = resolveExecutable(osFamily, "mvn");
        if (exe == null) {
            return checkItem("maven", "Apache Maven", true, "missing",
                    "mvn executable not found on PATH", "Install Maven 3.9+ or add ./mvnw wrapper.");
        }
        if (fast) {
            return checkItem("maven", "Apache Maven", true, "ok", "Found: " + exe, "");
        }
        DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "-v"), 5);
        String firstLine = firstNonEmptyLine(r.output());
        return checkItem("maven", "Apache Maven", true, r.exitCode() == 0 ? "ok" : "warn",
                firstLine.isEmpty() ? exe : firstLine, "");
    }

    private Map<String, Object> checkGradle(String osFamily, String buildTool, boolean fast) {
        boolean isGradleProject = "gradle".equals(buildTool);
        Path wrapper = repoRoot.resolve("windows".equals(osFamily) ? "gradlew.bat" : "gradlew");
        if (Files.isRegularFile(wrapper)) {
            return checkItem("gradle", "Gradle (Wrapper)", true, "ok",
                    "Gradle wrapper detected: " + wrapper.getFileName(), "");
        }
        String exe = resolveExecutable(osFamily, "gradle");
        if (exe == null) {
            return checkItem("gradle", "Gradle", isGradleProject, isGradleProject ? "missing" : "info",
                    isGradleProject ? "gradle not found on PATH" : "Not configured (Maven project)", "");
        }
        String detail = fast ? ("Found: " + exe) : firstNonEmptyLine(
                DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "--version"), 5).output());
        return checkItem("gradle", "Gradle", isGradleProject, "ok", detail.isEmpty() ? exe : detail, "");
    }

    private Map<String, Object> checkAllure(String osFamily, boolean fast) {
        String exe = resolveExecutable(osFamily, "allure");
        if (exe != null) {
            String detail = fast ? ("Found: " + exe) : firstNonEmptyLine(
                    DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "--version"), 5).output());
            return checkItem("allure", "Allure CLI / SHAFT Reporter", true, "ok",
                    "Allure CLI " + (detail.isEmpty() ? exe : detail) + " + SHAFT.Report built-in", "");
        }
        return checkItem("allure", "Allure CLI / SHAFT Reporter", true, "ok",
                "SHAFT.Report built-in Allure engine ready (run `shaft-cli dashboard --generate-allure`)",
                "Optional standalone CLI: npm install -g allure");
    }

    private Map<String, Object> checkPlaywright(String osFamily, boolean fast) {
        Path cacheDir = resolvePlaywrightCache(osFamily);
        boolean cacheExists = cacheDir != null && Files.isDirectory(cacheDir);
        List<String> browsers = listPlaywrightBrowsers(cacheDir);
        if (cacheExists && !browsers.isEmpty()) {
            return checkItem("playwright", "Playwright Browsers", true, "ok",
                    "Cached browsers: " + String.join(", ", browsers), "");
        }
        if (!fast) {
            String npx = resolveExecutable(osFamily, "npx");
            if (npx != null) {
                DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(
                        repoRoot, List.of(npx, "--no-install", "playwright", "--version"), 5);
                if (r.exitCode() == 0) {
                    return checkItem("playwright", "Playwright Browsers", true, "ok",
                            firstNonEmptyLine(r.output()), "");
                }
            }
        }
        return checkItem("playwright", "Playwright Browsers", false, "info",
                "Playwright browser cache not populated yet (SHAFT auto-downloads on first Playwright run)",
                "Optional pre-warm: mvn exec:java -e -D exec.mainClass=com.microsoft.playwright.CLI -D exec.args=\"install\"");
    }

    private Map<String, Object> checkAndroidSdk(String osFamily) {
        Path sdk = resolveAndroidSdk(osFamily);
        String adb = resolveExecutable(osFamily, "adb");
        boolean hasAdb = adb != null || (sdk != null && Files.isRegularFile(
                sdk.resolve("platform-tools").resolve("windows".equals(osFamily) ? "adb.exe" : "adb")));
        if (sdk != null && hasAdb) {
            return checkItem("android", "Android SDK & ADB", false, "ok",
                    "SDK: " + sdk, "");
        }
        return checkItem("android", "Android SDK & ADB", false, "info",
                "Android SDK / ADB not detected (only needed for Android tests)",
                "Set ANDROID_HOME and add platform-tools/emulator to PATH for local Android execution.");
    }

    private Map<String, Object> checkIosXcode(String osFamily, boolean fast) {
        if (!"macos".equals(osFamily)) {
            return checkItem("ios", "Xcode & iOS Simulators", false, "info",
                    "iOS Simulator requires macOS + Xcode", "");
        }
        if (fast) {
            String devDir = System.getenv("DEVELOPER_DIR");
            Path fsRoot = repoRoot.toAbsolutePath().getRoot();
            boolean hasXcode = (devDir != null && !devDir.isBlank() && Files.isDirectory(Paths.get(devDir)))
                    || (fsRoot != null && Files.isDirectory(fsRoot.resolve("Applications").resolve("Xcode.app")));
            return checkItem("ios", "Xcode & iOS Simulators", false, hasXcode ? "ok" : "warn",
                    hasXcode ? "Xcode app present" : "Xcode check deferred", "");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of("xcode-select", "-p"), 4);
        boolean ok = r.exitCode() == 0 && !r.output().contains("CommandLineTools");
        return checkItem("ios", "Xcode & iOS Simulators", false, ok ? "ok" : "warn",
                ok ? "Active developer dir: " + r.output().trim() : "Full Xcode not selected",
                ok ? "" : "Run: sudo xcode-select -s /Applications/Xcode.app/Contents/Developer");
    }

    private Map<String, Object> checkAppium(String osFamily, boolean fast) {
        String appium = resolveExecutable(osFamily, "appium");
        if (appium == null) {
            return checkItem("appium", "Appium Server", false, "info",
                    "Appium CLI not found (only needed for local mobile execution)",
                    "Install with: npm install -g appium");
        }
        if (fast) {
            return checkItem("appium", "Appium Server", false, "ok", "Installed: " + appium, "");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(appium, "-v"), 5);
        return checkItem("appium", "Appium Server", false, r.exitCode() == 0 ? "ok" : "warn",
                r.exitCode() == 0 ? "Appium " + r.output().trim() : "Appium probe exited " + r.exitCode(), "");
    }

    /**
     * Probes local Appium {@code http://127.0.0.1:4723/status}.
     *
     * @return status map with {@code ready} boolean and {@code message}
     */
    Map<String, Object> probeAppiumStatus() {
        return probeAppiumStatus("http://127.0.0.1:4723");
    }

    Map<String, Object> probeAppiumStatus(String baseUrl) {
        Map<String, Object> out = new LinkedHashMap<>();
        String normalizedBase = baseUrl.endsWith("/") ? baseUrl.substring(0, baseUrl.length() - 1) : baseUrl;
        try {
            HttpRequest req = HttpRequest.newBuilder()
                    .uri(URI.create(normalizedBase + "/status"))
                    .timeout(Duration.ofMillis(1200))
                    .GET()
                    .build();
            HttpResponse<String> res = http.send(req, HttpResponse.BodyHandlers.ofString());
            boolean ready = res.statusCode() == 200;
            out.put("ready", ready);
            out.put("message", ready ? "Appium listening on :4723" : "HTTP " + res.statusCode() + " from :4723");
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            out.put("ready", false);
            out.put("message", "Interrupted while probing " + normalizedBase);
        } catch (IOException e) {
            out.put("ready", false);
            out.put("message", "Not listening on " + normalizedBase);
        }
        return out;
    }

    private List<Map<String, Object>> probeAdbDevices(String osFamily) {
        String adb = resolveExecutable(osFamily, "adb");
        if (adb == null) {
            return List.of();
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(adb, "devices", "-l"), 5);
        if (r.exitCode() != 0) {
            return List.of();
        }
        List<Map<String, Object>> devices = new ArrayList<>();
        for (String line : r.output().split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("List of devices")) {
                continue;
            }
            String[] parts = trimmed.split("\\s+", -1);
            if (parts.length >= 2) {
                Map<String, Object> d = new LinkedHashMap<>();
                d.put("serial", parts[0]);
                d.put("state", parts[1]);
                devices.add(d);
            }
        }
        return devices;
    }

    private List<String> probeAvds(String osFamily) {
        String emu = resolveExecutable(osFamily, "emulator");
        if (emu == null) {
            return List.of();
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(emu, "-list-avds"), 5);
        if (r.exitCode() != 0 || r.output().isBlank()) {
            return List.of();
        }
        List<String> out = new ArrayList<>();
        for (String line : r.output().split("\\R", -1)) {
            if (!line.isBlank()) {
                out.add(line.trim());
            }
        }
        return out;
    }

    private List<Map<String, Object>> probeIosSimulators(String osFamily) {
        if (!"macos".equals(osFamily)) {
            return List.of();
        }
        DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(
                repoRoot, List.of("xcrun", "simctl", "list", "devices", "available", "--json"), 6);
        if (r.exitCode() != 0 || r.output().isBlank()) {
            return List.of();
        }
        try {
            Map<String, Object> parsed = DashboardJson.parseObject(r.output());
            Map<String, Object> devMap = DashboardJson.asObjectMap(parsed.get("devices"));
            List<Map<String, Object>> sims = new ArrayList<>();
            devMap.forEach((runtimeKey, rawList) -> collectSimulators(runtimeKey, rawList, sims));
            return sims;
        } catch (RuntimeException e) {
            return List.of();
        }
    }

    static void collectSimulators(String runtimeKey, Object rawList, List<Map<String, Object>> out) {
        if (!(rawList instanceof List<?> list)) {
            return;
        }
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> dev = DashboardJson.asObjectMap(m);
            if (!DashboardJson.bool(dev, "isAvailable", true)) {
                continue;
            }
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", DashboardJson.str(dev, "name", ""));
            row.put("udid", DashboardJson.str(dev, "udid", ""));
            row.put("state", DashboardJson.str(dev, "state", ""));
            row.put("runtime", runtimeKey);
            out.add(row);
        }
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> buildCapabilities(
            String osFamily, boolean fast, List<Map<String, Object>> checks, Map<String, Object> runtime) {
        Map<String, Object> caps = new LinkedHashMap<>();
        caps.put("fast", fast);
        caps.put("buildTool", DashboardRunValidator.detectBuildTool(repoRoot));
        caps.put("androidSdkInstalled", hasStatus(checks, "android", "ok"));
        caps.put("appiumInstalled", hasStatus(checks, "appium", "ok"));
        caps.put("playwrightReady", hasStatus(checks, "playwright", "ok"));
        Map<String, Object> appiumRt = (Map<String, Object>) runtime.getOrDefault("appium", Map.of());
        caps.put("appiumReady", Boolean.TRUE.equals(appiumRt.get("ready")));
        caps.put("iosSupported", "macos".equals(osFamily) && hasStatus(checks, "ios", "ok"));
        return caps;
    }

    static boolean hasStatus(List<Map<String, Object>> checks, String id, String expected) {
        for (Map<String, Object> c : checks) {
            if (id.equals(c.get("id"))) {
                return expected.equals(c.get("status"));
            }
        }
        return false;
    }

    static Map<String, Object> summarizeChecks(List<Map<String, Object>> checks) {
        int ready = 0;
        int applicable = 0;
        for (Map<String, Object> c : checks) {
            if (Boolean.TRUE.equals(c.get("applicable"))) {
                applicable++;
                if ("ok".equals(c.get("status"))) {
                    ready++;
                }
            }
        }
        Map<String, Object> summary = new LinkedHashMap<>();
        summary.put("ready", ready);
        summary.put("applicable", applicable);
        summary.put("overallReady", ready == applicable);
        return summary;
    }

    /**
     * Resolves an executable on PATH or standard OS tool directories.
     *
     * @param osFamily OS family
     * @param binary   base binary name
     * @return resolved executable path string, or {@code null} when absent
     */
    static @Nullable String resolveExecutable(String osFamily, String binary) {
        boolean win = "windows".equals(osFamily);
        List<String> candidates = win
                ? List.of(binary + ".exe", binary + ".cmd", binary + ".bat", binary)
                : List.of(binary);
        String enhanced = buildEnhancedPath(osFamily, System.getenv("PATH"),
                System.getProperty("user.home", ""), resolveAndroidSdk(osFamily));
        String sep = win ? ";" : ":";
        for (String dir : enhanced.split(Pattern.quote(sep), -1)) {
            if (dir.isBlank()) {
                continue;
            }
            Path base = Paths.get(dir);
            for (String name : candidates) {
                Path p = base.resolve(name);
                if (Files.isRegularFile(p) && (win || Files.isExecutable(p))) {
                    return p.toString();
                }
            }
        }
        return null;
    }

    /**
     * Builds environment overrides enriching {@code PATH} and {@code ANDROID_HOME} for child processes.
     *
     * @param osFamily OS family
     * @return environment override map
     */
    static Map<String, String> buildChildEnv(String osFamily) {
        Map<String, String> env = new LinkedHashMap<>();
        Path sdk = resolveAndroidSdk(osFamily);
        if (sdk != null && (System.getenv("ANDROID_HOME") == null || System.getenv("ANDROID_HOME").isBlank())) {
            env.put("ANDROID_HOME", sdk.toString());
        }
        env.put("PATH", buildEnhancedPath(
                osFamily, System.getenv("PATH"), System.getProperty("user.home", ""), sdk));
        return env;
    }

    static String buildEnhancedPath(
            String osFamily, @Nullable String basePath, String userHome, @Nullable Path androidSdk) {
        LinkedHashSet<String> dirs = new LinkedHashSet<>();
        if ("macos".equals(osFamily)) {
            dirs.add("/opt/homebrew/bin");
            dirs.add("/usr/local/bin");
        }
        if (androidSdk != null) {
            dirs.add(androidSdk.resolve("platform-tools").toString());
            dirs.add(androidSdk.resolve("emulator").toString());
        }
        if (userHome != null && !userHome.isBlank() && !"windows".equals(osFamily)) {
            dirs.add(Paths.get(userHome, ".local", "bin").toString());
            dirs.add(Paths.get(userHome, ".npm-global", "bin").toString());
        }
        String sep = "windows".equals(osFamily) ? ";" : ":";
        if (basePath != null && !basePath.isBlank()) {
            for (String entry : basePath.split(Pattern.quote(sep), -1)) {
                if (!entry.isBlank()) {
                    dirs.add(entry.trim());
                }
            }
        }
        return String.join(sep, dirs);
    }

    private static @Nullable Path resolveAndroidSdk(String osFamily) {
        for (String key : List.of("ANDROID_HOME", "ANDROID_SDK_ROOT")) {
            String val = System.getenv(key);
            if (val != null && !val.isBlank()) {
                Path p = Paths.get(val);
                if (Files.isDirectory(p)) {
                    return p;
                }
            }
        }
        String home = System.getProperty("user.home", "");
        if (home.isBlank()) {
            return null;
        }
        Path candidate = switch (osFamily) {
            case "macos" -> Paths.get(home, "Library", "Android", "sdk");
            case "windows" -> Paths.get(home, "AppData", "Local", "Android", "Sdk");
            default -> Paths.get(home, "Android", "Sdk");
        };
        return Files.isDirectory(candidate) ? candidate : null;
    }

    private static @Nullable Path resolvePlaywrightCache(String osFamily) {
        String override = System.getenv("PLAYWRIGHT_BROWSERS_PATH");
        if (override != null && !override.isBlank()) {
            return Paths.get(override);
        }
        String home = System.getProperty("user.home", "");
        if (home.isBlank()) {
            return null;
        }
        return switch (osFamily) {
            case "macos" -> Paths.get(home, "Library", "Caches", "ms-playwright");
            case "windows" -> Paths.get(home, "AppData", "Local", "ms-playwright");
            default -> Paths.get(home, ".cache", "ms-playwright");
        };
    }

    static List<String> listPlaywrightBrowsers(@Nullable Path cacheDir) {
        if (cacheDir == null || !Files.isDirectory(cacheDir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(cacheDir)) {
            return s.filter(Files::isDirectory)
                    .map(DashboardJson::fileNameOf)
                    .filter(n -> n.startsWith("chromium") || n.startsWith("firefox") || n.startsWith("webkit"))
                    .sorted()
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static Map<String, Object> checkItem(
            String id, String label, boolean applicable, String status, String detail, String hint) {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("id", id);
        m.put("label", label);
        m.put("applicable", applicable);
        m.put("status", status);
        m.put("detail", detail);
        m.put("hint", hint);
        return m;
    }

    static String firstNonEmptyLine(@Nullable String text) {
        if (text == null || text.isBlank()) {
            return "";
        }
        for (String line : text.split("\\R", -1)) {
            if (!line.isBlank()) {
                return line.trim();
            }
        }
        return "";
    }
}
