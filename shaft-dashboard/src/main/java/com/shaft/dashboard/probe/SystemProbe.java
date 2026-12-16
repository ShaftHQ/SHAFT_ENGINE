package com.shaft.dashboard.probe;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.setup.AndroidAvdResolver;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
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
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;

/**
 * Cross-platform workstation readiness probe checking JDK, Maven/Gradle, Allure CLI,
 * stack-aware {@link ProbePlugin}s, and live mobile/browser runtime capabilities.
 */
public final class SystemProbe {

    private static final AtomicInteger PROBE_THREAD_SEQ = new AtomicInteger(0);
    private static final ExecutorService PROBE_POOL = Executors.newFixedThreadPool(8, r -> {
        Thread t = new Thread(r, "shaft-dash-probe-" + PROBE_THREAD_SEQ.incrementAndGet());
        t.setDaemon(true);
        return t;
    });

    private final Path repoRoot;
    private final HttpClient http;
    private final WebBrowserProbe webProbe = new WebBrowserProbe();
    private final MobileToolchainProbe mobileProbe = new MobileToolchainProbe();
    private final SeleniumGridProbe gridProbe;
    private final DockerProbe dockerProbe = new DockerProbe();

    /** Creates a system probe bound to {@code repoRoot}. */
    public SystemProbe(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.http = HttpClient.newBuilder().connectTimeout(Duration.ofMillis(1200)).build();
        this.gridProbe = new SeleniumGridProbe(this.http);
    }

    /** Detects normalized host OS family ({@code windows}, {@code macos}, or {@code linux}). */
    public static String detectOsFamily() {
        return HostEnvSupport.detectOsFamily();
    }

    /** Detects normalized CPU architecture ({@code arm64}, {@code x86_64}, or raw {@code os.arch}). */
    public static String detectArch() {
        return HostEnvSupport.detectArch();
    }

    /** Detects active repository stacks so pure Web/API repos hide Android/iOS/Appium clutter by default. */
    public static Set<String> detectRepoStacks(Path repoRoot) {
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
        if (!cfg.platforms().isEmpty()) {
            Set<String> explicit = new LinkedHashSet<>();
            for (String p : cfg.platforms()) {
                explicit.add(p.toLowerCase(Locale.ROOT));
            }
            return explicit;
        }
        Set<String> stacks = new LinkedHashSet<>();
        scanBuildAndPropsForStacks(repoRoot, stacks);
        scanTestTreeForStacks(repoRoot, stacks);
        if (stacks.isEmpty()) {
            stacks.add("web");
            stacks.add("api");
        }
        return stacks;
    }

    private static void scanBuildAndPropsForStacks(Path repoRoot, Set<String> stacks) {
        for (String rel : List.of("pom.xml", "build.gradle", "build.gradle.kts")) {
            classifyBuildFileText(readSmallQuiet(repoRoot.resolve(rel)).toLowerCase(Locale.ROOT), stacks);
        }
        for (String propDir : List.of("src/main/resources/properties", "src/test/resources/properties")) {
            scanPropertiesDirForStacks(repoRoot.resolve(propDir), stacks);
        }
    }

    private static void classifyBuildFileText(String txt, Set<String> stacks) {
        if (txt.contains("appium") || txt.contains("java-client")) {
            stacks.add("mobile");
        }
        if (txt.contains("cucumber")) {
            stacks.add("cucumber");
        }
        if (txt.contains("playwright") || txt.contains("selenium")) {
            stacks.add("web");
        }
        if (txt.contains("rest-assured")) {
            stacks.add("api");
        }
    }

    private static void scanPropertiesDirForStacks(Path dir, Set<String> stacks) {
        if (!Files.isDirectory(dir)) {
            return;
        }
        try (Stream<Path> walk = Files.walk(dir, 3)) {
            for (Path p : walk.filter(f -> Files.isRegularFile(f)
                    && DashboardJson.fileNameOf(f).endsWith(".properties")).toList()) {
                classifyPropsText(readSmallQuiet(p).toLowerCase(Locale.ROOT), stacks);
            }
        } catch (IOException ignored) {
            // Skip unreadable properties directory.
        }
    }

    private static void classifyPropsText(String txt, Set<String> stacks) {
        if (txt.contains("android")) {
            stacks.add("android");
        }
        if (txt.contains("ios") || txt.contains("xcuitest")) {
            stacks.add("ios");
        }
        if (txt.contains("mobile_")) {
            stacks.add("mobile");
        }
        if (txt.contains("targetbrowsername")) {
            stacks.add("web");
        }
        if (txt.contains("baseuri")) {
            stacks.add("api");
        }
    }

    private static void scanTestTreeForStacks(Path repoRoot, Set<String> stacks) {
        scanFeatureFilesForStacks(repoRoot.resolve("src/test/resources"), stacks);
        scanJavaTestFilesForStacks(repoRoot.resolve("src/test/java"), stacks);
    }

    private static void scanFeatureFilesForStacks(Path resDir, Set<String> stacks) {
        if (!Files.isDirectory(resDir)) {
            return;
        }
        try (Stream<Path> walk = Files.walk(resDir, 6)) {
            if (walk.anyMatch(p -> Files.isRegularFile(p) && DashboardJson.fileNameOf(p).endsWith(".feature"))) {
                stacks.add("cucumber");
            }
        } catch (IOException ignored) {
            // Ignore walk errors.
        }
    }

    private static void scanJavaTestFilesForStacks(Path javaDir, Set<String> stacks) {
        if (!Files.isDirectory(javaDir)) {
            return;
        }
        try (Stream<Path> walk = Files.walk(javaDir, 8)) {
            for (Path f : walk.filter(p -> Files.isRegularFile(p)
                    && DashboardJson.fileNameOf(p).endsWith(".java")).limit(60).toList()) {
                classifyJavaTestSource(readSmallQuiet(f), stacks);
            }
        } catch (IOException ignored) {
            // Ignore walk errors.
        }
    }

    private static void classifyJavaTestSource(String source, Set<String> stacks) {
        if (source.contains("SHAFT.GUI.Mobile") || source.contains("AndroidDriver")) {
            stacks.add("android");
        }
        if (source.contains("IOSDriver") || source.contains("AppiumBy")) {
            stacks.add("ios");
        }
        if (source.contains("SHAFT.API") || source.contains("RestActions")) {
            stacks.add("api");
        }
        if (source.contains("SHAFT.GUI.Web") || source.contains("WebDriver")) {
            stacks.add("web");
        }
    }

    /** Probes host metadata, toolchain checks, diagnostics, and live mobile/browser runtime capabilities. */
    public Map<String, Object> probe(boolean fast) {
        String osFamily = detectOsFamily();
        String arch = detectArch();
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);
        Set<String> stacks = detectRepoStacks(repoRoot);

        Map<String, Object> host = buildHostMap(osFamily, arch, buildTool, stacks, fast);
        List<Map<String, Object>> checks = collectChecks(osFamily, buildTool, fast, stacks);
        Map<String, Object> runtime = collectRuntime(osFamily, fast, stacks);
        Map<String, Object> capabilities = buildCapabilities(osFamily, fast, checks, runtime, stacks);
        List<Map<String, Object>> diagnostics = buildDiagnostics(osFamily, fast, checks, runtime, stacks);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("host", host);
        out.put("checks", checks);
        out.put("diagnostics", diagnostics);
        out.put("runtime", runtime);
        out.put("capabilities", capabilities);
        out.put("detectedStacks", new ArrayList<>(stacks));
        out.put("summary", summarizeChecks(checks));
        return out;
    }

    private Map<String, Object> buildHostMap(
            String osFamily, String arch, String buildTool, Set<String> stacks, boolean fast) {
        Map<String, Object> host = new LinkedHashMap<>();
        host.put("osFamily", osFamily);
        host.put("osName", System.getProperty("os.name", "Unknown"));
        host.put("osVersion", System.getProperty("os.version", ""));
        host.put("arch", arch);
        host.put("currentJvmVersion", Runtime.version().toString());
        host.put("currentJvmMajor", Runtime.version().feature());
        host.put("buildTool", buildTool);
        host.put("repoRoot", repoRoot.toString());
        host.put("detectedStacks", new ArrayList<>(stacks));
        host.put("freeRamMb", fast ? 0L : ProbeSupport.detectFreeRamMb(repoRoot, osFamily));
        return host;
    }

    private List<Map<String, Object>> collectChecks(
            String osFamily, String buildTool, boolean fast, Set<String> stacks) {
        boolean mobileApp = mobileProbe.isApplicable(repoRoot, stacks);
        CompletableFuture<Map<String, Object>> fJdk =
                CompletableFuture.supplyAsync(() -> checkJdk(osFamily), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fMaven =
                CompletableFuture.supplyAsync(() -> checkMaven(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fGradle =
                CompletableFuture.supplyAsync(() -> checkGradle(osFamily, buildTool, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fAllure =
                CompletableFuture.supplyAsync(() -> checkAllure(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fNode =
                CompletableFuture.supplyAsync(() -> checkNode(osFamily, fast, mobileApp), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fPython =
                CompletableFuture.supplyAsync(() -> checkPython(osFamily, fast), PROBE_POOL);
        CompletableFuture<Map<String, Object>> fVirt =
                CompletableFuture.supplyAsync(() -> checkVirtualization(osFamily, mobileApp && stacks.contains("android")), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fWeb =
                CompletableFuture.supplyAsync(() -> webProbe.probe(repoRoot, osFamily, fast), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fMobile =
                CompletableFuture.supplyAsync(
                        () -> mobileProbe.probeWithStacks(repoRoot, osFamily, fast, stacks), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fGrid =
                CompletableFuture.supplyAsync(() -> gridProbe.probe(repoRoot, osFamily, fast), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fDocker =
                CompletableFuture.supplyAsync(() -> dockerProbe.probe(repoRoot, osFamily, fast), PROBE_POOL);

        List<Map<String, Object>> all = new ArrayList<>();
        all.add(fJdk.join());
        all.add(fMaven.join());
        all.add(fGradle.join());
        all.add(fAllure.join());
        all.add(fNode.join());
        all.add(fPython.join());
        all.add(fVirt.join());
        all.addAll(fWeb.join());
        all.addAll(fMobile.join());
        all.addAll(fGrid.join());
        all.addAll(fDocker.join());
        return all;
    }

    private Map<String, Object> collectRuntime(String osFamily, boolean fast, Set<String> stacks) {
        boolean mobileActive = mobileProbe.isApplicable(repoRoot, stacks);
        boolean runDeviceProbes = !fast && mobileActive;
        CompletableFuture<Map<String, Object>> fAppiumRt = CompletableFuture.supplyAsync(
                () -> (fast && !mobileActive) ? Map.of("ready", false, "message", "Idle") : probeAppiumStatus(),
                PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fAdb = CompletableFuture.supplyAsync(
                () -> runDeviceProbes ? probeAdbDevices(osFamily) : List.of(), PROBE_POOL);
        CompletableFuture<List<String>> fAvds = CompletableFuture.supplyAsync(
                () -> runDeviceProbes ? probeAvds(osFamily) : List.of(), PROBE_POOL);
        CompletableFuture<List<Map<String, Object>>> fSims = CompletableFuture.supplyAsync(
                () -> (runDeviceProbes && "macos".equals(osFamily)) ? probeIosSimulators(osFamily) : List.of(),
                PROBE_POOL);
        CompletableFuture<Long> fQemuRam = CompletableFuture.supplyAsync(
                () -> runDeviceProbes ? ProbeSupport.probeQemuRssMb(repoRoot, osFamily) : 0L, PROBE_POOL);

        Map<String, Object> runtime = new LinkedHashMap<>();
        runtime.put("appium", fAppiumRt.join());
        runtime.put("adbDevices", fAdb.join());
        runtime.put("avds", fAvds.join());
        List<Map<String, Object>> sims = fSims.join();
        runtime.put("simulators", sims);
        if (!sims.isEmpty()) {
            runtime.put("recommendedSimulator", sims.get(0));
        }
        runtime.put("qemuRamMb", fQemuRam.join());
        runtime.put("qemuCapMb", 12288L);
        return runtime;
    }

    Map<String, Object> checkNode(String osFamily, boolean fast, boolean applicable) {
        String node = HostEnvSupport.resolveExecutable(osFamily, "node");
        if (node == null) {
            return ProbeSupport.checkItem("node", "Node.js", applicable, applicable ? "warn" : "info",
                    "Node.js not found on PATH", "Install Node.js 20+ LTS (required for Appium / Allure CLI).",
                    null, null, "macos".equals(osFamily) ? "brew install node@22" : "Install Node.js 22 LTS");
        }
        if (fast) {
            return ProbeSupport.checkItem("node", "Node.js", applicable, "ok", "Found: " + node, "");
        }
        String out = ProbeSupport.firstNonEmptyLine(
                DashboardProcessStreamer.execCapture(repoRoot, List.of(node, "-v"), 4).output());
        return ProbeSupport.checkItem("node", "Node.js", applicable, "ok", out.isEmpty() ? node : "Node " + out, "");
    }

    Map<String, Object> checkPython(String osFamily, boolean fast) {
        String py = HostEnvSupport.resolveExecutable(osFamily, "python3");
        if (py == null && "windows".equals(osFamily)) {
            py = HostEnvSupport.resolveExecutable(osFamily, "python");
        }
        if (py == null) {
            return ProbeSupport.checkItem("python", "Python 3 (Optional)", false, "info",
                    "Python 3 not found on PATH", "");
        }
        String detail = fast ? ("Found: " + py) : ProbeSupport.firstNonEmptyLine(
                DashboardProcessStreamer.execCapture(repoRoot, List.of(py, "--version"), 4).output());
        return ProbeSupport.checkItem("python", "Python 3 (Optional)", false, "ok",
                detail.isEmpty() ? py : detail, "");
    }

    Map<String, Object> checkVirtualization(String osFamily, boolean applicable) {
        if ("linux".equals(osFamily)) {
            return checkLinuxKvm(applicable);
        }
        if ("macos".equals(osFamily)) {
            DashboardProcessStreamer.CommandResult r =
                    DashboardProcessStreamer.execCapture(repoRoot, List.of("sysctl", "-n", "kern.hv_support"), 3);
            boolean ok = "1".equals(r.output().trim());
            return ProbeSupport.checkItem("virtualization", "Apple Hypervisor", applicable,
                    ok ? "ok" : (applicable ? "warn" : "info"),
                    ok ? "Hypervisor.framework active (kern.hv_support=1)" : "Hypervisor check inconclusive", "");
        }
        return ProbeSupport.checkItem("virtualization", "Windows Hypervisor (WHPX)", false, "info",
                "Ensure Windows Hypervisor Platform is enabled for fast Android Emulators", "");
    }

    private static Map<String, Object> checkLinuxKvm(boolean applicable) {
        Path kvm = Paths.get("/dev/kvm");
        boolean exists = Files.exists(kvm);
        boolean readable = exists && Files.isReadable(kvm);
        String status = readable ? "ok" : (applicable ? "warn" : "info");
        String detail = readable ? "/dev/kvm accessible" : (exists ? "/dev/kvm not readable" : "/dev/kvm missing");
        return ProbeSupport.checkItem("virtualization", "Hardware Virtualization (KVM)", applicable, status,
                detail, readable ? "" : "Run `sudo usermod -aG kvm $USER` and re-login.",
                null, null, readable ? null : "sudo usermod -aG kvm $USER");
    }

    private Map<String, Object> checkJdk(String osFamily) {
        int current = Runtime.version().feature();
        boolean ok = current >= 21;
        String detail = "Running on JDK " + Runtime.version();
        String hint = ok ? "" : "Install JDK 21+ (JDK 25 recommended for SHAFT Engine).";
        Map<String, Object> item = ProbeSupport.checkItem(
                "jdk", "Java Development Kit (JDK)", true, ok ? "ok" : "warn", detail, hint);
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
            return ProbeSupport.checkItem("maven", "Apache Maven (Wrapper)", true, "ok",
                    "Maven wrapper detected: " + wrapper.getFileName(), "");
        }
        String exe = HostEnvSupport.resolveExecutable(osFamily, "mvn");
        if (exe == null) {
            return ProbeSupport.checkItem("maven", "Apache Maven", true, "missing",
                    "mvn executable not found on PATH", "Install Maven 3.9+ or add ./mvnw wrapper.");
        }
        if (fast) {
            return ProbeSupport.checkItem("maven", "Apache Maven", true, "ok", "Found: " + exe, "");
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "-v"), 5);
        String firstLine = ProbeSupport.firstNonEmptyLine(r.output());
        return ProbeSupport.checkItem("maven", "Apache Maven", true, r.exitCode() == 0 ? "ok" : "warn",
                firstLine.isEmpty() ? exe : firstLine, "");
    }

    private Map<String, Object> checkGradle(String osFamily, String buildTool, boolean fast) {
        boolean isGradleProject = "gradle".equals(buildTool);
        Path wrapper = repoRoot.resolve("windows".equals(osFamily) ? "gradlew.bat" : "gradlew");
        if (Files.isRegularFile(wrapper)) {
            return ProbeSupport.checkItem("gradle", "Gradle (Wrapper)", true, "ok",
                    "Gradle wrapper detected: " + wrapper.getFileName(), "");
        }
        String exe = HostEnvSupport.resolveExecutable(osFamily, "gradle");
        if (exe == null) {
            return ProbeSupport.checkItem("gradle", "Gradle", isGradleProject, isGradleProject ? "missing" : "info",
                    isGradleProject ? "gradle not found on PATH" : "Not configured (Maven project)", "");
        }
        String detail = fast ? ("Found: " + exe) : ProbeSupport.firstNonEmptyLine(
                DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "--version"), 5).output());
        return ProbeSupport.checkItem("gradle", "Gradle", isGradleProject, "ok", detail.isEmpty() ? exe : detail, "");
    }

    private Map<String, Object> checkAllure(String osFamily, boolean fast) {
        String exe = HostEnvSupport.resolveExecutable(osFamily, "allure");
        if (exe != null) {
            String detail = fast ? ("Found: " + exe) : ProbeSupport.firstNonEmptyLine(
                    DashboardProcessStreamer.execCapture(repoRoot, List.of(exe, "--version"), 5).output());
            return ProbeSupport.checkItem("allure", "Allure CLI / SHAFT Reporter", true, "ok",
                    "Allure CLI " + (detail.isEmpty() ? exe : detail) + " + SHAFT.Report built-in", "");
        }
        return ProbeSupport.checkItem("allure", "Allure CLI / SHAFT Reporter", true, "ok",
                "SHAFT.Report built-in Allure engine ready (run `shaft-cli dashboard --generate-allure`)",
                "Optional standalone CLI: npm install -g allure");
    }

    /** Probes local Appium {@code http://127.0.0.1:4723/status}. */
    public Map<String, Object> probeAppiumStatus() {
        return probeAppiumStatus("http://127.0.0.1:4723");
    }

    /** Probes Appium status at a custom base URL. */
    public Map<String, Object> probeAppiumStatus(String baseUrl) {
        Map<String, Object> out = new LinkedHashMap<>();
        String normalizedBase = baseUrl.endsWith("/") ? baseUrl.substring(0, baseUrl.length() - 1) : baseUrl;
        try {
            HttpRequest req = HttpRequest.newBuilder()
                    .uri(URI.create(normalizedBase + "/status"))
                    .timeout(Duration.ofMillis(1200))
                    .GET()
                    .build();
            HttpResponse<String> res = http.send(req, HttpResponse.BodyHandlers.ofString());
            String body = res.body() == null ? "" : res.body();
            boolean ready = res.statusCode() == 200
                    && (body.contains("\"ready\":true") || body.contains("\"ready\": true"));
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
        String adb = HostEnvSupport.resolveExecutable(osFamily, "adb");
        if (adb == null) {
            return List.of();
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(adb, "devices", "-l"), 5);
        if (r.exitCode() != 0) {
            return List.of();
        }
        return parseAdbDevicesOutput(r.output(), serial -> {
            DashboardProcessStreamer.CommandResult sdkRes = DashboardProcessStreamer.execCapture(
                    repoRoot, List.of(adb, "-s", serial, "shell", "getprop", "ro.build.version.sdk"), 3);
            return sdkRes.output().trim();
        });
    }

    static List<Map<String, Object>> parseAdbDevicesOutput(
            String output, java.util.function.Function<String, String> sdkLookup) {
        List<Map<String, Object>> devices = new ArrayList<>();
        for (String line : output.split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("List of devices")) {
                continue;
            }
            String[] parts = trimmed.split("\\s+", -1);
            if (parts.length < 2) {
                continue;
            }
            Map<String, Object> d = new LinkedHashMap<>();
            d.put("serial", parts[0]);
            d.put("state", parts[1]);
            if ("device".equals(parts[1])) {
                String api = sdkLookup.apply(parts[0]);
                if (api != null && !api.isBlank()) {
                    d.put("sdkApi", api.trim());
                }
            }
            devices.add(d);
        }
        return devices;
    }

    private List<String> probeAvds(String osFamily) {
        Path avdHome = AndroidAvdResolver.resolveAvdHome(System.getenv(), System.getProperty("user.home", ""));
        List<AndroidAvdResolver.AvdCandidate> compatible = AndroidAvdResolver.listCompatibleAvds(avdHome);
        if (!compatible.isEmpty()) {
            return compatible.stream().map(AndroidAvdResolver.AvdCandidate::name).toList();
        }
        String emu = HostEnvSupport.resolveExecutable(osFamily, "emulator");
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
        return parseSimulatorsOutput(r.output());
    }

    static List<Map<String, Object>> parseSimulatorsOutput(String output) {
        if (output.isBlank()) {
            return List.of();
        }
        try {
            Map<String, Object> parsed = DashboardJson.parseObject(output);
            Map<String, Object> devMap = DashboardJson.asObjectMap(parsed.get("devices"));
            List<Map<String, Object>> sims = new ArrayList<>();
            devMap.forEach((runtimeKey, rawList) -> ProbeSupport.collectSimulators(runtimeKey, rawList, sims));
            ProbeSupport.sortSimulators(sims);
            return sims;
        } catch (RuntimeException e) {
            return List.of();
        }
    }

    static List<Map<String, Object>> buildDiagnostics(
            String osFamily,
            boolean fast,
            List<Map<String, Object>> checks,
            Map<String, Object> runtime,
            Set<String> stacks) {
        List<Map<String, Object>> diags = new ArrayList<>();
        for (Map<String, Object> chk : checks) {
            if (!Boolean.TRUE.equals(chk.get("applicable")) || "ok".equals(chk.get("status"))) {
                continue;
            }
            Map<String, Object> d = new LinkedHashMap<>();
            d.put("id", chk.get("id"));
            d.put("severity", "missing".equals(chk.get("status")) ? "error" : "warn");
            d.put("scope", chk.get("id"));
            d.put("title", chk.get("label"));
            d.put("detail", chk.get("detail"));
            d.put("hint", chk.getOrDefault("hint", ""));
            if (chk.containsKey("fixAction")) {
                d.put("fixType", "action");
                d.put("fixAction", chk.get("fixAction"));
                d.put("fixLabel", chk.getOrDefault("fixLabel", "Fix"));
            } else if (chk.containsKey("fixCommand")) {
                d.put("fixType", "command");
                d.put("fixCommand", chk.get("fixCommand"));
                d.put("fixLabel", "Copy Fix");
            }
            diags.add(d);
        }
        if (!fast && "macos".equals(osFamily) && stacks.contains("ios")) {
            Object rawSims = runtime.get("simulators");
            if (rawSims instanceof List<?> sims && sims.isEmpty()) {
                Map<String, Object> d = new LinkedHashMap<>();
                d.put("id", "ios-runtime");
                d.put("severity", "warn");
                d.put("scope", "ios");
                d.put("title", "iOS Simulator Runtime");
                d.put("detail", "No available iPhone simulators found via xcrun simctl");
                d.put("fixType", "action");
                d.put("fixAction", "download-ios-runtime");
                d.put("fixLabel", "Download iOS Runtime");
                diags.add(d);
            }
        }
        return diags;
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> buildCapabilities(
            String osFamily,
            boolean fast,
            List<Map<String, Object>> checks,
            Map<String, Object> runtime,
            Set<String> stacks) {
        Map<String, Object> caps = new LinkedHashMap<>();
        caps.put("fast", fast);
        caps.put("buildTool", DashboardRunValidator.detectBuildTool(repoRoot));
        caps.put("mobileRelevant", mobileProbe.isApplicable(repoRoot, stacks));
        caps.put("androidSdkInstalled", hasStatus(checks, "android", "ok"));
        caps.put("appiumInstalled", hasStatus(checks, "appium", "ok"));
        caps.put("playwrightReady", hasStatus(checks, "playwright", "ok"));
        Map<String, Object> appiumRt = (Map<String, Object>) runtime.getOrDefault("appium", Map.of());
        caps.put("appiumReady", Boolean.TRUE.equals(appiumRt.get("ready")));
        caps.put("iosSupported", "macos".equals(osFamily) && hasStatus(checks, "ios", "ok"));
        return caps;
    }

    /** Checks whether a named probe check has the expected status. */
    public static boolean hasStatus(List<Map<String, Object>> checks, String id, String expected) {
        for (Map<String, Object> c : checks) {
            if (id.equals(c.get("id"))) {
                return expected.equals(c.get("status"));
            }
        }
        return false;
    }

    /** Summarizes applicable check counts. */
    public static Map<String, Object> summarizeChecks(List<Map<String, Object>> checks) {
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

    static void collectSimulators(String runtimeKey, Object rawList, List<Map<String, Object>> out) {
        ProbeSupport.collectSimulators(runtimeKey, rawList, out);
    }

    static List<String> listPlaywrightBrowsers(@Nullable Path cacheDir) {
        return ProbeSupport.listPlaywrightBrowsers(cacheDir);
    }

    static String firstNonEmptyLine(@Nullable String text) {
        return ProbeSupport.firstNonEmptyLine(text);
    }

    private static String readSmallQuiet(Path p) {
        if (!Files.isRegularFile(p) || Files.isSymbolicLink(p)) {
            return "";
        }
        try {
            return Files.readString(p, StandardCharsets.UTF_8);
        } catch (IOException e) {
            return "";
        }
    }
}
