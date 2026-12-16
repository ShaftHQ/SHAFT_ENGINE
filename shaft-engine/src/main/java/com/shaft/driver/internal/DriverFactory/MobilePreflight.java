package com.shaft.driver.internal.DriverFactory;

import com.shaft.infrastructure.AndroidAvdMetadata;
import com.shaft.infrastructure.ShaftCachePaths;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.SessionNotCreatedException;

import java.io.IOException;
import java.io.InputStream;
import java.net.ConnectException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.regex.Pattern;

/**
 * Cheap checks before the first native mobile driver (#7291, #7284): Appium {@code /status} is ready,
 * the local device finished booting, and the device resolves each host in
 * {@code mobile_preflightResolveHosts}. A failure throws one clear {@code Preflight:} message, which
 * {@link com.shaft.listeners.internal.InfraFailureGuard} classifies as infrastructure (no retries).
 */
final class MobilePreflight {
    private static final Pattern READY_TRUE = Pattern.compile("\"ready\"\\s*:\\s*true");
    private static final Pattern READY_FALSE = Pattern.compile("\"ready\"\\s*:\\s*false");
    private static final Pattern SAFE_HOST = Pattern.compile("[A-Za-z0-9.-]{1,253}");
    private static final java.util.Map<String, Resolution> PASSED = new java.util.concurrent.ConcurrentHashMap<>();

    /** Runs a command and returns its combined output, or empty when it cannot run. */
    interface CommandRunner {
        Optional<String> run(String... command);
    }

    /** Fetches a URL and returns the status code and body. */
    interface StatusFetcher {
        Response fetch(URI uri) throws IOException;
    }

    record Response(int statusCode, String body) {
    }

    record Resolution(String udid, String deviceName, String platformVersion) {
        static final Resolution EMPTY = new Resolution("", "", "");
    }

    private MobilePreflight() {
        throw new IllegalStateException("Utility class");
    }

    static void beforeSession(String appiumUrl, String udid, String resolveHosts) {
        beforeSession(appiumUrl, "", udid, "", "", "", "", resolveHosts);
    }

    @SuppressWarnings("PMD.ExcessiveParameterList")
    static Resolution beforeSession(
            String appiumUrl,
            String platformName,
            String udid,
            String deviceName,
            String avdName,
            String platformVersion,
            String appPath,
            String resolveHosts) {
        String key = String.join("|",
                String.valueOf(appiumUrl), String.valueOf(platformName), String.valueOf(udid),
                String.valueOf(deviceName), String.valueOf(avdName), String.valueOf(platformVersion),
                String.valueOf(appPath), String.valueOf(resolveHosts));
        Resolution cached = PASSED.get(key);
        if (cached != null) {
            return cached;
        }
        Resolution resolved = check(appiumUrl, platformName, udid, deviceName, avdName, platformVersion,
                appPath, resolveHosts, MobilePreflight::fetchStatus, MobilePreflight::runCommand);
        PASSED.put(key, resolved);
        return resolved;
    }

    static void check(String appiumUrl, String udid, String resolveHosts, StatusFetcher fetcher, CommandRunner runner) {
        check(appiumUrl, "", udid, "", "", "", "", resolveHosts, fetcher, runner);
    }

    @SuppressWarnings("PMD.ExcessiveParameterList")
    static Resolution check(
            String appiumUrl,
            String platformName,
            String udid,
            String deviceName,
            String avdName,
            String platformVersion,
            String appPath,
            String resolveHosts,
            StatusFetcher fetcher,
            CommandRunner runner) {
        String endpoint = appiumUrl == null ? "" : appiumUrl.trim();
        if (endpoint.isEmpty()) {
            return Resolution.EMPTY;
        }
        if ("local".equalsIgnoreCase(endpoint)
                || "http://local".equalsIgnoreCase(endpoint.replaceAll("/+$", ""))
                || "https://local".equalsIgnoreCase(endpoint.replaceAll("/+$", ""))) {
            throw fail("executionAddress='local' resolved to '" + endpoint
                    + "', which is not a reachable Appium URL. Set executionAddress=http://127.0.0.1:4723 (or 127.0.0.1:4723).");
        }
        URI statusUri = URI.create(endpoint.replaceAll("/+$", "") + "/status");
        checkAppiumStatus(statusUri, DriverFactoryHelper.redactUriCredentials(endpoint), fetcher);
        if (isLocal(statusUri)) {
            return checkLocalDevice(platformName, udid, deviceName, avdName, platformVersion, appPath, resolveHosts, runner);
        }
        return Resolution.EMPTY;
    }

    private static void checkAppiumStatus(URI statusUri, String redacted, StatusFetcher fetcher) {
        try {
            Response response = fetcher.fetch(statusUri);
            if (reportsNotReady(response)) {
                throw fail("Appium is not ready at " + redacted + " (/status reports ready=false).");
            }
        } catch (ConnectException e) {
            throw fail("Appium is not reachable at " + redacted + ": start Appium or fix executionAddress.");
        } catch (IOException | IllegalArgumentException e) {
            ReportManagerHelper.logDiscrete("Mobile preflight could not read Appium /status: " + e.getMessage(), Level.DEBUG);
        }
    }

    private static boolean reportsNotReady(Response response) {
        return response.statusCode() == 200 && READY_FALSE.matcher(response.body()).find()
                && !READY_TRUE.matcher(response.body()).find();
    }

    private static Resolution checkLocalDevice(
            String platformName,
            String udid,
            String deviceName,
            String avdName,
            String platformVersion,
            String appPath,
            String resolveHosts,
            CommandRunner runner) {
        if (isIosTarget(platformName, appPath)) {
            return checkLocalIosDevice(udid, deviceName, platformVersion, appPath, runner);
        }
        if (!isAndroidOrUnspecifiedTarget(platformName)) {
            return Resolution.EMPTY;
        }
        String trimmedUdid = udid == null ? "" : udid.trim();
        Optional<String> devices = runner.run(with(adbPrefix(trimmedUdid), "devices"));
        if (devices.isEmpty()) {
            return Resolution.EMPTY; // no adb (iOS or remote device): nothing more to check locally
        }
        String effectiveUdid = resolveEffectiveAndroidUdid(trimmedUdid, avdName, deviceName, devices.get(), runner);
        if (!connectedDevice(devices.get(), effectiveUdid)) {
            throw fail("Appium /status is ready but no Android device is connected"
                    + deviceLabelSuffix(effectiveUdid) + ".");
        }
        diagnoseAndHealAvdTargetZero(avdName, deviceName);
        verifyAndroidBootAndDns(adbPrefix(effectiveUdid), effectiveUdid, resolveHosts, runner);
        return new Resolution(effectiveUdid, "", "");
    }

    private static boolean isIosTarget(String platformName, String appPath) {
        if (MobilePlatformResolver.isIosAlias(platformName)) {
            return true;
        }
        return (platformName == null || platformName.isBlank())
                && MobilePlatformResolver.isIosAppReference(appPath);
    }

    private static boolean isAndroidOrUnspecifiedTarget(String platformName) {
        if (platformName == null || platformName.isBlank()) {
            return true;
        }
        return "android".equalsIgnoreCase(platformName.trim());
    }

    private static void diagnoseAndHealAvdTargetZero(String avdName, String deviceName) {
        String candidate = resolveCandidateAvdName(avdName, deviceName);
        if (candidate.isEmpty() || candidate.startsWith("emulator-")) {
            return;
        }
        for (Path avdHome : collectAvdHomes()) {
            healAvdHomeTargetZero(avdHome, candidate);
        }
    }

    private static String resolveCandidateAvdName(String avdName, String deviceName) {
        if (avdName != null && !avdName.isBlank()) {
            return avdName.trim();
        }
        return deviceName != null ? deviceName.trim() : "";
    }

    private static List<Path> collectAvdHomes() {
        List<Path> avdHomes = new ArrayList<>();
        String envAvdHome = System.getenv("ANDROID_AVD_HOME");
        if (envAvdHome != null && !envAvdHome.isBlank()) {
            avdHomes.add(Path.of(envAvdHome));
        }
        String userHome = System.getProperty("user.home", "");
        if (!userHome.isBlank()) {
            avdHomes.add(Path.of(userHome).resolve(".android").resolve("avd"));
        }
        avdHomes.add(ShaftCachePaths.current().tools().resolve("android-avd"));
        return avdHomes;
    }

    private static void healAvdHomeTargetZero(Path avdHome, String candidate) {
        if (!Files.isDirectory(avdHome)) {
            return;
        }
        try {
            AndroidAvdMetadata.AvdTargetHealResult result = AndroidAvdMetadata.healTargetZero(avdHome, candidate);
            if (result.healed()) {
                ReportManagerHelper.logDiscrete(
                        "Preflight warning: AVD '" + candidate + "' had target=android-0 in " + avdHome
                                + "; self-healed to target=" + result.resolvedTarget() + ".",
                        Level.WARN);
            } else if (!result.warning().isBlank()) {
                ReportManagerHelper.logDiscrete("Preflight warning: " + result.warning(), Level.WARN);
            }
        } catch (IOException e) {
            ReportManagerHelper.logDiscrete(
                    "Could not inspect AVD metadata for '" + candidate + "': " + e.getMessage(), Level.DEBUG);
        }
    }

    private static List<String> adbPrefix(String udid) {
        return udid.isEmpty() ? List.of("adb") : List.of("adb", "-s", udid);
    }

    private static String deviceLabelSuffix(String udid) {
        return udid.isEmpty() ? "" : " for " + udid;
    }

    private static String resolveEffectiveAndroidUdid(
            String trimmedUdid, String avdName, String deviceName, String devicesOutput, CommandRunner runner) {
        if (!trimmedUdid.isEmpty()) {
            return trimmedUdid;
        }
        String requestedAvd = (avdName != null && !avdName.isBlank()) ? avdName : deviceName;
        if (requestedAvd == null || requestedAvd.isBlank()) {
            return "";
        }
        return AndroidAvdReconciler.reconcileSerial(devicesOutput, requestedAvd, runner).orElse("");
    }

    private static void verifyAndroidBootAndDns(
            List<String> adb, String effectiveUdid, String resolveHosts, CommandRunner runner) {
        String label = effectiveUdid.isEmpty() ? "(default)" : effectiveUdid;
        Optional<String> bootOutput = runner.run(with(adb, "shell", "getprop", "sys.boot_completed"));
        if (bootOutput.isEmpty()) {
            return;
        }
        String boot = bootOutput.get().trim();
        if (!"1".equals(boot)) {
            throw fail("device " + label + " has not finished booting (sys.boot_completed=" + boot + ").");
        }
        verifyPackageManagerReady(adb, label, runner);
        verifyDeviceProvisioned(adb, label, runner);
        verifyResolveHosts(adb, resolveHosts, runner);
    }

    private static void verifyPackageManagerReady(List<String> adb, String label, CommandRunner runner) {
        Optional<String> pmOutput = runner.run(with(adb, "shell", "pm", "path", "android"));
        if (pmOutput.isEmpty() || !pmOutput.get().contains("package:")) {
            String detail = pmOutput.map(String::trim).orElse("");
            throw fail("device " + label + " PackageManager is not ready yet (pm path android returned '"
                    + detail + "').");
        }
    }

    private static void verifyDeviceProvisioned(List<String> adb, String label, CommandRunner runner) {
        Optional<String> provisionedOutput = runner.run(with(adb, "shell", "settings", "get", "global",
                "device_provisioned"));
        if (provisionedOutput.isEmpty()) {
            return;
        }
        String provisioned = provisionedOutput.get().trim();
        if ("0".equals(provisioned)) {
            throw fail("device " + label
                    + " has not finished provisioning (settings get global device_provisioned=0).");
        }
        if (!"1".equals(provisioned) && !isUnsupportedSettingsOutput(provisioned)) {
            throw fail("device " + label
                    + " is not ready yet (settings get global device_provisioned=" + provisioned + ").");
        }
    }

    private static void verifyResolveHosts(List<String> adb, String resolveHosts, CommandRunner runner) {
        for (String host : hosts(resolveHosts)) {
            checkResolves(adb, host, runner);
        }
    }

    private static boolean isUnsupportedSettingsOutput(String provisioned) {
        if (provisioned.equalsIgnoreCase("null")) {
            return true;
        }
        String lower = provisioned.toLowerCase(Locale.ROOT);
        return lower.contains("not found")
                || lower.contains("can't find service")
                || lower.contains("unknown command")
                || lower.contains("usage:");
    }

    private static Resolution checkLocalIosDevice(
            String udid, String deviceName, String platformVersion, String appPath, CommandRunner runner) {
        IosMobilePreflight.verifyXcodeReady(runner);
        IosMobilePreflight.validateAppBundlePath(appPath, udid, runner);
        Optional<IosMobilePreflight.SimulatorSelection> resolved =
                IosMobilePreflight.resolveAvailableSimulator(deviceName, platformVersion, udid, runner);
        if (resolved.isEmpty()) {
            return Resolution.EMPTY;
        }
        var sel = resolved.get();
        return new Resolution(sel.udid(), sel.name(), sel.platformVersion());
    }

    private static void checkResolves(List<String> adb, String host, CommandRunner runner) {
        Optional<String> ping = runner.run(with(adb, "shell", "ping -c1 -W1 " + host));
        // #7284: the PING header proves DNS resolution; the exit code does not (ICMP replies can drop).
        if (ping.isEmpty() || !resolved(ping.get(), host)) {
            throw fail("the device cannot resolve " + host + ". On an emulator, restart it with "
                    + "-dns-server <gateway> (see broken DNSSEC on validating resolvers).");
        }
    }

    static boolean connectedDevice(String adbDevicesOutput, String udid) {
        String wanted = udid == null ? "" : udid.trim();
        if (adbDevicesOutput == null) {
            return false;
        }
        for (String line : adbDevicesOutput.lines().toList()) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("List of devices")) {
                continue;
            }
            // A non-zero limit keeps Error Prone StringSplitter off this parse.
            String[] parts = trimmed.split("\\s+", -1);
            if (parts.length < 2 || !"device".equals(parts[1])) {
                continue;
            }
            if (wanted.isEmpty() || parts[0].equals(wanted)) {
                return true;
            }
        }
        return false;
    }

    static boolean resolved(String pingOutput, String host) {
        return pingOutput.lines().anyMatch(line -> line.startsWith("PING " + host + " ("));
    }

    static List<String> hosts(String resolveHosts) {
        List<String> hosts = new ArrayList<>();
        if (resolveHosts == null) {
            return hosts;
        }
        for (String host : resolveHosts.split(",", -1)) {
            String trimmed = host.trim();
            if (trimmed.isEmpty()) {
                continue;
            }
            if (!SAFE_HOST.matcher(trimmed).matches()) {
                throw fail("mobile_preflightResolveHosts holds an invalid host name: " + trimmed);
            }
            hosts.add(trimmed);
        }
        return hosts;
    }

    private static boolean isLocal(URI uri) {
        String host = uri.getHost() == null ? "" : uri.getHost().toLowerCase(Locale.ROOT);
        return host.equals("localhost") || host.equals("127.0.0.1") || host.equals("[::1]") || host.equals("::1");
    }

    private static String[] with(List<String> prefix, String... rest) {
        List<String> all = new ArrayList<>(prefix);
        all.addAll(List.of(rest));
        return all.toArray(String[]::new);
    }

    static SessionNotCreatedException fail(String reason) {
        String message = "Preflight: " + reason;
        ReportManagerHelper.logDiscrete(message, Level.ERROR);
        return new SessionNotCreatedException(message);
    }

    static Response fetchStatus(URI uri) throws IOException {
        try (HttpClient client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build()) {
            HttpResponse<String> response = client.send(HttpRequest.newBuilder(uri).timeout(Duration.ofSeconds(10)).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            return new Response(response.statusCode(), response.body());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException("Interrupted while reading " + uri, e);
        }
    }

    static Optional<String> runCommand(String... command) {
        return runCommand(Duration.ofSeconds(15), command);
    }

    static Optional<String> runCommand(Duration timeout, String... command) {
        Process process = null;
        CompletableFuture<byte[]> outputFuture = null;
        try {
            process = new ProcessBuilder(command).redirectErrorStream(true).start();
            process.getOutputStream().close();
            InputStream stdout = process.getInputStream();
            outputFuture = CompletableFuture.supplyAsync(() -> {
                try (stdout) {
                    return stdout.readAllBytes();
                } catch (IOException e) {
                    throw new java.io.UncheckedIOException(e);
                }
            });
            long timeoutMillis = Math.max(1L, timeout.toMillis());
            if (!process.waitFor(timeoutMillis, TimeUnit.MILLISECONDS)) {
                process.destroyForcibly();
                outputFuture.cancel(true);
                return Optional.of("");
            }
            byte[] outputBytes = outputFuture.get(1L, TimeUnit.SECONDS);
            return Optional.of(new String(outputBytes, StandardCharsets.UTF_8));
        } catch (IOException e) {
            return Optional.empty();
        } catch (InterruptedException e) {
            if (process != null) {
                process.destroyForcibly();
            }
            if (outputFuture != null) {
                outputFuture.cancel(true);
            }
            Thread.currentThread().interrupt();
            return Optional.empty();
        } catch (ExecutionException | TimeoutException e) {
            if (process != null) {
                process.destroyForcibly();
            }
            if (outputFuture != null) {
                outputFuture.cancel(true);
            }
            return Optional.of("");
        }
    }
}
