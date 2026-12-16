package com.shaft.dashboard.internal;

import com.shaft.dashboard.catalog.SuiteCatalog;
import com.shaft.dashboard.cloud.PureJavaAppValidator;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.WorkspaceRegistry;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.CronExpression;
import com.shaft.dashboard.scheduler.ScheduleManager;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.server.AuthProviderFactory;
import com.shaft.dashboard.server.DashboardServer;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.PrintWriter;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Built-in self-check invoked via {@code --self-test} to verify HTTP security, CSRF protection,
 * 1 MB POST cap, attachment containment, YAML config validation, secrets hygiene, app validation,
 * dynamic catalog discovery, cron parsing, and result diffing in an isolated temporary directory.
 */
public final class DashboardSelfCheck {

    private DashboardSelfCheck() {
        throw new IllegalStateException("Utility class");
    }

    public static int run(Path repoRoot, boolean json, PrintWriter out, PrintWriter err) {
        List<Map<String, Object>> checks = new ArrayList<>();
        Path tempDir = null;
        try {
            tempDir = Files.createTempDirectory("shaft-dashboard-selftest-");
            seedSampleRepo(tempDir);
            runHttpSecurityChecks(tempDir, checks);
            runConfigAndSecretsChecks(tempDir, checks);
            runAppValidatorChecks(tempDir, checks);
            runSchedulerAndCronChecks(tempDir, checks);
            runResultAndDiffChecks(tempDir, checks);
            runCatalogChecks(repoRoot, tempDir, checks);

            boolean passed = checks.stream().allMatch(c -> Boolean.TRUE.equals(c.get("passed")));
            emitSummary(json, passed, checks, out);
            return passed ? 0 : 1;
        } catch (Exception e) {
            err.println("Dashboard self-test failed: " + e.getMessage());
            return 1;
        } finally {
            cleanupTemp(tempDir);
        }
    }

    private static void seedSampleRepo(Path root) throws IOException {
        Files.writeString(root.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path resDir = root.resolve("src/test/resources");
        Files.createDirectories(resDir);
        Files.writeString(resDir.resolve("smoke.xml"),
                "<suite name=\"Smoke Suite\"><test name=\"Smoke\"/></suite>", StandardCharsets.UTF_8);
        Path javaDir = root.resolve("src/test/java/demo");
        Files.createDirectories(javaDir);
        Files.writeString(javaDir.resolve("SampleTest.java"),
                "package demo; import org.testng.annotations.Test; public class SampleTest { @Test public void ok() {} }",
                StandardCharsets.UTF_8);
        Path allureDir = root.resolve("allure-results");
        Files.createDirectories(allureDir);
        Files.writeString(allureDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"ok\",\"fullName\":\"demo.SampleTest.ok\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("sample.txt"), "hello shaft", StandardCharsets.UTF_8);
        Files.writeString(root.resolve("shaft-dashboard.yaml"), """
                version: 1
                project:
                  name: SelfTest Project
                brand:
                  accentColor: "#0EA5E9"
                """, StandardCharsets.UTF_8);
    }

    private static void runHttpSecurityChecks(Path root, List<Map<String, Object>> checks) throws Exception {
        boolean failClosed = false;
        try {
            AuthProviderFactory.validateAndBuild("0.0.0.0", "loopback", null);
        } catch (IllegalArgumentException expected) {
            failClosed = true;
        }
        checks.add(check("fail_closed_non_loopback_guard", failClosed));

        DashboardServer server = new DashboardServer(
                root, new WorkspaceRegistry(root.resolve(".shaft-dashboard/workspaces.json")));
        int port = server.start(0);
        try {
            HttpClient http = HttpClient.newHttpClient();
            HttpResponse<String> html = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("http_index_token", html.statusCode() == 200
                    && html.body().contains(server.getSessionToken())
                    && "DENY".equals(html.headers().firstValue("X-Frame-Options").orElse(""))));

            HttpResponse<String> noCsrf = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .POST(HttpRequest.BodyPublishers.ofString("{}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("csrf_post_rejects_403", noCsrf.statusCode() == 403));

            HttpResponse<String> validPost = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString("{\"testScope\":\"all\"}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("csrf_post_accepts_200", validPost.statusCode() == 200));

            String largeBody = "{\"x\":\"" + "a".repeat(1_050_000) + "\"}";
            HttpResponse<String> tooLarge = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString(largeBody))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("post_1mb_limit_413", tooLarge.statusCode() == 413));

            HttpResponse<String> traversal = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=../pom.xml")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("attachment_traversal_403", traversal.statusCode() == 403));

            HttpResponse<String> safeAtt = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=sample.txt")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("attachment_csp_sandbox", safeAtt.statusCode() == 200
                    && safeAtt.headers().firstValue("Content-Security-Policy").orElse("").contains("sandbox")));

            HttpResponse<String> cfgRes = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/config")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            checks.add(check("config_endpoint_200", cfgRes.statusCode() == 200
                    && cfgRes.body().contains("#0EA5E9")));
        } finally {
            server.stop();
        }
    }

    private static void runConfigAndSecretsChecks(Path root, List<Map<String, Object>> checks) throws IOException {
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(root);
        checks.add(check("yaml_config_loader",
                "SelfTest Project".equals(cfg.projectName())
                        && "#0EA5E9".equals(cfg.brand().accentColor())));

        String sampleVal = "fixture_" + "check_" + "value";
        SecretsStore store = new SecretsStore(root);
        store.updateSecrets(Map.of("BROWSERSTACK_ACCESS_KEY", sampleVal));
        String statusJson = DashboardJson.stringify(store.getMaskedStatus());
        boolean crlfRejected = false;
        try {
            store.updateSecrets(Map.of("BAD_KEY", "line1\r\nline2"));
        } catch (IllegalArgumentException expected) {
            crlfRejected = true;
        }
        checks.add(check("secrets_masking_and_crlf",
                !statusJson.contains(sampleVal)
                        && store.redact("payload " + sampleVal).contains("***")
                        && crlfRejected));
    }

    private static void runAppValidatorChecks(Path root, List<Map<String, Object>> checks) throws IOException {
        Path apk = root.resolve("sample.apk");
        try (ZipOutputStream zos = new ZipOutputStream(Files.newOutputStream(apk))) {
            zos.putNextEntry(new ZipEntry("AndroidManifest.xml"));
            zos.write("manifest".getBytes(StandardCharsets.UTF_8));
            zos.closeEntry();
            zos.putNextEntry(new ZipEntry("lib/arm64-v8a/libapp.so"));
            zos.write(new byte[]{1, 2});
            zos.closeEntry();
        }
        var res = PureJavaAppValidator.validate(apk, "android", true);
        checks.add(check("pure_java_app_validator", res.valid() && "android".equals(res.detectedOs())));
    }

    private static void runSchedulerAndCronChecks(Path root, List<Map<String, Object>> checks) throws IOException {
        CronExpression cron = CronExpression.parse("15 2 * * MON-FRI");
        List<ZonedDateTime> next = cron.nextN(ZonedDateTime.of(2026, 12, 14, 1, 0, 0, 0, ZoneId.of("UTC")), 2);
        checks.add(check("cron_parse_and_next", next.size() == 2 && next.getFirst().getHour() == 2));

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(root);
        TestRunner runner = new TestRunner(root, streamer);
        ScheduleManager mgr = new ScheduleManager(root, runner, streamer, new ResultInspector(root));
        Map<String, Object> saved = mgr.upsertSchedule(Map.of(
                "name", "Nightly Smoke",
                "scheduleType", "nightly",
                "timeOfDay", "02:00",
                "runConfig", Map.of("testScope", "all")));
        checks.add(check("schedule_persist", Boolean.TRUE.equals(saved.get("saved"))
                && Files.isRegularFile(root.resolve(".shaft-dashboard/schedules.json"))));
    }

    private static void runResultAndDiffChecks(Path root, List<Map<String, Object>> checks) throws IOException {
        Path archiveDir = root.resolve("target/run-archive/20261214-000000-000-all-web/allure-results");
        Files.createDirectories(archiveDir);
        Files.writeString(archiveDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"ok\",\"fullName\":\"demo.SampleTest.ok\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);
        ResultInspector inspector = new ResultInspector(root);
        Map<String, Object> diff = inspector.diffRuns("20261214-000000-000-all-web", "current");
        List<?> fixed = (List<?>) diff.get("fixed");
        checks.add(check("result_diff_fixed", fixed != null && fixed.size() == 1));
    }

    private static void runCatalogChecks(Path repoRoot, Path tempDir, List<Map<String, Object>> checks)
            throws IOException {
        Map<String, Object> cat = new SuiteCatalog(tempDir).buildCatalog();
        int suites = DashboardJson.intVal(cat.get("totalSuites"), 0);
        int classes = DashboardJson.intVal(cat.get("totalTestClasses"), 0);
        checks.add(check("catalog_dynamic_scan", suites >= 1 && classes >= 1));
        checks.add(check("repo_root_accessible", Files.isDirectory(repoRoot)));
        checks.add(check("json_utf8_bom_parse",
                "ok".equals(DashboardJson.parseObject("\uFEFF{\"v\":\"ok\"}").get("v"))));
        checks.add(check("ios_platform_normalize",
                "ios".equals(DashboardRunValidator.normalizePlatform("iPhone"))));

        DashboardProcessStreamer crStreamer = new DashboardProcessStreamer(tempDir);
        DashboardProcessStreamer.TaskInfo crTask = new DashboardProcessStreamer.TaskInfo("self-cr", "CR", "setup");
        DashboardProcessStreamer.consumeStreamWithCrCoalescing(
                new java.io.ByteArrayInputStream("10%\r100%\nOK\n".getBytes(StandardCharsets.UTF_8)),
                () -> false,
                () -> { },
                (line, replace) -> crStreamer.emitTaskLine(crTask, line, replace));
        checks.add(check("stream_cr_coalesce", List.of("100%", "OK").equals(crTask.snapshotLines())));
    }

    private static Map<String, Object> check(String name, boolean passed) {
        Map<String, Object> row = new LinkedHashMap<>();
        row.put("name", name);
        row.put("passed", passed);
        return row;
    }

    private static void emitSummary(
            boolean json, boolean passed, List<Map<String, Object>> checks, PrintWriter out) {
        if (json) {
            out.println(DashboardJson.pretty(Map.of("passed", passed, "checks", checks)));
        } else {
            for (Map<String, Object> c : checks) {
                out.println((Boolean.TRUE.equals(c.get("passed")) ? "[PASS] " : "[FAIL] ") + c.get("name"));
            }
            out.println("Self-test " + (passed ? "PASSED" : "FAILED") + " (" + checks.size() + " checks)");
        }
        out.flush();
    }

    private static void cleanupTemp(@Nullable Path tempDir) {
        if (tempDir == null || !Files.exists(tempDir)) {
            return;
        }
        try (var walk = Files.walk(tempDir)) {
            for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
                Files.deleteIfExists(p);
            }
        } catch (IOException ignored) {
            // Best-effort temp cleanup.
        }
    }
}
