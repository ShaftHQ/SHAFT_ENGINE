package com.shaft.commandline.dashboard;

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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Built-in self-check invoked via {@code shaft-cli dashboard --self-test} to verify HTTP security,
 * CSRF protection, 1 MB POST cap, attachment containment, dynamic catalog discovery, cron parsing,
 * and result diffing in an isolated temporary directory.
 */
final class DashboardSelfCheck {

    private DashboardSelfCheck() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Runs all dashboard self-checks and writes a human-readable or JSON report.
     *
     * @param repoRoot target repository root
     * @param json     when {@code true}, prints machine-readable JSON
     * @param out      standard output writer
     * @param err      error output writer
     * @return {@code 0} when all checks pass, {@code 1} otherwise
     */
    static int run(Path repoRoot, boolean json, PrintWriter out, PrintWriter err) {
        List<Map<String, Object>> checks = new ArrayList<>();
        Path tempDir = null;
        try {
            tempDir = Files.createTempDirectory("shaft-dashboard-selftest-");
            seedSampleRepo(tempDir);
            runHttpSecurityChecks(tempDir, checks);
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
    }

    private static void runHttpSecurityChecks(Path root, List<Map<String, Object>> checks) throws Exception {
        DashboardServer server = new DashboardServer(root);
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
        } finally {
            server.stop();
        }
    }

    private static void runSchedulerAndCronChecks(Path root, List<Map<String, Object>> checks) throws IOException {
        DashboardCronExpression cron = DashboardCronExpression.parse("15 2 * * MON-FRI");
        List<ZonedDateTime> next = cron.nextN(ZonedDateTime.of(2026, 12, 14, 1, 0, 0, 0, ZoneId.of("UTC")), 2);
        checks.add(check("cron_parse_and_next", next.size() == 2 && next.get(0).getHour() == 2));

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(root);
        DashboardTestRunner runner = new DashboardTestRunner(root, streamer);
        DashboardScheduleManager mgr = new DashboardScheduleManager(
                root, runner, streamer, new DashboardResultInspector(root));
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
        DashboardResultInspector inspector = new DashboardResultInspector(root);
        Map<String, Object> diff = inspector.diffRuns("20261214-000000-000-all-web", "current");
        List<?> fixed = (List<?>) diff.get("fixed");
        checks.add(check("result_diff_fixed", fixed != null && fixed.size() == 1));
    }

    private static void runCatalogChecks(Path repoRoot, Path tempDir, List<Map<String, Object>> checks) {
        Map<String, Object> cat = new DashboardSuiteCatalog(tempDir).buildCatalog();
        int suites = DashboardJson.intVal(cat.get("totalSuites"), 0);
        int classes = DashboardJson.intVal(cat.get("totalTestClasses"), 0);
        checks.add(check("catalog_dynamic_scan", suites >= 1 && classes >= 1));
        checks.add(check("repo_root_accessible", Files.isDirectory(repoRoot)));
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

    private static void cleanupTemp(@org.jspecify.annotations.Nullable Path tempDir) {
        if (tempDir == null || !Files.exists(tempDir)) {
            return;
        }
        try (var walk = Files.walk(tempDir)) {
            for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
                Files.deleteIfExists(p);
            }
        } catch (IOException ignored) {
            // Best-effort temp cleanup.
        }
    }
}
