package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.BufferedReader;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardServerApiRoutesTest {

    @Test
    void exercisesStaticGetAndPostApiRoutesEndToEnd(@TempDir Path repo) throws Exception {
        DashboardTestRunnerAndEngineTest.createFakeMavenWrapper(repo, true);
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allure.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"apiTest\",\"fullName\":\"com.example.Api.apiTest\",\"status\":\"passed\",\"start\":10,\"stop\":40}",
                StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("shot.png"), "pngdata", StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("trace.txt"), "trace line 1\ntrace line 2\n", StandardCharsets.UTF_8);

        Path arch = Files.createDirectories(repo.resolve("target/run-archive/20261214-010000-000-all-web/allure-results"));
        Files.writeString(arch.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"apiTest\",\"status\":\"failed\"}", StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(repo);
        int port = server.start(0);
        String token = server.getSessionToken();
        HttpClient http = HttpClient.newHttpClient();
        try {
            // Static assets + traversal + method not allowed
            for (String p : new String[]{"/styles.css", "/api.js", "/app.js", "/runner.js", "/results.js", "/pipelines.js"}) {
                HttpResponse<String> r = get(http, port, p);
                assertEquals(200, r.statusCode(), p);
            }
            assertEquals(404, get(http, port, "/does-not-exist.js").statusCode());
            assertEquals(400, get(http, port, "/..%2Fsecret.txt").statusCode());
            assertEquals(405, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/styles.css"))
                            .POST(HttpRequest.BodyPublishers.noBody()).build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Missing allure report returns 404 before creation
            assertEquals(404, get(http, port, "/api/results/allure-report").statusCode());

            // Core & Results GET routes
            assertEquals(200, get(http, port, "/api/health").statusCode());
            assertEquals(200, get(http, port, "/api/system?fast=1").statusCode());
            assertEquals(200, get(http, port, "/api/catalog").statusCode());
            assertEquals(200, get(http, port, "/api/runner/progress").statusCode());
            assertEquals(200, get(http, port, "/api/tasks").statusCode());
            assertEquals(404, get(http, port, "/api/tasks/missing").statusCode());
            assertEquals(200, get(http, port, "/api/results?status=all&page=1&pageSize=10").statusCode());
            assertEquals(200, get(http, port, "/api/results/archives").statusCode());
            assertEquals(200, get(http, port, "/api/results/diff?base=20261214-010000-000-all-web&head=current").statusCode());
            assertEquals(400, get(http, port, "/api/results/diff?base=&head=current").statusCode());
            assertEquals(200, get(http, port, "/api/results/export?format=md").statusCode());
            assertEquals(200, get(http, port, "/api/results/export?format=csv").statusCode());
            assertEquals(400, get(http, port, "/api/results/export?format=xml").statusCode());
            assertEquals(200, get(http, port, "/api/results/attachment?file=shot.png").statusCode());
            assertEquals(200, get(http, port, "/api/results/attachment?file=trace.txt").statusCode());
            assertEquals(403, get(http, port, "/api/results/attachment?file=secrets.properties").statusCode());
            assertEquals(404, get(http, port, "/api/unknown").statusCode());

            // Pipelines lifecycle over HTTP POST + GET
            assertEquals(200, get(http, port, "/api/schedules").statusCode());
            String pipeBody = "{\"id\":\"api-pipe\",\"name\":\"API Pipe\",\"scheduleType\":\"cron\",\"cronExpression\":\"0 4 * * *\",\"runConfig\":{\"testScope\":\"all\"}}";
            assertEquals(200, post(http, port, token, "/api/schedules", pipeBody).statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-os?id=api-pipe").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-bundle").statusCode());
            assertEquals(404, get(http, port, "/api/schedules/digest?id=api-pipe").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/preview", pipeBody).statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/toggle", "{\"id\":\"api-pipe\",\"enabled\":false}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/clone", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/preflight", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/scheduler-state", "{\"paused\":true}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/dequeue", "{\"id\":\"api-pipe\",\"clearAll\":true}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/clear-history", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/delete", "{\"id\":\"api-pipe\"}").statusCode());

            // Runner & archive POST routes + error codes
            assertEquals(200, post(http, port, token, "/api/runner/batch/preview",
                    "{\"batchItems\":[\"com.example.Smoke\"]}").statusCode());
            assertEquals(200, post(http, port, token, "/api/runner/stop", "{\"taskId\":\"missing\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/results/archives/prune", "{\"keep\":10}").statusCode());
            assertEquals(404, post(http, port, token, "/api/results/open-allure", "{}").statusCode());
            assertEquals(400, post(http, port, token, "/api/runner/preview", "{not-json").statusCode());
            assertEquals(404, post(http, port, token, "/api/unknown", "{}").statusCode());

            // Oversized > 128 KB text attachment truncation + error branches + SSE + digest download + allure-build
            Files.writeString(allure.resolve("big.log"), "x".repeat(135_000), StandardCharsets.UTF_8);
            HttpResponse<String> truncAtt = get(http, port, "/api/results/attachment?file=big.log");
            assertEquals(200, truncAtt.statusCode());
            assertEquals("true", truncAtt.headers().firstValue("X-Attachment-Truncated").orElse(""));
            assertEquals(404, get(http, port, "/api/results/attachment?file=missing.png").statusCode());
            assertEquals(400, get(http, port, "/api/results/attachment").statusCode());

            // Pre-populate digest file and openable Allure HTML
            Path schedReport = Files.createDirectories(repo.resolve("target/scheduled-reports"));
            Files.writeString(schedReport.resolve("api-pipe-latest.md"), "# Digest\nPASSED\n", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/schedules/digest?id=api-pipe").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/digest?id=api-pipe&download=1").statusCode());

            Path allureHtml = Files.createDirectories(repo.resolve("target/allure-report"));
            Files.writeString(allureHtml.resolve("index.html"), "<html>ok</html>", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/results/allure-report").statusCode());
            assertEquals(200, post(http, port, token, "/api/results/open-allure", "{}").statusCode());
            assertEquals(403, get(http, port, "/api/results/attachment?file=blocked-token.txt").statusCode());

            HttpResponse<String> buildRes = post(http, port, token, "/api/results/allure-build", "{}");
            assertEquals(200, buildRes.statusCode());
            Map<String, Object> buildMap = DashboardJson.parseObject(buildRes.body());
            assertEquals(200, get(http, port, "/api/tasks/" + buildMap.get("taskId")).statusCode());

            // Archived results/export/attachment + runner start/stop routes
            assertEquals(200, get(http, port, "/api/results?archive=20261214-010000-000-all-web").statusCode());
            assertEquals(200, get(http, port, "/api/results/export?archive=20261214-010000-000-all-web&format=md").statusCode());
            Files.writeString(arch.resolve("arch.jpg"), "jpg", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/results/attachment?archive=20261214-010000-000-all-web&file=arch.jpg").statusCode());
            HttpResponse<String> runRes = post(http, port, token, "/api/runner/start",
                    "{\"testScope\":\"all\",\"autoAllure\":false}");
            assertEquals(200, runRes.statusCode());
            String runTaskId = String.valueOf(DashboardJson.parseObject(runRes.body()).get("taskId"));
            assertEquals(200, post(http, port, token, "/api/runner/stop",
                    "{\"taskId\":\"" + runTaskId + "\"}").statusCode());

            assertEquals(400, post(http, port, token, "/api/schedules/import", "{\"pipelines\":[]}").statusCode());
            String exportedBundle = get(http, port, "/api/schedules/export-bundle").body();
            assertEquals(200, post(http, port, token, "/api/schedules/import", exportedBundle).statusCode());
            assertEquals(405, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("X-SHAFT-Token", token)
                            .DELETE().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            assertEquals(400, post(http, port, token, "/api/runner/rerun-failed", "{}").statusCode());
            assertEquals(400, post(http, port, token, "/api/schedules/trigger", "{\"id\":\"missing\"}").statusCode());

            // SSE stream connects with negative after, receives initial event(s), and closes cleanly
            HttpRequest sseReq = HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/logs/stream?after=-5"))
                    .GET().build();
            HttpResponse<InputStream> sseResp = http.send(sseReq, HttpResponse.BodyHandlers.ofInputStream());
            assertEquals(200, sseResp.statusCode());
            try (InputStream is = sseResp.body()) {
                byte[] buf = new byte[64];
                assertTrue(is.read(buf) >= 0);
            }
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/"))
                            .header("Origin", "https://evil.example").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Browser helper safe no-op in headless mode + BindException port fallback & idempotent stop
            DashboardServer.openBrowser(server.getUrl());
            assertTrue(server.getPort() > 0);
            DashboardServer busyFallback = new DashboardServer(repo);
            int fallbackPort = busyFallback.start(port);
            try {
                assertTrue(fallbackPort > 0 && fallbackPort != port);
            } finally {
                busyFallback.stop();
                busyFallback.stop();
            }
            assertEquals(200, get(http, port, "/api/system").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/digest?id=api-pipe&download=true").statusCode());
            Path suites = Files.createDirectories(repo.resolve("src/test/resources/suites"));
            Files.writeString(suites.resolve("smoke.xml"), "<suite name=\"Smoke\"/>", StandardCharsets.UTF_8);
            HttpResponse<String> batchRes = post(http, port, token, "/api/runner/batch/start",
                    "{\"batchItems\":[\"src/test/resources/suites/smoke.xml\"],\"autoAllure\":false}");
            assertEquals(200, batchRes.statusCode());
            String batchTaskId = String.valueOf(DashboardJson.parseObject(batchRes.body()).get("taskId"));
            HttpResponse<InputStream> batchSse = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/logs/stream?after=0"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofInputStream());
            try (BufferedReader sseReader = new BufferedReader(
                    new InputStreamReader(batchSse.body(), StandardCharsets.UTF_8))) {
                String line;
                while ((line = sseReader.readLine()) != null) {
                    if (line.contains(batchTaskId) && line.contains("\"end\"")) {
                        break;
                    }
                }
            }
        } finally {
            server.stop();
        }
    }

    private static HttpResponse<String> get(HttpClient http, int port, String path) throws Exception {
        return http.send(
                HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path)).GET().build(),
                HttpResponse.BodyHandlers.ofString());
    }

    private static HttpResponse<String> post(HttpClient http, int port, String token, String path, String body)
            throws Exception {
        return http.send(
                HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path))
                        .header("X-SHAFT-Token", token)
                        .POST(HttpRequest.BodyPublishers.ofString(body))
                        .build(),
                HttpResponse.BodyHandlers.ofString());
    }
}
