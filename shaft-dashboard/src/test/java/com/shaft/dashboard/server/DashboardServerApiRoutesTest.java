package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardServerApiRoutesTest {

    @Test
    void exercisesPhase1AndPhase2GetAndPostApiRoutesEndToEnd(@TempDir Path repo) throws Exception {
        createFakeMavenWrapper(repo);
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allure.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"apiTest\",\"fullName\":\"com.example.Api.apiTest\",\"status\":\"passed\",\"start\":10,\"stop\":40}",
                StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("shot.png"), "pngdata", StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("trace.txt"), "trace line 1\n", StandardCharsets.UTF_8);

        Path arch = Files.createDirectories(repo.resolve("target/run-archive/20261214-010000-000-all-web/allure-results"));
        Files.writeString(arch.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"apiTest\",\"status\":\"failed\"}", StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(repo);
        int port = server.start(0);
        String token = server.getSessionToken();
        HttpClient http = HttpClient.newHttpClient();
        try {
            for (String p : new String[]{"/styles.css", "/api.js", "/hud.js", "/app.js", "/runner.js", "/results.js", "/pipelines.js"}) {
                assertEquals(200, get(http, port, p).statusCode(), p);
            }
            assertEquals(404, get(http, port, "/does-not-exist.js").statusCode());
            assertEquals(400, get(http, port, "/..%2Fsecret.txt").statusCode());
            assertEquals(404, get(http, port, "/api/results/allure-report").statusCode());

            // Core + Phase 1 & 2 GET routes
            assertEquals(200, get(http, port, "/api/health").statusCode());
            assertEquals(200, get(http, port, "/api/config").statusCode());
            assertEquals(404, get(http, port, "/api/brand/logo").statusCode());
            assertEquals(200, get(http, port, "/api/system?fast=1").statusCode());
            assertEquals(200, get(http, port, "/api/catalog").statusCode());
            assertEquals(200, get(http, port, "/api/setup/guide").statusCode());
            assertEquals(200, get(http, port, "/api/runner/resolve-target?platform=ios&target=browserstack").statusCode());
            assertEquals(200, get(http, port, "/api/cloud/apps?provider=browserstack&os=ios").statusCode());
            assertEquals(200, get(http, port, "/api/secrets").statusCode());
            assertEquals(200, get(http, port, "/api/runner/progress").statusCode());
            assertEquals(200, get(http, port, "/api/tasks").statusCode());
            assertEquals(404, get(http, port, "/api/tasks/missing").statusCode());

            // Secrets POST & masked GET never exposes raw value
            HttpResponse<String> secSave = post(http, port, token, "/api/secrets", "{\"MY_API_KEY\":\"secret-xyz-999\"}");
            assertEquals(200, secSave.statusCode());
            assertFalse(secSave.body().contains("secret-xyz-999"));
            assertFalse(get(http, port, "/api/secrets").body().contains("secret-xyz-999"));

            // Matrix preview & start + SSE end wait
            HttpResponse<String> matPrev = post(http, port, token, "/api/runner/matrix/preview",
                    "{\"browsers\":[\"chrome\",\"firefox\"],\"targets\":[\"local\"],\"testScope\":\"all\"}");
            assertEquals(200, matPrev.statusCode());
            assertTrue(matPrev.body().contains("\"legCount\":2"));

            HttpResponse<String> matStart = post(http, port, token, "/api/runner/matrix/start",
                    "{\"browsers\":[\"chrome\"],\"targets\":[\"local\"],\"testScope\":\"all\",\"autoAllure\":false}");
            assertEquals(200, matStart.statusCode());
            String matrixTaskId = String.valueOf(DashboardJson.parseObject(matStart.body()).get("taskId"));

            HttpResponse<InputStream> sseResp = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/logs/stream?after=0")).GET().build(),
                    HttpResponse.BodyHandlers.ofInputStream());
            assertEquals(200, sseResp.statusCode());
            try (BufferedReader sseReader = new BufferedReader(
                    new InputStreamReader(sseResp.body(), StandardCharsets.UTF_8))) {
                String line;
                while ((line = sseReader.readLine()) != null) {
                    if (line.contains(matrixTaskId) && line.contains("\"end\"")) {
                        break;
                    }
                }
            }

            // Results, Diff, Export, Attachment, Allure build & open
            Files.writeString(allure.resolve("shot.png"), "pngdata", StandardCharsets.UTF_8);
            Files.writeString(allure.resolve("trace.txt"), "trace line 1\n", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/results?status=all&page=1&pageSize=10").statusCode());
            assertEquals(200, get(http, port, "/api/results/archives").statusCode());
            assertEquals(200, get(http, port, "/api/results/diff?base=20261214-010000-000-all-web&head=current").statusCode());
            assertEquals(400, get(http, port, "/api/results/diff?base=&head=current").statusCode());
            assertEquals(200, get(http, port, "/api/results/export?format=md").statusCode());
            assertEquals(200, get(http, port, "/api/results/export?format=csv").statusCode());
            assertEquals(400, get(http, port, "/api/results/export?format=xml").statusCode());
            assertEquals(200, get(http, port, "/api/results/attachment?file=shot.png").statusCode());
            assertEquals(200, get(http, port, "/api/results/attachment?file=trace.txt").statusCode());
            assertEquals(404, post(http, port, token, "/api/results/open-allure", "{}").statusCode());

            Path allureHtml = Files.createDirectories(repo.resolve("target/allure-report"));
            Files.writeString(allureHtml.resolve("index.html"), "<html>ok</html>", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/results/allure-report").statusCode());
            assertEquals(200, post(http, port, token, "/api/results/open-allure", "{}").statusCode());
            HttpResponse<String> buildRes = post(http, port, token, "/api/results/allure-build", "{}");
            assertEquals(200, buildRes.statusCode());
            assertEquals(200, get(http, port, "/api/tasks/" + DashboardJson.parseObject(buildRes.body()).get("taskId")).statusCode());
            assertEquals(200, post(http, port, token, "/api/results/archives/prune", "{\"keep\":10}").statusCode());

            // Batch & runner stop/rerun
            assertEquals(200, post(http, port, token, "/api/runner/batch/preview",
                    "{\"batchItems\":[\"com.example.Smoke\"]}").statusCode());
            assertEquals(200, post(http, port, token, "/api/runner/stop", "{\"taskId\":\"missing\"}").statusCode());
            assertEquals(400, post(http, port, token, "/api/runner/rerun-failed", "{}").statusCode());

            // Full Schedules lifecycle over HTTP
            String pipeBody = "{\"id\":\"api-pipe\",\"name\":\"API Pipe\",\"scheduleType\":\"cron\",\"cronExpression\":\"0 4 * * *\",\"runConfig\":{\"testScope\":\"all\"}}";
            assertEquals(200, post(http, port, token, "/api/schedules", pipeBody).statusCode());
            assertEquals(200, get(http, port, "/api/schedules").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-os?id=api-pipe").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-ci?id=api-pipe&provider=github").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-ci?id=api-pipe&provider=azure").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-ci?id=api-pipe&provider=gitlab").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/export-ci?id=api-pipe&provider=jenkins").statusCode());
            assertEquals(400, get(http, port, "/api/schedules/export-ci?id=api-pipe&provider=unknown").statusCode());
            assertEquals(200, get(http, port, "/api/auth/status").statusCode());
            assertEquals(200, get(http, port, "/api/audit?limit=25").statusCode());
            String exportedBundle = get(http, port, "/api/schedules/export-bundle").body();
            assertEquals(200, post(http, port, token, "/api/schedules/import", exportedBundle).statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/preview", pipeBody).statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/toggle", "{\"id\":\"api-pipe\",\"enabled\":false}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/clone", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/preflight", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/scheduler-state", "{\"paused\":true}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/trigger", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/dequeue", "{\"id\":\"api-pipe\",\"clearAll\":true}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/clear-history", "{\"id\":\"api-pipe\"}").statusCode());
            assertEquals(400, post(http, port, token, "/api/runner/rerun-failed", "{}").statusCode());
            Path schedReport = Files.createDirectories(repo.resolve("target/scheduled-reports"));
            Files.writeString(schedReport.resolve("api-pipe-latest.md"), "# Digest\nPASSED\n", StandardCharsets.UTF_8);
            assertEquals(200, get(http, port, "/api/schedules/digest?id=api-pipe").statusCode());
            assertEquals(200, get(http, port, "/api/schedules/digest?id=api-pipe&download=1").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules/delete", "{\"id\":\"api-pipe\"}").statusCode());

            // Method not allowed & fallback busy port & 400/404 checks
            assertEquals(400, post(http, port, token, "/api/setup/action", "{\"action\":\"evil\"}").statusCode());
            assertEquals(404, get(http, port, "/api/unknown").statusCode());
            assertEquals(404, post(http, port, token, "/api/unknown", "{}").statusCode());
            assertEquals(405, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("X-SHAFT-Token", token).DELETE().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            DashboardServer fallback = new DashboardServer(repo);
            int fallbackPort = fallback.start(port);
            try {
                assertTrue(fallbackPort > 0 && fallbackPort != port);
            } finally {
                fallback.stop();
            }
            assertTrue(server.getBoundPort() > 0);

            // Static assets, Allure report HTML 404, and ApiRouteSupport query/param helpers
            assertEquals(200, get(http, port, "/").statusCode());
            assertEquals(200, get(http, port, "/app.js").statusCode());
            assertEquals(200, get(http, port, "/pipelines-editor.js").statusCode());
            assertEquals(200, get(http, port, "/styles.css").statusCode());
            assertEquals(404, get(http, port, "/favicon.ico").statusCode());
            assertEquals(404, get(http, port, "/does-not-exist.svg").statusCode());
            assertEquals(404, get(http, port, "/api/reports/allure/latest").statusCode());

            // Parity routes: GET /api/branches, recommendedTargets on /api/system, local-first /api/runner/resolve-target, UTF-8 BOM JSON
            assertEquals(200, get(http, port, "/api/branches?os=android").statusCode());
            HttpResponse<String> sysRes = get(http, port, "/api/system?fast=1");
            assertEquals(200, sysRes.statusCode());
            assertTrue(sysRes.body().contains("recommendedTargets"));
            HttpResponse<String> resolveRes = get(http, port, "/api/runner/resolve-target?platform=web&target=local");
            assertEquals(200, resolveRes.statusCode());
            assertTrue(resolveRes.body().contains("ready"));
            assertEquals("ok", DashboardJson
                    .parseObject("\uFEFF{\"status\":\"ok\"}").get("status"));
            assertTrue(ApiRouteSupport.parseQueryParams(null).isEmpty());
            assertTrue(ApiRouteSupport.parseQueryParams("&&k=").containsKey("k"));
            assertEquals(42, ApiRouteSupport.parseIntParam("not-int", 42));
            assertEquals(99L, ApiRouteSupport.parseLongParam("", 99L));
            assertEquals(77L, ApiRouteSupport.parseLongParam("bad", 77L));

            // Static handler security/method/path checks + openBrowser fail-closed non-http
            assertEquals(405, post(http, port, token, "/index.html", "{}").statusCode());
            assertEquals(400, get(http, port, "/..%2Fetc/passwd").statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/index.html"))
                            .header("Origin", "https://evil.example").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertFalse(server.openBrowser("ftp://127.0.0.1:" + port));

            // Branded DashboardServer serves /favicon.ico + .png brand logo & rejects invalid/oversized bodies
            Path brandRepo = Files.createDirectories(repo.resolve("brand-repo"));
            createFakeMavenWrapper(brandRepo);
            Path assetsDir = Files.createDirectories(brandRepo.resolve("assets"));
            Files.write(assetsDir.resolve("logo.png"), new byte[]{(byte) 0x89, 'P', 'N', 'G'});
            Files.writeString(brandRepo.resolve("shaft-dashboard.yaml"),
                    "version: 1\nbrand:\n  logo: assets/logo.png\n", StandardCharsets.UTF_8);
            DashboardServer brandSrv = new DashboardServer(brandRepo);
            int brandPort = brandSrv.start(0);
            try {
                HttpResponse<byte[]> fav = http.send(
                        HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + brandPort + "/favicon.ico"))
                                .GET().build(),
                        HttpResponse.BodyHandlers.ofByteArray());
                assertEquals(200, fav.statusCode());
                assertEquals("image/png", fav.headers().firstValue("Content-Type").orElse(""));
            } finally {
                brandSrv.stop();
            }
            assertEquals(400, post(http, port, token, "/api/schedules", "{not-json").statusCode());
        } finally {
            server.stop();
        }
    }

    private static void createFakeMavenWrapper(Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String posixScript = String.join("\n",
                "#!/bin/sh",
                "mkdir -p allure-results",
                "printf '{\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"passed\"}' > allure-results/r1-result.json",
                "echo 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'",
                "exit 0");
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript + "\n", StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        String winScript = String.join("\r\n",
                "@echo off",
                "if not exist allure-results mkdir allure-results",
                "echo {\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"passed\"} > allure-results\\r1-result.json",
                "echo Tests run: 1, Failures: 0, Errors: 0, Skipped: 0",
                "exit /b 0");
        Files.writeString(repo.resolve("mvnw.cmd"), winScript + "\r\n", StandardCharsets.UTF_8);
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
