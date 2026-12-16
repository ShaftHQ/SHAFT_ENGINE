package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.OutputStream;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardServerPhase3RoutesTest {

    @Test
    void exercisesAllPhase3RestRoutesAndSecurityContracts(@TempDir Path repo) throws Exception {
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allure.resolve("f1-result.json"),
                "{\"uuid\":\"f1\",\"historyId\":\"h1\",\"name\":\"loginFail\",\"status\":\"failed\","
                        + "\"statusDetails\":{\"message\":\"NoSuchElementException: #btn\"},"
                        + "\"steps\":[{\"name\":\"Click login\",\"status\":\"failed\",\"start\":10,\"stop\":50}]}",
                StandardCharsets.UTF_8);
        Files.write(allure.resolve("rec.mp4"), "MP4VIDEO0123456789".getBytes(StandardCharsets.US_ASCII));
        Files.writeString(allure.resolve("net.har"),
                "{\"log\":{\"entries\":[{\"request\":{\"method\":\"GET\",\"url\":\"https://ex.com\",\"headers\":[{\"name\":\"Authorization\",\"value\":\"Bearer tok1234\"}]},\"response\":{\"status\":200,\"headers\":[]},\"time\":25}]}}",
                StandardCharsets.UTF_8);

        Path propsDir = Files.createDirectories(repo.resolve("src/main/resources/properties"));
        Files.writeString(propsDir.resolve("custom.properties"),
                "# Keep this comment\nheadlessExecution=false\n", StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(repo);
        int port = server.start(0);
        String token = server.getSessionToken();
        HttpClient http = HttpClient.newHttpClient();
        try {
            // Static Phase 3 JS assets
            assertEquals(200, get(http, port, "/intelligence.js").statusCode());
            assertEquals(200, get(http, port, "/studio.js").statusCode());

            // 1. Analytics GET + Labels POST + Mutes POST
            HttpResponse<String> analytics = get(http, port, "/api/results/analytics?window=10&threshold=3");
            assertEquals(200, analytics.statusCode());
            Map<String, Object> parsedAnalytics = DashboardJson.parseObject(analytics.body());
            @SuppressWarnings("unchecked")
            Map<String, Object> clusters = (Map<String, Object>)
                    java.util.Objects.requireNonNull(parsedAnalytics.get("errorClusters"));
            assertEquals(1, clusters.get("clusterCount"));

            HttpResponse<String> labelOk = post(http, port, token, "/api/results/labels",
                    "{\"signature\":\"nosuchelementexception\",\"cause\":\"LOCATOR\"}");
            assertEquals(200, labelOk.statusCode());
            assertTrue(Files.isRegularFile(repo.resolve(".shaft/doctor-confirmed-labels.json")));
            assertEquals(400, post(http, port, token, "/api/results/labels",
                    "{\"signature\":\"sig\",\"cause\":\"BOGUS\"}").statusCode());

            assertEquals(200, post(http, port, token, "/api/results/mutes",
                    "{\"action\":\"mute\",\"testId\":\"demo#loginFail\",\"reason\":\"Flaky env\"}").statusCode());
            assertEquals(400, post(http, port, token, "/api/results/mutes",
                    "{\"action\":\"mute\",\"testId\":\"demo#loginFail\",\"reason\":\"\"}").statusCode());

            // 2. Media 206 & 416 + HAR redaction
            HttpResponse<String> media206 = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=rec.mp4"))
                            .header("Range", "bytes=0-7").GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(206, media206.statusCode());
            assertEquals("MP4VIDEO", media206.body());

            HttpResponse<String> media416 = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=rec.mp4"))
                            .header("Range", "bytes=9999-").GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(416, media416.statusCode());

            HttpResponse<String> har = get(http, port, "/api/results/har?file=net.har");
            assertEquals(200, har.statusCode());
            assertFalse(har.body().contains("tok1234"));
            assertTrue(har.body().contains("[REDACTED]"));

            // 3. Email status & dryRun + Webhook test
            assertEquals(200, get(http, port, "/api/results/email/status").statusCode());
            HttpResponse<String> mailDry = post(http, port, token, "/api/results/email",
                    "{\"to\":\"team@example.com\",\"subject\":\"Report\",\"dryRun\":true}");
            assertEquals(200, mailDry.statusCode());
            assertTrue(mailDry.body().contains("mailto:team@example.com"));
            assertEquals(400, post(http, port, token, "/api/results/email",
                    "{\"to\":\"team@example.com\\r\\nBcc: evil@x.com\",\"dryRun\":true}").statusCode());

            HttpServer hook = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
            hook.createContext("/hook", ex -> {
                byte[] b = "ok".getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(200, b.length);
                try (OutputStream os = ex.getResponseBody()) {
                    os.write(b);
                }
            });
            hook.start();
            try {
                HttpResponse<String> wh = post(http, port, token, "/api/notifications/webhook/test",
                        "{\"url\":\"http://127.0.0.1:" + hook.getAddress().getPort() + "/hook\",\"provider\":\"json\"}");
                assertEquals(200, wh.statusCode());
                assertTrue(wh.body().contains("\"sent\":true"));
            } finally {
                hook.stop(0);
            }

            // 4. Properties Studio GET & POST + 400 secret rejection + 403 traversal
            HttpResponse<String> propsGet = get(http, port, "/api/properties");
            assertEquals(200, propsGet.statusCode());
            assertTrue(propsGet.body().contains("custom.properties"));

            HttpResponse<String> propsSave = post(http, port, token, "/api/properties",
                    "{\"file\":\"src/main/resources/properties/custom.properties\",\"updates\":{\"headlessExecution\":\"true\"}}");
            assertEquals(200, propsSave.statusCode());
            String updatedFile = Files.readString(propsDir.resolve("custom.properties"), StandardCharsets.UTF_8);
            assertTrue(updatedFile.contains("# Keep this comment"));
            assertTrue(updatedFile.contains("headlessExecution=true"));

            assertEquals(400, post(http, port, token, "/api/properties",
                    "{\"file\":\"src/main/resources/properties/custom.properties\",\"updates\":{\"db.password\":\"123\"}}").statusCode());
            assertEquals(403, post(http, port, token, "/api/properties",
                    "{\"file\":\"../../pom.xml\",\"updates\":{\"a\":\"b\"}}").statusCode());

            // Branded Allure generation route & report serving
            Files.writeString(repo.resolve("shaft-dashboard.yaml"),
                    "version: 1\nproject:\n  name: Branded Suite\nbrand:\n  accentColor: \"#0EA5E9\"\n",
                    StandardCharsets.UTF_8);
            assertEquals(404, get(http, port, "/api/results/allure-report").statusCode());
            assertEquals(404, post(http, port, token, "/api/results/open-allure", "{}").statusCode());
            HttpResponse<String> genRes = post(http, port, token, "/api/results/allure-build", "{}");
            assertEquals(200, genRes.statusCode());
            assertTrue(genRes.body().contains("\"accepted\":true"));
            String buildTaskId = String.valueOf(DashboardJson.parseObject(genRes.body()).get("taskId"));
            assertEquals(200, get(http, port, "/api/tasks/" + buildTaskId).statusCode());

            // Existing generated Allure report HTML served with 200 and open-allure returns 200
            Path allureReportDir = Files.createDirectories(repo.resolve("target/allure-report"));
            Files.writeString(allureReportDir.resolve("index.html"), "<html><body>OK</body></html>", StandardCharsets.UTF_8);
            HttpResponse<String> servedHtml = get(http, port, "/api/results/allure-report");
            assertEquals(200, servedHtml.statusCode());
            assertTrue(servedHtml.body().contains("OK"));
            assertEquals(200, post(http, port, token, "/api/results/open-allure", "{}").statusCode());

            // Workspace register -> switch -> switch back -> remove routes
            Path ws2 = Files.createDirectories(repo.getParent().resolve("ws2-repo"));
            Files.writeString(ws2.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
            HttpResponse<String> regRes = post(http, port, token, "/api/workspaces/register",
                    DashboardJson.stringify(Map.of("path", ws2.toString(), "name", "WS2", "confirmed", true)));
            assertEquals(200, regRes.statusCode());
            assertEquals(200, post(http, port, token, "/api/workspaces/switch",
                    DashboardJson.stringify(Map.of("path", ws2.toString()))).statusCode());
            assertEquals(200, post(http, port, token, "/api/workspaces/switch",
                    DashboardJson.stringify(Map.of("path", repo.toString()))).statusCode());
            assertEquals(200, post(http, port, token, "/api/workspaces/remove",
                    DashboardJson.stringify(Map.of("path", ws2.toString()))).statusCode());
            assertEquals(200, get(http, port, "/api/workspaces").statusCode());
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
