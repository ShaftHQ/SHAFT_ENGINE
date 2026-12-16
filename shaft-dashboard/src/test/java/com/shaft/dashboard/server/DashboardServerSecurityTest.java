package com.shaft.dashboard.server;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.OutputStream;
import java.net.Socket;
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

class DashboardServerSecurityTest {

    @Test
    void enforcesLoopbackHostSecurityHeadersCsrfPayloadLimitAndContainment(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path assets = Files.createDirectories(repo.resolve("assets"));
        Files.writeString(assets.resolve("brand.svg"), "<svg/>", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("shaft-dashboard.yaml"), """
                version: 1
                brand:
                  accentColor: "#0EA5E9"
                  logo: assets/brand.svg
                """, StandardCharsets.UTF_8);

        Path allureDir = repo.resolve("allure-results");
        Files.createDirectories(allureDir);
        Files.writeString(allureDir.resolve("note.txt"), "safe-log-content", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("large.log"), "X".repeat(140_000), StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("secrets.properties"), "fixture-data", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("outside.txt"), "outside-data", StandardCharsets.UTF_8);
        try {
            Files.createSymbolicLink(allureDir.resolve("escape.txt"), repo.resolve("outside.txt"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation restricted on some filesystems.
        }

        DashboardServer server = new DashboardServer(repo);
        int port = server.start(0);
        try {
            HttpClient http = HttpClient.newHttpClient();
            HttpResponse<String> index = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, index.statusCode());
            assertTrue(index.body().contains(server.getSessionToken()));
            assertFalse(index.body().contains("{{SHAFT_TOKEN}}"));
            assertEquals("DENY", index.headers().firstValue("X-Frame-Options").orElse(""));
            assertEquals("no-referrer", index.headers().firstValue("Referrer-Policy").orElse(""));
            assertEquals("nosniff", index.headers().firstValue("X-Content-Type-Options").orElse(""));
            assertEquals("no-store", index.headers().firstValue("Cache-Control").orElse(""));
            assertTrue(index.headers().firstValue("Content-Security-Policy").orElse("").contains("default-src 'self'"));

            HttpResponse<String> brandLogo = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/brand/logo")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, brandLogo.statusCode());
            assertEquals("default-src 'none'; sandbox",
                    brandLogo.headers().firstValue("Content-Security-Policy").orElse(""));

            String evilHost = sendRawRequest(port,
                    "GET /api/health HTTP/1.1\r\nHost: evil.attacker.example\r\nConnection: close\r\n\r\n");
            assertTrue(evilHost != null && evilHost.contains("403"));
            String missingHost = sendRawRequest(port,
                    "GET /api/health HTTP/1.0\r\nConnection: close\r\n\r\n");
            assertTrue(missingHost != null && missingHost.contains("403"));
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("Sec-Fetch-Site", "cross-site").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://localhost:" + port + "/api/health"))
                            .header("Origin", "https://evil.example").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Missing and invalid CSRF token rejected with 403
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .POST(HttpRequest.BodyPublishers.ofString("{}")).build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", "wrong-value")
                            .POST(HttpRequest.BodyPublishers.ofString("{}")).build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Oversized > 1 MB JSON body rejected with 413
            String bigJson = "{\"v\":\"" + "a".repeat(1_050_000) + "\"}";
            assertEquals(413, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString(bigJson)).build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Attachment traversal & secret filename rejection
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=../outside.txt")).GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=secrets.properties"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            if (Files.isSymbolicLink(allureDir.resolve("escape.txt"))) {
                assertEquals(403, http.send(
                        HttpRequest.newBuilder(URI.create(
                                "http://127.0.0.1:" + port + "/api/results/attachment?file=escape.txt")).GET().build(),
                        HttpResponse.BodyHandlers.ofString()).statusCode());
            }

            // Secrets endpoint rejects CRLF with 400 and never echoes raw secret values
            HttpResponse<String> badSecret = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/secrets"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString("{\"BAD_KEY\":\"x\\ny\"}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(400, badSecret.statusCode());

            HttpResponse<String> truncAtt = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=large.log")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, truncAtt.statusCode());
            assertEquals("true", truncAtt.headers().firstValue("X-Attachment-Truncated").orElse(""));

            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("Referer", "https://evil.example/page").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(200, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("Referer", "http://127.0.0.1:" + port + "/").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
        } finally {
            server.stop();
        }

        // SecurityGuard direct unit coverage
        SecurityGuard guard = new SecurityGuard("tok-123");
        assertEquals("tok-123", guard.token());
        assertTrue(SecurityGuard.isLoopbackOrigin("http://[::1]:8080", 8080));
        assertFalse(SecurityGuard.isLoopbackOrigin("ftp://127.0.0.1:8080", 8080));
        assertFalse(SecurityGuard.isLoopbackOrigin("not a uri :::", 8080));
        assertFalse(SecurityGuard.isLoopbackOrigin("http://example.com:8080", 8080));
        com.sun.net.httpserver.Headers hdrs = new com.sun.net.httpserver.Headers();
        hdrs.add("Host", "[::1]:8080");
        assertTrue(guard.isAllowedHost(hdrs, 8080));
        hdrs.set("Host", "   ");
        assertFalse(guard.isAllowedHost(hdrs, 8080));
    }

    private static String sendRawRequest(int port, String rawHttp) throws IOException {
        try (Socket sock = new Socket("127.0.0.1", port);
                OutputStream os = sock.getOutputStream();
                BufferedReader br = new BufferedReader(
                        new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8))) {
            os.write(rawHttp.getBytes(StandardCharsets.UTF_8));
            os.flush();
            return br.readLine();
        }
    }
}
