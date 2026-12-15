package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.BufferedReader;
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
    void enforcesLoopbackHostSecurityHeadersCsrfPayloadLimitAndAttachmentContainment(@TempDir Path repo)
            throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path allureDir = repo.resolve("allure-results");
        Files.createDirectories(allureDir);
        Files.writeString(allureDir.resolve("note.txt"), "safe-log-content", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("large.log"), "X".repeat(140_000), StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("secrets.properties"), "fixture-data", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("outside.txt"), "outside-data", StandardCharsets.UTF_8);
        try {
            Files.createSymbolicLink(allureDir.resolve("escape.txt"), repo.resolve("outside.txt"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation may require privileges on some Windows setups.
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
            assertTrue(index.body().contains("SHAFT Local Execution Dashboard"));

            // DNS-rebinding Host header & Origin/Sec-Fetch-Site checks over raw TCP socket
            try (Socket sock = new Socket("127.0.0.1", port)) {
                OutputStream os = sock.getOutputStream();
                os.write("GET /api/health HTTP/1.1\r\nHost: evil.attacker.example\r\nConnection: close\r\n\r\n"
                        .getBytes(StandardCharsets.UTF_8));
                os.flush();
                BufferedReader br = new BufferedReader(
                        new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8));
                String statusLine = br.readLine();
                assertTrue(statusLine != null && statusLine.contains("403"), "Expected 403, got: " + statusLine);
            }
            try (Socket sock = new Socket("127.0.0.1", port)) {
                OutputStream os = sock.getOutputStream();
                os.write("GET /api/health HTTP/1.0\r\nConnection: close\r\n\r\n"
                        .getBytes(StandardCharsets.UTF_8));
                os.flush();
                BufferedReader br = new BufferedReader(
                        new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8));
                String statusLine = br.readLine();
                assertTrue(statusLine != null && statusLine.contains("403"), "Expected 403 for missing Host, got: " + statusLine);
            }
            try (Socket sock = new Socket("127.0.0.1", port)) {
                OutputStream os = sock.getOutputStream();
                os.write("GET / HTTP/1.1\r\nHost: evil.example\r\nConnection: close\r\n\r\n"
                        .getBytes(StandardCharsets.UTF_8));
                os.flush();
                BufferedReader br = new BufferedReader(
                        new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8));
                String statusLine = br.readLine();
                assertTrue(statusLine != null && statusLine.contains("403"), "Expected 403 for index evil Host, got: " + statusLine);
            }
            try (Socket sock = new Socket("127.0.0.1", port)) {
                OutputStream os = sock.getOutputStream();
                os.write("GET /api/health HTTP/1.1\r\nHost: localhost\r\nOrigin: http://127.0.0.1\r\nConnection: close\r\n\r\n"
                        .getBytes(StandardCharsets.UTF_8));
                os.flush();
                BufferedReader br = new BufferedReader(
                        new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8));
                String statusLine = br.readLine();
                assertTrue(statusLine != null && statusLine.contains("200"), "Expected 200 for loopback Origin, got: " + statusLine);
            }
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/health"))
                            .header("Sec-Fetch-Site", "cross-site").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://localhost:" + port + "/api/health"))
                            .header("Origin", "https://evil.example").GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(200, http.send(
                    HttpRequest.newBuilder(URI.create("http://localhost:" + port + "/api/health"))
                            .header("Origin", "http://localhost:" + port).GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            // Missing and invalid CSRF token rejected with 403
            HttpResponse<String> missingToken = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .POST(HttpRequest.BodyPublishers.ofString("{}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(403, missingToken.statusCode());

            HttpResponse<String> wrongToken = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", "wrong-value")
                            .POST(HttpRequest.BodyPublishers.ofString("{}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(403, wrongToken.statusCode());

            // Valid token succeeds
            HttpResponse<String> validPost = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString("{\"testScope\":\"all\"}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, validPost.statusCode());

            // Oversized > 1 MB JSON body rejected with 413
            String bigJson = "{\"v\":\"" + "a".repeat(1_050_000) + "\"}";
            HttpResponse<String> tooBig = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/runner/preview"))
                            .header("X-SHAFT-Token", server.getSessionToken())
                            .POST(HttpRequest.BodyPublishers.ofString(bigJson))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(413, tooBig.statusCode());

            // Attachment traversal & secret filename rejection
            HttpResponse<String> traversal = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=../outside.txt")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(403, traversal.statusCode());

            HttpResponse<String> secretAtt = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=secrets.properties"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(403, secretAtt.statusCode());

            if (Files.isSymbolicLink(allureDir.resolve("escape.txt"))) {
                HttpResponse<String> symlinkEsc = http.send(
                        HttpRequest.newBuilder(URI.create(
                                "http://127.0.0.1:" + port + "/api/results/attachment?file=escape.txt")).GET().build(),
                        HttpResponse.BodyHandlers.ofString());
                assertEquals(403, symlinkEsc.statusCode());
            }

            // Valid attachment returns sandbox CSP and truncates > 128 KB text
            HttpResponse<String> safeAtt = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=note.txt")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, safeAtt.statusCode());
            assertEquals("safe-log-content", safeAtt.body());
            assertEquals("default-src 'none'; sandbox",
                    safeAtt.headers().firstValue("Content-Security-Policy").orElse(""));

            HttpResponse<String> truncAtt = http.send(
                    HttpRequest.newBuilder(URI.create(
                            "http://127.0.0.1:" + port + "/api/results/attachment?file=large.log")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, truncAtt.statusCode());
            assertEquals("true", truncAtt.headers().firstValue("X-Attachment-Truncated").orElse(""));
            assertTrue(truncAtt.body().contains("Preview truncated at 128 KB"));
        } finally {
            server.stop();
        }
    }
}
