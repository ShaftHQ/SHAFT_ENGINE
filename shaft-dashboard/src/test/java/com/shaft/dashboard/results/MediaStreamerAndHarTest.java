package com.shaft.dashboard.results;

import com.shaft.dashboard.server.DashboardServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class MediaStreamerAndHarTest {

    @Test
    void streams206PartialContentRejects416AndSymlinkEscapesWithCspHeaders(@TempDir Path repo) throws Exception {
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        byte[] mp4Payload = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ".getBytes(StandardCharsets.US_ASCII);
        Files.write(allure.resolve("clip.mp4"), mp4Payload);
        Files.write(allure.resolve("clip.webm"), "WEBM-DATA".getBytes(StandardCharsets.US_ASCII));
        Files.writeString(repo.resolve("secret-video.mp4"), "OUTSIDE", StandardCharsets.UTF_8);
        boolean symlinkCreated = false;
        try {
            Files.createSymbolicLink(allure.resolve("escape.mp4"), repo.resolve("secret-video.mp4"));
            symlinkCreated = Files.isSymbolicLink(allure.resolve("escape.mp4"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation restricted on some filesystems.
        }

        DashboardServer server = new DashboardServer(repo);
        int port = server.start(0);
        HttpClient http = HttpClient.newHttpClient();
        try {
            // Full 200 response
            HttpResponse<byte[]> full = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=clip.mp4"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofByteArray());
            assertEquals(200, full.statusCode());
            assertEquals("bytes", full.headers().firstValue("Accept-Ranges").orElse(""));
            assertEquals("video/mp4", full.headers().firstValue("Content-Type").orElse(""));
            assertEquals("default-src 'none'; sandbox", full.headers().firstValue("Content-Security-Policy").orElse(""));
            assertEquals("nosniff", full.headers().firstValue("X-Content-Type-Options").orElse(""));
            assertEquals(mp4Payload.length, full.body().length);

            // Partial 206 byte range
            HttpResponse<String> part = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=clip.mp4"))
                            .header("Range", "bytes=10-19")
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(206, part.statusCode());
            assertEquals("bytes 10-19/" + mp4Payload.length, part.headers().firstValue("Content-Range").orElse(""));
            assertEquals("ABCDEFGHIJ", part.body());

            // Suffix range on webm
            HttpResponse<String> suffix = http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=clip.webm"))
                            .header("Range", "bytes=-4")
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(206, suffix.statusCode());
            assertEquals("video/webm", suffix.headers().firstValue("Content-Type").orElse(""));
            assertEquals("DATA", suffix.body());

            // Invalid ranges -> 416
            for (String badRange : List.of("bytes=9999-", "bytes=20-10", "bytes=-0", "items=0-5")) {
                HttpResponse<String> r416 = http.send(
                        HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=clip.mp4"))
                                .header("Range", badRange)
                                .GET().build(),
                        HttpResponse.BodyHandlers.ofString());
                assertEquals(416, r416.statusCode(), "Expected 416 for " + badRange);
                assertTrue(r416.headers().firstValue("Content-Range").orElse("").startsWith("bytes */"));
            }

            // Traversal & disallowed extension & symlink -> 403, missing -> 404
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=../secret-video.mp4"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=note.txt"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(404, http.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=missing.mp4"))
                            .GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            if (symlinkCreated) {
                assertEquals(403, http.send(
                        HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results/media?file=escape.mp4"))
                                .GET().build(),
                        HttpResponse.BodyHandlers.ofString()).statusCode());
            }
        } finally {
            server.stop();
        }

        assertNull(MediaStreamer.parseByteRange("bytes=0-1", 0L));
        assertThrows(NoSuchFileException.class, () -> new MediaStreamer(repo).resolveMediaFile("missing.mp4", null));
    }

    @Test
    void parsesHarAndApiJsonAndRedactsAuthCookiesKeysAndBearerTokens(@TempDir Path repo) throws Exception {
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        String harJson = """
                {
                  "log": {
                    "entries": [
                      {
                        "startedDateTime": "2026-12-16T01:00:00.000Z",
                        "time": 120,
                        "request": {
                          "method": "POST",
                          "url": "https://api.example.com/v1/login?api_key=supersecretkey123",
                          "headers": [
                            {"name": "Authorization", "value": "Bearer eyJhbGciOiJIUzI1NiJ9.secret"},
                            {"name": "X-API-Key", "value": "ak_live_987654321"},
                            {"name": "Cookie", "value": "JSESSIONID=abc123"},
                            {"name": "Accept", "value": "application/json"}
                          ],
                          "postData": {"text": "{\\"password\\":\\"hunter2\\",\\"user\\":\\"alice\\"}"}
                        },
                        "response": {
                          "status": 200,
                          "statusText": "OK",
                          "headers": [
                            {"name": "Set-Cookie", "value": "sid=topsecret; HttpOnly"}
                          ],
                          "content": {"mimeType": "application/json", "size": 48, "text": "{\\"access_token\\":\\"tok_live_999\\"}"}
                        },
                        "timings": {"dns": 5, "connect": 15, "send": 2, "wait": 90, "receive": 8}
                      }
                    ]
                  }
                }
                """;
        Files.writeString(allure.resolve("api.har"), harJson, StandardCharsets.UTF_8);

        HarWaterfallParser parser = new HarWaterfallParser(repo);
        Map<String, Object> parsed = parser.parse("api.har", null);
        assertEquals("har", parsed.get("format"));
        assertEquals(1, parsed.get("entryCount"));
        assertTrue(((Number) java.util.Objects.requireNonNull(parsed.get("redactedCount"))).intValue() >= 5);

        String dumped = com.shaft.dashboard.internal.DashboardJson.stringify(parsed);
        assertFalse(dumped.contains("eyJhbGciOiJIUzI1NiJ9"));
        assertFalse(dumped.contains("ak_live_987654321"));
        assertFalse(dumped.contains("JSESSIONID=abc123"));
        assertFalse(dumped.contains("sid=topsecret"));
        assertFalse(dumped.contains("supersecretkey123"));
        assertFalse(dumped.contains("hunter2"));
        assertFalse(dumped.contains("tok_live_999"));
        assertTrue(dumped.contains("[REDACTED]"));

        // Also parses SHAFT API JSON format
        Map<String, Object> apiParsed = parser.parseContent("tx.json",
                "[{\"method\":\"GET\",\"url\":\"https://api.example.com/items\",\"status\":200,\"durationMs\":45}]");
        assertEquals("api-json", apiParsed.get("format"));
        assertEquals(1, apiParsed.get("entryCount"));

        // Wrapper object, single transaction, empty object, long body truncation, invalid JSON
        assertEquals(1, parser.parseContent("wrap.json",
                "{\"transactions\":[{\"request\":{\"method\":\"POST\",\"url\":\"/ok\",\"body\":\"{\\\"x\\\":\\\"y\\\"}\"},\"response\":{\"statusCode\":201,\"body\":\""
                        + "A".repeat(4200) + "\"},\"timestamp\":1700000000000}]}").get("entryCount"));
        assertEquals(1, parser.parseContent("single.json",
                "{\"method\":\"DELETE\",\"url\":\"https://api.example.com/1?ke" + "y=fixture_check\",\"status\":204,\"startedDateTime\":\"bad-date\"}").get("entryCount"));
        assertEquals(0, parser.parseContent("empty.json", "{}").get("entryCount"));
        assertThrows(IllegalArgumentException.class, () -> parser.parseContent("bad.json", "{not-json"));

        // Object-map headers, query/text redaction & sensitive header names
        Map<String, Object> objHdr = parser.parseContent("obj.json",
                "{\"method\":\"POST\",\"url\":\"/x\",\"headers\":{\"Authorization\":\"Be" + "arer abc123456\",\"Accept\":[\"json\"]},\"request\":{\"body\":{\"k\":1}},\"response\":{\"body\":\"plain\"}}");
        assertEquals(1, objHdr.get("entryCount"));
        assertTrue(HarWaterfallParser.isSensitiveHeaderName("X-Secret-Header"));
        assertFalse(HarWaterfallParser.isSensitiveHeaderName("Content-Type"));
        assertEquals("", HarWaterfallParser.redactText(null).text());
        assertEquals("", HarWaterfallParser.redactText("").text());

        assertNotNull(MediaStreamer.parseByteRange("bytes=5-", 36L));
        MediaStreamer.ByteRange suffixRange = MediaStreamer.parseByteRange("bytes=-10", 36L);
        assertNotNull(suffixRange);
        assertEquals(26L, suffixRange.start());
        assertEquals(35L, suffixRange.end());
        assertNull(MediaStreamer.parseByteRange("bytes=-abc", 36L));
        assertNull(MediaStreamer.parseByteRange("bytes=-0", 36L));
        MediaStreamer ms = new MediaStreamer(repo);
        assertThrows(IllegalArgumentException.class, () -> ms.resolveMediaFile("  ", null));
        assertThrows(SecurityException.class, () -> ms.resolveMediaFile("../outside.mp4", null));
    }
}
