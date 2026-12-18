package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.ServerSocket;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpAppiumInspectorProxyTest {
    @TempDir
    Path temp;

    private McpAppiumInspectorProxy newProxy(AtomicInteger controlCalls) {
        McpMobileInspectorRecordingStatus status = new McpMobileInspectorRecordingStatus(
                true, false, "Android", "emulator-5554", "api35", false,
                temp.resolve("recording.json"), "", "http://127.0.0.1:4723",
                0, List.of(), List.of());
        return new McpAppiumInspectorProxy(
                URI.create("http://127.0.0.1:4723"),
                null,
                (action, checkpoint) -> {
                    controlCalls.incrementAndGet();
                    return status;
                },
                "{}");
    }

    @Test
    void startServesWrapperStatusAndRejectsDoubleStart() throws Exception {
        AtomicInteger calls = new AtomicInteger();
        HttpClient client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(3)).build();
        try (McpAppiumInspectorProxy proxy = newProxy(calls)) {
            String url = proxy.start(0);
            assertTrue(url.startsWith("http://127.0.0.1:") && url.endsWith("/shaft-inspector"), url);
            assertThrows(IllegalStateException.class, () -> proxy.start(0));

            HttpResponse<String> getWrapper = client.send(
                    HttpRequest.newBuilder(URI.create(url)).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, getWrapper.statusCode());
            assertTrue(getWrapper.body().contains("html"), getWrapper.body());

            HttpResponse<String> postWrapper = client.send(
                    HttpRequest.newBuilder(URI.create(url))
                            .POST(HttpRequest.BodyPublishers.noBody()).build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(405, postWrapper.statusCode());

            HttpResponse<String> getStatus = client.send(
                    HttpRequest.newBuilder(URI.create(url + "/status")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, getStatus.statusCode());
            assertEquals(1, calls.get());
        }
    }

    @Test
    void startAfterCloseThrowsAndDoubleCloseIsIdempotent() {
        McpAppiumInspectorProxy proxy = newProxy(new AtomicInteger());
        proxy.close();
        proxy.close();
        assertThrows(IllegalStateException.class, () -> proxy.start(0));
    }

    @Test
    void startOnBoundPortThrowsIllegalStateExceptionAndCloseRemainsSafe() throws Exception {
        try (ServerSocket occupied = new ServerSocket(0);
             McpAppiumInspectorProxy proxy = newProxy(new AtomicInteger())) {
            int port = occupied.getLocalPort();
            assertThrows(IllegalStateException.class, () -> proxy.start(port));
        }
    }

    @Test
    void controlStopSchedulesCloseAndGetControlReturns405() throws Exception {
        AtomicInteger calls = new AtomicInteger();
        HttpClient client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(3)).build();
        try (McpAppiumInspectorProxy proxy = newProxy(calls)) {
            String url = proxy.start(0);
            HttpResponse<String> getControl = client.send(
                    HttpRequest.newBuilder(URI.create(url + "/control")).GET().build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(405, getControl.statusCode());

            HttpResponse<String> stopResponse = client.send(
                    HttpRequest.newBuilder(URI.create(url + "/control"))
                            .header("Content-Type", "application/json")
                            .POST(HttpRequest.BodyPublishers.ofString("{\"action\":\"stop\"}"))
                            .build(),
                    HttpResponse.BodyHandlers.ofString());
            assertEquals(200, stopResponse.statusCode());
            assertEquals(1, calls.get());

            long deadline = System.nanoTime() + Duration.ofSeconds(3).toNanos();
            boolean closed = false;
            while (System.nanoTime() < deadline) {
                try {
                    proxy.start(0);
                } catch (IllegalStateException expected) {
                    if (expected.getMessage() != null && expected.getMessage().contains("closed")) {
                        closed = true;
                        break;
                    }
                }
                LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(25));
            }
            assertTrue(closed, "scheduleClose() should close proxy after stop control action.");
        }
    }
}
