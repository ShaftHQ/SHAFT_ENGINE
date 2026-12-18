package com.shaft.capture.proxy;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.InetSocketAddress;
import java.net.ProxySelector;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ApiCaptureProxyServerTest {

    @TempDir
    Path tempDir;

    @Test
    void pinnedHostsIsAnImmutableSnapshotMutatedOnlyThroughAddAndRemove() throws Exception {
        CaptureCertificateAuthority certificateAuthority = new CaptureCertificateAuthority(tempDir.resolve("ca"));
        try (ApiCaptureProxyServer proxy = new ApiCaptureProxyServer(
                certificateAuthority, 0, transaction -> { }, warning -> { })) {
            assertTrue(proxy.pinnedHosts().isEmpty());

            proxy.addPinnedHost("pinned.example.test");

            assertEquals(Set.of("pinned.example.test"), proxy.pinnedHosts());
            assertThrows(UnsupportedOperationException.class, () -> proxy.pinnedHosts().add("other.example.test"),
                    "pinnedHosts() must return a read-only snapshot, not the live internal set");

            proxy.removePinnedHost("pinned.example.test");

            assertFalse(proxy.pinnedHosts().contains("pinned.example.test"));
        }

        IllegalStateException cause = new IllegalStateException("root");
        assertEquals("proxy failed", new CaptureProxyException("proxy failed").getMessage());
        assertEquals(cause, new CaptureProxyException("wrapped", cause).getCause());
    }

    @Test
    void filterRequestCapturesLoopbackHttpTrafficThroughLiveProxy() throws Exception {
        CaptureCertificateAuthority certificateAuthority = new CaptureCertificateAuthority(tempDir.resolve("ca-http"));
        List<ProxyTransaction> captured = new CopyOnWriteArrayList<>();
        HttpServer upstream = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        upstream.createContext("/ping", exchange -> {
            byte[] body = "{\"ok\":true}".getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, body.length);
            try (var out = exchange.getResponseBody()) {
                out.write(body);
            }
        });
        upstream.start();
        try (ApiCaptureProxyServer proxy = new ApiCaptureProxyServer(
                certificateAuthority, 0, captured::add, warning -> { })) {
            var nettyRequest = new io.netty.handler.codec.http.DefaultFullHttpRequest(
                    io.netty.handler.codec.http.HttpVersion.HTTP_1_1,
                    io.netty.handler.codec.http.HttpMethod.GET,
                    "http://127.0.0.1/direct-filter");
            assertTrue(ApiCaptureProxyServer.filtersSource(captured::add, warning -> { }, Set.of())
                    .filterRequest(nettyRequest, null) instanceof CapturingHttpFilters);

            HttpClient client = HttpClient.newBuilder()
                    .proxy(ProxySelector.of(new InetSocketAddress("127.0.0.1", proxy.port())))
                    .build();
            HttpResponse<String> response = client.send(
                    HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + upstream.getAddress().getPort() + "/ping"))
                            .GET()
                            .build(),
                    HttpResponse.BodyHandlers.ofString());

            assertEquals(200, response.statusCode());
            assertEquals("{\"ok\":true}", response.body());
            assertEquals(1, captured.size(), "Proxy filterRequest should emit one captured transaction");
            assertEquals(200, captured.getFirst().statusCode());
        } finally {
            upstream.stop(0);
        }
    }
}
