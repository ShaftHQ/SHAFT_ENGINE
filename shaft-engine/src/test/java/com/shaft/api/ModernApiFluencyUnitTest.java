package com.shaft.api;

import com.shaft.driver.SHAFT;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

class ModernApiFluencyUnitTest {
    private HttpServer server;
    private String baseUrl;
    private final AtomicInteger retryCalls = new AtomicInteger();

    record UserDto(int id, String name) {
    }

    @BeforeEach
    void startServer() throws IOException {
        retryCalls.set(0);
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/graphql", exchange -> {
            String requestBody = new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8);
            String payload = requestBody.contains("fail")
                    ? "{\"errors\":[{\"message\":\"boom\"}],\"data\":null}"
                    : "{\"data\":{\"user\":{\"id\":42,\"name\":\"Ada\"}}}";
            byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.createContext("/retry429", exchange -> {
            int attempt = retryCalls.incrementAndGet();
            if (attempt == 1) {
                exchange.getResponseHeaders().add("Retry-After", "1");
                byte[] bytes = "{\"error\":\"rate_limited\"}".getBytes(StandardCharsets.UTF_8);
                exchange.sendResponseHeaders(429, bytes.length);
                try (OutputStream out = exchange.getResponseBody()) {
                    out.write(bytes);
                }
                return;
            }
            byte[] bytes = "{\"id\":7,\"name\":\"Grace\"}".getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.createContext("/events", exchange -> {
            String body = "id: 1\nevent: token\nretry: 1500\ndata: hello\n\n"
                    + "id: 2\ndata: line1\ndata: line2\n\n";
            byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "text/event-stream");
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.createContext("/headers", exchange -> {
            String accept = String.valueOf(exchange.getRequestHeaders().getFirst("Accept"));
            byte[] bytes = ("{\"accept\":\"" + accept + "\"}").getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.start();
        baseUrl = "http://127.0.0.1:" + server.getAddress().getPort();
    }

    @AfterEach
    void stopServer() {
        if (server != null) {
            server.stop(0);
        }
    }

    @Test
    void graphQlBuilderExecutesAndDetectsErrorsOnHttp200() {
        SHAFT.API api = new SHAFT.API(baseUrl);
        new GraphQlRequestBuilder(api, "/graphql")
                .query("query GetUser($id: Int!) { user(id: $id) { id name } }")
                .variables(Map.of("id", 42))
                .operationName("GetUser")
                .addHeader("X-GraphQL-Test", "1")
                .withRetry(RetryPolicy.transientFailures().maxAttempts(1))
                .assertNoGraphQlErrors();
        Assertions.assertEquals("42", api.getResponseJSONValue("data.user.id"));

        Assertions.assertThrows(IllegalStateException.class, () -> api.graphql("/graphql").perform());
        AssertionError error = Assertions.assertThrows(AssertionError.class, () -> api.graphql("/graphql")
                .query("query { fail }")
                .assertNoGraphQlErrors());
        Assertions.assertTrue(error.getMessage().contains("boom"));
    }

    @Test
    void retryPolicyHonorsRetryAfterAndGetBodyAsDecodesJavaRecord() {
        // assert-justified: JUnit assertions verify exact retry attempt count and decoded Java record DTO.
        SHAFT.API api = new SHAFT.API(baseUrl);
        api.get("/retry429")
                .withRetry(RetryPolicy.transientFailures()
                        .maxAttempts(2)
                        .fixedBackoff(Duration.ofMillis(5))
                        .exponentialBackoff(Duration.ofMillis(5), Duration.ofMillis(25))
                        .respectRetryAfter(true))
                .perform();

        Assertions.assertEquals(2, retryCalls.get());
        UserDto user = api.getBodyAs(UserDto.class);
        Assertions.assertEquals(new UserDto(7, "Grace"), user);
    }

    @Test
    void performStreamParsesServerSentEvents() {
        // assert-justified: JUnit assertions verify exact SSE event count, parsed fields, and header isolation.
        SHAFT.API api = new SHAFT.API(baseUrl);
        List<SseEvent> events = api.get("/events").performStream();
        Assertions.assertEquals(2, events.size());
        Assertions.assertEquals(new SseEvent("1", "token", "hello", 1500L), events.get(0));
        Assertions.assertEquals(new SseEvent("2", "message", "line1\nline2", 1500L), events.get(1));
        Assertions.assertThrows(IllegalArgumentException.class, () -> api.get("/events").performStream(0));

        api.get("/headers").perform();
        Assertions.assertFalse(api.getResponseJSONValue("accept").contains("text/event-stream"));
    }

    @Test
    void retryPolicyHandlesInvalidAndNegativeRetryAfterAndJitteredBackoff() {
        RetryPolicy policy = RetryPolicy.transientFailures()
                .maxAttempts(3)
                .jitteredBackoff(Duration.ofMillis(2), Duration.ofMillis(10))
                .respectRetryAfter(true);
        io.restassured.response.Response badHeader = org.mockito.Mockito.mock(io.restassured.response.Response.class);
        org.mockito.Mockito.when(badHeader.getStatusCode()).thenReturn(503);
        org.mockito.Mockito.when(badHeader.getHeader("Retry-After")).thenReturn("not-a-number");
        Assertions.assertTrue(policy.delayBeforeAttempt(2, badHeader).toMillis() <= 10L);

        io.restassured.response.Response negHeader = org.mockito.Mockito.mock(io.restassured.response.Response.class);
        org.mockito.Mockito.when(negHeader.getStatusCode()).thenReturn(429);
        org.mockito.Mockito.when(negHeader.getHeader("Retry-After")).thenReturn("-5");
        Assertions.assertTrue(policy.delayBeforeAttempt(2, negHeader).toMillis() <= 10L);

        io.restassured.response.Response validHeader = org.mockito.Mockito.mock(io.restassured.response.Response.class);
        org.mockito.Mockito.when(validHeader.getStatusCode()).thenReturn(503);
        org.mockito.Mockito.when(validHeader.getHeader("Retry-After")).thenReturn("2");
        Assertions.assertEquals(Duration.ofMillis(10), policy.delayBeforeAttempt(1, validHeader));
    }
}
