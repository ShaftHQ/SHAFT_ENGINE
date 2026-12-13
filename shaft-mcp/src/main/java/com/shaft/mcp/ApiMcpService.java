package com.shaft.mcp;


import java.util.Collections;
import com.networknt.schema.Error;
import com.networknt.schema.Schema;
import com.networknt.schema.SchemaRegistry;
import com.networknt.schema.SpecificationVersion;
import com.shaft.api.GraphQlRequestBuilder;
import com.shaft.api.RequestBuilder;
import com.shaft.api.RestActions;
import com.shaft.api.SseEvent;
import com.shaft.driver.SHAFT;
import io.restassured.http.ContentType;
import io.restassured.response.Response;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * First-class SHAFT API automation MCP tools (REST, GraphQL, gRPC unary, SSE streaming,
 * Jackson-3 JSON Schema validation, and structural JSON diffing), supporting both persistent
 * named session jars and one-shot stateless requests.
 */
@Service
public class ApiMcpService {
    private static final ObjectMapper MAPPER = new ObjectMapper();
    private static final int MAX_BODY_CHARS = 16_000;

    private final McpWorkspacePolicy workspacePolicy;

    /** Creates an {@link ApiMcpService} bound to the active workspace policy. */
    public ApiMcpService() {
        this(McpWorkspacePolicy.current());
    }

    ApiMcpService(McpWorkspacePolicy workspacePolicy) {
        this.workspacePolicy = workspacePolicy;
    }

    /** Convenience Java overload without assertion/snippet options. */
    public Map<String, Object> request(
            String baseUrl,
            String endpoint,
            String method,
            String headersJson,
            String body,
            String contentType,
            Boolean importBrowserCookies,
            String sessionId,
            Boolean stateless) {
        return request(baseUrl, endpoint, method, headersJson, body, contentType,
                importBrowserCookies, sessionId, stateless, 0, "", Boolean.FALSE);
    }

    /** Executes a REST API request via SHAFT.API with optional assertions and fluent Java code emission (#8338). */
    @Tool(name = "api_request", description = "executes a REST API request via SHAFT.API with optional browser auth bridging, assertions, fluent Java snippet emission, session jar, or stateless execution")
    public Map<String, Object> request(
            String baseUrl,
            @ToolParam(required = false, description = "relative endpoint path e.g. /api/users") String endpoint,
            @ToolParam(required = false, description = "HTTP method: GET (default), POST, PUT, PATCH, DELETE, HEAD") String method,
            @ToolParam(required = false, description = "JSON object of request headers") String headersJson,
            @ToolParam(required = false, description = "request body payload as JSON or text") String body,
            @ToolParam(required = false, description = "content type e.g. application/json") String contentType,
            @ToolParam(required = false, description = "import cookies from active browser session before sending") Boolean importBrowserCookies,
            @ToolParam(required = false, description = "named session ID (defaults to active session)") String sessionId,
            @ToolParam(required = false, description = "run in a single-shot stateless scope and dispose afterwards") Boolean stateless,
            @ToolParam(required = false, description = "optional expected HTTP status code for assertion / codegen") Integer assertStatus,
            @ToolParam(required = false, description = "optional JSONPath=expected assertion e.g. $.id=123") String assertJson,
            @ToolParam(required = false, description = "when true, include fluent SHAFT.API Java code in javaSnippet") Boolean emitJava) {
        return McpSessionRegistry.runInScope(sessionId, stateless, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            SHAFT.API client = resolveClient(session, baseUrl, Boolean.TRUE.equals(importBrowserCookies));
            String resolvedEndpoint = endpoint == null ? "" : endpoint.trim();
            RequestBuilder builder = prepareRequestBuilder(client, session, resolvedEndpoint, method, headersJson, body, contentType);
            Response priorResponse = client.getResponse();
            AssertionError statusError = null;
            try {
                builder.performRequest();
            } catch (AssertionError err) {
                Response current = client.getResponse();
                if (current == null || isSameInstance(current, priorResponse)) {
                    throw err;
                }
                statusError = err;
            }
            Response response = client.getResponse();
            Map<String, Object> summary = new LinkedHashMap<>(summarizeResponse(session.sessionId, response));
            List<String> assertionErrors = new ArrayList<>();
            recordStatusAssertion(assertStatus, response.getStatusCode(), statusError, assertionErrors);
            recordJsonAssertion(client, assertJson, summary, assertionErrors);
            summary.put("assertionErrors", List.copyOf(assertionErrors));
            summary.put("passed", assertionErrors.isEmpty());
            summary.put("status", assertionErrors.isEmpty() ? "PASS" : "FAIL");
            if (!assertionErrors.isEmpty()) {
                summary.put("assertionError", String.join("; ", assertionErrors));
            }
            if (Boolean.TRUE.equals(emitJava)) {
                int statusTarget = assertStatus != null && assertStatus > 0 ? assertStatus : response.getStatusCode();
                Map<String, String> mergedHeaders = new LinkedHashMap<>(session.apiDefaultHeaders());
                mergedHeaders.putAll(parseStringMap(headersJson));
                summary.put("javaSnippet", renderFluentApiJava(
                        baseUrl, resolvedEndpoint, method, mergedHeaders, body, contentType, statusTarget, assertJson));
            }
            return Collections.unmodifiableMap(summary);
        });
    }

    private static void recordStatusAssertion(
            @Nullable Integer assertStatus, int actualStatus, @Nullable AssertionError statusError, List<String> errors) {
        if (assertStatus != null && assertStatus > 0) {
            if (actualStatus != assertStatus) {
                errors.add("Expected status " + assertStatus + " got " + actualStatus);
            }
        } else if (statusError != null) {
            String msg = statusError.getMessage();
            errors.add(msg == null || msg.isBlank() ? "HTTP status assertion failed (" + actualStatus + ")" : msg);
        }
    }

    private static void recordJsonAssertion(
            SHAFT.API client, @Nullable String assertJson, Map<String, Object> summary, List<String> errors) {
        if (assertJson == null || assertJson.isBlank()) {
            return;
        }
        int eq = assertJson.indexOf('=');
        if (eq <= 0) {
            errors.add("Invalid assertJson (expected jsonPath=expected): " + assertJson.trim());
            return;
        }
        String jsonPath = assertJson.substring(0, eq).trim();
        String expectedVal = assertJson.substring(eq + 1).trim();
        summary.put("assertJsonPath", jsonPath);
        summary.put("assertJsonExpected", expectedVal);
        try {
            Object actualVal = client.getResponseJSONValue(jsonPath);
            summary.put("assertJsonActual", actualVal == null ? "" : actualVal);
            if (!expectedVal.equals(String.valueOf(actualVal))) {
                errors.add("Expected " + jsonPath + "=" + expectedVal + " got " + actualVal);
            }
        } catch (RuntimeException ex) {
            summary.put("assertJsonActual", "");
            errors.add("Failed evaluating " + jsonPath + ": " + ex.getMessage());
        }
    }

    static String renderFluentApiJava(
            String baseUrl,
            String endpoint,
            String method,
            Map<String, String> headers,
            String body,
            String contentType,
            int statusCode,
            String assertJson) {
        String verb = parseRequestType(method).name().toLowerCase(Locale.ROOT);
        StringBuilder code = new StringBuilder();
        code.append("SHAFT.API api = new SHAFT.API(\"").append(escapeJava(baseUrl == null ? "" : baseUrl.trim())).append("\");\n");
        code.append("api.").append(verb).append("(\"").append(escapeJava(endpoint == null ? "" : endpoint.trim())).append("\")");
        appendOptionalLine(code, "setContentType", contentType);
        appendHeaderLines(code, headers);
        appendOptionalLine(code, "setRequestBody", body);
        if (statusCode > 0) {
            code.append("\n        .setTargetStatusCode(").append(statusCode).append(")");
        }
        code.append("\n        .perform();");
        appendJsonAssertionLine(code, assertJson);
        return code.toString();
    }

    private static void appendOptionalLine(StringBuilder code, String methodName, String rawValue) {
        if (rawValue != null && !rawValue.isBlank()) {
            code.append("\n        .").append(methodName).append("(\"").append(escapeJava(rawValue.trim())).append("\")");
        }
    }

    private static void appendHeaderLines(StringBuilder code, Map<String, String> headers) {
        if (headers == null) {
            return;
        }
        headers.forEach((k, v) -> {
            if (k != null && !k.isBlank()) {
                code.append("\n        .addHeader(\"").append(escapeJava(k)).append("\", \"")
                        .append(escapeJava(maskIfSensitive(k, v))).append("\")");
            }
        });
    }

    private static void appendJsonAssertionLine(StringBuilder code, String assertJson) {
        if (assertJson == null || assertJson.isBlank()) {
            return;
        }
        int eq = assertJson.indexOf('=');
        if (eq > 0) {
            String path = assertJson.substring(0, eq).trim();
            String expected = assertJson.substring(eq + 1).trim();
            code.append("\napi.assertThatResponse().extractedJsonValue(\"")
                    .append(escapeJava(path))
                    .append("\").isEqualTo(\"")
                    .append(escapeJava(expected))
                    .append("\").perform();");
        }
    }

    private static String escapeJava(String value) {
        return value.replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replace("\n", "\\n")
                .replace("\r", "\\r");
    }

    private static RequestBuilder prepareRequestBuilder(
            SHAFT.API client, McpSessionContext session, String resolvedEndpoint,
            String method, String headersJson, String body, String contentType) {
        RestActions.RequestType requestType = parseRequestType(method);
        RequestBuilder builder = switch (requestType) {
            case POST -> client.post(resolvedEndpoint);
            case PUT -> client.put(resolvedEndpoint);
            case PATCH -> client.patch(resolvedEndpoint);
            case DELETE -> client.delete(resolvedEndpoint);
            default -> client.get(resolvedEndpoint);
        };
        Map<String, String> headers = new LinkedHashMap<>(session.apiDefaultHeaders());
        headers.putAll(parseStringMap(headersJson));
        if (!headers.isEmpty()) {
            builder.addHeaders(headers);
        }
        if (!session.apiCookies().isEmpty()) {
            builder.addCookies(session.apiCookies());
        }
        applyBodyAndContentType(builder, body, contentType);
        return builder;
    }

    private static void applyBodyAndContentType(RequestBuilder builder, String body, String contentType) {
        boolean hasBody = body != null && !body.isBlank();
        if (contentType != null && !contentType.isBlank()) {
            builder.setContentType(contentType.trim());
        } else if (hasBody) {
            builder.setContentType(ContentType.JSON);
        }
        if (hasBody) {
            builder.setRequestBody(body);
        }
    }

    /** Executes a GraphQL query or mutation via SHAFT {@link GraphQlRequestBuilder}. */
    @Tool(name = "api_graphql", description = "executes a GraphQL query or mutation via SHAFT GraphQlRequestBuilder with optional variables and headers")
    public Map<String, Object> graphql(
            String baseUrl,
            @ToolParam(required = false, description = "GraphQL endpoint path (default /graphql)") String endpoint,
            String query,
            @ToolParam(required = false, description = "JSON object of GraphQL variables") String variablesJson,
            @ToolParam(required = false, description = "optional operation name") String operationName,
            @ToolParam(required = false, description = "JSON object of headers") String headersJson,
            @ToolParam(required = false, description = "named session ID") String sessionId,
            @ToolParam(required = false, description = "stateless one-shot scope") Boolean stateless) {
        return McpSessionRegistry.runInScope(sessionId, stateless, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            SHAFT.API client = resolveClient(session, baseUrl, false);
            String path = (endpoint == null || endpoint.isBlank()) ? "/graphql" : endpoint.trim();
            GraphQlRequestBuilder gql = new GraphQlRequestBuilder(client, path).query(query);
            if (operationName != null && !operationName.isBlank()) {
                gql.operationName(operationName.trim());
            }
            if (variablesJson != null && !variablesJson.isBlank()) {
                gql.variables(MAPPER.readValue(variablesJson, Map.class));
            }
            Map<String, String> headers = new LinkedHashMap<>(session.apiDefaultHeaders());
            headers.putAll(parseStringMap(headersJson));
            headers.forEach(gql::addHeader);
            gql.perform();
            return summarizeResponse(session.sessionId, client.getResponse());
        });
    }

    /** Invokes or probes a gRPC unary endpoint over HTTP/2 transcode or verifies TCP reachability. */
    @Tool(name = "api_grpc_unary", description = "invokes or probes a gRPC unary endpoint over HTTP/2/gRPC-Web JSON transcode or verifies TCP channel reachability")
    public Map<String, Object> grpcUnary(
            String target,
            @ToolParam(required = false, description = "service/method path e.g. /package.Service/Method") String methodPath,
            @ToolParam(required = false, description = "JSON request payload") String requestJson,
            @ToolParam(required = false, description = "JSON metadata headers") String headersJson) {
        if (target == null || target.isBlank()) {
            throw new IllegalArgumentException("gRPC target (host:port or https://host:port) must not be blank.");
        }
        String trimmedTarget = target.trim();
        java.net.URI uri = parseGrpcUri(trimmedTarget);
        String hostname = stripIpv6Brackets(uri.getHost());
        int port = uri.getPort() > 0 ? uri.getPort() : ("http".equalsIgnoreCase(uri.getScheme()) ? 80 : 443);
        String probeError = probeTcpPort(hostname, port);
        boolean reachable = probeError == null;
        return buildGrpcResponse(trimmedTarget, methodPath, requestJson, headersJson, reachable, probeError);
    }

    private static java.net.URI parseGrpcUri(String trimmedTarget) {
        String withScheme = (trimmedTarget.startsWith("http://") || trimmedTarget.startsWith("https://"))
                ? trimmedTarget
                : "https://" + trimmedTarget;
        java.net.URI uri = java.net.URI.create(withScheme);
        if (uri.getHost() == null || uri.getHost().isBlank()) {
            throw new IllegalArgumentException("Unable to parse hostname from gRPC target: " + trimmedTarget);
        }
        return uri;
    }

    private static String stripIpv6Brackets(String hostname) {
        if (hostname.startsWith("[") && hostname.endsWith("]") && hostname.length() > 2) {
            return hostname.substring(1, hostname.length() - 1);
        }
        return hostname;
    }

    private static @Nullable String probeTcpPort(String hostname, int port) {
        try (Socket socket = new Socket()) {
            socket.connect(new java.net.InetSocketAddress(hostname, port), 3000);
            return null;
        } catch (Exception ex) {
            return ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage();
        }
    }

    private Map<String, Object> buildGrpcResponse(
            String trimmedTarget, @Nullable String methodPath, @Nullable String requestJson,
            @Nullable String headersJson, boolean reachable, @Nullable String probeError) {
        String resolvedMethod = methodPath == null ? "" : methodPath.trim();
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("target", trimmedTarget);
        out.put("methodPath", resolvedMethod);
        out.put("channelReachable", reachable);
        if (probeError != null && !probeError.isBlank()) {
            out.put("probeError", probeError);
        }
        if (trimmedTarget.startsWith("http://") || trimmedTarget.startsWith("https://")) {
            SHAFT.API client = new SHAFT.API(trimmedTarget);
            RequestBuilder req = client.post(resolvedMethod)
                    .setContentType(ContentType.JSON)
                    .setRequestBody(requestJson == null || requestJson.isBlank() ? "{}" : requestJson);
            parseStringMap(headersJson).forEach(req::addHeader);
            req.performRequest();
            out.put("response", summarizeResponse("grpc-http", client.getResponse()));
        } else {
            out.put("note", reachable
                    ? "Raw TCP/HTTP2 gRPC socket reachable; supply an HTTP/2/gRPC-JSON transcode URL (https://...) or generated stub for binary protobuf framing."
                    : "gRPC endpoint unreachable from local host.");
        }
        return out;
    }

    /** Consumes a bounded Server-Sent Events (SSE) stream and returns parsed event records. */
    @Tool(name = "api_sse_sample", description = "consumes a bounded Server-Sent Events (SSE) stream via RequestBuilder.performStream() and returns parsed events")
    public Map<String, Object> sseSample(
            String baseUrl,
            @ToolParam(required = false, description = "SSE stream path") String endpoint,
            @ToolParam(required = false, description = "HTTP method GET (default) or POST") String method,
            @ToolParam(required = false, description = "maximum SSE frames to collect (default 20)") Integer maxEvents,
            @ToolParam(required = false, description = "JSON headers") String headersJson,
            @ToolParam(required = false, description = "optional request body for POST SSE") String body) {
        SHAFT.API client = new SHAFT.API(requireNonBlank(baseUrl, "baseUrl"));
        String path = endpoint == null ? "" : endpoint.trim();
        RequestBuilder builder = "POST".equalsIgnoreCase(method) ? client.post(path) : client.get(path);
        parseStringMap(headersJson).forEach(builder::addHeader);
        if (body != null && !body.isBlank()) {
            builder.setRequestBody(body);
        }
        int cap = Math.max(1, Math.min(maxEvents == null ? 20 : maxEvents, 500));
        List<SseEvent> events = builder.performStream(cap);
        List<Map<String, Object>> encoded = new ArrayList<>();
        for (SseEvent evt : events) {
            encoded.add(Map.of(
                    "id", evt.id() == null ? "" : evt.id(),
                    "event", evt.event() == null ? "message" : evt.event(),
                    "data", trim(evt.data(), 4000),
                    "retryMs", evt.retryMs()));
        }
        return Map.of("eventCount", encoded.size(), "events", encoded);
    }

    /** Validates a JSON payload against a JSON Schema (Draft 2020-12 / 7 / 4). */
    @Tool(name = "api_assert_schema", description = "validates a JSON payload or workspace file against a JSON Schema (Draft 2020-12 / 7 / 4)")
    public Map<String, Object> assertSchema(
            @ToolParam(required = false, description = "raw JSON payload string; omit to read from payloadPath") String payloadJson,
            @ToolParam(required = false, description = "workspace-relative JSON payload file path") String payloadPath,
            @ToolParam(required = false, description = "raw JSON Schema string; omit to read from schemaPath") String schemaJson,
            @ToolParam(required = false, description = "workspace-relative JSON Schema file path") String schemaPath) {
        String rawPayload = resolveJsonText(payloadJson, payloadPath, "payload");
        String rawSchema = resolveJsonText(schemaJson, schemaPath, "schema");
        JsonNode payloadNode = MAPPER.readTree(rawPayload);
        JsonNode schemaNode = MAPPER.readTree(rawSchema);
        SchemaRegistry registry = SchemaRegistry.withDefaultDialect(SpecificationVersion.DRAFT_2020_12);
        Schema schema = registry.getSchema(schemaNode);
        List<Error> errors = schema.validate(payloadNode);
        List<String> messages = new ArrayList<>();
        for (Error err : errors) {
            messages.add(err.getInstanceLocation() + ": " + err.getMessage());
        }
        return Map.of("valid", messages.isEmpty(), "errorCount", messages.size(), "errors", messages);
    }

    /** Compares actual vs expected JSON (strict or subset containment) and returns structured mismatches. */
    @Tool(name = "api_compare_json", description = "compares actual vs expected JSON (strict or subset containment) and returns structured path mismatches")
    public Map<String, Object> compareJson(
            String expectedJson,
            String actualJson,
            @ToolParam(required = false, description = "mode: contains (default) or strict") String mode) {
        JsonNode expected = MAPPER.readTree(requireNonBlank(expectedJson, "expectedJson"));
        JsonNode actual = MAPPER.readTree(requireNonBlank(actualJson, "actualJson"));
        boolean strict = "strict".equalsIgnoreCase(mode);
        List<String> diffs = new ArrayList<>();
        diffNodes("$", expected, actual, strict, diffs);
        return Map.of("matched", diffs.isEmpty(), "mode", strict ? "strict" : "contains", "differences", diffs);
    }

    private SHAFT.API resolveClient(McpSessionContext session, String baseUrl, boolean importBrowserCookies) {
        String target = requireNonBlank(baseUrl, "baseUrl");
        SHAFT.API client = session.apiClient();
        if (client == null || !target.equals(session.apiBaseUrl())) {
            client = new SHAFT.API(target);
            session.setApiClient(client, target);
        }
        if (importBrowserCookies) {
            try {
                var browserCookies = McpEngineSessionState.getDriver().browser().getAllCookies();
                Map<String, String> cookies = new LinkedHashMap<>();
                for (var cookie : browserCookies) {
                    cookies.put(cookie.getName(), cookie.getValue());
                }
                session.putApiCookies(cookies);
            } catch (RuntimeException ignored) {
                // No active WebDriver session to bridge from; keep API call functional.
            }
        }
        return client;
    }

    private String resolveJsonText(String inlineJson, String relativePath, String label) {
        if (inlineJson != null && !inlineJson.isBlank()) {
            return inlineJson;
        }
        if (relativePath == null || relativePath.isBlank()) {
            throw new IllegalArgumentException(label + "Json or " + label + "Path must be provided.");
        }
        Path path = workspacePolicy.existing(relativePath, label + " file");
        try {
            return Files.readString(path, StandardCharsets.UTF_8);
        } catch (Exception e) {
            throw new IllegalArgumentException("Unable to read " + label + " file inside workspace.", e);
        }
    }

    private static void diffNodes(String path, JsonNode expected, JsonNode actual, boolean strict, List<String> diffs) {
        if (actual == null) {
            diffs.add(path + ": missing actual value");
            return;
        }
        if (expected.isObject()) {
            diffObjectNodes(path, expected, actual, strict, diffs);
            return;
        }
        if (expected.isArray()) {
            diffArrayNodes(path, expected, actual, strict, diffs);
            return;
        }
        if (!expected.equals(actual)) {
            diffs.add(path + ": expected " + expected + " got " + actual);
        }
    }

    private static void diffObjectNodes(
            String path, JsonNode expected, JsonNode actual, boolean strict, List<String> diffs) {
        if (!actual.isObject()) {
            diffs.add(path + ": expected object but got " + actual.getNodeType());
            return;
        }
        expected.properties().forEach(entry ->
                diffNodes(path + "." + entry.getKey(), entry.getValue(), actual.get(entry.getKey()), strict, diffs));
        if (strict) {
            actual.properties().forEach(entry -> {
                if (!expected.has(entry.getKey())) {
                    diffs.add(path + "." + entry.getKey() + ": unexpected extra field");
                }
            });
        }
    }

    private static void diffArrayNodes(
            String path, JsonNode expected, JsonNode actual, boolean strict, List<String> diffs) {
        if (!actual.isArray()) {
            diffs.add(path + ": expected array but got " + actual.getNodeType());
            return;
        }
        if (strict && expected.size() != actual.size()) {
            diffs.add(path + ": expected size " + expected.size() + " got " + actual.size());
        }
        int limit = Math.min(expected.size(), actual.size());
        for (int i = 0; i < limit; i++) {
            diffNodes(path + "[" + i + "]", expected.get(i), actual.get(i), strict, diffs);
        }
        if (expected.size() > actual.size()) {
            diffs.add(path + ": missing " + (expected.size() - actual.size()) + " array element(s)");
        }
    }

    private static RestActions.RequestType parseRequestType(String method) {
        if (method == null || method.isBlank()) {
            return RestActions.RequestType.GET;
        }
        return switch (method.trim().toUpperCase(Locale.ROOT)) {
            case "POST" -> RestActions.RequestType.POST;
            case "PUT" -> RestActions.RequestType.PUT;
            case "PATCH" -> RestActions.RequestType.PATCH;
            case "DELETE" -> RestActions.RequestType.DELETE;
            default -> RestActions.RequestType.GET;
        };
    }

    @SuppressWarnings("ReferenceEquality")
    private static boolean isSameInstance(@Nullable Object a, @Nullable Object b) {
        return a == b;
    }

    @SuppressWarnings("unchecked")
    private static Map<String, String> parseStringMap(@Nullable String json) {
        if (json == null || json.isBlank()) {
            return Map.of();
        }
        Map<String, Object> raw = MAPPER.readValue(json, Map.class);
        Map<String, String> out = new LinkedHashMap<>();
        raw.forEach((k, v) -> out.put(k, v == null ? "" : String.valueOf(v)));
        return out;
    }

    private static Map<String, Object> summarizeResponse(String sessionId, Response response) {
        Map<String, String> headers = new LinkedHashMap<>();
        if (response.getHeaders() != null) {
            response.getHeaders().forEach(h -> headers.put(h.getName(), maskIfSensitive(h.getName(), h.getValue())));
        }
        String rawBody = response.getBody() == null ? "" : response.getBody().asString();
        return Map.of(
                "sessionId", sessionId,
                "statusCode", response.getStatusCode(),
                "responseTimeMs", response.getTime(),
                "headers", headers,
                "body", trim(rawBody, MAX_BODY_CHARS),
                "truncated", rawBody.length() > MAX_BODY_CHARS);
    }

    private static String maskIfSensitive(String name, String value) {
        String lower = name == null ? "" : name.toLowerCase(Locale.ROOT);
        if (lower.contains("authorization") || lower.contains("cookie") || lower.contains("token") || lower.contains("secret")) {
            return "***";
        }
        return value == null ? "" : value;
    }

    private static String requireNonBlank(String value, String field) {
        if (value == null || value.isBlank()) {
            throw new IllegalArgumentException(field + " must not be blank.");
        }
        return value.trim();
    }

    private static String trim(String text, int max) {
        if (text == null) {
            return "";
        }
        return text.length() <= max ? text : text.substring(0, max);
    }
}
