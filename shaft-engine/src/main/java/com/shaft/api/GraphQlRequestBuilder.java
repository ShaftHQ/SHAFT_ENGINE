package com.shaft.api;

import com.shaft.driver.SHAFT;
import io.restassured.http.ContentType;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import javax.annotation.Nullable;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;

/**
 * Fluent GraphQL request builder exposing query/operationName/variables and GraphQL {@code errors[]} assertions.
 */
public final class GraphQlRequestBuilder {
    private static final JsonMapper MAPPER = JsonMapper.builder().build();

    private final SHAFT.API api;
    private final String endpoint;
    private final Map<String, String> headers = new LinkedHashMap<>();
    private String query = "";
    @Nullable
    private Object variables;
    private String operationName = "";
    @Nullable
    private RetryPolicy retryPolicy;

    /**
     * Creates a GraphQL builder targeting {@code endpoint} on the given {@link SHAFT.API} session.
     *
     * @param api      owning API session
     * @param endpoint relative GraphQL endpoint path (e.g. {@code "/graphql"})
     */
    public GraphQlRequestBuilder(SHAFT.API api, String endpoint) {
        this.api = Objects.requireNonNull(api, "api");
        this.endpoint = Objects.requireNonNull(endpoint, "endpoint");
    }

    /** Sets the GraphQL query or mutation document. */
    public GraphQlRequestBuilder query(String query) {
        this.query = Objects.requireNonNull(query, "query");
        return this;
    }

    /** Sets optional GraphQL variables from a Map, record, or POJO. */
    public GraphQlRequestBuilder variables(Object variables) {
        this.variables = variables;
        return this;
    }

    /** Sets the optional GraphQL operation name. */
    public GraphQlRequestBuilder operationName(String operationName) {
        this.operationName = operationName;
        return this;
    }

    /** Adds an HTTP header to the GraphQL POST request. */
    public GraphQlRequestBuilder addHeader(String key, String value) {
        this.headers.put(Objects.requireNonNull(key, "key"), Objects.requireNonNull(value, "value"));
        return this;
    }

    /** Configures an opt-in retry policy for transient failures. */
    public GraphQlRequestBuilder withRetry(RetryPolicy retryPolicy) {
        this.retryPolicy = retryPolicy;
        return this;
    }

    /** Executes the GraphQL POST request and returns the {@link SHAFT.API} session. */
    public SHAFT.API perform() {
        if (query == null || query.isBlank()) {
            throw new IllegalStateException("GraphQL query must be provided before calling perform().");
        }
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("query", query);
        if (operationName != null && !operationName.isBlank()) {
            payload.put("operationName", operationName);
        }
        if (variables != null) {
            payload.put("variables", variables);
        }
        RequestBuilder builder = api.post(endpoint)
                .setContentType(ContentType.JSON)
                .setRequestBody(MAPPER.writeValueAsString(payload));
        if (!headers.isEmpty()) {
            builder.addHeaders(headers);
        }
        if (retryPolicy != null) {
            builder.withRetry(retryPolicy);
        }
        return builder.perform();
    }

    /**
     * Executes the GraphQL request and asserts that HTTP status succeeded and the response
     * JSON contains zero top-level {@code errors[]} entries even when HTTP status is {@code 200 OK}.
     *
     * @return the {@link SHAFT.API} session for further assertions
     */
    public SHAFT.API assertNoGraphQlErrors() {
        perform();
        assertResponseHasNoErrors(api.getResponseBody());
        return api;
    }

    static void assertResponseHasNoErrors(String responseBody) {
        if (responseBody == null || responseBody.isBlank()) {
            throw new AssertionError("GraphQL response body was empty.");
        }
        JsonNode root = MAPPER.readTree(responseBody);
        JsonNode errors = root.get("errors");
        if (errors != null && errors.isArray() && !errors.isEmpty()) {
            throw new AssertionError("GraphQL response contained errors[]: " + errors);
        }
    }
}
