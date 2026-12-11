package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolOptions;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.net.URI;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;

/**
 * Curated API shortcuts across REST, GraphQL, gRPC, SSE, JSON Schema, JSON diffing,
 * and fluent {@code SHAFT.API} Java snippet emission (#8338).
 */
@Command(mixinStandardHelpOptions = true,
        name = "api",
        description = "API shortcuts: request | snippet | graphql | grpc | sse | schema-check | diff.")
public final class ApiCommand implements Callable<Integer> {

    private static final Set<String> HTTP_METHODS = Set.of("GET", "POST", "PUT", "PATCH", "DELETE", "HEAD");
    private static final Map<String, String> ACTIONS = Map.of(
            "request", "api_request",
            "snippet", "api_generate_snippet",
            "graphql", "api_graphql",
            "grpc", "api_grpc_unary",
            "sse", "api_sse_sample",
            "schema-check", "api_assert_schema",
            "diff", "api_compare_json");

    @Parameters(index = "0", paramLabel = "ACTION", description = "request | snippet | graphql | grpc | sse | schema-check | diff")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Optional HTTP method/URL or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--url", description = "Base URL or full endpoint URL")
    private @Nullable String url;
    @Option(names = "--endpoint", description = "Relative endpoint path")
    private @Nullable String endpoint;
    @Option(names = "--method", description = "HTTP method (GET|POST|PUT|PATCH|DELETE|HEAD)")
    private @Nullable String method;
    @Option(names = "--headers", description = "Request headers as JSON object")
    private @Nullable String headersJson;
    @Option(names = "--body", description = "Request payload body")
    private @Nullable String body;
    @Option(names = "--content-type", description = "Request Content-Type header")
    private @Nullable String contentType;
    @Option(names = "--assert-status", description = "Expected HTTP status code for --emit-java")
    private @Nullable Integer assertStatus;
    @Option(names = "--assert-json", description = "Semicolon-delimited jsonPath=expected assertions for --emit-java")
    private @Nullable String assertJson;
    @Option(names = "--emit-java", description = "Emit copy-paste fluent SHAFT.API Java snippet")
    private boolean emitJava;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates an {@code api} command backed by the default {@link ConnectionFactory}. */
    public ApiCommand() {
        this(new ConnectionFactory());
    }

    /** Creates an {@code api} command using a supplied MCP connector. */
    public ApiCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        List<String> merged = buildKeyValues();
        return AliasSupport.invokeAction(ACTIONS, action, "api", factory, options, merged, false, spec);
    }

    private List<String> buildKeyValues() {
        List<String> merged = new ArrayList<>(keyValues.stream().filter(s -> s.contains("=")).toList());
        String resolvedMethod = method;
        String resolvedUrl = url;
        for (String token : keyValues) {
            if (token.contains("=")) {
                continue;
            }
            String upper = token.trim().toUpperCase(Locale.ROOT);
            if (resolvedMethod == null && HTTP_METHODS.contains(upper)) {
                resolvedMethod = upper;
            } else if (resolvedUrl == null && (token.startsWith("http://") || token.startsWith("https://"))) {
                resolvedUrl = token.trim();
            }
        }
        if (resolvedUrl != null && !resolvedUrl.isBlank()) {
            splitBaseAndEndpoint(resolvedUrl, merged);
        }
        addIfSet(merged, "method", resolvedMethod);
        addIfSet(merged, "endpoint", endpoint);
        addIfSet(merged, "headersJson", headersJson);
        addIfSet(merged, "body", body);
        addIfSet(merged, "contentType", contentType);
        if (assertStatus != null) {
            addIfSet(merged, "assertStatus", String.valueOf(assertStatus));
        }
        addIfSet(merged, "assertJson", assertJson);
        if (emitJava) {
            addIfSet(merged, "emitJava", "true");
        }
        return merged;
    }

    private static void splitBaseAndEndpoint(String fullUrl, List<String> merged) {
        if (merged.stream().anyMatch(s -> s.startsWith("baseUrl="))) {
            return;
        }
        try {
            URI uri = URI.create(fullUrl.trim());
            if (uri.getScheme() != null && uri.getAuthority() != null) {
                String base = uri.getScheme() + "://" + uri.getAuthority();
                StringBuilder ep = new StringBuilder(uri.getRawPath() == null ? "" : uri.getRawPath());
                if (uri.getRawQuery() != null && !uri.getRawQuery().isBlank()) {
                    ep.append('?').append(uri.getRawQuery());
                }
                addIfSet(merged, "baseUrl", base);
                if (!ep.isEmpty()) {
                    addIfSet(merged, "endpoint", ep.toString());
                }
                return;
            }
        } catch (IllegalArgumentException ignored) {
            // Fall through and pass raw URL as baseUrl.
        }
        addIfSet(merged, "baseUrl", fullUrl.trim());
    }

    private static void addIfSet(List<String> out, String key, @Nullable String value) {
        if (value != null && !value.isBlank() && out.stream().noneMatch(s -> s.startsWith(key + "="))) {
            out.add(key + "=" + value.trim());
        }
    }
}
