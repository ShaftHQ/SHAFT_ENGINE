package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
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
import java.util.concurrent.Callable;

/**
 * Curated API shortcuts across REST, GraphQL, gRPC, SSE, JSON Schema, and JSON diffing (#8338).
 */
@Command(mixinStandardHelpOptions = true,
        name = "api",
        description = "API shortcuts: request | graphql | grpc | sse | schema-check | diff (supports --assert-status, --assert-json, --emit-java).")
public final class ApiCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "request", "api_request",
            "graphql", "api_graphql",
            "grpc", "api_grpc_unary",
            "sse", "api_sse_sample",
            "schema-check", "api_assert_schema",
            "diff", "api_compare_json");

    @Parameters(index = "0", paramLabel = "ACTION", description = "request | graphql | grpc | sse | schema-check | diff")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Positional HTTP method/URL or arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--assert-status", description = "Expected HTTP status code for response assertion / Java snippet.")
    private Integer assertStatus;

    @Option(names = "--assert-json", description = "JSONPath=expected assertion e.g. $.id=123.")
    private String assertJson = "";

    @Option(names = "--emit-java", description = "Emit fluent SHAFT.API Java code in javaSnippet.")
    private boolean emitJava;

    @Option(names = "--body", description = "Request body payload as JSON or text.")
    private String body = "";

    @Option(names = "--content-type", description = "Request content type e.g. application/json.")
    private String contentType = "";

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
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        List<String> resolved = new ArrayList<>();
        List<String> positional = splitKeyValues(keyValues, resolved);
        if ("request".equals(normalized) && !positional.isEmpty()) {
            applyPositionalRequest(positional, resolved);
        }
        appendRequestOptions(resolved);
        return AliasSupport.invokeAction(ACTIONS, action, "api", factory, options, resolved, false, spec);
    }

    private static List<String> splitKeyValues(List<String> raw, List<String> resolved) {
        List<String> positional = new ArrayList<>();
        for (String item : raw) {
            (item.contains("=") ? resolved : positional).add(item);
        }
        return positional;
    }

    private void appendRequestOptions(List<String> resolved) {
        if (assertStatus != null && assertStatus > 0) {
            resolved.add("assertStatus=" + assertStatus);
        }
        addNonBlank(resolved, "assertJson", assertJson);
        if (emitJava) {
            resolved.add("emitJava=true");
        }
        addNonBlank(resolved, "body", body);
        addNonBlank(resolved, "contentType", contentType);
    }

    private static void addNonBlank(List<String> resolved, String key, String value) {
        if (value != null && !value.isBlank()) {
            resolved.add(key + "=" + value);
        }
    }

    private static void applyPositionalRequest(List<String> positional, List<String> resolved) {
        String first = positional.getFirst().trim();
        String urlToken = first;
        if (!first.startsWith("http://") && !first.startsWith("https://")) {
            if (resolved.stream().noneMatch(kv -> kv.startsWith("method="))) {
                resolved.add("method=" + first.toUpperCase(Locale.ROOT));
            }
            urlToken = positional.size() > 1 ? positional.get(1).trim() : "";
        }
        if (!urlToken.isBlank() && resolved.stream().noneMatch(kv -> kv.startsWith("baseUrl="))) {
            try {
                URI uri = URI.create(urlToken);
                if (uri.getScheme() != null && uri.getAuthority() != null) {
                    resolved.add("baseUrl=" + uri.getScheme() + "://" + uri.getAuthority());
                    String ep = (uri.getRawPath() == null || uri.getRawPath().isEmpty() ? "/" : uri.getRawPath())
                            + (uri.getRawQuery() != null ? "?" + uri.getRawQuery() : "");
                    if (resolved.stream().noneMatch(kv -> kv.startsWith("endpoint="))) {
                        resolved.add("endpoint=" + ep);
                    }
                    return;
                }
            } catch (IllegalArgumentException ignored) {
                // Fall back to passing raw URL token cleanly.
            }
            resolved.add("baseUrl=" + urlToken);
        }
    }
}
