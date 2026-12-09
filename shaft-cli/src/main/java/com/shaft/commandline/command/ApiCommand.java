package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolOptions;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated API shortcuts across REST, GraphQL, gRPC, SSE, JSON Schema, and JSON diffing.
 */
@Command(mixinStandardHelpOptions = true,
        name = "api",
        description = "API shortcuts: request | graphql | grpc | sse | schema-check | diff.")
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

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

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
        return AliasSupport.invokeAction(ACTIONS, action, "api", factory, options, keyValues, false, spec);
    }
}
