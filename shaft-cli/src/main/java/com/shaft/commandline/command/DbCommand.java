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
 * Curated JDBC database shortcuts: connect, query, execute, schema inspection, and assertions.
 */
@Command(mixinStandardHelpOptions = true,
        name = "db",
        description = "Database shortcuts: connect | query | exec | schema | assert | disconnect.")
public final class DbCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "connect", "db_connect",
            "query", "db_query",
            "exec", "db_execute",
            "schema", "db_inspect_schema",
            "assert", "db_assert_query",
            "disconnect", "db_disconnect");

    @Parameters(index = "0", paramLabel = "ACTION", description = "connect | query | exec | schema | assert | disconnect")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code db} command backed by the default {@link ConnectionFactory}. */
    public DbCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code db} command using a supplied MCP connector. */
    public DbCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        boolean stateless = "query".equalsIgnoreCase(action) || "assert".equalsIgnoreCase(action);
        return AliasSupport.invokeAction(ACTIONS, action, "db", factory, options, keyValues, !stateless, spec);
    }
}
