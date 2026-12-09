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
 * Curated workspace-governed shell and remote Docker/SSH execution shortcuts.
 */
@Command(mixinStandardHelpOptions = true,
        name = "terminal",
        description = "Terminal shortcuts: exec | run.")
public final class TerminalCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "exec", "terminal_exec",
            "run", "terminal_exec");

    @Parameters(index = "0", paramLabel = "ACTION", description = "exec | run")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code terminal} command backed by the default {@link ConnectionFactory}. */
    public TerminalCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code terminal} command using a supplied MCP connector. */
    public TerminalCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        return AliasSupport.invokeAction(ACTIONS, action, "terminal", factory, options, keyValues, false, spec);
    }
}
