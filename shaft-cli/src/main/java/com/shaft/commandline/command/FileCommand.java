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
 * Curated workspace-bounded file, PDF, checksum, and assertion shortcuts.
 */
@Command(mixinStandardHelpOptions = true,
        name = "file",
        description = "File shortcuts: read | write | assert.")
public final class FileCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "read", "file_read",
            "write", "file_write",
            "assert", "file_assert");

    @Parameters(index = "0", paramLabel = "ACTION", description = "read | write | assert")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code file} command backed by the default {@link ConnectionFactory}. */
    public FileCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code file} command using a supplied MCP connector. */
    public FileCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        return AliasSupport.invokeAction(ACTIONS, action, "file", factory, options, keyValues, false, spec);
    }
}
