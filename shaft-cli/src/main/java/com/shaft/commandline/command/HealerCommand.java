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
 * Curated self-healing and diagnostic shortcuts backed by SHAFT Healer and Doctor tools.
 */
@Command(mixinStandardHelpOptions = true,
        name = "healer",
        aliases = {"heal"},
        description = "Self-healing shortcuts: run | verify | propose | advisory | suggest | cause | trace.")
public final class HealerCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "run", "healer_run_failed_test",
            "verify", "verify_run_focused",
            "target", "healer_heal_target",
            "propose", "doctor_propose_healed_locator",
            "advisory", "doctor_propose_advisory_locator",
            "suggest", "doctor_suggest_fix",
            "cause", "doctor_cause_label",
            "trace", "doctor_analyze_trace");

    @Parameters(index = "0", paramLabel = "ACTION", description = "run | verify | propose | advisory | suggest | cause | trace")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code healer} command backed by the default {@link ConnectionFactory}. */
    public HealerCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code healer} command using a supplied MCP connector. */
    public HealerCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        return AliasSupport.invokeAction(ACTIONS, action, "healer", factory, options, keyValues, false, spec);
    }
}
