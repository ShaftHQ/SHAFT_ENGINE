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
 * Curated interactive exploration shortcuts across ARIA snapshots, intent discovery, accessibility, and planner probes.
 */
@Command(mixinStandardHelpOptions = true,
        name = "explore",
        description = "Exploration shortcuts: intent | aria | a11y | plan | tree | windows.")
public final class ExploreCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "intent", "browser_open_intent",
            "aria", "browser_aria_snapshot",
            "a11y", "browser_accessibility_audit",
            "plan", "test_plan_explore",
            "graph", "explore_state_graph",
            "copilot", "explore_copilot_step",
            "tree", "desktop_inspect_tree",
            "windows", "desktop_windows");

    @Parameters(index = "0", paramLabel = "ACTION", description = "intent | aria | a11y | plan | tree | windows")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates an {@code explore} command backed by the default {@link ConnectionFactory}. */
    public ExploreCommand() {
        this(new ConnectionFactory());
    }

    /** Creates an {@code explore} command using a supplied MCP connector. */
    public ExploreCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        boolean requiresSession = !"plan".equalsIgnoreCase(action) && !"windows".equalsIgnoreCase(action);
        return AliasSupport.invokeAction(ACTIONS, action, "explore", factory, options, keyValues, requiresSession, spec);
    }
}
