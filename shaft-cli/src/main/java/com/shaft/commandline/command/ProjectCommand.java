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
 * Curated SHAFT project lifecycle shortcuts: create, upgrade, agent bootstrap, scenarios, and code guardrails.
 */
@Command(mixinStandardHelpOptions = true,
        name = "project",
        description = "Project shortcuts: create | upgrade | init-agents | guardrails | scenarios | verify.")
public final class ProjectCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "create", "shaft_project_create",
            "upgrade", "shaft_project_upgrade",
            "init-agents", "shaft_project_init_agents",
            "guardrails", "test_code_guardrails_check",
            "scenarios", "test_automation_scenarios",
            "codegen-v2", "codegen_fullstack",
            "verify", "verify_run_focused");

    @Parameters(index = "0", paramLabel = "ACTION", description = "create | upgrade | init-agents | guardrails | scenarios | verify")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code project} command backed by the default {@link ConnectionFactory}. */
    public ProjectCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code project} command using a supplied MCP connector. */
    public ProjectCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        return AliasSupport.invokeAction(ACTIONS, action, "project", factory, options, keyValues, false, spec);
    }
}
