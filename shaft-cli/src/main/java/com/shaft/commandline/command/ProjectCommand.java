package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated SHAFT project lifecycle shortcuts: create, upgrade, agent bootstrap, CI init, guardrails, scenarios, and verify (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "project",
        description = "Project shortcuts: create | upgrade | init-agents | init-ci | guardrails | scenarios | verify.")
public final class ProjectCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "create", "shaft_project_create",
            "upgrade", "shaft_project_upgrade",
            "init-agents", "shaft_project_init_agents",
            "init-ci", "shaft_project_init_ci",
            "guardrails", "test_code_guardrails_check",
            "scenarios", "test_automation_scenarios",
            "codegen-v2", "codegen_fullstack",
            "verify", "verify_run_focused");

    @Parameters(index = "0", paramLabel = "ACTION", description = "create | upgrade | init-agents | init-ci | guardrails | scenarios | verify")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--path", description = "Workspace file or directory to scan with project guardrails")
    private @Nullable String path;
    @Option(names = "--browsers", description = "Comma-separated browsers for init-ci e.g. chrome,firefox")
    private @Nullable String browsers;
    @Option(names = "--os", description = "GitHub Actions runner OS for init-ci (default ubuntu-latest)")
    private @Nullable String osRunner;
    @Option(names = "--java-version", description = "Java version for init-ci (default 25)")
    private @Nullable String javaVersion;
    @Option(names = "--build-tool", description = "auto | maven | gradle for init-ci")
    private @Nullable String buildTool;
    @Option(names = "--project-dir", description = "Target project directory (default .)")
    private @Nullable String projectDir;
    @Option(names = "--overwrite", description = "Overwrite existing workflow when running init-ci")
    private boolean overwrite;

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
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        List<String> merged = new ArrayList<>(keyValues);
        if ("guardrails".equals(normalized) || "init-ci".equals(normalized)) {
            if (factory instanceof ConnectionFactory) {
                options.stateless = true;
            }
            addIfSet(merged, "path", path);
            addIfSet(merged, "projectDir", projectDir);
            addIfSet(merged, "os", osRunner);
            addIfSet(merged, "javaVersion", javaVersion);
            addIfSet(merged, "buildTool", buildTool);
            if (overwrite) {
                addIfSet(merged, "overwrite", "true");
            }
            if (browsers != null && !browsers.isBlank()) {
                List<String> list = java.util.Arrays.stream(browsers.split(","))
                        .map(String::trim).filter(s -> !s.isEmpty()).toList();
                addIfSet(merged, "browsers", Json.MAPPER.writeValueAsString(list));
            }
        }
        return AliasSupport.invokeAction(ACTIONS, normalized, "project", factory, options, merged, false, spec);
    }

    private static void addIfSet(List<String> out, String key, @Nullable String value) {
        if (value != null && !value.isBlank() && out.stream().noneMatch(s -> s.startsWith(key + "="))) {
            out.add(key + "=" + value.trim());
        }
    }
}
