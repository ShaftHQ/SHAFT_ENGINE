package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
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
 * Visual regression baseline diff triage shortcuts ({@code list | accept | reject}) (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "visual",
        description = "Visual baseline shortcuts: list | accept | reject.")
public final class VisualCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "list", "visual_baselines_list",
            "accept", "visual_baselines_resolve",
            "reject", "visual_baselines_resolve");

    @Parameters(index = "0", paramLabel = "ACTION", description = "list | accept | reject")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "KEYS", description = "Optional visual baseline keys or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--all", description = "Apply accept/reject across all pending visual diffs")
    private boolean all;
    @Option(names = "--project-dir", description = "Project directory (default .)")
    private @Nullable String projectDir;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public VisualCommand() {
        this(new ConnectionFactory());
    }

    /**
     * Creates the command with an explicit connection factory.
     *
     * @param factory the connection factory
     */
    public VisualCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        String tool = AliasSupport.resolve(ACTIONS, normalized, "visual", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        if (factory instanceof ConnectionFactory) {
            options.stateless = true;
        }
        List<String> merged = new ArrayList<>(keyValues.stream().filter(s -> s.contains("=")).toList());
        if (projectDir != null && !projectDir.isBlank()) {
            merged.add("projectDir=" + projectDir.trim());
        }
        if ("accept".equals(normalized) || "reject".equals(normalized)) {
            merged.add("action=" + normalized);
            if (all) {
                merged.add("all=true");
            }
            List<String> keys = keyValues.stream().filter(s -> !s.contains("=")).toList();
            if (!keys.isEmpty()) {
                merged.add("keys=" + Json.MAPPER.writeValueAsString(keys));
            }
        }
        return ToolInvoker.invoke(factory, tool, options, merged, false,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }
}
