package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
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
 * Zero-daemon stateless properties catalog, validator, effective precedence inspector,
 * profile discovery, and secrets initializer (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "properties",
        description = "Properties shortcuts: list | validate | effective | profiles | init-secrets.")
public final class PropertiesCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "list", "properties_list",
            "validate", "properties_validate",
            "effective", "properties_effective",
            "profiles", "properties_profiles",
            "init-secrets", "properties_init_secrets");

    @Parameters(index = "0", paramLabel = "ACTION",
            description = "list | validate | effective | profiles | init-secrets")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Optional filters or key=value arguments.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--category", description = "Filter property catalog by interface/category")
    private @Nullable String category;
    @Option(names = "--query", description = "Substring query against property keys and descriptions")
    private @Nullable String query;
    @Option(names = "--profile", description = "Environment profile subdirectory under properties/")
    private @Nullable String profile;
    @Option(names = "--project-dir", description = "Project root directory (default .)")
    private @Nullable String projectDir;
    @Option(names = "--platform", description = "Target platform for matrix check (web|android|ios)")
    private @Nullable String platform;
    @Option(names = "--execution", description = "Execution target (local|browserstack|lambdatest|saucelabs)")
    private @Nullable String execution;
    @Option(names = "--device-os", description = "Device or OS label for matrix check")
    private @Nullable String deviceOs;
    @Option(names = "--app", description = "Mobile app alias or URL for matrix check")
    private @Nullable String appAlias;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public PropertiesCommand() {
        this(new ConnectionFactory());
    }

    /**
     * Creates the command with an explicit connection factory.
     *
     * @param factory the connection factory
     */
    public PropertiesCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        String tool = AliasSupport.resolve(ACTIONS, normalized, "properties", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        if (factory instanceof ConnectionFactory) {
            options.stateless = true;
        }
        List<String> merged = new ArrayList<>(keyValues);
        addIfSet(merged, "category", category);
        addIfSet(merged, "query", query);
        addIfSet(merged, "profile", profile);
        addIfSet(merged, "projectDir", projectDir);
        addIfSet(merged, "platform", platform);
        addIfSet(merged, "execution", execution);
        addIfSet(merged, "deviceOs", deviceOs);
        addIfSet(merged, "appAlias", appAlias);
        return ToolInvoker.invoke(factory, tool, options, merged, false,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    private static void addIfSet(List<String> out, String key, @Nullable String value) {
        if (value != null && !value.isBlank() && out.stream().noneMatch(s -> s.startsWith(key + "="))) {
            out.add(key + "=" + value.trim());
        }
    }
}
