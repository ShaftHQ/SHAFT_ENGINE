package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.McpClient;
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
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated mobile automation shortcuts spanning emulator/simulator lifecycle, device control,
 * and Appium inspector live recording (#8338).
 */
@Command(mixinStandardHelpOptions = true,
        name = "mobile",
        description = "Mobile shortcuts: emulator-list | emulator-start | emulator-stop | install | uninstall | reset | launch | background | contexts | switch-context | tree | tap | tap-coords | swipe | rotate | hide-keyboard | key | deeplink | geolocation | permissions | biometrics | logs | file | toolchain | inspector-start | inspector-status | inspector-stop | inspector-record.")
public final class MobileCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("emulator-list", "mobile_emulator_list"),
            Map.entry("emulator-start", "mobile_emulator_start"),
            Map.entry("emulator-stop", "mobile_emulator_stop"),
            Map.entry("install", "mobile_install_app"),
            Map.entry("uninstall", "mobile_uninstall_app"),
            Map.entry("reset", "mobile_reset_app"),
            Map.entry("launch", "mobile_activate_app"),
            Map.entry("background", "mobile_background_app"),
            Map.entry("contexts", "mobile_get_contexts"),
            Map.entry("switch-context", "mobile_switch_context"),
            Map.entry("tree", "mobile_get_accessibility_tree"),
            Map.entry("tap", "element_click"),
            Map.entry("tap-coords", "mobile_tap_coordinates"),
            Map.entry("swipe", "mobile_swipe"),
            Map.entry("rotate", "mobile_rotate"),
            Map.entry("hide-keyboard", "mobile_hide_keyboard"),
            Map.entry("key", "mobile_keyboard_key"),
            Map.entry("deeplink", "mobile_open_deep_link"),
            Map.entry("geolocation", "mobile_set_geolocation"),
            Map.entry("permissions", "mobile_set_permissions"),
            Map.entry("biometrics", "mobile_biometric_match"),
            Map.entry("logs", "mobile_log_stream"),
            Map.entry("file", "mobile_file_push_pull"),
            Map.entry("toolchain", "mobile_toolchain_status"),
            Map.entry("inspector-start", "mobile_inspector_record_start"),
            Map.entry("inspector-status", "mobile_inspector_record_status"),
            Map.entry("inspector-stop", "mobile_inspector_record_stop"),
            Map.entry("inspector-record", "mobile_inspector_record_start"));

    @Parameters(index = "0", paramLabel = "ACTION", description = "Mobile action verb")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--platform", description = "Target mobile platform hint (android|ios)")
    private @Nullable String platform;
    @Option(names = "--output-path", description = "Recording output JSON path")
    private @Nullable String outputPath;
    @Option(names = "--goal", description = "Optional recording goal label")
    private @Nullable String sessionGoal;
    @Option(names = "--class-name", description = "Generated test class name for inspector-record")
    private @Nullable String className;
    @Option(names = "--package", description = "Generated test package for inspector-record")
    private @Nullable String packageName;
    @Option(names = "--output-dir", description = "Generated output directory for inspector-record")
    private @Nullable String outputDir;
    @Option(names = "--replay", description = "Replay generated mobile test after stopping")
    private boolean replay;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code mobile} command backed by the default {@link ConnectionFactory}. */
    public MobileCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code mobile} command using a supplied MCP connector. */
    public MobileCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        if ("inspector-record".equals(normalized)) {
            return runInspectorRecord();
        }
        boolean stateless = "emulator-list".equals(normalized) || "toolchain".equals(normalized);
        List<String> merged = buildKeyValues();
        return AliasSupport.invokeAction(ACTIONS, normalized, "mobile", factory, options, merged, !stateless, spec);
    }

    private int runInspectorRecord() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        try (McpClient client = openClient()) {
            CallToolResult started = client.callTool(
                    "mobile_inspector_record_start",
                    ToolInvoker.buildArguments("mobile_inspector_record_start", options, buildKeyValues()));
            if (started.isError()) {
                err.println(started.text());
                err.flush();
                return 1;
            }
            waitForInteractiveEnter(out);
            CallToolResult stopped = client.callTool("mobile_inspector_record_stop", Json.newObject());
            if (stopped.isError()) {
                err.println(stopped.text());
                err.flush();
                return 1;
            }
            CallToolResult generated = client.callTool("capture_generate_replay", buildReplayGenArgs());
            PrintWriter target = generated.isError() ? err : out;
            target.println(generated.text());
            target.flush();
            return generated.isError() ? 1 : 0;
        }
    }

    private void waitForInteractiveEnter(PrintWriter out) {
        if (options.json) {
            return;
        }
        out.println("Mobile inspector recording started. Press Enter when ready to stop and generate code...");
        out.flush();
        try {
            if (System.in.available() >= 0) {
                System.in.read();
            }
        } catch (IOException ignored) {
            // Non-interactive stream falls through to immediate stop/generate.
        }
    }

    private ObjectNode buildReplayGenArgs() {
        ObjectNode genArgs = Json.newObject();
        genArgs.put("backend", "mobile");
        genArgs.put("replay", replay);
        putIfSet(genArgs, "sessionPath", outputPath);
        putIfSet(genArgs, "outputDirectory", outputDir);
        putIfSet(genArgs, "packageName", packageName);
        putIfSet(genArgs, "className", className);
        return genArgs;
    }

    private static void putIfSet(ObjectNode obj, String key, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            obj.put(key, value.trim());
        }
    }

    private McpClient openClient() {
        if (factory instanceof ConnectionFactory cf) {
            Boolean headless = options.headed ? Boolean.FALSE : options.headless;
            return cf.connect(true, options.stdioOk, options.sessionName, options.autoSession, null, headless);
        }
        return factory.connect(true, options.stdioOk);
    }

    private List<String> buildKeyValues() {
        List<String> merged = new ArrayList<>(keyValues);
        addIfSet(merged, "platform", platform);
        addIfSet(merged, "outputPath", outputPath);
        addIfSet(merged, "sessionGoal", sessionGoal);
        return merged;
    }

    private static void addIfSet(List<String> out, String key, @Nullable String value) {
        if (value != null && !value.isBlank() && out.stream().noneMatch(s -> s.startsWith(key + "="))) {
            out.add(key + "=" + value.trim());
        }
    }
}
