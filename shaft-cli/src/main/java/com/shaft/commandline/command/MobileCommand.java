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
 * Curated mobile automation shortcuts spanning emulator/simulator lifecycle and device control.
 */
@Command(mixinStandardHelpOptions = true,
        name = "mobile",
        description = "Mobile shortcuts: emulator-list | emulator-start | emulator-stop | install | uninstall | reset | launch | background | contexts | switch-context | tree | tap | tap-coords | swipe | rotate | hide-keyboard | key | deeplink | geolocation | permissions | biometrics | logs | file | toolchain.")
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
            Map.entry("toolchain", "mobile_toolchain_status"));

    @Parameters(index = "0", paramLabel = "ACTION", description = "Mobile action verb")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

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
        boolean stateless = "emulator-list".equalsIgnoreCase(action) || "toolchain".equalsIgnoreCase(action);
        return AliasSupport.invokeAction(ACTIONS, action, "mobile", factory, options, keyValues, !stateless, spec);
    }
}
