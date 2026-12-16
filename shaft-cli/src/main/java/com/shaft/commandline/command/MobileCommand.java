package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;

/**
 * Curated mobile automation shortcuts spanning emulator/simulator lifecycle, device control,
 * and Appium Inspector live recording (#8338).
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
            Map.entry("inspector-stop", "mobile_inspector_record_stop"));

    @Parameters(index = "0", paramLabel = "ACTION", description = "Mobile action verb")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--platform", description = "Target mobile platform: Android or iOS.")
    private String platform = "Android";

    @Option(names = "--app", description = "Optional mobile app binary path or URL.")
    private String app = "";

    @Option(names = "--package", description = "Generated test Java package for inspector-record.")
    private String packageName = "";

    @Option(names = "--class-name", description = "Generated test class name for inspector-record.")
    private String className = "";

    @Option(names = "--output-dir", description = "Output project directory for inspector-record codegen.")
    private String outputDir = "";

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

    private static final Set<String> PLATFORM_NAME_ACTIONS = Set.of("toolchain", "inspector-start");
    private static final Set<String> PLATFORM_ACTIONS = Set.of(
            "emulator-start", "emulator-stop", "install", "uninstall", "reset",
            "deeplink", "geolocation", "permissions", "biometrics", "logs", "file");

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        if ("inspector-record".equals(normalized)) {
            return runInspectorRecord();
        }
        List<String> resolved = new ArrayList<>(keyValues);
        if (PLATFORM_NAME_ACTIONS.contains(normalized)) {
            forwardPlatformArgument(resolved, "platformName", "platform", platform);
        } else if (PLATFORM_ACTIONS.contains(normalized)) {
            forwardPlatformArgument(resolved, "platform", "platformName", platform);
        }
        if ("inspector-start".equals(normalized) && !app.isBlank() && !hasKey(resolved, "app")) {
            resolved.add("app=" + app);
        } else if ("install".equals(normalized) && !app.isBlank() && !hasKey(resolved, "appPath")) {
            resolved.add("appPath=" + app);
        }
        boolean stateless = "emulator-list".equals(normalized) || "toolchain".equals(normalized);
        return AliasSupport.invokeAction(ACTIONS, action, "mobile", factory, options, resolved, !stateless, spec);
    }

    private static void forwardPlatformArgument(
            List<String> resolved, String targetKey, String aliasKey, String defaultPlatform) {
        if (hasKey(resolved, targetKey)) {
            return;
        }
        String aliasPrefix = aliasKey + "=";
        for (int i = 0; i < resolved.size(); i++) {
            String entry = resolved.get(i);
            if (entry.startsWith(aliasPrefix)) {
                resolved.set(i, targetKey + "=" + entry.substring(aliasPrefix.length()));
                return;
            }
        }
        resolved.add(targetKey + "=" + defaultPlatform);
    }

    private static boolean hasKey(List<String> resolved, String key) {
        String prefix = key + "=";
        return resolved.stream().anyMatch(kv -> kv.startsWith(prefix));
    }

    private int runInspectorRecord() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        try (McpClient client = factory.connect(true, options.stdioOk)) {
            client.initialize();
            ObjectNode startArgs = Json.newObject().put("platformName", platform);
            if (!app.isBlank()) {
                startArgs.put("app", app);
            }
            CallToolResult startRes = client.callTool("mobile_inspector_record_start", startArgs);
            if (startRes.isError()) {
                err.println(extractText(startRes));
                err.flush();
                return 1;
            }
            if (!options.json) {
                out.println("Mobile Inspector recording started. Press Enter (or stop via inspector-stop) to generate mobile SHAFT code...");
                out.flush();
            }
            waitForInspectorStop(client);
            CallToolResult stopRes = client.callTool("mobile_inspector_record_stop", Json.newObject().put("discard", false));
            return emitInspectorResult(client, stopRes, out);
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            err.println("Interrupted during mobile inspector recording.");
            err.flush();
            return 1;
        }
    }

    private static void waitForInspectorStop(McpClient client) throws InterruptedException {
        long deadline = System.nanoTime() + 600_000_000_000L;
        while (System.nanoTime() < deadline && !enterPressedNonBlocking()) {
            CallToolResult st = client.callTool("mobile_inspector_record_status", Json.newObject());
            JsonNode parsed = tryParse(extractText(st));
            if (!parsed.isEmpty() && !parsed.path("active").asBoolean(true)) {
                return;
            }
            Thread.sleep(500L);
        }
    }

    private int emitInspectorResult(McpClient client, CallToolResult stopRes, PrintWriter out) {
        String stopText = extractText(stopRes);
        JsonNode stopJson = tryParse(stopText);
        String recordingPath = stopJson.path("outputPath").asText("");
        if (recordingPath.isBlank()) {
            out.println(stopText);
            out.flush();
            return stopRes.isError() ? 1 : 0;
        }
        ObjectNode genArgs = Json.newObject()
                .put("sessionPath", recordingPath)
                .put("backend", "mobile");
        putIfPresent(genArgs, "outputDirectory", outputDir);
        putIfPresent(genArgs, "packageName", packageName);
        putIfPresent(genArgs, "className", className);
        CallToolResult genRes = client.callTool("capture_generate_replay", genArgs);
        out.println(extractText(genRes));
        out.flush();
        return genRes.isError() ? 1 : 0;
    }

    private static void putIfPresent(ObjectNode node, String field, String value) {
        if (!value.isBlank()) {
            node.put(field, value);
        }
    }

    private static boolean enterPressedNonBlocking() {
        try {
            if (System.in.available() <= 0) {
                return false;
            }
            int ch = System.in.read();
            return ch == '\n' || ch == '\r';
        } catch (IOException ignored) {
            return false;
        }
    }

    private static String extractText(CallToolResult result) {
        if (result == null || result.content() == null) {
            return "";
        }
        return result.content().stream()
                .map(Content::text)
                .filter(t -> t != null && !t.isBlank())
                .findFirst()
                .orElse("");
    }

    private static JsonNode tryParse(String text) {
        if (text == null || text.isBlank()) {
            return Json.newObject();
        }
        try {
            return Json.MAPPER.readTree(text);
        } catch (RuntimeException ignored) {
            return Json.newObject();
        }
    }
}
