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
 * Curated desktop automation shortcuts across native accessibility, Xvfb headless displays, OCR, and SikuliX.
 */
@Command(mixinStandardHelpOptions = true,
        name = "desktop",
        description = "Desktop shortcuts: start | windows | inspect | click | type | hotkey | ocr | match | screenshot.")
public final class DesktopCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "start", "desktop_session_start",
            "windows", "desktop_windows",
            "inspect", "desktop_inspect_tree",
            "click", "desktop_click",
            "type", "desktop_type",
            "hotkey", "desktop_hotkey",
            "ocr", "desktop_ocr_read",
            "match", "desktop_visual_click",
            "screenshot", "desktop_screenshot");

    @Parameters(index = "0", paramLabel = "ACTION", description = "start | windows | inspect | click | type | hotkey | ocr | match | screenshot")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Creates a {@code desktop} command backed by the default {@link ConnectionFactory}. */
    public DesktopCommand() {
        this(new ConnectionFactory());
    }

    /** Creates a {@code desktop} command using a supplied MCP connector. */
    public DesktopCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        boolean stateless = "windows".equalsIgnoreCase(action) || "ocr".equalsIgnoreCase(action);
        return AliasSupport.invokeAction(ACTIONS, action, "desktop", factory, options, keyValues, !stateless, spec);
    }
}
