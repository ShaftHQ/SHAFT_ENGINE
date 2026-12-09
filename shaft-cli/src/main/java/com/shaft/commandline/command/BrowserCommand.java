package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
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
 * Curated browser shortcuts. Pure alias over {@code call}; requires a live session.
 */
@Command(mixinStandardHelpOptions = true,
        name = "browser", description = "Browser shortcuts: init | quit | navigate | refresh | back | forward | resize | screenshot | dom | url | title | tabs | alert | console | network | route | unroute | storage-save | storage-load | emulate | cookies | a11y | aria | lighthouse | display-mode.")
public final class BrowserCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("init", "driver_initialize"),
            Map.entry("quit", "driver_quit"),
            Map.entry("display-mode", "driver_switch_display_mode"),
            Map.entry("navigate", "browser_navigate"),
            Map.entry("refresh", "browser_refresh"),
            Map.entry("back", "browser_navigate_back"),
            Map.entry("forward", "browser_navigate_forward"),
            Map.entry("resize", "browser_set_window_size"),
            Map.entry("screenshot", "browser_take_screenshot"),
            Map.entry("dom", "browser_get_page_dom"),
            Map.entry("url", "browser_get_current_url"),
            Map.entry("title", "browser_get_title"),
            Map.entry("tabs", "browser_tabs"),
            Map.entry("alert", "browser_handle_alert"),
            Map.entry("console", "browser_console_logs"),
            Map.entry("network", "browser_network_requests"),
            Map.entry("route", "browser_route"),
            Map.entry("unroute", "browser_unroute"),
            Map.entry("storage-save", "browser_storage_state_save"),
            Map.entry("storage-load", "browser_storage_state_load"),
            Map.entry("emulate", "browser_emulate"),
            Map.entry("cookies", "browser_cookies"),
            Map.entry("a11y", "browser_accessibility_audit"),
            Map.entry("aria", "browser_aria_snapshot"),
            Map.entry("lighthouse", "browser_lighthouse_audit"));

    @Parameters(index = "0", paramLabel = "ACTION", description = "Browser action verb")
    private String action;

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options;

    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public BrowserCommand() {
        this(new ConnectionFactory());
    }

    /** @param factory the connection factory */
    public BrowserCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String tool = AliasSupport.resolve(ACTIONS, action, "browser", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        return ToolInvoker.invoke(factory, tool, options, keyValues, true,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }
}
