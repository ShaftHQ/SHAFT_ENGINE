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
 * Curated element shortcuts. Pure alias over {@code call}; requires a live session.
 */
@Command(mixinStandardHelpOptions = true,
        name = "element", description = "Element shortcuts: click | type | clear | hover | upload | drag-and-drop | count | highlight | displayed | enabled | selected | select | text | attr | css | prop | scroll | right-click | press | frame | table | screenshot | visual-assert | wait.")
public final class ElementCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("click", "element_click"),
            Map.entry("type", "element_type"),
            Map.entry("clear", "element_clear"),
            Map.entry("hover", "element_hover"),
            Map.entry("upload", "element_upload_file"),
            Map.entry("drag-and-drop", "element_drag_and_drop"),
            Map.entry("count", "element_count"),
            Map.entry("highlight", "element_highlight"),
            Map.entry("displayed", "element_is_displayed"),
            Map.entry("enabled", "element_is_enabled"),
            Map.entry("selected", "element_is_selected"),
            Map.entry("select", "element_select"),
            Map.entry("text", "element_get_text"),
            Map.entry("attr", "element_get_attribute"),
            Map.entry("css", "element_get_css_value"),
            Map.entry("prop", "element_get_dom_property"),
            Map.entry("scroll", "element_scroll_into_view"),
            Map.entry("right-click", "element_right_click"),
            Map.entry("press", "element_press_keys"),
            Map.entry("frame", "element_switch_frame"),
            Map.entry("table", "element_get_table_rows"),
            Map.entry("screenshot", "element_capture_screenshot"),
            Map.entry("visual-assert", "element_visual_assert"),
            Map.entry("wait", "element_wait_until"),
            Map.entry("inspect", "element_inspect"));

    @Parameters(index = "0", paramLabel = "ACTION", description = "Element action verb")
    private String action;

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Arguments as key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Mixin
    private ToolOptions options;

    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public ElementCommand() {
        this(new ConnectionFactory());
    }

    /** @param factory the connection factory */
    public ElementCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String tool = AliasSupport.resolve(ACTIONS, action, "element", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        return ToolInvoker.invoke(factory, tool, options, keyValues, true,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }
}
