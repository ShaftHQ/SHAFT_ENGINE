package com.shaft.commandline.command;

import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import picocli.CommandLine.Model.CommandSpec;

import java.io.PrintWriter;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Shared helper for curated alias commands, which map CLI action tokens to canonical MCP tools.
 */
final class AliasSupport {

    private AliasSupport() {
        throw new IllegalStateException("Utility class");
    }

    static int invokeAction(
            Map<String, String> actions,
            String action,
            String label,
            McpConnector factory,
            ToolOptions options,
            List<String> keyValues,
            boolean requiresSession,
            CommandSpec spec) {
        String tool = resolve(actions, action, label, spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        return ToolInvoker.invoke(factory, tool, options, keyValues, requiresSession,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    /**
     * Resolves an action token to its tool name, or reports the valid actions and returns {@code null}.
     *
     * @param actions the action-to-tool map
     * @param action  the requested action token
     * @param label   the command label for the error message (e.g. {@code browser})
     * @param err     the error writer
     * @return the tool name, or {@code null} if the action is unknown
     */
    static String resolve(Map<String, String> actions, String action, String label, PrintWriter err) {
        String tool = action == null ? null : actions.get(action.toLowerCase(Locale.ROOT));
        if (tool == null) {
            err.println("Unknown " + label + " action: " + action + ". Valid actions: "
                    + String.join(", ", actions.keySet()));
            err.flush();
        }
        return tool;
    }
}
