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
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.awt.Desktop;
import java.io.IOException;
import java.io.PrintWriter;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated trace shortcuts ({@code latest | read | summarize | open}) (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "trace",
        description = "Trace shortcuts: latest | read | summarize | open.")
public final class TraceCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "latest", "trace_latest",
            "read", "trace_read",
            "summarize", "trace_summarize",
            "open", "trace_open_viewer");

    @Parameters(index = "0", paramLabel = "ACTION", description = "latest | read | summarize | open")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Trace path or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--path", description = "Trace HTML, ZIP, index.json, or directory path")
    private @Nullable String tracePath;
    @Option(names = "--max-chars", description = "Maximum characters returned by trace read")
    private @Nullable Integer maxChars;
    @Option(names = "--print-path-only", description = "Print resolved trace viewer HTML path without launching OS browser")
    private boolean printPathOnly;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public TraceCommand() {
        this(new ConnectionFactory());
    }

    /** @param factory the connection factory */
    public TraceCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        String tool = AliasSupport.resolve(ACTIONS, normalized, "trace", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        List<String> merged = buildMergedArgs();
        if ("open".equals(normalized) && !printPathOnly) {
            return openTraceViewer(merged);
        }
        return ToolInvoker.invoke(factory, tool, options, merged, false,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    private List<String> buildMergedArgs() {
        List<String> merged = new ArrayList<>(keyValues.stream().filter(s -> s.contains("=")).toList());
        String posPath = keyValues.stream().filter(s -> !s.contains("=")).findFirst().orElse("");
        String resolvedPath = (tracePath != null && !tracePath.isBlank()) ? tracePath.trim() : posPath;
        if (!resolvedPath.isBlank() && merged.stream().noneMatch(s -> s.startsWith("tracePath="))) {
            merged.add("tracePath=" + resolvedPath);
        }
        if (maxChars != null && merged.stream().noneMatch(s -> s.startsWith("maxCharacters="))) {
            merged.add("maxCharacters=" + maxChars);
        }
        return merged;
    }

    private int openTraceViewer(List<String> merged) {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        ObjectNode args = ToolInvoker.buildArguments("trace_open_viewer", options, merged);
        try (McpClient client = openClient()) {
            CallToolResult res = client.callTool("trace_open_viewer", args);
            if (res.isError()) {
                err.println(res.text());
                return 1;
            }
            out.println(res.text());
            try {
                JsonNode node = Json.MAPPER.readTree(res.text());
                String html = node.path("viewerHtmlPath").asText("");
                if (!html.isBlank() && Desktop.isDesktopSupported()) {
                    Desktop.getDesktop().browse(Path.of(html).toUri());
                }
            } catch (IOException | RuntimeException ignored) {
                // Headless or unsupported desktop environment still prints the resolved HTML path.
            }
            return 0;
        }
    }

    private McpClient openClient() {
        if (factory instanceof ConnectionFactory cf) {
            return cf.connect(false, options.stdioOk, options.sessionName, options.autoSession, null, options.headless);
        }
        return factory.connect(false, options.stdioOk);
    }
}
