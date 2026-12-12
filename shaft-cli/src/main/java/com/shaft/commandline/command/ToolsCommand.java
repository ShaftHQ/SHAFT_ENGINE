package com.shaft.commandline.command;

import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.util.Json;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Spec;
import tools.jackson.databind.JsonNode;

import java.io.PrintWriter;
import java.util.Optional;
import java.util.concurrent.Callable;

/**
 * Lists the tools shaft-mcp exposes, defaulting to the bundled zero-daemon offline catalog
 * ({@code /META-INF/shaft-mcp/tool-index.json} with {@code /tool-index-cache.json} fallback).
 * {@code --live} opts into querying a live shaft-mcp server.
 */
@Command(mixinStandardHelpOptions = true,
        name = "tools",
        description = "List the tools exposed by shaft-mcp. Filter with --group, "
                + "print one line per tool with --compact, or run describe <tool> for one tool.",
        subcommands = {ToolsDescribeCommand.class})
public final class ToolsCommand implements Callable<Integer> {

    /** Canonical classpath location of the generated MCP tool-index when bundled directly. */
    static final String PRIMARY_INDEX_RESOURCE = "/META-INF/shaft-mcp/tool-index.json";

    /** Fallback classpath location of the offline catalog snapshot bundled in shaft-cli. */
    static final String CACHED_INDEX_RESOURCE = "/tool-index-cache.json";

    @Option(names = "--json", description = "Print the raw tools/list or tool-index JSON result.")
    private boolean json;

    @Option(names = "--cached",
            description = "List the generated tool-index snapshot bundled with this shaft-cli version, "
                    + "without connecting to a live shaft-mcp server (default behavior).")
    private boolean cached;

    @Option(names = "--live",
            description = "Connect to a live shaft-mcp server instead of reading the bundled cached catalog.")
    private boolean live;

    @Option(names = "--group", paramLabel = "SERVICE_OR_PREFIX",
            description = "Keep tools in one service (CaptureService or capture) or with one name prefix (browser_).")
    private String group = "";

    @Option(names = "--compact",
            description = "Print one line per tool: the name, plus required argument names. Omits descriptions.")
    private boolean compact;

    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /**
     * Uses the real connection factory when {@code --live} is passed.
     */
    public ToolsCommand() {
        this(new ConnectionFactory());
    }

    /**
     * @param factory the connection provider
     */
    public ToolsCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        if (live && !cached) {
            return callLive(out, err);
        }
        return callCached(out, err);
    }

    private Integer callCached(PrintWriter out, PrintWriter err) {
        Optional<JsonNode> loaded = ToolCatalog.readCached(err);
        if (loaded.isEmpty()) {
            return 1;
        }
        return ToolCatalog.renderCached(loaded.get(), out, err, json, compact, group);
    }

    private Integer callLive(PrintWriter out, PrintWriter err) {
        try (McpClient client = factory.connect(false, true)) {
            if (json && group.isBlank()) {
                out.println(Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(client.listToolsRaw()));
                out.flush();
                return 0;
            }
            if (!json && !compact && group.isBlank()) {
                writeLegacyLive(client, out);
                return 0;
            }
            return ToolCatalog.renderLive(client, out, err, json, compact, group);
        }
    }

    private void writeLegacyLive(McpClient client, PrintWriter out) {
        for (Tool tool : client.listTools()) {
            out.println(tool.name() + " — " + firstSentence(tool.description()));
        }
        out.flush();
    }

    static String firstSentence(String description) {
        if (description == null || description.isBlank()) {
            return "";
        }
        int period = description.indexOf(". ");
        int newline = description.indexOf('\n');
        int cut = -1;
        if (period >= 0) {
            cut = period + 1;
        }
        if (newline >= 0 && (cut < 0 || newline < cut)) {
            cut = newline;
        }
        return (cut > 0 ? description.substring(0, cut) : description).strip();
    }
}
