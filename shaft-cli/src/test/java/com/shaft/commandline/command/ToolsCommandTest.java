package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Covers {@link ToolsCommand}'s real (non-{@code --cached}) connection path, its default
 * constructor, and {@code firstSentence}'s branches -- none of which {@code ToolsCommandCachedTest}
 * exercises, since that class only drives {@code --cached}.
 */
class ToolsCommandTest {

    @Test
    void defaultConstructorUsesRealConnectionFactoryWithoutConnecting() {
        // Constructing the real ConnectionFactory must not itself attempt any MCP connection;
        // only calling the command would. This just proves wiring the production constructor
        // (the one Picocli uses) doesn't blow up before any command actually runs.
        ToolsCommand command = new ToolsCommand();

        CommandLine.Model.CommandSpec spec = new CommandLine(command).getCommandSpec();
        assertEquals("tools", spec.name());
        assertTrue(spec.findOption("--json") != null, "must declare --json");
        assertTrue(spec.findOption("--cached") != null, "must declare --cached");
        assertTrue(spec.findOption("--live") != null, "must declare --live");
        StringWriter defaultOut = new StringWriter();
        int exit = new CommandLine(new ToolsCommand((req, stdio) -> { throw new AssertionError("default must stay offline"); }))
                .setOut(new PrintWriter(defaultOut, true)).execute();
        assertEquals(0, exit);
        assertTrue(defaultOut.toString().contains("browser_navigate"));
    }

    @Test
    void nonCachedJsonPrintsRawToolsListFromTheLiveConnection() {
        ObjectNode raw = Json.newObject();
        raw.put("marker", "raw-tools-list");
        FakeMcpClient client = new FakeMcpClient(List.of(), raw);
        StringWriter out = new StringWriter();

        int exit = new CommandLine(new ToolsCommand((requiresSession, stdioOk) -> client))
                .setOut(new PrintWriter(out, true))
                .execute("--live", "--json");

        assertEquals(0, exit);
        assertTrue(out.toString().contains("raw-tools-list"), out.toString());
        assertTrue(client.closed, "client must be closed after use");
    }

    @Test
    void nonCachedListsToolsUsingFirstSentenceOfDescription() {
        FakeMcpClient client = new FakeMcpClient(List.of(
                new Tool("browser_navigate", "Navigates to a URL. Extra detail that must be trimmed.", null)
        ), Json.newObject());
        StringWriter out = new StringWriter();

        int exit = new CommandLine(new ToolsCommand((requiresSession, stdioOk) -> client))
                .setOut(new PrintWriter(out, true))
                .execute("--live");

        assertEquals(0, exit);
        assertTrue(out.toString().contains("browser_navigate — Navigates to a URL."), out.toString());
        assertFalse(out.toString().contains("Extra detail"), out.toString());
        assertTrue(client.closed, "client must be closed after use");
    }

    @Test
    void firstSentenceReturnsEmptyForNullDescription() {
        assertEquals("", ToolsCommand.firstSentence(null));
    }

    @Test
    void firstSentenceReturnsEmptyForBlankDescription() {
        assertEquals("", ToolsCommand.firstSentence("   "));
    }

    @Test
    void firstSentenceCutsAtTheFirstPeriodSpace() {
        assertEquals("First sentence.", ToolsCommand.firstSentence("First sentence. Second sentence."));
    }

    @Test
    void firstSentenceCutsAtANewlineWhenItComesBeforeAnyPeriod() {
        assertEquals("First line", ToolsCommand.firstSentence("First line\nSecond line. Third."));
    }

    @Test
    void firstSentenceReturnsTheWholeStrippedDescriptionWhenNoTerminatorExists() {
        assertEquals("No terminator here", ToolsCommand.firstSentence("  No terminator here  "));
    }

    @Test
    void liveJsonWithABlankGroupPrintsAnEmptyListInsteadOfAnUnknownGroup() {
        FakeMcpClient client = new FakeMcpClient(List.of(), Json.newObject());
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();

        int exit = ToolCatalog.renderLive(
                client,
                new PrintWriter(out, true),
                new PrintWriter(err, true),
                true,
                false,
                "  ");

        assertEquals(0, exit);
        assertEquals("", err.toString());
        assertTrue(out.toString().contains("\"tools\""), out.toString());
    }

    private static final class FakeMcpClient implements McpClient {
        private final List<Tool> tools;
        private final JsonNode raw;
        private boolean closed;

        private FakeMcpClient(List<Tool> tools, JsonNode raw) {
            this.tools = tools;
            this.raw = raw;
        }

        @Override
        public InitializeResult initialize() {
            throw new UnsupportedOperationException("not used by `tools`");
        }

        @Override
        public List<Tool> listTools() {
            return tools;
        }

        @Override
        public CallToolResult callTool(String name, ObjectNode arguments) {
            throw new UnsupportedOperationException("not used by `tools`");
        }

        @Override
        public JsonNode listToolsRaw() {
            return raw;
        }

        @Override
        public JsonNode callToolRaw(String name, ObjectNode arguments) {
            throw new UnsupportedOperationException("not used by `tools`");
        }

        @Override
        public void close() {
            closed = true;
        }
    }
}
