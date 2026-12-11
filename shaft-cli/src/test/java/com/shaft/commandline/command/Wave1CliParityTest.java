package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.InProcessStatelessEngine;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.testsupport.InProcessMcp;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave1CliParityTest {

    @Test
    void captureCuratedSubcommandsDispatchAndRecordHandlesOverlayStop(@TempDir Path temp) throws Exception {
        Path fixture = Path.of("../shaft-capture/src/test/resources/fixtures/golden-session-1.0.json")
                .toAbsolutePath().normalize();
        if (!Files.isRegularFile(fixture)) {
            fixture = Path.of("shaft-capture/src/test/resources/fixtures/golden-session-1.0.json")
                    .toAbsolutePath().normalize();
        }
        Path copied = temp.resolve("recorded.json");
        Files.copy(fixture, copied);

        List<String> calls = new ArrayList<>();
        McpConnector fakeConnector = (requiresSession, stdioOk) -> new McpClient() {
            @Override
            public InitializeResult initialize() {
                return new InitializeResult("2025-03-26", "test", "1.0");
            }

            @Override
            public List<Tool> listTools() {
                return List.of();
            }

            @Override
            public CallToolResult callTool(String name, ObjectNode arguments) {
                calls.add(name);
                if ("capture_status".equals(name)) {
                    ObjectNode root = Json.newObject();
                    root.put("recorderStoppedByUser", true);
                    ObjectNode web = root.putObject("webStatus");
                    web.put("state", "COMPLETED");
                    web.put("outputPath", copied.toString());
                    return new CallToolResult(List.of(new Content("text", root.toString())), false);
                }
                return new CallToolResult(List.of(new Content("text", "{\"ok\":true}")), false);
            }

            @Override
            public JsonNode listToolsRaw() {
                return Json.newObject();
            }

            @Override
            public JsonNode callToolRaw(String name, ObjectNode arguments) {
                return Json.newObject();
            }

            @Override
            public void close() {
                // No-op test double.
            }
        };

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(fakeConnector, new CaptureCommand.InteractiveWaiter() {
            @Override
            public boolean enterPressed() {
                return false;
            }

            @Override
            public void sleepMillis(long millis) {
                // Immediate return in unit test.
            }
        })).setOut(new PrintWriter(out, true))
                .execute("record", "https://example.test", "--output-dir", temp.toString(),
                        "--class-name", "DemoRecordTest", "--emit-page-object", "--overwrite");

        assertEquals(0, exit, out.toString());
        assertTrue(calls.contains("capture_start"));
        assertTrue(calls.contains("capture_status"));
        assertTrue(Files.isRegularFile(temp.resolve("src/main/java/pages/DemoRecordPage.java")));
        assertTrue(Files.isRegularFile(temp.resolve("src/test/java/generated/capture/DemoRecordTest.java")));
    }

    @Test
    void captureCheckpointModePickLocatorAndApiSubcommandsRoute() {
        McpConnector connector = InProcessMcp.connector();
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("checkpoint", "--kind", "assert_text", "--locator", "#ok", "--expected", "Done");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called capture_checkpoint"));

        out = new StringWriter();
        exit = new CommandLine(new CaptureCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("mode", "assert");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called capture_set_mode"));

        out = new StringWriter();
        exit = new CommandLine(new CaptureCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("api-transactions", "--limit", "5", "--filter", "*orders*");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called capture_api_transactions"));
    }

    @Test
    void apiEmitJavaAndMobileInspectorSubcommandsWork() {
        ObjectNode snippetArgs = Json.newObject();
        snippetArgs.put("baseUrl", "https://api.example.test");
        snippetArgs.put("endpoint", "/items");
        snippetArgs.put("method", "GET");
        snippetArgs.put("assertStatus", 200);
        snippetArgs.put("assertJson", "$.ok=true");
        InProcessStatelessEngine.ExecutionResult res = InProcessStatelessEngine.execute("api_generate_snippet", snippetArgs);
        assertEquals(0, res.exitCode());
        assertTrue(res.payload().path("javaSnippet").asText().contains("new SHAFT.API(\"https://api.example.test\")"));

        McpConnector connector = InProcessMcp.connector();
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ApiCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("snippet", "GET", "https://api.example.test/items", "--assert-status", "200", "--emit-java");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called api_generate_snippet"));

        out = new StringWriter();
        exit = new CommandLine(new MobileCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("inspector-start", "--platform", "android");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called mobile_inspector_record_start"));
    }
}
