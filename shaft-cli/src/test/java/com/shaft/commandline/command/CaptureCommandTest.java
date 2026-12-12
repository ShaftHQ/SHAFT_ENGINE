package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.CaptureDelegate;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.testsupport.InProcessMcp;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.function.BiFunction;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Curated {@code capture} aliases must stay in sync with the 91-tool catalog (tracker #3866
 * T3/#3869): {@code capture_step_delete}/{@code capture_step_reorder} (W1 commit 3) had no curated
 * shortcut yet.
 */
class CaptureCommandTest {

    private final McpConnector connector = InProcessMcp.connector();

    @Test
    void stepDeleteActionResolvesToCaptureStepDeleteTool() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("step-delete", "stepId=42");

        assertEquals(0, exit);
        assertTrue(out.toString().contains("called capture_step_delete"),
                "step-delete should dispatch to capture_step_delete");
    }

    @Test
    void stepReorderActionResolvesToCaptureStepReorderTool() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("step-reorder", "stepId=42", "direction=up");

        assertEquals(0, exit);
        assertTrue(out.toString().contains("called capture_step_reorder"),
                "step-reorder should dispatch to capture_step_reorder");
    }

    @Test
    void unknownActionReturnsExitCodeTwoWithoutDispatching() {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("not-a-real-action");

        assertEquals(2, exit);
        assertTrue(err.toString().contains("Unknown capture action"), err.toString());
    }

    @Test
    void defaultConstructorUsesRealConnectionFactoryWithoutConnecting() {
        CaptureCommand command = new CaptureCommand();

        CommandLine.Model.CommandSpec spec = new CommandLine(command).getCommandSpec();
        assertEquals("capture", spec.name());
        assertEquals(2, spec.positionalParameters().size());
        assertEquals("ACTION", spec.positionalParameters().get(0).paramLabel());
    }

    @Test
    void curatedWave1ActionsDispatchToCorrespondingMcpTools() {
        for (String[] pair : new String[][]{
                {"checkpoint", "capture_checkpoint"},
                {"mode", "capture_set_mode"},
                {"pick-locator", "capture_pick_locator"},
                {"candidates", "capture_target_candidates"},
                {"api-start", "capture_api_start"},
                {"api-status", "capture_api_status"},
                {"api-transactions", "capture_api_transactions"},
                {"api-leaves", "capture_api_response_leaves"},
                {"api-stop", "capture_api_stop"},
                {"api-generate", "capture_api_generate"}
        }) {
            StringWriter out = new StringWriter();
            int exit = new CommandLine(new CaptureCommand(connector))
                    .setOut(new PrintWriter(out, true))
                    .execute(pair[0]);
            assertEquals(0, exit, pair[0] + " should exit 0");
            assertTrue(out.toString().contains("called " + pair[1]), pair[0] + " -> " + pair[1]);
        }
    }

    @Test
    void blockingCaptureRecordStopsAndInvokesCodegenWithPageObjectAndReplayFlags() {
        List<String> calls = new ArrayList<>();
        List<String> genArgs = new ArrayList<>();
        McpConnector recordingConn = (reqSession, stdio) -> new McpClient() {
            @Override public InitializeResult initialize() {
                return new InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<Tool> listTools() { return List.of(); }
            @Override public CallToolResult callTool(String name, ObjectNode args) {
                calls.add(name);
                if ("capture_start".equals(name)) {
                    assertFalse(args.get("headless").asBoolean(), "capture record must launch headed by default");
                    return new CallToolResult(
                            List.of(new Content("text", "{\"outputPath\":\"target/shaft-capture/recordings/flow.json\"}")),
                            false);
                }
                if ("capture_status".equals(name)) {
                    return new CallToolResult(
                            List.of(new Content(
                                    "text", "{\"webStatus\":{\"state\":\"COMPLETED\",\"overlayStopRequested\":true,\"outputPath\":\"target/shaft-capture/recordings/flow.json\"}}")),
                            false);
                }
                return new CallToolResult(List.of(new Content("text", "{}")), false);
            }
            @Override public JsonNode listToolsRaw() {
                return Json.newObject();
            }
            @Override public JsonNode callToolRaw(String name, ObjectNode args) {
                return Json.newObject();
            }
            @Override
            public void close() {
                // No-op mock transport.
            }
        };
        CaptureDelegate delegate = (args, prefix) -> {
            genArgs.addAll(Arrays.asList(args));
            return 0;
        };

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new CaptureCommand(recordingConn, delegate))
                .setOut(new PrintWriter(out, true))
                .execute("record", "https://example.test",
                        "--emit-page-object", "--pages-package", "pages.checkout",
                        "--class-name", "CheckoutTest", "--replay", "--json");

        assertEquals(0, exit);
        assertEquals(List.of("capture_start", "capture_status"), calls);
        assertTrue(genArgs.contains("--emit-page-object"), genArgs.toString());
        assertTrue(genArgs.contains("pages.checkout"), genArgs.toString());
        assertTrue(genArgs.contains("--replay"), genArgs.toString());
        assertTrue(out.toString().contains("flow.json"), out.toString());
    }

    @Test
    void apiCommandAndMobileInspectorAliasesDispatchCleanly() {
        StringWriter apiOut = new StringWriter();
        int apiExit = new CommandLine(new ApiCommand(connector))
                .setOut(new PrintWriter(apiOut, true))
                .execute("request", "POST", "https://api.example.test/orders",
                        "--assert-status", "201", "--assert-json", "$.id=42", "--emit-java");
        assertEquals(0, apiExit);
        assertTrue(apiOut.toString().contains("called api_request"));

        for (String[] pair : new String[][]{
                {"inspector-start", "mobile_inspector_record_start"},
                {"inspector-status", "mobile_inspector_record_status"},
                {"inspector-stop", "mobile_inspector_record_stop"}
        }) {
            StringWriter mobOut = new StringWriter();
            int mobExit = new CommandLine(new MobileCommand(connector))
                    .setOut(new PrintWriter(mobOut, true))
                    .execute(pair[0]);
            assertEquals(0, mobExit);
            assertTrue(mobOut.toString().contains("called " + pair[1]));
        }
    }

    @Test
    void mobileInspectorRecordWaitStopsAndTriggersCodegen() {
        List<String> calls = new ArrayList<>();
        McpConnector inspectorConn = (allowFallback, stdioOk) -> new McpClient() {
            @Override public InitializeResult initialize() {
                return new InitializeResult("1.0", "fake", "1");
            }
            @Override public List<Tool> listTools() {
                return List.of();
            }
            @Override public CallToolResult callTool(String name, ObjectNode args) {
                calls.add(name);
                if ("mobile_inspector_record_status".equals(name)) {
                    return new CallToolResult(List.of(new Content("text", "{\"active\":false}")), false);
                }
                if ("mobile_inspector_record_stop".equals(name)) {
                    return new CallToolResult(
                            List.of(new Content("text", "{\"outputPath\":\"recordings/mobile.json\"}")), false);
                }
                return new CallToolResult(List.of(new Content("text", "{\"ok\":true}")), false);
            }
            @Override public JsonNode listToolsRaw() {
                return Json.newObject();
            }
            @Override public JsonNode callToolRaw(String name, ObjectNode args) {
                return Json.newObject();
            }
            @Override public void close() {
                // No-op mock transport.
            }
        };
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new MobileCommand(inspectorConn))
                .setOut(new PrintWriter(out, true))
                .execute("inspector-record", "--platform", "Android", "--app", "app.apk",
                        "--output-dir", "generated-tests", "--package", "gen", "--class-name", "MobTest");
        assertEquals(0, exit);
        assertEquals(List.of(
                "mobile_inspector_record_start",
                "mobile_inspector_record_status",
                "mobile_inspector_record_stop",
                "capture_generate_replay"), calls);
        assertTrue(out.toString().contains("ok"));

        StringWriter err = new StringWriter();
        int missingUrlExit = new CommandLine(new CaptureCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("record");
        assertEquals(2, missingUrlExit);

        assertEquals(0, new CommandLine(new CaptureCommand(connector))
                .execute("checkpoint", "--kind", "assert_text", "--locator", "#ok", "--expected", "yes"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector))
                .execute("start", "https://example.test", "--headed"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector))
                .execute("api-start", "--target", "mobile", "--port", "9000", "--filter", "api"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector))
                .execute("api-generate", "--transaction-id", "tx1"));
        assertEquals(2, new CommandLine(new CaptureCommand(connector))
                .execute("record-at-target", "https://example.test"));
    }

    @Test
    void capturePickLocatorPollingAndRecordFallbackBranches() {
        List<String> calls = new ArrayList<>();
        McpConnector pollConn = scriptedConnector((name, args) -> {
            calls.add(name);
            return switch (name) {
                case "capture_pick_locator" -> okResult("{\"snippet\":\"By.id(\\\"ok\\\")\"}");
                case "capture_status" -> okResult("{\"state\":\"INCOMPLETE\"}");
                case "capture_stop" -> okResult("{\"outputPath\":\"recordings/stopped.json\"}");
                default -> okResult("{}");
            };
        });

        StringWriter pickOut = new StringWriter();
        int pickExit = new CommandLine(new CaptureCommand(pollConn))
                .setOut(new PrintWriter(pickOut, true))
                .execute("pick-locator", "--wait-seconds", "1", "--highlight");
        assertEquals(0, pickExit);
        assertTrue(calls.contains("element_highlight"));

        List<String> genArgs = new ArrayList<>();
        StringWriter recOut = new StringWriter();
        int recExit = new CommandLine(new CaptureCommand(pollConn, (args, prefix) -> {
            genArgs.addAll(Arrays.asList(args));
            return 0;
        })).setOut(new PrintWriter(recOut, true))
                .execute("record-at-target", "--url", "https://example.test",
                        "--browser", "chrome", "--output-dir", "out",
                        "--target-source", "LoginTest.java", "--target-method", "login");
        assertEquals(0, recExit);
        assertTrue(genArgs.contains("--target-source"));
        assertTrue(genArgs.contains("login"));
        assertTrue(recOut.toString().contains("recordings/stopped.json"));

        assertEquals(0, new CommandLine(new CaptureCommand(connector)).execute("start", "https://example.test"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector)).execute("checkpoint", "manual"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector)).execute("checkpoint", "--expected", "done"));
        assertEquals(0, new CommandLine(new CaptureCommand(connector)).execute("api-transactions", "--filter", "*.png"));
    }

    @Test
    void captureMobileAndApiErrorAndEdgeBranches() {
        McpConnector errConn = mapConnector(java.util.Map.of(
                "capture_start", new CallToolResult(List.of(new Content("text", "boom")), true),
                "mobile_inspector_record_start", new CallToolResult(List.of(new Content("text", "boom")), true)),
                okResult("not-json"));
        assertEquals(1, new CommandLine(new CaptureCommand(errConn)).execute("record", "https://example.test"));
        assertEquals(1, new CommandLine(new MobileCommand(errConn)).execute("inspector-record", "--platform", "iOS"));
        assertEquals(0, new CommandLine(new MobileCommand(connector)).execute("emulator-list"));
        assertEquals(0, new CommandLine(new ApiCommand(connector))
                .execute("request", "https://api.example.test/v1/items",
                        "--body", "{\"a\":1}", "--content-type", "application/json"));
        assertEquals(0, new CommandLine(new ApiCommand(connector)).execute("request", "GET", "not a url"));

        final int[] pollStep = {0};
        McpConnector edgeConn = scriptedConnector((name, args) -> "mobile_inspector_record_status".equals(name)
                ? okResult("{\"active\":" + (pollStep[0]++ == 0) + "}")
                : java.util.Map.of(
                        "capture_pick_locator", okResult("{\"snippet\":\"\"}"),
                        "capture_start", okResult("{\"outputPath\":\"\"}"),
                        "capture_status", okResult("{\"state\":\"FAILED\"}"),
                        "mobile_inspector_record_stop", okResult("{\"active\":false}")).getOrDefault(name, okResult("{}")));
        assertEquals(0, new CommandLine(new CaptureCommand(edgeConn))
                .execute("pick-locator", "--wait-seconds", "1", "--poll-interval-ms", "100"));
        assertEquals(1, new CommandLine(new CaptureCommand(edgeConn))
                .execute("record", "https://example.test", "--headless", "--json"));
        assertEquals(0, new CommandLine(new CaptureCommand(edgeConn, (a, p) -> 0))
                .execute("checkpoint", "--description", "desc", "--locator", "#a"));
        assertEquals(0, new CommandLine(new CaptureCommand(edgeConn, (a, p) -> 0))
                .execute("checkpoint", "--locator", "#a"));
        assertEquals(2, new CommandLine(new CaptureCommand(connector)).execute("unknown-action"));
        assertEquals(0, new CommandLine(new MobileCommand(edgeConn)).execute("inspector-record", "--json"));
        assertEquals(0, new CommandLine(new MobileCommand(connector)).execute("toolchain"));
    }

    @Test
    void captureAndMobileOverlayEnterAndReplayErrorBranches() {
        McpConnector mobErrConn = mapConnector(java.util.Map.of(
                "capture_generate_replay", new CallToolResult(List.of(new Content("text", "gen-err")), true),
                "mobile_inspector_record_status", okResult("{\"active\":false}"),
                "mobile_inspector_record_stop", okResult("{\"outputPath\":\"r.json\"}"),
                "capture_start", okResult("{}"),
                "capture_status", okResult("{\"overlayStopRequested\":true,\"outputPath\":\"rec.json\",\"state\":\"ACTIVE\"}"),
                "capture_stop", okResult("{}")), okResult("{}"));
        assertEquals(1, new CommandLine(new MobileCommand(mobErrConn)).execute("inspector-record", "--json"));
        assertEquals(0, new CommandLine(new CaptureCommand(mobErrConn, (a, p) -> 0))
                .execute("record", "https://example.test", "--package", "p", "--class-name", "C",
                        "--emit-page-object", "--pages-package", "pp", "--replay"));

        InputStream oldIn = System.in;
        try {
            System.setIn(new ByteArrayInputStream("\n\n".getBytes(java.nio.charset.StandardCharsets.UTF_8)));
            McpConnector enterConn = mapConnector(java.util.Map.of(
                    "capture_start", okResult("{\"webStatus\":{\"outputPath\":\"nested.json\"}}"),
                    "capture_stop", okResult("not-json"),
                    "mobile_inspector_record_stop", new CallToolResult(List.of(new Content("text", "err")), true)),
                    okResult(""));
            assertEquals(0, new CommandLine(new CaptureCommand(enterConn, (a, p) -> 0))
                    .execute("record", "https://example.test"));
            assertEquals(1, new CommandLine(new MobileCommand(enterConn))
                    .execute("inspector-record", "--app", "a.apk", "--json"));
            assertEquals(0, new CommandLine(new MobileCommand(connector))
                    .execute("tap", "--app", "a.apk", "element=btn"));
        } finally {
            System.setIn(oldIn);
        }
    }

    @Test
    void apiFilterLeavesExcludedArrayAndNamedSessionConnect(@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
        java.util.Map<String, ObjectNode> seen = new java.util.LinkedHashMap<>();
        McpConnector conn = scriptedConnector((n, a) -> { seen.put(n, a.deepCopy()); return okResult("{}"); });
        assertEquals(0, new CommandLine(new CaptureCommand(conn))
                .execute("api-start", "--port", "8899", "--filter", ".*metrics.*"));
        assertEquals(".*metrics.*", seen.get("capture_api_start").path("excludeUrlRegex").asText());
        assertEquals("port:8899", seen.get("capture_api_start").path("mobileDeviceLabel").asText());
        assertEquals(0, new CommandLine(new CaptureCommand(conn))
                .execute("api-leaves", "rec.json", "--transaction-id", "tx-7"));
        assertEquals("tx-7", seen.get("capture_api_response_leaves").path("transactionId").asText());
        assertEquals(0, new CommandLine(new CaptureCommand(conn))
                .execute("api-generate", "rec.json", "--transaction-id", "t1,t2"));
        assertTrue(seen.get("capture_api_generate").path("excludedTransactionIds").isArray());
        var store = new com.shaft.commandline.session.SessionStore(dir);
        var cf = new com.shaft.commandline.runtime.ConnectionFactory(
                new com.shaft.commandline.session.SessionManager(new com.shaft.commandline.session.McpLauncherLocator(), store),
                new com.shaft.commandline.session.McpLauncherLocator());
        assertNotEquals(0, new CommandLine(new CaptureCommand(cf))
                .execute("pick-locator", "--wait-seconds", "1", "--session", "dead-s"));
    }

    private static McpConnector mapConnector(java.util.Map<String, CallToolResult> responses, CallToolResult fallback) {
        return scriptedConnector((name, args) -> responses.getOrDefault(name, fallback));
    }

    private static CallToolResult okResult(String json) {
        return new CallToolResult(List.of(new Content("text", json)), false);
    }

    private static McpConnector scriptedConnector(BiFunction<String, ObjectNode, CallToolResult> handler) {
        return (allowFallback, stdioOk) -> new McpClient() {
            @Override public InitializeResult initialize() {
                return new InitializeResult("1.0", "fake", "1");
            }
            @Override public List<Tool> listTools() {
                return List.of();
            }
            @Override public CallToolResult callTool(String name, ObjectNode args) {
                return handler.apply(name, args);
            }
            @Override public JsonNode listToolsRaw() {
                return Json.newObject();
            }
            @Override public JsonNode callToolRaw(String name, ObjectNode args) {
                return Json.newObject();
            }
            @Override public void close() {
                // No-op mock transport.
            }
        };
    }
}
