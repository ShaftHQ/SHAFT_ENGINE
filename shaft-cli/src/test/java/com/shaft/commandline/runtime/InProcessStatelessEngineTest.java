package com.shaft.commandline.runtime;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.util.Json;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class InProcessStatelessEngineTest {

    @Test
    void apiRequestAssertionsAndJavaSnippetRedaction() throws Exception {
        HttpServer srv = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        srv.createContext("/items", ex -> {
            byte[] b = "{\"id\":42,\"ok\":true}".getBytes(StandardCharsets.UTF_8);
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(201, b.length);
            try (OutputStream os = ex.getResponseBody()) {
                os.write(b);
            }
        });
        srv.start();
        try {
            ObjectNode ok = Json.newObject()
                    .put("baseUrl", "http://127.0.0.1:" + srv.getAddress().getPort())
                    .put("endpoint", "/items").put("method", "POST")
                    .put("headersJson", "{\"Authorization\":\"Bearer sec123\"}")
                    .put("body", "{\"a\":1}").put("assertStatus", 201)
                    .put("assertJson", "$.id=42").put("emitJava", true);
            var pass = InProcessStatelessEngine.execute("api_request", ok);
            assertEquals(0, pass.exitCode());
            assertTrue(pass.payload().path("javaSnippet").asText().contains("[REDACTED]"));
            assertFalse(pass.payload().path("javaSnippet").asText().contains("sec123"));

            assertEquals(1, InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("assertStatus", 200)).exitCode());
            assertEquals(1, InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("assertJson", "$.id=99")).exitCode());
            assertEquals(1, InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("assertJson", "$.missing=99")).exitCode());
            assertEquals(1, InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("assertJson", "$.nested.missing=1")).exitCode());
            assertThrows(McpException.class, () -> InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("assertJson", "bad")));
            assertThrows(McpException.class, () -> InProcessStatelessEngine.execute("api_request", ok.deepCopy().put("headersJson", "[1,2]")));
            srv.createContext("/boom", ex -> {
                byte[] b = "{\"err\":true}".getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(500, b.length);
                try (OutputStream os = ex.getResponseBody()) { os.write(b); }
            });
            assertEquals(1, InProcessStatelessEngine.execute("api_request", Json.newObject()
                    .put("baseUrl", "http://127.0.0.1:" + srv.getAddress().getPort())
                    .put("endpoint", "/boom").put("method", "GET")).exitCode());
            for (String m : List.of("GET", "PUT", "PATCH", "DELETE")) {
                var r = InProcessStatelessEngine.execute("api_request", Json.newObject()
                        .put("baseUrl", "http://127.0.0.1:" + srv.getAddress().getPort())
                        .put("endpoint", "/items").put("method", m)
                        .put("contentType", "application/json")
                        .put("body", "GET".equals(m) ? "" : "{\"k\":1}").put("emitJava", true));
                assertEquals(0, r.exitCode());
            }
        } finally {
            srv.stop(0);
        }
    }

    @Test
    void workspacePathContainmentSqlStateMachineAndArrayDiff() throws Exception {
        for (String tool : List.of("properties_validate", "properties_effective", "properties_profiles",
                "properties_init_secrets", "visual_baselines_list", "visual_baselines_resolve", "shaft_project_init_ci")) {
            assertThrows(McpException.class, () -> InProcessStatelessEngine.execute(tool, Json.newObject().put("projectDir", "../../escape")));
        }
        assertThrows(McpException.class, () -> InProcessStatelessEngine.execute(
                "test_code_guardrails_check", Json.newObject().put("path", "../../escape/T.java")));

        Path wsSym = Files.createTempDirectory(Files.createDirectories(Path.of("target")), "sym-");
        try {
            Path link = wsSym.resolve("out-link");
            Files.createSymbolicLink(link, Path.of(System.getProperty("java.io.tmpdir")));
            String relLink = Path.of("").toAbsolutePath().relativize(link.toAbsolutePath()).toString();
            assertThrows(McpException.class, () -> InProcessStatelessEngine.execute(
                    "properties_profiles", Json.newObject().put("projectDir", relLink)));
        } catch (UnsupportedOperationException ignored) {
            // Symlinks unsupported on restricted filesystems.
        } finally {
            Files.deleteIfExists(wsSym.resolve("out-link"));
            Files.deleteIfExists(wsSym);
        }

        String stripped = InProcessStatelessEngine.stripSqlCommentsAndLiterals(
                "/* multi\n ; DROP TABLE x */ SELECT 'a -- b', 'x''y;z', \"c;1\" FROM t;");
        assertFalse(stripped.contains(";"));
        assertFalse(InProcessStatelessEngine.stripSqlCommentsAndLiterals("SELECT /* open").contains("open"));
        assertEquals(2, InProcessStatelessEngine.execute("db_query", Json.newObject().put("sql", "SELECT 'a -- '; DROP TABLE x")).exitCode());

        ObjectNode arr = Json.newObject()
                .put("expectedJson", "{\"a\":[{\"k\":1}]}")
                .put("actualJson", "{\"a\":[{\"k\":1,\"x\":2},{\"k\":2}]}");
        assertEquals(0, InProcessStatelessEngine.execute("api_compare_json", arr).exitCode());
        assertEquals(1, InProcessStatelessEngine.execute("api_compare_json", arr.deepCopy().put("mode", "strict")).exitCode());
        assertEquals(1, InProcessStatelessEngine.execute("api_compare_json", Json.newObject()
                .put("expectedJson", "[1,2,3]").put("actualJson", "[1]")).exitCode());
    }

    @Test
    void terminalExecTimeoutReapsDescendantsAndToolInvokerHandlesErrors() throws Exception {
        if (!System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win")) {
            Path pidFile = Files.createTempFile(Files.createDirectories(Path.of("target")), "reap-", ".pid");
            try {
                var res = InProcessStatelessEngine.execute("terminal_exec", Json.newObject()
                        .put("command", "sleep 30 & echo $! > '" + pidFile.toAbsolutePath() + "'; wait")
                        .put("timeoutSeconds", 1));
                assertEquals(3, res.exitCode());
                String raw = Files.readString(pidFile, StandardCharsets.UTF_8).trim();
                if (!raw.isEmpty()) {
                    long pid = Long.parseLong(raw), end = System.nanoTime() + TimeUnit.SECONDS.toNanos(3);
                    while (ProcessHandle.of(pid).map(ProcessHandle::isAlive).orElse(false) && System.nanoTime() < end) {
                        Thread.sleep(20);
                    }
                    assertFalse(ProcessHandle.of(pid).map(ProcessHandle::isAlive).orElse(false));
                }
            } finally {
                Files.deleteIfExists(pidFile);
            }
        }
        ToolOptions st = new ToolOptions();
        st.stateless = true;
        assertEquals(2, ToolInvoker.invoke((r, s) -> { throw new AssertionError(); }, "api_request", st, List.of(),
                false, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter())));
        assertEquals(2, ToolInvoker.invoke((r, s) -> { throw new AssertionError(); }, "api_compare_json", st,
                List.of("expectedJson={bad", "actualJson={}"), false, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter())));

        McpConnector failDaemon = (r, s) -> new McpClient() {
            @Override public InitializeResult initialize() { return new InitializeResult("1", "s", "1"); }
            @Override public List<Tool> listTools() { return List.of(); }
            @Override public CallToolResult callTool(String n, ObjectNode a) {
                return new CallToolResult(List.of(new Content("text", "{\"status\":\"FAIL\",\"assertionErrors\":[\"bad\"]}")), false);
            }
            @Override public JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public JsonNode callToolRaw(String n, ObjectNode a) { return Json.newObject(); }
            @Override public void close() { }
        };
        ToolOptions rem = new ToolOptions();
        rem.stdioOk = true;
        assertEquals(1, ToolInvoker.invoke(failDaemon, "api_request", rem, List.of("baseUrl=https://x.test"),
                false, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter())));
    }
}
