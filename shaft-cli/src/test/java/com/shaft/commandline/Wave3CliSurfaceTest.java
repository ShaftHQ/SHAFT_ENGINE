package com.shaft.commandline;

import com.shaft.commandline.command.ApiCommand;
import com.shaft.commandline.command.CompletionCommand;
import com.shaft.commandline.command.DbCommand;
import com.shaft.commandline.command.DesktopCommand;
import com.shaft.commandline.command.ExploreCommand;
import com.shaft.commandline.command.FileCommand;
import com.shaft.commandline.command.HealerCommand;
import com.shaft.commandline.command.MobileCommand;
import com.shaft.commandline.command.ProjectCommand;
import com.shaft.commandline.command.TerminalCommand;
import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.InProcessStatelessEngine;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.session.McpLauncherLocator;
import com.shaft.commandline.session.SessionInfo;
import com.shaft.commandline.session.SessionManager;
import com.shaft.commandline.session.SessionStore;
import com.shaft.commandline.testsupport.InProcessMcp;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave3CliSurfaceTest {
    private final McpConnector connector = InProcessMcp.connector();

    @Test
    void inProcessStatelessEngineRunsWithoutBootingMcpJvm() {
        ObjectNode cmpArgs = Json.newObject();
        cmpArgs.put("expectedJson", "{\"ok\":true}");
        cmpArgs.put("actualJson", "{\"ok\":true,\"extra\":1}");
        cmpArgs.put("mode", "contains");
        InProcessStatelessEngine.ExecutionResult cmp = InProcessStatelessEngine.execute("api_compare_json", cmpArgs);
        assertEquals(0, cmp.exitCode());
        assertEquals(true, cmp.payload().path("matched").asBoolean());

        ObjectNode dbArgs = Json.newObject();
        dbArgs.put("sql", "DROP TABLE users");
        InProcessStatelessEngine.ExecutionResult dbErr = InProcessStatelessEngine.execute("db_query", dbArgs);
        assertEquals(2, dbErr.exitCode());

        ObjectNode searchArgs = Json.newObject();
        searchArgs.put("query", "graphql");
        searchArgs.put("surface", "api");
        InProcessStatelessEngine.ExecutionResult search = InProcessStatelessEngine.execute("tools_search", searchArgs);
        assertEquals(0, search.exitCode());
        assertTrue(search.payload().path("matchCount").asInt() >= 1);
    }

    @Test
    void namedSessionStoresIsolateMetadataAndPruneDeadPids(@TempDir Path tempDir) {
        SessionStore root = new SessionStore(tempDir);
        SessionManager manager = new SessionManager(new McpLauncherLocator(), root);

        root.save(new SessionInfo(10001, Long.MAX_VALUE, "a.jar", "2026-12-09T00:00:00Z"));
        root.forName("mobile-qa").save(new SessionInfo(10002, ProcessHandle.current().pid(), "a.jar", "2026-12-09T00:00:00Z"));
        manager.use("mobile-qa");

        List<SessionManager.NamedSessionStatus> listed = manager.list();
        assertEquals(2, listed.size());
        assertTrue(listed.stream().anyMatch(s -> "mobile-qa".equals(s.name()) && s.active() && s.running()));

        int pruned = manager.prune();
        assertEquals(1, pruned);
        assertEquals(1, manager.list().size());

        assertEquals(tempDir, root.rootDir());
        assertEquals("mobile-qa", root.currentSessionName());
        root.setCurrentSessionName("custom-tab");
        assertEquals("custom-tab", root.currentSessionName());
        assertEquals(List.of("mobile-qa"), root.listSessionNames());

        ConnectionFactory realFactory = new ConnectionFactory(manager, new McpLauncherLocator());
        assertTrue(realFactory.hasLiveSession("mobile-qa"));
        assertFalse(realFactory.hasLiveSession("missing-session"));
    }

    @Test
    void curatedSurfaceCommandsDispatchToCorrespondingMcpTools() {
        assertTrue(dispatches(new ApiCommand(connector), "api_graphql", "graphql", "baseUrl=https://api.example"));
        assertTrue(dispatches(new DbCommand(connector), "db_query", "query", "sql=SELECT 1"));
        assertTrue(dispatches(new MobileCommand(connector), "mobile_emulator_list", "emulator-list"));
        assertTrue(dispatches(new DesktopCommand(connector), "desktop_windows", "windows"));
        assertTrue(dispatches(new TerminalCommand(connector), "terminal_exec", "exec", "command=echo hi"));
        assertTrue(dispatches(new FileCommand(connector), "file_read", "read", "path=pom.xml"));
        assertTrue(dispatches(new ExploreCommand(connector), "test_plan_explore", "plan"));
        assertTrue(dispatches(new HealerCommand(connector), "healer_run_failed_test", "run"));
        assertTrue(dispatches(new ProjectCommand(connector), "shaft_project_create", "create"));
    }

    @Test
    void completionAndCompactEnvelopesWorkCleanly() {
        StringWriter bashOut = new StringWriter();
        int exit = new CommandLine(new CompletionCommand())
                .setOut(new PrintWriter(bashOut, true))
                .execute("zsh");
        assertEquals(0, exit);
        assertTrue(bashOut.toString().contains("_shaft_cli"));

        ToolOptions opts = new ToolOptions();
        opts.stateless = true;
        opts.compact = true;
        StringWriter cliOut = new StringWriter();
        StringWriter cliErr = new StringWriter();
        int toolExit = ToolInvoker.invoke(connector, "tools_search", opts,
                List.of("query=browser"), false,
                new PrintWriter(cliOut, true), new PrintWriter(cliErr, true));
        assertEquals(0, toolExit);
        assertTrue(cliOut.toString().contains("matches"));
    }

    @Test
    void statelessHardeningRejectsTraversalAndStackedSql(@TempDir Path tempDir) {
        SessionStore rootStore = new SessionStore(tempDir);
        boolean traversalBlocked = false;
        try {
            rootStore.forName("..");
        } catch (IllegalArgumentException expected) {
            traversalBlocked = true;
        }
        assertTrue(traversalBlocked);

        ObjectNode stackedArgs = Json.newObject();
        stackedArgs.put("sql", "SELECT 1; DROP TABLE foo");
        assertEquals(2, InProcessStatelessEngine.execute("db_query", stackedArgs).exitCode());

        ObjectNode cteWriteArgs = Json.newObject();
        cteWriteArgs.put("sql", "WITH x AS (DELETE FROM foo) SELECT * FROM x");
        assertEquals(2, InProcessStatelessEngine.execute("db_query", cteWriteArgs).exitCode());
    }

    @Test
    void sessionCommandAndToolInvokerEnvelopesCoverCliBranches(@TempDir Path tempDir) throws Exception {
        SessionStore store = new SessionStore(tempDir);
        SessionManager manager = new SessionManager(new McpLauncherLocator(), store);
        StringWriter statusOut = new StringWriter();
        int missingCode = new CommandLine(new com.shaft.commandline.command.SessionCommand.Status(manager))
                .setOut(new PrintWriter(statusOut, true))
                .execute();
        assertEquals(0, missingCode);
        assertTrue(statusOut.toString().contains("No shaft-cli session recorded"));

        store.save(new SessionInfo(19999, ProcessHandle.current().pid(), "test.jar", "2026-12-09T00:00:00Z"));
        StringWriter liveOut = new StringWriter();
        assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.Status(manager))
                .setOut(new PrintWriter(liveOut, true))
                .execute());
        assertTrue(liveOut.toString().contains("running"));

        // Large payload compact spill + refs-only filtering
        String largeText = "@e1 button \"Submit\"\n@e2 input \"Email\"\n" + "x".repeat(4200);
        McpConnector fakeConn = (reqSession, stdio) -> new com.shaft.commandline.mcp.McpClient() {
            @Override public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<com.shaft.commandline.mcp.Tool> listTools() { return List.of(); }
            @Override public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", largeText)), false);
            }
            @Override public tools.jackson.databind.JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) {
                ObjectNode res = Json.newObject();
                res.put("isError", false);
                return res;
            }
            @Override public void close() {}
        };
        ToolOptions refsOpts = new ToolOptions();
        refsOpts.refsOnly = true;
        StringWriter refsOut = new StringWriter();
        assertEquals(0, ToolInvoker.invoke(fakeConn, "element_inspect", refsOpts, List.of(), false,
                new PrintWriter(refsOut, true), new PrintWriter(new StringWriter(), true)));
        assertTrue(refsOut.toString().contains("@e1 button"));
        assertFalse(refsOut.toString().contains("xxxx"));

        ToolOptions compactOpts = new ToolOptions();
        compactOpts.compact = true;
        compactOpts.headed = true;
        StringWriter compactOut = new StringWriter();
        assertEquals(0, ToolInvoker.invoke(fakeConn, "element_inspect", compactOpts, List.of(), false,
                new PrintWriter(compactOut, true), new PrintWriter(new StringWriter(), true)));
        assertTrue(compactOut.toString().contains("full output saved to"));

        ToolOptions jsonOpts = new ToolOptions();
        jsonOpts.json = true;
        StringWriter jsonOut = new StringWriter();
        assertEquals(0, ToolInvoker.invoke(fakeConn, "element_inspect", jsonOpts, List.of(), false,
                new PrintWriter(jsonOut, true), new PrintWriter(new StringWriter(), true)));
        assertTrue(jsonOut.toString().contains("isError"));

        for (String sh : List.of("bash", "powershell")) {
            StringWriter sw = new StringWriter();
            assertEquals(0, new CommandLine(new CompletionCommand()).setOut(new PrintWriter(sw, true)).execute(sh));
            assertFalse(sw.toString().isBlank());
        }
        assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.ListCmd()).setOut(new PrintWriter(new StringWriter(), true)).execute());
        assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.Prune()).setOut(new PrintWriter(new StringWriter(), true)).execute());
    }

    @Test
    void sessionCommandDeadStopNamedRemoteAndDialectErrBranches(@TempDir Path tempDir) throws Exception {
        McpConnector fakeConn = (reqSession, stdio) -> new com.shaft.commandline.mcp.McpClient() {
            @Override public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<com.shaft.commandline.mcp.Tool> listTools() { return List.of(); }
            @Override public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", "ok")), false);
            }
            @Override public tools.jackson.databind.JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) {
                ObjectNode res = Json.newObject();
                res.put("isError", false);
                return res;
            }
            @Override public void close() {}
        };
        boolean badTool = false;
        try {
            InProcessStatelessEngine.execute("unsupported_stateless_tool", null);
        } catch (com.shaft.commandline.mcp.McpException expected) {
            badTool = true;
        }
        assertTrue(badTool);

        // Additional branch coverage: dead session Status, Stop, error CallToolResult, unsupported dialects & file errors
        SessionStore store2 = new SessionStore(tempDir.resolve("s2"));
        SessionManager mgr2 = new SessionManager(new McpLauncherLocator(), store2);
        store2.save(new SessionInfo(19998, 999999999L, "test.jar", "2026-12-09T00:00:00Z"));
        StringWriter stoppedOut = new StringWriter();
        assertEquals(1, new CommandLine(new com.shaft.commandline.command.SessionCommand.Status(mgr2))
                .setOut(new PrintWriter(stoppedOut, true)).execute());
        assertTrue(stoppedOut.toString().contains("stopped"));
        assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.Stop(mgr2))
                .setOut(new PrintWriter(new StringWriter(), true)).execute());

        McpConnector errConn = (reqSession, stdio) -> new com.shaft.commandline.mcp.McpClient() {
            @Override public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<com.shaft.commandline.mcp.Tool> listTools() { return List.of(); }
            @Override public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", "boom")), true);
            }
            @Override public tools.jackson.databind.JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) {
                ObjectNode res = Json.newObject();
                res.put("isError", true);
                return res;
            }
            @Override public void close() {}
        };
        assertEquals(1, ToolInvoker.invoke(errConn, "element_click", new ToolOptions(), List.of(), true,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));

        ToolOptions remoteNamedOpts = new ToolOptions();
        remoteNamedOpts.sessionName = "sess-remote";
        remoteNamedOpts.headless = Boolean.TRUE;
        remoteNamedOpts.json = true;
        StringWriter remoteJsonOut = new StringWriter();
        assertEquals(0, ToolInvoker.invoke(fakeConn, "element_inspect", remoteNamedOpts, List.of(), true,
                new PrintWriter(remoteJsonOut, true), new PrintWriter(new StringWriter(), true)));
        assertTrue(remoteJsonOut.toString().contains("isError"));

        var mcpSrv = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        mcpSrv.createContext("/mcp", ex -> {
            byte[] ok = "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"ok\"}],\"isError\":false}}".getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, ok.length);
            try (var os = ex.getResponseBody()) {
                os.write(ok);
            }
        });
        mcpSrv.start();
        try {
            SessionStore cfStore = new SessionStore(tempDir.resolve("cf-sessions"));
            cfStore.forName("sess-remote").save(new SessionInfo(mcpSrv.getAddress().getPort(), ProcessHandle.current().pid(), "j.jar", "2026-12-09T00:00:00Z"));
            ConnectionFactory customCf = new ConnectionFactory(new SessionManager(new McpLauncherLocator(), cfStore), new McpLauncherLocator());
            assertTrue(customCf.hasLiveSession("sess-remote"));
            assertEquals(0, ToolInvoker.invoke(customCf, "api_request", remoteNamedOpts, List.of(), false,
                    new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        } finally {
            mcpSrv.stop(0);
        }

        String prevUserHome = System.getProperty("user.home");
        System.setProperty("user.home", tempDir.resolve("home-env").toString());
        try {
            SessionStore homeDefault = new SessionStore();
            homeDefault.forName("alpha").save(new SessionInfo(18001, 999999999L, "a.jar", "2026-12-09T00:00:00Z"));
            homeDefault.forName("beta").save(new SessionInfo(18002, ProcessHandle.current().pid(), "b.jar", "2026-12-09T00:00:00Z"));
            assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.Use())
                    .setOut(new PrintWriter(new StringWriter(), true)).execute("beta"));
            StringWriter listOut2 = new StringWriter();
            assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.ListCmd())
                    .setOut(new PrintWriter(listOut2, true)).execute());
            assertTrue(listOut2.toString().contains("beta"));
            StringWriter pruneOut = new StringWriter();
            assertEquals(0, new CommandLine(new com.shaft.commandline.command.SessionCommand.Prune())
                    .setOut(new PrintWriter(pruneOut, true)).execute());
            assertTrue(pruneOut.toString().contains("Pruned"));
        } finally {
            System.setProperty("user.home", prevUserHome);
        }
    }

    @Test
    void sessionCommandStartTtlsAndErrJsonBranches(@TempDir Path tempDir) throws Exception {
        McpConnector errConn = (reqSession, stdio) -> new com.shaft.commandline.mcp.McpClient() {
            @Override public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<com.shaft.commandline.mcp.Tool> listTools() { return List.of(); }
            @Override public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", "boom")), true);
            }
            @Override public tools.jackson.databind.JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) {
                ObjectNode res = Json.newObject();
                res.put("isError", true);
                return res;
            }
            @Override public void close() {}
        };
        ToolOptions errJsonOpts = new ToolOptions();
        errJsonOpts.json = true;
        assertEquals(1, ToolInvoker.invoke(errConn, "element_click", errJsonOpts, List.of(), true,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));

        for (String dialect : List.of("POSTGRES_SQL", "MY_SQL", "SQLITE", "H2")) {
            ObjectNode dbErr = Json.newObject();
            dbErr.put("dialect", dialect);
            dbErr.put("host", "127.0.0.1");
            dbErr.put("port", "1");
            dbErr.put("sql", "SELECT 1");
            assertEquals(3, InProcessStatelessEngine.execute("db_query", dbErr).exitCode());
        }
        ObjectNode badRead = Json.newObject();
        badRead.put("path", "target/definitely-does-not-exist-" + System.nanoTime() + ".txt");
        assertEquals(2, InProcessStatelessEngine.execute("file_read", badRead).exitCode());
        ObjectNode badAssert = Json.newObject();
        badAssert.put("path", "pom.xml");
        badAssert.put("condition", "contains");
        badAssert.put("expected", "__NON_EXISTENT_NEEDLE_XYZ__");
        assertEquals(1, InProcessStatelessEngine.execute("file_assert", badAssert).exitCode());

        // SessionCommand.Start option parsing & fail-closed MCP error formatting when no jar/port is live
        SessionStore liveStore = new SessionStore(tempDir.resolve("s-live"));
        liveStore.save(new SessionInfo(21001, ProcessHandle.current().pid(), "j", "2026-12-09T00:00:00Z"));
        liveStore.forName("s-cov").save(new SessionInfo(21002, ProcessHandle.current().pid(), "j", "2026-12-09T00:00:00Z"));
        SessionManager fakeStartMgr = new SessionManager(new McpLauncherLocator(), liveStore);
        assertEquals(1, new CommandLine(new com.shaft.commandline.command.SessionCommand.Start(fakeStartMgr))
                .setErr(new PrintWriter(new StringWriter(), true)).execute());
        for (String ttlVal : List.of("5m", "30s", "1h", "15", "bad")) {
            StringWriter swErr = new StringWriter();
            assertEquals(1, new CommandLine(new com.shaft.commandline.command.SessionCommand.Start(fakeStartMgr))
                    .setErr(new PrintWriter(swErr, true))
                    .execute("--name", "s-cov", "--headless", "--idle-ttl", ttlVal));
            assertFalse(swErr.toString().isBlank());
        }
        assertEquals(1, new CommandLine(new com.shaft.commandline.command.SessionCommand.Start(fakeStartMgr))
                .setErr(new PrintWriter(new StringWriter(), true)).execute("--headed"));

        // DB unclosed block comment & invalid file_assert condition & tools_search no filters
        ObjectNode blockCommentSql = Json.newObject();
        blockCommentSql.put("jdbcUrl", "jdbc:invalid_cov_scheme:x");
        blockCommentSql.put("sql", "/* c */ SELECT 'x' -- tail\n");
        assertEquals(3, InProcessStatelessEngine.execute("db_query", blockCommentSql).exitCode());

        boolean badFileCond = false;
        try {
            ObjectNode bfa = Json.newObject();
            bfa.put("path", "pom.xml");
            bfa.put("condition", "unknown_cond");
            InProcessStatelessEngine.execute("file_assert", bfa);
        } catch (com.shaft.commandline.mcp.McpException expected) {
            badFileCond = true;
        }
        assertTrue(badFileCond);
        assertTrue(InProcessStatelessEngine.execute("tools_search", Json.newObject()).payload().path("matchCount").asInt() >= 1);

        // Opposite branches in InProcessStatelessEngine (HTTP POST SSE, strict JSON extra field, file errors & sha256)
        var sseSrv = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        sseSrv.createContext("/s", ex -> {
            byte[] b = "id: 2\nevent: msg\ndata: hi\n\n".getBytes();
            ex.getResponseHeaders().add("Content-Type", "text/event-stream");
            ex.sendResponseHeaders(200, b.length);
            try (var os = ex.getResponseBody()) { os.write(b); }
        });
        sseSrv.createContext("/", ex -> {
            byte[] b = "{}".getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, b.length);
            try (var os = ex.getResponseBody()) { os.write(b); }
        });
        sseSrv.start();
        try {
            String u = "http://127.0.0.1:" + sseSrv.getAddress().getPort();
            ObjectNode ssePost = Json.newObject();
            ssePost.put("baseUrl", u);
            ssePost.put("endpoint", "/s");
            ssePost.put("method", "POST");
            assertEquals(1, InProcessStatelessEngine.execute("api_sse_sample", ssePost).payload().path("eventCount").asInt());

            ObjectNode plainReq = Json.newObject();
            plainReq.put("baseUrl", u);
            assertEquals(0, InProcessStatelessEngine.execute("api_request", plainReq).exitCode());

            ObjectNode plainGql = Json.newObject();
            plainGql.put("baseUrl", u);
            plainGql.put("endpoint", "/r");
            plainGql.put("query", "{ ok }");
            assertEquals(0, InProcessStatelessEngine.execute("api_graphql", plainGql).exitCode());
        } finally {
            sseSrv.stop(0);
        }
        String relF2 = "target/wave3-cov/f2-" + System.nanoTime() + ".txt";
        ObjectNode w2 = Json.newObject();
        w2.put("path", relF2);
        assertEquals(0, InProcessStatelessEngine.execute("file_write", w2).exitCode());
        ObjectNode r2 = Json.newObject();
        r2.put("path", relF2);
        r2.put("mode", "sha256");
        assertEquals(64, InProcessStatelessEngine.execute("file_read", r2).payload().path("sha256").asText().length());
        ObjectNode a2 = Json.newObject();
        a2.put("path", relF2);
        assertEquals(0, InProcessStatelessEngine.execute("file_assert", a2).exitCode());
        boolean escapedPath = false;
        try {
            ObjectNode esc = Json.newObject();
            esc.put("path", "../../etc/passwd");
            InProcessStatelessEngine.execute("file_read", esc);
        } catch (com.shaft.commandline.mcp.McpException expected) {
            escapedPath = true;
        }
        assertTrue(escapedPath);

        ObjectNode faMiss = Json.newObject();
        faMiss.put("path", "target/missing-assert-" + System.nanoTime() + ".txt");
        assertEquals(1, InProcessStatelessEngine.execute("file_assert", faMiss).exitCode());
        ObjectNode cmpStrictExtra = Json.newObject();
        cmpStrictExtra.put("expectedJson", "{\"a\":1}");
        cmpStrictExtra.put("actualJson", "{\"a\":1,\"extra\":2}");
        cmpStrictExtra.put("mode", "strict");
        assertEquals(1, InProcessStatelessEngine.execute("api_compare_json", cmpStrictExtra).exitCode());
    }

    @Test
    void inProcessStatelessEngineCoversApiDbFileTerminalAndSessionCommands() throws Exception {
        var server = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/echo", ex -> {
            byte[] reqBytes = ex.getRequestBody().readAllBytes();
            byte[] body = ("{\"method\":\"" + ex.getRequestMethod() + "\",\"len\":" + reqBytes.length + "}").getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (var os = ex.getResponseBody()) {
                os.write(body);
            }
        });
        server.createContext("/graphql", ex -> {
            byte[] body = "{\"data\":{\"ok\":true}}".getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (var os = ex.getResponseBody()) {
                os.write(body);
            }
        });
        server.createContext("/sse", ex -> {
            byte[] body = "id: 7\nevent: update\ndata: hi\n\n".getBytes();
            ex.getResponseHeaders().add("Content-Type", "text/event-stream");
            ex.sendResponseHeaders(200, body.length);
            try (var os = ex.getResponseBody()) {
                os.write(body);
            }
        });
        server.start();
        String base = "http://127.0.0.1:" + server.getAddress().getPort();
        try {
            for (String verb : List.of("GET", "POST", "PUT", "PATCH", "DELETE")) {
                ObjectNode req = Json.newObject();
                req.put("baseUrl", base);
                req.put("endpoint", "/echo");
                req.put("method", verb);
                req.put("headersJson", "{\"X-Test\":\"yes\"}");
                if (!"GET".equals(verb)) {
                    req.put("body", "{\"k\":1}");
                }
                assertEquals(0, InProcessStatelessEngine.execute("api_request", req).exitCode());
            }
            ObjectNode gql = Json.newObject();
            gql.put("baseUrl", base);
            gql.put("endpoint", "/graphql");
            gql.put("query", "query Q { ok }");
            gql.put("operationName", "Q");
            gql.put("variablesJson", "{\"x\":1}");
            assertEquals(0, InProcessStatelessEngine.execute("api_graphql", gql).exitCode());

            ObjectNode sse = Json.newObject();
            sse.put("baseUrl", base);
            sse.put("endpoint", "/sse");
            sse.put("method", "GET");
            sse.put("maxEvents", 1);
            assertEquals(1, InProcessStatelessEngine.execute("api_sse_sample", sse).payload().path("eventCount").asInt());
        } finally {
            server.stop(0);
        }
    }

    @Test
    void inProcessStatelessEngineCoversFileTerminalAndJdbcBranches(@TempDir Path tempDir) throws Exception {
        Path relDir = tempDir.resolve("sub");
        assertFalse(relDir.toString().isBlank());

        // Compare JSON strict mismatch path
        ObjectNode cmpFail = Json.newObject();
        cmpFail.put("expectedJson", "{\"a\":1}");
        cmpFail.put("actualJson", "{\"a\":2,\"b\":3}");
        cmpFail.put("mode", "strict");
        assertEquals(1, InProcessStatelessEngine.execute("api_compare_json", cmpFail).exitCode());

        // File write / read / assert inside current workspace under target/
        String relFile = "target/wave3-cov/sample-" + System.nanoTime() + ".txt";
        ObjectNode fw = Json.newObject();
        fw.put("path", relFile);
        fw.put("content", "alpha ");
        assertEquals(0, InProcessStatelessEngine.execute("file_write", fw).exitCode());
        fw.put("content", "beta sample");
        fw.put("append", true);
        assertEquals(0, InProcessStatelessEngine.execute("file_write", fw).exitCode());

        ObjectNode frText = Json.newObject();
        frText.put("path", relFile);
        frText.put("mode", "text");
        frText.put("maxChars", 20);
        assertTrue(InProcessStatelessEngine.execute("file_read", frText).payload().path("content").asText().contains("alpha"));

        ObjectNode frSha = Json.newObject();
        frSha.put("path", relFile);
        frSha.put("mode", "checksum");
        String sha = InProcessStatelessEngine.execute("file_read", frSha).payload().path("sha256").asText();
        assertEquals(64, sha.length());

        for (String[] condExp : List.of(
                new String[]{"exists", ""},
                new String[]{"contains", "alpha"},
                new String[]{"matches_regex", "alpha\\s+beta"},
                new String[]{"checksum_equals", sha})) {
            ObjectNode fa = Json.newObject();
            fa.put("path", relFile);
            fa.put("condition", condExp[0]);
            fa.put("expected", condExp[1]);
            assertEquals(0, InProcessStatelessEngine.execute("file_assert", fa).exitCode());
        }
        ObjectNode faAbsent = Json.newObject();
        faAbsent.put("path", relFile + ".missing");
        faAbsent.put("condition", "not_exists");
        assertEquals(0, InProcessStatelessEngine.execute("file_assert", faAbsent).exitCode());

        // Terminal exec success + failure
        ObjectNode termOk = Json.newObject();
        termOk.put("command", "echo hello");
        assertEquals(0, InProcessStatelessEngine.execute("terminal_exec", termOk).exitCode());
        ObjectNode termFail = Json.newObject();
        termFail.put("command", "exit 7");
        assertEquals(1, InProcessStatelessEngine.execute("terminal_exec", termFail).exitCode());
    }

    @Test
    void inProcessStatelessEngineCoversJdbcDriverBranches() throws Exception {
        java.sql.Driver covDriver = newMockJdbcDriver("jdbc:shaftclicov:");
        java.sql.DriverManager.registerDriver(covDriver);
        try {
            ObjectNode dbQ = Json.newObject();
            dbQ.put("jdbcUrl", "jdbc:shaftclicov:test");
            dbQ.put("sql", "/* comment */ SELECT id FROM items WHERE id = ? -- tail\n;");
            dbQ.put("paramsJson", "[9]");
            dbQ.put("expectedRowCount", 1);
            InProcessStatelessEngine.ExecutionResult dbRes = InProcessStatelessEngine.execute("db_assert_query", dbQ);
            assertEquals(0, dbRes.exitCode());
            assertTrue(dbRes.payload().path("passed").asBoolean());

            dbQ.put("username", "tester");
            assertEquals(0, InProcessStatelessEngine.execute("db_query", dbQ).exitCode());
            dbQ.put("expectedRowCount", 99);
            assertEquals(1, InProcessStatelessEngine.execute("db_assert_query", dbQ).exitCode());
        } finally {
            java.sql.DriverManager.deregisterDriver(covDriver);
        }
    }

    private static java.sql.Driver newMockJdbcDriver(String urlPrefix) {
        ClassLoader cl = Wave3CliSurfaceTest.class.getClassLoader();
        int[] rowIdx = {0};
        java.util.Map<String, Object> metaMap = java.util.Map.of("getColumnCount", 1, "getColumnLabel", "ID");
        var mockMeta = proxyOf(cl, java.sql.ResultSetMetaData.class, (p, m, a) -> metaMap.get(m.getName()));
        var mockRs = proxyOf(cl, java.sql.ResultSet.class, new ResultSetHandler(rowIdx, mockMeta));
        var mockStmt = proxyOf(cl, java.sql.PreparedStatement.class,
                (p, m, a) -> java.util.Map.of("executeQuery", mockRs).get(m.getName()));
        var mockConn = proxyOf(cl, java.sql.Connection.class,
                (p, m, a) -> java.util.Map.of("prepareStatement", mockStmt, "isClosed", Boolean.FALSE).get(m.getName()));
        return new StubJdbcDriver(urlPrefix, mockConn);
    }

    private static <T> T proxyOf(ClassLoader cl, Class<T> iface, java.lang.reflect.InvocationHandler handler) {
        return iface.cast(java.lang.reflect.Proxy.newProxyInstance(cl, new Class<?>[]{iface}, handler));
    }

    private static final class ResultSetHandler implements java.lang.reflect.InvocationHandler {
        private final int[] rowIdx;
        private final java.sql.ResultSetMetaData meta;

        ResultSetHandler(int[] rowIdx, java.sql.ResultSetMetaData meta) {
            this.rowIdx = rowIdx;
            this.meta = meta;
        }

        @Override
        public Object invoke(Object proxy, java.lang.reflect.Method method, Object[] args) {
            if ("next".equals(method.getName())) {
                return rowIdx[0]++ == 0;
            }
            return java.util.Map.of("getMetaData", meta, "getObject", 9).get(method.getName());
        }
    }

    private static final class StubJdbcDriver implements java.sql.Driver {
        private final String urlPrefix;
        private final java.sql.Connection conn;

        StubJdbcDriver(String urlPrefix, java.sql.Connection conn) {
            this.urlPrefix = urlPrefix;
            this.conn = conn;
        }

        @Override public java.sql.Connection connect(String url, java.util.Properties info) {
            return acceptsURL(url) ? conn : null;
        }
        @Override public boolean acceptsURL(String url) { return url != null && url.startsWith(urlPrefix); }
        @Override public java.sql.DriverPropertyInfo[] getPropertyInfo(String u, java.util.Properties i) { return new java.sql.DriverPropertyInfo[0]; }
        @Override public int getMajorVersion() { return 1; }
        @Override public int getMinorVersion() { return 0; }
        @Override public boolean jdbcCompliant() { return false; }
        @Override public java.util.logging.Logger getParentLogger() { return java.util.logging.Logger.getGlobal(); }
    }

    @Test
    void inProcessStatelessEngineTimeoutDiffAndSearchBranches() throws Exception {
        ObjectNode cmpMiss = Json.newObject();
        cmpMiss.put("expectedJson", "{\"a\":1,\"b\":2}");
        cmpMiss.put("actualJson", "{\"a\":1}");
        assertEquals(1, InProcessStatelessEngine.execute("api_compare_json", cmpMiss).exitCode());

        ObjectNode termTimeout = Json.newObject();
        termTimeout.put("command", "sleep 2");
        termTimeout.put("timeoutSeconds", 1);
        assertEquals(3, InProcessStatelessEngine.execute("terminal_exec", termTimeout).exitCode());

        ObjectNode srch = Json.newObject();
        srch.put("surface", "browser");
        srch.put("limit", 1);
        InProcessStatelessEngine.ExecutionResult srchRes = InProcessStatelessEngine.execute("tools_search", srch);
        assertEquals(0, srchRes.exitCode());
        assertTrue(srchRes.payload().path("matchCount").asInt() >= 1);

        ObjectNode truncRead = Json.newObject();
        truncRead.put("path", "pom.xml");
        truncRead.put("maxChars", 5);
        assertEquals(5, InProcessStatelessEngine.execute("file_read", truncRead).payload().path("content").asText().length());

        ObjectNode badCond = Json.newObject();
        badCond.put("path", "pom.xml");
        badCond.put("condition", "unsupported_op");
        boolean rejectedCond = false;
        try {
            InProcessStatelessEngine.execute("file_assert", badCond);
        } catch (com.shaft.commandline.mcp.McpException expected) {
            rejectedCond = true;
        }
        assertTrue(rejectedCond);
    }

    @Test
    void toolInvokerCleanupRefsAndOptionPassthroughBranches(@TempDir Path tempDir) throws Exception {
        McpConnector plainConn = (reqSession, stdio) -> new com.shaft.commandline.mcp.McpClient() {
            @Override public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<com.shaft.commandline.mcp.Tool> listTools() { return List.of(); }
            @Override public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", "plain-" + "z".repeat(3600))), false);
            }
            @Override public tools.jackson.databind.JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) { return Json.newObject(); }
            @Override public void close() {}
        };
        String prevUserHome = System.getProperty("user.home");
        System.setProperty("user.home", tempDir.toString());
        try {
            Path tmpDir = tempDir.resolve(".shaft/tmp");
            java.nio.file.Files.createDirectories(tmpDir);
            Path stale = java.nio.file.Files.writeString(tmpDir.resolve("cli-payload-old.txt"), "stale");
            java.nio.file.Files.setLastModifiedTime(stale,
                    java.nio.file.attribute.FileTime.from(java.time.Instant.now().minusSeconds(48 * 3600L)));
            java.nio.file.Files.writeString(tmpDir.resolve("cli-payload-fresh.txt"), "fresh");

            ToolOptions compactOpts = new ToolOptions();
            compactOpts.compact = true;
            compactOpts.sessionName = "s1";
            compactOpts.argsJson = "{\"sessionId\":\"explicit\",\"headless\":false}";
            StringWriter out = new StringWriter();
            assertEquals(0, ToolInvoker.invoke(plainConn, "browser_screenshot", compactOpts, List.of(), false,
                    new PrintWriter(out, true), new PrintWriter(new StringWriter(), true)));
            assertTrue(out.toString().contains("full output saved to"));
            assertFalse(java.nio.file.Files.exists(stale));

            ToolOptions refsOpts = new ToolOptions();
            refsOpts.refsOnly = true;
            StringWriter refsOut = new StringWriter();
            assertEquals(0, ToolInvoker.invoke(plainConn, "browser_snapshot", refsOpts, List.of(), false,
                    new PrintWriter(refsOut, true), new PrintWriter(new StringWriter(), true)));
            assertTrue(refsOut.toString().contains("plain-"));
        } finally {
            System.setProperty("user.home", prevUserHome);
        }
    }

    @Test
    void toolInvokerFiltersSessionHeadlessAndStatelessByDeclaredSchemaParams() {
        List<String> observedTools = new java.util.ArrayList<>();
        List<ObjectNode> observedArgs = new java.util.ArrayList<>();
        McpConnector captureConn = (reqSession, stdio) -> new McpClient() {
            @Override public InitializeResult initialize() {
                return new InitializeResult("shaft-mcp", "2.0", "");
            }
            @Override public List<Tool> listTools() { return List.of(); }
            @Override public CallToolResult callTool(String name, ObjectNode args) {
                observedTools.add(name);
                observedArgs.add(args);
                return new CallToolResult(
                        List.of(new Content("text", "ok")), false);
            }
            @Override public JsonNode listToolsRaw() { return Json.newObject(); }
            @Override public JsonNode callToolRaw(String name, ObjectNode args) { return Json.newObject(); }
            @Override public void close() {}
        };

        ToolOptions opts = new ToolOptions();
        opts.sessionName = "gemini-key";
        opts.headless = Boolean.TRUE;
        opts.stateless = true;

        assertEquals(0, ToolInvoker.invoke(captureConn, "browser_navigate", opts,
                List.of("targetUrl=https://example.test"), true,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(0, ToolInvoker.invoke(captureConn, "capture_start", opts, List.of(), true,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(0, ToolInvoker.invoke(captureConn, "driver_initialize", opts, List.of(), true,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        ObjectNode apiArgs = ToolInvoker.buildArguments("api_request", opts, List.of());

        assertEquals(List.of("browser_navigate", "capture_start", "driver_initialize"), observedTools);
        assertFalse(observedArgs.get(0).has("sessionId"), "browser_navigate must not receive sessionId");
        assertFalse(observedArgs.get(0).has("headless"), "browser_navigate must not receive headless");
        assertFalse(observedArgs.get(0).has("stateless"), "browser_navigate must not receive stateless");

        assertFalse(observedArgs.get(1).has("sessionId"), "capture_start must not receive sessionId");
        assertTrue(observedArgs.get(1).get("headless").asBoolean());
        assertFalse(observedArgs.get(1).has("stateless"));

        assertEquals("gemini-key", observedArgs.get(2).get("sessionId").asText());
        assertTrue(observedArgs.get(2).get("headless").asBoolean());
        assertFalse(observedArgs.get(2).has("stateless"));

        assertEquals("gemini-key", apiArgs.get("sessionId").asText());
        assertTrue(apiArgs.get("stateless").asBoolean());
        assertFalse(apiArgs.has("headless"));

        // #8336 coverage: headed overrides headless=false on driver_initialize, blank sessionName is skipped,
        // explicit JSON fields are never clobbered, and undeclared tool names skip flag injection.
        ToolOptions headedOpts = new ToolOptions();
        headedOpts.sessionName = "   ";
        headedOpts.headed = true;
        ObjectNode headedArgs = ToolInvoker.buildArguments("driver_initialize", headedOpts, List.of());
        assertFalse(headedArgs.has("sessionId"));
        assertFalse(headedArgs.get("headless").asBoolean());

        ToolOptions explicitOpts = new ToolOptions();
        explicitOpts.sessionName = "ignored";
        explicitOpts.stateless = true;
        explicitOpts.headless = Boolean.FALSE;
        explicitOpts.argsJson = "{\"sessionId\":\"keep\",\"stateless\":false,\"headless\":true}";
        ObjectNode keptApiArgs = ToolInvoker.buildArguments("api_request", explicitOpts, List.of());
        assertEquals("keep", keptApiArgs.get("sessionId").asText());
        assertFalse(keptApiArgs.get("stateless").asBoolean());
        ObjectNode keptDriverArgs = ToolInvoker.buildArguments("driver_initialize", explicitOpts, List.of());
        assertTrue(keptDriverArgs.get("headless").asBoolean());

        ObjectNode unknownArgs = ToolInvoker.buildArguments("nonexistent_tool", headedOpts, List.of());
        assertFalse(unknownArgs.has("headless"));
    }

    private static boolean dispatches(Object command, String expectedTool, String... args) {
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exit = new CommandLine(command)
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute(args);
        return exit == 0 && out.toString().contains("called " + expectedTool);
    }
}
