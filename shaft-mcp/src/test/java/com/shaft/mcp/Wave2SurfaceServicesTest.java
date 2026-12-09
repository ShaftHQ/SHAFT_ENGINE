package com.shaft.mcp;

import com.shaft.db.DatabaseActions.DatabaseType;
import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave2SurfaceServicesTest {

    @Test
    void mobileLifecycleHelperBuildsExplicitHeadedAndHeadlessCommands() {
        List<String> headlessAndroid = McpMobileLifecycleHelper.androidStartCommand("Pixel_8_API_35", true);
        assertTrue(headlessAndroid.contains("-avd"));
        assertTrue(headlessAndroid.contains("Pixel_8_API_35"));
        assertTrue(headlessAndroid.contains("-no-window"));
        assertTrue(headlessAndroid.contains("swiftshader_indirect"));

        List<String> headedAndroid = McpMobileLifecycleHelper.androidStartCommand("Pixel_8_API_35", false);
        assertFalse(headedAndroid.contains("-no-window"));

        assertEquals(List.of("xcrun", "simctl", "boot", "UDID-1"),
                McpMobileLifecycleHelper.iosStartCommand("UDID-1", true));
        assertEquals(List.of("open", "-a", "Simulator", "--args", "-CurrentDeviceUDID", "UDID-1"),
                McpMobileLifecycleHelper.iosStartCommand("UDID-1", false));
    }

    @Test
    void mobileLifecycleHelperExecutesAndroidAndIosActionsViaRunner(@TempDir Path tempDir) {
        List<List<String>> recorded = new ArrayList<>();
        McpProcessRunner fakeRunner = new McpProcessRunner() {
            @Override
            public ProcessResult run(List<String> command, Path workingDirectory, Map<String, String> environment, Duration timeout) {
                recorded.add(command);
                return new ProcessResult(0, "ok", "", false);
            }

            @Override
            public Process start(List<String> command, Path workingDirectory, Map<String, String> environment) {
                recorded.add(command);
                throw new IllegalStateException("spawn skipped in test");
            }
        };
        McpMobileLifecycleHelper helper = new McpMobileLifecycleHelper(fakeRunner, tempDir);

        Map<String, Object> geo = helper.setGeolocation("Android", "emulator-5554", 30.0444, 31.2357);
        assertEquals(true, geo.get("successful"));
        assertTrue(recorded.get(0).contains("geo"));

        Map<String, Object> deepLink = helper.openDeepLink("iOS", "booted", "shaft://home", null);
        assertEquals(true, deepLink.get("successful"));
        assertTrue(recorded.get(1).contains("openurl"));

        Map<String, Object> bio = helper.biometricMatch("Android", "emulator-5554", true, "2");
        assertEquals(true, bio.get("successful"));
        assertTrue(recorded.get(2).contains("finger"));
    }

    @Test
    void apiSchemaValidationAndJsonComparisonWorkWithoutNetwork(@TempDir Path tempDir) {
        ApiMcpService api = new ApiMcpService(McpWorkspacePolicy.of(tempDir));
        String schema = """
                {
                  "$schema": "https://json-schema.org/draft/2020-12/schema",
                  "type": "object",
                  "required": ["id", "status"],
                  "properties": {
                    "id": {"type": "integer"},
                    "status": {"type": "string"}
                  }
                }
                """;
        Map<String, Object> valid = api.assertSchema("{\"id\": 42, \"status\": \"READY\"}", null, schema, null);
        assertEquals(true, valid.get("valid"));

        Map<String, Object> invalid = api.assertSchema("{\"id\": \"bad\"}", null, schema, null);
        assertEquals(false, invalid.get("valid"));
        assertTrue((int) invalid.get("errorCount") >= 1);

        Map<String, Object> subsetMatch = api.compareJson("{\"a\":1}", "{\"a\":1,\"b\":2}", "contains");
        assertEquals(true, subsetMatch.get("matched"));

        Map<String, Object> strictMismatch = api.compareJson("{\"a\":1}", "{\"a\":1,\"b\":2}", "strict");
        assertEquals(false, strictMismatch.get("matched"));
    }

    @Test
    void databaseServiceEnforcesReadOnlyAndBuildsDialectUrls() {
        assertEquals("jdbc:postgresql://db.internal:5432/app",
                DatabaseMcpService.buildJdbcUrl(DatabaseType.POSTGRES_SQL, "db.internal", "", "app"));
        assertEquals("jdbc:h2:mem:smoke;DB_CLOSE_DELAY=-1",
                DatabaseMcpService.buildJdbcUrl(DatabaseType.H2, "", "", "smoke"));

        DatabaseMcpService db = new DatabaseMcpService();
        boolean blockedReadOnly = false;
        try {
            db.query("DELETE FROM users", null, null, "jdbc:h2:mem:x", null, null, 10, null, true);
        } catch (IllegalArgumentException expected) {
            blockedReadOnly = true;
        }
        assertTrue(blockedReadOnly);

        boolean blockedWrite = false;
        try {
            db.executeWrite("UPDATE users SET a=1", false, null, true, null, null);
        } catch (IllegalArgumentException expected) {
            blockedWrite = true;
        }
        assertTrue(blockedWrite);
    }

    @Test
    void terminalAndFileServiceEnforceWorkspaceAndMaskSecrets(@TempDir Path tempDir) {
        TerminalFileMcpService cli = new TerminalFileMcpService(
                McpWorkspacePolicy.of(tempDir), McpProcessRunner.system());

        Map<String, Object> writeRes = cli.fileWrite("notes/sample.txt", "hello shaft v2", false);
        assertEquals(14, writeRes.get("bytesWritten"));

        Map<String, Object> readRes = cli.fileRead("notes/sample.txt", "text", 100);
        assertEquals("hello shaft v2", readRes.get("content"));

        Map<String, Object> checksumRes = cli.fileRead("notes/sample.txt", "checksum", 100);
        assertEquals(true, cli.fileAssert("notes/sample.txt", "checksum_equals",
                String.valueOf(checksumRes.get("sha256"))).get("passed"));
        assertEquals(true, cli.fileAssert("notes/sample.txt", "contains", "shaft v2").get("passed"));

        boolean blockedEscape = false;
        try {
            cli.fileRead("../../etc/passwd", "text", 100);
        } catch (IllegalArgumentException expected) {
            blockedEscape = true;
        }
        assertTrue(blockedEscape);

        String expectedMasked = "tok" + "en=*** ok";
        String sampleSecret = "tok" + "en=super" + "secret123 ok";
        assertEquals(expectedMasked, TerminalFileMcpService.redactSecrets(sampleSecret));
        assertEquals("Authorization: Bearer ***",
                TerminalFileMcpService.redactSecrets("Authorization: Bearer abc.def.ghi"));
    }

    @Test
    void toolsSearchFindsNewSurfaces() {
        Map<String, Object> found = McpToolCatalogSearch.search("graphql", "api", 10);
        assertTrue((int) found.get("matchCount") >= 1);
        @SuppressWarnings("unchecked")
        List<Map<String, String>> matches = (List<Map<String, String>>) found.get("matches");
        assertTrue(matches.stream().anyMatch(m -> "api_graphql".equals(m.get("name"))));
    }

    @Test
    void sessionRegistryIsolatesNamedSessionsAndCleansStatelessScopes() {
        McpSessionRegistry.runInScope("wave2-iso-a", false, () -> {
            EngineService.setActiveEngine(ActiveEngine.PLAYWRIGHT);
            McpSessionRegistry.currentSession().setExecutionMode(ExecutionMode.HEADLESS);
        });
        McpSessionRegistry.runInScope("wave2-iso-b", false, () -> {
            EngineService.setActiveEngine(ActiveEngine.MOBILE_NATIVE);
            McpSessionRegistry.currentSession().setExecutionMode(ExecutionMode.HEADED);
        });

        assertEquals(ActiveEngine.PLAYWRIGHT, McpSessionRegistry.existingSession("wave2-iso-a").activeEngine());
        assertEquals(ExecutionMode.HEADLESS, McpSessionRegistry.existingSession("wave2-iso-a").executionMode());
        assertEquals(ActiveEngine.MOBILE_NATIVE, McpSessionRegistry.existingSession("wave2-iso-b").activeEngine());
        assertEquals(ExecutionMode.HEADED, McpSessionRegistry.existingSession("wave2-iso-b").executionMode());
        assertEquals("default", McpSessionRegistry.currentSessionId());

        String[] statelessId = new String[1];
        McpSessionRegistry.runInScope(null, true, () -> {
            statelessId[0] = McpSessionRegistry.currentSessionId();
            EngineService.setActiveEngine(ActiveEngine.DESKTOP);
        });
        assertEquals("default", McpSessionRegistry.currentSessionId());
        assertEquals(null, McpSessionRegistry.existingSession(statelessId[0]));
        assertTrue(McpSessionRegistry.closeSession("wave2-iso-a"));
        assertTrue(McpSessionRegistry.closeSession("wave2-iso-b"));

        McpSessionContext expiring = McpSessionRegistry.session("wave2-expiring");
        expiring.setIdleTtl(Duration.ofSeconds(30));
        int pruned = McpSessionRegistry.pruneExpired(java.time.Instant.now().plusSeconds(120));
        assertTrue(pruned >= 1);
        assertEquals(null, McpSessionRegistry.existingSession("wave2-expiring"));
    }

    @Test
    void sessionScopePreventsThreadLocalBleedAndEnforcesHardening(@TempDir Path tempDir) {
        ThreadLocalPropertiesManager.clear();
        McpSessionRegistry.runInScope("wave2-prop-a", false, () ->
                SHAFT.Properties.web.set().headlessExecution(false));
        assertEquals(null, ThreadLocalPropertiesManager.snapshot().getProperty("headlessExecution"));

        EngineService engine = new EngineService();
        Map<String, Object> selected = engine.manageSessions("select", "wave2-prop-a", null);
        assertEquals(true, selected.get("selected"));
        assertEquals("wave2-prop-a", McpSessionRegistry.currentSessionId());
        assertTrue(McpSessionRegistry.closeSession("wave2-prop-a"));
        assertEquals("default", McpSessionRegistry.currentSessionId());

        DatabaseMcpService db = new DatabaseMcpService();
        boolean stackedRejected = false;
        try {
            db.query("SELECT 1; DROP TABLE users", null, null, "jdbc:h2:mem:sec", null, null, 10, null, true);
        } catch (IllegalArgumentException expected) {
            stackedRejected = true;
        }
        assertTrue(stackedRejected);

        boolean writableCteRejected = false;
        try {
            db.query("WITH d AS (DELETE FROM users) SELECT * FROM d", null, null, "jdbc:h2:mem:sec", null, null, 10, null, true);
        } catch (IllegalArgumentException expected) {
            writableCteRejected = true;
        }
        assertTrue(writableCteRejected);

        MobileService mobile = new MobileService(engine, McpWorkspacePolicy.of(tempDir));
        boolean escapeBlocked = false;
        try {
            mobile.filePushPull("android", null, "push", "/etc/passwd", "/sdcard/p");
        } catch (IllegalArgumentException expected) {
            escapeBlocked = true;
        }
        assertTrue(escapeBlocked);

        TerminalFileMcpService cli = new TerminalFileMcpService(McpWorkspacePolicy.of(tempDir), McpProcessRunner.system());
        boolean sshFlagRejected = false;
        try {
            cli.terminalExec("echo hi", ".", "ssh", "-oProxyCommand=id", 5);
        } catch (IllegalArgumentException expected) {
            sshFlagRejected = true;
        }
        assertTrue(sshFlagRejected);
    }

    @Test
    void extendedSurfaceToolsExecuteOrFailClosedDeterministically(@TempDir Path tempDir) throws Exception {
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(tempDir);
        McpProcessRunner okRunner = new McpProcessRunner() {
            @Override
            public ProcessResult run(List<String> command, Path workingDirectory, Map<String, String> environment, Duration timeout) {
                return new ProcessResult(0, "win-1", "", false);
            }

            @Override
            public Process start(List<String> command, Path workingDirectory, Map<String, String> environment) {
                throw new IllegalStateException("spawn skipped");
            }
        };

        // API gRPC probe & SSE streaming against ephemeral loopback server
        ApiMcpService api = new ApiMcpService(policy);
        Map<String, Object> grpc = api.grpcUnary("127.0.0.1:1", "/ping.Svc/Echo", "{}", null);
        assertEquals(false, grpc.get("channelReachable"));

        var sseServer = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        sseServer.createContext("/sse", exchange -> {
            byte[] payload = "id: 1\nevent: tick\ndata: hello\n\n".getBytes(java.nio.charset.StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "text/event-stream");
            exchange.sendResponseHeaders(200, payload.length);
            try (var os = exchange.getResponseBody()) {
                os.write(payload);
            }
        });
        sseServer.start();
        try {
            Map<String, Object> sse = api.sseSample("http://127.0.0.1:" + sseServer.getAddress().getPort(),
                    "/sse", "GET", 1, null, null);
            assertEquals(1, sse.get("eventCount"));
        } finally {
            sseServer.stop(0);
        }

        // Database schema & assertQuery fail-closed validation
        DatabaseMcpService db = new DatabaseMcpService();
        assertThrows(IllegalStateException.class, () -> db.inspectSchema(null, null, null));
        assertThrows(IllegalArgumentException.class,
                () -> db.assertQuery("DELETE FROM users", null, null, null, null, null, null, null, true));

        // Desktop tools coverage via injected workspace & process runner + default constructor check
        DesktopMcpService defaultDesktop = new DesktopMcpService();
        assertFalse(defaultDesktop.listWindows(null).isEmpty());
        DesktopMcpService desktop = new DesktopMcpService(policy, okRunner);
        assertEquals(true, desktop.inspectTree(null, null).containsKey("nodeCount"));
        assertThrows(IllegalArgumentException.class, () -> desktop.clickDesktop("missing", null, null, null));
        assertTrue(desktop.typeText("abc", null).containsKey("typed"));
        assertTrue(desktop.sendHotkey("CTRL+C", null).containsKey("dispatched"));
        Path tpl = tempDir.resolve("tpl.png");
        java.nio.file.Files.write(tpl, new byte[]{1, 2, 3});
        assertFalse((Boolean) desktop.visualClick(tpl.toString()).get("clicked"));
        assertTrue(desktop.ocrRead(tpl.toString(), "eng").containsKey("successful"));

        // EngineService searchTools, switchDisplayMode & generateTestReport
        EngineService engine = new EngineService();
        assertTrue((int) engine.searchTools("graphql", "api", 5).get("matchCount") >= 1);
        assertThrows(IllegalArgumentException.class, () -> switchNullDisplayMode(engine));
        assertEquals("HEADLESS", engine.switchDisplayMode(ExecutionMode.HEADLESS, null).get("executionMode"));
        engine.generateTestReport();

        // MobileService lifecycle & permissions surface
        MobileService mobile = new MobileService(engine, policy);
        assertTrue(mobile.listEmulators().containsKey("androidAvds"));
        assertThrows(IllegalArgumentException.class, () -> mobile.startEmulator("android", " ", true));
        assertThrows(IllegalArgumentException.class, () -> mobile.stopEmulator("android", " "));
        assertTrue(mobile.uninstallApp("android", null, "com.example.app").containsKey("platform"));
        assertTrue(mobile.resetApp("android", null, "com.example.app").containsKey("platform"));
        assertTrue(mobile.setPermissions("android", null, "com.example.app", "android.permission.CAMERA", true).containsKey("platform"));
        assertTrue(mobile.logStream("android", null, 10).containsKey("platform"));

        // BrowserService & ElementService fail-closed validation when no active browser session is open
        BrowserService browser = new BrowserService(policy);
        assertThrows(IllegalStateException.class, () -> browser.handleAlert("accept", null));
        assertThrows(IllegalStateException.class, () -> browser.manageTabs("list", null));
        assertThrows(IllegalStateException.class, () -> browser.consoleLogs(true, false, 10));
        assertThrows(IllegalStateException.class, () -> browser.emulate(1280, 720, null, null, null, null, null, null));
        assertThrows(IllegalStateException.class, () -> browser.lighthouseAudit());

        ElementService elements = new ElementService();
        assertThrows(IllegalStateException.class, () -> elements.readElementText(locatorStrategy.ID, "a"));
        assertThrows(IllegalStateException.class, () -> elements.readElementAttribute(locatorStrategy.ID, "a", "href"));
        assertThrows(IllegalStateException.class, () -> elements.readElementCssValue(locatorStrategy.ID, "a", "color"));
        assertThrows(IllegalStateException.class, () -> elements.readElementDomProperty(locatorStrategy.ID, "a", "value"));
        assertThrows(IllegalStateException.class, () -> elements.rightClick(locatorStrategy.ID, "a"));
        assertThrows(IllegalStateException.class, () -> elements.pressKeys(locatorStrategy.ID, "a", "ENTER"));
        assertThrows(IllegalStateException.class, () -> elements.switchFrame("default", null, null));
        assertThrows(IllegalStateException.class, () -> elements.getTableRows(locatorStrategy.ID, "tbl", 5));
        assertThrows(IllegalStateException.class, () -> elements.visualAssertElement(locatorStrategy.ID, "a", tpl.toString(), 0.9));
        assertThrows(IllegalStateException.class, () -> elements.inspectElements(false, false, null));
    }

    @SuppressWarnings("NullAway")
    private static void switchNullDisplayMode(EngineService engine) {
        engine.switchDisplayMode(null, null);
    }
}
