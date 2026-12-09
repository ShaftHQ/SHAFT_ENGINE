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

        assertEquals("token=*** ok", TerminalFileMcpService.redactSecrets("token=supersecret123 ok"));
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
}
