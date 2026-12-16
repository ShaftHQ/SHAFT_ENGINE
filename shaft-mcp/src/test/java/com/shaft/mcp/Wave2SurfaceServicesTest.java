package com.shaft.mcp;

import com.shaft.db.DatabaseActions.DatabaseType;
import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave2SurfaceServicesTest {

    @Test
    void mobileLifecycleHelperBuildsExplicitHeadedAndHeadlessCommands(@TempDir Path tempDir) throws Exception {
        List<String> headlessAndroid = McpMobileLifecycleHelper.androidStartCommand(
                "Pixel_8_API_35", true, "Linux", Map.of(), tempDir, Optional.of("systemd-run"), null);
        assertTrue(headlessAndroid.contains("-avd"));
        assertTrue(headlessAndroid.contains("Pixel_8_API_35"));
        assertTrue(headlessAndroid.contains("-no-window"));
        assertTrue(headlessAndroid.contains("-no-audio"));
        assertTrue(headlessAndroid.contains("-no-boot-anim"));
        assertTrue(headlessAndroid.contains("swiftshader_indirect"));
        assertTrue(headlessAndroid.contains("MemoryMax=8G"));

        List<String> headedLinuxWithDisplay = McpMobileLifecycleHelper.androidStartCommand(
                "Pixel_8_API_35", false, "Linux", Map.of("DISPLAY", ":0"), tempDir,
                Optional.of("systemd-run"), null);
        assertFalse(headedLinuxWithDisplay.contains("-no-window"));
        assertTrue(headedLinuxWithDisplay.contains("-no-audio"));
        assertTrue(headedLinuxWithDisplay.contains("-no-boot-anim"));
        assertTrue(headedLinuxWithDisplay.contains("swiftshader_indirect"));
        assertTrue(headedLinuxWithDisplay.contains("MemoryMax=10G"));
        assertTrue(headedLinuxWithDisplay.contains("MemorySwapMax=0"));

        List<String> headedLinuxWithoutDisplay = McpMobileLifecycleHelper.androidStartCommand(
                "Pixel_8_API_35", false, "Linux", Map.of(), tempDir, Optional.empty(), null);
        assertTrue(headedLinuxWithoutDisplay.contains("-no-window"));
        assertTrue(headedLinuxWithoutDisplay.contains("swiftshader_indirect"));
        assertFalse(headedLinuxWithoutDisplay.contains("systemd-run"));

        List<String> headedMac = McpMobileLifecycleHelper.androidStartCommand(
                "Pixel_8_API_35", false, "Mac OS X", Map.of(), tempDir, Optional.empty(), null);
        assertFalse(headedMac.contains("-no-window"));
        assertEquals("auto", headedMac.get(headedMac.indexOf("-gpu") + 1));
        assertFalse(headedMac.contains("systemd-run"));

        assertEquals(List.of("xcrun", "simctl", "boot", "UDID-1"),
                McpMobileLifecycleHelper.iosStartCommand("UDID-1", true));
        assertEquals(List.of("open", "-a", "Simulator", "--args", "-CurrentDeviceUDID", "UDID-1"),
                McpMobileLifecycleHelper.iosStartCommand("UDID-1", false));

        // #8400: OS default SDK root + semver-sorted cmdline-tools fallback
        Path macHome = Files.createDirectories(tempDir.resolve("mac-home"));
        Path sdk = Files.createDirectories(macHome.resolve("Library/Android/sdk"));
        Path cmd9 = Files.createDirectories(sdk.resolve("cmdline-tools/9.0/bin")).resolve("sdkmanager");
        Path cmd19 = Files.createDirectories(sdk.resolve("cmdline-tools/19.0/bin")).resolve("sdkmanager");
        Files.writeString(cmd9, "");
        Files.writeString(cmd19, "");
        assertEquals(cmd19.toAbsolutePath().normalize().toString(),
                McpMobileLifecycleHelper.resolveAndroidBinary("sdkmanager", "Mac OS X", Map.of(), macHome));
        Path latest = Files.createDirectories(sdk.resolve("cmdline-tools/latest/bin")).resolve("sdkmanager");
        Files.writeString(latest, "");
        assertEquals(latest.toAbsolutePath().normalize().toString(),
                McpMobileLifecycleHelper.resolveAndroidBinary("sdkmanager", "Mac OS X", Map.of(), macHome));
    }

    @Test
    void mobileLifecycleHelperSelfHealsTargetZeroBeforeAndroidStart(@TempDir Path tempDir) throws Exception {
        Path avdHome = Files.createDirectories(tempDir.resolve("avd-home"));
        Path avdDir = Files.createDirectories(avdHome.resolve("Test_36_1.avd"));
        Files.writeString(avdDir.resolve("config.ini"),
                "image.sysdir.1=system-images/android-36.1/google_apis/x86_64/\n");
        Path avdIni = avdHome.resolve("Test_36_1.ini");
        Files.writeString(avdIni, "path=" + avdDir + "\ntarget=android-0\n");

        McpProcessRunner fakeRunner = new McpProcessRunner() {
            @Override
            public ProcessResult run(List<String> command, Path workingDirectory, Map<String, String> environment, Duration timeout) {
                return new ProcessResult(0, "ok", "", false);
            }

            @Override
            public Process start(List<String> command, Path workingDirectory, Map<String, String> environment) {
                try {
                    assertTrue(Files.readString(avdIni).contains("target=android-36.1"));
                } catch (Exception e) {
                    throw new AssertionError(e);
                }
                return org.mockito.Mockito.mock(Process.class);
            }
        };
        McpMobileLifecycleHelper helper = new McpMobileLifecycleHelper(
                fakeRunner, tempDir, Map.of("ANDROID_AVD_HOME", avdHome.toString()), tempDir);

        Map<String, Object> started = helper.startEmulator("Android", "Test_36_1", true);
        assertEquals("Test_36_1", started.get("target"));
        assertEquals("target=android-36.1\n", Files.readString(avdIni).lines()
                .filter(l -> l.startsWith("target=")).findFirst().orElse("") + "\n");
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
            McpEngineSessionState.setActiveEngine(ActiveEngine.PLAYWRIGHT);
            McpSessionRegistry.currentSession().setExecutionMode(ExecutionMode.HEADLESS);
        });
        McpSessionRegistry.runInScope("wave2-iso-b", false, () -> {
            McpEngineSessionState.setActiveEngine(ActiveEngine.MOBILE_NATIVE);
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
            McpEngineSessionState.setActiveEngine(ActiveEngine.DESKTOP);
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

        MobileService mobile = new MobileService(McpWorkspacePolicy.of(tempDir));
        boolean escapeBlocked = false;
        try {
            mobile.filePushPull("android", null, "push", "/etc/passwd", "/data/local/tmp/p");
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
        MobileService mobile = new MobileService(policy);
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

    @Test
    void databaseMcpServiceExecutesJdbcLifecycleViaRegisteredDriver() throws Exception {
        java.sql.Connection mockConn = org.mockito.Mockito.mock(java.sql.Connection.class);
        java.sql.PreparedStatement mockStmt = org.mockito.Mockito.mock(java.sql.PreparedStatement.class);
        java.sql.ResultSet mockRs = org.mockito.Mockito.mock(java.sql.ResultSet.class);
        java.sql.ResultSetMetaData mockMeta = org.mockito.Mockito.mock(java.sql.ResultSetMetaData.class);
        java.sql.DatabaseMetaData dbMeta = org.mockito.Mockito.mock(java.sql.DatabaseMetaData.class);
        java.sql.ResultSet tablesRs = org.mockito.Mockito.mock(java.sql.ResultSet.class);
        java.sql.ResultSet colsRs = org.mockito.Mockito.mock(java.sql.ResultSet.class);

        org.mockito.Mockito.when(mockConn.getMetaData()).thenReturn(dbMeta);
        org.mockito.Mockito.when(dbMeta.getDatabaseProductName()).thenReturn("MockSQL");
        org.mockito.Mockito.when(dbMeta.getTables(null, null, "%", new String[]{"TABLE", "VIEW"})).thenReturn(tablesRs);
        stubResultSetNext(tablesRs, true, false);
        org.mockito.Mockito.when(tablesRs.getString("TABLE_NAME")).thenReturn("USERS");
        org.mockito.Mockito.when(dbMeta.getColumns(null, null, "USERS", "%")).thenReturn(colsRs);
        stubResultSetNext(colsRs, true, false);
        org.mockito.Mockito.when(colsRs.getString("COLUMN_NAME")).thenReturn("NAME");
        org.mockito.Mockito.when(colsRs.getString("TYPE_NAME")).thenReturn("VARCHAR");
        org.mockito.Mockito.when(colsRs.getInt("NULLABLE")).thenReturn(java.sql.DatabaseMetaData.columnNullable);

        org.mockito.Mockito.when(mockConn.prepareStatement(org.mockito.ArgumentMatchers.anyString())).thenReturn(mockStmt);
        org.mockito.Mockito.when(mockStmt.executeQuery()).thenReturn(mockRs);
        org.mockito.Mockito.when(mockStmt.executeUpdate()).thenReturn(2);
        org.mockito.Mockito.when(mockRs.getMetaData()).thenReturn(mockMeta);
        org.mockito.Mockito.when(mockMeta.getColumnCount()).thenReturn(1);
        org.mockito.Mockito.when(mockMeta.getColumnLabel(1)).thenReturn("NAME");
        stubResultSetNext(mockRs, true, false, true, false, true, false);
        org.mockito.Mockito.when(mockRs.getObject(1)).thenReturn("Alice");

        java.sql.Driver mockDriver = new java.sql.Driver() {
            @Override public java.sql.Connection connect(String url, java.util.Properties info) {
                return url != null && url.startsWith("jdbc:shaftmcpcov:") ? mockConn : null;
            }
            @Override public boolean acceptsURL(String url) { return url != null && url.startsWith("jdbc:shaftmcpcov:"); }
            @Override public java.sql.DriverPropertyInfo[] getPropertyInfo(String u, java.util.Properties i) { return new java.sql.DriverPropertyInfo[0]; }
            @Override public int getMajorVersion() { return 1; }
            @Override public int getMinorVersion() { return 0; }
            @Override public boolean jdbcCompliant() { return false; }
            @Override public java.util.logging.Logger getParentLogger() { return java.util.logging.Logger.getGlobal(); }
        };
        java.sql.DriverManager.registerDriver(mockDriver);
        try {
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.MY_SQL, "", "", "").contains("3306"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.SQL_SERVER, "h", "", "db").contains("1433"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.ORACLE, "h", "", "xe").contains("1521"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.ORACLE_SERVICE_NAME, "h", "", "svc").contains("@//"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.IBM_DB2, "h", "", "db").contains("50000"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.SQLITE, "", "", "local.db").startsWith("jdbc:sqlite:"));

            DatabaseMcpService db = new DatabaseMcpService();
            Map<String, Object> connRes = db.connect("H2", "jdbc:shaftmcpcov:main", null, null, null, "sa", "pass", "covdb", false, "db-sess-1");
            assertEquals(true, connRes.get("connected"));
            assertEquals("MockSQL", connRes.get("product"));

            Map<String, Object> qRes = db.query("SELECT NAME FROM USERS WHERE NAME = ?", "[\"Alice\"]", "covdb", null, null, null, 25, "db-sess-1", false);
            assertEquals(1, qRes.get("rowCount"));

            Map<String, Object> aPass = db.assertQuery("SELECT NAME FROM USERS", null, 1, "Alice", "NAME", "covdb", null, "db-sess-1", false);
            assertEquals(true, aPass.get("passed"));
            Map<String, Object> aFail = db.assertQuery("SELECT NAME FROM USERS", null, 3, "Bob", null, "covdb", null, "db-sess-1", false);
            assertEquals(false, aFail.get("passed"));

            assertEquals(true, db.executeWrite("UPDATE USERS SET NAME='B'", true, null, true, "covdb", "db-sess-1").get("rolledBack"));
            assertEquals(true, db.executeWrite("UPDATE USERS SET NAME='B'", true, null, false, "covdb", "db-sess-1").get("committed"));
            assertEquals(1, db.inspectSchema(null, "covdb", "db-sess-1").get("tableCount"));
            assertEquals(true, db.disconnect("covdb", "db-sess-1").get("closed"));
        } finally {
            java.sql.DriverManager.deregisterDriver(mockDriver);
            McpSessionRegistry.closeSession("db-sess-1");
        }
    }

    @Test
    void apiDesktopEngineAndMobileLifecycleCoverLiveExecutionBranches(@TempDir Path tempDir) throws Exception {
        var server = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/items", ex -> {
            byte[] req = ex.getRequestBody().readAllBytes();
            byte[] body = ("{\"method\":\"" + ex.getRequestMethod() + "\",\"len\":" + req.length + "}").getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (var os = ex.getResponseBody()) { os.write(body); }
        });
        server.createContext("/graphql", ex -> {
            byte[] body = "{\"data\":{\"hello\":\"world\"}}".getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (var os = ex.getResponseBody()) { os.write(body); }
        });
        server.createContext("/boom", ex -> {
            byte[] body = "{\"error\":\"boom\"}".getBytes();
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(500, body.length);
            try (var os = ex.getResponseBody()) { os.write(body); }
        });
        server.start();
        String baseUrl = "http://127.0.0.1:" + server.getAddress().getPort();
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(tempDir);
        try {
            ApiMcpService api = new ApiMcpService(policy);
            for (String m : List.of("GET", "POST", "PUT", "PATCH", "DELETE")) {
                Map<String, Object> r = api.request(baseUrl, "/items", m, "{\"X-A\":\"1\"}",
                        "GET".equals(m) ? null : "{\"k\":1}", "application/json", true, "api-sess-1", false);
                assertEquals(200, r.get("statusCode"));
            }
            Map<String, Object> emitted = api.request(baseUrl, "/items", "POST", "{\"Authorization\":\"Bearer secret\"}",
                    "{\"k\":1}", "application/json", false, "api-sess-1", false, 200, "$.method=POST", true);
            assertEquals(200, emitted.get("statusCode"));
            String javaSnippet = String.valueOf(emitted.get("javaSnippet"));
            assertEquals(true, javaSnippet.contains("new SHAFT.API("));
            assertEquals(true, javaSnippet.contains("extractedJsonValue(\"$.method\").isEqualTo(\"POST\")"));
            assertEquals(true, javaSnippet.contains("\"***\""));
            Map<String, Object> jsonMismatch = api.request(baseUrl, "/items", "POST", "{}",
                    "{\"k\":1}", "application/json", false, "api-sess-1", false, 200, "$.method=WRONG", true);
            assertTrue(String.valueOf(jsonMismatch.get("assertionError")).contains("WRONG"));
            Map<String, Object> statusMismatch = api.request(baseUrl, "/items", "POST", "{}",
                    "{\"k\":1}", "application/json", false, "api-sess-1", false, 201, "", false);
            assertEquals("FAIL", statusMismatch.get("status"));
            assertEquals(false, statusMismatch.get("passed"));
            assertTrue(String.valueOf(statusMismatch.get("assertionError")).contains("201"));
            Map<String, Object> serverBoom = api.request(baseUrl, "/boom", "GET", "",
                    "", "", false, "api-sess-500", false, null, "", false);
            assertEquals(500, serverBoom.get("statusCode"));
            assertEquals("FAIL", serverBoom.get("status"));
            assertEquals(false, serverBoom.get("passed"));
            McpSessionRegistry.closeSession("api-sess-500");
            Map<String, Object> badJsonRule = api.request(baseUrl, "/items", "GET", "",
                    "", "", false, "api-sess-1", true, 0, "noequals", true);
            assertTrue(String.valueOf(badJsonRule.get("javaSnippet")).contains("api.get(\"/items\")"));
            assertTrue(ApiMcpService.renderFluentApiJava("", "", "POST", Map.of(), "", "", 0, "badformat")
                    .contains("api.post(\"\")"));
            assertEquals(200, api.graphql(baseUrl, "/graphql", "{ hello }", "{\"a\":1}", "HelloOp", "{\"X-G\":\"1\"}", "api-sess-1", false).get("statusCode"));
            Map<String, Object> grpcHttp = api.grpcUnary(baseUrl, "/items", "{}", null);
            assertEquals(true, grpcHttp.get("channelReachable"));
            assertEquals(false, api.compareJson("[1,2]", "[1]", "strict").get("matched"));
        } finally {
            server.stop(0);
            McpSessionRegistry.closeSession("api-sess-1");
        }

        // Desktop across simulated OS values
        McpProcessRunner fakeRunner = new McpProcessRunner() {
            @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                return new ProcessResult(0, "winA, winB\n(ABCDEF-1234)", "", false);
            }
            @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                return org.mockito.Mockito.mock(Process.class);
            }
        };
        DesktopMcpService desktop = new DesktopMcpService(policy, fakeRunner);
        String origOs = System.getProperty("os.name");
        try {
            for (String os : List.of("Mac OS X", "Windows 11", "Linux")) {
                System.setProperty("os.name", os);
                desktop.startSession(ExecutionMode.HEADLESS, "auto", "Calculator", "desk-" + os.charAt(0));
                assertEquals(true, ((int) desktop.listWindows("desk-" + os.charAt(0)).get("count")) >= 1);
                var treeRes = desktop.inspectTree(null, "desk-" + os.charAt(0));
                assertEquals(true, treeRes.containsKey("snapshot"));
                if ((int) treeRes.get("nodeCount") > 0) {
                    assertEquals(true, desktop.clickDesktop("@e1", null, null, "desk-" + os.charAt(0)).get("clicked"));
                } else {
                    assertEquals(true, desktop.clickDesktop(null, 12, 34, "desk-" + os.charAt(0)).get("clicked"));
                }
                desktop.typeText("hi \"world\"", "desk-" + os.charAt(0));
                desktop.sendHotkey("CTRL+C", "desk-" + os.charAt(0));
                McpSessionRegistry.closeSession("desk-" + os.charAt(0));
            }
        } finally {
            System.setProperty("os.name", origOs);
        }

        // McpMobileLifecycleHelper full surface via fakeRunner
        McpMobileLifecycleHelper helper = new McpMobileLifecycleHelper(fakeRunner, tempDir);
        assertTrue(helper.listEmulators().containsKey("androidAvds"));
        assertTrue(helper.startEmulator("Android", "Pixel_8", true).containsKey("pid"));
        assertTrue(helper.startEmulator("iOS", "UDID-1", false).containsKey("started"));
        assertEquals(true, helper.stopEmulator("Android", "emulator-5554").get("successful"));
        assertEquals(true, helper.installApp("Android", "emulator-5554", "/tmp/a.apk").get("successful"));
        assertEquals(true, helper.setPermissions("iOS", "booted", "com.app", "camera", true).get("successful"));

        // EngineService manageSessions & switchDisplayMode on mocked Playwright/Web
        PlaywrightService pwMock = org.mockito.Mockito.mock(PlaywrightService.class);
        EngineService engine = new EngineService(pwMock);
        engine.manageSessions("create", "e2e-s1", 600);
        assertEquals("e2e-s1", engine.manageSessions("select", "e2e-s1", 600).get("sessionId"));
        assertEquals(true, ((List<?>) engine.manageSessions("list", null, null).get("sessions")).size() >= 1);
        engine.initializeDriver(BrowserType.CHROME, ActiveEngine.DESKTOP, null);
        engine.quitDriver();
        assertEquals(true, engine.manageSessions("close", "e2e-s1", null).get("closed"));
        engine.manageSessions("prune", null, null);
    }

    @Test
    void elementInspectWaitUntilPlaywrightAndSessionTeardownCoverRemainingBranches(@TempDir Path tempDir) throws Exception {
        // Real tiny 2x2 PNG bytes for visual/Set-of-Mark tests
        java.io.ByteArrayOutputStream baosA = new java.io.ByteArrayOutputStream();
        javax.imageio.ImageIO.write(new java.awt.image.BufferedImage(2, 2, java.awt.image.BufferedImage.TYPE_INT_ARGB), "png", baosA);
        byte[] pngA = baosA.toByteArray();
        java.awt.image.BufferedImage imgB = new java.awt.image.BufferedImage(2, 2, java.awt.image.BufferedImage.TYPE_INT_ARGB);
        imgB.setRGB(0, 0, 0xFFFF0000);
        java.io.ByteArrayOutputStream baosB = new java.io.ByteArrayOutputStream();
        javax.imageio.ImageIO.write(imgB, "png", baosB);
        byte[] pngB = baosB.toByteArray();

        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            // PlaywrightService methods with mocked SHAFT.GUI.Playwright in session
            SHAFT.GUI.Playwright pwDriver = org.mockito.Mockito.mock(SHAFT.GUI.Playwright.class);
            com.microsoft.playwright.Page page = org.mockito.Mockito.mock(com.microsoft.playwright.Page.class);
            com.microsoft.playwright.Keyboard keyboard = org.mockito.Mockito.mock(com.microsoft.playwright.Keyboard.class);
            com.microsoft.playwright.Locator locator = org.mockito.Mockito.mock(com.microsoft.playwright.Locator.class);
            com.shaft.gui.playwright.element.ElementActions pwElem = org.mockito.Mockito.mock(com.shaft.gui.playwright.element.ElementActions.class);
            com.shaft.gui.playwright.browser.BrowserActions pwBr = org.mockito.Mockito.mock(com.shaft.gui.playwright.browser.BrowserActions.class);
            com.shaft.gui.playwright.browser.StorageActions pwStorage = org.mockito.Mockito.mock(com.shaft.gui.playwright.browser.StorageActions.class);
            com.shaft.gui.driver.StorageStateActionsContract pwState = org.mockito.Mockito.mock(com.shaft.gui.driver.StorageStateActionsContract.class);

            org.mockito.Mockito.when(pwDriver.getDriver()).thenReturn(page);
            org.mockito.Mockito.when(pwDriver.element()).thenReturn(pwElem);
            org.mockito.Mockito.when(pwDriver.browser()).thenReturn(pwBr);
            org.mockito.Mockito.when(page.keyboard()).thenReturn(keyboard);
            org.mockito.Mockito.when(page.locator(org.mockito.ArgumentMatchers.anyString())).thenReturn(locator);
            org.mockito.Mockito.when(locator.first()).thenReturn(locator);
            org.mockito.Mockito.when(locator.isChecked()).thenReturn(true);
            org.mockito.Mockito.when(locator.innerText()).thenReturn("Saved");
            org.mockito.Mockito.when(locator.getAttribute("href")).thenReturn("/next");
            org.mockito.Mockito.when(locator.evaluate(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.any())).thenReturn("ok");
            org.mockito.Mockito.when(locator.screenshot()).thenReturn(pngA);
            org.mockito.Mockito.when(page.screenshot(org.mockito.ArgumentMatchers.any(com.microsoft.playwright.Page.ScreenshotOptions.class))).thenReturn(pngA);
            org.mockito.Mockito.when(pwBr.getCurrentURL()).thenReturn("https://example.test/app");
            // full-source-justified: unit-test stub supplying synthetic DOM fixture to element_inspect
            org.mockito.Mockito.when(pwBr.getPageSource()).thenReturn("<button id='go'>Save</button>");
            org.mockito.Mockito.when(pwBr.storage()).thenReturn(pwStorage);
            org.mockito.Mockito.when(pwStorage.state()).thenReturn(pwState);
            org.mockito.Mockito.when(pwElem.getTableRowsData(org.mockito.ArgumentMatchers.any(org.openqa.selenium.By.class))).thenReturn(List.of(Map.of("k", "v")));

            PlaywrightService pwService = new PlaywrightService();
            McpSessionRegistry.runInScope("pw-direct-cov", false, () -> {
                McpSessionContext ctx = McpSessionRegistry.currentSession();
                ctx.setPlaywrightDriver(pwDriver);
                ctx.setActiveEngine(ActiveEngine.PLAYWRIGHT);
                assertTrue(pwService.isSelected(locatorStrategy.ID, "chk"));
                pwService.select(locatorStrategy.ID, "sel", "A");
                assertEquals("Saved", pwService.readText(locatorStrategy.ID, "go"));
                assertEquals("/next", pwService.readAttribute(locatorStrategy.ID, "go", "href"));
                assertEquals("ok", pwService.readCssValue(locatorStrategy.ID, "go", "color"));
                assertEquals("ok", pwService.readDomProperty(locatorStrategy.ID, "go", "value"));
                pwService.scrollIntoView(locatorStrategy.ID, "go");
                pwService.rightClick(locatorStrategy.ID, "go");
                pwService.pressKeys(locatorStrategy.ID, "go", "Enter");
                pwService.pressKeys(null, null, "Tab");
                pwService.switchFrame("iframe", locatorStrategy.ID, "f1");
                pwService.switchFrame("parent", null, null);
                pwService.switchFrame("default", null, null);
                assertEquals(1, pwService.tableRows(locatorStrategy.ID, "tbl").size());
                assertEquals(pngA.length, pwService.elementScreenshot(locatorStrategy.ID, "go").length);
                assertTrue(pwService.waitUntil(locatorStrategy.ID, "go", "visible", 2));
                assertTrue(pwService.waitUntil(locatorStrategy.ID, "go", "hidden", 2));
                assertTrue(pwService.waitUntil(locatorStrategy.ID, "go", "present", 2));
                assertTrue(pwService.waitUntil(locatorStrategy.ID, "go", "detached", 2));
                assertEquals("drag_and_drop_by_offset", pwService.dragAndDropByOffset(locatorStrategy.ID, "go", 5, 10).action());
                assertEquals(pngA.length, pwService.captureFullPagePng().length);
                assertTrue(pwService.pageSourceForInspection().contains("Save"));

                ElementService els = new ElementService(pwService, org.mockito.Mockito.mock(MobileService.class));
                assertTrue(Boolean.TRUE.equals(els.waitUntil(locatorStrategy.ID, "go", "visible", 2).get("satisfied")));
                Map<String, Object> insp = els.inspectElements(true, false, "pw-direct-cov");
                assertTrue((int) insp.get("refCount") >= 1);
                assertFalse(String.valueOf(insp.get("overlayPath")).isBlank());
                assertTrue(Boolean.TRUE.equals(els.inspectElements(false, true, "pw-direct-cov").get("unchanged")));
                return null;
            });

            // ElementService visual mismatch + WEB rightClick / pressKeys / screenshot + EngineService switchDisplayMode
            java.nio.file.Files.write(tempDir.resolve("refB.png"), pngB);
            ElementService pwProxyEl = new ElementService(
                    new PlaywrightService() {
                        @Override byte[] elementScreenshot(locatorStrategy s, String v) { return pngA; }
                    },
                    org.mockito.Mockito.mock(MobileService.class));
            McpEngineSessionState.setActiveEngine(ActiveEngine.PLAYWRIGHT);
            assertFalse(Boolean.TRUE.equals(pwProxyEl.visualAssertElement(locatorStrategy.ID, "go", "refB.png", 0.99).get("passed")));

            // WEB rightClick, pressKeys, captureElementScreenshot, inspectElements(WEB & MOBILE_NATIVE)
            SHAFT.GUI.WebDriver webMock = org.mockito.Mockito.mock(SHAFT.GUI.WebDriver.class);
            org.openqa.selenium.WebDriver rawWeb = org.mockito.Mockito.mock(org.openqa.selenium.WebDriver.class,
                    org.mockito.Mockito.withSettings().extraInterfaces(
                            org.openqa.selenium.interactions.Interactive.class,
                            org.openqa.selenium.TakesScreenshot.class));
            org.openqa.selenium.WebElement webEl = org.mockito.Mockito.mock(org.openqa.selenium.WebElement.class,
                    org.mockito.Mockito.withSettings().extraInterfaces(org.openqa.selenium.TakesScreenshot.class));
            com.shaft.gui.browser.BrowserActions webBr = org.mockito.Mockito.mock(com.shaft.gui.browser.BrowserActions.class);
            com.shaft.gui.element.internal.Actions webElemAct = org.mockito.Mockito.mock(com.shaft.gui.element.internal.Actions.class);
            org.mockito.Mockito.when(webMock.getDriver()).thenReturn(rawWeb);
            org.mockito.Mockito.when(webMock.browser()).thenReturn(webBr);
            org.mockito.Mockito.when(webBr.getCurrentURL()).thenReturn("https://example.test/web");
            org.mockito.Mockito.when(webMock.element()).thenReturn(webElemAct);
            org.mockito.Mockito.when(rawWeb.findElement(org.mockito.ArgumentMatchers.any())).thenReturn(webEl);
            org.mockito.Mockito.when(webEl.getScreenshotAs(org.openqa.selenium.OutputType.BYTES)).thenReturn(pngA);
            org.mockito.Mockito.when(((org.openqa.selenium.TakesScreenshot) rawWeb).getScreenshotAs(org.openqa.selenium.OutputType.BYTES)).thenReturn(pngA);
            // full-source-justified: unit-test stub supplying synthetic DOM fixture to element_inspect
            org.mockito.Mockito.when(webBr.getPageSource()).thenReturn("<a id='l'>Home</a>");
            org.mockito.Mockito.when(webBr.getCurrentURL()).thenReturn("https://example.test/web");

            ElementService webElService = new ElementService(pwService, org.mockito.Mockito.mock(MobileService.class));
            try (org.mockito.MockedStatic<McpEngineSessionState> mocked = org.mockito.Mockito.mockStatic(McpEngineSessionState.class, org.mockito.Mockito.CALLS_REAL_METHODS)) {
                mocked.when(McpEngineSessionState::getDriver).thenReturn(webMock);
                McpEngineSessionState.setActiveEngine(ActiveEngine.WEB);
                assertEquals("WEB", webElService.rightClick(locatorStrategy.ID, "go").activeEngine());
                assertEquals("WEB", webElService.pressKeys(locatorStrategy.ID, "go", "ENTER").activeEngine());
                assertEquals("WEB", webElService.pressKeys(null, null, "xyz").activeEngine());
                assertEquals(pngA.length, webElService.captureElementScreenshot(locatorStrategy.ID, "go", null).get("bytes"));
                assertTrue((int) webElService.inspectElements(true, false, null).get("refCount") >= 1);

                McpEngineSessionState.setActiveEngine(ActiveEngine.MOBILE_NATIVE);
                // full-source-justified: unit-test stub supplying synthetic XML fixture to element_inspect
                org.mockito.Mockito.when(webBr.getPageSource()).thenReturn("<android.widget.Button resource-id='ok' text='OK'/>");
                assertTrue((int) webElService.inspectElements(false, false, null).get("refCount") >= 1);
            }

            // McpSessionContext lifecycle setters + close() cleanup + switchDisplayMode PLAYWRIGHT branch
            PlaywrightService pwInitMock = org.mockito.Mockito.mock(PlaywrightService.class);
            MobileService mobileInitStub = org.mockito.Mockito.mock(MobileService.class);
            org.mockito.Mockito.when(mobileInitStub.initializeNative(
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString(),
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString(),
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString(),
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString(),
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString()))
                    .thenAnswer(inv -> {
                        McpEngineSessionState.setActiveEngine(ActiveEngine.MOBILE_NATIVE);
                        return null;
                    });
            EngineService eng = new EngineService(pwInitMock, mobileInitStub);
            eng.initializeDriver(null, ActiveEngine.MOBILE_NATIVE, null, Boolean.TRUE, null, null, null, null, null, null, null);
            assertEquals(ActiveEngine.MOBILE_NATIVE, McpEngineSessionState.activeEngine());
            eng.initializeDriver(BrowserType.CHROME, ActiveEngine.PLAYWRIGHT, null, Boolean.FALSE, null, null, null, null, null, null, null);
            McpSessionRegistry.runInScope("pw-switch", false, () -> {
                McpSessionContext c = McpSessionRegistry.currentSession();
                c.setPlaywrightDriver(pwDriver);
                c.setActiveEngine(ActiveEngine.PLAYWRIGHT);
                c.setBrowserType(BrowserType.FIREFOX);
                c.setViewport("1024x768");
                c.setColorScheme("dark");
                c.setLocale("en-US");
                c.setTimezoneId("UTC");
                c.setBidiEnabled(true);
                c.setRecordVideo(true);
                c.putApiHeaders(Map.of("Accept", "application/json"));
                c.putApiCookies(Map.of("sid", "abc"));
                assertEquals("dark", c.colorScheme());
                assertTrue(eng.switchDisplayMode(ExecutionMode.HEADED, "pw-switch").get("preservedUrl").equals("https://example.test/app"));
                c.setIdleTtl(java.time.Duration.ofMillis(1));
                assertFalse(c.isExpired(java.time.Instant.now().minusSeconds(10)));
                assertTrue(c.isExpired(java.time.Instant.now().plusSeconds(10)));
                Process proc = org.mockito.Mockito.mock(Process.class);
                org.mockito.Mockito.when(proc.isAlive()).thenReturn(true);
                c.setXvfb(":123", proc);
                c.setWebDriver(webMock);
                return null;
            });
            assertTrue(McpSessionRegistry.closeSession("pw-switch"));
            assertTrue(McpSessionRegistry.closeSession("pw-direct-cov"));
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    @Test
    void terminalDbDesktopRefsAndSessionTeardownBranches(@TempDir Path tempDir) throws Exception {
        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            SHAFT.GUI.WebDriver webMock = org.mockito.Mockito.mock(SHAFT.GUI.WebDriver.class);
            com.shaft.gui.browser.BrowserActions webBr = org.mockito.Mockito.mock(com.shaft.gui.browser.BrowserActions.class);
            org.mockito.Mockito.when(webMock.browser()).thenReturn(webBr);
            org.mockito.Mockito.when(webBr.getCurrentURL()).thenReturn("https://example.test/web");
            PlaywrightService pwInitMock = org.mockito.Mockito.mock(PlaywrightService.class);
            EngineService eng = new EngineService(pwInitMock);
            McpProcessRunner failRunner = new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(1, "", "err-line-1\nerr-line-2", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new IllegalStateException("spawn blocked");
                }
            };
            McpWorkspacePolicy wp = McpWorkspacePolicy.of(tempDir);
            DesktopMcpService deskFail = new DesktopMcpService(wp, failRunner);

            // Terminal docker target & missing file error branches
            TerminalFileMcpService cli = new TerminalFileMcpService(McpWorkspacePolicy.of(tempDir), new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(0, String.join(" ", cmd), "", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new UnsupportedOperationException();
                }
            });
            assertTrue(String.valueOf(cli.terminalExec("whoami", ".", "docker", "mybox", 5).get("stdout")).contains("docker exec mybox"));
            cli.fileWrite("notes/sample.txt", "ok", false);
            assertThrows(IllegalArgumentException.class, () -> cli.fileAssert("notes/sample.txt", "bogus", ""));
            assertFalse(Boolean.TRUE.equals(cli.fileAssert("absent.txt", "contains", "x").get("passed")));
            assertThrows(IllegalArgumentException.class, () -> cli.terminalExec(" ", ".", "local", null, 5));

            // DatabaseMcpService parseDialect aliases + temporary jdbcUrl error/success branches
            DatabaseMcpService db = new DatabaseMcpService();
            assertEquals("jdbc:postgresql://localhost:5432/test", DatabaseMcpService.buildJdbcUrl(DatabaseType.POSTGRES_SQL, "", "", ""));
            assertThrows(IllegalStateException.class, () -> db.query("SELECT 1", null, "missing", null, null, null, 5, null, true));
            assertThrows(IllegalStateException.class, () -> db.executeWrite("UPDATE t SET x=1", true, null, true, "missing", null));
            assertThrows(IllegalStateException.class, () -> db.connect("postgresql", null, "127.0.0.1", "1", "d", "u", "p", "bad", true, "db-err"));
            assertThrows(IllegalStateException.class, () -> db.connect("mysql", null, "127.0.0.1", "1", "d", "u", "p", "bad", true, "db-err"));
            assertThrows(IllegalStateException.class, () -> db.connect("mssql", null, "127.0.0.1", "1", "d", "u", "p", "bad", true, "db-err"));
            assertThrows(IllegalStateException.class, () -> db.connect("db2", null, "127.0.0.1", "1", "d", "u", "p", "bad", true, "db-err"));

            // Desktop OCR / screenshot / Xvfb fail-graceful & SSH option-guard branches
            assertFalse(Boolean.TRUE.equals(deskFail.ocrRead(null, "eng").get("successful")));
            assertFalse(Boolean.TRUE.equals(deskFail.ocrRead("notes/sample.txt", "eng").get("successful")));
            assertFalse(Boolean.TRUE.equals(deskFail.screenshot("shots/d.png", null).get("captured")));
            assertThrows(IllegalArgumentException.class, () -> deskFail.sendHotkey(" ", null));
            assertTrue(String.valueOf(cli.fileAssert("absent.txt", "not_exists", null).get("passed")).equals("true"));
            assertTrue(Boolean.TRUE.equals(cli.fileAssert("notes/sample.txt", "matches_regex", "o.").get("passed")));
            assertTrue(String.valueOf(cli.terminalExec("id", ".", "ssh", "ops@host", 5).get("stdout")).contains("ssh -o BatchMode=yes -- ops@host"));

            // McpElementRefResolver lookup & missing-ref fallback + capture/inspect branches
            McpSessionRegistry.runInScope("ref-cov", false, () -> {
                McpSessionContext sc = McpSessionRegistry.currentSession();
                sc.replaceElementRefs(Map.of("@e1", new McpSessionContext.ElementRefEntry(
                        "@e1", "button", "Save", "#save", "//button[@id='save']", "CSSSELECTOR", "#save")), "h1", "@e1 button \"Save\"");
                assertEquals("//button[@id='save']", McpElementRefResolver.resolve(null, "@e1").value());
                assertThrows(IllegalArgumentException.class, () -> McpElementRefResolver.resolve(null, "@e99"));
                assertThrows(IllegalArgumentException.class, () -> McpElementRefResolver.resolve(null, "#fallback"));
                assertEquals("CSSSELECTOR", McpElementRefResolver.resolve(locatorStrategy.CSSSELECTOR, "#fallback").strategy().name());
                return null;
            });
            assertTrue(McpSessionRegistry.closeSession("ref-cov"));

            // EngineService switchDisplayMode & quitDriver WEB branch
            var webStorage = org.mockito.Mockito.mock(com.shaft.gui.browser.StorageActions.class);
            var webState = org.mockito.Mockito.mock(com.shaft.gui.driver.StorageStateActionsContract.class);
            org.mockito.Mockito.when(webBr.storage()).thenReturn(webStorage);
            org.mockito.Mockito.when(webStorage.state()).thenReturn(webState);
            McpSessionRegistry.runInScope("web-quit-cov", false, () -> {
                McpSessionRegistry.currentSession().setWebDriver(webMock);
                McpSessionRegistry.currentSession().setActiveEngine(ActiveEngine.WEB);
                return null;
            });
            eng.quitDriver();
            assertTrue(McpSessionRegistry.closeSession("web-quit-cov"));

            // Opposite branches & null-tolerant teardown for McpSessionContext, DB, API, MobileHelper, Desktop
            McpSessionRegistry.runInScope("ctx-teardown-cov", false, () -> {
                McpSessionContext ctx = McpSessionRegistry.currentSession();
                ctx.setIdleTtl(null);
                ctx.setIdleTtl(java.time.Duration.ZERO);
                ctx.setActiveEngine(null);
                ctx.setExecutionMode(null);
                ctx.setViewport(null);
                ctx.setColorScheme(null);
                ctx.setLocale(null);
                ctx.setTimezoneId(null);
                ctx.setApiClient(null, null);
                ctx.putApiHeaders(null);
                ctx.putApiCookies(null);
                ctx.saveProperties(null);
                assertTrue(ctx.elementRef(null) == null);
                var wdThrow = org.mockito.Mockito.mock(SHAFT.GUI.WebDriver.class);
                org.mockito.Mockito.doThrow(new RuntimeException("boom")).when(wdThrow).quit();
                var pwThrow = org.mockito.Mockito.mock(SHAFT.GUI.Playwright.class);
                org.mockito.Mockito.doThrow(new RuntimeException("boom")).when(pwThrow).quit();
                var detThrow = org.mockito.Mockito.mock(com.shaft.gui.driver.PlaywrightSessionFacade.SessionHandle.class);
                org.mockito.Mockito.doThrow(new RuntimeException("boom")).when(detThrow).close();
                ctx.setWebDriver(wdThrow);
                ctx.setPlaywrightDriver(pwThrow);
                ctx.setDetachedPlaywrightSession(detThrow);
                var c1 = org.mockito.Mockito.mock(java.sql.Connection.class);
                var c2 = org.mockito.Mockito.mock(java.sql.Connection.class);
                try {
                    org.mockito.Mockito.when(c1.isClosed()).thenReturn(false);
                    org.mockito.Mockito.doThrow(new java.sql.SQLException("close err")).when(c2).isClosed();
                } catch (java.sql.SQLException ignored) {}
                ctx.putDbConnection("d", new McpSessionContext.JdbcConnectionHandle("d", "u", "", true, c1));
                ctx.putDbConnection("d", new McpSessionContext.JdbcConnectionHandle("d", "u", "", true, c2));
                assertEquals(1, ctx.dbConnectionIds().size());
                return null;
            });
            assertTrue(McpSessionRegistry.closeSession("ctx-teardown-cov"));

            // Mobile helper non-Mac, error AVDs, and failed Android start
            McpProcessRunner failRunner2 = new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(1, "", "err-line-1\nerr-line-2", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new IllegalStateException("spawn blocked");
                }
            };
            String prevOs2 = System.getProperty("os.name");
            try {
                System.setProperty("os.name", "Mac OS X");
                McpMobileLifecycleHelper failHelper = new McpMobileLifecycleHelper(failRunner2, tempDir);
                assertFalse(((List<?>) failHelper.listEmulators().get("diagnostics")).isEmpty());
                assertEquals(false, failHelper.startEmulator("Android", "Pixel_8", false).get("started"));
                assertEquals("install", failHelper.installApp("iOS", "", "/tmp/App.app").get("action"));
            } finally {
                System.setProperty("os.name", prevOs2);
            }

            // Desktop null/empty & missing args branches
            assertThrows(IllegalArgumentException.class, () -> deskFail.typeText(null, null));
            assertThrows(IllegalArgumentException.class, () -> deskFail.clickDesktop(null, null, null, null));
            assertFalse(deskFail.listWindows(null).isEmpty());
            deskFail.startSession(null, "custom_backend", null, "desk-null");
            assertEquals("NONE", McpEngineSessionState.activeEngine() == ActiveEngine.DESKTOP ? "DESKTOP" : "NONE");
            McpSessionRegistry.closeSession("desk-null");

            // API file-backed schema & mismatch branches + compareJson object/array mismatches
            java.nio.file.Files.writeString(tempDir.resolve("p.json"), "{\"x\":\"bad\"}");
            java.nio.file.Files.writeString(tempDir.resolve("s.json"), "{\"type\":\"object\",\"properties\":{\"x\":{\"type\":\"integer\"}}}");
            ApiMcpService api2 = new ApiMcpService(wp);
            assertEquals(false, api2.assertSchema(null, "p.json", null, "s.json").get("valid"));
            assertThrows(IllegalArgumentException.class, () -> api2.assertSchema(null, null, "{}", null));
            assertEquals(false, api2.compareJson("{\"a\":[1,2]}", "\"not-obj\"", "strict").get("matched"));
            assertEquals(false, api2.compareJson("[1,2]", "{\"a\":1}", "contains").get("matched"));
            assertEquals(false, api2.compareJson("[1,2]", "[1,3]", "contains").get("matched"));
            assertThrows(IllegalArgumentException.class, () -> api2.grpcUnary(" ", null, null, null));
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    @Test
    void engineSwitchDisplayModeAndInspectorEdgeBranches(@TempDir Path tempDir) throws Exception {
        java.io.ByteArrayOutputStream baosA = new java.io.ByteArrayOutputStream();
        javax.imageio.ImageIO.write(new java.awt.image.BufferedImage(2, 2, java.awt.image.BufferedImage.TYPE_INT_ARGB), "png", baosA);
        byte[] pngA = baosA.toByteArray();
        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            SHAFT.GUI.WebDriver webMock = org.mockito.Mockito.mock(SHAFT.GUI.WebDriver.class);
            com.shaft.gui.browser.BrowserActions webBr = org.mockito.Mockito.mock(com.shaft.gui.browser.BrowserActions.class);
            org.mockito.Mockito.when(webMock.browser()).thenReturn(webBr);
            org.mockito.Mockito.when(webBr.getCurrentURL()).thenReturn("https://example.test/web");
            PlaywrightService pwInitMock = org.mockito.Mockito.mock(PlaywrightService.class);
            McpWorkspacePolicy wp = McpWorkspacePolicy.of(tempDir);
            DesktopMcpService deskFail = new DesktopMcpService(wp, new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(1, "", "err", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new IllegalStateException("no Xvfb");
                }
            });
            Path unusedPng = tempDir.resolve("tmp.png");
            java.nio.file.Files.write(unusedPng, pngA);
            assertTrue(java.nio.file.Files.exists(unusedPng));
            assertFalse(Boolean.TRUE.equals(deskFail.screenshot("shots/f.png", null).get("captured")));

            // High-yield full-branch coverage: EngineService.switchDisplayMode(WEB), Desktop Xvfb PNG capture, DB edge branches, Mobile filePushPull/biometric
            EngineService switchEng = new EngineService(pwInitMock) {
                @Override void initializeConfiguredDriver(String sessionName, ActiveEngine engine) {
                    McpSessionRegistry.currentSession().setWebDriver(webMock);
                    McpEngineSessionState.setActiveEngine(engine);
                }
            };
            McpSessionRegistry.runInScope("web-switch-real", false, () -> {
                McpSessionContext c = McpSessionRegistry.currentSession();
                c.setWebDriver(webMock);
                c.setActiveEngine(ActiveEngine.WEB);
                c.setViewport("800x600");
                return null;
            });
            Map<String, Object> swRes = switchEng.switchDisplayMode(ExecutionMode.HEADLESS, "web-switch-real");
            assertEquals("HEADLESS", swRes.get("executionMode"));
            assertThrows(IllegalArgumentException.class, () -> switchEng.manageSessions("unknown", null, null));
            assertTrue(McpSessionRegistry.closeSession("web-switch-real"));

            // Desktop Xvfb import screenshot + ocrRead(null) + ElementService DESKTOP inspect + visual dimension mismatch
            ElementService webElService = new ElementService(new PlaywrightService(), org.mockito.Mockito.mock(MobileService.class));
            ElementService pwProxyEl = new ElementService(
                    new PlaywrightService() {
                        @Override byte[] elementScreenshot(locatorStrategy s, String v) { return pngA; }
                    },
                    org.mockito.Mockito.mock(MobileService.class));
            DesktopMcpService xvfbDesktop2 = new DesktopMcpService(wp, new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    if (!cmd.isEmpty() && "import".equals(cmd.get(0))) {
                        try { java.nio.file.Files.write(Path.of(cmd.get(3)), pngA); } catch (Exception ignored) {}
                    }
                    return new ProcessResult(0, "extracted text", "", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    return org.mockito.Mockito.mock(Process.class);
                }
            });
            McpSessionRegistry.runInScope("desk-png", false, () -> {
                McpSessionContext dc = McpSessionRegistry.currentSession();
                dc.setXvfb(":188", null);
                dc.setActiveEngine(ActiveEngine.DESKTOP);
                assertTrue(Boolean.TRUE.equals(xvfbDesktop2.screenshot("shots/d.png", "desk-png").get("captured")));
                assertTrue(Boolean.TRUE.equals(xvfbDesktop2.ocrRead(null, null).get("successful")));
                assertEquals("DESKTOP", webElService.inspectElements(false, false, "desk-png").get("surface"));
                return null;
            });
            assertTrue(McpSessionRegistry.closeSession("desk-png"));

            java.awt.image.BufferedImage img3 = new java.awt.image.BufferedImage(3, 3, java.awt.image.BufferedImage.TYPE_INT_ARGB);
            java.io.ByteArrayOutputStream baos3 = new java.io.ByteArrayOutputStream();
            javax.imageio.ImageIO.write(img3, "png", baos3);
            java.nio.file.Files.write(tempDir.resolve("ref3.png"), baos3.toByteArray());
            java.nio.file.Files.write(tempDir.resolve("badimg.png"), new byte[]{1, 2, 3});
            McpEngineSessionState.setActiveEngine(ActiveEngine.PLAYWRIGHT);
            assertFalse(Boolean.TRUE.equals(pwProxyEl.visualAssertElement(locatorStrategy.ID, "go", "ref3.png", 0.99).get("passed")));
            assertFalse(Boolean.TRUE.equals(pwProxyEl.visualAssertElement(locatorStrategy.ID, "go", "badimg.png", 0.99).get("passed")));
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    @Test
    void mobileLifecycleDatabaseRollbackAndApiSocketBranches(@TempDir Path tempDir) throws Exception {
        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            McpWorkspacePolicy wp = McpWorkspacePolicy.of(tempDir);
            // McpMobileLifecycleHelper remaining push/pull/biometric/logStream/exception branches
            McpMobileLifecycleHelper throwHelper = new McpMobileLifecycleHelper(new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    throw new IllegalStateException("runner err");
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new IllegalStateException("spawn err");
                }
            }, tempDir);
            assertFalse((Boolean) throwHelper.filePushPull("Android", null, "push", "a", "b").get("successful"));
            assertFalse((Boolean) throwHelper.filePushPull("Android", "d1", "pull", "a", "b").get("successful"));
            assertFalse((Boolean) throwHelper.filePushPull("iOS", "", "push", "a", "b").get("successful"));
            assertFalse((Boolean) throwHelper.filePushPull("iOS", "", "pull", "a", "b").get("successful"));
            assertFalse((Boolean) throwHelper.biometricMatch("iOS", "", false, "").get("successful"));
            assertFalse((Boolean) throwHelper.logStream("iOS", "", 0).get("successful"));
            assertFalse((Boolean) throwHelper.uninstallApp("iOS", "", "com.a").get("successful"));
            assertFalse((Boolean) throwHelper.resetApp("iOS", "", "com.a").get("successful"));
            assertFalse((Boolean) throwHelper.setPermissions("Android", "", "com.a", "perm", false).get("successful"));

            // DatabaseMcpService SQL error rollback, 0-row assertQuery, block comment + closed connection
            java.sql.Connection dbConn2 = org.mockito.Mockito.mock(java.sql.Connection.class);
            java.sql.PreparedStatement dbStmt2 = org.mockito.Mockito.mock(java.sql.PreparedStatement.class);
            java.sql.ResultSet emptyRs = org.mockito.Mockito.mock(java.sql.ResultSet.class);
            java.sql.ResultSetMetaData meta2 = org.mockito.Mockito.mock(java.sql.ResultSetMetaData.class);
            org.mockito.Mockito.when(dbConn2.getMetaData()).thenThrow(new java.sql.SQLException("no meta"));
            org.mockito.Mockito.when(dbConn2.prepareStatement(org.mockito.ArgumentMatchers.anyString())).thenReturn(dbStmt2);
            org.mockito.Mockito.when(dbStmt2.executeQuery()).thenReturn(emptyRs);
            org.mockito.Mockito.when(dbStmt2.executeUpdate()).thenThrow(new java.sql.SQLException("constraint"));
            org.mockito.Mockito.when(emptyRs.getMetaData()).thenReturn(meta2);
            org.mockito.Mockito.when(meta2.getColumnCount()).thenReturn(0);
            stubResultSetNext(emptyRs, false);
            java.sql.Driver errDbDriver = new java.sql.Driver() {
                @Override public java.sql.Connection connect(String u, java.util.Properties p) { return u != null && u.startsWith("jdbc:shafterrcov:") ? dbConn2 : null; }
                @Override public boolean acceptsURL(String u) { return u != null && u.startsWith("jdbc:shafterrcov:"); }
                @Override public java.sql.DriverPropertyInfo[] getPropertyInfo(String u, java.util.Properties p) { return new java.sql.DriverPropertyInfo[0]; }
                @Override public int getMajorVersion() { return 1; }
                @Override public int getMinorVersion() { return 0; }
                @Override public boolean jdbcCompliant() { return false; }
                @Override public java.util.logging.Logger getParentLogger() { return java.util.logging.Logger.getGlobal(); }
            };
            java.sql.DriverManager.registerDriver(errDbDriver);
            try {
                DatabaseMcpService db2 = new DatabaseMcpService();
                assertEquals("unknown", db2.connect("MYSQL", "jdbc:shafterrcov:d", null, null, null, null, null, null, true, "db-e2").get("product"));
                assertEquals(false, db2.assertQuery("SELECT /* c */ 'x' FROM t", null, null, "v", null, null, null, "db-e2", false).get("passed"));
                assertThrows(IllegalStateException.class, () -> db2.executeWrite("INSERT INTO t VALUES (1)", true, null, false, null, "db-e2"));
                org.mockito.Mockito.verify(dbConn2).rollback();
                assertEquals(0, db2.query("SELECT 1", null, "c2", "jdbc:shafterrcov:d", "sa", null, null, "db-e3", true).get("rowCount"));
            } finally {
                java.sql.DriverManager.deregisterDriver(errDbDriver);
                McpSessionRegistry.closeSession("db-e2");
                McpSessionRegistry.closeSession("db-e3");
            }

            // Final branch/partial sweep: ApiMcpService optionals & raw socket + McpElementInspector HTML/iOS + TerminalFileMcpService optionals
            var srv2 = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
            srv2.createContext("/ok", ex -> {
                byte[] b = "{\"v\":1}".getBytes();
                ex.getResponseHeaders().add("Content-Type", "application/json");
                ex.sendResponseHeaders(200, b.length);
                try (var os = ex.getResponseBody()) { os.write(b); }
            });
            srv2.createContext("/sse", ex -> {
                byte[] b = "data: ping\n\n".getBytes();
                ex.getResponseHeaders().add("Content-Type", "text/event-stream");
                ex.sendResponseHeaders(200, b.length);
                try (var os = ex.getResponseBody()) { os.write(b); }
            });
            srv2.start();
            String u2 = "http://127.0.0.1:" + srv2.getAddress().getPort();
            try (java.net.ServerSocket tcpSock = new java.net.ServerSocket(0)) {
                ApiMcpService apiB = new ApiMcpService(wp);
                McpSessionRegistry.runInScope("api-b-cov", false, () -> {
                    McpSessionRegistry.currentSession().putApiHeaders(Map.of("X-Def", "1"));
                    McpSessionRegistry.currentSession().putApiCookies(Map.of("c", "v"));
                    assertEquals(200, apiB.request(u2, "/ok", null, null, null, null, false, "api-b-cov", false).get("statusCode"));
                    assertEquals(200, apiB.request(u2, "/ok", "POST", "", "{\"x\":1}", "", false, "api-b-cov", false).get("statusCode"));
                    assertEquals(200, apiB.graphql(u2, "/ok", "{ a }", "", "", "", "api-b-cov", false).get("statusCode"));
                    assertEquals(1, apiB.sseSample(u2, "/sse", "POST", null, "", "{}").get("eventCount"));
                    assertEquals(true, apiB.grpcUnary("127.0.0.1:" + tcpSock.getLocalPort(), null, null, null).get("channelReachable"));
                    return null;
                });
                McpSessionRegistry.closeSession("api-b-cov");
                assertThrows(IllegalArgumentException.class, () -> apiB.grpcUnary(":::bad", null, null, null));
                assertEquals(false, apiB.compareJson("{\"a\":1}", "{}", "strict").get("matched"));
                assertEquals(false, apiB.compareJson("{\"a\":1}", "{\"a\":1,\"b\":2}", "strict").get("matched"));
                assertEquals(true, apiB.compareJson("1", "1", null).get("matched"));
                assertThrows(IllegalArgumentException.class, () -> apiB.assertSchema(null, "missing.json", "{}", null));
            } finally {
                srv2.stop(0);
            }
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    @Test
    void inspectorTerminalDbAndCookieBridgeBranches(@TempDir Path tempDir) throws Exception {
        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            McpWorkspacePolicy wp = McpWorkspacePolicy.of(tempDir);
            SHAFT.GUI.WebDriver webMock = org.mockito.Mockito.mock(SHAFT.GUI.WebDriver.class);
            com.shaft.gui.browser.BrowserActions webBr = org.mockito.Mockito.mock(com.shaft.gui.browser.BrowserActions.class);
            org.mockito.Mockito.when(webMock.browser()).thenReturn(webBr);
            org.mockito.Mockito.when(webBr.getCurrentURL()).thenReturn("https://example.test/web");
            PlaywrightService pwInitMock = org.mockito.Mockito.mock(PlaywrightService.class);

            // McpElementInspector full HTML forms/roles + native iOS XML attributes
            // e2e-allow-css: synthetic HTML string fixture for McpElementInspector unit test
            String richHtml = "<button id='b1' data-testid='dt1'>Save</button><input name='email' placeholder='Email'/><select aria-label='Role'><option>QA</option></select><a href='/h' title='Go'>Home</a>";
            assertTrue(McpElementInspector.inspectHtmlDom(richHtml, "frameA").nodes().size() >= 3);
            assertTrue(McpElementInspector.inspectHtmlDom("", null).nodes().isEmpty());
            // full-source-justified: unit-test XML fixture exercising iOS/Android native inspector branches
            String richXml = "<XCUIElementTypeButton name='SignIn' label='Sign in' enabled='true'/><android.widget.EditText resource-id='com.app:id/e' content-desc='User' text='alice'/>";
            assertTrue(McpElementInspector.inspectNativeXml(richXml, "iOS").nodes().size() >= 2);
            assertTrue(McpElementInspector.inspectNativeXml("", "Android").nodes().isEmpty());

            // Terminal & File null/empty optional parameter branches
            TerminalFileMcpService cli = new TerminalFileMcpService(wp, new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(0, String.join(" ", cmd), "", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new UnsupportedOperationException();
                }
            });
            assertEquals(0, cli.fileWrite("sub/empty.txt", null, null).get("bytesWritten"));
            assertTrue(cli.fileWrite("sub/empty.txt", "hello world!", true).get("appended").equals(true));
            assertEquals(true, cli.fileRead("sub/empty.txt", null, 4).get("truncated"));
            assertTrue(String.valueOf(cli.fileRead("sub/empty.txt", "sha256", null).get("sha256")).length() == 64);
            assertThrows(IllegalArgumentException.class, () -> cli.fileRead("sub/no-such-file.txt", "text", null));
            assertEquals(true, cli.fileAssert("sub/empty.txt", null, null).get("passed"));
            assertTrue(cli.terminalExec("echo hi", null, null, null, null).get("target").equals("local"));
            assertThrows(IllegalArgumentException.class, () -> cli.terminalExec("id", ".", "docker", "-evil", 5));

            // Database SQL comment/quote stripping, null params, default H2 connect, disconnect null
            DatabaseMcpService dbPlain = new DatabaseMcpService();
            assertThrows(IllegalArgumentException.class, () -> dbPlain.query("  ", null, null, null, null, null, null, null, true));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.SQLITE, null, null, "jdbc:sqlite::memory:").startsWith("jdbc:sqlite:"));
            assertTrue(DatabaseMcpService.buildJdbcUrl(DatabaseType.H2, null, null, "jdbc:h2:mem:x").startsWith("jdbc:h2:"));
            assertThrows(IllegalStateException.class, () -> dbPlain.query("SELECT /* c */ 'a' \"b\" FROM t -- end", null, null, "jdbc:none:1", "", "", null, "db-n2", true));

            // Extra full-branch polish: ApiMcpService cookie bridge, Desktop OS/title branches, EngineService init options, Inspector fallback nodes
            try (org.mockito.MockedStatic<McpEngineSessionState> mockedEng = org.mockito.Mockito.mockStatic(McpEngineSessionState.class, org.mockito.Mockito.CALLS_REAL_METHODS)) {
                var bridgeCookie = new org.openqa.selenium.Cookie("session", "v1");
                org.mockito.Mockito.when(webBr.getAllCookies()).thenReturn(java.util.Set.of(bridgeCookie));
                mockedEng.when(McpEngineSessionState::getDriver).thenReturn(webMock);
                var srv3 = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
                srv3.createContext("/", ex -> {
                    byte[] b = "{\"c\":true}".getBytes();
                    ex.getResponseHeaders().add("Content-Type", "application/json");
                    ex.sendResponseHeaders(200, b.length);
                    try (var os = ex.getResponseBody()) { os.write(b); }
                });
                srv3.start();
                try {
                    ApiMcpService apiC = new ApiMcpService(wp);
                    assertEquals(200, apiC.request("http://127.0.0.1:" + srv3.getAddress().getPort(), null, "PATCH", null, null, null, true, "api-c", true).get("statusCode"));
                } finally {
                    srv3.stop(0);
                    McpSessionRegistry.closeSession("api-c");
                }
            }

            java.io.ByteArrayOutputStream pngBaos = new java.io.ByteArrayOutputStream();
            javax.imageio.ImageIO.write(new java.awt.image.BufferedImage(2, 2, java.awt.image.BufferedImage.TYPE_INT_ARGB), "png", pngBaos);
            byte[] pngBytes = pngBaos.toByteArray();
            DesktopMcpService deskFail = new DesktopMcpService(wp, new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    return new ProcessResult(1, "", "err", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    throw new IllegalStateException("no Xvfb");
                }
            });
            DesktopMcpService xvfbDesktop = new DesktopMcpService(wp, new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path cwd, Map<String, String> env, Duration t) {
                    writeImportPngIfRequested(cmd, pngBytes);
                    return new ProcessResult(0, "", "", false);
                }
                @Override public Process start(List<String> cmd, Path cwd, Map<String, String> env) {
                    return org.mockito.Mockito.mock(Process.class);
                }
            });
            McpSessionRegistry.session("desk-png").setXvfb(":188", null);
            assertTrue(Boolean.TRUE.equals(xvfbDesktop.screenshot(null, "desk-png").get("captured")));
            assertTrue(Integer.valueOf(0).equals(xvfbDesktop.inspectTree("nomatch", "desk-png").get("nodeCount")));
            McpSessionRegistry.closeSession("desk-png");
            assertFalse(Boolean.TRUE.equals(deskFail.clickDesktop(null, 5, 5, null).get("clicked")));
            String prevOs3 = System.getProperty("os.name");
            try {
                for (String os : List.of("Mac OS X", "Windows 11")) {
                    System.setProperty("os.name", os);
                    deskFail.listWindows(null);
                }
            } finally {
                System.setProperty("os.name", prevOs3);
            }
            xvfbDesktop.startSession(ExecutionMode.HEADED, " ", null, "desk-hd");
            assertTrue(McpSessionRegistry.closeSession("desk-hd"));

            EngineService initEng = new EngineService(pwInitMock) {
                @Override void initializeConfiguredDriver(String sessionName, ActiveEngine engine) {
                    McpSessionRegistry.currentSession().setWebDriver(webMock);
                    McpEngineSessionState.setActiveEngine(engine);
                }
            };
            initEng.initializeDriver(BrowserType.FIREFOX, ActiveEngine.WEB, null, Boolean.FALSE, "1440x900", "light", "fr-FR", "Europe/Paris", Boolean.FALSE, Boolean.TRUE, "eng-full");
            assertEquals("FIREFOX", McpSessionRegistry.session("eng-full").browserType().name());
            initEng.initializeDriver(null, ActiveEngine.WEB, null, null, "badx", null, null, null, null, null, "eng-full");
            assertTrue(McpSessionRegistry.closeSession("eng-full"));

            // e2e-allow-css: test HTML string for McpElementInspector fallback tags
            String extraHtml = "<textarea id='ta'>txt</textarea><div role='tab' aria-label='T'>Tab</div><button>  </button>";
            assertTrue(McpElementInspector.inspectHtmlDom(extraHtml, "").nodes().size() >= 1);
            // full-source-justified: unit-test XML fixture checking empty native attribute fallback
            String extraXml = "<node resource-id='' content-desc='' text='' name='' label='' enabled='false'/><XCUIElementTypeButton value='v' clickable='true'/>";
            assertFalse(McpElementInspector.inspectNativeXml(extraXml, "Android").nodes().isEmpty());
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    @Test
    void captureHybridToolsSearchDesktopCliAndDbDialectsCoverBranches(@TempDir Path tempDir) throws Exception {
        String prevRootProp = System.getProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
        System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, tempDir.toString());
        try {
            McpWorkspacePolicy policy = McpWorkspacePolicy.of(tempDir);
            CaptureService captureSvc = new CaptureService();
            Path uiEvents = tempDir.resolve("target/ui-events.json");
            java.nio.file.Files.createDirectories(uiEvents.getParent());
            java.nio.file.Files.writeString(uiEvents, "{\"events\":[{\"type\":\"click\",\"selector\":\"#go\"}]}");
            Map<String, Object> bundle1 = captureSvc.buildHybridBundle(
                    "target/ui-events.json",
                    "[{\"url\":\"/api/items\",\"status\":200}]",
                    "[{\"kind\":\"db\",\"rows\":1}]",
                    "target/shaft-capture/b1.json",
                    Boolean.TRUE);
            assertEquals("REPLAY_PROVEN", bundle1.get("status"));
            assertTrue(Boolean.TRUE.equals(bundle1.get("successful")));
            assertEquals(3, bundle1.get("eventCount"));

            Path uiActions = tempDir.resolve("target/ui-actions.json");
            java.nio.file.Files.writeString(uiActions, "{\"actions\":[{\"type\":\"fill\"}]}");
            Map<String, Object> bundle2 = captureSvc.buildHybridBundle(
                    "target/ui-actions.json", "", null, null, Boolean.FALSE);
            assertEquals("UNCONFIRMED", bundle2.get("status"));
            assertFalse(Boolean.TRUE.equals(bundle2.get("successful")));

            Path invalidJson = tempDir.resolve("target/bad-ui.json");
            java.nio.file.Files.writeString(invalidJson, "{not-valid-json");
            assertThrows(RuntimeException.class, () ->
                    captureSvc.buildHybridBundle("target/bad-ui.json", null, null, "target/b-err.json", false));

            // McpToolCatalogSearch full preset & surface filters
            assertTrue((Integer) McpToolCatalogSearch.search("", "all", 0).get("matchCount") >= 10);
            for (String s : List.of("web", "mobile", "api-db", "cli", "triage", "authoring", "desktop", "browser")) {
                Map<String, Object> res = McpToolCatalogSearch.search("browser", s, 1);
                assertTrue(res.containsKey("matches"));
            }
            assertTrue((Integer) McpToolCatalogSearch.search("bundle", "", 5).get("matchCount") >= 1);

            // DesktopMcpService keyboard/ref/xvfb/missing-arg branches
            McpProcessRunner fakeOkRunner = new McpProcessRunner() {
                @Override public ProcessResult run(List<String> cmd, Path wd, Map<String, String> env, Duration t) {
                    return new ProcessResult(0, "win-id\n", "", false);
                }
                @Override public Process start(List<String> cmd, Path wd, Map<String, String> env) {
                    return new Process() {
                        @Override public java.io.OutputStream getOutputStream() { return java.io.OutputStream.nullOutputStream(); }
                        @Override public java.io.InputStream getInputStream() { return java.io.InputStream.nullInputStream(); }
                        @Override public java.io.InputStream getErrorStream() { return java.io.InputStream.nullInputStream(); }
                        @Override public int waitFor() { return 0; }
                        @Override public int exitValue() { return 0; }
                        @Override public void destroy() {}
                    };
                }
            };
            DesktopMcpService deskOk = new DesktopMcpService(policy, fakeOkRunner);
            Map<String, Object> deskSess = deskOk.startSession(ExecutionMode.HEADLESS, "", null, "desk-cov");
            assertTrue(deskSess.containsKey("backend"));
            McpSessionRegistry.session("desk-cov").replaceElementRefs(Map.of(
                    "@e1", new McpSessionContext.ElementRefEntry("@e1", "button", "Save", "#save", "//button", "id", "save")), "h", "@e1");
            assertEquals("a11y-ref", deskOk.clickDesktop("@e1", null, null, "desk-cov").get("mode"));
            assertThrows(IllegalArgumentException.class, () -> deskOk.clickDesktop(null, null, null, "desk-cov"));
            assertThrows(IllegalArgumentException.class, () -> deskOk.typeText(null, "desk-cov"));
            assertThrows(IllegalArgumentException.class, () -> deskOk.sendHotkey(" ", "desk-cov"));
            String prevOs = System.getProperty("os.name");
            try {
                for (String os : List.of("Linux", "Mac OS X", "Windows 11")) {
                    System.setProperty("os.name", os);
                    assertTrue(Boolean.TRUE.equals(deskOk.sendHotkey("CTRL+C", "desk-cov").get("dispatched")));
                }
            } finally {
                System.setProperty("os.name", prevOs);
            }
            assertFalse(Boolean.TRUE.equals(deskOk.visualClick("target/ui-events.json").get("clicked")));
            assertTrue(McpSessionRegistry.closeSession("desk-cov"));

            // TerminalFileMcpService truncation, append, PDF & workingDir branches
            TerminalFileMcpService cliSvc = new TerminalFileMcpService(policy, fakeOkRunner);
            java.nio.file.Files.createDirectories(tempDir.resolve("sub"));
            Map<String, Object> termWd = cliSvc.terminalExec("echo ok", "sub", "local", null, 5);
            assertEquals(0, termWd.get("exitCode"));
            cliSvc.fileWrite("sub/note.txt", "alpha-", Boolean.FALSE);
            Map<String, Object> appRes = cliSvc.fileWrite("sub/note.txt", "betagammapart", Boolean.TRUE);
            assertTrue(Boolean.TRUE.equals(appRes.get("appended")));
            Map<String, Object> truncRead = cliSvc.fileRead("sub/note.txt", "text", 5);
            assertTrue(Boolean.TRUE.equals(truncRead.get("truncated")));
            assertThrows(Throwable.class, () -> cliSvc.fileRead("sub/note.txt", "pdf", 5));

            // DatabaseMcpService dialect & error branches
            DatabaseMcpService dbSvc = new DatabaseMcpService();
            for (String d : List.of("", "postgres", "mysql", "mssql", "db2", "sqlite")) {
                assertThrows(IllegalStateException.class, () ->
                        dbSvc.connect(d, null, "127.0.0.1", null, "db", null, null, null, null, null));
            }
            assertThrows(IllegalStateException.class, () -> dbSvc.inspectSchema("tbl%", null, null));
        } finally {
            if (prevRootProp == null) {
                System.clearProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY);
            } else {
                System.setProperty(McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY, prevRootProp);
            }
        }
    }

    private static void writeImportPngIfRequested(List<String> cmd, byte[] pngBytes) {
        if (!cmd.isEmpty() && "import".equals(cmd.get(0))) {
            try {
                java.nio.file.Files.write(Path.of(cmd.get(cmd.size() - 1)), pngBytes);
            } catch (Exception ignored) {
            }
        }
    }

    @SuppressWarnings("PMD.CheckResultSet")
    private static void stubResultSetNext(java.sql.ResultSet rs, Boolean first, Boolean... rest) throws java.sql.SQLException {
        org.mockito.Mockito.when(rs.next()).thenReturn(first, rest);
    }

    @Test
    void apiRequestCollectsAllAssertionErrorsAndStillEmitsJavaSnippet(@TempDir Path tempDir) throws Exception {
        com.sun.net.httpserver.HttpServer srv = com.sun.net.httpserver.HttpServer.create(
                new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        srv.createContext("/err", ex -> {
            byte[] b = "{\"id\":99}".getBytes(StandardCharsets.UTF_8);
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(500, b.length);
            ex.getResponseBody().write(b);
            ex.close();
        });
        srv.start();
        try {
            ApiMcpService api = new ApiMcpService(McpWorkspacePolicy.of(tempDir));
            Map<String, Object> r = api.request("http://127.0.0.1:" + srv.getAddress().getPort(),
                    "/err", "GET", null, null, null, false, null, true, 200, "$.id=1", true);
            assertEquals("FAIL", r.get("status"));
            assertEquals(2, ((List<?>) r.get("assertionErrors")).size());
            assertTrue(String.valueOf(r.get("javaSnippet")).contains(".setTargetStatusCode(200)"));
        } finally {
            srv.stop(0);
        }
    }
}
