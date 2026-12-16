package com.shaft.dashboard.config;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.server.DashboardServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class WorkspaceRegistryTest {

    @Test
    void validatesCanonicalPathsEnforces0600AndRejectsNonBuildDirsUnlessConfirmed(@TempDir Path temp)
            throws Exception {
        Path regFile = temp.resolve("config/workspaces.json");
        WorkspaceRegistry registry = new WorkspaceRegistry(regFile);

        Path repoA = Files.createDirectories(temp.resolve("repo-a"));
        Files.writeString(repoA.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        Path emptyDir = Files.createDirectories(temp.resolve("plain-dir"));
        assertThrows(IllegalArgumentException.class, () -> registry.register(emptyDir, "Empty", false));
        assertThrows(IllegalArgumentException.class,
                () -> registry.register(temp.resolve("does-not-exist"), "Missing", true));

        // Explicit confirmation allows registering directory without build marker
        Map<String, Object> confirmedReg = registry.register(emptyDir, "Confirmed Root", true);
        assertTrue(Boolean.TRUE.equals(confirmedReg.get("registered")));

        // Symlink or relative '..' canonicalizes to real path
        Path alias = temp.resolve("repo-a-alias");
        Path targetPath = repoA.toRealPath();
        try {
            Files.createSymbolicLink(alias, repoA);
            Map<String, Object> regAlias = registry.register(alias, "Alias A", false);
            @SuppressWarnings("unchecked")
            Map<String, Object> ws = (Map<String, Object>) regAlias.get("workspace");
            assertEquals(targetPath.toString(), ws.get("path"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            registry.register(repoA.resolve("./../repo-a"), "Repo A", false);
        }

        if (regFile.getFileSystem().supportedFileAttributeViews().contains("posix")) {
            Set<PosixFilePermission> perms = Files.getPosixFilePermissions(regFile);
            assertEquals(Set.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE), perms);
        }

        long t0 = System.nanoTime();
        Map<String, Object> switched = registry.switchTo(repoA.toString());
        long elapsedMs = (System.nanoTime() - t0) / 1_000_000L;
        assertTrue(Boolean.TRUE.equals(switched.get("switched")));
        assertTrue(elapsedMs < 500L, "Workspace switch exceeded 500ms: " + elapsedMs);

        // Cannot remove active workspace; can remove inactive one
        assertThrows(IllegalArgumentException.class, () -> registry.remove(repoA.toString()));
        assertTrue(Boolean.TRUE.equals(registry.remove(emptyDir.toString()).get("removed")));
    }

    @Test
    void switchesWorkspacesUnder500msWithZeroCrossWorkspaceStateOrLockLeakage(@TempDir Path temp)
            throws Exception {
        Path regFile = temp.resolve("workspaces.json");
        Path repoA = Files.createDirectories(temp.resolve("example-web-tests"));
        Files.writeString(repoA.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path slowMvnw = repoA.resolve("mvnw");
        Files.writeString(slowMvnw, "#!/bin/sh\nsleep 2\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\n",
                StandardCharsets.UTF_8);
        slowMvnw.toFile().setExecutable(true);
        Files.writeString(repoA.resolve("mvnw.cmd"), "@echo off\r\nexit /b 0\r\n", StandardCharsets.UTF_8);
        Files.createDirectories(repoA.resolve("target/run-archive/arch-A/allure-results"));
        Files.writeString(repoA.resolve("target/run-archive/arch-A/allure-results/1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"testA\",\"status\":\"passed\"}", StandardCharsets.UTF_8);

        Path repoB = Files.createDirectories(temp.resolve("example-mobile-tests"));
        Files.writeString(repoB.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Files.writeString(repoB.resolve("mvnw"),
                "#!/bin/sh\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\n", StandardCharsets.UTF_8);
        repoB.resolve("mvnw").toFile().setExecutable(true);
        Files.writeString(repoB.resolve("mvnw.cmd"), "@echo off\r\nexit /b 0\r\n", StandardCharsets.UTF_8);
        Files.createDirectories(repoB.resolve("target/run-archive/arch-B/allure-results"));
        Files.writeString(repoB.resolve("target/run-archive/arch-B/allure-results/2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"testB\",\"status\":\"failed\"}", StandardCharsets.UTF_8);

        WorkspaceRegistry registry = new WorkspaceRegistry(regFile);
        DashboardServer server = new DashboardServer(repoA, registry);
        int port = server.start(0);
        String token = server.getSessionToken();
        HttpClient http = HttpClient.newHttpClient();
        try {
            // Seed Workspace A secret + schedule + start active test run in Workspace A
            assertEquals(200, post(http, port, token, "/api/secrets", "{\"SECRET_A\":\"value-A-only\"}").statusCode());
            assertEquals(200, post(http, port, token, "/api/schedules",
                    "{\"id\":\"pipe-a\",\"name\":\"Pipe A\",\"scheduleType\":\"nightly\",\"timeOfDay\":\"01:00\"}")
                    .statusCode());
            assertEquals(200, post(http, port, token, "/api/runner/start",
                    "{\"testScope\":\"all\",\"autoAllure\":false}").statusCode());

            // Register Workspace B and switch atomically in < 500ms
            HttpResponse<String> regB = post(http, port, token, "/api/workspaces/register",
                    "{\"path\":\"" + repoB.toString().replace("\\", "\\\\") + "\",\"name\":\"Mobile Tests\"}");
            assertEquals(200, regB.statusCode());
            String idB = String.valueOf(
                    DashboardJson.asObjectMap(DashboardJson.parseObject(regB.body()).get("workspace")).get("id"));

            long t0 = System.nanoTime();
            HttpResponse<String> swB = post(http, port, token, "/api/workspaces/switch", "{\"id\":\"" + idB + "\"}");
            long switchWallMs = (System.nanoTime() - t0) / 1_000_000L;
            assertEquals(200, swB.statusCode());
            assertTrue(switchWallMs < 500L, "HTTP workspace switch took " + switchWallMs + "ms");

            // Workspace B has zero secret/schedule/archive/lock leakage from Workspace A
            String secB = get(http, port, "/api/secrets").body();
            assertFalse(secB.contains("SECRET_A"));
            String schedB = get(http, port, "/api/schedules").body();
            assertFalse(schedB.contains("pipe-a"));
            String archB = get(http, port, "/api/results/archives").body();
            assertTrue(archB.contains("arch-B"));
            assertFalse(archB.contains("arch-A"));

            // Workspace A's active run lock does NOT block starting a run in Workspace B!
            HttpResponse<String> runB = post(http, port, token, "/api/runner/start",
                    "{\"testScope\":\"all\",\"autoAllure\":false}");
            assertEquals(200, runB.statusCode());

            // Verify workspaces endpoint lists both and marks B active
            Map<String, Object> wsList = DashboardJson.parseObject(get(http, port, "/api/workspaces").body());
            assertEquals(idB, wsList.get("activeId"));
            assertEquals(2, ((List<?>) wsList.get("workspaces")).size());

            // Error validation + remove inactive workspace after switching back
            assertEquals(400, post(http, port, token, "/api/workspaces/register", "{\"path\":\"\"}").statusCode());
            assertEquals(400, post(http, port, token, "/api/workspaces/switch", "{\"id\":\"missing\"}").statusCode());
            assertEquals(400, post(http, port, token, "/api/workspaces/remove", "{\"id\":\"" + idB + "\"}").statusCode());

            // Corrupt workspaces.json loads cleanly with warning
            Path corruptReg = temp.resolve("corrupt-workspaces.json");
            Files.writeString(corruptReg, "{corrupt", StandardCharsets.UTF_8);
            assertFalse(new WorkspaceRegistry(corruptReg).listWorkspaces().isEmpty());
        } finally {
            server.stop();
        }
    }

    private static HttpResponse<String> get(HttpClient http, int port, String path) throws Exception {
        return http.send(HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path)).GET().build(),
                HttpResponse.BodyHandlers.ofString());
    }

    private static HttpResponse<String> post(HttpClient http, int port, String token, String path, String body)
            throws Exception {
        return http.send(HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path))
                        .header("X-SHAFT-Token", token)
                        .POST(HttpRequest.BodyPublishers.ofString(body))
                        .build(),
                HttpResponse.BodyHandlers.ofString());
    }

    @Test
    void loadsRegistryEdgeCasesNonListInvalidItemsBlankIdsAndActiveFallback(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("ws-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        Path nonListFile = temp.resolve("non-list.json");
        Files.writeString(nonListFile, "{\"workspaces\":\"bad\",\"activeId\":\"missing\"}", StandardCharsets.UTF_8);
        WorkspaceRegistry nonListReg = new WorkspaceRegistry(nonListFile);
        assertEquals(List.of(), nonListReg.listWorkspaces().get("workspaces"));
        assertEquals(null, nonListReg.listWorkspaces().get("activeId"));

        Path mixedFile = temp.resolve("mixed.json");
        Files.writeString(mixedFile, DashboardJson.pretty(Map.of(
                "activeId", "unknown-id",
                "workspaces", List.of(
                        "not-a-map",
                        Map.of("id", "", "path", repo.toString()),
                        Map.of("id", "no-path", "path", ""),
                        Map.of("id", "ws-1", "path", repo.toString())))), StandardCharsets.UTF_8);
        WorkspaceRegistry mixedReg = new WorkspaceRegistry(mixedFile);
        assertEquals("ws-1", mixedReg.listWorkspaces().get("activeId"));

        Path blankActiveFile = temp.resolve("blank-active.json");
        Files.writeString(blankActiveFile, DashboardJson.pretty(Map.of(
                "activeId", "",
                "workspaces", List.of(Map.of("id", "ws-2", "path", repo.toString())))), StandardCharsets.UTF_8);
        WorkspaceRegistry blankReg = new WorkspaceRegistry(blankActiveFile);
        assertEquals("ws-2", blankReg.listWorkspaces().get("activeId"));
    }
}
