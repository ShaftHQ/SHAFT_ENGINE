package com.shaft.dashboard.hooks;

import com.shaft.dashboard.secrets.SecretsStore;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.Base64;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PreflightHooksTest {

    @Test
    void runsHttpCommandJwtAndCloudAppPreflightHooks(@TempDir Path repo) throws Exception {
        HttpServer srv = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        srv.createContext("/ok", ex -> {
            ex.sendResponseHeaders(200, -1);
            ex.close();
        });
        srv.start();
        try {
            int port = srv.getAddress().getPort();
            HttpPreflightHook okHttp = new HttpPreflightHook("h1", "http://127.0.0.1:" + port + "/ok", 2, "error");
            assertTrue(okHttp.check(repo, Map.of()).ok());
            assertFalse(new HttpPreflightHook("h-err", "http://127.0.0.1:" + port + "/missing-500", 2, "error")
                    .check(repo, Map.of()).ok());
            assertFalse(new HttpPreflightHook("h-conn", "http://127.0.0.1:1/down", 1, "warn")
                    .check(repo, Map.of()).ok());

            HttpPreflightHook badScheme = new HttpPreflightHook("h2", "file:///etc/passwd", 2, "error");
            assertFalse(badScheme.check(repo, Map.of()).ok());

            // Command hook allowlist check (valid java -version & unsafe command)
            CommandPreflightHook badBin = new CommandPreflightHook("c1", List.of("bash", "-c", "ls"), 2, "error");
            assertFalse(badBin.check(repo, Map.of()).ok());
            assertTrue(CommandPreflightHook.isAllowedExecutable("java"));
            assertFalse(CommandPreflightHook.isAllowedExecutable("../evil"));
            boolean win = "windows".equals(com.shaft.dashboard.internal.HostEnvSupport.detectOsFamily());
            Path javaBin = Path.of(
                    System.getProperty("java.home"), "bin", win ? "java.exe" : "java");
            if (Files.isRegularFile(javaBin)) {
                assertTrue(new CommandPreflightHook("c2", List.of(javaBin.toString(), "-version"), 5, "warn")
                        .check(repo, Map.of()).ok());
            }

            // CloudAppCheckHook cases
            CloudAppCheckHook appHook = new CloudAppCheckHook();
            assertTrue(appHook.check(repo, Map.of("targetPlatform", "web")).ok());
            assertTrue(appHook.check(repo, Map.of("targetPlatform", "android")).ok());
            assertFalse(appHook.check(repo, Map.of("targetPlatform", "android", "appPath", "../escape.apk")).ok());
            Path badApk = repo.resolve("bad.apk");
            Files.writeString(badApk, "not-zip", StandardCharsets.UTF_8);
            assertFalse(appHook.check(repo, Map.of("targetPlatform", "android", "appPath", "bad.apk")).ok());

            // Expired JWT hook warns
            long now = Instant.now().getEpochSecond();
            Base64.Encoder enc = Base64.getUrlEncoder().withoutPadding();
            String expiredJwt = enc.encodeToString("{\"alg\":\"HS256\"}".getBytes(StandardCharsets.UTF_8))
                    + "." + enc.encodeToString(("{\"iat\":" + (now - 3600) + ",\"exp\":" + (now - 10) + "}").getBytes(StandardCharsets.UTF_8))
                    + ".sig";
            Files.writeString(repo.resolve("session.json"), "{\"token\":\"" + expiredJwt + "\"}", StandardCharsets.UTF_8);

            SecretsStore secrets = new SecretsStore(repo);
            List<HookResult> jwtAndCloud = new PreflightHookRunner(repo, secrets)
                    .runAll(Map.of("targetPlatform", "android", "target", "browserstack"));
            assertTrue(jwtAndCloud.stream().anyMatch(r -> "jwt-expiry-check".equals(r.id()) && !r.ok()));
            assertEquals("info", new HookResult("id", true, "", "msg").severity());
            assertEquals("warn", new HookResult("id", false, "", "msg").severity());

            // HttpSessionRefreshHook: 200 JSON updates 0600 session file; inactive sessionState -> warn; 401 -> hint
            srv.createContext("/refresh-ok", ex -> {
                byte[] b = "{\"access_token\":\"fresh.jwt.sig\",\"sessionState\":\"ACTIVE\"}"
                        .getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(200, b.length);
                ex.getResponseBody().write(b);
                ex.close();
            });
            srv.createContext("/refresh-inactive", ex -> {
                byte[] b = "{\"access_token\":\"fresh.jwt.sig\",\"sessionState\":\"EXPIRED\"}"
                        .getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(200, b.length);
                ex.getResponseBody().write(b);
                ex.close();
            });
            srv.createContext("/refresh-401", ex -> {
                ex.sendResponseHeaders(401, -1);
                ex.close();
            });
            HttpSessionRefreshHook okRefresh = new HttpSessionRefreshHook(
                    "sess-ok",
                    "http://127.0.0.1:" + port + "/refresh-ok",
                    2,
                    "error",
                    Map.of(
                            "activeField", "sessionState",
                            "tokenField", "access_token",
                            "targetJsonFile", "src/test/resources/testDataFiles/session.json"),
                    secrets);
            assertTrue(okRefresh.check(repo, Map.of()).ok());
            assertTrue(Files.readString(repo.resolve("src/test/resources/testDataFiles/session.json"))
                    .contains("fresh.jwt.sig"));
            assertFalse(new HttpSessionRefreshHook(
                    "sess-inactive",
                    "http://127.0.0.1:" + port + "/refresh-inactive",
                    2,
                    "warn",
                    Map.of("activeField", "sessionState"),
                    secrets).check(repo, Map.of()).ok());
            assertFalse(new HttpSessionRefreshHook(
                    "sess-401",
                    "http://127.0.0.1:" + port + "/refresh-401",
                    2,
                    "error",
                    Map.of(),
                    secrets).check(repo, Map.of()).ok());

            // Additional HttpSessionRefreshHook edge branches (skip, null URL, bad scheme, invalid URI, GET, urlProperty, headersFromSecrets, 500 retry, unsafe targetJsonFile)
            secrets.updateSecrets(Map.of(
                    "REFRESH_URL", "http://127.0.0.1:" + port + "/refresh-get",
                    "REFRESH_AUTH", "secret-hdr"));
            srv.createContext("/refresh-get", ex -> {
                String hdr = ex.getRequestHeaders().getFirst("X-Api-Key");
                if (!"GET".equalsIgnoreCase(ex.getRequestMethod()) || !"secret-hdr".equals(hdr)) {
                    ex.sendResponseHeaders(403, -1);
                    ex.close();
                    return;
                }
                byte[] b = "{\"access_token\":\"get.jwt.sig\",\"sessionState\":\"ACTIVE\"}"
                        .getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(200, b.length);
                ex.getResponseBody().write(b);
                ex.close();
            });
            srv.createContext("/refresh-500", ex -> {
                ex.sendResponseHeaders(500, -1);
                ex.close();
            });
            assertEquals("sess-ok", okRefresh.id());
            assertTrue(okRefresh.check(repo, Map.of("refreshSessions", false)).ok());
            assertFalse(new HttpSessionRefreshHook("s-null", null, 1, "error", Map.of(), secrets)
                    .check(repo, Map.of()).ok());
            assertFalse(new HttpSessionRefreshHook("s-ftp", "ftp://example.com/r", 1, "error", Map.of(), secrets)
                    .check(repo, Map.of()).ok());
            assertFalse(new HttpSessionRefreshHook("s-uri", "http://bad host", 1, "error", Map.of(), secrets)
                    .check(repo, Map.of()).ok());
            assertTrue(new HttpSessionRefreshHook(
                    "s-get",
                    null,
                    1,
                    "warn",
                    Map.of(
                            "urlProperty", "REFRESH_URL",
                            "method", "GET",
                            "headersFromSecrets", "X-Api-Key=REFRESH_AUTH,badpair",
                            "activeField", "sessionState",
                            "tokenField", "access_token"),
                    secrets).check(repo, Map.of()).ok());
            assertFalse(new HttpSessionRefreshHook(
                    "s-500",
                    "http://127.0.0.1:" + port + "/refresh-500",
                    1,
                    "warn",
                    Map.of(),
                    secrets).check(repo, Map.of()).ok());
            assertFalse(new HttpSessionRefreshHook(
                    "s-escape",
                    "http://127.0.0.1:" + port + "/refresh-ok",
                    1,
                    "error",
                    Map.of("tokenField", "access_token", "targetJsonFile", "../escape.json"),
                    secrets).check(repo, Map.of()).ok());

            // PreflightHookRunner YAML hook types: http, http-session-refresh, command
            Files.writeString(repo.resolve("shaft-dashboard.yaml"), """
                    version: 1
                    hooks:
                      preflight:
                        - id: yaml-http
                          type: http
                          url: "http://127.0.0.1:%d/ok"
                          timeoutSeconds: 2
                          severity: error
                        - id: yaml-refresh
                          type: http-session-refresh
                          url: "http://127.0.0.1:%d/refresh-ok"
                          timeoutSeconds: 2
                          severity: warn
                          activeField: sessionState
                          tokenField: access_token
                        - id: yaml-cmd
                          type: command
                          argv: ["java", "-version"]
                          timeoutSeconds: 5
                          severity: warn
                    """.formatted(port, port), StandardCharsets.UTF_8);
            List<HookResult> yamlRes = new PreflightHookRunner(repo, secrets).runAll(Map.of());
            assertTrue(yamlRes.stream().anyMatch(r -> "yaml-http".equals(r.id()) && r.ok()));
            assertTrue(yamlRes.stream().anyMatch(r -> "yaml-refresh".equals(r.id()) && r.ok()));
        } finally {
            srv.stop(0);
        }
    }
}
