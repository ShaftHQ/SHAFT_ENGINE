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
        } finally {
            srv.stop(0);
        }
    }
}
