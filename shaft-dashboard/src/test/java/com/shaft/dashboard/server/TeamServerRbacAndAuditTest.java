package com.shaft.dashboard.server;

import com.shaft.dashboard.DashboardFacade;
import com.shaft.dashboard.config.WorkspaceRegistry;
import com.shaft.dashboard.internal.DashboardJson;
import com.sun.net.httpserver.HttpServer;
import org.jspecify.annotations.Nullable;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.math.BigInteger;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.MessageDigest;
import java.security.PrivateKey;
import java.security.Signature;
import java.security.interfaces.ECPublicKey;
import java.security.interfaces.RSAPublicKey;
import java.time.Instant;
import java.util.Base64;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class TeamServerRbacAndAuditTest {

    @Test
    void nonLoopbackBindWithoutValidTeamAuthFailsClosedWithExitCodeTwo(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exitDefaultAuth = DashboardFacade.startServerAndBlock(
                repo, 0, true, false, "0.0.0.0", "loopback", null,
                new PrintWriter(out, true), new PrintWriter(err, true));
        assertEquals(2, exitDefaultAuth);
        assertTrue(err.toString().contains("FAIL-CLOSED"));

        assertEquals(2, DashboardFacade.startServerAndBlock(
                repo, 0, true, false, "192.0.2.10", "loopback", null,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(2, DashboardFacade.startServerAndBlock(
                repo, 0, true, false, "0.0.0.0", "token", null,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(2, DashboardFacade.startServerAndBlock(
                repo, 0, true, false, "0.0.0.0", "basic", temp.resolve("missing.json"),
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(2, DashboardFacade.startServerAndBlock(
                repo, 0, true, false, "127.0.0.1", "bogus", null,
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));

        assertThrows(IllegalArgumentException.class,
                () -> new DashboardServer(repo, "0.0.0.0", "loopback", null,
                        new WorkspaceRegistry(temp.resolve("ws.json"))));
    }

    @Test
    void enforcesBearerTokenRbacAndRecordsAuditJsonl(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("team-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path allureDir = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allureDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"status\":\"passed\"}", StandardCharsets.UTF_8);

        String viewerTok = "viewer-secret-token-111";
        String runnerTok = "runner-secret-token-222";
        String adminTok = "admin-secret-token-333";
        String adminHash = "sha256:" + HexFormat.of().formatHex(
                MessageDigest.getInstance("SHA-256").digest(adminTok.getBytes(StandardCharsets.UTF_8)));

        Path authCfg = temp.resolve("auth-tokens.json");
        Files.writeString(authCfg, DashboardJson.pretty(Map.of("tokens", List.of(
                Map.of("token", viewerTok, "actor", "alice-viewer", "role", "VIEWER"),
                Map.of("token", runnerTok, "actor", "bob-runner", "role", "RUNNER"),
                Map.of("tokenHash", adminHash, "actor", "carol-admin", "role", "ADMIN")))), StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(
                repo, "127.0.0.1", "token", authCfg, new WorkspaceRegistry(temp.resolve("ws.json")));
        int port = server.start(0);
        HttpClient http = HttpClient.newHttpClient();
        try {
            // Unauthenticated requests -> 401
            assertEquals(401, get(http, port, "/api/results", null).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer wrong-token").statusCode());
            assertEquals(401, post(http, port, "/api/runner/start", "{}", null).statusCode());

            // VIEWER role: read-only 200, mutations and /api/audit -> 403
            assertEquals(200, get(http, port, "/api/results", "Bearer " + viewerTok).statusCode());
            assertEquals(200, get(http, port, "/api/auth/status", "Bearer " + viewerTok).statusCode());
            assertEquals(403, get(http, port, "/api/audit?limit=10", "Bearer " + viewerTok).statusCode());
            assertEquals(403, post(http, port, "/api/runner/start", "{}", "Bearer " + viewerTok).statusCode());
            assertEquals(403, post(http, port, "/api/secrets", "{\"K\":\"V\"}", "Bearer " + viewerTok).statusCode());
            assertEquals(403, post(http, port, "/api/schedules", "{}", "Bearer " + viewerTok).statusCode());

            // RUNNER role: runner & schedule previews/triggers allowed, ADMIN routes -> 403
            assertEquals(200, post(http, port, "/api/runner/preview", "{\"testScope\":\"all\"}",
                    "Bearer " + runnerTok).statusCode());
            assertEquals(200, post(http, port, "/api/schedules/preview",
                    "{\"scheduleType\":\"nightly\",\"timeOfDay\":\"02:00\"}", "Bearer " + runnerTok).statusCode());
            assertEquals(403, post(http, port, "/api/secrets", "{\"K\":\"V\"}", "Bearer " + runnerTok).statusCode());
            assertEquals(403, post(http, port, "/api/properties", "{}", "Bearer " + runnerTok).statusCode());
            assertEquals(403, post(http, port, "/api/workspaces/register", "{}", "Bearer " + runnerTok).statusCode());
            assertEquals(403, post(http, port, "/api/schedules/delete", "{\"id\":\"x\"}",
                    "Bearer " + runnerTok).statusCode());
            assertEquals(403, get(http, port, "/api/audit", "Bearer " + runnerTok).statusCode());

            // ADMIN role: secrets, schedules, and /api/audit allowed
            assertEquals(200, post(http, port, "/api/secrets", "{\"CI_KEY\":\"val1\"}",
                    "Bearer " + adminTok).statusCode());
            HttpResponse<String> auditResp = get(http, port, "/api/audit?limit=100", "Bearer " + adminTok);
            assertEquals(200, auditResp.statusCode());
            Map<String, Object> auditJson = DashboardJson.parseObject(auditResp.body());
            assertTrue(DashboardJson.intVal(auditJson.get("count"), 0) >= 8);

            // Verify audit.jsonl recorded allowed & denied attempts with zero leaked tokens
            Path auditFile = repo.resolve(".shaft-dashboard/audit.jsonl");
            assertTrue(Files.isRegularFile(auditFile));
            String auditRaw = Files.readString(auditFile, StandardCharsets.UTF_8);
            assertTrue(auditRaw.contains("alice-viewer"));
            assertTrue(auditRaw.contains("bob-runner"));
            assertTrue(auditRaw.contains("\"DENY\""));
            assertTrue(auditRaw.contains("\"ALLOW\""));
            assertFalse(auditRaw.contains(viewerTok));
            assertFalse(auditRaw.contains(runnerTok));
            assertFalse(auditRaw.contains(adminTok));
        } finally {
            server.stop();
        }
    }

    @Test
    void enforcesBasicAuthAndRbac(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("basic-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path authCfg = temp.resolve("auth-basic.json");
        Files.writeString(authCfg, DashboardJson.pretty(Map.of("users", List.of(
                Map.of("username", "viewer1", "password", "pw-view", "role", "VIEWER"),
                Map.of("username", "admin1", "password", "pw-admin", "role", "ADMIN")))), StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(
                repo, "127.0.0.1", "basic", authCfg, new WorkspaceRegistry(temp.resolve("ws.json")));
        int port = server.start(0);
        HttpClient http = HttpClient.newHttpClient();
        try {
            HttpResponse<String> unauth = get(http, port, "/api/health", null);
            assertEquals(401, unauth.statusCode());
            assertTrue(unauth.headers().firstValue("WWW-Authenticate").orElse("").startsWith("Basic"));

            String viewerAuth = "Basic " + Base64.getEncoder()
                    .encodeToString("viewer1:pw-view".getBytes(StandardCharsets.UTF_8));
            String adminAuth = "Basic " + Base64.getEncoder()
                    .encodeToString("admin1:pw-admin".getBytes(StandardCharsets.UTF_8));

            assertEquals(200, get(http, port, "/api/health", viewerAuth).statusCode());
            assertEquals(403, post(http, port, "/api/runner/preview", "{}", viewerAuth).statusCode());
            assertEquals(200, get(http, port, "/api/audit", adminAuth).statusCode());
        } finally {
            server.stop();
        }
    }

    @Test
    void enforcesOidcJwksRsaAndEcJwtValidation(@TempDir Path temp) throws Exception {
        KeyPairGenerator rsaGen = KeyPairGenerator.getInstance("RSA");
        rsaGen.initialize(2048);
        KeyPair rsaPair = rsaGen.generateKeyPair();
        RSAPublicKey rsaPub = (RSAPublicKey) rsaPair.getPublic();

        KeyPairGenerator ecGen = KeyPairGenerator.getInstance("EC");
        ecGen.initialize(256);
        KeyPair ecPair = ecGen.generateKeyPair();
        ECPublicKey ecPub = (ECPublicKey) ecPair.getPublic();

        Map<String, Object> jwksPayload = Map.of("keys", List.of(
                Map.of(
                        "kty", "RSA",
                        "kid", "rsa-1",
                        "n", b64UrlUnsigned(rsaPub.getModulus()),
                        "e", b64UrlUnsigned(rsaPub.getPublicExponent())),
                Map.of(
                        "kty", "EC",
                        "kid", "ec-1",
                        "crv", "P-256",
                        "x", b64UrlFixed(ecPub.getW().getAffineX(), 32),
                        "y", b64UrlFixed(ecPub.getW().getAffineY(), 32))));

        HttpServer jwksServer = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
        jwksServer.createContext("/jwks.json", ex -> {
            byte[] body = DashboardJson.stringify(jwksPayload).getBytes(StandardCharsets.UTF_8);
            ex.getResponseHeaders().set("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (OutputStream os = ex.getResponseBody()) {
                os.write(body);
            }
        });
        jwksServer.start();

        Path repo = Files.createDirectories(temp.resolve("oidc-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path authCfg = temp.resolve("auth-oidc.json");
        Files.writeString(authCfg, DashboardJson.pretty(Map.of(
                "issuer", "https://auth.shaft.local",
                "audience", "shaft-dashboard",
                "jwksUri", "http://127.0.0.1:" + jwksServer.getAddress().getPort() + "/jwks.json",
                "roleMapping", Map.of("qa-lead", "ADMIN", "qa-runner", "RUNNER"))), StandardCharsets.UTF_8);

        DashboardServer server = new DashboardServer(
                repo, "127.0.0.1", "oidc", authCfg, new WorkspaceRegistry(temp.resolve("ws.json")));
        int port = server.start(0);
        HttpClient http = HttpClient.newHttpClient();
        try {
            long now = Instant.now().getEpochSecond();
            String rsaAdminJwt = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local",
                    "aud", "shaft-dashboard",
                    "sub", "mohab",
                    "roles", List.of("qa-lead"),
                    "exp", now + 300));
            String ecRunnerJwt = signEcJwt("ec-1", ecPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local",
                    "aud", List.of("other", "shaft-dashboard"),
                    "sub", "ci-bot",
                    "roles", "qa-runner",
                    "exp", now + 300));
            String expiredJwt = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local",
                    "aud", "shaft-dashboard",
                    "sub", "mohab",
                    "roles", List.of("qa-lead"),
                    "exp", now - 600));

            assertEquals(200, get(http, port, "/api/audit", "Bearer " + rsaAdminJwt).statusCode());
            assertEquals(200, post(http, port, "/api/runner/preview", "{}", "Bearer " + ecRunnerJwt).statusCode());
            assertEquals(403, get(http, port, "/api/audit", "Bearer " + ecRunnerJwt).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + expiredJwt).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + rsaAdminJwt + "tamper").statusCode());

            // Additional OIDC failure & edge paths (malformed, unsigned none, wrong issuer/aud, future nbf, missing roles)
            assertEquals(401, get(http, port, "/api/results", "Basic abc").statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer bad.jwt").statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer a..c").statusCode());
            String noneJwt = Base64.getUrlEncoder().withoutPadding().encodeToString("{\"alg\":\"none\"}".getBytes(StandardCharsets.UTF_8))
                    + "." + Base64.getUrlEncoder().withoutPadding().encodeToString("{\"sub\":\"u\"}".getBytes(StandardCharsets.UTF_8))
                    + ".sig";
            assertEquals(401, get(http, port, "/api/results", "Bearer " + noneJwt).statusCode());

            String wrongIss = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://wrong.local", "aud", "shaft-dashboard", "sub", "u", "roles", List.of("qa-lead"), "exp", now + 300));
            String wrongAud = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "wrong-aud", "sub", "u", "roles", List.of("qa-lead"), "exp", now + 300));
            String futureNbf = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "shaft-dashboard", "sub", "u", "roles", List.of("qa-lead"), "nbf", now + 600, "exp", now + 900));
            String noRole = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "shaft-dashboard", "sub", "u", "exp", now + 300));
            String hs256 = signJwt("HS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "shaft-dashboard", "sub", "u", "roles", List.of("VIEWER"), "exp", now + 300));
            String rs384 = signJwt("RS384", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "shaft-dashboard", "sub", "u384", "roles", List.of("VIEWER"), "exp", now + 300));
            String rs512 = signJwt("RS512", "rsa-1", rsaPair.getPrivate(), Map.of(
                    "iss", "https://auth.shaft.local", "aud", "shaft-dashboard", "sub", "u512", "roles", List.of("VIEWER"), "exp", now + 300));
            assertEquals(200, get(http, port, "/api/results", "Bearer " + rs384).statusCode());
            assertEquals(200, get(http, port, "/api/results", "Bearer " + rs512).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + wrongIss).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + wrongAud).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + futureNbf).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + noRole).statusCode());
            assertEquals(401, get(http, port, "/api/results", "Bearer " + hs256).statusCode());

            // Config validation & custom roleClaim fail-closed checks
            assertThrows(IllegalArgumentException.class, () -> OidcJwtAuthProvider.fromConfig(Map.of()));
            assertThrows(IllegalArgumentException.class, () -> OidcJwtAuthProvider.fromConfig(Map.of("issuer", "https://a")));
            OidcJwtAuthProvider inlineProvider = OidcJwtAuthProvider.fromConfig(Map.of(
                    "issuer", "https://auth.shaft.local",
                    "jwks", jwksPayload,
                    "roleClaim", "groups",
                    "defaultRole", "VIEWER"));
            assertEquals("oidc", inlineProvider.mode());

            // Team cross-origin/Sec-Fetch-Site/BearerTokenAuthProvider config validation
            assertEquals(403, http.send(HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results"))
                    .header("Origin", "https://evil.example")
                    .header("Authorization", "Bearer " + rsaAdminJwt).GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(403, http.send(HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results"))
                    .header("Sec-Fetch-Site", "cross-site")
                    .header("Authorization", "Bearer " + rsaAdminJwt).GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());
            assertEquals(200, http.send(HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + "/api/results"))
                    .header("Origin", "http://127.0.0.1:" + port)
                    .header("Sec-Fetch-Site", "same-origin")
                    .header("Authorization", "Bearer " + rsaAdminJwt).GET().build(),
                    HttpResponse.BodyHandlers.ofString()).statusCode());

            assertThrows(IllegalArgumentException.class, () -> BearerTokenAuthProvider.fromConfig(Map.of()));
            assertThrows(IllegalArgumentException.class, () -> BearerTokenAuthProvider.fromConfig(
                    Map.of("tokens", List.of(Map.of("actor", "a", "role", "VIEWER")))));
            assertEquals("token", BearerTokenAuthProvider.fromConfig(Map.of(
                    "tokens", Map.of("tok-map-12345678", Map.of("actor", "bot", "role", "RUNNER")))).mode());

            // ECDSA DER conversion edge cases (ES384 + ES512 seqLen >= 128 long-form ASN.1 + invalid coord length)
            assertThrows(IllegalArgumentException.class, () -> OidcJwtAuthProvider.jwsConcatToDer(new byte[10], 32));
            byte[] p521Input = new byte[132];
            java.util.Arrays.fill(p521Input, (byte) 0x01);
            byte[] p521Der = OidcJwtAuthProvider.jwsConcatToDer(p521Input, 66);
            assertEquals(0x30, p521Der[0] & 0xFF);
            assertEquals(0x81, p521Der[1] & 0xFF);

            KeyPairGenerator ec384Gen = KeyPairGenerator.getInstance("EC");
            ec384Gen.initialize(new java.security.spec.ECGenParameterSpec("secp384r1"));
            KeyPair ec384Pair = ec384Gen.generateKeyPair();
            ECPublicKey ec384Pub = (ECPublicKey) ec384Pair.getPublic();
            KeyPairGenerator ec521Gen = KeyPairGenerator.getInstance("EC");
            ec521Gen.initialize(new java.security.spec.ECGenParameterSpec("secp521r1"));
            KeyPair ec521Pair = ec521Gen.generateKeyPair();
            ECPublicKey ec521Pub = (ECPublicKey) ec521Pair.getPublic();

            Path inlineCfg = temp.resolve("auth-oidc-inline.json");
            Files.writeString(inlineCfg, DashboardJson.pretty(Map.of(
                    "issuer", "https://auth.shaft.local",
                    "jwks", Map.of("keys", List.of(
                            Map.of("kty", "EC", "kid", "ec-384", "crv", "P-384",
                                    "x", b64UrlFixed(ec384Pub.getW().getAffineX(), 48),
                                    "y", b64UrlFixed(ec384Pub.getW().getAffineY(), 48)),
                            Map.of("kty", "EC", "kid", "ec-521", "crv", "P-521",
                                    "x", b64UrlFixed(ec521Pub.getW().getAffineX(), 66),
                                    "y", b64UrlFixed(ec521Pub.getW().getAffineY(), 66)))),
                    "roleClaim", "roles")), StandardCharsets.UTF_8);
            DashboardServer ecServer = new DashboardServer(
                    repo, "127.0.0.1", "oidc", inlineCfg, new WorkspaceRegistry(temp.resolve("ws-ec.json")));
            int ecPort = ecServer.start(0);
            try {
                String es384Token = signEcJwtWithAlg("ES384", "SHA384withECDSA", 48, "ec-384", ec384Pair.getPrivate(),
                        Map.of("iss", "https://auth.shaft.local", "sub", "u384", "roles", List.of("ADMIN"), "exp", now + 300));
                String es512Token = signEcJwtWithAlg("ES512", "SHA512withECDSA", 66, "ec-521", ec521Pair.getPrivate(),
                        Map.of("iss", "https://auth.shaft.local", "sub", "u521", "roles", List.of("ADMIN"), "exp", now + 300));
                assertEquals(200, get(http, ecPort, "/api/audit", "Bearer " + es384Token).statusCode());
                assertEquals(200, get(http, ecPort, "/api/audit", "Bearer " + es512Token).statusCode());
            } finally {
                ecServer.stop();
            }
        } finally {
            server.stop();
            jwksServer.stop(0);
        }
    }

    private static String signEcJwtWithAlg(
            String alg, String jcaAlg, int coordSize, String kid, PrivateKey key, Map<String, Object> claims)
            throws Exception {
        Base64.Encoder b64 = Base64.getUrlEncoder().withoutPadding();
        String hdr = b64.encodeToString(DashboardJson.stringify(Map.of("alg", alg, "kid", kid))
                .getBytes(StandardCharsets.UTF_8));
        String pay = b64.encodeToString(DashboardJson.stringify(claims).getBytes(StandardCharsets.UTF_8));
        byte[] input = (hdr + "." + pay).getBytes(StandardCharsets.US_ASCII);
        Signature sig = Signature.getInstance(jcaAlg);
        sig.initSign(key);
        sig.update(input);
        byte[] concat = derToJwsConcat(sig.sign(), coordSize);
        return hdr + "." + pay + "." + b64.encodeToString(concat);
    }

    private static String signJwt(String alg, String kid, PrivateKey key, Map<String, Object> claims) throws Exception {
        Base64.Encoder b64 = Base64.getUrlEncoder().withoutPadding();
        String hdr = b64.encodeToString(DashboardJson.stringify(Map.of("alg", alg, "kid", kid))
                .getBytes(StandardCharsets.UTF_8));
        String pay = b64.encodeToString(DashboardJson.stringify(claims).getBytes(StandardCharsets.UTF_8));
        byte[] input = (hdr + "." + pay).getBytes(StandardCharsets.US_ASCII);
        String jcaAlg = switch (alg) {
            case "RS384" -> "SHA384withRSA";
            case "RS512" -> "SHA512withRSA";
            default -> "SHA256withRSA";
        };
        Signature sig = Signature.getInstance(jcaAlg);
        sig.initSign(key);
        sig.update(input);
        return hdr + "." + pay + "." + b64.encodeToString(sig.sign());
    }

    private static String signEcJwt(String kid, PrivateKey key, Map<String, Object> claims) throws Exception {
        Base64.Encoder b64 = Base64.getUrlEncoder().withoutPadding();
        String hdr = b64.encodeToString(DashboardJson.stringify(Map.of("alg", "ES256", "kid", kid))
                .getBytes(StandardCharsets.UTF_8));
        String pay = b64.encodeToString(DashboardJson.stringify(claims).getBytes(StandardCharsets.UTF_8));
        byte[] input = (hdr + "." + pay).getBytes(StandardCharsets.US_ASCII);
        Signature sig = Signature.getInstance("SHA256withECDSA");
        sig.initSign(key);
        sig.update(input);
        byte[] der = sig.sign();
        byte[] concat = derToJwsConcat(der, 32);
        return hdr + "." + pay + "." + b64.encodeToString(concat);
    }

    private static byte[] derToJwsConcat(byte[] der, int coordSize) {
        int seqHdr = (der[1] & 0xFF) == 0x81 ? 3 : 2;
        int rLen = der[seqHdr + 1] & 0xFF;
        int rOff = seqHdr + 2;
        int sLenIdx = rOff + rLen + 1;
        int sLen = der[sLenIdx] & 0xFF;
        int sOff = sLenIdx + 1;
        byte[] out = new byte[coordSize * 2];
        copyIntToFixed(der, rOff, rLen, out, 0, coordSize);
        copyIntToFixed(der, sOff, sLen, out, coordSize, coordSize);
        return out;
    }

    private static void copyIntToFixed(byte[] src, int off, int len, byte[] dst, int dstOff, int size) {
        int skip = len > size ? len - size : 0;
        int copyLen = Math.min(len, size);
        System.arraycopy(src, off + skip, dst, dstOff + (size - copyLen), copyLen);
    }

    private static String b64UrlUnsigned(BigInteger n) {
        byte[] raw = n.toByteArray();
        if (raw.length > 1 && raw[0] == 0) {
            byte[] trimmed = new byte[raw.length - 1];
            System.arraycopy(raw, 1, trimmed, 0, trimmed.length);
            raw = trimmed;
        }
        return Base64.getUrlEncoder().withoutPadding().encodeToString(raw);
    }

    private static String b64UrlFixed(BigInteger n, int size) {
        byte[] raw = n.toByteArray();
        byte[] out = new byte[size];
        int copy = Math.min(raw.length, size);
        int srcOff = Math.max(0, raw.length - size);
        System.arraycopy(raw, srcOff, out, size - copy, copy);
        return Base64.getUrlEncoder().withoutPadding().encodeToString(out);
    }

    private static HttpResponse<String> get(HttpClient http, int port, String path, @Nullable String auth)
            throws Exception {
        HttpRequest.Builder b = HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path)).GET();
        if (auth != null) {
            b.header("Authorization", auth);
        }
        return http.send(b.build(), HttpResponse.BodyHandlers.ofString());
    }

    private static HttpResponse<String> post(
            HttpClient http, int port, String path, String body, @Nullable String auth) throws Exception {
        HttpRequest.Builder b = HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path))
                .POST(HttpRequest.BodyPublishers.ofString(body));
        if (auth != null) {
            b.header("Authorization", auth);
        }
        return http.send(b.build(), HttpResponse.BodyHandlers.ofString());
    }

    @Test
    void auditLoggerHandlesMissingSymlinkBlankMalformedAndLimitPaths(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("audit-repo"));
        AuditLogger logger = new AuditLogger(repo);
        assertEquals(0, logger.readRecent(0).get("count"));

        Path auditFile = logger.getAuditFile();
        Path auditDir = auditFile.getParent();
        if (auditDir != null) {
            Files.createDirectories(auditDir);
        }
        Files.writeString(auditFile,
                "\n   \n{bad-json\n"
                        + "{\"actor\":\"a1\",\"decision\":\"ALLOW\"}\n"
                        + "{\"actor\":\"a2\",\"decision\":\"DENY\"}\n",
                StandardCharsets.UTF_8);
        assertEquals(1, logger.readRecent(1).get("count"));
        assertEquals(2, logger.readRecent(10).get("count"));

        if (auditFile.toFile().setReadable(false)) {
            try {
                assertEquals(0, logger.readRecent(5).get("count"));
            } finally {
                auditFile.toFile().setReadable(true);
            }
        }

        Path symRepo = Files.createDirectories(temp.resolve("audit-sym-repo"));
        AuditLogger symLogger = new AuditLogger(symRepo);
        Path symParent = symLogger.getAuditFile().getParent();
        if (symParent != null) {
            Files.createDirectories(symParent);
        }
        try {
            Files.createSymbolicLink(symLogger.getAuditFile(), auditFile);
            assertEquals(0, symLogger.readRecent(5).get("count"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation may be restricted.
        }
    }

    @Test
    void oidcJwksRefreshHandlesHttpFailuresMissingKidAndThrottle(@TempDir Path temp) throws Exception {
        KeyPairGenerator rsaGen = KeyPairGenerator.getInstance("RSA");
        rsaGen.initialize(2048);
        KeyPair rsaPair = rsaGen.generateKeyPair();
        RSAPublicKey rsaPub = (RSAPublicKey) rsaPair.getPublic();
        Map<String, Object> validJwks = Map.of("keys", List.of(Map.of(
                "kty", "RSA",
                "kid", "rsa-1",
                "n", b64UrlUnsigned(rsaPub.getModulus()),
                "e", b64UrlUnsigned(rsaPub.getPublicExponent()))));

        java.util.concurrent.atomic.AtomicInteger jwksHits = new java.util.concurrent.atomic.AtomicInteger();
        HttpServer jwksServer = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
        jwksServer.createContext("/jwks.json", ex -> {
            int hit = jwksHits.incrementAndGet();
            if (hit == 1) {
                ex.sendResponseHeaders(500, -1);
                ex.close();
                return;
            }
            byte[] body = (hit == 2 ? "{}" : DashboardJson.stringify(validJwks)).getBytes(StandardCharsets.UTF_8);
            ex.getResponseHeaders().set("Content-Type", "application/json");
            ex.sendResponseHeaders(200, body.length);
            try (OutputStream os = ex.getResponseBody()) {
                os.write(body);
            }
        });
        jwksServer.start();
        try {
            Path repo = Files.createDirectories(temp.resolve("oidc-edge-repo"));
            Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
            Path authCfg = temp.resolve("auth-oidc-edge.json");
            Files.writeString(authCfg, DashboardJson.pretty(Map.of(
                    "issuer", "https://auth.shaft.local",
                    "audience", "shaft-dashboard",
                    "jwksUri", "http://127.0.0.1:" + jwksServer.getAddress().getPort() + "/jwks.json",
                    "roleMapping", Map.of("qa-lead", "ADMIN"))), StandardCharsets.UTF_8);

            DashboardServer server = new DashboardServer(
                    repo, "127.0.0.1", "oidc", authCfg, new WorkspaceRegistry(temp.resolve("ws-edge.json")));
            int port = server.start(0);
            HttpClient http = HttpClient.newHttpClient();
            try {
                long now = Instant.now().getEpochSecond();
                String rsaJwt = signJwt("RS256", "rsa-1", rsaPair.getPrivate(), Map.of(
                        "iss", "https://auth.shaft.local", "aud", "shaft-dashboard",
                        "sub", "u", "roles", List.of("qa-lead"), "exp", now + 300));
                String unknownKidJwt = signJwt("RS256", "missing-kid", rsaPair.getPrivate(), Map.of(
                        "iss", "https://auth.shaft.local", "aud", "shaft-dashboard",
                        "sub", "u", "roles", List.of("qa-lead"), "exp", now + 300));

                // Hit 1: HTTP 500; Hit 2: empty keys {}; Hit 3: valid JWKS; Hit 4: unknown kid within 30s
                assertEquals(401, get(http, port, "/api/results", "Bearer " + rsaJwt).statusCode());
                assertEquals(401, get(http, port, "/api/results", "Bearer " + rsaJwt).statusCode());
                assertEquals(200, get(http, port, "/api/results", "Bearer " + rsaJwt).statusCode());
                assertEquals(401, get(http, port, "/api/results", "Bearer " + unknownKidJwt).statusCode());
                assertEquals(200, get(http, port, "/api/results", "Bearer " + rsaJwt).statusCode());

                // Token without kid header against inline JWKS provider (covers kid == null branch)
                Base64.Encoder b64 = Base64.getUrlEncoder().withoutPadding();
                String hdrNoKid = b64.encodeToString("{\"alg\":\"RS256\"}".getBytes(StandardCharsets.UTF_8));
                String payNoKid = b64.encodeToString(DashboardJson.stringify(Map.of(
                        "iss", "https://auth.shaft.local", "aud", "shaft-dashboard",
                        "sub", "u", "roles", List.of("qa-lead"), "exp", now + 300)).getBytes(StandardCharsets.UTF_8));
                Signature sig = Signature.getInstance("SHA256withRSA");
                sig.initSign(rsaPair.getPrivate());
                sig.update((hdrNoKid + "." + payNoKid).getBytes(StandardCharsets.US_ASCII));
                String noKidJwt = hdrNoKid + "." + payNoKid + "." + b64.encodeToString(sig.sign());

                Path inlineCfg = temp.resolve("auth-oidc-nokid.json");
                Files.writeString(inlineCfg, DashboardJson.pretty(Map.of(
                        "issuer", "https://auth.shaft.local",
                        "audience", "shaft-dashboard",
                        "jwks", validJwks,
                        "roleMapping", Map.of("qa-lead", "ADMIN"))), StandardCharsets.UTF_8);
                DashboardServer noKidServer = new DashboardServer(
                        repo, "127.0.0.1", "oidc", inlineCfg, new WorkspaceRegistry(temp.resolve("ws-nokid.json")));
                int noKidPort = noKidServer.start(0);
                try {
                    assertEquals(200, get(http, noKidPort, "/api/results", "Bearer " + noKidJwt).statusCode());
                } finally {
                    noKidServer.stop();
                }

                // Closed port triggers IOException in fetchJwks
                jwksServer.stop(0);
                DashboardServer closedServer = new DashboardServer(
                        repo, "127.0.0.1", "oidc", authCfg, new WorkspaceRegistry(temp.resolve("ws-closed.json")));
                int closedPort = closedServer.start(0);
                try {
                    assertEquals(401, get(http, closedPort, "/api/results", "Bearer " + rsaJwt).statusCode());
                } finally {
                    closedServer.stop();
                }
            } finally {
                server.stop();
            }
        } finally {
            jwksServer.stop(0);
        }
    }
}
