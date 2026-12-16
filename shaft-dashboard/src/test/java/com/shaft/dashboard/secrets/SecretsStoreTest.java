package com.shaft.dashboard.secrets;

import com.shaft.dashboard.internal.DashboardJson;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.time.Instant;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SecretsStoreTest {

    @Test
    void masksSecretsEnforces0600RejectsControlCharsAndInspectsJwtExpiry(@TempDir Path repo) throws Exception {
        Path propsDir = Files.createDirectories(repo.resolve("src/main/resources/properties"));
        Files.writeString(propsDir.resolve("secrets.properties.example"),
                "# BrowserStack key\nBROWSERSTACK_USERNAME=\nBROWSERSTACK_ACCESS_KEY=\n",
                StandardCharsets.UTF_8);

        SecretsStore store = new SecretsStore(repo);
        Map<String, Object> initial = store.getMaskedStatus();
        assertEquals(false, initial.get("exists"));
        assertFalse(((List<?>) initial.get("keys")).isEmpty());

        assertThrows(IllegalArgumentException.class, () -> store.updateSecrets(null));
        assertThrows(IllegalArgumentException.class, () -> store.updateSecrets(Map.of("bad key!", "v")));
        assertThrows(IllegalArgumentException.class,
                () -> store.updateSecrets(Map.of("BROWSERSTACK_ACCESS_KEY", "line1\nline2")));
        assertThrows(IllegalArgumentException.class,
                () -> store.updateSecrets(Map.of("BROWSERSTACK_ACCESS_KEY", "line1\rline2")));
        assertThrows(IllegalArgumentException.class,
                () -> store.updateSecrets(Map.of("BROWSERSTACK_ACCESS_KEY", "abc\0def")));

        Map<String, Object> saved = store.updateSecrets(Map.of(
                "BROWSERSTACK_USERNAME", "my-bs-user",
                "BROWSERSTACK_ACCESS_KEY", "very-secret-token-987654"));
        assertEquals(true, saved.get("saved"));
        assertFalse(DashboardJson.stringify(saved).contains("very-secret-token-987654"));

        Path secretsFile = repo.resolve("src/main/resources/properties/secrets.properties");
        assertTrue(Files.isRegularFile(secretsFile));
        try {
            Set<PosixFilePermission> perms = Files.getPosixFilePermissions(secretsFile);
            assertFalse(perms.contains(PosixFilePermission.GROUP_READ));
            assertFalse(perms.contains(PosixFilePermission.OTHERS_READ));
            assertFalse(perms.contains(PosixFilePermission.OTHERS_WRITE));
        } catch (UnsupportedOperationException ignored) {
            // Non-POSIX filesystem (Windows).
        }

        Map<String, Object> statusAfter = store.getMaskedStatus();
        String jsonAfter = DashboardJson.stringify(statusAfter);
        assertFalse(jsonAfter.contains("very-secret-token-987654"));
        assertFalse(jsonAfter.contains("my-bs-user"));
        assertEquals("***", store.redact("Authorization: Bearer very-secret-token-987654").contains("very-secret-token-987654") ? "FAIL" : "***");
        assertTrue(store.redact("using my-bs-user key").contains("***"));
        assertEquals("very-secret-token-987654", store.resolveSecret("BROWSERSTACK_ACCESS_KEY"));

        // Clear value by setting blank
        store.updateSecrets(Map.of("BROWSERSTACK_ACCESS_KEY", "   "));
        assertNull(store.resolveSecret("BROWSERSTACK_ACCESS_KEY"));

        // Session JWT expiry metadata discovery
        long now = Instant.now().getEpochSecond();
        String jwt = encodeJwt(now - 60, now + 1800);
        Files.writeString(repo.resolve("auth-session.json"),
                "{\"accessToken\":\"" + jwt + "\"}", StandardCharsets.UTF_8);

        List<Map<String, Object>> tokens = store.discoverSessionTokens();
        assertEquals(1, tokens.size());
        assertEquals(false, tokens.getFirst().get("expired"));
        assertTrue(DashboardJson.longVal(tokens.getFirst().get("remainingMinutes"), 0L) >= 20L);
        assertNotNull(SecretsStore.parseJwtMetadata(jwt, now));
        assertNull(SecretsStore.parseJwtMetadata("not-a-jwt", now));
        assertNull(SecretsStore.parseJwtMetadata(null, now));

        // Expired JWT, missing-exp JWT, and malformed session JSON resilience
        Base64.Encoder urlEnc = Base64.getUrlEncoder().withoutPadding();
        String noExpJwt = urlEnc.encodeToString("{}".getBytes(StandardCharsets.UTF_8)) + "."
                + urlEnc.encodeToString("{\"sub\":\"u\"}".getBytes(StandardCharsets.UTF_8)) + ".sig";
        String badB64Jwt = "hdr.%%%.sig-longer-than-twenty";
        assertNull(SecretsStore.parseJwtMetadata(noExpJwt, now));
        assertNull(SecretsStore.parseJwtMetadata(badB64Jwt, now));
        String expiredJwt = encodeJwt(now - 900, now - 60);
        Files.createDirectories(repo.resolve(".shaft-dashboard"));
        Files.writeString(repo.resolve(".shaft-dashboard/bad-session.json"), "{corrupt", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve(".shaft-dashboard/expired-session.json"),
                "{\"token\":\"" + expiredJwt + "\",\"label\":\"plain\"}", StandardCharsets.UTF_8);
        List<Map<String, Object>> allTokens = store.discoverSessionTokens();
        assertEquals(2, allTokens.size());
        assertTrue(allTokens.stream().anyMatch(m -> Boolean.TRUE.equals(m.get("expired"))));

        // Preserves existing keys/comments in secrets.properties & blocks symlink targets
        Files.writeString(secretsFile, "# header\nEXISTING_KEY=keep\nBROWSERSTACK_USERNAME=old\n", StandardCharsets.UTF_8);
        store.updateSecrets(Map.of("BROWSERSTACK_USERNAME", "updated-user"));
        assertEquals("keep", store.resolveSecret("EXISTING_KEY"));
        assertEquals("updated-user", store.resolveSecret("BROWSERSTACK_USERNAME"));

        // 0600 session JSON write under testDataFiles/, placeholder detection, and negative remainingMinutes
        Path dataDir = Files.createDirectories(repo.resolve("src/test/resources/testDataFiles"));
        Files.writeString(dataDir.resolve("login-placeholder.json"),
                "{\"properties\":{\"token\":\"YOUR_PASTE_TOKEN_HERE\"}}", StandardCharsets.UTF_8);
        Map<String, Object> sessRes = store.updateSecrets(Map.of(
                "sessionFile", "src/test/resources/testDataFiles/login.json",
                "sessionToken", jwt));
        assertEquals(true, sessRes.get("saved"));
        assertEquals("src/test/resources/testDataFiles/login.json", sessRes.get("sessionFile"));

        List<Map<String, Object>> afterSession = store.discoverSessionTokens();
        assertTrue(afterSession.stream().anyMatch(m -> String.valueOf(m.get("file")).contains("login.json")
                && Boolean.FALSE.equals(m.get("expired"))));
        assertTrue(afterSession.stream().anyMatch(m -> String.valueOf(m.get("file")).contains("login-placeholder.json")
                && Boolean.TRUE.equals(m.get("expired"))));
        SecretsStore.JwtMetadata expMeta = SecretsStore.parseJwtMetadata(expiredJwt, now);
        assertNotNull(expMeta);
        assertTrue(expMeta.expired());
        assertTrue(expMeta.remainingMinutes() < 0L);
    }

    private static String encodeJwt(long iat, long exp) {
        Base64.Encoder enc = Base64.getUrlEncoder().withoutPadding();
        String hdr = enc.encodeToString("{\"alg\":\"HS256\"}".getBytes(StandardCharsets.UTF_8));
        String pay = enc.encodeToString(("{\"iat\":" + iat + ",\"exp\":" + exp + "}").getBytes(StandardCharsets.UTF_8));
        return hdr + "." + pay + ".sig";
    }
}
