package com.shaft.dashboard.properties;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PropertiesStudioTest {

    @Test
    void preservesCommentsAndOrderingAndBlocksSecretsAndTraversal(@TempDir Path repo) throws Exception {
        Path propsDir = Files.createDirectories(repo.resolve("src/main/resources/properties"));
        Path custom = propsDir.resolve("custom.properties");
        String initial = String.join("\n",
                "# Top header comment",
                "! Secondary comment",
                "",
                "# Browser settings",
                "targetBrowserName=chrome",
                "headlessExecution=false",
                "",
                "# API flags",
                "capture.api.storeSecretsLocally=false",
                "retryMaximumNumberOfAttempts=0") + "\n";
        Files.writeString(custom, initial, StandardCharsets.UTF_8);

        // Also create a profile directory and test properties
        Path ciDir = Files.createDirectories(propsDir.resolve("ci"));
        Files.writeString(ciDir.resolve("TestNG.properties"), "# TestNG\nparallel=methods\n", StandardCharsets.UTF_8);

        PropertiesStudio studio = new PropertiesStudio(repo);
        Map<String, Object> listed = studio.listProperties();
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> files = Objects.requireNonNull((List<Map<String, Object>>) listed.get("files"));
        assertEquals(2, files.size());

        // Update existing key + non-secret boolean flag + append new key
        Map<String, Object> updated = studio.updateProperties(Map.of(
                "file", "src/main/resources/properties/custom.properties",
                "updates", Map.of(
                        "headlessExecution", "true",
                        "capture.api.storeSecretsLocally", "false",
                        "executionAddress", "local")));
        assertTrue(Boolean.TRUE.equals(updated.get("saved")));

        String savedText = Files.readString(custom, StandardCharsets.UTF_8);
        List<String> savedLines = Files.readAllLines(custom, StandardCharsets.UTF_8);
        assertEquals("# Top header comment", savedLines.get(0));
        assertEquals("! Secondary comment", savedLines.get(1));
        assertEquals("", savedLines.get(2));
        assertEquals("# Browser settings", savedLines.get(3));
        assertEquals("targetBrowserName=chrome", savedLines.get(4));
        assertEquals("headlessExecution=true", savedLines.get(5));
        assertTrue(savedText.contains("executionAddress=local"));

        // Secret keys rejected with IllegalArgumentException (maps to HTTP 400)
        for (String secretKey : List.of("smtp.password", "apiSecret", "github.token", "browserstack.accessKey", "MY_API_KEY")) {
            assertThrows(IllegalArgumentException.class, () -> studio.updateProperties(Map.of(
                    "file", "src/main/resources/properties/custom.properties",
                    "updates", Map.of(secretKey, "raw-val"))));
        }

        // Control chars rejected
        assertThrows(IllegalArgumentException.class, () -> studio.updateProperties(Map.of(
                "file", "src/main/resources/properties/custom.properties",
                "updates", Map.of("targetBrowserName", "chrome\nheadlessExecution=true"))));

        // Path traversal & non-tracked files rejected with SecurityException (maps to HTTP 403)
        assertThrows(SecurityException.class, () -> studio.updateProperties(Map.of(
                "file", "src/main/resources/properties/../../pom.xml",
                "updates", Map.of("a", "b"))));
        assertThrows(SecurityException.class, () -> studio.updateProperties(Map.of(
                "file", "src/main/resources/properties/secrets.properties",
                "updates", Map.of("a", "b"))));
        assertThrows(SecurityException.class, () -> studio.updateProperties(Map.of(
                "file", "pom.xml",
                "updates", Map.of("a", "b"))));

        // Verify symlinked property file rejected
        Path outside = repo.resolve("outside.properties");
        Files.writeString(outside, "a=1\n", StandardCharsets.UTF_8);
        try {
            Path link = propsDir.resolve("Allure.properties");
            Files.createSymbolicLink(link, outside);
            if (Files.isSymbolicLink(link)) {
                assertThrows(SecurityException.class, () -> studio.resolveSafePropertyFile(
                        "src/main/resources/properties/Allure.properties"));
            }
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation restricted on some filesystems.
        }
        assertFalse(Files.readString(custom, StandardCharsets.UTF_8).contains("raw-val"));
    }
}
