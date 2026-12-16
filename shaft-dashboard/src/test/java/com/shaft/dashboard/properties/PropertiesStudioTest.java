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

    @Test
    void handlesSymlinkedRepoRootAndBlocksSymlinkedParentEscapeForNewFiles(@TempDir Path base) throws Exception {
        Path realRepo = Files.createDirectories(base.resolve("real-repo"));
        Path propsDir = Files.createDirectories(realRepo.resolve("src/main/resources/properties"));
        Files.writeString(propsDir.resolve("custom.properties"), "headlessExecution=false\n", StandardCharsets.UTF_8);
        Path outsideDir = Files.createDirectories(base.resolve("outside-dir"));

        try {
            Path symlinkRepo = base.resolve("link-repo");
            Files.createSymbolicLink(symlinkRepo, realRepo);
            PropertiesStudio symlinkStudio = new PropertiesStudio(symlinkRepo);
            Path resolved = symlinkStudio.resolveSafePropertyFile("src/main/resources/properties/custom.properties");
            assertEquals(propsDir.resolve("custom.properties").toRealPath(), resolved);

            Map<String, Object> symlinkUpdate = symlinkStudio.updateProperties(Map.of(
                    "file", "src/main/resources/properties/custom.properties",
                    "updates", Map.of("headlessExecution", "true")));
            assertEquals("src/main/resources/properties/custom.properties", symlinkUpdate.get("file"));

            Path escapingProfile = propsDir.resolve("escape-profile");
            Files.createSymbolicLink(escapingProfile, outsideDir);
            assertThrows(SecurityException.class, () -> symlinkStudio.resolveSafePropertyFile(
                    "src/main/resources/properties/escape-profile/Allure.properties"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation restricted on some filesystems.
        }

        // Additional merge/validation/removal coverage
        List<String> merged = PropertiesStudio.mergePreservingCommentsAndOrder(
                List.of("# hdr", "colonKey:old", "removeMe=bye", "keepMe=stay"),
                Map.of("colonKey", "updated", "addedKey", "newVal"),
                java.util.Set.of("removeMe"));
        assertTrue(merged.contains("colonKey:updated"));
        assertTrue(merged.contains("addedKey=newVal"));
        assertFalse(merged.stream().anyMatch(l -> l.startsWith("removeMe=")));
        assertThrows(IllegalArgumentException.class, () -> new PropertiesStudio(realRepo).updateProperties(Map.of(
                "file", "src/main/resources/properties/custom.properties",
                "updates", Map.of("  ", "val"))));
        assertThrows(IllegalArgumentException.class, () -> new PropertiesStudio(realRepo).updateProperties(Map.of(
                "file", "src/main/resources/properties/custom.properties")));
        assertThrows(IllegalArgumentException.class, () -> new PropertiesStudio(realRepo).updateProperties(Map.of(
                "file", "src/main/resources/properties/custom.properties",
                "updates", Map.of("bad key!", "v"))));

        // Malformed lines, values containing both '=' and ':', and removal-only update
        Path weirdProps = realRepo.resolve("src/main/resources/properties/Allure.properties");
        Files.writeString(weirdProps, "no_separator_line\na=1:2\nb:2=3\nremoveKey=gone\n", StandardCharsets.UTF_8);
        Map<String, Object> weirdListed = new PropertiesStudio(realRepo).listProperties();
        assertTrue(!weirdListed.isEmpty());
        Map<String, Object> remOnly = new PropertiesStudio(realRepo).updateProperties(Map.of(
                "file", "src/main/resources/properties/Allure.properties",
                "removals", List.of("removeKey")));
        assertTrue(Boolean.TRUE.equals(remOnly.get("saved")));
    }
}
