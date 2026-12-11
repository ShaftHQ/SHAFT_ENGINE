package com.shaft.properties.internal;

import com.shaft.gui.internal.image.VisualBaselinesManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.image.BufferedImage;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PropertyCatalogServiceTest {

    @Test
    void loadsCatalogFiltersAndComputesLevenshteinSuggestions() {
        List<PropertyCatalogService.PropertyEntry> loaded = PropertyCatalogService.loadCatalog();
        assertTrue(loaded.size() >= 450, "Expected full @Key catalog, got " + loaded.size());
        List<PropertyCatalogService.PropertyEntry> all = PropertyCatalogService.list(null, null);
        assertEquals(loaded.size(), all.size());
        assertTrue(all.stream().anyMatch(e -> "targetBrowserName".equals(e.key())));
        assertEquals(2, PropertyCatalogService.levenshtein("headlessExecution", "headlesExecuton"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void validatesTyposTypesPlaintextSecretsProfilesAndTargetMatrix(@TempDir Path temp) throws Exception {
        Path propsDir = Files.createDirectories(temp.resolve("src/main/resources/properties"));
        Files.writeString(propsDir.resolve("WebCapabilities.properties"), """
                headlessExecuton=true
                headlessExecution=notABoolean
                apiAccessToken=super-secret-value
                """, StandardCharsets.UTF_8);
        Path staging = Files.createDirectories(propsDir.resolve("staging"));
        Files.writeString(staging.resolve("custom.properties"), "targetBrowserName=firefox\n", StandardCharsets.UTF_8);

        Map<String, Object> validation = PropertyCatalogService.validate(
                temp, "staging", "web", "local", "Android", "bs://app");
        assertFalse((Boolean) validation.get("passed"));
        List<PropertyCatalogService.ValidationFinding> findings =
                (List<PropertyCatalogService.ValidationFinding>) validation.get("findings");
        assertTrue(findings.stream().anyMatch(f -> "UNKNOWN_PROPERTY_KEY".equals(f.code())
                && f.suggestion().contains("headlessExecution")));
        assertTrue(findings.stream().anyMatch(f -> "INVALID_BOOLEAN_VALUE".equals(f.code())));
        assertTrue(findings.stream().anyMatch(f -> "PLAINTEXT_SECRET".equals(f.code())));
        assertTrue(findings.stream().anyMatch(f -> "INVALID_TARGET_COMBINATION".equals(f.code())));

        Map<String, Object> init = PropertyCatalogService.initSecrets(temp);
        assertTrue((Boolean) init.get("createdExample"));
        assertTrue((Boolean) init.get("updatedGitignore"));
        assertTrue(Files.readString(temp.resolve(".gitignore")).contains("secrets.properties"));

        Map<String, Object> effective = PropertyCatalogService.effective(
                temp, "staging", Map.of("targetBrowserName", "edge", "browserStack.accessKey", "secret123"));
        Map<String, Map<String, Object>> effMap = (Map<String, Map<String, Object>>) effective.get("effective");
        assertEquals("edge", effMap.get("targetBrowserName").get("value"));
        assertEquals("***REDACTED***", effMap.get("browserStack.accessKey").get("value"));
    }

    @Test
    void listsAcceptsAndRejectsVisualBaselines(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("dynamicObjectRepository"));
        writeSolidPng(repo.resolve("loginButton.png"), Color.BLACK);
        writeSolidPng(repo.resolve("loginButton_actual.png"), Color.WHITE);
        writeSolidPng(repo.resolve("loginButton_diff.png"), Color.RED);

        List<VisualBaselinesManager.VisualDiffEntry> diffs = VisualBaselinesManager.listDiffs(temp);
        assertEquals(1, diffs.size());
        assertEquals("loginButton", diffs.getFirst().key());
        assertEquals("2x2", diffs.getFirst().dimensions());
        assertEquals(1.0, diffs.getFirst().mismatchRatio());

        Map<String, Object> accepted = VisualBaselinesManager.resolve(temp, "accept", List.of("loginButton"), false);
        assertEquals(1, accepted.get("resolvedCount"));
        assertFalse(Files.exists(repo.resolve("loginButton_diff.png")));
        BufferedImage updated = ImageIO.read(repo.resolve("loginButton.png").toFile());
        assertEquals(Color.WHITE.getRGB(), updated.getRGB(0, 0));
    }

    private static void writeSolidPng(Path dest, Color color) throws Exception {
        BufferedImage img = new BufferedImage(2, 2, BufferedImage.TYPE_INT_ARGB);
        for (int y = 0; y < 2; y++) {
            for (int x = 0; x < 2; x++) {
                img.setRGB(x, y, color.getRGB());
            }
        }
        ImageIO.write(img, "png", dest.toFile());
    }
}
