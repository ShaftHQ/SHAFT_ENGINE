package com.shaft.gui.internal.image;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.image.BufferedImage;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class VisualBaselinesManagerTest {

    @Test
    void listsAndAcceptsSpecificVisualBaseline(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("dynamicObjectRepository/checkout"));
        writeSolidPng(repo.resolve("loginButton.png"), Color.BLACK);
        writeSolidPng(repo.resolve("loginButton_actual.png"), Color.WHITE);
        writeSolidPng(repo.resolve("loginButton_diff.png"), Color.RED);
        writeSolidPng(repo.resolve("missingActual_diff.png"), Color.RED);

        List<VisualBaselinesManager.VisualDiffEntry> diffs = VisualBaselinesManager.listDiffs(temp);
        assertEquals(2, diffs.size());
        assertEquals("checkout/loginButton", diffs.getFirst().key());
        assertEquals("2x2", diffs.getFirst().dimensions());
        assertEquals(1.0, diffs.getFirst().mismatchRatio());

        Map<String, Object> accepted = VisualBaselinesManager.resolve(
                temp, "accept", List.of("checkout/loginButton", "checkout/missingActual"), false);
        assertEquals(1, accepted.get("resolvedCount"));
        assertEquals(1, accepted.get("unresolvedCount"));
        assertFalse(Files.exists(repo.resolve("loginButton_diff.png")));
        assertTrue(Files.exists(repo.resolve("missingActual_diff.png")));
        BufferedImage updated = ImageIO.read(repo.resolve("loginButton.png").toFile());
        assertEquals(Color.WHITE.getRGB(), updated.getRGB(0, 0));
    }

    @Test
    void rejectsAllPendingDiffsAndValidatesUnsupportedAction(@TempDir Path temp) throws Exception {
        Path allure = Files.createDirectories(temp.resolve("allure-results"));
        writeSolidPng(allure.resolve("heroBanner-actual.png"), Color.BLUE);
        writeSolidPng(allure.resolve("heroBanner-diff.png"), Color.RED);

        List<VisualBaselinesManager.VisualDiffEntry> diffs = VisualBaselinesManager.listDiffs(temp);
        assertEquals(1, diffs.size());
        assertEquals(-1.0, diffs.getFirst().mismatchRatio());

        Map<String, Object> rejected = VisualBaselinesManager.resolve(temp, "reject", null, true);
        assertEquals(1, rejected.get("resolvedCount"));
        assertFalse(Files.exists(allure.resolve("heroBanner-actual.png")));
        assertFalse(Files.exists(allure.resolve("heroBanner-diff.png")));
        assertTrue(VisualBaselinesManager.listDiffs(temp).isEmpty());

        assertThrows(IllegalArgumentException.class,
                () -> VisualBaselinesManager.resolve(temp, "archive", List.of(), false));
    }

    @Test
    void handlesCorruptDimensionMismatchDuplicateAndTargetedReject(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("dynamicObjectRepository"));
        writeSolidPng(repo.resolve("card.png"), Color.BLACK);
        BufferedImage largerActual = new BufferedImage(3, 2, BufferedImage.TYPE_INT_ARGB);
        largerActual.setRGB(0, 0, Color.GREEN.getRGB());
        ImageIO.write(largerActual, "png", repo.resolve("card_actual.png").toFile());
        writeSolidPng(repo.resolve("card_diff.png"), Color.RED);
        writeSolidPng(repo.resolve("card-diff.png"), Color.YELLOW);

        Path targetAllure = Files.createDirectories(temp.resolve("target/allure-results"));
        Files.writeString(targetAllure.resolve("corrupt_diff.png"), "not-a-png", java.nio.charset.StandardCharsets.UTF_8);
        writeSolidPng(targetAllure.resolve("onlyActual_actual.png"), Color.CYAN);
        Files.writeString(targetAllure.resolve("onlyActual_diff.png"), "bad-diff", java.nio.charset.StandardCharsets.UTF_8);

        List<VisualBaselinesManager.VisualDiffEntry> diffs = VisualBaselinesManager.listDiffs(temp);
        assertEquals(3, diffs.size());
        VisualBaselinesManager.VisualDiffEntry card = diffs.stream().filter(d -> "card".equals(d.key())).findFirst().orElseThrow();
        VisualBaselinesManager.VisualDiffEntry corrupt = diffs.stream().filter(d -> "corrupt".equals(d.key())).findFirst().orElseThrow();
        VisualBaselinesManager.VisualDiffEntry onlyActual = diffs.stream().filter(d -> "onlyActual".equals(d.key())).findFirst().orElseThrow();
        assertTrue(card.mismatchRatio() > 0.0);
        assertEquals("unknown", corrupt.dimensions());
        assertEquals("2x2", onlyActual.dimensions());
        assertEquals(-1.0, onlyActual.mismatchRatio());

        Map<String, Object> rejectCard = VisualBaselinesManager.resolve(temp, "reject", List.of("card"), false);
        assertEquals(1, rejectCard.get("resolvedCount"));
        assertFalse(Files.exists(repo.resolve("card_actual.png")));
        assertFalse(Files.exists(repo.resolve("card-diff.png")));
        assertTrue(Files.exists(repo.resolve("card_diff.png")));
    }

    @Test
    void auditsOrphanedAndDuplicateVersionedBaselines(@TempDir Path temp) throws Exception {
        Path androidRoot = Files.createDirectories(temp.resolve("src/main/resources/dynamicObjectRepository/ANDROID"));
        Path android16 = Files.createDirectories(androidRoot.resolve("16_0"));
        writeSolidPng(androidRoot.resolve("activeHash.png"), Color.BLACK);
        writeSolidPng(android16.resolve("activeHash.png"), Color.BLACK);
        writeSolidPng(androidRoot.resolve("orphanHash.png"), Color.GRAY);
        writeSolidPng(android16.resolve("orphanHash_actual.png"), Color.WHITE);
        writeSolidPng(android16.resolve("orphanHash_diff.png"), Color.RED);
        writeSolidPng(android16.resolve("orphanHash_shutterbug.png"), Color.BLUE);

        VisualBaselinesManager.BaselineHygieneReport report = VisualBaselinesManager.auditBaselines(
                temp, Set.of("activeHash"));
        assertEquals(3, report.totalBaselines());
        assertEquals(
                List.of("src/main/resources/dynamicObjectRepository/ANDROID/16_0/activeHash.png"),
                report.duplicateVersionedBaselines());
        assertEquals(
                List.of("src/main/resources/dynamicObjectRepository/ANDROID/orphanHash.png"),
                report.orphanedBaselines());

        VisualBaselinesManager.BaselineHygieneReport noKeyReport = VisualBaselinesManager.auditBaselines(temp, Set.of());
        assertTrue(noKeyReport.orphanedBaselines().isEmpty());
        assertEquals(1, noKeyReport.duplicateVersionedBaselines().size());

        String hex64 = "a".repeat(64);
        writeSolidPng(androidRoot.resolve(hex64 + "_chrome_linux.png"), Color.GREEN);
        writeSolidPng(androidRoot.resolve("exactKey.png"), Color.WHITE);
        Set<String> mixedKeys = new java.util.LinkedHashSet<>();
        mixedKeys.add(null);
        mixedKeys.add("   ");
        mixedKeys.add("ANDROID/activeHash.png");
        mixedKeys.add(hex64);
        mixedKeys.add("exactKey.png");
        VisualBaselinesManager.BaselineHygieneReport hexReport =
                VisualBaselinesManager.auditBaselines(temp, mixedKeys);
        assertEquals(List.of(
                        "src/main/resources/dynamicObjectRepository/ANDROID/16_0/activeHash.png",
                        "src/main/resources/dynamicObjectRepository/ANDROID/orphanHash.png"),
                hexReport.orphanedBaselines());

        VisualBaselinesManager.BaselineHygieneReport nullReport =
                new VisualBaselinesManager.BaselineHygieneReport(null, null, 0);
        assertTrue(nullReport.orphanedBaselines().isEmpty());
        assertTrue(nullReport.duplicateVersionedBaselines().isEmpty());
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
