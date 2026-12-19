package com.shaft.heal.internal;

import com.shaft.heal.HealingConfiguration;
import org.openqa.selenium.OutputType;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Comparator;
import java.util.List;
import java.util.Set;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

public class VisualEvidenceServiceTest {
    private static HealingConfiguration config(Path historyPath, boolean visualEnabled) {
        return new HealingConfiguration(
                0.75,
                0.10,
                Set.of("accessibility", "label", "test-id", "stable-id-name", "semantic", "dom-fingerprint"),
                List.of("data-testid"),
                true,
                historyPath,
                10,
                Duration.ofDays(30),
                visualEnabled,
                false,
                false);
    }

    @Test
    public void saveReferenceWritesPngUnderNormalizedHistoryParent() throws Exception {
        Path temp = Files.createTempDirectory("shaft-visual-evidence-");
        try {
            WebElement element = mock(WebElement.class);
            when(element.getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[]{1, 2, 3});
            Path historyPath = temp.resolve("nested/sub/../history.json");
            VisualEvidenceService service = new VisualEvidenceService(config(historyPath, true));

            String saved = service.saveReference("key-1", element);
            Path savedPath = Path.of(saved);
            Assert.assertTrue(Files.isRegularFile(savedPath));
            Assert.assertEquals(savedPath.getFileName().toString(), "key-1.png");
            Assert.assertEquals(savedPath.getParent(), temp.resolve("nested/visual"));
            Assert.assertEquals(Files.readAllBytes(savedPath), new byte[]{1, 2, 3});
        } finally {
            try (var paths = Files.walk(temp)) {
                paths.sorted(Comparator.reverseOrder()).forEach(path -> {
                    try {
                        Files.deleteIfExists(path);
                    } catch (Exception ignored) {
                        // Best-effort temp cleanup.
                    }
                });
            }
        }
    }

    @Test
    public void saveReferenceReturnsEmptyWhenVisualDisabled() {
        WebElement element = mock(WebElement.class);
        VisualEvidenceService service = new VisualEvidenceService(config(Path.of("history.json"), false));
        Assert.assertEquals(service.saveReference("key-2", element), "");
    }

    @Test
    public void saveReferenceReturnsEmptyWhenHistoryPathHasNoParent() {
        WebElement element = mock(WebElement.class);
        Path root = Path.of("").toAbsolutePath().getRoot();
        VisualEvidenceService service = new VisualEvidenceService(config(root, true));
        Assert.assertEquals(service.saveReference("key-3", element), "");
    }

    @Test
    public void saveReferenceReturnsEmptyWhenScreenshotFails() throws Exception {
        Path temp = Files.createTempDirectory("shaft-visual-evidence-err-");
        try {
            WebElement element = mock(WebElement.class);
            when(element.getScreenshotAs(OutputType.BYTES)).thenThrow(new WebDriverException("boom"));
            VisualEvidenceService service = new VisualEvidenceService(config(temp.resolve("history.json"), true));
            Assert.assertEquals(service.saveReference("key-4", element), "");
        } finally {
            try (var paths = Files.walk(temp)) {
                paths.sorted(Comparator.reverseOrder()).forEach(path -> {
                    try {
                        Files.deleteIfExists(path);
                    } catch (Exception ignored) {
                        // Best-effort temp cleanup.
                    }
                });
            }
        }
    }
}
