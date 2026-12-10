package com.shaft.tools.io.internal;

import com.shaft.driver.SHAFT;
import com.shaft.gui.element.internal.interaction.ClickStrategies;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.element.internal.interaction.ElementKind;
import com.shaft.properties.internal.Properties;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.VisualComparisonOptions;
import com.shaft.validation.internal.ValidationsExecutor;
import com.shaft.validation.internal.VisualValidationsBuilder;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.util.HashMap;
import java.util.Map;

public class AllureAndVisualOptionsUnitTest {
    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        Properties.clearForCurrentThread();
        ValidationsExecutor.drainPendingDeferredWarnings();
    }

    @Test
    public void allureRetentionAndCliHeapPropertiesAndHelpersRotateReportsAndInjectNodeOptions() throws Exception {
        Assert.assertEquals(SHAFT.Properties.allure.keepLatestReports(), 5);
        Assert.assertEquals(SHAFT.Properties.allure.cliMaxOldSpaceSizeMb(), 4096);

        SHAFT.Properties.allure.set().keepLatestReports(2).cliMaxOldSpaceSizeMb(8192);
        Assert.assertEquals(SHAFT.Properties.allure.keepLatestReports(), 2);
        Assert.assertEquals(SHAFT.Properties.allure.cliMaxOldSpaceSizeMb(), 8192);

        Map<String, String> env = new HashMap<>();
        AllureManager.applyAllureNodeHeapLimit(env, 8192);
        Assert.assertEquals(env.get("NODE_OPTIONS"), "--max-old-space-size=8192");
        AllureManager.applyAllureNodeHeapLimit(env, 4096);
        Assert.assertEquals(env.get("NODE_OPTIONS"), "--max-old-space-size=8192");

        Path dir = Files.createTempDirectory("shaft-allure-prune-test");
        try {
            for (int i = 1; i <= 4; i++) {
                Path report = dir.resolve("2026-12-10_00-00-0" + i + "-000_AllureReport.html");
                Files.writeString(report, "<html>" + i + "</html>");
                Files.setLastModifiedTime(report, FileTime.fromMillis(1_700_000_000_000L + i * 1_000L));
            }
            AllureManager.pruneAccumulatedReports(dir, 2);
            long remaining = Files.list(dir).count();
            Assert.assertEquals(remaining, 2L);
            Assert.assertTrue(Files.exists(dir.resolve("2026-12-10_00-00-04-000_AllureReport.html")));
            Assert.assertTrue(Files.exists(dir.resolve("2026-12-10_00-00-03-000_AllureReport.html")));
        } finally {
            try (var walk = Files.list(dir)) {
                for (Path p : walk.toList()) {
                    Files.deleteIfExists(p);
                }
            }
            Files.deleteIfExists(dir);
        }
    }

    @Test
    public void visualComparisonOptionsSupportsExplicitBaselineKeyAlongsideBudgetsAndMasks() {
        VisualComparisonOptions options = VisualComparisonOptions.create()
                .baselineKey("service_row_AR")
                .maxDiffPixels(12)
                .maxDiffPixelRatio(0.015)
                .mask(By.id("clock"));

        VisualComparisonOptions copied = options.copy();
        copied.baselineKey("service_row_EN");
        Assert.assertEquals(options.getBaselineKey(), "service_row_AR");
        Assert.assertEquals(copied.getBaselineKey(), "service_row_EN");
        Assert.assertEquals(copied.getMaxDiffPixels(), Integer.valueOf(12));
        Assert.assertEquals(copied.getMaxDiffPixelRatio(), Double.valueOf(0.015));
        Assert.assertEquals(copied.getMaskLocators().size(), 1);
        Assert.assertTrue(ValidationsExecutor.drainPendingDeferredWarnings().isEmpty());
    }

    @Test
    public void unperformedDeferredValidationIsTrackedAndDrainedAtTeardown() {
        ValidationsExecutor.drainPendingDeferredWarnings();
        var pending = SHAFT.Validations.assertThat().object("ok").isEqualTo("ok");
        if (Boolean.FALSE.booleanValue()) {
            pending.perform();
        }
        var drained = ValidationsExecutor.drainPendingDeferredWarnings();
        Assert.assertEquals(drained.size(), 1, drained.toString());
        Assert.assertTrue(ValidationsExecutor.drainPendingDeferredWarnings().isEmpty());
    }

    @Test
    public void disabledElementClassifierSurfacesActionableSignalsAndFastFailException() {
        WebElement disabledButton = Mockito.mock(WebElement.class);
        Mockito.when(disabledButton.getTagName()).thenReturn("button");
        Mockito.when(disabledButton.getDomAttribute("disabled")).thenReturn("true");
        Mockito.when(disabledButton.getDomAttribute("aria-disabled")).thenReturn("true");
        Mockito.when(disabledButton.getDomAttribute("class")).thenReturn("btn disabled");

        ElementClassifier.Classification classification = ElementClassifier.classifyDetailed(disabledButton);
        Assert.assertEquals(classification.kind(), ElementKind.DISABLED);
        String message = ClickStrategies.disabledClickMessage(classification.signals());
        Assert.assertTrue(message.contains("disabled=\"true\""), message);
        Assert.assertTrue(message.contains("aria-disabled=\"true\""), message);
        var fastFail = new ClickStrategies.DisabledElementClickException(message);
        Assert.assertTrue(fastFail.getMessage().contains("Refusing to click"), fastFail.getMessage());
    }
}
