package com.shaft.tools.io.internal;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.ElementAssertions;
import com.shaft.gui.element.internal.interaction.ClickStrategies;
import com.shaft.gui.element.internal.interaction.ElementClassifier;
import com.shaft.gui.element.internal.interaction.ElementKind;
import com.shaft.properties.internal.Properties;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.VisualComparisonOptions;
import com.shaft.validation.internal.NativeValidationsBuilder;
import com.shaft.validation.internal.ValidationsExecutor;
import com.shaft.validation.internal.VisualValidationsBuilder;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.InvalidElementStateException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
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
        Map<String, String> existingFlagsEnv = new HashMap<>();
        existingFlagsEnv.put("NODE_OPTIONS", "--no-warnings");
        AllureManager.applyAllureNodeHeapLimit(existingFlagsEnv, 6144);
        Assert.assertEquals(existingFlagsEnv.get("NODE_OPTIONS"), "--no-warnings --max-old-space-size=6144");
        AllureManager.applyAllureNodeHeapLimit(null, 4096);
        AllureManager.applyAllureNodeHeapLimit(env, 0);
        AllureManager.pruneAccumulatedReports(null, 2);
        Assert.assertFalse(AllureManager.isProvisionedAllureCliPresent("99.99.99-nonexistent"));
        Assert.assertTrue(AllureManager.getProvisionedAllureCliJs("3.0.0").contains("cli.js"));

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
        try {
            SHAFT.Validations.assertThat().object("ok").isEqualTo("ok")
                    .withCustomReportMessage(abortCustomMessage());
        } catch (IllegalStateException expected) {
            // Expected interruption after terminal deferring (#8276).
        }
        var drained = ValidationsExecutor.drainPendingDeferredWarnings();
        Assert.assertEquals(drained.size(), 1, drained.toString());
        Assert.assertTrue(ValidationsExecutor.drainPendingDeferredWarnings().isEmpty());
    }

    private static String abortCustomMessage() {
        throw new IllegalStateException("simulated abort before withCustomReportMessage");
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

        WebDriver webDriver = Mockito.mock(WebDriver.class);
        try {
            ClickStrategies.click(webDriver, disabledButton, classification, true, false, false);
            Assert.fail("expected disabled click refusal");
        } catch (InvalidElementStateException refused) {
            Assert.assertTrue(refused.getMessage().contains("disabled=\"true\""), refused.getMessage());
        }

        Assert.assertEquals(ElementClassifier.classifyDetailed(null).kind(), ElementKind.UNKNOWN);
        Assert.assertEquals(ClickStrategies.disabledClickMessage(null),
                "Refusing to click a disabled/readonly/aria-disabled element.");
        WebElement plainClickable = Mockito.mock(WebElement.class);
        Assert.assertEquals(ElementClassifier.describeDisabledSignals(
                ElementClassifier.classifyDetailed(plainClickable).signals()), "");
        ClickStrategies.click(webDriver, plainClickable,
                (ElementClassifier.Classification) null, false, false, false);
        Mockito.verify(plainClickable).click();
        SHAFT.Validations.assertThat().object("ok").isEqualTo("ok")
                .withCustomReportMessage("verified custom chain").perform();
    }

    @Test
    public void elementAssertionsBaselineKeyAndVisualBuilderApplyOptionsDelegateCleanly() {
        WebDriver driver = Mockito.mock(WebDriver.class);
        VisualValidationsBuilder directBuilder = new VisualValidationsBuilder(
                ValidationEnums.ValidationCategory.HARD_ASSERT, driver, By.id("hero"), false, new StringBuilder());
        VisualComparisonOptions opts = VisualComparisonOptions.create()
                .baselineKey("  hero_AR  ")
                .maxDiffPixels(8)
                .maxDiffPixelRatio(0.02)
                .mask(By.id("clock"));
        Assert.assertSame(directBuilder.applyOptions(opts).maxDiffPixels(8), directBuilder);
        Assert.assertSame(directBuilder.applyOptions(null), directBuilder);
        Assert.assertNotNull(new ValidationsExecutor(directBuilder));

        List<VisualComparisonOptions> recorded = new ArrayList<>();
        ElementAssertions assertions = new ElementAssertions() {
            @Override
            public ValidationsExecutor exists() {
                return null;
            }

            @Override
            public ValidationsExecutor doesNotExist() {
                return null;
            }

            @Override
            public ValidationsExecutor matchesReferenceImage() {
                return null;
            }

            @Override
            public ValidationsExecutor matchesReferenceImage(ValidationEnums.VisualValidationEngine visualValidationEngine) {
                return null;
            }

            @Override
            public ValidationsExecutor doesNotMatchReferenceImage() {
                return null;
            }

            @Override
            public ValidationsExecutor doesNotMatchReferenceImage(ValidationEnums.VisualValidationEngine visualValidationEngine) {
                return null;
            }

            @Override
            public NativeValidationsBuilder attribute(String attribute) {
                return null;
            }

            @Override
            public NativeValidationsBuilder domAttribute(String domAttribute) {
                return null;
            }

            @Override
            public NativeValidationsBuilder domProperty(String domProperty) {
                return null;
            }

            @Override
            public NativeValidationsBuilder property(String domProperty) {
                return null;
            }

            @Override
            public ValidationsExecutor isSelected() {
                return null;
            }

            @Override
            public ValidationsExecutor isChecked() {
                return null;
            }

            @Override
            public ValidationsExecutor isVisible() {
                return null;
            }

            @Override
            public ValidationsExecutor isEnabled() {
                return null;
            }

            @Override
            public ValidationsExecutor isNotSelected() {
                return null;
            }

            @Override
            public ValidationsExecutor isNotChecked() {
                return null;
            }

            @Override
            public ValidationsExecutor isHidden() {
                return null;
            }

            @Override
            public ValidationsExecutor isDisabled() {
                return null;
            }

            @Override
            public NativeValidationsBuilder text() {
                return null;
            }

            @Override
            public NativeValidationsBuilder textTrimmed() {
                return null;
            }

            @Override
            public NativeValidationsBuilder cssProperty(String elementCssProperty) {
                return null;
            }

            @Override
            public ValidationsExecutor matchesScreenshot(VisualComparisonOptions captured) {
                recorded.add(captured);
                return null;
            }
        };

        VisualComparisonOptions shared = VisualComparisonOptions.create().baselineKey("initial_key");
        assertions.matchesReferenceImage(shared);
        assertions.matchesReferenceImage("locale_ar", shared);
        assertions.matchesReferenceImageWhenStable(shared);
        Assert.assertEquals(recorded.size(), 3);
        Assert.assertEquals(recorded.get(0).getBaselineKey(), "initial_key");
        Assert.assertEquals(recorded.get(1).getBaselineKey(), "locale_ar");
        Assert.assertEquals(shared.getBaselineKey(), "initial_key");

        SHAFT.Properties.reporting.set().flakeProfilerEnabled(true);
        FlakeProfiler.reset();
        try {
            FlakeProfiler.startTest(null);
            FlakeProfiler.recordAction(FlakeProfiler.ActionSample.of("locator", "click")
                    .target("By.xpath: //*[@resource-id='a' or @name='b']")
                    .durationMillis(3500)
                    .locatorLookupCount(1)
                    .successful(true));
            FlakeProfiler.finishTest(null, "PASSED");
            String json = FlakeProfiler.buildSummaryJson();
            Assert.assertTrue(json.contains("suspectedUnionXpath"), json);
            Assert.assertTrue(json.contains("slowUnionXpathActions"), json);
        } finally {
            FlakeProfiler.reset();
        }
    }
}
