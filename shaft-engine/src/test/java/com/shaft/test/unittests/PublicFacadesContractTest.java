package com.shaft.test.unittests;

import com.shaft.gui.driver.PlaywrightSessionFacade;
import com.shaft.gui.driver.SemanticLocatorFacade;
import com.shaft.listeners.TestNGListener;
import com.shaft.listeners.internal.ExecutionLifecycleHelper;
import com.shaft.properties.PropertyCatalog;
import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.tools.io.EngineReportingFacade;
import com.shaft.tools.io.internal.AllureManager;
import com.shaft.tools.io.internal.ProjectStructureManager;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

public class PublicFacadesContractTest {

    @AfterMethod(alwaysRun = true)
    public void resetProperties() {
        PropertyCatalog.clearForCurrentThread();
    }

    @Test
    public void playwrightSessionFacadeHandlesUnboundThreadCleanly() {
        try (PlaywrightSessionFacade.SessionHandle handle = PlaywrightSessionFacade.detachSession()) {
            if (handle != null) {
                handle.close();
            }
        }
        PlaywrightSessionFacade.bindSession(null);
        PlaywrightSessionFacade.clearSession();
        Assert.assertNull(PlaywrightSessionFacade.detachSession());
    }

    @Test
    public void semanticLocatorFacadeCoversBuilderEvidenceAndOutcome() {
        SemanticLocatorFacade.EvidenceHandle evidence = SemanticLocatorFacade.EvidenceHandle.builder()
                .role("button", "Save", 1)
                .accessibleName("Save", 1)
                .label("Save", 1)
                .testId("save-btn", 1)
                .id("save", 1)
                .name("saveBtn", 1)
                .css("#save", 1)
                .xpath("//*[@id='save']", 1)
                .inspectionNotes("unique save button")
                .build();

        Assert.assertEquals(evidence.role(), "button");
        Assert.assertEquals(evidence.accessibleName(), "Save");
        Assert.assertEquals(evidence.label(), "Save");
        Assert.assertNotNull(evidence.visibleText());
        Assert.assertEquals(evidence.testId(), "save-btn");
        Assert.assertEquals(evidence.id(), "save");
        Assert.assertEquals(evidence.name(), "saveBtn");
        Assert.assertEquals(evidence.inspectionNotes(), "unique save button");
        Assert.assertTrue(evidence.hasSemanticSignal());

        SemanticLocatorFacade.Outcome outcome = SemanticLocatorFacade.resolve(evidence);
        Assert.assertFalse(outcome.ambiguous());
        Assert.assertTrue(outcome.resolution().isPresent());
        Assert.assertTrue(outcome.preferredCaptureStrategy().isPresent());

        SemanticLocatorFacade.EvidenceHandle fromForest = SemanticLocatorFacade.evidenceFromAriaForest(
                List.of(new SemanticLocatorFacade.AriaElementNode("button", "Submit", List.of())),
                "button",
                "Submit");
        Assert.assertTrue(fromForest.hasSemanticSignal());
        Assert.assertFalse(SemanticLocatorFacade.isMaskedSecret("Save"));
        Assert.assertFalse(SemanticLocatorFacade.isMaskedSecret(null));
        Assert.assertEquals(SemanticLocatorFacade.ariaRoleEnumName("button"), "BUTTON");
        Assert.assertNull(SemanticLocatorFacade.ariaRoleEnumName(null));
    }

    @Test
    public void propertyCatalogExposesAndRestoresCatalogAndThreadLocalState() throws IOException {
        Assert.assertTrue(PropertiesHelper.ensurePropertiesInitialized());
        PropertyCatalog.initializeProperties();
        var snapshot = PropertyCatalog.snapshotThreadLocal();
        Path tempDir = Files.createTempDirectory("shaft-prop-catalog-");
        try {
            Assert.assertFalse(PropertyCatalog.list(null, null).isEmpty());
            Assert.assertNotNull(PropertyCatalog.validate(tempDir, null, null, null, null, null));
            Assert.assertNotNull(PropertyCatalog.effective(tempDir, null, Map.of()));
            Assert.assertNotNull(PropertyCatalog.profiles(tempDir));
            Assert.assertNotNull(PropertyCatalog.initSecrets(tempDir));

            PropertyCatalog.configureAiProvider("ollama", "qwen");
            PropertyCatalog.configureAiProvider("openai", "gpt");
            PropertyCatalog.setWebHeadlessExecution(true);
            Assert.assertTrue(PropertyCatalog.webHeadlessExecution());
            PropertyCatalog.setWebTargetBrowserName("chrome");
            Assert.assertEquals(PropertyCatalog.webTargetBrowserName(), "chrome");
            PropertyCatalog.setDisableCache(false);
            PropertyCatalog.setPlaywrightBrowserName("chromium");
            PropertyCatalog.configureMobileWebEmulation("chrome", true, false, "Pixel 7", 0, 0, 0, "");
            PropertyCatalog.configureMobileNative("Android", "http://127.0.0.1:4723", "14", "emulator", "UiAutomator2", "", "", "", "", "");
            Assert.assertEquals(PropertyCatalog.mobilePlatformName(), "Android");
            Assert.assertNotNull(PropertyCatalog.mobileToolchainDefaults());
            PropertyCatalog.clearThreadLocal();
        } finally {
            PropertyCatalog.restoreThreadLocal(snapshot);
            Files.walk(tempDir).sorted(java.util.Comparator.reverseOrder()).forEach(path -> {
                try {
                    Files.deleteIfExists(path);
                } catch (IOException ignored) {
                    // temp dir cleanup best-effort
                }
            });
        }
    }

    @Test
    public void engineReportingFacadeAndAiAgentBootstrapDelegateSafely() {
        try (MockedStatic<AllureManager> allure = Mockito.mockStatic(AllureManager.class);
             MockedStatic<ExecutionLifecycleHelper> lifecycle = Mockito.mockStatic(ExecutionLifecycleHelper.class)) {
            EngineReportingFacade.openAllureReportAfterExecution();
            allure.verify(AllureManager::openAllureReportAfterExecution);

            TestNGListener.engineSetupAiAgent();
            lifecycle.verify(() -> ExecutionLifecycleHelper.engineSetup(ProjectStructureManager.RunType.AI_AGENT));
        }

        Assert.assertNotNull(EngineReportingFacade.networkSnapshot());
        Assert.assertNotNull(EngineReportingFacade.mcpDeviceProfile("chrome"));
        Assert.assertNotNull(EngineReportingFacade.mcpDeviceProfile(null, "chrome"));
        Assert.assertNotNull(EngineReportingFacade.mobileMetadata(null, false));
        EngineReportingFacade.recordTraceEvent("test", "noop", "passed", "target", null, "ok", null, Map.of(), List.of());
        Assert.expectThrows(IOException.class, () -> EngineReportingFacade.extractTraceArchiveEntry(
                Path.of("missing-archive.zip"), "trace.json", Path.of("target/out.json"), 1024L));
    }
}
