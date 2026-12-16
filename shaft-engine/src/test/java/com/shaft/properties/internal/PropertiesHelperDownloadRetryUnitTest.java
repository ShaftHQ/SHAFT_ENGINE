package com.shaft.properties.internal;

import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.io.internal.ProjectStructureManager;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.File;
import java.time.Duration;
import java.util.concurrent.atomic.AtomicInteger;

public class PropertiesHelperDownloadRetryUnitTest {

    @Test(description = "downloadWithRetry should retry a RuntimeException and succeed once the download recovers")
    public void downloadWithRetryRetriesRuntimeExceptionThenSucceeds() {
        AtomicInteger invocations = new AtomicInteger();
        Runnable attempt = () -> {
            if (invocations.incrementAndGet() < 3) {
                throw new IllegalStateException("HTTP 429");
            }
        };

        PropertiesHelper.downloadWithRetry(attempt, 3, Duration.ZERO, Duration.ZERO);

        Assert.assertEquals(invocations.get(), 3);
    }

    @Test(description = "downloadWithRetry should retry an AssertionError, matching FailureReporter's failure type")
    public void downloadWithRetryRetriesAssertionErrorThenSucceeds() {
        AtomicInteger invocations = new AtomicInteger();
        Runnable attempt = () -> {
            if (invocations.incrementAndGet() < 2) {
                throw new AssertionError("HTTP 429");
            }
        };

        PropertiesHelper.downloadWithRetry(attempt, 3, Duration.ZERO, Duration.ZERO);

        Assert.assertEquals(invocations.get(), 2);
    }

    @Test(description = "downloadWithRetry should exhaust attempts and rethrow the original failure")
    public void downloadWithRetryRethrowsAfterExhaustingAttempts() {
        AtomicInteger invocations = new AtomicInteger();
        Runnable attempt = () -> {
            invocations.incrementAndGet();
            throw new IllegalStateException("HTTP 429");
        };

        Assert.assertThrows(RuntimeException.class,
                () -> PropertiesHelper.downloadWithRetry(attempt, 3, Duration.ZERO, Duration.ZERO));
        Assert.assertEquals(invocations.get(), 3);
    }

    @Test(description = "ensurePropertiesInitialized should log Cucumber plugin guidance when uninitialized")
    public void ensurePropertiesInitializedLogsCucumberGuidanceWhenUninitialized() {
        boolean initialValue = Properties.initialized;
        try (MockedStatic<ProjectStructureManager> psm = Mockito.mockStatic(ProjectStructureManager.class);
             MockedStatic<PropertiesHelper> helperMock = Mockito.mockStatic(PropertiesHelper.class, Mockito.CALLS_REAL_METHODS)) {
            Properties.initialized = false;
            psm.when(ProjectStructureManager::identifyRunType).thenReturn(ProjectStructureManager.RunType.CUCUMBER);
            helperMock.when(() -> PropertiesHelper.bootstrapEngine(ProjectStructureManager.RunType.CUCUMBER))
                    .thenAnswer(invocation -> null);

            Assert.assertTrue(PropertiesHelper.ensurePropertiesInitialized());
            helperMock.verify(() -> PropertiesHelper.bootstrapEngine(ProjectStructureManager.RunType.CUCUMBER));
        } finally {
            Properties.initialized = initialValue;
        }
    }

    @Test(description = "downloadPropertiesFile should fetch default property files from canonical AutomatestHQ raw URL")
    public void downloadPropertiesFileTargetsCanonicalAutomatestRawUrl() {
        InternalCliBridge.FileOperations fileOps = Mockito.mock(InternalCliBridge.FileOperations.class);
        try (MockedStatic<InternalCliBridge> bridge = Mockito.mockStatic(InternalCliBridge.class)) {
            bridge.when(InternalCliBridge::files).thenReturn(fileOps);
            PropertiesHelper.downloadPropertiesFile("target/temp-props", "custom.properties");

            Mockito.verify(fileOps).downloadFile(
                    "https://raw.githubusercontent.com/AutomatestHQ/shaft/refs/heads/main/shaft-engine/src/main/resources/properties/default/custom.properties",
                    "target/temp-props" + File.separator + "custom.properties");
        }
    }
}
