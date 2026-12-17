package com.shaft.listeners.internal;

import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.ReportManagerHelper;
import io.restassured.RestAssured;
import io.restassured.specification.RequestSpecification;
import org.apache.logging.log4j.Level;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.Test;

public class UpdateCheckerUnitTest {
    @Test
    public void unavailableGitHubShouldOnlyLogAtDebugLevel() {
        RuntimeException lookupFailure = new RuntimeException("GitHub unavailable");

        try (MockedStatic<ReportManager> report = Mockito.mockStatic(ReportManager.class);
             MockedStatic<ReportManagerHelper> reportManager = Mockito.mockStatic(ReportManagerHelper.class)) {
            UpdateChecker.check(() -> {
                throw lookupFailure;
            });

            report.verify(() -> ReportManager.logDiscrete("Checking for SHAFT engine updates."));
            report.verifyNoMoreInteractions();
            reportManager.verify(() -> ReportManagerHelper.logDiscrete(
                    "Engine update check was not completed because GitHub is unavailable.", Level.DEBUG));
            reportManager.verify(() -> ReportManagerHelper.logDiscrete(lookupFailure, Level.DEBUG));
            reportManager.verifyNoMoreInteractions();
        }
    }

    @Test
    public void outdatedVersionShouldLogCanonicalAutomatestReleasesUrl() {
        PropertiesHelper.initialize();

        try (MockedStatic<ReportManager> report = Mockito.mockStatic(ReportManager.class);
             MockedStatic<ReportManagerHelper> reportManager = Mockito.mockStatic(ReportManagerHelper.class)) {
            UpdateChecker.check(() -> "999.99.99991231");

            report.verify(() -> ReportManager.logDiscrete("Checking for SHAFT engine updates."));
            ArgumentCaptor<String> messageCaptor = ArgumentCaptor.forClass(String.class);
            reportManager.verify(() -> ReportManagerHelper.logImportantEntry(messageCaptor.capture(), Mockito.eq(Level.WARN)));
            Assert.assertTrue(messageCaptor.getValue().contains("https://github.com/AutomatestHQ/shaft/releases/latest"),
                    messageCaptor.getValue());
        }
    }

    @Test
    public void getLatestVersionFromGitHubShouldQueryCanonicalAutomatestReleasesEndpoint() {
        RequestSpecification spec = Mockito.mock(RequestSpecification.class, Mockito.RETURNS_DEEP_STUBS);

        try (MockedStatic<RestAssured> restAssured = Mockito.mockStatic(RestAssured.class)) {
            restAssured.when(RestAssured::given).thenReturn(spec);
            Mockito.when(spec.baseUri("https://api.github.com/")
                    .and()
                    .basePath("repos/AutomatestHQ/shaft/releases/")
                    .when()
                    .get("latest")
                    .thenReturn()
                    .body()
                    .jsonPath()
                    .getString("name")).thenReturn("10.4.20261213");

            Assert.assertEquals(UpdateChecker.getLatestVersionFromGitHub(), "10.4.20261213");
        }
    }

    @Test
    public void newerReleaseCandidateShouldNotBeReportedAsOutdated() {
        Assert.assertFalse(UpdateChecker.isCurrentVersionOutdated("10.2.20260609", "10.2.20260605"));
    }

    @Test
    public void olderReleaseShouldBeReportedAsOutdated() {
        Assert.assertTrue(UpdateChecker.isCurrentVersionOutdated("10.2.20260601", "10.2.20260605"));
    }

    @Test
    public void matchingReleaseShouldNotBeReportedAsOutdated() {
        Assert.assertFalse(UpdateChecker.isCurrentVersionOutdated("10.2.20260605", "10.2.20260605"));
    }
}
