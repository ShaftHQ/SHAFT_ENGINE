package com.shaft.tools.io.internal;

import com.shaft.driver.SHAFT;
import org.apache.logging.log4j.Level;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Pattern;

class ExecutionSummaryReportV2UnitTest {

    @TempDir
    Path tempDir;

    private String previousSummaryFolder;
    private boolean previousOpenSummary;
    private String previousVerbosity;
    private String previousNoColorProp;

    @BeforeEach
    void savePropertiesAndReset() {
        ExecutionSummaryReport.reset();
        previousSummaryFolder = SHAFT.Properties.paths.executionSummaryReport();
        previousOpenSummary = SHAFT.Properties.reporting.openExecutionSummaryReportAfterExecution();
        previousVerbosity = SHAFT.Properties.reporting.consoleVerbosity();
        previousNoColorProp = System.getProperty("shaft.noColor");

        SHAFT.Properties.reporting.set().openExecutionSummaryReportAfterExecution(false);
        SHAFT.Properties.paths.set().executionSummaryReport(tempDir.toAbsolutePath() + "/");
    }

    @AfterEach
    void restoreProperties() {
        ExecutionSummaryReport.reset();
        if (previousSummaryFolder != null) {
            SHAFT.Properties.paths.set().executionSummaryReport(previousSummaryFolder);
        }
        SHAFT.Properties.reporting.set().openExecutionSummaryReportAfterExecution(previousOpenSummary);
        if (previousVerbosity != null) {
            SHAFT.Properties.reporting.set().consoleVerbosity(previousVerbosity);
        }
        if (previousNoColorProp == null) {
            System.clearProperty("shaft.noColor");
        } else {
            System.setProperty("shaft.noColor", previousNoColorProp);
        }
    }

    @Test
    void zeroTestRunProducesSelfContainedOfflineHtmlJsonAndMarkdownSidecars() throws Exception {
        long now = System.currentTimeMillis();
        ExecutionSummaryReport.generateExecutionSummaryReport(0, 0, 0, now - 1200L, now);

        Path latestHtml = tempDir.resolve("latest.html");
        Path jsonFile = tempDir.resolve("execution-summary.json");
        Path mdFile = tempDir.resolve("execution-summary.md");

        Assertions.assertTrue(Files.isRegularFile(latestHtml));
        Assertions.assertTrue(Files.isRegularFile(jsonFile));
        Assertions.assertTrue(Files.isRegularFile(mdFile));

        String html = Files.readString(latestHtml, StandardCharsets.UTF_8);
        Assertions.assertTrue(html.contains("<!DOCTYPE html>"));
        Assertions.assertFalse(Pattern.compile("<script[^>]+src=\"https?://", Pattern.CASE_INSENSITIVE).matcher(html).find());
        Assertions.assertFalse(Pattern.compile("<link[^>]+href=\"https?://", Pattern.CASE_INSENSITIVE).matcher(html).find());

        JsonNode root = JsonMapper.builder().build().readTree(jsonFile);
        Assertions.assertEquals("2.0", root.path("schemaVersion").asText());
        Assertions.assertEquals(0, root.path("summary").path("total").asInt());
        Assertions.assertEquals(0, root.path("summary").path("healedCount").asInt());
        Assertions.assertTrue(root.path("cases").isArray());
        Assertions.assertEquals(0, root.path("cases").size());
    }

    @Test
    void mixedRunEscapesXssPayloadsAndCapturesForensicsHealsAndLatency() throws Exception {
        String xssSuite = "com.example.<script>alert(1)</script>Suite";
        String xssName = "testLogin<img src=x onerror=alert(1)>";
        String errorText = "AssertionError: Expected <Confirmed> but found <Pending>";

        ExecutionSummaryReport.recordCaseStart("com.example.CheckoutTests", "shouldCompleteOrder");
        ExecutionSummaryReport.recordHealedLocator(
                "CheckoutPage.java:42", "By.id: pay-old", "By.cssSelector: [data-testid='pay-now']", 0.94);

        ExecutionSummaryReport.casesDetailsIncrement(new ExecutionSummaryReport.CaseSummaryRecord(
                "TMS-1", "CheckoutSuite", "com.example.CheckoutTests", "shouldCompleteOrder",
                "Checkout completes cleanly", "PASSED", 140L, "", "", "", "", "NONE",
                List.of(), "javascript:alert(1)", 1, "mvn test -Dtest=com.example.CheckoutTests#shouldCompleteOrder"));
        ExecutionSummaryReport.casesDetailsIncrement(
                "TMS-2", xssSuite, xssName, "", errorText,
                ExecutionSummaryReport.StatusIcon.FAILED.getValue() + "FAILED", "BUG-99\"onclick=\"alert(1)");
        ExecutionSummaryReport.casesDetailsIncrement(new ExecutionSummaryReport.CaseSummaryRecord(
                "TMS-3", "AuthSuite", "com.example.AuthTests", "ssoSkipped",
                "SSO Skipped", "SKIPPED", 15L, "", "Staging maintenance", "", "", "NONE",
                List.of(), "", 0, "mvn test -Dtest=com.example.AuthTests#ssoSkipped"));

        ExecutionSummaryReport.validationsIncrement(CheckpointStatus.PASS);
        ExecutionSummaryReport.validationsIncrement(CheckpointStatus.FAIL);

        long now = System.currentTimeMillis();
        ExecutionSummaryReport.generateExecutionSummaryReport(1, 1, 1, now - 5_000L, now);

        String html = Files.readString(tempDir.resolve("latest.html"), StandardCharsets.UTF_8);
        Assertions.assertFalse(html.contains("<script>alert(1)</script>"));
        Assertions.assertFalse(html.contains("href=\"javascript:alert(1)\""));
        Assertions.assertFalse(html.contains("<img src=x onerror=alert(1)>"));
        Assertions.assertTrue(html.contains("&lt;script&gt;alert(1)&lt;/script&gt;"));
        Assertions.assertTrue(html.contains("Healed Locators (Action Recommended)"));
        Assertions.assertTrue(html.contains("By.cssSelector: [data-testid=&#39;pay-now&#39;]")
                || html.contains("By.cssSelector: [data-testid='pay-now']"));
        Assertions.assertTrue(html.contains("Expected: Confirmed | Actual: Pending"));
        Assertions.assertTrue(html.contains("mvn test -Dtest="));

        JsonNode root = JsonMapper.builder().build().readTree(tempDir.resolve("execution-summary.json"));
        Assertions.assertEquals(3, root.path("summary").path("total").asInt());
        Assertions.assertEquals(1, root.path("summary").path("healedCount").asInt());
        Assertions.assertEquals(140L, root.path("summary").path("p95DurationMs").asLong());
        Assertions.assertEquals("ASSERTION_MISMATCH", root.path("cases").get(1).path("doctorCauseCategory").asText());

        String md = Files.readString(tempDir.resolve("execution-summary.md"), StandardCharsets.UTF_8);
        Assertions.assertTrue(md.contains("### Failures & Focused Reruns"));
        Assertions.assertTrue(md.contains("### Healed Locators (Action Recommended)"));
        Assertions.assertTrue(md.contains("CheckoutPage.java:42"));
    }

    @Test
    void triageDigestAndSummaryStripAnsiUnderNoColorAndMinimalVerbosityIsSelectable() {
        System.setProperty("shaft.noColor", "true");
        String summary = ReportManagerHelper.prepareExecutionSummaryMessage("2", "2", "0", "0", true);
        Assertions.assertFalse(summary.contains("\u001B["));
        Assertions.assertTrue(summary.contains("Passed: 2"));

        ExecutionSummaryReport.CaseSummaryRecord failed = new ExecutionSummaryReport.CaseSummaryRecord(
                "", "ApiSuite", "com.example.ApiTest", "getOrder", "getOrder",
                "FAILED", 250L, "", "TimeoutException: 504 Gateway Timeout",
                "TimeoutException: 504 Gateway Timeout", "", "TIMEOUT_NETWORK_5XX",
                List.of(), "", 0, "mvn test -Dtest=com.example.ApiTest#getOrder");
        ExecutionSummaryReport.HealedLocatorRecord healed = new ExecutionSummaryReport.HealedLocatorRecord(
                "CartPage.java:19", "By.id: old", "By.id: new", 0.91, "- old\n+ new");

        String digest = ReportManagerHelper.prepareEndOfRunTriageDigest(
                List.of(failed), List.of(healed), "file:///tmp/latest.html", true);
        Assertions.assertFalse(digest.contains("\u001B["));
        Assertions.assertTrue(digest.contains("[TIMEOUT_NETWORK_5XX]"));
        Assertions.assertTrue(digest.contains("mvn test -Dtest=com.example.ApiTest#getOrder"));
        Assertions.assertTrue(digest.contains("CartPage.java:19"));

        SHAFT.Properties.reporting.set().consoleVerbosity("minimal");
        Assertions.assertEquals("minimal", ReportManagerHelper.consoleVerbosityMode());
        ReportManagerHelper.createLogEntry("minimal-mode-entry", Level.INFO);

        SHAFT.Properties.reporting.set().consoleVerbosity("standard");
        ExecutionSummaryReport.reset();
        ExecutionSummaryReport.recordHealedLocator("Ignored.java:1", "", "", 0.5);
        ExecutionSummaryReport.casesDetailsIncrement(null);
        ExecutionSummaryReport.recordCaseStart("com.example.Suite", "slowCase");
        ExecutionSummaryReport.casesDetailsIncrement("T1", "Suite", "slowCase", "", "", "RETRIED_PASSED", "");
        ExecutionSummaryReport.casesDetailsIncrement(new ExecutionSummaryReport.CaseSummaryRecord(
                "T2", "Suite", "com.example.Suite", "minCase", "minCase", "PASSED",
                70_000L, "", "", "", "", "NONE", List.of("Step 1"), "data:text/html,bad", 0, ""));
        ExecutionSummaryReport.generateExecutionSummaryReport(2, 0, 0, System.currentTimeMillis() - 75_000L, System.currentTimeMillis());
    }
}
