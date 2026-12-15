package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpAllureEvidenceHelperTest {

    @Test
    void inspectsNestedStepsAndFiltersScreenshotsAndAssertionEvidence(@TempDir Path temp) throws Exception {
        Path resultsDir = Files.createDirectories(temp.resolve("allure-results"));
        Path screenshotFile = resultsDir.resolve("shot-1-attachment.png");
        Path evidenceFile = resultsDir.resolve("ev-1-attachment.html");
        Files.writeString(screenshotFile, "png-bytes", StandardCharsets.UTF_8);
        Files.writeString(evidenceFile, "<div>Assert Card</div>", StandardCharsets.UTF_8);

        Files.writeString(resultsDir.resolve("test-1-result.json"), """
                {
                  "name": "checkoutFlow",
                  "fullName": "com.example.CheckoutTest.checkoutFlow",
                  "status": "failed",
                  "statusDetails": { "message": "Expected total to equal $42" },
                  "steps": [
                    {
                      "name": "Click Pay Button",
                      "status": "passed",
                      "attachments": [
                        { "name": "Screenshot - Click Pay", "type": "image/png", "source": "shot-1-attachment.png" }
                      ],
                      "steps": [
                        {
                          "name": "Assert Total Displayed",
                          "status": "failed",
                          "attachments": [
                            { "name": "Screenshot - Assert_Total", "type": "image/png", "source": "shot-1-attachment.png" },
                            { "name": "assertion-evidence.html", "type": "text/html", "source": "ev-1-attachment.html" }
                          ]
                        }
                      ]
                    }
                  ],
                  "attachments": [
                    { "name": "traversal", "type": "text/plain", "source": "../../etc/passwd" }
                  ]
                }
                """, StandardCharsets.UTF_8);

        Files.writeString(resultsDir.resolve("test-2-result.json"), """
                {
                  "name": "loginFlow",
                  "fullName": "com.example.LoginTest.loginFlow",
                  "status": "passed",
                  "steps": []
                }
                """, StandardCharsets.UTF_8);

        McpAllureEvidenceHelper.AllureEvidenceSummary summary = McpAllureEvidenceHelper.inspectResults(
                resultsDir, "checkout", "failed", "assertion-evidence.html");
        assertEquals(2, summary.totalTests());
        assertEquals(1, summary.passed());
        assertEquals(1, summary.failed());
        assertEquals(1, summary.tests().size());

        McpAllureEvidenceHelper.TestEvidence test = summary.tests().getFirst();
        assertEquals("checkoutFlow", test.name());
        assertEquals("Expected total to equal $42", test.statusMessage());
        assertTrue(test.attachments().isEmpty(), "filtered out unrelated traversal attachment");
        McpAllureEvidenceHelper.StepEvidence nested = test.steps().getFirst().subSteps().getFirst();
        assertEquals(1, nested.attachments().size());
        assertEquals("assertion-evidence.html", nested.attachments().getFirst().name());
        assertTrue(nested.attachments().getFirst().exists());
        assertEquals(evidenceFile.toAbsolutePath().normalize().toString(),
                nested.attachments().getFirst().resolvedPath());

        McpAllureEvidenceHelper.AllureEvidenceSummary unfiltered = McpAllureEvidenceHelper.inspectResults(
                resultsDir, "checkout", null, null);
        McpAllureEvidenceHelper.AttachmentEntry traversal = unfiltered.tests().getFirst().attachments().getFirst();
        assertEquals(null, traversal.resolvedPath(), "path traversal outside resultsDir must be rejected");
        assertEquals(false, traversal.exists());
    }

    @Test
    void doctorServiceAutoDiscoversLatestResultsAndValidatesMissingWorkspaceResults(@TempDir Path temp)
            throws Exception {
        DoctorService doctor = new DoctorService(McpWorkspacePolicy.of(temp), new McpDoctorRemediationService());
        assertThrows(IllegalArgumentException.class,
                () -> doctor.inspectAllureEvidence(null, null, null, null));
        assertThrows(IllegalArgumentException.class,
                () -> doctor.generateAllureReport(null, null, true));

        Path resultsDir = Files.createDirectories(temp.resolve("target/allure-results"));
        Files.writeString(resultsDir.resolve("case-result.json"), """
                {
                  "name": "smoke",
                  "fullName": "com.example.Smoke.smoke",
                  "status": "passed",
                  "steps": [
                    {
                      "name": "Screenshot step",
                      "status": "passed",
                      "attachments": [
                        { "name": "Screenshot - Assert_Title", "type": "image/png", "source": "missing.png" }
                      ]
                    }
                  ]
                }
                """, StandardCharsets.UTF_8);

        McpAllureEvidenceHelper.AllureEvidenceSummary inspected =
                doctor.inspectAllureEvidence(null, null, null, "Screenshot - Assert_");
        assertEquals(1, inspected.totalTests());
        assertEquals(1, inspected.passed());
        assertEquals(1, inspected.tests().size());
        assertEquals(1, inspected.tests().getFirst().steps().getFirst().attachments().size());
    }

    @Test
    void generateReportRequiresNonEmptyResultDirsAndAggregatesMultipleDirs(@TempDir Path temp) throws Exception {
        assertThrows(IllegalArgumentException.class,
                () -> McpAllureEvidenceHelper.generateReport(List.of(), null, true));
        Path r1 = Files.createDirectories(temp.resolve("r1/allure-results"));
        Path r2 = Files.createDirectories(temp.resolve("r2/allure-results"));
        Files.writeString(r1.resolve("a-result.json"),
                "{\"name\":\"A\",\"fullName\":\"A\",\"status\":\"passed\",\"steps\":[]}", StandardCharsets.UTF_8);
        Files.writeString(r2.resolve("b-result.json"),
                "{\"name\":\"B\",\"fullName\":\"B\",\"status\":\"broken\",\"steps\":[]}", StandardCharsets.UTF_8);
        Files.writeString(r2.resolve("bad-result.json"), "{not-json", StandardCharsets.UTF_8);

        McpAllureEvidenceHelper.AllureEvidenceSummary multi = McpAllureEvidenceHelper.inspectMultipleResults(
                List.of(r1, r2, temp.resolve("missing")));
        assertEquals(2, multi.totalTests());
        assertEquals(1, multi.passed());
        assertEquals(1, multi.broken());
        assertEquals(2, multi.tests().size());

        Path fakeHtml = temp.resolve("single-report/AllureReport.html");
        Files.createDirectories(fakeHtml.getParent());
        Files.writeString(fakeHtml, "<html>single</html>", StandardCharsets.UTF_8);
        var singleReport = McpAllureEvidenceHelper.generateReport(List.of(r1), null, true, dir -> fakeHtml);
        assertEquals(fakeHtml.toAbsolutePath().normalize().toString(), singleReport.get("reportPath"));
        assertEquals(0, singleReport.get("mergedFiles"));

        Path multiOut = temp.resolve("multi-report-out");
        var multiReport = McpAllureEvidenceHelper.generateReport(List.of(r1, r2), multiOut, false, staged -> {
            try {
                Path gen = Files.createDirectories(staged.getParent().resolve("gen"));
                Path html = gen.resolve("AllureReport.html");
                Files.writeString(html, "<html>batch</html>", StandardCharsets.UTF_8);
                return html;
            } catch (java.io.IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertEquals(multiOut.resolve("AllureReport.html").toAbsolutePath().normalize().toString(),
                multiReport.get("reportPath"));
        assertEquals(3, multiReport.get("mergedFiles"));

        Files.writeString(r1.resolve("skip-result.json"),
                "{\"name\":\"S\",\"fullName\":\"S\",\"status\":\"skipped\"}", StandardCharsets.UTF_8);
        var skippedSummary = McpAllureEvidenceHelper.inspectResults(r1, "other", null, null);
        assertEquals(1, skippedSummary.skipped());
        assertEquals(0, skippedSummary.tests().size());
        assertThrows(IllegalArgumentException.class,
                () -> McpAllureEvidenceHelper.inspectResults(temp.resolve("no-such-dir"), null, null, null));

        var emptyStep = new McpAllureEvidenceHelper.StepEvidence("s", "passed", null, null);
        assertTrue(emptyStep.attachments().isEmpty());
        assertTrue(emptyStep.subSteps().isEmpty());
        var emptyTest = new McpAllureEvidenceHelper.TestEvidence("t", "f", "passed", null, null, null);
        assertTrue(emptyTest.steps().isEmpty());
        assertTrue(emptyTest.attachments().isEmpty());
        var emptySummary = new McpAllureEvidenceHelper.AllureEvidenceSummary("d", 0, 0, 0, 0, 0, null);
        assertTrue(emptySummary.tests().isEmpty());
    }
}
