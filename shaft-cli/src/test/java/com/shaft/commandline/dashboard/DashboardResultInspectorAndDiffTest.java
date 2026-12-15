package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardResultInspectorAndDiffTest {

    @Test
    void inspectsAllureResultsDiffsRunsAndExportsMarkdownAndCsv(@TempDir Path repo) throws Exception {
        Path currentAllure = repo.resolve("allure-results");
        Files.createDirectories(currentAllure);
        Files.writeString(currentAllure.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"fullName\":\"demo.AuthTest.loginTest\",\"status\":\"passed\",\"start\":100,\"stop\":350}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"checkoutTest\",\"fullName\":\"demo.ShopTest.checkoutTest\",\"status\":\"failed\",\"statusDetails\":{\"message\":\"NoSuchElementException: locator missing\"}}",
                StandardCharsets.UTF_8);

        Path archAllure = repo.resolve("target/run-archive/20261214-010000-000-all-web/allure-results");
        Files.createDirectories(archAllure);
        Files.writeString(archAllure.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"fullName\":\"demo.AuthTest.loginTest\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);
        Files.writeString(archAllure.resolve("2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"checkoutTest\",\"fullName\":\"demo.ShopTest.checkoutTest\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);

        DashboardResultInspector inspector = new DashboardResultInspector(repo);
        Map<String, Object> inspected = inspector.inspect(null, "failed", "locator", 1, 10);
        @SuppressWarnings("unchecked")
        Map<String, Object> al = (Map<String, Object>) inspected.get("allure");
        assertEquals(2, al.get("total"));
        assertEquals(1, al.get("filteredTotal"));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> items = (List<Map<String, Object>>) al.get("items");
        assertEquals(1, items.size());
        assertEquals(List.of("LOCATOR_NOT_FOUND"), items.get(0).get("classificationTags"));

        Map<String, Object> diff = inspector.diffRuns("20261214-010000-000-all-web", "current");
        assertEquals(1, ((List<?>) diff.get("fixed")).size());
        assertEquals(1, ((List<?>) diff.get("regressions")).size());

        DashboardResultInspector.ExportPayload md = inspector.exportSummary(null, "md");
        assertTrue(md.fileName().startsWith("shaft-results-"));
        assertTrue(md.body().contains("# SHAFT Test Results Summary"));
        assertTrue(md.body().contains("checkoutTest"));

        DashboardResultInspector.ExportPayload csv = inspector.exportSummary(null, "csv");
        assertTrue(csv.body().contains("status,className,testName"));
        assertTrue(csv.body().contains("LOCATOR_NOT_FOUND"));

        Path surefireDir = Files.createDirectories(repo.resolve("target/surefire-reports"));
        Files.writeString(surefireDir.resolve("TEST-demo.AuthTest.xml"), """
                <testsuite name="Auth" tests="2" failures="1" errors="0" skipped="0" time="1.2">
                  <testcase classname="demo.AuthTest" name="okTest" time="0.2"/>
                  <testcase classname="demo.AuthTest" name="badTest" time="1.0">
                    <failure message="AssertionError: expected true"/>
                  </testcase>
                </testsuite>
                """, StandardCharsets.UTF_8);
        Map<String, Object> withSurefire = inspector.inspect();
        assertTrue(Boolean.TRUE.equals(((Map<?, ?>) withSurefire.get("surefire")).get("hasResults")));
        String allureSummary = inspector.formatClassificationSummary(surefireDir, currentAllure);
        assertTrue(allureSummary.contains("LOCATOR_NOT_FOUND"));
        String surefireOnlySummary = inspector.formatClassificationSummary(surefireDir, repo.resolve("no-allure"));
        assertTrue(surefireOnlySummary.contains("surefire"));
        assertTrue(DashboardResultInspector.isSafeAttachmentFilename("shot.png"));
        org.junit.jupiter.api.Assertions.assertFalse(DashboardResultInspector.isSafeAttachmentFilename("../outside.txt"));
        org.junit.jupiter.api.Assertions.assertFalse(DashboardResultInspector.isSafeAttachmentFilename("key.pem"));
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                () -> inspector.exportSummary(null, "xml"));
    }
}
