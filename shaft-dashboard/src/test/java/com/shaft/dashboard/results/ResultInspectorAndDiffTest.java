package com.shaft.dashboard.results;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ResultInspectorAndDiffTest {

    @Test
    void inspectsAllureResultsDiffsRunsAndExportsMarkdownAndCsv(@TempDir Path repo, @TempDir Path scratch)
            throws Exception {
        Path currentAllure = repo.resolve("allure-results");
        Files.createDirectories(currentAllure);
        Files.writeString(currentAllure.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"fullName\":\"demo.AuthTest.loginTest\",\"status\":\"passed\",\"start\":100,\"stop\":350,"
                        + "\"attachments\":[{\"name\":\"shot\",\"type\":\"image/png\",\"source\":\"shot.png\"}],\"steps\":[{\"attachments\":[{\"source\":\"step.txt\"}]}]}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"checkoutTest\",\"fullName\":\"demo.ShopTest.checkoutTest\",\"status\":\"failed\",\"statusDetails\":{\"message\":\"NoSuchElementException: locator missing\",\"trace\":\"line1\\nBUG-42\"}}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("3-result.json"),
                "{\"uuid\":\"3\",\"name\":\"slowTest\",\"fullName\":\"demo.WaitTest.slowTest\",\"status\":\"broken\",\"statusDetails\":{\"message\":\"Timeout waiting\"}}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("4-result.json"),
                "{\"uuid\":\"4\",\"name\":\"skipTest\",\"fullName\":\"demo.MiscTest.skipTest\",\"status\":\"skipped\"}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("5-result.json"),
                "{\"uuid\":\"5\",\"name\":\"weirdTest\",\"fullName\":\"demo.MiscTest.weirdTest\",\"status\":\"failed\",\"statusDetails\":{\"message\":\"Mystery error\"}}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("bad-result.json"), "{broken", StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("c1-container.json"),
                "{\"children\":[\"1\",\"2\"],\"befores\":[{\"attachments\":[{\"name\":\"setup\",\"source\":\"before.json\",\"type\":\"application/json\"}]}],"
                        + "\"afters\":[{\"steps\":[{\"attachments\":[{\"source\":\"after.txt\"}]}]}]}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("shot.png"), "png", StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("cert.pem"), "pem", StandardCharsets.UTF_8);

        Path archAllure = repo.resolve("target/run-archive/20261214-010000-000-all-web/allure-results");
        Files.createDirectories(archAllure);
        Files.writeString(archAllure.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"fullName\":\"demo.AuthTest.loginTest\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);
        Files.writeString(archAllure.resolve("2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"checkoutTest\",\"fullName\":\"demo.ShopTest.checkoutTest\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);
        Files.writeString(archAllure.resolve("3-result.json"),
                "{\"uuid\":\"3\",\"name\":\"slowTest\",\"fullName\":\"demo.WaitTest.slowTest\",\"status\":\"broken\"}",
                StandardCharsets.UTF_8);
        Files.writeString(archAllure.resolve("6-result.json"),
                "{\"uuid\":\"6\",\"name\":\"removedTest\",\"fullName\":\"demo.OldTest.removedTest\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);

        ResultInspector inspector = new ResultInspector(repo);
        Map<String, Object> inspected = inspector.inspect(null, "failed", "locator", 1, 10);
        @SuppressWarnings("unchecked")
        Map<String, Object> al = (Map<String, Object>) inspected.get("allure");
        assertEquals(5, al.get("total"));
        assertEquals(1, al.get("filteredTotal"));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> items = (List<Map<String, Object>>) al.get("items");
        assertEquals(1, items.size());
        assertEquals(List.of("BUG-42", "LOCATOR_NOT_FOUND"), items.getFirst().get("classificationTags"));

        assertNotNull(inspector.inspect("", "passed", "", 1, 2));
        assertNotNull(inspector.inspect("", "broken", "wait", 1, 2));
        assertNotNull(inspector.inspect("", "skipped", "", 1, 2));
        assertNotNull(inspector.inspect("", "unclassified", "mystery", 1, 2));
        assertFalse(inspector.listArchives().isEmpty());

        Map<String, Object> diff = inspector.diffRuns("20261214-010000-000-all-web", "current");
        assertEquals(1, ((List<?>) diff.get("fixed")).size());
        assertEquals(1, ((List<?>) diff.get("regressions")).size());
        assertEquals(1, ((List<?>) diff.get("stillFailing")).size());
        assertEquals(1, ((List<?>) diff.get("removed")).size());
        assertEquals(2, ((List<?>) diff.get("newlyAdded")).size());
        assertThrows(IllegalArgumentException.class, () -> inspector.diffRuns("", "current"));

        ResultInspector.ExportPayload md = inspector.exportSummary(null, "md");
        assertTrue(md.fileName().startsWith("shaft-results-"));
        assertTrue(md.body().contains("# SHAFT Test Results Summary"));
        assertTrue(md.body().contains("checkoutTest"));

        ResultInspector.ExportPayload csv = inspector.exportSummary("20261214-010000-000-all-web", "csv");
        assertTrue(csv.body().contains("status,className,testName"));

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
        assertTrue(inspector.formatClassificationSummary(surefireDir, currentAllure).contains("LOCATOR_NOT_FOUND"));
        assertTrue(inspector.formatClassificationSummary(surefireDir, repo.resolve("no-allure")).contains("surefire"));

        assertTrue(ResultInspector.isSafeAttachmentFilename("shot.png"));
        assertFalse(ResultInspector.isSafeAttachmentFilename(null));
        assertFalse(ResultInspector.isSafeAttachmentFilename("../outside.txt"));
        assertFalse(ResultInspector.isSafeAttachmentFilename("cert.pem"));
        assertFalse(ResultInspector.isSafeAttachmentFilename("priv.key"));

        ResultInspector.AttachmentFile pngAtt = inspector.resolveAttachment("shot.png", null);
        assertTrue(pngAtt.isImage());
        assertEquals("image/png", pngAtt.contentType());
        assertThrows(IllegalArgumentException.class, () -> inspector.resolveAttachment(" ", null));
        assertThrows(SecurityException.class, () -> inspector.resolveAttachment("../outside.txt", null));
        assertThrows(NoSuchFileException.class, () -> inspector.resolveAttachment("missing.png", null));

        assertNull(inspector.findExistingAllureHtml());
        Path reportDir = Files.createDirectories(repo.resolve("target/allure-report"));
        Files.writeString(reportDir.resolve("custom.html"), "<html/>", StandardCharsets.UTF_8);
        assertNotNull(inspector.findExistingAllureHtml());
        assertFalse(inspector.hasFailedSuite());
        assertThrows(IllegalArgumentException.class, () -> inspector.exportSummary(null, "xml"));
        assertTrue(inspector.summarizeWorkspaceOutcome().hasFailures());
        assertNotNull(ResultInspector.generateAllureReport(
                repo, Arrays.asList(null, repo.resolve("empty-dir"), currentAllure), null));
        assertNotNull(scratch);

        // Surefire-only, empty outcome, and Allure HTML fallback paths
        Path sfOnlyRepo = Files.createDirectories(scratch.resolve("sf-only"));
        Files.writeString(sfOnlyRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path sfOnlyDir = Files.createDirectories(sfOnlyRepo.resolve("target/surefire-reports"));
        Files.writeString(sfOnlyDir.resolve("TEST-SfOnly.xml"), """
                <testsuite name="SfOnly" tests="1" failures="1" errors="0" skipped="0" time="0.5">
                  <testcase classname="demo.SfOnly" name="failFast" time="0.5">
                    <failure message="boom"/>
                  </testcase>
                </testsuite>
                """, StandardCharsets.UTF_8);
        Files.writeString(sfOnlyDir.resolve("testng-failed.xml"), "<suite/>", StandardCharsets.UTF_8);
        ResultInspector sfInspector = new ResultInspector(sfOnlyRepo);
        assertFalse(sfInspector.hasFailedSuite());
        assertEquals(1, sfInspector.summarizeWorkspaceOutcome().total());
        assertTrue(sfInspector.exportSummary(null, "md").body().contains("failFast"));
        assertTrue(sfInspector.exportSummary(null, "csv").body().contains("failFast"));
        assertEquals(0, new ResultInspector(scratch.resolve("empty-repo")).summarizeWorkspaceOutcome().total());

        Path fallbackHtml = Files.createDirectories(sfOnlyRepo.resolve("allure-report")).resolve("index.html");
        Files.writeString(fallbackHtml, "<html/>", StandardCharsets.UTF_8);
        assertEquals(fallbackHtml.normalize(), sfInspector.findExistingAllureHtml());

        // Archived attachment resolution & security checks + target/allure-results fallback
        Files.writeString(archAllure.resolve("arch-note.txt"), "hi", StandardCharsets.UTF_8);
        assertEquals("text/plain; charset=utf-8", inspector.resolveAttachment("arch-note.txt", "20261214-010000-000-all-web").contentType());
        assertThrows(SecurityException.class, () -> inspector.resolveAttachment("arch-note.txt", "../bad"));
        assertThrows(NoSuchFileException.class, () -> inspector.resolveAttachment("arch-note.txt", "missing-arch"));
        Path targetAllureOnly = Files.createDirectories(sfOnlyRepo.resolve("target/allure-results"));
        assertEquals(targetAllureOnly, sfInspector.resolveWorkspaceAllureDir());

        // Attachment content-types, secret-name guards, Surefire/empty archive summaries, and RunArchiver Surefire-only
        for (String name : List.of("a.jpg", "b.webp", "c.mp4", "d.webm", "e.json", "f.txt")) {
            Files.writeString(currentAllure.resolve(name), "data", StandardCharsets.UTF_8);
            assertFalse(inspector.resolveAttachment(name, null).contentType().isBlank());
        }
        for (String bad : List.of("   ", "a/b.png", "a\\b.png", "secrets.properties", "custom.properties",
                ".env", "my_token.txt", "db_password.log", "app_secret.txt", "auth_credential.json")) {
            assertFalse(ResultInspector.isSafeAttachmentFilename(bad));
        }
        Path sfArch = Files.createDirectories(repo.resolve("target/run-archive/20261214-020000-000-sf/surefire-reports"));
        Files.writeString(sfArch.resolve("TEST-Arch.xml"),
                "<testsuite tests=\"1\" failures=\"1\" errors=\"0\" skipped=\"0\"><testcase name=\"f\"><failure/></testcase></testsuite>",
                StandardCharsets.UTF_8);
        Files.createDirectories(repo.resolve("target/run-archive/20261214-030000-000-empty"));
        assertTrue(((List<?>) inspector.listArchives().get("archives")).size() >= 3);

        assertTrue(new ResultInspector(scratch.resolve("empty-repo")).exportSummary(null, "md").body().contains("No test cases"));
        assertNotNull(new RunArchiver().archiveRunResults(sfOnlyRepo, null, "", s -> { }));
        assertEquals(1, new RunArchiver().pruneArchives(sfOnlyRepo, 1).get("keptCount"));
        assertNotNull(inspector.diffRuns("20261214-010000-000-all-web", "20261214-020000-000-sf"));
        assertThrows(IllegalArgumentException.class, () -> inspector.diffRuns(null, "current"));
    }
}
