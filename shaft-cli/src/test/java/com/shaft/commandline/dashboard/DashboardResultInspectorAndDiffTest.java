package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.NoSuchFileException;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardResultInspectorAndDiffTest {

    @Test
    void inspectsAllureResultsDiffsRunsAndExportsMarkdownAndCsv(@TempDir Path repo, @TempDir Path scratch) throws Exception {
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
        Files.writeString(currentAllure.resolve("bad-container.json"), "{broken", StandardCharsets.UTF_8);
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
        Files.writeString(archAllure.resolve("empty-container.json"), "{\"children\":[]}", StandardCharsets.UTF_8);

        Path arch2 = repo.resolve("target/run-archive/20261213-010000-000-all-web/allure-results");
        Files.createDirectories(arch2);
        Files.writeString(arch2.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"loginTest\",\"fullName\":\"demo.AuthTest.loginTest\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);

        DashboardResultInspector inspector = new DashboardResultInspector(repo);
        Map<String, Object> inspected = inspector.inspect(null, "failed", "locator", 1, 10);
        @SuppressWarnings("unchecked")
        Map<String, Object> al = (Map<String, Object>) inspected.get("allure");
        assertEquals(5, al.get("total"));
        assertEquals(1, al.get("filteredTotal"));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> items = (List<Map<String, Object>>) al.get("items");
        assertEquals(1, items.size());
        assertEquals(List.of("BUG-42", "LOCATOR_NOT_FOUND"), items.get(0).get("classificationTags"));

        // Filter & pagination branches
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

        DashboardResultInspector.ExportPayload md = inspector.exportSummary(null, "md");
        assertTrue(md.fileName().startsWith("shaft-results-"));
        assertTrue(md.body().contains("# SHAFT Test Results Summary"));
        assertTrue(md.body().contains("checkoutTest"));

        DashboardResultInspector.ExportPayload csv = inspector.exportSummary("20261214-010000-000-all-web", "csv");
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

        assertTrue(DashboardResultInspector.isSafeAttachmentFilename("shot.png"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename(null));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename(" "));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("../outside.txt"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("a\\b.txt"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("cert.pem"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("priv.key"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("bundle.p12"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("cred-file.credential.txt"));
        assertFalse(DashboardResultInspector.isSafeAttachmentFilename("run.exe"));

        DashboardResultInspector.AttachmentFile pngAtt = inspector.resolveAttachment("shot.png", null);
        assertTrue(pngAtt.isImage());
        assertEquals("image/png", pngAtt.contentType());
        assertThrows(IllegalArgumentException.class, () -> inspector.resolveAttachment(" ", null));
        assertThrows(SecurityException.class, () -> inspector.resolveAttachment("../outside.txt", null));
        assertThrows(NoSuchFileException.class, () -> inspector.resolveAttachment("missing.png", null));
        assertThrows(NoSuchFileException.class, () -> inspector.resolveAttachment("shot.png", "no-such-archive"));
        assertThrows(SecurityException.class, () -> inspector.resolveAttachment("shot.png", "../bad"));

        assertNull(inspector.findExistingAllureHtml());
        Path reportDir = Files.createDirectories(repo.resolve("target/allure-report"));
        Files.writeString(reportDir.resolve("custom.html"), "<html/>", StandardCharsets.UTF_8);
        assertNotNull(inspector.findExistingAllureHtml());
        assertFalse(inspector.hasFailedSuite());
        assertThrows(IllegalArgumentException.class, () -> inspector.exportSummary(null, "xml"));

        // Outcome summary, missing archive, flat archive, target/allure-results fallback & Surefire-only diff
        assertTrue(inspector.summarizeWorkspaceOutcome().hasFailures());
        assertThrows(IllegalArgumentException.class, () -> inspector.inspect("missing-archive", "all", "", 0, 0));

        Path flatArch = Files.createDirectories(repo.resolve("target/run-archive/20261210-000000-000-flat"));
        Files.writeString(flatArch.resolve("1-result.json"),
                "{\"uuid\":\"f1\",\"name\":\"skipToPass\",\"fullName\":\"demo.Flip.skipToPass\",\"status\":\"skipped\"}",
                StandardCharsets.UTF_8);
        Files.writeString(flatArch.resolve("2-result.json"),
                "{\"uuid\":\"f2\",\"name\":\"samePass\",\"fullName\":\"demo.Flip.samePass\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);
        assertNotNull(inspector.inspect("20261210-000000-000-flat", "all", "", 0, 0));
        assertNotNull(inspector.diffRuns("20261210-000000-000-flat", "current"));
        assertEquals(0, ((List<?>) inspector.diffRuns("current", "current").get("regressions")).size());

        Path emptyRepo = Files.createDirectories(scratch.resolve("empty-insp-repo"));
        DashboardResultInspector emptyInsp = new DashboardResultInspector(emptyRepo);
        assertTrue(emptyInsp.exportSummary(null, "md").body().contains("No test cases recorded"));
        assertThrows(NoSuchFileException.class, () -> emptyInsp.resolveAttachment("shot.png", null));
        Files.createDirectories(emptyRepo.resolve("target/allure-results"));
        assertTrue(emptyInsp.resolveWorkspaceAllureDir().toString().endsWith("allure-results"));

        // Surefire-only outcome + diff between two Surefire-only archives
        Path sfOnlyRepo = Files.createDirectories(scratch.resolve("sf-only-repo"));
        Path sfArchBase = Files.createDirectories(sfOnlyRepo.resolve("target/run-archive/base/surefire-reports"));
        Files.writeString(sfArchBase.resolve("TEST-demo.Flip.xml"), """
                <testsuite tests="2" failures="1">
                  <testcase classname="demo.Flip" name="a">
                    <failure message="x"/>
                  </testcase>
                  <testcase classname="demo.Flip" name="b"/>
                </testsuite>
                """, StandardCharsets.UTF_8);
        Path sfWs = Files.createDirectories(sfOnlyRepo.resolve("target/surefire-reports"));
        Files.writeString(sfWs.resolve("TEST-demo.Flip.xml"), """
                <testsuite tests="2" failures="0">
                  <testcase classname="demo.Flip" name="a"/>
                  <testcase classname="demo.Flip" name="b"/>
                </testsuite>
                """, StandardCharsets.UTF_8);
        DashboardResultInspector sfInsp = new DashboardResultInspector(sfOnlyRepo);
        assertEquals(2, sfInsp.summarizeWorkspaceOutcome().passed());
        assertEquals(1, ((List<?>) sfInsp.diffRuns("base", "current").get("fixed")).size());

        // Null query / format defaults, collectPopulatedAllureDirs with null/empty dirs, & symlink containment
        assertNotNull(inspector.inspect(null, "all", null, 0, 0));
        assertNotNull(inspector.exportSummary(null, null));
        Files.createDirectories(repo.resolve("empty-dir"));
        assertNotNull(DashboardResultInspector.generateAllureReport(
                repo, Arrays.asList(null, repo.resolve("empty-dir"), currentAllure), null));
        try {
            Files.writeString(currentAllure.resolve("plain.txt"), "hi", StandardCharsets.UTF_8);
            Files.createSymbolicLink(currentAllure.resolve("bad-cat.png"), currentAllure.resolve("plain.txt"));
            Files.createSymbolicLink(currentAllure.resolve("bad-target.txt"), currentAllure.resolve("cert.pem"));
            assertThrows(SecurityException.class, () -> inspector.resolveAttachment("bad-cat.png", null));
            assertThrows(SecurityException.class, () -> inspector.resolveAttachment("bad-target.txt", null));
            Path symRepo = Files.createDirectories(scratch.resolve("sym-dir-repo"));
            Path targetDir = Files.createDirectories(scratch.resolve("sym-target-dir"));
            Files.writeString(targetDir.resolve("a.txt"), "a", StandardCharsets.UTF_8);
            Files.createSymbolicLink(symRepo.resolve("allure-results"), targetDir);
            assertThrows(SecurityException.class,
                    () -> new DashboardResultInspector(symRepo).resolveAttachment("a.txt", null));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlinks may be restricted on some Windows setups.
        }
    }
}
