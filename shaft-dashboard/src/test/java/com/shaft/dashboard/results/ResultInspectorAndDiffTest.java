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
        assertNotNull(new RunArchiver().archiveRunResults(sfOnlyRepo, "!!!", "???", s -> { }));
        assertEquals(1, new RunArchiver().pruneArchives(sfOnlyRepo, 1).get("keptCount"));
        assertNotNull(inspector.diffRuns("20261214-010000-000-all-web", "20261214-020000-000-sf"));
        assertThrows(IllegalArgumentException.class, () -> inspector.diffRuns(null, "current"));

        // Subdirectory & symlink inside allure-results skipped cleanly during archiving
        Path nestedDir = Files.createDirectories(currentAllure.resolve("nested"));
        Files.writeString(nestedDir.resolve("extra.txt"), "ok", StandardCharsets.UTF_8);
        try {
            Files.createSymbolicLink(currentAllure.resolve("sym-link.txt"), scratch.resolve("empty-repo"));
        } catch (UnsupportedOperationException | java.io.IOException ignored) {
            // Symlinks may be restricted.
        }
        assertNotNull(new RunArchiver().archiveRunResults(repo, "all", "web", s -> { }));

        // Allure container & nested step parser edge cases + JSON summary export
        Files.writeString(currentAllure.resolve("empty-children-container.json"),
                "{\"children\":[]}", StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("no-att-container.json"),
                "{\"children\":[\"c-1\",\"  \"],\"befores\":[],\"afters\":[]}", StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("corrupt-container.json"), "{bad", StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("att-container.json"),
                "{\"children\":[\"ns\",\"  \"],\"befores\":[\"skip\",{\"attachments\":[\"bad\",{\"source\":\"../evil\"},{\"source\":\"a.jpg\",\"name\":\"\"},{\"source\":\"a.jpg\"}],\"steps\":[]}]}",
                StandardCharsets.UTF_8);
        Files.writeString(currentAllure.resolve("nested-steps-result.json"),
                "{\"uuid\":\"ns\",\"name\":\"ns\",\"fullName\":\"NoDotName\",\"status\":\"passed\",\"attachments\":[{\"source\":\"a.jpg\",\"name\":\"dup\"}],\"steps\":[\"skip\",{\"name\":\"s1\",\"start\":10,\"stop\":5,\"steps\":[{\"name\":\"s2\",\"steps\":[{\"name\":\"s3\",\"steps\":[{\"name\":\"s4\",\"steps\":[{\"name\":\"s5\",\"steps\":[{\"name\":\"s6\",\"steps\":[{\"name\":\"s7\",\"steps\":[{\"name\":\"s8\"}]}]}]}]}]}]}]}]}]}",
                StandardCharsets.UTF_8);
        assertFalse(inspector.inspect().isEmpty());
        assertThrows(IllegalArgumentException.class, () -> inspector.exportSummary(null, "json"));
        assertTrue(inspector.exportSummary(null, "md").contentType().contains("markdown"));
        assertTrue(inspector.exportSummary(null, "csv").contentType().contains("csv"));

        // ResultDiffEngine stillFailing, skipped->passed, unchanged, and new-in-head paths
        Path dBase = Files.createDirectories(repo.resolve("target/run-archive/20261214-040000-000-dbase/allure-results"));
        Path dHead = Files.createDirectories(repo.resolve("target/run-archive/20261214-050000-000-dhead/allure-results"));
        Files.writeString(dBase.resolve("1-result.json"), "{\"uuid\":\"1\",\"name\":\"stillFail\",\"status\":\"failed\"}", StandardCharsets.UTF_8);
        Files.writeString(dBase.resolve("2-result.json"), "{\"uuid\":\"2\",\"name\":\"skipPass\",\"status\":\"skipped\"}", StandardCharsets.UTF_8);
        Files.writeString(dBase.resolve("3-result.json"), "{\"uuid\":\"3\",\"name\":\"sameOk\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Files.writeString(dHead.resolve("1-result.json"), "{\"uuid\":\"1\",\"name\":\"stillFail\",\"status\":\"broken\"}", StandardCharsets.UTF_8);
        Files.writeString(dHead.resolve("2-result.json"), "{\"uuid\":\"2\",\"name\":\"skipPass\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Files.writeString(dHead.resolve("3-result.json"), "{\"uuid\":\"3\",\"name\":\"sameOk\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Files.writeString(dHead.resolve("4-result.json"), "{\"uuid\":\"4\",\"name\":\"brandNew\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Map<String, Object> richDiff = inspector.diffRuns("20261214-040000-000-dbase", "20261214-050000-000-dhead");
        assertEquals(1, ((List<?>) richDiff.get("stillFailing")).size());

        // Diff falling back to Surefire cases when Allure results are absent
        Path sfBase = Files.createDirectories(repo.resolve("target/run-archive/20261214-060000-000-sfbase/surefire-reports"));
        Path sfHead = Files.createDirectories(repo.resolve("target/run-archive/20261214-070000-000-sfhead/surefire-reports"));
        Files.writeString(sfBase.resolve("TEST-S1.xml"),
                "<testsuite tests=\"1\" failures=\"1\"><testcase name=\"sfCase\" classname=\"demo.S1\"><failure/></testcase></testsuite>", StandardCharsets.UTF_8);
        Files.writeString(sfHead.resolve("TEST-S1.xml"),
                "<testsuite tests=\"1\" failures=\"0\"><testcase name=\"sfCase\" classname=\"demo.S1\"/></testsuite>", StandardCharsets.UTF_8);
        Map<String, Object> sfDiff = inspector.diffRuns("20261214-060000-000-sfbase", "20261214-070000-000-sfhead");
        assertEquals(1, ((List<?>) sfDiff.get("fixed")).size());

        // Labels classification blob, attachment filename search, and hasAllure/hasSurefire flags
        Files.writeString(currentAllure.resolve("labeled-result.json"),
                "{\"uuid\":\"lbl\",\"name\":\"LabeledCheck\",\"status\":\"failed\","
                        + "\"labels\":[{\"name\":\"tag\",\"value\":\"checkout\"}],"
                        + "\"attachments\":[{\"source\":\"screenshot-login.png\",\"name\":\"LoginShot\"}]}",
                StandardCharsets.UTF_8);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> byAtt = (List<Map<String, Object>>) ((Map<String, Object>) inspector.inspect(
                null, "all", "screenshot-login", 1, 50).get("allure")).get("items");
        assertFalse(byAtt.isEmpty());
        assertEquals("LabeledCheck", byAtt.getFirst().get("name"));

        @SuppressWarnings("unchecked")
        List<Map<String, Object>> archList = (List<Map<String, Object>>) inspector.listArchives().get("archives");
        assertTrue(archList.stream().anyMatch(a -> Boolean.TRUE.equals(a.get("hasSurefire"))));
        assertTrue(archList.stream().anyMatch(a -> Boolean.TRUE.equals(a.get("hasAllure"))));
    }

    @Test
    void rejectsInvalidArchiveFolderNamesSymlinkEscapesAndBrokenLinks(@TempDir Path temp) throws Exception {
        Path emptyRepo = Files.createDirectories(temp.resolve("empty-arch-repo"));
        ResultInspector emptyInspector = new ResultInspector(emptyRepo);
        assertThrows(NoSuchFileException.class, () -> emptyInspector.resolveAttachment("a.txt", "missing-arch"));
        assertThrows(SecurityException.class, () -> emptyInspector.resolveAttachment("a.txt", "bad folder!"));

        Path runArchive = Files.createDirectories(emptyRepo.resolve("target/run-archive"));
        Path outside = Files.createDirectories(temp.resolve("outside-archive"));
        Files.writeString(outside.resolve("a.txt"), "secret", StandardCharsets.UTF_8);
        try {
            Files.createSymbolicLink(runArchive.resolve("escape-link"), outside);
            assertThrows(SecurityException.class, () -> emptyInspector.resolveAttachment("a.txt", "escape-link"));

            Files.createSymbolicLink(runArchive.resolve("broken-link"), temp.resolve("nonexistent-target"));
            assertThrows(SecurityException.class, () -> emptyInspector.resolveAttachment("a.txt", "broken-link"));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation may be restricted on some filesystems.
        }
    }
}
