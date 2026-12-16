package com.shaft.dashboard.results;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DoctorAnalyticsBridgeTest {

    @Test
    void handlesEmptyWorkspaceCleanly(@TempDir Path repo) {
        DoctorAnalyticsBridge bridge = new DoctorAnalyticsBridge(repo);
        Map<String, Object> out = bridge.analyze(null, 10, 3);

        assertEquals("1.0", out.get("schemaVersion"));
        assertEquals("current", out.get("source"));
        @SuppressWarnings("unchecked")
        Map<String, Object> history = (Map<String, Object>) out.get("history");
        assertTrue(Boolean.TRUE.equals(history.get("empty")));
        assertFalse(String.valueOf(history.get("emptyMessage")).isBlank());
    }

    @Test
    void clustersSharedFailuresComputesDualFlakesConfirmsLabelsMutesAndReviewsHeal(@TempDir Path repo)
            throws Exception {
        // 3 archived runs for history:
        // - t-flaky flips pass/fail/pass + current fail (3 transitions -> transitions/Flaky)
        // - t-always fails in all 3 + current (100% failing -> always-failing, NOT flaky)
        createArchive(repo, "20261214-010000-000-run-web", "passed", "failed");
        createArchive(repo, "20261214-020000-000-run-web", "failed", "failed");
        createArchive(repo, "20261214-030000-000-run-web", "passed", "failed");

        // Current allure-results with 4 failures sharing 1 root stacktrace + retry-hidden test
        Path allure = Files.createDirectories(repo.resolve("allure-results"));
        String sharedTrace = "org.openqa.selenium.NoSuchElementException: Cannot locate #submit\n\tat demo.Page.click(Page.java:42)";
        for (int i = 1; i <= 4; i++) {
            Files.writeString(allure.resolve("fail-" + i + "-result.json"),
                    "{\"uuid\":\"f" + i + "\",\"historyId\":\"h-fail-" + i + "\",\"name\":\"sharedFail" + i
                            + "\",\"fullName\":\"demo.Suite.sharedFail" + i + "\",\"status\":\"failed\","
                            + "\"statusDetails\":{\"message\":\"NoSuchElementException: #submit missing\",\"trace\":\""
                            + sharedTrace.replace("\n", "\\n").replace("\t", "\\t") + "\"}}",
                    StandardCharsets.UTF_8);
        }
        // Retry-hidden intra-run attempts for h-retry
        Files.writeString(allure.resolve("retry-1-result.json"),
                "{\"uuid\":\"r1\",\"historyId\":\"h-retry\",\"name\":\"retryTest\",\"status\":\"failed\",\"start\":100,\"stop\":200}",
                StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("retry-2-result.json"),
                "{\"uuid\":\"r2\",\"historyId\":\"h-retry\",\"name\":\"retryTest\",\"status\":\"passed\",\"start\":300,\"stop\":400}",
                StandardCharsets.UTF_8);
        // Unknown-history single test
        Files.writeString(allure.resolve("single-result.json"),
                "{\"uuid\":\"s1\",\"historyId\":\"h-single\",\"name\":\"singleTest\",\"status\":\"passed\"}",
                StandardCharsets.UTF_8);

        // Current results for t-flaky and t-always
        Files.writeString(allure.resolve("flaky-cur-result.json"),
                "{\"uuid\":\"fc\",\"historyId\":\"h-flaky\",\"name\":\"flakyTest\",\"fullName\":\"demo.FlakyTest.flakyTest\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);
        Files.writeString(allure.resolve("always-cur-result.json"),
                "{\"uuid\":\"ac\",\"historyId\":\"h-always\",\"name\":\"alwaysTest\",\"fullName\":\"demo.AlwaysTest.alwaysTest\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);

        // SHAFT Heal reports (1 RECOVERED+PASSED, 1 AMBIGUOUS) + src/ untouched sentinel
        Path srcFile = Files.createDirectories(repo.resolve("src/test/java/demo")).resolve("Page.java");
        Files.writeString(srcFile, "class Page { String sel = \"#old\"; }", StandardCharsets.UTF_8);
        Path healReports = Files.createDirectories(repo.resolve("target/shaft-heal/reports"));
        Files.writeString(healReports.resolve("att-1.json"), """
                {
                  "schemaVersion": "2.0",
                  "attemptId": "att-1",
                  "originalLocator": "By.id: oldBtn",
                  "candidates": [{"candidateId": "c1", "proposedLocator": "By.cssSelector: [data-qa=submit]"}],
                  "decision": {"status": "RECOVERED", "selectedCandidateId": "c1", "confidence": 0.94, "reason": "Unique match"},
                  "action": {"outcome": "PASSED", "postActionVerification": "VERIFIED"}
                }
                """, StandardCharsets.UTF_8);
        Files.writeString(healReports.resolve("att-2.json"), """
                {
                  "schemaVersion": "2.0",
                  "attemptId": "att-2",
                  "originalLocator": "By.id: ambigBtn",
                  "candidates": [{"candidateId": "c2", "proposedLocator": "By.id: alt1"}],
                  "decision": {"status": "AMBIGUOUS", "selectedCandidateId": "", "confidence": 0.51, "reason": "Two candidates tied"},
                  "action": {"outcome": "PENDING", "postActionVerification": ""}
                }
                """, StandardCharsets.UTF_8);

        DoctorAnalyticsBridge bridge = new DoctorAnalyticsBridge(repo);
        Map<String, Object> analytics = bridge.analyze(null, 10, 3);

        // Verify UniqueErrorClusterer collapsed the 4 shared failures into 1 cluster
        var clusters = (com.shaft.doctor.history.ErrorClusterModels.ClusterTable)
                java.util.Objects.requireNonNull(analytics.get("errorClusters"));
        assertEquals(1, clusters.clusterCount());
        assertEquals(4, clusters.impactedTestCount());
        String sig = clusters.clusters().getFirst().signatureKey();

        // Verify DualFlakeComputer semantics
        var flakes = (com.shaft.doctor.history.FlakeModels.FlakeTable)
                java.util.Objects.requireNonNull(analytics.get("flakes"));
        var byId = flakes.rows().stream().collect(java.util.stream.Collectors.toMap(
                com.shaft.doctor.history.FlakeModels.FlakeRow::historyId, r -> r));
        assertEquals("transitions", byId.get("h-flaky").transitionAssessment());
        assertEquals("always-failing", byId.get("h-always").transitionAssessment());
        assertFalse(byId.get("h-always").tags().contains("transitions"));
        assertTrue(byId.get("h-retry").retryHidden());
        assertEquals("unknown", byId.get("h-retry").transitionAssessment());
        assertNull(byId.get("h-retry").transitionCount());

        // Confirm LOCATOR cause persists to .shaft/doctor-confirmed-labels.json
        Map<String, Object> confirmRes = bridge.confirmLabel(sig, "LOCATOR");
        assertTrue(Files.isRegularFile(repo.resolve(".shaft/doctor-confirmed-labels.json")));
        assertFalse(String.valueOf(confirmRes).isBlank());
        assertThrows(IllegalArgumentException.class, () -> bridge.confirmLabel(sig, "INVALID_CAT"));

        // Verify LocalMuteStore mute/observe/unmute without Surefire modification
        Map<String, Object> muteRes = bridge.updateMute(Map.of(
                "action", "mute", "testId", "demo.FlakyTest#flakyTest", "reason", "Upstream delay"));
        var muteTable = (com.shaft.doctor.history.LocalMuteModels.MuteTable)
                java.util.Objects.requireNonNull(muteRes.get("mutes"));
        assertEquals(1, muteTable.entries().size());
        assertFalse(muteTable.surefireExcludeWritten());

        Map<String, Object> unmuteRes = bridge.updateMute(Map.of(
                "action", "unmute", "testId", "demo.FlakyTest#flakyTest"));
        var afterUnmute = (com.shaft.doctor.history.LocalMuteModels.MuteTable)
                java.util.Objects.requireNonNull(unmuteRes.get("mutes"));
        assertTrue(afterUnmute.empty());

        // Verify HealInsightsAggregator read-only review gate
        @SuppressWarnings("unchecked")
        Map<String, Object> heal = (Map<String, Object>) java.util.Objects.requireNonNull(analytics.get("healInsights"));
        assertEquals(2, heal.get("totalReports"));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> insights = (List<Map<String, Object>>) java.util.Objects.requireNonNull(heal.get("insights"));
        Map<String, Object> rec = insights.stream().filter(m -> "att-1".equals(m.get("attemptId"))).findFirst().orElseThrow();
        Map<String, Object> amb = insights.stream().filter(m -> "att-2".equals(m.get("attemptId"))).findFirst().orElseThrow();
        assertTrue(Boolean.TRUE.equals(rec.get("canProposeSourcePatch")));
        assertEquals("REVIEW_DIFF", rec.get("primaryAction"));
        assertTrue(String.valueOf(rec.get("reviewDiff")).contains("By.cssSelector: [data-qa=submit]"));
        assertFalse(Boolean.TRUE.equals(amb.get("canProposeSourcePatch")));
        assertEquals("NONE", amb.get("primaryAction"));
        assertEquals("", amb.get("reviewDiff"));
        // Verify src/ was never touched
        assertEquals("class Page { String sel = \"#old\"; }", Files.readString(srcFile, StandardCharsets.UTF_8));

        // Archived run analysis, default window/threshold fallback, proposal manifest diff & corrupt label resilience
        Map<String, Object> archOut = bridge.analyze("20261214-010000-000-run-web", 0, 0);
        assertEquals("20261214-010000-000-run-web", archOut.get("source"));
        Path proposals = Files.createDirectories(repo.resolve(".shaft/doctor-proposals"));
        Files.writeString(proposals.resolve("healing-locator-proposal-att-1.json"),
                "{\"healingAttemptId\":\"att-1\",\"sourcePath\":\"src/test/java/demo/Page.java\",\"sourceLine\":42,\"originalExpression\":\"#old\",\"proposedExpression\":\"[data-qa=submit]\"}",
                StandardCharsets.UTF_8);
        assertNotNull(bridge.analyze(null, 5, 2).get("healInsights"));

        // Existing history.jsonl file path
        Path targetHist = repo.resolve("target/history.jsonl");
        Files.writeString(targetHist, "", StandardCharsets.UTF_8);
        assertNotNull(bridge.analyze(null, 0, 0).get("flakes"));

        Files.writeString(repo.resolve(".shaft/doctor-confirmed-labels.json"), "{corrupt", StandardCharsets.UTF_8);
        assertNotNull(bridge.analyze(null, 5, 2).get("doctorLabels"));

        // Blank, corrupt, missing, and symlinked proposal manifests fall back cleanly without reading outside repo
        Files.writeString(proposals.resolve("healing-locator-proposal-att-blank.json"),
                "{\"attemptId\":\"att-blank\",\"originalExpression\":\"\",\"proposedExpression\":\"\"}",
                StandardCharsets.UTF_8);
        Files.writeString(proposals.resolve("healing-locator-proposal-att-bad.json"),
                "{not-json", StandardCharsets.UTF_8);
        Files.writeString(proposals.resolve("healing-locator-proposal-att-1.json"),
                "{not-json", StandardCharsets.UTF_8);
        assertNotNull(bridge.analyze(null, 5, 2).get("healInsights"));

        Path outside = Files.createTempFile("outside-proposal-", ".json");
        try {
            Files.writeString(outside,
                    "{\"attemptId\":\"att-1\",\"originalExpression\":\"a\",\"proposedExpression\":\"b\"}",
                    StandardCharsets.UTF_8);
            Files.deleteIfExists(proposals.resolve("healing-locator-proposal-att-1.json"));
            try {
                Files.createSymbolicLink(proposals.resolve("healing-locator-proposal-att-1.json"), outside);
                assertNotNull(bridge.analyze(null, 5, 2).get("healInsights"));
            } catch (UnsupportedOperationException | java.io.IOException ignored) {
                // Symlink creation may be restricted.
            }
        } finally {
            Files.deleteIfExists(outside);
        }

        // Edge cases: missing archive dir, empty archive dir, and fallback historyId from fullName/name/blank
        Path emptyRepo = Files.createDirectories(repo.getParent().resolve("empty-doctor-repo"));
        assertNotNull(new DoctorAnalyticsBridge(emptyRepo).analyze(null, 5, 2).get("flakes"));
        Files.createDirectories(emptyRepo.resolve("target/run-archive/20261214-010000-000-blank/allure-results"));
        assertNotNull(new DoctorAnalyticsBridge(emptyRepo).analyze(null, 5, 2).get("flakes"));
        Path archDir = Files.createDirectories(emptyRepo.resolve("target/run-archive/20261214-020000-000-nofull/allure-results"));
        Files.writeString(archDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"fullName\":\"com.acme.FallbackTest\",\"status\":\"failed\"}", StandardCharsets.UTF_8);
        Files.writeString(archDir.resolve("2-result.json"),
                "{\"uuid\":\"2\",\"name\":\"  \",\"status\":\"failed\"}", StandardCharsets.UTF_8);
        assertNotNull(new DoctorAnalyticsBridge(emptyRepo).analyze(null, 5, 2).get("flakes"));
    }

    private static void createArchive(Path repo, String folder, String flakyStatus, String alwaysStatus)
            throws Exception {
        Path dir = Files.createDirectories(repo.resolve("target/run-archive/" + folder + "/allure-results"));
        Files.writeString(dir.resolve("f-result.json"),
                "{\"uuid\":\"f\",\"historyId\":\"h-flaky\",\"name\":\"flakyTest\",\"fullName\":\"demo.FlakyTest.flakyTest\",\"status\":\""
                        + flakyStatus + "\",\"start\":100,\"stop\":250}",
                StandardCharsets.UTF_8);
        Files.writeString(dir.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"historyId\":\"h-always\",\"name\":\"alwaysTest\",\"fullName\":\"demo.AlwaysTest.alwaysTest\",\"status\":\""
                        + alwaysStatus + "\",\"start\":100,\"stop\":200}",
                StandardCharsets.UTF_8);
    }
}
