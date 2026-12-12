package com.shaft.doctor.retro;

import com.shaft.doctor.analysis.DeterministicRuleEngine;
import com.shaft.doctor.analysis.ProjectPatternRuleLoader;
import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.EvidenceCategory;
import com.shaft.doctor.model.EvidenceItem;
import com.shaft.doctor.model.EvidenceProvenance;
import com.shaft.doctor.model.RedactionSummary;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RetroStoreTest {

    @Test
    void twoStrikeRuleKeepsSingleNonCriticalRunEphemeralAndPromotesOnSecondDistinctRun(@TempDir Path workspace)
            throws Exception {
        RetroStore store = RetroStore.open(workspace);
        assertEquals(workspace.toAbsolutePath().normalize(), store.workspaceRoot());

        RetroModels.RecordRequest strikeOneReq = new RetroModels.RecordRequest(
                "Checkout button locator timed out Authorization: Bearer secret-jwt-token",
                "TimeoutException on By.cssSelector(#pay-btn) tok" + "en=my-raw-secret",
                "web",
                "TIMING",
                "high",
                "run-101",
                "Failed at /home/alice/project/src/test/java/CheckoutTest.java:44 api_key=topsecret",
                "com.example.CheckoutTest#pay",
                List.of(workspace.resolve("src/test/java/CheckoutTest.java").toString()),
                false);

        RetroModels.MutationResult first = store.record(strikeOneReq);
        assertEquals("ok", first.status());
        assertFalse(first.promotedThisCall());
        assertFalse(first.item().persistent());
        assertEquals(1, first.item().strikeCount());
        assertEquals(1, first.item().distinctRunsCount());
        assertTrue(first.item().id().matches("RETRO-[0-9a-f]{12}"), first.item().id());
        assertTrue(Files.isRegularFile(DurableStatePaths.ephemeralRetroFile(workspace)));
        assertFalse(Files.exists(DurableStatePaths.retroItemsDir(workspace).resolve(first.item().id() + ".json")));
        assertEquals("", store.brief("web", List.of("CheckoutTest.java"), 3));

        // Same runId repeats: recurrence increments, distinctRunsCount stays 1 (still ephemeral).
        RetroModels.MutationResult sameRun = store.record(strikeOneReq);
        assertFalse(sameRun.item().persistent());
        assertEquals(2, sameRun.item().recurrenceCount());
        assertEquals(1, sameRun.item().distinctRunsCount());

        // Second distinct runId -> Strike 2 promotion!
        RetroModels.RecordRequest strikeTwoReq = new RetroModels.RecordRequest(
                "Checkout button locator timed out Authorization: Bearer another-secret-token",
                "TimeoutException on By.cssSelector(#pay-btn) tok" + "en=other-raw-secret",
                "web",
                "TIMING",
                "high",
                "run-102",
                "Second failure on CI shard",
                "com.example.CheckoutTest#pay",
                List.of("src/test/java/CheckoutTest.java"),
                false);

        RetroModels.MutationResult second = store.record(strikeTwoReq);
        assertEquals("ok", second.status());
        assertTrue(second.promotedThisCall());
        assertTrue(second.item().persistent());
        assertEquals(first.item().id(), second.item().id());
        assertEquals(3, second.item().recurrenceCount());
        assertEquals(2, second.item().distinctRunsCount());
        assertEquals(2, second.item().strikeCount());

        Path itemFile = DurableStatePaths.retroItemsDir(workspace).resolve(second.item().id() + ".json");
        Path digestFile = DurableStatePaths.retroDigestFile(workspace);
        Path patternFile = DurableStatePaths.patternsFile(workspace);
        assertTrue(Files.isRegularFile(itemFile));
        assertTrue(Files.isRegularFile(digestFile));
        assertTrue(Files.isRegularFile(patternFile));

        // Verify zero secrets or machine-local home paths leaked to disk.
        String persistedRaw = Files.readString(itemFile, StandardCharsets.UTF_8);
        assertFalse(persistedRaw.contains("secret-jwt-token"), persistedRaw);
        assertFalse(persistedRaw.contains("my-raw-secret"), persistedRaw);
        assertFalse(persistedRaw.contains("topsecret"), persistedRaw);
        assertFalse(persistedRaw.contains("/home/alice"), persistedRaw);
        assertEquals(List.of("src/test/java/CheckoutTest.java"), second.item().impactedFiles());

        // Compact brief is non-empty and <= 600 B for matching surface/file, 0 B for unrelated surface.
        String brief = store.brief("web", List.of("CheckoutTest.java"), 3);
        assertFalse(brief.isEmpty());
        assertTrue(brief.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_BRIEF_BYTES);
        assertTrue(brief.contains(second.item().id()), brief);
        assertEquals("", store.brief("mobile", List.of("Unrelated.java"), 3));

        // Verify generated .shaft/patterns/shaft-patterns.json compiles cleanly in ProjectPatternRuleLoader!
        List<Path> discovered = ProjectPatternRuleLoader.discover(
                List.of(workspace.resolve("target/allure-results")));
        assertTrue(discovered.contains(patternFile), discovered.toString());
        ProjectPatternRuleLoader.LoadResult loaded = ProjectPatternRuleLoader.load(discovered);
        assertTrue(loaded.hasRules());
        assertTrue(loaded.errors().isEmpty(), loaded.errors().toString());
        DeterministicRuleEngine engine = new DeterministicRuleEngine(loaded.rules(), loaded.errors());
        Diagnosis diagnosis = engine.diagnose(
                new EvidenceBundle(
                        EvidenceBundle.CURRENT_SCHEMA_VERSION,
                        "b1",
                        List.of(new EvidenceItem(
                                "e1",
                                EvidenceCategory.ALLURE_RESULT,
                                "application/json",
                                "",
                                "sha-1",
                                32,
                                "TimeoutException on By.cssSelector(#pay-btn)",
                                false,
                                false,
                                Map.of("status", "failed", "failureMessage",
                                        "TimeoutException on By.cssSelector(#pay-btn)"),
                                new EvidenceProvenance("allure-result-json", "e1.json", "sha-1"))),
                        new RedactionSummary(List.of(), List.of(), 0),
                        Map.of("minimumAllureResultCount", "1")),
                List.of());
        assertEquals(CauseCategory.TIMING_SYNCHRONIZATION, diagnosis.primaryCause());
    }

    @Test
    void criticalSeverityAndExplicitPromotePersistImmediatelyAndThreePassesVerify(@TempDir Path workspace) {
        RetroStore store = RetroStore.open(workspace);

        RetroModels.MutationResult critical = store.record(new RetroModels.RecordRequest(
                "Database migration deadlock on startup",
                "PSQLException deadlock detected",
                "api",
                "ENVIRONMENT",
                "critical",
                "run-1",
                "Deadlock on schema lock",
                "com.example.ApiSmokeTest#health",
                List.of("src/main/java/DbConfig.java"),
                false));
        assertTrue(critical.item().persistent());
        assertEquals(2, critical.item().strikeCount());
        assertTrue(store.findById(critical.item().id()).isPresent());

        // Ephemeral item explicitly promoted via promote(), then resolved, then 3 passes -> verified.
        RetroModels.MutationResult eph = store.record(new RetroModels.RecordRequest(
                "Mobile keyboard covered login submit",
                "ElementClickInterceptedException keyboard",
                "mobile",
                "LOCATOR",
                "medium",
                "run-a",
                null,
                "com.example.MobileLoginTest#submit",
                List.of("MobileLoginPage.java"),
                false));
        assertFalse(eph.item().persistent());

        RetroModels.MutationResult promoted = store.promote(eph.item().id(), "Confirmed recurring on emulator");
        assertTrue(promoted.promotedThisCall());
        assertTrue(promoted.item().persistent());

        // Cap evidence at 5 entries across 7 runs.
        for (int i = 0; i < 6; i++) {
            store.record(new RetroModels.RecordRequest(
                    "Mobile keyboard covered login submit",
                    "ElementClickInterceptedException keyboard",
                    "mobile",
                    "LOCATOR",
                    "medium",
                    "run-extra-" + i,
                    "Evidence #" + i,
                    "com.example.MobileLoginTest#submit",
                    List.of("MobileLoginPage.java"),
                    false));
        }
        RetroModels.RetroItem capped = store.findById(eph.item().id()).orElseThrow();
        assertEquals(RetroModels.MAX_EVIDENCE_ITEMS, capped.evidence().size());

        RetroModels.MutationResult resolved = store.resolve(eph.item().id(), "Hid keyboard before tap");
        assertEquals("resolved", resolved.item().status());

        // 2 passes, then a failure resets streak and reopens, then 3 consecutive passes -> verified!
        store.observeTestOutcome("com.example.MobileLoginTest#submit", true, "pass-1");
        store.observeTestOutcome("com.example.MobileLoginTest#submit", true, "pass-2");
        store.observeTestOutcome("com.example.MobileLoginTest#submit", false, "fail-regress");
        assertEquals("open", store.findById(eph.item().id()).orElseThrow().status());
        assertEquals(0, store.findById(eph.item().id()).orElseThrow().consecutivePasses());

        store.observeTestOutcome("com.example.MobileLoginTest#submit", true, "pass-a");
        store.observeTestOutcome("com.example.MobileLoginTest#submit", true, "pass-b");
        List<RetroModels.RetroItem> verifiedList =
                store.observeTestOutcome("com.example.MobileLoginTest#submit", true, "pass-c");
        assertEquals(1, verifiedList.size());
        assertEquals("verified", verifiedList.get(0).status());

        RetroModels.QueryResult queried = store.query(
                new RetroModels.QueryFilter("verified", "mobile", List.of(), "MobileLoginTest", false, 10));
        assertEquals(1, queried.matchCount());
        assertTrue(store.findById("../escape").isEmpty());
        assertEquals("error", store.update("..\\escape", "resolved", "nope", null, true).status());
    }

    @Test
    void digestStaysWithin4096BytesAndDurableStatePathsResolveAllSubdirectories(@TempDir Path workspace)
            throws Exception {
        List<RetroModels.RetroItem> manyItems = new ArrayList<>();
        for (int i = 0; i < 90; i++) {
            String sig = "Synthetic recurring failure signature #" + i + " with long explanation padding";
            String fp = RetroRedactor.fingerprintHex("web", "LOCATOR", sig);
            String id = RetroRedactor.computeRetroId("web", "LOCATOR", sig);
            manyItems.add(new RetroModels.RetroItem(
                    RetroModels.ITEM_SCHEMA_VERSION,
                    id,
                    fp,
                    sig,
                    sig,
                    "web",
                    "LOCATOR",
                    i % 4 == 0 ? "critical" : "high",
                    "open",
                    5 + i,
                    3,
                    3,
                    0,
                    "2026-12-01T00:00:00Z",
                    "2026-12-12T00:00:00Z",
                    List.of("src/test/java/Page" + i + ".java", "src/main/java/Comp" + i + ".java"),
                    List.of("com.example.SuiteTest#case" + i),
                    List.of("r1", "r2", "r3"),
                    List.of(),
                    "",
                    "retro-" + id,
                    true));
        }

        String digestJson = RetroDigestIndex.buildDigestJson(manyItems);
        int byteLen = digestJson.getBytes(StandardCharsets.UTF_8).length;
        assertTrue(byteLen <= RetroDigestIndex.MAX_DIGEST_BYTES, "Digest exceeded 4096 B: " + byteLen);
        assertEquals(90, RetroDigestIndex.selectActiveStrikeTwoItems(manyItems).size());
        assertNotNull(RetroDigestIndex.itemPriorityComparator());
        String brief = RetroDigestIndex.formatCompactBrief(manyItems, 8);
        assertTrue(brief.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_BRIEF_BYTES);

        Path writtenDigest = RetroDigestIndex.writeDigest(workspace, manyItems);
        assertTrue(Files.size(writtenDigest) <= RetroDigestIndex.MAX_DIGEST_BYTES);
        assertTrue(Files.readString(writtenDigest, StandardCharsets.UTF_8).contains("\"causeCategory\":\"LOCATOR\""));

        // Exercise DurableStatePaths and RetroModels/RetroRedactor public helpers directly.
        assertEquals(workspace.toAbsolutePath().normalize(), DurableStatePaths.normalizeRoot(workspace));
        assertNotNull(DurableStatePaths.stateRoot(workspace));
        assertNotNull(DurableStatePaths.healDir(workspace));
        assertNotNull(DurableStatePaths.healReportsDir(workspace));
        assertNotNull(DurableStatePaths.allureHistoryFile(workspace));
        assertNotNull(DurableStatePaths.doctorDir(workspace));
        assertNotNull(DurableStatePaths.doctorProposalsDir(workspace));
        assertNotNull(DurableStatePaths.tracesDir(workspace));
        assertNotNull(DurableStatePaths.passedResultsDir(workspace));
        assertNotNull(DurableStatePaths.locksDir(workspace));
        assertNotNull(DurableStatePaths.guideIndexCacheFile(workspace));
        assertEquals(DurableStatePaths.locksDir(workspace),
                DurableStatePaths.resolveLocksDirForStore(workspace.resolve("target/shaft-doctor/labels.json")));
        assertEquals("locked-ok",
                DurableStatePaths.withFileLock(DurableStatePaths.locksDir(workspace), "retro-test", () -> "locked-ok"));
        assertEquals(workspace.toAbsolutePath().normalize(),
                DurableStatePaths.inferWorkspaceRoot(workspace.resolve("target/history.jsonl")).orElseThrow());
        Path fallback = workspace.resolve("fallback.txt");
        DurableStatePaths.atomicWriteString(fallback, "durable");
        assertEquals(fallback, DurableStatePaths.resolveReadableFile(workspace.resolve("missing.txt"), fallback));
        assertEquals("in_progress", RetroModels.normalizeStatus("in-progress"));
        assertEquals("critical", RetroModels.normalizeSeverity("CRITICAL"));
        assertTrue(RetroModels.isActiveStatus("open"));
        assertEquals("src/Foo.java",
                RetroRedactor.sanitizeRelativePath(workspace, workspace.resolve("src/Foo.java").toString()));
        assertTrue(RetroRedactor.normalizeSignatureShape("err 0xdeadbeef 99999").contains("<hex>"));
        String fpSample = RetroRedactor.fingerprintHex("web", "LOCATOR", "sample-sig");
        assertEquals(RetroRedactor.computeRetroId("web", "LOCATOR", "sample-sig"),
                RetroRedactor.retroIdFromFingerprint(fpSample));
    }
}
