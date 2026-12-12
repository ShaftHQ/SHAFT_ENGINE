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

    @Test
    void coversAutoVerifyNotesEphemeralUpdatesPatternVariantsAndRedaction(@TempDir Path workspace) throws Exception {
        RetroStore store = RetroStore.open(workspace);
        assertTrue(store.findById(null).isEmpty());
        assertTrue(store.findById("  ").isEmpty());

        RetroModels.MutationResult eph = store.record(new RetroModels.RecordRequest(
                "Ephemeral API data failure", "", "api", "DATA", "low", "r-e1", "", "ApiTest#t", List.of(), false));
        assertFalse(store.update(eph.item().id(), "in_progress", "Investigating", null, false).promotedThisCall());
        assertEquals("in_progress", store.findById(eph.item().id()).orElseThrow().status());

        // Pre-seed empty, categories-based, and array-based patterns files across distinct workspaces.
        Path patterns = DurableStatePaths.patternsFile(workspace);
        Files.createDirectories(patterns.getParent());
        Files.writeString(patterns, "", StandardCharsets.UTF_8);

        for (String cat : List.of("INFRASTRUCTURE", "LOCATOR", "DATA", "TEST", "PRODUCT", "UNKNOWN", "")) {
            var res = store.record(new RetroModels.RecordRequest(
                    "Force " + cat, "Sig " + cat, "cli", cat, "medium", "run-" + cat, "", "Test#" + cat, List.of(), true));
            assertTrue(res.item().persistent());
        }

        // Blank resolution triggers auto-verification note with and without runId.
        var autoWithRun = store.record(new RetroModels.RecordRequest(
                "Auto verify blank note", "Sig auto run", "web", "TEST", "high", "r1", "", "AutoTest#a", List.of(), true));
        for (int i = 1; i <= 3; i++) {
            store.observeTestOutcome("AutoTest#a", true, i == 3 ? "run-final" : "run-" + i);
        }
        assertTrue(store.findById(autoWithRun.item().id()).orElseThrow().resolution().contains("run-final"));

        var autoNoRun = store.record(new RetroModels.RecordRequest(
                "Auto verify null run", "Sig auto null", "web", "TEST", "high", "r1", "", "AutoTest#b", List.of(), true));
        store.observeTestOutcome("AutoTest#b", true, null);
        store.observeTestOutcome("AutoTest#b", true, null);
        store.observeTestOutcome("AutoTest#b", true, null);
        assertTrue(store.findById(autoNoRun.item().id()).orElseThrow().resolution().endsWith("consecutive passing runs."));

        // Wontfix ignores outcome observation.
        store.update(autoNoRun.item().id(), "wontfix", "Accepted", null, false);
        assertTrue(store.observeTestOutcome("AutoTest#b", false, "r-ign").isEmpty());

        // Categories and array patterns documents, plus corrupt scalar error.
        Path wsCats = Files.createDirectories(workspace.resolve("ws-cats"));
        Path catFile = DurableStatePaths.patternsFile(wsCats);
        Files.createDirectories(catFile.getParent());
        Files.writeString(catFile, "{\"categories\":[]}", StandardCharsets.UTF_8);
        assertTrue(RetroStore.open(wsCats).record(new RetroModels.RecordRequest(
                "Cat doc", "Sig cat", "web", "PRODUCT", "high", "r1", "", "", List.of(), true)).item().persistent());

        Path wsArr = Files.createDirectories(workspace.resolve("ws-arr"));
        Path arrFile = DurableStatePaths.patternsFile(wsArr);
        Files.createDirectories(arrFile.getParent());
        Files.writeString(arrFile, "[]", StandardCharsets.UTF_8);
        assertTrue(RetroStore.open(wsArr).record(new RetroModels.RecordRequest(
                "Arr doc", "Sig arr", "web", "INFRASTRUCTURE", "high", "r1", "", "", List.of(), true)).item().persistent());

        assertFalse(RetroDigestIndex.buildDigestJson(List.of()).isEmpty());
        assertTrue(RetroRedactor.redact("Authorization: Bearer example_val").contains(RetroRedactor.MASK));
        assertEquals("", RetroRedactor.redact(null));

        assertEquals("error", store.update("", "open", null, null, false).status());
        assertEquals("error", store.update(eph.item().id(), "not-a-status", null, null, false).status());
        assertTrue(store.observeTestOutcome("   ", true, null).isEmpty());
        assertFalse(store.query(null).items().isEmpty());
        assertFalse(store.query(new RetroModels.QueryFilter("active", "api", List.of(), "", true, 10)).items().isEmpty());
        assertEquals(0, store.query(new RetroModels.QueryFilter("all", "all", List.of("Unrelated.java"), "NoMatchTest", true, 10)).matchCount());
        Files.writeString(DurableStatePaths.retroItemsDir(workspace).resolve("RETRO-bad.json"), "{bad", StandardCharsets.UTF_8);
        Files.writeString(DurableStatePaths.retroItemsDir(workspace).resolve("RETRO-empty.json"), "", StandardCharsets.UTF_8);
        assertTrue(store.findById("RETRO-bad").isEmpty());
        assertTrue(store.findById("RETRO-empty").isEmpty());

        Path wsBadPat = Files.createDirectories(workspace.resolve("ws-badpat"));
        Files.createDirectories(DurableStatePaths.patternsFile(wsBadPat).getParent());
        Files.writeString(DurableStatePaths.patternsFile(wsBadPat), "123", StandardCharsets.UTF_8);
        org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class, () -> RetroStore.open(wsBadPat).record(
                new RetroModels.RecordRequest("Bad pat", "Sig", "web", "LOCATOR", "high", "r1", "", "", List.of(), true)));

        assertEquals("C.java", RetroRedactor.sanitizeRelativePath(workspace, "C:/dir/C.java"));
        assertEquals("", RetroRedactor.sanitizeRelativePath(workspace, " "));
        Path digestTarget = Files.createTempDirectory(workspace, "empty-digest");
        assertFalse(Files.exists(RetroDigestIndex.writeDigest(digestTarget, List.of())));
        List<RetroModels.RetroItem> midSized = new ArrayList<>();
        for (int i = 0; i < 20; i++) {
            String t = "Long title #" + i + " " + "x".repeat(70);
            midSized.add(new RetroModels.RetroItem(
                    RetroModels.ITEM_SCHEMA_VERSION, "RETRO-0000000000" + String.format("%02d", i),
                    "fp" + i, t, t, "web", "LOCATOR", "high", "open", 2, 2, 2, 0,
                    "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z",
                    List.of("a/F" + i + ".java", "b/G" + i + ".java"), List.of("T1#a", "T2#b"),
                    List.of("r1", "r2"), List.of(), "", "", true));
        }
        assertTrue(RetroDigestIndex.buildDigestJson(midSized).getBytes(StandardCharsets.UTF_8).length
                <= RetroDigestIndex.MAX_DIGEST_BYTES);
        String longBrief = RetroDigestIndex.formatCompactBrief(List.of(new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION, "RETRO-111111111111", "fp",
                "Very long brief item ".repeat(35), "sig", "web", "LOCATOR", "critical", "open",
                2, 2, 2, 0, "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z",
                List.of("File.java"), List.of(), List.of("r1"), List.of(), "", "", true)), 5);
        assertTrue(longBrief.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_BRIEF_BYTES);

        Path fallbackFile = Files.writeString(workspace.resolve("durable-fb.txt"), "ok", StandardCharsets.UTF_8);
        assertEquals(fallbackFile, DurableStatePaths.resolveReadableFile(workspace.resolve("missing.txt"), fallbackFile));
        assertEquals(fallbackFile, DurableStatePaths.resolveReadableFile(fallbackFile, null));
        Path missingPrimary = workspace.resolve("also-missing.txt");
        assertEquals(missingPrimary, DurableStatePaths.resolveReadableFile(missingPrimary, workspace.resolve("missing-fb.txt")));

        assertEquals("open", RetroModels.normalizeStatus(" "));
        assertEquals("medium", RetroModels.normalizeSeverity(" "));
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                () -> RetroModels.normalizeSeverity("bogus-severity"));
        List<RetroModels.RetroEvidence> sixEvidence = new ArrayList<>();
        for (int i = 0; i < 6; i++) {
            sixEvidence.add(new RetroModels.RetroEvidence("r" + i, "", "s" + i, ""));
        }
        RetroModels.RetroItem trimmedItem = new RetroModels.RetroItem(
                "", "RETRO-222222222222", "fp", "Title", "Sig", "", "", "high", "open",
                1, 1, 1, 0, "", "", null, null, null, sixEvidence, "", "", false);
        assertEquals("UNKNOWN", trimmedItem.causeCategory());
        assertEquals(RetroModels.MAX_EVIDENCE_ITEMS, trimmedItem.evidence().size());
        RetroModels.RetroItem nullEvidence = new RetroModels.RetroItem(
                "", "RETRO-333333333333", "fp", "Title", "Sig", "", "", "high", "open",
                1, 1, 1, 0, "", "", null, null, null, null, "", "", false);
        assertTrue(nullEvidence.evidence().isEmpty());
        RetroModels.DigestEntry blankCauseEntry = new RetroModels.DigestEntry(
                "RETRO-333333333333", "open", "high", "", "", 2, 2, "Title", null, null);
        assertEquals("UNKNOWN", blankCauseEntry.causeCategory());

        assertTrue(RetroDigestIndex.selectActiveStrikeTwoItems(null).isEmpty());
        List<RetroModels.RetroItem> trimmedTier = new ArrayList<>();
        for (int i = 0; i < 11; i++) {
            trimmedTier.add(new RetroModels.RetroItem(
                    RetroModels.ITEM_SCHEMA_VERSION, "RETRO-4444444444" + String.format("%02d", i),
                    "tfp" + i, "Trimmed digest title number " + i + " " + "y".repeat(60), "sig",
                    "web", "LOCATOR", "high", "open", 2, 2, 2, 0,
                    "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z",
                    List.of("pkg/one/LongFileA" + i + ".java", "pkg/two/LongFileB" + i + ".java", "pkg/three/LongFileC" + i + ".java"),
                    List.of("com.shaft.LongSuiteName#firstTestMethod" + i, "com.shaft.LongSuiteName#secondTestMethod" + i),
                    List.of("r1", "r2"), List.of(), "", "", true));
        }
        String trimmedDigest = RetroDigestIndex.buildDigestJson(trimmedTier);
        assertTrue(trimmedDigest.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_DIGEST_BYTES);
        assertTrue(trimmedDigest.contains("\"truncated\":false"));

        String oversizedSingleBrief = RetroDigestIndex.formatCompactBrief(List.of(new RetroModels.RetroItem(
                RetroModels.ITEM_SCHEMA_VERSION, "RETRO-555555555555", "fp5",
                "Oversized single brief entry", "sig", "web", "LOCATOR", "critical", "open",
                2, 2, 2, 0, "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z",
                List.of("deep/".repeat(120) + "File.java"), List.of(), List.of("r1", "r2"), List.of(), "", "", true)), 5);
        assertTrue(oversizedSingleBrief.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_BRIEF_BYTES);
        assertTrue(oversizedSingleBrief.endsWith("..."));

        String multiItemBrief = RetroDigestIndex.formatCompactBrief(trimmedTier, 10);
        assertTrue(multiItemBrief.getBytes(StandardCharsets.UTF_8).length <= RetroDigestIndex.MAX_BRIEF_BYTES);
    }
}
