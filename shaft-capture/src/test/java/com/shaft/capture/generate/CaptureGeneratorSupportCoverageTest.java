package com.shaft.capture.generate;

import com.shaft.capture.CaptureFixtures;
import com.shaft.capture.generate.CaptureGeneratorModels.DataPlan;
import com.shaft.capture.generate.CaptureGeneratorModels.GenerationState;
import com.shaft.capture.generate.CaptureGeneratorModels.TargetPlan;
import com.shaft.capture.model.CaptureEvent;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.Checkpoint;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.EventContext;
import com.shaft.capture.model.ExternalTestDataReference;
import com.shaft.capture.model.PageContext;
import com.shaft.capture.model.RedactionSummary;
import com.shaft.capture.model.network.HttpRequestRecord;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CaptureGeneratorSupportCoverageTest {

    @TempDir
    Path temp;

    @Test
    void modelsHelpersCoverEdgeNamesPathsAndAtomicWrite() {
        var base = GenerationState.failure("initial");
        var updated = base.withUnsupported(List.of("second"))
                .withControlFlow(List.of());
        assertEquals(List.of("initial", "second"), updated.unsupported());

        assertEquals("CapturedJourney", CaptureGeneratorModels.javaClassName("---"));
        assertEquals("Capture123step", CaptureGeneratorModels.javaClassName("123step"));
        assertEquals("ELEMENT", CaptureGeneratorModels.constantName("---"));
        assertEquals("ELEMENT_9_ITEM", CaptureGeneratorModels.constantName("9 item"));
        assertEquals(List.of(), CaptureGeneratorModels.splitWords(null));
        assertEquals("", CaptureGeneratorModels.javaString(null));
        assertTrue(CaptureGeneratorModels.safeMessage(new RuntimeException()).contains("RuntimeException"));
        assertEquals("msg", CaptureGeneratorModels.safeMessage(new RuntimeException("msg")));

        Path root = temp.resolve("workspace");
        assertEquals("sub/file.txt", CaptureGeneratorModels.relative(root, root.resolve("sub/file.txt")));
        Path written = temp.resolve("nested/out.json");
        CaptureGeneratorModels.atomicWrite(written, CaptureGeneratorModels.writeJson(Map.of("k", "v")));
        assertTrue(Files.exists(written));
        assertThrows(IllegalArgumentException.class,
                () -> CaptureGeneratorModels.atomicWrite(Path.of("/"), "{}"));
    }

    @Test
    void proposalAndControlFlowValidationReportMismatchesAndReadErrors() {
        ElementSnapshot target = CaptureFixtures.target();
        LocatorRanker.LocatorSelection selection = new LocatorRanker()
                .select(target, CaptureFixtures.context(1), true);
        TargetPlan plan = new TargetPlan("username-input", target, CaptureFixtures.context(1),
                selection, List.of("event-1"));

        var assertions = List.of(
                new CaptureEnrichmentPreview.AssertionSuggestion(99L, "ELEMENT_VISIBLE", false),
                new CaptureEnrichmentPreview.AssertionSuggestion(1L, "ELEMENT_VISIBLE", true),
                new CaptureEnrichmentPreview.AssertionSuggestion(1L, "ELEMENT_ENABLED", true),
                new CaptureEnrichmentPreview.AssertionSuggestion(1L, "ELEMENT_SELECTED", false),
                new CaptureEnrichmentPreview.AssertionSuggestion(1L, "UNKNOWN", false));
        var badPreview = new CaptureEnrichmentPreview(
                "0.9",
                "wrong-fp",
                "mock",
                new CaptureEnrichmentPreview.Proposal(
                        "123Invalid",
                        "bad method",
                        Map.of("unknown-id", "bad name", "username-input", "bad name"),
                        assertions),
                List.of());

        List<String> errors = CaptureGeneratorReportSupport.validateProposal(badPreview, "expected-fp", List.of(plan));
        assertTrue(errors.stream().anyMatch(e -> e.contains("unsupported schema")));
        assertTrue(errors.stream().anyMatch(e -> e.contains("does not match")));
        assertTrue(errors.stream().anyMatch(e -> e.contains("unknown target")));
        assertTrue(errors.stream().anyMatch(e -> e.contains("must be unique")));
        assertTrue(errors.stream().anyMatch(e -> e.contains("without captured target state")));
        assertTrue(errors.stream().anyMatch(e -> e.contains("contradicts captured state")));

        Path missingPreview = temp.resolve("missing-preview.json");
        assertThrows(IllegalStateException.class, () -> CaptureGeneratorReportSupport.readPreview(missingPreview));

        Path cfPath = temp.resolve("control-flow.json");
        var cfPreview = new CaptureControlFlowPreview("0.5", "other-session", "bad-fp",
                List.of(new CaptureGenerationReport.ControlFlowSuggestion(
                        "cf-9",
                        CaptureGenerationReport.ControlFlowKind.OPTIONAL_GUARD,
                        List.of("event-1"),
                        "summary",
                        "recommendation",
                        true)));
        CaptureGeneratorReportSupport.writeControlFlowPreview(cfPath, cfPreview, true);
        assertThrows(IllegalStateException.class,
                () -> CaptureGeneratorReportSupport.ensureWritable(cfPath, false));
        var loadedCf = CaptureGeneratorReportSupport.readControlFlowPreview(cfPath);
        assertEquals("other-session", loadedCf.sessionId());
        assertThrows(IllegalStateException.class,
                () -> CaptureGeneratorReportSupport.readControlFlowPreview(temp.resolve("absent-cf.json")));

        List<String> cfErrors = CaptureGeneratorReportSupport.validateControlFlowPreview(
                cfPreview, "session-1", "good-fp", List.of());
        assertEquals(4, cfErrors.size());
    }

    @Test
    void replayTraceAndDataRestoreCoverPrivacyAndFallbackBranches() throws Exception {
        Path tracesDir = temp.resolve("target/shaft-traces/run-1");
        Files.createDirectories(tracesDir);
        var paths = CaptureGeneratorReportSupport.artifactPaths(temp, "demo", "SampleTest");
        Files.createDirectories(paths.source().getParent());
        Files.writeString(paths.source(), "line1\n        driver.element().click(by);\nline3\n");

        Path traceFile = tracesDir.resolve("shaft-trace.json");
        Files.writeString(traceFile, """
                {
                  "actions": [
                    {"id": "a1", "status": "passed"},
                    {"id": "a2", "status": "failed", "name": "click", "locator": "By.id('x')"}
                  ],
                  "source": {"line": "2", "snippet": "fallback snippet"},
                  "network": [
                    {"method": "GET", "status": 200, "url": "/ok"},
                    {"method": "POST", "status": 502, "url": "/fail", "failureReason": "bad gateway"}
                  ]
                }
                """);
        Files.createDirectories(tracesDir.resolve("bad"));
        Files.writeString(tracesDir.resolve("bad/shaft-trace.json"), "{not valid json");

        GenerationState state = new GenerationState(
                List.of(),
                new DataPlan(CaptureGeneratorModels.JSON.createObjectNode(), Map.of(), Map.of(), Map.of()),
                CaptureReadiness.ready(),
                new java.util.ArrayList<>(),
                new java.util.ArrayList<>(),
                new java.util.ArrayList<>(),
                List.of(new CaptureGenerationReport.ControlFlowSuggestion(
                        "cf-1",
                        CaptureGenerationReport.ControlFlowKind.RECOVERY_REVIEW,
                        List.of("event-1"),
                        "summary",
                        "recommendation",
                        false)),
                new java.util.ArrayList<>(),
                new java.util.ArrayList<>());
        CaptureGenerationReport report = CaptureGeneratorReportSupport.report(
                "sess-trace",
                paths,
                state,
                CaptureGenerationReport.Status.FAILED,
                CaptureGenerationReport.Validation.skipped("comp skipped"),
                new CaptureGenerationReport.Validation(
                        CaptureGenerationReport.Validation.ValidationStatus.FAILED,
                        List.of("replay failed"),
                        0),
                CaptureGenerationReport.Enrichment.notRequested());
        assertTrue(report.warnings().stream().anyMatch(w -> w.contains("REPLAY_TRACE") && w.contains("click")));
        assertTrue(report.warnings().stream().anyMatch(w -> w.contains("NETWORK_DEPENDENCY") && w.contains("502")));

        var genResult = CaptureGeneratorReportSupport.result(
                paths.source(), paths.data(), temp.resolve("report.json"), null, report);
        assertTrue(Files.exists(genResult.reviewPath()));

        List<String> existingUnsupported = new java.util.ArrayList<>();
        CaptureGeneratorReportSupport.validateOutputs(paths, false, existingUnsupported);
        assertFalse(existingUnsupported.isEmpty());

        Path dataFile = temp.resolve("data.json");
        List<String> restoreWarnings = new java.util.ArrayList<>();
        CaptureGeneratorReportSupport.restoreOrRemoveDataFile(
                dataFile, Optional.of("{\"a\":1}".getBytes()), temp, restoreWarnings);
        assertTrue(Files.exists(dataFile));
        CaptureGeneratorReportSupport.restoreOrRemoveDataFile(
                dataFile, Optional.empty(), temp, restoreWarnings);
        assertFalse(Files.exists(dataFile));

        Files.createDirectories(temp.resolve("dir-as-file"));
        CaptureGeneratorReportSupport.restoreOrRemoveDataFile(
                temp.resolve("dir-as-file"), Optional.of(new byte[]{1}), temp, restoreWarnings);
        assertTrue(restoreWarnings.stream().anyMatch(w -> w.contains("could not be restored")));

        assertThrows(IllegalArgumentException.class,
                () -> CaptureGeneratorReportSupport.artifactPaths(temp, "com.escape", "../../../../../../Escape"));
        assertTrue(CaptureGeneratorReportSupport.privacyFindings(
                "Authorization: Bearer abcdef123456 token=/home/otheruser/secret.txt apiKey=secret_12345678",
                temp).size() >= 2);
    }

    @Test
    void rendererCoversWindowAlertPlaywrightWaitsAndVerifications() {
        ElementSnapshot target = CaptureFixtures.target();
        EventContext ctx1 = new EventContext(1, CaptureFixtures.STARTED, CaptureFixtures.page(),
                EventContext.ReplayStatus.NOT_REPLAYED, List.of(), Map.of());
        ExternalTestDataReference ref = CaptureFixtures.ordinary();
        ObjectNode root = CaptureGeneratorModels.JSON.createObjectNode();
        root.putObject("values").put("username", "alice");
        DataPlan dataPlan = new DataPlan(root, Map.of(ref.id(), "username"), Map.of(), Map.of(ref.id(), ref));

        List<CaptureEvent> events = List.of(
                new CaptureEvent.WindowEvent(ctx1, CaptureEvent.WindowAction.SWITCH, "win-2"),
                new CaptureEvent.WindowEvent(CaptureFixtures.context(2), CaptureEvent.WindowAction.CLOSE, "win-2"),
                new CaptureEvent.AlertEvent(CaptureFixtures.context(3), CaptureEvent.AlertAction.ACCEPT, null),
                new CaptureEvent.AlertEvent(CaptureFixtures.context(4), CaptureEvent.AlertAction.DISMISS, null),
                new CaptureEvent.AlertEvent(CaptureFixtures.context(5), CaptureEvent.AlertAction.VERIFY_TEXT, ref),
                new CaptureEvent.WaitEvent(CaptureFixtures.context(6), CaptureEvent.WaitCondition.ELEMENT_PRESENT,
                        Duration.ofSeconds(1), target, null),
                new CaptureEvent.WaitEvent(CaptureFixtures.context(7), CaptureEvent.WaitCondition.ELEMENT_CLICKABLE,
                        Duration.ofSeconds(1), target, null),
                new CaptureEvent.WaitEvent(CaptureFixtures.context(8), CaptureEvent.WaitCondition.ELEMENT_ABSENT,
                        Duration.ofSeconds(1), target, null),
                new CaptureEvent.WaitEvent(CaptureFixtures.context(9), CaptureEvent.WaitCondition.URL_CONTAINS,
                        Duration.ofSeconds(1), null, ref),
                new CaptureEvent.WaitEvent(CaptureFixtures.context(10), CaptureEvent.WaitCondition.TITLE_CONTAINS,
                        Duration.ofSeconds(1), null, ref),
                new CaptureEvent.KeyboardEvent(CaptureFixtures.context(11), target,
                        List.of("ENTER", "TAB", "SPACE", "ok")),
                new CaptureEvent.VerificationEvent(CaptureFixtures.context(12),
                        CaptureEvent.VerificationKind.ELEMENT_ENABLED, target, null, true),
                new CaptureEvent.VerificationEvent(CaptureFixtures.context(13),
                        CaptureEvent.VerificationKind.ELEMENT_SELECTED, target, null, false));

        var session = new CaptureSession(
                CaptureSession.CURRENT_SCHEMA_VERSION,
                "sess-render",
                CaptureSession.SessionStatus.INCOMPLETE,
                CaptureFixtures.STARTED,
                null,
                CaptureFixtures.browser(),
                events,
                List.of(),
                List.of(ref),
                new RedactionSummary(0, 0, 0, Set.of()),
                Map.of());

        TargetPlan targetPlan = new TargetPlan("username-input", target, ctx1,
                new LocatorRanker().select(target, ctx1, true), List.of("event-1"));

        String seleniumSrc = CaptureGeneratorRenderer.renderSource(
                session, "com.example", "GeneratedTest", "runFlow", List.of(targetPlan),
                dataPlan, List.of(), false, "Browser", false, Set.of(), temp.resolve("h.json"));
        assertTrue(seleniumSrc.contains("switchToWindow"));
        assertTrue(seleniumSrc.contains("closeCurrentWindow"));
        assertTrue(seleniumSrc.contains("acceptAlert"));
        assertTrue(seleniumSrc.contains("dismissAlert"));
        assertTrue(seleniumSrc.contains("alertText().isEqualTo"));
        assertTrue(seleniumSrc.contains("doesNotExist"));
        assertTrue(seleniumSrc.contains("isDisabled"));
        assertTrue(seleniumSrc.contains("isSelected"));

        String pwSrc = CaptureGeneratorRenderer.renderSource(
                session, "com.example", "GeneratedPwTest", "runPwFlow", List.of(targetPlan),
                dataPlan, List.of(), true, "PlaywrightDriver", false, Set.of(), temp.resolve("h.json"));
        assertTrue(pwSrc.contains("PlaywrightDriver"));
        assertTrue(pwSrc.contains("doesNotExist"));
    }

    @Test
    void analysisCoversNamingUrlSeedsMergeNamesAndValidationBranches() {
        PageContext blankTitlePage = new PageContext("https://example.test/checkout/cart?q=1#frag",
                "", "win-1", List.of(), 1280, 720);
        EventContext ctxUrlOnly = new EventContext(1, CaptureFixtures.STARTED, blankTitlePage,
                EventContext.ReplayStatus.FAILED, List.of(), Map.of());
        var urlSession = new CaptureSession(
                CaptureSession.CURRENT_SCHEMA_VERSION,
                "sess-url",
                CaptureSession.SessionStatus.INCOMPLETE,
                CaptureFixtures.STARTED,
                null,
                CaptureFixtures.browser(),
                List.of(new CaptureEvent.NavigationEvent(ctxUrlOnly,
                        CaptureEvent.NavigationAction.OPEN, "https://example.test/[data:secret]")),
                List.of(new Checkpoint("cp-1", 1, CaptureFixtures.STARTED,
                        Checkpoint.CheckpointKind.ASSERTION, "")),
                List.of(),
                new RedactionSummary(0, 0, 0, Set.of()),
                Map.of());
        assertEquals("CheckoutCartTest", CaptureGeneratorAnalysis.defaultClassName(urlSession));
        assertEquals("replayCheckoutCart", CaptureGeneratorAnalysis.defaultMethodName(urlSession));

        ObjectNode ext = CaptureGeneratorModels.JSON.createObjectNode();
        ext.put("sessionGoal", "setUp");
        var goalSession = new CaptureSession(
                CaptureSession.CURRENT_SCHEMA_VERSION,
                "sess-goal",
                CaptureSession.SessionStatus.COMPLETED,
                CaptureFixtures.STARTED,
                CaptureFixtures.STARTED.plusSeconds(10),
                CaptureFixtures.browser(),
                List.of(),
                List.of(),
                List.of(),
                new RedactionSummary(0, 0, 0, Set.of()),
                Map.of("sessionGoal", ext.get("sessionGoal")));
        assertEquals("setup", CaptureGeneratorAnalysis.defaultMethodName(goalSession));

        var merged = CaptureGeneratorAnalysis.mergeElementNames(
                Map.of("a", "A_LOCATOR", "b", "B_LOCATOR"),
                Map.of("a", "CUSTOM_A", "unknown", "X", "b", "  "));
        assertEquals("CUSTOM_A", merged.get("a"));
        assertEquals("B_LOCATOR", merged.get("b"));

        ObjectNode shadowExt = CaptureGeneratorModels.JSON.createObjectNode();
        ArrayNode hosts = shadowExt.putArray("shadowHosts");
        hosts.add("#host");
        EventContext shadowCtx = new EventContext(2, CaptureFixtures.STARTED, blankTitlePage,
                EventContext.ReplayStatus.NOT_REPLAYED, List.of(),
                Map.of("shadowHosts", shadowExt.get("shadowHosts")));
        List<String> unsupported = new java.util.ArrayList<>();
        List<String> required = new java.util.ArrayList<>();
        CaptureGeneratorAnalysis.validateEvent(
                new CaptureEvent.NavigationEvent(shadowCtx, CaptureEvent.NavigationAction.OPEN, "https://x/[data:pw]"),
                unsupported, required, new java.util.HashSet<>(), false);
        CaptureGeneratorAnalysis.validateEvent(
                new CaptureEvent.ClickEvent(ctxUrlOnly, CaptureFixtures.target(), CaptureEvent.MouseButton.SECONDARY, 1),
                unsupported, required, new java.util.HashSet<>(), false);
        CaptureGeneratorAnalysis.validateEvent(
                new CaptureEvent.NetworkEvent(ctxUrlOnly, "tx-1", null,
                        new HttpRequestRecord("GET", "https://api.test/x", Map.of(), null),
                        null, null, "", "", null),
                unsupported, required, new java.util.HashSet<>(), false);
        assertTrue(unsupported.stream().anyMatch(s -> s.contains("shadow-root")));
        assertTrue(unsupported.stream().anyMatch(s -> s.contains("primary-button")));
        assertTrue(unsupported.stream().anyMatch(s -> s.contains("ApiCaptureGenerator")));
        assertTrue(required.stream().anyMatch(s -> s.contains("sanitized URL")));
    }
}
