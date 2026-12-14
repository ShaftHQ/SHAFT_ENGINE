package com.shaft.mcp;

import com.shaft.doctor.history.ReportSummaryModels;
import com.shaft.doctor.model.CauseCategory;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.EnumSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import tools.jackson.databind.ObjectMapper;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class TraceServiceCoverageGapsTest {

    @Test
    void reportOpenUsesWorkspaceHtmlWithoutOpeningABrowser(@TempDir Path workspace) throws Exception {
        Path report = workspace.resolve("target/allure-report/CheckoutAllureReport.html");
        Files.createDirectories(report.getParent());
        Files.writeString(report, "<html><body>Allure</body></html>", StandardCharsets.UTF_8);
        Path results = workspace.resolve("nested/allure-results");
        Files.createDirectories(results);
        Files.writeString(results.resolve("a-result.json"), passedResult("a"), StandardCharsets.UTF_8);
        TraceService service = service(workspace);

        ReportSummaryModels.OpenView explicit = service.reportOpen(
                relative(workspace, report), null, false);
        ReportSummaryModels.OpenView discovered = service.reportOpen("   ", relative(workspace, results), false);

        assertFalse(explicit.empty());
        assertFalse(explicit.opened());
        assertEquals("", explicit.ctaTool());
        assertTrue(explicit.reportPath().endsWith("CheckoutAllureReport.html"), explicit.reportPath());
        assertTrue(explicit.resultsPath().contains("allure-results"), explicit.resultsPath());
        assertFalse(discovered.empty());
        assertFalse(discovered.opened());
        assertTrue(discovered.reportPath().endsWith("CheckoutAllureReport.html"), discovered.reportPath());
        assertEquals("<html><body>Allure</body></html>", Files.readString(report));
    }

    @Test
    void reportSummaryUsesHistoryAndDiscoversResultsOrStaysEmpty(@TempDir Path workspace) throws Exception {
        Path results = workspace.resolve("custom/allure-results");
        Files.createDirectories(results);
        Files.writeString(results.resolve("a-result.json"), passedResult("a"), StandardCharsets.UTF_8);
        Path history = workspace.resolve("notes/history.jsonl");
        Files.createDirectories(history.getParent());
        Files.writeString(history, """
                {"uuid":"launch-1","name":"Nightly #1","timestamp":1700000000000,"testResults":{"hist-login":{"name":"login","fullName":"demo.LoginTest.login","status":"passed","duration":100,"historyId":"hist-login"}}}
                """, StandardCharsets.UTF_8);
        TraceService service = service(workspace);

        ReportSummaryModels.SummaryView view = service.reportSummary(
                null, "   ", relative(workspace, history), null, null, null);
        ReportSummaryModels.SummaryView empty = service(Files.createTempDirectory(workspace, "empty"))
                .reportSummary(null, null, null, null, null, null);

        assertFalse(view.empty());
        assertEquals(1, view.counts().get("passed"));
        assertTrue(view.allureResultsPath().contains("custom/allure-results"), view.allureResultsPath());
        assertTrue(view.engineerSummary().contains("passed=1"), view.engineerSummary());
        assertTrue(view.engineerSummary().contains("Stability:"), view.engineerSummary());
        assertTrue(empty.empty());
        assertTrue(empty.emptyMessage().contains("generate_test_report"), empty.emptyMessage());
    }

    @Test
    void reportMuteRejectsUnknownAndNullObserveAndUnmutes(@TempDir Path workspace) {
        TraceService service = service(workspace);

        IllegalArgumentException unknown = assertThrows(IllegalArgumentException.class,
                () -> service.reportMute("forget", "com.example.FlakyTest#flip", null, null, null, null, null));
        IllegalArgumentException missingPassed = assertThrows(IllegalArgumentException.class,
                () -> service.reportMute("observe", "com.example.FlakyTest#flip", null, null, null, null, null));
        assertTrue(service.reportMute("   ", null, null, null, null, null, null).empty());

        assertFalse(service.reportMute(
                "mute", "com.example.FlakyTest#flip", "timeout flake", "custom-mutes.json", 2, null, false).empty());
        assertTrue(Files.isRegularFile(workspace.resolve("custom-mutes.json")));
        assertTrue(service.reportMute(
                "unmute", "com.example.FlakyTest#flip", null, "custom-mutes.json", null, null, null).empty());

        assertTrue(unknown.getMessage().contains("forget"));
        assertTrue(unknown.getMessage().contains("mute, unmute, list, or observe"));
        assertTrue(missingPassed.getMessage().contains("passed=true|false"));
    }

    @Test
    void traceReadAndSummarizeAcceptJsonZipAndRawFiles(@TempDir Path workspace) throws Exception {
        String json = traceJson("""
                "actions": [
                  {"id": "action-1", "category": "element", "name": "CLICK", "status": "failed",
                   "locator": "", "url": "https://shop.example/checkout", "message": "step failed",
                   "exception": {"type": "org.openqa.selenium.TimeoutException", "message": "Timed out waiting"},
                   "durationMs": 15}
                ],
                "network": [{"url": "https://shop.example/ok", "status": 200, "method": "GET"}],
                "console": [{}, {"level": "", "message": ""}]
                """);
        Path jsonDir = Files.createDirectories(workspace.resolve("traces/json-only"));
        Files.writeString(jsonDir.resolve("shaft-trace.json"), json, StandardCharsets.UTF_8);
        Path zipDir = Files.createDirectories(workspace.resolve("traces/zip-only"));
        writeZip(zipDir.resolve("shaft-trace.zip"), json);
        Path raw = workspace.resolve("notes/raw-trace.json");
        Files.createDirectories(raw.getParent());
        Files.writeString(raw, json, StandardCharsets.UTF_8);
        Path indexDir = Files.createDirectories(workspace.resolve("traces/index-only"));
        Files.writeString(indexDir.resolve("index.json"), """
                {"testId":"orphan","generatedAt":"not-a-date","entries":[]}
                """, StandardCharsets.UTF_8);
        TraceService service = service(workspace);

        assertEquals("CLICK", service.traceSummarize(relative(workspace, jsonDir)).failedAction().name());
        assertEquals("CLICK", service.traceSummarize(relative(workspace, zipDir)).failedAction().name());
        var read = service.traceRead(relative(workspace, raw), 0);
        assertFalse(read.truncated());
        assertTrue(read.content().contains("TimeoutException"), read.content());
        assertTrue(service.traceSummarize(relative(workspace, raw)).recommendations().stream()
                .anyMatch(item -> item.contains("evidence-backed SHAFT wait")));
        IllegalArgumentException missing = assertThrows(IllegalArgumentException.class,
                () -> service.traceSummarize(relative(workspace, indexDir)));
        assertTrue(missing.getMessage().contains("shaft-trace.json"));

        var viewer = service.traceOpenViewer(relative(workspace, jsonDir));
        assertEquals("", viewer.viewerPath());
        assertTrue(viewer.warnings().getFirst().contains("No SHAFT Trace Report.html"));

        Files.createDirectories(workspace.resolve("target/shaft-traces/dated"));
        Files.writeString(workspace.resolve("target/shaft-traces/note.txt"), "not an index", StandardCharsets.UTF_8);
        assertTrue(service.traceLatest(5).warnings().stream()
                .anyMatch(warning -> warning.contains("No SHAFT trace indexes")));
        Files.writeString(workspace.resolve("target/shaft-traces/dated/index.json"), """
                {"testId":"dated","generatedAt":"not-a-date","entries":[]}
                """, StandardCharsets.UTF_8);
        assertEquals("dated", service.traceLatest(5).traces().getFirst().testId());
    }

    @Test
    void traceLatestWarnsWhenTheTraceTreeCannotBeListed(@TempDir Path workspace) throws Exception {
        Path locked = Files.createDirectories(workspace.resolve("target/shaft-traces/locked"));
        Set<PosixFilePermission> original = Files.getPosixFilePermissions(locked);
        Files.setPosixFilePermissions(locked, EnumSet.noneOf(PosixFilePermission.class));
        try {
            var latest = service(workspace).traceLatest(5);
            assertTrue(latest.warnings().stream().anyMatch(warning -> warning.contains("Could not scan")),
                    latest.warnings().toString());
        } finally {
            Files.setPosixFilePermissions(locked, original);
        }
    }

    @Test
    void doctorAnalyzeTraceSeparatesTimeoutAssertAndUnknown(@TempDir Path workspace) throws Exception {
        TraceService service = service(workspace);
        Path timeout = writeRaw(workspace, "timeout.json", actionTrace(
                "CLICK", "org.openqa.selenium.TimeoutException", "Timed out waiting", "step failed"));
        Path assertion = writeRaw(workspace, "assert.json", actionTrace(
                "CHECK", "java.lang.AssertionError", "values differ", "step failed"));
        Path unknown = writeRaw(workspace, "unknown.json", actionTrace(
                "CUSTOM", "java.lang.RuntimeException", "Something unexpected", "step failed"));

        var timeoutReport = service.doctorAnalyzeTrace(relative(workspace, timeout), "playwright");
        var assertReport = service.doctorAnalyzeTrace(relative(workspace, assertion), "webdriver");
        var unknownReport = service.doctorAnalyzeTrace(relative(workspace, unknown), null);

        assertEquals(CauseCategory.TIMING_SYNCHRONIZATION, timeoutReport.primaryCause());
        assertEquals("Add an evidence-backed wait or state assertion",
                timeoutReport.diagnosis().remediations().getFirst().title());
        assertTrue(timeoutReport.diagnosis().remediations().getFirst().action().contains("smallest SHAFT wait"),
                timeoutReport.diagnosis().remediations().getFirst().action());
        assertTrue(timeoutReport.diagnosis().missingEvidence().stream()
                .anyMatch(item -> item.contains("No source context")));
        assertEquals(CauseCategory.TEST, assertReport.primaryCause());
        assertEquals("Inspect trace evidence before changing test code",
                assertReport.diagnosis().remediations().getFirst().title());
        assertTrue(assertReport.diagnosis().remediations().getFirst().action().contains("Classify whether"),
                assertReport.diagnosis().remediations().getFirst().action());
        assertEquals(CauseCategory.UNKNOWN, unknownReport.primaryCause());
        assertEquals("Inspect trace evidence before changing test code",
                unknownReport.diagnosis().remediations().getFirst().title());
        assertTrue(unknownReport.codeBlocks().stream()
                .anyMatch(block -> "Investigation checklist".equals(block.title())
                        && block.kind() == McpCodeBlock.Kind.INVESTIGATION));
    }


    @Test
    void retroToolsAndMultiModuleTraceAndCatalogSearchWorkEndToEnd(@TempDir Path workspace) throws Exception {
        TraceService service = service(workspace);
        ObjectMapper mapper = new ObjectMapper();

        Path subTraceDir = Files.createDirectories(workspace.resolve("module-a/target/shaft-traces/sub-fail"));
        String multiStepJson = traceJson("""
                "actions": [
                  {"id":"a1","category":"browser","name":"OPEN","status":"passed","durationMs":5},
                  {"id":"a2","category":"element","name":"CLICK","status":"failed","durationMs":9}
                ], "timeline": ["%s"], "padding": "%s"
                """.formatted("tok" + "en=secret-123", "p".repeat(1200)));
        Files.writeString(subTraceDir.resolve("shaft-trace.json"), multiStepJson, StandardCharsets.UTF_8);
        Files.writeString(subTraceDir.resolve("index.json"), """
                {"testId":"sub-fail","generatedAt":"2026-12-10T10:00:00Z","entries":{"json":"shaft-trace.json"}}
                """, StandardCharsets.UTF_8);

        Path durableDir = Files.createDirectories(workspace.resolve(".shaft/state/traces/durable-fail"));
        Files.writeString(durableDir.resolve("shaft-trace.json"), multiStepJson, StandardCharsets.UTF_8);
        Files.writeString(durableDir.resolve("index.json"), """
                {"testId":"durable-fail","generatedAt":"2026-12-11T10:00:00Z","entries":{"json":"shaft-trace.json"}}
                """, StandardCharsets.UTF_8);

        Path targetDurableDir = Files.createDirectories(workspace.resolve("target/.shaft/state/traces/target-durable-fail"));
        Files.writeString(targetDurableDir.resolve("shaft-trace.json"), multiStepJson, StandardCharsets.UTF_8);
        Files.writeString(targetDurableDir.resolve("index.json"), """
                {"testId":"target-durable-fail","generatedAt":"2026-12-12T10:00:00Z","entries":{"json":"shaft-trace.json"}}
                """, StandardCharsets.UTF_8);

        var latestBoxed = service.traceLatest(Integer.valueOf(10));
        assertEquals(3, latestBoxed.traces().size());
        assertEquals("target-durable-fail", latestBoxed.traces().getFirst().testId());

        var sliced = service.traceRead(latestBoxed.traces().getFirst().tracePath(), Integer.valueOf(850), Integer.valueOf(1));
        assertTrue(sliced.truncated());
        assertTrue(sliced.content().length() <= 850);
        var parsedSlice = mapper.readTree(sliced.content());
        assertTrue(parsedSlice.path("truncated").asBoolean());
        assertEquals(1, parsedSlice.path("actions").size());

        var r1 = service.retroRecord("Checkout pay timeout", "TimeoutException #pay", "web", "TIMING",
                "high", "run-1", "first shard", "CheckoutTest#pay", List.of("src/CheckoutTest.java"), false);
        assertFalse(r1.item().persistent());
        var r2 = service.retroRecord("Checkout pay timeout", "TimeoutException #pay", "web", "TIMING",
                "high", "run-2", "second shard", "CheckoutTest#pay", List.of("src/CheckoutTest.java"), false);
        assertTrue(r2.item().persistent());

        var briefView = service.retroQuery("brief", "active", "web", List.of("CheckoutTest.java"), null, false, 3);
        assertFalse(briefView.brief().isEmpty());
        assertEquals(1, briefView.matchCount());
        var textMatchView = service.retroQuery("query", "active", "web", List.of(), "TimeoutException", false, 10);
        assertEquals(1, textMatchView.matchCount());

        var resolved = service.retroUpdate("resolve", r2.item().id(), null, "Added wait", null, null, null);
        assertEquals("resolved", resolved.item().status());
        service.retroUpdate("observe", null, null, null, "CheckoutTest#pay", true, "p1");
        service.retroUpdate("observe", null, null, null, "CheckoutTest#pay", true, "p2");
        var obs3 = service.retroUpdate("observe", null, null, null, "CheckoutTest#pay", true, "p3");
        assertEquals("verified", obs3.item().status());

        Map<String, Object> visualDiff = McpToolCatalogSearch.search("visual diff", "", 10);
        assertTrue(((Number) visualDiff.get("matchCount")).intValue() >= 1);
        Map<String, Object> configSurface = McpToolCatalogSearch.search("", "config", 25);
        assertTrue(((Number) configSurface.get("matchCount")).intValue() >= 2);
        Map<String, Object> retroSurface = McpToolCatalogSearch.search("", "retro", 10);
        assertEquals(3, ((Number) retroSurface.get("matchCount")).intValue());

        assertEquals("error", service.retroUpdate("invalid-action", r2.item().id(), null, null, null, null, null).status());
        assertTrue(service.retroUpdate("promote", r1.item().id(), null, "Promoted", null, null, null).item().persistent());
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                () -> service.retroUpdate("observe", null, null, null, "CheckoutTest#pay", null, null));
        assertEquals(1, service.retroQuery("query", "verified", "web", List.of(), "CheckoutTest#pay", true, 10).matchCount());
        assertEquals(0, service.retroQuery("query", "verified", "web", List.of(), "NoSuchQueryMatch", true, 10).matchCount());
    }

    @Test
    void traceReadSlicesUnparsedArrayUnderBudgetAndMultiTierPrunedTraces(@TempDir Path root) throws Exception {
        TraceService service = service(root);
        Path tracesDir = Files.createDirectories(root.resolve("target/traces"));
        Files.createDirectories(root.resolve("a/b/c/d/e"));

        Path arrSmall = writeRaw(tracesDir, "array-small-trace.json", "[1,2,3]");
        var arrSmallView = service.traceRead(relative(root, arrSmall), Integer.valueOf(180), null);
        assertEquals("[1,2,3]", arrSmallView.content());
        assertFalse(arrSmallView.truncated());

        Path arrBig = writeRaw(tracesDir, "array-big-trace.json", "[\"" + "y".repeat(250) + "\"]");
        var arrBigView = service.traceRead(relative(root, arrBig), Integer.valueOf(120), null);
        assertEquals("{\"truncated\":true}", arrBigView.content());
        assertTrue(arrBigView.truncated());

        String richJson = """
                {
                  "schemaVersion": "1.0",
                  "generatedAt": "2026-06-26T10:00:00Z",
                  "source": {"file": "CheckoutTest.java", "fileContent": "%s"},
                  "locatorHealth": [{"id": "btn", "score": 0.9}, {"id": "pay", "score": 0.8}],
                  "timeline": ["step-1", "step-2", "step-3", "step-4", "step-5"],
                  "session": {"events": [{"a":1},{"a":2},{"a":3},{"a":4}], "artifacts": ["a.png"]},
                  "evidence": {
                    "actions": [
                      {"id": "1", "domSnapshotBefore": "dom", "domSnapshotAfter": "dom", "screenshot": "img"},
                      {"id": "2"},
                      {"id": "3"},
                      {"id": "4"}
                    ],
                    "network": [{"url": "https://x.test"}],
                    "console": [{"msg": "warn"}]
                  },
                  "attachments": []
                }
                """.formatted("code-".repeat(80));
        Path richPath = writeRaw(tracesDir, "rich-trace.json", richJson);
        String relRich = relative(root, richPath);

        assertTrue(service.traceRead(relRich, Integer.valueOf(5000), Integer.valueOf(2)).truncated());
        assertTrue(service.traceRead(relRich, Integer.valueOf(800), null).truncated());
        assertTrue(service.traceRead(relRich, Integer.valueOf(350), null).truncated());
        var passTwo = service.traceRead(relRich, Integer.valueOf(500), null);
        assertTrue(passTwo.truncated());
        var passMinimal = service.traceRead(relRich, Integer.valueOf(140), null);
        assertTrue(passMinimal.truncated());
        var passTiny = service.traceRead(relRich, Integer.valueOf(5), null);
        assertTrue(passTiny.truncated());
        assertTrue(service.traceLatest(Integer.valueOf(5)).traces().isEmpty());
    }

    private static TraceService service(Path root) {
        return new TraceService(McpWorkspacePolicy.of(root), new McpDoctorRemediationService());
    }

    private static String passedResult(String id) {
        return """
                {"uuid":"%s","historyId":"%s","name":"%s","status":"passed","start":1,"stop":2}
                """.formatted(id, id, id);
    }

    private static Path writeRaw(Path root, String name, String json) throws Exception {
        Path path = root.resolve(name);
        Files.writeString(path, json, StandardCharsets.UTF_8);
        return path;
    }

    private static String actionTrace(String name, String type, String exceptionMessage, String message) {
        return traceJson("""
                "actions": [
                  {"id": "action-1", "category": "custom", "name": "%s", "status": "failed",
                   "locator": "", "url": "https://shop.example/checkout", "message": "%s",
                   "exception": {"type": "%s", "message": "%s"}, "durationMs": 10}
                ]
                """.formatted(name, message, type, exceptionMessage));
    }

    private static String traceJson(String extraFields) {
        return """
                {
                  "schemaVersion": "1.0",
                  "generatedAt": "2026-06-26T10:00:00Z",
                  "test": {
                    "className": "CheckoutTest",
                    "methodName": "payShouldFail",
                    "displayName": "CheckoutTest.payShouldFail",
                    "status": "failed"
                  },
                  "exception": {"type": "", "message": ""},
                  "source": {"file": "", "line": "", "snippet": ""},
                  %s,
                  "attachments": []
                }
                """.formatted(extraFields);
    }

    private static void writeZip(Path archive, String json) throws Exception {
        try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(archive))) {
            zip.putNextEntry(new ZipEntry("shaft-trace.json"));
            zip.write(json.getBytes(StandardCharsets.UTF_8));
            zip.closeEntry();
        }
    }

    private static String relative(Path root, Path path) {
        return root.toAbsolutePath().normalize()
                .relativize(path.toAbsolutePath().normalize())
                .toString()
                .replace('\\', '/');
    }
}
