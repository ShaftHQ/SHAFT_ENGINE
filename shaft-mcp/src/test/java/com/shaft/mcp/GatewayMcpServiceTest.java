package com.shaft.mcp;





import java.util.ArrayList;
import org.jspecify.annotations.Nullable;
import io.modelcontextprotocol.server.McpSyncServerExchange;
import com.shaft.capture.runtime.CaptureManager;
import com.shaft.pilot.agent.LocalAgentService;
import com.shaft.pilot.ai.AiResponse;
import com.shaft.pilot.ai.AiUsage;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.ai.support.ToolCallbacks;
import org.springframework.ai.tool.ToolCallback;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import tools.jackson.databind.node.JsonNodeFactory;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class GatewayMcpServiceTest {

    @Test
    void gatewayExposesFourToolsUnderCompactByteBudgetAndSearchExcludesGateway(@TempDir Path temp) {
        TerminalFileMcpService cli = new TerminalFileMcpService(
                McpWorkspacePolicy.of(temp), McpProcessRunner.system());
        GatewayMcpService gateway = new GatewayMcpService(List.of(cli));

        List<ToolCallback> gwCallbacks = List.of(ToolCallbacks.from(gateway));
        assertEquals(4, gwCallbacks.size());
        List<McpToolsets.ToolView> views = McpToolsets.views(gwCallbacks, List.of());
        int bytes = McpToolsets.compactToolsListBytes(views);
        assertTrue(bytes <= 2_048, "Gateway tools/list payload exceeded 2048 B: " + bytes);

        Map<String, Object> searchAll = McpToolCatalogSearch.search("", "gateway", 10);
        @SuppressWarnings("unchecked")
        List<Map<String, String>> matches = (List<Map<String, String>>) Objects.requireNonNull(searchAll.get("matches"));
        assertFalse(matches.stream().anyMatch(m -> String.valueOf(m.get("name")).startsWith("shaft_call_")));
    }

    @Test
    void gatewayListsSearchesDescribesValidatesAndDispatches(@TempDir Path temp) {
        TerminalFileMcpService cli = new TerminalFileMcpService(
                McpWorkspacePolicy.of(temp), McpProcessRunner.system());
        GatewayMcpService gateway = new GatewayMcpService(List.of(cli));

        Map<String, Object> toolsets = gateway.listToolsets();
        assertTrue(toolsets.containsKey("presets"));
        assertTrue(toolsets.containsKey("toolsets"));

        Map<String, Object> found = gateway.findTools("file_read", "cli", 5);
        Number matchCount = (Number) Objects.requireNonNull(found.get("matchCount"));
        assertTrue(matchCount.intValue() >= 1);

        Map<String, Object> desc = gateway.describeTool("file_read");
        assertEquals("file_read", desc.get("name"));

        assertThrows(IllegalArgumentException.class, () -> gateway.describeTool("no_such_tool"));
        assertThrows(IllegalArgumentException.class, () -> gateway.callTool("shaft_call_tool", Map.of()));
        IllegalArgumentException typo = assertThrows(IllegalArgumentException.class,
                () -> gateway.callTool("file_read", Map.of("path", "a.txt", "maxChar", 5)));
        assertTrue(String.valueOf(typo.getMessage()).contains("didYouMean: `maxChars`"));
        assertThrows(IllegalArgumentException.class, () -> gateway.callTool("file_read", Map.of("path", "  ")));
        assertThrows(IllegalArgumentException.class, () -> gateway.callTool("file_read", Map.of("path", "a.txt", "maxChars", "bad")));
        assertThrows(IllegalArgumentException.class,
                () -> gateway.callTool("file_read", Map.of()));

        gateway.callTool("file_write", Map.of("path", "gateway-test.txt", "content", "gateway-ok"));
        @SuppressWarnings("unchecked")
        Map<String, Object> result = (Map<String, Object>) gateway.callTool(
                "file_read", Map.of("path", "gateway-test.txt"));
        assertNotNull(result);
        assertEquals("gateway-ok", result.get("content"));
    }

    @Test
    void gatewayForwardsReplayPageObjectAndTargetArgs(@TempDir Path temp) {
        List<String> seen = new ArrayList<>();
        CaptureService spy = new CaptureService(new CaptureManager(), McpWorkspacePolicy.of(temp), new McpCaptureCodeBlockService()) {
            @Override
            public McpCaptureReplayResult generateReplay(
                    String s, String o, String pkg, String cls,
                    boolean ow, boolean rp, boolean ai, boolean lai, boolean rai,
                    String dv, String be, @Nullable Boolean emitPo, @Nullable String pagesPkg,
                    @Nullable String tgt, @Nullable String after, @Nullable String tok, @Nullable McpSyncServerExchange ex) {
                seen.addAll(List.of(String.valueOf(emitPo), String.valueOf(pagesPkg), String.valueOf(tgt), String.valueOf(after)));
                return new McpCaptureReplayResult(Path.of("T.java"), null, null, null, true, List.of(), null, List.of());
            }
        };
        GatewayMcpService gw = new GatewayMcpService(List.of(spy));
        gw.callTool("capture_generate_replay", Map.of(
                "emitPageObject", true, "pagesPackage", "p.pages", "targetSource", "src/T.java", "insertAfter", "step1"));
        assertEquals(List.of("true", "p.pages", "src/T.java", "step1"), seen);

        CaptureService baseSpy = new CaptureService(new CaptureManager(), McpWorkspacePolicy.of(temp), new McpCaptureCodeBlockService()) {
            @Override
            public McpCaptureReplayResult generateReplay(
                    String s, String o, String pkg, String cls,
                    boolean ow, boolean rp, boolean ai, boolean lai, boolean rai, String dv) {
                seen.add("short:" + s);
                return new McpCaptureReplayResult(Path.of("T.java"), null, null, null, true, List.of(), null, List.of());
            }
        };
        GatewayMcpService gwShort = new GatewayMcpService(List.of(baseSpy));
        gwShort.callTool("capture_generate_replay", Map.of("sessionPath", "s.json"));
        assertTrue(seen.contains("short:s.json"));
        IllegalArgumentException unknown = assertThrows(IllegalArgumentException.class,
                () -> gwShort.callTool("file_rea", Map.of()));
        assertTrue(String.valueOf(unknown.getMessage()).contains("didYouMean"));
        assertThrows(IllegalArgumentException.class, () -> gwShort.callTool("file_read", Map.of("path", "a.txt", "maxChars", 10.5)));
        assertThrows(IllegalArgumentException.class, () -> new GatewayMcpService().callTool("test_automation_scenarios", Map.of()));

        try (AnnotationConfigApplicationContext ctx = new AnnotationConfigApplicationContext()) {
            TestAutomationService testAuto = new TestAutomationService(McpWorkspacePolicy.of(temp));
            ctx.registerBean(TestAutomationService.class, () -> testAuto);
            ctx.registerBean(GatewayMcpService.class);
            ctx.refresh();
            GatewayMcpService ctxGw = ctx.getBean(GatewayMcpService.class);
            assertNotNull(ctxGw.callTool("test_automation_scenarios", Map.of()));
            assertThrows(IllegalStateException.class, () -> ctxGw.callTool("capture_generate_replay", Map.of()));
        }

        AutobotService autobotSvc = new AutobotService(McpWorkspacePolicy.of(temp),
                new LocalAgentService(),
                req -> AiResponse.success("gemini", "m", JsonNodeFactory.instance.objectNode().put("answer", "ok"),
                        Duration.ofMillis(1), AiUsage.empty(), req.deterministicFallback()),
                k -> null);
        assertNotNull(autobotSvc.runLocalAgent("CODEX", null, "hi", null, null, null, (Integer) null, (Boolean) null));
        assertEquals("ok", autobotSvc.runProviderChat(null, null, null, "hi", null, (Integer) null, (Boolean) null).answer());
    }

    @Test
    void serviceNullableWrappersLexiconCatalogAndHealerBranches(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path lexicon = temp.resolve(DesignLexiconStore.RELATIVE);
        Files.createDirectories(lexicon.getParent());
        Files.writeString(lexicon, "first phrase\n\nsecond phrase\n", StandardCharsets.UTF_8);
        assertEquals(List.of("first phrase"), DesignLexiconStore.suggest(temp, "first").suggestions());
        Files.writeString(lexicon, "{\"other\":[]}", StandardCharsets.UTF_8);
        assertEquals("error", DesignLexiconStore.accept(temp, "another phrase").status());

        assertTrue(McpToolCatalogSearch.search("capture", "all", 5).containsKey("matches"));
        assertTrue(McpToolCatalogSearch.search("xyz", "all", 5).containsKey("matches"));

        assertNotNull(new DesignService(McpWorkspacePolicy.of(temp)).ingest(null, "missing-story.txt", null));
        TestAutomationService testAuto = new TestAutomationService(McpWorkspacePolicy.of(temp));
        assertFalse(testAuto.testAutomationScenarios("ui", "no-such-intent-xyz", 1).warnings().isEmpty());
        assertFalse(testAuto.testAutomationScenarios("nonexistent-area", "anything", 1).warnings().isEmpty());
        assertFalse(testAuto.checkGeneratedCode("java", "   ").warnings().isEmpty());
        assertNotNull(testAuto.generateFullstackCode("Sample", null, temp.toString(), null, null, null));

        CodingPartnerService partner = new CodingPartnerService(McpWorkspacePolicy.of(temp));
        assertNotNull(partner.plan(".", null, null, null, null, null, null));

        HealerService healer = new HealerService(McpWorkspacePolicy.of(temp),
                (cmd, dir, timeout) -> new HealerService.ProcessResult(0, false, "Tests run: 1, Failures: 0"));
        assertNotNull(healer.runFailedTest(".", List.of("mvn", "test"), null, null, null, null, null, null, null, null, null, null, null));
        assertNotNull(healer.verifyFocused(".", List.of("mvn", "compile"), null));

        BrowserService browser = new BrowserService(McpWorkspacePolicy.of(temp));
        assertThrows(RuntimeException.class, () -> browser.setWindowSize(null, null, null));
        assertThrows(RuntimeException.class, () -> browser.getPageDom(null));
        assertThrows(RuntimeException.class, () -> browser.openForIntent("about:blank", null, null, null));
        assertThrows(RuntimeException.class, () -> browser.takeScreenshot(null, null));
        assertThrows(RuntimeException.class, () -> browser.route(null, null, null, null, null, null));

        MobileService mobile = new MobileService(new EngineService(), McpWorkspacePolicy.of(temp));
        assertThrows(RuntimeException.class, () -> mobile.inspectorRecordStart("android", null, null, null, null, null, null, null, null, null, null, null, null, null, null, null, null, null, null));
        assertNotNull(mobile.inspectorRecordStop(null));
        assertThrows(RuntimeException.class, () -> mobile.getContexts(null));
        assertThrows(RuntimeException.class, () -> mobile.getAccessibilityTree(null));

        GatewayMcpService gateway = new GatewayMcpService(List.of(testAuto, new DummyPlainToolService()));
        assertNotNull(gateway.callTool("test_automation_scenarios", null));
        assertEquals(Map.of("tool", "dummy_plain_echo", "result", "\"plain-text-ok\""),
                gateway.callTool("dummy_plain_echo", Map.of("count", 10.5, "items", List.of("a"), "meta", Map.of("k", "v"))));
    }

    static class DummyPlainToolService {
        @org.springframework.ai.tool.annotation.Tool(name = "dummy_plain_echo", description = "echo")
        public String echo(Double count, List<String> items, Map<String, Object> meta) {
            return "plain-text-ok";
        }
    }
}
