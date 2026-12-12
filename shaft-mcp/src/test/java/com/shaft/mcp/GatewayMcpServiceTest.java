package com.shaft.mcp;





import java.util.ArrayList;
import org.jspecify.annotations.Nullable;
import io.modelcontextprotocol.server.McpSyncServerExchange;
import com.shaft.capture.runtime.CaptureManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.ai.support.ToolCallbacks;
import org.springframework.ai.tool.ToolCallback;

import java.nio.file.Path;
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
                    @Nullable String s, @Nullable String o, @Nullable String pkg, @Nullable String cls,
                    @Nullable Boolean ow, @Nullable Boolean rp, @Nullable Boolean ai, @Nullable Boolean lai, @Nullable Boolean rai,
                    @Nullable String dv, @Nullable String be, @Nullable Boolean emitPo, @Nullable String pagesPkg,
                    @Nullable String tgt, @Nullable String after, @Nullable String tok, @Nullable McpSyncServerExchange ex) {
                seen.addAll(List.of(String.valueOf(emitPo), String.valueOf(pagesPkg), String.valueOf(tgt), String.valueOf(after)));
                return new McpCaptureReplayResult("T.java", "", "", "", true, List.of(), null, List.of());
            }
        };
        GatewayMcpService gw = new GatewayMcpService(List.of(spy));
        gw.callTool("capture_generate_replay", Map.of(
                "emitPageObject", true, "pagesPackage", "p.pages", "targetSource", "src/T.java", "insertAfter", "step1"));
        assertEquals(List.of("true", "p.pages", "src/T.java", "step1"), seen);
    }
}
