package com.shaft.mcp;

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
        assertThrows(IllegalArgumentException.class,
                () -> gateway.callTool("file_read", Map.of("bogusParam", "nope")));
        assertThrows(IllegalArgumentException.class,
                () -> gateway.callTool("file_read", Map.of()));

        gateway.callTool("file_write", Map.of("path", "gateway-test.txt", "content", "gateway-ok"));
        @SuppressWarnings("unchecked")
        Map<String, Object> result = (Map<String, Object>) gateway.callTool(
                "file_read", Map.of("path", "gateway-test.txt"));
        assertNotNull(result);
        assertEquals("gateway-ok", result.get("content"));
    }
}
