package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.ai.tool.ToolCallback;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class GatewayMcpServiceTest {

    @Test
    void gatewayToolsetExposesFourToolsUnderCompactByteBudgetAndAllExcludesGateway(@TempDir Path temp) {
        GatewayMcpService gateway = new GatewayMcpService(List.of(new PropertiesMcpService(McpWorkspacePolicy.of(temp))));
        PropertiesMcpService props = new PropertiesMcpService(McpWorkspacePolicy.of(temp));
        Map<String, List<ToolCallback>> grouped = McpToolsets.groupServices(List.of(props, gateway));

        List<ToolCallback> gwCallbacks = McpToolsets.exposeCallbacks("gateway", grouped);
        assertEquals(4, gwCallbacks.size());
        List<McpToolsets.ToolView> views = McpToolsets.views(gwCallbacks, List.of());
        int bytes = McpToolsets.compactToolsListBytes(views);
        assertTrue(bytes <= 2_048, "Gateway tools/list payload exceeded 2048 B: " + bytes);

        List<ToolCallback> defaultCallbacks = McpToolsets.exposeCallbacks("all", grouped);
        assertFalse(defaultCallbacks.stream()
                .anyMatch(cb -> cb.getToolDefinition().name().startsWith("shaft_call_")));
        assertTrue(defaultCallbacks.stream()
                .anyMatch(cb -> cb.getToolDefinition().name().equals("properties_list")));
    }

    @Test
    void gatewayListsSearchesDescribesValidatesAndDispatches(@TempDir Path temp) {
        PropertiesMcpService props = new PropertiesMcpService(McpWorkspacePolicy.of(temp));
        GatewayMcpService gateway = new GatewayMcpService(List.of(props));

        Map<String, Object> toolsets = gateway.listToolsets();
        assertTrue(toolsets.containsKey("presets"));
        assertTrue(toolsets.containsKey("toolsets"));

        Map<String, Object> found = gateway.findTools("secrets", "properties", 5);
        assertTrue(((Number) found.get("matchCount")).intValue() >= 1);

        Map<String, Object> desc = gateway.describeTool("properties_list");
        assertEquals("properties_list", desc.get("name"));

        assertThrows(IllegalArgumentException.class, () -> gateway.describeTool("no_such_tool"));
        assertThrows(IllegalArgumentException.class, () -> gateway.callTool("shaft_call_tool", Map.of()));
        assertThrows(IllegalArgumentException.class,
                () -> gateway.callTool("properties_list", Map.of("bogusParam", "nope")));

        @SuppressWarnings("unchecked")
        Map<String, Object> result = (Map<String, Object>) gateway.callTool(
                "properties_list", Map.of("query", "targetBrowserName"));
        assertTrue(((Number) result.get("count")).intValue() >= 1);
    }
}
