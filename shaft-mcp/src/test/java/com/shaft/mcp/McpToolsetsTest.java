package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.springframework.ai.tool.ToolCallback;
import org.springframework.ai.tool.definition.DefaultToolDefinition;
import org.springframework.ai.tool.definition.ToolDefinition;
import org.springframework.ai.tool.metadata.ToolMetadata;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpToolsetsTest {

    @Test
    void unsetAndBlankDefaultToGatewayWhileAllAndWildcardExposeDomainServices() {
        Map<String, List<String>> grouped = sample();
        assertEquals(List.of("shaft_find_tools"), McpToolsets.filter(null, grouped));
        assertEquals(List.of("shaft_find_tools"), McpToolsets.filter("", grouped));
        assertEquals(List.of("shaft_find_tools"), McpToolsets.filter("   ", grouped));
        assertEquals(List.of("shaft_find_tools"), McpToolsets.filter(" , ", grouped));

        List<String> expectedDomain = List.of(
                "driver_initialize", "browser_navigate", "element_click", "capture_start", "trace_latest");
        assertEquals(expectedDomain, McpToolsets.filter("all", grouped));
        assertEquals(expectedDomain, McpToolsets.filter("  ALL  ", grouped));
        assertEquals(expectedDomain, McpToolsets.filter("*", grouped));
    }

    @Test
    void namedGroupsIncludeRetroAliasAreCaseInsensitiveAndRejectUnknownNames() {
        Map<String, List<String>> grouped = sample();
        assertEquals(List.of("driver_initialize", "browser_navigate", "element_click"),
                McpToolsets.filter(" Browser, element ,engine ", grouped));
        assertEquals(List.of("capture_start"), McpToolsets.filter("heal,capture", grouped));
        assertEquals(List.of("trace_latest"), McpToolsets.filter("retro", grouped));
        assertEquals(List.of("trace_latest"), McpToolsets.filter("TRACE", grouped));

        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class,
                () -> McpToolsets.filter("browser,not-a-group", grouped));
        assertTrue(failure.getMessage().contains("not-a-group"), failure.getMessage());
        assertTrue(failure.getMessage().contains("Valid groups:"), failure.getMessage());
        for (String group : List.of(
                "*", "all", "browser", "element", "engine", "capture", "mobile", "design", "trace", "retro",
                "doctor", "infrastructure", "setup", "heal", "healer", "project", "autobot", "guide",
                "planner", "coding-partner", "test-automation", "report",
                "properties", "visual", "gateway", "config")) {
            assertTrue(failure.getMessage().contains(group), failure.getMessage());
        }
    }

    @Test
    void blankPropertyFallsBackToEnvironmentOrGatewayDefault() {
        assertEquals("", McpToolsets.resolve(null, null));
        assertEquals("", McpToolsets.resolve("   ", null));
        assertEquals("browser", McpToolsets.resolve(null, "browser"));
        assertEquals("element", McpToolsets.resolve("element", "browser"));
        assertEquals(List.of("browser_navigate"),
                McpToolsets.filter(McpToolsets.resolve(null, "browser"), sample()));
        assertEquals(List.of("shaft_find_tools"),
                McpToolsets.filter(McpToolsets.resolve("   ", "   "), sample()));
    }

    @Test
    void schemaStripRemovesOnlyTheTopLevelDialectUrl() {
        String stripped = McpToolsets.stripSchemaJson(
                "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"type\":\"object\","
                        + "\"additionalProperties\":false,\"properties\":{\"url\":{\"type\":\"string\","
                        + "\"description\":\"page\"}},\"required\":[\"url\"]}");
        assertTrue(stripped.contains("\"additionalProperties\":false"), stripped);
        assertTrue(stripped.contains("\"description\":\"page\""), stripped);
        assertTrue(stripped.contains("\"required\":[\"url\"]"), stripped);
        assertFalse(stripped.contains("$schema"), stripped);
    }

    @Test
    void strippedCallbackReturnsTheDelegateToolMetadata() {
        ToolMetadata directMetadata = ToolMetadata.builder().returnDirect(true).build();
        String rawSchema = "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"type\":\"object\"}";
        ToolCallback sourceCallback = new ToolCallback() {
            @Override
            public ToolDefinition getToolDefinition() {
                return DefaultToolDefinition.builder()
                        .name("driver_initialize")
                        .description("start a driver")
                        .inputSchema(rawSchema)
                        .build();
            }

            @Override
            public ToolMetadata getToolMetadata() {
                return directMetadata;
            }

            @Override
            public String call(String toolInput) {
                return toolInput;
            }
        };

        List<ToolCallback> exposed = McpToolsets.exposeCallbacks("engine", Map.of("engine", List.of(sourceCallback)));

        assertEquals(1, exposed.size());
        ToolCallback exposedCallback = exposed.get(0);
        assertSame(directMetadata, exposedCallback.getToolMetadata());
        assertTrue(exposedCallback.getToolMetadata().returnDirect());
        assertFalse(exposedCallback.getToolDefinition().inputSchema().contains("$schema"),
                exposedCallback.getToolDefinition().inputSchema());
        assertTrue(sourceCallback.getToolDefinition().inputSchema().contains("$schema"));
    }

    private static Map<String, List<String>> sample() {
        Map<String, List<String>> grouped = new LinkedHashMap<>();
        grouped.put("engine", List.of("driver_initialize"));
        grouped.put("browser", List.of("browser_navigate"));
        grouped.put("element", List.of("element_click"));
        grouped.put("capture", List.of("capture_start"));
        grouped.put("trace", List.of("trace_latest"));
        grouped.put("gateway", List.of("shaft_find_tools"));
        return grouped;
    }
}
