package com.shaft.mcp;

import org.jspecify.annotations.Nullable;
import org.springframework.ai.mcp.annotation.McpTool;
import org.springframework.ai.tool.annotation.Tool;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * In-memory tool discovery index for {@code tools_search}. Scans registered {@link McpToolsets}
 * service classes via reflection so agents with minimal preset slices can still discover tools
 * across any SHAFT surface on demand without loading every schema upfront.
 */
final class McpToolCatalogSearch {
    private static final List<ToolDescriptor> CATALOG = buildCatalog();

    private McpToolCatalogSearch() {
    }

    static Map<String, Object> search(@Nullable String query, @Nullable String surface, int limit) {
        String normalizedQuery = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        String normalizedSurface = surface == null ? "" : surface.trim().toLowerCase(Locale.ROOT);
        int boundedLimit = Math.max(1, Math.min(limit <= 0 ? 20 : limit, 100));
        List<Map<String, String>> matches = new ArrayList<>();
        for (ToolDescriptor entry : CATALOG) {
            if (matchesFilters(entry, normalizedQuery, normalizedSurface)) {
                matches.add(Map.of(
                        "name", entry.name,
                        "group", entry.groupKey,
                        "service", entry.serviceClass,
                        "description", entry.description));
                if (matches.size() >= boundedLimit) {
                    break;
                }
            }
        }
        Map<String, Object> response = new LinkedHashMap<>();
        response.put("totalTools", CATALOG.size());
        response.put("matchCount", matches.size());
        response.put("presets", McpToolsets.presetDefinitions());
        response.put("matches", matches);
        return response;
    }

    private static boolean matchesFilters(ToolDescriptor entry, String normalizedQuery, String normalizedSurface) {
        if (!normalizedSurface.isEmpty() && !"all".equals(normalizedSurface) && !matchesSurface(entry, normalizedSurface)) {
            return false;
        }
        if (normalizedQuery.isEmpty()) {
            return true;
        }
        return entry.name.toLowerCase(Locale.ROOT).contains(normalizedQuery)
                || entry.description.toLowerCase(Locale.ROOT).contains(normalizedQuery)
                || entry.groupKey.toLowerCase(Locale.ROOT).contains(normalizedQuery);
    }

    private static boolean matchesSurface(ToolDescriptor entry, String surface) {
        if (entry.groupKey.equals(surface)) {
            return true;
        }
        return switch (surface) {
            case "web" -> List.of("engine", "browser", "element").contains(entry.groupKey);
            case "mobile" -> List.of("engine", "mobile", "element").contains(entry.groupKey);
            case "api-db", "apidb" -> List.of("api", "db").contains(entry.groupKey);
            case "cli", "file", "cli-file", "terminal" -> "cli".equals(entry.groupKey);
            case "triage" -> List.of("doctor", "trace", "healer").contains(entry.groupKey);
            case "authoring" -> List.of("capture", "planner", "coding-partner", "design",
                    "test-automation", "project", "guide").contains(entry.groupKey);
            default -> entry.name.toLowerCase(Locale.ROOT).startsWith(surface);
        };
    }

    private static List<ToolDescriptor> buildCatalog() {
        List<ToolDescriptor> items = new ArrayList<>();
        for (Map.Entry<String, Class<?>> group : McpToolsets.registeredServiceTypes().entrySet()) {
            String key = group.getKey();
            if ("gateway".equals(key)) {
                continue;
            }
            Class<?> type = group.getValue();
            for (Method method : type.getDeclaredMethods()) {
                Tool tool = method.getAnnotation(Tool.class);
                if (tool != null && !tool.name().isBlank()) {
                    items.add(new ToolDescriptor(tool.name(), tool.description(), key, type.getSimpleName()));
                    continue;
                }
                McpTool mcpTool = method.getAnnotation(McpTool.class);
                if (mcpTool != null && !mcpTool.name().isBlank()) {
                    items.add(new ToolDescriptor(mcpTool.name(), mcpTool.description(), key, type.getSimpleName()));
                }
            }
        }
        items.sort(Comparator.comparing(ToolDescriptor::name));
        return List.copyOf(items);
    }

    private record ToolDescriptor(String name, String description, String groupKey, String serviceClass) {
    }
}
