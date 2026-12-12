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
import java.util.regex.Pattern;

/**
 * In-memory tool discovery index for {@code tools_search}. Scans registered {@link McpToolsets}
 * service classes via reflection so agents with minimal preset slices can still discover tools
 * across any SHAFT surface on demand without loading every schema upfront.
 */
final class McpToolCatalogSearch {
    private static final Pattern QUERY_SPLIT = Pattern.compile("[^a-z0-9_]+");
    private static final Map<String, List<String>> SURFACE_GROUPS = Map.ofEntries(
            Map.entry("web", List.of("engine", "browser", "element", "visual")),
            Map.entry("mobile", List.of("engine", "mobile", "element")),
            Map.entry("api-db", List.of("api", "db")),
            Map.entry("apidb", List.of("api", "db")),
            Map.entry("cli", List.of("cli")),
            Map.entry("file", List.of("cli")),
            Map.entry("cli-file", List.of("cli")),
            Map.entry("terminal", List.of("cli")),
            Map.entry("config", List.of("properties", "project", "infrastructure")),
            Map.entry("properties", List.of("properties")),
            Map.entry("desktop", List.of("desktop", "capture", "visual")),
            Map.entry("engine", List.of("engine", "browser", "mobile", "desktop")),
            Map.entry("visual", List.of("visual", "capture", "design")),
            Map.entry("triage", List.of("doctor", "trace", "healer")),
            Map.entry("authoring", List.of("capture", "planner", "coding-partner", "design",
                    "test-automation", "project", "guide")));
    private static final List<ToolDescriptor> CATALOG = buildCatalog();

    private McpToolCatalogSearch() {
    }

    static Map<String, Object> search(@Nullable String query, @Nullable String surface, int limit) {
        String normalizedQuery = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        String normalizedSurface = surface == null ? "" : surface.trim().toLowerCase(Locale.ROOT);
        int boundedLimit = Math.max(1, Math.min(limit <= 0 ? 20 : limit, 100));
        List<String> tokens = splitTokens(normalizedQuery);
        List<ScoredMatch> scored = collectMatches(tokens, normalizedQuery, normalizedSurface);
        List<Map<String, String>> matches = new ArrayList<>();
        for (int i = 0; i < Math.min(boundedLimit, scored.size()); i++) {
            ToolDescriptor entry = scored.get(i).entry();
            matches.add(Map.of(
                    "name", entry.name,
                    "group", entry.groupKey,
                    "service", entry.serviceClass,
                    "description", entry.description));
        }
        Map<String, Object> response = new LinkedHashMap<>();
        response.put("totalTools", CATALOG.size());
        response.put("matchCount", matches.size());
        response.put("presets", McpToolsets.presetDefinitions());
        response.put("matches", matches);
        return response;
    }

    private static List<ScoredMatch> collectMatches(
            List<String> tokens, String rawQuery, String normalizedSurface) {
        List<ScoredMatch> scored = new ArrayList<>();
        for (ToolDescriptor entry : CATALOG) {
            if (!isSurfaceAllowed(entry, normalizedSurface)) {
                continue;
            }
            int score = scoreEntry(entry, tokens, rawQuery);
            if (score > 0) {
                scored.add(new ScoredMatch(entry, score));
            }
        }
        scored.sort(Comparator.comparingInt(ScoredMatch::score).reversed()
                .thenComparing(item -> item.entry().name));
        return scored;
    }

    private static boolean isSurfaceAllowed(ToolDescriptor entry, String surface) {
        if (surface.isEmpty() || "all".equals(surface)) {
            return true;
        }
        return matchesSurface(entry, surface);
    }

    private static boolean matchesSurface(ToolDescriptor entry, String surface) {
        if ("retro".equals(surface)) {
            return entry.name.toLowerCase(Locale.ROOT).startsWith("retro_")
                    || "retro".equals(entry.groupKey);
        }
        if (entry.groupKey.equals(surface)) {
            return true;
        }
        List<String> mappedGroups = SURFACE_GROUPS.get(surface);
        if (mappedGroups != null) {
            return mappedGroups.contains(entry.groupKey);
        }
        return entry.name.toLowerCase(Locale.ROOT).startsWith(surface);
    }

    private static int scoreEntry(ToolDescriptor entry, List<String> tokens, String rawQuery) {
        if (tokens.isEmpty()) {
            return 1;
        }
        String lowerName = entry.name.toLowerCase(Locale.ROOT);
        String corpus = lowerName + " " + entry.groupKey.toLowerCase(Locale.ROOT) + " "
                + entry.serviceClass.toLowerCase(Locale.ROOT) + " "
                + entry.description.toLowerCase(Locale.ROOT);
        int total = lowerName.equals(rawQuery) ? 50 : (lowerName.contains(rawQuery) ? 20 : 0);
        for (String token : tokens) {
            int tokenScore = scoreSingleToken(token, lowerName, entry.groupKey, corpus);
            if (tokenScore == 0) {
                return 0;
            }
            total += tokenScore;
        }
        return total;
    }

    private static int scoreSingleToken(String token, String lowerName, String groupKey, String corpus) {
        if (lowerName.contains(token)) {
            return 12;
        }
        if (groupKey.toLowerCase(Locale.ROOT).contains(token)) {
            return 8;
        }
        if (corpus.contains(token)) {
            return 4;
        }
        return stemMatch(token, corpus) ? 2 : 0;
    }

    private static boolean stemMatch(String token, String corpus) {
        if (token.length() < 4) {
            return false;
        }
        String stem = token.substring(0, Math.min(token.length() - 1, 5));
        return corpus.contains(stem);
    }

    private static List<String> splitTokens(String normalizedQuery) {
        if (normalizedQuery.isEmpty()) {
            return List.of();
        }
        List<String> out = new ArrayList<>();
        for (String part : QUERY_SPLIT.split(normalizedQuery, -1)) {
            if (!part.isBlank()) {
                out.add(part);
            }
        }
        return out;
    }

    private static List<ToolDescriptor> buildCatalog() {
        List<ToolDescriptor> items = new ArrayList<>();
        for (Map.Entry<String, Class<?>> group : McpToolsets.registeredServiceTypes().entrySet()) {
            String key = group.getKey();
            if ("gateway".equals(key)) {
                continue;
            }
            collectServiceTools(items, key, group.getValue());
        }
        items.sort(Comparator.comparing(ToolDescriptor::name));
        return List.copyOf(items);
    }

    private static void collectServiceTools(List<ToolDescriptor> items, String key, Class<?> type) {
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

    private record ToolDescriptor(String name, String description, String groupKey, String serviceClass) {
    }

    private record ScoredMatch(ToolDescriptor entry, int score) {
    }
}
