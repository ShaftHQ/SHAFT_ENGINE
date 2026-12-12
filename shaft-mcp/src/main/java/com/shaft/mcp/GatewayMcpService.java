package com.shaft.mcp;

import io.modelcontextprotocol.server.McpSyncServerExchange;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.support.ToolCallbacks;
import org.springframework.ai.tool.ToolCallback;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.context.ApplicationContext;
import org.springframework.stereotype.Service;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * 4-tool lazy MCP gateway exposed when {@code SHAFT_MCP_TOOLSETS=gateway} (#8340).
 * Keeps {@code tools/list} under 2,048 bytes and avoids mid-session schema mutations.
 */
@Service
public final class GatewayMcpService {
    private static final String TOOL_INDEX_RESOURCE = "/META-INF/shaft-mcp/tool-index.json";
    private static final ObjectMapper MAPPER = new ObjectMapper();
    private static final Set<String> GATEWAY_TOOL_NAMES = Set.of(
            "shaft_list_toolsets", "shaft_find_tools", "shaft_describe_tool", "shaft_call_tool");

    @Autowired(required = false)
    private @Nullable ApplicationContext applicationContext;

    private final @Nullable List<Object> explicitServices;
    private volatile @Nullable Map<String, ToolCallback> cachedCallbacks;
    private volatile @Nullable CaptureService cachedCaptureService;
    private volatile @Nullable Map<String, JsonNode> cachedIndexByName;

    /** Creates the Spring-managed gateway service resolving domain beans lazily on dispatch. */
    public GatewayMcpService() {
        this.explicitServices = null;
    }

    /** Creates an isolated gateway instance backed by explicit domain service instances for tests. */
    GatewayMcpService(@Nullable List<Object> targetServices) {
        this.explicitServices = targetServices == null ? List.of() : List.copyOf(targetServices);
    }

    /** Lists registered domain toolsets, counts, and presets without loading tool schemas. */
    @Tool(name = "shaft_list_toolsets", description = "Lists SHAFT MCP toolsets, counts, and presets.")
    public Map<String, Object> listToolsets() {
        Map<String, JsonNode> byName = toolIndexByName();
        Map<String, Integer> serviceCounts = new LinkedHashMap<>();
        for (JsonNode entry : byName.values()) {
            String svc = entry.path("service").asText("");
            if (!svc.isBlank() && !"GatewayMcpService".equals(svc)) {
                serviceCounts.merge(svc, 1, Integer::sum);
            }
        }
        List<Map<String, Object>> toolsets = new ArrayList<>();
        for (Map.Entry<String, Class<?>> entry : McpToolsets.registeredServiceTypes().entrySet()) {
            if ("gateway".equals(entry.getKey())) {
                continue;
            }
            String className = entry.getValue().getSimpleName();
            toolsets.add(Map.of(
                    "toolset", entry.getKey(),
                    "service", className,
                    "toolCount", serviceCounts.getOrDefault(className, 0)));
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("totalDomainTools", byName.values().stream()
                .filter(n -> !"GatewayMcpService".equals(n.path("service").asText("")))
                .count());
        out.put("presets", McpToolsets.presetDefinitions());
        out.put("toolsets", toolsets);
        return out;
    }

    /** Searches domain tools by keyword, service group, or preset via {@link McpToolCatalogSearch}. */
    @Tool(name = "shaft_find_tools", description = "Finds SHAFT MCP tools by query or toolset.")
    public Map<String, Object> findTools(
            @ToolParam(description = "Search query") @Nullable String query,
            @ToolParam(required = false, description = "Optional toolset") @Nullable String toolset,
            @ToolParam(required = false, description = "Max results") @Nullable Integer limit) {
        int bounded = limit == null ? 10 : Math.max(1, Math.min(limit, 50));
        return McpToolCatalogSearch.search(query, toolset, bounded);
    }

    /** Returns parameter schema, description, and CLI syntax for a single tool name. */
    @Tool(name = "shaft_describe_tool", description = "Describes parameters and CLI form for one tool.")
    public Map<String, Object> describeTool(
            @ToolParam(description = "Exact tool name") String name) {
        String target = requireToolName(name);
        JsonNode entry = toolIndexByName().get(target);
        if (entry == null) {
            throw new IllegalArgumentException("Unknown SHAFT MCP tool: `" + target + "`.");
        }
        @SuppressWarnings("unchecked")
        Map<String, Object> converted = MAPPER.convertValue(entry, Map.class);
        return converted == null ? Map.of() : converted;
    }

    /** Validates arguments against tool-index metadata and dispatches to the registered service method. */
    @Tool(name = "shaft_call_tool", description = "Validates args and runs any SHAFT MCP tool.")
    public Object callTool(
            @ToolParam(description = "Exact tool name") String name,
            @ToolParam(required = false, description = "Tool argument map") @Nullable Map<String, Object> arguments) {
        String target = requireToolName(name);
        if (GATEWAY_TOOL_NAMES.contains(target)) {
            throw new IllegalArgumentException("Gateway tools cannot invoke `" + target + "` recursively.");
        }
        Map<String, Object> safeArgs = arguments == null ? Collections.emptyMap() : arguments;
        validateArguments(target, safeArgs);
        if ("capture_generate_replay".equals(target)) {
            return dispatchCaptureReplay(safeArgs);
        }
        ToolCallback callback = callbackMap().get(target);
        if (callback == null) {
            throw new IllegalArgumentException("No active handler registered for tool `" + target + "`.");
        }
        return dispatchCallback(target, callback, safeArgs);
    }

    private static Object dispatchCallback(
            String target, ToolCallback callback, Map<String, Object> safeArgs) {
        try {
            String argsJson = MAPPER.writeValueAsString(safeArgs);
            return parseCallbackResponse(target, callback.call(argsJson));
        } catch (RuntimeException ex) {
            throw ex;
        } catch (Exception ex) {
            throw new IllegalStateException("Gateway dispatch failed for `" + target + "`: " + ex.getMessage(), ex);
        }
    }

    private static Object parseCallbackResponse(String target, @Nullable String rawResult) throws Exception {
        if (rawResult == null || rawResult.isBlank()) {
            return Map.of("tool", target, "status", "ok");
        }
        String trimmed = rawResult.trim();
        if (trimmed.startsWith("{") || trimmed.startsWith("[")) {
            Object parsed = MAPPER.readValue(trimmed, Object.class);
            return parsed == null ? Map.of("tool", target, "status", "ok") : parsed;
        }
        return Map.of("tool", target, "result", rawResult);
    }

    private Object dispatchCaptureReplay(Map<String, Object> args) {
        ensureCallbackCache();
        CaptureService cs = cachedCaptureService;
        if (cs == null) {
            throw new IllegalStateException("CaptureService bean is unavailable for `capture_generate_replay`.");
        }
        String sessionPath = asBlankableText(args.get("sessionPath"));
        String outputDirectory = asBlankableText(args.get("outputDirectory"));
        String packageName = asBlankableText(args.get("packageName"));
        String className = asBlankableText(args.get("className"));
        String driverVariableName = asBlankableText(args.get("driverVariableName"));
        String backend = asBlankableText(args.get("backend"));
        boolean overwrite = asBoolean(args.get("overwrite"));
        boolean replay = asBoolean(args.get("replay"));
        boolean useAi = asBoolean(args.get("useAi"));
        boolean allowLocalAi = asBoolean(args.get("allowLocalAi"));
        boolean allowRemoteAi = asBoolean(args.get("allowRemoteAi"));
        if (backend.isBlank()) {
            return cs.generateReplay(
                    sessionPath,
                    outputDirectory,
                    packageName,
                    className,
                    overwrite,
                    replay,
                    useAi,
                    allowLocalAi,
                    allowRemoteAi,
                    driverVariableName);
        }
        return invokeCaptureGenerateReplayWithBackend(
                cs, sessionPath, outputDirectory, packageName, className,
                overwrite, replay, useAi, allowLocalAi, allowRemoteAi, driverVariableName, backend);
    }

    @SuppressWarnings("NullAway")
    private static Object invokeCaptureGenerateReplayWithBackend(
            CaptureService cs,
            String sessionPath,
            String outputDirectory,
            String packageName,
            String className,
            boolean overwrite,
            boolean replay,
            boolean useAi,
            boolean allowLocalAi,
            boolean allowRemoteAi,
            String driverVariableName,
            String backend) {
        // CaptureService#generateReplay handles null exchange in progressReporter(...) without @Nullable parameter mark.
        McpSyncServerExchange exchange = null;
        return cs.generateReplay(
                sessionPath,
                outputDirectory,
                packageName,
                className,
                overwrite,
                replay,
                useAi,
                allowLocalAi,
                allowRemoteAi,
                driverVariableName,
                backend,
                "",
                exchange);
    }

    private void validateArguments(String toolName, Map<String, Object> safeArgs) {
        JsonNode meta = toolIndexByName().get(toolName);
        if (meta == null) {
            if (!callbackMap().containsKey(toolName) && !"capture_generate_replay".equals(toolName)) {
                throw new IllegalArgumentException("Unknown SHAFT MCP tool: `" + toolName + "`.");
            }
            return;
        }
        Set<String> allowed = new LinkedHashSet<>();
        List<String> missing = new ArrayList<>();
        for (JsonNode param : meta.path("params")) {
            String paramName = param.path("name").asText("");
            if (paramName.isBlank()) {
                continue;
            }
            allowed.add(paramName);
            if (param.path("required").asBoolean(false) && !safeArgs.containsKey(paramName)) {
                missing.add(paramName);
            }
        }
        if (!missing.isEmpty()) {
            throw new IllegalArgumentException(
                    "Missing required parameter(s) for `" + toolName + "`: " + String.join(", ", missing));
        }
        List<String> unknown = safeArgs.keySet().stream()
                .filter(k -> !allowed.contains(k))
                .sorted()
                .toList();
        if (!unknown.isEmpty()) {
            throw new IllegalArgumentException(
                    "Unknown parameter(s) for `" + toolName + "`: " + String.join(", ", unknown));
        }
    }

    private Map<String, ToolCallback> callbackMap() {
        Map<String, ToolCallback> current = cachedCallbacks;
        if (current != null) {
            return current;
        }
        return ensureCallbackCache();
    }

    private synchronized Map<String, ToolCallback> ensureCallbackCache() {
        Map<String, ToolCallback> current = cachedCallbacks;
        if (current != null) {
            return current;
        }
        Map<String, ToolCallback> map = new LinkedHashMap<>();
        for (Object service : resolveTargetServices()) {
            if (service instanceof GatewayMcpService) {
                continue;
            }
            if (service instanceof CaptureService cs) {
                cachedCaptureService = cs;
            }
            for (ToolCallback cb : ToolCallbacks.from(service)) {
                map.put(cb.getToolDefinition().name(), cb);
            }
        }
        Map<String, ToolCallback> frozen = Collections.unmodifiableMap(map);
        cachedCallbacks = frozen;
        return frozen;
    }

    private List<Object> resolveTargetServices() {
        if (explicitServices != null) {
            return explicitServices;
        }
        ApplicationContext ctx = applicationContext;
        if (ctx == null) {
            return List.of();
        }
        List<Object> resolved = new ArrayList<>();
        for (Map.Entry<String, Class<?>> entry : McpToolsets.registeredServiceTypes().entrySet()) {
            if ("gateway".equals(entry.getKey())) {
                continue;
            }
            try {
                resolved.add(ctx.getBean(entry.getValue()));
            } catch (RuntimeException ignored) {
                // Skip optional/unregistered beans in sliced test contexts.
            }
        }
        return resolved;
    }

    private Map<String, JsonNode> toolIndexByName() {
        Map<String, JsonNode> index = cachedIndexByName;
        if (index != null) {
            return index;
        }
        Map<String, JsonNode> loaded = new LinkedHashMap<>();
        try (InputStream in = GatewayMcpService.class.getResourceAsStream(TOOL_INDEX_RESOURCE)) {
            if (in != null) {
                JsonNode root = MAPPER.readTree(new String(in.readAllBytes(), StandardCharsets.UTF_8));
                for (JsonNode tool : root.path("tools")) {
                    String name = tool.path("name").asText("");
                    if (!name.isBlank()) {
                        loaded.put(name, tool);
                    }
                }
            }
        } catch (IOException ignored) {
            // Fall back to empty index; live callback resolution still guards unknown names.
        }
        Map<String, JsonNode> frozen = Collections.unmodifiableMap(loaded);
        cachedIndexByName = frozen;
        return frozen;
    }

    private static String requireToolName(@Nullable String name) {
        if (name == null || name.isBlank()) {
            throw new IllegalArgumentException("Tool name is required.");
        }
        return name.trim().toLowerCase(Locale.ROOT);
    }

    private static String asBlankableText(@Nullable Object value) {
        return value == null ? "" : String.valueOf(value);
    }

    private static boolean asBoolean(@Nullable Object value) {
        return value instanceof Boolean b ? b : (value != null && Boolean.parseBoolean(String.valueOf(value)));
    }
}
