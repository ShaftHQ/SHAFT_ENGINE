package com.shaft.mcp;

import com.shaft.properties.internal.PropertyCatalogService;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.json.JsonMapper;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * First-class SHAFT property catalog, validation, precedence resolution, profile discovery,
 * and secrets initialization MCP tools (#8339).
 */
@Service
public final class PropertiesMcpService {
    private static final ObjectMapper MAPPER = JsonMapper.builder().enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS).build();
    private final McpWorkspacePolicy workspacePolicy;

    /** Creates a {@link PropertiesMcpService} bound to the current workspace policy. */
    public PropertiesMcpService() {
        this(McpWorkspacePolicy.current());
    }

    PropertiesMcpService(McpWorkspacePolicy workspacePolicy) {
        this.workspacePolicy = workspacePolicy;
    }

    /** Lists valid SHAFT @Key property definitions filtered by category or query. */
    @Tool(name = "properties_list", description = "lists SHAFT @Key property definitions, types, allowed enum values, and defaults")
    public Map<String, Object> listProperties(
            @ToolParam(required = false, description = "property interface category e.g. web, mobile, paths") @Nullable String category,
            @ToolParam(required = false, description = "substring filter matched against key or description") @Nullable String query) {
        List<PropertyCatalogService.PropertyEntry> entries = PropertyCatalogService.list(category, query);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("count", entries.size());
        out.put("properties", entries);
        return out;
    }

    /** Statically lints properties, secret hygiene, and Platform x Execution target matrix. */
    @Tool(name = "properties_validate", description = "validates *.properties files for misspelled keys, type mismatches, plaintext secrets, and Platform x Execution matrix errors")
    public Map<String, Object> validateProperties(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir,
            @ToolParam(required = false, description = "optional profile subdirectory name") @Nullable String profile,
            @ToolParam(required = false, description = "optional target platform (web|android|ios)") @Nullable String platform,
            @ToolParam(required = false, description = "optional execution mode (local|browserstack|lambdatest|saucelabs)") @Nullable String execution,
            @ToolParam(required = false, description = "optional device or OS label") @Nullable String deviceOs,
            @ToolParam(required = false, description = "optional cloud mobile app alias or URL") @Nullable String appAlias) {
        Path root = resolveDir(projectDir);
        return PropertyCatalogService.validate(root, profile, platform, execution, deviceOs, appAlias);
    }

    /** Computes resolved effective properties with precedence provenance and secret masking. */
    @Tool(name = "properties_effective", description = "computes effective SHAFT properties across JVM -D overrides, profile, properties, and defaults with secrets redacted")
    public Map<String, Object> effectiveProperties(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir,
            @ToolParam(required = false, description = "optional profile subdirectory name") @Nullable String profile,
            @ToolParam(required = false, description = "optional JSON object of JVM -D overrides") @Nullable String jvmOverridesJson) {
        Path root = resolveDir(projectDir);
        Map<String, String> overrides = parseOverrides(jvmOverridesJson);
        return PropertyCatalogService.effective(root, profile, overrides);
    }

    /** Discovers multi-environment profile directories and overridden keys. */
    @Tool(name = "properties_profiles", description = "discovers environment profile subdirectories under src/{main,test}/resources/properties/*")
    public Map<String, Object> listProfiles(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir) {
        return PropertyCatalogService.profiles(resolveDir(projectDir));
    }

    /** Initializes gitignored secrets.properties, secrets.properties.example, and .gitignore guards. */
    @Tool(name = "properties_init_secrets", description = "creates secrets.properties.example and gitignored secrets.properties guardrails without committing credentials")
    public Map<String, Object> initSecrets(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir) {
        return PropertyCatalogService.initSecrets(resolveDir(projectDir));
    }

    private Path resolveDir(@Nullable String projectDir) {
        if (projectDir == null || projectDir.isBlank()) {
            return workspacePolicy.root();
        }
        return workspacePolicy.existing(projectDir, "Properties project directory");
    }

    static Map<String, String> parseOverrides(@Nullable String json) {
        if (json == null || json.isBlank()) {
            return Map.of();
        }
        try {
            JsonNode node = MAPPER.readTree(json);
            if (node == null || !node.isObject()) {
                throw new IllegalArgumentException("Invalid jvmOverridesJson: expected a JSON object.");
            }
            Map<String, String> out = new LinkedHashMap<>();
            node.properties().forEach(e -> out.put(e.getKey(), (e.getValue() == null || e.getValue().isNull()) ? "" : e.getValue().asText()));
            return Map.copyOf(out);
        } catch (IllegalArgumentException ex) {
            throw ex;
        } catch (Exception ex) {
            throw new IllegalArgumentException("Malformed jvmOverridesJson: " + ex.getMessage(), ex);
        }
    }
}
