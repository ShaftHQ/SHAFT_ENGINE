package com.shaft.mcp;

import com.shaft.gui.internal.image.VisualBaselinesManager;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * MCP tools for listing and resolving visual regression baseline diffs under
 * {@code dynamicObjectRepository/} and {@code allure-results/} (#8339).
 */
@Service
public final class VisualMcpService {
    private final McpWorkspacePolicy workspacePolicy;

    /** Creates a {@link VisualMcpService} bound to the active workspace policy. */
    public VisualMcpService() {
        this(McpWorkspacePolicy.current());
    }

    VisualMcpService(McpWorkspacePolicy workspacePolicy) {
        this.workspacePolicy = workspacePolicy;
    }

    /** Lists pending visual regression diff artifacts paired with baselines and actual screenshots. */
    @Tool(name = "visual_baselines_list", description = "lists pending visual regression diffs, baseline/actual paths, dimensions, and mismatch ratios")
    public Map<String, Object> listDiffs(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir) {
        Path root = resolveDir(projectDir);
        List<VisualBaselinesManager.VisualDiffEntry> entries = VisualBaselinesManager.listDiffs(root);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("diffCount", entries.size());
        out.put("diffs", entries);
        return out;
    }

    /** Accepts approved actual PNG screenshots as new baselines or rejects/deletes stale diffs. */
    @Tool(name = "visual_baselines_resolve", description = "accepts or rejects visual baseline regression diffs by key list or all=true")
    public Map<String, Object> resolveDiffs(
            @ToolParam(description = "resolution action: accept or reject") String action,
            @ToolParam(required = false, description = "list of visual diff keys to resolve") @Nullable List<String> keys,
            @ToolParam(required = false, description = "apply action across all pending diffs") @Nullable Boolean all,
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir) {
        return VisualBaselinesManager.resolve(
                resolveDir(projectDir), action, keys, Boolean.TRUE.equals(all));
    }

    private Path resolveDir(@Nullable String projectDir) {
        if (projectDir == null || projectDir.isBlank()) {
            return workspacePolicy.root();
        }
        return workspacePolicy.existing(projectDir, "Visual project directory");
    }
}
