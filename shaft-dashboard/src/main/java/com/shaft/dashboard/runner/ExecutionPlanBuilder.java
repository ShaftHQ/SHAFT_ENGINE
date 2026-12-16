package com.shaft.dashboard.runner;

import org.jspecify.annotations.Nullable;

import java.nio.file.Path;
import java.util.Map;

/**
 * Public SPI for building validated Maven/Gradle execution plans, decoupled from {@link TargetProvider}.
 */
public interface ExecutionPlanBuilder {

    /**
     * Builds a validated execution plan preview for {@code params}.
     *
     * @param repoRoot       target repository root
     * @param params         run configuration map
     * @param targetProvider decoupled target resolver
     * @return preview map containing {@code suiteValid}, {@code canExecuteLocally}, {@code cmdArgs},
     * {@code commandPreview}, {@code headless}, {@code target}, and {@code warnings}
     */
    Map<String, Object> buildPlan(
            Path repoRoot, @Nullable Map<String, Object> params, TargetProvider targetProvider);
}
