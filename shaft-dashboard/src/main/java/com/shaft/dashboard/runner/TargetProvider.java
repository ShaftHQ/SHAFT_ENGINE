package com.shaft.dashboard.runner;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Public SPI resolving target execution metadata (local vs cloud providers) and provider-specific
 * JVM system properties, decoupled from {@link ExecutionPlanBuilder}.
 */
public interface TargetProvider {

    /**
     * Resolves target readiness metadata for the requested platform and target.
     *
     * @param repoRoot target repository root
     * @param platform normalized platform ({@code web}, {@code api}, {@code android}, {@code ios}, {@code desktop})
     * @param target   normalized target ({@code local}, {@code browserstack}, {@code saucelabs}, {@code lambdatest}, {@code grid})
     * @return resolution metadata including {@code ready}, {@code cloud}, and {@code warnings}
     */
    Map<String, Object> resolveTarget(Path repoRoot, String platform, String target);

    /**
     * Produces validated {@code -Dkey=value} system property arguments for the chosen target.
     *
     * @param repoRoot target repository root
     * @param platform normalized platform
     * @param target   normalized target
     * @param params   run request payload
     * @return immutable list of CLI {@code -D...} arguments
     */
    List<String> targetSystemProperties(
            Path repoRoot, String platform, String target, Map<String, Object> params);
}
