package com.shaft.dashboard.hooks;

import java.nio.file.Path;
import java.util.Map;

/**
 * Public SPI for pre-run preflight hooks (HTTP health probes, allowlisted CLI checks,
 * JWT expiration checks, and cloud binary compatibility checks).
 */
public interface PreflightHook {

    /**
     * Unique hook identifier.
     *
     * @return hook ID
     */
    String id();

    /**
     * Executes the preflight check against {@code repoRoot} and {@code context}.
     *
     * @param repoRoot target repository root
     * @param context  run configuration context
     * @return check result
     */
    HookResult check(Path repoRoot, Map<String, Object> context);
}
