package com.shaft.dashboard.setup;

import java.nio.file.Path;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Public SPI for cross-OS workstation remediation actions executed asynchronously
 * via {@link SetupManager}.
 */
public interface SetupAction {

    /**
     * Allowlisted action identifier (e.g. {@code start-appium}, {@code boot-emulator}).
     *
     * @return action ID
     */
    String actionId();

    /**
     * Executes the setup action with validated parameters, streaming progress lines to {@code log}.
     *
     * @param repoRoot target repository root
     * @param request  validated request map
     * @param log      line consumer for SSE streaming
     * @return exit code ({@code 0} on success)
     * @throws Exception on unexpected failure
     */
    int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception;
}
