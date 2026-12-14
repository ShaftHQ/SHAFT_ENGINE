package com.shaft.tools.io.internal;

import java.nio.file.Path;

/**
 * Resolves runtime state paths for SHAFT's engine artifacts ({@code allure/history.jsonl},
 * {@code passed-results}, {@code traces}, {@code doctor/diagnostics}).
 *
 * <p>By default runtime artifacts are stored under {@code target/.shaft/state} so test runs do
 * not create untracked files in downstream repository roots (#8375). Set
 * {@code -Dshaft.durableStateOutsideTarget=true} to persist state directly under
 * {@code .shaft/state} across {@code mvn clean}.
 */
final class DurableRuntimeState {
    static final String OUTSIDE_TARGET_PROPERTY = "shaft.durableStateOutsideTarget";

    private DurableRuntimeState() {
    }

    static Path stateRoot(Path workspaceRoot) {
        Path root = (workspaceRoot == null ? Path.of("") : workspaceRoot).toAbsolutePath().normalize();
        if (Boolean.parseBoolean(System.getProperty(OUTSIDE_TARGET_PROPERTY, "false"))) {
            return root.resolve(".shaft").resolve("state");
        }
        return root.resolve("target").resolve(".shaft").resolve("state");
    }
}
