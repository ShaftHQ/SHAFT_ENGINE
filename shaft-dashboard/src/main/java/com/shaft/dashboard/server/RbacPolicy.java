package com.shaft.dashboard.server;

import java.util.Locale;
import java.util.Set;

/**
 * Role-based access control (RBAC) policy checked before dispatching any {@code /api/*} route
 * in team server mode.
 */
public final class RbacPolicy {

    private static final Set<String> RUNNER_POST_PATHS = Set.of(
            "/api/runner/preview",
            "/api/runner/start",
            "/api/runner/batch/preview",
            "/api/runner/batch/start",
            "/api/runner/matrix/preview",
            "/api/runner/matrix/start",
            "/api/runner/stop",
            "/api/runner/rerun-failed",
            "/api/schedules/trigger",
            "/api/schedules/preflight",
            "/api/schedules/preview",
            "/api/results/email",
            "/api/results/allure-build",
            "/api/results/open-allure",
            "/api/notifications/webhook/test"
    );

    private RbacPolicy() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Resolves the minimum required {@link Role} for {@code method} and {@code path}.
     * Unknown mutating routes fail closed to {@link Role#ADMIN}.
     */
    public static Role requiredRole(String method, String path) {
        String normalizedMethod = method.trim().toUpperCase(Locale.ROOT);
        if ("GET".equals(normalizedMethod)) {
            if ("/api/audit".equals(path)) {
                return Role.ADMIN;
            }
            return Role.VIEWER;
        }
        if ("POST".equals(normalizedMethod) && RUNNER_POST_PATHS.contains(path)) {
            return Role.RUNNER;
        }
        return Role.ADMIN;
    }

    /** Returns {@code true} when {@code role} is permitted to invoke {@code method} on {@code path}. */
    public static boolean isAllowed(Role role, String method, String path) {
        return role.includes(requiredRole(method, path));
    }
}
