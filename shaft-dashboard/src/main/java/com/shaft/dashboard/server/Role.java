package com.shaft.dashboard.server;

import org.jspecify.annotations.Nullable;

import java.util.Locale;

/**
 * RBAC roles enforced by {@link RbacPolicy} in team server mode.
 */
public enum Role {
    /** Read-only access to status, catalog, results, diffs, and non-audit downloads. */
    VIEWER(1),
    /** Viewer capabilities plus starting/stopping runs, triggering schedules, and emailing reports. */
    RUNNER(2),
    /** Full administrative control including schedules, secrets, properties, workspaces, setup, and audit logs. */
    ADMIN(3);

    private final int level;

    Role(int level) {
        this.level = level;
    }

    /** Returns {@code true} when this role satisfies {@code required}. */
    public boolean includes(Role required) {
        return this.level >= required.level;
    }

    /** Parses a role name case-insensitively ({@code VIEWER}, {@code RUNNER}, or {@code ADMIN}). */
    public static Role parse(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            throw new IllegalArgumentException("Role is required (expected VIEWER, RUNNER, or ADMIN)");
        }
        try {
            return Role.valueOf(raw.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException e) {
            throw new IllegalArgumentException(
                    "Invalid role '" + raw + "' (expected VIEWER, RUNNER, or ADMIN)", e);
        }
    }
}
