package com.shaft.dashboard.hooks;

/**
 * Structured outcome returned by a {@link PreflightHook}.
 *
 * @param id       hook identifier
 * @param ok       {@code true} when the check passed
 * @param severity {@code info}, {@code warn}, or {@code error}
 * @param message  concise diagnostic message
 */
public record HookResult(String id, boolean ok, String severity, String message) {

    /** Creates an immutable {@link HookResult} with normalized defaults. */
    public HookResult {
        id = id == null || id.isBlank() ? "hook" : id.trim();
        severity = severity == null || severity.isBlank() ? (ok ? "info" : "warn") : severity.trim();
        message = message == null ? "" : message;
    }
}
