package com.shaft.gui.driver;

/**
 * Immutable summary of one browser HTTP transaction observed by WebDriver BiDi telemetry.
 *
 * @param requestId internal BiDi request identifier (when available)
 * @param url       request URL (bounded for report safety)
 * @param method    HTTP method (GET, POST, etc.)
 * @param status    HTTP status code (0 when failed or incomplete)
 * @param elapsedMs elapsed duration in milliseconds
 * @param failed    {@code true} when a transport fetch error occurred
 * @param errorText optional failure reason when {@code failed} is {@code true}
 */
public record NetworkTransaction(
        String requestId,
        String url,
        String method,
        int status,
        long elapsedMs,
        boolean failed,
        String errorText) {
}
