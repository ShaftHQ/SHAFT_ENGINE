package com.shaft.api;

/**
 * Represents one parsed Server-Sent Events (SSE) frame returned by {@link RequestBuilder#performStream()}.
 *
 * @param id      optional event id ({@code id: ...})
 * @param event   event type name (defaults to {@code "message"} when omitted)
 * @param data    concatenated event payload lines ({@code data: ...})
 * @param retryMs optional server-suggested reconnection delay in milliseconds (-1 when omitted)
 */
public record SseEvent(String id, String event, String data, long retryMs) {
}
