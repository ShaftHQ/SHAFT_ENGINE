package com.shaft.capture.proxy;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * One raw HTTP(S) transaction captured by {@link ApiCaptureProxyServer}, before any redaction,
 * classification, or session-model wrapping. A higher-level controller is responsible for turning
 * this into a first-class {@code CaptureEvent.NetworkEvent} the same way
 * {@code com.shaft.capture.network.CaptureNetworkRecorder}'s raw callbacks are wrapped by
 * {@code ManagedCaptureRecorder} -- this module has no dependency on session/store types, only on
 * shaft-capture's model, which it does not construct directly.
 *
 * @param method HTTP method
 * @param url reconstructed absolute request URL
 * @param requestHeaders raw request headers, in wire order
 * @param requestBody raw request body bytes (empty if none)
 * @param statusCode response status code (0 if no response was received, e.g. a failed transaction)
 * @param responseHeaders raw response headers, in wire order (empty if no response)
 * @param responseBody raw response body bytes (empty if none)
 */
public record ProxyTransaction(
        String method,
        String url,
        Map<String, String> requestHeaders,
        byte[] requestBody,
        int statusCode,
        Map<String, String> responseHeaders,
        byte[] responseBody) {
    /**
     * Defensively copies mutable header maps (preserving wire order) and body arrays.
     */
    public ProxyTransaction {
        requestHeaders = requestHeaders == null
                ? Map.of()
                : Collections.unmodifiableMap(new LinkedHashMap<>(requestHeaders));
        requestBody = requestBody == null ? new byte[0] : requestBody.clone();
        responseHeaders = responseHeaders == null
                ? Map.of()
                : Collections.unmodifiableMap(new LinkedHashMap<>(responseHeaders));
        responseBody = responseBody == null ? new byte[0] : responseBody.clone();
    }

    @Override
    public byte[] requestBody() {
        return requestBody.clone();
    }

    @Override
    public byte[] responseBody() {
        return responseBody.clone();
    }
}
