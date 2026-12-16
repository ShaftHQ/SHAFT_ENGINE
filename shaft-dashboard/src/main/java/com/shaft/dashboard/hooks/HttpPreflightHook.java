package com.shaft.dashboard.hooks;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Map;

/**
 * Built-in HTTP GET preflight hook configured via {@code shaft-dashboard.yaml}.
 */
final class HttpPreflightHook implements PreflightHook {

    private final String id;
    private final String url;
    private final int timeoutSeconds;
    private final String severity;
    private final HttpClient http;

    HttpPreflightHook(String id, String url, int timeoutSeconds, String severity) {
        this(id, url, timeoutSeconds, severity,
                HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(Math.max(1, timeoutSeconds))).build());
    }

    HttpPreflightHook(String id, String url, int timeoutSeconds, String severity, HttpClient http) {
        this.id = id;
        this.url = url;
        this.timeoutSeconds = Math.max(1, timeoutSeconds);
        this.severity = severity;
        this.http = http;
    }

    @Override
    public String id() {
        return id;
    }

    @Override
    public HookResult check(Path repoRoot, Map<String, Object> context) {
        URI uri;
        try {
            uri = URI.create(url);
            String scheme = uri.getScheme();
            if (!"http".equalsIgnoreCase(scheme) && !"https".equalsIgnoreCase(scheme)) {
                return new HookResult(id, false, severity, "Rejected non-HTTP preflight URL scheme");
            }
        } catch (IllegalArgumentException e) {
            return new HookResult(id, false, severity, "Invalid preflight URL: " + e.getMessage());
        }
        try {
            HttpRequest req = HttpRequest.newBuilder(uri)
                    .timeout(Duration.ofSeconds(timeoutSeconds))
                    .GET()
                    .build();
            HttpResponse<Void> resp = http.send(req, HttpResponse.BodyHandlers.discarding());
            boolean ok = resp.statusCode() >= 200 && resp.statusCode() < 400;
            return new HookResult(id, ok, ok ? "info" : severity,
                    ok ? "HTTP " + resp.statusCode() + " OK (" + uri.getHost() + ")"
                            : "HTTP " + resp.statusCode() + " from " + uri.getHost());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return new HookResult(id, false, severity, "HTTP preflight interrupted");
        } catch (Exception e) {
            return new HookResult(id, false, severity, "HTTP preflight failed: " + e.getMessage());
        }
    }
}
