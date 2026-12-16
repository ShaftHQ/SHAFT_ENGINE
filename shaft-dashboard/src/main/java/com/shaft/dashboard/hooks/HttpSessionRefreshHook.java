package com.shaft.dashboard.hooks;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * Generic YAML-driven HTTP session refresh preflight hook ({@code type: http-session-refresh}).
 * Resolves endpoint URL, secret headers, and target JSON token file dynamically without
 * hardcoding any client-specific API endpoints or credential keys.
 */
final class HttpSessionRefreshHook implements PreflightHook {

    private static final int MAX_ATTEMPTS = 3;

    private final String id;
    private final @Nullable String url;
    private final int timeoutSeconds;
    private final String severity;
    private final Map<String, String> options;
    private final SecretsStore secretsStore;
    private final HttpClient http;

    HttpSessionRefreshHook(
            String id,
            @Nullable String url,
            int timeoutSeconds,
            String severity,
            Map<String, String> options,
            SecretsStore secretsStore) {
        this(id, url, timeoutSeconds, severity, options, secretsStore,
                HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(Math.max(1, timeoutSeconds))).build());
    }

    HttpSessionRefreshHook(
            String id,
            @Nullable String url,
            int timeoutSeconds,
            String severity,
            Map<String, String> options,
            SecretsStore secretsStore,
            HttpClient http) {
        this.id = id;
        this.url = url;
        this.timeoutSeconds = Math.max(1, timeoutSeconds);
        this.severity = severity;
        this.options = options;
        this.secretsStore = secretsStore;
        this.http = http;
    }

    @Override
    public String id() {
        return id;
    }

    @Override
    public HookResult check(Path repoRoot, Map<String, Object> context) {
        if (Boolean.FALSE.equals(context.get("refreshSessions"))) {
            return new HookResult(id, true, "info", "Session refresh skipped (refreshSessions=false)");
        }
        String resolvedUrl = resolveUrl();
        if (resolvedUrl == null || resolvedUrl.isBlank()) {
            return new HookResult(id, false, severity, "Session refresh URL not configured");
        }
        URI uri;
        try {
            uri = URI.create(resolvedUrl.trim());
            String scheme = uri.getScheme();
            if (!"http".equalsIgnoreCase(scheme) && !"https".equalsIgnoreCase(scheme)) {
                return new HookResult(id, false, severity, "Rejected non-HTTP session refresh URL");
            }
        } catch (IllegalArgumentException e) {
            return new HookResult(id, false, severity, "Invalid session refresh URL: " + e.getMessage());
        }
        return executeWithRetry(repoRoot, uri);
    }

    private @Nullable String resolveUrl() {
        String propKey = options.get("urlProperty");
        if (propKey != null && !propKey.isBlank()) {
            String fromSecret = secretsStore.resolveSecret(propKey.trim());
            if (fromSecret != null && !fromSecret.isBlank()) {
                return fromSecret;
            }
        }
        return url;
    }

    private HookResult executeWithRetry(Path repoRoot, URI uri) {
        String method = options.getOrDefault("method", "POST").toUpperCase(java.util.Locale.ROOT);
        String bodyTemplate = options.getOrDefault("bodyTemplate", "{}");
        HttpRequest.Builder reqBuilder = HttpRequest.newBuilder(uri)
                .timeout(Duration.ofSeconds(timeoutSeconds))
                .header("Content-Type", "application/json");
        applySecretHeaders(reqBuilder);
        HttpRequest req = "GET".equals(method)
                ? reqBuilder.GET().build()
                : reqBuilder.method(method, HttpRequest.BodyPublishers.ofString(bodyTemplate)).build();

        for (int attempt = 1; attempt <= MAX_ATTEMPTS; attempt++) {
            try {
                HttpResponse<String> resp = http.send(req, HttpResponse.BodyHandlers.ofString());
                int code = resp.statusCode();
                if (code >= 200 && code < 300) {
                    return processSuccessBody(repoRoot, resp.body());
                }
                if (code == 401 || code == 403) {
                    return new HookResult(id, false, severity,
                            "Session refresh rejected (HTTP " + code + ") — verify auth credentials/cookie.");
                }
                if (attempt == MAX_ATTEMPTS) {
                    return new HookResult(id, false, severity, "Session refresh returned HTTP " + code);
                }
                Thread.sleep(500L * attempt);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                return new HookResult(id, false, severity, "Session refresh interrupted");
            } catch (Exception e) {
                if (attempt == MAX_ATTEMPTS) {
                    return new HookResult(id, false, severity, "Session refresh error: " + e.getMessage());
                }
            }
        }
        return new HookResult(id, false, severity, "Session refresh failed");
    }

    private void applySecretHeaders(HttpRequest.Builder reqBuilder) {
        String rawMap = options.get("headersFromSecrets");
        if (rawMap == null || rawMap.isBlank()) {
            return;
        }
        for (String pair : rawMap.split(",", -1)) {
            int eq = pair.indexOf('=');
            if (eq <= 0) {
                continue;
            }
            String headerName = pair.substring(0, eq).trim();
            String secretKey = pair.substring(eq + 1).trim();
            String val = secretsStore.resolveSecret(secretKey);
            if (val != null && !val.isBlank()) {
                reqBuilder.header(headerName, val);
            }
        }
    }

    private HookResult processSuccessBody(Path repoRoot, @Nullable String body) {
        Map<String, Object> parsed = DashboardJson.parseObject(body);
        String activeField = options.get("activeField");
        if (activeField != null && !activeField.isBlank()) {
            Object rawActive = parsed.get(activeField.trim());
            if (rawActive != null && !"ACTIVE".equalsIgnoreCase(String.valueOf(rawActive))
                    && !Boolean.TRUE.equals(rawActive)) {
                return new HookResult(id, false, severity,
                        "Session state inactive (" + rawActive + ")");
            }
        }
        String tokenField = options.getOrDefault("tokenField", "token").trim();
        String targetJson = options.get("targetJsonFile");
        Object rawToken = parsed.get(tokenField);
        if (targetJson != null && !targetJson.isBlank() && rawToken != null && !String.valueOf(rawToken).isBlank()) {
            try {
                updateTargetJson(repoRoot, targetJson.trim(), tokenField, String.valueOf(rawToken).trim());
            } catch (Exception e) {
                return new HookResult(id, false, severity, "Could not update session JSON: " + e.getMessage());
            }
        }
        return new HookResult(id, true, "info", "Session refresh OK");
    }

    private static void updateTargetJson(Path repoRoot, String relPath, String field, String token) throws Exception {
        if (relPath.contains("..") || relPath.contains("\\") || relPath.indexOf('\0') >= 0) {
            throw new SecurityException("Unsafe targetJsonFile path: " + relPath);
        }
        Path normalizedRoot = repoRoot.toAbsolutePath().normalize();
        Path target = normalizedRoot.resolve(relPath).normalize();
        if (!target.startsWith(normalizedRoot) || Files.isSymbolicLink(target)) {
            throw new SecurityException("targetJsonFile escapes repoRoot or is a symlink");
        }
        Path parent = target.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Map<String, Object> existing = Files.isRegularFile(target)
                ? DashboardJson.parseObject(Files.readString(target, StandardCharsets.UTF_8))
                : new LinkedHashMap<>();
        existing.put(field, token);
        HostEnvSupport.writeOwnerOnly(target, DashboardJson.pretty(existing) + "\n");
    }
}
