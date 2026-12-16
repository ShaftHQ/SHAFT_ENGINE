package com.shaft.dashboard.reporting;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Path;
import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Pure-JDK {@link HttpClient} webhook notifier supporting Slack, Microsoft Teams, Discord, and
 * generic JSON webhooks with secret masking and configurable failure-only triggering.
 */
public final class WebhookNotifier {

    private static final Duration CONNECT_TIMEOUT = Duration.ofSeconds(10);
    private static final Duration REQUEST_TIMEOUT = Duration.ofSeconds(15);

    private final Path repoRoot;
    private final SecretsStore secretsStore;
    private final ResultInspector resultInspector;
    private final HttpClient httpClient;

    /** Creates a webhook notifier rooted at {@code repoRoot}. */
    public WebhookNotifier(Path repoRoot, SecretsStore secretsStore) {
        this(repoRoot, secretsStore, HttpClient.newBuilder().connectTimeout(CONNECT_TIMEOUT).build());
    }

    WebhookNotifier(Path repoRoot, SecretsStore secretsStore, HttpClient httpClient) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.secretsStore = secretsStore;
        this.resultInspector = new ResultInspector(this.repoRoot);
        this.httpClient = httpClient;
    }

    /**
     * Sends a test or run-summary webhook notification.
     *
     * @param body request map containing optional {@code url}, {@code provider} ({@code auto|slack|teams|discord|json}),
     *             {@code failureOnly}, {@code message}, and {@code dryRun}
     * @return delivery status with masked webhook URL (never returns raw webhook secrets)
     */
    public Map<String, Object> sendTestNotification(Map<String, Object> body) throws IOException {
        String requestedProvider = DashboardJson.str(body, "provider", "auto").trim().toLowerCase(Locale.ROOT);
        String rawUrl = resolveWebhookUrl(DashboardJson.str(body, "url", "").trim(), requestedProvider);
        URI targetUri = validateWebhookUri(rawUrl);
        String provider = "auto".equals(requestedProvider)
                ? detectProvider(targetUri)
                : normalizeProvider(requestedProvider);

        boolean failureOnly = DashboardJson.bool(body, "failureOnly", false);
        boolean dryRun = DashboardJson.bool(body, "dryRun", false);
        String customMessage = DashboardJson.str(body, "message", "").trim();

        ResultInspector.RunOutcome outcome = resultInspector.summarizeWorkspaceOutcome();
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
        String maskedUrl = maskWebhookUrl(targetUri);

        if (failureOnly && !outcome.hasFailures()) {
            Map<String, Object> skipped = new LinkedHashMap<>();
            skipped.put("sent", false);
            skipped.put("skipped", true);
            skipped.put("provider", provider);
            skipped.put("maskedUrl", maskedUrl);
            skipped.put("reason", "failureOnly is enabled and the latest run has no failures.");
            return skipped;
        }

        String payload = secretsStore.redact(buildProviderPayload(provider, cfg.projectName(), outcome, customMessage));
        if (dryRun) {
            Map<String, Object> preview = new LinkedHashMap<>();
            preview.put("sent", false);
            preview.put("dryRun", true);
            preview.put("provider", provider);
            preview.put("maskedUrl", maskedUrl);
            preview.put("payload", DashboardJson.parseObject(payload));
            return preview;
        }

        HttpRequest request = HttpRequest.newBuilder(targetUri)
                .timeout(REQUEST_TIMEOUT)
                .header("Content-Type", "application/json; charset=utf-8")
                .POST(HttpRequest.BodyPublishers.ofString(payload))
                .build();
        try {
            HttpResponse<String> response = httpClient.send(request, HttpResponse.BodyHandlers.ofString());
            int status = response.statusCode();
            boolean ok = status >= 200 && status < 300;
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("sent", ok);
            out.put("statusCode", status);
            out.put("provider", provider);
            out.put("maskedUrl", maskedUrl);
            out.put("responsePreview", secretsStore.redact(truncate(response.body(), 240)));
            return out;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException("Webhook delivery interrupted", e);
        }
    }

    private String resolveWebhookUrl(String explicitUrl, String provider) {
        if (!explicitUrl.isBlank()) {
            return explicitUrl;
        }
        List<String> keys = switch (provider) {
            case "slack" -> List.of("SLACK_WEBHOOK_URL", "SHAFT_WEBHOOK_URL");
            case "teams" -> List.of("TEAMS_WEBHOOK_URL", "SHAFT_WEBHOOK_URL");
            case "discord" -> List.of("DISCORD_WEBHOOK_URL", "SHAFT_WEBHOOK_URL");
            default -> List.of(
                    "SHAFT_WEBHOOK_URL", "SLACK_WEBHOOK_URL", "TEAMS_WEBHOOK_URL", "DISCORD_WEBHOOK_URL");
        };
        for (String key : keys) {
            String val = secretsStore.resolveSecret(key);
            if (val != null && !val.isBlank()) {
                return val.trim();
            }
        }
        throw new IllegalArgumentException(
                "Webhook URL is required or must be configured via SHAFT_WEBHOOK_URL in SecretsStore");
    }

    static URI validateWebhookUri(String rawUrl) {
        if (rawUrl.indexOf('\r') >= 0 || rawUrl.indexOf('\n') >= 0 || rawUrl.indexOf('\0') >= 0) {
            throw new IllegalArgumentException("Webhook URL contains disallowed control characters");
        }
        URI uri;
        try {
            uri = URI.create(rawUrl.trim());
        } catch (IllegalArgumentException e) {
            throw new IllegalArgumentException("Invalid webhook URL", e);
        }
        String scheme = uri.getScheme() == null ? "" : uri.getScheme().toLowerCase(Locale.ROOT);
        if ((!"http".equals(scheme) && !"https".equals(scheme))
                || uri.getHost() == null || uri.getHost().isBlank()) {
            throw new IllegalArgumentException("Webhook URL must be a valid http(s) URL");
        }
        return uri;
    }

    static String detectProvider(URI uri) {
        String host = uri.getHost() == null ? "" : uri.getHost().toLowerCase(Locale.ROOT);
        String path = uri.getPath() == null ? "" : uri.getPath().toLowerCase(Locale.ROOT);
        if (host.contains("hooks.slack.com") || host.contains("slack.com")) {
            return "slack";
        }
        if (host.contains("discord.com") || host.contains("discordapp.com")) {
            return "discord";
        }
        if (host.contains("webhook.office.com") || host.contains("logic.azure.com") || path.contains("incomingwebhook")) {
            return "teams";
        }
        return "json";
    }

    private static String normalizeProvider(String provider) {
        return switch (provider) {
            case "slack", "teams", "discord", "json" -> provider;
            default -> throw new IllegalArgumentException(
                    "Unsupported webhook provider: " + provider + " (expected auto, slack, teams, discord, or json)");
        };
    }

    static String maskWebhookUrl(URI uri) {
        String scheme = uri.getScheme() == null ? "https" : uri.getScheme();
        String host = uri.getHost() == null ? "" : uri.getHost();
        int port = uri.getPort();
        String authority = port > 0 ? host + ":" + port : host;
        String path = uri.getPath() == null ? "" : uri.getPath();
        if (path.length() <= 12) {
            return scheme + "://" + authority + (path.isEmpty() ? "" : "/***");
        }
        return scheme + "://" + authority + path.substring(0, Math.min(12, path.length())) + "***";
    }

    static String buildProviderPayload(
            String provider,
            String projectName,
            ResultInspector.RunOutcome outcome,
            String customMessage) {
        String statusText = outcome.hasFailures() ? "FAILURES_DETECTED" : "PASSED";
        String summary = customMessage.isBlank()
                ? String.format(Locale.ROOT,
                "[SHAFT] %s — %s (Total: %d, Passed: %d, Failed: %d, Broken: %d, Skipped: %d)",
                projectName, statusText, outcome.total(), outcome.passed(),
                outcome.failed(), outcome.broken(), outcome.skipped())
                : customMessage;
        return switch (provider) {
            case "slack" -> DashboardJson.stringify(Map.of(
                    "text", summary,
                    "blocks", List.of(Map.of(
                            "type", "section",
                            "text", Map.of("type", "mrkdwn", "text", "*" + projectName + "* — " + summary)))));
            case "discord" -> DashboardJson.stringify(Map.of(
                    "content", summary,
                    "embeds", List.of(Map.of(
                            "title", projectName + " — SHAFT Execution Summary",
                            "description", summary,
                            "color", outcome.hasFailures() ? 14431557 : 562092))));
            case "teams" -> DashboardJson.stringify(Map.of(
                    "@type", "MessageCard",
                    "@context", "http://schema.org/extensions",
                    "themeColor", outcome.hasFailures() ? "B91C1C" : "0891B2",
                    "summary", summary,
                    "title", projectName + " — SHAFT Execution Summary",
                    "text", summary));
            default -> DashboardJson.stringify(Map.of(
                    "project", projectName,
                    "status", statusText,
                    "total", outcome.total(),
                    "passed", outcome.passed(),
                    "failed", outcome.failed(),
                    "broken", outcome.broken(),
                    "skipped", outcome.skipped(),
                    "message", summary));
        };
    }

    private static String truncate(@Nullable String s, int max) {
        if (s == null) {
            return "";
        }
        return s.length() <= max ? s : s.substring(0, max) + "...";
    }
}
