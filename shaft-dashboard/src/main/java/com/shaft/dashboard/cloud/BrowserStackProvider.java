package com.shaft.dashboard.cloud;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * BrowserStack Web and App Automate {@link CloudProvider}.
 */
final class BrowserStackProvider implements CloudProvider {

    private static final String DEFAULT_RECENT_APPS_URL =
            "https://api-cloud.browserstack.com/app-automate/recent_apps.json";
    private static final long CACHE_TTL_MS = 60_000L;

    private record CachedApps(String credsKey, long fetchedAtMs, Map<String, Object> response) {}

    private final HttpClient http;
    private final String recentAppsUrl;
    private final Map<String, CachedApps> appCache = new ConcurrentHashMap<>();

    BrowserStackProvider() {
        this(HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(4)).build(), DEFAULT_RECENT_APPS_URL);
    }

    BrowserStackProvider(HttpClient http, String recentAppsUrl) {
        this.http = http;
        this.recentAppsUrl = recentAppsUrl;
    }

    @Override
    public String id() {
        return "browserstack";
    }

    @Override
    public String displayName() {
        return "BrowserStack";
    }

    @Override
    public boolean isConfigured(SecretsStore secrets) {
        return resolveUsername(secrets) != null && resolveAccessKey(secrets) != null;
    }

    @Override
    public Map<String, Object> resolveTarget(String platform, SecretsStore secrets) {
        boolean configured = isConfigured(secrets);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("target", id());
        out.put("displayName", displayName());
        out.put("platform", platform);
        out.put("cloud", true);
        out.put("configured", configured);
        out.put("ready", configured);
        out.put("requiresLocalXcode", false);
        out.put("requiresLocalAndroidSdk", false);
        out.put("warnings", configured
                ? List.of()
                : List.of("Configure BrowserStack credentials (browserStack.userName / browserStack.username & browserStack.accessKey) in Secrets."));
        return out;
    }

    /** Clears the in-memory BrowserStack recent apps cache (e.g., when credentials change). */
    public void clearCache() {
        appCache.clear();
    }

    @Override
    @SuppressWarnings("unchecked")
    public List<Map<String, Object>> listApps(String os, boolean refresh, SecretsStore secrets) {
        Map<String, Object> status = listAppsWithStatus(os, refresh, secrets);
        Object rawApps = status.get("apps");
        return rawApps instanceof List<?> l ? (List<Map<String, Object>>) l : List.of();
    }

    /** Lists uploaded apps alongside {@code configured}, {@code reachable}, and diagnostic {@code message}. */
    public Map<String, Object> listAppsWithStatus(String os, boolean refresh, SecretsStore secrets) {
        String user = resolveUsername(secrets);
        String key = resolveAccessKey(secrets);
        String osFilter = os == null ? "all" : os.trim().toLowerCase(java.util.Locale.ROOT);
        if (osFilter.isEmpty()) {
            osFilter = "all";
        }
        if (user == null || key == null) {
            return statusEnvelope(false, false, osFilter, List.of(),
                    "Configure BrowserStack credentials (browserStack.userName & browserStack.accessKey) in Secrets.");
        }
        String credsKey = user + ":" + key;
        long now = System.currentTimeMillis();
        CachedApps cached = appCache.get(osFilter);
        if (!refresh && cached != null && credsKey.equals(cached.credsKey())
                && (now - cached.fetchedAtMs()) < CACHE_TTL_MS) {
            return cached.response();
        }
        Map<String, Object> fetched = fetchRecentApps(user, key, osFilter);
        if (Boolean.TRUE.equals(fetched.get("reachable"))) {
            appCache.put(osFilter, new CachedApps(credsKey, System.currentTimeMillis(), fetched));
        }
        return fetched;
    }

    /** Returns the newest uploaded {@code bs://} app URL matching {@code platform}, or {@code null}. */
    public @Nullable String findNewestApp(String platform, SecretsStore secrets) {
        Map<String, Object> status = listAppsWithStatus(platform, false, secrets);
        if (!Boolean.TRUE.equals(status.get("configured")) || !Boolean.TRUE.equals(status.get("reachable"))) {
            return null;
        }
        Object rawApps = status.get("apps");
        if (!(rawApps instanceof List<?> apps)) {
            return null;
        }
        for (Object item : apps) {
            if (item instanceof Map<?, ?> m) {
                Object url = m.get("appUrl");
                if (url != null && !String.valueOf(url).isBlank()) {
                    return String.valueOf(url);
                }
            }
        }
        return null;
    }

    @Override
    public List<String> buildExecutionProperties(
            String platform, Map<String, Object> params, SecretsStore secrets) {
        List<String> props = new ArrayList<>();
        props.add("-DexecutionAddress=browserstack");
        String appUrl = DashboardJson.str(params, "cloudAppUrl", "").trim();
        if (!appUrl.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(appUrl).matches()) {
            props.add("-Dmobile_app=" + appUrl);
        }
        String device = DashboardJson.str(params, "cloudDevice", "").trim();
        if (!device.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(device).matches()) {
            props.add("-Dmobile_deviceName=" + device);
        }
        String osVer = DashboardJson.str(params, "cloudOsVersion", "").trim();
        if (!osVer.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(osVer).matches()) {
            props.add("-Dmobile_platformVersion=" + osVer);
        }
        return props;
    }

    private Map<String, Object> fetchRecentApps(String user, String key, String osFilter) {
        try {
            String auth = Base64.getEncoder().encodeToString((user + ":" + key).getBytes(StandardCharsets.UTF_8));
            HttpRequest req = HttpRequest.newBuilder(URI.create(recentAppsUrl))
                    .header("Authorization", "Basic " + auth)
                    .timeout(Duration.ofSeconds(10))
                    .GET()
                    .build();
            HttpResponse<String> resp = http.send(req, HttpResponse.BodyHandlers.ofString());
            int code = resp.statusCode();
            if (code == 401 || code == 403) {
                return statusEnvelope(true, false, osFilter, List.of(),
                        "BrowserStack rejected credentials (HTTP " + code + "). Verify username and access key.");
            }
            if (code != 200) {
                return statusEnvelope(true, false, osFilter, List.of(),
                        "BrowserStack API returned HTTP " + code + ". Paste bs:// app URL manually if needed.");
            }
            Object parsed = DashboardJson.MAPPER.readValue(resp.body(), Object.class);
            if (!(parsed instanceof List<?> list)) {
                return statusEnvelope(true, true, osFilter, List.of(), "");
            }
            return statusEnvelope(true, true, osFilter, filterAppRows(list, osFilter), "");
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return statusEnvelope(true, false, osFilter, List.of(),
                    "BrowserStack lookup interrupted; paste bs:// app URL manually.");
        } catch (IOException | RuntimeException e) {
            return statusEnvelope(true, false, osFilter, List.of(),
                    "BrowserStack unreachable or timed out; paste bs:// app URL manually.");
        }
    }

    private static Map<String, Object> statusEnvelope(
            boolean configured, boolean reachable, String osFilter, List<Map<String, Object>> apps, String message) {
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("configured", configured);
        out.put("reachable", reachable);
        out.put("osFilter", osFilter);
        out.put("apps", apps);
        out.put("message", message);
        return out;
    }

    private static List<Map<String, Object>> filterAppRows(List<?> list, String osFilter) {
        List<Map<String, Object>> out = new ArrayList<>();
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> row = DashboardJson.asObjectMap(m);
            String filename = DashboardJson.str(row, "filename", DashboardJson.str(row, "app_filename", ""));
            String appName = firstNonBlank(
                    DashboardJson.str(row, "app_name", ""),
                    filename,
                    DashboardJson.str(row, "custom_id", ""),
                    DashboardJson.str(row, "app_id", ""),
                    DashboardJson.str(row, "app_url", ""));
            String appUrl = DashboardJson.str(row, "app_url", "");
            String detectedOs = detectPlatform(row, filename);
            if (!"all".equals(osFilter) && !osFilter.isEmpty() && !detectedOs.isEmpty()
                    && !"unknown".equals(detectedOs) && !osFilter.equals(detectedOs)) {
                continue;
            }
            Map<String, Object> clean = new LinkedHashMap<>();
            clean.put("appId", DashboardJson.str(row, "app_id", ""));
            clean.put("appName", appName);
            clean.put("filename", filename);
            clean.put("platform", detectedOs);
            clean.put("appVersion", DashboardJson.str(row, "app_version", ""));
            clean.put("appUrl", appUrl);
            clean.put("customId", DashboardJson.str(row, "custom_id", ""));
            clean.put("uploadedAt", DashboardJson.str(row, "uploaded_at", ""));
            out.add(clean);
        }
        return out;
    }

    private static String detectPlatform(Map<String, Object> row, String filename) {
        String combined = (filename + " "
                + DashboardJson.str(row, "app_name", "") + " "
                + DashboardJson.str(row, "custom_id", "") + " "
                + DashboardJson.str(row, "app_id", "")).toLowerCase(java.util.Locale.ROOT);
        if (combined.contains(".ipa")) {
            return "ios";
        }
        if (combined.contains(".apk") || combined.contains(".aab")) {
            return "android";
        }
        if (combined.contains(".app")) {
            return "ios_simulator_invalid";
        }
        return "unknown";
    }

    private static String firstNonBlank(String... candidates) {
        for (String c : candidates) {
            if (c != null && !c.isBlank()) {
                return c;
            }
        }
        return "";
    }

    private static @Nullable String resolveUsername(SecretsStore secrets) {
        for (String key : List.of("browserStack.userName", "browserStack.username", "BROWSERSTACK_USERNAME")) {
            String v = secrets.resolveSecret(key);
            if (v != null && !v.isBlank()) {
                return v;
            }
        }
        return null;
    }

    private static @Nullable String resolveAccessKey(SecretsStore secrets) {
        for (String key : List.of("browserStack.accessKey", "BROWSERSTACK_ACCESS_KEY")) {
            String v = secrets.resolveSecret(key);
            if (v != null && !v.isBlank()) {
                return v;
            }
        }
        return null;
    }
}
