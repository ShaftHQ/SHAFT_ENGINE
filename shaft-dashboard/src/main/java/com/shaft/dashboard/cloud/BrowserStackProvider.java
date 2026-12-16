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

    private final HttpClient http;
    private final String recentAppsUrl;
    private final Map<String, List<Map<String, Object>>> appCache = new ConcurrentHashMap<>();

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
                : List.of("Configure BrowserStack credentials (browserStack.username & browserStack.accessKey) in Secrets."));
        return out;
    }

    @Override
    public List<Map<String, Object>> listApps(String os, boolean refresh, SecretsStore secrets) {
        String user = resolveUsername(secrets);
        String key = resolveAccessKey(secrets);
        if (user == null || key == null) {
            return List.of();
        }
        String cacheKey = os == null ? "all" : os.toLowerCase(java.util.Locale.ROOT);
        if (!refresh && appCache.containsKey(cacheKey)) {
            return appCache.get(cacheKey);
        }
        List<Map<String, Object>> fetched = fetchRecentApps(user, key, cacheKey);
        appCache.put(cacheKey, fetched);
        return fetched;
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

    private List<Map<String, Object>> fetchRecentApps(String user, String key, String osFilter) {
        try {
            String auth = Base64.getEncoder().encodeToString((user + ":" + key).getBytes(StandardCharsets.UTF_8));
            HttpRequest req = HttpRequest.newBuilder(URI.create(recentAppsUrl))
                    .header("Authorization", "Basic " + auth)
                    .timeout(Duration.ofSeconds(6))
                    .GET()
                    .build();
            HttpResponse<String> resp = http.send(req, HttpResponse.BodyHandlers.ofString());
            if (resp.statusCode() != 200) {
                return List.of();
            }
            Object parsed = DashboardJson.MAPPER.readValue(resp.body(), Object.class);
            if (!(parsed instanceof List<?> list)) {
                return List.of();
            }
            return filterAppRows(list, osFilter);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return List.of();
        } catch (IOException | RuntimeException e) {
            return List.of();
        }
    }

    private static List<Map<String, Object>> filterAppRows(List<?> list, String osFilter) {
        List<Map<String, Object>> out = new ArrayList<>();
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> row = DashboardJson.asObjectMap(m);
            String appName = DashboardJson.str(row, "app_name", "");
            String appFilename = DashboardJson.str(row, "app_filename", "");
            String appUrl = DashboardJson.str(row, "app_url", "");
            String hint = (appName + " " + appFilename).toLowerCase(java.util.Locale.ROOT);
            String detectedOs = hint.contains(".ipa") ? "ios"
                    : (hint.contains(".apk") ? "android" : "");
            if (!"all".equals(osFilter) && !osFilter.isEmpty() && !detectedOs.isEmpty() && !osFilter.equals(detectedOs)) {
                continue;
            }
            Map<String, Object> clean = new LinkedHashMap<>();
            clean.put("appId", DashboardJson.str(row, "app_id", ""));
            clean.put("appName", appName);
            clean.put("appVersion", DashboardJson.str(row, "app_version", ""));
            clean.put("appUrl", appUrl);
            clean.put("customId", DashboardJson.str(row, "custom_id", ""));
            clean.put("uploadedAt", DashboardJson.str(row, "uploaded_at", ""));
            out.add(clean);
        }
        return out;
    }

    private static @Nullable String resolveUsername(SecretsStore secrets) {
        for (String key : List.of("browserStack.username", "BROWSERSTACK_USERNAME")) {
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
