package com.shaft.dashboard.cloud;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.secrets.SecretsStore;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Self-hosted or remote Selenium Grid {@link CloudProvider}.
 */
final class SeleniumGridProvider implements CloudProvider {

    @Override
    public String id() {
        return "grid";
    }

    @Override
    public String displayName() {
        return "Selenium Grid";
    }

    @Override
    public boolean isConfigured(SecretsStore secrets) {
        return secrets.resolveSecret("executionAddress") != null
                || secrets.resolveSecret("SELENIUM_GRID_URL") != null;
    }

    @Override
    public Map<String, Object> resolveTarget(String platform, SecretsStore secrets) {
        String url = resolveGridUrl(secrets);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("target", id());
        out.put("displayName", displayName());
        out.put("platform", platform);
        out.put("cloud", true);
        out.put("configured", true);
        out.put("ready", true);
        out.put("gridUrl", url);
        out.put("requiresLocalXcode", false);
        out.put("requiresLocalAndroidSdk", false);
        out.put("warnings", List.of());
        return out;
    }

    @Override
    public List<Map<String, Object>> listApps(String os, boolean refresh, SecretsStore secrets) {
        return List.of();
    }

    @Override
    public List<String> buildExecutionProperties(
            String platform, Map<String, Object> params, SecretsStore secrets) {
        List<String> props = new ArrayList<>();
        String addr = DashboardJson.str(params, "executionAddress", resolveGridUrl(secrets)).trim();
        if (!addr.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(addr).matches()) {
            props.add("-DexecutionAddress=" + addr);
        }
        return props;
    }

    private static String resolveGridUrl(SecretsStore secrets) {
        String s = secrets.resolveSecret("executionAddress");
        if (s != null && !s.isBlank()) {
            return s;
        }
        String env = secrets.resolveSecret("SELENIUM_GRID_URL");
        return (env != null && !env.isBlank()) ? env : "http://127.0.0.1:4444";
    }
}
