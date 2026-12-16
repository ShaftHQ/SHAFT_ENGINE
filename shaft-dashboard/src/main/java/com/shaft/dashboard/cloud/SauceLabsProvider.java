package com.shaft.dashboard.cloud;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.secrets.SecretsStore;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Sauce Labs {@link CloudProvider}.
 */
final class SauceLabsProvider implements CloudProvider {

    @Override
    public String id() {
        return "saucelabs";
    }

    @Override
    public String displayName() {
        return "Sauce Labs";
    }

    @Override
    public boolean isConfigured(SecretsStore secrets) {
        return hasAny(secrets, "SAUCE_USERNAME", "sauce.username")
                && hasAny(secrets, "SAUCE_ACCESS_KEY", "sauce.accessKey");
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
                : List.of("Configure SAUCE_USERNAME and SAUCE_ACCESS_KEY in Secrets."));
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
        String hub = DashboardJson.str(params, "executionAddress",
                "https://ondemand.us-west-1.saucelabs.com/wd/hub").trim();
        if (DashboardRunValidator.SAFE_CLI_ARG.matcher(hub).matches()) {
            props.add("-DexecutionAddress=" + hub);
        }
        return props;
    }

    private static boolean hasAny(SecretsStore secrets, String k1, String k2) {
        return secrets.resolveSecret(k1) != null || secrets.resolveSecret(k2) != null;
    }
}
