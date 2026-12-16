package com.shaft.dashboard.hooks;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.secrets.SecretsStore;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Orchestrates built-in and YAML-configured {@link PreflightHook}s.
 */
public final class PreflightHookRunner {

    private final Path repoRoot;
    private final SecretsStore secretsStore;

    /** Creates a preflight hook runner rooted at {@code repoRoot}. */
    public PreflightHookRunner(Path repoRoot, SecretsStore secretsStore) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.secretsStore = secretsStore;
    }

    /** Runs built-in and YAML-configured hooks for the given run context. */
    public List<HookResult> runAll(Map<String, Object> context) {
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
        List<PreflightHook> hooks = new ArrayList<>();
        hooks.add(new JwtExpiryPreflightHook(secretsStore));
        hooks.add(new CloudAppCheckHook());
        for (ShaftDashboardConfig.HookConfig hc : cfg.hooks()) {
            if ("http".equals(hc.type()) && hc.url() != null) {
                hooks.add(new HttpPreflightHook(hc.id(), hc.url(), hc.timeoutSeconds(), hc.severity()));
            } else if ("http-session-refresh".equals(hc.type())) {
                hooks.add(new HttpSessionRefreshHook(
                        hc.id(), hc.url(), hc.timeoutSeconds(), hc.severity(), hc.options(), secretsStore));
            } else if ("command".equals(hc.type()) && !hc.command().isEmpty()) {
                hooks.add(new CommandPreflightHook(hc.id(), hc.command(), hc.timeoutSeconds(), hc.severity()));
            }
        }
        List<HookResult> results = new ArrayList<>(hooks.size());
        for (PreflightHook h : hooks) {
            results.add(h.check(repoRoot, context));
        }
        return results;
    }
}
