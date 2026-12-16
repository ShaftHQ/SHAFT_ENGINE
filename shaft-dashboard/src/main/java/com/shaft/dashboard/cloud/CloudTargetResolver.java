package com.shaft.dashboard.cloud;

import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Resolves local vs cloud execution targets cleanly without false local OS/toolchain blocks
 * when running against cloud providers.
 */
public final class CloudTargetResolver {

    private final SecretsStore secrets;
    private final Map<String, CloudProvider> providers = new LinkedHashMap<>();

    /** Creates a resolver backed by built-in cloud providers and {@link SecretsStore}. */
    public CloudTargetResolver(SecretsStore secrets) {
        this(secrets, List.of(
                new BrowserStackProvider(),
                new SauceLabsProvider(),
                new LambdaTestProvider(),
                new SeleniumGridProvider()));
    }

    /** Creates a resolver with explicit provider implementations (including test doubles). */
    public CloudTargetResolver(SecretsStore secrets, List<CloudProvider> customProviders) {
        this.secrets = secrets;
        for (CloudProvider p : customProviders) {
            providers.put(p.id().toLowerCase(Locale.ROOT), p);
        }
    }

    /** Looks up a registered {@link CloudProvider} by ID, or {@code null} for {@code local}. */
    public @Nullable CloudProvider getProvider(@Nullable String targetId) {
        if (targetId == null || targetId.isBlank() || "local".equalsIgnoreCase(targetId.trim())) {
            return null;
        }
        return providers.get(targetId.trim().toLowerCase(Locale.ROOT));
    }

    /** Returns metadata for all registered cloud providers. */
    public List<Map<String, Object>> listProviders() {
        List<Map<String, Object>> out = new ArrayList<>();
        for (CloudProvider p : providers.values()) {
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("id", p.id());
            row.put("displayName", p.displayName());
            row.put("configured", p.isConfigured(secrets));
            out.add(row);
        }
        return out;
    }

    /**
     * Resolves target readiness for {@code platform} and {@code target}.
     * Cloud targets NEVER fail on missing local Xcode or local Android SDK.
     */
    public Map<String, Object> resolveTarget(@Nullable String rawPlatform, @Nullable String rawTarget) {
        String platform = DashboardRunValidator.normalizePlatform(rawPlatform);
        String target = DashboardRunValidator.normalizeTarget(rawTarget);
        CloudProvider provider = getProvider(target);
        if (provider != null) {
            return provider.resolveTarget(platform, secrets);
        }
        return resolveLocalTarget(platform);
    }

    /** Clears cached app listings across cloud providers (e.g., when secrets change). */
    public void clearCache() {
        for (CloudProvider p : providers.values()) {
            if (p instanceof BrowserStackProvider bs) {
                bs.clearCache();
            }
        }
    }

    /** Lists uploaded apps from the requested cloud provider. */
    public Map<String, Object> listApps(@Nullable String rawProvider, @Nullable String rawOs, boolean refresh) {
        String id = rawProvider == null || rawProvider.isBlank()
                ? "browserstack"
                : rawProvider.trim().toLowerCase(Locale.ROOT);
        CloudProvider provider = providers.get(id);
        if (provider == null) {
            throw new IllegalArgumentException("Unknown cloud provider: " + id);
        }
        String os = rawOs == null ? "" : rawOs.trim().toLowerCase(Locale.ROOT);
        if (provider instanceof BrowserStackProvider bs) {
            Map<String, Object> bsStatus = bs.listAppsWithStatus(os, refresh, secrets);
            Map<String, Object> out = new LinkedHashMap<>(bsStatus);
            out.put("provider", provider.id());
            out.put("os", os);
            return out;
        }
        List<Map<String, Object>> apps = provider.listApps(os, refresh, secrets);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("provider", provider.id());
        out.put("os", os);
        out.put("configured", provider.isConfigured(secrets));
        out.put("reachable", provider.isConfigured(secrets));
        out.put("apps", apps);
        out.put("message", "");
        return out;
    }

    private static Map<String, Object> resolveLocalTarget(String platform) {
        String osFamily = HostEnvSupport.detectOsFamily();
        List<String> warnings = new ArrayList<>();
        boolean requiresLocalXcode = "ios".equals(platform);
        boolean requiresLocalAndroid = "android".equals(platform);
        boolean ready = true;
        if (requiresLocalXcode && !"macos".equals(osFamily)) {
            ready = false;
            warnings.add("Local iOS Simulator execution requires macOS + Xcode. Switch target to BrowserStack/SauceLabs to run iOS from " + osFamily + ".");
        }
        if (requiresLocalAndroid && HostEnvSupport.resolveAndroidSdk(osFamily) == null) {
            ready = false;
            warnings.add("Local Android SDK not detected. Use Auto-Prepare or switch target to a cloud provider.");
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("target", "local");
        out.put("displayName", "Local Workstation");
        out.put("platform", platform);
        out.put("cloud", false);
        out.put("configured", true);
        out.put("ready", ready);
        out.put("requiresLocalXcode", requiresLocalXcode);
        out.put("requiresLocalAndroidSdk", requiresLocalAndroid);
        out.put("warnings", warnings);
        return out;
    }
}
