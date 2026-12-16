package com.shaft.dashboard.runner;

import com.shaft.dashboard.cloud.CloudProvider;
import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.setup.AndroidAvdResolver;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Default {@link TargetProvider} delegating cloud targets to {@link CloudTargetResolver}
 * and resolving local mobile/desktop properties using {@code repoRoot}.
 */
final class DefaultTargetProvider implements TargetProvider {

    private final CloudTargetResolver resolver;
    private final SecretsStore secrets;

    DefaultTargetProvider(CloudTargetResolver resolver, SecretsStore secrets) {
        this.resolver = resolver;
        this.secrets = secrets;
    }

    @Override
    public Map<String, Object> resolveTarget(Path repoRoot, String platform, String target) {
        Map<String, Object> base = new LinkedHashMap<>(resolver.resolveTarget(platform, target));
        String normPlatform = DashboardRunValidator.normalizePlatform(platform);
        String normTarget = DashboardRunValidator.normalizeTarget(target);
        if ("local".equals(normTarget) && ("android".equals(normPlatform) || "ios".equals(normPlatform))) {
            base.put("stagedArtifact", findLocalMobileArtifact(repoRoot, normPlatform));
        }
        return base;
    }

    @Override
    public List<String> targetSystemProperties(
            Path repoRoot, String platform, String target, Map<String, Object> params) {
        CloudProvider provider = resolver.getProvider(target);
        if (provider != null) {
            return provider.buildExecutionProperties(platform, params, secrets);
        }
        String normPlatform = DashboardRunValidator.normalizePlatform(platform);
        if (!"android".equals(normPlatform) && !"ios".equals(normPlatform)) {
            return List.of();
        }
        return buildLocalMobileProperties(repoRoot, normPlatform, params);
    }

    Map<String, Object> resolveRecommendedTarget(Path repoRoot, String rawPlatform) {
        String platform = DashboardRunValidator.normalizePlatform(rawPlatform);
        String osFamily = HostEnvSupport.detectOsFamily();
        String recommended = "local";
        String statusText;
        boolean needsAutoPrepare = false;

        if ("ios".equals(platform) && !"macos".equals(osFamily)) {
            recommended = "browserstack";
            statusText = "Cloud (BrowserStack) — local iOS Simulator requires macOS";
        } else if ("android".equals(platform)) {
            boolean hasSdk = HostEnvSupport.resolveAndroidSdk(osFamily) != null;
            needsAutoPrepare = hasSdk;
            statusText = hasSdk
                    ? "Local Android Emulator (API <= 36)"
                    : "Android SDK missing — use Auto-Prepare or BrowserStack";
        } else if ("ios".equals(platform)) {
            needsAutoPrepare = true;
            statusText = "Local iOS Simulator (macOS Xcode)";
        } else {
            statusText = "Local Workstation (" + platform.toUpperCase(Locale.ROOT) + ")";
        }

        Map<String, Object> out = new LinkedHashMap<>(resolveTarget(repoRoot, platform, recommended));
        out.put("targetPlatform", platform);
        out.put("recommendedTarget", recommended);
        out.put("needsAutoPrepare", needsAutoPrepare);
        out.put("statusText", statusText);
        return out;
    }

    private static List<String> buildLocalMobileProperties(
            Path repoRoot, String platform, Map<String, Object> params) {
        List<String> props = new ArrayList<>();
        props.add("-DexecutionAddress=127.0.0.1:4723");
        if ("ios".equals(platform)) {
            props.add("-DtargetOperatingSystem=IOS");
            props.add("-Dmobile_automationName=XCUITest");
        } else {
            props.add("-DtargetOperatingSystem=ANDROID");
            props.add("-Dmobile_automationName=UiAutomator2");
        }
        String udid = DashboardJson.str(params, "mobileUdid", "").trim();
        if (!udid.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(udid).matches()) {
            props.add("-Dmobile_udid=" + udid);
        }
        if ("android".equals(platform)) {
            String avd = DashboardJson.str(params, "emulatorAvd", "").trim();
            if (avd.isEmpty()) {
                Path avdHome = AndroidAvdResolver.resolveAvdHome(
                        System.getenv(), System.getProperty("user.home", ""));
                AndroidAvdResolver.AvdCandidate best = AndroidAvdResolver.selectBestCompatibleAvd(avdHome, null);
                if (best != null) {
                    avd = best.name();
                }
            }
            if (!avd.isEmpty() && DashboardRunValidator.SAFE_DEVICE_NAME.matcher(avd).matches()) {
                props.add("-Dmobile_deviceName=" + avd);
            }
        }
        String artifact = findLocalMobileArtifact(repoRoot, platform);
        if (!artifact.isEmpty() && DashboardRunValidator.SAFE_CLI_ARG.matcher(artifact).matches()) {
            props.add("-Dmobile_app=" + artifact);
        }
        return props;
    }

    static String findLocalMobileArtifact(Path repoRoot, String platform) {
        List<String> candidates = "ios".equals(platform)
                ? List.of("target/ios/app.app", "target/shaft-dashboard/app.app")
                : List.of("target/apk/app-under-test.apk", "target/shaft-dashboard/app-under-test.apk");
        for (String rel : candidates) {
            Path p = repoRoot.resolve(rel).normalize();
            if (p.startsWith(repoRoot) && Files.exists(p) && !Files.isSymbolicLink(p)) {
                return rel;
            }
        }
        return "";
    }
}
