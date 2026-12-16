package com.shaft.dashboard.hooks;

import com.shaft.dashboard.cloud.PureJavaAppValidator;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;

import java.nio.file.Path;
import java.util.Map;

/**
 * Validates optional local {@code appPath} binary compatibility against selected platform and target.
 */
final class CloudAppCheckHook implements PreflightHook {

    @Override
    public String id() {
        return "cloud-app-check";
    }

    @Override
    public HookResult check(Path repoRoot, Map<String, Object> context) {
        String platform = DashboardRunValidator.normalizePlatform(
                DashboardJson.str(context, "targetPlatform", "web"));
        if (!"android".equals(platform) && !"ios".equals(platform)) {
            return new HookResult(id(), true, "info", "Non-mobile platform");
        }
        String appPathRaw = DashboardJson.str(context, "appPath", "").trim();
        if (appPathRaw.isEmpty()) {
            return new HookResult(id(), true, "info", "No local appPath specified");
        }
        if (appPathRaw.contains("..") || appPathRaw.indexOf('\0') >= 0) {
            return new HookResult(id(), false, "error", "Unsafe appPath rejected");
        }
        Path candidate = Path.of(appPathRaw);
        Path resolved = candidate.isAbsolute() ? candidate.normalize() : repoRoot.resolve(candidate).normalize();
        if (!resolved.startsWith(repoRoot)) {
            return new HookResult(id(), false, "error", "appPath escapes repository root");
        }
        String target = DashboardRunValidator.normalizeTarget(DashboardJson.str(context, "target", "local"));
        boolean forCloud = !"local".equals(target);
        PureJavaAppValidator.AppInspectionResult res = PureJavaAppValidator.validate(resolved, platform, forCloud);
        return new HookResult(id(), res.valid(), res.valid() ? "info" : "error", res.message());
    }
}
