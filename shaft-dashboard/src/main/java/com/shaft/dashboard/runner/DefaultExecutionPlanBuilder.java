package com.shaft.dashboard.runner;

import com.shaft.dashboard.catalog.TransientSuiteXmlBuilder;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.results.ResultInspector;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Default {@link ExecutionPlanBuilder} supporting Maven and Gradle, context-aware headed/headless
 * defaults, Cucumber features/{@code @tags}, multi-select groups via {@link TransientSuiteXmlBuilder},
 * and {@code shaft-dashboard.yaml} parameters.
 */
final class DefaultExecutionPlanBuilder implements ExecutionPlanBuilder {

    private final ResultInspector resultInspector;
    private final Map<String, String> envOverride;
    private final @Nullable String osFamilyOverride;

    DefaultExecutionPlanBuilder(ResultInspector resultInspector) {
        this(resultInspector, System.getenv(), null);
    }

    DefaultExecutionPlanBuilder(
            ResultInspector resultInspector,
            Map<String, String> envOverride,
            @Nullable String osFamilyOverride) {
        this.resultInspector = resultInspector;
        this.envOverride = envOverride;
        this.osFamilyOverride = osFamilyOverride;
    }

    @Override
    public Map<String, Object> buildPlan(
            Path repoRoot, @Nullable Map<String, Object> params, TargetProvider targetProvider) {
        Map<String, Object> cfg = params != null ? params : Map.of();
        String osFamily = osFamilyOverride != null ? osFamilyOverride : HostEnvSupport.detectOsFamily();
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);
        String scope = DashboardRunValidator.normalizeScope(DashboardJson.str(cfg, "testScope", "all"));
        String scopeId = DashboardJson.str(cfg, "scopeId", "").trim();
        String platform = DashboardRunValidator.normalizePlatform(DashboardJson.str(cfg, "targetPlatform", "web"));
        String target = DashboardRunValidator.normalizeTarget(DashboardJson.str(cfg, "target", "local"));
        String browser = DashboardRunValidator.normalizeBrowser(DashboardJson.str(cfg, "browser", ""));
        String profile = DashboardJson.str(cfg, "profile", "").trim();
        String runType = DashboardRunValidator.normalizeRunType(DashboardJson.str(cfg, "runType", "immediate"));
        boolean headless = resolveDefaultHeadless(cfg, runType, envOverride, osFamily);
        boolean autoAllure = DashboardJson.bool(cfg, "autoAllure",
                "nightly".equals(runType) || "scheduled".equals(runType));

        List<String> warnings = new ArrayList<>();
        if ("none".equals(buildTool)) {
            warnings.add("No pom.xml or Gradle build script found under " + repoRoot);
        }

        Map<String, Object> targetInfo = targetProvider.resolveTarget(repoRoot, platform, target);
        if (!Boolean.TRUE.equals(targetInfo.get("ready"))) {
            for (String w : DashboardJson.asStringList(targetInfo.get("warnings"))) {
                warnings.add(w);
            }
        }

        ShaftDashboardConfig dashConfig = YamlConfigLoader.loadOrDefault(repoRoot);
        List<String> selectedGroups = DashboardJson.asStringList(cfg.get("groups"));
        String transientSuiteRel = maybeBuildTransientSuite(
                repoRoot, buildTool, scope, scopeId, selectedGroups, cfg, dashConfig, warnings);

        BuildCommandSpec cmdSpec = new BuildCommandSpec(
                repoRoot,
                osFamily,
                buildTool,
                new ScopeSpec(scope, scopeId, transientSuiteRel, selectedGroups),
                new RuntimeSpec(cfg, browser, headless, profile, platform, target, targetProvider),
                dashConfig);
        List<String> cmdArgs = buildBuildCommand(cmdSpec, warnings);
        boolean safe = DashboardRunValidator.areCliArgsSafe(cmdArgs);
        if (!safe) {
            warnings.add("Unsafe characters detected in execution parameters.");
        }
        boolean suiteValid = !"none".equals(buildTool)
                && validateScopeSelection(repoRoot, buildTool, scope, scopeId, selectedGroups, cfg, warnings);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("buildTool", buildTool);
        out.put("testScope", scope);
        out.put("scopeId", scopeId);
        out.put("groups", selectedGroups);
        out.put("targetPlatform", platform);
        out.put("target", target);
        out.put("targetInfo", targetInfo);
        out.put("browser", browser);
        out.put("headless", headless);
        out.put("profile", profile);
        out.put("runType", runType);
        out.put("autoAllure", autoAllure);
        out.put("cmdArgs", cmdArgs);
        out.put("commandPreview", DashboardRunValidator.formatCommand(cmdArgs));
        out.put("suiteValid", suiteValid);
        out.put("canExecuteLocally", safe && suiteValid);
        out.put("warnings", warnings);
        if (transientSuiteRel != null) {
            out.put("transientSuitePath", transientSuiteRel);
        }
        return out;
    }

    /**
     * Resolves context-aware headed/headless default:
     * explicit {@code headless} boolean wins; otherwise {@code nightly}/{@code scheduled},
     * {@code CI=true}, or Linux without {@code DISPLAY}/{@code WAYLAND_DISPLAY} default {@code true};
     * interactive desktop runs default {@code false} (headed).
     */
    static boolean resolveDefaultHeadless(
            Map<String, Object> cfg, String runType, Map<String, String> env, String osFamily) {
        if (cfg.containsKey("headless") && cfg.get("headless") != null) {
            return DashboardJson.bool(cfg, "headless", false);
        }
        if ("nightly".equals(runType) || "scheduled".equals(runType)) {
            return true;
        }
        String ci = env.get("CI");
        if ("true".equalsIgnoreCase(ci) || "1".equals(ci)) {
            return true;
        }
        if ("linux".equals(osFamily)) {
            String display = env.get("DISPLAY");
            String wayland = env.get("WAYLAND_DISPLAY");
            return (display == null || display.isBlank()) && (wayland == null || wayland.isBlank());
        }
        return false;
    }

    private @Nullable String maybeBuildTransientSuite(
            Path repoRoot,
            String buildTool,
            String scope,
            String scopeId,
            List<String> selectedGroups,
            Map<String, Object> cfg,
            ShaftDashboardConfig dashConfig,
            List<String> warnings) {
        if ("gradle".equals(buildTool)) {
            return null;
        }
        try {
            Map<String, String> suiteParams = dashConfig.resolveSuiteParameters(
                    DashboardJson.asObjectMap(cfg.get("parameters")));
            if ("suite".equals(scope) && !scopeId.isEmpty() && !suiteParams.isEmpty()
                    && resolveSafeRepoPath(repoRoot, scopeId) != null) {
                return TransientSuiteXmlBuilder.transformExistingSuite(repoRoot, scopeId, suiteParams);
            }
            if (!DashboardJson.bool(cfg, "generateTransientSuite", false)) {
                return null;
            }
            List<String> classes = new ArrayList<>();
            List<String> methods = new ArrayList<>();
            String customClass = DashboardJson.str(cfg, "customClass", "").trim();
            String customMethod = DashboardJson.str(cfg, "customMethod", "").trim();
            if ("class".equals(scope) && !customClass.isEmpty()) {
                classes.add(customClass);
                if (!customMethod.isEmpty()) {
                    methods.add(customMethod);
                }
            }
            return TransientSuiteXmlBuilder.writeTransientSuite(
                    repoRoot, "DashboardRun", selectedGroups, classes, methods, suiteParams);
        } catch (IOException | RuntimeException e) {
            warnings.add("Could not stage transient suite XML: " + e.getMessage());
            return null;
        }
    }

    private boolean validateScopeSelection(
            Path repoRoot,
            String buildTool,
            String scope,
            String scopeId,
            List<String> groups,
            Map<String, Object> cfg,
            List<String> warnings) {
        if ("gradle".equals(buildTool) && ("suite".equals(scope) || "failed".equals(scope))) {
            warnings.add("Gradle execution supports all, class, group, or feature test scopes.");
            return false;
        }
        return switch (scope) {
            case "suite" -> validateRepoFile(repoRoot, scopeId, "TestNG suite XML", warnings);
            case "class" -> validateClassSelection(cfg, warnings);
            case "group" -> validateGroupSelection(scopeId, groups, warnings);
            case "feature" -> validateFeatureSelection(repoRoot, scopeId, warnings);
            case "failed" -> validateFailedSelection(warnings);
            default -> true;
        };
    }

    private static boolean validateRepoFile(
            Path repoRoot, String relPath, String label, List<String> warnings) {
        Path p = resolveSafeRepoPath(repoRoot, relPath);
        if (p == null || !Files.isRegularFile(p)) {
            warnings.add("Selected " + label + " does not exist: " + relPath);
            return false;
        }
        return true;
    }

    private static boolean validateFeatureSelection(Path repoRoot, String scopeId, List<String> warnings) {
        if (scopeId.isEmpty()) {
            warnings.add("Select a Cucumber .feature file or @tag expression.");
            return false;
        }
        if (scopeId.startsWith("@")) {
            if (!DashboardRunValidator.SAFE_CLI_ARG.matcher(scopeId).matches()) {
                warnings.add("Invalid Cucumber @tag expression.");
                return false;
            }
            return true;
        }
        return validateRepoFile(repoRoot, scopeId, "Cucumber feature file", warnings);
    }

    private static boolean validateClassSelection(Map<String, Object> cfg, List<String> warnings) {
        String cls = DashboardJson.str(cfg, "customClass", "").trim();
        String method = DashboardJson.str(cfg, "customMethod", "").trim();
        if (cls.isEmpty() || !DashboardRunValidator.SAFE_CLASS.matcher(cls).matches()) {
            warnings.add("Select a valid Java test class.");
            return false;
        }
        if (!DashboardRunValidator.SAFE_METHOD.matcher(method).matches()) {
            warnings.add("Invalid Java test method name.");
            return false;
        }
        return true;
    }

    private static boolean validateGroupSelection(
            String scopeId, List<String> groups, List<String> warnings) {
        List<String> effective = groups.isEmpty() && !scopeId.isEmpty() ? List.of(scopeId) : groups;
        if (effective.isEmpty()) {
            warnings.add("Select at least one TestNG group or JUnit @Tag.");
            return false;
        }
        for (String g : effective) {
            if (!DashboardRunValidator.SAFE_TOKEN.matcher(g).matches()) {
                warnings.add("Invalid TestNG group or JUnit @Tag: " + g);
                return false;
            }
        }
        return true;
    }

    private boolean validateFailedSelection(List<String> warnings) {
        if (!resultInspector.hasFailedSuite()) {
            warnings.add("No failed suite found at target/surefire-reports/testng-failed.xml.");
            return false;
        }
        return true;
    }

    private record ScopeSpec(
            String scope, String scopeId, @Nullable String transientSuiteRel, List<String> groups) {}

    private record RuntimeSpec(
            Map<String, Object> cfg,
            String browser,
            boolean headless,
            String profile,
            String platform,
            String target,
            TargetProvider targetProvider) {}

    private record BuildCommandSpec(
            Path repoRoot,
            String osFamily,
            String buildTool,
            ScopeSpec scope,
            RuntimeSpec runtime,
            ShaftDashboardConfig dashConfig) {}

    private List<String> buildBuildCommand(BuildCommandSpec spec, List<String> warnings) {
        List<String> args = new ArrayList<>();
        ScopeSpec sc = spec.scope();
        RuntimeSpec rt = spec.runtime();
        if ("gradle".equals(spec.buildTool())) {
            args.add(DashboardRunValidator.resolveGradleExecutable(spec.repoRoot(), spec.osFamily()));
            args.add("test");
            args.add("--no-daemon");
            appendGradleScopeArgs(args, sc.scope(), sc.scopeId(), sc.groups(), rt.cfg());
        } else {
            args.add(DashboardRunValidator.resolveMavenExecutable(spec.repoRoot(), spec.osFamily()));
            args.add("-B");
            args.add("-ntp");
            args.add("test");
            appendMavenScopeArgs(args, sc.scope(), sc.scopeId(), sc.transientSuiteRel(), sc.groups(), rt.cfg());
            String runType = DashboardRunValidator.normalizeRunType(DashboardJson.str(rt.cfg(), "runType", "immediate"));
            if ("regression".equals(runType) || "nightly".equals(runType)) {
                args.add("-Dsurefire.rerunFailingTestsCount=1");
            }
        }
        args.add("-DheadlessExecution=" + rt.headless());
        args.add("-Dallure.automaticallyOpen=false");
        if (!rt.browser().isEmpty()) {
            args.add("-DtargetBrowserName=" + rt.browser());
        }
        appendProfileArg(spec.repoRoot(), rt.profile(), args, warnings);
        appendYamlParameterArgs(spec.dashConfig(), rt.cfg(), args, warnings);
        args.addAll(rt.targetProvider().targetSystemProperties(spec.repoRoot(), rt.platform(), rt.target(), rt.cfg()));
        return args;
    }

    private static void appendProfileArg(
            Path repoRoot, String profile, List<String> args, List<String> warnings) {
        if (profile.isEmpty()) {
            return;
        }
        if (DashboardRunValidator.SAFE_TOKEN.matcher(profile).matches()) {
            Path testProps = repoRoot.resolve("src/test/resources/properties").resolve(profile);
            Path mainProps = repoRoot.resolve("src/main/resources/properties").resolve(profile);
            String folder = (!Files.isDirectory(testProps) && Files.isDirectory(mainProps))
                    ? "src/main/resources/properties/" + profile
                    : "src/test/resources/properties/" + profile;
            args.add("-DpropertiesFolderPath=" + folder);
        } else {
            warnings.add("Ignored invalid properties profile name: " + profile);
        }
    }

    private static void appendYamlParameterArgs(
            ShaftDashboardConfig dashConfig, Map<String, Object> cfg, List<String> args, List<String> warnings) {
        try {
            Map<String, String> sysProps = dashConfig.resolveParameterSystemProperties(
                    DashboardJson.asObjectMap(cfg.get("parameters")));
            sysProps.forEach((k, v) -> args.add("-D" + k + "=" + v));
        } catch (IllegalArgumentException e) {
            warnings.add(e.getMessage() != null ? e.getMessage() : "Invalid parameter value");
        }
    }

    private static void appendMavenScopeArgs(
            List<String> args,
            String scope,
            String scopeId,
            @Nullable String transientSuiteRel,
            List<String> groups,
            Map<String, Object> cfg) {
        if (transientSuiteRel != null) {
            args.add("-Dsurefire.suiteXmlFiles=" + transientSuiteRel);
            return;
        }
        switch (scope) {
            case "suite" -> args.add("-Dsurefire.suiteXmlFiles=" + scopeId);
            case "failed" -> args.add("-Dsurefire.suiteXmlFiles=target/surefire-reports/testng-failed.xml");
            case "group" -> {
                String joined = groups.isEmpty() ? scopeId : String.join(",", groups);
                args.add("-Dgroups=" + joined);
            }
            case "feature" -> {
                if (scopeId.startsWith("@")) {
                    args.add("-Dcucumber.filter.tags=" + scopeId);
                } else {
                    args.add("-Dcucumber.features=" + scopeId);
                }
            }
            case "class" -> {
                String cls = DashboardJson.str(cfg, "customClass", "").trim();
                String method = DashboardJson.str(cfg, "customMethod", "").trim();
                args.add("-Dtest=" + (method.isEmpty() ? cls : cls + "#" + method));
            }
            default -> { }
        }
    }

    private static void appendGradleScopeArgs(
            List<String> args, String scope, String scopeId, List<String> groups, Map<String, Object> cfg) {
        if ("class".equals(scope)) {
            String cls = DashboardJson.str(cfg, "customClass", "").trim();
            String method = DashboardJson.str(cfg, "customMethod", "").trim();
            args.add("--tests");
            args.add(method.isEmpty() ? cls : cls + "." + method);
        } else if ("group".equals(scope)) {
            String joined = groups.isEmpty() ? scopeId : String.join(",", groups);
            args.add("-Dgroups=" + joined);
        } else if ("feature".equals(scope)) {
            if (scopeId.startsWith("@")) {
                args.add("-Dcucumber.filter.tags=" + scopeId);
            } else {
                args.add("-Dcucumber.features=" + scopeId);
            }
        }
    }

    private static @Nullable Path resolveSafeRepoPath(Path repoRoot, String relPath) {
        if (relPath.isBlank() || relPath.contains("..") || relPath.contains("\\") || relPath.indexOf('\0') >= 0) {
            return null;
        }
        Path candidate = repoRoot.resolve(relPath).normalize();
        return candidate.startsWith(repoRoot) ? candidate : null;
    }
}
