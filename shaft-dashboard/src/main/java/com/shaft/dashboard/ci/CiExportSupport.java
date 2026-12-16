package com.shaft.dashboard.ci;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import org.yaml.snakeyaml.LoaderOptions;
import org.yaml.snakeyaml.Yaml;
import org.yaml.snakeyaml.constructor.SafeConstructor;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;

/**
 * Shared sanitization, command normalization, secret-key filtering, and syntax verification helpers
 * for {@link CiExporter} implementations.
 */
final class CiExportSupport {

    private static final Pattern SAFE_CI_VAR = Pattern.compile("^[A-Za-z_][A-Za-z0-9_]*$");

    private CiExportSupport() {
        throw new IllegalStateException("Utility class");
    }

    static String safeId(String rawId) {
        String cleaned = rawId.replaceAll("[^A-Za-z0-9_-]", "-").replaceAll("-{2,}", "-");
        return cleaned.isBlank() ? "shaft-pipeline" : cleaned;
    }

    static String pipelineName(Map<String, Object> pipeline, String cleanId) {
        String name = DashboardJson.str(pipeline, "name", cleanId).replaceAll("[\\r\\n]+", " ").trim();
        return name.isEmpty() ? cleanId : name;
    }

    static String cronExpression(Map<String, Object> pipeline) {
        String cron = DashboardJson.str(pipeline, "effectiveCron",
                DashboardJson.str(pipeline, "cronExpression", "0 2 * * *")).trim();
        return cron.isEmpty() ? "0 2 * * *" : cron;
    }

    static String detectBuildTool(CiExporter.ExportRequest req) {
        String tool = DashboardJson.str(req.executionPlan(), "buildTool", "").trim().toLowerCase(Locale.ROOT);
        if ("maven".equals(tool) || "gradle".equals(tool)) {
            return tool;
        }
        Path root = req.repoRoot();
        if (Files.isRegularFile(root.resolve("build.gradle"))
                || Files.isRegularFile(root.resolve("build.gradle.kts"))
                || Files.isRegularFile(root.resolve("gradlew"))) {
            return "gradle";
        }
        return "maven";
    }

    static String buildCiCommand(CiExporter.ExportRequest req, String buildTool) {
        List<String> rawArgs = DashboardJson.asStringList(req.executionPlan().get("cmdArgs"));
        List<String> normalized = new ArrayList<>();
        if (rawArgs.isEmpty()) {
            if ("gradle".equals(buildTool)) {
                normalized.add("./gradlew");
                normalized.add("test");
            } else {
                normalized.add("./mvnw");
                normalized.add("-B");
                normalized.add("-ntp");
                normalized.add("test");
            }
        } else {
            String exe = rawArgs.getFirst();
            normalized.add(normalizeCiExecutable(exe, buildTool, req.repoRoot()));
            for (int i = 1; i < rawArgs.size(); i++) {
                String arg = rawArgs.get(i);
                if (DashboardRunValidator.SAFE_CLI_ARG.matcher(arg).matches()) {
                    normalized.add(arg);
                }
            }
        }
        if (normalized.stream().noneMatch(a -> a.startsWith("-DheadlessExecution="))) {
            normalized.add("-DheadlessExecution=true");
        }
        return DashboardRunValidator.formatCommand(normalized);
    }

    private static String normalizeCiExecutable(String rawExe, String buildTool, Path repoRoot) {
        String lower = rawExe.toLowerCase(Locale.ROOT);
        if ("gradle".equals(buildTool) || lower.contains("gradle")) {
            boolean hasWrapper = Files.isRegularFile(repoRoot.resolve("gradlew"))
                    || Files.isRegularFile(repoRoot.resolve("gradlew.bat"));
            return hasWrapper ? "./gradlew" : "gradle";
        }
        boolean hasWrapper = Files.isRegularFile(repoRoot.resolve("mvnw"))
                || Files.isRegularFile(repoRoot.resolve("mvnw.cmd"));
        return hasWrapper ? "./mvnw" : "mvn";
    }

    static String targetPlatform(Map<String, Object> pipeline) {
        Map<String, Object> runCfg = DashboardJson.asObjectMap(pipeline.get("runConfig"));
        return DashboardJson.str(runCfg, "targetPlatform", "web").trim().toLowerCase(Locale.ROOT);
    }

    static String runnerVmImage(String platform) {
        return switch (platform) {
            case "ios" -> "macos-latest";
            case "desktop" -> "windows-latest";
            default -> "ubuntu-latest";
        };
    }

    static List<String> safeEnvVarKeys(Set<String> secretKeys) {
        TreeSet<String> sorted = new TreeSet<>();
        for (String raw : secretKeys) {
            if (raw == null || raw.isBlank()) {
                continue;
            }
            String candidate = raw.trim().replace('.', '_').replace('-', '_');
            if (SAFE_CI_VAR.matcher(candidate).matches()) {
                sorted.add(candidate);
            }
        }
        return List.copyOf(sorted);
    }

    static String yamlSingleQuote(String value) {
        return "'" + value.replace("'", "''") + "'";
    }

    static String jenkinsSingleQuote(String value) {
        return "'" + value.replace("\\", "\\\\").replace("'", "\\'") + "'";
    }

    static void assertValidYaml(String yamlText, String providerName) {
        LoaderOptions opts = new LoaderOptions();
        opts.setAllowDuplicateKeys(false);
        Yaml yaml = new Yaml(new SafeConstructor(opts));
        Object parsed = yaml.load(yamlText);
        if (!(parsed instanceof Map<?, ?>)) {
            throw new IllegalStateException(providerName + " export did not parse as a valid YAML mapping");
        }
    }
}
