package com.shaft.dashboard.config;

import com.shaft.dashboard.config.ShaftDashboardConfig.HookConfig;
import com.shaft.dashboard.config.ShaftDashboardConfig.ParameterDef;
import com.shaft.dashboard.config.ShaftDashboardConfig.TaxonomyEntry;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import org.jspecify.annotations.Nullable;
import org.yaml.snakeyaml.LoaderOptions;
import org.yaml.snakeyaml.Yaml;
import org.yaml.snakeyaml.constructor.SafeConstructor;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;

/**
 * Safe loader for optional {@code shaft-dashboard.yaml} using SnakeYAML {@link SafeConstructor}.
 */
public final class YamlConfigLoader {

    /** Canonical filename at repository root. */
    public static final String CONFIG_FILENAME = "shaft-dashboard.yaml";

    private static final Set<String> VALID_TAXONOMY_SOURCES = Set.of("suite-dir", "tag-prefix", "feature-dir");
    private static final Set<String> VALID_PARAM_TYPES = Set.of("select", "boolean", "text");
    private static final Set<String> VALID_INJECT_MODES = Set.of("systemProperty", "suiteParameter");

    private YamlConfigLoader() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Loads {@code <repoRoot>/shaft-dashboard.yaml} if present, or returns zero-config defaults.
     * Invalid branding or malformed YAML falls back safely with recorded warnings.
     *
     * @param repoRoot target repository root
     * @return loaded configuration
     */
    public static ShaftDashboardConfig loadOrDefault(Path repoRoot) {
        Path normalized = repoRoot.toAbsolutePath().normalize();
        Path yamlFile = normalized.resolve(CONFIG_FILENAME);
        if (!Files.isRegularFile(yamlFile) || Files.isSymbolicLink(yamlFile)) {
            return ShaftDashboardConfig.defaults(normalized);
        }
        try {
            String raw = Files.readString(yamlFile, StandardCharsets.UTF_8);
            return parseYaml(normalized, raw, false);
        } catch (IOException | RuntimeException e) {
            ShaftDashboardConfig def = ShaftDashboardConfig.defaults(normalized);
            return new ShaftDashboardConfig(
                    new ShaftDashboardConfig.ProjectMeta(
                            def.version(), true, def.projectName(), def.buildTool(),
                            def.frameworks(), def.platforms()),
                    def.brand(),
                    new ShaftDashboardConfig.ClassificationMeta(
                            def.taxonomy(), def.parameters(), def.customTagPatterns(),
                            def.customTagPatternStrings()),
                    def.hooks(),
                    List.of("Ignored invalid shaft-dashboard.yaml: " + e.getMessage()));
        }
    }

    /**
     * Strictly parses and validates a {@code shaft-dashboard.yaml} string, throwing on any
     * security or schema violation.
     *
     * @param repoRoot repository root for canonical asset containment
     * @param yamlText YAML text
     * @return validated config
     * @throws IOException if asset canonicalization fails
     */
    public static ShaftDashboardConfig parseStrict(Path repoRoot, String yamlText) throws IOException {
        return parseYaml(repoRoot.toAbsolutePath().normalize(), yamlText, true);
    }

    private static ShaftDashboardConfig parseYaml(Path repoRoot, String raw, boolean strict) throws IOException {
        LoaderOptions options = new LoaderOptions();
        options.setAllowDuplicateKeys(false);
        options.setMaxAliasesForCollections(50);
        Yaml yaml = new Yaml(new SafeConstructor(options));
        Object loaded = yaml.load(raw);
        if (loaded == null) {
            return ShaftDashboardConfig.defaults(repoRoot);
        }
        if (!(loaded instanceof Map<?, ?> rawRoot)) {
            throw new IllegalArgumentException("shaft-dashboard.yaml root must be a YAML mapping");
        }
        Map<String, Object> root = DashboardJson.asObjectMap(rawRoot);
        List<String> warnings = new ArrayList<>();

        int version = DashboardJson.intVal(root.get("version"), 1);
        Map<String, Object> proj = DashboardJson.asObjectMap(root.get("project"));
        Path fn = repoRoot.getFileName();
        String defaultName = fn != null ? fn.toString() : "SHAFT Project";
        String projectName = DashboardJson.str(proj, "name", defaultName).trim();
        if (projectName.isEmpty()) {
            projectName = defaultName;
        }
        String buildTool = normalizeBuildTool(proj.get("buildTool"));
        List<String> frameworks = parseAutoOrList(proj.get("frameworks"));
        List<String> platforms = parseAutoOrList(proj.get("platforms"));
        List<String> siblingRepos = parseSiblingRepos(proj.get("siblingRepos"), warnings);

        BrandPack brand = parseBrand(repoRoot, DashboardJson.asObjectMap(root.get("brand")), strict, warnings);
        List<TaxonomyEntry> taxonomy = parseTaxonomy(repoRoot, root.get("taxonomy"), strict, warnings);
        List<ParameterDef> parameters = parseParameters(root.get("parameters"), strict, warnings);
        List<String> patternStrings = new ArrayList<>();
        List<Pattern> patterns = parsePatterns(
                DashboardJson.asObjectMap(root.get("classification")).get("customTagPatterns"),
                patternStrings, strict, warnings);
        List<HookConfig> hooks = parseHooks(root.get("hooks"), strict, warnings);

        return new ShaftDashboardConfig(
                new ShaftDashboardConfig.ProjectMeta(
                        version, true, projectName, buildTool, frameworks, platforms, siblingRepos),
                brand,
                new ShaftDashboardConfig.ClassificationMeta(
                        taxonomy, parameters, patterns, patternStrings),
                hooks,
                warnings);
    }

    private static String normalizeBuildTool(@Nullable Object raw) {
        if (raw == null) {
            return "auto";
        }
        String s = String.valueOf(raw).trim().toLowerCase(Locale.ROOT);
        return ("maven".equals(s) || "gradle".equals(s)) ? s : "auto";
    }

    private static List<String> parseAutoOrList(@Nullable Object raw) {
        if (raw == null) {
            return List.of();
        }
        if (raw instanceof String s && "auto".equalsIgnoreCase(s.trim())) {
            return List.of();
        }
        return DashboardJson.asStringList(raw);
    }

    private static List<String> parseSiblingRepos(@Nullable Object raw, List<String> warnings) {
        List<String> out = new ArrayList<>();
        for (String s : DashboardJson.asStringList(raw)) {
            if (DashboardRunValidator.SAFE_CLI_ARG.matcher(s).matches() && s.indexOf('\0') < 0) {
                out.add(s);
            } else {
                warnings.add("Skipped unsafe siblingRepo entry: " + s);
            }
        }
        return out;
    }

    private static BrandPack parseBrand(
            Path repoRoot, Map<String, Object> map, boolean strict, List<String> warnings) throws IOException {
        if (map.isEmpty()) {
            return BrandPack.defaults();
        }
        String accent = BrandPack.DEFAULT_ACCENT_COLOR;
        try {
            accent = BrandPack.validateAccentColor(DashboardJson.str(map, "accentColor", ""));
        } catch (IllegalArgumentException e) {
            if (strict) {
                throw e;
            }
            warnings.add(e.getMessage());
        }
        Path logo = resolveBrandFile(repoRoot, map.get("logo"), true, strict, warnings);
        Path allureCss = resolveBrandFile(repoRoot, map.get("allureCss"), false, strict, warnings);
        return new BrandPack(accent, logo, BrandPack.detectLogoMimeType(logo), allureCss);
    }

    private static @Nullable Path resolveBrandFile(
            Path repoRoot, @Nullable Object rawPath, boolean logoExt, boolean strict, List<String> warnings)
            throws IOException {
        if (rawPath == null) {
            return null;
        }
        try {
            return BrandPack.resolveContainedAsset(repoRoot, String.valueOf(rawPath), logoExt);
        } catch (RuntimeException e) {
            if (strict) {
                throw e;
            }
            warnings.add(e.getMessage() != null ? e.getMessage() : "Invalid brand asset path");
            return null;
        }
    }

    private static List<TaxonomyEntry> parseTaxonomy(
            Path repoRoot, @Nullable Object raw, boolean strict, List<String> warnings) {
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        List<TaxonomyEntry> out = new ArrayList<>();
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> row = DashboardJson.asObjectMap(m);
            String id = DashboardJson.str(row, "id", "").trim();
            String label = DashboardJson.str(row, "label", id).trim();
            String source = DashboardJson.str(row, "source", "suite-dir").trim().toLowerCase(Locale.ROOT);
            String path = DashboardJson.str(row, "path", "").trim();
            if (!DashboardRunValidator.SAFE_TOKEN.matcher(id).matches() || !VALID_TAXONOMY_SOURCES.contains(source)) {
                if (strict) {
                    throw new IllegalArgumentException("Invalid taxonomy entry: " + id);
                }
                warnings.add("Skipped invalid taxonomy entry: " + id);
                continue;
            }
            if (("suite-dir".equals(source) || "feature-dir".equals(source)) && !isSafeRelativePath(repoRoot, path)) {
                if (strict) {
                    throw new SecurityException("Taxonomy path escapes repoRoot: " + path);
                }
                warnings.add("Skipped unsafe taxonomy path: " + path);
                continue;
            }
            out.add(new TaxonomyEntry(id, label.isEmpty() ? id : label, source, path));
        }
        return out;
    }

    private static List<ParameterDef> parseParameters(
            @Nullable Object raw, boolean strict, List<String> warnings) {
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        List<ParameterDef> out = new ArrayList<>();
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> row = DashboardJson.asObjectMap(m);
            String key = DashboardJson.str(row, "key", "").trim();
            String label = DashboardJson.str(row, "label", key).trim();
            String type = DashboardJson.str(row, "type", "text").trim().toLowerCase(Locale.ROOT);
            String defVal = DashboardJson.str(row, "default", "").trim();
            String injectAs = DashboardJson.str(row, "injectAs", "systemProperty").trim();
            String propName = DashboardJson.str(row, "propertyName", key).trim();
            List<String> opts = DashboardJson.asStringList(row.get("options"));
            if (!isValidParameter(key, type, injectAs, propName, defVal, opts)) {
                if (strict) {
                    throw new IllegalArgumentException("Invalid parameter schema entry: " + key);
                }
                warnings.add("Skipped invalid parameter entry: " + key);
                continue;
            }
            out.add(new ParameterDef(key, label.isEmpty() ? key : label, type, opts, defVal, injectAs, propName));
        }
        return out;
    }

    private static boolean isValidParameter(
            String key, String type, String injectAs, String propName, String defVal, List<String> opts) {
        if (!DashboardRunValidator.SAFE_TOKEN.matcher(key).matches()
                || !DashboardRunValidator.SAFE_TOKEN.matcher(propName).matches()
                || !VALID_PARAM_TYPES.contains(type)
                || !VALID_INJECT_MODES.contains(injectAs)) {
            return false;
        }
        if (!defVal.isEmpty() && !DashboardRunValidator.SAFE_CLI_ARG.matcher(defVal).matches()) {
            return false;
        }
        for (String opt : opts) {
            if (!DashboardRunValidator.SAFE_CLI_ARG.matcher(opt).matches()) {
                return false;
            }
        }
        return true;
    }

    private static List<Pattern> parsePatterns(
            @Nullable Object raw, List<String> patternStrings, boolean strict, List<String> warnings) {
        List<String> list = DashboardJson.asStringList(raw);
        List<Pattern> out = new ArrayList<>();
        for (String pat : list) {
            if (out.size() >= 20 || pat.length() > 160) {
                continue;
            }
            try {
                out.add(Pattern.compile(pat));
                patternStrings.add(pat);
            } catch (PatternSyntaxException e) {
                if (strict) {
                    throw new IllegalArgumentException("Invalid classification pattern: " + pat, e);
                }
                warnings.add("Skipped invalid classification pattern: " + pat);
            }
        }
        return out;
    }

    private static List<HookConfig> parseHooks(
            @Nullable Object raw, boolean strict, List<String> warnings) {
        Object items = raw instanceof Map<?, ?> map ? map.get("preflight") : raw;
        if (!(items instanceof List<?> list)) {
            return List.of();
        }
        List<HookConfig> out = new ArrayList<>();
        for (Object item : list) {
            HookConfig hook = parseHookEntry(item, strict, warnings);
            if (hook != null) {
                out.add(hook);
            }
        }
        return out;
    }

    private static @Nullable HookConfig parseHookEntry(
            @Nullable Object item, boolean strict, List<String> warnings) {
        if (!(item instanceof Map<?, ?> m)) {
            return null;
        }
        Map<String, Object> row = DashboardJson.asObjectMap(m);
        String id = DashboardJson.str(row, "id", "").trim();
        String type = DashboardJson.str(row, "type", "").trim().toLowerCase(Locale.ROOT);
        String url = readOptionalTrimmed(row, "url");
        List<String> cmd = readHookCommand(row);
        int timeout = Math.max(1, Math.min(60, DashboardJson.intVal(row.get("timeoutSeconds"), 5)));
        String severity = DashboardJson.str(row, "severity", "warn").trim().toLowerCase(Locale.ROOT);
        if (!isValidHookEntry(id, type, cmd, strict, warnings)) {
            return null;
        }
        Map<String, String> opts = new java.util.LinkedHashMap<>();
        for (String optKey : List.of("method", "urlProperty", "targetJsonFile",
                "activeField", "tokenField", "headersFromSecrets", "bodyTemplate")) {
            String v = readOptionalTrimmed(row, optKey);
            if (v != null && !v.isEmpty()) {
                opts.put(optKey, v);
            }
        }
        return new HookConfig(id, type, url, cmd, timeout, severity, opts);
    }

    private static @Nullable String readOptionalTrimmed(Map<String, Object> row, String key) {
        Object val = row.get(key);
        return val == null ? null : String.valueOf(val).trim();
    }

    private static List<String> readHookCommand(Map<String, Object> row) {
        Object rawCmd = row.containsKey("command") ? row.get("command") : row.get("argv");
        return DashboardJson.asStringList(rawCmd);
    }

    private static boolean isValidHookEntry(
            String id, String type, List<String> cmd, boolean strict, List<String> warnings) {
        if (!DashboardRunValidator.SAFE_TOKEN.matcher(id).matches() || type.isEmpty()) {
            recordHookError(strict, warnings, "Invalid hook entry: " + id, "Skipped invalid hook entry: " + id);
            return false;
        }
        if ("command".equals(type) && (cmd.isEmpty() || !DashboardRunValidator.areCliArgsSafe(cmd))) {
            recordHookError(strict, warnings, "Unsafe command hook argv: " + id, "Skipped unsafe command hook: " + id);
            return false;
        }
        return true;
    }

    private static void recordHookError(
            boolean strict, List<String> warnings, String strictMessage, String warningMessage) {
        if (strict) {
            throw new IllegalArgumentException(strictMessage);
        }
        warnings.add(warningMessage);
    }

    private static boolean isSafeRelativePath(Path repoRoot, String relPath) {
        if (relPath.isBlank() || relPath.contains("..") || relPath.contains("\\") || relPath.indexOf('\0') >= 0) {
            return false;
        }
        Path p = Path.of(relPath);
        if (p.isAbsolute()) {
            return false;
        }
        Path resolved = repoRoot.resolve(p).normalize();
        return resolved.startsWith(repoRoot);
    }
}
