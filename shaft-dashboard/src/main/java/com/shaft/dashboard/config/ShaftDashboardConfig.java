package com.shaft.dashboard.config;

import com.shaft.dashboard.internal.DashboardRunValidator;
import org.jspecify.annotations.Nullable;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * Immutable configuration loaded from optional {@code shaft-dashboard.yaml} or zero-config defaults.
 */
public final class ShaftDashboardConfig {

    /** Custom taxonomy scope definition. */
    public record TaxonomyEntry(String id, String label, String source, String path) {}

    /** Parameterized execution input schema entry. */
    public record ParameterDef(
            String key,
            String label,
            String type,
            List<String> options,
            String defaultValue,
            String injectAs,
            String propertyName) {

        /** Copies {@code options} defensively. */
        public ParameterDef {
            options = options == null ? List.of() : List.copyOf(options);
        }
    }

    /** Configured preflight hook definition from YAML. */
    public record HookConfig(
            String id,
            String type,
            @Nullable String url,
            List<String> command,
            int timeoutSeconds,
            String severity,
            Map<String, String> options) {

        /** Backward-compatible 6-arg constructor for programmatic callers. */
        public HookConfig(
                String id,
                String type,
                @Nullable String url,
                List<String> command,
                int timeoutSeconds,
                String severity) {
            this(id, type, url, command, timeoutSeconds, severity, Map.of());
        }

        /** Copies {@code command} and {@code options} defensively. */
        public HookConfig {
            command = command == null ? List.of() : List.copyOf(command);
            options = options == null ? Map.of() : Map.copyOf(options);
        }
    }

    record ProjectMeta(
            int version,
            boolean presentOnDisk,
            String projectName,
            String buildTool,
            List<String> frameworks,
            List<String> platforms,
            List<String> siblingRepos) {

        ProjectMeta(
                int version,
                boolean presentOnDisk,
                String projectName,
                String buildTool,
                List<String> frameworks,
                List<String> platforms) {
            this(version, presentOnDisk, projectName, buildTool, frameworks, platforms, List.of());
        }
    }

    record ClassificationMeta(
            List<TaxonomyEntry> taxonomy,
            List<ParameterDef> parameters,
            List<Pattern> customTagPatterns,
            List<String> customTagPatternStrings) {}

    private final int version;
    private final boolean presentOnDisk;
    private final String projectName;
    private final String buildTool;
    private final List<String> frameworks;
    private final List<String> platforms;
    private final List<String> siblingRepos;
    private final BrandPack brand;
    private final List<TaxonomyEntry> taxonomy;
    private final List<ParameterDef> parameters;
    private final List<Pattern> customTagPatterns;
    private final List<String> customTagPatternStrings;
    private final List<HookConfig> hooks;
    private final List<String> configWarnings;

    ShaftDashboardConfig(
            ProjectMeta project,
            BrandPack brand,
            ClassificationMeta classification,
            List<HookConfig> hooks,
            List<String> configWarnings) {
        this.version = project.version();
        this.presentOnDisk = project.presentOnDisk();
        this.projectName = project.projectName();
        this.buildTool = project.buildTool();
        this.frameworks = List.copyOf(project.frameworks());
        this.platforms = List.copyOf(project.platforms());
        this.siblingRepos = List.copyOf(project.siblingRepos());
        this.brand = brand;
        this.taxonomy = List.copyOf(classification.taxonomy());
        this.parameters = List.copyOf(classification.parameters());
        this.customTagPatterns = List.copyOf(classification.customTagPatterns());
        this.customTagPatternStrings = List.copyOf(classification.customTagPatternStrings());
        this.hooks = List.copyOf(hooks);
        this.configWarnings = List.copyOf(configWarnings);
    }

    /** Creates zero-config defaults rooted at {@code repoRoot}. */
    public static ShaftDashboardConfig defaults(Path repoRoot) {
        Path fn = repoRoot.toAbsolutePath().normalize().getFileName();
        String fallbackName = fn != null ? fn.toString() : "SHAFT Project";
        return new ShaftDashboardConfig(
                new ProjectMeta(1, false, fallbackName, "auto", List.of(), List.of()),
                BrandPack.defaults(),
                new ClassificationMeta(List.of(), List.of(), List.of(), List.of()),
                List.of(),
                List.of());
    }

    /** Returns the configuration schema version. */
    public int version() {
        return version;
    }

    /** Returns {@code true} when {@code shaft-dashboard.yaml} was found on disk. */
    public boolean presentOnDisk() {
        return presentOnDisk;
    }

    /** Returns the configured or inferred project display name. */
    public String projectName() {
        return projectName;
    }

    /** Returns the configured build tool ({@code auto}, {@code maven}, or {@code gradle}). */
    public String buildTool() {
        return buildTool;
    }

    /** Returns the configured test frameworks, or empty for auto-detection. */
    public List<String> frameworks() {
        return frameworks;
    }

    /** Returns the configured target platforms, or empty for auto-detection. */
    public List<String> platforms() {
        return platforms;
    }

    /** Returns optional repo-relative or sibling repo paths for branch discovery. */
    public List<String> siblingRepos() {
        return siblingRepos;
    }

    /** Returns the sanitized {@link BrandPack} styling configuration. */
    public BrandPack brand() {
        return brand;
    }

    /** Returns declared custom taxonomy scope entries. */
    public List<TaxonomyEntry> taxonomy() {
        return taxonomy;
    }

    /** Returns declared parameterized execution input definitions. */
    public List<ParameterDef> parameters() {
        return parameters;
    }

    /** Returns compiled custom classification tag patterns. */
    public List<Pattern> customTagPatterns() {
        return customTagPatterns;
    }

    /** Returns raw custom classification tag pattern strings. */
    public List<String> customTagPatternStrings() {
        return customTagPatternStrings;
    }

    /** Returns configured YAML preflight hook definitions. */
    public List<HookConfig> hooks() {
        return hooks;
    }

    /** Returns non-fatal warnings collected while loading configuration. */
    public List<String> configWarnings() {
        return configWarnings;
    }

    /** Validates and builds CLI {@code -Dprop=val} arguments from declared {@code parameters}. */
    public Map<String, String> resolveParameterSystemProperties(@Nullable Map<String, Object> suppliedValues) {
        Map<String, Object> supplied = suppliedValues != null ? suppliedValues : Map.of();
        Map<String, String> out = new LinkedHashMap<>();
        for (ParameterDef def : parameters) {
            if (!"systemProperty".equals(def.injectAs())) {
                continue;
            }
            String val = resolveParamValue(def, supplied);
            if (!val.isEmpty()) {
                out.put(def.propertyName(), val);
            }
        }
        return out;
    }

    /** Validates and builds TestNG suite parameter map from declared {@code parameters}. */
    public Map<String, String> resolveSuiteParameters(@Nullable Map<String, Object> suppliedValues) {
        Map<String, Object> supplied = suppliedValues != null ? suppliedValues : Map.of();
        Map<String, String> out = new LinkedHashMap<>();
        for (ParameterDef def : parameters) {
            if (!"suiteParameter".equals(def.injectAs())) {
                continue;
            }
            String val = resolveParamValue(def, supplied);
            if (!val.isEmpty()) {
                out.put(def.propertyName(), val);
            }
        }
        return out;
    }

    private static String resolveParamValue(ParameterDef def, Map<String, Object> supplied) {
        Object raw = supplied.get(def.key());
        String val = raw == null ? def.defaultValue() : String.valueOf(raw).trim();
        if (val.isEmpty()) {
            return "";
        }
        if ("select".equals(def.type()) && !def.options().isEmpty() && !def.options().contains(val)) {
            throw new IllegalArgumentException(
                    "Invalid value for parameter '" + def.key() + "': " + val);
        }
        if (!DashboardRunValidator.SAFE_CLI_ARG.matcher(val).matches()) {
            throw new IllegalArgumentException(
                    "Rejected unsafe parameter value for '" + def.key() + "'");
        }
        return val;
    }

    /** Returns sanitized non-secret metadata for {@code GET /api/config}. */
    public Map<String, Object> toPublicConfigMap() {
        Map<String, Object> project = new LinkedHashMap<>();
        project.put("name", projectName);
        project.put("buildTool", buildTool);
        project.put("frameworks", frameworks);
        project.put("platforms", platforms);

        List<Map<String, Object>> taxList = taxonomy.stream().map(t -> {
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("id", t.id());
            row.put("label", t.label());
            row.put("source", t.source());
            row.put("path", t.path());
            return row;
        }).toList();

        List<Map<String, Object>> paramList = parameters.stream().map(p -> {
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("key", p.key());
            row.put("label", p.label());
            row.put("type", p.type());
            row.put("options", p.options());
            row.put("default", p.defaultValue());
            row.put("injectAs", p.injectAs());
            row.put("propertyName", p.propertyName());
            return row;
        }).toList();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("version", version);
        out.put("configPresent", presentOnDisk);
        out.put("project", project);
        out.put("brand", brand.toPublicMap());
        out.put("taxonomy", taxList);
        out.put("parameters", paramList);
        out.put("classification", Map.of("customTagPatterns", customTagPatternStrings));
        out.put("warnings", configWarnings);
        return out;
    }
}
