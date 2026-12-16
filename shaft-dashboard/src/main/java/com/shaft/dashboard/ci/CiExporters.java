package com.shaft.dashboard.ci;

import com.shaft.dashboard.ci.CiExporter.ExportRequest;
import com.shaft.dashboard.ci.CiExporter.ExportResult;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Registry and secret-hygiene verifier for built-in {@link CiExporter} providers.
 */
public final class CiExporters {

    private static final Map<String, CiExporter> PROVIDERS = buildProviders();

    private CiExporters() {
        throw new IllegalStateException("Utility class");
    }

    private static Map<String, CiExporter> buildProviders() {
        Map<String, CiExporter> map = new LinkedHashMap<>();
        register(map, new GitHubActionsExporter());
        register(map, new AzureDevOpsExporter());
        register(map, new GitLabCiExporter());
        register(map, new JenkinsfileExporter());
        register(map, new OsScheduleExporter());
        return Map.copyOf(map);
    }

    private static void register(Map<String, CiExporter> map, CiExporter exporter) {
        map.put(exporter.id().toLowerCase(Locale.ROOT), exporter);
    }

    /**
     * Lists metadata for all registered CI exporters.
     *
     * @return immutable list of provider descriptor maps
     */
    public static List<Map<String, String>> listProviders() {
        return PROVIDERS.values().stream()
                .map(p -> Map.of("id", p.id(), "displayName", p.displayName()))
                .toList();
    }

    /**
     * Resolves a registered {@link CiExporter} by identifier.
     *
     * @param rawProvider provider id ({@code github}, {@code azure}, {@code gitlab}, {@code jenkins}, {@code os})
     * @return matching exporter
     */
    public static CiExporter requireProvider(@Nullable String rawProvider) {
        String key = rawProvider == null ? "" : rawProvider.trim().toLowerCase(Locale.ROOT);
        CiExporter exporter = PROVIDERS.get(key);
        if (exporter == null) {
            throw new IllegalArgumentException(
                    "Unsupported CI provider '" + key + "' (expected github, azure, gitlab, jenkins, or os)");
        }
        return exporter;
    }

    /**
     * Exports a pipeline workflow using {@code provider} and asserts that zero literal secret values
     * from {@code secretsStore} appear in the generated output.
     *
     * @param provider     provider id
     * @param request      pipeline export request
     * @param secretsStore optional secrets store for literal-secret leak prevention
     * @return generated export response map
     */
    public static Map<String, Object> exportAndVerify(
            @Nullable String provider, ExportRequest request, @Nullable SecretsStore secretsStore) {
        CiExporter exporter = requireProvider(provider);
        ExportResult result = exporter.export(request);
        String content = result.content();
        if (secretsStore != null && secretsStore.containsAnySecretValue(content)) {
            content = secretsStore.redact(content);
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("provider", result.providerId());
        out.put("displayName", exporter.displayName());
        out.put("pipelineId", request.pipelineId());
        out.put("fileName", result.fileName());
        out.put("content", content);
        out.put("syntaxNotes", result.syntaxNotes());
        out.put("zeroLiteralSecrets", secretsStore == null || !secretsStore.containsAnySecretValue(content));
        if (!result.metadata().isEmpty()) {
            out.put("metadata", result.metadata());
        }
        return out;
    }
}
