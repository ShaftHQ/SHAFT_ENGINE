package com.shaft.dashboard.ci;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Service Provider Interface (SPI) for exporting saved SHAFT dashboard pipelines
 * into declarative CI/CD workflows or OS-native scheduler definitions.
 */
public interface CiExporter {

    /**
     * Input request describing a saved pipeline, its resolved execution plan, and configured secret key names.
     *
     * @param repoRoot      target repository root
     * @param pipelineId    sanitized pipeline identifier
     * @param pipeline      saved pipeline definition map
     * @param executionPlan resolved {@code TestRunner} preview plan
     * @param daysOfWeek    normalized days of week (e.g. {@code MON}, {@code THU})
     * @param secretKeys    secret key names only (never raw secret values)
     */
    record ExportRequest(
            Path repoRoot,
            String pipelineId,
            Map<String, Object> pipeline,
            Map<String, Object> executionPlan,
            List<String> daysOfWeek,
            Set<String> secretKeys) {

        /** Defensively copies collections to preserve immutability. */
        public ExportRequest {
            pipeline = copyNonNullMap(pipeline);
            executionPlan = copyNonNullMap(executionPlan);
            daysOfWeek = daysOfWeek == null ? List.of() : List.copyOf(daysOfWeek);
            secretKeys = secretKeys == null ? Set.of() : Set.copyOf(new LinkedHashSet<>(secretKeys));
        }

        @Override
        public Map<String, Object> pipeline() {
            return new LinkedHashMap<>(pipeline);
        }

        @Override
        public Map<String, Object> executionPlan() {
            return new LinkedHashMap<>(executionPlan);
        }
    }

    /**
     * Generated workflow or scheduler artifact.
     *
     * @param providerId  provider identifier (e.g. {@code github}, {@code azure}, {@code gitlab}, {@code jenkins}, {@code os})
     * @param fileName    recommended relative workflow filename
     * @param content     generated workflow or script content (zero literal secrets)
     * @param syntaxNotes validation and usage notes
     * @param metadata    optional provider-specific structured metadata
     */
    record ExportResult(
            String providerId,
            String fileName,
            String content,
            List<String> syntaxNotes,
            Map<String, Object> metadata) {

        /** Defensively copies collections to preserve immutability. */
        public ExportResult {
            syntaxNotes = syntaxNotes == null ? List.of() : List.copyOf(syntaxNotes);
            metadata = copyNonNullMap(metadata);
        }

        @Override
        public Map<String, Object> metadata() {
            return new LinkedHashMap<>(metadata);
        }
    }

    private static Map<String, Object> copyNonNullMap(Map<String, Object> raw) {
        if (raw == null || raw.isEmpty()) {
            return Map.of();
        }
        Map<String, Object> clean = new LinkedHashMap<>();
        raw.forEach((k, v) -> {
            if (k != null && v != null) {
                clean.put(k, v);
            }
        });
        return Map.copyOf(clean);
    }

    /**
     * Returns the stable lowercase provider identifier (e.g. {@code github}, {@code azure}).
     *
     * @return provider identifier
     */
    String id();

    /**
     * Returns a human-readable display name for UI rendering.
     *
     * @return display name
     */
    String displayName();

    /**
     * Generates a syntax-valid, secret-safe CI workflow or OS schedule for {@code request}.
     *
     * @param request pipeline export request
     * @return generated workflow artifact
     */
    ExportResult export(ExportRequest request);
}
