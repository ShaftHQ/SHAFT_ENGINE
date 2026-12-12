package com.shaft.heal;

import com.shaft.driver.SHAFT;

import java.nio.file.Path;
import java.time.Duration;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Immutable current-thread SHAFT Heal configuration snapshot.
 *
 * @param minimumConfidence minimum accepted score
 * @param ambiguityMargin required top-candidate separation
 * @param evidenceCategories enabled deterministic evidence categories
 * @param testIdAttributes configured test ID attributes
 * @param historyEnabled whether local history is enabled
 * @param historyPath local history path
 * @param historyMaxEntries maximum history records
 * @param historyRetention history retention
 * @param visualEnabled whether optional visual evidence is enabled
 * @param aiEnabled whether optional provider reranking is enabled
 * @param aiTrigger when optional provider reranking may run
 * @param sourcePatchEnabled whether reviewed source-patch proposals are permitted
 * @param ladderBudget hard total budget across the whole re-suggestion ladder, not per attempt
 *                     (issue #4027); {@link Duration#ZERO} preserves today's one-shot behavior
 */
public record HealingConfiguration(
        double minimumConfidence,
        double ambiguityMargin,
        Set<String> evidenceCategories,
        List<String> testIdAttributes,
        boolean historyEnabled,
        Path historyPath,
        int historyMaxEntries,
        Duration historyRetention,
        boolean visualEnabled,
        boolean aiEnabled,
        AiTrigger aiTrigger,
        boolean sourcePatchEnabled,
        Duration ladderBudget) {
    /**
     * Optional provider reranking trigger.
     */
    public enum AiTrigger {
        NEVER,
        AMBIGUOUS,
        BELOW_THRESHOLD,
        ALWAYS
    }

    /**
     * Backward-compatible constructor without the re-suggestion ladder (one-shot, matching
     * today's behavior).
     */
    public HealingConfiguration(
            double minimumConfidence,
            double ambiguityMargin,
            Set<String> evidenceCategories,
            List<String> testIdAttributes,
            boolean historyEnabled,
            Path historyPath,
            int historyMaxEntries,
            Duration historyRetention,
            boolean visualEnabled,
            boolean aiEnabled,
            AiTrigger aiTrigger,
            boolean sourcePatchEnabled) {
        this(minimumConfidence, ambiguityMargin, evidenceCategories, testIdAttributes,
                historyEnabled, historyPath, historyMaxEntries, historyRetention,
                visualEnabled, aiEnabled, aiTrigger, sourcePatchEnabled, Duration.ZERO);
    }

    /**
     * Backward-compatible constructor with the default AI trigger and no re-suggestion ladder.
     */
    public HealingConfiguration(
            double minimumConfidence,
            double ambiguityMargin,
            Set<String> evidenceCategories,
            List<String> testIdAttributes,
            boolean historyEnabled,
            Path historyPath,
            int historyMaxEntries,
            Duration historyRetention,
            boolean visualEnabled,
            boolean aiEnabled,
            boolean sourcePatchEnabled) {
        this(minimumConfidence, ambiguityMargin, evidenceCategories, testIdAttributes,
                historyEnabled, historyPath, historyMaxEntries, historyRetention,
                visualEnabled, aiEnabled, AiTrigger.AMBIGUOUS, sourcePatchEnabled);
    }

    /**
     * Reads the effective current-thread configuration.
     *
     * @return configuration snapshot
     */
    public static HealingConfiguration current() {
        var properties = SHAFT.Properties.healing;
        double minimumConfidence = properties.minimumTrustPercentage() >= 0
                ? properties.minimumTrustPercentage() / 100.0
                : properties.minimumConfidence();
        return new HealingConfiguration(
                bounded(minimumConfidence, 0.75),
                bounded(properties.ambiguityMargin(), 0.10),
                split(properties.evidenceCategories()).stream()
                        .map(value -> value.toLowerCase(Locale.ROOT))
                        .collect(Collectors.toUnmodifiableSet()),
                split(properties.testIdAttributes()),
                properties.historyEnabled(),
                Path.of(properties.historyPath()).toAbsolutePath().normalize(),
                Math.max(1, properties.historyMaxEntries()),
                Duration.ofDays(Math.max(1, properties.historyRetentionDays())),
                properties.visualEnabled(),
                properties.aiEnabled(),
                aiTrigger(properties.aiTrigger()),
                properties.sourcePatchEnabled(),
                Duration.ofSeconds(Math.max(0, properties.ladderBudgetSeconds())));
    }

    /**
     * Creates a normalized configuration.
     */
    public HealingConfiguration {
        evidenceCategories = evidenceCategories == null ? Set.of() : Set.copyOf(evidenceCategories);
        testIdAttributes = testIdAttributes == null ? List.of() : List.copyOf(testIdAttributes);
        historyPath = historyPath == null ? Path.of("target/shaft-heal/history.json") : historyPath;
        historyRetention = historyRetention == null ? Duration.ofDays(30) : historyRetention;
        aiTrigger = aiTrigger == null ? AiTrigger.AMBIGUOUS : aiTrigger;
        ladderBudget = ladderBudget == null || ladderBudget.isNegative() ? Duration.ZERO : ladderBudget;
    }

    /**
     * Resolves the durable {@code .shaft/state/heal/history.json} mirror path when
     * {@link #historyPath()} resides inside a workspace {@code target/} directory.
     *
     * @return durable history path outside {@code target/}, or empty when custom non-target path is used
     */
    public Optional<Path> durableHistoryPath() {
        return inferTargetWorkspace(historyPath)
                .map(ws -> ws.resolve(".shaft").resolve("state").resolve("heal").resolve("history.json"));
    }

    /**
     * Resolves the durable {@code .shaft/state/heal/reports} mirror directory when
     * {@link #historyPath()} resides inside a workspace {@code target/} directory.
     *
     * @return durable reports directory outside {@code target/}, or empty when custom non-target path is used
     */
    public Optional<Path> durableReportsDirectory() {
        return inferTargetWorkspace(historyPath)
                .map(ws -> ws.resolve(".shaft").resolve("state").resolve("heal").resolve("reports"));
    }

    private static Optional<Path> inferTargetWorkspace(Path artifactPath) {
        if (artifactPath == null) {
            return Optional.empty();
        }
        Path current = artifactPath.toAbsolutePath().normalize();
        while (current != null) {
            Path fileName = current.getFileName();
            if (fileName != null && "target".equals(fileName.toString())) {
                return Optional.ofNullable(current.getParent());
            }
            current = current.getParent();
        }
        return Optional.empty();
    }

    private static List<String> split(String value) {
        if (value == null || value.isBlank()) {
            return List.of();
        }
        return Arrays.stream(value.split(","))
                .map(String::trim)
                .filter(item -> !item.isEmpty())
                .toList();
    }

    private static double bounded(double value, double fallback) {
        return value >= 0 && value <= 1 ? value : fallback;
    }

    private static AiTrigger aiTrigger(String value) {
        String normalized = value == null ? "" : value.trim().replace('-', '_').toUpperCase(Locale.ROOT);
        try {
            return normalized.isBlank() ? AiTrigger.AMBIGUOUS : AiTrigger.valueOf(normalized);
        } catch (IllegalArgumentException ignored) {
            return AiTrigger.AMBIGUOUS;
        }
    }
}
