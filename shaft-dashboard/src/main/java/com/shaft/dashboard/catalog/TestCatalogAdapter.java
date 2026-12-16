package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Public SPI for discovering test suites, classes, Cucumber features, and groups/tags
 * inside a SHAFT repository.
 */
public interface TestCatalogAdapter {

    /**
     * Discovery output contributed by a single {@link TestCatalogAdapter}.
     *
     * @param suites   discovered TestNG suite descriptors
     * @param classes  discovered Java test class descriptors
     * @param features discovered Cucumber feature descriptors
     * @param groups   discovered group/tag tokens
     */
    record CatalogContribution(
            List<Map<String, Object>> suites,
            List<Map<String, Object>> classes,
            List<Map<String, Object>> features,
            Set<String> groups) {

        /** Creates immutable defensive copies of contribution collections. */
        public CatalogContribution {
            suites = suites == null ? List.of() : List.copyOf(suites);
            classes = classes == null ? List.of() : List.copyOf(classes);
            features = features == null ? List.of() : List.copyOf(features);
            groups = groups == null ? Set.of() : Set.copyOf(groups);
        }

        /** Returns an empty contribution. */
        public static CatalogContribution empty() {
            return new CatalogContribution(List.of(), List.of(), List.of(), Set.of());
        }
    }

    /**
     * Stable adapter identifier (e.g. {@code testng}, {@code junit5}, {@code cucumber}).
     *
     * @return adapter ID
     */
    String id();

    /**
     * Scans {@code repoRoot} and returns discovered test artifacts.
     *
     * @param repoRoot target repository root
     * @param config   loaded dashboard configuration
     * @return discovered contribution
     */
    CatalogContribution discover(Path repoRoot, ShaftDashboardConfig config);
}
