package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Discovers JUnit 5 test classes ({@code @Test}, {@code @ParameterizedTest}, {@code @RepeatedTest})
 * and {@code @Tag} annotations under {@code src/test/java/}.
 */
final class JUnit5CatalogAdapter implements TestCatalogAdapter {

    @Override
    public String id() {
        return "junit5";
    }

    @Override
    public CatalogContribution discover(Path repoRoot, ShaftDashboardConfig config) {
        Set<String> groups = new LinkedHashSet<>();
        List<Map<String, Object>> classes = new ArrayList<>();
        Path javaRoot = repoRoot.resolve("src/test/java");
        for (Path file : CatalogScanSupport.findFiles(javaRoot, 12, CatalogScanSupport::isTestSourceFile)) {
            Map<String, Object> row = CatalogScanSupport.parseJavaTestClass(javaRoot, file, "junit5", groups);
            if (row != null) {
                classes.add(row);
            }
        }
        return new CatalogContribution(List.of(), classes, List.of(), groups);
    }
}
