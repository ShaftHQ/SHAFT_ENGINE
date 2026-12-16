package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.internal.DashboardJson;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Discovers Cucumber {@code .feature} files, scenario names, and {@code @tag} annotations
 * under {@code src/test/resources/} and configured {@code feature-dir} taxonomy directories.
 */
final class CucumberCatalogAdapter implements TestCatalogAdapter {

    private static final Pattern CUCUMBER_TAG = Pattern.compile("(?<![A-Za-z0-9_])(@[A-Za-z0-9_.-]+)");
    private static final Pattern FEATURE_TITLE = Pattern.compile("^\\s*Feature:\\s*(.+)$", Pattern.MULTILINE);
    private static final Pattern SCENARIO_TITLE =
            Pattern.compile("^\\s*Scenario(?:\\s+Outline)?:\\s*(.+)$", Pattern.MULTILINE);

    @Override
    public String id() {
        return "cucumber";
    }

    @Override
    public CatalogContribution discover(Path repoRoot, ShaftDashboardConfig config) {
        Set<Path> roots = new LinkedHashSet<>();
        Path defaultRes = repoRoot.resolve("src/test/resources");
        if (Files.isDirectory(defaultRes)) {
            roots.add(defaultRes);
        }
        for (ShaftDashboardConfig.TaxonomyEntry tax : config.taxonomy()) {
            if ("feature-dir".equals(tax.source()) && !tax.path().isBlank()) {
                Path p = repoRoot.resolve(tax.path()).normalize();
                if (p.startsWith(repoRoot) && Files.isDirectory(p)) {
                    roots.add(p);
                }
            }
        }

        List<Map<String, Object>> features = new ArrayList<>();
        Set<String> allTags = new LinkedHashSet<>();
        Set<String> seenPaths = new LinkedHashSet<>();
        for (Path root : roots) {
            for (Path f : CatalogScanSupport.findFiles(
                    root, 8, p -> DashboardJson.fileNameOf(p).endsWith(".feature"))) {
                String relPath = repoRoot.relativize(f).toString().replace('\\', '/');
                if (!seenPaths.add(relPath)) {
                    continue;
                }
                Map<String, Object> entry = parseFeatureFile(f, relPath, allTags);
                if (entry != null) {
                    features.add(entry);
                }
            }
        }
        return new CatalogContribution(List.of(), List.of(), features, allTags);
    }

    private static Map<String, Object> parseFeatureFile(Path file, String relPath, Set<String> allTags) {
        String content = CatalogScanSupport.readQuiet(file);
        String title = CatalogScanSupport.extractFirst(FEATURE_TITLE, content, DashboardJson.fileNameOf(file)).trim();
        List<String> scenarios = new ArrayList<>();
        Matcher sm = SCENARIO_TITLE.matcher(content);
        while (sm.find()) {
            scenarios.add(sm.group(1).trim());
        }
        Set<String> tags = new LinkedHashSet<>();
        Matcher tm = CUCUMBER_TAG.matcher(content);
        while (tm.find()) {
            String tag = tm.group(1);
            tags.add(tag);
            allTags.add(tag);
        }

        Map<String, Object> row = new LinkedHashMap<>();
        row.put("name", title);
        row.put("featurePath", relPath);
        row.put("scenarios", scenarios);
        row.put("scenarioCount", scenarios.size());
        row.put("tags", new ArrayList<>(tags));
        return row;
    }
}
