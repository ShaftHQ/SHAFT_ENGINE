package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * Dynamically scans any SHAFT, Maven, Gradle, TestNG, JUnit 5, or Cucumber repository
 * via {@link TestCatalogAdapter} plugins and optional {@code shaft-dashboard.yaml}.
 */
public final class SuiteCatalog {

    private final Path repoRoot;
    private final List<TestCatalogAdapter> adapters;

    /** Creates a catalog scanner with built-in TestNG, JUnit 5, Cucumber, and group-constant adapters. */
    public SuiteCatalog(Path repoRoot) {
        this(repoRoot, List.of(
                new TestNgCatalogAdapter(),
                new JUnit5CatalogAdapter(),
                new CucumberCatalogAdapter(),
                new GroupConstantCatalogAdapter()));
    }

    /** Creates a catalog scanner with explicit adapters. */
    public SuiteCatalog(Path repoRoot, List<TestCatalogAdapter> adapters) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.adapters = List.copyOf(adapters);
    }

    /** Scans the repository on disk and builds the dynamic catalog payload. */
    public Map<String, Object> buildCatalog() {
        ShaftDashboardConfig config = YamlConfigLoader.loadOrDefault(repoRoot);
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);

        List<Map<String, Object>> suites = new ArrayList<>();
        List<Map<String, Object>> classes = new ArrayList<>();
        List<Map<String, Object>> features = new ArrayList<>();
        Set<String> allGroups = new LinkedHashSet<>();

        for (TestCatalogAdapter adapter : adapters) {
            TestCatalogAdapter.CatalogContribution part = adapter.discover(repoRoot, config);
            suites.addAll(part.suites());
            classes.addAll(part.classes());
            features.addAll(part.features());
            allGroups.addAll(part.groups());
        }

        Map<String, Object> props = scanPropertiesProfiles();
        int totalMethods = classes.stream()
                .mapToInt(c -> c.get("methods") instanceof List<?> m ? m.size() : 0)
                .sum();
        List<Map<String, Object>> scopes = buildDynamicScopes(
                suites, classes, features, allGroups, totalMethods, config);

        Map<String, Object> catalog = new LinkedHashMap<>();
        catalog.put("repoRoot", repoRoot.toString());
        catalog.put("buildTool", buildTool);
        catalog.put("hasMavenWrapper", Files.isRegularFile(repoRoot.resolve("mvnw"))
                || Files.isRegularFile(repoRoot.resolve("mvnw.cmd")));
        catalog.put("hasGradleWrapper", Files.isRegularFile(repoRoot.resolve("gradlew"))
                || Files.isRegularFile(repoRoot.resolve("gradlew.bat")));
        catalog.put("scopes", scopes);
        catalog.put("suites", suites);
        catalog.put("classes", classes);
        catalog.put("features", features);
        catalog.put("groups", new ArrayList<>(allGroups));
        List<String> profiles = DashboardJson.asStringList(props.get("profiles"));
        catalog.put("profiles", profiles);
        catalog.put("propertyFiles", props.get("propertyFiles"));
        catalog.put("totalSuites", suites.size());
        catalog.put("totalTestClasses", classes.size());
        catalog.put("totalTestMethods", totalMethods);
        catalog.put("totalFeatures", features.size());
        catalog.put("totalGroups", allGroups.size());
        catalog.put("totalProfiles", profiles.size());
        catalog.put("taxonomy", config.toPublicConfigMap().get("taxonomy"));
        return catalog;
    }

    private static List<Map<String, Object>> buildDynamicScopes(
            List<Map<String, Object>> suites,
            List<Map<String, Object>> classes,
            List<Map<String, Object>> features,
            Set<String> groups,
            int totalMethods,
            ShaftDashboardConfig config) {
        List<Map<String, Object>> scopes = new ArrayList<>();
        if (!suites.isEmpty()) {
            scopes.add(scopeItem("suite",
                    "TestNG Suite XML (" + suites.size() + " suites)",
                    "Suite XML",
                    "Execute any TestNG XML suite under src/test/resources/.",
                    suites.size(), true, "suites"));
        }
        if (!features.isEmpty()) {
            scopes.add(scopeItem("feature",
                    "Cucumber Feature / @Tag (" + features.size() + " features)",
                    "Cucumber Feature",
                    "Execute Cucumber .feature files or filter by @tag expression.",
                    features.size(), true, "features"));
        }
        scopes.add(scopeItem("all",
                "All Project Tests (" + totalMethods + " tests across " + classes.size() + " classes)",
                "All Tests",
                "Run the full discovered project test suite.",
                totalMethods, false, "none"));
        scopes.add(scopeItem("class",
                "Single Test Class / Method (" + classes.size() + " classes)",
                "Class / Method",
                "Target an individual *Test* class or test method.",
                classes.size(), true, "classes"));
        if (!groups.isEmpty()) {
            scopes.add(scopeItem("group",
                    "Test Group / Tag (" + groups.size() + " groups)",
                    "Group / Tag",
                    "Filter tests by TestNG group, JUnit @Tag, or Cucumber @tag.",
                    groups.size(), true, "groups"));
        }
        addCustomTaxonomyScopes(scopes, suites, features, groups, config);
        scopes.add(scopeItem("failed",
                "Re-Run Failed Tests",
                "Failed Only",
                "Re-run failed tests from target/surefire-reports/testng-failed.xml or allure-results/.",
                0, false, "none"));
        return scopes;
    }

    private static void addCustomTaxonomyScopes(
            List<Map<String, Object>> scopes,
            List<Map<String, Object>> suites,
            List<Map<String, Object>> features,
            Set<String> groups,
            ShaftDashboardConfig config) {
        for (ShaftDashboardConfig.TaxonomyEntry tax : config.taxonomy()) {
            if ("suite-dir".equals(tax.source())) {
                long matching = suites.stream()
                        .filter(s -> String.valueOf(s.getOrDefault("suitePath", "")).startsWith(tax.path()))
                        .count();
                scopes.add(scopeItem("suite", tax.label() + " (" + matching + ")",
                        tax.label(), "Custom suite taxonomy: " + tax.path(), (int) matching, true, "suites"));
            } else if ("feature-dir".equals(tax.source())) {
                long matching = features.stream()
                        .filter(f -> String.valueOf(f.getOrDefault("featurePath", "")).startsWith(tax.path()))
                        .count();
                scopes.add(scopeItem("feature", tax.label() + " (" + matching + ")",
                        tax.label(), "Custom feature taxonomy: " + tax.path(), (int) matching, true, "features"));
            } else if ("tag-prefix".equals(tax.source()) && !tax.path().isBlank()) {
                long matching = groups.stream().filter(g -> g.startsWith(tax.path())).count();
                scopes.add(scopeItem("group", tax.label() + " (" + matching + ")",
                        tax.label(), "Tag prefix: " + tax.path(), (int) matching, true, "groups"));
            }
        }
    }

    private static Map<String, Object> scopeItem(
            String id, String label, String shortLabel, String description,
            int count, boolean requiresPicker, String pickerType) {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("id", id);
        m.put("label", label);
        m.put("shortLabel", shortLabel);
        m.put("description", description);
        m.put("count", count);
        m.put("requiresPicker", requiresPicker);
        m.put("pickerType", pickerType);
        return m;
    }

    private Map<String, Object> scanPropertiesProfiles() {
        Set<String> profiles = new LinkedHashSet<>();
        List<String> files = new ArrayList<>();
        for (String rel : List.of("src/main/resources/properties", "src/test/resources/properties")) {
            Path dir = repoRoot.resolve(rel);
            if (!Files.isDirectory(dir)) {
                continue;
            }
            collectPropertiesDir(dir, profiles, files);
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("profiles", new ArrayList<>(profiles));
        out.put("propertyFiles", files);
        return out;
    }

    private void collectPropertiesDir(Path dir, Set<String> profiles, List<String> files) {
        try (Stream<Path> s = Files.list(dir)) {
            for (Path entry : s.sorted().toList()) {
                if (Files.isSymbolicLink(entry)) {
                    continue;
                }
                String name = DashboardJson.fileNameOf(entry);
                if (Files.isDirectory(entry) && !"default".equals(name)) {
                    profiles.add(name);
                } else if (Files.isRegularFile(entry) && name.endsWith(".properties")) {
                    files.add(repoRoot.relativize(entry).toString().replace('\\', '/'));
                }
            }
        } catch (IOException ignored) {
            // Unreadable properties directory skipped.
        }
    }
}
