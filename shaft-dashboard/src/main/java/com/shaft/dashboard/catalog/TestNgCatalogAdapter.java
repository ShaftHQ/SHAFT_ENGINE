package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Discovers TestNG XML suites under {@code src/test/resources/} (plus configured {@code suite-dir}
 * taxonomy paths) and TestNG test classes under {@code src/test/java/}.
 */
final class TestNgCatalogAdapter implements TestCatalogAdapter {

    private static final Pattern XML_SUITE_NAME = Pattern.compile("<suite[^>]*name=\"([^\"]+)\"");
    private static final Pattern XML_TEST_NAME = Pattern.compile("<test[^>]*name=\"([^\"]+)\"");
    private static final Pattern XML_INCLUDE = Pattern.compile("<include\\s+name=\"([^\"]+)\"");
    private static final Pattern XML_CLASS = Pattern.compile("<class\\s+name=\"([^\"]+)\"");
    private static final Pattern XML_PLAN_COMMENT = Pattern.compile("<!--\\s*Plan:\\s*([^\\n]+?)\\s*-->");
    private static final Pattern XML_CATEGORY_COMMENT = Pattern.compile("<!--\\s*Category:\\s*([^\\n]+?)\\s*-->");
    private static final Pattern XML_PARAM = Pattern.compile(
            "<parameter\\s+name=\"([^\"]+)\"\\s+value=\"([^\"]*)\"");

    @Override
    public String id() {
        return "testng";
    }

    @Override
    public CatalogContribution discover(Path repoRoot, ShaftDashboardConfig config) {
        Set<String> groups = new LinkedHashSet<>();
        List<Map<String, Object>> classes = scanClasses(repoRoot, groups);
        List<Map<String, Object>> suites = scanSuites(repoRoot, config, classes);
        return new CatalogContribution(suites, classes, List.of(), groups);
    }

    private static List<Map<String, Object>> scanClasses(Path repoRoot, Set<String> groups) {
        List<Map<String, Object>> out = new ArrayList<>();
        Map<String, String> constantMap = GroupConstantCatalogAdapter.discoverConstantMap(repoRoot);
        Path javaRoot = repoRoot.resolve("src/test/java");
        for (Path file : CatalogScanSupport.findFiles(javaRoot, 12, CatalogScanSupport::isTestSourceFile)) {
            Map<String, Object> row = CatalogScanSupport.parseJavaTestClass(
                    javaRoot, file, "testng", groups, constantMap);
            if (row != null) {
                out.add(row);
            }
        }
        return out;
    }

    private static List<Map<String, Object>> scanSuites(
            Path repoRoot, ShaftDashboardConfig config, List<Map<String, Object>> classes) {
        Set<Path> roots = new LinkedHashSet<>();
        Path defaultRes = repoRoot.resolve("src/test/resources");
        if (Files.isDirectory(defaultRes)) {
            roots.add(defaultRes);
        }
        for (ShaftDashboardConfig.TaxonomyEntry tax : config.taxonomy()) {
            if ("suite-dir".equals(tax.source()) && !tax.path().isBlank()) {
                Path p = repoRoot.resolve(tax.path()).normalize();
                if (p.startsWith(repoRoot) && Files.isDirectory(p)) {
                    roots.add(p);
                }
            }
        }

        List<Map<String, Object>> out = new ArrayList<>();
        Set<String> seenPaths = new LinkedHashSet<>();
        for (Path root : roots) {
            for (Path xml : CatalogScanSupport.findFiles(root, 6, p -> DashboardJson.fileNameOf(p).endsWith(".xml"))) {
                String relPath = repoRoot.relativize(xml).toString().replace('\\', '/');
                if (!seenPaths.add(relPath)) {
                    continue;
                }
                Map<String, Object> parsed = parseSuiteXml(root, xml, relPath, classes);
                if (parsed != null) {
                    out.add(parsed);
                }
            }
        }
        return out;
    }

    private static @Nullable Map<String, Object> parseSuiteXml(
            Path resRoot, Path xml, String relPath, List<Map<String, Object>> classes) {
        String content = CatalogScanSupport.readQuiet(xml);
        if (!content.contains("<suite")) {
            return null;
        }
        String suiteId = resRoot.relativize(xml).toString().replace('\\', '/');
        if (suiteId.endsWith(".xml")) {
            suiteId = suiteId.substring(0, suiteId.length() - 4);
        }
        String title = CatalogScanSupport.extractFirst(XML_SUITE_NAME, content, suiteId);
        Set<String> tests = CatalogScanSupport.extractAll(XML_TEST_NAME, content);
        Set<String> groups = CatalogScanSupport.extractAll(XML_INCLUDE, content);
        Set<String> referencedClasses = CatalogScanSupport.extractAll(XML_CLASS, content);
        String planNote = CatalogScanSupport.extractFirst(XML_PLAN_COMMENT, content, "").trim();
        String category = CatalogScanSupport.extractFirst(XML_CATEGORY_COMMENT, content, "").trim();
        Map<String, String> suiteParams = extractSuiteParameters(content);

        Map<String, Object> row = new LinkedHashMap<>();
        row.put("id", suiteId);
        row.put("name", title);
        row.put("suitePath", relPath);
        row.put("testNames", new ArrayList<>(tests));
        row.put("groups", new ArrayList<>(groups));
        row.put("classes", new ArrayList<>(referencedClasses));
        if (!planNote.isEmpty()) {
            row.put("plan", planNote);
        }
        if (!category.isEmpty()) {
            row.put("category", category);
        }
        if (!suiteParams.isEmpty()) {
            row.put("parameters", suiteParams);
        }
        row.put("estimatedTests", estimateSuiteTestCount(classes, groups, referencedClasses));
        return row;
    }

    private static Map<String, String> extractSuiteParameters(String content) {
        Map<String, String> params = new LinkedHashMap<>();
        var m = XML_PARAM.matcher(content);
        while (m.find()) {
            params.putIfAbsent(m.group(1), m.group(2));
        }
        return params;
    }

    private static int estimateSuiteTestCount(
            List<Map<String, Object>> classes, Set<String> suiteGroups, Set<String> suiteClasses) {
        int count = 0;
        for (Map<String, Object> cls : classes) {
            String fqcn = String.valueOf(cls.getOrDefault("className", ""));
            List<?> methods = cls.get("methods") instanceof List<?> m ? m : List.of();
            if (suiteClasses.contains(fqcn)) {
                count += methods.size();
                continue;
            }
            for (Object mObj : methods) {
                if (mObj instanceof Map<?, ?> mm
                        && mm.get("groups") instanceof List<?> mg
                        && mg.stream().anyMatch(g -> suiteGroups.contains(String.valueOf(g)))) {
                    count++;
                }
            }
        }
        return count;
    }
}
