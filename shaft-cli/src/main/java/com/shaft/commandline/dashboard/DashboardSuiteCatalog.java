package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Dynamically scans any SHAFT, Maven, Gradle, TestNG, or JUnit repository for TestNG XML suites
 * under {@code src/test/resources/}, Java test classes under {@code src/test/java/},
 * build wrappers, and SHAFT property profiles.
 */
final class DashboardSuiteCatalog {

    private static final Pattern TEST_ANNOTATION =
            Pattern.compile("@Test\\s*(?:\\((?:[^()]|\\([^()]*\\))*\\))?", Pattern.DOTALL);
    private static final Pattern METHOD_DECL =
            Pattern.compile("(?:public|protected)?\\s*void\\s+(\\w+)\\s*\\(");
    private static final Pattern GROUPS_ATTR = Pattern.compile("groups\\s*=\\s*\\{?([^})]+)\\}?");
    private static final Pattern QUOTED_TOKEN = Pattern.compile("\"([^\"]+)\"");
    private static final Pattern TAG_ANNOTATION = Pattern.compile("@Tag\\s*\\(\\s*\"([^\"]+)\"\\s*\\)");
    private static final Pattern XML_SUITE_NAME = Pattern.compile("<suite[^>]*name=\"([^\"]+)\"");
    private static final Pattern XML_TEST_NAME = Pattern.compile("<test[^>]*name=\"([^\"]+)\"");
    private static final Pattern XML_INCLUDE = Pattern.compile("<include\\s+name=\"([^\"]+)\"");
    private static final Pattern XML_CLASS = Pattern.compile("<class\\s+name=\"([^\"]+)\"");

    private final Path repoRoot;

    /**
     * Creates a catalog scanner rooted at {@code repoRoot}.
     *
     * @param repoRoot target repository directory
     */
    DashboardSuiteCatalog(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /**
     * Scans the repository on disk and builds the dynamic catalog payload for the CLI and UI.
     *
     * @return catalog map containing {@code buildTool}, {@code scopes}, {@code suites},
     * {@code classes}, {@code groups}, {@code profiles}, and summary counts
     */
    Map<String, Object> buildCatalog() {
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);
        Set<String> allGroups = new LinkedHashSet<>();
        List<Map<String, Object>> classes = scanJavaTestClasses(allGroups);
        List<Map<String, Object>> suites = scanTestngSuites(classes);
        Map<String, Object> props = scanPropertiesProfiles();
        int totalMethods = classes.stream()
                .mapToInt(c -> c.get("methods") instanceof List<?> m ? m.size() : 0)
                .sum();
        List<Map<String, Object>> scopes = buildDynamicScopes(suites, classes, allGroups, totalMethods);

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
        catalog.put("groups", new ArrayList<>(allGroups));
        List<String> profiles = DashboardJson.asStringList(props.get("profiles"));
        catalog.put("profiles", profiles);
        catalog.put("propertyFiles", props.get("propertyFiles"));
        catalog.put("totalSuites", suites.size());
        catalog.put("totalTestClasses", classes.size());
        catalog.put("totalTestMethods", totalMethods);
        catalog.put("totalGroups", allGroups.size());
        catalog.put("totalProfiles", profiles.size());
        return catalog;
    }

    private List<Map<String, Object>> buildDynamicScopes(
            List<Map<String, Object>> suites,
            List<Map<String, Object>> classes,
            Set<String> groups,
            int totalMethods) {
        List<Map<String, Object>> scopes = new ArrayList<>();
        if (!suites.isEmpty()) {
            scopes.add(scopeItem("suite",
                    "TestNG Suite XML (" + suites.size() + " suites)",
                    "Suite XML",
                    "Execute any TestNG XML suite under src/test/resources/.",
                    suites.size(), true, "suites"));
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
                    "Filter tests by TestNG group or JUnit @Tag.",
                    groups.size(), true, "groups"));
        }
        scopes.add(scopeItem("failed",
                "Re-Run Failed Tests",
                "Failed Only",
                "Re-run failed tests from target/surefire-reports/testng-failed.xml or allure-results/.",
                0, false, "none"));
        return scopes;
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

    private List<Map<String, Object>> scanTestngSuites(List<Map<String, Object>> classes) {
        List<Map<String, Object>> out = new ArrayList<>();
        Path resRoot = repoRoot.resolve("src/test/resources");
        if (!Files.isDirectory(resRoot)) {
            return out;
        }
        List<Path> xmlFiles = findFiles(resRoot, 6, p -> DashboardJson.fileNameOf(p).endsWith(".xml"));
        for (Path xml : xmlFiles) {
            String content = readQuiet(xml);
            if (!content.contains("<suite")) {
                continue;
            }
            String relPath = repoRoot.relativize(xml).toString().replace('\\', '/');
            String suiteId = resRoot.relativize(xml).toString().replace('\\', '/');
            suiteId = suiteId.substring(0, suiteId.length() - 4);
            String title = extractFirst(XML_SUITE_NAME, content, suiteId);
            Set<String> tests = extractAll(XML_TEST_NAME, content);
            Set<String> groups = extractAll(XML_INCLUDE, content);
            Set<String> referencedClasses = extractAll(XML_CLASS, content);

            Map<String, Object> row = new LinkedHashMap<>();
            row.put("id", suiteId);
            row.put("name", title);
            row.put("suitePath", relPath);
            row.put("testNames", new ArrayList<>(tests));
            row.put("groups", new ArrayList<>(groups));
            row.put("classes", new ArrayList<>(referencedClasses));
            row.put("estimatedTests", estimateSuiteTestCount(classes, groups, referencedClasses));
            out.add(row);
        }
        return out;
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
                if (mObj instanceof Map<?, ?> mm && mm.get("groups") instanceof List<?> mg) {
                    if (mg.stream().anyMatch(g -> suiteGroups.contains(String.valueOf(g)))) {
                        count++;
                    }
                }
            }
        }
        return count;
    }

    private List<Map<String, Object>> scanJavaTestClasses(Set<String> allGroups) {
        List<Map<String, Object>> classes = new ArrayList<>();
        Path javaRoot = repoRoot.resolve("src/test/java");
        if (!Files.isDirectory(javaRoot)) {
            return classes;
        }
        List<Path> files = findFiles(javaRoot, 12, DashboardSuiteCatalog::isTestSourceFile);
        for (Path file : files) {
            Map<String, Object> parsed = parseTestClassFile(javaRoot, file, allGroups);
            if (parsed != null) {
                classes.add(parsed);
            }
        }
        return classes;
    }

    private static @Nullable Map<String, Object> parseTestClassFile(
            Path javaRoot, Path file, Set<String> allGroups) {
        String src = readQuiet(file);
        if (src.isEmpty()) {
            return null;
        }
        String rel = javaRoot.relativize(file).toString().replace('\\', '/');
        String fqcn = rel.substring(0, rel.length() - ".java".length()).replace('/', '.');
        String simple = DashboardJson.fileNameOf(file).replace(".java", "");
        String pkg = fqcn.contains(".") ? fqcn.substring(0, fqcn.lastIndexOf('.')) : "";
        String framework = detectFramework(src);

        List<Map<String, Object>> methods = extractMethods(src, allGroups);
        if (methods.isEmpty()) {
            return null;
        }
        Map<String, Object> cls = new LinkedHashMap<>();
        cls.put("className", fqcn);
        cls.put("simpleName", simple);
        cls.put("packageName", pkg);
        cls.put("framework", framework);
        cls.put("methods", methods);
        return cls;
    }

    private static String detectFramework(String src) {
        if (src.contains("org.testng")) {
            return "testng";
        }
        if (src.contains("org.junit")) {
            return "junit5";
        }
        return "unknown";
    }

    private static List<Map<String, Object>> extractMethods(String src, Set<String> allGroups) {
        List<MatcherMatch> matches = new ArrayList<>();
        Matcher tm = TEST_ANNOTATION.matcher(src);
        while (tm.find()) {
            matches.add(new MatcherMatch(tm.start(), tm.end(), tm.group()));
        }
        List<Map<String, Object>> methods = new ArrayList<>();
        for (int i = 0; i < matches.size(); i++) {
            MatcherMatch cur = matches.get(i);
            int nextStart = (i + 1 < matches.size()) ? matches.get(i + 1).start : src.length();
            int end = Math.min(nextStart, Math.min(src.length(), cur.end + 900));
            String tail = src.substring(cur.end, end);
            Matcher mm = METHOD_DECL.matcher(tail);
            if (!mm.find()) {
                continue;
            }
            Set<String> groups = extractMethodGroups(cur.text, src, cur.start);
            allGroups.addAll(groups);
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", mm.group(1));
            row.put("groups", new ArrayList<>(groups));
            methods.add(row);
        }
        return methods;
    }

    private static Set<String> extractMethodGroups(String annotationText, String src, int annStart) {
        Set<String> groups = new LinkedHashSet<>();
        Matcher gm = GROUPS_ATTR.matcher(annotationText);
        if (gm.find()) {
            Matcher qm = QUOTED_TOKEN.matcher(gm.group(1));
            while (qm.find()) {
                groups.add(qm.group(1));
            }
        }
        int windowStart = Math.max(0, annStart - 220);
        String nearby = src.substring(windowStart, Math.min(src.length(), annStart + annotationText.length() + 120));
        Matcher tagM = TAG_ANNOTATION.matcher(nearby);
        while (tagM.find()) {
            groups.add(tagM.group(1));
        }
        return groups;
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

    private static boolean isTestSourceFile(Path p) {
        String name = DashboardJson.fileNameOf(p);
        return name.endsWith(".java")
                && (name.contains("Test") || name.endsWith("IT.java"));
    }

    private static List<Path> findFiles(Path root, int maxDepth, java.util.function.Predicate<Path> filter) {
        try (Stream<Path> walk = Files.walk(root, maxDepth)) {
            return walk.filter(p -> !Files.isSymbolicLink(p) && Files.isRegularFile(p))
                    .filter(filter)
                    .sorted(Comparator.comparing(Path::toString))
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static String extractFirst(Pattern p, String text, String fallback) {
        Matcher m = p.matcher(text);
        return m.find() ? m.group(1) : fallback;
    }

    private static Set<String> extractAll(Pattern p, String text) {
        Set<String> set = new LinkedHashSet<>();
        Matcher m = p.matcher(text);
        while (m.find()) {
            set.add(m.group(1));
        }
        return set;
    }

    private static String readQuiet(Path p) {
        if (!Files.isRegularFile(p) || Files.isSymbolicLink(p)) {
            return "";
        }
        try {
            return Files.readString(p, StandardCharsets.UTF_8);
        } catch (IOException e) {
            return "";
        }
    }

    private record MatcherMatch(int start, int end, String text) {}
}
