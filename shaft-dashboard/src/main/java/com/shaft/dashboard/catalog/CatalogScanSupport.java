package com.shaft.dashboard.catalog;

import com.shaft.dashboard.internal.DashboardJson;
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
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Shared file-scanning and Java test annotation parsing utilities for catalog adapters.
 */
final class CatalogScanSupport {

    private static final Pattern TEST_ANNOTATION =
            Pattern.compile("@(?:Test|ParameterizedTest|RepeatedTest)\\s*(?:\\((?:[^()]|\\([^()]*\\))*\\))?",
                    Pattern.DOTALL);
    private static final Pattern METHOD_DECL =
            Pattern.compile("(?:public|protected)?\\s*void\\s+(\\w+)\\s*\\(");
    private static final Pattern GROUPS_ATTR = Pattern.compile("groups\\s*=\\s*\\{?([^})]+)\\}?");
    private static final Pattern QUOTED_TOKEN = Pattern.compile("\"([^\"]+)\"");
    private static final Pattern CONST_TOKEN = Pattern.compile("[A-Za-z_][A-Za-z0-9_.]*");
    private static final Pattern TAG_ANNOTATION = Pattern.compile("@Tag\\s*\\(\\s*([^)]+)\\s*\\)");

    private CatalogScanSupport() {
        throw new IllegalStateException("Utility class");
    }

    static List<Path> findFiles(Path root, int maxDepth, Predicate<Path> filter) {
        if (!Files.isDirectory(root)) {
            return List.of();
        }
        try (Stream<Path> walk = Files.walk(root, maxDepth)) {
            return walk.filter(p -> !Files.isSymbolicLink(p) && Files.isRegularFile(p))
                    .filter(filter)
                    .sorted(Comparator.comparing(Path::toString))
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    static boolean isTestSourceFile(Path p) {
        String name = DashboardJson.fileNameOf(p);
        return name.endsWith(".java") && (name.contains("Test") || name.endsWith("IT.java"));
    }

    static String readQuiet(Path p) {
        if (!Files.isRegularFile(p) || Files.isSymbolicLink(p)) {
            return "";
        }
        try {
            return Files.readString(p, StandardCharsets.UTF_8);
        } catch (IOException e) {
            return "";
        }
    }

    static @Nullable Map<String, Object> parseJavaTestClass(
            Path javaRoot, Path file, String expectedFramework, Set<String> allGroups) {
        return parseJavaTestClass(javaRoot, file, expectedFramework, allGroups, Map.of());
    }

    static @Nullable Map<String, Object> parseJavaTestClass(
            Path javaRoot,
            Path file,
            String expectedFramework,
            Set<String> allGroups,
            Map<String, String> constantMap) {
        String src = readQuiet(file);
        if (src.isEmpty()) {
            return null;
        }
        String detected = detectFramework(src);
        if (!expectedFramework.equals(detected)) {
            return null;
        }
        String rel = javaRoot.relativize(file).toString().replace('\\', '/');
        String fqcn = rel.substring(0, rel.length() - ".java".length()).replace('/', '.');
        String simple = DashboardJson.fileNameOf(file).replace(".java", "");
        String pkg = fqcn.contains(".") ? fqcn.substring(0, fqcn.lastIndexOf('.')) : "";

        List<Map<String, Object>> methods = extractMethods(src, allGroups, constantMap);
        if (methods.isEmpty()) {
            return null;
        }
        Map<String, Object> cls = new LinkedHashMap<>();
        cls.put("className", fqcn);
        cls.put("simpleName", simple);
        cls.put("packageName", pkg);
        cls.put("framework", detected);
        cls.put("methods", methods);
        return cls;
    }

    static String detectFramework(String src) {
        if (src.contains("org.testng")) {
            return "testng";
        }
        if (src.contains("org.junit")) {
            return "junit5";
        }
        return "unknown";
    }

    private static List<Map<String, Object>> extractMethods(
            String src, Set<String> allGroups, Map<String, String> constantMap) {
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
            Set<String> groups = extractMethodGroups(cur.text, src, cur.start, constantMap);
            allGroups.addAll(groups);
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("name", mm.group(1));
            row.put("groups", new ArrayList<>(groups));
            methods.add(row);
        }
        return methods;
    }

    private static Set<String> extractMethodGroups(
            String annotationText, String src, int annStart, Map<String, String> constantMap) {
        Set<String> groups = new LinkedHashSet<>();
        Matcher gm = GROUPS_ATTR.matcher(annotationText);
        if (gm.find()) {
            resolveGroupTokens(gm.group(1), constantMap, groups);
        }
        int windowStart = Math.max(0, annStart - 220);
        String nearby = src.substring(windowStart, Math.min(src.length(), annStart + annotationText.length() + 120));
        Matcher tagM = TAG_ANNOTATION.matcher(nearby);
        while (tagM.find()) {
            resolveGroupTokens(tagM.group(1), constantMap, groups);
        }
        return groups;
    }

    private static void resolveGroupTokens(
            String rawExpr, Map<String, String> constantMap, Set<String> groups) {
        Matcher qm = QUOTED_TOKEN.matcher(rawExpr);
        while (qm.find()) {
            groups.add(qm.group(1));
        }
        if (constantMap.isEmpty()) {
            return;
        }
        String withoutQuoted = QUOTED_TOKEN.matcher(rawExpr).replaceAll(" ");
        Matcher cm = CONST_TOKEN.matcher(withoutQuoted);
        while (cm.find()) {
            String rawTok = cm.group();
            int dot = rawTok.lastIndexOf('.');
            String bare = dot >= 0 ? rawTok.substring(dot + 1) : rawTok;
            if (!bare.isEmpty() && Character.isUpperCase(bare.charAt(0))) {
                String resolved = constantMap.getOrDefault(rawTok, constantMap.get(bare));
                if (resolved != null && !resolved.isBlank()) {
                    groups.add(resolved);
                }
            }
        }
    }

    static String extractFirst(Pattern p, String text, String fallback) {
        Matcher m = p.matcher(text);
        return m.find() ? m.group(1) : fallback;
    }

    static Set<String> extractAll(Pattern p, String text) {
        Set<String> set = new LinkedHashSet<>();
        Matcher m = p.matcher(text);
        while (m.find()) {
            set.add(m.group(1));
        }
        return set;
    }

    private record MatcherMatch(int start, int end, String text) {}
}
