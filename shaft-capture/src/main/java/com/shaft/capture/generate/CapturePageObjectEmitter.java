package com.shaft.capture.generate;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Materializes a standalone fluent Page Object under {@code src/main/java/<pagesPackage>/<Name>Page.java}
 * from a generated SHAFT Capture {@code @Test} class and wires the test to invoke it (#8338).
 */
public final class CapturePageObjectEmitter {
    private static final Pattern CLASS_DECL = Pattern.compile("\\bpublic\\s+(?:final\\s+)?class\\s+([A-Za-z_$][A-Za-z0-9_$]*)");
    private static final Pattern TEST_METHOD = Pattern.compile(
            "(@Test[^\\{]*?\\bpublic\\s+void\\s+([A-Za-z_$][A-Za-z0-9_$]*)\\s*\\([^)]*\\)\\s*\\{)(.*?)(^    \\})",
            Pattern.DOTALL | Pattern.MULTILINE);
    private static final Pattern LOCATOR_EXPR = Pattern.compile(
            "SHAFT\\.GUI\\.Locator\\.[A-Za-z0-9_$.()\",\\s]+?\\.build\\(\\)|By\\.[a-zA-Z]+\\(\"[^\"]+\"\\)");

    private CapturePageObjectEmitter() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Emits {@code <Name>Page.java} and updates {@code testSourcePath} in place to instantiate and invoke it.
     *
     * @param testSourcePath generated test class path
     * @param outputDirectory project root directory containing {@code src/main/java}
     * @param pagesPackage target Java package for the Page Object (defaults to {@code pages} when blank)
     * @return written Page Object Java file path
     */
    public static Path emit(Path testSourcePath, Path outputDirectory, String pagesPackage) {
        if (testSourcePath == null || !Files.isRegularFile(testSourcePath)) {
            throw new IllegalArgumentException("Generated test source does not exist: " + testSourcePath);
        }
        String resolvedPagesPackage = (pagesPackage == null || pagesPackage.isBlank()) ? "pages" : pagesPackage.trim();
        String original = readTestSource(testSourcePath);
        String testClassName = findSingleGroup(CLASS_DECL, original, "Generated test class declaration not found in " + testSourcePath);
        String pageClassName = derivePageClassName(testClassName);

        Matcher testMatcher = TEST_METHOD.matcher(original);
        if (!testMatcher.find()) {
            throw new IllegalStateException("Generated @Test method not found in " + testSourcePath);
        }
        String flowMethodName = deriveFlowMethodName(testMatcher.group(2));
        Map<String, String> locatorToConstant = new LinkedHashMap<>();
        String bodyWithConstants = extractLocators(testMatcher.group(3), locatorToConstant);
        Set<String> imports = collectImports(original);
        imports.add("com.shaft.driver.SHAFT");
        imports.add("org.openqa.selenium.By");

        String pageSource = renderPageSource(
                resolvedPagesPackage, pageClassName, flowMethodName, bodyWithConstants, imports, locatorToConstant);
        return writeAndRewire(
                testSourcePath, outputDirectory, resolvedPagesPackage, pageClassName, flowMethodName, pageSource, testMatcher);
    }

    private static String readTestSource(Path testSourcePath) {
        try {
            return Files.readString(testSourcePath, StandardCharsets.UTF_8);
        } catch (IOException exception) {
            throw new IllegalStateException("Could not read generated test source: " + testSourcePath, exception);
        }
    }

    private static String findSingleGroup(Pattern pattern, String input, String missingMessage) {
        Matcher matcher = pattern.matcher(input);
        if (!matcher.find()) {
            throw new IllegalStateException(missingMessage);
        }
        return matcher.group(1);
    }

    private static String renderPageSource(
            String pagesPackage,
            String pageClassName,
            String flowMethodName,
            String bodyWithConstants,
            Set<String> imports,
            Map<String, String> locatorToConstant) {
        StringBuilder pageSource = new StringBuilder();
        pageSource.append("package ").append(pagesPackage).append(";\n\n");
        imports.stream().filter(imp -> !imp.endsWith("Page"))
                .forEach(imp -> pageSource.append("import ").append(imp).append(";\n"));
        pageSource.append("\n/** Generated SHAFT Page Object from captured session (#8338). */\n");
        pageSource.append("public final class ").append(pageClassName).append(" {\n");
        locatorToConstant.forEach((expr, name) ->
                pageSource.append("    public static final By ").append(name).append(" = ").append(expr).append(";\n"));
        if (!locatorToConstant.isEmpty()) {
            pageSource.append('\n');
        }
        pageSource.append("    private final SHAFT.GUI.WebDriver driver;\n\n");
        pageSource.append("    public ").append(pageClassName).append("(SHAFT.GUI.WebDriver driver) {\n");
        pageSource.append("        this.driver = driver;\n    }\n\n");
        pageSource.append("    public ").append(pageClassName).append(' ').append(flowMethodName).append("() {\n");
        pageSource.append(bodyWithConstants.stripTrailing()).append('\n');
        pageSource.append("        return this;\n    }\n}\n");
        return pageSource.toString();
    }

    private static Path writeAndRewire(
            Path testSourcePath,
            Path outputDirectory,
            String pagesPackage,
            String pageClassName,
            String flowMethodName,
            String pageSource,
            Matcher testMatcher) {
        Path root = outputDirectory == null ? Path.of(".") : outputDirectory;
        Path pageFile = root.resolve("src/main/java")
                .resolve(pagesPackage.replace('.', '/'))
                .resolve(pageClassName + ".java");
        try {
            Path parent = pageFile.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Files.writeString(pageFile, pageSource, StandardCharsets.UTF_8);

            String replacementBody = "\n        new " + pageClassName + "(driver)." + flowMethodName + "();\n";
            String rewrittenTest = testMatcher.replaceFirst(
                    Matcher.quoteReplacement(testMatcher.group(1) + replacementBody + testMatcher.group(4)));
            String importLine = "import " + pagesPackage + "." + pageClassName + ";\n";
            int firstImport = rewrittenTest.indexOf("import ");
            if (!rewrittenTest.contains(importLine) && firstImport >= 0) {
                rewrittenTest = rewrittenTest.substring(0, firstImport) + importLine + rewrittenTest.substring(firstImport);
            }
            Files.writeString(testSourcePath, rewrittenTest, StandardCharsets.UTF_8);
            return pageFile;
        } catch (IOException exception) {
            throw new IllegalStateException("Could not write Page Object artifacts.", exception);
        }
    }

    private static String extractLocators(String body, Map<String, String> locatorToConstant) {
        Matcher matcher = LOCATOR_EXPR.matcher(body);
        StringBuilder out = new StringBuilder();
        while (matcher.find()) {
            String expr = matcher.group();
            String constant = locatorToConstant.computeIfAbsent(expr,
                    key -> allocateConstantName(key, locatorToConstant.size() + 1, locatorToConstant.values()));
            matcher.appendReplacement(out, Matcher.quoteReplacement(constant));
        }
        matcher.appendTail(out);
        return out.toString();
    }

    private static String allocateConstantName(String expr, int ordinal, java.util.Collection<String> existing) {
        String candidate = "LOCATOR_" + ordinal;
        Matcher quoted = Pattern.compile("\"([A-Za-z0-9_-]{2,24})\"").matcher(expr);
        if (quoted.find()) {
            String slug = quoted.group(1)
                    .replaceAll("[^A-Za-z0-9]+", "_")
                    .replaceAll("^_+|_+$", "")
                    .toUpperCase(Locale.ROOT);
            if (!slug.isEmpty() && Character.isLetter(slug.charAt(0))) {
                candidate = slug + "_LOCATOR";
            }
        }
        if (existing.contains(candidate)) {
            candidate = candidate + "_" + ordinal;
        }
        return candidate;
    }

    private static Set<String> collectImports(String source) {
        Set<String> imports = new LinkedHashSet<>();
        for (String line : source.lines().toList()) {
            String trimmed = line.trim();
            if (trimmed.startsWith("import ") && trimmed.endsWith(";")) {
                String target = trimmed.substring("import ".length(), trimmed.length() - 1).trim();
                if (!target.contains("testng") && !target.contains("allure")) {
                    imports.add(target);
                }
            }
        }
        return imports;
    }

    private static String derivePageClassName(String testClassName) {
        String base = testClassName.endsWith("Test") && testClassName.length() > "Test".length()
                ? testClassName.substring(0, testClassName.length() - "Test".length())
                : testClassName;
        return base + "Page";
    }

    private static String deriveFlowMethodName(String testMethodName) {
        return (testMethodName == null || testMethodName.isBlank()) ? "performFlow" : testMethodName;
    }
}
