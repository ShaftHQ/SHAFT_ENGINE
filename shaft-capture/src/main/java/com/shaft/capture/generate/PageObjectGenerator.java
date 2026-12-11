package com.shaft.capture.generate;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Synthesizes a paired fluent Page Object class ({@code src/main/java/<pagesPackage>/<Name>Page.java})
 * and lightweight companion {@code @Test} caller from deterministic Capture-generated test source (#8338).
 */
public final class PageObjectGenerator {
    private static final Pattern CLASS_HEADER = Pattern.compile("public class ([A-Za-z_$][A-Za-z0-9_$]*) \\{");
    private static final Pattern DRIVER_FIELD = Pattern.compile("private (SHAFT\\.GUI\\.[A-Za-z]+) driver;");
    private static final Pattern TEST_METHOD = Pattern.compile(
            "@Test\\R\\s*public void ([A-Za-z_$][A-Za-z0-9_$]*)\\(\\) throws Exception \\{");
    private static final Pattern STATIC_BY = Pattern.compile(
            "By\\.(?:id|name|cssSelector|xpath|linkText|partialLinkText|className|tagName)\\(\"(?:[^\"\\\\]|\\\\.)*\"\\)");

    /** Paired Page Object source and companion TestNG source. */
    public record GeneratedPagePair(String pageClassName, String pageSource, String testSource) {
    }

    private PageObjectGenerator() {
        throw new IllegalStateException("Utility class");
    }

    /** Derives a Page Object class name from the companion test class name. */
    public static String pageClassName(String testClassName) {
        String raw = testClassName == null || testClassName.isBlank() ? "CapturedFlow" : testClassName.trim();
        if (raw.endsWith("Test") && raw.length() > "Test".length()) {
            raw = raw.substring(0, raw.length() - "Test".length());
        }
        String sanitized = raw.replaceAll("[^A-Za-z0-9_$]", "");
        if (sanitized.isEmpty()) {
            sanitized = "CapturedFlow";
        }
        if (!Character.isJavaIdentifierStart(sanitized.charAt(0))) {
            sanitized = "Captured" + sanitized;
        }
        String titled = Character.toUpperCase(sanitized.charAt(0)) + sanitized.substring(1);
        return titled.endsWith("Page") ? titled : titled + "Page";
    }

    /** Splits rendered {@link CaptureGenerator} test source into a Page Object and companion {@code @Test}. */
    public static GeneratedPagePair fromRenderedTestSource(
            String testPackage,
            String pagesPackage,
            String testClassName,
            String renderedTestSource) {
        Objects.requireNonNull(renderedTestSource, "renderedTestSource");
        String resolvedPagesPkg = (pagesPackage == null || pagesPackage.isBlank()) ? "pages" : pagesPackage.trim();
        String pageName = pageClassName(testClassName);
        String driverType = extractDriverType(renderedTestSource);
        String testMethodName = extractTestMethodName(renderedTestSource);

        List<String> imports = extractImports(renderedTestSource);
        String testMethodBlock = extractMethodBlock(renderedTestSource, "@Test");
        String helperBlocks = extractHelpersAndFlows(renderedTestSource);

        String testBody = stripOuterBraces(testMethodBlock);
        Map<String, String> byConstants = collectByConstants(testBody + "\n" + helperBlocks);
        String rewrittenBody = replaceByConstants(testBody, byConstants);
        String rewrittenHelpers = replaceByConstants(helperBlocks, byConstants);

        String pageFlowMethod = lowerCamel(testMethodName, "executeFlow");
        String pageSource = renderPageObject(
                resolvedPagesPkg,
                pageName,
                driverType,
                imports,
                byConstants,
                pageFlowMethod,
                rewrittenBody,
                rewrittenHelpers);
        String testSource = rewriteTestSource(
                renderedTestSource,
                resolvedPagesPkg,
                pageName,
                testMethodName,
                pageFlowMethod);
        return new GeneratedPagePair(pageName, pageSource, testSource);
    }

    private static String renderPageObject(
            String pagesPackage,
            String pageName,
            String driverType,
            List<String> sourceImports,
            Map<String, String> byConstants,
            String pageFlowMethod,
            String rewrittenBody,
            String rewrittenHelpers) {
        StringBuilder sb = new StringBuilder();
        sb.append("package ").append(pagesPackage).append(";\n\n");
        Set<String> pageImports = new LinkedHashSet<>();
        for (String imp : sourceImports) {
            if (!imp.startsWith("import org.testng.") && !imp.startsWith("import com.shaft.driver.DriverFactory")) {
                pageImports.add(imp);
            }
        }
        if (!byConstants.isEmpty()) {
            pageImports.add("import org.openqa.selenium.By;");
        }
        pageImports.add("import com.shaft.driver.SHAFT;");
        pageImports.add("import java.util.HashMap;");
        pageImports.add("import java.util." + "Map;");
        for (String imp : pageImports) {
            sb.append(imp).append('\n');
        }
        sb.append('\n');
        sb.append("/** Generated fluent Page Object for ").append(pageName).append(". */\n");
        sb.append("public final class ").append(pageName).append(" {\n");
        sb.append("    private final ").append(driverType).append(" driver;\n");
        sb.append("    private final SHAFT.TestData.JSON testData;\n");
        sb.append("    private final Map<String, String> windows;\n");
        for (Map.Entry<String, String> entry : byConstants.entrySet()) {
            sb.append("    public static final By ").append(entry.getValue())
                    .append(" = ").append(entry.getKey()).append(";\n");
        }
        sb.append('\n');
        sb.append("    public ").append(pageName).append("(").append(driverType).append(" driver) {\n");
        sb.append("        this(driver, null, new HashMap<>());\n");
        sb.append("    }\n\n");
        sb.append("    public ").append(pageName).append("(").append(driverType)
                .append(" driver, SHAFT.TestData.JSON testData, Map<String, String> windows) {\n");
        sb.append("        this.driver = driver;\n");
        sb.append("        this.testData = testData;\n");
        sb.append("        this.windows = windows == null ? new HashMap<>() : windows;\n");
        sb.append("    }\n\n");
        sb.append("    public ").append(pageName).append(' ').append(pageFlowMethod).append("() throws Exception {\n");
        if (!rewrittenBody.isBlank()) {
            sb.append(rewrittenBody);
            if (!rewrittenBody.endsWith("\n")) {
                sb.append('\n');
            }
        }
        sb.append("        return this;\n");
        sb.append("    }\n");
        if (!rewrittenHelpers.isBlank()) {
            sb.append('\n').append(rewrittenHelpers);
        }
        sb.append("}\n");
        return sb.toString();
    }

    private static String rewriteTestSource(
            String renderedTestSource,
            String pagesPackage,
            String pageName,
            String testMethodName,
            String pageFlowMethod) {
        String afterPackage = insertImportAfterPackage(renderedTestSource, "import " + pagesPackage + "." + pageName + ";");
        int testStart = afterPackage.indexOf("    @Test\n");
        int afterMethodIdx = afterPackage.indexOf("    @AfterMethod");
        if (testStart < 0 || afterMethodIdx < 0 || afterMethodIdx <= testStart) {
            return afterPackage;
        }
        StringBuilder updated = new StringBuilder();
        updated.append(afterPackage, 0, testStart);
        updated.append("    @Test\n");
        updated.append("    public void ").append(testMethodName).append("() throws Exception {\n");
        updated.append("        new ").append(pageName).append("(driver, testData, windows).")
                .append(pageFlowMethod).append("();\n");
        updated.append("    }\n\n");
        updated.append(afterPackage.substring(afterMethodIdx));
        return updated.toString();
    }

    private static String insertImportAfterPackage(String source, String importLine) {
        if (source.contains(importLine)) {
            return source;
        }
        int idx = source.indexOf(";\n");
        if (idx < 0) {
            return importLine + "\n" + source;
        }
        return source.substring(0, idx + 2) + "\n" + importLine + source.substring(idx + 2);
    }

    private static List<String> extractImports(String source) {
        List<String> imports = new ArrayList<>();
        for (String line : source.split("\\R", -1)) {
            String trimmed = line.trim();
            if (trimmed.startsWith("import ") && trimmed.endsWith(";")) {
                imports.add(trimmed);
            }
        }
        return imports;
    }

    private static String extractDriverType(String source) {
        Matcher m = DRIVER_FIELD.matcher(source);
        return m.find() ? m.group(1) : "SHAFT.GUI.WebDriver";
    }

    private static String extractTestMethodName(String source) {
        Matcher m = TEST_METHOD.matcher(source);
        if (m.find()) {
            return m.group(1);
        }
        Matcher cls = CLASS_HEADER.matcher(source);
        return cls.find() ? lowerCamel(cls.group(1), "recordedFlow") : "recordedFlow";
    }

    private static String extractMethodBlock(String source, String marker) {
        int start = source.indexOf("    " + marker + "\n");
        if (start < 0) {
            return "";
        }
        int openBrace = source.indexOf('{', start);
        if (openBrace < 0) {
            return "";
        }
        int end = matchingBraceIndex(source, openBrace);
        return end < 0 ? "" : source.substring(openBrace + 1, end);
    }

    private static String extractHelpersAndFlows(String source) {
        int testStart = source.indexOf("    @Test\n");
        int afterMethodIdx = source.indexOf("    @AfterMethod");
        if (testStart < 0 || afterMethodIdx < 0 || afterMethodIdx <= testStart) {
            return "";
        }
        int firstOpen = source.indexOf('{', testStart);
        int firstClose = firstOpen < 0 ? -1 : matchingBraceIndex(source, firstOpen);
        if (firstClose < 0 || firstClose + 1 >= afterMethodIdx) {
            return "";
        }
        String raw = source.substring(firstClose + 1, afterMethodIdx);
        String patched = raw.replace("testData == null ? \"\" : ", "");
        // Guard requiredData when Page Object 1-arg constructor leaves testData null.
        return patched.replace(
                "String value = testData.getTestData(\"values.\" + key);",
                "if (testData == null) { throw new IllegalStateException(\"Missing TestData instance for key: \" + key); }\n        String value = testData.getTestData(\"values.\" + key);");
    }

    private static int matchingBraceIndex(String text, int openIndex) {
        int depth = 0;
        boolean inString = false;
        boolean escaped = false;
        for (int i = openIndex; i < text.length(); i++) {
            char c = text.charAt(i);
            if (inString) {
                if (escaped) {
                    escaped = false;
                } else if (c == '\\') {
                    escaped = true;
                } else if (c == '"') {
                    inString = false;
                }
                continue;
            }
            if (c == '"') {
                inString = true;
            } else if (c == '{') {
                depth++;
            } else if (c == '}') {
                depth--;
                if (depth == 0) {
                    return i;
                }
            }
        }
        return -1;
    }

    private static String stripOuterBraces(String block) {
        String normalized = block.replace("\r\n", "\n");
        int start = 0;
        while (start < normalized.length() && normalized.charAt(start) == '\n') {
            start++;
        }
        int end = normalized.length();
        while (end > start && (normalized.charAt(end - 1) == '\n' || normalized.charAt(end - 1) == ' ')) {
            end--;
        }
        return normalized.substring(start, end);
    }

    private static Map<String, String> collectByConstants(String code) {
        Map<String, String> constants = new LinkedHashMap<>();
        Matcher matcher = STATIC_BY.matcher(code);
        int index = 1;
        while (matcher.find()) {
            String expr = matcher.group();
            if (!constants.containsKey(expr)) {
                String hint = deriveConstantName(expr, index++);
                while (constants.containsValue(hint)) {
                    hint = hint + "_" + index++;
                }
                constants.put(expr, hint);
            }
        }
        return constants;
    }

    private static String deriveConstantName(String byExpr, int fallbackIndex) {
        int firstQuote = byExpr.indexOf('"');
        int lastQuote = byExpr.lastIndexOf('"');
        if (firstQuote < 0 || lastQuote <= firstQuote) {
            return "LOCATOR_" + fallbackIndex;
        }
        String raw = byExpr.substring(firstQuote + 1, lastQuote)
                .replaceAll("[^A-Za-z0-9]+", "_")
                .replaceAll("^_+|_+$", "")
                .toUpperCase(Locale.ROOT);
        if (raw.isEmpty()) {
            return "LOCATOR_" + fallbackIndex;
        }
        if (raw.length() > 36) {
            raw = raw.substring(0, 36).replaceAll("_+$", "");
        }
        return Character.isDigit(raw.charAt(0)) ? "EL_" + raw : raw + "_LOCATOR";
    }

    private static String replaceByConstants(String text, Map<String, String> byConstants) {
        String updated = text;
        for (Map.Entry<String, String> entry : byConstants.entrySet()) {
            updated = updated.replace(entry.getKey(), entry.getValue());
        }
        return updated;
    }

    private static String lowerCamel(String seed, String fallback) {
        if (seed == null || seed.isBlank()) {
            return fallback;
        }
        String cleaned = seed.replaceAll("[^A-Za-z0-9_$]", "");
        if (cleaned.isEmpty()) {
            return fallback;
        }
        return Character.toLowerCase(cleaned.charAt(0)) + cleaned.substring(1);
    }
}
