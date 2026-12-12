package com.shaft.capture.guardrail;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Standalone GitHub Actions CI workflow generator for existing Maven and Gradle SHAFT projects (#8339).
 */
public final class GithubWorkflowScaffolder {
    /** Relative workflow destination path inside an adopter repository. */
    public static final String RELATIVE_PATH = ".github/workflows/shaft-tests.yml";

    private GithubWorkflowScaffolder() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Generates {@code .github/workflows/shaft-tests.yml} inside {@code projectRoot}.
     *
     * @param projectRoot repository root directory
     * @param browsers matrix browser names (defaults to {@code ["chrome"]})
     * @param javaVersion JDK major version (defaults to {@code "25"})
     * @param buildTool {@code auto}, {@code maven}, or {@code gradle}
     * @param osRunner GitHub Actions runner label (defaults to {@code "ubuntu-latest"})
     * @param overwrite whether to overwrite an existing workflow file
     * @return outcome metadata map
     */
    public static Map<String, Object> initCi(
            Path projectRoot,
            List<String> browsers,
            String javaVersion,
            String buildTool,
            String osRunner,
            boolean overwrite) {
        Path root = (projectRoot == null ? Path.of(".") : projectRoot).toAbsolutePath().normalize();
        String detectedTool = detectBuildTool(root, buildTool);
        if ("unsupported".equals(detectedTool)) {
            throw new IllegalArgumentException(
                    "No pom.xml or build.gradle[.kts]/gradlew found under " + root + ".");
        }
        Path target = root.resolve(RELATIVE_PATH).normalize();
        if (Files.exists(target) && !overwrite) {
            return existingOutcome(detectedTool);
        }
        List<String> resolvedBrowsers = resolveBrowsers(browsers);
        String yaml = renderYaml(
                root, detectedTool, resolvedBrowsers, textOr(javaVersion, "25"), textOr(osRunner, "ubuntu-latest"));
        return writeWorkflow(target, detectedTool, resolvedBrowsers, yaml);
    }

    private static Map<String, Object> existingOutcome(String detectedTool) {
        Map<String, Object> existing = new LinkedHashMap<>();
        existing.put("outcome", "ALREADY_EXISTS");
        existing.put("written", false);
        existing.put("buildTool", detectedTool);
        existing.put("workflowPath", RELATIVE_PATH);
        return existing;
    }

    private static List<String> resolveBrowsers(List<String> browsers) {
        if (browsers == null || browsers.isEmpty()) {
            return List.of("chrome");
        }
        List<String> list = browsers.stream().filter(b -> b != null && !b.isBlank()).map(String::trim).toList();
        return list.isEmpty() ? List.of("chrome") : list;
    }

    private static String textOr(String value, String fallback) {
        return (value == null || value.isBlank()) ? fallback : value.trim();
    }

    private static Map<String, Object> writeWorkflow(
            Path target, String detectedTool, List<String> resolvedBrowsers, String yaml) {
        try {
            Path parent = target.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Files.writeString(target, yaml, StandardCharsets.UTF_8);
            Map<String, Object> created = new LinkedHashMap<>();
            created.put("outcome", "CREATED");
            created.put("written", true);
            created.put("buildTool", detectedTool);
            created.put("workflowPath", RELATIVE_PATH);
            created.put("browsers", resolvedBrowsers);
            return created;
        } catch (IOException exception) {
            throw new IllegalStateException("Could not write " + target, exception);
        }
    }

    static String detectBuildTool(Path root, String requested) {
        String req = requested == null ? "auto" : requested.trim().toLowerCase(Locale.ROOT);
        if ("maven".equals(req) || "gradle".equals(req)) {
            return req;
        }
        if (Files.isRegularFile(root.resolve("pom.xml"))) {
            return "maven";
        }
        if (Files.isRegularFile(root.resolve("gradlew"))
                || Files.isRegularFile(root.resolve("build.gradle"))
                || Files.isRegularFile(root.resolve("build.gradle.kts"))) {
            return "gradle";
        }
        return "unsupported";
    }

    static String renderYaml(Path root, String buildTool, List<String> browsers, String jdk, String runnerOs) {
        boolean hasMvnw = Files.isRegularFile(root.resolve("mvnw"));
        boolean hasGradlew = Files.isRegularFile(root.resolve("gradlew"));
        String runCmd = "gradle".equals(buildTool)
                ? (hasGradlew ? "chmod +x gradlew && ./gradlew test --no-daemon" : "gradle test --no-daemon")
                : (hasMvnw ? "chmod +x mvnw && ./mvnw -B test" : "mvn -B test");
        String cacheType = "gradle".equals(buildTool) ? "gradle" : "maven";
        String browserMatrix = browsers.stream().map(b -> "\"" + b + "\"").collect(Collectors.joining(", "));
        return """
                # Generated by shaft-cli project init-ci (#8339)
                name: SHAFT tests

                on:
                  push:
                  pull_request:
                  workflow_dispatch:

                permissions:
                  contents: read

                jobs:
                  test:
                    runs-on: __RUNNER_OS__
                    strategy:
                      fail-fast: false
                      matrix:
                        browser: [__BROWSERS__]
                    steps:
                      - uses: actions/checkout@v4
                      - uses: actions/setup-java@v4
                        with:
                          distribution: temurin
                          java-version: "__JDK__"
                          cache: __CACHE__
                      - name: Run SHAFT test suite
                        run: __RUN_CMD__ -DtargetBrowserName=${{ matrix.browser }} -DheadlessExecution=true -Dallure.report.open=false
                      - uses: actions/upload-artifact@v4
                        if: always()
                        with:
                          name: allure-results-${{ matrix.browser }}
                          path: allure-results/
                          if-no-files-found: ignore
                """
                .replace("__RUNNER_OS__", runnerOs)
                .replace("__BROWSERS__", browserMatrix)
                .replace("__JDK__", jdk)
                .replace("__CACHE__", cacheType)
                .replace("__RUN_CMD__", runCmd);
    }
}
