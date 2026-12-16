package com.shaft.commandline.command;

import com.shaft.commandline.util.Json;
import com.shaft.doctor.shard.ShardMerger;
import com.shaft.driver.SHAFT;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;
import picocli.CommandLine.Unmatched;
import tools.jackson.databind.JsonNode;

import java.io.IOException;
import java.io.PrintWriter;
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
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.stream.Stream;

/**
 * Focused Maven + Gradle test runner, failed-test rerunner, and multi-browser matrix executor (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "test",
        description = "Test runner shortcuts: run | rerun-failed | matrix (Maven + Gradle with --headed, --profile, and merged Allure shards).")
public final class TestCommand implements Callable<Integer> {

    @Parameters(index = "0", paramLabel = "ACTION", description = "run | rerun-failed | matrix")
    private String action = "";

    @Parameters(index = "1..*", arity = "0..*", paramLabel = "SELECTOR", description = "Optional ClassName[#method] selector.")
    private List<String> selectors = new ArrayList<>();

    @Option(names = "--headed", description = "Run browser visibly (-DheadlessExecution=false)")
    private boolean headed;
    @Option(names = "--headless", description = "Run browser headlessly (-DheadlessExecution=true)")
    private boolean headless;
    @Option(names = "--browser", description = "Target browser (chrome|firefox|edge|safari)")
    private @Nullable String browser;
    @Option(names = "--browsers", description = "Comma-separated browser matrix e.g. chrome,firefox,edge")
    private @Nullable String browsers;
    @Option(names = "--profile", description = "Properties profile subdirectory name")
    private @Nullable String profile;
    @Option(names = "--build-tool", defaultValue = "auto", description = "auto | maven | gradle")
    private String buildTool = "auto";
    @Option(names = "--results-dir", defaultValue = "allure-results", description = "Allure results directory for rerun-failed")
    private String resultsDir = "allure-results";
    @Option(names = "--parallel", defaultValue = "1", description = "Matrix shard worker hint")
    private int parallel = 1;
    @Option(names = "--single-file-report", description = "Generate unified Allure report after matrix")
    private boolean singleFileReport;
    @Option(names = "--online", description = "Allow online dependency resolution (omit --offline)")
    private boolean online;
    @Option(names = "--offline", description = "Pass --offline to build tool")
    private boolean offline;
    @Option(names = "--project-dir", defaultValue = ".", description = "Project directory (default .)")
    private String projectDir = ".";
    @Option(names = "--json", description = "Print machine-readable JSON summary")
    private boolean json;

    @Unmatched
    private List<String> unmatched = new ArrayList<>();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final ProcessRunner runner;
    private final Map<String, String> env;
    private final String osName;

    @FunctionalInterface
    interface ProcessRunner {
        int run(List<String> command, Path workingDirectory, PrintWriter out, PrintWriter err)
                throws IOException, InterruptedException;
    }

    /** Creates a {@code test} command backed by {@link ProcessBuilder}. */
    public TestCommand() {
        this(defaultRunner());
    }

    TestCommand(ProcessRunner runner) {
        this(runner, System.getenv(), System.getProperty("os.name", ""));
    }

    TestCommand(ProcessRunner runner, Map<String, String> env, String osName) {
        this.runner = runner;
        this.env = env;
        this.osName = osName;
    }

    private static ProcessRunner defaultRunner() {
        return (command, dir, out, err) -> {
            Process proc = new ProcessBuilder(command)
                    .directory(dir.toFile())
                    .inheritIO()
                    .start();
            return proc.waitFor();
        };
    }

    @Override
    public Integer call() {
        String normalized = action.trim().toLowerCase(Locale.ROOT);
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        for (String tok : unmatched) {
            if (!tok.startsWith("-D") || tok.length() <= 2) {
                err.println("Unknown option: " + tok);
                return 2;
            }
        }
        if (headed && headless) {
            err.println("Conflicting flags: pass either --headed or --headless.");
            return 2;
        }
        Path root = Path.of(projectDir).toAbsolutePath().normalize();
        String tool = resolveBuildTool(root, buildTool);
        if ("unsupported".equals(tool)) {
            err.println("No pom.xml or Gradle build file found under " + root);
            return 2;
        }
        return switch (normalized) {
            case "run" -> executeRun(root, tool, selectors, browser, null, json, out, err);
            case "rerun-failed" -> executeRerunFailed(root, tool, out, err);
            case "matrix" -> executeMatrix(root, tool, out, err);
            default -> {
                err.println("Unknown test action: " + action + ". Valid actions: run, rerun-failed, matrix");
                yield 2;
            }
        };
    }

    private int executeRun(
            Path root,
            String tool,
            List<String> selectedTests,
            @Nullable String selectedBrowser,
            @Nullable String resultsOverride,
            boolean emitJson,
            PrintWriter out,
            PrintWriter err) {
        Map<String, String> sysProps = buildSystemProperties(selectedBrowser, resultsOverride);
        Path initScript = null;
        try {
            if ("gradle".equals(tool)) {
                initScript = writeTempGradleInitScript(sysProps);
            }
            List<String> cmd = buildCommand(root, tool, selectedTests, sysProps, initScript);
            int exit = runner.run(cmd, root, out, err);
            if (emitJson) {
                out.println(Json.MAPPER.writeValueAsString(Map.of(
                        "action", action,
                        "buildTool", tool,
                        "command", cmd,
                        "exitCode", exit)));
            }
            return exit == 0 ? 0 : 1;
        } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
            err.println("Test execution interrupted.");
            return 1;
        } catch (IOException ioe) {
            err.println("Failed to launch test command: " + ioe.getMessage());
            return 1;
        } finally {
            if (initScript != null) {
                try {
                    Files.deleteIfExists(initScript);
                } catch (IOException ignored) {
                    // Best-effort cleanup.
                }
            }
        }
    }

    private int executeRerunFailed(Path root, String tool, PrintWriter out, PrintWriter err) {
        Path resPath = Path.of(resultsDir);
        if (!resPath.isAbsolute()) {
            resPath = root.resolve(resPath).normalize();
        }
        List<String> failedSelectors = findFailedSelectors(resPath);
        if (failedSelectors.isEmpty()) {
            err.println("No failed tests found under " + resPath);
            return 0;
        }
        return executeRun(root, tool, failedSelectors, browser, null, json, out, err);
    }

    private int executeMatrix(Path root, String tool, PrintWriter out, PrintWriter err) {
        List<String> browserList = parseMatrixBrowsers();
        int combinedExit = 0;
        List<Path> shardDirs = new ArrayList<>();
        ExecutorService pool = Executors.newFixedThreadPool(Math.max(1, parallel));
        List<Future<Integer>> futures = new ArrayList<>();
        try {
            for (String b : browserList) {
                String shardDir = "allure-results-" + b.toLowerCase(Locale.ROOT);
                shardDirs.add(root.resolve(shardDir));
                futures.add(pool.submit(() -> executeRun(root, tool, selectors, b, shardDir + "/allure-results", false, out, err)));
            }
            for (Future<Integer> f : futures) {
                if (f.get() != 0) {
                    combinedExit = 1;
                }
            }
        } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
            combinedExit = 1;
        } catch (ExecutionException ee) {
            combinedExit = 1;
        } finally {
            pool.shutdownNow();
        }
        Path mergedOut = mergeExistingShards(root, shardDirs);
        Path mergedAllureResults = mergedOut.resolve("allure-results");
        if (singleFileReport && Files.isDirectory(mergedAllureResults)) {
            SHAFT.Report.generateAllureReport(mergedAllureResults);
        }
        if (json) {
            out.println(Json.MAPPER.writeValueAsString(Map.of(
                    "action", "matrix",
                    "browsers", browserList,
                    "parallelHint", Math.max(1, parallel),
                    "mergedReportDir", mergedOut.toString(),
                    "exitCode", combinedExit)));
        }
        return combinedExit;
    }

    private List<String> parseMatrixBrowsers() {
        String rawBrowsers = (browsers == null || browsers.isBlank()) ? "chrome" : browsers;
        List<String> list = Stream.of(rawBrowsers.split(",", -1))
                .map(String::trim)
                .filter(s -> !s.isEmpty())
                .distinct()
                .toList();
        return list.isEmpty() ? List.of("chrome") : list;
    }

    private static Path mergeExistingShards(Path root, List<Path> shardDirs) {
        List<Path> existingShards = shardDirs.stream().filter(Files::isDirectory).toList();
        Path mergedOut = root.resolve("target/shaft-merged-report").normalize();
        if (!existingShards.isEmpty()) {
            try {
                ShardMerger.merge(existingShards, mergedOut);
            } catch (RuntimeException ignored) {
                // Best-effort shard merge when shard folders do not contain binary trace blobs.
            }
        }
        return mergedOut;
    }

    private Map<String, String> buildSystemProperties(@Nullable String selectedBrowser, @Nullable String resultsOverride) {
        Map<String, String> p = new LinkedHashMap<>();
        if (headed) {
            p.put("headlessExecution", "false");
        } else if (headless || isNonInteractiveEnvironment(env, osName)) {
            p.put("headlessExecution", "true");
        }
        p.put("allure.report.open", "false");
        p.put("allure.automaticallyOpen", "false");
        putNonBlank(p, "targetBrowserName", selectedBrowser);
        putNonBlank(p, "propertiesFolderPath", (profile == null || profile.isBlank()) ? null : "src/test/resources/properties/" + profile.trim());
        putNonBlank(p, "allure.results.directory", resultsOverride);
        appendUnmatchedSysProps(p);
        return p;
    }

    private void appendUnmatchedSysProps(Map<String, String> p) {
        for (String tok : unmatched) {
            int eq = tok.indexOf('=', 2);
            p.put(eq > 2 ? tok.substring(2, eq).trim() : tok.substring(2).trim(), eq > 2 ? tok.substring(eq + 1) : "true");
        }
    }

    static boolean isNonInteractiveEnvironment(Map<String, String> env, String osName) {
        String ci = env.get("CI");
        if (ci != null && ("true".equalsIgnoreCase(ci.trim()) || "1".equals(ci.trim()))) {
            return true;
        }
        String lowerOs = osName.toLowerCase(Locale.ROOT);
        if (lowerOs.contains("linux")) {
            String display = env.get("DISPLAY");
            String wayland = env.get("WAYLAND_DISPLAY");
            return (display == null || display.isBlank()) && (wayland == null || wayland.isBlank());
        }
        return false;
    }

    private static void putNonBlank(Map<String, String> p, String k, @Nullable String v) {
        if (v != null && !v.isBlank()) {
            p.put(k, v.trim());
        }
    }

    static Path writeTempGradleInitScript(Map<String, String> sysProps) throws IOException {
        Path s = Files.createTempFile("shaft-gradle-init-", ".gradle");
        StringBuilder sb = new StringBuilder("allprojects {\n  tasks.withType(Test).configureEach {\n");
        sysProps.forEach((k, v) -> sb.append("    systemProperty('")
                .append(k.replace("\\", "\\\\").replace("'", "\\'")).append("', '")
                .append(v.replace("\\", "\\\\").replace("'", "\\'")).append("')\n"));
        Files.writeString(s, sb.append("  }\n}\n").toString(), StandardCharsets.UTF_8);
        return s;
    }

    List<String> buildCommand(Path root, String tool, List<String> selectedTests,
            @Nullable String selectedBrowser, @Nullable String resultsOverride) {
        return buildCommand(root, tool, selectedTests, buildSystemProperties(selectedBrowser, resultsOverride), null);
    }

    private List<String> buildCommand(Path root, String tool, List<String> selectedTests,
            Map<String, String> sysProps, @Nullable Path initScript) {
        List<String> cmd = "gradle".equals(tool)
                ? buildGradleCommand(root, selectedTests, initScript)
                : buildMavenCommand(root, selectedTests);
        sysProps.forEach((k, v) -> cmd.add("-D" + k + "=" + v));
        if (offline && !online) {
            cmd.add("--offline");
        }
        return cmd;
    }

    private static List<String> buildGradleCommand(Path root, List<String> selectedTests, @Nullable Path initScript) {
        List<String> cmd = new ArrayList<>();
        boolean win = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        cmd.add(Files.isRegularFile(root.resolve("gradlew")) ? (win ? "gradlew.bat" : "./gradlew") : "gradle");
        cmd.add("test");
        cmd.add("--no-daemon");
        if (initScript != null) {
            cmd.add("--init-script");
            cmd.add(initScript.toAbsolutePath().toString());
        }
        for (String sel : selectedTests) {
            if (sel != null && !sel.isBlank()) {
                cmd.add("--tests");
                cmd.add(sel.trim().replace('#', '.'));
            }
        }
        return cmd;
    }

    private static List<String> buildMavenCommand(Path root, List<String> selectedTests) {
        List<String> cmd = new ArrayList<>();
        boolean win = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        cmd.add(Files.isRegularFile(root.resolve("mvnw")) ? (win ? "mvnw.cmd" : "./mvnw") : "mvn");
        cmd.add("-B");
        cmd.add("test");
        if (!selectedTests.isEmpty()) {
            cmd.add("-Dtest=" + String.join(",", selectedTests));
        }
        return cmd;
    }

    private static void addIfNotBlank(List<String> cmd, String prefix, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            cmd.add(prefix + value.trim());
        }
    }

    static List<String> findFailedSelectors(Path resultsDir) {
        if (!Files.isDirectory(resultsDir)) {
            return List.of();
        }
        Set<String> selectors = new LinkedHashSet<>();
        try (Stream<Path> walk = Files.walk(resultsDir, 3)) {
            for (Path p : walk.filter(Files::isRegularFile).filter(TestCommand::isAllureResultFile).toList()) {
                collectFailedSelector(p, selectors);
            }
        } catch (IOException ignored) {
            return List.of();
        }
        return List.copyOf(selectors);
    }

    private static boolean isAllureResultFile(Path file) {
        Path fileName = file.getFileName();
        return fileName != null && fileName.toString().endsWith("-result.json");
    }

    private static void collectFailedSelector(Path resultFile, Set<String> selectors) {
        try {
            JsonNode root = Json.MAPPER.readTree(Files.readString(resultFile, StandardCharsets.UTF_8));
            String status = root.path("status").asText("").toLowerCase(Locale.ROOT);
            if (!"failed".equals(status) && !"broken".equals(status)) {
                return;
            }
            String fullName = root.path("fullName").asText("");
            if (!fullName.isBlank()) {
                int lastDot = fullName.lastIndexOf('.');
                selectors.add(lastDot > 0
                        ? fullName.substring(0, lastDot) + "#" + fullName.substring(lastDot + 1)
                        : fullName);
            }
        } catch (IOException | RuntimeException ignored) {
            // Malformed single Allure result file skipped cleanly.
        }
    }

    static String resolveBuildTool(Path root, @Nullable String requested) {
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
}
