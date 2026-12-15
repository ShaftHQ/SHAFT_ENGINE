package com.shaft.tools.io;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.AllureManager;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.json.JsonMapper;

import javax.annotation.Nullable;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.Stream;

/**
 * Aggregates multiple Allure result directories safely (skipping symlinks and missing inputs),
 * generates a consolidated single-file report, provides cross-OS report opener commands, and emits
 * deterministic zero-secret Markdown run digests (#8377).
 */
public final class AllureBatchReportHelper {
    private static final ObjectMapper MAPPER = JsonMapper.builder().build();
    private static final int MAX_STAGE_DEPTH = 8;

    /**
     * Aggregated execution counts for one archived run stage (#8377).
     *
     * @param name          logical stage label (non-blank)
     * @param archiveFolder leaf folder name without secret/absolute host paths
     * @param passed        passed result count
     * @param failed        failed result count
     * @param broken        broken result count
     * @param skipped       skipped result count
     * @param durationMs    total execution duration in milliseconds
     */
    public record StageOutcome(
            String name,
            String archiveFolder,
            int passed,
            int failed,
            int broken,
            int skipped,
            long durationMs) {
        public StageOutcome {
            name = (name == null || name.isBlank()) ? "stage" : name.trim();
            archiveFolder = sanitizeLeafName(archiveFolder);
            passed = Math.max(0, passed);
            failed = Math.max(0, failed);
            broken = Math.max(0, broken);
            skipped = Math.max(0, skipped);
            durationMs = Math.max(0L, durationMs);
        }
    }

    /**
     * Outcome returned by {@link #generateFromDirs(List, Path, Function)} (#8377).
     *
     * @param reportFile         generated HTML report file inside the destination directory
     * @param mergedResultFiles  total number of non-symlink files staged for generation
     * @param skippedSymlinks    count of symbolic links ignored during staging
     * @param skippedDirectories count of missing, non-directory, or empty source directories skipped
     * @param stages             per-directory summary outcomes used for Markdown digest generation
     */
    public record BatchReportResult(
            Path reportFile,
            int mergedResultFiles,
            int skippedSymlinks,
            int skippedDirectories,
            List<StageOutcome> stages) {
        public BatchReportResult {
            stages = stages == null ? List.of() : List.copyOf(stages);
        }
    }

    private AllureBatchReportHelper() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Merges multiple {@code allure-results} directories into a temporary staging folder and invokes
     * {@code SHAFT.Report.generateAllureReport(Path)} to produce a single consolidated HTML report.
     *
     * @param resultDirs      candidate {@code allure-results} directories
     * @param outputDirectory optional destination directory; when {@code null}, defaults beside the first valid input
     * @return batch report generation result with merged counts and per-stage outcomes
     */
    public static BatchReportResult generateFromDirs(
            List<Path> resultDirs, @Nullable Path outputDirectory) {
        return generateFromDirs(resultDirs, outputDirectory, AllureManager::generateReport);
    }

    /**
     * Merges multiple {@code allure-results} directories into a temporary staging folder and generates
     * an Allure report with an explicit {@code allure.singleFile} setting restored in {@code finally}.
     *
     * @param resultDirs      candidate {@code allure-results} directories
     * @param outputDirectory optional destination directory; when {@code null}, defaults beside the first valid input
     * @param singleFile      whether to emit a single-file HTML report
     * @return batch report generation result with merged counts and per-stage outcomes
     */
    public static BatchReportResult generateFromDirs(
            List<Path> resultDirs, @Nullable Path outputDirectory, boolean singleFile) {
        return generateFromDirs(resultDirs, outputDirectory, singleFile, AllureManager::generateReport);
    }

    static BatchReportResult generateFromDirs(
            List<Path> resultDirs,
            @Nullable Path outputDirectory,
            boolean singleFile,
            Function<Path, Path> reportGenerator) {
        return runWithSingleFile(singleFile, () -> generateFromDirs(resultDirs, outputDirectory, reportGenerator));
    }

    /**
     * Generates an Allure report from a single {@code allure-results} directory with an explicit
     * {@code allure.singleFile} setting restored in {@code finally}.
     *
     * @param resultsDirectory Allure results directory
     * @param singleFile       whether to emit a single-file HTML report
     * @return generated HTML report file path
     */
    public static Path generateReport(Path resultsDirectory, boolean singleFile) {
        return generateReport(resultsDirectory, singleFile, AllureManager::generateReport);
    }

    static Path generateReport(
            Path resultsDirectory, boolean singleFile, Function<Path, Path> reportGenerator) {
        Objects.requireNonNull(resultsDirectory, "resultsDirectory");
        Objects.requireNonNull(reportGenerator, "reportGenerator");
        return runWithSingleFile(singleFile, () -> reportGenerator.apply(resultsDirectory));
    }

    private static <T> T runWithSingleFile(boolean singleFile, java.util.function.Supplier<T> action) {
        String previousSys = System.getProperty("allure.singleFile");
        boolean previousProp = Properties.allure != null && Boolean.TRUE.equals(Properties.allure.singleFile());
        System.setProperty("allure.singleFile", String.valueOf(singleFile));
        if (Properties.allure != null) {
            Properties.allure.set().singleFile(singleFile);
        }
        try {
            return action.get();
        } finally {
            if (previousSys == null) {
                System.clearProperty("allure.singleFile");
            } else {
                System.setProperty("allure.singleFile", previousSys);
            }
            if (Properties.allure != null) {
                Properties.allure.set().singleFile(previousProp);
            }
        }
    }

    /**
     * Merges multiple {@code allure-results} directories into a temporary staging folder and delegates
     * HTML generation to {@code reportGenerator}, always removing the temporary staging folder in {@code finally}.
     *
     * @param resultDirs      candidate {@code allure-results} directories
     * @param outputDirectory optional destination directory; when {@code null}, defaults beside the first valid input
     * @param reportGenerator callback converting the staged {@code allure-results} directory to an HTML report file
     * @return batch report generation result with merged counts and per-stage outcomes
     */
    public static BatchReportResult generateFromDirs(
            List<Path> resultDirs,
            @Nullable Path outputDirectory,
            Function<Path, Path> reportGenerator) {
        Objects.requireNonNull(resultDirs, "resultDirs");
        Objects.requireNonNull(reportGenerator, "reportGenerator");
        Path stagingRoot;
        try {
            stagingRoot = Files.createTempDirectory("shaft-allure-merge-");
        } catch (IOException e) {
            throw new IllegalStateException("Unable to create temporary Allure merge staging directory", e);
        }
        try {
            Path stagedResults = Files.createDirectories(stagingRoot.resolve("allure-results"));
            StagingCounters counters = stageAllDirectories(resultDirs, stagedResults);
            if (counters.mergedFiles == 0 || counters.firstValidDir == null) {
                throw new IllegalArgumentException("No populated non-symlink allure-results directories were found.");
            }
            Path generatedReport = reportGenerator.apply(stagedResults);
            if (generatedReport == null || !Files.isRegularFile(generatedReport)) {
                throw new IllegalStateException("Allure report generator did not produce an HTML report file.");
            }
            Path destinationDir = resolveDestinationDirectory(outputDirectory, counters.firstValidDir);
            Files.createDirectories(destinationDir);
            copyReportArtifacts(generatedReport, destinationDir);
            Path finalReport = destinationDir.resolve(generatedReport.getFileName());
            return new BatchReportResult(
                    finalReport.toAbsolutePath().normalize(),
                    counters.mergedFiles,
                    counters.skippedSymlinks,
                    counters.skippedDirectories,
                    counters.stages);
        } catch (IOException e) {
            throw new IllegalStateException("Failed to merge and generate batch Allure report", e);
        } finally {
            deleteRecursivelyQuietly(stagingRoot);
        }
    }

    /**
     * Builds the cross-OS command required to open a generated Allure HTML report interactively (#8377).
     *
     * @param reportPath generated HTML report path
     * @return immutable argv list tailored for macOS, Windows/MSYS/Cygwin/MinGW, WSL, or Linux
     */
    public static List<String> buildOpenReportCommand(Path reportPath) {
        String osName = System.getProperty("os.name", "");
        String wslDistro = System.getenv("WSL_DISTRO_NAME");
        boolean wsl = wslDistro != null && !wslDistro.isBlank();
        return buildOpenReportCommand(reportPath, osName, wsl);
    }

    /**
     * Deterministic overload of {@link #buildOpenReportCommand(Path)} accepting explicit OS metadata.
     *
     * @param reportPath generated HTML report path
     * @param osName     {@code os.name} or {@code uname -s} value
     * @param wsl        whether the Linux host runs inside Windows Subsystem for Linux
     * @return immutable argv list for opening {@code reportPath}
     */
    public static List<String> buildOpenReportCommand(Path reportPath, @Nullable String osName, boolean wsl) {
        Objects.requireNonNull(reportPath, "reportPath");
        String target = reportPath.toAbsolutePath().normalize().toString();
        String os = osName == null ? "" : osName.trim().toLowerCase(Locale.ROOT);
        if (os.contains("mac") || os.contains("darwin")) {
            return List.of("open", target);
        }
        if (os.contains("win") || os.contains("mingw") || os.contains("msys") || os.contains("cygwin")) {
            return List.of("cmd.exe", "/c", "start", "", target);
        }
        if (wsl) {
            return List.of("wslview", target);
        }
        return List.of("xdg-open", target);
    }

    /**
     * Renders a deterministic, zero-secret Markdown run digest summarizing stage outcomes without
     * exposing environment values, URLs, credentials, or absolute host paths (#8377).
     *
     * @param stages ordered stage outcomes
     * @return Markdown report string
     */
    public static String renderMarkdownDigest(@Nullable List<StageOutcome> stages) {
        List<StageOutcome> safeStages = stages == null ? List.of() : stages;
        StringBuilder md = new StringBuilder();
        md.append("## SHAFT Allure Batch Summary\n\n");
        md.append("| Stage | Archive | Passed | Failed | Broken | Skipped | Duration |\n");
        md.append("| --- | --- | ---: | ---: | ---: | ---: | ---: |\n");
        int totalPassed = 0;
        int totalFailed = 0;
        int totalBroken = 0;
        int totalSkipped = 0;
        long totalDurationMs = 0L;
        for (StageOutcome stage : safeStages) {
            totalPassed += stage.passed();
            totalFailed += stage.failed();
            totalBroken += stage.broken();
            totalSkipped += stage.skipped();
            totalDurationMs += stage.durationMs();
            md.append("| ")
                    .append(escapeCell(stage.name())).append(" | ")
                    .append(escapeCell(stage.archiveFolder())).append(" | ")
                    .append(stage.passed()).append(" | ")
                    .append(stage.failed()).append(" | ")
                    .append(stage.broken()).append(" | ")
                    .append(stage.skipped()).append(" | ")
                    .append(formatDuration(stage.durationMs())).append(" |\n");
        }
        md.append("| **Total** | **").append(safeStages.size()).append("** | **")
                .append(totalPassed).append("** | **")
                .append(totalFailed).append("** | **")
                .append(totalBroken).append("** | **")
                .append(totalSkipped).append("** | **")
                .append(formatDuration(totalDurationMs)).append("** |\n");
        return md.toString();
    }

    private static StagingCounters stageAllDirectories(List<Path> resultDirs, Path stagedResults)
            throws IOException {
        StagingCounters counters = new StagingCounters();
        for (int idx = 0; idx < resultDirs.size(); idx++) {
            Path dir = resultDirs.get(idx);
            if (dir == null || Files.isSymbolicLink(dir)) {
                if (dir != null && Files.isSymbolicLink(dir)) {
                    counters.skippedSymlinks++;
                } else {
                    counters.skippedDirectories++;
                }
                continue;
            }
            if (!Files.isDirectory(dir)) {
                counters.skippedDirectories++;
                continue;
            }
            int[] stageStats = stageSingleDirectory(dir, stagedResults, idx, counters);
            if (stageStats[0] == 0) {
                counters.skippedDirectories++;
                continue;
            }
            if (counters.firstValidDir == null) {
                counters.firstValidDir = dir;
            }
            counters.stages.add(buildStageOutcome(dir, idx, stageStats));
        }
        return counters;
    }

    private static int[] stageSingleDirectory(
            Path dir, Path stagedResults, int stageIndex, StagingCounters counters) throws IOException {
        int[] stats = new int[6]; // [copiedFiles, passed, failed, broken, skipped, durationMsClamped]
        long[] durationAcc = new long[1];
        List<Path> candidates;
        try (Stream<Path> walk = Files.walk(dir, MAX_STAGE_DEPTH)) {
            candidates = walk.sorted(Comparator.naturalOrder()).toList();
        }
        for (Path entry : candidates) {
            if (Files.isSymbolicLink(entry) || hasSymbolicLinkAncestor(dir, entry)) {
                counters.skippedSymlinks++;
                continue;
            }
            if (!Files.isRegularFile(entry)) {
                continue;
            }
            Path target = resolveTargetFile(stagedResults, entry.getFileName(), stageIndex);
            if (target != null) {
                Files.copy(entry, target, StandardCopyOption.REPLACE_EXISTING);
                counters.mergedFiles++;
                stats[0]++;
                tallyResultIfJson(entry, stats, durationAcc);
            }
        }
        stats[5] = (int) Math.min(Integer.MAX_VALUE, Math.max(0L, durationAcc[0]));
        return stats;
    }

    private static boolean hasSymbolicLinkAncestor(Path root, Path entry) {
        Path current = entry.getParent();
        while (current != null && !current.equals(root)) {
            if (Files.isSymbolicLink(current)) {
                return true;
            }
            current = current.getParent();
        }
        return false;
    }

    private static void copyReportArtifacts(Path generatedReport, Path destinationDir) throws IOException {
        Path normalizedReport = generatedReport.toAbsolutePath().normalize();
        Path sourceParent = normalizedReport.getParent();
        Path normalizedDest = destinationDir.toAbsolutePath().normalize();
        if (sourceParent == null || sourceParent.equals(normalizedDest)) {
            return;
        }
        List<Path> entries;
        try (Stream<Path> walk = Files.walk(sourceParent, 4)) {
            entries = walk.toList();
        }
        for (Path entry : entries) {
            if (Files.isSymbolicLink(entry) || !Files.isRegularFile(entry)) {
                continue;
            }
            Path rel = sourceParent.relativize(entry);
            Path target = normalizedDest.resolve(rel).normalize();
            if (!target.startsWith(normalizedDest)) {
                continue;
            }
            Path targetParent = target.getParent();
            if (targetParent != null) {
                Files.createDirectories(targetParent);
            }
            Files.copy(entry, target, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private static @Nullable Path resolveTargetFile(
            Path stagedResults, @Nullable Path fileNamePath, int stageIndex) {
        if (fileNamePath == null) {
            return null;
        }
        String fileName = fileNamePath.toString();
        Path candidate = stagedResults.resolve(fileName);
        if (!Files.exists(candidate)) {
            return candidate;
        }
        if (fileName.endsWith("-result.json") || fileName.endsWith("-container.json")) {
            return stagedResults.resolve("stage" + stageIndex + "-" + fileName);
        }
        return null;
    }

    private static void tallyResultIfJson(Path file, int[] stats, long[] durationAcc) {
        Path fileName = file.getFileName();
        if (fileName == null || !fileName.toString().endsWith("-result.json")) {
            return;
        }
        try {
            JsonNode root = MAPPER.readTree(file.toFile());
            String status = root.path("status").asText("").toLowerCase(Locale.ROOT);
            switch (status) {
                case "passed" -> stats[1]++;
                case "failed" -> stats[2]++;
                case "broken" -> stats[3]++;
                case "skipped" -> stats[4]++;
                default -> { }
            }
            long start = root.path("start").asLong(0L);
            long stop = root.path("stop").asLong(0L);
            if (stop > start && start > 0L) {
                durationAcc[0] += (stop - start);
            }
        } catch (Exception ignored) {
            // Best-effort outcome tallying must not block report generation.
        }
    }

    private static StageOutcome buildStageOutcome(Path dir, int idx, int[] stats) {
        Path normalized = dir.toAbsolutePath().normalize();
        Path folderName = normalized.getFileName();
        Path parentName = normalized.getParent() == null ? null : normalized.getParent().getFileName();
        String archive = folderName != null && "allure-results".equals(folderName.toString()) && parentName != null
                ? parentName.toString()
                : (folderName == null ? "stage-" + (idx + 1) : folderName.toString());
        return new StageOutcome(
                "stage-" + (idx + 1),
                archive,
                stats[1],
                stats[2],
                stats[3],
                stats[4],
                stats[5]);
    }

    private static Path resolveDestinationDirectory(@Nullable Path outputDirectory, Path firstValidDir) {
        if (outputDirectory != null) {
            return outputDirectory.toAbsolutePath().normalize();
        }
        Path parent = firstValidDir.toAbsolutePath().normalize().getParent();
        Path base = parent == null ? Path.of("target") : parent;
        return base.resolve("allure-report");
    }

    private static String sanitizeLeafName(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return "";
        }
        String normalized = raw.trim().replace('\\', '/');
        int slash = normalized.lastIndexOf('/');
        String leaf = slash >= 0 ? normalized.substring(slash + 1) : normalized;
        return leaf.replaceAll("[\\r\\n|]", "_");
    }

    private static String escapeCell(String text) {
        return text.replace("|", "\\|").replace("\r", " ").replace("\n", " ");
    }

    private static String formatDuration(long durationMs) {
        return String.format(Locale.ROOT, "%.1fs", Math.max(0L, durationMs) / 1000.0);
    }

    private static void deleteRecursivelyQuietly(Path root) {
        if (!Files.exists(root)) {
            return;
        }
        try (Stream<Path> walk = Files.walk(root)) {
            walk.sorted(Comparator.reverseOrder()).forEach(path -> {
                try {
                    Files.deleteIfExists(path);
                } catch (IOException ignored) {
                    // Best-effort temp staging cleanup.
                }
            });
        } catch (IOException ignored) {
            // Best-effort temp staging cleanup.
        }
    }

    private static final class StagingCounters {
        int mergedFiles;
        int skippedSymlinks;
        int skippedDirectories;
        @Nullable Path firstValidDir;
        final List<StageOutcome> stages = new ArrayList<>();
    }
}
