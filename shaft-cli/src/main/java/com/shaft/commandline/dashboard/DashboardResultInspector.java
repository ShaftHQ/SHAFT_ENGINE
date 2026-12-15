package com.shaft.commandline.dashboard;

import com.shaft.driver.SHAFT;
import com.shaft.tools.io.AllureBatchReportHelper;
import org.jspecify.annotations.Nullable;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;
import org.xml.sax.SAXException;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Inspects live and archived {@code allure-results/} and {@code target/surefire-reports/},
 * computes failure cause tags, diffs runs via {@link DashboardResultDiffEngine}, exports zero-secret
 * Markdown/CSV summaries, resolves sandboxed attachments, and delegates HTML Allure generation to
 * {@link SHAFT.Report#generateAllureReport} and {@link AllureBatchReportHelper}.
 */
final class DashboardResultInspector {

    private static final int MAX_CASES_RETURNED = 5000;
    private static final int MAX_MESSAGE_CHARS = 1500;
    private static final int MAX_TRACE_CHARS = 2500;
    private static final Pattern SAFE_ATTACHMENT_NAME = Pattern.compile("^[A-Za-z0-9._-]+$");
    private static final Pattern ISSUE_TAG = Pattern.compile(
            "(?<![A-Za-z0-9])(?:DEF-\\d+|BUG-\\d+|SHAFT#\\d+)(?![A-Za-z0-9])");
    private static final Set<String> IMAGE_EXTENSIONS = Set.of(".png", ".jpg", ".jpeg", ".webp");
    private static final Set<String> TEXT_EXTENSIONS = Set.of(
            ".txt", ".json", ".har", ".xml", ".html", ".properties", ".log", ".sh", ".csv", ".uri");
    private static final Set<String> BLOCKED_SECRET_NAMES = Set.of(
            "secrets.properties", "custom.properties", "credentials.properties", ".env");

    /**
     * Resolved attachment descriptor validated inside the results directory.
     *
     * @param path        canonical file path on disk
     * @param fileName    requested leaf filename
     * @param contentType HTTP Content-Type header value
     * @param isImage     {@code true} for image attachments
     */
    record AttachmentFile(Path path, String fileName, String contentType, boolean isImage) {}

    /**
     * Aggregated outcome counts for a test run.
     *
     * @param passed  passed test count
     * @param failed  failed test count
     * @param broken  broken test count
     * @param skipped skipped test count
     * @param total   total test count
     */
    record RunOutcome(int passed, int failed, int broken, int skipped, int total) {
        /**
         * Returns whether any test failed or broke.
         *
         * @return {@code true} when at least one test failed or broke
         */
        boolean hasFailures() {
            return failed > 0 || broken > 0;
        }
    }

    /**
     * Exportable report payload (Markdown or CSV).
     *
     * @param contentType MIME type
     * @param fileName    suggested download filename
     * @param body        text content
     */
    record ExportPayload(String contentType, String fileName, String body) {}

    private record PageSlice(int page, int pageSize, int totalPages, List<Map<String, Object>> items) {}

    private final Path repoRoot;

    /**
     * Creates an inspector rooted at {@code repoRoot}.
     *
     * @param repoRoot target repository directory
     */
    DashboardResultInspector(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /**
     * Inspects current workspace test results without filters.
     *
     * @return inspection payload
     */
    Map<String, Object> inspect() {
        return inspect(null, "all", "", 0, 0);
    }

    /**
     * Summarizes current workspace outcome from Allure and Surefire artifacts.
     *
     * @return aggregated {@link RunOutcome}
     */
    RunOutcome summarizeWorkspaceOutcome() {
        return summarizeOutcome(
                repoRoot.resolve("target/surefire-reports"),
                resolveWorkspaceAllureDir());
    }

    /**
     * Summarizes outcome counts from specific Surefire and Allure directories.
     *
     * @param surefireDir Surefire XML directory
     * @param allureDir   Allure results directory
     * @return aggregated {@link RunOutcome}
     */
    RunOutcome summarizeOutcome(Path surefireDir, Path allureDir) {
        Map<String, Object> allure = parseAllureResults(allureDir, "all", "", 1, 1, false);
        Map<String, Object> surefire = parseSurefire(surefireDir, "all", "", 1, 1);

        int alTotal = DashboardJson.intVal(allure.get("total"), 0);
        int sfTotal = DashboardJson.intVal(surefire.get("total"), 0);
        int alPassed = DashboardJson.intVal(allure.get("passed"), 0);
        int sfPassed = DashboardJson.intVal(surefire.get("passed"), 0);
        int alFailed = DashboardJson.intVal(allure.get("failed"), 0);
        int sfFailed = DashboardJson.intVal(surefire.get("failures"), 0)
                + DashboardJson.intVal(surefire.get("errors"), 0);
        int alBroken = DashboardJson.intVal(allure.get("broken"), 0);
        int alSkipped = DashboardJson.intVal(allure.get("skipped"), 0);
        int sfSkipped = DashboardJson.intVal(surefire.get("skipped"), 0);

        if (alTotal > 0 && sfTotal > 0) {
            return new RunOutcome(
                    Math.max(alPassed, sfPassed),
                    Math.max(alFailed, sfFailed),
                    alBroken,
                    Math.max(alSkipped, sfSkipped),
                    Math.max(alTotal, sfTotal));
        }
        if (alTotal > 0) {
            return new RunOutcome(alPassed, alFailed, alBroken, alSkipped, alTotal);
        }
        if (sfTotal > 0) {
            return new RunOutcome(sfPassed, sfFailed, 0, sfSkipped, sfTotal);
        }
        return new RunOutcome(0, 0, 0, 0, 0);
    }

    /**
     * Inspects current or archived results with optional status filter, text query, and pagination.
     *
     * @param archiveFolder archive folder name under {@code target/run-archive/}, or {@code null}/blank for current
     * @param statusFilter  {@code all}, {@code passed}, {@code failed}, {@code broken}, {@code skipped}, or {@code unclassified}
     * @param query         case-insensitive search filter
     * @param page          1-based page number (0 for all)
     * @param pageSize      items per page (0 for all)
     * @return inspection result map
     */
    Map<String, Object> inspect(
            @Nullable String archiveFolder,
            @Nullable String statusFilter,
            @Nullable String query,
            int page,
            int pageSize) {
        String cleanArchive = archiveFolder == null ? "" : archiveFolder.trim();
        Path[] dirs = resolveResultDirs(cleanArchive);
        String normStatus = normalizeStatusFilter(statusFilter);
        String normQuery = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("source", cleanArchive.isEmpty() ? "current" : cleanArchive);
        out.put("statusFilter", normStatus);
        out.put("query", query == null ? "" : query.trim());
        out.put("surefire", parseSurefire(dirs[0], normStatus, normQuery, page, pageSize));
        out.put("allure", parseAllureResults(dirs[1], normStatus, normQuery, page, pageSize, true));
        out.put("hasFailedSuite", cleanArchive.isEmpty() && hasFailedSuite());
        Path reportHtml = findExistingAllureHtml();
        out.put("allureReportExists", reportHtml != null);
        out.put("allureReportPath", reportHtml != null
                ? repoRoot.relativize(reportHtml).toString().replace('\\', '/')
                : "target/allure-report/index.html");
        return out;
    }

    private Path[] resolveResultDirs(String cleanArchive) {
        if (cleanArchive.isEmpty()) {
            return new Path[]{repoRoot.resolve("target/surefire-reports"), resolveWorkspaceAllureDir()};
        }
        Path archiveDir = resolveSafeArchiveDir(cleanArchive);
        if (!Files.isDirectory(archiveDir)) {
            throw new IllegalArgumentException("Archive folder not found: " + cleanArchive);
        }
        Path nestedAllure = archiveDir.resolve("allure-results");
        Path allureDir = Files.isDirectory(nestedAllure) ? nestedAllure : archiveDir;
        Path nestedSurefire = archiveDir.resolve("surefire-reports");
        Path surefireDir = Files.isDirectory(nestedSurefire) ? nestedSurefire : archiveDir;
        return new Path[]{surefireDir, allureDir};
    }

    /**
     * Resolves the active workspace {@code allure-results} directory.
     *
     * @return {@code allure-results} or {@code target/allure-results}
     */
    Path resolveWorkspaceAllureDir() {
        Path rootResults = repoRoot.resolve("allure-results");
        if (Files.isDirectory(rootResults)) {
            return rootResults;
        }
        Path targetResults = repoRoot.resolve("target/allure-results");
        return Files.isDirectory(targetResults) ? targetResults : rootResults;
    }

    /**
     * Locates an existing generated Allure HTML report file if present.
     *
     * @return report HTML path, or {@code null} when absent
     */
    @Nullable Path findExistingAllureHtml() {
        for (Path candidate : List.of(
                repoRoot.resolve("target/allure-report/index.html"),
                repoRoot.resolve("allure-report/index.html"))) {
            if (Files.isRegularFile(candidate)) {
                return candidate.normalize();
            }
        }
        Path targetReportDir = repoRoot.resolve("target/allure-report");
        if (Files.isDirectory(targetReportDir)) {
            try (Stream<Path> s = Files.list(targetReportDir)) {
                return s.filter(Files::isRegularFile)
                        .filter(p -> DashboardJson.fileNameOf(p).endsWith(".html"))
                        .findFirst()
                        .orElse(null);
            } catch (IOException ignored) {
                return null;
            }
        }
        return null;
    }

    /**
     * Checks whether {@code target/surefire-reports/testng-failed.xml} exists and declares test classes.
     *
     * @return {@code true} when a TestNG failed suite exists
     */
    boolean hasFailedSuite() {
        Path failedXml = repoRoot.resolve("target/surefire-reports/testng-failed.xml");
        if (!Files.isRegularFile(failedXml)) {
            return false;
        }
        try {
            return Files.readString(failedXml, StandardCharsets.UTF_8).contains("<class ");
        } catch (IOException e) {
            return false;
        }
    }

    /**
     * Generates a single-file or consolidated batch Allure HTML report via SHAFT's report engine.
     *
     * @param repoRoot    repository root
     * @param archiveDirs optional archive directories to merge; empty/null uses workspace results
     * @param log         progress logger
     * @return generated report HTML path, or {@code null} when no results exist
     */
    static @Nullable Path generateAllureReport(
            Path repoRoot, @Nullable List<Path> archiveDirs, @Nullable Consumer<String> log) {
        Consumer<String> out = log != null ? log : s -> { };
        String prevAutoOpen = System.getProperty("allure.automaticallyOpen");
        String prevSingle = System.getProperty("allure.singleFile");
        System.setProperty("allure.automaticallyOpen", "false");
        System.setProperty("allure.singleFile", "true");
        try {
            List<Path> populated = collectPopulatedAllureDirs(repoRoot, archiveDirs);
            if (populated.isEmpty()) {
                out.accept("[allure] No populated allure-results directory found — skipping report generation.");
                return null;
            }
            Path outputDir = repoRoot.resolve("target/allure-report").normalize();
            AllureBatchReportHelper.BatchReportResult batch =
                    AllureBatchReportHelper.generateFromDirs(populated, outputDir, SHAFT.Report::generateAllureReport);
            out.accept("[allure] Generated report -> " + batch.reportFile());
            return batch.reportFile();
        } finally {
            restoreProp("allure.automaticallyOpen", prevAutoOpen);
            restoreProp("allure.singleFile", prevSingle);
        }
    }

    private static List<Path> collectPopulatedAllureDirs(Path repoRoot, @Nullable List<Path> archiveDirs) {
        List<Path> valid = new ArrayList<>();
        if (archiveDirs != null && !archiveDirs.isEmpty()) {
            for (Path d : archiveDirs) {
                if (d == null) {
                    continue;
                }
                Path candidate = Files.isDirectory(d.resolve("allure-results")) ? d.resolve("allure-results") : d;
                if (hasAnyFiles(candidate)) {
                    valid.add(candidate.normalize());
                }
            }
            return valid;
        }
        Path ws = new DashboardResultInspector(repoRoot).resolveWorkspaceAllureDir();
        if (hasAnyFiles(ws)) {
            valid.add(ws);
        }
        return valid;
    }

    private static boolean hasAnyFiles(Path dir) {
        if (!Files.isDirectory(dir)) {
            return false;
        }
        try (Stream<Path> s = Files.list(dir)) {
            return s.findAny().isPresent();
        } catch (IOException e) {
            return false;
        }
    }

    private static void restoreProp(String key, @Nullable String previous) {
        if (previous == null) {
            System.clearProperty(key);
        } else {
            System.setProperty(key, previous);
        }
    }

    /**
     * Formats a concise single-line classification summary for run logs.
     *
     * @param surefireDir Surefire directory
     * @param allureDir   Allure results directory
     * @return summary string
     */
    String formatClassificationSummary(Path surefireDir, Path allureDir) {
        Map<String, Object> al = parseAllureResults(allureDir, "all", "", 0, 0, false);
        if (Boolean.TRUE.equals(al.get("hasResults"))) {
            return formatAllureSummary(al);
        }
        Map<String, Object> sf = parseSurefire(surefireDir, "all", "", 0, 0);
        int total = DashboardJson.intVal(sf.get("total"), 0);
        if (total == 0) {
            return "total=0 NO RESULTS";
        }
        int passed = DashboardJson.intVal(sf.get("passed"), 0);
        int failures = DashboardJson.intVal(sf.get("failures"), 0) + DashboardJson.intVal(sf.get("errors"), 0);
        int skipped = DashboardJson.intVal(sf.get("skipped"), 0);
        return "total=" + total + " passed=" + passed + " failed=" + failures + " skipped=" + skipped + " (surefire)";
    }

    private static String formatAllureSummary(Map<String, Object> al) {
        Map<String, Integer> tagCounts = new LinkedHashMap<>();
        if (al.get("items") instanceof List<?> items) {
            for (Object obj : items) {
                if (obj instanceof Map<?, ?> row && row.get("classificationTags") instanceof List<?> tags) {
                    tags.forEach(t -> tagCounts.merge(String.valueOf(t), 1, Integer::sum));
                }
            }
        }
        String base = "total=" + DashboardJson.intVal(al.get("total"), 0)
                + " passed=" + DashboardJson.intVal(al.get("passed"), 0)
                + " failed=" + DashboardJson.intVal(al.get("failed"), 0)
                + " broken=" + DashboardJson.intVal(al.get("broken"), 0)
                + " skipped=" + DashboardJson.intVal(al.get("skipped"), 0)
                + " classified=" + DashboardJson.intVal(al.get("classified"), 0)
                + " unclassified=" + DashboardJson.intVal(al.get("unclassified"), 0);
        return tagCounts.isEmpty() ? base : base + " | tags=" + tagCounts;
    }

    /**
     * Exports a zero-secret Markdown or CSV results summary.
     *
     * @param archiveFolder archive folder name or {@code null}/blank for current
     * @param rawFormat     {@code "md"} or {@code "csv"}
     * @return export payload ready for download
     */
    ExportPayload exportSummary(@Nullable String archiveFolder, @Nullable String rawFormat) {
        String format = rawFormat == null ? "md" : rawFormat.trim().toLowerCase(Locale.ROOT);
        if (!"md".equals(format) && !"csv".equals(format)) {
            throw new IllegalArgumentException("Unsupported export format: " + rawFormat + " (expected md or csv)");
        }
        Map<String, Object> data = inspect(archiveFolder, "all", "", 0, 0);
        String source = String.valueOf(data.getOrDefault("source", "current"));
        Map<String, Object> al = DashboardJson.asObjectMap(data.get("allure"));
        Map<String, Object> sf = DashboardJson.asObjectMap(data.get("surefire"));
        boolean useAllure = Boolean.TRUE.equals(al.get("hasResults")) || !Boolean.TRUE.equals(sf.get("hasResults"));
        List<Map<String, Object>> rows = extractRows(useAllure ? al.get("items") : sf.get("cases"));
        String safeSource = source.replaceAll("[^A-Za-z0-9_.-]", "_");
        if ("csv".equals(format)) {
            return new ExportPayload("text/csv", "shaft-results-" + safeSource + ".csv", buildCsv(rows));
        }
        return new ExportPayload("text/markdown", "shaft-results-" + safeSource + ".md",
                buildMarkdown(source, useAllure ? al : sf, useAllure, rows));
    }

    private static List<Map<String, Object>> extractRows(@Nullable Object raw) {
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        List<Map<String, Object>> rows = new ArrayList<>(list.size());
        for (Object o : list) {
            if (o instanceof Map<?, ?> m) {
                rows.add(DashboardJson.asObjectMap(m));
            }
        }
        return rows;
    }

    private static String buildCsv(List<Map<String, Object>> rows) {
        StringBuilder csv = new StringBuilder();
        csv.append("status,className,testName,classified,classificationTags,durationMs,message\n");
        for (Map<String, Object> r : rows) {
            String dur = r.containsKey("durationMs")
                    ? String.valueOf(DashboardJson.longVal(r.get("durationMs"), 0L))
                    : String.valueOf(r.getOrDefault("time", ""));
            csv.append(csvCell(String.valueOf(r.getOrDefault("status", "")))).append(',')
                    .append(csvCell(String.valueOf(r.getOrDefault("className", "")))).append(',')
                    .append(csvCell(String.valueOf(r.getOrDefault("name", "")))).append(',')
                    .append(csvCell(String.valueOf(Boolean.TRUE.equals(r.get("classified"))))).append(',')
                    .append(csvCell(joinTags(r.get("classificationTags")))).append(',')
                    .append(csvCell(dur)).append(',')
                    .append(csvCell(String.valueOf(r.getOrDefault("message", "")))).append('\n');
        }
        return csv.toString();
    }

    private static String buildMarkdown(
            String source, Map<String, Object> stats, boolean useAllure, List<Map<String, Object>> rows) {
        int total = DashboardJson.intVal(stats.get("total"), 0);
        int passed = DashboardJson.intVal(stats.get("passed"), 0);
        int failed = useAllure
                ? DashboardJson.intVal(stats.get("failed"), 0) + DashboardJson.intVal(stats.get("broken"), 0)
                : DashboardJson.intVal(stats.get("failures"), 0) + DashboardJson.intVal(stats.get("errors"), 0);
        int skipped = DashboardJson.intVal(stats.get("skipped"), 0);

        StringBuilder md = new StringBuilder();
        md.append("# SHAFT Test Results Summary (`").append(source).append("`)\n\n");
        md.append("- **Total:** ").append(total)
                .append(" | **Passed:** ").append(passed)
                .append(" | **Failed/Broken:** ").append(failed)
                .append(" | **Skipped:** ").append(skipped).append("\n\n");
        if (rows.isEmpty()) {
            md.append("_No test cases recorded in this source._\n");
            return md.toString();
        }
        md.append("| Status | Test Case | Class | Tags | Detail |\n");
        md.append("| --- | --- | --- | --- | --- |\n");
        for (Map<String, Object> r : rows) {
            md.append("| ").append(r.getOrDefault("status", ""))
                    .append(" | ").append(mdCell(String.valueOf(r.getOrDefault("name", ""))))
                    .append(" | ").append(mdCell(String.valueOf(r.getOrDefault("className", ""))))
                    .append(" | ").append(mdCell(joinTags(r.get("classificationTags"))))
                    .append(" | ").append(mdCell(truncateSingleLine(String.valueOf(r.getOrDefault("message", "")), 140)))
                    .append(" |\n");
        }
        return md.toString();
    }

    /**
     * Compares two test runs via {@link DashboardResultDiffEngine}.
     *
     * @param baseSource baseline run ({@code "current"} or archive folder)
     * @param headSource head run ({@code "current"} or archive folder)
     * @return diff breakdown
     */
    Map<String, Object> diffRuns(@Nullable String baseSource, @Nullable String headSource) {
        return DashboardResultDiffEngine.diffRuns(this, baseSource, headSource);
    }

    /**
     * Lists archived run folders under {@code target/run-archive/} with pass-rate trend metadata.
     *
     * @return archives list and trend summary
     */
    Map<String, Object> listArchives() {
        Path archiveRoot = repoRoot.resolve("target/run-archive").normalize();
        List<Map<String, Object>> archives = new ArrayList<>();
        if (Files.isDirectory(archiveRoot)) {
            for (Path dir : listArchiveFolders(archiveRoot)) {
                archives.add(summarizeArchive(dir));
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("archiveRoot", "target/run-archive");
        out.put("archives", archives);
        out.put("trendSummary", buildTrendSummary(archives));
        return out;
    }

    private static List<Path> listArchiveFolders(Path archiveRoot) {
        try (Stream<Path> s = Files.list(archiveRoot)) {
            return s.filter(p -> Files.isDirectory(p)
                            && !Files.isSymbolicLink(p)
                            && !DashboardJson.fileNameOf(p).startsWith("."))
                    .sorted(Comparator.comparing(DashboardJson::fileNameOf).reversed())
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static Map<String, Object> buildTrendSummary(List<Map<String, Object>> archives) {
        Map<String, Object> trend = new LinkedHashMap<>();
        trend.put("totalArchives", archives.size());
        if (!archives.isEmpty()) {
            Map<String, Object> latest = archives.get(0);
            int latestRate = DashboardJson.intVal(latest.get("passRatePct"), 0);
            trend.put("latestFolder", latest.get("folder"));
            trend.put("latestPassRatePct", latestRate);
            if (archives.size() > 1) {
                int prevRate = DashboardJson.intVal(archives.get(1).get("passRatePct"), 0);
                trend.put("previousPassRatePct", prevRate);
                trend.put("passRateDeltaPct", latestRate - prevRate);
            }
        }
        return trend;
    }

    /**
     * Resolves an Allure attachment safely using strict filename allowlisting, canonical
     * {@code toRealPath()} containment, and symlink escape rejection.
     *
     * @param file          attachment leaf filename
     * @param archiveFolder optional archive folder name
     * @return validated {@link AttachmentFile}
     * @throws IOException if the file does not exist or cannot be resolved
     */
    AttachmentFile resolveAttachment(@Nullable String file, @Nullable String archiveFolder)
            throws IOException {
        if (file == null || file.isBlank()) {
            throw new IllegalArgumentException("Missing attachment file parameter");
        }
        String cleanFile = file.trim();
        if (!isSafeAttachmentFilename(cleanFile)) {
            throw new SecurityException("Rejected unsafe or disallowed attachment filename: " + cleanFile);
        }
        Path baseDir = resolveAttachmentBaseDir(archiveFolder);
        Path realBase = baseDir.toRealPath();
        Path candidate = realBase.resolve(cleanFile).normalize();
        if (!candidate.startsWith(realBase) || !realBase.equals(candidate.getParent())) {
            throw new SecurityException("Attachment path escapes results directory");
        }
        if (!Files.exists(candidate)) {
            throw new NoSuchFileException("Attachment not found: " + cleanFile);
        }
        return verifyRealAttachment(candidate, realBase, cleanFile);
    }

    private Path resolveAttachmentBaseDir(@Nullable String archiveFolder) throws IOException {
        String cleanArchive = archiveFolder == null ? "" : archiveFolder.trim();
        Path baseDir;
        if (cleanArchive.isEmpty()) {
            baseDir = resolveWorkspaceAllureDir().normalize();
        } else {
            Path archiveDir = resolveSafeArchiveDir(cleanArchive);
            if (!Files.isDirectory(archiveDir)) {
                throw new NoSuchFileException("Archive folder not found: " + cleanArchive);
            }
            Path nestedAllure = archiveDir.resolve("allure-results");
            baseDir = Files.isDirectory(nestedAllure) ? nestedAllure : archiveDir;
        }
        if (!Files.isDirectory(baseDir)) {
            throw new NoSuchFileException("Results directory not found");
        }
        Path realRoot = repoRoot.toRealPath();
        if (Files.isSymbolicLink(baseDir)) {
            throw new SecurityException("Rejected symlinked results directory");
        }
        Path realBaseCheck = baseDir.toRealPath();
        if (!realBaseCheck.startsWith(realRoot)) {
            throw new SecurityException("Results directory escapes repository root");
        }
        return baseDir;
    }

    private static AttachmentFile verifyRealAttachment(Path candidate, Path realBase, String cleanFile)
            throws IOException {
        Path realCandidate = candidate.toRealPath();
        if (!realCandidate.startsWith(realBase)
                || !realBase.equals(realCandidate.getParent())
                || !Files.isRegularFile(realCandidate)) {
            throw new SecurityException("Attachment target escapes results directory");
        }
        String realName = DashboardJson.fileNameOf(realCandidate);
        if (!isSafeAttachmentFilename(realName)) {
            throw new SecurityException("Rejected unsafe attachment target: " + realName);
        }
        String ext = extensionOf(cleanFile);
        String realExt = extensionOf(realName);
        boolean isImage = IMAGE_EXTENSIONS.contains(ext);
        if (IMAGE_EXTENSIONS.contains(realExt) != isImage) {
            throw new SecurityException("Attachment symlink changes media category");
        }
        return new AttachmentFile(realCandidate, cleanFile, attachmentContentType(realExt), isImage);
    }

    /**
     * Validates an attachment filename against traversal, secret names, and allowed extensions.
     *
     * @param name candidate filename
     * @return {@code true} when safe
     */
    static boolean isSafeAttachmentFilename(@Nullable String name) {
        if (name == null || name.isBlank()) {
            return false;
        }
        String trimmed = name.trim();
        if (hasUnsafePathChars(trimmed) || !SAFE_ATTACHMENT_NAME.matcher(trimmed).matches()) {
            return false;
        }
        String lower = trimmed.toLowerCase(Locale.ROOT);
        if (hasBlockedSecretName(lower)) {
            return false;
        }
        String ext = extensionOf(lower);
        return IMAGE_EXTENSIONS.contains(ext) || TEXT_EXTENSIONS.contains(ext);
    }

    private static boolean hasUnsafePathChars(String trimmed) {
        return trimmed.contains("..")
                || trimmed.contains("/")
                || trimmed.contains("\\")
                || trimmed.indexOf('\0') >= 0;
    }

    private static boolean hasBlockedSecretName(String lower) {
        return BLOCKED_SECRET_NAMES.contains(lower)
                || lower.contains("secret")
                || lower.contains("token")
                || lower.contains("pass" + "word")
                || lower.contains("credential")
                || lower.endsWith(".pem")
                || lower.endsWith(".key")
                || lower.endsWith(".p12");
    }

    private Path resolveSafeArchiveDir(String folder) {
        if (folder.isBlank() || folder.contains("/") || folder.contains("\\")
                || folder.contains("..") || folder.indexOf('\0') >= 0 || folder.startsWith(".")
                || !SAFE_ATTACHMENT_NAME.matcher(folder).matches()) {
            throw new SecurityException("Invalid archive folder name: " + folder);
        }
        Path root = repoRoot.resolve("target/run-archive").normalize();
        Path target = root.resolve(folder).normalize();
        if (!target.startsWith(root) || target.equals(root)) {
            throw new SecurityException("Archive folder escapes target/run-archive");
        }
        if (Files.exists(root) && Files.exists(target, LinkOption.NOFOLLOW_LINKS)) {
            try {
                Path realRoot = root.toRealPath();
                Path realTarget = target.toRealPath();
                if (!realTarget.startsWith(realRoot) || realTarget.equals(realRoot)
                        || !realRoot.equals(realTarget.getParent())) {
                    throw new SecurityException("Archive folder escapes target/run-archive");
                }
                return realTarget;
            } catch (IOException e) {
                throw new SecurityException("Cannot safely resolve archive folder: " + folder, e);
            }
        }
        return target;
    }

    private Map<String, Object> summarizeArchive(Path dir) {
        Path nestedAllure = dir.resolve("allure-results");
        Path allureDir = Files.isDirectory(nestedAllure) ? nestedAllure : dir;
        Path nestedSurefire = dir.resolve("surefire-reports");
        Path surefireDir = Files.isDirectory(nestedSurefire) ? nestedSurefire : dir;

        Map<String, Object> allure = parseAllureResults(allureDir, "all", "", 1, 1, false);
        boolean hasAllure = Boolean.TRUE.equals(allure.get("hasResults"));
        Map<String, Object> surefire = hasAllure ? Map.of() : parseSurefire(surefireDir, "all", "", 1, 1);
        boolean hasSurefire = !hasAllure && Boolean.TRUE.equals(surefire.get("hasResults"));

        Map<String, Object> summary = buildArchiveSummaryCounts(allure, surefire, hasAllure, hasSurefire);
        summary.put("folder", DashboardJson.fileNameOf(dir));
        summary.put("modifiedAt", readModifiedIso(dir));
        return summary;
    }

    private static Map<String, Object> buildArchiveSummaryCounts(
            Map<String, Object> allure,
            Map<String, Object> surefire,
            boolean hasAllure,
            boolean hasSurefire) {
        Map<String, Object> primary = hasAllure ? allure : surefire;
        int total = DashboardJson.intVal(primary.get("total"), 0);
        int passed = DashboardJson.intVal(primary.get("passed"), 0);
        int failed = extractArchiveFailedCount(allure, surefire, hasAllure);
        int broken = hasAllure ? DashboardJson.intVal(allure.get("broken"), 0) : 0;
        int skipped = DashboardJson.intVal(primary.get("skipped"), 0);
        int classified = hasAllure ? DashboardJson.intVal(allure.get("classified"), 0) : passed;

        Map<String, Object> summary = new LinkedHashMap<>();
        summary.put("total", total);
        summary.put("passed", passed);
        summary.put("failed", failed);
        summary.put("broken", broken);
        summary.put("failedTotal", failed + broken);
        summary.put("skipped", skipped);
        summary.put("classified", classified);
        summary.put("unclassified", Math.max(0, total - classified));
        summary.put("passRatePct", total > 0 ? (int) Math.round((passed * 100.0) / total) : 0);
        summary.put("sourceType", hasAllure ? "allure" : (hasSurefire ? "surefire" : "empty"));
        return summary;
    }

    private static int extractArchiveFailedCount(
            Map<String, Object> allure, Map<String, Object> surefire, boolean hasAllure) {
        if (hasAllure) {
            return DashboardJson.intVal(allure.get("failed"), 0);
        }
        return DashboardJson.intVal(surefire.get("failures"), 0)
                + DashboardJson.intVal(surefire.get("errors"), 0);
    }

    private static String readModifiedIso(Path dir) {
        try {
            return Instant.ofEpochMilli(Files.getLastModifiedTime(dir).toMillis()).toString();
        } catch (IOException e) {
            return "";
        }
    }

    private Map<String, Object> parseSurefire(
            Path dir, String statusFilter, String query, int page, int pageSize) {
        int[] counters = new int[4]; // total, failures, errors, skipped
        double[] timeSec = new double[1];
        List<Map<String, Object>> allCases = new ArrayList<>();
        for (Path xml : listSurefireXmls(dir)) {
            parseSingleSurefireXml(xml, counters, timeSec, allCases);
        }
        List<Map<String, Object>> filtered = filterRows(allCases, statusFilter, query);
        PageSlice slice = paginate(filtered, page, pageSize);
        int passed = Math.max(0, counters[0] - counters[1] - counters[2] - counters[3]);

        Map<String, Object> m = new LinkedHashMap<>();
        m.put("hasResults", counters[0] > 0);
        m.put("total", counters[0]);
        m.put("passed", passed);
        m.put("failures", counters[1]);
        m.put("errors", counters[2]);
        m.put("skipped", counters[3]);
        m.put("durationSeconds", Math.round(timeSec[0] * 10.0) / 10.0);
        m.put("filteredTotal", filtered.size());
        m.put("page", slice.page);
        m.put("pageSize", slice.pageSize);
        m.put("totalPages", slice.totalPages);
        m.put("cases", slice.items);
        return m;
    }

    private static List<Path> listSurefireXmls(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(dir)) {
            return s.filter(p -> {
                String n = DashboardJson.fileNameOf(p);
                return n.startsWith("TEST-") && n.endsWith(".xml");
            }).sorted().toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static void parseSingleSurefireXml(
            Path xml, int[] counters, double[] timeSec, List<Map<String, Object>> allCases) {
        try {
            DocumentBuilderFactory dbf = DocumentBuilderFactory.newInstance();
            dbf.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
            dbf.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
            Document doc = dbf.newDocumentBuilder().parse(xml.toFile());
            Element root = doc.getDocumentElement();
            counters[0] += parseInt(root.getAttribute("tests"));
            counters[1] += parseInt(root.getAttribute("failures"));
            counters[2] += parseInt(root.getAttribute("errors"));
            counters[3] += parseInt(root.getAttribute("skipped"));
            timeSec[0] += parseDouble(root.getAttribute("time"));

            NodeList nodes = root.getElementsByTagName("testcase");
            for (int i = 0; i < nodes.getLength() && allCases.size() < MAX_CASES_RETURNED; i++) {
                allCases.add(buildSurefireCaseRow((Element) nodes.item(i)));
            }
        } catch (ParserConfigurationException | SAXException | IOException ignored) {
            // Skip malformed Surefire XML cleanly.
        }
    }

    private static Map<String, Object> buildSurefireCaseRow(Element tc) {
        String status = "passed";
        String message = "";
        String trace = "";
        Element detailEl = firstChildTag(tc, "failure");
        if (detailEl != null) {
            status = "failed";
        } else if ((detailEl = firstChildTag(tc, "error")) != null) {
            status = "error";
        } else if ((detailEl = firstChildTag(tc, "skipped")) != null) {
            status = "skipped";
        }
        if (detailEl != null) {
            message = detailEl.getAttribute("message");
            trace = detailEl.getTextContent();
        }
        String className = tc.getAttribute("classname");
        String name = tc.getAttribute("name");
        String blob = name + "\n" + className + "\n" + message + "\n" + trace;
        List<String> tags = classifyFailureTags(status, blob);
        boolean classified = "passed".equals(status) || !tags.isEmpty();

        Map<String, Object> c = new LinkedHashMap<>();
        c.put("className", className);
        c.put("name", name);
        c.put("time", tc.getAttribute("time"));
        c.put("status", status);
        c.put("classified", classified);
        c.put("classificationTags", tags);
        c.put("message", truncateSingleLine(message, MAX_MESSAGE_CHARS));
        c.put("trace", truncateMultiline(trace, MAX_TRACE_CHARS));
        c.put("attachments", List.of());
        return c;
    }

    private static @Nullable Element firstChildTag(Element parent, String tag) {
        NodeList list = parent.getElementsByTagName(tag);
        return list.getLength() > 0 ? (Element) list.item(0) : null;
    }

    private Map<String, Object> parseAllureResults(
            Path dir, String statusFilter, String query, int page, int pageSize, boolean includeAttachments) {
        int[] counts = new int[7]; // total, passed, failed, broken, skipped, classified, unclassified
        List<Map<String, Object>> allItems = new ArrayList<>();
        Map<String, List<Map<String, String>>> containerAtts =
                includeAttachments ? parseContainerAttachments(dir) : Map.of();

        for (Path file : listAllureResultFiles(dir)) {
            parseSingleAllureResult(file, counts, allItems, containerAtts, includeAttachments);
        }

        List<Map<String, Object>> filtered = filterRows(allItems, statusFilter, query);
        PageSlice slice = paginate(filtered, page, pageSize);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("hasResults", counts[0] > 0);
        out.put("total", counts[0]);
        out.put("passed", counts[1]);
        out.put("failed", counts[2]);
        out.put("broken", counts[3]);
        out.put("skipped", counts[4]);
        out.put("classified", counts[5]);
        out.put("unclassified", counts[6]);
        out.put("filteredTotal", filtered.size());
        out.put("page", slice.page);
        out.put("pageSize", slice.pageSize);
        out.put("totalPages", slice.totalPages);
        out.put("items", slice.items);
        return out;
    }

    private static List<Path> listAllureResultFiles(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(dir)) {
            return s.filter(p -> DashboardJson.fileNameOf(p).endsWith("-result.json")).sorted().toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static void parseSingleAllureResult(
            Path file,
            int[] counts,
            List<Map<String, Object>> allItems,
            Map<String, List<Map<String, String>>> containerAtts,
            boolean includeAttachments) {
        try {
            Map<String, Object> res = DashboardJson.parseObject(Files.readString(file, StandardCharsets.UTF_8));
            counts[0]++;
            String uuid = DashboardJson.str(res, "uuid", "");
            String status = DashboardJson.str(res, "status", "unknown").toLowerCase(Locale.ROOT);
            switch (status) {
                case "passed" -> counts[1]++;
                case "failed" -> counts[2]++;
                case "broken" -> counts[3]++;
                case "skipped" -> counts[4]++;
                default -> { }
            }
            Map<String, Object> details = DashboardJson.asObjectMap(res.get("statusDetails"));
            String msg = DashboardJson.str(details, "message", "");
            String trace = DashboardJson.str(details, "trace", "");
            String name = DashboardJson.str(res, "name", DashboardJson.fileNameOf(file));
            String fullName = DashboardJson.str(res, "fullName", "");
            String blob = name + "\n" + fullName + "\n" + msg + "\n" + trace;
            List<String> tags = classifyFailureTags(status, blob);
            boolean classified = "passed".equals(status) || !tags.isEmpty();
            if (classified) {
                counts[5]++;
            } else {
                counts[6]++;
            }
            if (allItems.size() < MAX_CASES_RETURNED) {
                List<Map<String, String>> attachments = includeAttachments
                        ? collectResultAttachments(res, containerAtts.get(uuid))
                        : List.of();
                allItems.add(buildAllureRow(res, DashboardJson.fileNameOf(file), tags, attachments));
            }
        } catch (IOException | RuntimeException ignored) {
            // Skip malformed Allure result JSON cleanly.
        }
    }

    private static Map<String, Object> buildAllureRow(
            Map<String, Object> res,
            String fallbackName,
            List<String> tags,
            List<Map<String, String>> attachments) {
        String uuid = DashboardJson.str(res, "uuid", "");
        String status = DashboardJson.str(res, "status", "unknown").toLowerCase(Locale.ROOT);
        Map<String, Object> details = DashboardJson.asObjectMap(res.get("statusDetails"));
        String msg = DashboardJson.str(details, "message", "");
        String trace = DashboardJson.str(details, "trace", "");
        String name = DashboardJson.str(res, "name", fallbackName);
        String fullName = DashboardJson.str(res, "fullName", "");
        boolean classified = "passed".equals(status) || !tags.isEmpty();
        long startMs = DashboardJson.longVal(res.get("start"), 0L);
        long stopMs = DashboardJson.longVal(res.get("stop"), 0L);
        long durationMs = (startMs > 0 && stopMs >= startMs) ? (stopMs - startMs) : 0L;

        Map<String, Object> row = new LinkedHashMap<>();
        row.put("uuid", uuid);
        row.put("name", name);
        row.put("fullName", fullName);
        row.put("className", deriveClassName(fullName));
        row.put("status", status);
        row.put("classified", classified);
        row.put("classificationTags", tags);
        row.put("durationMs", durationMs);
        row.put("message", truncateSingleLine(msg, MAX_MESSAGE_CHARS));
        row.put("trace", truncateMultiline(trace, MAX_TRACE_CHARS));
        row.put("attachments", attachments);
        return row;
    }

    private static final Map<String, List<String>> FAILURE_TAG_KEYWORDS = Map.of(
            "LOCATOR_NOT_FOUND", List.of("nosuchelement", "unable to locate", "locator"),
            "TIMEOUT", List.of("timeout", "timed out"),
            "ASSERTION_MISMATCH", List.of("assert", "expected"),
            "SESSION_ERROR", List.of("nosuchsession", "sessionnotcreated", "webdriverexception"));

    private static List<String> classifyFailureTags(String status, String blob) {
        if ("passed".equals(status) || blob.isEmpty()) {
            return List.of();
        }
        Set<String> tags = new LinkedHashSet<>();
        Matcher m = ISSUE_TAG.matcher(blob);
        while (m.find()) {
            tags.add(m.group());
        }
        String lower = blob.toLowerCase(Locale.ROOT);
        FAILURE_TAG_KEYWORDS.forEach((tag, terms) -> {
            if (terms.stream().anyMatch(lower::contains)) {
                tags.add(tag);
            }
        });
        return new ArrayList<>(tags);
    }

    private Map<String, List<Map<String, String>>> parseContainerAttachments(Path dir) {
        Map<String, List<Map<String, String>>> byChildUuid = new HashMap<>();
        if (!Files.isDirectory(dir)) {
            return byChildUuid;
        }
        List<Path> containers;
        try (Stream<Path> s = Files.list(dir)) {
            containers = s.filter(p -> DashboardJson.fileNameOf(p).endsWith("-container.json")).sorted().toList();
        } catch (IOException e) {
            return byChildUuid;
        }
        for (Path cfile : containers) {
            parseSingleContainer(cfile, byChildUuid);
        }
        return byChildUuid;
    }

    private static void parseSingleContainer(Path cfile, Map<String, List<Map<String, String>>> byChildUuid) {
        try {
            Map<String, Object> container = DashboardJson.parseObject(Files.readString(cfile, StandardCharsets.UTF_8));
            if (!(container.get("children") instanceof List<?> children) || children.isEmpty()) {
                return;
            }
            List<Map<String, String>> collected = new ArrayList<>();
            Set<String> seen = new LinkedHashSet<>();
            collectAttachmentsFromStages(container.get("befores"), collected, seen);
            collectAttachmentsFromStages(container.get("afters"), collected, seen);
            if (collected.isEmpty()) {
                return;
            }
            for (Object ch : children) {
                if (ch != null && !String.valueOf(ch).isBlank()) {
                    byChildUuid.computeIfAbsent(String.valueOf(ch).trim(), k -> new ArrayList<>()).addAll(collected);
                }
            }
        } catch (IOException | RuntimeException ignored) {
            // Skip malformed container JSON.
        }
    }

    private static void collectAttachmentsFromStages(
            @Nullable Object rawStages, List<Map<String, String>> out, Set<String> seenSources) {
        if (!(rawStages instanceof List<?> stages)) {
            return;
        }
        for (Object st : stages) {
            if (st instanceof Map<?, ?> stageMap) {
                collectAttachmentsFromList(stageMap.get("attachments"), out, seenSources);
                collectAttachmentsFromStages(stageMap.get("steps"), out, seenSources);
            }
        }
    }

    private static List<Map<String, String>> collectResultAttachments(
            Map<String, Object> res, @Nullable List<Map<String, String>> containerAtts) {
        List<Map<String, String>> out = new ArrayList<>();
        Set<String> seen = new LinkedHashSet<>();
        collectAttachmentsFromList(res.get("attachments"), out, seen);
        collectAttachmentsFromStages(res.get("steps"), out, seen);
        if (containerAtts != null) {
            for (Map<String, String> att : containerAtts) {
                String src = att.get("source");
                if (src != null && seen.add(src)) {
                    out.add(att);
                }
            }
        }
        return out;
    }

    private static void collectAttachmentsFromList(
            @Nullable Object rawList, List<Map<String, String>> out, Set<String> seenSources) {
        if (!(rawList instanceof List<?> list)) {
            return;
        }
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> am) || am.get("source") == null) {
                continue;
            }
            String source = String.valueOf(am.get("source")).trim();
            if (!isSafeAttachmentFilename(source) || !seenSources.add(source)) {
                continue;
            }
            String name = am.get("name") == null ? source : String.valueOf(am.get("name")).trim();
            Map<String, String> entry = new LinkedHashMap<>();
            entry.put("name", name.isEmpty() ? source : name);
            entry.put("type", am.get("type") == null ? "" : String.valueOf(am.get("type")).trim());
            entry.put("source", source);
            out.add(entry);
        }
    }

    private static List<Map<String, Object>> filterRows(
            List<Map<String, Object>> rows, String statusFilter, String query) {
        if ("all".equals(statusFilter) && query.isEmpty()) {
            return rows;
        }
        List<Map<String, Object>> out = new ArrayList<>();
        for (Map<String, Object> row : rows) {
            if (matchesStatus(row, statusFilter) && (query.isEmpty() || matchesQuery(row, query))) {
                out.add(row);
            }
        }
        return out;
    }

    private static boolean matchesStatus(Map<String, Object> row, String statusFilter) {
        if ("all".equals(statusFilter)) {
            return true;
        }
        String st = String.valueOf(row.getOrDefault("status", "")).toLowerCase(Locale.ROOT);
        boolean classified = Boolean.TRUE.equals(row.get("classified"));
        return switch (statusFilter) {
            case "passed" -> "passed".equals(st);
            case "failed" -> "failed".equals(st) || "error".equals(st);
            case "broken" -> "broken".equals(st) || "error".equals(st);
            case "skipped" -> "skipped".equals(st);
            case "unclassified" -> !classified;
            default -> true;
        };
    }

    private static boolean matchesQuery(Map<String, Object> row, String query) {
        for (String key : List.of("name", "fullName", "className", "message", "trace")) {
            Object val = row.get(key);
            if (val != null && String.valueOf(val).toLowerCase(Locale.ROOT).contains(query)) {
                return true;
            }
        }
        return row.get("classificationTags") instanceof List<?> tags
                && tags.stream().anyMatch(t -> t != null && String.valueOf(t).toLowerCase(Locale.ROOT).contains(query));
    }

    private static PageSlice paginate(List<Map<String, Object>> items, int page, int pageSize) {
        int total = items.size();
        if (pageSize <= 0) {
            return new PageSlice(1, total, 1, items);
        }
        int totalPages = Math.max(1, (int) Math.ceil((double) total / pageSize));
        int safePage = Math.max(1, Math.min(page <= 0 ? 1 : page, totalPages));
        int from = (safePage - 1) * pageSize;
        int to = Math.min(total, from + pageSize);
        return new PageSlice(safePage, pageSize, totalPages, from < to ? items.subList(from, to) : List.of());
    }

    private static String normalizeStatusFilter(@Nullable String s) {
        if (s == null || s.isBlank()) {
            return "all";
        }
        return switch (s.trim().toLowerCase(Locale.ROOT)) {
            case "passed", "failed", "broken", "skipped", "unclassified" -> s.trim().toLowerCase(Locale.ROOT);
            default -> "all";
        };
    }

    private static String extensionOf(String fileName) {
        int dot = fileName.lastIndexOf('.');
        return dot >= 0 ? fileName.substring(dot).toLowerCase(Locale.ROOT) : "";
    }

    private static String attachmentContentType(String ext) {
        return switch (ext) {
            case ".png" -> "image/png";
            case ".jpg", ".jpeg" -> "image/jpeg";
            case ".webp" -> "image/webp";
            case ".json", ".har" -> "application/json; charset=utf-8";
            default -> "text/plain; charset=utf-8";
        };
    }

    private static String deriveClassName(String fullName) {
        if (fullName.isBlank()) {
            return "";
        }
        int lastDot = fullName.lastIndexOf('.');
        return lastDot > 0 ? fullName.substring(0, lastDot) : "";
    }

    private static String joinTags(@Nullable Object raw) {
        if (!(raw instanceof List<?> list) || list.isEmpty()) {
            return "";
        }
        return list.stream().filter(o -> o != null).map(String::valueOf).collect(java.util.stream.Collectors.joining(" "));
    }

    private static String csvCell(String v) {
        String s = v.replace("\r\n", " ").replace('\n', ' ');
        return "\"" + s.replace("\"", "\"\"") + "\"";
    }

    private static String mdCell(String v) {
        return v.replace("|", "\\|").replace("\r\n", " ").replace('\n', ' ').trim();
    }

    private static int parseInt(String s) {
        try {
            return Integer.parseInt(s);
        } catch (NumberFormatException e) {
            return 0;
        }
    }

    private static double parseDouble(String s) {
        try {
            return Double.parseDouble(s);
        } catch (NumberFormatException e) {
            return 0.0;
        }
    }

    private static String truncateSingleLine(String s, int max) {
        String clean = s.replace('\n', ' ').replace('\r', ' ').trim();
        return clean.length() <= max ? clean : clean.substring(0, max - 3) + "...";
    }

    private static String truncateMultiline(String s, int max) {
        String clean = s.replace("\r\n", "\n").trim();
        return clean.length() <= max ? clean : clean.substring(0, max - 3) + "...";
    }
}
