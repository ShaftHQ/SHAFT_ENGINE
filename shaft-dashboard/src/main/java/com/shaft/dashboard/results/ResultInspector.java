package com.shaft.dashboard.results;

import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.driver.SHAFT;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Inspects live and archived {@code allure-results/} and {@code target/surefire-reports/},
 * delegates run comparisons to {@link ResultDiffEngine}, exports zero-secret Markdown/CSV summaries,
 * resolves sandboxed attachments, and generates consolidated Allure HTML reports.
 */
public final class ResultInspector {

    private static final Pattern SAFE_ATTACHMENT_NAME = Pattern.compile("^[A-Za-z0-9._-]+$");
    private static final Set<String> IMAGE_EXTENSIONS = Set.of(".png", ".jpg", ".jpeg", ".webp");
    private static final Set<String> VIDEO_EXTENSIONS = Set.of(".mp4", ".webm");
    private static final Set<String> TEXT_EXTENSIONS = Set.of(
            ".txt", ".json", ".har", ".xml", ".html", ".properties", ".log", ".sh", ".csv", ".uri");
    private static final Set<String> BLOCKED_SECRET_NAMES = Set.of(
            "secrets.properties", "custom.properties", "credentials.properties", ".env");

    /** Resolved attachment descriptor validated inside the results directory. */
    public record AttachmentFile(Path path, String fileName, String contentType, boolean isImage) {}

    /** Aggregated outcome counts for a test run. */
    public record RunOutcome(int passed, int failed, int broken, int skipped, int total) {
        /** Returns whether any test failed or broke. */
        public boolean hasFailures() {
            return failed > 0 || broken > 0;
        }
    }

    /** Exportable report payload (Markdown or CSV). */
    public record ExportPayload(String contentType, String fileName, String body) {}

    private final Path repoRoot;

    /** Creates an inspector rooted at {@code repoRoot}. */
    public ResultInspector(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /** Inspects current workspace test results without filters. */
    public Map<String, Object> inspect() {
        return inspect(null, "all", "", 0, 0);
    }

    /** Summarizes current workspace outcome from Allure and Surefire artifacts. */
    public RunOutcome summarizeWorkspaceOutcome() {
        return summarizeOutcome(
                repoRoot.resolve("target/surefire-reports"),
                resolveWorkspaceAllureDir());
    }

    /** Summarizes outcome counts from specific Surefire and Allure directories. */
    public RunOutcome summarizeOutcome(Path surefireDir, Path allureDir) {
        List<Pattern> custom = customTagPatterns();
        Map<String, Object> allure = AllureResultParser.parse(
                allureDir, "all", "", 1, 1, false, custom, ResultInspector::isSafeAttachmentFilename);
        Map<String, Object> surefire = SurefireResultParser.parse(surefireDir, "all", "", 1, 1, custom);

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

    /** Inspects current or archived results with optional status filter, text query, and pagination. */
    public Map<String, Object> inspect(
            @Nullable String archiveFolder,
            @Nullable String statusFilter,
            @Nullable String query,
            int page,
            int pageSize) {
        String cleanArchive = archiveFolder == null ? "" : archiveFolder.trim();
        Path[] dirs = resolveResultDirs(cleanArchive);
        String normStatus = ResultParseSupport.normalizeStatusFilter(statusFilter);
        String normQuery = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        List<Pattern> custom = customTagPatterns();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("source", cleanArchive.isEmpty() ? "current" : cleanArchive);
        out.put("statusFilter", normStatus);
        out.put("query", query == null ? "" : query.trim());
        out.put("surefire", SurefireResultParser.parse(dirs[0], normStatus, normQuery, page, pageSize, custom));
        out.put("allure", AllureResultParser.parse(
                dirs[1], normStatus, normQuery, page, pageSize, true, custom, ResultInspector::isSafeAttachmentFilename));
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

    /** Resolves the active workspace {@code allure-results} directory. */
    public Path resolveWorkspaceAllureDir() {
        Path rootResults = repoRoot.resolve("allure-results");
        if (Files.isDirectory(rootResults)) {
            return rootResults;
        }
        Path targetResults = repoRoot.resolve("target/allure-results");
        return Files.isDirectory(targetResults) ? targetResults : rootResults;
    }

    /** Locates an existing generated Allure HTML report file if present. */
    public @Nullable Path findExistingAllureHtml() {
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

    /** Checks whether {@code target/surefire-reports/testng-failed.xml} exists and declares test classes. */
    public boolean hasFailedSuite() {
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

    /** Generates a single-file or consolidated batch Allure HTML report via SHAFT's report engine. */
    public static @Nullable Path generateAllureReport(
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
            com.shaft.tools.io.AllureBatchReportHelper.BatchReportResult batch =
                    com.shaft.tools.io.AllureBatchReportHelper.generateFromDirs(
                            populated, outputDir, SHAFT.Report::generateAllureReport);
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
        Path ws = new ResultInspector(repoRoot).resolveWorkspaceAllureDir();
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

    /** Formats a concise single-line classification summary for run logs. */
    public String formatClassificationSummary(Path surefireDir, Path allureDir) {
        List<Pattern> custom = customTagPatterns();
        Map<String, Object> al = AllureResultParser.parse(
                allureDir, "all", "", 0, 0, false, custom, ResultInspector::isSafeAttachmentFilename);
        if (Boolean.TRUE.equals(al.get("hasResults"))) {
            return formatAllureSummary(al);
        }
        Map<String, Object> sf = SurefireResultParser.parse(surefireDir, "all", "", 0, 0, custom);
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

    /** Exports a zero-secret Markdown or CSV results summary. */
    public ExportPayload exportSummary(@Nullable String archiveFolder, @Nullable String rawFormat) {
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
                    .append(" | ").append(mdCell(ResultParseSupport.truncateSingleLine(
                            String.valueOf(r.getOrDefault("message", "")), 140)))
                    .append(" |\n");
        }
        return md.toString();
    }

    /** Compares two test runs via {@link ResultDiffEngine}. */
    public Map<String, Object> diffRuns(@Nullable String baseSource, @Nullable String headSource) {
        return ResultDiffEngine.diffRuns(this, baseSource, headSource);
    }

    /** Lists archived run folders under {@code target/run-archive/} with pass-rate trend metadata. */
    public Map<String, Object> listArchives() {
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

    /** Resolves an Allure attachment safely using strict filename allowlisting and canonical containment. */
    public AttachmentFile resolveAttachment(@Nullable String file, @Nullable String archiveFolder) throws IOException {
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

    /** Resolves a non-symlink file inside active or archived results directories with canonical containment. */
    public Path resolveContainedResultsFile(
            @Nullable String file, @Nullable String archiveFolder, Set<String> allowedExtensions) throws IOException {
        String cleanFile = validateResultsFilename(file, allowedExtensions);
        Path baseDir = resolveAttachmentBaseDir(archiveFolder);
        Path realBase = baseDir.toRealPath();
        Path candidate = realBase.resolve(cleanFile).normalize();
        if (!candidate.startsWith(realBase) || !realBase.equals(candidate.getParent())) {
            throw new SecurityException("File path escapes results directory");
        }
        return verifyContainedRegularFile(realBase, candidate, cleanFile);
    }

    private static String validateResultsFilename(@Nullable String file, Set<String> allowedExtensions) {
        if (file == null || file.isBlank()) {
            throw new IllegalArgumentException("Missing file parameter");
        }
        String cleanFile = file.trim();
        if (!isSafeAttachmentFilename(cleanFile)) {
            throw new SecurityException("Rejected unsafe or disallowed filename: " + cleanFile);
        }
        String ext = extensionOf(cleanFile);
        if (!allowedExtensions.contains(ext)) {
            throw new SecurityException("Unsupported file extension: " + ext);
        }
        return cleanFile;
    }

    private static Path verifyContainedRegularFile(Path realBase, Path candidate, String cleanFile)
            throws IOException {
        if (Files.isSymbolicLink(candidate)) {
            throw new SecurityException("Rejected symlinked file: " + cleanFile);
        }
        if (!Files.exists(candidate, LinkOption.NOFOLLOW_LINKS)) {
            throw new NoSuchFileException("File not found: " + cleanFile);
        }
        Path realCandidate = candidate.toRealPath();
        if (!realCandidate.startsWith(realBase)
                || !realBase.equals(realCandidate.getParent())
                || !Files.isRegularFile(realCandidate)) {
            throw new SecurityException("File target escapes results directory");
        }
        return realCandidate;
    }

    /** Resolves the active or archived Allure results directory safely. */
    public Path resolveTargetAllureDir(@Nullable String archiveFolder) {
        String cleanArchive = archiveFolder == null ? "" : archiveFolder.trim();
        return resolveResultDirs(cleanArchive)[1];
    }

    /** Validates an attachment filename against traversal, secret names, and allowed extensions. */
    public static boolean isSafeAttachmentFilename(@Nullable String name) {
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
        return IMAGE_EXTENSIONS.contains(ext) || VIDEO_EXTENSIONS.contains(ext) || TEXT_EXTENSIONS.contains(ext);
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

    private static final List<String> FORBIDDEN_ARCHIVE_SUBSTRINGS = List.of("/", "\\", "..", "\0");

    private Path resolveSafeArchiveDir(String folder) {
        validateArchiveFolderName(folder);
        Path root = repoRoot.resolve("target/run-archive").normalize();
        Path target = root.resolve(folder).normalize();
        if (!isStrictChild(root, target)) {
            throw new SecurityException("Archive folder escapes target/run-archive");
        }
        return verifyExistingArchiveDir(root, target, folder);
    }

    private static void validateArchiveFolderName(String folder) {
        boolean hasForbidden = FORBIDDEN_ARCHIVE_SUBSTRINGS.stream().anyMatch(folder::contains);
        if (folder.isBlank() || hasForbidden || folder.startsWith(".")
                || !SAFE_ATTACHMENT_NAME.matcher(folder).matches()) {
            throw new SecurityException("Invalid archive folder name: " + folder);
        }
    }

    private static boolean isStrictChild(Path parent, Path candidate) {
        return candidate.startsWith(parent) && !candidate.equals(parent);
    }

    private static Path verifyExistingArchiveDir(Path root, Path target, String folder) {
        if (!Files.exists(root) || !Files.exists(target, LinkOption.NOFOLLOW_LINKS)) {
            return target;
        }
        try {
            Path realRoot = root.toRealPath();
            Path realTarget = target.toRealPath();
            if (!isStrictChild(realRoot, realTarget) || !realRoot.equals(realTarget.getParent())) {
                throw new SecurityException("Archive folder escapes target/run-archive");
            }
            return realTarget;
        } catch (IOException e) {
            throw new SecurityException("Cannot safely resolve archive folder: " + folder, e);
        }
    }

    private Map<String, Object> summarizeArchive(Path dir) {
        Path nestedAllure = dir.resolve("allure-results");
        Path allureDir = Files.isDirectory(nestedAllure) ? nestedAllure : dir;
        Path nestedSurefire = dir.resolve("surefire-reports");
        Path surefireDir = Files.isDirectory(nestedSurefire) ? nestedSurefire : dir;
        List<Pattern> custom = customTagPatterns();

        Map<String, Object> allure = AllureResultParser.parse(
                allureDir, "all", "", 1, 1, false, custom, ResultInspector::isSafeAttachmentFilename);
        boolean hasAllure = Boolean.TRUE.equals(allure.get("hasResults"));
        Map<String, Object> surefire = hasAllure
                ? Map.of()
                : SurefireResultParser.parse(surefireDir, "all", "", 1, 1, custom);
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
        summary.put("hasAllure", hasAllure);
        summary.put("hasSurefire", hasSurefire);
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

    private List<Pattern> customTagPatterns() {
        return YamlConfigLoader.loadOrDefault(repoRoot).customTagPatterns();
    }

    private static String readModifiedIso(Path dir) {
        try {
            return Instant.ofEpochMilli(Files.getLastModifiedTime(dir).toMillis()).toString();
        } catch (IOException e) {
            return "";
        }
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
            case ".mp4" -> "video/mp4";
            case ".webm" -> "video/webm";
            case ".json", ".har" -> "application/json; charset=utf-8";
            default -> "text/plain; charset=utf-8";
        };
    }

    private static String joinTags(@Nullable Object raw) {
        if (!(raw instanceof List<?> list) || list.isEmpty()) {
            return "";
        }
        return list.stream().filter(o -> o != null).map(String::valueOf)
                .collect(java.util.stream.Collectors.joining(" "));
    }

    private static String csvCell(String v) {
        String s = v.replace("\r\n", " ").replace('\n', ' ');
        return "\"" + s.replace("\"", "\"\"") + "\"";
    }

    private static String mdCell(String v) {
        return v.replace("|", "\\|").replace("\r\n", " ").replace('\n', ' ').trim();
    }
}
