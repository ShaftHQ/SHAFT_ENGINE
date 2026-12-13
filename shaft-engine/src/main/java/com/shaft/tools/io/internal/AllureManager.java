package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.internal.support.XmlFormatHelper;
import com.shaft.tools.io.ReportManager;
import org.apache.commons.lang3.SystemUtils;
import org.apache.logging.log4j.Level;

import javax.annotation.Nullable;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.Arrays;
import java.util.Base64;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

/**
 * Internal utility class that manages the Allure reporting lifecycle for SHAFT test runs.
 * Responsibilities include initialising the results directory, generating {@code allurerc.yaml},
 * bootstrapping the managed Allure 3 CLI, invoking report generation, and optionally producing
 * a ZIP archive.
 */
public class AllureManager {
    private static final long MAX_INLINED_LOGO_BYTES = 1024L * 1024L;

    public static final String ALLURE_CLI_MAVEN_GROUP_ID = "io.github.shafthq";
    public static final String ALLURE_CLI_MAVEN_ARTIFACT_ID = "allure-cli";

    private AllureManager() {
        throw new IllegalStateException("Utility class");
    }

    private static final String allureReportPath = "allure-report";
    private static final String allureConfigFileName = "allurerc.yaml";

    private static volatile String cachedAllureCommandPrefix = null;
    private static final InternalCliBridge.TerminalOperations internalTerminalSession = InternalCliBridge.terminal();
    private static final InternalCliBridge.FileOperations internalFileSession = InternalCliBridge.files();
    private static String allureResultsFolderPath = "";
    private static String allureOutPutDirectory = "";
    private static volatile Process realtimeMonitoringProcess;

    static String allureCommandPrefix() {
        return cachedAllureCommandPrefix;
    }

    static void allureCommandPrefix(String prefix) {
        cachedAllureCommandPrefix = prefix;
    }

    static String allureResultsFolder() {
        return allureResultsFolderPath;
    }

    static void allureResultsFolder(String path) {
        allureResultsFolderPath = path;
    }

    static String allureThemeColorsStyle() {
        return AllureManagerThemePatches.ALLURE_THEME_COLORS_STYLE;
    }

    public static void initializeAllureReportingEnvironment() {
        ReportManager.logDiscrete("Preparing Allure reporting.");
        ThreadLocalPropertiesManager.setGlobalProperty("org.uncommons.reportng.escape-output", "false");
        allureResultsFolderPath = Properties.paths.allureResults();
        cleanAllureReportDirectory();
        cleanAllureResultsDirectory();
        writeEnvironmentVariablesToAllureResultsDirectory();
        if (!Properties.allure.generateReport()) {
            ReportManager.logDiscrete("Allure report generation is disabled.");
            return;
        }
        tryProvisionAllureCli(Properties.internal.allure3Version());
        resolveAllureCommandPrefix();
        writeGenerateReportShellFilesToProjectDirectory();
        startRealtimeMonitoringIfEligible();
    }

    public static void openAllureReportAfterExecution() {
        stopRealtimeMonitoring();
        if (!Properties.allure.generateReport()) {
            ReportManager.logDiscrete("Allure report generation is disabled.");
            return;
        }
        writeAllureReport();
        copyAndOpenAllure();
    }

    public static void ensurePropertiesLoaded() {
        if (!Properties.isInitialized()) {
            com.shaft.properties.internal.PropertiesHelper.initialize();
        }
    }

    public static synchronized Path generateReport(Path resultsDirectory) {
        Path results = Objects.requireNonNull(resultsDirectory, "resultsDirectory").toAbsolutePath().normalize();
        if (!Files.isDirectory(results)) {
            throw new IllegalArgumentException("Allure results directory does not exist: " + results);
        }
        ensurePropertiesLoaded();
        String previousResultsFolderPath = allureResultsFolderPath;
        String previousOutputDirectory = allureOutPutDirectory;
        allureResultsFolderPath = results + File.separator;
        try {
            writeAllureReport();
            String newFileName = publishAllureReport();
            if (newFileName == null) {
                throw new IllegalStateException("The Allure CLI did not generate a report from " + results
                        + "; see the Allure generate output in the log.");
            }
            return reportDirectoryPath().resolve(newFileName);
        } finally {
            allureResultsFolderPath = previousResultsFolderPath;
            allureOutPutDirectory = previousOutputDirectory;
        }
    }

    static List<String> findMissingAttachments(Path resultsDirectory) {
        return AllureManagerJsonHelper.findMissingAttachments(resultsDirectory);
    }

    static List<String> findInvalidAttachmentTypes(Path resultsDirectory) {
        return AllureManagerJsonHelper.findInvalidAttachmentTypes(resultsDirectory);
    }

    private static void warnAboutInvalidAttachmentTypes(String resultsPath) {
        if (resultsPath == null || resultsPath.isBlank() || !Files.isDirectory(Path.of(resultsPath))) {
            return;
        }
        List<String> invalid = findInvalidAttachmentTypes(Path.of(resultsPath));
        if (!invalid.isEmpty()) {
            ReportManager.logDiscrete(invalid.size() + " attachment(s) in \"" + resultsPath + "\" have a type that is not a"
                            + " MIME type, so the report will mislabel them; check the argument order (Allure.attachment"
                            + " takes name, type, content). For example: "
                            + String.join("; ", invalid.subList(0, Math.min(5, invalid.size()))) + ".",
                    Level.WARN);
        }
    }

    private static void warnAboutMissingAttachments(String resultsPath) {
        if (resultsPath == null || resultsPath.isBlank() || !Files.isDirectory(Path.of(resultsPath))) {
            return;
        }
        List<String> missing = findMissingAttachments(Path.of(resultsPath));
        if (!missing.isEmpty()) {
            ReportManager.logDiscrete(missing.size() + " attachment file(s) referenced by the Allure results are missing from \""
                            + resultsPath + "\" and will show as missed in the report, for example: "
                            + String.join(", ", missing.subList(0, Math.min(5, missing.size()))) + ".",
                    Level.WARN);
        }
    }

    static String resolveReportLogo(String logo) {
        if (logo == null || logo.isBlank()) {
            return logo;
        }
        String lower = logo.trim().toLowerCase(Locale.ROOT);
        if (lower.startsWith("http://") || lower.startsWith("https://") || lower.startsWith("data:")) {
            return logo;
        }
        try {
            Path logoPath = lower.startsWith("file://") ? Path.of(URI.create(logo.trim()))
                    : Path.of(lower.startsWith("file:") ? logo.trim().substring("file:".length()) : logo.trim());
            if (Files.isRegularFile(logoPath) && Files.size(logoPath) <= MAX_INLINED_LOGO_BYTES) {
                return "data:" + logoMimeType(logoPath) + ";base64,"
                        + Base64.getEncoder().encodeToString(Files.readAllBytes(logoPath));
            }
        } catch (IOException | RuntimeException e) {
            ReportManager.logDiscrete("Could not read allure.customLogo \"" + logo + "\": " + e.getMessage(),
                    Level.WARN);
            return logo;
        }
        ReportManager.logDiscrete("allure.customLogo \"" + logo + "\" is not a readable image of at most "
                + MAX_INLINED_LOGO_BYTES / 1024 + " KB; the report may show a broken logo.", Level.WARN);
        return logo;
    }

    private static String logoMimeType(Path logoPath) {
        String name = logoPath.getFileName().toString().toLowerCase(Locale.ROOT);
        if (name.endsWith(".svg")) {
            return "image/svg+xml";
        }
        if (name.endsWith(".jpg") || name.endsWith(".jpeg")) {
            return "image/jpeg";
        }
        if (name.endsWith(".gif")) {
            return "image/gif";
        }
        if (name.endsWith(".webp")) {
            return "image/webp";
        }
        return "image/png";
    }

    private static void copyAndOpenAllure() {
        String newFileName = publishAllureReport();
        if (newFileName != null) {
            openAllureReport(newFileName);
        }
    }

    private static String publishAllureReport() {
        internalFileSession.copyFolder(allureOutPutDirectory, reportDirectoryPath().toString());
        internalFileSession.deleteFile(allureOutPutDirectory);
        return renameAllureReport();
    }

    @Nullable
    private static String renameAllureReport() {
        String newFileName = "AllureReport.html";
        if (Properties.allure.accumulateReports()) {
            newFileName = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd_HH-mm-ss-SSS")) + "_AllureReport.html";
        }
        String sourceFile = reportDirectoryPath().resolve("index.html").toString();
        if (!internalFileSession.doesFileExist(sourceFile)) {
            ReportManager.logDiscrete("Allure report index.html was not found. Report generation may have failed."
                    + " Check that allure-results is not empty and that SHAFT could reach nodejs.org to download Node.js.");
            return null;
        }
        internalFileSession.renameFile(sourceFile, newFileName);
        if (Properties.allure.accumulateReports()) {
            pruneAccumulatedReports(reportDirectoryPath(), Properties.allure.keepLatestReports());
        }
        return newFileName;
    }

    static void pruneAccumulatedReports(Path reportDirectory, int keepLatest) {
        if (keepLatest <= 0 || reportDirectory == null || !Files.isDirectory(reportDirectory)) {
            return;
        }
        try (var entries = Files.list(reportDirectory)) {
            List<Path> accumulated = entries
                    .filter(Files::isRegularFile)
                    .filter(path -> path.getFileName().toString().endsWith("_AllureReport.html"))
                    .sorted(Comparator
                            .comparingLong((Path path) -> path.toFile().lastModified())
                            .thenComparing(path -> path.getFileName().toString())
                            .reversed())
                    .toList();
            for (int index = keepLatest; index < accumulated.size(); index++) {
                Files.deleteIfExists(accumulated.get(index));
            }
        } catch (IOException ignored) {
            // Best-effort retention cleanup must never fail report publication.
        }
    }

    private static boolean openAllureReport(String newFileName) {
        if (!Properties.allure.automaticallyOpen()) {
            ReportManager.logDiscrete("Allure report automatic opening is disabled.");
            return false;
        }
        String reportPath = reportDirectoryPath().resolve(newFileName).toFile().getAbsolutePath();
        if (SystemUtils.IS_OS_WINDOWS) {
            reportPath = reportPath.replace("'", "''");
            internalTerminalSession.performTerminalCommand(
                    "powershell -NoProfile -Command \"Start-Process -FilePath '" + reportPath + "'\"");
        } else if (SystemUtils.IS_OS_MAC) {
            internalTerminalSession.performTerminalCommand("open \"" + reportPath + "\"");
        } else {
            internalTerminalSession.performTerminalCommand("xdg-open \"" + reportPath + "\"");
        }
        return true;
    }

    public static void generateAllureReportArchive() {
        if (!Properties.allure.generateReport()) {
            ReportManager.logDiscrete("Allure report generation is disabled.");
            return;
        }
        if (Properties.allure.generateArchive()) {
            ReportManager.logDiscrete("Generating Allure report archive.");
            ReportHelper.disableLogging();
            stopRealtimeMonitoring();
            writeAllureReport();
            createAllureReportArchive();
            ReportHelper.enableLogging();
        }
    }

    private static String getResultsPath() {
        if (allureResultsFolderPath == null || allureResultsFolderPath.isEmpty()) {
            return allureResultsFolderPath;
        }
        char last = allureResultsFolderPath.charAt(allureResultsFolderPath.length() - 1);
        if (last == '/' || last == '\\') {
            return allureResultsFolderPath.substring(0, allureResultsFolderPath.length() - 1);
        }
        return allureResultsFolderPath;
    }

    private static Path getExecutionRootPath() {
        String resultsPath = getResultsPath();
        if (resultsPath != null && !resultsPath.isBlank()) {
            Path configuredResultsPath = Path.of(resultsPath);
            if (configuredResultsPath.isAbsolute()) {
                Path normalizedResultsPath = configuredResultsPath.toAbsolutePath().normalize();
                Path parent = normalizedResultsPath.getParent();
                return parent == null ? normalizedResultsPath : parent;
            }
        }
        return Path.of(System.getProperty("user.dir")).toAbsolutePath().normalize();
    }

    private static Path resolveExecutionPath(String first, String... more) {
        return getExecutionRootPath().resolve(Path.of(first, more)).normalize();
    }

    private static Path reportDirectoryPath() {
        return resolveExecutionPath(allureReportPath);
    }

    private static Path reportOutputDirectoryPath() {
        return resolveExecutionPath("target", allureReportPath);
    }

    private static Path reportWatchOutputDirectoryPath() {
        return resolveExecutionPath("target", "allure-watch-report");
    }

    private static Path allureConfigPath() {
        return resolveExecutionPath(allureConfigFileName);
    }

    private static Path allureRealtimeLogPath() {
        return resolveExecutionPath("target", "allure-watch.log");
    }

    private static void writeGenerateReportShellFilesToProjectDirectory() {
        String resultsPath = getResultsPath();
        String allure3Version = Properties.internal.allure3Version();
        String cliPrefix = resolveAllureCommandPrefix();
        if (cliPrefix == null) {
            cliPrefix = "npx --yes allure@" + allure3Version;
        }
        String serveArguments = "serve --config \"" + allureConfigPath() + "\" \"" + resultsPath + "\"";
        if (SystemUtils.IS_OS_WINDOWS) {
            internalFileSession.writeToFile(resolveExecutionPath("generate_allure_report.bat").toString(),
                    String.join(System.lineSeparator(), Arrays.asList("@echo off", cliPrefix + " " + serveArguments, "pause", "exit")));
            return;
        }
        Path scriptPath = resolveExecutionPath("generate_allure_report.sh");
        internalFileSession.writeToFile(scriptPath.toString(),
                String.join(System.lineSeparator(), Arrays.asList("#!/bin/bash", cliPrefix + " " + serveArguments)));
        internalTerminalSession.performTerminalCommand("chmod u+x \"" + scriptPath + "\"");
    }

    private static void cleanAllureResultsDirectory() {
        if (!Properties.allure.cleanResultsDirectory()) {
            return;
        }
        var allureResultsPath = getResultsPath();
        try {
            ensureAllureResultsDirectoryExists(allureResultsPath);
            cleanAllureResultsDirectoryContents(allureResultsPath);
        } catch (Exception t) {
            ReportManager.log("Could not clean '" + allureResultsPath + "' because it is currently open. Restart the machine to unlock the directory.");
        }
        ensureAllureResultsDirectoryExists(allureResultsPath);
    }

    private static void cleanAllureResultsDirectoryContents(String allureResultsPath) throws IOException {
        if (allureResultsPath == null || allureResultsPath.isBlank()) {
            return;
        }
        var resultsDirectory = new File(allureResultsPath).toPath();
        if (!Files.isDirectory(resultsDirectory)) {
            return;
        }
        try (var resultsDirectoryContents = Files.walk(resultsDirectory)) {
            resultsDirectoryContents
                    .sorted(Comparator.reverseOrder())
                    .filter(path -> !path.equals(resultsDirectory))
                    .forEach(AllureManager::deleteResultEntry);
        }
    }

    private static void deleteResultEntry(Path path) {
        try {
            Files.deleteIfExists(path);
        } catch (IOException e) {
            ReportManager.log("Could not delete '" + path + "' from Allure results: " + e.getMessage());
        }
    }

    private static void ensureAllureResultsDirectoryExists(String allureResultsPath) {
        if (allureResultsPath == null || allureResultsPath.isBlank()) {
            return;
        }
        var resultsDirectory = new File(allureResultsPath).toPath();
        try {
            Files.createDirectories(resultsDirectory);
        } catch (FileAlreadyExistsException e) {
            if (!Files.isDirectory(resultsDirectory)) {
                ReportManager.log("Could not create '" + allureResultsPath + "' for Allure results: " + e.getMessage());
            }
        } catch (IOException e) {
            ReportManager.log("Could not create '" + allureResultsPath + "' for Allure results: " + e.getMessage());
        }
    }

    private static void cleanAllureReportDirectory() {
        if (!Properties.allure.accumulateReports()) {
            try {
                internalFileSession.deleteFolder(reportDirectoryPath().toString());
            } catch (Exception t) {
                ReportManager.log("Could not clean '" + reportDirectoryPath() + "' because it is currently open. Restart the machine to unlock the directory.");
            }
        }
    }

    public static Path durableHistoryPath(Path workspaceRoot) {
        Path root = (workspaceRoot == null ? Path.of("") : workspaceRoot).toAbsolutePath().normalize();
        return root.resolve(".shaft").resolve("state").resolve("allure").resolve("history.jsonl");
    }

    public static void syncDurableHistoryBeforeGenerate(Path workspaceRoot) {
        Path root = (workspaceRoot == null ? Path.of("") : workspaceRoot).toAbsolutePath().normalize();
        Path targetHistory = root.resolve("target").resolve("history.jsonl");
        Path durableHistory = durableHistoryPath(root);
        if (!Files.isRegularFile(targetHistory) && Files.isRegularFile(durableHistory)) {
            copyHistoryAtomically(durableHistory, targetHistory);
        }
    }

    public static void mirrorDurableHistoryAfterGenerate(Path workspaceRoot) {
        Path root = (workspaceRoot == null ? Path.of("") : workspaceRoot).toAbsolutePath().normalize();
        Path targetHistory = root.resolve("target").resolve("history.jsonl");
        if (Files.isRegularFile(targetHistory)) {
            copyHistoryAtomically(targetHistory, durableHistoryPath(root));
        }
    }

    private static void copyHistoryAtomically(Path source, Path destination) {
        Path destAbs = destination.toAbsolutePath().normalize();
        Path parent = destAbs.getParent();
        if (parent == null) {
            return;
        }
        Path temporary = null;
        try {
            temporary = writeTempHistoryFile(source, parent);
            moveAtomicallyOrReplace(temporary, destAbs);
            temporary = null;
        } catch (IOException ignored) {
            // Best-effort durable Allure history synchronization.
        } finally {
            deleteTempQuietly(temporary);
        }
    }

    private static Path writeTempHistoryFile(Path source, Path parent) throws IOException {
        byte[] bytes = Files.readAllBytes(source);
        Files.createDirectories(parent);
        Path temporary = Files.createTempFile(parent, ".shaft-allure-history-", ".tmp");
        try (FileChannel channel = FileChannel.open(temporary, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)) {
            ByteBuffer buffer = ByteBuffer.wrap(bytes);
            while (buffer.hasRemaining()) {
                channel.write(buffer);
            }
            channel.force(true);
        }
        return temporary;
    }

    private static void moveAtomicallyOrReplace(Path source, Path target) throws IOException {
        try {
            Files.move(source, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException ignored) {
            Files.move(source, target, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private static void deleteTempQuietly(@Nullable Path temporary) {
        if (temporary == null) {
            return;
        }
        try {
            Files.deleteIfExists(temporary);
        } catch (IOException ignored) {
            // Best-effort temp cleanup.
        }
    }

    private static void writeAllureReport() {
        allureOutPutDirectory = reportOutputDirectoryPath().toString();
        var customReportName = Properties.allure.customTitle();
        internalFileSession.createFolder(allureOutPutDirectory);
        patchMissingStatusDetailsInResults(getResultsPath());
        warnAboutMissingAttachments(getResultsPath());
        warnAboutInvalidAttachmentTypes(getResultsPath());
        writeAllureCategoriesIfSupported();
        writeAllureConfig(customReportName, allureOutPutDirectory);
        String cmd = getCommandToCreateAllureReport();
        if (cmd == null || cmd.isBlank()) {
            ReportManager.logDiscrete("Allure report generation skipped because the managed Allure 3 CLI could not be resolved."
                    + " Install Node.js (https://nodejs.org) and re-run to generate the report.");
            return;
        }
        if (Properties.allure.accumulateHistory()) {
            syncDurableHistoryBeforeGenerate(Path.of(""));
        }
        executeAllureGenerateCommand(cmd);
        if (Properties.allure.accumulateHistory()) {
            mirrorDurableHistoryAfterGenerate(Path.of(""));
        }
        patchGeneratedAllureReportIndex(Path.of(allureOutPutDirectory));
    }

    private static void writeAllureConfig(String reportName, String outputDirectory) {
        String safeReportName = escapeYamlString(reportName);
        String safeOutputDir = escapeYamlString(portableConfigPath(Path.of(outputDirectory)));
        String safeCustomLogo = escapeYamlString(resolveReportLogo(Properties.allure.customLogo()));
        var configBuilder = new StringBuilder();
        configBuilder.append("name: \"").append(safeReportName).append("\"\n");
        configBuilder.append("output: \"").append(safeOutputDir).append("\"\n");
        if (Properties.allure.accumulateHistory()) {
            String historyPath = escapeYamlString(portableConfigPath(resolveExecutionPath("target", "history.jsonl")));
            configBuilder.append("historyPath: \"").append(historyPath).append("\"\n");
            configBuilder.append("appendHistory: true\n");
        }
        appendAwesomeOptions(configBuilder, safeReportName, safeCustomLogo);
        internalFileSession.writeToFile(allureConfigPath().toString(), configBuilder.toString());
    }

    private static void appendAwesomeOptions(StringBuilder configBuilder, String safeReportName, String safeCustomLogo) {
        configBuilder.append("\nplugins:\n");
        configBuilder.append("  awesome:\n");
        configBuilder.append("    options:\n");
        configBuilder.append("      reportName: \"").append(safeReportName).append("\"\n");
        configBuilder.append("      singleFile: ").append(Properties.allure.singleFile()).append("\n");
        if (!safeCustomLogo.isBlank()) {
            configBuilder.append("      logo: \"").append(safeCustomLogo).append("\"\n");
        }
        configBuilder.append("      theme: \"").append(normalizeAllureTheme(Properties.allure.theme())).append("\"\n");
        configBuilder.append("      reportLanguage: \"").append(escapeYamlString(Properties.allure.reportLanguage())).append("\"\n");
        configBuilder.append("      open: ").append(Properties.allure.open()).append("\n");
        configBuilder.append("      groupBy:\n");
        for (String groupByOption : getAllureGroupByOptions()) {
            configBuilder.append("        - ").append(escapeYamlString(groupByOption)).append("\n");
        }
    }

    static String portableConfigPath(Path path) {
        Path root = getExecutionRootPath();
        Path normalized = path.toAbsolutePath().normalize();
        Path written = normalized.startsWith(root) ? root.relativize(normalized) : normalized;
        return written.toString().replace("\\", "/");
    }

    private static List<String> getAllureGroupByOptions() {
        List<String> configuredOptions = Arrays.stream(Properties.allure.groupBy().split(","))
                .map(String::trim)
                .filter(option -> !option.isBlank())
                .toList();
        return configuredOptions.isEmpty() ? List.of("package", "testClass") : configuredOptions;
    }

    private static String normalizeAllureTheme(String theme) {
        if (theme == null) {
            return "auto";
        }
        return switch (theme.trim().toLowerCase()) {
            case "light", "dark", "auto" -> theme.trim().toLowerCase();
            default -> "auto";
        };
    }

    // package-private so unit tests can assert scan results without reflection
    record IndexMarkerScan(boolean previewFixPresent, boolean previewScriptPresent,
                           boolean themeColorsPresent, boolean overviewPanelPresent,
                           boolean headerButtonsPresent,
                           long headEndOffset, long bodyEndOffset, long appRootOffset) {
    }

    private static void patchGeneratedAllureReportIndex(Path reportDirectory) {
        AllureManagerThemePatches.patchGeneratedAllureReportIndex(reportDirectory);
    }

    // Invoked reflectively by AllureManagerUnitTest.
    @SuppressWarnings("UnusedMethod")
    private static IndexMarkerScan scanIndexMarkers(InputStream in) throws IOException {
        AllureManagerThemePatches.RawScanResult r = AllureManagerThemePatches.scanIndexMarkers(in);
        return new IndexMarkerScan(r.previewFixPresent(), r.previewScriptPresent(), r.themeColorsPresent(),
                r.overviewPanelPresent(), r.headerButtonsPresent(), r.headEndOffset(), r.bodyEndOffset(), r.appRootOffset());
    }

    private static void writeAllureCategoriesIfSupported() {
        String resultsPath = getResultsPath();
        if (resultsPath == null || resultsPath.isBlank()) {
            return;
        }
        ensureAllureResultsDirectoryExists(resultsPath);
        try {
            Files.writeString(Path.of(resultsPath).resolve("categories.json"),
                    AllureManagerThemePatches.defaultAllureCategoriesJson(), StandardCharsets.UTF_8);
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not write Allure categories.json: " + e.getMessage());
        }
    }

    static void applyAllureNodeHeapLimit(Map<String, String> environment, int maxOldSpaceSizeMb) {
        if (environment == null || maxOldSpaceSizeMb <= 0) {
            return;
        }
        String existing = environment.getOrDefault("NODE_OPTIONS", "").trim();
        if (existing.contains("--max-old-space-size")) {
            return;
        }
        String flag = "--max-old-space-size=" + maxOldSpaceSizeMb;
        environment.put("NODE_OPTIONS", existing.isEmpty() ? flag : existing + " " + flag);
    }

    private static void executeAllureGenerateCommand(String command) {
        ReportManager.logDiscrete("Running Allure report generation command: \"" + command + "\".");
        ProcessBuilder processBuilder = SystemUtils.IS_OS_WINDOWS
                ? new ProcessBuilder("cmd.exe", "/c", command)
                : new ProcessBuilder("sh", "-c", command);
        processBuilder.directory(getExecutionRootPath().toFile());
        applyAllureNodeHeapLimit(processBuilder.environment(), Properties.allure.cliMaxOldSpaceSizeMb());

        ExecutorService streamReaders = Executors.newFixedThreadPool(2);
        try {
            Process process = processBuilder.start();
            Future<String> stdout = streamReaders.submit(() -> readProcessStream(process.getInputStream()));
            Future<String> stderr = streamReaders.submit(() -> readProcessStream(process.getErrorStream()));
            boolean completed = process.waitFor(Properties.timeouts.shellSessionTimeout(), TimeUnit.MINUTES);
            if (!completed) {
                process.destroyForcibly();
                ReportManager.logDiscrete("Allure report generation timed out after "
                        + Properties.timeouts.shellSessionTimeout() + " minute(s). Command: " + command);
                logAllureCommandOutput(stdout, stderr);
                return;
            }
            int exitCode = process.exitValue();
            logAllureCommandOutput(stdout, stderr);
            ReportManager.logDiscrete("Allure report generation exited with code " + exitCode + ".");
            if (exitCode != 0) {
                ReportManager.logDiscrete("Allure report generation did not complete successfully. Command: " + command);
            }
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not execute Allure report generation command: " + e.getMessage());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            ReportManager.logDiscrete("Allure report generation was interrupted: " + e.getMessage());
        } finally {
            streamReaders.shutdownNow();
        }
    }

    private static void logAllureCommandOutput(Future<String> stdout, Future<String> stderr) {
        String output = getCompletedProcessOutput(stdout, "stdout");
        if (!output.isBlank()) {
            ReportManager.logDiscrete("Allure generate stdout:\n" + output.trim());
        }
        String error = getCompletedProcessOutput(stderr, "stderr");
        if (!error.isBlank()) {
            ReportManager.logDiscrete("Allure generate stderr:\n" + error.trim());
        }
    }

    private static String getCompletedProcessOutput(Future<String> output, String streamName) {
        try {
            return output.get();
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            ReportManager.logDiscrete("Interrupted while reading Allure generate " + streamName + ": " + e.getMessage());
        } catch (ExecutionException e) {
            ReportManager.logDiscrete("Could not read Allure generate " + streamName + ": " + e.getMessage());
        }
        return "";
    }

    private static String readProcessStream(InputStream inputStream) throws IOException {
        return new String(inputStream.readAllBytes(), StandardCharsets.UTF_8);
    }

    private static void startRealtimeMonitoringIfEligible() {
        if (!Properties.allure.realtimeMonitoring() || !isRealtimeMonitoringExecutionContextEligible()) {
            return;
        }
        String prefix = resolveAllureCommandPrefix();
        if (prefix == null || prefix.isBlank()) {
            ReportManager.logDiscrete("Allure real-time monitoring skipped because the Allure CLI could not be resolved.");
            return;
        }
        if (realtimeMonitoringProcess != null && realtimeMonitoringProcess.isAlive()) {
            return;
        }
        String reportName = Properties.allure.customTitle();
        Path watchOutputDirectory = reportWatchOutputDirectoryPath();
        writeAllureConfig(reportName, watchOutputDirectory.toString());
        String command = prefix + " watch --config " + q(allureConfigPath().toString()) + " --output "
                + q(watchOutputDirectory.toString()) + " --report-name " + q(reportName) + " "
                + (Properties.allure.automaticallyOpen() ? "--open " : "") + q(getResultsPath());
        realtimeMonitoringProcess = startLongRunningCommand(command);
        if (realtimeMonitoringProcess != null && realtimeMonitoringProcess.isAlive()) {
            ReportManager.logDiscrete("Allure real-time monitoring started.");
        }
    }

    private static boolean isRealtimeMonitoringExecutionContextEligible() {
        return true;
    }

    private static Process startLongRunningCommand(String command) {
        try {
            ProcessBuilder processBuilder = SystemUtils.IS_OS_WINDOWS
                    ? new ProcessBuilder("cmd.exe", "/c", command)
                    : new ProcessBuilder("sh", "-c", command);
            Path executionRoot = getExecutionRootPath();
            if (!Files.isDirectory(executionRoot)) {
                return null;
            }
            Path realtimeLogPath = allureRealtimeLogPath();
            Files.createDirectories(realtimeLogPath.getParent());
            processBuilder.directory(executionRoot.toFile());
            processBuilder.redirectErrorStream(true);
            processBuilder.redirectOutput(ProcessBuilder.Redirect.appendTo(realtimeLogPath.toFile()));
            return processBuilder.start();
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not start Allure real-time monitoring: " + e.getMessage());
            return null;
        }
    }

    private static void stopRealtimeMonitoring() {
        Process process = realtimeMonitoringProcess;
        realtimeMonitoringProcess = null;
        if (process == null || !process.isAlive()) {
            return;
        }
        process.destroy();
        try {
            if (!process.waitFor(5, TimeUnit.SECONDS)) {
                process.destroyForcibly();
            }
            ReportManager.logDiscrete("Allure real-time monitoring stopped.");
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            process.destroyForcibly();
        }
    }

    private static String escapeYamlString(String value) {
        if (value == null) {
            return "";
        }
        return value.replace("\\", "\\\\").replace("\"", "\\\"")
                .replace("\n", "\\n").replace("\r", "\\r").replace("\t", "\\t");
    }

    private static void patchMissingStatusDetailsInResults(String resultsPath) {
        AllureManagerJsonHelper.patchMissingStatusDetailsInResults(resultsPath);
    }

    @SuppressWarnings("UnusedMethod")
    private static String patchStatusDetailsInJson(String json) {
        return AllureManagerJsonHelper.patchStatusDetailsInJson(json);
    }

    private static String getCommandToCreateAllureReport() {
        String prefix = resolveAllureCommandPrefix();
        if (prefix == null) {
            return null;
        }
        String resultsPath = getResultsPath();
        String configPath = allureConfigPath().toString();
        return prefix + " generate --config \"" + configPath + "\" \""
                + resultsPath + "\" -o \"" + allureOutPutDirectory + "\"";
    }

    private static synchronized String resolveAllureCommandPrefix() {
        if (cachedAllureCommandPrefix != null) {
            return cachedAllureCommandPrefix.isEmpty() ? null : cachedAllureCommandPrefix;
        }
        cachedAllureCommandPrefix = AllureManagerCliHelper.resolveAllureCommandPrefixUncached();
        return cachedAllureCommandPrefix.isEmpty() ? null : cachedAllureCommandPrefix;
    }

    public static String allureCliCacheRoot() {
        return AllureManagerCliHelper.allureCliCacheRoot();
    }

    public static String getAllureCliHome(String allure3Version) {
        return AllureManagerCliHelper.getAllureCliHome(allure3Version);
    }

    public static String getProvisionedAllureCliJs(String allure3Version) {
        return AllureManagerCliHelper.getProvisionedAllureCliJs(allure3Version);
    }

    public static boolean isProvisionedAllureCliPresent(String allure3Version) {
        return AllureManagerCliHelper.isProvisionedAllureCliPresent(allure3Version);
    }

    public static boolean tryProvisionAllureCli(String allure3Version) {
        return AllureManagerCliHelper.tryProvisionAllureCli(allure3Version);
    }

    public static String getAllureCliMavenZipPath(String allure3Version) {
        return AllureManagerCliHelper.getAllureCliMavenZipPath(allure3Version);
    }

    public static boolean tryProvisionAllureCliFromMavenZip(String allure3Version) {
        return AllureManagerCliHelper.tryProvisionAllureCliFromMavenZip(allure3Version);
    }

    public static boolean unpackAllureCliZip(File zipFile, File destinationDir) {
        return AllureManagerCliHelper.unpackAllureCliZip(zipFile, destinationDir);
    }

    // Invoked reflectively by AllureManagerUnitTest.
    @SuppressWarnings("UnusedMethod")
    private static String buildNpmInstallInvocation(String nodeBinary, String cliHome, String allure3Version) {
        return AllureManagerCliHelper.buildNpmInstallInvocation(nodeBinary, cliHome, allure3Version);
    }

    @SuppressWarnings("UnusedMethod")
    private static String getNpmCliJsPath() {
        return AllureManagerCliHelper.getNpmCliJsPath();
    }

    @SuppressWarnings("UnusedMethod")
    private static String readSystemAllureVersion() {
        return AllureManagerCliHelper.readSystemAllureVersion();
    }

    @SuppressWarnings("UnusedMethod")
    private static String parseAllureVersionCommandOutput(String output, int exitCode) {
        return AllureManagerCliHelper.parseAllureVersionCommandOutput(output, exitCode);
    }

    @SuppressWarnings("UnusedMethod")
    private static String extractSemVerFromText(String text) {
        return AllureManagerCliHelper.extractSemVerFromText(text);
    }

    @SuppressWarnings("UnusedMethod")
    private static boolean isExecutableOnPath(String name) {
        return AllureManagerCliHelper.isExecutableOnPath(name);
    }

    @SuppressWarnings("UnusedMethod")
    private static String downloadNodeJsPortable() {
        return AllureManagerCliHelper.downloadNodeJsPortable();
    }

    @SuppressWarnings("UnusedMethod")
    private static boolean verifyNodeJsChecksum(String archivePath, String downloadUrl, String archiveName) {
        return AllureManagerCliHelper.verifyNodeJsChecksum(archivePath, downloadUrl, archiveName);
    }

    @SuppressWarnings("UnusedMethod")
    private static String getNodeJsDownloadUrl() {
        return AllureManagerCliHelper.getNodeJsDownloadUrl();
    }

    @SuppressWarnings("UnusedMethod")
    private static String getNodeJsFolderName() {
        return AllureManagerCliHelper.getNodeJsFolderName();
    }

    @SuppressWarnings("UnusedMethod")
    private static String getNodeBinPath() {
        return AllureManagerCliHelper.getNodeBinPath();
    }

    @SuppressWarnings("UnusedMethod")
    private static String getNpxBinPath() {
        return AllureManagerCliHelper.getNpxBinPath();
    }

    private static String q(String path) {
        return AllureManagerCliHelper.q(path);
    }

    private static void createAllureReportArchive() {
        String archivePath = resolveExecutionPath("generatedReport_"
                + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd_HH-mm-ss-SSS")) + ".zip").toString();
        internalFileSession.zipFiles(allureOutPutDirectory, archivePath);
    }

    static void writeEnvironmentVariablesToAllureResultsDirectory() {
        var props = ThreadLocalPropertiesManager.getEffectiveProperties();
        var propertiesFileBuilder = new StringBuilder();
        propertiesFileBuilder.append("<environment>");
        for (var i = 0; i < props.size(); i++) {
            String propertyKey = ((String) (props.keySet().toArray())[i]).trim();
            if (ReportSecrets.isSecretKey(propertyKey)) {
                continue;
            }
            String propertyValue = ReportSecrets.publishableValue(propertyKey, props.getProperty(propertyKey).trim());
            if (!propertyValue.isEmpty() && !propertyValue.contains("==") && !propertyKey.contains(">>>") && !propertyKey.contains("<<<")) {
                appendEnvironmentParameter(propertiesFileBuilder, propertyKey, propertyValue);
            }
        }
        propertiesFileBuilder.append("</environment>");
        internalFileSession.writeToFile(Properties.paths.allureResults(), "environment.xml",
                XmlFormatHelper.formatXml(propertiesFileBuilder.toString()));
    }

    private static void appendEnvironmentParameter(StringBuilder builder, String propertyKey, String propertyValue) {
        String sanitized = propertyValue.contains("&") ? propertyValue.replace("&", "&amp;") : propertyValue;
        String parameter = "<parameter><key>" + propertyKey + "</key><value>" + sanitized + "</value></parameter>";
        if ("shaftEngineVersion".equals(propertyKey)) {
            builder.insert(13, parameter);
        } else {
            builder.append(parameter);
        }
    }
}
