package com.shaft.mcp;

import com.shaft.tools.io.AllureBatchReportHelper;
import org.jspecify.annotations.Nullable;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Stream;

/**
 * Public-API Allure HTML report generation and step-level attachment evidence inspection helper
 * for {@code shaft-mcp} ({@code allure_generate_report} / {@code allure_inspect_evidence}) (#8369).
 * Uses only public {@code com.shaft.driver.SHAFT} and {@code com.shaft.tools.io} APIs.
 */
final class McpAllureEvidenceHelper {
    private static final ObjectMapper MAPPER = JsonMapper.builder().build();

    /** Attachment metadata resolved against an {@code allure-results} directory (#8369). */
    record AttachmentEntry(
            String name,
            String type,
            String source,
            @Nullable String resolvedPath,
            boolean exists) {
    }

    /** Recursive Allure test step node containing step-level attachments (#8369). */
    record StepEvidence(
            String name,
            String status,
            List<AttachmentEntry> attachments,
            List<StepEvidence> subSteps) {
        StepEvidence {
            attachments = attachments == null ? List.of() : List.copyOf(attachments);
            subSteps = subSteps == null ? List.of() : List.copyOf(subSteps);
        }
    }

    /** Parsed Allure test-case step and attachment tree (#8369). */
    record TestEvidence(
            String name,
            String fullName,
            String status,
            @Nullable String statusMessage,
            List<StepEvidence> steps,
            List<AttachmentEntry> attachments) {
        TestEvidence {
            steps = steps == null ? List.of() : List.copyOf(steps);
            attachments = attachments == null ? List.of() : List.copyOf(attachments);
        }
    }

    /** Aggregated inspection payload returned by {@code allure_inspect_evidence} (#8369). */
    record AllureEvidenceSummary(
            String resultsDirectory,
            int totalTests,
            int passed,
            int failed,
            int broken,
            int skipped,
            List<TestEvidence> tests) {
        AllureEvidenceSummary {
            tests = tests == null ? List.of() : List.copyOf(tests);
        }
    }

    private McpAllureEvidenceHelper() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Generates an Allure HTML report from one or more {@code allure-results} directories and
     * returns report location plus parsed step/attachment evidence counts (#8369).
     */
    static Map<String, Object> generateReport(
            List<Path> resultDirs,
            @Nullable Path outputDirectory,
            boolean singleFile) {
        return generateReport(resultDirs, outputDirectory, singleFile, null);
    }

    static Map<String, Object> generateReport(
            List<Path> resultDirs,
            @Nullable Path outputDirectory,
            boolean singleFile,
            @Nullable Function<Path, Path> reportGenerator) {
        if (resultDirs == null || resultDirs.isEmpty()) {
            throw new IllegalArgumentException("At least one allure-results directory is required.");
        }
        Path reportPath;
        int mergedFiles = 0;
        List<AllureBatchReportHelper.StageOutcome> stages = List.of();
        if (resultDirs.size() == 1 && outputDirectory == null) {
            Path dir = resultDirs.getFirst().toAbsolutePath().normalize();
            Path rawReport = reportGenerator == null
                    ? AllureBatchReportHelper.generateReport(dir, singleFile)
                    : reportGenerator.apply(dir);
            reportPath = rawReport.toAbsolutePath().normalize();
        } else {
            AllureBatchReportHelper.BatchReportResult batch = reportGenerator == null
                    ? AllureBatchReportHelper.generateFromDirs(resultDirs, outputDirectory, singleFile)
                    : AllureBatchReportHelper.generateFromDirs(resultDirs, outputDirectory, reportGenerator);
            reportPath = batch.reportFile();
            mergedFiles = batch.mergedResultFiles();
            stages = batch.stages();
        }
        AllureEvidenceSummary primaryEvidence = inspectMultipleResults(resultDirs);
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("reportPath", reportPath.toString());
        out.put("singleFile", singleFile);
        out.put("resultsDirectories", resultDirs.stream()
                .map(p -> p.toAbsolutePath().normalize().toString())
                .toList());
        out.put("mergedFiles", mergedFiles);
        out.put("stages", stages);
        out.put("evidenceSummary", primaryEvidence);
        return out;
    }

    static AllureEvidenceSummary inspectMultipleResults(List<Path> resultDirs) {
        if (resultDirs.size() == 1) {
            return inspectResults(resultDirs.getFirst(), null, null, null);
        }
        int total = 0;
        int passed = 0;
        int failed = 0;
        int broken = 0;
        int skipped = 0;
        List<TestEvidence> allTests = new ArrayList<>();
        for (Path dir : resultDirs) {
            if (dir == null || !Files.isDirectory(dir) || Files.isSymbolicLink(dir)) {
                continue;
            }
            AllureEvidenceSummary sub = inspectResults(dir, null, null, null);
            total += sub.totalTests();
            passed += sub.passed();
            failed += sub.failed();
            broken += sub.broken();
            skipped += sub.skipped();
            allTests.addAll(sub.tests());
        }
        return new AllureEvidenceSummary(
                resultDirs.getFirst().toAbsolutePath().normalize().toString(),
                total, passed, failed, broken, skipped, allTests);
    }

    /**
     * Inspects raw {@code *-result.json} files inside {@code resultsDir} and extracts step trees and
     * resolved attachment paths without scraping rendered HTML (#8369).
     */
    static AllureEvidenceSummary inspectResults(
            Path resultsDir,
            @Nullable String testNameFilter,
            @Nullable String statusFilter,
            @Nullable String attachmentPattern) {
        Path normalizedDir = resultsDir.toAbsolutePath().normalize();
        if (!Files.isDirectory(normalizedDir) || Files.isSymbolicLink(normalizedDir)) {
            throw new IllegalArgumentException("Allure results directory does not exist: " + normalizedDir);
        }
        String nameNeedle = normalizeFilter(testNameFilter);
        String statusNeedle = normalizeFilter(statusFilter);
        String attachmentNeedle = normalizeFilter(attachmentPattern);

        List<Path> resultFiles = listResultJsonFiles(normalizedDir);
        int parsedTests = 0;
        int passed = 0;
        int failed = 0;
        int broken = 0;
        int skipped = 0;
        List<TestEvidence> matchedTests = new ArrayList<>();

        for (Path file : resultFiles) {
            TestEvidence entry = parseResultFile(normalizedDir, file, attachmentNeedle);
            if (entry == null) {
                continue;
            }
            parsedTests++;
            switch (entry.status().toLowerCase(Locale.ROOT)) {
                case "passed" -> passed++;
                case "failed" -> failed++;
                case "broken" -> broken++;
                case "skipped" -> skipped++;
                default -> { }
            }
            if (matchesTestFilters(entry, nameNeedle, statusNeedle, attachmentNeedle)) {
                matchedTests.add(entry);
            }
        }
        return new AllureEvidenceSummary(
                normalizedDir.toString(),
                parsedTests,
                passed,
                failed,
                broken,
                skipped,
                matchedTests);
    }

    private static List<Path> listResultJsonFiles(Path resultsDir) {
        List<Path> files = new ArrayList<>();
        try (Stream<Path> walk = Files.list(resultsDir)) {
            walk.filter(p -> !Files.isSymbolicLink(p))
                    .filter(Files::isRegularFile)
                    .filter(p -> p.getFileName() != null && p.getFileName().toString().endsWith("-result.json"))
                    .sorted(Comparator.comparing(p -> p.getFileName().toString()))
                    .forEach(files::add);
        } catch (IOException e) {
            throw new IllegalStateException("Failed to list Allure results in " + resultsDir, e);
        }
        return files;
    }

    private static @Nullable TestEvidence parseResultFile(
            Path resultsDir, Path file, String attachmentNeedle) {
        try {
            JsonNode root = MAPPER.readTree(file.toFile());
            String name = root.path("name").asText("");
            String fullName = root.path("fullName").asText("");
            String status = root.path("status").asText("unknown");
            String statusMsg = root.path("statusDetails").path("message").asText("");
            List<StepEvidence> steps = parseSteps(resultsDir, root.path("steps"), attachmentNeedle);
            List<AttachmentEntry> attachments = parseAttachments(resultsDir, root.path("attachments"), attachmentNeedle);
            return new TestEvidence(
                    name,
                    fullName,
                    status,
                    statusMsg.isBlank() ? null : statusMsg,
                    steps,
                    attachments);
        } catch (Exception ignored) {
            return null;
        }
    }

    private static List<StepEvidence> parseSteps(
            Path resultsDir, JsonNode stepsNode, String attachmentNeedle) {
        if (!stepsNode.isArray()) {
            return List.of();
        }
        List<StepEvidence> list = new ArrayList<>();
        for (JsonNode step : stepsNode) {
            String stepName = step.path("name").asText("");
            String stepStatus = step.path("status").asText("unknown");
            List<AttachmentEntry> attachments = parseAttachments(resultsDir, step.path("attachments"), attachmentNeedle);
            List<StepEvidence> subSteps = parseSteps(resultsDir, step.path("steps"), attachmentNeedle);
            if (attachmentNeedle.isEmpty() || !attachments.isEmpty() || !subSteps.isEmpty()) {
                list.add(new StepEvidence(stepName, stepStatus, attachments, subSteps));
            }
        }
        return list;
    }

    private static List<AttachmentEntry> parseAttachments(
            Path resultsDir, JsonNode attachmentsNode, String attachmentNeedle) {
        if (!attachmentsNode.isArray()) {
            return List.of();
        }
        List<AttachmentEntry> entries = new ArrayList<>();
        for (JsonNode att : attachmentsNode) {
            String name = att.path("name").asText("");
            String type = att.path("type").asText("");
            String source = att.path("source").asText("");
            if (!attachmentNeedle.isEmpty()
                    && !name.toLowerCase(Locale.ROOT).contains(attachmentNeedle)
                    && !source.toLowerCase(Locale.ROOT).contains(attachmentNeedle)) {
                continue;
            }
            Path resolved = resolveSafeAttachment(resultsDir, source);
            boolean exists = resolved != null && Files.isRegularFile(resolved) && !Files.isSymbolicLink(resolved);
            entries.add(new AttachmentEntry(
                    name,
                    type,
                    source,
                    resolved == null ? null : resolved.toString(),
                    exists));
        }
        return entries;
    }

    private static @Nullable Path resolveSafeAttachment(Path resultsDir, String source) {
        if (source == null || source.isBlank()) {
            return null;
        }
        Path candidate = resultsDir.resolve(source).normalize();
        if (!candidate.startsWith(resultsDir)) {
            return null;
        }
        return candidate;
    }

    private static boolean matchesTestFilters(
            TestEvidence test, String nameNeedle, String statusNeedle, String attachmentNeedle) {
        if (!nameNeedle.isEmpty()) {
            String hay = (test.name() + " " + test.fullName()).toLowerCase(Locale.ROOT);
            if (!hay.contains(nameNeedle)) {
                return false;
            }
        }
        if (!statusNeedle.isEmpty() && !test.status().equalsIgnoreCase(statusNeedle)) {
            return false;
        }
        if (!attachmentNeedle.isEmpty()) {
            return !test.attachments().isEmpty() || !test.steps().isEmpty();
        }
        return true;
    }

    private static String normalizeFilter(@Nullable String value) {
        return value == null ? "" : value.trim().toLowerCase(Locale.ROOT);
    }
}
