package com.shaft.tools.io;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AllureBatchReportHelperTest {

    @Test
    void mergesValidDirsSkipsMissingEmptyAndSymlinksAndCleansStaging(@TempDir Path temp) throws Exception {
        Path run1 = Files.createDirectories(temp.resolve("run-archive/20261214-smoke-ios/allure-results"));
        Path run2 = Files.createDirectories(temp.resolve("run-archive/20261214-reg-android/allure-results"));
        Path emptyDir = Files.createDirectories(temp.resolve("run-archive/empty/allure-results"));
        Path missingDir = temp.resolve("run-archive/missing/allure-results");
        Path outsideSecret = temp.resolve("secret-target.txt");
        Files.writeString(outsideSecret, "do-not-copy", StandardCharsets.UTF_8);

        Files.writeString(run1.resolve("a-result.json"),
                "{\"name\":\"Smoke\",\"status\":\"passed\",\"start\":1000,\"stop\":2500}",
                StandardCharsets.UTF_8);
        Files.writeString(run2.resolve("b-result.json"),
                "{\"name\":\"Regression\",\"status\":\"failed\",\"start\":1000,\"stop\":3500}",
                StandardCharsets.UTF_8);
        Files.writeString(run2.resolve("c-result.json"),
                "{\"name\":\"Edge\",\"status\":\"broken\",\"start\":0,\"stop\":0}",
                StandardCharsets.UTF_8);

        boolean createdSymlink = true;
        try {
            Files.createSymbolicLink(run1.resolve("leak-result.json"), outsideSecret);
        } catch (UnsupportedOperationException | SecurityException | java.io.IOException ignored) {
            createdSymlink = false;
        }

        Path outDir = temp.resolve("merged-output");
        AtomicReference<Path> seenStagingDir = new AtomicReference<>();
        List<Path> inputs = new ArrayList<>();
        inputs.add(missingDir);
        inputs.add(emptyDir);
        inputs.add(run1);
        inputs.add(run2);

        AllureBatchReportHelper.BatchReportResult result = AllureBatchReportHelper.generateFromDirs(
                inputs,
                outDir,
                stagedDir -> {
                    seenStagingDir.set(stagedDir.getParent());
                    try {
                        Path fakeReport = stagedDir.getParent().resolve("report/AllureReport.html");
                        Files.createDirectories(fakeReport.getParent());
                        Files.writeString(fakeReport, "<html>merged</html>", StandardCharsets.UTF_8);
                        assertFalse(Files.exists(stagedDir.resolve("leak-result.json")));
                        return fakeReport;
                    } catch (java.io.IOException e) {
                        throw new IllegalStateException(e);
                    }
                });

        assertTrue(Files.isRegularFile(result.reportFile()));
        assertEquals(outDir.resolve("AllureReport.html").normalize(), result.reportFile());
        assertEquals(3, result.mergedResultFiles());
        assertEquals(2, result.skippedDirectories());
        assertEquals(createdSymlink ? 1 : 0, result.skippedSymlinks());
        assertEquals(2, result.stages().size());
        assertFalse(Files.exists(seenStagingDir.get()), "staging directory must be removed in finally");

        String digest = AllureBatchReportHelper.renderMarkdownDigest(result.stages());
        assertTrue(digest.contains("20261214-smoke-ios"));
        assertTrue(digest.contains("20261214-reg-android"));
        assertTrue(digest.contains("| **Total** | **2** | **1** | **1** | **1** | **0** | **4.0s** |"));
        assertFalse(digest.contains(temp.toString()), "digest must never leak host filesystem paths");
    }

    @Test
    void rejectsEmptyOrAllMissingResultDirs(@TempDir Path temp) {
        List<Path> emptyInputs = List.of(temp.resolve("does-not-exist"));
        assertThrows(IllegalArgumentException.class,
                () -> AllureBatchReportHelper.generateFromDirs(emptyInputs, temp.resolve("out"), p -> p));
        assertThrows(IllegalArgumentException.class,
                () -> AllureBatchReportHelper.generateFromDirs(emptyInputs, temp.resolve("out"), true));
        assertThrows(IllegalArgumentException.class,
                () -> AllureBatchReportHelper.generateReport(temp.resolve("does-not-exist"), false));
    }

    @Test
    void buildsCrossOsOpenCommands() {
        Path report = Path.of("target/allure-report/index.html");
        String abs = report.toAbsolutePath().normalize().toString();

        assertEquals(List.of("open", abs),
                AllureBatchReportHelper.buildOpenReportCommand(report, "Darwin", false));
        assertEquals(List.of("cmd.exe", "/c", "start", "", abs),
                AllureBatchReportHelper.buildOpenReportCommand(report, "MINGW64_NT-10.0", false));
        assertEquals(List.of("cmd.exe", "/c", "start", "", abs),
                AllureBatchReportHelper.buildOpenReportCommand(report, "Windows 11", false));
        assertEquals(List.of("wslview", abs),
                AllureBatchReportHelper.buildOpenReportCommand(report, "Linux", true));
        assertEquals(List.of("xdg-open", abs),
                AllureBatchReportHelper.buildOpenReportCommand(report, "Linux", false));
    }
}
