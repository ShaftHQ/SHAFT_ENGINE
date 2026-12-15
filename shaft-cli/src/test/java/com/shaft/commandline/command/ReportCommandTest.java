package com.shaft.commandline.command;

import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.testsupport.InProcessMcp;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ReportCommandTest {

    private final McpConnector connector = InProcessMcp.connector();

    @Test
    void helpListsHistoryFlakeAndClustersActions() {
        StringWriter out = new StringWriter();
        CommandLine commandLine = new CommandLine(new ReportCommand());
        commandLine.setOut(new PrintWriter(out));
        int code = commandLine.execute("--help");
        assertEquals(0, code);
        String help = out.toString();
        assertTrue(help.contains("open"));
        assertTrue(help.contains("summary"));
        assertTrue(help.contains("history"));
        assertTrue(help.contains("flake"));
        assertTrue(help.contains("tags"));
        assertTrue(help.contains("clusters"));
        assertTrue(help.contains("heal"));
        assertTrue(help.contains("mute"));
        assertTrue(help.contains("mutes"));
        assertTrue(help.contains("generate"));
        assertTrue(help.contains("--results"));
        assertTrue(help.contains("--single-file"));
        assertTrue(help.contains("--no-open"));
        assertTrue(help.contains("--results-dirs"));
        assertTrue(help.contains("--digest-output"));
    }

    @Test
    void unknownActionIsRejected() {
        StringWriter err = new StringWriter();
        CommandLine commandLine = new CommandLine(new ReportCommand());
        commandLine.setErr(new PrintWriter(err));
        int code = commandLine.execute("nope");
        assertEquals(2, code);
        assertTrue(err.toString().toLowerCase().contains("unknown"));
    }

    @Test
    void generateWithoutResultsDoesNotCallMcp() {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("generate");
        assertEquals(2, exit);
        assertTrue(err.toString().contains("--results"));
        assertFalse(err.toString().contains("called report_"));
    }

    @Test
    void generateMissingDirectoryUsesAllureManagerAndSkipsMcp() {
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        Path missing = Path.of("target").resolve("missing-allure-results-7837");
        String previous = System.getProperty("allure.singleFile");
        try {
            int exit = new CommandLine(new ReportCommand(connector))
                    .setOut(new PrintWriter(out, true))
                    .setErr(new PrintWriter(err, true))
                    .execute("generate", "--results", missing.toString(), "--single-file");
            assertEquals(1, exit);
            assertTrue(err.toString().contains("does not exist"));
            assertFalse(out.toString().contains("called report_"));
            assertEquals("true", System.getProperty("allure.singleFile"));
        } finally {
            if (previous == null) {
                System.clearProperty("allure.singleFile");
            } else {
                System.setProperty("allure.singleFile", previous);
            }
        }
    }

    @Test
    void generateSkipsBlankPairsAndAcceptsResultsDirectoryKey() {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("generate", "not-a-pair", "other=value", "results=",
                        "resultsDirectory=target/blank-skipped-allure-results-7837");
        assertEquals(1, exit);
        assertTrue(err.toString().contains("does not exist"));
        assertFalse(err.toString().contains("called report_"));
    }

    @Test
    void generateAcceptsResultsKeyWithoutCallingMcp() {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("generate", "results=target/also-missing-allure-results-7837");
        assertEquals(1, exit);
        assertTrue(err.toString().contains("does not exist"));
        assertFalse(err.toString().contains("called report_"));
    }

    @Test
    void openAliasDispatchesReportOpen() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("open");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_open"));
    }

    @Test
    void historyAliasDispatchesReportHistory() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("history", "historyPath=target/history.jsonl");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_history"));
    }

    @Test
    void flakeAliasDispatchesReportFlake() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("flake");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_flake"));
    }

    @Test
    void tagsAliasDispatchesReportSmartTags() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("tags");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_smart_tags"));
    }

    @Test
    void healAliasDispatchesReportHeal() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("heal");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_heal"));
    }

    @Test
    void muteAliasDispatchesReportMuteWithAction() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setOut(new PrintWriter(out, true))
                .execute("mute", "signature=sig-1");
        assertEquals(0, exit);
        String body = out.toString();
        assertTrue(body.contains("called report_mute"));
        assertTrue(body.contains("mute") || body.contains("action"));
    }

    @Test
    void generateBatchDirsRespectsNoOpenAndWritesMarkdownDigest(@TempDir Path temp) throws Exception {
        Path run1 = Files.createDirectories(temp.resolve("stageA/allure-results"));
        Path run2 = Files.createDirectories(temp.resolve("stageB/allure-results"));
        Files.writeString(run1.resolve("one-result.json"),
                "{\"name\":\"Case1\",\"status\":\"passed\",\"start\":100,\"stop\":600}",
                StandardCharsets.UTF_8);
        Files.writeString(run2.resolve("two-result.json"),
                "{\"name\":\"Case2\",\"status\":\"skipped\",\"start\":100,\"stop\":200}",
                StandardCharsets.UTF_8);

        Path outputDir = temp.resolve("merged-html");
        Path digestFile = temp.resolve("digest/summary.md");
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        ReportCommand cmd = new ReportCommand(connector);
        CommandLine cli = new CommandLine(cmd)
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true));
        cli.parseArgs("generate", "--results-dirs", run1 + "," + run2,
                "--output", outputDir.toString(),
                "--digest-output", digestFile.toString(),
                "--no-open");

        int exit = cmd.generateFromResults(stagedDir -> {
            assertEquals("false", System.getProperty("allure.automaticallyOpen"));
            try {
                Path report = stagedDir.getParent().resolve("report/AllureReport.html");
                Files.createDirectories(report.getParent());
                Files.writeString(report, "<html>batch</html>", StandardCharsets.UTF_8);
                return report;
            } catch (java.io.IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertEquals(0, exit, err.toString());
        assertTrue(out.toString().contains("AllureReport.html"));
        String digest = Files.readString(digestFile, StandardCharsets.UTF_8);
        assertTrue(digest.contains("stageA"));
        assertTrue(digest.contains("stageB"));
        assertTrue(digest.contains("| **Total** | **2** | **1** | **0** | **0** | **1** | **0.6s** |"));
    }

    @Test
    void generateMissingBatchDirsReturnsOneWithoutCallingMcp(@TempDir Path temp) {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new ReportCommand(connector))
                .setErr(new PrintWriter(err, true))
                .execute("generate", "--results-dirs", temp.resolve("missing").toString(), "--no-open");
        assertEquals(1, exit);
        assertTrue(err.toString().contains("No populated"));
        assertFalse(err.toString().contains("called report_"));
    }

    @Test
    void generateSingleDirWithNoOpenRestoresPreviousAutoOpenProperty(@TempDir Path temp) throws Exception {
        Path run = Files.createDirectories(temp.resolve("single/allure-results"));
        String prevAuto = System.getProperty("allure.automaticallyOpen");
        try {
            System.setProperty("allure.automaticallyOpen", "true");
            StringWriter out = new StringWriter();
            ReportCommand cmd = new ReportCommand(connector);
            new CommandLine(cmd).setOut(new PrintWriter(out, true))
                    .parseArgs("generate", "--results", run.toString(), "--no-open");
            int exit = cmd.generateFromResults(dir -> {
                assertEquals("false", System.getProperty("allure.automaticallyOpen"));
                return temp.resolve("single/allure-report/AllureReport.html");
            });
            assertEquals(0, exit);
            assertEquals("true", System.getProperty("allure.automaticallyOpen"));
        } finally {
            if (prevAuto == null) {
                System.clearProperty("allure.automaticallyOpen");
            } else {
                System.setProperty("allure.automaticallyOpen", prevAuto);
            }
        }
    }
}
