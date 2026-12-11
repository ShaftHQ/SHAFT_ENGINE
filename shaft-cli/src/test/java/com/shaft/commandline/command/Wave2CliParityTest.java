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
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Wave 2 CLI parity tests for WS-2 owned commands (TestCommand, DoctorCommand, TraceCommand,
 * ReportCommand, ProjectCommand).
 * Note: VisualCommand, PropertiesCommand, and InProcessStatelessEngine / ShaftCli top-level
 * subcommand wiring assertions are completed during Integration once sibling workstreams merge.
 */
class Wave2CliParityTest {

    @Test
    void testCommandBuildsMavenGradleAndMatrixCommands(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("build.gradle.kts"), "", StandardCharsets.UTF_8);
        Files.writeString(temp.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);
        List<List<String>> ran = new ArrayList<>();
        TestCommand cmd = new TestCommand((command, dir, out, err) -> {
            ran.add(command);
            return 0;
        });
        StringWriter out = new StringWriter();
        int exit = new CommandLine(cmd).setOut(new PrintWriter(out, true))
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", "chrome,firefox",
                        "--headed", "--profile", "staging", "--json");
        assertEquals(0, exit);
        assertEquals(2, ran.size());
        assertTrue(ran.getFirst().contains("-DheadlessExecution=false"));
        assertTrue(ran.getFirst().contains("-DtargetBrowserName=chrome"));
        assertTrue(ran.getFirst().contains("-DpropertiesFolderPath=src/test/resources/properties/staging"));
        assertTrue(ran.get(1).contains("-DtargetBrowserName=firefox"));
        assertTrue(out.toString().contains("shaft-merged-report"));
    }

    @Test
    void testCommandMatrixSingleFileReportUsesMergedAllureResults(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        TestCommand cmd = new TestCommand((command, dir, out, err) -> {
            for (String arg : command) {
                if (arg.startsWith("-Dallure.results.directory=")) {
                    Path shard = dir.resolve(arg.substring("-Dallure.results.directory=".length()));
                    Files.createDirectories(shard);
                    Files.writeString(shard.resolve("r1-result.json"),
                            "{\"uuid\":\"r1\",\"name\":\"t1\",\"fullName\":\"com.example.T.t1\",\"status\":\"passed\"}",
                            StandardCharsets.UTF_8);
                }
            }
            return 0;
        });
        StringWriter out = new StringWriter();
        int exit = new CommandLine(cmd).setOut(new PrintWriter(out, true))
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", "chrome,firefox", "--single-file-report");
        assertEquals(0, exit);
        Path mergedAllureResults = temp.resolve("target/shaft-merged-report/allure-results");
        assertTrue(Files.isDirectory(mergedAllureResults));
        assertTrue(Files.isRegularFile(temp.resolve("target/shaft-merged-report/speedboard.html")));
        assertTrue(Files.isRegularFile(mergedAllureResults.resolve("r1-result.json")));
    }

    @Test
    void doctorAnalyzeAllureTraceReportAndProjectDispatch(@TempDir Path temp) {
        McpConnector connector = InProcessMcp.connector();

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new DoctorCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("analyze-allure", "--results-dir", "target/allure-results");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called doctor_analyze_failed_allure"));

        out = new StringWriter();
        exit = new CommandLine(new DoctorCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("analyze", temp.toString());
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called doctor_analyze_failed_allure"));

        out = new StringWriter();
        exit = new CommandLine(new TraceCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("summarize", "--path", "target/trace.zip");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called trace_summarize"));

        out = new StringWriter();
        exit = new CommandLine(new ReportCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("merge", "shard-1", "shard-2", "--output", "target/merged");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called report_merge_shards"));

        out = new StringWriter();
        exit = new CommandLine(new ProjectCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("init-ci", "--browsers", "chrome,edge");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called shaft_project_init_ci"));
    }
}
