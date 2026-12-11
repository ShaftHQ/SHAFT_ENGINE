package com.shaft.commandline.command;

import com.shaft.commandline.ShaftCli;
import com.shaft.commandline.runtime.InProcessStatelessEngine;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.testsupport.InProcessMcp;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.node.ObjectNode;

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
 * Wave 2 CLI parity tests covering TestCommand, DoctorCommand, TraceCommand, ReportCommand,
 * ProjectCommand, PropertiesCommand, VisualCommand, ShaftCli subcommand wiring, and
 * InProcessStatelessEngine Wave 2 tools.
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

        out = new StringWriter();
        exit = new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("list", "--category", "web");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called properties_list"));

        out = new StringWriter();
        exit = new CommandLine(new VisualCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("list", "--project-dir", temp.toString());
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called visual_baselines_list"));
    }

    @Test
    void shaftCliRegistersWave2SubcommandsAndStatelessEngineSupportsWave2Tools(@TempDir Path temp) {
        CommandLine root = new CommandLine(new ShaftCli());
        for (String sub : List.of("properties", "visual", "test", "trace")) {
            assertTrue(root.getSubcommands().containsKey(sub), "ShaftCli missing subcommand: " + sub);
        }
        assertTrue(InProcessStatelessEngine.supports("properties_list"));
        assertTrue(InProcessStatelessEngine.supports("visual_baselines_list"));
        assertTrue(InProcessStatelessEngine.supports("test_code_guardrails_check"));
        assertTrue(InProcessStatelessEngine.supports("shaft_project_init_ci"));

        ObjectNode propsArgs = Json.newObject();
        propsArgs.put("category", "web");
        InProcessStatelessEngine.ExecutionResult res = InProcessStatelessEngine.execute("properties_list", propsArgs);
        assertEquals(0, res.exitCode());
        assertTrue(res.payload().path("count").asInt() >= 1);
    }
}
