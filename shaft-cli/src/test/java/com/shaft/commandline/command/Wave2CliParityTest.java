package com.shaft.commandline.command;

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

class Wave2CliParityTest {

    @Test
    void statelessInProcessPropertiesGuardrailsAndInitCiExecute(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        ObjectNode listArgs = Json.newObject();
        listArgs.put("category", "web");
        var listRes = InProcessStatelessEngine.execute("properties_list", listArgs);
        assertEquals(0, listRes.exitCode());
        assertTrue(listRes.payload().path("count").asInt() > 0);

        ObjectNode ciArgs = Json.newObject();
        ciArgs.put("projectDir", temp.toString());
        var ciRes = InProcessStatelessEngine.execute("shaft_project_init_ci", ciArgs);
        assertEquals(0, ciRes.exitCode());
        assertEquals("CREATED", ciRes.payload().path("outcome").asText());
        assertTrue(Files.isRegularFile(temp.resolve(".github/workflows/shaft-tests.yml")));
    }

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
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", "chrome,firefox", "--headed", "--profile", "staging");
        assertEquals(0, exit);
        assertEquals(2, ran.size());
        assertTrue(ran.getFirst().contains("-DheadlessExecution=false"));
        assertTrue(ran.getFirst().contains("-DtargetBrowserName=chrome"));
        assertTrue(ran.getFirst().contains("-DpropertiesFolderPath=src/test/resources/properties/staging"));
        assertTrue(ran.get(1).contains("-DtargetBrowserName=firefox"));
    }

    @Test
    void doctorAnalyzeAllureTraceVisualReportAndProjectDispatch(@TempDir Path temp) {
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
        exit = new CommandLine(new VisualCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("accept", "--all");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called visual_baselines_resolve"));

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

        assertTrue(new PropertiesCommand().getClass().equals(PropertiesCommand.class));
        out = new StringWriter();
        exit = new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("profiles");
        assertEquals(0, exit);
        assertTrue(out.toString().contains("called properties_profiles"));
    }
}
