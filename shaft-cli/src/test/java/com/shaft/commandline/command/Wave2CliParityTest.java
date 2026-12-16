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

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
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
    void testCommandContextAwareHeadlessDefaults(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        List<List<String>> interactiveCmds = new ArrayList<>();
        TestCommand desktopCmd = new TestCommand((command, dir, out, err) -> {
            interactiveCmds.add(command);
            return 0;
        }, Map.of("DISPLAY", ":0"), "Linux");
        assertEquals(0, new CommandLine(desktopCmd).execute("run", "--project-dir", temp.toString()));
        assertFalse(interactiveCmds.getFirst().stream().anyMatch(a -> a.startsWith("-DheadlessExecution=")));

        List<List<String>> macCmds = new ArrayList<>();
        TestCommand macCmd = new TestCommand((command, dir, out, err) -> {
            macCmds.add(command);
            return 0;
        }, Map.of(), "Mac OS X");
        assertEquals(0, new CommandLine(macCmd).execute("run", "--project-dir", temp.toString()));
        assertFalse(macCmds.getFirst().stream().anyMatch(a -> a.startsWith("-DheadlessExecution=")));

        List<List<String>> ciCmds = new ArrayList<>();
        TestCommand ciCmd = new TestCommand((command, dir, out, err) -> {
            ciCmds.add(command);
            return 0;
        }, Map.of("CI", "true", "DISPLAY", ":0"), "Linux");
        assertEquals(0, new CommandLine(ciCmd).execute("run", "--project-dir", temp.toString()));
        assertTrue(ciCmds.getFirst().contains("-DheadlessExecution=true"));

        List<List<String>> noDisplayLinux = new ArrayList<>();
        TestCommand headlessLinuxCmd = new TestCommand((command, dir, out, err) -> {
            noDisplayLinux.add(command);
            return 0;
        }, Map.of(), "Linux");
        assertEquals(0, new CommandLine(headlessLinuxCmd).execute("run", "--project-dir", temp.toString()));
        assertTrue(noDisplayLinux.getFirst().contains("-DheadlessExecution=true"));

        List<List<String>> explicitHeaded = new ArrayList<>();
        TestCommand headedInCi = new TestCommand((command, dir, out, err) -> {
            explicitHeaded.add(command);
            return 0;
        }, Map.of("CI", "true"), "Linux");
        assertEquals(0, new CommandLine(headedInCi).execute("run", "--project-dir", temp.toString(), "--headed"));
        assertTrue(explicitHeaded.getFirst().contains("-DheadlessExecution=false"));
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
    void shaftCliRegistersWave2SubcommandsAndStatelessEngineSupportsWave2Tools() throws Exception {
        Path temp = Files.createTempDirectory(Files.createDirectories(Path.of("target")), "w2-");
        String relTemp = Path.of("").toAbsolutePath().relativize(temp.toAbsolutePath()).toString();
        try {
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

        ObjectNode projArgs = Json.newObject();
        projArgs.put("projectDir", relTemp);
        assertEquals(0, InProcessStatelessEngine.execute("properties_validate", projArgs).exitCode());
        assertEquals(0, InProcessStatelessEngine.execute("properties_effective", projArgs).exitCode());
        assertEquals(0, InProcessStatelessEngine.execute("properties_profiles", projArgs).exitCode());
        assertEquals(0, InProcessStatelessEngine.execute("properties_init_secrets", projArgs).exitCode());
        assertEquals(0, InProcessStatelessEngine.execute("visual_baselines_list", projArgs).exitCode());

        ObjectNode resolveArgs = Json.newObject();
        resolveArgs.put("projectDir", relTemp);
        resolveArgs.put("action", "reject");
        resolveArgs.put("all", true);
        assertEquals(0, InProcessStatelessEngine.execute("visual_baselines_resolve", resolveArgs).exitCode());

        ObjectNode guardrailArgs = Json.newObject();
        guardrailArgs.put("code", "class SampleTest {}");
        assertEquals(0, InProcessStatelessEngine.execute("test_code_guardrails_check", guardrailArgs).exitCode());

        ObjectNode ciArgs = Json.newObject();
        ciArgs.put("projectDir", relTemp);
        ciArgs.put("buildTool", "maven");
        ciArgs.putArray("browsers").add("chrome");
        assertEquals(0, InProcessStatelessEngine.execute("shaft_project_init_ci", ciArgs).exitCode());
        } finally {
            cleanDir(temp);
        }
    }

    @Test
    void testTraceReportVisualPropertiesAndDoctorCoverAdditionalActions(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path failedXmlDir = temp.resolve("allure-results");
        Files.createDirectories(failedXmlDir);
        Files.writeString(failedXmlDir.resolve("f1-result.json"),
                "{\"uuid\":\"f1\",\"name\":\"broken\",\"fullName\":\"com.example.DemoTest.broken\",\"status\":\"failed\"}",
                StandardCharsets.UTF_8);

        List<List<String>> ran = new ArrayList<>();
        TestCommand.ProcessRunner okRunner = (command, dir, out, err) -> {
            ran.add(command);
            return 0;
        };
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        assertEquals(2, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", temp.toString(), "--headed", "--headless"));
        assertEquals(2, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("unknown", "--project-dir", temp.toString()));
        Path emptyDir = Files.createDirectories(temp.resolve("no-build"));
        assertEquals(2, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", emptyDir.toString()));

        assertEquals(0, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "DemoTest#broken", "--project-dir", temp.toString(), "--offline", "--browser", "chrome", "--json"));
        assertEquals(0, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("rerun-failed", "--project-dir", temp.toString(), "--results-dir", failedXmlDir.toString(), "--online"));
        assertEquals(0, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "DemoTest#broken", "--project-dir", temp.toString(), "--build-tool", "gradle"));
        assertEquals(1, new CommandLine(new TestCommand((c, d, o, e) -> 1)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", temp.toString()));
        assertEquals(3, ran.size());

        Path emptyResults = Files.createDirectories(temp.resolve("empty-results"));
        assertEquals(0, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("rerun-failed", "--project-dir", temp.toString(), "--results-dir", emptyResults.toString()));

        Path toClean = temp.resolve("allure-clean-target");
        Files.createDirectories(toClean);
        Files.writeString(toClean.resolve("stale.txt"), "x", StandardCharsets.UTF_8);
        out = new StringWriter();
        assertEquals(0, new CommandLine(new ReportCommand(InProcessMcp.connector())).setOut(new PrintWriter(out, true))
                .execute("clean", "--results", toClean.toString()));
        assertTrue(out.toString().contains("\"clean\""));
        assertEquals(2, new CommandLine(new ReportCommand(InProcessMcp.connector())).setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true)).execute("generate"));
        assertEquals(0, new CommandLine(new ReportCommand(InProcessMcp.connector())).setOut(new PrintWriter(out, true))
                .execute("mutes"));

        McpConnector connector = InProcessMcp.connector();
        out = new StringWriter();
        assertEquals(0, new CommandLine(new TraceCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("read", "--path", "target/trace.zip", "--max-chars", "500"));
        assertTrue(out.toString().contains("called trace_read"));
        assertEquals(0, new CommandLine(new TraceCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("open", "--print-path-only", "--path", "target/trace.zip"));
        assertEquals(0, new CommandLine(new TraceCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("open", "--path", "target/trace.zip"));
        assertEquals(2, new CommandLine(new TraceCommand(connector)).setErr(new PrintWriter(err, true)).execute("bogus"));

        out = new StringWriter();
        assertEquals(0, new CommandLine(new VisualCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("accept", "btn", "--project-dir", temp.toString()));
        assertTrue(out.toString().contains("called visual_baselines_resolve"));
        assertEquals(0, new CommandLine(new VisualCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("reject", "--all", "--project-dir", temp.toString()));

        out = new StringWriter();
        assertEquals(0, new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("validate", "--project-dir", temp.toString(), "--platform", "web", "--execution", "local"));
        assertTrue(out.toString().contains("called properties_validate"));
        assertEquals(0, new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("effective", "--project-dir", temp.toString()));
        assertEquals(0, new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("profiles", "--project-dir", temp.toString()));
        assertEquals(0, new CommandLine(new PropertiesCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("init-secrets", "--project-dir", temp.toString()));

        out = new StringWriter();
        assertEquals(0, new CommandLine(new DoctorCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("analyze-trace", "--results-dir", "target/trace.zip"));
        assertTrue(out.toString().contains("called doctor_analyze_trace"));

        Path wsDir = Files.createTempDirectory(Files.createDirectories(Path.of("target")), "w2-g-");
        try {
            Path badJava = wsDir.resolve("BadSleepTest.java");
            Files.writeString(badJava, "class BadSleepTest { void x() throws Exception { Thread." + "sleep(5); } }", StandardCharsets.UTF_8);
            ObjectNode badGuardrails = Json.newObject().put("path", Path.of("").toAbsolutePath().relativize(badJava.toAbsolutePath()).toString());
            assertEquals(1, InProcessStatelessEngine.execute("test_code_guardrails_check", badGuardrails).exitCode());
        } finally {
            cleanDir(wsDir);
        }

        // Cover failing matrix shards, malformed/non-failing Allure results, relative results-dir, and process launch I/O failure.
        Path extraResults = temp.resolve("relative-results");
        Files.createDirectories(extraResults);
        Files.writeString(extraResults.resolve("pass-result.json"), "{\"status\":\"passed\",\"fullName\":\"com.example.A.p\"}", StandardCharsets.UTF_8);
        Files.writeString(extraResults.resolve("nodot-result.json"), "{\"status\":\"broken\",\"fullName\":\"SmokeCheck\"}", StandardCharsets.UTF_8);
        Files.writeString(extraResults.resolve("bad-result.json"), "{invalid-json", StandardCharsets.UTF_8);
        assertEquals(0, new CommandLine(new TestCommand(okRunner)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("rerun-failed", "--project-dir", temp.toString(), "--results-dir", "relative-results", "--browser", "firefox"));
        assertEquals(1, new CommandLine(new TestCommand((c, d, o, e) -> 1)).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", " ", "--json"));
        assertEquals(1, new CommandLine(new TestCommand((c, d, o, e) -> {
            throw new IOException("no mvn");
        })).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", temp.toString()));

        Path gradleOnly = Files.createDirectories(temp.resolve("gradle-only"));
        Files.writeString(gradleOnly.resolve("build.gradle"), "// empty", StandardCharsets.UTF_8);
        assertEquals("gradle", TestCommand.resolveBuildTool(gradleOnly, "auto"));

        ReportCommand reportWithKeyVal = new ReportCommand(connector);
        out = new StringWriter();
        try {
            assertEquals(0, new CommandLine(reportWithKeyVal).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                    .execute("generate", "--single-file", "resultsDirectory=" + extraResults));
            assertEquals(1, new CommandLine(reportWithKeyVal).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                    .execute("generate", "results=" + temp.resolve("missing-results-dir")));
        } finally {
            System.clearProperty("allure.singleFile");
        }
        assertEquals(2, new CommandLine(reportWithKeyVal).setErr(new PrintWriter(err, true)).execute("unknown"));

        // Additional Doctor/Project/Visual/Trace branch parity.
        out = new StringWriter();
        assertEquals(0, new CommandLine(new DoctorCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("analyze", "tracePath=trace.zip"));
        assertTrue(out.toString().contains("called doctor_analyze_trace"));
        assertEquals(0, new CommandLine(new DoctorCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("analyze", "allure-results"));
        assertEquals(2, new CommandLine(new DoctorCommand(connector)).setErr(new PrintWriter(err, true))
                .execute("bogus"));

        out = new StringWriter();
        assertEquals(0, new CommandLine(new ProjectCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("init-ci", "--project-dir", temp.toString(), "--os", "macos-latest",
                        "--java-version", "25", "--build-tool", "maven", "--overwrite", "--browsers", "chrome"));
        assertEquals(0, new CommandLine(new ProjectCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("guardrails", "--path", temp.toString()));

        assertEquals(2, new CommandLine(new VisualCommand(connector)).setErr(new PrintWriter(err, true))
                .execute("bogus"));
        assertEquals(0, new CommandLine(new VisualCommand(connector)).setOut(new PrintWriter(out, true))
                .execute("accept", "--project-dir", temp.toString()));

        McpConnector failingConnector = (stdioOk, initFallback) -> new com.shaft.commandline.mcp.McpClient() {
            @Override
            public com.shaft.commandline.mcp.InitializeResult initialize() {
                return new com.shaft.commandline.mcp.InitializeResult("shaft-mcp", "1.0", "2025-03-26");
            }

            @Override
            public List<com.shaft.commandline.mcp.Tool> listTools() {
                return List.of();
            }

            @Override
            public com.shaft.commandline.mcp.CallToolResult callTool(String name, ObjectNode args) {
                return new com.shaft.commandline.mcp.CallToolResult(
                        List.of(new com.shaft.commandline.mcp.Content("text", "trace viewer failed")), true);
            }

            @Override
            public tools.jackson.databind.JsonNode listToolsRaw() {
                return Json.newObject();
            }

            @Override
            public tools.jackson.databind.JsonNode callToolRaw(String name, ObjectNode args) {
                return Json.newObject();
            }

            @Override
            public void close() {
            }
        };
        assertEquals(1, new CommandLine(new TraceCommand(failingConnector)).setErr(new PrintWriter(err, true))
                .execute("open", "trace.zip"));
        assertEquals(1, new CommandLine(new TestCommand((c, d, o, e) -> {
            throw new InterruptedException("cancelled");
        })).setOut(new PrintWriter(out, true)).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", temp.toString()));
        assertTrue(Thread.interrupted());
        assertEquals(2, new CommandLine(new TestCommand()).setErr(new PrintWriter(err, true))
                .execute("run", "--project-dir", emptyDir.toString()));
    }

    @Test
    void parallelMatrixGradleInitScriptPropertiesDashDAndDoctorCliActions(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("build.gradle"), "plugins { id 'java' }", StandardCharsets.UTF_8);
        List<String> scripts = new CopyOnWriteArrayList<>();
        Set<String> threads = ConcurrentHashMap.newKeySet();
        CountDownLatch latch = new CountDownLatch(2);
        TestCommand cmd = new TestCommand((c, d, o, e) -> {
            threads.add(Thread.currentThread().getName());
            int idx = c.indexOf("--init-script");
            if (idx >= 0) scripts.add(Files.readString(Path.of(c.get(idx + 1)), StandardCharsets.UTF_8));
            latch.countDown();
            latch.await(3, TimeUnit.SECONDS);
            return 0;
        });
        assertEquals(0, new CommandLine(cmd).setOut(new PrintWriter(new StringWriter(), true))
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", "chrome,firefox",
                        "--parallel", "2", "--headed", "--profile", "staging", "-DcustomProp=val1"));
        assertEquals(2, threads.size());
        assertTrue(scripts.getFirst().contains("systemProperty('customProp', 'val1')"));

        assertEquals(2, new CommandLine(cmd).setErr(new PrintWriter(new StringWriter(), true))
                .execute("run", "--project-dir", temp.toString(), "--unknown-flag"));
        assertTrue(cmd.buildCommand(temp, "maven", List.of("SampleTest"), "chrome", "target/allure-results")
                .contains("-DtargetBrowserName=chrome"));

        Files.createDirectories(temp.resolve("allure-results-chrome"));
        StringWriter matrixOut = new StringWriter();
        assertEquals(1, new CommandLine(new TestCommand((c, d, o, e) -> 1))
                .setOut(new PrintWriter(matrixOut, true))
                .execute("matrix", "--project-dir", temp.toString(), "--browsers", "chrome",
                        "--parallel", "1", "--json", "-DflagOnly"));
        assertTrue(matrixOut.toString().contains("\"action\":\"matrix\""));

        StringWriter pOut = new StringWriter();
        assertEquals(0, new CommandLine(new PropertiesCommand()).setOut(new PrintWriter(pOut, true))
                .execute("effective", "-DtargetBrowserName=safari"));
        assertTrue(pOut.toString().contains("safari"));

        StringWriter dErr = new StringWriter();
        assertEquals(1, new CommandLine(new DoctorCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .setErr(new PrintWriter(dErr, true)).execute("publish-draft-pr", "--approval-token", "t"));
        assertTrue(dErr.toString().contains("--manifest is required"));
        StringWriter dErrEq = new StringWriter();
        assertEquals(1, new CommandLine(new DoctorCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .setErr(new PrintWriter(dErrEq, true)).execute("publish-draft-pr", "--approval-token", "t=1", "--json=false"));
        assertTrue(dErrEq.toString().contains("--manifest is required"));
        assertEquals(1, new CommandLine(new DoctorCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .setErr(new PrintWriter(new StringWriter(), true))
                .execute("propose-fix", "--args", "{\"issue\":\"#1\",\"approve\":true,\"allowedPath\":[\"A.java\",\"B.java\"]}"));
        assertEquals(2, new CommandLine(new DoctorCommand()).setErr(new PrintWriter(new StringWriter(), true))
                .execute("analyze", "--unknown-flag"));
        assertEquals(2, new CommandLine(new PropertiesCommand()).setErr(new PrintWriter(new StringWriter(), true))
                .execute("effective", "--unknown-opt"));
        assertEquals(2, new CommandLine(new PropertiesCommand()).setErr(new PrintWriter(new StringWriter(), true))
                .execute("effective", "-D=invalid"));
        assertEquals(0, new CommandLine(new PropertiesCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .execute("effective", "-DheadlessExecution"));
        assertEquals(1, new CommandLine(new DoctorCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .setErr(new PrintWriter(new StringWriter(), true)).execute("propose-fix", "issue=#1"));
        assertEquals(1, new CommandLine(new DoctorCommand()).setOut(new PrintWriter(new StringWriter(), true))
                .setErr(new PrintWriter(new StringWriter(), true))
                .execute("propose-fix", "--approval-token=tok", "extraPos", "--args", "{\"k\":null}"));
    }

    private static void cleanDir(Path d) throws IOException {
        try (var w = Files.walk(d)) {
            for (Path p : w.sorted(Comparator.reverseOrder()).toList()) Files.deleteIfExists(p);
        }
    }
}
