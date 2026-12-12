package com.shaft.commandline.command;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.InitializeResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.Tool;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Unit tests for {@link ProjectCommand} option wiring across all lifecycle subcommands and offline stateless actions.
 */
class ProjectCommandTest {

    @Test
    void projectDirAndOverwriteWireAcrossCreateInitAgentsUpgradeCodegenAndVerify() {
        RecordingConnector connector = new RecordingConnector();

        assertEquals(0, execute(new ProjectCommand(connector),
                "create", "--project-dir", "demo-app", "--overwrite", "runner=JUnit", "platform=api"));
        assertEquals("shaft_project_create", connector.lastTool());
        assertEquals("demo-app", connector.lastArgs().path("outputDirectory").asText());
        assertTrue(connector.lastArgs().path("overwrite").asBoolean());
        assertEquals("JUnit", connector.lastArgs().path("runner").asText());

        assertEquals(0, execute(new ProjectCommand(connector),
                "init-agents", "--project-dir", "agent-repo", "--loop", "grok", "--overwrite"));
        assertEquals("shaft_project_init_agents", connector.lastTool());
        assertEquals("agent-repo", connector.lastArgs().path("targetDirectory").asText());
        assertEquals("grok", connector.lastArgs().path("loop").asText());
        assertTrue(connector.lastArgs().path("overwrite").asBoolean());

        assertEquals(0, execute(new ProjectCommand(connector),
                "upgrade", "--project-dir", "legacy-repo", "--overwrite", "upgradeType=session"));
        assertEquals("shaft_project_upgrade", connector.lastTool());
        assertEquals("legacy-repo", connector.lastArgs().path("projectRoot").asText());
        assertTrue(connector.lastArgs().path("approve").asBoolean());
        assertFalse(connector.lastArgs().path("dryRun").asBoolean());
        assertEquals("session", connector.lastArgs().path("upgradeType").asText());

        assertEquals(0, execute(new ProjectCommand(connector),
                "codegen-v2", "--project-dir", "codegen-repo", "targetUrl=https://example.test"));
        assertEquals("codegen_fullstack", connector.lastTool());
        assertEquals("codegen-repo", connector.lastArgs().path("workspaceRoot").asText());

        assertEquals(0, execute(new ProjectCommand(connector),
                "verify", "--project-dir", "verify-repo", "command=mvn -q test-compile"));
        assertEquals("verify_run_focused", connector.lastTool());
        assertEquals("verify-repo", connector.lastArgs().path("repositoryRoot").asText());
    }

    @Test
    void keyValueArgumentsTakePrecedenceOverFallbackOptions() {
        RecordingConnector connector = new RecordingConnector();

        assertEquals(0, execute(new ProjectCommand(connector),
                "init-agents", "--project-dir", "ignored-dir", "--overwrite",
                "targetDirectory=explicit-dir", "overwrite=false"));
        assertEquals("shaft_project_init_agents", connector.lastTool());
        assertEquals("explicit-dir", connector.lastArgs().path("targetDirectory").asText());
        assertFalse(connector.lastArgs().path("overwrite").asBoolean());
    }

    @Test
    void offlineInProcessActionsSetStatelessAndExecuteWithoutConnectingMcp() throws Exception {
        Path wsRoot = Files.createTempDirectory(Files.createDirectories(Path.of("target")), "proj-offline-");
        try {
            Path repo = Files.createDirectories(wsRoot.resolve("ci-repo"));
            Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
            Path sampleTest = Files.createDirectories(repo.resolve("src/test/java/demo")).resolve("CleanTest.java");
            Files.writeString(sampleTest, "package demo;\nclass CleanTest {}\n", StandardCharsets.UTF_8);
            String relRepo = Path.of("").toAbsolutePath().relativize(repo.toAbsolutePath()).toString();

            AtomicBoolean remoteCalled = new AtomicBoolean();
            McpConnector failIfConnected = (requiresSession, stdioOk) -> {
                remoteCalled.set(true);
                throw new AssertionError("Offline in-process action must not open an MCP connection.");
            };

            StringWriter ciOut = new StringWriter();
            StringWriter ciErr = new StringWriter();
            int ciExit = new CommandLine(new ProjectCommand(failIfConnected))
                    .setOut(new PrintWriter(ciOut, true))
                    .setErr(new PrintWriter(ciErr, true))
                    .execute("init-ci",
                            "--stateless",
                            "--project-dir", relRepo,
                            "--browsers", "chrome,firefox",
                            "--os", "ubuntu-latest",
                            "--java-version", "25",
                            "--build-tool", "maven",
                            "--overwrite");
            assertEquals(0, ciExit, ciErr.toString());
            assertFalse(remoteCalled.get());
            assertTrue(Files.isRegularFile(repo.resolve(".github/workflows/shaft-tests.yml")));

            StringWriter defaultOut = new StringWriter();
            StringWriter defaultErr = new StringWriter();
            int defaultCiExit = new CommandLine(new ProjectCommand())
                    .setOut(new PrintWriter(defaultOut, true))
                    .setErr(new PrintWriter(defaultErr, true))
                    .execute("init-ci",
                            "--project-dir", relRepo,
                            "--browsers", "chrome",
                            "--overwrite");
            assertEquals(0, defaultCiExit, defaultErr.toString());

            StringWriter guardOut = new StringWriter();
            StringWriter guardErr = new StringWriter();
            int guardExit = new CommandLine(new ProjectCommand(failIfConnected))
                    .setOut(new PrintWriter(guardOut, true))
                    .setErr(new PrintWriter(guardErr, true))
                    .execute("guardrails", "--stateless", "--project-dir", relRepo);
            assertEquals(0, guardExit, guardErr.toString());
            assertFalse(remoteCalled.get());
            assertTrue(guardOut.toString().contains("\"passed\" : true") || guardOut.toString().contains("\"passed\":true"),
                    guardOut.toString());
        } finally {
            try (var walk = Files.walk(wsRoot)) {
                for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
                    Files.deleteIfExists(p);
                }
            }
        }
    }

    @Test
    void defaultConstructorAndUnknownActionReportCleanUsageError() {
        ProjectCommand defaultCmd = new ProjectCommand();
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exit = new CommandLine(defaultCmd)
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute("unknown-subcommand");
        assertEquals(2, exit);
        assertTrue(err.toString().contains("Unknown project action: unknown-subcommand"), err.toString());
    }

    private static int execute(ProjectCommand command, String... args) {
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        return new CommandLine(command)
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute(args);
    }

    private static final class RecordingConnector implements McpConnector {
        private final List<String> tools = new ArrayList<>();
        private final List<ObjectNode> arguments = new ArrayList<>();

        String lastTool() {
            return tools.getLast();
        }

        ObjectNode lastArgs() {
            return arguments.getLast();
        }

        @Override
        public McpClient connect(boolean requiresSession, boolean stdioOk) {
            return new McpClient() {
                @Override
                public InitializeResult initialize() {
                    return new InitializeResult("shaft-mcp", "2.0", "");
                }

                @Override
                public List<Tool> listTools() {
                    return List.of();
                }

                @Override
                public CallToolResult callTool(String name, ObjectNode args) {
                    tools.add(name);
                    arguments.add(args == null ? Json.newObject() : args);
                    return new CallToolResult(List.of(new Content("text", "ok")), false);
                }

                @Override
                public JsonNode listToolsRaw() {
                    return Json.newObject();
                }

                @Override
                public JsonNode callToolRaw(String name, ObjectNode args) {
                    tools.add(name);
                    arguments.add(args == null ? Json.newObject() : args);
                    ObjectNode res = Json.newObject();
                    res.put("isError", false);
                    return res;
                }

                @Override
                public void close() {
                }
            };
        }
    }
}
