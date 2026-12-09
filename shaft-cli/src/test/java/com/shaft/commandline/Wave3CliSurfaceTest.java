package com.shaft.commandline;

import com.shaft.commandline.command.ApiCommand;
import com.shaft.commandline.command.CompletionCommand;
import com.shaft.commandline.command.DbCommand;
import com.shaft.commandline.command.DesktopCommand;
import com.shaft.commandline.command.ExploreCommand;
import com.shaft.commandline.command.FileCommand;
import com.shaft.commandline.command.HealerCommand;
import com.shaft.commandline.command.MobileCommand;
import com.shaft.commandline.command.ProjectCommand;
import com.shaft.commandline.command.TerminalCommand;
import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.InProcessStatelessEngine;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.session.McpLauncherLocator;
import com.shaft.commandline.session.SessionInfo;
import com.shaft.commandline.session.SessionManager;
import com.shaft.commandline.session.SessionStore;
import com.shaft.commandline.testsupport.InProcessMcp;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.node.ObjectNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave3CliSurfaceTest {
    private final McpConnector connector = InProcessMcp.connector();

    @Test
    void inProcessStatelessEngineRunsWithoutBootingMcpJvm(@TempDir Path tempDir) {
        ObjectNode cmpArgs = Json.newObject();
        cmpArgs.put("expectedJson", "{\"ok\":true}");
        cmpArgs.put("actualJson", "{\"ok\":true,\"extra\":1}");
        cmpArgs.put("mode", "contains");
        InProcessStatelessEngine.ExecutionResult cmp = InProcessStatelessEngine.execute("api_compare_json", cmpArgs);
        assertEquals(0, cmp.exitCode());
        assertEquals(true, cmp.payload().path("matched").asBoolean());

        ObjectNode dbArgs = Json.newObject();
        dbArgs.put("sql", "DROP TABLE users");
        InProcessStatelessEngine.ExecutionResult dbErr = InProcessStatelessEngine.execute("db_query", dbArgs);
        assertEquals(2, dbErr.exitCode());

        ObjectNode searchArgs = Json.newObject();
        searchArgs.put("query", "graphql");
        searchArgs.put("surface", "api");
        InProcessStatelessEngine.ExecutionResult search = InProcessStatelessEngine.execute("tools_search", searchArgs);
        assertEquals(0, search.exitCode());
        assertTrue(search.payload().path("matchCount").asInt() >= 1);
    }

    @Test
    void namedSessionStoresIsolateMetadataAndPruneDeadPids(@TempDir Path tempDir) {
        SessionStore root = new SessionStore(tempDir);
        SessionManager manager = new SessionManager(new McpLauncherLocator(), root);

        root.save(new SessionInfo(10001, Long.MAX_VALUE, "a.jar", "2026-12-09T00:00:00Z"));
        root.forName("mobile-qa").save(new SessionInfo(10002, ProcessHandle.current().pid(), "a.jar", "2026-12-09T00:00:00Z"));
        manager.use("mobile-qa");

        List<SessionManager.NamedSessionStatus> listed = manager.list();
        assertEquals(2, listed.size());
        assertTrue(listed.stream().anyMatch(s -> "mobile-qa".equals(s.name()) && s.active() && s.running()));

        int pruned = manager.prune();
        assertEquals(1, pruned);
        assertEquals(1, manager.list().size());

        assertEquals(tempDir, root.rootDir());
        assertEquals("mobile-qa", root.currentSessionName());
        root.setCurrentSessionName("custom-tab");
        assertEquals("custom-tab", root.currentSessionName());
        assertEquals(List.of("mobile-qa"), root.listSessionNames());

        ConnectionFactory realFactory = new ConnectionFactory(manager, new McpLauncherLocator());
        assertTrue(realFactory.hasLiveSession("mobile-qa"));
        assertFalse(realFactory.hasLiveSession("missing-session"));
    }

    @Test
    void curatedSurfaceCommandsDispatchToCorrespondingMcpTools() {
        assertTrue(dispatches(new ApiCommand(connector), "api_graphql", "graphql", "baseUrl=https://api.example"));
        assertTrue(dispatches(new DbCommand(connector), "db_query", "query", "sql=SELECT 1"));
        assertTrue(dispatches(new MobileCommand(connector), "mobile_emulator_list", "emulator-list"));
        assertTrue(dispatches(new DesktopCommand(connector), "desktop_windows", "windows"));
        assertTrue(dispatches(new TerminalCommand(connector), "terminal_exec", "exec", "command=echo hi"));
        assertTrue(dispatches(new FileCommand(connector), "file_read", "read", "path=pom.xml"));
        assertTrue(dispatches(new ExploreCommand(connector), "test_plan_explore", "plan"));
        assertTrue(dispatches(new HealerCommand(connector), "healer_run_failed_test", "run"));
        assertTrue(dispatches(new ProjectCommand(connector), "shaft_project_create", "create"));
    }

    @Test
    void completionAndCompactEnvelopesWorkCleanly() {
        StringWriter bashOut = new StringWriter();
        int exit = new CommandLine(new CompletionCommand())
                .setOut(new PrintWriter(bashOut, true))
                .execute("zsh");
        assertEquals(0, exit);
        assertTrue(bashOut.toString().contains("_shaft_cli"));

        ToolOptions opts = new ToolOptions();
        opts.stateless = true;
        opts.compact = true;
        StringWriter cliOut = new StringWriter();
        StringWriter cliErr = new StringWriter();
        int toolExit = ToolInvoker.invoke(connector, "tools_search", opts,
                List.of("query=browser"), false,
                new PrintWriter(cliOut, true), new PrintWriter(cliErr, true));
        assertEquals(0, toolExit);
        assertTrue(cliOut.toString().contains("matches"));
    }

    @Test
    void statelessHardeningRejectsTraversalAndStackedSql(@TempDir Path tempDir) {
        SessionStore rootStore = new SessionStore(tempDir);
        boolean traversalBlocked = false;
        try {
            rootStore.forName("..");
        } catch (IllegalArgumentException expected) {
            traversalBlocked = true;
        }
        assertTrue(traversalBlocked);

        ObjectNode stackedArgs = Json.newObject();
        stackedArgs.put("sql", "SELECT 1; DROP TABLE foo");
        assertEquals(2, InProcessStatelessEngine.execute("db_query", stackedArgs).exitCode());

        ObjectNode cteWriteArgs = Json.newObject();
        cteWriteArgs.put("sql", "WITH x AS (DELETE FROM foo) SELECT * FROM x");
        assertEquals(2, InProcessStatelessEngine.execute("db_query", cteWriteArgs).exitCode());
    }

    private static boolean dispatches(Object command, String expectedTool, String... args) {
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exit = new CommandLine(command)
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute(args);
        return exit == 0 && out.toString().contains("called " + expectedTool);
    }
}
