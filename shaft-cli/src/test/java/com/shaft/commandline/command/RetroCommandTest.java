package com.shaft.commandline.command;

import com.shaft.commandline.ShaftCli;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.util.Json;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RetroCommandTest {

    private static final McpConnector REFUSES_TO_CONNECT = (requiresSession, stdioOk) -> {
        throw new AssertionError("local retro commands must not start an MCP daemon");
    };

    @Test
    void shaftCliRegistersRetroSubcommandAndDefaultConstructorInitializes() {
        CommandLine root = new CommandLine(new ShaftCli());
        assertNotNull(root.getSubcommands().get("retro"));
        assertEquals("retro", new CommandLine(new RetroCommand()).getCommandSpec().name());
    }

    @Test
    void briefIsZeroBytesWhenCleanAndBoundedAfterPromotionAndResolveWorks(@TempDir Path workspace) {
        CliResult cleanBrief = exec(workspace, "brief", "--surface", "web", "--files", "LoginTest.java");
        assertEquals(0, cleanBrief.exit);
        assertEquals("", cleanBrief.out);

        CliResult strike1 = exec(workspace, "record",
                "--title", "Login button click intercepted",
                "--signature", "ElementClickInterceptedException #login",
                "--surface", "web",
                "--cause", "LOCATOR",
                "--severity", "high",
                "--run-id", "r1",
                "--files", "src/test/java/LoginTest.java");
        assertEquals(0, strike1.exit, strike1.err);
        JsonNode s1Json = Json.MAPPER.readTree(strike1.out);
        String itemId = s1Json.path("item").path("id").asText();
        assertFalse(s1Json.path("item").path("persistent").asBoolean());

        CliResult promoted = exec(workspace, "promote", itemId, "--note", "Confirmed recurring");
        assertEquals(0, promoted.exit, promoted.err);
        assertTrue(Json.MAPPER.readTree(promoted.out).path("item").path("persistent").asBoolean());

        CliResult activeBrief = exec(workspace, "brief", "--surface", "web", "--files", "LoginTest.java");
        assertEquals(0, activeBrief.exit);
        assertFalse(activeBrief.out.isEmpty());
        assertTrue(activeBrief.out.getBytes(StandardCharsets.UTF_8).length <= 600);
        assertTrue(activeBrief.out.contains(itemId));

        CliResult listed = exec(workspace, "list", "--surface", "web");
        assertEquals(0, listed.exit);
        assertTrue(listed.out.contains(itemId));

        CliResult resolved = exec(workspace, "resolve", itemId, "--detail", "Waited for overlay dismissal");
        assertEquals(0, resolved.exit, resolved.err);
        assertEquals("resolved", Json.MAPPER.readTree(resolved.out).path("item").path("status").asText());

        CliResult afterResolveBrief = exec(workspace, "brief", "--surface", "web", "--files", "LoginTest.java");
        assertEquals(0, afterResolveBrief.exit);
        assertEquals("", afterResolveBrief.out);

        StringWriter liveOut = new StringWriter();
        StringWriter liveErr = new StringWriter();
        int liveExit = new CommandLine(new RetroCommand(com.shaft.commandline.testsupport.InProcessMcp.connector()))
                .setOut(new PrintWriter(liveOut, true))
                .setErr(new PrintWriter(liveErr, true))
                .execute("record", "--live", "--title", "Live failure", "--surface", "api", "--top", "5");
        assertEquals(0, liveExit, liveErr.toString());
        assertTrue(liveOut.toString().contains("called retro_record"), liveOut.toString());
        assertTrue(liveOut.toString().contains("Live failure"), liveOut.toString());
    }

    @Test
    void coversCliEdgeBranchesLiveAliasesAndErrors(@TempDir Path workspace) {
        assertEquals(2, exec(workspace, "bogus").exit);
        assertEquals(2, exec(workspace, "record").exit);
        assertEquals(2, exec(workspace, "resolve").exit);
        assertEquals(1, exec(workspace, "resolve", "RETRO-000000000000").exit);

        CliResult rec = exec(workspace, "record",
                "--signature", "TimeoutException on checkout",
                "--cause", "TIMING",
                "--detail", "Initial timeout note",
                "files=PageA.java,PageB.java");
        assertEquals(0, rec.exit, rec.err);
        String id = Json.MAPPER.readTree(rec.out).path("item").path("id").asText();

        CliResult briefJson = exec(workspace, "brief", "--json", "files=PageA.java");
        assertEquals(0, briefJson.exit, briefJson.err);
        assertTrue(briefJson.out.contains("\"bytes\""));

        CliResult promoted = exec(workspace, "promote", "id=" + id, "note=Promoted via kv");
        assertEquals(0, promoted.exit, promoted.err);

        CliResult briefNonEmpty = exec(workspace, "brief");
        assertEquals(0, briefNonEmpty.exit, briefNonEmpty.err);
        assertTrue(briefNonEmpty.out.contains(id));

        CliResult listJson = exec(workspace, "list", "--json", "--include-ephemeral", "--top", "5", "files=PageA.java");
        assertEquals(0, listJson.exit, listJson.err);
        assertTrue(listJson.out.contains(id));

        var connector = com.shaft.commandline.testsupport.InProcessMcp.connector();
        for (String[] argv : new String[][]{
                {"brief", "--live", "--files", "A.java", "--include-ephemeral", "--top", "3", "--status", "open"},
                {"list", "--live", "--files", "B.java", "--top", "2"},
                {"record", "--live", "--signature", "Sig", "--force-promote", "--files", "A.java", "--test-id", "T#m"},
                {"resolve", "--live", id, "--detail", "Fixed"}
        }) {
            StringWriter lo = new StringWriter();
            StringWriter le = new StringWriter();
            int exit = new CommandLine(new RetroCommand(connector))
                    .setOut(new PrintWriter(lo, true))
                    .setErr(new PrintWriter(le, true))
                    .execute(argv);
            assertEquals(0, exit, le.toString());
        }
    }

    private static CliResult exec(Path workspace, String... args) {
        String[] full = new String[args.length + 2];
        System.arraycopy(args, 0, full, 0, args.length);
        full[args.length] = "--workspace";
        full[args.length + 1] = workspace.toString();
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new RetroCommand(REFUSES_TO_CONNECT))
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute(full);
        return new CliResult(exit, out.toString(), err.toString());
    }

    private record CliResult(int exit, String out, String err) {
    }
}
