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
