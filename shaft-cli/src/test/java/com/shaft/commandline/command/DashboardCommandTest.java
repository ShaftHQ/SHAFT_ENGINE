package com.shaft.commandline.command;

import com.shaft.commandline.dashboard.DashboardServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardCommandTest {

    @Test
    void helpListsAllRequiredFlags() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(out))
                .execute("--help");
        assertEquals(0, exit);
        String help = out.toString();
        assertTrue(help.contains("--port"));
        assertTrue(help.contains("--no-open"));
        assertTrue(help.contains("--repo"));
        assertTrue(help.contains("--self-test"));
        assertTrue(help.contains("--list-schedules"));
        assertTrue(help.contains("--run-schedule"));
        assertTrue(help.contains("--generate-allure"));
        assertTrue(help.contains("--json"));
    }

    @Test
    void selfTestPassesInTextAndJsonModes(@TempDir Path tempRepo) throws Exception {
        Files.writeString(tempRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        StringWriter textOut = new StringWriter();
        StringWriter textErr = new StringWriter();
        int textExit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(textOut, true))
                .setErr(new PrintWriter(textErr, true))
                .execute("--self-test", "--repo", tempRepo.toString());
        assertEquals(0, textExit, "Self-test stderr: " + textErr);
        assertTrue(textOut.toString().contains("Self-test PASSED"));

        StringWriter jsonOut = new StringWriter();
        int jsonExit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(jsonOut, true))
                .execute("--self-test", "--json", "--repo", tempRepo.toString());
        assertEquals(0, jsonExit);
        assertTrue(jsonOut.toString().contains("\"passed\" : true"));
    }

    @Test
    void listSchedulesWorksWhenEmptyAndWhenPopulated(@TempDir Path tempRepo) throws Exception {
        Files.writeString(tempRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        StringWriter emptyOut = new StringWriter();
        int emptyExit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(emptyOut, true))
                .execute("--list-schedules", "--repo", tempRepo.toString());
        assertEquals(0, emptyExit);
        assertTrue(emptyOut.toString().contains("No scheduled pipelines"));

        DashboardServer.upsertSchedule(tempRepo, Map.of(
                "id", "nightly-smoke",
                "name", "Nightly Smoke",
                "scheduleType", "nightly",
                "timeOfDay", "02:00",
                "runConfig", Map.of("testScope", "all")));

        StringWriter popOut = new StringWriter();
        int popExit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(popOut, true))
                .execute("--list-schedules", "--repo", tempRepo.toString());
        assertEquals(0, popExit);
        assertTrue(popOut.toString().contains("nightly-smoke"));
        assertTrue(popOut.toString().contains("0 2 * * *"));
    }

    @Test
    void runScheduleUnknownIdExitsTwo(@TempDir Path tempRepo) throws Exception {
        Files.writeString(tempRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(err, true))
                .execute("--run-schedule", "does-not-exist", "--repo", tempRepo.toString());
        assertEquals(2, exit);
        assertTrue(err.toString().contains("not found"));
    }

    @Test
    void generateAllureMissingResultsExitsOne(@TempDir Path tempRepo) throws Exception {
        Files.writeString(tempRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        StringWriter out = new StringWriter();
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(out, true))
                .setErr(new PrintWriter(err, true))
                .execute("--generate-allure", "--json", "--repo", tempRepo.toString());
        assertEquals(1, exit);
        assertTrue(out.toString().contains("\"missing\""));
    }

    @Test
    void invalidPortExitsTwo() {
        StringWriter err = new StringWriter();
        int exit = new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(err, true))
                .execute("--port", "99999");
        assertEquals(2, exit);
        assertTrue(err.toString().contains("Invalid --port"));

        Path subDir = Path.of("").toAbsolutePath().resolve("shaft-cli");
        if (Files.isDirectory(subDir)) {
            assertTrue(Files.isRegularFile(DashboardCommand.resolveRepoRoot(subDir.toString()).resolve("pom.xml")));
        }
        assertNotNull(DashboardCommand.resolveRepoRoot(""));
    }

    @Test
    void runScheduleExecutesBlockingPipelineInTextAndJsonModes(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String posixScript = "#!/bin/sh\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\nexit 0\n";
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript, StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"),
                "@echo off\r\necho Tests run: 1, Failures: 0, Errors: 0, Skipped: 0\r\nexit /b 0\r\n",
                StandardCharsets.UTF_8);

        DashboardServer.upsertSchedule(repo, Map.of(
                "id", "cli-smoke",
                "name", "CLI Smoke",
                "scheduleType", "nightly",
                "timeOfDay", "03:00",
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));

        StringWriter jsonOut = new StringWriter();
        int jsonExit = new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(jsonOut, true))
                .execute("--run-schedule", "cli-smoke", "--json", "--repo", repo.toString());
        assertEquals(0, jsonExit);
        assertTrue(jsonOut.toString().contains("\"passed\""));

        StringWriter textRunOut = new StringWriter();
        assertEquals(0, new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(textRunOut, true))
                .execute("--run-schedule", "cli-smoke", "--repo", repo.toString()));

        StringWriter listJsonOut = new StringWriter();
        assertEquals(0, new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(listJsonOut, true))
                .execute("--list-schedules", "--json", "--repo", repo.toString()));
        assertTrue(listJsonOut.toString().contains("cli-smoke"));

        StringWriter allureErr = new StringWriter();
        assertEquals(1, new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(allureErr, true))
                .execute("--generate-allure", "--repo", repo.toString()));
        assertTrue(allureErr.toString().contains("No populated allure-results"));

        assertEquals(2, new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(new StringWriter(), true))
                .execute("--port", "-1"));

        org.junit.jupiter.api.Assertions.assertNull(DashboardServer.generateAllureReport(repo, msg -> {}));
        org.junit.jupiter.api.Assertions.assertNotNull(DashboardServer.listSchedules(repo));
        assertEquals(0, DashboardServer.runScheduleBlocking(repo, "cli-smoke", null));
        assertEquals(0, DashboardServer.runSelfCheck(
                repo, true, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter())));
    }
}
