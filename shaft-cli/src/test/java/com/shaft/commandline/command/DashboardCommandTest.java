package com.shaft.commandline.command;

import com.shaft.dashboard.DashboardFacade;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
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
        assertTrue(help.contains("--bind"));
        assertTrue(help.contains("--auth-mode"));
        assertTrue(help.contains("--auth-config"));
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

        DashboardFacade.upsertSchedule(tempRepo, Map.of(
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
    void runScheduleExecutesBlockingPipelineInTextAndJsonModes(@TempDir Path repo, @TempDir Path scratch) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String posixScript = "#!/bin/sh\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\nexit 0\n";
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript, StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"),
                "@echo off\r\necho Tests run: 1, Failures: 0, Errors: 0, Skipped: 0\r\nexit /b 0\r\n",
                StandardCharsets.UTF_8);

        DashboardFacade.upsertSchedule(repo, Map.of(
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
        assertEquals(2, new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(new StringWriter(), true))
                .execute("--bind", "0.0.0.0", "--repo", repo.toString()));

        StringWriter missingRepoOut = new StringWriter();
        assertEquals(0, new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(missingRepoOut, true))
                .execute("--repo", repo.resolve("does-not-exist").toString(), "--list-schedules"));
        assertFalse(missingRepoOut.toString().isBlank());
        assertTrue(missingRepoOut.toString().contains("cli-smoke"));

        StringWriter runMissingJson = new StringWriter();
        assertEquals(2, new CommandLine(new DashboardCommand())
                .setErr(new PrintWriter(runMissingJson, true))
                .execute("--run-schedule", "missing-id", "--json", "--repo", repo.toString()));
        assertTrue(runMissingJson.toString().contains("not found"));

        assertNull(DashboardFacade.generateAllureReport(repo, msg -> {}));
        assertNotNull(DashboardFacade.listSchedules(repo));
        assertEquals(0, DashboardFacade.runScheduleBlocking(repo, "cli-smoke", null));
        assertEquals(0, DashboardFacade.runSelfCheck(
                repo, true, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter())));

        // Interactive runServerLoop interrupted cleanly via CountDownLatch + resolveRepoRoot Gradle branches
        CountDownLatch startedLatch = new CountDownLatch(1);
        StringWriter srvOut = new StringWriter();
        Writer intercepting = new Writer() {
            @Override
            public void write(char[] cbuf, int off, int len) {
                srvOut.write(cbuf, off, len);
                if (srvOut.toString().contains("SHAFT Execution Dashboard running at")) {
                    startedLatch.countDown();
                }
            }
            @Override
            public void flush() { }
            @Override
            public void close() { }
        };
        AtomicInteger srvExit = new AtomicInteger(-1);
        Thread srvThread = new Thread(() -> srvExit.set(new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(intercepting, true))
                .execute("--port", "0", "--no-open", "--repo", repo.toString())), "dash-cmd-test");
        srvThread.setDaemon(true);
        srvThread.start();
        assertTrue(startedLatch.await(10, TimeUnit.SECONDS));
        srvThread.interrupt();
        srvThread.join(5000);
        assertEquals(0, srvExit.get());

        Path groovyGradle = Files.createDirectories(scratch.resolve("gradle-groovy"));
        Files.writeString(groovyGradle.resolve("build.gradle"), "plugins { id 'java' }", StandardCharsets.UTF_8);
        Path subUnderGradle = Files.createDirectories(groovyGradle.resolve("sub/nested"));
        assertEquals(groovyGradle.normalize(), DashboardCommand.resolveRepoRoot(subUnderGradle.toString()));

        Path ktsGradle = Files.createDirectories(scratch.resolve("gradle-kts"));
        Files.writeString(ktsGradle.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        assertEquals(ktsGradle.normalize(), DashboardCommand.resolveRepoRoot(ktsGradle.toString()));

        // Generate Allure report in text + --json modes when results are populated
        Path popAllure = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(popAllure.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"ok\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        StringWriter genText = new StringWriter();
        assertEquals(0, new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(genText, true))
                .execute("--generate-allure", "--repo", repo.toString()));
        assertFalse(genText.toString().isBlank());
        StringWriter genJson = new StringWriter();
        assertEquals(0, new CommandLine(new DashboardCommand())
                .setOut(new PrintWriter(genJson, true))
                .execute("--generate-allure", "--json", "--repo", repo.toString()));
        assertTrue(genJson.toString().contains("\"reportPath\""));
    }
}
