package com.shaft.dashboard;

import com.shaft.dashboard.internal.SwingControlWindow;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardFacadeAndMainTest {

    @Test
    void runsMainCliFlagsHelpVersionSelfTestSchedulesAndAllure(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("maven-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String posixScript = "#!/bin/sh\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\nexit 0\n";
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript, StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo off\r\nexit /b 0\r\n", StandardCharsets.UTF_8);

        StringWriter helpOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--help"}, new PrintWriter(helpOut, true), new PrintWriter(new StringWriter(), true), false));
        assertEquals(0, DashboardMain.run(
                new String[]{"-h"}, new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(helpOut.toString().contains("--self-test"));

        StringWriter verOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--version"}, new PrintWriter(verOut, true), new PrintWriter(new StringWriter(), true), false));
        assertEquals(0, DashboardMain.run(
                new String[]{"-V"}, new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(verOut.toString().contains("shaft-dashboard"));

        assertEquals(2, DashboardMain.run(
                new String[]{"--unknown-flag"}, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));
        assertEquals(2, DashboardMain.run(
                new String[]{"--port=99999"}, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));
        assertEquals(2, DashboardMain.run(
                new String[]{"--port"}, new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));
        assertEquals(2, DashboardMain.run(
                new String[]{"--bind", "0.0.0.0", "--repo", repo.toString()},
                new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));
        assertEquals(2, DashboardMain.run(
                new String[]{"--bind=0.0.0.0", "--auth-mode=token", "--auth-config=" + temp.resolve("missing.json"),
                        "--repo", repo.toString()},
                new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));

        StringWriter selfOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--self-test", "--json", "--repo", repo.toString()},
                new PrintWriter(selfOut, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(selfOut.toString().contains("\"passed\" : true"));

        StringWriter emptySchedOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--list-schedules", "--repo", repo.toString()},
                new PrintWriter(emptySchedOut, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(emptySchedOut.toString().contains("No scheduled pipelines"));

        DashboardFacade.upsertSchedule(repo, Map.of(
                "id", "main-smoke",
                "name", "Main Smoke",
                "scheduleType", "nightly",
                "timeOfDay", "02:30",
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));

        StringWriter listOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--list-schedules", "--repo=" + repo},
                new PrintWriter(listOut, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(listOut.toString().contains("main-smoke"));

        StringWriter listJsonOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--list-schedules", "--json", "--repo", repo.toString()},
                new PrintWriter(listJsonOut, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(listJsonOut.toString().contains("main-smoke"));

        StringWriter runOut = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--run-schedule=main-smoke", "--json", "--repo", repo.toString()},
                new PrintWriter(runOut, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(runOut.toString().contains("\"passed\""));
        assertEquals(0, DashboardFacade.executeRunSchedule(
                repo, "main-smoke", false, new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));
        assertEquals(2, DashboardFacade.executeRunSchedule(
                repo, "does-not-exist", false, new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true)));

        assertEquals(2, DashboardMain.run(
                new String[]{"--run-schedule", "does-not-exist", "--repo", repo.toString()},
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true), false));

        // Missing vs populated Allure generation
        assertEquals(1, DashboardMain.run(
                new String[]{"--generate-allure", "--json", "--repo", repo.toString()},
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true), false));
        Path allureDir = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allureDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"ok\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        StringWriter genJson = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--generate-allure", "--json", "--repo", repo.toString()},
                new PrintWriter(genJson, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(genJson.toString().contains("\"reportPath\""));

        StringWriter genText = new StringWriter();
        assertEquals(0, DashboardMain.run(
                new String[]{"--generate-allure", "--repo", repo.toString()},
                new PrintWriter(genText, true), new PrintWriter(new StringWriter(), true), false));
        assertTrue(!genText.toString().isBlank() && genText.toString().contains(".html"));

        // Interactive server startServerAndBlock interrupted cleanly
        java.util.concurrent.CountDownLatch startedLatch = new java.util.concurrent.CountDownLatch(1);
        StringWriter srvOut = new StringWriter();
        java.io.Writer watching = new java.io.Writer() {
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
        java.util.concurrent.atomic.AtomicInteger srvExit = new java.util.concurrent.atomic.AtomicInteger(-1);
        Thread srvThread = new Thread(() -> srvExit.set(DashboardMain.run(
                new String[]{"--port", "0", "--no-open", "--repo", repo.toString()},
                new PrintWriter(watching, true), new PrintWriter(new StringWriter(), true), false)), "dash-main-srv");
        srvThread.setDaemon(true);
        srvThread.start();
        assertTrue(startedLatch.await(10, java.util.concurrent.TimeUnit.SECONDS));
        srvThread.interrupt();
        srvThread.join(5000);
        assertEquals(0, srvExit.get());

        // resolveRepoRoot Gradle nested sub-directory & facade helpers
        Path gradleRepo = Files.createDirectories(temp.resolve("gradle-repo"));
        Files.writeString(gradleRepo.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        Path nested = Files.createDirectories(gradleRepo.resolve("sub/nested"));
        assertEquals(gradleRepo.normalize(), DashboardFacade.resolveRepoRoot(nested.toString()));
        assertTrue(DashboardFacade.resolveRepoRoot(null).isAbsolute());
        assertFalse(DashboardFacade.listSchedules(repo).isEmpty());
        List<String> lines = new ArrayList<>();
        assertEquals(0, DashboardFacade.runScheduleBlocking(repo, "main-smoke", lines::add));
        assertFalse(lines.isEmpty());
        assertEquals(0, DashboardMain.run(
                new String[]{"--self-test", "--repo", repo.toString()},
                new PrintWriter(new StringWriter(), true), new PrintWriter(new StringWriter(), true), false));
        assertEquals(2, DashboardMain.run(
                new String[]{"--help", "--bind"},
                new PrintWriter(new StringWriter()), new PrintWriter(new StringWriter()), false));

        // Unsupported auth mode fails closed before bind, and headlessExecution=true suppresses SwingControlWindow
        StringWriter authErrOut = new StringWriter();
        int badAuthCode = DashboardMain.run(
                new String[]{"--bind=0.0.0.0", "--auth-mode=bogus", "--repo", repo.toString()},
                new PrintWriter(new StringWriter()), new PrintWriter(authErrOut, true), false);
        assertEquals(2, badAuthCode);
        assertTrue(!authErrOut.toString().isBlank());
        String prevHeadless = System.getProperty("headlessExecution");
        System.setProperty("headlessExecution", "true");
        try {
            assertNull(SwingControlWindow.openIfInteractive(
                    "http://127.0.0.1:0", repo, () -> { }, () -> { }));
        } finally {
            if (prevHeadless == null) {
                System.clearProperty("headlessExecution");
            } else {
                System.setProperty("headlessExecution", prevHeadless);
            }
        }
    }
}
