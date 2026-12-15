package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardTestRunnerAndEngineTest {

    static void createFakeMavenWrapper(Path repo, boolean passTests) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String status = passTests ? "passed" : "failed";
        String posixScript = String.join("\n",
                "#!/bin/sh",
                "mkdir -p allure-results",
                "printf '{\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"" + status + "\"}' > allure-results/r1-result.json",
                "echo 'Tests run: 1, Failures: " + (passTests ? "0" : "1") + ", Errors: 0, Skipped: 0'",
                "exit " + (passTests ? "0" : "1"));
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript + "\n", StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);

        String winScript = String.join("\r\n",
                "@echo off",
                "if not exist allure-results mkdir allure-results",
                "echo {\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"" + status + "\"} > allure-results\\r1-result.json",
                "echo Tests run: 1, Failures: " + (passTests ? "0" : "1") + ", Errors: 0, Skipped: 0",
                "exit /b " + (passTests ? "0" : "1"));
        Files.writeString(repo.resolve("mvnw.cmd"), winScript + "\r\n", StandardCharsets.UTF_8);
    }

    @Test
    void runsSingleBatchAndRerunFailedAgainstFakeWrapper(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("maven-repo"));
        createFakeMavenWrapper(repo, true);
        Path suites = Files.createDirectories(repo.resolve("src/test/resources/suites"));
        Files.writeString(suites.resolve("smoke.xml"), "<suite name=\"Smoke\"/>", StandardCharsets.UTF_8);

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        DashboardTestRunner runner = new DashboardTestRunner(repo, streamer);
        assertNotNull(runner.getRunArchiver());

        // Validation error branches
        assertThrows(IllegalArgumentException.class, () -> runner.previewBatch(Map.of()));
        assertThrows(IllegalArgumentException.class, () -> runner.startRun(Map.of(
                "testScope", "suite", "scopeId", "missing.xml")));
        assertThrows(IllegalArgumentException.class, () -> runner.reRunFailed(Map.of()));

        // Batch preview & start
        Map<String, Object> batchPlan = runner.previewBatch(Map.of(
                "batchItems", List.of("src/test/resources/suites/smoke.xml", "com.example.SmokeTest"),
                "targetPlatform", "api",
                "profile", "bad profile!"));
        assertEquals(true, batchPlan.get("suiteValid"));

        CountDownLatch batchDone = latchForTaskEnd(streamer);
        Map<String, Object> batchStarted = runner.startBatchRun(Map.of(
                "batchItems", List.of("src/test/resources/suites/smoke.xml"),
                "targetPlatform", "web"));
        assertEquals(true, batchStarted.get("accepted"));
        assertTrue(batchDone.await(15, TimeUnit.SECONDS));
        DashboardProcessStreamer.TaskInfo batchTask = streamer.getTask(String.valueOf(batchStarted.get("taskId")));
        assertNotNull(batchTask);
        assertEquals("succeeded", batchTask.status);
        assertEquals(1, batchTask.batchSucceeded.get());

        // Single run
        CountDownLatch singleDone = latchForTaskEnd(streamer);
        Map<String, Object> singleStarted = runner.startRun(Map.of(
                "testScope", "suite",
                "scopeId", "src/test/resources/suites/smoke.xml",
                "autoAllure", false));
        assertTrue(singleDone.await(15, TimeUnit.SECONDS));
        DashboardProcessStreamer.TaskInfo singleTask = streamer.getTask(String.valueOf(singleStarted.get("taskId")));
        assertNotNull(singleTask);
        assertEquals("succeeded", singleTask.status);

        // Re-run failed when testng-failed.xml exists
        Path surefire = Files.createDirectories(repo.resolve("target/surefire-reports"));
        Files.writeString(surefire.resolve("testng-failed.xml"),
                "<suite name=\"Failed\"><test name=\"T\"><classes><class name=\"com.example.FailTest\"/></classes></test></suite>",
                StandardCharsets.UTF_8);
        CountDownLatch rerunDone = latchForTaskEnd(streamer);
        Map<String, Object> rerunStarted = runner.reRunFailed(Map.of("autoAllure", false));
        assertTrue(rerunDone.await(15, TimeUnit.SECONDS));
        assertNotNull(streamer.getTask(String.valueOf(rerunStarted.get("taskId"))));
    }

    @Test
    void exercisesScheduleManagerBlockingExecutionAndEngineLifecycle(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("sched-repo"));
        createFakeMavenWrapper(repo, true);

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        DashboardTestRunner runner = new DashboardTestRunner(repo, streamer);
        DashboardResultInspector inspector = new DashboardResultInspector(repo);
        DashboardScheduleManager mgr = new DashboardScheduleManager(repo, runner, streamer, inspector);

        mgr.upsertSchedule(Map.of(
                "id", "smoke-pipe",
                "name", "Smoke Pipe",
                "scheduleType", "cron",
                "cronExpression", "*/30 * * * *",
                "autoPruneKeep", 2,
                "runConfig", Map.of("testScope", "all", "targetPlatform", "api", "autoAllure", false)));

        assertEquals(0, mgr.runScheduleBlocking("smoke-pipe"));
        Map<String, Object> digest = mgr.getRunDigest("smoke-pipe");
        assertEquals(true, digest.get("exists"));
        assertTrue(String.valueOf(digest.get("content")).contains("PASSED"));

        // Interval preview, busy-queueing + drainNextFromQueue, and batch archive prune
        assertTrue(mgr.previewSchedule(Map.of("scheduleType", "interval", "intervalMinutes", 30))
                .containsKey("nextRuns"));
        assertTrue(streamer.tryReserveTestRun());
        try {
            Map<String, Object> queued = mgr.triggerNow("smoke-pipe");
            assertEquals(true, queued.get("queued"));
        } finally {
            streamer.releaseTestRunReservation();
        }
        CountDownLatch drainedDone = latchForTaskEnd(streamer);
        mgr.drainNextFromQueue();
        assertTrue(drainedDone.await(15, TimeUnit.SECONDS));

        // Second run triggers archive + autoPruneKeep + batch completion stages
        Path archiveDir = Files.createDirectories(repo.resolve("target/run-archive/20261201-000000-000-all-api"));
        Files.createDirectories(archiveDir.resolve("allure-results"));
        Path suites = Files.createDirectories(repo.resolve("src/test/resources/suites"));
        Files.writeString(suites.resolve("smoke.xml"), "<suite name=\"Smoke\"/>", StandardCharsets.UTF_8);
        mgr.upsertSchedule(Map.of(
                "id", "batch-pipe",
                "name", "Batch Pipe",
                "scheduleType", "interval",
                "intervalMinutes", 60,
                "autoPruneKeep", 1,
                "runConfig", Map.of(
                        "batchMode", true,
                        "batchItems", List.of("src/test/resources/suites/smoke.xml"),
                        "targetPlatform", "web",
                        "autoAllure", true)));
        assertEquals(0, mgr.runScheduleBlocking("batch-pipe"));

        Map<String, Object> cleared = mgr.clearHistory("smoke-pipe");
        assertEquals(true, cleared.get("cleared"));
        assertTrue(mgr.previewSchedule(Map.of("scheduleType", "cron", "cronExpression", "0 3 * * *"))
                .containsKey("nextRuns"));
        CountDownLatch triggeredDone = latchForTaskEnd(streamer);
        assertEquals(true, mgr.triggerNow("smoke-pipe").get("triggered"));
        assertTrue(triggeredDone.await(15, TimeUnit.SECONDS));
        mgr.start();
        mgr.stop();
        assertFalse(mgr.deleteSchedule("smoke-pipe").isEmpty());

        // Failing wrapper run exercises failure path and negative exit code
        Path failRepo = Files.createDirectories(temp.resolve("fail-repo"));
        createFakeMavenWrapper(failRepo, false);
        DashboardProcessStreamer failStreamer = new DashboardProcessStreamer(failRepo);
        DashboardTestRunner failRunner = new DashboardTestRunner(failRepo, failStreamer);
        DashboardScheduleManager failMgr = new DashboardScheduleManager(
                failRepo, failRunner, failStreamer, new DashboardResultInspector(failRepo));
        failMgr.upsertSchedule(Map.of(
                "id", "fail-pipe",
                "name", "Fail Pipe",
                "scheduleType", "cron",
                "cronExpression", "0 5 * * *",
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        assertEquals(1, failMgr.runScheduleBlocking("fail-pipe"));
        assertTrue(String.valueOf(failMgr.getRunDigest("fail-pipe").get("content")).contains("FAILED"));
        assertTrue(failStreamer.tryReserveTestRun());
        try {
            assertThrows(IllegalStateException.class,
                    () -> failRunner.startRun(Map.of("testScope", "all")));
            assertThrows(IllegalStateException.class,
                    () -> failRunner.startBatchRun(Map.of("batchItems", List.of("com.example.FailA"))));
        } finally {
            failStreamer.releaseTestRunReservation();
        }
        assertThrows(IllegalArgumentException.class,
                () -> failRunner.startBatchRun(Map.of("batchItems", List.of("missing.xml"))));

        CountDownLatch failBatchDone = latchForTaskEnd(failStreamer);
        Map<String, Object> failBatch = failRunner.startBatchRun(Map.of(
                "batchItems", List.of("com.example.FailA", "com.example.FailB"),
                "stopOnFailure", true,
                "autoAllure", false));
        assertTrue(failBatchDone.await(15, TimeUnit.SECONDS));
        DashboardProcessStreamer.TaskInfo failBatchTask =
                failStreamer.getTask(String.valueOf(failBatch.get("taskId")));
        assertNotNull(failBatchTask);
        assertEquals("failed", failBatchTask.status);
        assertTrue(failBatchTask.batchFailed.get() >= 1);

        Path noBuildRepo = Files.createDirectories(temp.resolve("no-build"));
        DashboardTestRunner noBuildRunner = new DashboardTestRunner(noBuildRepo, failStreamer);
        assertEquals("none", noBuildRunner.preview(Map.of("testScope", "all")).get("buildTool"));
        assertFalse(Boolean.TRUE.equals(
                failRunner.preview(Map.of("testScope", "suite", "scopeId", "../escape.xml")).get("suiteValid")));

        Path gradlePlain = Files.createDirectories(temp.resolve("gradle-plain"));
        Files.writeString(gradlePlain.resolve("build.gradle"), "plugins { java }", StandardCharsets.UTF_8);
        DashboardTestRunner gradleRunner = new DashboardTestRunner(gradlePlain, failStreamer);
        assertFalse(Boolean.TRUE.equals(gradleRunner.preview(Map.of("testScope", "failed")).get("suiteValid")));
        assertTrue(Boolean.TRUE.equals(gradleRunner.preview(
                Map.of("testScope", "class", "customClass", "com.example.OnlyClass")).get("suiteValid")));
    }

    private static CountDownLatch latchForTaskEnd(DashboardProcessStreamer streamer) {
        CountDownLatch latch = new CountDownLatch(1);
        streamer.addListener(entry -> {
            if ("end".equals(entry.eventType()) && "test-run".equals(entry.taskKind())) {
                latch.countDown();
            }
        });
        return latch;
    }
}
