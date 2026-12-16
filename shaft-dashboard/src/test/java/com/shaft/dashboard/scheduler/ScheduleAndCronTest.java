package com.shaft.dashboard.scheduler;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.TestRunner;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ScheduleAndCronTest {

    private static void createFakeWrapper(Path repo, boolean pass) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String st = pass ? "passed" : "failed";
        String sh = "#!/bin/sh\nmkdir -p allure-results\n"
                + "printf '{\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"" + st + "\"}' > allure-results/r1-result.json\n"
                + "echo 'Tests run: 1, Failures: " + (pass ? "0" : "1") + ", Errors: 0, Skipped: 0'\n"
                + "exit " + (pass ? "0" : "1") + "\n";
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, sh, StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo off\r\nexit /b " + (pass ? "0" : "1") + "\r\n",
                StandardCharsets.UTF_8);
    }

    @Test
    void parsesCronExpressionsAndEvaluatesNextRuns() {
        CronExpression expr = CronExpression.parse("30 14 * * MON,WED,7");
        assertTrue(expr.matches(ZonedDateTime.of(2026, 12, 14, 14, 30, 0, 0, ZoneId.of("UTC"))));
        assertTrue(expr.matches(ZonedDateTime.of(2026, 12, 13, 14, 30, 0, 0, ZoneId.of("UTC"))));
        assertFalse(expr.matches(ZonedDateTime.of(2026, 12, 15, 14, 30, 0, 0, ZoneId.of("UTC"))));

        List<ZonedDateTime> upcoming = expr.nextN(
                ZonedDateTime.of(2026, 12, 14, 0, 0, 0, 0, ZoneId.of("UTC")), 2);
        assertEquals(2, upcoming.size());
        assertEquals(14, upcoming.get(0).getDayOfMonth());
        assertEquals(16, upcoming.get(1).getDayOfMonth());
        assertEquals("Every day at 02:00", CronExpression.describe("0 2 * * *"));

        CronExpression stepExpr = CronExpression.parse("5-45/15 10 15 1-12/3 MON-FRI");
        assertFalse(stepExpr.nextN(ZonedDateTime.of(2026, 1, 1, 0, 0, 0, 0, ZoneId.of("UTC")), 3).isEmpty());
        assertTrue(CronExpression.describe("*/15 * * * *").contains("15"));
        assertTrue(CronExpression.describe("0 9 * * MON,WED").contains("09:00"));
        assertFalse(CronExpression.describe("0 9 1 6 *").isBlank());
        assertTrue(CronExpression.describe("0 9 * * 0,1,7").contains("09:00"));
        assertFalse(CronExpression.describe("*/5 9 * * 1").isBlank());

        CronExpression domOnly = CronExpression.parse("0 9 15 6 *");
        assertTrue(domOnly.matches(ZonedDateTime.of(2026, 6, 15, 9, 0, 0, 0, ZoneId.of("UTC"))));
        assertEquals(6, domOnly.nextN(ZonedDateTime.of(2026, 1, 1, 0, 0, 0, 0, ZoneId.of("UTC")), 1).getFirst().getMonthValue());

        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("   "));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse(null));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("invalid cron"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("99 2 * * *"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("*/0 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("*/bad * * * *"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("10-5 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("1,,2 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> CronExpression.parse("abc * * * *"));
    }

    @Test
    void managesSchedulesBlockingExecutionQueueAndValidation(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("sched-repo"));
        createFakeWrapper(repo, true);
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        TestRunner runner = new TestRunner(repo, streamer);
        ScheduleManager mgr = new ScheduleManager(repo, runner, streamer, new ResultInspector(repo));

        Map<String, Object> saved = mgr.upsertSchedule(Map.of(
                "name", "Nightly Web Regression",
                "scheduleType", "weekly",
                "timeOfDay", "03:15",
                "daysOfWeek", List.of("MON", "THU"),
                "autoPruneKeep", 5,
                "runConfig", Map.of("testScope", "all", "targetPlatform", "web", "autoAllure", false)));
        assertTrue(Boolean.TRUE.equals(saved.get("saved")));

        @SuppressWarnings("unchecked")
        Map<String, Object> pipe = (Map<String, Object>) saved.get("pipeline");
        String id = String.valueOf(pipe.get("id"));
        assertEquals("15 3 * * MON,THU", pipe.get("effectiveCron"));

        // Blocking run + digest generation
        assertEquals(0, mgr.runScheduleBlocking(id));
        Map<String, Object> digest = mgr.getRunDigest(id);
        assertEquals(true, digest.get("exists"));
        assertTrue(String.valueOf(digest.get("content")).contains("PASSED"));

        // Export OS schedulers
        Map<String, Object> osExport = mgr.exportOsSchedule(id);
        assertTrue(String.valueOf(osExport.get("unixCrontabLine")).contains("shaft-cli dashboard"));
        assertTrue(String.valueOf(osExport.get("systemdUserUnit")).contains("shaft-dashboard-" + id));
        assertTrue(String.valueOf(osExport.get("macLaunchdPlist")).contains("io.github.shafthq.dashboard." + id));
        assertTrue(String.valueOf(osExport.get("windowsSchtasksCmd")).contains("SHAFT_Nightly_Web_Regression"));

        assertTrue(Boolean.TRUE.equals(mgr.cloneSchedule(id).get("cloned")));
        assertTrue(Boolean.TRUE.equals(mgr.preflightPipeline(id).get("ok")));
        assertTrue(Boolean.TRUE.equals(mgr.setSchedulerPaused(true).get("schedulerPaused")));

        // Queueing & drainNextFromQueue
        assertTrue(streamer.tryReserveTestRun());
        try {
            assertEquals(true, mgr.triggerNow(id).get("queued"));
        } finally {
            streamer.releaseTestRunReservation();
        }
        CountDownLatch drained = new CountDownLatch(1);
        streamer.addListener(e -> {
            if ("end".equals(e.eventType()) && "test-run".equals(e.taskKind())) {
                drained.countDown();
            }
        });
        mgr.drainNextFromQueue();
        assertTrue(drained.await(15, TimeUnit.SECONDS));

        // Interval, cron, toggle, tickNow, export/import, clearHistory, delete
        mgr.upsertSchedule(Map.of("id", "int-1", "name", "Every 2h", "scheduleType", "interval",
                "intervalMinutes", 120, "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        mgr.upsertSchedule(Map.of("id", "long-int", "name", "Long Interval", "scheduleType", "interval",
                "intervalMinutes", 2880));
        assertTrue(String.valueOf(mgr.exportOsSchedule("int-1").get("systemdUserUnit")).contains("OnUnitActiveSec=120m"));
        assertTrue(String.valueOf(mgr.exportOsSchedule("long-int").get("windowsSchtasksCmd")).contains("/SC HOURLY /MO 23"));
        assertEquals(false, ((Map<?, ?>) mgr.toggleSchedule("int-1", false).get("pipeline")).get("enabled"));
        assertTrue(mgr.previewSchedule(Map.of("scheduleType", "interval", "intervalMinutes", 30)).containsKey("nextRuns"));
        assertTrue(mgr.previewSchedule(Map.of("scheduleType", "cron", "cronExpression", "0 3 * * *")).containsKey("nextRuns"));
        mgr.tickNow(ZonedDateTime.of(2026, 12, 16, 1, 30, 0, 0, ZoneId.of("UTC")));
        assertEquals(true, mgr.clearHistory(id).get("cleared"));

        Map<String, Object> bundle = mgr.exportBundle();
        assertTrue(Boolean.TRUE.equals(mgr.importBundle(bundle).get("imported")));
        assertTrue(Boolean.TRUE.equals(mgr.deleteSchedule(id).get("deleted")));

        // Failing schedule execution
        Path failRepo = Files.createDirectories(temp.resolve("fail-sched"));
        createFakeWrapper(failRepo, false);
        DashboardProcessStreamer failStreamer = new DashboardProcessStreamer(failRepo);
        ScheduleManager failMgr = new ScheduleManager(
                failRepo, new TestRunner(failRepo, failStreamer), failStreamer, new ResultInspector(failRepo));
        failMgr.upsertSchedule(Map.of("id", "fail-pipe", "name", "Fail Pipe", "scheduleType", "cron",
                "cronExpression", "0 5 * * *", "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        assertEquals(1, failMgr.runScheduleBlocking("fail-pipe"));
        assertTrue(String.valueOf(failMgr.getRunDigest("fail-pipe").get("content")).contains("FAILED"));

        // Corrupt store quarantine & validation exceptions
        Files.writeString(repo.resolve(".shaft-dashboard/schedules.json"), "{corrupt json", StandardCharsets.UTF_8);
        ScheduleManager reloaded = new ScheduleManager(repo, runner, streamer, new ResultInspector(repo));
        assertTrue(String.valueOf(((Map<?, ?>) reloaded.listSchedules().get("summary")).get("storeWarning"))
                .contains("quarantined"));

        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(null));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", " ")));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "a".repeat(85))));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "bad")));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "weekly", "daysOfWeek", List.of())));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "interval", "intervalMinutes", 1)));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "X", "id", "../evil")));
        assertThrows(IllegalArgumentException.class, () -> reloaded.toggleSchedule("missing", true));
        assertThrows(IllegalArgumentException.class, () -> reloaded.deleteSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.cloneSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.clearHistory("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.preflightPipeline("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.exportOsSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.triggerNow("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.importBundle(null));
        assertThrows(IllegalArgumentException.class, () -> reloaded.previewSchedule(null));
        assertThrows(IllegalArgumentException.class, () -> ScheduleStore.readRunDigest(repo, "../bad"));

        List<Map<String, Object>> fiftyOne = new ArrayList<>();
        for (int i = 0; i < 51; i++) {
            fiftyOne.add(Map.of("name", "P" + i));
        }
        assertThrows(IllegalArgumentException.class, () -> mgr.importBundle(Map.of("pipelines", fiftyOne)));
        assertNull(ScheduleStore.writeRunDigest(repo, "", null, Map.of()));
        assertNotNull(ScheduleStore.writeRunDigest(repo, "!!!", null, Map.of()));
        assertEquals(0, DashboardJson.intVal(DashboardRunValidator.normalizeAutoPruneKeep(null), -1));

        // Additional ScheduleManager coverage: CI export, dequeue by id vs clearAll, upsert update, and error guards
        Map<String, Object> up2 = mgr.upsertSchedule(Map.of(
                "id", "int-1", "name", "Updated 2h", "scheduleType", "interval",
                "intervalMinutes", 60, "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        assertEquals(true, up2.get("saved"));
        assertEquals(true, mgr.exportCiSchedule("int-1", "github", null).get("zeroLiteralSecrets"));
        assertTrue(streamer.tryReserveTestRun());
        try {
            assertEquals(true, mgr.triggerNow("int-1").get("queued"));
            assertEquals(1, mgr.dequeuePending("int-1", false).get("removedCount"));
            assertEquals(true, mgr.triggerNow("int-1").get("queued"));
            assertEquals(1, mgr.dequeuePending(null, true).get("removedCount"));
        } finally {
            streamer.releaseTestRunReservation();
        }
        assertThrows(IllegalArgumentException.class, () -> mgr.upsertSchedule(
                Map.of("name", "BadTime", "scheduleType", "daily", "timeOfDay", "99:99")));
        assertThrows(IllegalArgumentException.class, () -> mgr.upsertSchedule(
                Map.of("name", "BadCron", "scheduleType", "cron", "cronExpression", "bad")));

        // Due cron evaluation via tickNow -> enqueues when active run held -> snapshotQueuedViews
        mgr.upsertSchedule(Map.of(
                "id", "every-min", "name", "Every Min", "scheduleType", "cron",
                "cronExpression", "* * * * *", "enabled", true,
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        assertTrue(streamer.tryReserveTestRun());
        try {
            mgr.tickNow(ZonedDateTime.of(2026, 12, 16, 4, 0, 0, 0, ZoneId.of("UTC")));
            assertFalse(((List<?>) mgr.listSchedules().get("queuedPipelines")).isEmpty());
            // Reload ScheduleManager while queue is persisted on disk to exercise ScheduleStore.loadQueueEntries
            ScheduleManager withQueue = new ScheduleManager(repo, runner, streamer, new ResultInspector(repo));
            assertFalse(((List<?>) withQueue.listSchedules().get("queuedPipelines")).isEmpty());
            mgr.dequeuePending(null, true);
        } finally {
            streamer.releaseTestRunReservation();
        }
        // Unpaused tickNow launches due pipeline + marks lastScheduledEpochMs (and generates Allure report)
        mgr.setSchedulerPaused(false);
        mgr.upsertSchedule(Map.of(
                "id", "every-min-allure", "name", "Every Min Allure", "scheduleType", "cron",
                "cronExpression", "* * * * *", "enabled", true,
                "runConfig", Map.of("testScope", "all", "autoAllure", true)));
        mgr.tickNow(ZonedDateTime.of(2026, 12, 16, 4, 5, 0, 0, ZoneId.of("UTC")));

        // Interval schedule first tick seeds baseline without firing, second tick after interval launches
        mgr.upsertSchedule(Map.of(
                "id", "int-tick", "name", "Interval Tick", "scheduleType", "interval",
                "intervalMinutes", 30, "enabled", true,
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        mgr.upsertSchedule(Map.of(
                "id", "disabled-tick", "name", "Disabled", "scheduleType", "cron",
                "cronExpression", "* * * * *", "enabled", false,
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        ZonedDateTime t0 = ZonedDateTime.of(2026, 12, 16, 5, 0, 0, 0, ZoneId.of("UTC"));
        mgr.tickNow(t0);
        mgr.tickNow(t0.plusMinutes(35));
        assertEquals(0, mgr.enqueuePending("every-min", "manual"));

        // Batch pipeline + autoAllure + autoPruneKeep on isolated repo exercises ScheduleEngine batch allure & prune paths
        Path batchRepo = Files.createDirectories(temp.resolve("batch-repo"));
        createFakeWrapper(batchRepo, true);
        DashboardProcessStreamer batchStreamer = new DashboardProcessStreamer(batchRepo);
        ScheduleManager batchMgr = new ScheduleManager(
                batchRepo, new TestRunner(batchRepo, batchStreamer), batchStreamer, new ResultInspector(batchRepo));
        Files.createDirectories(batchRepo.resolve("target/run-archive/20260101-010101-000-old-web"));
        Files.createDirectories(batchRepo.resolve("target/run-archive/20260102-010101-000-old2-web"));
        batchMgr.upsertSchedule(Map.of(
                "id", "batch-pipe", "name", "Batch Pipe", "scheduleType", "cron",
                "cronExpression", "0 6 * * *",
                "autoPruneKeep", 1,
                "runConfig", Map.of(
                        "batchMode", true,
                        "batchItems", List.of("com.example.SmokeA", "com.example.SmokeB"),
                        "autoAllure", true)));
        assertEquals(0, batchMgr.runScheduleBlocking("batch-pipe"));

        // autoPrepareDevice hook invocation & OsScheduleExporter launchd PATH + SUN weekly default
        java.util.concurrent.atomic.AtomicBoolean prepared = new java.util.concurrent.atomic.AtomicBoolean();
        com.shaft.dashboard.setup.SetupManager prepMgr = new com.shaft.dashboard.setup.SetupManager(
                batchRepo, batchStreamer, new com.shaft.dashboard.probe.SystemProbe(batchRepo));
        prepMgr.register(new com.shaft.dashboard.setup.SetupAction() {
            @Override
            public String actionId() {
                return "auto-prepare";
            }

            @Override
            public int execute(Path r, Map<String, Object> req, java.util.function.Consumer<String> log) {
                prepared.set(true);
                return 0;
            }
        });
        ScheduleManager autoPrepSched = new ScheduleManager(
                batchRepo, new TestRunner(batchRepo, batchStreamer), batchStreamer,
                new ResultInspector(batchRepo), ZoneId.of("UTC"), prepMgr);
        autoPrepSched.upsertSchedule(Map.of(
                "id", "prep-pipe",
                "name", "Auto Prep",
                "scheduleType", "weekly",
                "daysOfWeek", List.of("SUN"),
                "autoPrepareDevice", true,
                "runConfig", Map.of("targetPlatform", "android", "testScope", "all", "autoAllure", false)));
        assertEquals(0, autoPrepSched.runScheduleBlocking("prep-pipe"));
        assertTrue(prepared.get());

        Map<String, Object> osExportPrep = autoPrepSched.exportOsSchedule("prep-pipe");
        assertTrue(String.valueOf(osExportPrep.get("macLaunchdPlist")).contains("<key>PATH</key>"));
        assertTrue(String.valueOf(osExportPrep.get("cronExpression")).contains("0"));
    }
}
