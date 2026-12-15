package com.shaft.commandline.dashboard;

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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardScheduleAndCronTest {

    @Test
    void parsesCronExpressionsAndEvaluatesNextRuns() {
        DashboardCronExpression expr = DashboardCronExpression.parse("30 14 * * MON,WED,7");
        assertTrue(expr.matches(ZonedDateTime.of(2026, 12, 14, 14, 30, 0, 0, ZoneId.of("UTC")))); // Monday
        assertTrue(expr.matches(ZonedDateTime.of(2026, 12, 13, 14, 30, 0, 0, ZoneId.of("UTC")))); // Sunday=7
        assertFalse(expr.matches(ZonedDateTime.of(2026, 12, 15, 14, 30, 0, 0, ZoneId.of("UTC")))); // Tuesday

        List<ZonedDateTime> upcoming = expr.nextN(
                ZonedDateTime.of(2026, 12, 14, 0, 0, 0, 0, ZoneId.of("UTC")), 2);
        assertEquals(2, upcoming.size());
        assertEquals(14, upcoming.get(0).getDayOfMonth());
        assertEquals(16, upcoming.get(1).getDayOfMonth());
        assertEquals("Every day at 02:00", DashboardCronExpression.describe("0 2 * * *"));

        // Steps, ranges, DOM+DOW combinations, and month rollovers
        DashboardCronExpression stepExpr = DashboardCronExpression.parse("5-45/15 10 15 1-12/3 MON-FRI");
        assertFalse(stepExpr.nextN(ZonedDateTime.of(2026, 1, 1, 0, 0, 0, 0, ZoneId.of("UTC")), 3).isEmpty());
        assertTrue(DashboardCronExpression.describe("*/15 * * * *").contains("15"));
        assertTrue(DashboardCronExpression.describe("0 9 * * MON,WED").contains("09:00"));
        assertFalse(DashboardCronExpression.describe("0 9 1 6 *").isBlank());
        DashboardCronExpression domOnly = DashboardCronExpression.parse("0 9 15 6 *");
        assertTrue(domOnly.matches(ZonedDateTime.of(2026, 6, 15, 9, 0, 0, 0, ZoneId.of("UTC"))));
        assertEquals(6, domOnly.nextN(ZonedDateTime.of(2026, 1, 1, 0, 0, 0, 0, ZoneId.of("UTC")), 1).get(0).getMonthValue());
        assertTrue(DashboardCronExpression.describe("0 9 * * 0,1,7").contains("09:00"));
        assertFalse(DashboardCronExpression.describe("*/5 9 * * 1").isBlank());

        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("   "));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("invalid cron"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("99 2 * * *"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("*/0 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("*/bad * * * *"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("10-5 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("1,,2 * * * *"));
        assertThrows(IllegalArgumentException.class, () -> DashboardCronExpression.parse("abc * * * *"));
    }

    @Test
    void managesSchedulesQueueQuarantineAndOsExports(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        DashboardTestRunner runner = new DashboardTestRunner(repo, streamer);
        DashboardScheduleManager mgr = new DashboardScheduleManager(
                repo, runner, streamer, new DashboardResultInspector(repo));

        Map<String, Object> saved = mgr.upsertSchedule(Map.of(
                "name", "Nightly Web Regression",
                "scheduleType", "weekly",
                "timeOfDay", "03:15",
                "daysOfWeek", List.of("MON", "THU"),
                "autoPruneKeep", 5,
                "runConfig", Map.of("testScope", "all", "targetPlatform", "web")));
        assertTrue(Boolean.TRUE.equals(saved.get("saved")));

        @SuppressWarnings("unchecked")
        Map<String, Object> pipe = (Map<String, Object>) saved.get("pipeline");
        String id = String.valueOf(pipe.get("id"));
        assertEquals("15 3 * * MON,THU", pipe.get("effectiveCron"));

        // Export OS schedulers and confirm zero client references
        Map<String, Object> osExport = mgr.exportOsSchedule(id);
        String crontab = String.valueOf(osExport.get("unixCrontabLine"));
        String systemd = String.valueOf(osExport.get("systemdUserUnit"));
        String launchd = String.valueOf(osExport.get("macLaunchdPlist"));
        String schtasks = String.valueOf(osExport.get("windowsSchtasksCmd"));
        assertTrue(crontab.contains("shaft-cli dashboard"));
        assertTrue(systemd.contains("shaft-dashboard-" + id));
        assertTrue(launchd.contains("io.github.shafthq.dashboard." + id));
        assertTrue(schtasks.contains("SHAFT_Nightly_Web_Regression"));
        assertTrue((crontab + systemd + launchd + schtasks).contains("shaft"));

        // Clone, toggle, preflight, pause, queue, delete
        Map<String, Object> cloned = mgr.cloneSchedule(id);
        assertTrue(Boolean.TRUE.equals(cloned.get("cloned")));
        assertTrue(Boolean.TRUE.equals(mgr.preflightPipeline(id).get("ok")));
        assertTrue(Boolean.TRUE.equals(mgr.setSchedulerPaused(true).get("schedulerPaused")));

        int pos = mgr.enqueuePending(id, "manual");
        assertEquals(1, pos);
        assertEquals(1, mgr.dequeuePending(id, false).get("removedCount"));

        Map<String, Object> bundle = mgr.exportBundle();
        assertTrue(Boolean.TRUE.equals(mgr.importBundle(bundle).get("imported")));
        assertTrue(Boolean.TRUE.equals(mgr.deleteSchedule(id).get("deleted")));

        // Corrupt store quarantine check
        Path storeFile = repo.resolve(".shaft-dashboard/schedules.json");
        Files.writeString(storeFile, "{corrupt json", StandardCharsets.UTF_8);
        DashboardScheduleManager reloaded = new DashboardScheduleManager(
                repo, runner, streamer, new DashboardResultInspector(repo));
        @SuppressWarnings("unchecked")
        Map<String, Object> sum = (Map<String, Object>) reloaded.listSchedules().get("summary");
        assertNotNull(sum.get("storeWarning"));
        assertTrue(String.valueOf(sum.get("storeWarning")).contains("quarantined"));

        mgr.upsertSchedule(Map.of("id", "int-1", "name", "Every 2h", "scheduleType", "interval", "intervalMinutes", 120));
        mgr.upsertSchedule(Map.of("id", "wk-1", "name", "Weekly", "scheduleType", "weekly",
                "daysOfWeek", List.of("MON", "WED"), "timeOfDay", "01:30"));
        assertTrue(String.valueOf(mgr.exportOsSchedule("int-1").get("systemdUserUnit")).contains("OnUnitActiveSec=120m"));
        assertFalse(DashboardCronExpression.describe("0 */2 * * *").isBlank());
        @SuppressWarnings("unchecked")
        Map<String, Object> toggledPipe = (Map<String, Object>) mgr.toggleSchedule("int-1", false).get("pipeline");
        assertEquals(false, toggledPipe.get("enabled"));
        mgr.enqueuePending("int-1", "manual");
        assertTrue(DashboardJson.intVal(mgr.dequeuePending(null, true).get("removedCount"), 0) >= 1);
        mgr.tickNow(ZonedDateTime.of(2026, 12, 16, 1, 30, 0, 0, ZoneId.of("UTC")));
        mgr.enqueuePending("int-1", "cli");
        assertFalse(Boolean.TRUE.equals(mgr.getRunDigest("int-1").get("exists")));
        assertThrows(IllegalArgumentException.class, () -> DashboardScheduleStore.readRunDigest(repo, "../bad"));

        // Validation and missing-ID branches in DashboardScheduleManager
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(null));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", " ")));
        assertThrows(IllegalArgumentException.class, () -> reloaded.upsertSchedule(Map.of("name", "a".repeat(85))));
        assertThrows(IllegalArgumentException.class,
                () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "bad")));
        assertThrows(IllegalArgumentException.class,
                () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "weekly", "daysOfWeek", List.of())));
        assertThrows(IllegalArgumentException.class,
                () -> reloaded.upsertSchedule(Map.of("name", "X", "scheduleType", "interval", "intervalMinutes", 1)));
        assertThrows(IllegalArgumentException.class,
                () -> reloaded.upsertSchedule(Map.of("name", "X", "id", "../evil")));
        assertThrows(IllegalArgumentException.class, () -> reloaded.toggleSchedule("missing", true));
        assertThrows(IllegalArgumentException.class, () -> reloaded.deleteSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.cloneSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.clearHistory("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.preflightPipeline("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.exportOsSchedule("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.triggerNow("missing"));
        assertThrows(IllegalArgumentException.class, () -> reloaded.importBundle(null));
        assertFalse(Boolean.TRUE.equals(reloaded.setSchedulerPaused(false).get("schedulerPaused")));

        // Export all 7 weekdays, >1439 interval, batchMode, store edge cases, & import limits
        mgr.upsertSchedule(Map.of(
                "id", "all-days",
                "name", "A".repeat(80),
                "scheduleType", "weekly",
                "daysOfWeek", List.of("MON", "TUE", "WED", "THU", "FRI", "SAT", "SUN"),
                "timeOfDay", "04:00",
                "runConfig", Map.of("batchMode", true, "batchItems", List.of("com.example.Smoke"))));
        mgr.upsertSchedule(Map.of(
                "id", "all-days",
                "name", "A".repeat(80),
                "scheduleType", "weekly",
                "daysOfWeek", List.of("MON", "TUE", "WED", "THU", "FRI", "SAT", "SUN"),
                "timeOfDay", "04:15",
                "runConfig", Map.of("batchMode", true, "batchItems", List.of("com.example.Smoke"))));
        assertNotNull(mgr.exportOsSchedule("all-days").get("windowsSchtasksCmd"));
        assertNotNull(mgr.cloneSchedule("all-days").get("cloned"));

        mgr.upsertSchedule(Map.of(
                "id", "long-int",
                "name", "Long Interval",
                "scheduleType", "interval",
                "intervalMinutes", 2880));
        assertTrue(String.valueOf(mgr.exportOsSchedule("long-int").get("windowsSchtasksCmd")).contains("/SC HOURLY /MO 23"));

        mgr.start();
        mgr.start();
        mgr.stop();
        mgr.stop();

        assertThrows(IllegalArgumentException.class, () -> mgr.upsertSchedule(Map.of(
                "name", "Bad Scope",
                "scheduleType", "nightly",
                "runConfig", Map.of("testScope", "suite", "scopeId", "missing.xml"))));
        assertThrows(IllegalArgumentException.class, () -> mgr.previewSchedule(null));
        List<Map<String, Object>> fiftyOne = new ArrayList<>();
        for (int i = 0; i < 51; i++) {
            fiftyOne.add(Map.of("name", "P" + i));
        }
        assertThrows(IllegalArgumentException.class, () -> mgr.importBundle(Map.of("pipelines", fiftyOne)));
        assertThrows(IllegalArgumentException.class, () -> mgr.importBundle(Map.of("pipelines", List.of("not-a-map"))));

        // Store edge cases: blank ID, special chars ID, malformed array/queue types
        assertEquals(null, DashboardScheduleStore.writeRunDigest(repo, "", null, Map.of()));
        assertNotNull(DashboardScheduleStore.writeRunDigest(repo, "!!!", null, Map.of()));
        Path edgeStore = Files.createTempFile("edge-sched-", ".json");
        Files.writeString(edgeStore, "{\"pipelines\":\"bad\",\"pendingQueue\":\"bad\"}", StandardCharsets.UTF_8);
        assertTrue(DashboardScheduleStore.load(edgeStore, DashboardRunValidator.SAFE_TOKEN).pipelines().isEmpty());
        Files.writeString(edgeStore,
                "{\"pipelines\":[\"bad\",{\"id\":\"../bad\"}],\"pendingQueue\":[\"bad\",{\"pipelineId\":\"missing\",\"trigger\":\"\"}]}",
                StandardCharsets.UTF_8);
        assertTrue(DashboardScheduleStore.load(edgeStore, DashboardRunValidator.SAFE_TOKEN).pipelines().isEmpty());
        Files.deleteIfExists(edgeStore);
    }
}
