package com.shaft.commandline.dashboard;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardProcessStreamerTest {

    @Test
    void streamsTaskLifecycleProgressAndExecCaptureCrossPlatform(@TempDir Path temp) throws Exception {
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(temp);
        List<DashboardProcessStreamer.LogEntry> seen = new CopyOnWriteArrayList<>();
        CountDownLatch endEventLatch = new CountDownLatch(1);
        AtomicReference<String> trackedId = new AtomicReference<>();
        streamer.addListener(entry -> {
            seen.add(entry);
            if ("end".equals(entry.eventType()) && entry.taskId() != null && entry.taskId().equals(trackedId.get())) {
                endEventLatch.countDown();
            }
        });
        streamer.addListener(entry -> { throw new IllegalStateException("bad listener must not break stream"); });

        assertEquals(false, streamer.getLiveRunProgress().get("hasRun"));
        assertTrue(streamer.tryReserveTestRun());
        assertFalse(streamer.tryReserveTestRun());
        streamer.releaseTestRunReservation();
        assertTrue(streamer.tryReserveTestRun());

        DashboardProcessStreamer.TaskInfo task = streamer.startReservedTestTask(
                "Sample Test Run",
                (info, log) -> {
                    trackedId.compareAndSet(null, info.id);
                    log.accept("Running com.example.SmokeTest");
                    log.accept("Tests run: 3, Failures: 1, Errors: 0, Skipped: 1 - in com.example.SmokeTest");
                    log.accept("Tests run: 3, Failures: 1, Errors: 0, Skipped: 1");
                    info.batchMode = true;
                    info.batchTotal = 1;
                    info.batchIndex = 1;
                    info.batchCurrentScope = "SmokeTest";
                    info.addArchivedFolder("20261215-smoke");
                    return 1;
                },
                null);
        trackedId.compareAndSet(null, task.id);

        assertTrue(endEventLatch.await(10, TimeUnit.SECONDS));
        assertFalse(seen.isEmpty());
        assertEquals("failed", task.status);
        assertEquals(List.of("20261215-smoke"), task.snapshotArchivedFolders());
        assertTrue(task.toMap(true).containsKey("lines"));
        assertFalse(task.toMap(false).containsKey("lines"));
        assertNotNull(streamer.getTask(task.id));
        assertNull(streamer.getTask("nonexistent"));
        assertFalse(streamer.listTasks().isEmpty());
        assertFalse(streamer.recentLogs().isEmpty());
        assertTrue(streamer.recentEntriesAfter(0L).size() >= 3);

        // Live progress falls back to Surefire stats when allure-results absent, and prefers recent allure when present
        Map<String, Object> progress = streamer.getLiveRunProgress();
        assertEquals(true, progress.get("hasRun"));
        assertEquals(3, progress.get("testsSeen"));
        assertEquals(true, progress.get("batchMode"));

        Path allureDir = Files.createDirectories(temp.resolve("allure-results"));
        Files.writeString(allureDir.resolve("1-result.json"), "{\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("2-result.json"), "{\"status\":\"broken\"}", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("3-result.json"), "{\"status\":\"skipped\"}", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("bad-result.json"), "{not-json", StandardCharsets.UTF_8);
        Map<String, Object> allureProgress = streamer.getLiveRunProgress();
        assertEquals(1, allureProgress.get("passed"));
        assertEquals(1, allureProgress.get("failed"));
        assertEquals(1, allureProgress.get("skipped"));

        // stopTask & stopAllRunningTasks edge cases
        assertFalse(streamer.stopTask("missing"));
        assertFalse(streamer.stopTask(task.id));

        CountDownLatch slowStarted = new CountDownLatch(1);
        CountDownLatch blockForever = new CountDownLatch(1);
        DashboardProcessStreamer.TaskInfo slow = streamer.startJavaTaskWithInfo("Slow", "setup", (info, log) -> {
            slowStarted.countDown();
            blockForever.await(5, TimeUnit.SECONDS);
            return 0;
        }, () -> { throw new IllegalStateException("cleanup error"); });
        assertTrue(slowStarted.await(5, TimeUnit.SECONDS));
        assertTrue(streamer.stopTask(slow.id));
        streamer.stopAllRunningTasks();
        streamer.removeListener(seen::add);

        // execCapture coverage: empty command, valid cross-platform `java -version`, missing binary
        assertEquals(-1, DashboardProcessStreamer.execCapture(temp, List.of(), 2).exitCode());
        boolean win = "windows".equals(DashboardSystemProbe.detectOsFamily());
        Path javaBin = Path.of(System.getProperty("java.home"), "bin", win ? "java.exe" : "java");
        if (Files.isRegularFile(javaBin)) {
            DashboardProcessStreamer.CommandResult javaRes =
                    DashboardProcessStreamer.execCapture(temp, List.of(javaBin.toString(), "-version"), 10);
            assertEquals(0, javaRes.exitCode());
            assertFalse(javaRes.timedOut());
        }
        assertEquals(-1, DashboardProcessStreamer.execCapture(temp, List.of("no-such-binary-xyz-9999"), 2).exitCode());

        // Cross-OS timeout & destroyProcessTree coverage via CountDownLatch child process
        if (Files.isRegularFile(javaBin)) {
            Path blocker = temp.resolve("WaitUntilKilled.java");
            Files.writeString(blocker,
                    "import java.util.concurrent.CountDownLatch;\n"
                            + "public class WaitUntilKilled { public static void main(String[] a) throws Exception { new CountDownLatch(1).await(); } }\n",
                    StandardCharsets.UTF_8);
            DashboardProcessStreamer.CommandResult timedOut = DashboardProcessStreamer.execCapture(
                    temp, List.of(javaBin.toString(), blocker.toString()), 1);
            assertTrue(timedOut.timedOut());
            assertEquals(-1, timedOut.exitCode());
        }
    }
}
