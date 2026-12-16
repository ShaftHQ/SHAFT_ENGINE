package com.shaft.dashboard.internal;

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

class HostEnvAndStreamerTest {

    @Test
    void discoversGuiFinderToolchainsSemverSortedWithoutOverwritingValidEnv(@TempDir Path temp) throws Exception {
        Path home = Files.createDirectories(temp.resolve("home"));
        Path nvm = Files.createDirectories(home.resolve(".nvm/versions/node"));
        Files.createDirectories(nvm.resolve("v9.9.0/bin"));
        Files.createDirectories(nvm.resolve("v18.20.0/bin"));
        Files.createDirectories(nvm.resolve("v22.14.0/bin"));
        Files.createDirectories(home.resolve(".volta/bin"));
        Files.createDirectories(home.resolve(".asdf/shims"));
        Files.createDirectories(home.resolve(".local/share/mise/shims"));
        Files.createDirectories(home.resolve(".rbenv/shims"));
        Files.createDirectories(home.resolve(".npm-global/bin"));
        Files.createDirectories(home.resolve(".local/bin"));

        Path sdk = Files.createDirectories(home.resolve("Library/Android/sdk"));
        Files.createDirectories(sdk.resolve("platform-tools"));
        Files.createDirectories(sdk.resolve("cmdline-tools/9.0/bin"));
        Files.createDirectories(sdk.resolve("cmdline-tools/19.0/bin"));

        Path javaHome = Files.createDirectories(temp.resolve("jdk25"));
        Files.createDirectories(javaHome.resolve("bin"));

        Map<String, String> child = HostEnvSupport.buildChildEnv(
                "macos", Map.of("PATH", "/usr/bin:/bin"), home.toString(), javaHome.toString());
        assertEquals(javaHome.toString(), child.get("JAVA_HOME"));
        assertEquals(sdk.toString(), child.get("ANDROID_HOME"));
        assertEquals(sdk.toString(), child.get("ANDROID_SDK_ROOT"));
        assertEquals("en_US.UTF-8", child.get("LANG"));
        assertEquals("en_US.UTF-8", child.get("LC_ALL"));

        String path = child.get("PATH");
        assertTrue(path.contains("v22.14.0"));
        assertTrue(path.indexOf("v22.14.0") < path.indexOf("v9.9.0"));
        assertTrue(path.contains("cmdline-tools" + java.io.File.separator + "19.0"));
        assertTrue(path.indexOf("19.0") < path.indexOf("9.0"));
        assertTrue(path.contains(".volta"));
        assertTrue(path.contains(".asdf"));
        assertTrue(path.contains("mise"));
        assertTrue(path.contains(".rbenv"));

        Path customJava = Files.createDirectories(temp.resolve("custom-jdk"));
        Files.createDirectories(customJava.resolve("bin"));
        Path customSdk = Files.createDirectories(temp.resolve("custom-sdk"));
        Map<String, String> preserved = HostEnvSupport.buildChildEnv("linux",
                Map.of("JAVA_HOME", customJava.toString(), "ANDROID_HOME", customSdk.toString(), "LANG", "C.UTF-8"),
                home.toString(), javaHome.toString());
        assertFalse(preserved.containsKey("JAVA_HOME"));
        assertFalse(preserved.containsKey("ANDROID_HOME"));
        assertEquals(customSdk.toString(), preserved.get("ANDROID_SDK_ROOT"));
        assertFalse(preserved.containsKey("LANG"));

        assertTrue(HostEnvSupport.compareSemverDesc("v22.14.0", "v9.9.0") < 0);
        assertTrue(HostEnvSupport.compareSemverDesc("19.0", "9.0") < 0);
        assertFalse(SwingControlWindow.shouldShowWindow(Map.of("CI", "1"), false));
        assertFalse(SwingControlWindow.shouldShowWindow(Map.of("CI", "true"), false));
        assertFalse(SwingControlWindow.shouldShowWindow(Map.of(), true));
        assertFalse(SwingControlWindow.shouldShowWindow(Map.of(), false)
                && System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("linux")
                && !"true".equalsIgnoreCase(System.getProperty("headlessExecution")));
        if ("true".equalsIgnoreCase(System.getProperty("headlessExecution")) || java.awt.GraphicsEnvironment.isHeadless()) {
            assertNull(SwingControlWindow.openIfInteractive("http://127.0.0.1:0", temp, () -> { }, () -> { }));
        }
        String prevHeadless = System.getProperty("headlessExecution");
        try {
            System.clearProperty("headlessExecution");
            assertFalse(SwingControlWindow.shouldShowWindow(Map.of("CI", "1"), false));
            assertFalse(SwingControlWindow.shouldShowWindow(Map.of("CI", "true"), false));
            SwingControlWindow.shouldShowWindow(Map.of("DISPLAY", ":0"), false);
            SwingControlWindow.shouldShowWindow(Map.of("WAYLAND_DISPLAY", "wayland-0"), false);
            SwingControlWindow.shouldShowWindow(Map.of(), false);
        } finally {
            if (prevHeadless == null) {
                System.clearProperty("headlessExecution");
            } else {
                System.setProperty("headlessExecution", prevHeadless);
            }
        }

        // Cross-OS PATH, binary resolution, SDK/JDK lookup, and owner-only file writes
        assertFalse(HostEnvSupport.detectArch().isBlank());
        Path winBin = Files.createDirectories(temp.resolve("win-bin"));
        Path winTool = winBin.resolve("adb.cmd");
        Files.writeString(winTool, "@echo ok\r\n", StandardCharsets.UTF_8);
        assertEquals(winTool.toString(),
                HostEnvSupport.resolveExecutable("windows", "adb", Map.of("PATH", winBin.toString()), "", ""));
        assertNull(HostEnvSupport.resolveExecutable("windows", "missing-bin", Map.of("PATH", winBin.toString()), "", ""));

        Path linuxBin = Files.createDirectories(temp.resolve("linux-bin"));
        Path linuxTool = linuxBin.resolve("mycli");
        Files.writeString(linuxTool, "#!/bin/sh\necho ok\n", StandardCharsets.UTF_8);
        assertTrue(linuxTool.toFile().setExecutable(true));
        assertEquals(linuxTool.toString(),
                HostEnvSupport.resolveExecutable("linux", "mycli", Map.of("PATH", linuxBin.toString()), "", ""));

        Path winLocalApp = Files.createDirectories(temp.resolve("localappdata"));
        Path winSdk = Files.createDirectories(winLocalApp.resolve("Android/Sdk"));
        assertEquals(winSdk, HostEnvSupport.resolveAndroidSdk("windows", Map.of("LOCALAPPDATA", winLocalApp.toString()), ""));
        Path linuxHome = Files.createDirectories(temp.resolve("linux-home"));
        Path linuxSdk = Files.createDirectories(linuxHome.resolve("Android/Sdk"));
        assertEquals(linuxSdk, HostEnvSupport.resolveAndroidSdk("linux", Map.of(), linuxHome.toString()));
        assertEquals(customJava, HostEnvSupport.resolveJavaHome("linux", Map.of("JAVA_HOME", customJava.toString()), "", ""));
        Map<String, String> winEnv = HostEnvSupport.buildChildEnv("windows", Map.of(), winLocalApp.toString(), "");
        assertFalse(winEnv.containsKey("LANG"));

        Path ownerOnly = temp.resolve("nested/secret.txt");
        HostEnvSupport.writeOwnerOnly(ownerOnly, "masked-value");
        assertEquals("masked-value", Files.readString(ownerOnly, StandardCharsets.UTF_8));
        assertNotNull(HostEnvSupport.buildEnhancedPath("linux", "/bin:/usr/bin", linuxHome.toString(), linuxSdk));
    }

    @Test
    void streamsTaskLifecycleStopTimeoutAndExecCaptureWorks(@TempDir Path temp) throws Exception {
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(temp);
        streamer.setRedactor(s -> s.replace("MY_TOP_SECRET", "***"));
        List<DashboardProcessStreamer.LogEntry> seen = new CopyOnWriteArrayList<>();
        CountDownLatch endEventLatch = new CountDownLatch(1);
        AtomicReference<String> trackedId = new AtomicReference<>();
        streamer.addListener(entry -> {
            seen.add(entry);
            if ("end".equals(entry.eventType()) && entry.taskId() != null && entry.taskId().equals(trackedId.get())) {
                endEventLatch.countDown();
            }
        });
        streamer.addListener(entry -> {
            throw new IllegalStateException("bad listener must not break stream");
        });

        assertEquals(false, streamer.getLiveRunProgress().get("hasRun"));
        assertTrue(streamer.tryReserveTestRun());
        assertFalse(streamer.tryReserveTestRun());
        streamer.releaseTestRunReservation();
        assertTrue(streamer.tryReserveTestRun());

        DashboardProcessStreamer.TaskInfo task = streamer.startReservedTestTask(
                "Sample Test Run",
                (info, log) -> {
                    trackedId.compareAndSet(null, info.id);
                    log.accept("Token=MY_TOP_SECRET");
                    log.accept("Running com.example.SmokeTest");
                    log.accept("Tests run: 3, Failures: 1, Errors: 0, Skipped: 1 - in com.example.SmokeTest");
                    log.accept("Tests run: 3, Failures: 1, Errors: 0, Skipped: 1");
                    info.batchMode = true;
                    info.batchTotal = 1;
                    info.batchIndex = 1;
                    info.addArchivedFolder("20261215-smoke");
                    return 1;
                },
                null);
        trackedId.compareAndSet(null, task.id);

        assertTrue(endEventLatch.await(10, TimeUnit.SECONDS));
        assertFalse(seen.isEmpty());
        assertTrue(streamer.recentLogs().stream().noneMatch(l -> l.contains("MY_TOP_SECRET")));
        assertEquals("failed", task.status);
        assertEquals(List.of("20261215-smoke"), task.snapshotArchivedFolders());
        assertTrue(task.toMap(true).containsKey("lines"));
        assertFalse(task.toMap(false).containsKey("lines"));
        assertNotNull(streamer.getTask(task.id));
        assertNull(streamer.getTask("nonexistent"));
        assertEquals(true, streamer.getLiveRunProgress().get("hasRun"));

        Path allureDir = Files.createDirectories(temp.resolve("allure-results"));
        Files.writeString(allureDir.resolve("1-result.json"), "{\"status\":\"passed\"}", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("2-result.json"), "{\"status\":\"broken\"}", StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("3-result.json"), "{\"status\":\"skipped\"}", StandardCharsets.UTF_8);
        Map<String, Object> allureProg = streamer.getLiveRunProgress();
        assertEquals(1, allureProg.get("passed"));
        assertEquals(1, allureProg.get("failed"));
        assertEquals(1, allureProg.get("skipped"));

        assertFalse(streamer.stopTask("missing"));
        assertFalse(streamer.stopTask(task.id));
        CountDownLatch slowStarted = new CountDownLatch(1);
        CountDownLatch blockForever = new CountDownLatch(1);
        DashboardProcessStreamer.TaskInfo slow = streamer.startJavaTaskWithInfo("Slow", "setup", (info, log) -> {
            slowStarted.countDown();
            blockForever.await(5, TimeUnit.SECONDS);
            return 0;
        }, () -> {
            throw new IllegalStateException("cleanup error");
        });
        assertTrue(slowStarted.await(5, TimeUnit.SECONDS));
        assertTrue(streamer.stopTask(slow.id));
        streamer.stopAllRunningTasks();
        streamer.removeListener(seen::add);

        assertEquals(-1, DashboardProcessStreamer.execCapture(temp, List.of(), 2).exitCode());
        boolean win = "windows".equals(HostEnvSupport.detectOsFamily());
        Path javaBin = Path.of(System.getProperty("java.home"), "bin", win ? "java.exe" : "java");
        if (Files.isRegularFile(javaBin)) {
            DashboardProcessStreamer.CommandResult javaRes =
                    DashboardProcessStreamer.execCapture(temp, List.of(javaBin.toString(), "-version"), 10);
            assertEquals(0, javaRes.exitCode());
            assertFalse(javaRes.timedOut());
            Path blocker = temp.resolve("WaitUntilKilled.java");
            Files.writeString(blocker,
                    "import java.util.concurrent.CountDownLatch;\n"
                            + "public class WaitUntilKilled { public static void main(String[] a) throws Exception { new CountDownLatch(1).await(); } }\n",
                    StandardCharsets.UTF_8);
            DashboardProcessStreamer.CommandResult timedOut = DashboardProcessStreamer.execCapture(
                    temp, List.of(javaBin.toString(), blocker.toString()), 1);
            assertTrue(timedOut.timedOut());
        }
        assertEquals(-1, DashboardProcessStreamer.execCapture(temp, List.of("no-such-binary-xyz-9999"), 2).exitCode());
        assertTrue(HostEnvSupport.listSubdirsSortedBySemverDesc(temp.resolve("no-such-dir")).isEmpty());
        assertEquals(0, HostEnvSupport.compareSemverDesc("v1.2.3", "v1.2.3"));
        assertTrue(HostEnvSupport.compareSemverDesc("99999999999999999999", "1") < 0);
        Map<String, String> winEnv = HostEnvSupport.buildChildEnv("windows", Map.of(), temp.toString(), "");
        assertFalse(winEnv.isEmpty());
        assertEquals("1", winEnv.get("PYTHONUTF8"));
        Map<String, String> linuxEnv = HostEnvSupport.buildChildEnv("linux", Map.of("PATH", "/custom/bin"), temp.toString(), "");
        assertEquals("1", linuxEnv.get("PYTHONUTF8"));
        assertTrue(linuxEnv.get("PATH").contains("/usr/bin"));

        // #8413: standalone CR progress frames coalesce in-place without inflating recentLogs or task lines
        DashboardProcessStreamer crStreamer = new DashboardProcessStreamer(temp);
        DashboardProcessStreamer.TaskInfo crTask = new DashboardProcessStreamer.TaskInfo("t-cr", "CR Test", "setup");
        var crIn = new java.io.ByteArrayInputStream(
                "Download 10%\rDownload 50%\rDownload 100%\nDone\n".getBytes(StandardCharsets.UTF_8));
        DashboardProcessStreamer.consumeStreamWithCrCoalescing(
                crIn, () -> false, () -> { }, (line, replace) -> crStreamer.emitTaskLine(crTask, line, replace));
        assertEquals(List.of("Download 100%", "Done"), crTask.snapshotLines());
        crStreamer.emitTaskLine(crTask, "Step 1%", true);
        crStreamer.emitTaskLine(crTask, "Step 100%", true);
        assertEquals(List.of("Download 100%", "Step 100%"), crTask.snapshotLines());
    }
}
