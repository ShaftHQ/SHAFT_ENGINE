package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.probe.SystemProbe;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SetupManagerAndAvdResolverTest {

    @Test
    void resolvesCompatibleAvdsWithApiCapAndSelfHealsTargetAndroidZero(@TempDir Path avdHome) throws Exception {
        // Unusable API 37 AVD skipped
        Files.writeString(avdHome.resolve("Pixel_API_37.ini"), "path=" + avdHome.resolve("Pixel_API_37.avd") + "\ntarget=android-37\n", StandardCharsets.UTF_8);
        Path avd37 = Files.createDirectories(avdHome.resolve("Pixel_API_37.avd"));
        Files.writeString(avd37.resolve("config.ini"), "image.sysdir.1=system-images/android-37/google_apis/arm64-v8a/\n", StandardCharsets.UTF_8);

        // Broken target=android-0 AVD self-healed to API 36 (4KB image preferred over ps16k)
        Path avd36 = Files.createDirectories(avdHome.resolve("Pixel_API_36.avd"));
        Files.writeString(avdHome.resolve("Pixel_API_36.ini"), "path=" + avd36 + "\ntarget=android-0\n", StandardCharsets.UTF_8);
        Files.writeString(avd36.resolve("config.ini"), "image.sysdir.1=system-images/android-36/google_apis_playstore/arm64-v8a/\n", StandardCharsets.UTF_8);

        // 16KB page-size AVD ranked below 4KB
        Path avd16k = Files.createDirectories(avdHome.resolve("Pixel_API_35_16K.avd"));
        Files.writeString(avdHome.resolve("Pixel_API_35_16K.ini"), "path=" + avd16k + "\ntarget=android-35\n", StandardCharsets.UTF_8);
        Files.writeString(avd16k.resolve("config.ini"), "image.sysdir.1=system-images/android-35/google_apis_ps16k/arm64-v8a/\n", StandardCharsets.UTF_8);

        AndroidAvdResolver.AvdCandidate best = AndroidAvdResolver.selectBestCompatibleAvd(avdHome, null);
        assertNotNull(best);
        assertEquals("Pixel_API_36", best.name());
        assertEquals(36, best.apiLevel());
        assertTrue(best.fourKbImage());
        assertTrue(best.healedTarget());
        assertTrue(Files.readString(avdHome.resolve("Pixel_API_36.ini"), StandardCharsets.UTF_8).contains("target=android-36"));

        List<AndroidAvdResolver.AvdCandidate> compatible = AndroidAvdResolver.listCompatibleAvds(avdHome);
        assertEquals(2, compatible.size());

        AndroidAvdResolver.AvdCandidate requested = AndroidAvdResolver.selectBestCompatibleAvd(avdHome, "Pixel_API_35_16K");
        assertNotNull(requested);
        assertEquals("Pixel_API_35_16K", requested.name());
        assertFalse(requested.fourKbImage());

        assertNull(AndroidAvdResolver.selectBestCompatibleAvd(avdHome.resolve("missing"), null));
        assertEquals(avdHome.resolve(".android/avd"), AndroidAvdResolver.resolveAvdHome(Map.of(), avdHome.toString()));
        assertEquals(avdHome, AndroidAvdResolver.resolveAvdHome(Map.of("ANDROID_AVD_HOME", avdHome.toString()), "/tmp"));
    }

    @Test
    void guidesSetupAndValidatesAllowlistedSetupActions(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        SystemProbe probe = new SystemProbe(repo);
        SetupManager mgr = new SetupManager(repo, streamer, probe);

        Map<String, Object> guide = mgr.getSetupGuide();
        assertNotNull(guide.get("osFamily"));
        assertTrue(((List<?>) guide.get("availableActions")).containsAll(
                List.of("auto-prepare", "start-appium", "stop-appium", "boot-emulator", "kill-emulator",
                        "boot-simulator", "shutdown-simulator", "install-playwright")));

        assertThrows(IllegalArgumentException.class, () -> mgr.executeAction(null));
        assertThrows(IllegalArgumentException.class, () -> mgr.executeAction(Map.of("action", "rm-rf-root")));
        assertThrows(IllegalArgumentException.class, () -> mgr.executeAction(Map.of(
                "action", "boot-emulator", "avdName", "bad;avd")));

        // Register custom test action to exercise async task launch cleanly
        mgr.register(new SetupAction() {
            @Override
            public String actionId() {
                return "custom-noop";
            }

            @Override
            public int execute(Path r, Map<String, Object> req, java.util.function.Consumer<String> log) {
                log.accept("custom action ok");
                return 0;
            }
        });
        Map<String, Object> res = mgr.executeAction(Map.of("action", "custom-noop"));
        assertEquals(true, res.get("accepted"));
        assertEquals("custom-noop", res.get("action"));

        // Emulator command builder, headless resolution & SetupAction dry-paths
        assertTrue(EmulatorSetupAction.resolveEmulatorHeadless(Map.of(), "linux", Map.of()));
        assertFalse(EmulatorSetupAction.resolveEmulatorHeadless(Map.of(), "linux", Map.of("DISPLAY", ":0")));
        assertTrue(EmulatorSetupAction.resolveEmulatorHeadless(Map.of("headless", false), "linux", Map.of()));
        assertTrue(EmulatorSetupAction.resolveEmulatorHeadless(Map.of(), "macos", Map.of("CI", "true")));
        List<String> linuxEmu = EmulatorSetupAction.buildEmulatorCommand("emulator", "Pixel_API_36", "linux", true);
        assertTrue(linuxEmu.contains("swiftshader_indirect"));
        assertTrue(linuxEmu.contains("-no-window"));
        List<String> macEmu = EmulatorSetupAction.buildEmulatorCommand("emulator", "Pixel_API_36", "macos", false);
        assertTrue(macEmu.contains("auto"));
        assertFalse(macEmu.contains("-no-window"));

        assertTrue(AppiumSetupAction.buildStartCommand("linux", "/usr/bin/appium").contains("4723"));
        assertTrue(AppiumSetupAction.buildStartCommand("windows", "appium.cmd").stream().anyMatch(s -> s.contains("cmd")));

        List<String> logs = new java.util.ArrayList<>();
        IosSimulatorSetupAction simAction = new IosSimulatorSetupAction(false);
        if (!"macos".equals(com.shaft.dashboard.internal.HostEnvSupport.detectOsFamily())) {
            assertEquals(1, simAction.execute(repo, Map.of(), logs::add));
        }
        assertThrows(IllegalArgumentException.class,
                () -> new IosSimulatorSetupAction(true).execute(repo, Map.of("simDevice", "bad;id"), logs::add));
        assertThrows(IllegalArgumentException.class,
                () -> new EmulatorSetupAction(true).execute(repo, Map.of("avd", "bad;avd"), logs::add));
        AutoPrepareSetupAction autoPrep = new AutoPrepareSetupAction(probe);
        assertEquals("auto-prepare", autoPrep.actionId());
        assertEquals(0, autoPrep.execute(repo, Map.of("platform", "unknown-os"), logs::add));
        assertFalse(logs.isEmpty());

        assertEquals("boot-emulator", new EmulatorSetupAction(true).actionId());
        assertEquals("kill-emulator", new EmulatorSetupAction(false).actionId());
        assertEquals("start-appium", new AppiumSetupAction(true, probe).actionId());
        assertEquals("stop-appium", new AppiumSetupAction(false, probe).actionId());
        assertEquals("install-playwright", new PlaywrightSetupAction().actionId());
        // Exercise Playwright with isolated fake ./mvnw wrapper + non-daemon missing-bin guards cleanly
        Path fakeMvnw = repo.resolve("mvnw");
        Files.writeString(fakeMvnw, "#!/bin/sh\nexit 0\n", StandardCharsets.UTF_8);
        fakeMvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo off\r\nexit /b 0\r\n", StandardCharsets.UTF_8);
        assertEquals(0, autoPrep.execute(repo, Map.of("platform", "web"), logs::add));
        String os = com.shaft.dashboard.internal.HostEnvSupport.detectOsFamily();
        if (com.shaft.dashboard.internal.HostEnvSupport.resolveExecutable(os, "emulator") == null) {
            assertEquals(1, new EmulatorSetupAction(true).execute(repo, Map.of(), logs::add));
        }
        if (com.shaft.dashboard.internal.HostEnvSupport.resolveExecutable(os, "appium") == null
                && !Boolean.TRUE.equals(probe.probeAppiumStatus().get("ready"))) {
            assertEquals(1, new AppiumSetupAction(true, probe).execute(repo, Map.of(), logs::add));
        }
    }
}
