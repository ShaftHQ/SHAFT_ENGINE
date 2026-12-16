package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.probe.SystemProbe;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.InetSocketAddress;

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

        // Action aliases, MobileRemediationActions.tuneAvdConfigIni (target=android-0 heal + RAM/CPU), and iOS Simulator UDID resolver
        mgr.register(new SetupAction() {
            @Override
            public String actionId() {
                return "start-appium";
            }

            @Override
            public int execute(Path r, Map<String, Object> req, java.util.function.Consumer<String> log) {
                return 0;
            }
        });
        assertEquals(true, mgr.executeAction(Map.of("action", "appium-start")).get("accepted"));
        assertEquals("appium-start", mgr.executeAction(Map.of("action", "appium-start")).get("action"));
        for (String id : List.of("boot-emulator", "boot-simulator")) {
            mgr.register(new SetupAction() {
                @Override
                public String actionId() {
                    return id;
                }

                @Override
                public int execute(Path r, Map<String, Object> req, java.util.function.Consumer<String> log) {
                    return 0;
                }
            });
        }
        assertEquals(true, mgr.executeAction(Map.of("action", "boot-emulator")).get("accepted"));
        assertEquals(true, mgr.executeAction(Map.of("action", "start-emulator")).get("accepted"));
        assertEquals(true, mgr.executeAction(Map.of("action", "boot-simulator")).get("accepted"));
        assertEquals(true, mgr.executeAction(Map.of("action", "start-ios-sim")).get("accepted"));
        assertTrue(((List<?>) mgr.getSetupGuide().get("availableActions")).containsAll(
                List.of("install-appium", "install-appium-drivers", "create-default-avd",
                        "xcode-first-launch", "download-ios-runtime", "device-reset")));
        Path avdHome = Files.createDirectories(repo.resolve(".android/avd"));
        Path avdDir = Files.createDirectories(avdHome.resolve("Pixel.avd"));
        Files.writeString(avdHome.resolve("Pixel.ini"), "target=android-0\n", StandardCharsets.UTF_8);
        Files.writeString(avdDir.resolve("config.ini"),
                "image.sysdir.1=system-images/android-34/google_apis/arm64-v8a/\nhw.ramSize=1536\n",
                StandardCharsets.UTF_8);
        MobileRemediationActions.tuneAvdConfigIni(avdHome, "Pixel", logs::add);
        String tunedIni = Files.readString(avdDir.resolve("config.ini"), StandardCharsets.UTF_8);
        assertTrue(tunedIni.contains("hw.keyboard=yes"));
        assertTrue(tunedIni.contains("hw.ramSize=3072"));
        assertTrue(tunedIni.contains("disk.dataPartition.size=6144M"));
        AndroidAvdResolver.AvdCandidate healed = AndroidAvdResolver.selectBestCompatibleAvd(avdHome, "Pixel");
        assertNotNull(healed);
        assertFalse(Files.readString(avdHome.resolve("Pixel.ini"), StandardCharsets.UTF_8).contains("target=android-0"));

        assertNull(IosSimulatorSetupAction.resolveBootTarget(repo, "", ""));
        assertEquals("CUSTOM_UDID", IosSimulatorSetupAction.resolveBootTarget(repo, "CUSTOM_UDID", ""));

        // IosSimulatorSetupAction simulator picker, shutdown, non-macOS executeForOs, and Appium/Emulator helpers
        Map<String, Object> simDevices = Map.of(
                "com.apple.CoreSimulator.SimRuntime.iOS-17-5", List.of(
                        Map.of("name", "iPad Pro", "udid", "IPAD1", "state", "Booted", "isAvailable", true),
                        Map.of("name", "iPhone 15", "udid", "IPH15", "state", "Shutdown", "isAvailable", true)),
                "com.apple.CoreSimulator.SimRuntime.iOS-18-2", List.of(
                        Map.of("name", "iPhone 16", "udid", "IPH16-UNAVAIL", "state", "Shutdown", "isAvailable", false),
                        Map.of("name", "iPhone 16 Pro", "udid", "IPH16-BOOTED", "state", "Booted", "isAvailable", true)));
        assertEquals("IPH16-BOOTED", IosSimulatorSetupAction.pickBestIphoneSimulatorUdid(simDevices, ""));
        assertEquals("IPH15", IosSimulatorSetupAction.pickBestIphoneSimulatorUdid(simDevices, "17.5"));
        assertEquals(1, new IosSimulatorSetupAction(true).executeForOs(repo, "linux", Map.of(), logs::add));
        assertEquals(1, new IosSimulatorSetupAction(false).executeForOs(repo, "macos", Map.of(), logs::add));
        assertEquals(1, IosSimulatorSetupAction.bootSimulator(repo, "NONEXISTENT", logs::add));

        // MobileRemediationActions & AppiumSetupAction & EmulatorSetupAction coverage
        assertEquals(1, MobileRemediationActions.installAppiumWith(repo, "linux", null, logs::add));
        assertEquals(1, MobileRemediationActions.installAppiumDriversWith(repo, "linux", null, logs::add));
        assertEquals(1, MobileRemediationActions.createDefaultAvdWith(repo, null, null, avdHome, Map.of(), logs::add));
        assertEquals(1, MobileRemediationActions.xcodeFirstLaunchWith(repo, "linux", logs::add));
        assertEquals(1, MobileRemediationActions.downloadIosRuntimeWith(repo, "linux", logs::add));
        assertEquals(1, MobileRemediationActions.deviceResetWith(repo, null, logs::add));
        assertEquals(1, EmulatorSetupAction.killEmulatorWith(repo, null, logs::add));
        assertEquals("Pixel", EmulatorSetupAction.resolveAvdNameForBoot(avdHome, "", logs::add));
        assertNull(EmulatorSetupAction.resolveAvdNameForBoot(repo.resolve("empty-avd-home"), "", logs::add));
        assertTrue(AppiumSetupAction.buildStartCommand("linux", "/opt/appium/main.js").contains("--base-path"));
        assertEquals(0, AppiumSetupAction.stopAppium(repo, "linux", logs::add));

        if (!"windows".equals(os)) {
            Path okBin = repo.resolve("fake-ok.sh");
            Files.writeString(okBin, "#!/bin/sh\necho 'already installed'\nexit 0\n", StandardCharsets.UTF_8);
            okBin.toFile().setExecutable(true);
            assertEquals(0, MobileRemediationActions.installAppiumWith(repo, "linux", okBin.toString(), logs::add));
            assertEquals(0, MobileRemediationActions.installAppiumDriversWith(repo, "linux", okBin.toString(), logs::add));
            assertEquals(0, MobileRemediationActions.createDefaultAvdWith(
                    repo, okBin.toString(), okBin.toString(), avdHome, Map.of("avdName", "  "), logs::add));
            assertEquals(0, MobileRemediationActions.deviceResetWith(repo, okBin.toString(), logs::add));
            assertEquals(0, EmulatorSetupAction.killEmulatorWith(repo, okBin.toString(), logs::add));

            HttpServer appiumMock = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
            appiumMock.createContext("/status", ex -> {
                byte[] b = "{\"value\":{\"ready\":true}}".getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders(200, b.length);
                ex.getResponseBody().write(b);
                ex.close();
            });
            appiumMock.start();
            try {
                String url = "http://127.0.0.1:" + appiumMock.getAddress().getPort();
                AppiumSetupAction act = new AppiumSetupAction(true, probe);
                assertEquals(0, act.startAppiumWithUrl(repo, "linux", url, null, logs::add));
                Path exitFailBin = repo.resolve("fake-exit1.sh");
                Files.writeString(exitFailBin, "#!/bin/sh\nexit 1\n", StandardCharsets.UTF_8);
                exitFailBin.toFile().setExecutable(true);
                assertEquals(1, act.startAppiumWithUrl(repo, "linux", "http://127.0.0.1:1",
                        exitFailBin.toString(), logs::add));
            } finally {
                appiumMock.stop(0);
            }
        }
    }
}
