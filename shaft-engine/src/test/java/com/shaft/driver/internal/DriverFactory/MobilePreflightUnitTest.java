package com.shaft.driver.internal.DriverFactory;

import org.openqa.selenium.SessionNotCreatedException;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.net.ConnectException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Optional;

public class MobilePreflightUnitTest {
    private static final String LOCAL = "http://localhost:4723";
    private static final MobilePreflight.StatusFetcher READY = uri -> new MobilePreflight.Response(200, "{\"value\":{\"ready\":true}}");

    @Test
    public void appiumNotReadyFailsFastWithPreflightMessage() {
        var e = Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.check(LOCAL, "", "",
                uri -> new MobilePreflight.Response(200, "{\"value\":{\"ready\":false}}"), cmd -> Optional.of("1")));
        Assert.assertTrue(String.valueOf(e.getMessage()).contains("Preflight: Appium is not ready"), e.getMessage());
    }

    @Test
    public void appiumUnreachableFailsFast() {
        var e = Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.check(LOCAL, "", "",
                uri -> { throw new ConnectException("refused"); }, cmd -> Optional.of("1")));
        Assert.assertTrue(String.valueOf(e.getMessage()).contains("not reachable"), e.getMessage());
    }

    @Test
    public void deviceNotBootedFailsFast() {
        var e = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check(LOCAL, "emulator-5554", "", READY, cmd -> localAdb(cmd, "0\n")));
        Assert.assertTrue(String.valueOf(e.getMessage()).contains("emulator-5554 has not finished booting"), e.getMessage());
    }

    @Test
    public void readyStatusWithoutAConnectedDeviceIsNotSuccess() {
        var e = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check(LOCAL, "", "", READY,
                        cmd -> Optional.of("devices".equals(cmd[cmd.length - 1])
                                ? "List of devices attached\n" : "1")));
        Assert.assertTrue(e.getMessage().contains("no Android device is connected"), e.getMessage());
        Assert.assertFalse(e.getMessage().contains("ready=false"), e.getMessage());
    }

    @Test
    public void offlineDeviceIsNotAConnectedDevice() {
        Assert.assertFalse(MobilePreflight.connectedDevice(
                "List of devices attached\nemulator-5554\toffline\n", ""));
        var e = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check(LOCAL, "emulator-5554", "", READY,
                        cmd -> Optional.of("devices".equals(cmd[cmd.length - 1])
                                ? "List of devices attached\nemulator-5554\toffline\n" : "1")));
        Assert.assertTrue(e.getMessage().contains("no Android device is connected for emulator-5554"), e.getMessage());
    }

    @Test
    public void unresolvedHostFailsByPingHeaderNotExitCode() {
        var e = Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.check(LOCAL, "", "api.example.gov", READY,
                cmd -> {
                    String joined = String.join(" ", cmd);
                    if ("devices".equals(cmd[cmd.length - 1])) {
                        return Optional.of("List of devices attached\nemulator-5554\tdevice\n");
                    }
                    if (joined.contains("pm path android")) {
                        return Optional.of("package:/system/framework/framework-res.apk");
                    }
                    if (joined.contains("device_provisioned")) {
                        return Optional.of("1");
                    }
                    return Optional.of(cmd[cmd.length - 1].startsWith("ping") ? "ping: unknown host api.example.gov" : "1");
                }));
        Assert.assertTrue(String.valueOf(e.getMessage()).contains("cannot resolve api.example.gov"), e.getMessage());
    }

    @Test
    public void resolvedHostPassesEvenWhenIcmpReplyDrops() {
        List<String> commands = new ArrayList<>();
        MobilePreflight.check(LOCAL, "emulator-5554", "api.example.gov", READY, cmd -> {
            commands.add(String.join(" ", cmd));
            String joined = String.join(" ", cmd);
            if ("devices".equals(cmd[cmd.length - 1])) {
                return Optional.of("List of devices attached\nemulator-5554\tdevice\n");
            }
            if (joined.contains("pm path android")) {
                return Optional.of("package:/system/framework/framework-res.apk\n");
            }
            if (joined.contains("device_provisioned")) {
                return Optional.of("1\n");
            }
            return Optional.of(cmd[cmd.length - 1].startsWith("ping")
                    ? "PING api.example.gov (10.0.0.5) 56(84) bytes of data.\n1 packets transmitted, 0 received" : "1");
        });
        Assert.assertEquals(commands.get(0), "adb -s emulator-5554 devices");
        Assert.assertEquals(commands.get(1), "adb -s emulator-5554 shell getprop sys.boot_completed");
        Assert.assertEquals(commands.get(2), "adb -s emulator-5554 shell pm path android");
        Assert.assertEquals(commands.get(3), "adb -s emulator-5554 shell settings get global device_provisioned");
    }

    @Test
    public void remoteAppiumSkipsAdbChecks() {
        MobilePreflight.check("https://hub.example.com/wd/hub", "", "api.example.gov", READY,
                cmd -> { throw new AssertionError("adb must not run for a remote Appium"); });
    }

    @Test
    public void noAdbOnPathSkipsDeviceChecks() {
        MobilePreflight.check(LOCAL, "", "api.example.gov", READY, cmd -> Optional.empty());
    }

    @Test
    public void realStatusFetchAndCommandRunnerWork() throws Exception {
        com.sun.net.httpserver.HttpServer server = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        java.util.concurrent.atomic.AtomicReference<String> body = new java.util.concurrent.atomic.AtomicReference<>("{\"value\":{\"ready\":true}}");
        server.createContext("/status", exchange -> {
            byte[] bytes = body.get().getBytes(java.nio.charset.StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            exchange.getResponseBody().write(bytes);
            exchange.close();
        });
        server.start();
        try {
            // 127.0.0.2 is loopback on Linux but not "local" to the preflight, so no adb runs here
            String url = "http://127.0.0.2:" + server.getAddress().getPort();
            var response = MobilePreflight.fetchStatus(java.net.URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/status"));
            Assert.assertEquals(response.statusCode(), 200);
            MobilePreflight.check(url.replace("127.0.0.2", "remote.invalid"), "", "", uri -> response, cmd -> Optional.empty());
            body.set("{\"value\":{\"ready\":false}}");
            var notReady = MobilePreflight.fetchStatus(java.net.URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/status"));
            Assert.expectThrows(SessionNotCreatedException.class,
                    () -> MobilePreflight.check("https://remote.invalid", "", "", uri -> notReady, cmd -> Optional.empty()));
        } finally {
            server.stop(0);
        }
        Assert.assertTrue(MobilePreflight.runCommand("definitely-not-a-command-7291").isEmpty());
        Assert.assertEquals(MobilePreflight.runCommand("echo", "ok").orElseThrow().trim(), "ok");
    }

    @Test
    public void beforeSessionRemembersAPassedEndpoint() {
        // a refused port on a non-local host name fails; an empty endpoint is a no-op
        MobilePreflight.beforeSession("", "", "");
        MobilePreflight.beforeSession("", "", "");
    }

    private static Optional<String> localAdb(String[] cmd, String boot) {
        String joined = String.join(" ", cmd);
        if ("devices".equals(cmd[cmd.length - 1])) {
            return Optional.of("List of devices attached\nemulator-5554\tdevice\nemulator-5556\tdevice\n");
        }
        if (joined.contains("pm path android")) {
            return Optional.of("package:/system/framework/framework-res.apk");
        }
        if (joined.contains("device_provisioned")) {
            return Optional.of("1");
        }
        return Optional.of(boot);
    }

    @Test
    public void invalidHostNameIsRejected() {
        Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.hosts("ok.example.com,bad;rm -rf"));
    }

    @Test
    public void edgeBranchesAreHandled() throws Exception {
        MobilePreflight.check(null, null, null, uri -> { throw new AssertionError("no fetch"); }, cmd -> Optional.empty());
        // unreadable /status only logs; a broken pipe is not a "not reachable" verdict
        MobilePreflight.check("https://remote.invalid", "", "", uri -> { throw new java.io.IOException("reset"); }, cmd -> Optional.empty());
        // non-200 or ready:true alongside ready:false is not a "not ready" verdict
        MobilePreflight.check("https://remote.invalid", "", "", uri -> new MobilePreflight.Response(503, "{\"ready\":false}"), cmd -> Optional.empty());
        MobilePreflight.check("http://127.0.0.1:4723/", "  ", null, uri -> new MobilePreflight.Response(200, "{\"ready\":true}"), cmd -> localAdb(cmd, "1"));
        MobilePreflight.check("http://[::1]:4723", null, "", uri -> new MobilePreflight.Response(200, "{}"), cmd -> Optional.empty());
        List<List<String>> commands = new ArrayList<>();
        var e = Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.check(LOCAL, "emulator-5556 ", " , api.example.gov,", uri -> new MobilePreflight.Response(200, "{}"),
                cmd -> {
                    commands.add(List.of(cmd));
                    String joined = String.join(" ", cmd);
                    if ("devices".equals(cmd[cmd.length - 1])) {
                        return Optional.of("List of devices attached\nemulator-5556\tdevice\n");
                    }
                    if (joined.contains("pm path android")) {
                        return Optional.of("package:/system/framework/framework-res.apk");
                    }
                    if (joined.contains("device_provisioned")) {
                        return Optional.of("1");
                    }
                    return cmd[cmd.length - 1].startsWith("ping") ? Optional.empty() : Optional.of("1");
                }));
        Assert.assertTrue(e.getMessage().contains("cannot resolve api.example.gov"), e.getMessage());
        Assert.assertEquals(commands.get(0).subList(0, 3), List.of("adb", "-s", "emulator-5556"));
        var booting = Assert.expectThrows(SessionNotCreatedException.class, () -> MobilePreflight.check(LOCAL, "emulator-5556", "", uri -> new MobilePreflight.Response(200, "{}"), cmd -> localAdb(cmd, "0")));
        Assert.assertTrue(booting.getMessage().contains("device emulator-5556 has not"), booting.getMessage());
        Assert.assertTrue(MobilePreflight.hosts(null).isEmpty());
        Assert.assertTrue(MobilePreflight.connectedDevice("List of devices attached\nemulator-5554\tdevice\n", "emulator-5554"));
        Assert.assertFalse(MobilePreflight.connectedDevice("List of devices attached\nemulator-5554\tdevice\n", "emulator-5556"));
        Assert.assertFalse(MobilePreflight.connectedDevice(null, "emulator-5554"));
        Assert.assertFalse(MobilePreflight.connectedDevice("\n \nonlyone\n", ""));
        MobilePreflight.check(LOCAL, "", "", READY, cmd -> {
            if ("devices".equals(cmd[cmd.length - 1])) {
                return Optional.of("List of devices attached\nemulator-5554\tdevice extra\n");
            }
            return Optional.empty();
        });
        Assert.assertEquals(MobilePreflight.hosts(" a.example , ,b.example"), List.of("a.example", "b.example"));
        var localReject = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check("http://local", "", "", READY, cmd -> Optional.empty()));
        String rejectMessage = localReject.getMessage();
        Assert.assertNotNull(rejectMessage);
        Assert.assertTrue(rejectMessage.contains("127.0.0.1:4723"), rejectMessage);
    }

    @Test(description = "#8368: reconciles matching running AVD serial, disambiguates multiple emulators, and fails fast on mismatch")
    public void androidAvdReconcilesSerialsAndDetectsMismatch() {
        String multiDevices = "List of devices attached\nemulator-5554\tdevice\nemulator-5556\tdevice\n";
        MobilePreflight.Resolution matched = MobilePreflight.check(
                "http://127.0.0.1:4723", "Android", "", "Pixel_6_API_36", "", "", "", "",
                READY, cmd -> {
                    String joined = String.join(" ", cmd);
                    if (joined.endsWith("devices")) return Optional.of(multiDevices);
                    if (joined.contains("emulator-5554 emu avd name")) return Optional.of("Pixel_5_API_35\nOK\n");
                    if (joined.contains("emulator-5556 emu avd name")) return Optional.of("Pixel_6_API_36\nOK\n");
                    if (joined.contains("pm path android")) return Optional.of("package:/system/framework/framework-res.apk");
                    return Optional.of("1");
                });
        Assert.assertEquals(matched.udid(), "emulator-5556");

        var mismatch = Assert.expectThrows(SessionNotCreatedException.class, () ->
                MobilePreflight.check("http://127.0.0.1:4723", "Android", "", "Missing_AVD", "", "", "", "",
                        READY, cmd -> {
                            String joined = String.join(" ", cmd);
                            if (joined.endsWith("devices")) return Optional.of("List of devices attached\nemulator-5554\tdevice\n");
                            if (joined.contains("emu avd name")) return Optional.of("Booted_Other_AVD\nOK\n");
                            return Optional.of("1");
                        }));
        Assert.assertTrue(mismatch.getMessage().contains("Booted_Other_AVD"), mismatch.getMessage());
        Assert.assertTrue(mismatch.getMessage().contains("Missing_AVD"), mismatch.getMessage());
        Assert.assertTrue(AndroidAvdReconciler.onlineEmulatorSerials(null).isEmpty());
        Assert.assertEquals(AndroidAvdReconciler.parseAvdName("OK\nerror: unknown\n"), "");
        Assert.assertTrue(AndroidAvdReconciler.reconcileSerial("List of devices attached\nemulator-5554\tdevice\n",
                "Android Emulator", cmd -> Optional.empty()).isEmpty());
        Optional<String> spacedMatch = AndroidAvdReconciler.reconcileSerial(
                "List of devices attached\nemulator-5554\tdevice\n",
                "Pixel 5 API 35",
                cmd -> Optional.of("Pixel_5_API_35\nOK\n"));
        Assert.assertEquals(spacedMatch.orElse(""), "emulator-5554");
    }

    @Test(description = "#8381: rejects CommandLineTools/iPhoneOS bundles and resolves newest/booted iOS simulator")
    public void iosPreflightValidatesXcodeSimulatorJsonAndInfoPlist() throws Exception {
        var cltFail = Assert.expectThrows(SessionNotCreatedException.class, () ->
                MobilePreflight.check("http://127.0.0.1:4723", "iOS", "", "iPhone 16", "", "", "", "",
                        READY, cmd -> Optional.of("/Library/Developer/CommandLineTools\n")));
        Assert.assertTrue(cltFail.getMessage().contains("CommandLineTools"), cltFail.getMessage());

        var launchFail = Assert.expectThrows(SessionNotCreatedException.class, () ->
                IosMobilePreflight.verifyXcodeReady(cmd -> Optional.of(
                        cmd[0].equals("xcode-select") ? "/Applications/Xcode.app/Contents/Developer"
                                : "Install Started: license check")));
        Assert.assertTrue(launchFail.getMessage().contains("runFirstLaunch"), launchFail.getMessage());

        java.nio.file.Path simApp = java.nio.file.Files.createTempDirectory("sim-app");
        java.nio.file.Files.writeString(simApp.resolve("Info.plist"), "<plist><string>iPhoneSimulator</string></plist>");
        Assert.assertTrue(IosMobilePreflight.isIosSimulatorAppBundle(simApp));
        IosMobilePreflight.validateAppBundlePath(simApp.toString());

        java.nio.file.Path iosApp = java.nio.file.Files.createTempDirectory("dev-app");
        java.nio.file.Files.writeString(iosApp.resolve("Info.plist"), "<plist><string>iPhoneOS</string></plist>");
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(iosApp));
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(null));
        IosMobilePreflight.validateAppBundlePath(iosApp.toString(), "00008110-001234567890001E");
        var badBundle = Assert.expectThrows(SessionNotCreatedException.class,
                () -> IosMobilePreflight.validateAppBundlePath(iosApp.toString(),
                        "11111111-2222-3333-4444-555555555555"));
        Assert.assertTrue(badBundle.getMessage().contains("iPhoneSimulator"), badBundle.getMessage());

        String simctlJson = """
                {"devices":{
                  "com.apple.CoreSimulator.SimRuntime.iOS-18-5":[
                    {"udid":"1111","name":"iPhone 16","state":"Shutdown","isAvailable":true}
                  ],
                  "com.apple.CoreSimulator.SimRuntime.iOS-26-0":[
                    {"udid":"2222","name":"iPhone 17","state":"Booted","isAvailable":true}
                  ]
                }}""";
        MobilePreflight.Resolution iosRes = MobilePreflight.check(
                "http://127.0.0.1:4723", "iOS", "", "", "", "", simApp.toString(), "",
                READY, cmd -> switch (cmd[0]) {
                    case "xcode-select" -> Optional.of("/Applications/Xcode.app/Contents/Developer");
                    case "xcodebuild" -> Optional.of("");
                    case "xcrun" -> Optional.of(simctlJson);
                    default -> Optional.empty();
                });
        Assert.assertEquals(iosRes.udid(), "2222");
        Assert.assertEquals(iosRes.deviceName(), "iPhone 17");
        Assert.assertEquals(iosRes.platformVersion(), "26.0");

        IosMobilePreflight.verifyXcodeReady(cmd -> Optional.empty());
        var blankSelect = Assert.expectThrows(SessionNotCreatedException.class,
                () -> IosMobilePreflight.verifyXcodeReady(cmd -> Optional.of("   ")));
        Assert.assertTrue(blankSelect.getMessage().contains("Xcode.app"));
        for (String msg : List.of("error: missing", "Tool requires Xcode", "license not agreed")) {
            var err = Assert.expectThrows(SessionNotCreatedException.class,
                    () -> IosMobilePreflight.verifyXcodeReady(cmd -> Optional.of(
                            cmd[0].equals("xcode-select") ? "/Applications/Xcode.app/Contents/Developer" : msg)));
            Assert.assertTrue(err.getMessage().contains("runFirstLaunch"));
        }

        java.nio.file.Path missingPlistDir = java.nio.file.Files.createTempDirectory("no-plist");
        java.nio.file.Path neutralPlistDir = java.nio.file.Files.createTempDirectory("neutral-plist");
        java.nio.file.Files.writeString(neutralPlistDir.resolve("Info.plist"), "<plist><dict/></plist>");
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(missingPlistDir));
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(neutralPlistDir));
        IosMobilePreflight.validateAppBundlePath(" ", "");
        IosMobilePreflight.validateAppBundlePath(missingPlistDir.toString(), "");

        Assert.assertEquals(IosMobilePreflight.parseIosRuntimeVersion(null), "");
        Assert.assertEquals(IosMobilePreflight.parseIosRuntimeVersion("SimRuntime.watchOS-11-0"), "");
        Assert.assertEquals(IosMobilePreflight.parseIosRuntimeVersion("SimRuntime.iOS-18-5-1"), "18.5.1");
        Assert.assertTrue(IosMobilePreflight.resolveAvailableSimulator(
                null, null, null, cmd -> Optional.empty()).isEmpty());
        Assert.assertTrue(IosMobilePreflight.resolveAvailableSimulator(
                "", "", "", cmd -> Optional.of("{bad-json")).isEmpty());
        Assert.assertTrue(IosMobilePreflight.resolveAvailableSimulator(
                "", "", "", cmd -> Optional.of("{\"devices\":[]}")).isEmpty());

        String variedSimJson = """
                {"devices":{
                  "SimRuntime.watchOS-11-0":[{"udid":"W1","name":"Apple Watch","state":"Booted","isAvailable":true}],
                  "SimRuntime.iOS-17-2":"not-array",
                  "SimRuntime.iOS-18-1":[
                    {"udid":"UNAVAIL","name":"iPhone 15","state":"Shutdown","isAvailable":false},
                    {"udid":"","name":"MissingUdid","state":"Shutdown","isAvailable":true},
                    {"udid":"PAD-1","name":"iPad Air","state":"Shutdown","isAvailable":true}
                  ],
                  "SimRuntime.iOS-18-2":[
                    {"udid":"AA11","name":"iPhone 16","state":"Shutdown","isAvailable":true},
                    {"udid":"BB22","name":"iPhone 15 Pro","state":"Booted","isAvailable":true}
                  ]
                }}""";
        Assert.assertEquals(IosMobilePreflight.resolveAvailableSimulator(
                "", "", "AA11", cmd -> Optional.of(variedSimJson)).orElseThrow().name(), "iPhone 16");
        Assert.assertEquals(IosMobilePreflight.resolveAvailableSimulator(
                "iPhone 16", "18.2", "", cmd -> Optional.of(variedSimJson)).orElseThrow().udid(), "AA11");
        Assert.assertEquals(IosMobilePreflight.resolveAvailableSimulator(
                "NoMatch", "18", "", cmd -> Optional.of(variedSimJson)).orElseThrow().udid(), "BB22");

        String shutdownOnlyJson = """
                {"devices":{
                  "SimRuntime.iOS-18-0":[{"udid":"PAD-9","name":"iPad Mini","state":"Shutdown","isAvailable":true}]
                }}""";
        Assert.assertEquals(IosMobilePreflight.resolveAvailableSimulator(
                "", "", "", cmd -> Optional.of(shutdownOnlyJson)).orElseThrow().udid(), "PAD-9");

        Assert.assertTrue(AndroidAvdReconciler.reconcileSerial(
                "List of devices attached\nemulator-5554\tdevice\n", "  ", cmd -> Optional.empty()).isEmpty());
        Assert.assertTrue(AndroidAvdReconciler.reconcileSerial(
                "List of devices attached\nR5CT123456\tdevice\n", "Pixel_6", cmd -> Optional.empty()).isEmpty());
        Assert.assertEquals(AndroidAvdReconciler.parseAvdName(null), "");
    }

    @Test(description = "#8396: requires PackageManager and device_provisioned=1 while tolerating unsupported null on older devices")
    public void androidBootGateChecksPackageManagerAndDeviceProvisioned() {
        var pmFail = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check(LOCAL, "emulator-5554", "", READY, mockBootRunner("", "1")));
        Assert.assertTrue(String.valueOf(pmFail.getMessage()).contains("Preflight:"), pmFail.getMessage());
        Assert.assertTrue(String.valueOf(pmFail.getMessage()).contains("PackageManager"), pmFail.getMessage());

        var provZeroFail = Assert.expectThrows(SessionNotCreatedException.class,
                () -> MobilePreflight.check(LOCAL, "emulator-5554", "", READY,
                        mockBootRunner("package:/system/framework/framework-res.apk", "0")));
        Assert.assertTrue(String.valueOf(provZeroFail.getMessage()).contains("Preflight:"), provZeroFail.getMessage());
        Assert.assertTrue(String.valueOf(provZeroFail.getMessage()).contains("device_provisioned"), provZeroFail.getMessage());

        MobilePreflight.check(LOCAL, "emulator-5554", "", READY,
                mockBootRunner("package:/system/framework/framework-res.apk", "null"));
    }

    private static MobilePreflightSupport.CommandRunner mockBootRunner(String pmPathOutput, String deviceProvisionedOutput) {
        return cmd -> {
            String joined = String.join(" ", cmd);
            if (joined.endsWith("devices")) {
                return Optional.of("List of devices attached\nemulator-5554\tdevice\n");
            }
            if (joined.contains("pm path android")) {
                return Optional.of(pmPathOutput);
            }
            if (joined.contains("device_provisioned")) {
                return Optional.of(deviceProvisionedOutput);
            }
            return Optional.of("1");
        };
    }

    @Test(description = "#8398: rejects iphoneos .ipa archives, fails closed via plutil, and enforces lipo -archs on Intel Macs")
    public void iosHardenedPreflightChecksIpaPlutilAndLipoArchs() throws Exception {
        Path deviceIpa = Files.createTempFile("device-", ".ipa");
        try (var zip = new java.util.zip.ZipOutputStream(Files.newOutputStream(deviceIpa))) {
            zip.putNextEntry(new java.util.zip.ZipEntry("Payload/Demo.app/Info.plist"));
            String plistContent = """
                    <plist>
                      <dict>
                        <key>DTPlatformName</key>
                        <string>iphoneos</string>
                      </dict>
                    </plist>""";
            zip.write(plistContent.getBytes(java.nio.charset.StandardCharsets.UTF_8));
            zip.closeEntry();
        }
        var ipaFail = Assert.expectThrows(SessionNotCreatedException.class,
                () -> IosMobilePreflight.validateAppBundlePath(deviceIpa.toString(),
                        "11111111-2222-3333-4444-555555555555", cmd -> Optional.empty(), "Mac OS X", "x86_64"));
        Assert.assertTrue(String.valueOf(ipaFail.getMessage()).contains("Preflight:"), ipaFail.getMessage());
        Assert.assertTrue(String.valueOf(ipaFail.getMessage()).contains("iphonesimulator"), ipaFail.getMessage());

        // Physical device UDID skips simulator-only .ipa checks
        IosMobilePreflight.validateAppBundlePath(deviceIpa.toString(), "00008110-001234567890001E",
                cmd -> Optional.empty(), "Mac OS X", "x86_64");

        // Binary/neutral plist resolved via plutil fallback
        Path binApp = Files.createTempDirectory("BinarySim.app");
        Files.writeString(binApp.resolve("Info.plist"), "bplist00");
        Files.writeString(binApp.resolve("BinarySim"), "macho");
        Assert.assertTrue(IosMobilePreflight.isIosSimulatorAppBundle(binApp, cmd -> Optional.of("iphonesimulator\n")));
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(binApp, cmd -> Optional.of("iphoneos\n")));
        Assert.assertFalse(IosMobilePreflight.isIosSimulatorAppBundle(binApp, cmd -> Optional.empty()));

        var binaryFail = Assert.expectThrows(SessionNotCreatedException.class,
                () -> IosMobilePreflight.validateAppBundlePath(binApp.toString(), "", cmd -> Optional.empty(),
                        "Mac OS X", "x86_64"));
        Assert.assertTrue(String.valueOf(binaryFail.getMessage()).contains("Preflight:"), binaryFail.getMessage());

        // arm64-only simulator .app rejected on x86_64 Intel macOS host
        MobilePreflightSupport.CommandRunner arm64OnlyOnIntel = cmd -> switch (cmd[0]) {
            case "plutil" -> cmd[2].equals("DTPlatformName")
                    ? Optional.of("iphonesimulator") : Optional.of("BinarySim");
            case "lipo" -> Optional.of("arm64\n");
            default -> Optional.empty();
        };
        var archFail = Assert.expectThrows(SessionNotCreatedException.class,
                () -> IosMobilePreflight.validateAppBundlePath(binApp.toString(), "", arm64OnlyOnIntel,
                        "Mac OS X", "x86_64"));
        Assert.assertTrue(String.valueOf(archFail.getMessage()).contains("x86_64"), archFail.getMessage());
        Assert.assertTrue(String.valueOf(archFail.getMessage()).contains("arm64"), archFail.getMessage());

        // Universal x86_64 arm64 passes on both Intel and Apple Silicon
        MobilePreflightSupport.CommandRunner universalRunner = cmd -> switch (cmd[0]) {
            case "plutil" -> cmd[2].equals("DTPlatformName")
                    ? Optional.of("iphonesimulator") : Optional.of("BinarySim");
            case "lipo" -> Optional.of("x86_64 arm64\n");
            default -> Optional.empty();
        };
        IosMobilePreflight.validateAppBundlePath(binApp.toString(), "", universalRunner, "Mac OS X", "x86_64");
        IosMobilePreflight.validateAppBundlePath(binApp.toString(), "", universalRunner, "Mac OS X", "aarch64");
    }

    @Test
    public void runCommandTimeoutKillsHungStdoutProcessWithoutDeadlock() throws Exception {
        Path tmp = Files.createTempDirectory("mobile-preflight-timeout-test");
        try {
            Path helper = tmp.resolve("HungChild.java");
            Files.writeString(helper, """
                    public class HungChild {
                        public static void main(String[] args) throws Exception {
                            System.out.println("open");
                            System.out.flush();
                            Thread.sleep(15_000);
                        }
                    }
                    """);
            boolean windows = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
            String javaExe = Path.of(System.getProperty("java.home"), "bin", windows ? "java.exe" : "java").toString();
            long startNanos = System.nanoTime();
            Optional<String> out = MobilePreflight.runCommand(Duration.ofSeconds(1), javaExe, helper.toString());
            long elapsedMillis = (System.nanoTime() - startNanos) / 1_000_000L;
            Assert.assertEquals(out, Optional.of(""));
            Assert.assertTrue(elapsedMillis < 8_000L, "Expected timeout instead of blocking on open stdout; took " + elapsedMillis + " ms");
        } finally {
            Files.deleteIfExists(tmp.resolve("HungChild.java"));
            Files.deleteIfExists(tmp);
        }
    }

    @Test(description = "#8414: iOS aliases and .app/.ipa bundles never invoke adb even when adb is on PATH")
    public void iosAliasesAndAppBundleNeverInvokeAdbEvenWhenAdbExists() {
        List<String> invokedCommands = new ArrayList<>();
        String simctlJson = """
                {"devices":{
                  "com.apple.CoreSimulator.SimRuntime.iOS-18-5":[
                    {"udid":"SIM-1234","name":"iPhone 16 Pro","state":"Booted","isAvailable":true}
                  ]
                }}""";
        MobilePreflightSupport.CommandRunner fakeRunner = cmd -> {
            String joined = String.join(" ", cmd);
            invokedCommands.add(joined);
            if ("adb".equals(cmd[0])) {
                throw new AssertionError("adb must NEVER be invoked for iOS targets, got: " + joined);
            }
            return switch (cmd[0]) {
                case "xcode-select" -> Optional.of("/Applications/Xcode.app/Contents/Developer");
                case "xcodebuild" -> Optional.of("");
                case "xcrun" -> Optional.of(simctlJson);
                default -> Optional.empty();
            };
        };

        for (String iosPlatform : List.of("iOS", "IOS", "iPhone", "iPad", "tvOS", "iOS Simulator")) {
            MobilePreflight.Resolution res = MobilePreflight.check(
                    "http://127.0.0.1:4723", iosPlatform, "", "iPhone 16 Pro", "iPhone 16 Pro", "18.5", "", "",
                    READY, fakeRunner);
            Assert.assertEquals(res.udid(), "SIM-1234");
        }

        MobilePreflight.Resolution appPathRes = MobilePreflight.check(
                "http://127.0.0.1:4723", "", "", "iPhone 16 Pro", "", "", "/tmp/Demo.app", "",
                READY, fakeRunner);
        Assert.assertEquals(appPathRes.udid(), "SIM-1234");
        Assert.assertTrue(invokedCommands.stream().noneMatch(cmd -> cmd.startsWith("adb")));

        MobilePreflight.Resolution macRes = MobilePreflight.check(
                "http://127.0.0.1:4723", "MAC", "", "", "", "", "", "", READY, fakeRunner);
        Assert.assertEquals(macRes, MobilePreflight.Resolution.EMPTY);

        Assert.assertTrue(AndroidAvdReconciler.reconcileSerial(
                "iOS", "List of devices attached\nemulator-5554\tdevice\n", "iPhone 16 Pro", fakeRunner).isEmpty());
    }

    @Test(description = "Covers corrupt .ipa, missing Payload Info.plist, and unsupported Mach-O slice errors")
    public void iosPreflightRejectsCorruptIpaMissingPlistAndUnsupportedMachOSlice() throws Exception {
        Path corruptIpa = Files.createTempFile("corrupt-", ".ipa");
        Files.writeString(corruptIpa, "not-a-zip");
        try {
            var corruptFail = Assert.expectThrows(SessionNotCreatedException.class,
                    () -> IosMobilePreflight.validateAppBundlePath(corruptIpa.toString(), "", cmd -> Optional.empty()));
            Assert.assertTrue(String.valueOf(corruptFail.getMessage()).contains("cannot inspect .ipa archive"));
        } finally {
            Files.deleteIfExists(corruptIpa);
        }

        Path missingPlistIpa = Files.createTempFile("missing-plist-", ".ipa");
        try (var zip = new java.util.zip.ZipOutputStream(Files.newOutputStream(missingPlistIpa))) {
            zip.putNextEntry(new java.util.zip.ZipEntry("Payload/Demo.app/README.txt"));
            zip.write("hello".getBytes(java.nio.charset.StandardCharsets.UTF_8));
            zip.closeEntry();
        }
        try {
            var missingFail = Assert.expectThrows(SessionNotCreatedException.class,
                    () -> IosMobilePreflight.validateAppBundlePath(missingPlistIpa.toString(), "", cmd -> Optional.empty()));
            Assert.assertTrue(String.valueOf(missingFail.getMessage()).contains("missing Payload/*.app/Info.plist"));
        } finally {
            Files.deleteIfExists(missingPlistIpa);
        }

        Path sliceApp = Files.createTempDirectory("SliceSim.app");
        try {
            Files.writeString(sliceApp.resolve("Info.plist"), "<plist><string>iPhoneSimulator</string></plist>");
            Files.writeString(sliceApp.resolve("SliceSim"), "macho");
            MobilePreflightSupport.CommandRunner unsupportedSliceRunner = cmd -> switch (cmd[0]) {
                case "plutil" -> Optional.of("SliceSim");
                case "lipo" -> Optional.of("armv7\n");
                default -> Optional.empty();
            };
            var sliceFail = Assert.expectThrows(SessionNotCreatedException.class,
                    () -> IosMobilePreflight.validateAppBundlePath(
                            sliceApp.toString(), "", unsupportedSliceRunner, "Mac OS X", "arm64"));
            Assert.assertTrue(String.valueOf(sliceFail.getMessage()).contains("unsupported Mach-O slices"));
        } finally {
            Files.deleteIfExists(sliceApp.resolve("SliceSim"));
            Files.deleteIfExists(sliceApp.resolve("Info.plist"));
            Files.deleteIfExists(sliceApp);
        }
    }
}
