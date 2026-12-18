package com.shaft.mcp;

import com.shaft.properties.internal.Internal;
import com.shaft.infrastructure.ManagedEnvironment;
import com.shaft.infrastructure.SetupProfile;
import com.shaft.infrastructure.SetupReceipt;
import org.aeonbits.owner.ConfigFactory;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpMobileToolchainServiceTest {
    private static final Internal INTERNAL = ConfigFactory.create(Internal.class);

    @TempDir
    Path temp;

    @Test
    void statusDiscoversAndroidDevicesCachedAvdsAndInspector() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        Path sdk = Files.createDirectories(temp.resolve("android-sdk"));
        Path avdHome = Files.createDirectories(temp.resolve("avd-home"));
        create(sdk.resolve("platform-tools"), "adb.exe");
        create(sdk.resolve("emulator"), "emulator.exe");
        create(sdk.resolve("cmdline-tools/latest/bin"), "sdkmanager.bat");
        create(sdk.resolve("cmdline-tools/latest/bin"), "avdmanager.bat");
        create(toolRoot.resolve(windowsNodeArchive()), "node.exe");
        create(toolRoot.resolve(windowsNodeArchive()), "npm.cmd");
        create(toolRoot.resolve("appium/node_modules/.bin"), "appium.cmd");
        Files.createDirectories(avdHome.resolve("Cached_Pixel.avd"));

        FakeRunner runner = new FakeRunner();
        runner.adbOutput = """
                List of devices attached
                emulator-5554 device product:sdk_gphone64_x86_64 model:Pixel_8 device:emu64
                R58M123 unauthorized
                """;
        runner.emulatorOutput = "Pixel_API_36\n";
        runner.appiumPluginOutput = "inspector\n";
        runner.appiumVersionOutput = INTERNAL.appiumServerVersion() + "\n";

        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("ANDROID_SDK_ROOT", sdk.toString(), "ANDROID_AVD_HOME", avdHome.toString(), "PATH", ""),
                toolRoot, "Windows 11", "amd64");

        McpMobileToolchainStatus status = service.status("Android");

        assertTrue(status.adbAvailable());
        assertTrue(status.appiumAvailable());
        assertTrue(status.appiumInspectorAvailable());
        assertEquals(INTERNAL.appiumServerVersion(), status.appiumVersion());
        assertEquals(2, status.androidDevices().size());
        assertEquals("Pixel 8", status.androidDevices().getFirst().name());
        assertFalse(status.androidDevices().get(1).warnings().isEmpty());
        assertTrue(status.cachedAndroidEmulators().contains("Pixel_API_36"));
        assertTrue(status.cachedAndroidEmulators().contains("Cached_Pixel"));
        assertFalse(status.missingDependencies().contains("adb"));
        assertTrue(diagnostic(status, "appium").available());
        assertTrue(diagnostic(status, "appium").detectedPath().endsWith("appium.cmd"));
        assertEquals(INTERNAL.appiumServerVersion(), diagnostic(status, "appium").detectedVersion());
        assertTrue(diagnostic(status, "appium-inspector-plugin").available());
        assertEquals("", diagnostic(status, "appium-inspector-plugin").detectedVersion());
    }

    @Test
    void androidStatusDiscoversTheExactSharedInfrastructureLayout(@TempDir Path root) throws Exception {
        Path toolRoot = Files.createDirectories(root.resolve("tools"));
        Path sdk = Files.createDirectories(toolRoot.resolve("android-sdk/15859902-api36-x86_64"));
        Path avdHome = Files.createDirectories(toolRoot.resolve("android-avd"));
        create(sdk.resolve("platform-tools"), "adb.exe");
        create(sdk.resolve("emulator"), "emulator.exe");
        create(sdk.resolve("cmdline-tools/latest/bin"), "sdkmanager.bat");
        create(sdk.resolve("cmdline-tools/latest/bin"), "avdmanager.bat");
        Path node = toolRoot.resolve("node").resolve(INTERNAL.nodeLtsVersion()).resolve("windows-x64");
        create(node, "node.exe");
        create(node, "npm.cmd");
        Path appium = toolRoot.resolve("appium").resolve(INTERNAL.appiumServerVersion());
        create(appium.resolve("node_modules/.bin"), "appium.cmd");
        Files.createDirectories(appium.resolve("node_modules/appium-inspector-plugin"));
        Files.createDirectories(avdHome.resolve("Shared_Pixel.avd"));
        FakeRunner runner = new FakeRunner();
        runner.appiumPluginOutput = "inspector\n";
        runner.appiumVersionOutput = INTERNAL.appiumServerVersion() + "\n";
        McpMobileToolchainService.AndroidSetupOwner owner = new McpMobileToolchainService.AndroidSetupOwner() {
            @Override public Path sdkRoot(int apiLevel, String abi) { return sdk; }
            @Override public Path avdHome() { return avdHome; }
            @Override public void install(McpAndroidEmulatorProposal proposal) { }
            @Override public ManagedEnvironment start(McpAndroidEmulatorProposal proposal) {
                throw new UnsupportedOperationException();
            }
        };
        McpMobileToolchainService service = new McpMobileToolchainService(runner, Map.of("PATH", ""),
                toolRoot, "Windows 11", "amd64", owner);

        McpMobileToolchainStatus status = service.status("Android");

        assertEquals(sdk, status.androidSdkRoot());
        assertEquals(avdHome, status.androidAvdHome());
        assertEquals(appium, status.appiumRoot());
        assertTrue(status.nodeAvailable());
        assertTrue(status.npmAvailable());
        assertTrue(status.appiumAvailable());
        assertTrue(status.appiumInspectorAvailable());
        assertTrue(status.adbAvailable());
        assertTrue(status.emulatorAvailable());
        assertTrue(status.sdkManagerAvailable());
        assertTrue(status.avdManagerAvailable());
        assertTrue(status.cachedAndroidEmulators().contains("Shared_Pixel"));
    }

    @Test
    void processRunnerRunWithInputStreamsStdinAndDefaultDelegatesToRun() throws Exception {
        FakeRunner fakeRunner = new FakeRunner();
        McpProcessRunner.ProcessResult delegated = fakeRunner.runWithInput(
                List.of("adb", "devices"), temp, Map.of(), Duration.ofSeconds(1), "ignored");
        assertEquals(0, delegated.exitCode());
        assertEquals(1, fakeRunner.commands.size());

        Path echoSource = temp.resolve("StdinEcho.java");
        Files.writeString(echoSource, """
                public class StdinEcho {
                    public static void main(String[] args) throws Exception {
                        System.out.print(new String(System.in.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8));
                    }
                }
                """);
        String javaBin = Path.of(System.getProperty("java.home"), "bin", "java").toString();
        McpProcessRunner.ProcessResult live = McpProcessRunner.system().runWithInput(
                List.of(javaBin, echoSource.toString()), temp, Map.of(), Duration.ofSeconds(15), "hello-stdin");
        assertEquals(0, live.exitCode(), live.stderr());
        assertEquals("hello-stdin", live.stdout());
    }

    @Test
    void statusReportsRepairableDiagnosticsForMissingAndroidToolchain() {
        Path toolRoot = temp.resolve("tools");
        McpMobileToolchainService service = new McpMobileToolchainService(new FakeRunner(),
                Map.of("PATH", "", "ANDROID_SDK_ROOT", temp.resolve("android-sdk").toString()),
                toolRoot, "Windows 11", "amd64");

        McpMobileToolchainStatus status = service.status("Android");

        McpMobileToolchainDiagnostic adb = diagnostic(status, "adb");
        assertFalse(adb.available());
        assertEquals("", adb.detectedPath());
        assertTrue(adb.failureCause().contains("adb was not found"));
        assertTrue(adb.repairGuidance().contains("platform-tools"));
        assertTrue(status.missingDependencies().contains("android platform-tools"));
        assertFalse(diagnostic(status, "node").available());
        assertFalse(diagnostic(status, "npm").available());
        assertFalse(diagnostic(status, "appium").available());
        assertFalse(diagnostic(status, "appium-inspector-plugin").available());

        McpMobileToolchainDiagnostic emulator = diagnostic(status, "android-emulator");
        assertFalse(emulator.available());
        assertTrue(emulator.failureCause().contains("Android emulator"));
        assertTrue(emulator.repairGuidance().contains("sdkmanager"));

        McpMobileToolchainDiagnostic sdkManager = diagnostic(status, "android-sdkmanager");
        assertFalse(sdkManager.available());
        assertTrue(sdkManager.repairGuidance().contains("cmdline-tools"));
        assertFalse(diagnostic(status, "android-avdmanager").available());
    }

    @Test
    void statusReportsIosHostConstraintOnNonMac() {
        McpMobileToolchainService service = new McpMobileToolchainService(new FakeRunner(),
                Map.of("PATH", ""), temp.resolve("tools"), "Windows 11", "amd64");

        McpMobileToolchainStatus status = service.status("iOS");

        McpMobileToolchainDiagnostic iosHost = diagnostic(status, "ios-host");
        assertFalse(iosHost.available());
        assertTrue(iosHost.failureCause().contains("requires macOS"));
        assertTrue(iosHost.repairGuidance().contains("Xcode"));
    }

    @Test
    void statusIosGatesOutAdbAndEmulatorProbesEvenWhenAndroidSdkIsOnPath() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("ios-tools"));
        Path sdk = Files.createDirectories(temp.resolve("ios-android-sdk"));
        create(sdk.resolve("platform-tools"), "adb");
        create(sdk.resolve("emulator"), "emulator");
        create(sdk.resolve("cmdline-tools/latest/bin"), "sdkmanager");
        create(sdk.resolve("cmdline-tools/latest/bin"), "avdmanager");

        FakeRunner runner = new FakeRunner();
        runner.adbOutput = "List of devices attached\nemulator-5554 device\n";
        runner.emulatorOutput = "Pixel_8_API_36\n";

        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("ANDROID_SDK_ROOT", sdk.toString(), "PATH", ""),
                toolRoot, "Mac OS X", "aarch64");

        McpMobileToolchainStatus status = service.status("iOS");

        assertEquals("iOS", status.platformName());
        assertFalse(status.adbAvailable());
        assertFalse(status.emulatorAvailable());
        assertFalse(status.sdkManagerAvailable());
        assertFalse(status.avdManagerAvailable());
        assertTrue(status.androidDevices().isEmpty());
        assertTrue(status.cachedAndroidEmulators().isEmpty());
        assertTrue(status.warnings().stream().noneMatch(w -> w.contains("adb")));
        assertTrue(runner.commands.stream().noneMatch(cmd -> cmd.stream().anyMatch(arg -> arg.endsWith("adb") || arg.endsWith("emulator"))));
        assertTrue(diagnostic(status, "ios-host").available());
    }

    @Test
    void defaultAndroidProposalUsesPortableCacheAndHostAbi() {
        Path toolRoot = temp.resolve("tools");
        McpMobileToolchainService service = new McpMobileToolchainService(new FakeRunner(),
                Map.of(), toolRoot, "Linux", "amd64");

        McpAndroidEmulatorProposal proposal = service.defaultAndroidProposal("", 0, "", "", "", 0, 0);

        assertEquals("pixel_8", proposal.deviceProfile());
        assertEquals(36, proposal.apiLevel());
        assertEquals("x86_64", proposal.abi());
        assertEquals(4096, proposal.ramMb());
        assertTrue(proposal.sdkRoot().toString().contains("android-sdk"));
        assertTrue(proposal.sdkPackages().contains("platforms;android-36"));
        assertTrue(proposal.sdkPackages().contains("build-tools;36.0.0"));
        assertTrue(proposal.commands().stream().anyMatch(command -> command.contains("sdkmanager")));
    }

    @Test
    void toolchainServiceInitializesPropertiesWhenConstructed() {
        Path toolRoot = temp.resolve("tools");
        FakeRunner runner = new FakeRunner();

        // Construct the service - should not throw even if SHAFT.Properties.internal is null
        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("PATH", ""), toolRoot, "Windows 11", "amd64");

        // Call status() to verify properties were initialized and accessor methods work
        McpMobileToolchainStatus status = service.status("Android");

        // If we reach here without NullPointerException, properties are initialized
        assertFalse(status.platformName().isBlank());
        assertEquals("Android", status.platformName());
    }

    @Test
    void toolchainStatusReturnsNormalResultWhenPropertiesInitialized() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        Path sdk = Files.createDirectories(temp.resolve("android-sdk"));
        Path avdHome = Files.createDirectories(temp.resolve("avd-home"));
        create(sdk.resolve("platform-tools"), "adb.exe");
        create(toolRoot.resolve(windowsNodeArchive()), "node.exe");

        FakeRunner runner = new FakeRunner();
        runner.adbOutput = "List of devices attached\nemulator-5554 device\n";

        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("ANDROID_SDK_ROOT", sdk.toString(), "ANDROID_AVD_HOME", avdHome.toString(), "PATH", ""),
                toolRoot, "Windows 11", "amd64");

        // This should not throw and should return valid diagnostics
        McpMobileToolchainStatus status = service.status("Android");

        assertFalse(status.diagnostics().isEmpty());
        assertTrue(status.diagnostics().stream().anyMatch(d -> d.dependencyId().equals("node")));
    }

    @Test
    void androidEnsureAppiumDoesNotOwnMutableNpmOrExtensionInstallation() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        create(toolRoot.resolve(windowsNodeArchive()), "npm.cmd");
        create(toolRoot.resolve("appium/node_modules/.bin"), "appium.cmd");
        FakeRunner runner = new FakeRunner();
        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("PATH", ""), toolRoot, "Windows 11", "amd64");

        service.ensureAppium("Android");

        assertTrue(runner.commands.isEmpty());
    }

    @Test
    void confirmedAndroidProposalDoesNotRunLegacySdkmanagerOrLicenseCommands() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        create(toolRoot.resolve("android-sdk/cmdline-tools/latest/bin"), "sdkmanager.bat");
        create(toolRoot.resolve("android-sdk/cmdline-tools/latest/bin"), "avdmanager.bat");
        FakeRunner runner = new FakeRunner();
        java.util.concurrent.atomic.AtomicInteger sharedInstalls = new java.util.concurrent.atomic.AtomicInteger();
        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("PATH", ""), toolRoot, "Windows 11", "amd64", new McpMobileToolchainService.AndroidSetupOwner() {
                    @Override public Path sdkRoot(int apiLevel, String abi) { return toolRoot.resolve("shared-sdk"); }
                    @Override public Path avdHome() { return toolRoot.resolve("shared-avd"); }
                    @Override public void install(McpAndroidEmulatorProposal proposal) { sharedInstalls.incrementAndGet(); }
                    @Override public ManagedEnvironment start(McpAndroidEmulatorProposal proposal) {
                        throw new UnsupportedOperationException();
                    }
                });
        McpAndroidEmulatorProposal proposal = service.defaultAndroidProposal("", 0, "", "", "", 0, 0);

        service.ensureAndroidEmulator(proposal);

        assertTrue(runner.commands.isEmpty());
        assertEquals(1, sharedInstalls.get());
    }

    @Test
    void androidRuntimeStartIsOwnedBySharedInfrastructureWithoutLegacyProcessLaunch() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        FakeRunner runner = new FakeRunner();
        ManagedEnvironment expected = new ManagedEnvironment(SetupProfile.MOBILE_ANDROID,
                new SetupReceipt("digest", Instant.EPOCH, List.of()),
                Optional.of(java.net.URI.create("http://127.0.0.1:4723/")),
                Map.of("ANDROID_SERIAL", "emulator-5554"), () -> { });
        McpMobileToolchainService service = new McpMobileToolchainService(runner,
                Map.of("PATH", ""), toolRoot, "Windows 11", "amd64", new McpMobileToolchainService.AndroidSetupOwner() {
                    @Override public Path sdkRoot(int apiLevel, String abi) { return toolRoot.resolve("shared-sdk"); }
                    @Override public Path avdHome() { return toolRoot.resolve("shared-avd"); }
                    @Override public void install(McpAndroidEmulatorProposal proposal) { }
                    @Override public ManagedEnvironment start(McpAndroidEmulatorProposal proposal) { return expected; }
                });
        McpAndroidEmulatorProposal proposal = service.defaultAndroidProposal("", 0, "", "", "", 0, 0);

        ManagedEnvironment actual = service.startAndroidRuntime(proposal);

        assertSame(expected, actual);
        assertTrue(runner.commands.isEmpty());
    }

    @Test
    void statusFallsBackToNullWorkingDirectoryWhenManagedDirectoriesDoNotExistYet() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("tools"));
        Path pathBin = Files.createDirectories(temp.resolve("path-bin"));
        create(pathBin, "appium");
        create(pathBin, "appium.cmd");
        create(pathBin, "adb");
        create(pathBin, "adb.exe");
        create(pathBin, "emulator");
        create(pathBin, "emulator.exe");
        FakeRunner runner = new FakeRunner();
        runner.appiumPluginOutput = "inspector\n";
        runner.appiumVersionOutput = INTERNAL.appiumServerVersion() + "\n";
        McpMobileToolchainService service = new McpMobileToolchainService(
                runner, Map.of("PATH", pathBin.toString()), toolRoot, "Linux", "amd64");

        McpMobileToolchainStatus status = service.status("Android");

        assertTrue(status.appiumAvailable());
        assertTrue(status.appiumInspectorAvailable());
        assertTrue(status.adbAvailable());
        assertTrue(status.emulatorAvailable());
        assertEquals(INTERNAL.appiumServerVersion(), status.appiumVersion());
        assertFalse(Files.exists(toolRoot.resolve("appium").resolve(INTERNAL.appiumServerVersion())));
        assertFalse(Files.exists(toolRoot.resolve("android-sdk")));
        assertEquals(4, runner.workingDirectories.size());
        for (Path workingDirectory : runner.workingDirectories) {
            assertNull(workingDirectory);
        }
    }

    @Test
    void windowsPrefersExeOverCmdBatOverExtensionlessShimAndWrapsInvocations() throws Exception {
        Path toolRoot = Files.createDirectories(temp.resolve("win-tools"));
        Path pathBin = Files.createDirectories(temp.resolve("win-bin"));
        create(pathBin, "appium");
        Path appiumCmd = Files.writeString(pathBin.resolve("appium.cmd"), "@echo off\r\n");
        create(pathBin, "node");
        Path nodeExe = Files.writeString(pathBin.resolve("node.exe"), "");
        FakeRunner runner = new FakeRunner();
        runner.appiumPluginOutput = "inspector\n";
        runner.appiumVersionOutput = INTERNAL.appiumServerVersion() + "\n";

        McpMobileToolchainService service = new McpMobileToolchainService(
                runner, Map.of("PATH", pathBin.toString()), toolRoot, "Windows 11", "amd64");
        McpMobileToolchainStatus status = service.status("Android");

        assertEquals(nodeExe.toAbsolutePath().normalize().toString(), diagnostic(status, "node").detectedPath());
        assertEquals(appiumCmd.toAbsolutePath().normalize().toString(), diagnostic(status, "appium").detectedPath());
        assertTrue(runner.commands.stream().anyMatch(cmd ->
                cmd.size() >= 4 && "cmd".equals(cmd.get(0)) && "/c".equals(cmd.get(1))
                        && cmd.get(2).endsWith("appium.cmd")));

        assertEquals(List.of("node", "/opt/appium/index.js", "--version"),
                McpMobileToolchainService.buildToolInvocation(true, "/opt/appium/index.js", List.of("--version")));
        assertEquals(List.of("cmd", "/c", "C:\\npm\\appium.BAT", "--version"),
                McpMobileToolchainService.buildToolInvocation(true, "C:\\npm\\appium.BAT", List.of("--version")));
        assertEquals(List.of("C:\\npm\\appium.cmd", "--version"),
                McpMobileToolchainService.buildToolInvocation(false, "C:\\npm\\appium.cmd", List.of("--version")));
        assertEquals(List.of("/usr/bin/appium", "--version"),
                McpMobileToolchainService.buildToolInvocation(true, "/usr/bin/appium", List.of("--version")));

        // Verify ensureAppium("iOS") & startAppiumServer wrap Windows .cmd and macOS POSIX invocations
        Path iosTools = Files.createDirectories(temp.resolve("ios-win-tools"));
        create(iosTools.resolve(windowsNodeArchive()), "npm.cmd");
        create(iosTools.resolve("appium/node_modules/.bin"), "appium.cmd");
        FakeRunner iosWinRunner = new FakeRunner();
        McpMobileToolchainService iosWinService = new McpMobileToolchainService(
                iosWinRunner, Map.of("PATH", ""), iosTools, "Windows 11", "amd64");
        iosWinService.ensureAppium("iOS");
        iosWinService.startAppiumServer(4723);
        assertEquals(3, iosWinRunner.commands.size());
        assertTrue(iosWinRunner.commands.stream().allMatch(cmd -> "cmd".equals(cmd.get(0)) && "/c".equals(cmd.get(1))));
        assertTrue(iosWinRunner.startedCommands.getFirst().get(2).endsWith("appium.cmd"));

        Path macTools = Files.createDirectories(temp.resolve("ios-mac-tools"));
        String macNodeDir = "node/node-v" + INTERNAL.nodeLtsVersion() + "-darwin-arm64/bin";
        create(macTools.resolve(macNodeDir), "npm");
        create(macTools.resolve("appium/node_modules/.bin"), "appium");
        FakeRunner iosMacRunner = new FakeRunner();
        McpMobileToolchainService iosMacService = new McpMobileToolchainService(
                iosMacRunner, Map.of("PATH", ""), macTools, "Mac OS X", "aarch64");
        iosMacService.ensureAppium("iOS");
        assertEquals(4, iosMacRunner.commands.size());
        assertTrue(iosMacRunner.commands.stream().anyMatch(cmd -> cmd.contains("appium-xcuitest-driver@" + INTERNAL.appiumXcuitestDriverVersion())));
    }

    @Test
    void systemImageSelectionEnforcesApi36CeilingAndPrefers4KbGoogleApis() {
        String catalog = """
                Installed packages:
                  Path | Version | Description
                Available Packages:
                  system-images;android-37;google_apis;x86_64 | 1 | Android 17 Preview
                  system-images;android-36.1;google_apis_ps16k;x86_64 | 2 | Google APIs 16KB
                  system-images;android-36.1;google_apis;x86_64 | 3 | Google APIs
                  system-images;android-36;google_apis;arm64-v8a | 7 | ARM64 Google APIs
                """;
        assertEquals(Optional.of("system-images;android-36.1;google_apis;x86_64"),
                McpMobileToolchainService.selectRecommendedSystemImage(catalog, "x86_64"));

        McpMobileToolchainService service = new McpMobileToolchainService(new FakeRunner(),
                Map.of(), temp.resolve("cap-tools"), "Linux", "amd64");
        McpAndroidEmulatorProposal capped = service.defaultAndroidProposal("", 37, "", "", "", 0, 0);
        assertEquals(36, capped.apiLevel());
        assertTrue(capped.sdkPackages().contains("platforms;android-36"));
        assertFalse(capped.sdkPackages().contains("platforms;android-37"));
    }

    @Test
    void macosFinderDiscoveryFindsSemverCmdlineToolsNvmAndPopulatesUtf8WithoutOverwritingExplicitEnv()
            throws Exception {
        Path fakeHome = Files.createDirectories(temp.resolve("mac-home"));
        Path sdk = Files.createDirectories(fakeHome.resolve("Library/Android/sdk"));
        create(sdk.resolve("platform-tools"), "adb");
        create(sdk.resolve("emulator"), "emulator");
        Path cmd9 = createAndReturn(sdk.resolve("cmdline-tools/9.0/bin"), "sdkmanager");
        Path cmd19 = createAndReturn(sdk.resolve("cmdline-tools/19.0/bin"), "sdkmanager");
        create(sdk.resolve("cmdline-tools/19.0/bin"), "avdmanager");

        Path nvm18 = createAndReturn(fakeHome.resolve(".nvm/versions/node/v18.20.0/bin"), "node");
        Path nvm22 = createAndReturn(fakeHome.resolve(".nvm/versions/node/v22.14.0/bin"), "node");
        create(fakeHome.resolve(".nvm/versions/node/v22.14.0/bin"), "npm");
        create(fakeHome.resolve(".nvm/versions/node/v22.14.0/bin"), "appium");

        FakeRunner runner = new FakeRunner();
        runner.appiumPluginOutput = "inspector\n";
        runner.appiumVersionOutput = INTERNAL.appiumServerVersion() + "\n";

        Path emptyPath = Files.createDirectories(temp.resolve("stripped-bin"));
        McpMobileToolchainService macService = new McpMobileToolchainService(
                runner, Map.of("PATH", emptyPath.toString(), "HOME", fakeHome.toString()),
                temp.resolve("mac-tools"), "Mac OS X", "aarch64", fakeHome);
        McpMobileToolchainStatus status = macService.status("Android");

        assertEquals(sdk, status.androidSdkRoot());
        assertEquals(cmd19.toAbsolutePath().normalize().toString(),
                diagnostic(status, "android-sdkmanager").detectedPath());
        assertFalse(diagnostic(status, "android-sdkmanager").detectedPath().equals(cmd9.toString()));
        assertEquals(nvm22.toAbsolutePath().normalize().toString(), diagnostic(status, "node").detectedPath());
        assertFalse(diagnostic(status, "node").detectedPath().equals(nvm18.toString()));

        Map<String, String> env = macService.mergedEnvironment(Map.of());
        assertEquals(sdk.toString(), env.get("ANDROID_HOME"));
        assertEquals(sdk.toString(), env.get("ANDROID_SDK_ROOT"));
        assertEquals("en_US.UTF-8", env.get("LANG"));
        assertEquals("en_US.UTF-8", env.get("LC_ALL"));

        // cmdline-tools/latest/bin takes priority over 19.0/bin when present
        Path latestSdkMgr = createAndReturn(sdk.resolve("cmdline-tools/latest/bin"), "sdkmanager");
        McpMobileToolchainStatus latestStatus = macService.status("Android");
        assertEquals(latestSdkMgr.toAbsolutePath().normalize().toString(),
                diagnostic(latestStatus, "android-sdkmanager").detectedPath());

        // Explicit user env vars are never overwritten
        McpMobileToolchainService explicitService = new McpMobileToolchainService(
                runner,
                Map.of("PATH", "/usr/bin:/bin", "ANDROID_HOME", "/custom/sdk",
                        "LANG", "C.UTF-8", "LC_ALL", "C.UTF-8"),
                temp.resolve("explicit-tools"), "Mac OS X", "aarch64", fakeHome);
        Map<String, String> explicitEnv = explicitService.mergedEnvironment(Map.of());
        assertEquals("/custom/sdk", explicitEnv.get("ANDROID_HOME"));
        assertEquals("/custom/sdk", explicitEnv.get("ANDROID_SDK_ROOT"));
        assertEquals("C.UTF-8", explicitEnv.get("LANG"));
        assertEquals("C.UTF-8", explicitEnv.get("LC_ALL"));
    }

    private static Path createAndReturn(Path directory, String fileName) throws Exception {
        Files.createDirectories(directory);
        return Files.writeString(directory.resolve(fileName), "");
    }

    private static String windowsNodeArchive() {
        return "node/node-v" + INTERNAL.nodeLtsVersion() + "-win-x64";
    }

    private static void create(Path directory, String fileName) throws Exception {
        Files.createDirectories(directory);
        Files.writeString(directory.resolve(fileName), "");
    }

    private static McpMobileToolchainDiagnostic diagnostic(McpMobileToolchainStatus status, String dependencyId) {
        return status.diagnostics().stream()
                .filter(diagnostic -> dependencyId.equals(diagnostic.dependencyId()))
                .findFirst()
                .orElseThrow();
    }

    private static final class FakeRunner implements McpProcessRunner {
        private String adbOutput = "";
        private String emulatorOutput = "";
        private String appiumPluginOutput = "";
        private String appiumVersionOutput = "";
        private final List<List<String>> commands = new ArrayList<>();
        private final List<List<String>> startedCommands = new ArrayList<>();
        private final List<Path> workingDirectories = new ArrayList<>();

        @Override
        public ProcessResult run(
                List<String> command,
                Path workingDirectory,
                Map<String, String> environment,
                Duration timeout) {
            commands.add(command);
            workingDirectories.add(workingDirectory);
            String joined = String.join(" ", command);
            if (joined.contains("adb") && joined.contains("devices")) {
                return new ProcessResult(0, adbOutput, "", false);
            }
            if (joined.contains("emulator") && joined.contains("-list-avds")) {
                return new ProcessResult(0, emulatorOutput, "", false);
            }
            if (joined.contains("plugin") && joined.contains("list")) {
                return new ProcessResult(0, appiumPluginOutput, "", false);
            }
            if (joined.contains("appium") && joined.contains("--version")) {
                return new ProcessResult(0, appiumVersionOutput, "", false);
            }
            return new ProcessResult(0, "", "", false);
        }

        @Override
        public Process start(List<String> command, Path workingDirectory, Map<String, String> environment) {
            startedCommands.add(command);
            return org.mockito.Mockito.mock(Process.class);
        }
    }
}
