package com.shaft.infrastructure;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AndroidLifecycleServiceTest {
    @Test
    void emulatorRunsUnderAnEightGigabyteCgroupCapOnLinuxByDefault() {
        assertEquals(List.of("systemd-run", "--user", "--scope", "--quiet", "-p", "MemoryMax=8G",
                        "-p", "MemorySwapMax=0"),
                AndroidLifecycleService.memoryCapPrefix("Linux", null, Optional.of("systemd-run")));
    }

    @Test
    void emulatorMemoryCapIsConfigurableAndCanBeDisabled() {
        assertEquals("MemoryMax=12G", AndroidLifecycleService.memoryCapPrefix("Linux", " 12 ",
                Optional.of("systemd-run")).get(5));
        assertEquals("MemoryMax=8G", AndroidLifecycleService.memoryCapPrefix("Linux", "not-a-number",
                Optional.of("systemd-run")).get(5));
        assertTrue(AndroidLifecycleService.memoryCapPrefix("Linux", "0", Optional.of("systemd-run")).isEmpty());
    }

    @Test
    void memoryCapAndEmulatorFlagsScaleForHeadedAndHighDpiAvds() {
        assertEquals("MemoryMax=8G", AndroidLifecycleService.memoryCapPrefix(
                "Linux", null, Optional.of("systemd-run"), true, false).get(5));
        assertEquals("MemoryMax=10G", AndroidLifecycleService.memoryCapPrefix(
                "Linux", null, Optional.of("systemd-run"), false, false).get(5));
        assertEquals("MemoryMax=10G", AndroidLifecycleService.memoryCapPrefix(
                "Linux", null, Optional.of("systemd-run"), true, true).get(5));
        assertEquals("MemoryMax=12G", AndroidLifecycleService.memoryCapPrefix(
                "Linux", "12", Optional.of("systemd-run"), false, true).get(5));

        List<String> linuxHeaded = EmulatorBoot.emulatorCommand("emulator", "Pixel", 5554, 4096, 2,
                false, false, "Linux", Map.of("DISPLAY", ":0"));
        assertFalse(linuxHeaded.contains("-no-window"));
        assertTrue(linuxHeaded.contains("-no-audio"));
        assertTrue(linuxHeaded.contains("-no-boot-anim"));
        assertEquals("swiftshader_indirect", linuxHeaded.get(linuxHeaded.indexOf("-gpu") + 1));

        List<String> linuxNoDisplay = EmulatorBoot.emulatorCommand("emulator", "Pixel", 5554, 4096, 2,
                false, false, "Linux", Map.of());
        assertTrue(linuxNoDisplay.contains("-no-window"));
        assertEquals("swiftshader_indirect", linuxNoDisplay.get(linuxNoDisplay.indexOf("-gpu") + 1));

        List<String> macHeaded = EmulatorBoot.emulatorCommand("emulator", "Pixel", 5554, 4096, 2,
                false, false, "Mac OS X", Map.of());
        assertFalse(macHeaded.contains("-no-window"));
        assertEquals("auto", macHeaded.get(macHeaded.indexOf("-gpu") + 1));
    }

    @Test
    void coldBootFlagsFollowACapKillOrASnapshotWedge() {
        assertFalse(EmulatorBoot.coldBootAfterCapKill(true, false));
        assertFalse(EmulatorBoot.coldBootAfterCapKill(true, true));
        assertFalse(EmulatorBoot.coldBootAfterCapKill(false, false));
        assertTrue(EmulatorBoot.coldBootAfterCapKill(false, true));
        assertFalse(EmulatorBoot.snapshotOrRendererWedge(null));
        assertFalse(EmulatorBoot.snapshotOrRendererWedge("   "));
        assertFalse(EmulatorBoot.snapshotOrRendererWedge("device offline"));
        assertTrue(EmulatorBoot.snapshotOrRendererWedge("snapshot failed to load"));
        assertTrue(EmulatorBoot.snapshotOrRendererWedge("renderer configured differently"));
        List<String> warm = EmulatorBoot.emulatorCommand("emulator", "Pixel", 5554, 2048, 2, false);
        List<String> cold = EmulatorBoot.emulatorCommand("emulator", "Pixel", 5554, 2048, 2, true);
        assertFalse(warm.contains("-no-snapshot-load"));
        assertTrue(warm.contains("-no-snapshot-save"));
        assertEquals("Pixel", warm.get(warm.indexOf("-avd") + 1));
        assertEquals("5554", warm.get(warm.indexOf("-port") + 1));
        assertTrue(cold.contains("-no-snapshot-load"));
        assertTrue(cold.contains("-no-snapshot-save"));
    }

    @Test
    void emulatorMemoryCapIsSkippedOffLinuxOrWithoutASystemdUserManager() {
        assertTrue(AndroidLifecycleService.memoryCapPrefix("Mac OS X", null, Optional.of("systemd-run")).isEmpty());
        assertTrue(AndroidLifecycleService.memoryCapPrefix("Windows 11", null, Optional.of("systemd-run")).isEmpty());
        assertTrue(AndroidLifecycleService.memoryCapPrefix("Linux", null, Optional.empty()).isEmpty());
    }

    @Test
    void linkedRuntimeStateAncestorStartsNoProcess(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        Path state = fixture.paths().state();
        Path actualState = temp.resolve("actual-state");
        if (Files.exists(state)) Files.move(state, actualState);
        else Files.createDirectories(actualState);
        try {
            Files.createSymbolicLink(state, actualState);
        } catch (UnsupportedOperationException | IOException unsupported) {
            org.junit.jupiter.api.Assumptions.abort("Directory links unavailable: " + unsupported.getMessage());
        }
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());

        assertThrows(IOException.class,
                () -> lifecycle.start(fixture.plan(), fixture.approval(), fixture.options()));
        assertTrue(runtime.commands.isEmpty());
    }

    @Test
    void fullyStaleLeaseIsReplacedButPartialLeaseIsRejectedWithoutKillingSurvivor(@TempDir Path temp)
            throws Exception {
        Fixture staleFixture = installed(temp.resolve("stale"));
        RecordingRuntime staleRuntime = new RecordingRuntime();
        AndroidLifecycleService staleLifecycle = new AndroidLifecycleService(staleFixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, staleFixture.request(), staleFixture.operations(), staleRuntime,
                new RecordingHealth());
        staleLifecycle.start(staleFixture.plan(), staleFixture.approval(), staleFixture.options());
        staleRuntime.setAllAlive(false);

        ManagedEnvironment replacement = staleLifecycle.start(staleFixture.plan(), staleFixture.approval(),
                staleFixture.options());

        assertEquals(4, staleRuntime.commands.size());
        replacement.close();

        Fixture partialFixture = installed(temp.resolve("partial"));
        RecordingRuntime partialRuntime = new RecordingRuntime();
        AndroidLifecycleService partialLifecycle = new AndroidLifecycleService(partialFixture.paths(),
                SetupPlatform.LINUX, SetupArchitecture.X64, partialFixture.request(), partialFixture.operations(),
                partialRuntime, new RecordingHealth());
        ManagedEnvironment partial = partialLifecycle.start(partialFixture.plan(), partialFixture.approval(),
                partialFixture.options());
        partialRuntime.setAlive("appium", false);

        IOException failure = assertThrows(IOException.class, () -> partialLifecycle.start(partialFixture.plan(),
                partialFixture.approval(), partialFixture.options()));

        assertTrue(failure.getMessage().contains("partially alive"));
        assertEquals(2, partialRuntime.commands.size());
        assertTrue(partialRuntime.process("emulator").isAlive());
        assertTrue(partialRuntime.stopped.isEmpty());
        partialRuntime.setAlive("appium", true);
        partial.close();
    }

    @Test
    void capKillColdBootsAfterStoppingLeftoverAppiumAndASnapshotWedgeRetriesOnce(@TempDir Path temp)
            throws Exception {
        assertEquals("pressure-or-wedge", EmulatorBoot.RECYCLE_CADENCE);

        Fixture capFixture = installed(temp.resolve("cap"));
        RecordingRuntime capRuntime = new RecordingRuntime();
        AndroidLifecycleService capLifecycle = new AndroidLifecycleService(capFixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, capFixture.request(), capFixture.operations(), capRuntime, new RecordingHealth());
        capLifecycle.start(capFixture.plan(), capFixture.approval(), capFixture.options());
        capRuntime.setAlive("emulator", false);

        ManagedEnvironment cold = capLifecycle.start(capFixture.plan(), capFixture.approval(), capFixture.options());

        assertFalse(capRuntime.commands.get(0).contains("-no-snapshot-load"));
        assertTrue(capRuntime.commands.get(2).contains("-no-snapshot-load"));
        assertTrue(capRuntime.stopped.contains("appium"));
        cold.close();

        Fixture wedgeFixture = installed(temp.resolve("wedge"));
        RecordingRuntime wedgeRuntime = new RecordingRuntime();
        RecordingHealth wedgeHealth = new RecordingHealth();
        wedgeHealth.failEmulatorOnce = "snapshot failed to load under a different renderer";
        AndroidLifecycleService wedgeLifecycle = new AndroidLifecycleService(wedgeFixture.paths(),
                SetupPlatform.LINUX, SetupArchitecture.X64, wedgeFixture.request(), wedgeFixture.operations(),
                wedgeRuntime, wedgeHealth);

        ManagedEnvironment recovered = wedgeLifecycle.start(wedgeFixture.plan(), wedgeFixture.approval(),
                wedgeFixture.options());

        assertEquals(3, wedgeRuntime.commands.size());
        assertFalse(wedgeRuntime.commands.get(0).contains("-no-snapshot-load"));
        assertTrue(wedgeRuntime.commands.get(1).contains("-no-snapshot-load"));
        recovered.close();

        Fixture otherFixture = installed(temp.resolve("other"));
        RecordingRuntime otherRuntime = new RecordingRuntime();
        RecordingHealth otherHealth = new RecordingHealth();
        otherHealth.failEmulatorOnce = null;
        otherHealth.failEmulatorMessage = "device offline";
        AndroidLifecycleService otherLifecycle = new AndroidLifecycleService(otherFixture.paths(),
                SetupPlatform.LINUX, SetupArchitecture.X64, otherFixture.request(), otherFixture.operations(),
                otherRuntime, otherHealth);

        IOException offline = assertThrows(IOException.class, () -> otherLifecycle.start(otherFixture.plan(),
                otherFixture.approval(), otherFixture.options()));

        assertTrue(offline.getMessage().contains("device offline"));
        assertEquals(1, otherRuntime.commands.size());
        assertFalse(otherRuntime.commands.get(0).contains("-no-snapshot-load"));
    }

    @Test
    void shutdownSharesOneDeadlineAcrossAppiumAndEmulator(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        runtime.stopDelays.put("appium", Duration.ofMillis(100));
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        SetupOptions options = fixture.options().withTimeouts(Duration.ofSeconds(5), Duration.ofMillis(500));
        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), options);

        environment.close();

        assertTrue(runtime.stopTimeouts.get("emulator").compareTo(runtime.stopTimeouts.get("appium")) < 0);
    }

    @Test
    void stopReleasesALiveLeaseAndLogsNameBothRoles(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());

        String logs = lifecycle.logs();
        assertTrue(lifecycle.emulatorLog().startsWith(fixture.paths().state()));
        assertTrue(lifecycle.appiumLog().startsWith(fixture.paths().state()));
        assertFalse(lifecycle.emulatorLog().equals(lifecycle.appiumLog()));
        assertTrue(logs.contains("== emulator ==" + System.lineSeparator() + Files.readString(lifecycle.emulatorLog())));
        assertTrue(logs.contains("== appium ==" + System.lineSeparator() + Files.readString(lifecycle.appiumLog())));

        assertTrue(lifecycle.stop(fixture.options().shutdownTimeout()));
        assertEquals(List.of("appium", "emulator"), runtime.stopped);
        assertFalse(Files.exists(fixture.paths().state().resolve("mobile-android-runtime.json")));
        assertEquals("", lifecycle.logs());
        assertFalse(lifecycle.stop(fixture.options().shutdownTimeout()));
        environment.close();
    }

    @Test
    void stopDropsAFullyDeadLeaseWithoutSignalingProcesses(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());
        runtime.setAllAlive(false);

        assertFalse(lifecycle.stop(fixture.options().shutdownTimeout()));

        assertTrue(runtime.stopped.isEmpty());
        assertFalse(Files.exists(fixture.paths().state().resolve("mobile-android-runtime.json")));
        environment.close();
    }

    @Test
    void stopRefusesAPartiallyAliveLease(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());
        runtime.setAlive("emulator", false);

        IOException failure = assertThrows(IOException.class,
                () -> lifecycle.stop(fixture.options().shutdownTimeout()));

        assertTrue(failure.getMessage().contains("partially alive"));
        assertTrue(runtime.stopped.isEmpty());
        assertTrue(runtime.process("appium").isAlive());
        assertTrue(Files.isRegularFile(fixture.paths().state().resolve("mobile-android-runtime.json")));
        runtime.setAlive("emulator", true);
        environment.close();
    }

    @Test
    void startRejectsACompatibleLeaseWhenReuseIsDisabled(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment running = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());

        IOException failure = assertThrows(IOException.class, () -> lifecycle.start(fixture.plan(), fixture.approval(),
                fixture.options().withReuseOwnedProcesses(false)));

        assertTrue(failure.getMessage().contains("reuse is disabled"));
        assertEquals(2, runtime.commands.size());
        assertTrue(runtime.stopped.isEmpty());
        running.close();
    }

    @Test
    void startRejectsALeaseThatDoesNotMatchTheReviewedPlan(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment running = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());
        AndroidSetupRequest otherRequest = new AndroidSetupRequest(36, "pixel_8", "google_apis", "x86_64",
                "other_avd", 4096, 2, 4823);
        ReadyOperations otherOperations = new ReadyOperations();
        SetupPlan otherPlan = AndroidSetupPlanner.plan(SetupPlatform.LINUX, SetupArchitecture.X64,
                SetupMode.MANAGED, otherRequest);
        SetupOptions otherOptions = SetupOptions.defaults(SetupProfile.MOBILE_ANDROID, fixture.paths())
                .withMode(SetupMode.MANAGED).withTimeouts(Duration.ofSeconds(5), Duration.ofSeconds(5));
        new AndroidSetupService(fixture.paths(), SetupPlatform.LINUX, SetupArchitecture.X64, otherRequest,
                otherOperations, false).install(otherPlan, approval(otherPlan));
        AndroidLifecycleService otherLifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, otherRequest, otherOperations, runtime, new RecordingHealth());

        IOException failure = assertThrows(IOException.class,
                () -> otherLifecycle.start(otherPlan, approval(otherPlan), otherOptions));

        assertTrue(failure.getMessage().contains("does not match the reviewed plan"));
        assertEquals(2, runtime.commands.size());
        running.close();
    }

    @Test
    void startRejectsForeignProfileHostAndExternalMode(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());

        IllegalArgumentException profile = assertThrows(IllegalArgumentException.class, () -> lifecycle.start(
                fixture.plan(), fixture.approval(), fixture.options().withProfile(SetupProfile.REPORT_PORTAL)));
        assertTrue(profile.getMessage().contains("MOBILE_ANDROID"));

        SetupPlan windows = AndroidSetupPlanner.plan(SetupPlatform.WINDOWS, SetupArchitecture.X64,
                SetupMode.MANAGED, fixture.request());
        IllegalArgumentException host = assertThrows(IllegalArgumentException.class,
                () -> lifecycle.start(windows, approval(windows), fixture.options()));
        assertTrue(host.getMessage().contains("does not match this host"));

        IllegalArgumentException external = assertThrows(IllegalArgumentException.class, () -> lifecycle.start(
                fixture.plan(), fixture.approval(), fixture.options().withMode(SetupMode.EXTERNAL)));
        assertTrue(external.getMessage().contains("External"));
        assertTrue(runtime.commands.isEmpty());
    }

    @Test
    void startRejectsAnInvalidReceiptAMismatchedReceiptAndAnUnreadyTarget(@TempDir Path temp) throws Exception {
        Fixture invalid = installed(temp.resolve("invalid"));
        RecordingRuntime invalidRuntime = new RecordingRuntime();
        AndroidLifecycleService invalidLifecycle = new AndroidLifecycleService(invalid.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, invalid.request(), invalid.operations(), invalidRuntime, new RecordingHealth());
        Files.writeString(invalid.paths().receipts().resolve("mobile-android.json"), "{");

        IOException invalidFailure = assertThrows(IOException.class,
                () -> invalidLifecycle.start(invalid.plan(), invalid.approval(), invalid.options()));

        assertTrue(invalidFailure.getMessage().contains("invalid"));
        assertTrue(invalidRuntime.commands.isEmpty());

        Fixture mismatch = installed(temp.resolve("mismatch"));
        RecordingRuntime mismatchRuntime = new RecordingRuntime();
        AndroidLifecycleService mismatchLifecycle = new AndroidLifecycleService(mismatch.paths(),
                SetupPlatform.LINUX, SetupArchitecture.X64, mismatch.request(), mismatch.operations(),
                mismatchRuntime, new RecordingHealth());
        Path receipt = mismatch.paths().receipts().resolve("mobile-android.json");
        String original = Files.readString(receipt);
        assertTrue(original.contains(mismatch.plan().digest()));
        Files.writeString(receipt, original.replace(mismatch.plan().digest(), "sha256:" + "0".repeat(64)));

        IOException mismatchFailure = assertThrows(IOException.class,
                () -> mismatchLifecycle.start(mismatch.plan(), mismatch.approval(), mismatch.options()));

        assertTrue(mismatchFailure.getMessage().contains("does not match the reviewed plan"));
        assertTrue(mismatchRuntime.commands.isEmpty());

        Fixture blocked = installed(temp.resolve("blocked"));
        RecordingRuntime blockedRuntime = new RecordingRuntime();
        blocked.operations().blockedTarget = SetupTarget.ANDROID_SDK;
        AndroidLifecycleService blockedLifecycle = new AndroidLifecycleService(blocked.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, blocked.request(), blocked.operations(), blockedRuntime, new RecordingHealth());

        IOException blockedFailure = assertThrows(IOException.class,
                () -> blockedLifecycle.start(blocked.plan(), blocked.approval(), blocked.options()));

        assertTrue(blockedFailure.getMessage().contains("ANDROID_SDK is not ready: blocked"));
        assertTrue(blockedRuntime.commands.isEmpty());
    }

    @Test
    void logsRejectAnUnreadableLeaseAndALeaseForADifferentAvd(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());
        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());
        Path lease = fixture.paths().state().resolve("mobile-android-runtime.json");
        String original = Files.readString(lease);
        Files.writeString(lease, "{");

        IOException invalid = assertThrows(IOException.class, lifecycle::logs);
        assertTrue(invalid.getMessage().contains("lease is invalid"));

        assertTrue(original.contains(fixture.request().avdName()));
        Files.writeString(lease, original.replace(fixture.request().avdName(), "other_avd"));
        IOException mismatch = assertThrows(IOException.class, lifecycle::logs);
        assertTrue(mismatch.getMessage().contains("does not match the requested AVD"));

        Files.writeString(lease, original);
        environment.close();
    }

    @Test
    void leaseRoundTripReusesProcessesAndStopsOnlyAfterFinalRelease(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        RecordingHealth health = new RecordingHealth();
        AndroidLifecycleService firstLifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, health);
        ManagedEnvironment first = firstLifecycle.start(fixture.plan(), fixture.approval(), fixture.options());
        AndroidLifecycleService secondLifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, health);

        ManagedEnvironment second = secondLifecycle.start(fixture.plan(), fixture.approval(), fixture.options());

        assertEquals(2, runtime.commands.size());
        assertEquals(4, health.events.size());
        first.close();
        assertTrue(runtime.stopped.isEmpty());
        assertTrue(Files.isRegularFile(fixture.paths().state().resolve("mobile-android-runtime.json")));

        second.close();

        assertEquals(List.of("appium", "emulator"), runtime.stopped);
        assertFalse(Files.exists(fixture.paths().state().resolve("mobile-android-runtime.json")));
    }

    @ParameterizedTest
    @ValueSource(ints = {5554, 5555})
    void occupiedEmulatorPortStartsNoProcess(int occupiedPort, @TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, new RecordingHealth());

        try (ServerSocket occupied = new ServerSocket()) {
            occupied.bind(new InetSocketAddress("127.0.0.1", occupiedPort));

            IOException failure = assertThrows(IOException.class,
                    () -> lifecycle.start(fixture.plan(), fixture.approval(), fixture.options()));

            assertTrue(failure.getMessage().contains(Integer.toString(occupiedPort)));
            assertTrue(runtime.commands.isEmpty());
        }
    }

    @Test
    void startsFullyBootedEmulatorBeforeLocalAppiumAndCloseStopsOwnedTree(@TempDir Path temp) throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        RecordingHealth health = new RecordingHealth();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, health);

        ManagedEnvironment environment = lifecycle.start(fixture.plan(), fixture.approval(), fixture.options());

        assertEquals(2, runtime.commands.size());
        assertTrue(runtime.commands.get(0).contains("-avd"));
        assertTrue(runtime.commands.get(0).contains(fixture.request().avdName()));
        assertTrue(runtime.commands.get(1).getFirst().replace('\\', '/').endsWith("/linux-x64/bin/node"));
        assertTrue(runtime.commands.get(1).containsAll(List.of("--address", "127.0.0.1", "--port", "4823")));
        assertFalse(runtime.commands.get(1).contains("--relaxed-security"));
        assertEquals(List.of("emulator:emulator-5554", "appium:http://127.0.0.1:4823/"), health.events);
        assertEquals(URI.create("http://127.0.0.1:4823/"), environment.endpoint().orElseThrow());
        assertEquals(fixture.plan().digest(), environment.receipt().planDigest());
        assertTrue(Files.isRegularFile(fixture.paths().state().resolve("mobile-android-runtime.json")));

        environment.close();

        assertEquals(List.of("appium", "emulator"), runtime.stopped);
        assertFalse(Files.exists(fixture.paths().state().resolve("mobile-android-runtime.json")));
    }

    @Test
    void appiumReadinessFailureCleansOnlyProcessesStartedByThisCallAndRetainsLogs(@TempDir Path temp)
            throws Exception {
        Fixture fixture = installed(temp);
        RecordingRuntime runtime = new RecordingRuntime();
        RecordingHealth health = new RecordingHealth();
        health.failAppium = true;
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(fixture.paths(), SetupPlatform.LINUX,
                SetupArchitecture.X64, fixture.request(), fixture.operations(), runtime, health);

        IOException failure = assertThrows(IOException.class,
                () -> lifecycle.start(fixture.plan(), fixture.approval(), fixture.options()));

        assertTrue(failure.getMessage().contains("Appium readiness"));
        assertEquals(List.of("appium", "emulator"), runtime.stopped);
        assertFalse(Files.exists(fixture.paths().state().resolve("mobile-android-runtime.json")));
        assertTrue(Files.isDirectory(fixture.paths().state().resolve("logs")));
    }

    @Test
    void missingCompatibleInstallReceiptStartsNoProcess(@TempDir Path temp) {
        ShaftCachePaths paths = paths(temp);
        AndroidSetupRequest request = request();
        ReadyOperations operations = new ReadyOperations();
        RecordingRuntime runtime = new RecordingRuntime();
        AndroidLifecycleService lifecycle = new AndroidLifecycleService(paths, SetupPlatform.LINUX,
                SetupArchitecture.X64, request, operations, runtime, new RecordingHealth());
        SetupPlan plan = AndroidSetupPlanner.plan(SetupPlatform.LINUX, SetupArchitecture.X64,
                SetupMode.MANAGED, request);
        SetupOptions options = SetupOptions.defaults(SetupProfile.MOBILE_ANDROID, paths)
                .withMode(SetupMode.MANAGED);

        assertThrows(IOException.class, () -> lifecycle.start(plan, approval(plan), options));
        assertTrue(runtime.commands.isEmpty());
        assertFalse(Files.exists(paths.state()));
    }

    private static Fixture installed(Path temp) throws Exception {
        ShaftCachePaths paths = paths(temp);
        AndroidSetupRequest request = request();
        ReadyOperations operations = new ReadyOperations();
        SetupPlan plan = AndroidSetupPlanner.plan(SetupPlatform.LINUX, SetupArchitecture.X64,
                SetupMode.MANAGED, request);
        SetupOptions options = SetupOptions.defaults(SetupProfile.MOBILE_ANDROID, paths)
                .withMode(SetupMode.MANAGED).withTimeouts(Duration.ofSeconds(5), Duration.ofSeconds(5));
        new AndroidSetupService(paths, SetupPlatform.LINUX, SetupArchitecture.X64, request, operations, false)
                .install(plan, approval(plan));
        return new Fixture(paths, request, operations, plan, approval(plan), options);
    }

    private static SetupApproval approval(SetupPlan plan) {
        return new SetupApproval(plan.digest(), Instant.EPOCH, Set.of(AndroidSetupPlanner.ANDROID_SDK_LICENSE));
    }

    private static AndroidSetupRequest request() {
        return new AndroidSetupRequest(36, "pixel_8", "google_apis", "x86_64", "runtime_avd",
                4096, 2, 4823);
    }

    private static ShaftCachePaths paths(Path temp) {
        Path cache = temp.resolve("cache").toAbsolutePath();
        Path data = temp.resolve("data").toAbsolutePath();
        return new ShaftCachePaths(cache, data, cache.resolve("downloads"), data.resolve("tools"),
                data.resolve("state"), data.resolve("receipts"));
    }

    private record Fixture(ShaftCachePaths paths, AndroidSetupRequest request, ReadyOperations operations,
                           SetupPlan plan, SetupApproval approval, SetupOptions options) { }

    private static final class ReadyOperations implements AndroidToolchainOperations {
        private SetupTarget blockedTarget;

        @Override public void preflight(List<SetupAction> actions, boolean offline) { }
        @Override public void install(SetupAction action) { }
        @Override public SetupStatus status(SetupAction action) {
            if (action.target() == blockedTarget) {
                return new SetupStatus(action.target(), SetupReadiness.MISSING, "", "blocked");
            }
            return new SetupStatus(action.target(), SetupReadiness.READY, action.version(), "ready");
        }
    }

    private static final class RecordingRuntime implements AndroidRuntimeController {
        private final List<List<String>> commands = new ArrayList<>();
        private final List<String> stopped = new ArrayList<>();
        private final List<FakeProcess> processes = new ArrayList<>();
        private final Map<String, Duration> stopDelays = new LinkedHashMap<>();
        private final Map<String, Duration> stopTimeouts = new LinkedHashMap<>();
        private long nextPid = 100;

        @Override
        public AndroidOwnedProcess start(String role, List<String> command, Path workingDirectory,
                                         Map<String, String> environment, Set<String> removedEnvironment,
                                         Path log) throws IOException {
            commands.add(List.copyOf(command));
            Files.createDirectories(log.getParent());
            Files.writeString(log, role + " log");
            FakeProcess process = new FakeProcess(role, nextPid++, stopped, stopDelays, stopTimeouts);
            processes.add(process);
            return process;
        }

        @Override
        public Optional<AndroidOwnedProcess> find(long pid, Instant startInstant, String commandIdentity) {
            return processes.stream()
                    .filter(process -> process.isAlive() && process.pid() == pid
                            && process.startInstant().equals(startInstant)
                            && process.commandIdentity().equals(commandIdentity))
                    .map(process -> (AndroidOwnedProcess) process)
                    .findFirst();
        }

        private FakeProcess process(String role) {
            return processes.stream().filter(process -> process.role.equals(role)).reduce((first, second) -> second)
                    .orElseThrow();
        }

        private void setAlive(String role, boolean alive) {
            process(role).alive = alive;
        }

        private void setAllAlive(boolean alive) {
            processes.forEach(process -> process.alive = alive);
        }
    }

    private static final class FakeProcess implements AndroidOwnedProcess {
        private final String role;
        private final long pid;
        private final List<String> stopped;
        private final Map<String, Duration> stopDelays;
        private final Map<String, Duration> stopTimeouts;
        private final Instant start = Instant.ofEpochSecond(100);
        private boolean alive = true;

        private FakeProcess(String role, long pid, List<String> stopped, Map<String, Duration> stopDelays,
                            Map<String, Duration> stopTimeouts) {
            this.role = role;
            this.pid = pid;
            this.stopped = stopped;
            this.stopDelays = stopDelays;
            this.stopTimeouts = stopTimeouts;
        }

        @Override public long pid() { return pid; }
        @Override public Instant startInstant() { return start; }
        @Override public String commandIdentity() { return role; }
        @Override public boolean isAlive() { return alive; }
        @Override
        public void stop(Duration timeout) throws IOException {
            stopTimeouts.put(role, timeout);
            Duration delay = stopDelays.getOrDefault(role, Duration.ZERO);
            try {
                Thread.sleep(delay);
            } catch (InterruptedException interrupted) {
                Thread.currentThread().interrupt();
                throw new IOException("Interrupted test process stop.", interrupted);
            }
            if (alive) {
                alive = false;
                stopped.add(role);
            }
        }
    }

    private static final class RecordingHealth implements AndroidRuntimeHealth {
        private final List<String> events = new ArrayList<>();
        private boolean failAppium;
        private String failEmulatorMessage;
        private String failEmulatorOnce;

        @Override
        public void awaitEmulator(String serial, AndroidRuntimeLayout layout, Map<String, String> environment,
                                  Duration timeout) throws IOException {
            events.add("emulator:" + serial);
            if (failEmulatorOnce != null) {
                String message = failEmulatorOnce;
                failEmulatorOnce = null;
                throw new IOException(message);
            }
            if (failEmulatorMessage != null) {
                throw new IOException(failEmulatorMessage);
            }
        }

        @Override
        public void awaitAppium(URI endpoint, Duration timeout) throws IOException {
            events.add("appium:" + endpoint);
            if (failAppium) throw new IOException("Appium readiness failed");
        }
    }
}
