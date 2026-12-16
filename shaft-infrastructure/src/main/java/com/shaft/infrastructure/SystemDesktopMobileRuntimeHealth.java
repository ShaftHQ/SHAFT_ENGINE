package com.shaft.infrastructure;

import java.io.IOException;
import java.net.URI;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.Set;

final class SystemDesktopMobileRuntimeHealth implements DesktopMobileRuntimeHealth {
    private final SystemAndroidRuntimeHealth appium;
    private final DesktopMobileDeviceController devices;
    private final @Nullable AndroidCommandRunner simctlRunner;

    SystemDesktopMobileRuntimeHealth(ShaftCachePaths paths, SetupPlan plan,
                                     DesktopMobileDeviceController devices) {
        this(new SystemAndroidRuntimeHealth(paths, plan.platform(), plan.architecture()), devices,
                AndroidCommandRunner.system(paths, plan.platform(), plan.architecture()));
    }

    SystemDesktopMobileRuntimeHealth(SystemAndroidRuntimeHealth appium, DesktopMobileDeviceController devices) {
        this(appium, devices,
                devices instanceof SystemDesktopMobileDeviceController sys ? sys.runner() : null);
    }

    SystemDesktopMobileRuntimeHealth(SystemAndroidRuntimeHealth appium, DesktopMobileDeviceController devices,
                                     @Nullable AndroidCommandRunner simctlRunner) {
        this.appium = java.util.Objects.requireNonNull(appium, "appium");
        this.devices = java.util.Objects.requireNonNull(devices, "devices");
        this.simctlRunner = simctlRunner;
    }

    @Override
    public void awaitAppium(URI endpoint, Duration timeout) throws IOException {
        appium.awaitAppium(endpoint, timeout);
    }

    @Override
    public void awaitSimulator(String udid, Duration timeout) throws IOException {
        Instant deadline = Instant.now().plus(timeout);
        IOException last = new IOException("iOS Simulator did not become ready.");
        boolean bootstatusPassed = false;
        while (Instant.now().isBefore(deadline)) {
            try {
                if (devices.simulatorState(udid) != DesktopMobileDeviceController.SimulatorState.BOOTED) {
                    last = new IOException("iOS Simulator " + udid + " is not Booted.");
                } else if (simctlRunner == null) {
                    return;
                } else {
                    if (!bootstatusPassed) {
                        requireSimctl(udid, List.of("xcrun", "simctl", "bootstatus", udid, "-b"), deadline);
                        bootstatusPassed = true;
                    }
                    requireSimctl(udid, List.of("xcrun", "simctl", "spawn", udid, "launchctl", "print", "system"),
                            deadline);
                    return;
                }
            } catch (IOException notReady) {
                last = notReady;
            }
            long remaining = Duration.between(Instant.now(), deadline).toMillis();
            if (remaining <= 0) break;
            try {
                Thread.sleep(Math.min(200, remaining));
            } catch (InterruptedException interrupted) {
                Thread.currentThread().interrupt();
                throw new IOException("Interrupted while waiting for iOS Simulator readiness.", interrupted);
            }
        }
        throw new IOException("iOS Simulator readiness timed out for " + udid + '.', last);
    }

    private void requireSimctl(String udid, List<String> command, Instant deadline) throws IOException {
        Duration remaining = Duration.between(Instant.now(), deadline);
        Duration callTimeout = remaining.isNegative() || remaining.isZero()
                ? Duration.ofSeconds(1)
                : remaining.compareTo(Duration.ofSeconds(30)) > 0 ? Duration.ofSeconds(30) : remaining;
        ReportingSetupService.ProcessResult result = simctlRunner.run(
                command, Path.of("."), Map.of(), Set.of(), null, null, callTimeout);
        if (result.exitCode() != 0) {
            throw new IOException(String.join(" ", command) + " not ready for " + udid + ": " + result.output());
        }
    }
}
