package com.shaft.infrastructure;

import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/** Command-backed iOS Simulator boot/shutdown used only when SHAFT starts an exact UDID. */
final class SystemDesktopMobileDeviceController implements DesktopMobileDeviceController {
    private static final JsonMapper JSON = JsonMapper.builder().build();
    private static final Duration DEFAULT_SHUTTING_DOWN_TIMEOUT = Duration.ofSeconds(30);
    private static final long POLL_MILLIS = 200L;

    private final SetupPlatform platform;
    private final Path workingDirectory;
    private final AndroidCommandRunner runner;
    private final Duration shuttingDownTimeout;

    SystemDesktopMobileDeviceController(SetupPlan plan, ShaftCachePaths paths) {
        this(plan.platform(), Path.of(System.getProperty("user.dir")).toAbsolutePath().normalize(),
                AndroidCommandRunner.system(paths, plan.platform(), plan.architecture()));
    }

    SystemDesktopMobileDeviceController(SetupPlatform platform, Path workingDirectory,
                                        AndroidCommandRunner runner) {
        this(platform, workingDirectory, runner, DEFAULT_SHUTTING_DOWN_TIMEOUT);
    }

    SystemDesktopMobileDeviceController(SetupPlatform platform, Path workingDirectory,
                                        AndroidCommandRunner runner, Duration shuttingDownTimeout) {
        this.platform = java.util.Objects.requireNonNull(platform, "platform");
        this.workingDirectory = java.util.Objects.requireNonNull(workingDirectory, "workingDirectory");
        this.runner = java.util.Objects.requireNonNull(runner, "runner");
        this.shuttingDownTimeout = java.util.Objects.requireNonNull(shuttingDownTimeout, "shuttingDownTimeout");
    }

    AndroidCommandRunner runner() {
        return runner;
    }

    @Override
    public SimulatorState simulatorState(String udid) throws IOException {
        String state = rawSimulatorState(udid);
        if (state == null) {
            return SimulatorState.MISSING;
        }
        return "Booted".equalsIgnoreCase(state) ? SimulatorState.BOOTED : SimulatorState.SHUTDOWN;
    }

    private String rawSimulatorState(String udid) throws IOException {
        if (platform != SetupPlatform.MACOS) {
            throw new IOException("iOS Simulator lifecycle is available only on macOS.");
        }
        ReportingSetupService.ProcessResult result = run(java.util.List.of("xcrun", "simctl", "list", "devices",
                "--json"));
        if (result.exitCode() != 0) {
            throw new IOException("xcrun simctl could not enumerate Simulator devices.");
        }
        JsonNode tree = JSON.readTree(result.output());
        final String[] found = {null};
        tree.path("devices").forEach(runtime -> runtime.forEach(device -> {
            if (udid.equalsIgnoreCase(device.path("udid").asText())) {
                found[0] = device.path("state").asText("");
            }
        }));
        return found[0];
    }

    @Override
    public void bootSimulator(String udid) throws IOException {
        if (platform != SetupPlatform.MACOS) {
            throw new IOException("iOS Simulator lifecycle is available only on macOS.");
        }
        String currentState = awaitShuttingDownToFinish(udid);
        if ("Booted".equalsIgnoreCase(currentState)) {
            return;
        }
        ReportingSetupService.ProcessResult result = run(java.util.List.of("xcrun", "simctl", "boot", udid));
        if (result.exitCode() == 0) {
            return;
        }
        String output = result.output() == null ? "" : result.output();
        String lower = output.toLowerCase(Locale.ROOT);
        if (lower.contains("unable to boot device in current state: booted")) {
            return;
        }
        if (lower.contains("shutting down")) {
            awaitShuttingDownToFinish(udid);
            requireSuccess(run(java.util.List.of("xcrun", "simctl", "boot", udid)),
                    "Failed to boot iOS Simulator " + udid);
            return;
        }
        throw new IOException("Failed to boot iOS Simulator " + udid + ": " + output);
    }

    private String awaitShuttingDownToFinish(String udid) throws IOException {
        Instant deadline = Instant.now().plus(shuttingDownTimeout);
        String state = rawSimulatorState(udid);
        while ("Shutting Down".equalsIgnoreCase(state) && Instant.now().isBefore(deadline)) {
            long remaining = Duration.between(Instant.now(), deadline).toMillis();
            if (remaining <= 0) {
                break;
            }
            try {
                Thread.sleep(Math.min(POLL_MILLIS, remaining));
            } catch (InterruptedException interrupted) {
                Thread.currentThread().interrupt();
                throw new IOException("Interrupted while waiting for iOS Simulator shutdown to finish.", interrupted);
            }
            state = rawSimulatorState(udid);
        }
        if ("Shutting Down".equalsIgnoreCase(state)) {
            throw new IOException("iOS Simulator " + udid + " stayed in Shutting Down state.");
        }
        return state;
    }

    @Override
    public void shutdownSimulator(String udid) throws IOException {
        requireSuccess(run(java.util.List.of("xcrun", "simctl", "shutdown", udid)),
                "Failed to shut down SHAFT-booted iOS Simulator " + udid);
    }

    private ReportingSetupService.ProcessResult run(java.util.List<String> command) throws IOException {
        return runner.run(command, workingDirectory, Map.of(), Set.of(), null, null, Duration.ofSeconds(30));
    }

    private static void requireSuccess(ReportingSetupService.ProcessResult result, String message)
            throws IOException {
        if (result.exitCode() != 0) throw new IOException(message + ": " + result.output());
    }
}
