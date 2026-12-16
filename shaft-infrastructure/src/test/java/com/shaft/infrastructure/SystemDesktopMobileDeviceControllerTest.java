package com.shaft.infrastructure;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SystemDesktopMobileDeviceControllerTest {

    @Test
    void bootSimulatorWaitsThroughShuttingDownAndTreatsAlreadyBootedAsSuccess(@TempDir Path temp) {
        AtomicInteger listCalls = new AtomicInteger();
        List<List<String>> commands = new ArrayList<>();
        AndroidCommandRunner runner = (command, workingDirectory, environment, removed, input, log, timeout) -> {
            commands.add(List.copyOf(command));
            if (command.contains("list")) {
                int call = listCalls.incrementAndGet();
                String state = call <= 2 ? "Shutting Down" : "Shutdown";
                return new ReportingSetupService.ProcessResult(0,
                        "{\"devices\":{\"SimRuntime.iOS-18-0\":[{\"udid\":\"UDID-1\",\"state\":\"" + state + "\"}]}}");
            }
            return new ReportingSetupService.ProcessResult(0, "");
        };
        SystemDesktopMobileDeviceController controller = new SystemDesktopMobileDeviceController(
                SetupPlatform.MACOS, temp, runner, Duration.ofSeconds(2));

        assertDoesNotThrow(() -> controller.bootSimulator("UDID-1"));
        assertTrue(listCalls.get() >= 3);
        assertTrue(commands.stream().anyMatch(cmd -> cmd.equals(List.of("xcrun", "simctl", "boot", "UDID-1"))));
    }

    @Test
    void bootSimulatorTreatsAlreadyBootedErrorAsIdempotentSuccess(@TempDir Path temp) {
        AndroidCommandRunner runner = (command, workingDirectory, environment, removed, input, log, timeout) -> {
            if (command.contains("list")) {
                return new ReportingSetupService.ProcessResult(0,
                        "{\"devices\":{\"SimRuntime.iOS-18-0\":[{\"udid\":\"UDID-2\",\"state\":\"Shutdown\"}]}}");
            }
            return new ReportingSetupService.ProcessResult(149,
                    "Unable to boot device in current state: Booted");
        };
        SystemDesktopMobileDeviceController controller = new SystemDesktopMobileDeviceController(
                SetupPlatform.MACOS, temp, runner, Duration.ofMillis(200));

        assertDoesNotThrow(() -> controller.bootSimulator("UDID-2"));
    }

    @Test
    void bootSimulatorFailsBoundedlyIfStuckShuttingDown(@TempDir Path temp) {
        AndroidCommandRunner runner = (command, workingDirectory, environment, removed, input, log, timeout) ->
                new ReportingSetupService.ProcessResult(0,
                        "{\"devices\":{\"SimRuntime.iOS-18-0\":[{\"udid\":\"UDID-3\",\"state\":\"Shutting Down\"}]}}");
        SystemDesktopMobileDeviceController controller = new SystemDesktopMobileDeviceController(
                SetupPlatform.MACOS, temp, runner, Duration.ofMillis(50));

        IOException failure = assertThrows(IOException.class, () -> controller.bootSimulator("UDID-3"));
        assertTrue(failure.getMessage().contains("Shutting Down"));
    }
}
