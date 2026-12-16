package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.SessionNotCreatedException;

import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

/**
 * Low-level command execution and failure-reporting primitives shared across mobile preflight checks.
 */
final class MobilePreflightSupport {

    /**
     * Runs a command and returns its combined output, or empty when it cannot run.
     */
    @FunctionalInterface
    interface CommandRunner {
        /**
         * Executes the given command tokens.
         *
         * @param command command and arguments to run
         * @return combined stdout/stderr output, or empty when the command could not be launched
         */
        Optional<String> run(String... command);
    }

    private MobilePreflightSupport() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Logs and creates a {@link SessionNotCreatedException} prefixed with {@code Preflight: }.
     *
     * @param reason human-readable preflight failure description
     * @return exception ready to throw to abort session creation
     */
    static SessionNotCreatedException fail(String reason) {
        String message = "Preflight: " + reason;
        ReportManagerHelper.logDiscrete(message, Level.ERROR);
        return new SessionNotCreatedException(message);
    }

    /**
     * Runs a command with the default 15-second timeout.
     *
     * @param command command tokens to execute
     * @return combined output, empty when launching fails, or blank string on timeout
     */
    static Optional<String> runCommand(String... command) {
        return runCommand(Duration.ofSeconds(15), command);
    }

    /**
     * Runs a command with the supplied timeout, draining combined output asynchronously.
     *
     * @param timeout maximum duration to wait for process completion
     * @param command command tokens to execute
     * @return combined output, empty when launching fails or interrupted, or blank string on timeout
     */
    static Optional<String> runCommand(Duration timeout, String... command) {
        Process process = null;
        CompletableFuture<byte[]> outputFuture = null;
        try {
            process = new ProcessBuilder(command).redirectErrorStream(true).start();
            process.getOutputStream().close();
            InputStream stdout = process.getInputStream();
            outputFuture = CompletableFuture.supplyAsync(() -> readCommandOutput(stdout));
            long timeoutMillis = Math.max(1L, timeout.toMillis());
            if (!process.waitFor(timeoutMillis, TimeUnit.MILLISECONDS)) {
                cleanupTimedOutCommand(process, outputFuture);
                return Optional.of("");
            }
            byte[] outputBytes = outputFuture.get(1L, TimeUnit.SECONDS);
            return Optional.of(new String(outputBytes, StandardCharsets.UTF_8));
        } catch (IOException e) {
            return Optional.empty();
        } catch (InterruptedException e) {
            cleanupTimedOutCommand(process, outputFuture);
            Thread.currentThread().interrupt();
            return Optional.empty();
        } catch (ExecutionException | TimeoutException e) {
            cleanupTimedOutCommand(process, outputFuture);
            return Optional.of("");
        }
    }

    private static byte[] readCommandOutput(InputStream stdout) {
        try (stdout) {
            return stdout.readAllBytes();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    private static void cleanupTimedOutCommand(
            @javax.annotation.Nullable Process process,
            @javax.annotation.Nullable CompletableFuture<byte[]> outputFuture) {
        if (process != null) {
            process.destroyForcibly();
        }
        if (outputFuture != null) {
            outputFuture.cancel(true);
        }
    }
}
