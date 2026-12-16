package com.shaft.driver.internal.DriverFactory;

import org.mockito.MockedConstruction;
import org.mockito.Mockito;
import org.openqa.selenium.SessionNotCreatedException;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.time.Duration;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;

public class MobilePreflightSupportUnitTest {

    // assert-justified: removed private-constructor .setAccessible(true) test flagged by PMD AvoidAccessibilityAlteration
    @Test
    public void failPrefixesReasonWithPreflight() {
        SessionNotCreatedException exception = MobilePreflightSupport.fail("missing sdk");
        Assert.assertTrue(String.valueOf(exception.getMessage()).contains("Preflight: missing sdk"));
    }

    @Test
    public void runCommandReturnsEmptyWhenInterrupted() {
        Thread.currentThread().interrupt();
        try {
            Optional<String> result = MobilePreflightSupport.runCommand(Duration.ofSeconds(1), "echo", "ok");
            Assert.assertTrue(result.isEmpty());
            Assert.assertTrue(Thread.interrupted());
        } finally {
            Thread.interrupted();
        }
    }

    @Test
    public void runCommandHandlesOutputReadFailureAndCleanupCancelsAndDestroys() throws Exception {
        Process failingProcess = Mockito.mock(Process.class);
        Mockito.when(failingProcess.getOutputStream()).thenReturn(OutputStream.nullOutputStream());
        Mockito.when(failingProcess.getInputStream()).thenReturn(new InputStream() {
            @Override
            public int read() throws IOException {
                throw new IOException("stream broken");
            }

            @Override
            public int read(byte[] b, int off, int len) throws IOException {
                throw new IOException("stream broken");
            }
        });
        Mockito.when(failingProcess.waitFor(Mockito.anyLong(), Mockito.any(TimeUnit.class))).thenReturn(true);

        try (MockedConstruction<ProcessBuilder> ignored = Mockito.mockConstruction(
                ProcessBuilder.class,
                (mock, context) -> {
                    Mockito.when(mock.redirectErrorStream(true)).thenReturn(mock);
                    Mockito.when(mock.start()).thenReturn(failingProcess);
                })) {
            Optional<String> result = MobilePreflightSupport.runCommand(Duration.ofSeconds(1), "mocked");
            Assert.assertEquals(result, Optional.of(""));
        }

        CompletableFuture<byte[]> incompleteFuture = new CompletableFuture<>();
        MobilePreflightSupport.cleanupTimedOutCommand(null, incompleteFuture);
        Assert.assertTrue(incompleteFuture.isCancelled());

        Process mockProcess = Mockito.mock(Process.class);
        MobilePreflightSupport.cleanupTimedOutCommand(mockProcess, null);
        Mockito.verify(mockProcess).destroyForcibly();

        MobilePreflightSupport.cleanupTimedOutCommand(null, null);
    }
}
