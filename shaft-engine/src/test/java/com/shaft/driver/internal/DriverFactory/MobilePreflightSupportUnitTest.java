package com.shaft.driver.internal.DriverFactory;

import org.openqa.selenium.SessionNotCreatedException;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.time.Duration;
import java.util.Locale;
import java.util.Optional;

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
    public void runCommandHandlesOutputReadTimeoutAndNullCleanupInputs() {
        boolean isWindows = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        if (!isWindows) {
            Optional<String> result = MobilePreflightSupport.runCommand(
                    Duration.ofSeconds(2), "sh", "-c", "sleep 2 &");
            Assert.assertEquals(result, Optional.of(""));
        }

        MobilePreflightSupport.cleanupTimedOutCommand(null, null);
    }
}
