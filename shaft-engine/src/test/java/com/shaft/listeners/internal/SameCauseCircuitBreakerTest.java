package com.shaft.listeners.internal;

import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.Properties;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.util.Optional;

@Test(singleThreaded = true)
public class SameCauseCircuitBreakerTest {

    @BeforeMethod(alwaysRun = true)
    @AfterMethod(alwaysRun = true)
    public void resetBreaker() {
        SameCauseCircuitBreaker.reset();
        Properties.clearForCurrentThread();
        System.clearProperty(SameCauseCircuitBreaker.LIMIT_PROPERTY);
    }

    @Test(description = "#8376: disabled when maxConsecutiveSameCause <= 0 even after repeated failures")
    public void disabledByDefaultDoesNotTrip() {
        System.setProperty(SameCauseCircuitBreaker.LIMIT_PROPERTY, "0");
        RuntimeException err = new IllegalStateException("INACTIVE_SESSION 12345");
        SameCauseCircuitBreaker.onTestFailure(err);
        SameCauseCircuitBreaker.onTestFailure(err);
        SameCauseCircuitBreaker.onTestFailure(err);
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isEmpty());
    }

    @Test(description = "#8376: trips after N consecutive identical normalized root causes and resets on pass or cause change")
    public void tripsAfterConsecutiveSameCauseAndResetsOnPassOrDifferentCause() {
        SHAFT.Properties.flags.set().circuitBreakerMaxConsecutiveSameCause(2);
        RuntimeException first = new RuntimeException("outer",
                new IllegalStateException("Session expired id 550e8400-e29b-41d4-a716-446655440000 step 1"));
        RuntimeException secondSameCause = new RuntimeException("outer",
                new IllegalStateException("Session expired id 11111111-2222-3333-4444-555555555555 step 99"));

        SameCauseCircuitBreaker.onTestFailure(first);
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isEmpty());

        SameCauseCircuitBreaker.onTestFailure(secondSameCause);
        Optional<String> tripped = SameCauseCircuitBreaker.stopReason();
        Assert.assertTrue(tripped.isPresent(), "Expected breaker to trip after 2 identical causes");
        Assert.assertTrue(tripped.get().contains("Circuit breaker tripped: 2 consecutive failures"), tripped.get());

        // Subsequent circuit-breaker skip throwable must not change or clear the trip state
        SameCauseCircuitBreaker.onTestFailure(new org.testng.SkipException(tripped.get()));
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isPresent());

        // A different cause resets streak to 1 (un-tripped for limit=2)
        SameCauseCircuitBreaker.onTestFailure(new IllegalArgumentException("Different error"));
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isEmpty());

        // Passing test resets streak to 0
        SameCauseCircuitBreaker.onTestFailure(new IllegalArgumentException("Different error"));
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isPresent());
        SameCauseCircuitBreaker.onTestSuccess();
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isEmpty());
        SameCauseCircuitBreaker.onTestFailure(null);
        Assert.assertTrue(SameCauseCircuitBreaker.stopReason().isEmpty());
        Assert.assertEquals(SameCauseCircuitBreaker.normalizeMessage("   "), "");
        Assert.assertEquals(SameCauseCircuitBreaker.rootCauseSignature(new RuntimeException()),
                RuntimeException.class.getName());
    }
}
