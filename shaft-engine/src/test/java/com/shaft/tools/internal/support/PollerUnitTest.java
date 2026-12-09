package com.shaft.tools.internal.support;

import org.junit.jupiter.api.Test;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PollerUnitTest {

    @Test
    void awaitUsesExponentialBackoffAndStopsWhenConditionTurnsTrue() {
        AtomicLong clockNanos = new AtomicLong(0L);
        List<Long> recordedSleeps = new ArrayList<>();
        AtomicInteger checks = new AtomicInteger(0);

        boolean satisfied = Poller.await(
                Duration.ofMillis(100),
                Duration.ofMillis(5),
                2.0,
                Duration.ofMillis(20),
                () -> checks.incrementAndGet() >= 4,
                clockNanos::get,
                interval -> {
                    recordedSleeps.add(interval.toMillis());
                    clockNanos.addAndGet(interval.toNanos());
                });

        assertTrue(satisfied);
        assertEquals(List.of(5L, 10L, 20L), recordedSleeps);
    }

    @Test
    void awaitBoundsFinalSleepToRemainingTimeoutAndReturnsFalseOnExpiry() {
        AtomicLong clockNanos = new AtomicLong(0L);
        List<Long> recordedSleeps = new ArrayList<>();

        boolean satisfied = Poller.await(
                Duration.ofMillis(12),
                Duration.ofMillis(5),
                2.0,
                Duration.ofMillis(50),
                () -> false,
                clockNanos::get,
                interval -> {
                    recordedSleeps.add(interval.toMillis());
                    clockNanos.addAndGet(interval.toNanos());
                });

        assertFalse(satisfied);
        assertEquals(List.of(5L, 7L), recordedSleeps);
    }

    @Test
    void awaitRejectsNegativeDurations() {
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class, () -> Poller.await(
                Duration.ofMillis(-1), Duration.ofMillis(1), 1.0, Duration.ofMillis(1), () -> true));
        assertTrue(error.getMessage().contains("non-negative"));
        assertTrue(Poller.await(Duration.ofMillis(10), Duration.ofMillis(1), 1.0, Duration.ofMillis(5), () -> true));
        assertTrue(Poller.sleepBounded(null));
        assertTrue(Poller.sleepBounded(Duration.ZERO));
        assertTrue(Poller.sleepBounded(Duration.ofMillis(1)));
    }
}
