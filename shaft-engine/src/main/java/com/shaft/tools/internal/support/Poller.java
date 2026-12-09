package com.shaft.tools.internal.support;

import java.time.Duration;
import java.util.Objects;
import java.util.function.BooleanSupplier;
import java.util.function.LongSupplier;

/**
 * Bounded exponential-backoff polling helper with injectable clock and sleeper seams.
 */
public final class Poller {

    /**
     * Sleeps for a requested bounded interval during polling.
     */
    @FunctionalInterface
    public interface Sleeper {
        void sleep(Duration interval) throws InterruptedException;
    }

    private Poller() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Polls {@code condition} until it returns {@code true} or {@code timeout} elapses using wall-clock time.
     *
     * @param timeout         total wait budget (non-negative)
     * @param initialInterval initial interval between checks (non-negative)
     * @param multiplier      backoff multiplier (&gt;= 1.0)
     * @param maxInterval     upper bound per sleep step (&gt;= initialInterval)
     * @param condition       predicate checked before each wait
     * @return {@code true} if {@code condition} succeeded before timeout; {@code false} on timeout or interruption
     */
    public static boolean await(
            Duration timeout,
            Duration initialInterval,
            double multiplier,
            Duration maxInterval,
            BooleanSupplier condition) {
        return await(timeout, initialInterval, multiplier, maxInterval, condition, System::nanoTime,
                interval -> Thread.sleep(Math.max(0L, interval.toMillis()), interval.toNanosPart() % 1_000_000));
    }

    /**
     * Deterministic overload with injected monotonic nanosecond clock and sleeper seams.
     */
    public static boolean await(
            Duration timeout,
            Duration initialInterval,
            double multiplier,
            Duration maxInterval,
            BooleanSupplier condition,
            LongSupplier nanoClock,
            Sleeper sleeper) {
        Objects.requireNonNull(timeout, "timeout");
        Objects.requireNonNull(initialInterval, "initialInterval");
        Objects.requireNonNull(maxInterval, "maxInterval");
        Objects.requireNonNull(condition, "condition");
        Objects.requireNonNull(nanoClock, "nanoClock");
        Objects.requireNonNull(sleeper, "sleeper");
        if (timeout.isNegative() || initialInterval.isNegative() || maxInterval.isNegative()) {
            throw new IllegalArgumentException("Poller durations must be non-negative.");
        }
        double effectiveMultiplier = Math.max(1.0d, multiplier);
        long startNanos = nanoClock.getAsLong();
        long deadlineNanos = startNanos + timeout.toNanos();
        Duration currentDelay = initialInterval;
        while (true) {
            if (condition.getAsBoolean()) {
                return true;
            }
            long now = nanoClock.getAsLong();
            long remainingNanos = deadlineNanos - now;
            if (remainingNanos <= 0L) {
                return false;
            }
            Duration sleepStep = currentDelay.toNanos() > remainingNanos
                    ? Duration.ofNanos(remainingNanos)
                    : currentDelay;
            if (!sleepStep.isZero()) {
                try {
                    sleeper.sleep(sleepStep);
                } catch (InterruptedException interrupted) {
                    Thread.currentThread().interrupt();
                    return false;
                }
            }
            long nextNanos = Math.round(currentDelay.toNanos() * effectiveMultiplier);
            currentDelay = nextNanos >= maxInterval.toNanos()
                    ? maxInterval
                    : Duration.ofNanos(Math.max(1L, nextNanos));
        }
    }

    /**
     * Sleeps for at most {@code duration} using the JVM sleep primitive and preserves interrupt status.
     *
     * @param duration bounded pause duration
     * @return {@code true} if the full sleep completed, {@code false} if interrupted
     */
    public static boolean sleepBounded(Duration duration) {
        if (duration == null || duration.isZero() || duration.isNegative()) {
            return true;
        }
        try {
            Thread.sleep(duration.toMillis(), duration.toNanosPart() % 1_000_000);
            return true;
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            return false;
        }
    }
}
