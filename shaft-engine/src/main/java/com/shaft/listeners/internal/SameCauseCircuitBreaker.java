package com.shaft.listeners.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;

import javax.annotation.Nullable;
import java.util.Locale;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Optional;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Engine-level same-root-cause circuit breaker for TestNG runs (#8376).
 *
 * <p>Controlled via {@code execution.circuitBreaker.maxConsecutiveSameCause} (default {@code 0} = disabled).
 * When {@code N} consecutive test methods fail (or skip with an underlying failure cause) with the
 * same normalized root-cause signature, subsequent queued test methods are skipped cleanly via
 * {@link org.testng.SkipException}.
 */
public final class SameCauseCircuitBreaker {
    /** Property key holding the consecutive identical-cause threshold; {@code 0} disables tripping. */
    public static final String LIMIT_PROPERTY = "execution.circuitBreaker.maxConsecutiveSameCause";
    static final String TRIPPED_PREFIX = "Circuit breaker tripped: ";

    private static final Pattern UUID_PATTERN = Pattern.compile(
            "[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}");
    private static final Pattern NUMBER_PATTERN = Pattern.compile("\\b\\d+\\b");
    private static final Pattern WHITESPACE_PATTERN = Pattern.compile("\\s+");
    private static final Object LOCK = new Object();

    private static String currentSignature = "";
    private static int currentStreak = 0;

    private SameCauseCircuitBreaker() {
    }

    /** Records a passing test invocation, clearing the consecutive same-cause failure streak. */
    public static void onTestSuccess() {
        synchronized (LOCK) {
            currentSignature = "";
            currentStreak = 0;
        }
    }

    /**
     * Records a failed or non-breaker-skipped test invocation and updates the consecutive
     * identical root-cause failure streak.
     *
     * @param throwable the failure or skip throwable (null is ignored cleanly)
     */
    public static void onTestFailure(@Nullable Throwable throwable) {
        if (throwable == null) {
            return;
        }
        String rawMessage = throwable.getMessage();
        if (rawMessage != null && rawMessage.startsWith(TRIPPED_PREFIX)) {
            return;
        }
        String signature = rootCauseSignature(throwable);
        synchronized (LOCK) {
            if (signature.equals(currentSignature)) {
                currentStreak++;
            } else {
                currentSignature = signature;
                currentStreak = 1;
            }
            int limit = limit();
            if (limit > 0 && currentStreak >= limit) {
                ReportManagerHelper.logDiscrete(TRIPPED_PREFIX + currentStreak
                        + " consecutive failures sharing root cause [" + currentSignature + "]", Level.WARN);
            }
        }
    }

    /**
     * Returns the skip message when the configured consecutive identical-cause limit has been reached.
     *
     * @return skip reason, or empty when tests should continue executing
     */
    public static Optional<String> stopReason() {
        int limit = limit();
        if (limit <= 0) {
            return Optional.empty();
        }
        synchronized (LOCK) {
            if (currentStreak >= limit && !currentSignature.isEmpty()) {
                return Optional.of(TRIPPED_PREFIX + currentStreak
                        + " consecutive failures with same root cause [" + currentSignature
                        + "] (limit " + LIMIT_PROPERTY + "=" + limit + ").");
            }
            return Optional.empty();
        }
    }

    static String rootCauseSignature(Throwable throwable) {
        Throwable root = throwable;
        Set<Throwable> seen = Collections.newSetFromMap(new IdentityHashMap<>());
        seen.add(root);
        int hops = 0;
        Throwable cause = root.getCause();
        while (cause != null && seen.add(cause) && hops < 20) {
            root = cause;
            cause = root.getCause();
            hops++;
        }
        String className = root.getClass().getName();
        String firstLine = Optional.ofNullable(root.getMessage()).orElse("")
                .lines().findFirst().orElse("").trim();
        String normalized = normalizeMessage(firstLine);
        return normalized.isEmpty() ? className : className + ":" + normalized;
    }

    static String normalizeMessage(@Nullable String message) {
        if (message == null || message.isBlank()) {
            return "";
        }
        String replaced = UUID_PATTERN.matcher(message).replaceAll("<id>");
        replaced = NUMBER_PATTERN.matcher(replaced).replaceAll("<n>");
        replaced = WHITESPACE_PATTERN.matcher(replaced).replaceAll(" ").trim();
        String lower = replaced.toLowerCase(Locale.ROOT);
        return lower.length() > 160 ? lower.substring(0, 160) : lower;
    }

    static int limit() {
        if (Properties.isInitialized() && Properties.flags != null) {
            return Math.max(0, Properties.flags.circuitBreakerMaxConsecutiveSameCause());
        }
        return Math.max(0, Integer.getInteger(LIMIT_PROPERTY, 0));
    }

    /** Resets the circuit breaker state between test suites or unit tests. */
    public static void reset() {
        synchronized (LOCK) {
            currentSignature = "";
            currentStreak = 0;
        }
    }
}
