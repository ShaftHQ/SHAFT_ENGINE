package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;

import java.time.Duration;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Logs an adaptive terminal progress indicator for long-running synchronous operations.
 *
 * <p>Short operations that finish within the configured startup debounce
 * ({@code shaft.progressBar.debounceMs}, default 1500 ms) never spawn a background virtual thread
 * or emit progress output. Longer operations render either an in-place single-line {@code tty} bar
 * or discrete {@code milestone} heartbeats depending on runtime mode and environment.</p>
 *
 * @see <a href="https://shafthq.github.io/">SHAFT User Guide</a>
 */
public class ProgressBarLogger implements AutoCloseable {
    private static final int DEFAULT_TIMEOUT_SECONDS = 30;
    private static final int DEFAULT_DEBOUNCE_MS = 1500;
    private static final int DEFAULT_MAX_WIDTH = 76;
    private static final Duration CLOSE_JOIN_TIMEOUT = Duration.ofMillis(50);

    private static final ScheduledThreadPoolExecutor DEBOUNCE_SCHEDULER = createDebounceScheduler();

    private final AtomicBoolean closed = new AtomicBoolean(false);
    private final AtomicReference<Thread> workerThread = new AtomicReference<>();
    private final ScheduledFuture<?> delayedStart;
    private final long createdNanos;

    AdaptiveProgressRenderer pb;
    Runnable task;

    /**
     * Creates a new progress bar logger using the default element identification timeout.
     *
     * @param taskName user-friendly task label shown beside the progress bar
     */
    public ProgressBarLogger(String taskName) {
        this(taskName, defaultTimeoutSeconds());
    }

    /**
     * Creates a new progress bar logger with a custom timeout.
     *
     * @param taskName   user-friendly task label shown beside the progress bar
     * @param timeoutVal timeout in seconds used as the progress maximum
     */
    public ProgressBarLogger(String taskName, int timeoutVal) {
        this(
                timeoutVal,
                defaultDebounceMs(),
                new AdaptiveProgressRenderer(
                        taskName,
                        configuredMode(),
                        configuredStyle(),
                        configuredMaxWidth(),
                        AdaptiveProgressRenderer.TerminalEnvironment.current()));
    }

    ProgressBarLogger(int timeoutVal, int debounceMs, AdaptiveProgressRenderer renderer) {
        this.createdNanos = System.nanoTime();
        this.pb = renderer;
        int normalizedDebounce = Math.max(0, debounceMs);
        this.task = () -> runProgressLoop(timeoutVal, normalizedDebounce);
        if (renderer.mode() == AdaptiveProgressRenderer.Mode.OFF || timeoutVal <= 0) {
            this.delayedStart = null;
        } else if (normalizedDebounce == 0) {
            this.delayedStart = null;
            startVirtualThread();
        } else {
            this.delayedStart = DEBOUNCE_SCHEDULER.schedule(
                    this::startVirtualThreadIfOpen, normalizedDebounce, TimeUnit.MILLISECONDS);
        }
    }

    private static ScheduledThreadPoolExecutor createDebounceScheduler() {
        ScheduledThreadPoolExecutor executor = new ScheduledThreadPoolExecutor(1, runnable ->
                Thread.ofPlatform().daemon(true).name("shaft-progress-debounce").unstarted(runnable));
        executor.setRemoveOnCancelPolicy(true);
        return executor;
    }

    private static int defaultTimeoutSeconds() {
        return Properties.timeouts != null
                ? (int) Properties.timeouts.defaultElementIdentificationTimeout()
                : DEFAULT_TIMEOUT_SECONDS;
    }

    private static String configuredMode() {
        return Properties.reporting != null ? Properties.reporting.progressBarMode() : "auto";
    }

    private static String configuredStyle() {
        return Properties.reporting != null ? Properties.reporting.progressBarStyle() : "modern";
    }

    private static int defaultDebounceMs() {
        return Properties.reporting != null ? Properties.reporting.progressBarDebounceMs() : DEFAULT_DEBOUNCE_MS;
    }

    private static int configuredMaxWidth() {
        return Properties.reporting != null ? Properties.reporting.progressBarMaxWidth() : DEFAULT_MAX_WIDTH;
    }

    private void startVirtualThreadIfOpen() {
        if (!closed.get()) {
            startVirtualThread();
        }
    }

    private void startVirtualThread() {
        Thread virtualThread = Thread.ofVirtual().name("shaft-progress-", 0).unstarted(task);
        if (workerThread.compareAndSet(null, virtualThread)) {
            if (closed.get()) {
                workerThread.compareAndSet(virtualThread, null);
                return;
            }
            virtualThread.start();
        }
    }

    private void runProgressLoop(int timeoutVal, int debounceMs) {
        if (Thread.currentThread().isInterrupted()) {
            handleInterruptedProgressUpdate();
            return;
        }
        if (closed.get() || pb.mode() == AdaptiveProgressRenderer.Mode.OFF || timeoutVal <= 0) {
            return;
        }
        long timeoutMillis = timeoutVal * 1000L;
        int tick = 0;
        while (!closed.get()) {
            long elapsedMillis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - createdNanos);
            if (elapsedMillis >= timeoutMillis) {
                pb.renderTimeout(timeoutVal);
                return;
            }
            if (elapsedMillis >= debounceMs) {
                pb.renderTick(elapsedMillis, timeoutVal, tick++);
            }
            long remainingMillis = timeoutMillis - elapsedMillis;
            long stepMillis = computeSleepMillis(elapsedMillis, debounceMs, remainingMillis);
            try {
                Thread.sleep(stepMillis);
            } catch (InterruptedException e) {
                handleInterruptedProgressUpdate();
                return;
            }
        }
    }

    private long computeSleepMillis(long elapsedMillis, int debounceMs, long remainingMillis) {
        if (elapsedMillis < debounceMs) {
            return Math.max(1L, Math.min(remainingMillis, debounceMs - elapsedMillis));
        }
        long cadence = pb.mode() == AdaptiveProgressRenderer.Mode.TTY ? 125L : 500L;
        return Math.max(1L, Math.min(remainingMillis, cadence));
    }

    boolean isWorkerSpawned() {
        return workerThread.get() != null;
    }

    static boolean handleInterruptedProgressUpdate() {
        Thread.currentThread().interrupt();
        return true;
    }

    static boolean shouldUseAnsiColors() {
        AdaptiveProgressRenderer.TerminalEnvironment env = AdaptiveProgressRenderer.TerminalEnvironment.current();
        return AdaptiveProgressRenderer.isAnsiColorEnabled(env) && env.hasConsole();
    }

    static String progressAnsiColor() {
        return AdaptiveProgressRenderer.ANSI_BRIGHT_GREEN;
    }

    /**
     * Cancels any pending debounced render, interrupts and briefly joins the virtual thread if
     * started, and clears or summarizes the progress output cleanly.
     */
    @Override
    public void close() {
        if (!closed.compareAndSet(false, true)) {
            return;
        }
        if (delayedStart != null) {
            delayedStart.cancel(false);
        }
        Thread vt = workerThread.get();
        if (vt != null) {
            vt.interrupt();
            try {
                vt.join(CLOSE_JOIN_TIMEOUT);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        }
        long elapsedMillis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - createdNanos);
        pb.finish(elapsedMillis);
    }
}
