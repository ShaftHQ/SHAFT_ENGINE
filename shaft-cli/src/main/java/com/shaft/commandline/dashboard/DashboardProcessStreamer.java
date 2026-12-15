package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Consumer;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Streams stdout/stderr from background test processes with an atomic run lock and
 * bounded log buffer using monotonic sequence IDs for duplicate-free SSE reconnection.
 */
final class DashboardProcessStreamer {

    /** Maximum number of buffered log entries retained in memory. */
    static final int MAX_LOG_LINES = 1500;

    private static final Pattern SUREFIRE_COUNTS = Pattern.compile(
            "Tests run:\\s*(\\d+),\\s*Failures:\\s*(\\d+),\\s*Errors:\\s*(\\d+),\\s*Skipped:\\s*(\\d+)");

    /**
     * Immutable log event emitted to SSE subscribers and retained in the bounded ring buffer.
     *
     * @param seq        monotonic sequence number
     * @param line       formatted log text
     * @param eventType  optional lifecycle marker ({@code start} or {@code end})
     * @param taskId     optional task ID
     * @param taskName   optional task label
     * @param taskKind   optional task kind ({@code test-run} or {@code setup})
     * @param taskStatus optional task status
     */
    record LogEntry(
            long seq,
            String line,
            @Nullable String eventType,
            @Nullable String taskId,
            @Nullable String taskName,
            @Nullable String taskKind,
            @Nullable String taskStatus) {

        /**
         * Creates a plain log entry without lifecycle event metadata.
         *
         * @param seq  monotonic sequence number
         * @param line log text
         */
        LogEntry(long seq, String line) {
            this(seq, line, null, null, null, null, null);
        }
    }

    /**
     * Captured output and exit status from a bounded subprocess invocation.
     *
     * @param exitCode process exit code ({@code -1} on launch failure or timeout)
     * @param output   combined stdout/stderr text
     * @param timedOut {@code true} if the process exceeded the timeout
     */
    record CommandResult(int exitCode, String output, boolean timedOut) {}

    /**
     * Mutable execution state and telemetry for a single background task.
     */
    static final class TaskInfo {
        final String id;
        final String name;
        final String kind;
        final long startedEpochMs;
        volatile long finishedEpochMs;
        final String startedAt;
        volatile @Nullable String finishedAt;
        volatile String status;
        volatile @Nullable Integer exitCode;
        volatile @Nullable Process process;
        volatile @Nullable Thread workerThread;
        volatile boolean cleanupInProgress;
        volatile boolean batchMode;
        volatile int batchTotal;
        volatile int batchIndex;
        volatile @Nullable String batchCurrentScope;
        final AtomicInteger batchSucceeded = new AtomicInteger();
        final AtomicInteger batchFailed = new AtomicInteger();
        final AtomicInteger aggPassed = new AtomicInteger();
        final AtomicInteger aggFailed = new AtomicInteger();
        final AtomicInteger aggBroken = new AtomicInteger();
        final AtomicInteger aggSkipped = new AtomicInteger();
        final AtomicInteger aggTotal = new AtomicInteger();
        private final List<String> archivedFolders = new ArrayList<>();
        volatile long preflightDurationSec;
        volatile long execDurationSec;
        volatile long archiveDurationSec;
        volatile long allureDurationSec;
        private final Deque<String> lines = new ArrayDeque<>();

        TaskInfo(String id, String name, String kind) {
            this.id = id;
            this.name = name;
            this.kind = kind;
            this.startedEpochMs = System.currentTimeMillis();
            this.startedAt = Instant.ofEpochMilli(this.startedEpochMs).toString();
            this.status = "running";
        }

        /**
         * Appends a line to this task's bounded log buffer.
         *
         * @param line log line
         */
        synchronized void addLine(String line) {
            if (lines.size() >= MAX_LOG_LINES) {
                lines.removeFirst();
            }
            lines.addLast(line);
        }

        /**
         * Returns a snapshot of archived folder names for this task.
         *
         * @return immutable list of archived folder names
         */
        synchronized List<String> snapshotArchivedFolders() {
            return List.copyOf(archivedFolders);
        }

        synchronized void addArchivedFolder(String folder) {
            archivedFolders.add(folder);
        }

        /**
         * Returns a snapshot of this task's buffered log lines.
         *
         * @return immutable list of log lines
         */
        synchronized List<String> snapshotLines() {
            return List.copyOf(lines);
        }

        /**
         * Converts this task's state to a JSON-serializable map.
         *
         * @param includeLines whether to include buffered log lines
         * @return task metadata map
         */
        Map<String, Object> toMap(boolean includeLines) {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("id", id);
            m.put("name", name);
            m.put("kind", kind);
            m.put("startedAt", startedAt);
            m.put("finishedAt", finishedAt);
            m.put("status", status);
            m.put("exitCode", exitCode);
            if (batchMode) {
                m.put("batchMode", true);
                m.put("batchTotal", batchTotal);
                m.put("batchIndex", batchIndex);
                m.put("batchCurrentScope", batchCurrentScope);
                m.put("batchSucceeded", batchSucceeded.get());
                m.put("batchFailed", batchFailed.get());
            }
            if (includeLines) {
                m.put("lines", snapshotLines());
            }
            return m;
        }
    }

    /** Callback interface for Java background tasks receiving task metadata and a logger. */
    @FunctionalInterface
    interface TaskRunnerBody {
        /**
         * Executes the task body.
         *
         * @param task active task handle
         * @param log  line logger
         * @return exit code ({@code 0} on success)
         * @throws Exception on unexpected failure
         */
        int run(TaskInfo task, Consumer<String> log) throws Exception;
    }

    private final Path repoRoot;
    private final AtomicLong seq = new AtomicLong(1);
    private final AtomicLong logSeq = new AtomicLong(0);
    private final Object testRunLock = new Object();
    private volatile boolean testRunReserved;
    private final Map<String, TaskInfo> tasks = Collections.synchronizedMap(new LinkedHashMap<>());
    private final Deque<LogEntry> globalEntries = new ArrayDeque<>();
    private final List<Consumer<LogEntry>> listeners = new CopyOnWriteArrayList<>();

    /**
     * Creates a streamer bound to {@code repoRoot}.
     *
     * @param repoRoot target repository directory
     */
    DashboardProcessStreamer(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /**
     * Registers an SSE or CLI log listener.
     *
     * @param listener consumer receiving every {@link LogEntry}
     */
    void addListener(Consumer<LogEntry> listener) {
        listeners.add(listener);
    }

    /**
     * Removes a previously registered log listener.
     *
     * @param listener listener to unregister
     */
    void removeListener(Consumer<LogEntry> listener) {
        listeners.remove(listener);
    }

    /**
     * Emits a timestamped dashboard system message into the global stream.
     *
     * @param message message text
     */
    void logSystem(String message) {
        appendGlobal("[" + Instant.now() + "] [shaft-dashboard] " + message,
                null, null, null, null, null);
    }

    private void appendGlobal(
            String line,
            @Nullable String eventType,
            @Nullable String taskId,
            @Nullable String taskName,
            @Nullable String taskKind,
            @Nullable String taskStatus) {
        LogEntry entry = new LogEntry(
                logSeq.incrementAndGet(), line, eventType, taskId, taskName, taskKind, taskStatus);
        synchronized (globalEntries) {
            if (globalEntries.size() >= MAX_LOG_LINES) {
                globalEntries.removeFirst();
            }
            globalEntries.addLast(entry);
        }
        for (Consumer<LogEntry> listener : listeners) {
            try {
                listener.accept(entry);
            } catch (RuntimeException ignored) {
                // Slow or closed SSE listener must not block execution.
            }
        }
    }

    /**
     * Returns recent log lines for initial console hydration.
     *
     * @return list of formatted log lines
     */
    List<String> recentLogs() {
        synchronized (globalEntries) {
            List<String> out = new ArrayList<>(globalEntries.size());
            for (LogEntry e : globalEntries) {
                out.add(e.line());
            }
            return out;
        }
    }

    /**
     * Returns log entries strictly after {@code afterSeq} for duplicate-free SSE reconnection.
     *
     * @param afterSeq last seen sequence ID
     * @return ordered list of newer log entries
     */
    List<LogEntry> recentEntriesAfter(long afterSeq) {
        synchronized (globalEntries) {
            List<LogEntry> out = new ArrayList<>();
            for (LogEntry e : globalEntries) {
                if (e.seq() > afterSeq) {
                    out.add(e);
                }
            }
            return out;
        }
    }

    /**
     * Atomically reserves the single active test-run slot.
     *
     * @return {@code true} if reserved; {@code false} if another test run is active
     */
    boolean tryReserveTestRun() {
        synchronized (testRunLock) {
            if (testRunReserved || hasRunningTestTask()) {
                return false;
            }
            testRunReserved = true;
            return true;
        }
    }

    /** Releases a previously acquired reservation if launch failed before starting. */
    void releaseTestRunReservation() {
        synchronized (testRunLock) {
            testRunReserved = false;
        }
    }

    /**
     * Launches a reserved {@code test-run} task on a daemon thread and releases the reservation flag.
     *
     * @param name     human-readable task label
     * @param body     task execution body
     * @param onFinish optional cleanup hook executed before emitting the {@code end} SSE event
     * @return started {@link TaskInfo}
     */
    TaskInfo startReservedTestTask(String name, TaskRunnerBody body, @Nullable Runnable onFinish) {
        synchronized (testRunLock) {
            TaskInfo task = startJavaTaskWithInfo(name, "test-run", body, onFinish);
            testRunReserved = false;
            return task;
        }
    }

    /**
     * Starts an asynchronous task (e.g., {@code setup} or {@code test-run}) in the background.
     *
     * @param name     task display name
     * @param kind     task category
     * @param body     task body
     * @param onFinish optional post-run hook
     * @return started {@link TaskInfo}
     */
    TaskInfo startJavaTaskWithInfo(
            String name, String kind, TaskRunnerBody body, @Nullable Runnable onFinish) {
        String id = "task-" + seq.getAndIncrement();
        TaskInfo task = new TaskInfo(id, name, kind);
        tasks.put(id, task);
        Thread worker = new Thread(
                () -> executeTaskThread(task, id, name, kind, body, onFinish),
                "shaft-dash-" + id);
        task.workerThread = worker;
        worker.setDaemon(true);
        worker.start();
        return task;
    }

    private void executeTaskThread(
            TaskInfo task, String id, String name, String kind,
            TaskRunnerBody body, @Nullable Runnable onFinish) {
        appendGlobal("[" + task.startedAt + "] [" + id + "] START " + name,
                "start", id, name, kind, "running");
        Consumer<String> logger = line -> {
            task.addLine(line);
            appendGlobal("[" + id + "] " + line, null, id, null, null, null);
        };
        String finalStatus = "failed";
        try {
            int code = body.run(task, logger);
            task.exitCode = code;
            finalStatus = "stopped".equals(task.status) ? "stopped" : (code == 0 ? "succeeded" : "failed");
        } catch (Exception e) {
            logger.accept("ERROR: " + e.getMessage());
            task.exitCode = "stopped".equals(task.status) ? 130 : -1;
            finalStatus = "stopped".equals(task.status) ? "stopped" : "failed";
        } finally {
            finalizeTask(task, id, name, kind, finalStatus, onFinish);
        }
    }

    private void finalizeTask(
            TaskInfo task, String id, String name, String kind,
            String finalStatus, @Nullable Runnable onFinish) {
        task.process = null;
        task.cleanupInProgress = true;
        if (onFinish != null) {
            try {
                onFinish.run();
            } catch (RuntimeException e) {
                appendGlobal("[" + id + "] post-run hook warning: " + e.getMessage(),
                        null, id, null, null, null);
            }
        }
        task.finishedEpochMs = System.currentTimeMillis();
        task.finishedAt = Instant.ofEpochMilli(task.finishedEpochMs).toString();
        if (!"stopped".equals(task.status)) {
            task.status = finalStatus;
        }
        task.cleanupInProgress = false;
        appendGlobal(
                "[" + task.finishedAt + "] [" + id + "] END status=" + task.status + " exit=" + task.exitCode,
                "end", id, name, kind, task.status);
    }

    /**
     * Stops a running task and terminates its process tree.
     *
     * @param id task ID
     * @return {@code true} when a running task or live subprocess was terminated
     */
    boolean stopTask(String id) {
        TaskInfo task = tasks.get(id);
        if (task == null) {
            return false;
        }
        boolean wasRunning = "running".equals(task.status);
        task.status = "stopped";
        Thread wt = task.workerThread;
        if (wt != null) {
            wt.interrupt();
        }
        Process p = task.process;
        if (p != null && p.isAlive()) {
            destroyProcessTree(p);
            return true;
        }
        return wasRunning;
    }

    /** Stops all currently running background tasks. */
    void stopAllRunningTasks() {
        List<String> runningIds = new ArrayList<>();
        synchronized (tasks) {
            for (TaskInfo t : tasks.values()) {
                if ("running".equals(t.status)) {
                    runningIds.add(t.id);
                }
            }
        }
        for (String id : runningIds) {
            stopTask(id);
        }
    }

    /**
     * Checks whether any {@code test-run} task is reserved, running, or cleaning up.
     *
     * @return {@code true} if a test run is active
     */
    boolean hasRunningTestTask() {
        synchronized (testRunLock) {
            if (testRunReserved) {
                return true;
            }
            synchronized (tasks) {
                for (TaskInfo t : tasks.values()) {
                    if ("test-run".equals(t.kind) && ("running".equals(t.status) || t.cleanupInProgress)) {
                        return true;
                    }
                }
            }
            return false;
        }
    }

    /**
     * Computes live execution progress from Surefire console output and recent {@code allure-results/}.
     *
     * @return live progress metrics map
     */
    Map<String, Object> getLiveRunProgress() {
        TaskInfo target = findLatestTestTask();
        if (target == null) {
            return Map.of("active", false, "hasRun", false);
        }
        boolean active = "running".equals(target.status);
        long endMs = (active || target.finishedEpochMs == 0L) ? System.currentTimeMillis() : target.finishedEpochMs;
        long elapsedSeconds = Math.max(0L, (endMs - target.startedEpochMs) / 1000L);

        List<String> lines = target.snapshotLines();
        int[] logStats = parseSurefireLogStats(lines);
        int[] allureStats = countLiveAllureResults(target.startedEpochMs - 2000L);

        int testsSeen = Math.max(logStats[0], allureStats[0]);
        int passed = allureStats[0] >= logStats[0]
                ? allureStats[1]
                : Math.max(0, logStats[0] - logStats[1] - logStats[2]);
        int failed = allureStats[0] >= logStats[0] ? allureStats[2] : logStats[1];
        int skipped = allureStats[0] >= logStats[0] ? allureStats[3] : logStats[2];

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("active", active);
        out.put("hasRun", true);
        out.put("taskId", target.id);
        out.put("taskName", target.name);
        out.put("status", target.status);
        out.put("startedAt", target.startedAt);
        out.put("finishedAt", target.finishedAt);
        out.put("elapsedSeconds", elapsedSeconds);
        out.put("testsSeen", testsSeen);
        out.put("passed", passed);
        out.put("failed", failed);
        out.put("skipped", skipped);
        out.put("currentPhase", extractCurrentPhase(lines, active));
        out.put("batchMode", target.batchMode);
        if (target.batchMode) {
            out.put("batchTotal", target.batchTotal);
            out.put("batchIndex", target.batchIndex);
            out.put("batchCurrentScope", target.batchCurrentScope);
            out.put("batchSucceeded", target.batchSucceeded.get());
            out.put("batchFailed", target.batchFailed.get());
        }
        return out;
    }

    private @Nullable TaskInfo findLatestTestTask() {
        synchronized (tasks) {
            List<TaskInfo> all = new ArrayList<>(tasks.values());
            TaskInfo fallback = null;
            for (int i = all.size() - 1; i >= 0; i--) {
                TaskInfo t = all.get(i);
                if (!"test-run".equals(t.kind)) {
                    continue;
                }
                if ("running".equals(t.status)) {
                    return t;
                }
                if (fallback == null) {
                    fallback = t;
                }
            }
            return fallback;
        }
    }

    private static int[] parseSurefireLogStats(List<String> lines) {
        int total = 0;
        int failed = 0;
        int skipped = 0;
        boolean sawAggregate = false;
        for (String line : lines) {
            Matcher m = SUREFIRE_COUNTS.matcher(line);
            if (!m.find()) {
                continue;
            }
            int t = parseIntSafe(m.group(1));
            int f = parseIntSafe(m.group(2)) + parseIntSafe(m.group(3));
            int sk = parseIntSafe(m.group(4));
            if (line.contains(" - in ")) {
                if (!sawAggregate) {
                    total += t;
                    failed += f;
                    skipped += sk;
                }
            } else {
                sawAggregate = true;
                total = t;
                failed = f;
                skipped = sk;
            }
        }
        return new int[]{total, failed, skipped};
    }

    private int[] countLiveAllureResults(long minModifiedMs) {
        int seen = 0;
        int passed = 0;
        int failed = 0;
        int skipped = 0;
        Path allureDir = repoRoot.resolve("allure-results");
        if (!Files.isDirectory(allureDir)) {
            return new int[]{0, 0, 0, 0};
        }
        try (Stream<Path> s = Files.list(allureDir)) {
            for (Path f : s.filter(p -> DashboardJson.fileNameOf(p).endsWith("-result.json")).toList()) {
                String status = readResultStatusQuiet(f, minModifiedMs);
                if (status == null) {
                    continue;
                }
                seen++;
                switch (status) {
                    case "passed" -> passed++;
                    case "failed", "broken" -> failed++;
                    case "skipped" -> skipped++;
                    default -> { }
                }
            }
        } catch (IOException ignored) {
            // Live results directory may be mid-rotation.
        }
        return new int[]{seen, passed, failed, skipped};
    }

    private static @Nullable String readResultStatusQuiet(Path file, long minModifiedMs) {
        try {
            if (Files.getLastModifiedTime(file).toMillis() < minModifiedMs) {
                return null;
            }
            Map<String, Object> parsed = DashboardJson.parseObject(Files.readString(file, StandardCharsets.UTF_8));
            return DashboardJson.str(parsed, "status", "").toLowerCase(Locale.ROOT);
        } catch (IOException | RuntimeException e) {
            return null;
        }
    }

    private static String extractCurrentPhase(List<String> lines, boolean active) {
        for (int i = lines.size() - 1; i >= 0; i--) {
            String trimmed = lines.get(i).trim();
            if (trimmed.isEmpty()) {
                continue;
            }
            if (trimmed.contains("Running ") || trimmed.contains("Tests run:")
                    || trimmed.contains("BUILD ") || trimmed.contains("[SHAFT]")) {
                return trimmed.length() > 140 ? trimmed.substring(0, 137) + "..." : trimmed;
            }
        }
        return active ? "Executing test suite..." : "Completed";
    }

    /**
     * Looks up a task by ID.
     *
     * @param id task identifier
     * @return task info, or {@code null} when unknown
     */
    @Nullable TaskInfo getTask(String id) {
        return tasks.get(id);
    }

    /**
     * Lists up to 25 most recent background tasks.
     *
     * @return list of task summary maps
     */
    List<Map<String, Object>> listTasks() {
        List<TaskInfo> snapshot;
        synchronized (tasks) {
            snapshot = new ArrayList<>(tasks.values());
        }
        List<Map<String, Object>> out = new ArrayList<>();
        for (int i = snapshot.size() - 1; i >= 0 && out.size() < 25; i--) {
            out.add(snapshot.get(i).toMap(false));
        }
        return out;
    }

    /**
     * Executes an argv array synchronously with a hard timeout and bounded stdout/stderr capture.
     *
     * @param workDir        optional working directory
     * @param cmd            non-empty argv list
     * @param timeoutSeconds maximum execution duration in seconds
     * @return captured command result
     */
    static CommandResult execCapture(@Nullable Path workDir, List<String> cmd, long timeoutSeconds) {
        if (cmd.isEmpty() || cmd.get(0) == null || cmd.get(0).isBlank()) {
            return new CommandResult(-1, "Command cannot be empty", false);
        }
        ProcessBuilder pb = new ProcessBuilder(List.copyOf(cmd));
        if (workDir != null) {
            File dir = workDir.toFile();
            if (dir.isDirectory()) {
                pb.directory(dir);
            }
        }
        pb.redirectErrorStream(true);
        pb.environment().putAll(DashboardSystemProbe.buildChildEnv(DashboardSystemProbe.detectOsFamily()));
        try {
            Process p = pb.start();
            StringBuilder out = new StringBuilder();
            Thread reader = startCaptureReader(p, out);
            boolean finished = p.waitFor(timeoutSeconds, TimeUnit.SECONDS);
            if (!finished) {
                destroyProcessTree(p);
                reader.join(500);
                return new CommandResult(-1, out.toString().trim(), true);
            }
            reader.join(1000);
            return new CommandResult(p.exitValue(), out.toString().trim(), false);
        } catch (Exception e) {
            String msg = e.getMessage() == null ? e.getClass().getSimpleName() : e.getMessage();
            return new CommandResult(-1, msg, false);
        }
    }

    private static Thread startCaptureReader(Process p, StringBuilder out) {
        Thread reader = new Thread(() -> {
            try (BufferedReader br = new BufferedReader(
                    new InputStreamReader(p.getInputStream(), StandardCharsets.UTF_8))) {
                String line;
                while ((line = br.readLine()) != null) {
                    if (out.length() < 64_000) {
                        out.append(line).append('\n');
                    }
                }
            } catch (IOException ignored) {
                // Stream closed when process exits.
            }
        }, "shaft-dash-capture");
        reader.setDaemon(true);
        reader.start();
        return reader;
    }

    static void destroyProcessTree(Process proc) {
        if (!proc.isAlive()) {
            return;
        }
        proc.descendants().forEach(ProcessHandle::destroy);
        proc.destroy();
        try {
            if (!proc.waitFor(2, TimeUnit.SECONDS)) {
                proc.descendants().forEach(ProcessHandle::destroyForcibly);
                proc.destroyForcibly();
            }
        } catch (InterruptedException ignored) {
            proc.descendants().forEach(ProcessHandle::destroyForcibly);
            proc.destroyForcibly();
            Thread.currentThread().interrupt();
        }
    }

    private static int parseIntSafe(String s) {
        try {
            return Integer.parseInt(s);
        } catch (NumberFormatException e) {
            return 0;
        }
    }
}
