package com.shaft.doctor.retro;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.Supplier;

/**
 * Resolves durable workspace state directories outside {@code target/} so persisted history,
 * diagnostics, retrospectives, and caches survive {@code mvn clean} while providing atomic
 * temp-file + {@code fsync} + {@code ATOMIC_MOVE} persistence and {@code FileChannel} locks.
 */
public final class DurableStatePaths {
    /** Durable gitignored state root relative to a workspace. */
    public static final String STATE_ROOT_REL = ".shaft/state";
    /** Durable heal state directory relative to a workspace. */
    public static final String HEAL_STATE_REL = ".shaft/state/heal";
    /** Durable Allure history directory relative to a workspace. */
    public static final String ALLURE_STATE_REL = ".shaft/state/allure";
    /** Durable Doctor state directory relative to a workspace. */
    public static final String DOCTOR_STATE_REL = ".shaft/state/doctor";
    /** Durable trace archive directory relative to a workspace. */
    public static final String TRACES_STATE_REL = ".shaft/state/traces";
    /** Durable incremental passed-results directory relative to a workspace. */
    public static final String PASSED_RESULTS_STATE_REL = ".shaft/state/passed-results";
    /** Durable inter-process lock directory relative to a workspace. */
    public static final String LOCKS_STATE_REL = ".shaft/state/.locks";
    /** Durable offline cache directory relative to a workspace. */
    public static final String CACHE_STATE_REL = ".shaft/state/cache";
    /** Ephemeral Strike-1 retrospective store relative to a workspace. */
    public static final String RETRO_EPHEMERAL_REL = ".shaft/state/retro/ephemeral.json";
    /** Git-trackable Strike-2 retrospective items directory relative to a workspace. */
    public static final String RETRO_ITEMS_DIR_REL = ".shaft/retrospectives/items";
    /** Git-trackable compact active retrospective digest relative to a workspace. */
    public static final String RETRO_DIGEST_REL = ".shaft/retrospectives/index.digest.json";
    /** Git-trackable project pattern rules file relative to a workspace. */
    public static final String PATTERNS_FILE_REL = ".shaft/patterns/shaft-patterns.json";

    private static final ConcurrentHashMap<Path, ReentrantLock> JVM_LOCKS = new ConcurrentHashMap<>();

    private DurableStatePaths() {
    }

    /**
     * Normalizes a workspace root, defaulting to the current working directory when null.
     *
     * @param workspaceRoot workspace root or null
     * @return absolute normalized workspace root
     */
    public static Path normalizeRoot(Path workspaceRoot) {
        Path base = workspaceRoot == null ? Path.of(".") : workspaceRoot;
        return base.toAbsolutePath().normalize();
    }

    /**
     * Resolves {@code .shaft/state} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable state root path
     */
    public static Path stateRoot(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(STATE_ROOT_REL);
    }

    /**
     * Resolves {@code .shaft/state/heal} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable heal state directory
     */
    public static Path healDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(HEAL_STATE_REL);
    }

    /**
     * Resolves {@code .shaft/state/heal/reports} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable heal reports directory
     */
    public static Path healReportsDir(Path workspaceRoot) {
        return healDir(workspaceRoot).resolve("reports");
    }

    /**
     * Resolves {@code .shaft/state/allure/history.jsonl} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable Allure history JSONL path
     */
    public static Path allureHistoryFile(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(ALLURE_STATE_REL).resolve("history.jsonl");
    }

    /**
     * Resolves {@code .shaft/state/doctor} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable Doctor state directory
     */
    public static Path doctorDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(DOCTOR_STATE_REL);
    }

    /**
     * Resolves {@code .shaft/state/doctor/healing-proposals} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable healing proposals directory
     */
    public static Path doctorProposalsDir(Path workspaceRoot) {
        return doctorDir(workspaceRoot).resolve("healing-proposals");
    }

    /**
     * Resolves {@code .shaft/state/traces} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable traces directory
     */
    public static Path tracesDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(TRACES_STATE_REL);
    }

    /**
     * Resolves {@code .shaft/state/passed-results} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable incremental passed-results directory
     */
    public static Path passedResultsDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(PASSED_RESULTS_STATE_REL);
    }

    /**
     * Resolves {@code .shaft/state/.locks} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable lock directory
     */
    public static Path locksDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(LOCKS_STATE_REL);
    }

    /**
     * Resolves {@code .shaft/state/cache/guide-index.json} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return durable guide index cache path
     */
    public static Path guideIndexCacheFile(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(CACHE_STATE_REL).resolve("guide-index.json");
    }

    /**
     * Resolves {@code .shaft/state/retro/ephemeral.json} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return Strike-1 ephemeral retrospective store path
     */
    public static Path ephemeralRetroFile(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(RETRO_EPHEMERAL_REL);
    }

    /**
     * Resolves {@code .shaft/retrospectives/items} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return Strike-2 persistent retrospective items directory
     */
    public static Path retroItemsDir(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(RETRO_ITEMS_DIR_REL);
    }

    /**
     * Resolves {@code .shaft/retrospectives/index.digest.json} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return compact active retrospective digest path
     */
    public static Path retroDigestFile(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(RETRO_DIGEST_REL);
    }

    /**
     * Resolves {@code .shaft/patterns/shaft-patterns.json} under the workspace root.
     *
     * @param workspaceRoot workspace root
     * @return git-trackable project pattern rules path
     */
    public static Path patternsFile(Path workspaceRoot) {
        return normalizeRoot(workspaceRoot).resolve(PATTERNS_FILE_REL);
    }

    /**
     * Infers the enclosing workspace root when {@code artifactPath} lives under {@code target/}
     * or {@code .shaft/}.
     *
     * @param artifactPath target- or .shaft-scoped artifact path
     * @return inferred workspace root when an ancestor segment is {@code target} or {@code .shaft}
     */
    public static Optional<Path> inferWorkspaceRoot(Path artifactPath) {
        if (artifactPath == null) {
            return Optional.empty();
        }
        Path current = artifactPath.toAbsolutePath().normalize();
        while (current != null) {
            Path name = current.getFileName();
            String segment = name == null ? "" : name.toString();
            if ("target".equals(segment) || ".shaft".equals(segment)) {
                return Optional.ofNullable(current.getParent());
            }
            current = current.getParent();
        }
        return Optional.empty();
    }

    /**
     * Resolves the lock directory for a store file, preferring {@code .shaft/state/.locks}
     * when the store lives under a workspace {@code .shaft/} or {@code target/} tree, and
     * falling back to a sibling {@code .locks} directory beside the store file.
     *
     * @param storeFile target store file
     * @return lock directory path
     */
    public static Path resolveLocksDirForStore(Path storeFile) {
        Path normalized = storeFile.toAbsolutePath().normalize();
        Optional<Path> workspace = inferWorkspaceRoot(normalized);
        if (workspace.isPresent()) {
            return locksDir(workspace.get());
        }
        Path parent = normalized.getParent();
        return parent == null ? Path.of(".locks").toAbsolutePath().normalize() : parent.resolve(".locks");
    }

    /**
     * Returns {@code primary} when it is an existing regular file; otherwise returns
     * {@code durableFallback} when present, or {@code primary}.
     *
     * @param primary primary path (typically {@code target/...})
     * @param durableFallback durable fallback path under {@code .shaft/state/...}
     * @return readable path or original primary when neither exists
     */
    public static Path resolveReadableFile(Path primary, Path durableFallback) {
        if (primary != null && Files.isRegularFile(primary)) {
            return primary;
        }
        if (durableFallback != null && Files.isRegularFile(durableFallback)) {
            return durableFallback;
        }
        return primary;
    }

    /**
     * Executes {@code action} while holding both an intra-JVM monitor and an inter-process
     * {@link FileChannel} lock under {@code lockDirectory}.
     *
     * @param lockDirectory directory holding {@code <lockName>.lock}
     * @param lockName lock file base name (sanitized automatically)
     * @param action guarded operation
     * @param <T> return value type
     * @return action result
     */
    public static <T> T withFileLock(Path lockDirectory, String lockName, Supplier<T> action) {
        String safeName = (lockName == null || lockName.isBlank() ? "store" : lockName)
                .replaceAll("[^A-Za-z0-9._-]", "_");
        Path dir = lockDirectory.toAbsolutePath().normalize();
        Path lockPath = dir.resolve(safeName + ".lock").toAbsolutePath().normalize();
        ReentrantLock jvmLock = JVM_LOCKS.computeIfAbsent(lockPath, ignored -> new ReentrantLock());
        jvmLock.lock();
        try {
            Files.createDirectories(dir);
            try (FileChannel channel = FileChannel.open(
                    lockPath, StandardOpenOption.CREATE, StandardOpenOption.WRITE);
                 var ignored = channel.lock()) {
                return action.get();
            }
        } catch (IOException exception) {
            throw new IllegalStateException("Failed to acquire file lock: " + lockPath, exception);
        } finally {
            jvmLock.unlock();
        }
    }

    /**
     * Atomically writes UTF-8 text via a sibling temporary file, {@code FileChannel.force(true)}
     * ({@code fsync}), and {@link StandardCopyOption#ATOMIC_MOVE} (with fallback when the
     * underlying filesystem does not support atomic move).
     *
     * @param target destination file path
     * @param content UTF-8 payload
     * @throws IOException when writing or moving fails
     */
    public static void atomicWriteString(Path target, String content) throws IOException {
        Path absolute = target.toAbsolutePath().normalize();
        Path parent = absolute.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Path tempDir = parent == null ? Path.of(".").toAbsolutePath().normalize() : parent;
        Path temporary = Files.createTempFile(tempDir, ".shaft-atomic-", ".tmp");
        try {
            byte[] bytes = (content == null ? "" : content).getBytes(StandardCharsets.UTF_8);
            try (FileChannel channel = FileChannel.open(
                    temporary,
                    StandardOpenOption.WRITE,
                    StandardOpenOption.TRUNCATE_EXISTING)) {
                ByteBuffer buffer = ByteBuffer.wrap(bytes);
                while (buffer.hasRemaining()) {
                    channel.write(buffer);
                }
                channel.force(true);
            }
            moveAtomically(temporary, absolute);
            temporary = null;
        } finally {
            if (temporary != null) {
                Files.deleteIfExists(temporary);
            }
        }
    }

    private static void moveAtomically(Path source, Path target) throws IOException {
        try {
            Files.move(source, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException ignored) {
            Files.move(source, target, StandardCopyOption.REPLACE_EXISTING);
        }
    }
}
