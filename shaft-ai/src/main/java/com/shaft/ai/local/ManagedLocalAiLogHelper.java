package com.shaft.ai.local;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.ByteBuffer;
import java.nio.channels.SeekableByteChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.AclEntry;
import java.nio.file.attribute.AclEntryPermission;
import java.nio.file.attribute.AclEntryType;
import java.nio.file.attribute.AclFileAttributeView;
import java.nio.file.attribute.BasicFileAttributes;
import java.nio.file.attribute.FileAttribute;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.SecureRandom;
import java.util.Base64;
import java.util.List;
import java.util.Set;

/**
 * Containment, secret-file creation, and log-redaction helpers for {@link ManagedLocalAiProcess}.
 */
final class ManagedLocalAiLogHelper {
    private static final int MAXIMUM_STARTUP_LINE_BYTES = 4 * 1024;
    private static final SecureRandom RANDOM = new SecureRandom();
    private static final Object LOG_WRITE_LOCK = new Object();

    private ManagedLocalAiLogHelper() {
    }

    static void requireContainedLog(Path cache, Path log) throws IOException {
        Path cacheRoot = cache.toAbsolutePath().normalize();
        Path value = log.toAbsolutePath().normalize();
        Path parent = value.getParent();
        Path logs = cacheRoot.resolve("staging/logs");
        if (parent == null || !parent.equals(logs) || !value.startsWith(cacheRoot)) {
            throw new IllegalArgumentException("Managed local AI log must be inside cache staging/logs.");
        }
        Path current = cacheRoot;
        for (Path part : cacheRoot.relativize(parent)) {
            current = current.resolve(part);
            if (Files.exists(current, LinkOption.NOFOLLOW_LINKS)) {
                var attributes = Files.readAttributes(current, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
                if (attributes.isSymbolicLink() || attributes.isOther()) {
                    throw new IllegalArgumentException("Managed local AI log path contains a link or reparse point.");
                }
            }
        }
        if (Files.exists(value, LinkOption.NOFOLLOW_LINKS)) {
            var attributes = Files.readAttributes(value, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
            if (!attributes.isRegularFile() || attributes.isSymbolicLink() || attributes.isOther()) {
                throw new IllegalArgumentException("Managed local AI log leaf is not a regular file.");
            }
        }
    }

    static void reserveLog(Path log) throws IOException {
        try (var ignored = Files.newByteChannel(log, Set.of(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE,
                LinkOption.NOFOLLOW_LINKS))) {
            // The unique leaf is reserved before process launch.
        }
    }

    static Path createKeyFile(Path cache, String key) throws IOException {
        Path directory = cache.toAbsolutePath().normalize().resolve("staging/secrets");
        Files.createDirectories(directory);
        requireOrdinaryDirectoryChain(cache.toAbsolutePath().normalize(), directory);
        if (System.getProperty("os.name").startsWith("Windows")) {
            restrictWindowsOwner(directory);
        }
        Path file = directory.resolve("key-" + secret());
        FileAttribute<?>[] attributes = Files.getFileStore(directory).supportsFileAttributeView("posix")
                ? new FileAttribute<?>[]{PosixFilePermissions.asFileAttribute(
                PosixFilePermissions.fromString("rw-------"))} : new FileAttribute<?>[0];
        try (var channel = Files.newByteChannel(file,
                Set.of(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS), attributes)) {
            channel.write(StandardCharsets.UTF_8.encode(key));
        }
        if (System.getProperty("os.name").startsWith("Windows")) {
            restrictWindowsOwner(file);
        }
        return file;
    }

    private static void restrictWindowsOwner(Path path) throws IOException {
        var view = Files.getFileAttributeView(path, AclFileAttributeView.class, LinkOption.NOFOLLOW_LINKS);
        var owner = Files.getOwner(path, LinkOption.NOFOLLOW_LINKS);
        view.setAcl(List.of(AclEntry.newBuilder()
                .setType(AclEntryType.ALLOW).setPrincipal(owner)
                .setPermissions(AclEntryPermission.values()).build()));
    }

    private static void requireOrdinaryDirectoryChain(Path cache, Path directory) throws IOException {
        Path current = cache;
        for (Path part : cache.relativize(directory)) {
            current = current.resolve(part);
            var attributes = Files.readAttributes(current, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
            if (!attributes.isDirectory() || attributes.isSymbolicLink() || attributes.isOther()) {
                throw new IllegalArgumentException("Managed local AI secret path contains a link or reparse point.");
            }
        }
    }

    static void deleteKeyFile(Path keyFile, Throwable primary) throws IOException {
        try {
            Files.deleteIfExists(keyFile);
        } catch (IOException cleanup) {
            if (primary != null) {
                primary.addSuppressed(cleanup);
                return;
            }
            throw cleanup;
        }
    }

    static String secret() {
        byte[] bytes = new byte[32];
        RANDOM.nextBytes(bytes);
        return Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);
    }

    static Thread captureLog(Path cache, InputStream input, Path log, byte[] prefix, String secret)
            throws IOException {
        long maximumBytes = 1024 * 1024;
        appendSanitizedLog(cache, new ByteArrayInputStream(prefix), log, Set.of(secret), maximumBytes);
        Thread capture = Thread.ofVirtual().name("shaft-local-ai-log").unstarted(() -> {
            try (input) {
                appendSanitizedLog(cache, input, log, Set.of(secret), Math.max(1, maximumBytes - prefix.length));
            } catch (IOException ignored) {
                // Lifecycle status owns launch failure; logging must never mask it.
            }
        });
        capture.start();
        return capture;
    }

    static void appendSanitizedLog(Path cache, InputStream input, Path log, Set<String> secrets,
                                   long maximumBytes) throws IOException {
        requireContainedLog(cache, log);
        ByteArrayOutputStream line = new ByteArrayOutputStream();
        long written = 0;
        boolean discardingOverlongLine = false;
        try (var output = Files.newByteChannel(log, Set.of(StandardOpenOption.WRITE,
                StandardOpenOption.APPEND, LinkOption.NOFOLLOW_LINKS))) {
            int next;
            while ((next = input.read()) >= 0) {
                if (discardingOverlongLine) {
                    if (next == '\n') {
                        discardingOverlongLine = false;
                    }
                    continue;
                }
                if (line.size() >= MAXIMUM_STARTUP_LINE_BYTES) {
                    line.reset();
                    discardingOverlongLine = true;
                    continue;
                }
                line.write(next);
                if (next == '\n') {
                    written += appendSanitizedLine(output, line.toByteArray(), secrets, maximumBytes - written);
                    line.reset();
                    if (written >= maximumBytes) {
                        input.transferTo(java.io.OutputStream.nullOutputStream());
                        return;
                    }
                }
            }
            if (!discardingOverlongLine && line.size() > 0 && written < maximumBytes) {
                appendSanitizedLine(output, line.toByteArray(), secrets, maximumBytes - written);
            }
        }
    }

    private static int appendSanitizedLine(SeekableByteChannel output, byte[] raw,
                                           Set<String> secrets, long remaining) throws IOException {
        byte[] sanitized = redactSecrets(new String(raw, StandardCharsets.UTF_8), secrets).getBytes(StandardCharsets.UTF_8);
        int length = (int) Math.min(Math.max(0, remaining), sanitized.length);
        synchronized (LOG_WRITE_LOCK) {
            ByteBuffer buffer = ByteBuffer.wrap(sanitized, 0, length);
            while (buffer.hasRemaining()) {
                output.write(buffer);
            }
        }
        return length;
    }

    static void writeSanitizedLog(Path cache, InputStream input, Path log, Set<String> secrets, long maximumBytes)
            throws IOException {
        if (maximumBytes < 1) {
            throw new IllegalArgumentException("Log byte ceiling must be positive.");
        }
        requireContainedLog(cache, log);
        ensureParentDirectory(log);
        requireContainedLog(cache, log);
        if (!Files.exists(log, LinkOption.NOFOLLOW_LINKS)) {
            reserveLog(log);
        }
        byte[] raw = input.readNBytes((int) Math.min(Integer.MAX_VALUE, maximumBytes * 4 + 1));
        byte[] sanitized = redactSecrets(new String(raw, StandardCharsets.UTF_8), secrets).getBytes(StandardCharsets.UTF_8);
        int length = (int) Math.min(maximumBytes, sanitized.length);
        try (var output = Files.newByteChannel(log, Set.of(StandardOpenOption.WRITE,
                StandardOpenOption.TRUNCATE_EXISTING, LinkOption.NOFOLLOW_LINKS))) {
            output.write(ByteBuffer.wrap(sanitized, 0, length));
        }
        input.transferTo(java.io.OutputStream.nullOutputStream());
    }

    static Path ensureParentDirectory(Path file) throws IOException {
        Path parent = file.toAbsolutePath().normalize().getParent();
        if (parent == null) {
            throw new IllegalArgumentException("Log path must have a parent directory.");
        }
        Files.createDirectories(parent);
        return parent;
    }

    private static String redactSecrets(String rawText, Set<String> secrets) {
        String text = rawText
                .replaceAll("(?i)authorization\\s*:\\s*bearer\\s+\\S+", "Authorization: [REDACTED]")
                .replaceAll("(?i)--api-key\\s+\\S+", "--api-key [REDACTED]");
        for (String secret : secrets) {
            if (secret != null && !secret.isEmpty()) {
                text = text.replace(secret, "[REDACTED]");
            }
        }
        return text;
    }
}
