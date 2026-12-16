package com.shaft.driver.internal;

import javax.annotation.Nullable;
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;
import java.util.Locale;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Supplier;

/**
 * Suite/JVM-scoped single-flight upload cache for cloud mobile app binaries (BrowserStack and LambdaTest).
 *
 * <p>Deduplicates concurrent and sequential uploads of the same binary across threads, test classes,
 * retries, and per-method {@link com.shaft.properties.internal.Properties#clearForCurrentThread()}
 * resets. Cleared at suite teardown by lifecycle listeners so long-lived daemon JVMs pick up fresh
 * runs cleanly while binary rebuilds also invalidate keys via size, mtime, and SHA-256.
 */
public final class CloudAppUploadCache {
    private static final int HASH_BUFFER_BYTES = 64 * 1024;
    private static final ConcurrentMap<AppUploadKey, CompletableFuture<UploadedApp>> UPLOAD_CACHE =
            new ConcurrentHashMap<>();
    private static final ConcurrentMap<DigestKey, CompletableFuture<String>> DIGEST_CACHE =
            new ConcurrentHashMap<>();
    private static final ConcurrentMap<AppUrlKey, UploadedApp> BY_APP_URL =
            new ConcurrentHashMap<>();

    private CloudAppUploadCache() {
    }

    /**
     * Supported cloud mobile device providers.
     */
    public enum Provider {
        BROWSERSTACK,
        LAMBDATEST
    }

    /**
     * Cache key identifying one binary upload target.
     */
    public record AppUploadKey(
            Provider provider,
            String lowercasedUsername,
            String resolvedCustomId,
            Path canonicalPath,
            long fileSize,
            long lastModifiedMillis,
            String sha256) {
    }

    /**
     * Cached metadata for an uploaded app binary.
     */
    public record UploadedApp(
            String appUrl,
            String resolvedFileName,
            String sha256) {
    }

    private record DigestKey(Path canonicalPath, long fileSize, long lastModifiedMillis) {
    }

    private record AppUrlKey(Provider provider, String appUrl) {
    }

    /**
     * Returns a cached {@link UploadedApp} for the resolved key or executes {@code uploader} once
     * across all concurrent callers for that key.
     *
     * <p>The upload executes outside any {@link ConcurrentHashMap} bucket lock. Concurrent threads
     * join the same {@link CompletableFuture}. If the upload fails, the failed entry is evicted before
     * completing the future exceptionally so subsequent retries re-attempt cleanly.
     *
     * @param provider         cloud provider
     * @param username         provider account username (normalized to lowercase)
     * @param resolvedCustomId resolved custom id / app label sent to the upload API
     * @param appPath          local app binary path
     * @param uploader         single-flight upload supplier returning the immutable {@code app_url}
     * @return the cached or newly uploaded {@link UploadedApp}
     */
    public static UploadedApp getOrUpload(
            Provider provider,
            @Nullable String username,
            @Nullable String resolvedCustomId,
            Path appPath,
            Supplier<String> uploader) {
        Objects.requireNonNull(provider, "provider");
        Objects.requireNonNull(appPath, "appPath");
        Objects.requireNonNull(uploader, "uploader");

        Path canonicalPath = canonicalize(appPath);
        long fileSize = -1L;
        long lastModifiedMillis = -1L;
        if (Files.isRegularFile(canonicalPath)) {
            try {
                fileSize = Files.size(canonicalPath);
                lastModifiedMillis = Files.getLastModifiedTime(canonicalPath).toMillis();
            } catch (IOException exception) {
                throw new UncheckedIOException("Failed to inspect app binary metadata: " + canonicalPath, exception);
            }
        }
        String sha256 = resolveSha256(canonicalPath, fileSize, lastModifiedMillis);
        AppUploadKey key = new AppUploadKey(
                provider,
                normalizeUsername(username),
                resolvedCustomId == null ? "" : resolvedCustomId,
                canonicalPath,
                fileSize,
                lastModifiedMillis,
                sha256);
        Path fileNamePath = canonicalPath.getFileName();
        String resolvedFileName = fileNamePath == null ? "" : fileNamePath.toString();

        CompletableFuture<UploadedApp> existing = UPLOAD_CACHE.get(key);
        if (existing == null) {
            CompletableFuture<UploadedApp> created = new CompletableFuture<>();
            existing = UPLOAD_CACHE.putIfAbsent(key, created);
            if (existing == null) {
                try {
                    String appUrl = Objects.requireNonNull(uploader.get(), "Uploaded appUrl must not be null");
                    if (appUrl.isBlank()) {
                        throw new IllegalStateException("Uploaded appUrl must not be blank");
                    }
                    UploadedApp uploaded = new UploadedApp(appUrl, resolvedFileName, sha256);
                    BY_APP_URL.put(new AppUrlKey(provider, appUrl), uploaded);
                    created.complete(uploaded);
                    return uploaded;
                } catch (Throwable failure) {
                    UPLOAD_CACHE.remove(key, created);
                    created.completeExceptionally(failure);
                    throw rethrow(failure);
                }
            }
        }
        try {
            return existing.join();
        } catch (CompletionException exception) {
            Throwable cause = exception.getCause();
            throw rethrow(cause != null ? cause : exception);
        }
    }

    /**
     * Looks up a previously uploaded app in the current session by its immutable {@code app_url}.
     *
     * @param provider cloud provider
     * @param appUrl   uploaded app id (e.g. {@code bs://...} or {@code lt://...})
     * @return matching {@link UploadedApp} if uploaded during this session
     */
    public static Optional<UploadedApp> findByAppUrl(Provider provider, @Nullable String appUrl) {
        if (provider == null || appUrl == null || appUrl.isBlank()) {
            return Optional.empty();
        }
        return Optional.ofNullable(BY_APP_URL.get(new AppUrlKey(provider, appUrl)));
    }

    /**
     * Clears all cached uploads and file digests (intended for suite teardown).
     */
    public static void clear() {
        UPLOAD_CACHE.clear();
        DIGEST_CACHE.clear();
        BY_APP_URL.clear();
    }

    private static String normalizeUsername(@Nullable String username) {
        return username == null ? "" : username.trim().toLowerCase(Locale.ROOT);
    }

    private static Path canonicalize(Path appPath) {
        try {
            return appPath.toRealPath();
        } catch (IOException ignored) {
            return appPath.toAbsolutePath().normalize();
        }
    }

    private static String resolveSha256(Path canonicalPath, long fileSize, long lastModifiedMillis) {
        if (fileSize < 0 || lastModifiedMillis < 0) {
            return "";
        }
        DigestKey digestKey = new DigestKey(canonicalPath, fileSize, lastModifiedMillis);
        CompletableFuture<String> existing = DIGEST_CACHE.get(digestKey);
        if (existing == null) {
            CompletableFuture<String> created = new CompletableFuture<>();
            existing = DIGEST_CACHE.putIfAbsent(digestKey, created);
            if (existing == null) {
                try {
                    String digest = computeSha256(canonicalPath);
                    created.complete(digest);
                    return digest;
                } catch (Throwable failure) {
                    DIGEST_CACHE.remove(digestKey, created);
                    created.completeExceptionally(failure);
                    throw rethrow(failure);
                }
            }
        }
        try {
            return existing.join();
        } catch (CompletionException exception) {
            Throwable cause = exception.getCause();
            throw rethrow(cause != null ? cause : exception);
        }
    }

    private static String computeSha256(Path path) {
        try {
            MessageDigest digest = MessageDigest.getInstance("SHA-256");
            byte[] buffer = new byte[HASH_BUFFER_BYTES];
            try (InputStream input = Files.newInputStream(path)) {
                int read;
                while ((read = input.read(buffer)) != -1) {
                    digest.update(buffer, 0, read);
                }
            }
            return HexFormat.of().formatHex(digest.digest());
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 MessageDigest unavailable", exception);
        } catch (IOException exception) {
            throw new UncheckedIOException("Failed to hash app binary: " + path, exception);
        }
    }

    private static RuntimeException rethrow(Throwable failure) {
        if (failure instanceof Error error) {
            throw error;
        }
        if (failure instanceof RuntimeException runtimeException) {
            return runtimeException;
        }
        return new IllegalStateException(failure);
    }
}
