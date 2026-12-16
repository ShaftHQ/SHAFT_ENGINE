package com.shaft.dashboard.results;

import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpExchange;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.OutputStream;
import java.nio.ByteBuffer;
import java.nio.channels.SeekableByteChannel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.Locale;
import java.util.Set;

/**
 * HTTP {@code 206 Partial Content} / {@code Accept-Ranges: bytes} seekable media streamer
 * for {@code .mp4} and {@code .webm} test recordings. Enforces canonical {@code toRealPath()}
 * containment, symlink rejection, and sandbox CSP headers.
 */
public final class MediaStreamer {

    private static final Set<String> MEDIA_EXTENSIONS = Set.of(".mp4", ".webm");
    private static final int STREAM_BUFFER_BYTES = 64 * 1024;

    record ByteRange(long start, long end, long totalSize) {
        long length() {
            return end - start + 1L;
        }
    }

    private final ResultInspector resultInspector;

    /** Creates a media streamer rooted at {@code repoRoot}. */
    public MediaStreamer(Path repoRoot) {
        this.resultInspector = new ResultInspector(repoRoot);
    }

    /**
     * Resolves a contained non-symlink media file under active or archived results directories.
     */
    public Path resolveMediaFile(@Nullable String file, @Nullable String archiveFolder) throws IOException {
        return resultInspector.resolveContainedResultsFile(file, archiveFolder, MEDIA_EXTENSIONS);
    }

    /**
     * Serves the media file over HTTP, handling {@code Range} requests with {@code 206 Partial Content}
     * or {@code 416 Range Not Satisfiable}.
     */
    public void serve(HttpExchange ex, @Nullable String file, @Nullable String archiveFolder) throws IOException {
        Path mediaFile = resolveMediaFile(file, archiveFolder);
        long size = Files.size(mediaFile);
        String contentType = detectContentType(mediaFile);
        String rangeHeader = ex.getRequestHeaders().getFirst("Range");

        Headers h = ex.getResponseHeaders();
        applyMediaSecurityHeaders(h);
        h.set("Accept-Ranges", "bytes");

        if (rangeHeader == null || rangeHeader.isBlank()) {
            h.set("Content-Type", contentType);
            ex.sendResponseHeaders(200, size);
            streamRange(mediaFile, 0L, size, ex.getResponseBody());
            return;
        }

        ByteRange range = parseByteRange(rangeHeader, size);
        if (range == null) {
            h.set("Content-Range", "bytes */" + size);
            ex.sendResponseHeaders(416, -1);
            return;
        }

        h.set("Content-Type", contentType);
        h.set("Content-Range", "bytes " + range.start() + "-" + range.end() + "/" + size);
        ex.sendResponseHeaders(206, range.length());
        streamRange(mediaFile, range.start(), range.length(), ex.getResponseBody());
    }

    static @Nullable ByteRange parseByteRange(@Nullable String rawHeader, long totalSize) {
        String spec = extractSingleRangeSpec(rawHeader, totalSize);
        if (spec == null) {
            return null;
        }
        int dash = spec.indexOf('-');
        if (dash < 0) {
            return null;
        }
        String startPart = spec.substring(0, dash).trim();
        String endPart = spec.substring(dash + 1).trim();
        return parseRangeParts(startPart, endPart, totalSize);
    }

    private static @Nullable String extractSingleRangeSpec(@Nullable String rawHeader, long totalSize) {
        if (rawHeader == null || totalSize <= 0L) {
            return null;
        }
        String header = rawHeader.trim();
        if (!header.toLowerCase(Locale.ROOT).startsWith("bytes=")) {
            return null;
        }
        String spec = header.substring("bytes=".length()).trim();
        if (spec.isEmpty() || spec.indexOf(',') >= 0) {
            return null;
        }
        return spec;
    }

    private static @Nullable ByteRange parseRangeParts(String startPart, String endPart, long totalSize) {
        try {
            if (startPart.isEmpty()) {
                return parseSuffixRange(endPart, totalSize);
            }
            long start = Long.parseLong(startPart);
            if (start < 0L || start >= totalSize) {
                return null;
            }
            long end = endPart.isEmpty() ? totalSize - 1L : Math.min(Long.parseLong(endPart), totalSize - 1L);
            if (end < start) {
                return null;
            }
            return new ByteRange(start, end, totalSize);
        } catch (NumberFormatException e) {
            return null;
        }
    }

    private static @Nullable ByteRange parseSuffixRange(String endPart, long totalSize) {
        if (endPart.isEmpty()) {
            return null;
        }
        try {
            long suffix = Long.parseLong(endPart);
            if (suffix <= 0L) {
                return null;
            }
            long start = Math.max(0L, totalSize - suffix);
            return new ByteRange(start, totalSize - 1L, totalSize);
        } catch (NumberFormatException e) {
            return null;
        }
    }

    private static void streamRange(Path file, long start, long length, OutputStream responseBody)
            throws IOException {
        try (SeekableByteChannel channel = Files.newByteChannel(file, StandardOpenOption.READ);
                OutputStream os = responseBody) {
            channel.position(start);
            ByteBuffer buffer = ByteBuffer.allocate(STREAM_BUFFER_BYTES);
            long remaining = length;
            while (remaining > 0L) {
                buffer.clear();
                if (remaining < buffer.capacity()) {
                    buffer.limit((int) remaining);
                }
                int read = channel.read(buffer);
                if (read <= 0) {
                    break;
                }
                os.write(buffer.array(), 0, read);
                remaining -= read;
            }
        }
    }

    private static void applyMediaSecurityHeaders(Headers headers) {
        headers.set("Cache-Control", "no-store");
        headers.set("X-Content-Type-Options", "nosniff");
        headers.set("X-Frame-Options", "DENY");
        headers.set("Referrer-Policy", "no-referrer");
        headers.set("Content-Security-Policy", "default-src 'none'; sandbox");
    }

    private static String detectContentType(Path mediaFile) {
        Path fn = mediaFile.getFileName();
        String name = fn == null ? "" : fn.toString().toLowerCase(Locale.ROOT);
        return name.endsWith(".webm") ? "video/webm" : "video/mp4";
    }
}
