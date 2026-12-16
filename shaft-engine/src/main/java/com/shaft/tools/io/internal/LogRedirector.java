package com.shaft.tools.io.internal;

import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.Logger;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Objects;

/**
 * Redirects an {@link OutputStream} (such as {@code System.out} / {@code System.err}) into a
 * Log4j2 {@link Logger}, buffering partial lines per thread and coalescing carriage-return
 * ({@code \r}) overwrites in place until {@code \n} or stream close.
 */
public class LogRedirector extends OutputStream {
    private static final class ThreadBuffer {
        final ByteArrayOutputStream buffer = new ByteArrayOutputStream();
        boolean pendingCarriageReturn;
    }

    private final Logger logger;
    private final Level level;
    private final ThreadLocal<ThreadBuffer> threadBuffers = ThreadLocal.withInitial(ThreadBuffer::new);

    public LogRedirector(Logger logger, Level level) {
        this.logger = logger;
        this.level = level;
    }

    @Override
    public void write(byte[] b) {
        write(b, 0, b.length);
    }

    @Override
    public void write(byte[] b, int off, int len) {
        Objects.checkFromIndexSize(off, len, b.length);
        ThreadBuffer tb = threadBuffers.get();
        int end = off + len;
        int segmentStart = off;
        for (int i = off; i < end; i++) {
            byte current = b[i];
            if (current == '\n') {
                appendSegment(tb, b, segmentStart, i);
                flushBuffer(tb);
                segmentStart = i + 1;
            } else if (current == '\r') {
                appendSegment(tb, b, segmentStart, i);
                tb.pendingCarriageReturn = true;
                segmentStart = i + 1;
            }
        }
        appendSegment(tb, b, segmentStart, end);
    }

    @Override
    public void write(int b) {
        ThreadBuffer tb = threadBuffers.get();
        if (b == '\n') {
            flushBuffer(tb);
        } else if (b == '\r') {
            tb.pendingCarriageReturn = true;
        } else {
            if (tb.pendingCarriageReturn) {
                tb.buffer.reset();
                tb.pendingCarriageReturn = false;
            }
            tb.buffer.write(b);
        }
    }

    private static void appendSegment(ThreadBuffer tb, byte[] b, int start, int end) {
        if (end <= start) {
            return;
        }
        if (tb.pendingCarriageReturn) {
            tb.buffer.reset();
            tb.pendingCarriageReturn = false;
        }
        tb.buffer.write(b, start, end - start);
    }

    private void flushBuffer(ThreadBuffer tb) {
        tb.pendingCarriageReturn = false;
        if (tb.buffer.size() > 0) {
            logger.log(level, tb.buffer.toString(StandardCharsets.UTF_8));
            tb.buffer.reset();
        }
    }

    @Override
    public void flush() {
        flushBuffer(threadBuffers.get());
    }

    @Override
    public void close() {
        flush();
        threadBuffers.remove();
    }
}
