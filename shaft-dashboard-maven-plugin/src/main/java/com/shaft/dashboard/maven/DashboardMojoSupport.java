package com.shaft.dashboard.maven;

import com.shaft.dashboard.DashboardFacade;
import org.apache.maven.plugin.logging.Log;
import org.jspecify.annotations.Nullable;

import java.io.File;
import java.io.PrintWriter;
import java.io.Writer;
import java.nio.file.Path;
import java.util.function.Consumer;

/**
 * Shared repository resolution and Maven log bridging helpers for {@code shaft-dashboard-maven-plugin} Mojos.
 */
final class DashboardMojoSupport {

    private DashboardMojoSupport() {
        throw new IllegalStateException("Utility class");
    }

    static Path resolveRepoRoot(@Nullable File repoDir) {
        String raw = repoDir != null ? repoDir.getAbsolutePath() : ".";
        return DashboardFacade.resolveRepoRoot(raw);
    }

    static PrintWriter lineWriter(Consumer<String> sink) {
        return new PrintWriter(new LineBufferingWriter(sink), true);
    }

    static PrintWriter infoLogWriter(Log log) {
        return lineWriter(log::info);
    }

    static PrintWriter errorLogWriter(Log log) {
        return lineWriter(log::error);
    }

    private static final class LineBufferingWriter extends Writer {
        private final Consumer<String> sink;
        private final StringBuilder buffer = new StringBuilder();

        LineBufferingWriter(Consumer<String> sink) {
            this.sink = sink;
        }

        @Override
        public synchronized void write(char[] cbuf, int off, int len) {
            for (int i = off; i < off + len; i++) {
                char c = cbuf[i];
                if (c == '\n') {
                    flushLine();
                } else if (c != '\r') {
                    buffer.append(c);
                }
            }
        }

        private void flushLine() {
            if (!buffer.isEmpty()) {
                sink.accept(buffer.toString());
                buffer.setLength(0);
            }
        }

        @Override
        public synchronized void flush() {
            flushLine();
        }

        @Override
        public synchronized void close() {
            flushLine();
        }
    }
}
