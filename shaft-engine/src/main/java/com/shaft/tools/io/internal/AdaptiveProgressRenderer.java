package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import org.apache.logging.log4j.Level;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.PrintStream;
import java.nio.charset.Charset;
import java.nio.charset.CharsetEncoder;
import java.nio.charset.StandardCharsets;
import java.util.Locale;
import java.util.Objects;
import java.util.function.BiConsumer;

/**
 * Zero-dependency adaptive progress renderer supporting interactive {@code tty}, non-interactive
 * {@code milestone}, and {@code off} modes.
 *
 * <p>In {@code tty} mode, frames are clamped to {@code min(detectedColumns, maxWidth)} and rendered
 * in-place with {@code \r\u001b[2K}. In {@code milestone} mode, zero {@code \r} frames are emitted;
 * instead discrete newline-delimited heartbeats are logged every 15s or 25% budget increment.</p>
 */
final class AdaptiveProgressRenderer {
    static final String ANSI_BRIGHT_GREEN = "\u001b[32;1m";
    static final String ANSI_DIM = "\u001b[2m";
    static final String ANSI_AMBER = "\u001b[33;1m";
    static final String ANSI_RESET = "\u001b[0m";
    static final String CLEAR_LINE = "\r\u001b[2K";

    private static final long MILESTONE_INTERVAL_MS = 15_000L;
    private static final char[] BRAILLE_SPINNER = {'⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏'};
    private static final char[] ASCII_SPINNER = {'|', '/', '-', '\\'};

    enum Mode {
        TTY,
        MILESTONE,
        OFF
    }

    enum Style {
        MODERN,
        BLOCK,
        ASCII
    }

    record TerminalEnvironment(
            boolean hasConsole,
            String term,
            String ci,
            String subprocessHud,
            String noColor,
            boolean cucumberAnsiDisabled,
            int detectedColumns,
            Charset consoleCharset) {

        // System.console() can return null when redirected (JDK 25+); isTerminal() guards JDK 22-24 non-null non-TTY consoles.
        @SuppressWarnings("SystemConsoleNull")
        static TerminalEnvironment current() {
            boolean consolePresent = false;
            Charset charset = Charset.defaultCharset();
            try {
                var console = System.console();
                if (console != null && console.isTerminal()) {
                    consolePresent = true;
                    charset = console.charset();
                }
            } catch (SecurityException ignored) {
                consolePresent = false;
            }
            boolean ansiDisabled = Properties.cucumber != null && Properties.cucumber.cucumberAnsiColorsDisabled();
            return new TerminalEnvironment(
                    consolePresent,
                    System.getenv("TERM"),
                    System.getenv("CI"),
                    System.getenv("SHAFT_SUBPROCESS_HUD"),
                    System.getenv("NO_COLOR"),
                    ansiDisabled,
                    parsePositiveInt(System.getenv("COLUMNS"), 80),
                    charset);
        }
    }

    private final Object renderLock = new Object();
    private final String taskName;
    private final Mode mode;
    private final Style style;
    private final boolean ansiColorEnabled;
    private final int maxWidth;
    private final PrintStream ttyOut;
    private final BiConsumer<Level, String> milestoneOut;

    private boolean renderedAnyTtyFrame;
    private boolean emittedAnyMilestone;
    private boolean timedOut;
    private long lastMilestoneMillis = Long.MIN_VALUE;
    private int lastQuarterBucket;

    AdaptiveProgressRenderer(
            String taskName,
            String configuredMode,
            String configuredStyle,
            int configuredMaxWidth,
            TerminalEnvironment env) {
        this(taskName, configuredMode, configuredStyle, configuredMaxWidth, env,
                defaultTtyStream(), AdaptiveProgressRenderer::defaultMilestoneLog);
    }

    AdaptiveProgressRenderer(
            String taskName,
            String configuredMode,
            String configuredStyle,
            int configuredMaxWidth,
            TerminalEnvironment env,
            PrintStream ttyOut,
            BiConsumer<Level, String> milestoneOut) {
        this.taskName = (taskName == null || taskName.isBlank()) ? "Working..." : taskName.strip();
        TerminalEnvironment effectiveEnv = Objects.requireNonNull(env, "env");
        this.mode = resolveMode(configuredMode, effectiveEnv);
        this.style = resolveStyle(configuredStyle, effectiveEnv.consoleCharset());
        this.ansiColorEnabled = isAnsiColorEnabled(effectiveEnv);
        this.maxWidth = resolveMaxWidth(effectiveEnv.detectedColumns(), configuredMaxWidth);
        this.ttyOut = Objects.requireNonNull(ttyOut, "ttyOut");
        this.milestoneOut = Objects.requireNonNull(milestoneOut, "milestoneOut");
    }

    Mode mode() {
        return mode;
    }

    Style style() {
        return style;
    }

    int maxWidth() {
        return maxWidth;
    }

    boolean ansiColorEnabled() {
        return ansiColorEnabled;
    }

    static Mode resolveMode(String configuredMode, TerminalEnvironment env) {
        String normalized = configuredMode == null ? "auto" : configuredMode.trim().toLowerCase(Locale.ROOT);
        return switch (normalized) {
            case "off" -> Mode.OFF;
            case "tty" -> Mode.TTY;
            case "milestone" -> Mode.MILESTONE;
            default -> isInteractiveTty(env) ? Mode.TTY : Mode.MILESTONE;
        };
    }

    static boolean isInteractiveTty(TerminalEnvironment env) {
        return env.hasConsole()
                && !"dumb".equalsIgnoreCase(trimToEmpty(env.term()))
                && isUnsetFlag(env.ci())
                && isUnsetFlag(env.subprocessHud());
    }

    static boolean isAnsiColorEnabled(TerminalEnvironment env) {
        return !env.cucumberAnsiDisabled() && (env.noColor() == null || env.noColor().isEmpty());
    }

    static Style resolveStyle(String configuredStyle, Charset charset) {
        String normalized = configuredStyle == null ? "modern" : configuredStyle.trim().toLowerCase(Locale.ROOT);
        if ("ascii".equals(normalized)) {
            return Style.ASCII;
        }
        if ("block".equals(normalized)) {
            return canEncode(charset, "█░⠋") ? Style.BLOCK : Style.ASCII;
        }
        return canEncode(charset, "━─⠋") ? Style.MODERN : Style.ASCII;
    }

    static int resolveMaxWidth(int detectedColumns, int configuredMaxWidth) {
        int cols = detectedColumns > 0 ? detectedColumns : 80;
        int max = configuredMaxWidth > 0 ? configuredMaxWidth : 76;
        return Math.max(16, Math.min(cols, max));
    }

    void renderTick(long elapsedMillis, int timeoutSeconds, int tickIndex) {
        synchronized (renderLock) {
            if (mode == Mode.OFF || timedOut) {
                return;
            }
            if (mode == Mode.TTY) {
                ttyOut.print(CLEAR_LINE + formatTtyFrame(elapsedMillis, timeoutSeconds, tickIndex));
                ttyOut.flush();
                renderedAnyTtyFrame = true;
            } else {
                maybeEmitMilestone(elapsedMillis, timeoutSeconds);
            }
        }
    }

    void renderTimeout(int timeoutSeconds) {
        synchronized (renderLock) {
            if (mode == Mode.OFF || timedOut) {
                return;
            }
            timedOut = true;
            String timeoutText = formatTimeoutLine(timeoutSeconds);
            if (mode == Mode.TTY) {
                String prefix = ansiColorEnabled ? CLEAR_LINE + ANSI_AMBER : CLEAR_LINE;
                String suffix = ansiColorEnabled ? ANSI_RESET : "";
                ttyOut.println(prefix + timeoutText + suffix);
                ttyOut.flush();
                renderedAnyTtyFrame = true;
            } else {
                milestoneOut.accept(Level.WARN, timeoutText);
                emittedAnyMilestone = true;
            }
        }
    }

    void finish(long elapsedMillis) {
        synchronized (renderLock) {
            if (mode == Mode.OFF || timedOut) {
                return;
            }
            if (mode == Mode.TTY && renderedAnyTtyFrame) {
                ttyOut.print(CLEAR_LINE);
                ttyOut.flush();
            } else if (mode == Mode.MILESTONE && emittedAnyMilestone) {
                milestoneOut.accept(Level.INFO, taskName + " completed in " + formatElapsed(elapsedMillis));
            }
        }
    }

    String formatTtyFrame(long elapsedMillis, int timeoutSeconds, int tickIndex) {
        long safeTimeoutMs = Math.max(1L, timeoutSeconds) * 1000L;
        long clampedElapsedMs = Math.max(0L, Math.min(elapsedMillis, safeTimeoutMs));
        int pct = (int) Math.min(99L, (clampedElapsedMs * 100L) / safeTimeoutMs);
        long elapsedSec = clampedElapsedMs / 1000L;

        char spinner = style == Style.ASCII
                ? ASCII_SPINNER[Math.floorMod(tickIndex, ASCII_SPINNER.length)]
                : BRAILLE_SPINNER[Math.floorMod(tickIndex, BRAILLE_SPINNER.length)];
        String suffix = " " + pct + "% (" + elapsedSec + "s/" + Math.max(1, timeoutSeconds) + "s)";

        int availableAfterEnds = maxWidth - 2 - suffix.length();
        if (availableAfterEnds < 8) {
            String compact = spinner + " " + pct + "% (" + elapsedSec + "s/" + Math.max(1, timeoutSeconds) + "s)";
            return truncateVisible(compact, maxWidth);
        }

        int barTotalWidth = Math.max(5, Math.min(20, availableAfterEnds / 2));
        int labelBudget = availableAfterEnds - barTotalWidth - 1;
        String label = labelBudget > 0 ? truncateLabel(taskName, labelBudget, style != Style.ASCII) : "";
        String bar = renderBar(barTotalWidth, pct);

        StringBuilder sb = new StringBuilder(maxWidth + 32);
        if (ansiColorEnabled) {
            sb.append(ANSI_BRIGHT_GREEN).append(spinner).append(ANSI_RESET);
        } else {
            sb.append(spinner);
        }
        sb.append(' ');
        if (!label.isEmpty()) {
            sb.append(label).append(' ');
        }
        sb.append(bar).append(suffix);
        return sb.toString();
    }

    private String renderBar(int barTotalWidth, int pct) {
        if (style == Style.ASCII) {
            return renderAsciiBar(barTotalWidth, pct);
        }
        return renderUnicodeBar(barTotalWidth, pct);
    }

    private String renderAsciiBar(int barTotalWidth, int pct) {
        int innerWidth = Math.max(3, barTotalWidth - 2);
        int filled = (int) Math.round((pct / 100.0) * innerWidth);
        StringBuilder bar = new StringBuilder(innerWidth + 2);
        bar.append('[');
        for (int i = 0; i < innerWidth; i++) {
            bar.append(asciiBarGlyph(i, filled, innerWidth));
        }
        bar.append(']');
        return bar.toString();
    }

    private static char asciiBarGlyph(int index, int filled, int innerWidth) {
        if (index >= filled) {
            return ' ';
        }
        return (index == filled - 1 && filled < innerWidth) ? '>' : '=';
    }

    private String renderUnicodeBar(int barTotalWidth, int pct) {
        char fillChar = style == Style.BLOCK ? '█' : '━';
        char emptyChar = style == Style.BLOCK ? '░' : '─';
        int filled = Math.max(0, (int) Math.round((pct / 100.0) * barTotalWidth));
        String filledPart = String.valueOf(fillChar).repeat(filled);
        String emptyPart = String.valueOf(emptyChar).repeat(Math.max(0, barTotalWidth - filled));
        if (!ansiColorEnabled) {
            return filledPart + emptyPart;
        }
        StringBuilder bar = new StringBuilder(barTotalWidth + 24);
        if (!filledPart.isEmpty()) {
            bar.append(ANSI_BRIGHT_GREEN).append(filledPart).append(ANSI_RESET);
        }
        if (!emptyPart.isEmpty()) {
            bar.append(ANSI_DIM).append(emptyPart).append(ANSI_RESET);
        }
        return bar.toString();
    }

    private void maybeEmitMilestone(long elapsedMillis, int timeoutSeconds) {
        long safeTimeoutMs = Math.max(1L, timeoutSeconds) * 1000L;
        int currentQuarter = (int) Math.min(3L, (Math.max(0L, elapsedMillis) * 4L) / safeTimeoutMs);
        if (!emittedAnyMilestone) {
            lastQuarterBucket = currentQuarter;
            lastMilestoneMillis = elapsedMillis;
            emittedAnyMilestone = true;
            int pct = (int) Math.min(99L, (Math.max(0L, elapsedMillis) * 100L) / safeTimeoutMs);
            milestoneOut.accept(Level.INFO, formatMilestoneLine(elapsedMillis, timeoutSeconds, pct));
            return;
        }
        boolean quarterCrossed = currentQuarter > lastQuarterBucket;
        boolean intervalReached = elapsedMillis - lastMilestoneMillis >= MILESTONE_INTERVAL_MS;
        if (quarterCrossed || intervalReached) {
            lastQuarterBucket = Math.max(lastQuarterBucket, currentQuarter);
            lastMilestoneMillis = elapsedMillis;
            int pct = (int) Math.min(99L, (Math.max(0L, elapsedMillis) * 100L) / safeTimeoutMs);
            milestoneOut.accept(Level.INFO, formatMilestoneLine(elapsedMillis, timeoutSeconds, pct));
        }
    }

    private String formatMilestoneLine(long elapsedMillis, int timeoutSeconds, int pct) {
        return taskName + " in progress: " + pct + "% (" + formatElapsed(elapsedMillis) + " / " + Math.max(1, timeoutSeconds) + "s)";
    }

    private String formatTimeoutLine(int timeoutSeconds) {
        String tag = "[TIMEOUT after " + Math.max(1, timeoutSeconds) + "s]";
        if (mode != Mode.TTY) {
            return taskName + " " + tag;
        }
        int budgetForName = maxWidth - tag.length() - 1;
        if (budgetForName <= 0) {
            return truncateVisible(tag, maxWidth);
        }
        return truncateLabel(taskName, budgetForName, style != Style.ASCII) + " " + tag;
    }

    private static String formatElapsed(long elapsedMillis) {
        long clamped = Math.max(0L, elapsedMillis);
        if (clamped < 10_000L) {
            return String.format(Locale.ROOT, "%.1fs", clamped / 1000.0);
        }
        return (clamped / 1000L) + "s";
    }

    private static String truncateLabel(String text, int maxLen, boolean unicodeEllipsis) {
        if (maxLen <= 0) {
            return "";
        }
        if (text.length() <= maxLen) {
            return text;
        }
        if (maxLen == 1) {
            return unicodeEllipsis ? "…" : ".";
        }
        if (unicodeEllipsis) {
            return text.substring(0, maxLen - 1) + "…";
        }
        if (maxLen <= 3) {
            return text.substring(0, maxLen);
        }
        return text.substring(0, maxLen - 3) + "...";
    }

    private static String truncateVisible(String text, int maxLen) {
        if (text.length() <= maxLen) {
            return text;
        }
        return text.substring(0, Math.max(0, maxLen));
    }

    private static boolean canEncode(Charset charset, String sample) {
        if (charset == null) {
            return false;
        }
        CharsetEncoder encoder = charset.newEncoder();
        return encoder.canEncode(sample);
    }

    private static boolean isUnsetFlag(String value) {
        if (value == null || value.isBlank()) {
            return true;
        }
        String trimmed = value.trim();
        return "false".equalsIgnoreCase(trimmed) || "0".equals(trimmed);
    }

    private static String trimToEmpty(String value) {
        return value == null ? "" : value.trim();
    }

    private static int parsePositiveInt(String raw, int fallback) {
        if (raw == null || raw.isBlank()) {
            return fallback;
        }
        try {
            int parsed = Integer.parseInt(raw.trim());
            return parsed > 0 ? parsed : fallback;
        } catch (NumberFormatException ignored) {
            return fallback;
        }
    }

    private static PrintStream defaultTtyStream() {
        try {
            return new PrintStream(new FileOutputStream(FileDescriptor.err), true, StandardCharsets.UTF_8);
        } catch (SecurityException ignored) {
            return System.err;
        }
    }

    private static void defaultMilestoneLog(Level level, String message) {
        if (Properties.reporting != null) {
            ReportManagerHelper.logDiscrete(message, level);
        } else {
            System.err.println(message);
        }
    }
}
