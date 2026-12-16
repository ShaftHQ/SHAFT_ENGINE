package com.shaft.tools.io.internal;

import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.Properties;
import org.apache.logging.log4j.Level;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;

/**
 * Unit tests for {@link ProgressBarLogger} and {@link AdaptiveProgressRenderer}.
 */
public class ProgressBarLoggerTest {
    private static final Pattern ANSI_PATTERN = Pattern.compile("\u001b\\[[0-9;]*[A-Za-z]");

    @AfterMethod(alwaysRun = true)
    public void cleanup() {
        Properties.clearForCurrentThread();
        Thread.interrupted();
    }

    private static AdaptiveProgressRenderer.TerminalEnvironment interactiveEnv() {
        return new AdaptiveProgressRenderer.TerminalEnvironment(
                true, "xterm-256color", null, null, null, false, 80, StandardCharsets.UTF_8);
    }

    private static AdaptiveProgressRenderer.TerminalEnvironment nonInteractiveEnv() {
        return new AdaptiveProgressRenderer.TerminalEnvironment(
                false, "xterm-256color", null, null, null, false, 80, StandardCharsets.UTF_8);
    }

    @Test(description = "Auto mode selects TTY only with console, non-dumb TERM, no CI, and no HUD")
    public void autoModeResolutionHonorsEnvironmentSignals() {
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("auto", interactiveEnv()),
                AdaptiveProgressRenderer.Mode.TTY);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("auto", nonInteractiveEnv()),
                AdaptiveProgressRenderer.Mode.MILESTONE);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("auto",
                        new AdaptiveProgressRenderer.TerminalEnvironment(
                                true, "dumb", null, null, null, false, 80, StandardCharsets.UTF_8)),
                AdaptiveProgressRenderer.Mode.MILESTONE);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("auto",
                        new AdaptiveProgressRenderer.TerminalEnvironment(
                                true, "xterm-256color", "true", null, null, false, 80, StandardCharsets.UTF_8)),
                AdaptiveProgressRenderer.Mode.MILESTONE);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("auto",
                        new AdaptiveProgressRenderer.TerminalEnvironment(
                                true, "xterm-256color", null, "1", null, false, 80, StandardCharsets.UTF_8)),
                AdaptiveProgressRenderer.Mode.MILESTONE);
    }

    @Test(description = "Explicit progressBarMode values override environment detection")
    public void explicitModeValuesOverrideAutoDetection() {
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("tty", nonInteractiveEnv()),
                AdaptiveProgressRenderer.Mode.TTY);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("milestone", interactiveEnv()),
                AdaptiveProgressRenderer.Mode.MILESTONE);
        Assert.assertEquals(
                AdaptiveProgressRenderer.resolveMode("off", interactiveEnv()),
                AdaptiveProgressRenderer.Mode.OFF);
    }

    @Test(description = "TTY mode renders single-line styles clamped to min(columns, maxWidth) and clears on finish")
    public void ttyModeRendersStylesClampedAndClearsOnFinish() {
        ByteArrayOutputStream ttyBytes = new ByteArrayOutputStream();
        List<String> milestones = new ArrayList<>();
        AdaptiveProgressRenderer.TerminalEnvironment narrowEnv = new AdaptiveProgressRenderer.TerminalEnvironment(
                true, "xterm-256color", null, null, null, false, 52, StandardCharsets.UTF_8);
        AdaptiveProgressRenderer renderer = new AdaptiveProgressRenderer(
                "Instantiating remote WebDriver session...", "tty", "modern", 76, narrowEnv,
                new PrintStream(ttyBytes, true, StandardCharsets.UTF_8), (lvl, msg) -> milestones.add(msg));

        Assert.assertEquals(renderer.maxWidth(), 52);
        Assert.assertEquals(renderer.style(), AdaptiveProgressRenderer.Style.MODERN);

        renderer.renderTick(6_000L, 30, 1);
        String frameOutput = ttyBytes.toString(StandardCharsets.UTF_8);
        Assert.assertTrue(frameOutput.startsWith(AdaptiveProgressRenderer.CLEAR_LINE), frameOutput);
        Assert.assertTrue(frameOutput.contains("━") || frameOutput.contains("─"), frameOutput);
        String visible = ANSI_PATTERN.matcher(frameOutput.replace("\r", "")).replaceAll("");
        Assert.assertTrue(visible.length() <= 52, "Visible width exceeded clamp: " + visible.length());
        Assert.assertTrue(milestones.isEmpty());

        renderer.finish(6_500L);
        String afterFinish = ttyBytes.toString(StandardCharsets.UTF_8);
        Assert.assertTrue(afterFinish.endsWith(AdaptiveProgressRenderer.CLEAR_LINE));
    }

    @Test(description = "Block and ASCII styles render expected glyphs and non-UTF-8 charsets fall back to ASCII")
    public void stylesAndCharsetFallbackBehavePredictably() {
        ByteArrayOutputStream blockOut = new ByteArrayOutputStream();
        AdaptiveProgressRenderer blockRenderer = new AdaptiveProgressRenderer(
                "Uploading...", "tty", "block", 76, interactiveEnv(),
                new PrintStream(blockOut, true, StandardCharsets.UTF_8), (lvl, msg) -> { });
        Assert.assertEquals(blockRenderer.style(), AdaptiveProgressRenderer.Style.BLOCK);
        blockRenderer.renderTick(10_000L, 20, 0);
        Assert.assertTrue(blockOut.toString(StandardCharsets.UTF_8).contains("█"));

        ByteArrayOutputStream asciiOut = new ByteArrayOutputStream();
        AdaptiveProgressRenderer asciiRenderer = new AdaptiveProgressRenderer(
                "Uploading...", "tty", "ascii", 40, interactiveEnv(),
                new PrintStream(asciiOut, true, StandardCharsets.UTF_8), (lvl, msg) -> { });
        Assert.assertEquals(asciiRenderer.style(), AdaptiveProgressRenderer.Style.ASCII);
        asciiRenderer.renderTick(10_000L, 20, 0);
        String asciiVisible = ANSI_PATTERN.matcher(asciiOut.toString(StandardCharsets.UTF_8).replace("\r", ""))
                .replaceAll("");
        Assert.assertTrue(asciiVisible.contains("[") && asciiVisible.contains("]"), asciiVisible);
        Assert.assertTrue(asciiVisible.length() <= 40, asciiVisible);

        AdaptiveProgressRenderer.TerminalEnvironment legacyCharsetEnv =
                new AdaptiveProgressRenderer.TerminalEnvironment(
                        true, "xterm", null, null, null, false, 80, StandardCharsets.US_ASCII);
        AdaptiveProgressRenderer fallbackRenderer = new AdaptiveProgressRenderer(
                "Uploading...", "tty", "modern", 76, legacyCharsetEnv,
                new PrintStream(new ByteArrayOutputStream(), true, StandardCharsets.US_ASCII), (lvl, msg) -> { });
        Assert.assertEquals(fallbackRenderer.style(), AdaptiveProgressRenderer.Style.ASCII);
    }

    @Test(description = "NO_COLOR and cucumber.ansi-colors.disabled disable ANSI color escapes")
    public void noColorAndCucumberAnsiDisabledSuppressColorEscapes() {
        AdaptiveProgressRenderer.TerminalEnvironment noColorEnv = new AdaptiveProgressRenderer.TerminalEnvironment(
                true, "xterm-256color", null, null, "1", false, 76, StandardCharsets.UTF_8);
        AdaptiveProgressRenderer noColorRenderer = new AdaptiveProgressRenderer(
                "Waiting...", "tty", "modern", 76, noColorEnv,
                new PrintStream(new ByteArrayOutputStream(), true, StandardCharsets.UTF_8), (lvl, msg) -> { });
        Assert.assertFalse(noColorRenderer.ansiColorEnabled());
        String noColorFrame = noColorRenderer.formatTtyFrame(5_000L, 20, 0);
        Assert.assertFalse(noColorFrame.contains("\u001b[32"), noColorFrame);
        Assert.assertFalse(noColorFrame.contains("\u001b[2m"), noColorFrame);

        AdaptiveProgressRenderer.TerminalEnvironment cucumberDisabledEnv =
                new AdaptiveProgressRenderer.TerminalEnvironment(
                        true, "xterm-256color", null, null, null, true, 76, StandardCharsets.UTF_8);
        AdaptiveProgressRenderer cucumberDisabledRenderer = new AdaptiveProgressRenderer(
                "Waiting...", "tty", "modern", 76, cucumberDisabledEnv,
                new PrintStream(new ByteArrayOutputStream(), true, StandardCharsets.UTF_8), (lvl, msg) -> { });
        Assert.assertFalse(cucumberDisabledRenderer.ansiColorEnabled());
        Assert.assertFalse(cucumberDisabledRenderer.formatTtyFrame(5_000L, 20, 0).contains("\u001b[32"));
    }

    @Test(description = "Milestone mode emits zero carriage returns and logs periodic heartbeats plus completion")
    public void milestoneModeEmitsZeroCarriageReturnsAndPeriodicHeartbeats() {
        ByteArrayOutputStream ttyOut = new ByteArrayOutputStream();
        List<String> milestones = new ArrayList<>();
        AdaptiveProgressRenderer renderer = new AdaptiveProgressRenderer(
                "Instantiating...", "milestone", "modern", 76, nonInteractiveEnv(),
                new PrintStream(ttyOut, true, StandardCharsets.UTF_8), (lvl, msg) -> milestones.add(msg));

        renderer.renderTick(2_000L, 40, 0);
        renderer.renderTick(3_000L, 40, 1);
        renderer.renderTick(10_500L, 40, 2);
        renderer.renderTick(20_500L, 40, 3);
        renderer.renderTick(30_500L, 40, 4);
        renderer.finish(31_000L);

        Assert.assertEquals(ttyOut.size(), 0);
        Assert.assertEquals(milestones.size(), 5, milestones.toString());
        Assert.assertTrue(milestones.stream().noneMatch(line -> line.contains("\r")), milestones.toString());
        Assert.assertTrue(milestones.stream().noneMatch(line -> line.contains("100%")), milestones.toString());
        Assert.assertTrue(milestones.getLast().contains("completed in 31s"), milestones.getLast());
    }

    @Test(description = "Timeout renders explicit [TIMEOUT after Xs] instead of 100% in TTY and milestone modes")
    public void timeoutRendersExplicitTimeoutMarkerNever100Percent() {
        ByteArrayOutputStream ttyOut = new ByteArrayOutputStream();
        List<String> ttyMilestones = new ArrayList<>();
        AdaptiveProgressRenderer ttyRenderer = new AdaptiveProgressRenderer(
                "Instantiating...", "tty", "modern", 76, interactiveEnv(),
                new PrintStream(ttyOut, true, StandardCharsets.UTF_8), (lvl, msg) -> ttyMilestones.add(msg));
        ttyRenderer.renderTick(5_000L, 10, 0);
        ttyRenderer.renderTimeout(10);
        ttyRenderer.finish(10_000L);

        String ttyText = ttyOut.toString(StandardCharsets.UTF_8);
        Assert.assertTrue(ttyText.contains("[TIMEOUT after 10s]"), ttyText);
        Assert.assertFalse(ttyText.contains("100%"), ttyText);
        Assert.assertFalse(ttyText.endsWith(AdaptiveProgressRenderer.CLEAR_LINE));
        Assert.assertTrue(ttyMilestones.isEmpty(), ttyMilestones.toString());

        List<String> milestoneLogs = new ArrayList<>();
        List<Level> milestoneLevels = new ArrayList<>();
        AdaptiveProgressRenderer milestoneRenderer = new AdaptiveProgressRenderer(
                "Instantiating...", "milestone", "modern", 76, nonInteractiveEnv(),
                new PrintStream(new ByteArrayOutputStream(), true, StandardCharsets.UTF_8),
                (lvl, msg) -> {
                    milestoneLevels.add(lvl);
                    milestoneLogs.add(msg);
                });
        milestoneRenderer.renderTimeout(10);
        milestoneRenderer.finish(10_000L);

        Assert.assertEquals(milestoneLogs.size(), 1, milestoneLogs.toString());
        Assert.assertEquals(milestoneLevels.getFirst(), Level.WARN);
        Assert.assertTrue(milestoneLogs.getFirst().contains("[TIMEOUT after 10s]"));
        Assert.assertFalse(milestoneLogs.getFirst().contains("100%"));
    }

    @Test(description = "Fast operations finishing before 1500ms debounce never spawn a virtual thread or render")
    public void fastAssertionWithinDebounceNeverSpawnsOrRenders() {
        ByteArrayOutputStream ttyOut = new ByteArrayOutputStream();
        List<String> milestones = new ArrayList<>();
        AdaptiveProgressRenderer renderer = new AdaptiveProgressRenderer(
                "Asserting...", "tty", "modern", 76, interactiveEnv(),
                new PrintStream(ttyOut, true, StandardCharsets.UTF_8), (lvl, msg) -> milestones.add(msg));

        try (ProgressBarLogger logger = new ProgressBarLogger(30, 1500, renderer)) {
            Assert.assertFalse(logger.isWorkerSpawned());
        }
        Assert.assertEquals(ttyOut.size(), 0);
        Assert.assertTrue(milestones.isEmpty());
    }

    @Test(description = "Off mode suppresses virtual thread spawning and all output")
    public void offModeSuppressesThreadAndOutput() {
        ByteArrayOutputStream ttyOut = new ByteArrayOutputStream();
        List<String> milestones = new ArrayList<>();
        AdaptiveProgressRenderer renderer = new AdaptiveProgressRenderer(
                "Asserting...", "off", "modern", 76, interactiveEnv(),
                new PrintStream(ttyOut, true, StandardCharsets.UTF_8), (lvl, msg) -> milestones.add(msg));

        try (ProgressBarLogger logger = new ProgressBarLogger(30, 0, renderer)) {
            Assert.assertFalse(logger.isWorkerSpawned());
        }
        Assert.assertEquals(ttyOut.size(), 0);
        Assert.assertTrue(milestones.isEmpty());
    }

    @Test(description = "Operations exceeding debounce spawn virtual thread, render output, and join cleanly on close")
    public void longOperationSpawnsAfterDebounceAndJoinsOnClose() throws InterruptedException {
        ByteArrayOutputStream ttyOut = new ByteArrayOutputStream();
        List<String> milestones = Collections.synchronizedList(new ArrayList<>());
        CountDownLatch rendered = new CountDownLatch(1);
        AdaptiveProgressRenderer renderer = new AdaptiveProgressRenderer(
                "Waiting...", "milestone", "modern", 76, nonInteractiveEnv(),
                new PrintStream(ttyOut, true, StandardCharsets.UTF_8),
                (lvl, msg) -> {
                    milestones.add(msg);
                    rendered.countDown();
                });

        ProgressBarLogger logger = new ProgressBarLogger(10, 20, renderer);
        try {
            Assert.assertTrue(rendered.await(2, TimeUnit.SECONDS), "Expected debounced milestone heartbeat");
            Assert.assertTrue(logger.isWorkerSpawned());
        } finally {
            logger.close();
        }
        Assert.assertFalse(milestones.isEmpty(), "Expected milestone heartbeat and completion summary");
        Assert.assertTrue(milestones.getLast().contains("completed in"), milestones.toString());
    }

    @Test(description = "Reporting progressBar properties expose expected defaults and round-trip through set()")
    public void reportingProgressBarPropertiesExposeDefaultsAndRoundTrip() {
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarMode(), "auto");
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarStyle(), "modern");
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarDebounceMs(), 1500);
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarMaxWidth(), 76);

        SHAFT.Properties.reporting.set()
                .progressBarMode("milestone")
                .progressBarStyle("ascii")
                .progressBarDebounceMs(2500)
                .progressBarMaxWidth(64);

        Assert.assertEquals(SHAFT.Properties.reporting.progressBarMode(), "milestone");
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarStyle(), "ascii");
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarDebounceMs(), 2500);
        Assert.assertEquals(SHAFT.Properties.reporting.progressBarMaxWidth(), 64);
    }
}
