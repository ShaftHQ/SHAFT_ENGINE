package com.shaft.dashboard.internal;

import org.jspecify.annotations.Nullable;

import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import java.awt.BorderLayout;
import java.awt.FlowLayout;
import java.awt.GraphicsEnvironment;
import java.awt.GridLayout;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.nio.file.Path;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Optional lightweight Swing mini control window for desktop launches of {@link com.shaft.dashboard.DashboardMain}.
 * Automatically skipped in headless environments, CI, or when {@code --no-open} is set.
 */
public final class SwingControlWindow implements AutoCloseable {

    private final AtomicReference<@Nullable JFrame> frameRef = new AtomicReference<>();

    private SwingControlWindow() {
    }

    public static @Nullable SwingControlWindow openIfInteractive(
            String url, Path repoRoot, Runnable onOpenBrowser, Runnable onStop) {
        if (!shouldShowWindow(System.getenv(), GraphicsEnvironment.isHeadless())) {
            return null;
        }
        SwingControlWindow handle = new SwingControlWindow();
        try {
            SwingUtilities.invokeLater(() -> {
                try {
                    JFrame frame = new JFrame("SHAFT Execution Dashboard");
                    frame.setDefaultCloseOperation(JFrame.DO_NOTHING_ON_CLOSE);
                    frame.addWindowListener(new WindowAdapter() {
                        @Override
                        public void windowClosing(WindowEvent e) {
                            onStop.run();
                        }
                    });

                    JPanel root = new JPanel(new BorderLayout(10, 10));
                    root.setBorder(BorderFactory.createEmptyBorder(14, 16, 14, 16));

                    JPanel info = new JPanel(new GridLayout(0, 1, 4, 4));
                    info.add(new JLabel("SHAFT Dashboard Active: " + url));
                    info.add(new JLabel("Repository: " + repoRoot));
                    root.add(info, BorderLayout.CENTER);

                    JPanel buttons = new JPanel(new FlowLayout(FlowLayout.RIGHT, 8, 0));
                    JButton openBtn = new JButton("Open Dashboard");
                    openBtn.addActionListener(e -> onOpenBrowser.run());
                    JButton stopBtn = new JButton("Stop Server");
                    stopBtn.addActionListener(e -> onStop.run());
                    buttons.add(openBtn);
                    buttons.add(stopBtn);
                    root.add(buttons, BorderLayout.SOUTH);

                    frame.setContentPane(root);
                    frame.pack();
                    frame.setLocationRelativeTo(null);
                    frame.setVisible(true);
                    handle.frameRef.set(frame);
                } catch (Throwable ignored) {
                    // Never fail headless/desktop launch if Swing initialization throws.
                }
            });
            return handle;
        } catch (Throwable ignored) {
            return null;
        }
    }

    static boolean shouldShowWindow(Map<String, String> env, boolean awtHeadless) {
        if (awtHeadless || "true".equalsIgnoreCase(System.getProperty("headlessExecution"))) {
            return false;
        }
        String ci = env.get("CI");
        if (ci != null && ("true".equalsIgnoreCase(ci.trim()) || "1".equals(ci.trim()))) {
            return false;
        }
        String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
        if (os.contains("linux")) {
            String display = env.get("DISPLAY");
            String wayland = env.get("WAYLAND_DISPLAY");
            return (display != null && !display.isBlank()) || (wayland != null && !wayland.isBlank());
        }
        return true;
    }

    @Override
    public void close() {
        JFrame frame = frameRef.getAndSet(null);
        if (frame != null) {
            try {
                SwingUtilities.invokeLater(frame::dispose);
            } catch (Throwable ignored) {
                // Ignore EDT teardown errors during JVM shutdown.
            }
        }
    }
}
