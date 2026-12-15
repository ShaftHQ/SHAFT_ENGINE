package com.shaft.mcp;

import org.jspecify.annotations.Nullable;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Provides a CSP-safe DOM cursor + click-ripple overlay, cubic-eased mouse glide coordinates,
 * and structured action-timing JSON sidecar emission for demo-ready Playwright recordings (#8369).
 */
final class McpDemoOverlayHelper {
    private static final ObjectMapper PRETTY_MAPPER = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT)
            .build();

    /** Timestamped UI action entry written alongside recorded Playwright demo videos (#8369). */
    record ActionTiming(
            long offsetMs,
            String action,
            String target,
            @Nullable Double x,
            @Nullable Double y,
            String status) {
        ActionTiming {
            offsetMs = Math.max(0L, offsetMs);
            action = action == null ? "" : action;
            target = target == null ? "" : target;
            status = status == null || status.isBlank() ? "ok" : status;
        }
    }

    private McpDemoOverlayHelper() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Returns an inline-DOM-styled, CSP-safe init script (no external URLs, no {@code eval},
     * no {@code <style>} tags) that draws a visible pointer ring and triggers a click ripple.
     */
    static String demoOverlayInitScript() {
        return """
                (() => {
                  if (window.__shaftDemoInstalled) return;
                  window.__shaftDemoInstalled = true;
                  const mount = () => {
                    if (!document.body || document.getElementById('shaft-demo-cursor')) return;
                    const cursor = document.createElement('div');
                    cursor.id = 'shaft-demo-cursor';
                    cursor.style.position = 'fixed';
                    cursor.style.left = '-40px';
                    cursor.style.top = '-40px';
                    cursor.style.width = '18px';
                    cursor.style.height = '18px';
                    cursor.style.marginLeft = '-9px';
                    cursor.style.marginTop = '-9px';
                    cursor.style.borderRadius = '50%';
                    cursor.style.border = '2px solid #0ea5e9';
                    cursor.style.background = 'rgba(14, 165, 233, 0.25)';
                    cursor.style.pointerEvents = 'none';
                    cursor.style.zIndex = '2147483647';
                    cursor.style.transition = 'left 60ms linear, top 60ms linear';
                    document.body.appendChild(cursor);
                    const move = (x, y) => {
                      cursor.style.left = x + 'px';
                      cursor.style.top = y + 'px';
                    };
                    const ripple = (x, y) => {
                      move(x, y);
                      const ring = document.createElement('div');
                      ring.className = 'shaft-demo-ripple';
                      ring.style.position = 'fixed';
                      ring.style.left = x + 'px';
                      ring.style.top = y + 'px';
                      ring.style.width = '12px';
                      ring.style.height = '12px';
                      ring.style.marginLeft = '-6px';
                      ring.style.marginTop = '-6px';
                      ring.style.borderRadius = '50%';
                      ring.style.border = '2px solid #f59e0b';
                      ring.style.pointerEvents = 'none';
                      ring.style.zIndex = '2147483646';
                      ring.style.opacity = '0.95';
                      ring.style.transition = 'transform 380ms ease-out, opacity 380ms ease-out';
                      document.body.appendChild(ring);
                      requestAnimationFrame(() => {
                        ring.style.transform = 'scale(3.2)';
                        ring.style.opacity = '0';
                      });
                      setTimeout(() => ring.remove(), 420);
                    };
                    window.__shaftDemoMove = move;
                    window.__shaftDemoRipple = ripple;
                    document.addEventListener('pointermove', (e) => move(e.clientX, e.clientY), true);
                    document.addEventListener('pointerdown', (e) => ripple(e.clientX, e.clientY), true);
                  };
                  if (document.readyState === 'loading') {
                    document.addEventListener('DOMContentLoaded', mount, { once: true });
                  } else {
                    mount();
                  }
                })();
                """;
    }

    /**
     * Generates cubic ease-in-out interpolated {@code [x, y]} cursor glide waypoints between start and target.
     */
    static List<double[]> easeCursorPath(double startX, double startY, double endX, double endY, int steps) {
        int count = Math.max(2, steps);
        List<double[]> points = new ArrayList<>(count);
        for (int i = 1; i <= count; i++) {
            double t = (double) i / count;
            double eased = t < 0.5
                    ? 4.0 * t * t * t
                    : 1.0 - Math.pow(-2.0 * t + 2.0, 3.0) / 2.0;
            double x = startX + (endX - startX) * eased;
            double y = startY + (endY - startY) * eased;
            points.add(new double[]{x, y});
        }
        return List.copyOf(points);
    }

    /**
     * Derives the sidecar path beside a recording file (e.g., {@code demo.json -> demo-timings.json}).
     */
    static Path sidecarPathForRecording(@Nullable Path recordingOutputPath, Path fallbackDirectory) {
        if (recordingOutputPath != null) {
            Path parent = recordingOutputPath.toAbsolutePath().normalize().getParent();
            Path fileName = recordingOutputPath.getFileName();
            String base = fileName == null ? "capture" : fileName.toString();
            int dot = base.lastIndexOf('.');
            String stem = dot > 0 ? base.substring(0, dot) : base;
            return (parent == null ? fallbackDirectory : parent).resolve(stem + "-timings.json");
        }
        return fallbackDirectory.resolve("capture-timings.json");
    }

    /**
     * Writes the structured action-timing sidecar JSON manifest for downstream video editors (#8369).
     */
    static Path writeTimingSidecar(
            Path outputFile,
            String sessionId,
            long startedAtEpochMs,
            List<ActionTiming> timings) {
        Objects.requireNonNull(outputFile, "outputFile");
        Path normalized = outputFile.toAbsolutePath().normalize();
        Path parent = normalized.getParent();
        try {
            if (parent != null) {
                Files.createDirectories(parent);
            }
            Map<String, Object> payload = new LinkedHashMap<>();
            payload.put("schemaVersion", "1.0");
            payload.put("sessionId", sessionId == null || sessionId.isBlank() ? "default" : sessionId);
            payload.put("startedAtEpochMs", Math.max(0L, startedAtEpochMs));
            payload.put("eventCount", timings == null ? 0 : timings.size());
            payload.put("events", timings == null ? List.of() : List.copyOf(timings));
            PRETTY_MAPPER.writeValue(normalized.toFile(), payload);
            return normalized;
        } catch (IOException e) {
            throw new IllegalStateException("Failed to write demo timing sidecar to " + normalized, e);
        }
    }
}
