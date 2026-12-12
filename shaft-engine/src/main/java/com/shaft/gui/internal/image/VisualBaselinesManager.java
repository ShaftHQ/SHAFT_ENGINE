package com.shaft.gui.internal.image;

import javax.annotation.Nullable;
import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * Discovers visual regression baselines, actual captures, and diff PNGs under
 * {@code dynamicObjectRepository/} and {@code allure-results/}, supporting accept/reject triage (#8339).
 */
public final class VisualBaselinesManager {

    /** Pending visual baseline diff entry. */
    public record VisualDiffEntry(
            String key,
            String baselinePath,
            String actualPath,
            String diffPath,
            String dimensions,
            double mismatchRatio) {
    }

    private VisualBaselinesManager() {
        throw new IllegalStateException("Utility class");
    }

    /** Lists pending visual diffs paired against baseline/actual images in workspace directories. */
    public static List<VisualDiffEntry> listDiffs(@Nullable Path projectRoot) {
        Path root = normalizeRoot(projectRoot);
        List<Path> diffFiles = collectDiffImages(root);
        List<VisualDiffEntry> entries = new ArrayList<>();
        Set<String> seenKeys = new LinkedHashSet<>();

        for (Path diff : diffFiles) {
            String key = deriveKey(diff);
            if (!seenKeys.add(key)) {
                continue;
            }
            Path baseline = resolveCompanion(root, diff, key, true);
            Path actual = resolveCompanion(root, diff, key, false);
            String dimensions = readDimensions(diff, baseline, actual);
            double ratio = computeMismatchRatio(baseline, actual);
            entries.add(new VisualDiffEntry(
                    key,
                    baseline != null ? rel(root, baseline) : "",
                    actual != null ? rel(root, actual) : "",
                    rel(root, diff),
                    dimensions,
                    ratio));
        }
        entries.sort(Comparator.comparing(VisualDiffEntry::key));
        return List.copyOf(entries);
    }

    /** Promotes approved actual PNGs over baselines ({@code accept}) or discards rejected diff/actual artifacts ({@code reject}). */
    public static Map<String, Object> resolve(
            @Nullable Path projectRoot,
            @Nullable String action,
            @Nullable List<String> keys,
            boolean all) {
        Path root = normalizeRoot(projectRoot);
        String mode = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        if (!"accept".equals(mode) && !"reject".equals(mode)) {
            throw new IllegalArgumentException("Unsupported visual action `" + action + "`; expected accept or reject.");
        }
        Set<String> targets = normalizeTargets(keys);
        List<String> resolved = new ArrayList<>();
        for (VisualDiffEntry entry : listDiffs(root)) {
            if (all || targets.contains(entry.key())) {
                resolveSingleDiff(root, entry, mode);
                resolved.add(entry.key());
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("action", mode);
        out.put("resolvedCount", resolved.size());
        out.put("resolvedKeys", resolved);
        return out;
    }

    private static Set<String> normalizeTargets(@Nullable List<String> keys) {
        Set<String> targets = new LinkedHashSet<>();
        if (keys != null) {
            keys.stream().filter(k -> k != null && !k.isBlank()).map(String::trim).forEach(targets::add);
        }
        return targets;
    }

    private static void resolveSingleDiff(Path root, VisualDiffEntry entry, String mode) {
        try {
            Path diff = root.resolve(entry.diffPath()).normalize();
            Path actual = entry.actualPath().isBlank() ? null : root.resolve(entry.actualPath()).normalize();
            Path baseline = entry.baselinePath().isBlank() ? null : root.resolve(entry.baselinePath()).normalize();
            if ("accept".equals(mode) && actual != null && Files.isRegularFile(actual)) {
                Path dest = baseline != null ? baseline : root.resolve("dynamicObjectRepository/" + entry.key() + ".png");
                Path parent = dest.getParent();
                if (parent != null) {
                    Files.createDirectories(parent);
                }
                Files.copy(actual, dest, StandardCopyOption.REPLACE_EXISTING);
            } else if ("reject".equals(mode) && actual != null && Files.isRegularFile(actual)) {
                Files.deleteIfExists(actual);
            }
            Files.deleteIfExists(diff);
        } catch (IOException exception) {
            throw new IllegalStateException("Failed to resolve visual baseline `" + entry.key() + "`", exception);
        }
    }

    private static List<Path> collectDiffImages(Path root) {
        List<Path> diffs = new ArrayList<>();
        for (String sub : List.of("dynamicObjectRepository", "allure-results", "target/allure-results")) {
            Path dir = root.resolve(sub);
            if (!Files.isDirectory(dir)) {
                continue;
            }
            try (Stream<Path> walk = Files.walk(dir, 5)) {
                walk.filter(Files::isRegularFile)
                        .filter(VisualBaselinesManager::isDiffFile)
                        .forEach(diffs::add);
            } catch (IOException ignored) {
                // Skip unreadable visual output directory.
            }
        }
        diffs.sort(Comparator.naturalOrder());
        return diffs;
    }

    private static boolean isDiffFile(Path path) {
        Path fileName = path.getFileName();
        if (fileName == null) {
            return false;
        }
        String name = fileName.toString().toLowerCase(Locale.ROOT);
        return name.endsWith("_diff.png") || name.endsWith("-diff.png");
    }

    private static String deriveKey(Path diff) {
        Path fileName = diff.getFileName();
        String name = fileName == null ? "" : fileName.toString();
        String lowered = name.toLowerCase(Locale.ROOT);
        if (lowered.endsWith("_diff.png")) {
            return name.substring(0, name.length() - "_diff.png".length());
        }
        if (lowered.endsWith("-diff.png")) {
            return name.substring(0, name.length() - "-diff.png".length());
        }
        return name;
    }

    @Nullable
    private static Path resolveCompanion(Path root, Path diff, String key, boolean baseline) {
        Path parent = diff.getParent();
        if (parent == null) {
            return null;
        }
        List<Path> candidates = baseline
                ? List.of(
                        root.resolve("dynamicObjectRepository/" + key + ".png"),
                        parent.resolve(key + "_baseline.png"),
                        parent.resolve(key + ".png"))
                : List.of(
                        parent.resolve(key + "_actual.png"),
                        parent.resolve(key + "-actual.png"),
                        root.resolve("dynamicObjectRepository/" + key + "_actual.png"));
        for (Path c : candidates) {
            if (Files.isRegularFile(c)) {
                return c;
            }
        }
        return null;
    }

    private static String readDimensions(Path diff, @Nullable Path baseline, @Nullable Path actual) {
        Path[] candidates = {diff, baseline, actual};
        for (Path p : candidates) {
            if (p != null && Files.isRegularFile(p)) {
                try {
                    BufferedImage img = ImageIO.read(p.toFile());
                    if (img != null) {
                        return img.getWidth() + "x" + img.getHeight();
                    }
                } catch (IOException ignored) {
                    // Best-effort image dimension probe.
                }
            }
        }
        return "unknown";
    }

    private static double computeMismatchRatio(@Nullable Path baseline, @Nullable Path actual) {
        if (baseline == null || actual == null || !Files.isRegularFile(baseline) || !Files.isRegularFile(actual)) {
            return -1.0;
        }
        try {
            BufferedImage b = ImageIO.read(baseline.toFile());
            BufferedImage a = ImageIO.read(actual.toFile());
            if (b == null || a == null) {
                return -1.0;
            }
            int w = Math.min(b.getWidth(), a.getWidth());
            int h = Math.min(b.getHeight(), a.getHeight());
            long diffPixels = Math.abs((long) b.getWidth() * b.getHeight() - (long) w * h);
            for (int y = 0; y < h; y++) {
                for (int x = 0; x < w; x++) {
                    if (b.getRGB(x, y) != a.getRGB(x, y)) {
                        diffPixels++;
                    }
                }
            }
            long total = Math.max(1L, Math.max((long) b.getWidth() * b.getHeight(), (long) a.getWidth() * a.getHeight()));
            return Math.round(((double) diffPixels / total) * 10_000.0) / 10_000.0;
        } catch (IOException ignored) {
            return -1.0;
        }
    }

    private static String rel(Path root, Path target) {
        return root.relativize(target.toAbsolutePath().normalize()).toString().replace('\\', '/');
    }

    private static Path normalizeRoot(@Nullable Path root) {
        return (root == null ? Path.of(".") : root).toAbsolutePath().normalize();
    }
}
