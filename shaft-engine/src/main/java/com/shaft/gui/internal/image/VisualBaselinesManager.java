package com.shaft.gui.internal.image;

import javax.annotation.Nullable;
import javax.imageio.ImageIO;
import javax.imageio.ImageReader;
import javax.imageio.stream.ImageInputStream;
import java.awt.image.BufferedImage;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Iterator;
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

    /** Hygiene report summarizing orphaned and duplicate versioned visual baselines (#8380). */
    public record BaselineHygieneReport(
            List<String> orphanedBaselines,
            List<String> duplicateVersionedBaselines,
            int totalBaselines) {
        public BaselineHygieneReport {
            orphanedBaselines = orphanedBaselines == null ? List.of() : List.copyOf(orphanedBaselines);
            duplicateVersionedBaselines = duplicateVersionedBaselines == null
                    ? List.of() : List.copyOf(duplicateVersionedBaselines);
        }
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
            String key = deriveKey(root, diff);
            if (!seenKeys.add(key)) {
                continue;
            }
            Path baseline = resolveCompanion(root, diff, key, true);
            Path actual = resolveCompanion(root, diff, key, false);
            int[][] rasters = (baseline != null && actual != null) ? decodePair(baseline, actual) : null;
            String dimensions = readDimensions(diff, baseline, actual, rasters);
            double ratio = computeMismatchRatio(rasters);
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
        List<String> unresolved = new ArrayList<>();
        List<String> errors = new ArrayList<>();
        for (VisualDiffEntry entry : listDiffs(root)) {
            if (all || targets.contains(entry.key())) {
                if (resolveSingleDiff(root, entry, mode, errors)) {
                    resolved.add(entry.key());
                } else {
                    unresolved.add(entry.key());
                }
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("action", mode);
        out.put("resolvedCount", resolved.size());
        out.put("resolvedKeys", resolved);
        out.put("unresolvedCount", unresolved.size());
        out.put("unresolvedKeys", unresolved);
        out.put("errors", errors);
        return out;
    }

    private static Set<String> normalizeTargets(@Nullable List<String> keys) {
        Set<String> targets = new LinkedHashSet<>();
        if (keys != null) {
            keys.stream().filter(k -> k != null && !k.isBlank()).map(String::trim).forEach(targets::add);
        }
        return targets;
    }

    private static boolean resolveSingleDiff(Path root, VisualDiffEntry entry, String mode, List<String> errors) {
        try {
            Path diff = root.resolve(entry.diffPath()).normalize();
            Path actual = entry.actualPath().isBlank() ? null : root.resolve(entry.actualPath()).normalize();
            Path baseline = entry.baselinePath().isBlank() ? null : root.resolve(entry.baselinePath()).normalize();
            if ("accept".equals(mode)) {
                if (actual == null || !Files.isRegularFile(actual)) {
                    errors.add("Cannot accept `" + entry.key() + "`: actual PNG is missing.");
                    return false;
                }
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
            return true;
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

    private static String deriveKey(Path root, Path diff) {
        String stem = deriveStem(diff);
        Path repoDir = root.resolve("dynamicObjectRepository").toAbsolutePath().normalize();
        Path normDiff = diff.toAbsolutePath().normalize();
        if (normDiff.startsWith(repoDir)) {
            Path relParent = repoDir.relativize(normDiff).getParent();
            if (relParent != null && !relParent.toString().isEmpty()) {
                return relParent.toString().replace('\\', '/') + "/" + stem;
            }
        }
        return stem;
    }

    private static String deriveStem(Path diff) {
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
        String stem = deriveStem(diff);
        List<Path> candidates = baseline
                ? List.of(
                        root.resolve("dynamicObjectRepository/" + key + ".png"),
                        parent.resolve(stem + "_baseline.png"),
                        parent.resolve(stem + ".png"))
                : List.of(
                        parent.resolve(stem + "_actual.png"),
                        parent.resolve(stem + "-actual.png"),
                        root.resolve("dynamicObjectRepository/" + key + "_actual.png"));
        for (Path c : candidates) {
            if (Files.isRegularFile(c)) {
                return c;
            }
        }
        return null;
    }

    private static String readDimensions(
            Path diff, @Nullable Path baseline, @Nullable Path actual, @Nullable int[][] rasters) {
        String header = readHeaderDimensions(diff);
        if (header != null) {
            return header;
        }
        if (rasters != null) {
            return rasters[0][0] + "x" + rasters[0][1];
        }
        for (Path p : new Path[]{baseline, actual}) {
            String dims = readHeaderDimensions(p);
            if (dims != null) {
                return dims;
            }
        }
        return "unknown";
    }

    @Nullable
    private static String readHeaderDimensions(@Nullable Path p) {
        if (p == null || !Files.isRegularFile(p)) {
            return null;
        }
        try (ImageInputStream in = ImageIO.createImageInputStream(p.toFile())) {
            if (in == null) {
                return null;
            }
            Iterator<ImageReader> it = ImageIO.getImageReaders(in);
            while (it.hasNext()) {
                ImageReader r = it.next();
                try {
                    r.setInput(in, true, true);
                    int w = r.getWidth(0), h = r.getHeight(0);
                    if (w > 0 && h > 0) {
                        return w + "x" + h;
                    }
                } catch (IOException | RuntimeException ignored) {
                    // Try next reader.
                } finally {
                    r.dispose();
                }
            }
        } catch (IOException ignored) {
            // Best-effort header dimension probe.
        }
        return null;
    }

    @Nullable
    private static int[][] decodePair(Path baseline, Path actual) {
        if (!Files.isRegularFile(baseline) || !Files.isRegularFile(actual)) {
            return null;
        }
        try {
            BufferedImage b = ImageIO.read(baseline.toFile());
            BufferedImage a = ImageIO.read(actual.toFile());
            if (b == null || a == null) {
                return null;
            }
            int bw = b.getWidth(), bh = b.getHeight(), aw = a.getWidth(), ah = a.getHeight();
            return new int[][]{{bw, bh, aw, ah},
                    b.getRGB(0, 0, bw, bh, null, 0, bw),
                    a.getRGB(0, 0, aw, ah, null, 0, aw)};
        } catch (IOException ignored) {
            return null;
        }
    }

    private static double computeMismatchRatio(@Nullable int[][] rasters) {
        if (rasters == null) {
            return -1.0;
        }
        int bw = rasters[0][0], bh = rasters[0][1], aw = rasters[0][2], ah = rasters[0][3];
        int w = Math.min(bw, aw), h = Math.min(bh, ah);
        long diffPixels = Math.abs((long) bw * bh - (long) w * h);
        int[] bp = rasters[1], ap = rasters[2];
        for (int y = 0; y < h; y++) {
            int bo = y * bw, ao = y * aw;
            for (int x = 0; x < w; x++) {
                if (bp[bo + x] != ap[ao + x]) {
                    diffPixels++;
                }
            }
        }
        long total = Math.max(1L, Math.max((long) bw * bh, (long) aw * ah));
        return Math.round(((double) diffPixels / total) * 10_000.0) / 10_000.0;
    }

    /**
     * Audits {@code dynamicObjectRepository/} trees for orphaned baselines absent from
     * {@code activeBaselineKeys} and versioned {@code <OS>/<ver>/<name>.png} baselines that
     * duplicate an existing root {@code <OS>/<name>.png} baseline (#8380).
     *
     * @param projectRoot        repository root (defaults to working directory if {@code null})
     * @param activeBaselineKeys optional set of expected baseline keys or hashes; empty skips orphan detection
     * @return immutable hygiene report sorted deterministically
     */
    public static BaselineHygieneReport auditBaselines(
            @Nullable Path projectRoot, @Nullable Set<String> activeBaselineKeys) {
        Path root = normalizeRoot(projectRoot);
        Set<String> normalizedActive = normalizeActiveKeys(activeBaselineKeys);
        List<Path> repoRoots = collectBaselineRepoRoots(root);
        Set<String> orphans = new LinkedHashSet<>();
        Set<String> duplicates = new LinkedHashSet<>();
        int total = 0;

        for (Path repoRoot : repoRoots) {
            List<Path> baselines = collectBaselinePngs(repoRoot);
            total += baselines.size();
            for (Path baseline : baselines) {
                inspectBaselineFile(root, repoRoot, baseline, normalizedActive, orphans, duplicates);
            }
        }
        List<String> sortedOrphans = orphans.stream().sorted().toList();
        List<String> sortedDuplicates = duplicates.stream().sorted().toList();
        return new BaselineHygieneReport(sortedOrphans, sortedDuplicates, total);
    }

    private static List<Path> collectBaselineRepoRoots(Path root) {
        List<Path> dirs = new ArrayList<>();
        Set<Path> seen = new LinkedHashSet<>();
        for (String sub : List.of(
                "dynamicObjectRepository",
                "src/main/resources/dynamicObjectRepository",
                "src/test/resources/dynamicObjectRepository")) {
            Path candidate = root.resolve(sub).toAbsolutePath().normalize();
            if (Files.isDirectory(candidate) && !Files.isSymbolicLink(candidate) && seen.add(candidate)) {
                dirs.add(candidate);
            }
        }
        return dirs;
    }

    private static List<Path> collectBaselinePngs(Path repoRoot) {
        List<Path> files = new ArrayList<>();
        try (Stream<Path> walk = Files.walk(repoRoot, 5)) {
            walk.filter(p -> !Files.isSymbolicLink(p))
                    .filter(Files::isRegularFile)
                    .filter(VisualBaselinesManager::isBaselinePng)
                    .forEach(files::add);
        } catch (IOException ignored) {
            // Best-effort baseline audit skips unreadable directories.
        }
        files.sort(Comparator.naturalOrder());
        return files;
    }

    private static boolean isBaselinePng(Path path) {
        Path fileName = path.getFileName();
        if (fileName == null) {
            return false;
        }
        String lower = fileName.toString().toLowerCase(Locale.ROOT);
        return lower.endsWith(".png")
                && !lower.endsWith("_actual.png")
                && !lower.endsWith("-actual.png")
                && !lower.endsWith("_diff.png")
                && !lower.endsWith("-diff.png")
                && !lower.endsWith("_shutterbug.png");
    }

    private static void inspectBaselineFile(
            Path projectRoot,
            Path repoRoot,
            Path baseline,
            Set<String> normalizedActive,
            Set<String> orphans,
            Set<String> duplicates) {
        Path relativeToRepo = repoRoot.relativize(baseline);
        String relativeUnix = relativeToRepo.toString().replace('\\', '/');
        if (relativeToRepo.getNameCount() >= 3) {
            Path osSegment = relativeToRepo.getName(0);
            Path fileName = relativeToRepo.getFileName();
            if (osSegment != null && fileName != null) {
                Path rootOsSibling = repoRoot.resolve(osSegment).resolve(fileName);
                if (Files.isRegularFile(rootOsSibling) && !Files.isSymbolicLink(rootOsSibling)) {
                    duplicates.add(rel(projectRoot, baseline));
                }
            }
        }
        if (!normalizedActive.isEmpty() && !matchesActiveKey(relativeUnix, baseline.getFileName(), normalizedActive)) {
            orphans.add(rel(projectRoot, baseline));
        }
    }

    private static Set<String> normalizeActiveKeys(@Nullable Set<String> activeBaselineKeys) {
        if (activeBaselineKeys == null || activeBaselineKeys.isEmpty()) {
            return Set.of();
        }
        Set<String> normalized = new LinkedHashSet<>();
        for (String raw : activeBaselineKeys) {
            if (raw != null && !raw.isBlank()) {
                String cleaned = raw.trim().replace('\\', '/');
                if (cleaned.toLowerCase(Locale.ROOT).endsWith(".png")) {
                    cleaned = cleaned.substring(0, cleaned.length() - 4);
                }
                normalized.add(cleaned);
            }
        }
        return normalized;
    }

    private static boolean matchesActiveKey(
            String relativeUnix, @Nullable Path fileNamePath, Set<String> activeKeys) {
        String relNoExt = relativeUnix.toLowerCase(Locale.ROOT).endsWith(".png")
                ? relativeUnix.substring(0, relativeUnix.length() - 4)
                : relativeUnix;
        if (activeKeys.contains(relNoExt)) {
            return true;
        }
        if (fileNamePath == null) {
            return false;
        }
        String name = fileNamePath.toString();
        String stem = name.toLowerCase(Locale.ROOT).endsWith(".png")
                ? name.substring(0, name.length() - 4)
                : name;
        if (activeKeys.contains(stem)) {
            return true;
        }
        int underscore = stem.indexOf('_');
        return underscore == 64 && activeKeys.contains(stem.substring(0, 64));
    }

    private static String rel(Path root, Path target) {
        return root.relativize(target.toAbsolutePath().normalize()).toString().replace('\\', '/');
    }

    private static Path normalizeRoot(@Nullable Path root) {
        return (root == null ? Path.of(".") : root).toAbsolutePath().normalize();
    }
}
