package com.shaft.gui.driver;

import com.shaft.gui.internal.image.VisualBaselinesManager;

import javax.annotation.Nullable;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Public facade over {@link VisualBaselinesManager} for downstream modules so they never import
 * {@code com.shaft.gui.internal.image.*}.
 */
public final class VisualBaselinesFacade {
    /** Pending visual regression baseline diff entry. */
    public record VisualDiff(
            String key,
            String baselinePath,
            String actualPath,
            String diffPath,
            String dimensions,
            double mismatchRatio) {
    }

    private VisualBaselinesFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Lists pending visual diffs paired against baseline/actual images in workspace directories. */
    public static List<VisualDiff> listDiffs(@Nullable Path projectRoot) {
        return VisualBaselinesManager.listDiffs(projectRoot).stream()
                .map(entry -> new VisualDiff(
                        entry.key(),
                        entry.baselinePath(),
                        entry.actualPath(),
                        entry.diffPath(),
                        entry.dimensions(),
                        entry.mismatchRatio()))
                .toList();
    }

    /** Promotes approved actual PNGs over baselines ({@code accept}) or discards diffs ({@code reject}). */
    public static Map<String, Object> resolve(
            @Nullable Path projectRoot,
            @Nullable String action,
            @Nullable List<String> keys,
            boolean all) {
        return VisualBaselinesManager.resolve(projectRoot, action, keys, all);
    }
}
