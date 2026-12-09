package com.shaft.heal.model;

/**
 * Generates deterministic unified-diff locator patch cards and classifies heal outcomes across
 * Web, Mobile (including iOS hittability validation), Desktop, API, and DB surfaces.
 */
public final class HealerPatchGenerator {

    private HealerPatchGenerator() {
    }

    public enum Outcome {
        RECOVERED,
        AMBIGUOUS,
        PRODUCT_DEFECT,
        HITTABILITY_BLOCKED
    }

    /** Classifies the healing outcome based on live-tree presence, candidate count, and iOS hittability. */
    public static Outcome classify(
            int candidateMatchCount,
            boolean targetExistsOnLiveTree,
            HealingPlatform platform,
            boolean hittable) {
        if (!targetExistsOnLiveTree || candidateMatchCount == 0) {
            return Outcome.PRODUCT_DEFECT;
        }
        if (platform == HealingPlatform.IOS && !hittable) {
            return Outcome.HITTABILITY_BLOCKED;
        }
        return candidateMatchCount == 1 ? Outcome.RECOVERED : Outcome.AMBIGUOUS;
    }

    /** Formats a unified diff snippet for a single-line locator repair proposal. */
    public static String unifiedDiff(
            String relativeFilePath,
            int lineNumber,
            String oldLine,
            String newLine) {
        String path = (relativeFilePath == null || relativeFilePath.isBlank())
                ? "src/test/java/UnknownTest.java"
                : relativeFilePath.trim().replace('\\', '/');
        int startLine = Math.max(1, lineNumber);
        return "--- a/" + path + "\n"
                + "+++ b/" + path + "\n"
                + "@@ -" + startLine + ",1 +" + startLine + ",1 @@\n"
                + "-" + (oldLine == null ? "" : oldLine) + "\n"
                + "+" + (newLine == null ? "" : newLine) + "\n";
    }
}
