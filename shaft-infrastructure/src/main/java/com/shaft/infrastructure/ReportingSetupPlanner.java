package com.shaft.infrastructure;

import java.net.URI;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Release-coupled planner for the reporting profile's portable Node and Allure tools. */
public final class ReportingSetupPlanner {
    public static final String NODE_VERSION = "26.15.0";
    public static final String ALLURE_VERSION = "3.34.1";
    private static final String ALLURE_SHA256 = "7097fff5aa5bada845932726c576b1d90734c3bb2dded3de3c8f73f0b2f494f6";
    public static final String ALLURE_LOCK_SHA256 = "4174fd5913b331c2bda64cd0d649fd5468fde649cabfc810a0a673b63f764723";
    private static final Map<String, String> NODE_SHA256 = Map.of(
            "darwin-arm64.tar.gz", "6de622de10ad1bd66a25d6d5d9cef09aafc9b9985a79e83dfa0d52f0c93be406",
            "darwin-x64.tar.gz", "4cb7bb2d4757f21159359588d340a77df31c6055af4948e0891de910474f7f06",
            "linux-arm64.tar.gz", "7fee839b2ac4e5f1ed4cf56c2e484b317e9ca8e06b7829fa10ba465a98251e67",
            "linux-x64.tar.gz", "a531f5c08156828506cb0db029ef0ed4c4411482a2961763bcb1408ff2dbc0c0",
            "win-arm64.zip", "bc314197252db356d936f0e3d9c5e6f7fe3440769d1e34360994dae99cbdf32b",
            "win-x64.zip", "879421a4c4fc4c77a55c8e12ac1e1dadb3c4d4a52292d89d86a853468ba97f53");

    private ReportingSetupPlanner() { }

    /**
     * Plans the reporting (Allure) setup actions for the platform, architecture and mode.
     */
    public static SetupPlan plan(SetupPlatform platform, SetupArchitecture architecture, SetupMode mode) {
        String platformToken = switch (platform) {
            case WINDOWS -> "win";
            case MACOS -> "darwin";
            case LINUX -> "linux";
        };
        String extension = platform == SetupPlatform.WINDOWS ? "zip"
                : "tar.gz";
        String classifier = platformToken + '-' + architecture.artifactName() + '.' + extension;
        String nodeFile = "node-v" + NODE_VERSION + '-' + classifier;
        String nodeHash = NODE_SHA256.get(classifier);
        if (nodeHash == null) throw new IllegalArgumentException("Unsupported reporting platform: " + classifier);
        SetupActionKind kind = mode == SetupMode.EXTERNAL ? SetupActionKind.DIAGNOSE : SetupActionKind.INSTALL;
        SetupAction node = new SetupAction(SetupTarget.NODE, kind, NODE_VERSION,
                URI.create("https://nodejs.org/dist/v" + NODE_VERSION + '/' + nodeFile),
                "sha256:" + nodeHash, false, Set.of());
        SetupAction allure = new SetupAction(SetupTarget.ALLURE, kind, ALLURE_VERSION,
                URI.create("https://registry.npmjs.org/allure/-/allure-" + ALLURE_VERSION + ".tgz"),
                "sha256:" + ALLURE_SHA256, "sha256:" + ALLURE_LOCK_SHA256, false, Set.of());
        return SetupPlan.create(SetupProfile.REPORTING, platform, architecture, mode, List.of(node, allure));
    }
}
