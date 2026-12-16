package com.shaft.dashboard.probe;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Public SPI for workstation environment probes (Web browsers, Mobile toolchains,
 * Selenium Grid, Docker).
 */
public interface ProbePlugin {

    /**
     * Stable probe plugin identifier.
     *
     * @return plugin ID
     */
    String id();

    /**
     * Determines whether this probe applies to the active repository's detected stacks.
     *
     * @param repoRoot       target repository root
     * @param detectedStacks active stacks detected in the repository
     * @return {@code true} when applicable
     */
    boolean isApplicable(Path repoRoot, Set<String> detectedStacks);

    /**
     * Executes environment checks for this plugin.
     *
     * @param repoRoot target repository root
     * @param osFamily normalized OS family ({@code linux}, {@code macos}, {@code windows})
     * @param fast     when {@code true}, avoids slow external subprocess probes
     * @return list of check maps ({@code id}, {@code label}, {@code applicable}, {@code status}, {@code detail}, {@code hint})
     */
    List<Map<String, Object>> probe(Path repoRoot, String osFamily, boolean fast);
}
