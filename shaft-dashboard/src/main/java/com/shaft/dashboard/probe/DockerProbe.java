package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Probes Docker CLI availability for containerized Grid/browser setups.
 */
final class DockerProbe implements ProbePlugin {

    @Override
    public String id() {
        return "docker";
    }

    @Override
    public boolean isApplicable(Path repoRoot, Set<String> detectedStacks) {
        return detectedStacks.contains("docker");
    }

    @Override
    public List<Map<String, Object>> probe(Path repoRoot, String osFamily, boolean fast) {
        String docker = HostEnvSupport.resolveExecutable(osFamily, "docker");
        if (docker == null) {
            return List.of(ProbeSupport.checkItem("docker", "Docker Engine", false, "info",
                    "Docker CLI not found (optional)", ""));
        }
        if (fast) {
            return List.of(ProbeSupport.checkItem("docker", "Docker Engine", false, "ok",
                    "Installed: " + docker, ""));
        }
        DashboardProcessStreamer.CommandResult r =
                DashboardProcessStreamer.execCapture(repoRoot, List.of(docker, "--version"), 4);
        return List.of(ProbeSupport.checkItem("docker", "Docker Engine", false,
                r.exitCode() == 0 ? "ok" : "info",
                r.exitCode() == 0 ? ProbeSupport.firstNonEmptyLine(r.output()) : "Docker unavailable", ""));
    }
}
