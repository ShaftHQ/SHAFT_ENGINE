package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Probes Playwright browser cache and local WebDriver browser installations.
 */
final class WebBrowserProbe implements ProbePlugin {

    @Override
    public String id() {
        return "web-browsers";
    }

    @Override
    public boolean isApplicable(Path repoRoot, Set<String> detectedStacks) {
        return detectedStacks.isEmpty() || detectedStacks.contains("web");
    }

    @Override
    public List<Map<String, Object>> probe(Path repoRoot, String osFamily, boolean fast) {
        Path cacheDir = ProbeSupport.resolvePlaywrightCache(osFamily);
        boolean cacheExists = cacheDir != null && Files.isDirectory(cacheDir);
        List<String> browsers = ProbeSupport.listPlaywrightBrowsers(cacheDir);
        if (cacheExists && !browsers.isEmpty()) {
            return List.of(ProbeSupport.checkItem("playwright", "Playwright Browsers", true, "ok",
                    "Cached browsers: " + String.join(", ", browsers), ""));
        }
        if (!fast) {
            String npx = HostEnvSupport.resolveExecutable(osFamily, "npx");
            if (npx != null) {
                DashboardProcessStreamer.CommandResult r = DashboardProcessStreamer.execCapture(
                        repoRoot, List.of(npx, "--no-install", "playwright", "--version"), 5);
                if (r.exitCode() == 0) {
                    return List.of(ProbeSupport.checkItem("playwright", "Playwright Browsers", true, "ok",
                            ProbeSupport.firstNonEmptyLine(r.output()), ""));
                }
            }
        }
        return List.of(ProbeSupport.checkItem("playwright", "Playwright Browsers", false, "info",
                "Playwright browser cache not populated yet (SHAFT auto-downloads on first Playwright run)",
                "Optional pre-warm: mvn exec:java -e -D exec.mainClass=com.microsoft.playwright.CLI -D exec.args=\"install\""));
    }
}
