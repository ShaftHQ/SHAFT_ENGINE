package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Pre-warms Playwright browser binaries using Maven or {@code npx playwright install}.
 */
final class PlaywrightSetupAction implements SetupAction {

    @Override
    public String actionId() {
        return "install-playwright";
    }

    @Override
    public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) {
        String osFamily = HostEnvSupport.detectOsFamily();
        String buildTool = DashboardRunValidator.detectBuildTool(repoRoot);
        List<String> cmd;
        if ("maven".equals(buildTool)) {
            cmd = List.of(
                    DashboardRunValidator.resolveMavenExecutable(repoRoot, osFamily),
                    "-B", "-ntp", "exec:java",
                    "-Dexec.mainClass=com.microsoft.playwright.CLI",
                    "-Dexec.args=install");
        } else {
            String npx = HostEnvSupport.resolveExecutable(osFamily, "npx");
            if (npx == null) {
                log.accept("Neither pom.xml nor npx found to install Playwright browsers.");
                return 1;
            }
            cmd = List.of(npx, "playwright", "install");
        }
        log.accept("Installing Playwright browsers: " + String.join(" ", cmd));
        DashboardProcessStreamer.CommandResult res =
                DashboardProcessStreamer.execCapture(repoRoot, cmd, 180);
        if (!res.output().isBlank()) {
            log.accept(res.output());
        }
        return res.exitCode() == 0 ? 0 : 1;
    }
}
