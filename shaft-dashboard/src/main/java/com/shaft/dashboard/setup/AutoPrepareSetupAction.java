package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.probe.SystemProbe;

import java.nio.file.Path;
import java.util.Locale;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Orchestrates 1-click Auto-Prepare for the selected platform (Playwright for Web,
 * Appium + API <= 36 AVD for Android, Appium + macOS Simulator for iOS).
 */
final class AutoPrepareSetupAction implements SetupAction {

    private final AppiumSetupAction startAppium;
    private final EmulatorSetupAction bootEmulator;
    private final IosSimulatorSetupAction bootSimulator;
    private final PlaywrightSetupAction installPlaywright;

    AutoPrepareSetupAction(SystemProbe systemProbe) {
        this.startAppium = new AppiumSetupAction(true, systemProbe);
        this.bootEmulator = new EmulatorSetupAction(true);
        this.bootSimulator = new IosSimulatorSetupAction(true);
        this.installPlaywright = new PlaywrightSetupAction();
    }

    @Override
    public String actionId() {
        return "auto-prepare";
    }

    @Override
    public int execute(Path repoRoot, Map<String, Object> request, Consumer<String> log) throws Exception {
        String platform = DashboardJson.str(request, "platform", "web").trim().toLowerCase(Locale.ROOT);
        log.accept("Auto-Prepare starting for platform=" + platform + " on " + HostEnvSupport.detectOsFamily());
        return switch (platform) {
            case "android" -> {
                int appiumRc = startAppium.execute(repoRoot, request, log);
                int emuRc = bootEmulator.execute(repoRoot, request, log);
                yield (appiumRc == 0 && emuRc == 0) ? 0 : 1;
            }
            case "ios" -> {
                int appiumRc = startAppium.execute(repoRoot, request, log);
                int simRc = bootSimulator.execute(repoRoot, request, log);
                yield (appiumRc == 0 && simRc == 0) ? 0 : 1;
            }
            case "web" -> installPlaywright.execute(repoRoot, request, log);
            default -> {
                log.accept("No extra local services required for platform=" + platform);
                yield 0;
            }
        };
    }
}
