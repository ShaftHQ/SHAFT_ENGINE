package com.shaft.dashboard.setup;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.probe.SystemProbe;
import org.jspecify.annotations.Nullable;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Coordinates cross-OS remediation guides and allowlisted {@link SetupAction} execution
 * streamed asynchronously over {@link DashboardProcessStreamer}.
 */
public final class SetupManager {

    private final Path repoRoot;
    private final DashboardProcessStreamer streamer;
    private final Map<String, SetupAction> actions = new LinkedHashMap<>();
    private final Map<String, String> actionAliases = Map.of(
            "appium-start", "start-appium",
            "appium-stop", "stop-appium",
            "start-emulator", "boot-emulator",
            "start-ios-sim", "boot-simulator");

    /** Creates a setup manager with built-in cross-OS remediation actions. */
    public SetupManager(Path repoRoot, DashboardProcessStreamer streamer, SystemProbe systemProbe) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.streamer = streamer;
        register(new AutoPrepareSetupAction(systemProbe));
        register(new AppiumSetupAction(true, systemProbe));
        register(new AppiumSetupAction(false, systemProbe));
        register(new EmulatorSetupAction(true));
        register(new EmulatorSetupAction(false));
        register(new IosSimulatorSetupAction(true));
        register(new IosSimulatorSetupAction(false));
        register(new PlaywrightSetupAction());
        for (SetupAction extra : MobileRemediationActions.createAll()) {
            register(extra);
        }
    }

    /** Registers a {@link SetupAction} SPI implementation. */
    public void register(SetupAction action) {
        actions.put(action.actionId(), action);
    }

    /** Returns OS-tailored remediation steps and AI setup prompt. */
    public Map<String, Object> getSetupGuide() {
        String osFamily = HostEnvSupport.detectOsFamily();
        Map<String, List<Map<String, String>>> guides = new LinkedHashMap<>();
        guides.put("linux", List.of(
                step("jdk", "Install JDK 25", "sdk install java 25-tem || sudo apt-get install openjdk-25-jdk"),
                step("playwright", "Pre-warm Playwright browsers", "mvn -B exec:java -Dexec.mainClass=com.microsoft.playwright.CLI -Dexec.args=\"install\""),
                step("android", "Android Emulator (API <= 36, swiftshader_indirect)", "emulator -avd <avd> -no-audio -no-boot-anim -gpu swiftshader_indirect"),
                step("appium", "Install & Start Appium 2/3", "npm install -g appium && appium driver install uiautomator2")));
        guides.put("macos", List.of(
                step("jdk", "Install JDK 25", "brew install --cask temurin@25"),
                step("ios", "Xcode & iOS Simulators", "sudo xcode-select -s /Applications/Xcode.app/Contents/Developer"),
                step("android", "Android SDK & API <= 36 AVD", "brew install --cask android-commandlinetools"),
                step("appium", "Install Appium + XCUITest + UiAutomator2", "npm install -g appium && appium driver install xcuitest uiautomator2")));
        guides.put("windows", List.of(
                step("jdk", "Install JDK 25", "winget install EclipseAdoptium.Temurin.25.JDK"),
                step("android", "Configure ANDROID_HOME", "setx ANDROID_HOME \"%LOCALAPPDATA%\\Android\\Sdk\""),
                step("appium", "Install & Start Appium", "npm install -g appium && appium driver install uiautomator2")));

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("osFamily", osFamily);
        out.put("availableActions", List.copyOf(actions.keySet()));
        out.put("guides", guides);
        out.put("currentGuide", guides.getOrDefault(osFamily, List.of()));
        out.put("aiPrompt", "Audit this SHAFT workstation for JDK 25, Maven/Gradle, Playwright, "
                + "Android API <= 36 AVD, iOS Simulator (macOS), and Appium, then run `shaft-cli dashboard --self-test`.");
        return out;
    }

    /** Validates and launches an allowlisted setup action asynchronously via SSE. */
    public Map<String, Object> executeAction(@Nullable Map<String, Object> body) {
        if (body == null) {
            throw new IllegalArgumentException("Setup action payload cannot be empty");
        }
        String rawAction = DashboardJson.str(body, "action", "").trim().toLowerCase(Locale.ROOT);
        String resolvedAction = actionAliases.getOrDefault(rawAction, rawAction);
        SetupAction action = actions.get(resolvedAction);
        if (action == null) {
            throw new IllegalArgumentException("Unsupported setup action: " + rawAction);
        }
        validateTokenField(body, "avd");
        validateTokenField(body, "avdName");
        validateTokenField(body, "simDevice");
        validateTokenField(body, "simOs");
        validateTokenField(body, "platform");

        Map<String, Object> safeReq = new LinkedHashMap<>(body);
        DashboardProcessStreamer.TaskInfo task = streamer.startJavaTaskWithInfo(
                "Setup: " + rawAction,
                "setup",
                (info, log) -> action.execute(repoRoot, safeReq, log),
                null);
        return Map.of(
                "accepted", true,
                "action", rawAction,
                "taskId", task.id,
                "message", "Started setup action: " + rawAction);
    }

    private static void validateTokenField(Map<String, Object> body, String key) {
        Object raw = body.get(key);
        if (raw == null) {
            return;
        }
        String val = String.valueOf(raw).trim();
        if (!val.isEmpty() && !DashboardRunValidator.SAFE_TOKEN.matcher(val).matches()) {
            throw new IllegalArgumentException("Invalid characters in setup parameter '" + key + "'");
        }
    }

    private static Map<String, String> step(String id, String title, String command) {
        Map<String, String> m = new LinkedHashMap<>();
        m.put("id", id);
        m.put("title", title);
        m.put("command", command);
        return m;
    }
}
