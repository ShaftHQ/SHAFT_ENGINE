package com.shaft.mcp;

import com.shaft.gui.element.TouchActions;
import com.shaft.tools.io.EngineReportingFacade;
import io.appium.java_client.remote.SupportsContextSwitching;
import org.jspecify.annotations.Nullable;
import org.openqa.selenium.ScreenOrientation;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.interactions.Interactive;
import org.openqa.selenium.interactions.Pause;
import org.openqa.selenium.interactions.PointerInput;
import org.openqa.selenium.interactions.Sequence;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import static com.shaft.mcp.McpEngineSessionState.elementActions;
import static com.shaft.mcp.McpEngineSessionState.getDriver;
import static com.shaft.mcp.McpEngineSessionState.getLocator;

/**
 * Spring-injected helper executing mobile replay, action-block formatting, coordinate touch
 * gestures, and context trace recording delegated from {@link MobileService}.
 */
@Component
class McpMobileActionsHelper {

    void replay(McpMobileRecordedAction action) {
        locatorStrategy strategy = action.locatorStrategy().isBlank()
                ? null
                : locatorStrategy.valueOf(action.locatorStrategy());
        Map<String, String> params = action.parameters();
        if (!replayElementAction(action, strategy, params) && !replayGestureOrDeviceAction(action, params)) {
            throw new IllegalArgumentException("Unsupported mobile recording action: " + action.action());
        }
    }

    private boolean replayElementAction(
            McpMobileRecordedAction action, locatorStrategy strategy, Map<String, String> params) {
        switch (action.action()) {
            case "tap" -> getDriver().touch().tap(getLocator(strategy, action.locatorValue()));
            case "doubleTap" -> getDriver().touch().doubleTap(getLocator(strategy, action.locatorValue()));
            case "longTap" -> getDriver().touch().longTap(getLocator(strategy, action.locatorValue()));
            case "type" -> {
                requireSensitive(action);
                elementActions().type(getLocator(strategy, action.locatorValue()), params.get("value"));
            }
            case "clear" -> elementActions().clear(getLocator(strategy, action.locatorValue()));
            case "swipeByOffset" -> getDriver().touch().swipeByOffset(getLocator(strategy, action.locatorValue()),
                    integer(params, "xOffset"), integer(params, "yOffset"));
            case "swipeElementIntoView" -> getDriver().touch().swipeElementIntoView(
                    getLocator(strategy, action.locatorValue()),
                    TouchActions.SwipeDirection.valueOf(params.get("direction")));
            case "swipeTextIntoView" -> getDriver().touch().swipeElementIntoView(
                    params.get("targetText"),
                    TouchActions.SwipeMovement.valueOf(params.get("movement")));
            default -> {
                return false;
            }
        }
        return true;
    }

    private boolean replayGestureOrDeviceAction(McpMobileRecordedAction action, Map<String, String> params) {
        switch (action.action()) {
            case "tapCoordinates" -> performTapCoordinates(integer(params, "x"), integer(params, "y"));
            case "swipeCoordinates" -> performSwipeCoordinates(
                    integer(params, "startX"),
                    integer(params, "startY"),
                    integer(params, "endX"),
                    integer(params, "endY"),
                    integer(params, "durationMillis"));
            case "rotate" -> getDriver().touch().rotate(ScreenOrientation.valueOf(params.get("orientation")));
            case "hideKeyboard" -> getDriver().touch().hideNativeKeyboard();
            case "keyboardKey" -> getDriver().touch().nativeKeyboardKeyPress(
                    TouchActions.KeyboardKeys.valueOf(params.get("key")));
            case "backgroundApp" -> getDriver().touch().sendAppToBackground(integer(params, "seconds"));
            case "activateApp" -> getDriver().touch().activateAppFromBackground(params.get("appId"));
            default -> {
                return false;
            }
        }
        return true;
    }

    McpMobileActionResult actionResult(
            McpMobileRecordingService recorder,
            String action,
            locatorStrategy locatorStrategy,
            String locatorValue,
            Map<String, String> parameters,
            String javaCode,
            String redactedJavaCode,
            boolean sensitive) {
        McpMobileRecordedAction recorded = recorder.record(
                action,
                locatorStrategy,
                locatorValue,
                parameters,
                javaCode,
                redactedJavaCode,
                sensitive);
        List<String> warnings = actionWarnings(action, locatorStrategy, recorded,
                "Ignored: recording is not active — call capture_start (with a mobile engine active) to "
                        + "capture this step.");
        return new McpMobileActionResult(action, recorded != null, actionBlock(action, javaCode), warnings);
    }

    static List<String> actionWarnings(
            String action,
            locatorStrategy locatorStrategy,
            McpMobileRecordedAction recorded,
            String notRecordedWarning) {
        LinkedHashSet<String> warnings = new LinkedHashSet<>();
        if (McpAppiumLocatorSuggester.isCoordinateFallback(action, locatorStrategy)) {
            warnings.add(McpAppiumLocatorSuggester.COORDINATE_FALLBACK_WARNING);
        }
        if (recorded == null) {
            warnings.add(notRecordedWarning);
        } else {
            warnings.addAll(recorded.warnings());
        }
        return List.copyOf(warnings);
    }

    static String safeContext(SupportsContextSwitching contextDriver) {
        try {
            return text(contextDriver.getContext());
        } catch (RuntimeException ignored) {
            return "unsupported by active provider";
        }
    }

    static Map<String, String> mobileDeviceProfile(String browserName) {
        try {
            return EngineReportingFacade.mcpDeviceProfile(getDriver().getDriver(), browserName);
        } catch (RuntimeException exception) {
            return EngineReportingFacade.mcpDeviceProfile(browserName);
        }
    }

    static void recordContextSwitch(
            WebDriver driver,
            String requestedContext,
            String contextBefore,
            String contextAfter,
            RuntimeException exception) {
        Map<String, String> metadata = new LinkedHashMap<>(EngineReportingFacade.mobileMetadata(
                driver, exception != null));
        metadata.put("contextBefore", contextBefore);
        metadata.put("contextAfter", text(contextAfter).isBlank() ? "unavailable" : contextAfter);
        metadata.put("requestedContext", text(requestedContext));
        EngineReportingFacade.recordTraceEvent(
                "mobile-context",
                "MOBILE_SWITCH_CONTEXT",
                exception == null ? "passed" : "failed",
                requestedContext,
                driver,
                "Switch MCP mobile context to \"" + requestedContext + "\"",
                exception,
                metadata,
                List.of());
    }

    static @Nullable Path writeScreenshot(McpWorkspacePolicy workspacePolicy, @Nullable String outputPath, byte[] png) {
        if (outputPath == null || outputPath.isBlank()) {
            return null;
        }
        Path resolved = workspacePolicy.output(outputPath, "Mobile screenshot output path");
        try {
            Path parent = resolved.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            return Files.write(resolved, png);
        } catch (IOException exception) {
            throw new IllegalArgumentException(
                    "Mobile screenshot output path cannot be written inside the MCP workspace.", exception);
        }
    }

    static void performTapCoordinates(int x, int y) {
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        Sequence tap = new Sequence(finger, 0);
        tap.addAction(finger.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), x, y));
        tap.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        tap.addAction(new Pause(finger, Duration.ofMillis(100)));
        tap.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        ((Interactive) getDriver().getDriver()).perform(List.of(tap));
    }

    static void performSwipeCoordinates(int startX, int startY, int endX, int endY, int durationMillis) {
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        Sequence swipe = new Sequence(finger, 0);
        swipe.addAction(finger.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), startX, startY));
        swipe.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        swipe.addAction(finger.createPointerMove(
                Duration.ofMillis(Math.max(durationMillis, 100)),
                PointerInput.Origin.viewport(),
                endX,
                endY));
        swipe.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        ((Interactive) getDriver().getDriver()).perform(List.of(swipe));
    }

    static McpCodeBlock actionBlock(String action, String javaCode) {
        return new McpCodeBlock(
                "mobile-action-" + action,
                "Mobile action snippet",
                McpCodeBlock.Kind.ACTION,
                "java",
                List.of("com.shaft.driver.SHAFT"),
                javaCode + System.lineSeparator(),
                "Paste inside a method that already owns a SHAFT.GUI.WebDriver named driver.",
                true,
                List.of(),
                List.of());
    }

    static McpCodeBlock webEmulationSetupBlock(
            String targetUrl,
            BrowserType browserType,
            String deviceName,
            int width,
            int height,
            double pixelRatio,
            String userAgent,
            boolean headless) {
        boolean custom = width > 0 && height > 0;
        StringBuilder code = new StringBuilder();
        code.append("SHAFT.Properties.platform.set().targetPlatform(\"Linux\");\n");
        code.append("SHAFT.Properties.mobile.set().browserName(\"\");\n");
        code.append("SHAFT.Properties.web.set()\n");
        code.append("        .targetBrowserName(\"").append(browserType.name()).append("\")\n");
        code.append("        .headlessExecution(").append(headless).append(")\n");
        code.append("        .isMobileEmulation(true)\n");
        code.append("        .mobileEmulationIsCustomDevice(").append(custom).append(")\n");
        if (custom) {
            code.append("        .mobileEmulationWidth(").append(width).append(")\n");
            code.append("        .mobileEmulationHeight(").append(height).append(")\n");
            code.append("        .mobileEmulationPixelRatio(").append(pixelRatio > 0 ? pixelRatio : 1.0).append(")\n");
        } else {
            code.append("        .mobileEmulationDeviceName(").append(java(deviceName)).append(")\n");
        }
        code.append("        .mobileEmulationUserAgent(").append(java(userAgent)).append(");\n");
        code.append("SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver();\n");
        if (!text(targetUrl).isBlank()) {
            code.append("driver.browser().navigateToURL(").append(java(targetUrl)).append(");\n");
        }
        return new McpCodeBlock(
                "mobile-web-emulation-setup",
                "Mobile web emulation setup",
                McpCodeBlock.Kind.SETUP,
                "java",
                List.of("com.shaft.driver.SHAFT"),
                code.toString(),
                "Paste into setup before mobile web emulation actions.",
                true,
                List.of(),
                List.of());
    }

    static McpCodeBlock nativeSetupBlock(
            String platform,
            String deviceName,
            String server,
            String automation,
            String platformVersion,
            String udid,
            String app,
            String appPackage,
            String appActivity,
            String bundleId) {
        StringBuilder code = new StringBuilder();
        code.append("SHAFT.Properties.platform.set()\n");
        code.append("        .targetPlatform(").append(java(platform)).append(")\n");
        code.append("        .executionAddress(").append(java(server)).append(");\n");
        code.append("SHAFT.Properties.web.set().isMobileEmulation(false);\n");
        code.append("SHAFT.Properties.mobile.set()\n");
        code.append("        .platformName(").append(java(platform)).append(")\n");
        code.append("        .automationName(").append(java(automation)).append(")\n");
        code.append("        .deviceName(").append(java(deviceName)).append(")\n");
        code.append("        .platformVersion(").append(java(platformVersion)).append(")\n");
        code.append("        .udid(").append(java(udid)).append(")\n");
        code.append("        .browserName(\"\")\n");
        code.append("        .app(").append(java(app)).append(")\n");
        code.append("        .appPackage(").append(java(appPackage)).append(")\n");
        code.append("        .appActivity(").append(java(appActivity)).append(")\n");
        code.append("        .bundleId(").append(java(bundleId)).append(");\n");
        code.append("SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver();\n");
        return new McpCodeBlock(
                "mobile-native-setup",
                "Native mobile Appium setup",
                McpCodeBlock.Kind.SETUP,
                "java",
                List.of("com.shaft.driver.SHAFT"),
                code.toString(),
                "Paste into setup before native mobile actions.",
                true,
                List.of(),
                nativeWarnings(platform, app, appPackage, appActivity, bundleId));
    }

    static List<String> nativeWarnings(
            String platform,
            String app,
            String appPackage,
            String appActivity,
            String bundleId) {
        List<String> warnings = new ArrayList<>();
        if ("Android".equals(platform) && text(app).isBlank()
                && (text(appPackage).isBlank() || text(appActivity).isBlank())) {
            warnings.add("For installed Android apps, provide appPackage and appActivity when app is blank.");
        }
        if ("iOS".equals(platform) && text(app).isBlank() && text(bundleId).isBlank()) {
            warnings.add("For installed iOS apps, provide bundleId when app is blank.");
        }
        return List.copyOf(warnings);
    }

    static BrowserType browserType(String browser) {
        if (browser == null || browser.isBlank()) {
            return BrowserType.CHROME;
        }
        BrowserType browserType = BrowserType.valueOf(browser.trim().toUpperCase(Locale.ROOT));
        if (browserType != BrowserType.CHROME && browserType != BrowserType.EDGE) {
            throw new IllegalArgumentException("Mobile web emulation supports CHROME or EDGE.");
        }
        return browserType;
    }

    static String platform(String platformName) {
        String platform = text(platformName).toLowerCase(Locale.ROOT);
        return switch (platform) {
            case "android" -> "Android";
            case "ios" -> "iOS";
            default -> throw new IllegalArgumentException("platformName must be Android or iOS.");
        };
    }

    static <T extends Enum<T>> T enumValue(Class<T> type, String value, T fallback) {
        if (value == null || value.isBlank()) {
            return fallback;
        }
        return Enum.valueOf(type, value.trim().toUpperCase(Locale.ROOT));
    }

    static int integer(Map<String, String> values, String key) {
        return Integer.parseInt(values.get(key));
    }

    static void requireSensitive(McpMobileRecordedAction action) {
        if (!action.sensitiveValueStored()) {
            throw new IllegalArgumentException("Recording action `" + action.action()
                    + "` omitted sensitive values and cannot be replayed without manual replacement.");
        }
    }

    static String textOrDefault(String value, String fallback) {
        String text = text(value);
        return text.isBlank() ? fallback : text;
    }

    static String text(String value) {
        return value == null ? "" : value.trim();
    }

    static String java(String value) {
        String text = value == null ? "" : value;
        return "\"" + text
                .replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replace("\n", "\\n")
                .replace("\r", "\\r")
                .replace("\t", "\\t") + "\"";
    }
}
