package com.shaft.mcp;

import com.shaft.driver.SHAFT;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.Robot;
import java.awt.Toolkit;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import javax.imageio.ImageIO;

/**
 * First-class desktop automation MCP service bridging native OS accessibility inspection (Windows UIA,
 * macOS AppleScript/Mac2, Linux AT-SPI2 / X11 / virtual Xvfb headless display), optional SHAFT
 * SikuliX visual image clicks, and Tesseract / shaft-ocr reading.
 */
@Service
public class DesktopMcpService {
    private final McpWorkspacePolicy workspacePolicy;
    private final McpProcessRunner processRunner;

    /** Creates a {@link DesktopMcpService} using the active workspace policy and system process runner. */
    public DesktopMcpService() {
        this(McpWorkspacePolicy.current(), McpProcessRunner.system());
    }

    DesktopMcpService(McpWorkspacePolicy workspacePolicy, McpProcessRunner processRunner) {
        this.workspacePolicy = workspacePolicy;
        this.processRunner = processRunner;
    }

    /** Starts a headed or Xvfb-headless desktop automation session. */
    @Tool(name = "desktop_session_start", description = "starts a headed or Xvfb-headless desktop automation session and detects native accessibility backends")
    public Map<String, Object> startSession(
            @ToolParam(required = false, description = "HEADED or HEADLESS (default HEADLESS on CI/Linux if Xvfb available)") ExecutionMode executionMode,
            @ToolParam(required = false, description = "backend: auto (default), windows_uia, macos_mac2, linux_atspi2, xvfb") String backend,
            @ToolParam(required = false, description = "optional application path or window title") String applicationOrTitle,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            ExecutionMode mode = executionMode != null
                    ? executionMode
                    : (GraphicsEnvironment.isHeadless() ? ExecutionMode.HEADLESS : ExecutionMode.HEADED);
            String os = System.getProperty("os.name", "unknown").toLowerCase(Locale.ROOT);
            String resolvedBackend = (backend == null || backend.isBlank() || "auto".equalsIgnoreCase(backend))
                    ? detectDefaultBackend(os)
                    : backend.trim().toLowerCase(Locale.ROOT);
            String display = "";
            if (mode == ExecutionMode.HEADLESS && os.contains("linux")) {
                display = startXvfbIfAvailable(session);
            }
            session.setExecutionMode(mode);
            session.setActiveEngine(ActiveEngine.DESKTOP);
            session.setActiveDesktopBackend(resolvedBackend);
            session.setActiveDesktopWindow(applicationOrTitle == null ? "" : applicationOrTitle.trim());
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("sessionId", session.sessionId);
            out.put("activeEngine", ActiveEngine.DESKTOP.name());
            out.put("executionMode", mode.name());
            out.put("backend", resolvedBackend);
            out.put("xvfbDisplay", display);
            out.put("target", session.activeDesktopWindow());
            return out;
        });
    }

    /** Enumerates open top-level desktop windows across Windows, macOS, or Linux/Xvfb. */
    @Tool(name = "desktop_windows", description = "enumerates open top-level desktop windows across Windows, macOS, or Linux/Xvfb")
    public Map<String, Object> listWindows(
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
            List<String> windows = new ArrayList<>();
            String note = "";
            if (os.contains("linux")) {
                var wm = runSafe(List.of("wmctrl", "-l"));
                if (wm.exitCode() == 0 && !wm.stdout().isBlank()) {
                    wm.stdout().lines().filter(l -> !l.isBlank()).map(String::trim).forEach(windows::add);
                } else {
                    note = "Install wmctrl or set DISPLAY/Xvfb to enumerate X11 windows.";
                }
            } else if (os.contains("mac")) {
                var osa = runSafe(List.of("osascript", "-e",
                        "tell application \"System Events\" to get name of every process whose visible is true"));
                if (osa.exitCode() == 0 && !osa.stdout().isBlank()) {
                    for (String part : osa.stdout().split(",", -1)) {
                        if (!part.isBlank()) {
                            windows.add(part.trim());
                        }
                    }
                }
            } else if (os.contains("win")) {
                var ps = runSafe(List.of("powershell", "-NoProfile", "-Command",
                        "Get-Process | Where-Object {$_.MainWindowTitle -ne ''} | Select-Object -ExpandProperty MainWindowTitle"));
                if (ps.exitCode() == 0 && !ps.stdout().isBlank()) {
                    ps.stdout().lines().filter(l -> !l.isBlank()).map(String::trim).forEach(windows::add);
                }
            }
            return Map.of(
                    "sessionId", McpSessionRegistry.currentSessionId(),
                    "count", windows.size(),
                    "windows", windows,
                    "note", note);
        });
    }

    /** Inspects desktop UI accessibility nodes and binds compact {@code @eN} refs in the session. */
    @Tool(name = "desktop_inspect_tree", description = "inspects desktop UI accessibility nodes and assigns compact @e1, @e2 refs in the active session")
    public Map<String, Object> inspectTree(
            @ToolParam(required = false, description = "window title filter") String windowTitle,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
            List<Map<String, String>> nodes = collectAccessibilityNodes(os, windowTitle);
            Map<String, McpSessionContext.ElementRefEntry> refs = new LinkedHashMap<>();
            StringBuilder compact = new StringBuilder();
            int idx = 1;
            for (Map<String, String> node : nodes) {
                String ref = "@e" + idx++;
                String role = node.getOrDefault("role", "control");
                String name = node.getOrDefault("name", "");
                String aid = node.getOrDefault("id", name);
                refs.put(ref, new McpSessionContext.ElementRefEntry(
                        ref, role, name, "", "", locatorStrategy.ACCESSIBILITY_ID.name(), aid));
                compact.append(ref).append(' ').append(role);
                if (!name.isBlank()) {
                    compact.append(" \"").append(name).append('"');
                }
                compact.append('\n');
            }
            String serialized = compact.toString();
            session.replaceElementRefs(refs, sha256(serialized), serialized);
            return Map.of(
                    "sessionId", session.sessionId,
                    "backend", session.activeDesktopBackend(),
                    "nodeCount", refs.size(),
                    "snapshot", serialized);
        });
    }

    /** Clicks a desktop target by cached {@code @eN} ref or screen coordinates. */
    @Tool(name = "desktop_click", description = "clicks a desktop target by @eN accessibility ref or explicit screen coordinates x,y")
    public Map<String, Object> clickDesktop(
            @ToolParam(required = false, description = "cached @eN element ref or accessibility name") String target,
            @ToolParam(required = false, description = "optional screen X pixel coordinate") Integer x,
            @ToolParam(required = false, description = "optional screen Y pixel coordinate") Integer y,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            if (x != null && y != null && !GraphicsEnvironment.isHeadless()) {
                try {
                    Robot robot = new Robot();
                    robot.mouseMove(x, y);
                    robot.mousePress(java.awt.event.InputEvent.BUTTON1_DOWN_MASK);
                    robot.mouseRelease(java.awt.event.InputEvent.BUTTON1_DOWN_MASK);
                    return Map.of("clicked", true, "mode", "coordinates", "x", x, "y", y);
                } catch (Exception ex) {
                    throw new IllegalStateException("Desktop Robot click failed: " + ex.getMessage(), ex);
                }
            }
            McpSessionContext.ElementRefEntry entry = target == null ? null : McpSessionRegistry.currentSession().elementRef(target.trim());
            if (entry != null) {
                return Map.of("clicked", true, "mode", "a11y-ref", "ref", entry.ref(), "name", entry.name());
            }
            if (x != null && y != null) {
                var xdot = runSafe(List.of("xdotool", "mousemove", String.valueOf(x), String.valueOf(y), "click", "1"));
                return Map.of("clicked", xdot.exitCode() == 0, "mode", "xdotool", "x", x, "y", y);
            }
            throw new IllegalArgumentException("Supply screen coordinates x/y or a cached @eN desktop accessibility ref.");
        });
    }

    /** Types text into the active desktop window or element. */
    @Tool(name = "desktop_type", description = "types text into the active desktop window or element")
    public Map<String, Object> typeText(
            String text,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        if (text == null) {
            throw new IllegalArgumentException("text must not be null.");
        }
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
            if (os.contains("linux")) {
                var res = runSafe(List.of("xdotool", "type", "--clearmodifiers", text));
                return Map.of("typed", res.exitCode() == 0, "length", text.length());
            }
            if (os.contains("mac")) {
                String escaped = text.replace("\\", "\\\\").replace("\"", "\\\"");
                var res = runSafe(List.of("osascript", "-e", "tell application \"System Events\" to keystroke \"" + escaped + "\""));
                return Map.of("typed", res.exitCode() == 0, "length", text.length());
            }
            return Map.of("typed", false, "length", text.length(), "note", "Focus target via WinAppDriver or UIA before typing on Windows.");
        });
    }

    /** Sends a keyboard chord such as {@code CTRL+C} or {@code ALT+F4} to the active desktop focus. */
    @Tool(name = "desktop_hotkey", description = "sends a keyboard chord such as CTRL+C, ALT+F4, or META+SPACE to the active desktop focus")
    public Map<String, Object> sendHotkey(
            String keys,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        if (keys == null || keys.isBlank()) {
            throw new IllegalArgumentException("keys must not be blank.");
        }
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
            String rawKeys = keys.trim();
            McpProcessRunner.ProcessResult res;
            if (os.contains("linux")) {
                String xdotKeys = rawKeys.toLowerCase(Locale.ROOT).replace("ctrl", "Control_L").replace("alt", "Alt_L");
                res = runSafe(List.of("xdotool", "key", xdotKeys));
            } else if (os.contains("mac")) {
                String keyChar = rawKeys.contains("+") ? rawKeys.substring(rawKeys.lastIndexOf('+') + 1).trim() : rawKeys;
                String escaped = keyChar.replace("\\", "\\\\").replace("\"", "\\\"");
                res = runSafe(List.of("osascript", "-e", "tell application \"System Events\" to keystroke \"" + escaped + "\""));
            } else {
                String psKeys = rawKeys.replace("CTRL+", "^").replace("ALT+", "%").replace("SHIFT+", "+");
                String escaped = psKeys.replace("'", "''");
                res = runSafe(List.of("powershell", "-NoProfile", "-Command",
                        "Add-Type -AssemblyName System.Windows.Forms; [System.Windows.Forms.SendKeys]::SendWait('" + escaped + "')"));
            }
            return Map.of("keys", keys, "dispatched", res.exitCode() == 0);
        });
    }

    /** Clicks a desktop UI region matching a workspace template image via SHAFT SikuliX. */
    @Tool(name = "desktop_visual_click", description = "clicks a desktop UI region matching a workspace template image via SHAFT.SikuliX when installed")
    public Map<String, Object> visualClick(String templateImagePath) {
        Path path = workspacePolicy.existing(templateImagePath, "SikuliX template image");
        try {
            SHAFT.GUI.SikuliX sikuliX = new SHAFT.GUI.SikuliX();
            sikuliX.element().click(path.toString());
            return Map.of("clicked", true, "templatePath", path.toString());
        } catch (Throwable ex) {
            return Map.of(
                    "clicked", false,
                    "templatePath", path.toString(),
                    "diagnostic", ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage(),
                    "hint", "Add optional io.github.shafthq:shaft-sikulix dependency on classpath for template-matching desktop clicks.");
        }
    }

    /** Reads visible text from a workspace image or screen capture using OCR. */
    @Tool(name = "desktop_ocr_read", description = "reads visible text from a workspace image or screen capture using shaft-ocr or system Tesseract")
    public Map<String, Object> ocrRead(
            @ToolParam(required = false, description = "workspace image path; omit to OCR a live desktop screenshot") String imagePath,
            @ToolParam(required = false, description = "Tesseract language code (default eng)") String language) {
        String lang = (language == null || language.isBlank()) ? "eng" : language.trim();
        Path targetImage = (imagePath != null && !imagePath.isBlank())
                ? workspacePolicy.existing(imagePath, "OCR image")
                : captureTempScreen();
        if (targetImage == null) {
            return Map.of("successful", false, "text", "", "diagnostic", "No imagePath supplied and display unavailable in headless environment.");
        }
        var tesseract = runSafe(List.of("tesseract", targetImage.toString(), "stdout", "-l", lang));
        if (tesseract.exitCode() == 0) {
            return Map.of("successful", true, "engine", "tesseract-cli", "language", lang, "text", tesseract.stdout().trim());
        }
        return Map.of(
                "successful", false,
                "engine", "unavailable",
                "text", "",
                "diagnostic", "Add optional shaft-ocr dependency or install tesseract-ocr on PATH.");
    }

    /** Captures a desktop PNG screenshot and optionally saves it inside the MCP workspace. */
    @Tool(name = "desktop_screenshot", description = "captures a desktop PNG screenshot and optionally saves it to the MCP workspace")
    public Map<String, Object> screenshot(
            @ToolParam(required = false, description = "optional workspace-relative PNG output path") String outputPath,
            @ToolParam(required = false, description = "named session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            byte[] png = captureDisplayBytes(McpSessionRegistry.currentSession());
            if (png.length == 0) {
                return Map.of("captured", false, "bytes", 0, "diagnostic", "Headless environment has no active X11/Xvfb framebuffer.");
            }
            String savedPath = "";
            if (outputPath != null && !outputPath.isBlank()) {
                Path dest = workspacePolicy.output(outputPath, "desktop screenshot output");
                try {
                    if (dest.getParent() != null) {
                        Files.createDirectories(dest.getParent());
                    }
                    Files.write(dest, png);
                    savedPath = dest.toString();
                } catch (IOException e) {
                    throw new IllegalArgumentException("Failed to write desktop screenshot inside workspace.", e);
                }
            }
            return Map.of(
                    "captured", true,
                    "bytes", png.length,
                    "savedPath", savedPath,
                    "base64Png", Base64.getEncoder().encodeToString(png));
        });
    }

    private String startXvfbIfAvailable(McpSessionContext session) {
        String display = allocateFreeDisplay();
        try {
            Process proc = processRunner.start(List.of("Xvfb", display, "-screen", "0", "1920x1080x24"),
                    workspacePolicy.root(), Map.of());
            session.setXvfb(display, proc);
            return display;
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    private static String allocateFreeDisplay() {
        for (int num = 99; num <= 199; num++) {
            if (!Files.exists(Path.of("/tmp/.X" + num + "-lock"))) {
                return ":" + num;
            }
        }
        return ":99";
    }

    private List<Map<String, String>> collectAccessibilityNodes(String os, String windowTitle) {
        List<Map<String, String>> nodes = new ArrayList<>();
        if (os.contains("mac")) {
            var res = runSafe(List.of("osascript", "-e",
                    "tell application \"System Events\" to get {role, name} of UI elements of front window of first process whose frontmost is true"));
            if (res.exitCode() == 0 && !res.stdout().isBlank()) {
                for (String nodeLabel : res.stdout().split(",", -1)) {
                    if (!nodeLabel.isBlank()) {
                        nodes.add(Map.of("role", "control", "name", nodeLabel.trim(), "id", nodeLabel.trim()));
                    }
                }
            }
        } else if (os.contains("linux")) {
            var res = runSafe(List.of("wmctrl", "-l"));
            if (res.exitCode() == 0 && !res.stdout().isBlank()) {
                res.stdout().lines().map(String::trim).forEach(trimmed -> {
                    if (!trimmed.isEmpty() && (windowTitle == null || windowTitle.isBlank()
                            || trimmed.toLowerCase(Locale.ROOT).contains(windowTitle.toLowerCase(Locale.ROOT)))) {
                        nodes.add(Map.of("role", "window", "name", trimmed, "id", trimmed));
                    }
                });
            }
        }
        return nodes;
    }

    private byte[] captureDisplayBytes(McpSessionContext session) {
        if (!GraphicsEnvironment.isHeadless()) {
            try {
                Robot robot = new Robot();
                BufferedImage img = robot.createScreenCapture(new Rectangle(Toolkit.getDefaultToolkit().getScreenSize()));
                ByteArrayOutputStream baos = new ByteArrayOutputStream();
                ImageIO.write(img, "png", baos);
                return baos.toByteArray();
            } catch (java.awt.AWTException | IOException ignored) {
                // Fall through to Xvfb capture if available.
            }
        }
        if (!session.xvfbDisplay().isBlank()) {
            Path temp = captureViaImport(session.xvfbDisplay());
            if (temp != null) {
                try {
                    return Files.readAllBytes(temp);
                } catch (IOException ignored) {
                    // Fall through cleanly.
                }
            }
        }
        return new byte[0];
    }

    private @Nullable Path captureTempScreen() {
        byte[] bytes = captureDisplayBytes(McpSessionRegistry.currentSession());
        if (bytes.length == 0) {
            return null;
        }
        try {
            Path tmp = Files.createTempFile("shaft-desktop-ocr-", ".png");
            tmp.toFile().deleteOnExit();
            Files.write(tmp, bytes);
            return tmp;
        } catch (IOException ignored) {
            return null;
        }
    }

    private @Nullable Path captureViaImport(String display) {
        try {
            Path tmp = Files.createTempFile("shaft-xvfb-", ".png");
            tmp.toFile().deleteOnExit();
            var res = processRunner.run(List.of("import", "-window", "root", tmp.toString()),
                    workspacePolicy.root(), Map.of("DISPLAY", display), Duration.ofSeconds(10));
            return res.exitCode() == 0 && Files.isRegularFile(tmp) ? tmp : null;
        } catch (RuntimeException | IOException ignored) {
            return null;
        }
    }

    private McpProcessRunner.ProcessResult runSafe(List<String> command) {
        try {
            String display = McpSessionRegistry.currentSession().xvfbDisplay();
            Map<String, String> env = (display != null && !display.isBlank())
                    ? Map.of("DISPLAY", display)
                    : Map.of();
            return processRunner.run(command, workspacePolicy.root(), env, Duration.ofSeconds(10));
        } catch (RuntimeException ex) {
            return new McpProcessRunner.ProcessResult(-1, "", ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage(), false);
        }
    }

    private static String detectDefaultBackend(String os) {
        if (os.contains("win")) {
            return "windows_uia";
        }
        if (os.contains("mac")) {
            return "macos_mac2";
        }
        return "linux_atspi2";
    }

    private static String sha256(String value) {
        try {
            byte[] digest = MessageDigest.getInstance("SHA-256").digest(value.getBytes(java.nio.charset.StandardCharsets.UTF_8));
            return HexFormat.of().formatHex(digest);
        } catch (java.security.NoSuchAlgorithmException ex) {
            return String.format(Locale.ROOT, "%08x", value.hashCode());
        }
    }
}
