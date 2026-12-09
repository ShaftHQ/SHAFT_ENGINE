package com.shaft.mcp;

import com.shaft.tools.io.PdfFileManager;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.security.MessageDigest;
import java.time.Duration;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * Workspace-governed CLI execution and File/PDF/checksum automation tools wrapping SHAFT CLI,
 * FileActions, and PdfFileManager with automatic secret redaction.
 */
@Service
public class TerminalFileMcpService {
    private static final int MAX_OUTPUT_CHARS = 16_000;
    private static final Pattern SECRET_PATTERN = Pattern.compile(
            "(?i)(password|passwd|token|secret|api[-_]?key|access[-_]?token|authorization)\\s*[=:]\\s*(?!Bearer\\s+\\*\\*\\*)\\S+");
    private static final Pattern BEARER_PATTERN = Pattern.compile("(?i)authorization\\s*:\\s*bearer\\s+\\S+");

    private final McpWorkspacePolicy workspacePolicy;
    private final McpProcessRunner processRunner;

    /** Creates a {@link TerminalFileMcpService} using the active workspace policy and system process runner. */
    public TerminalFileMcpService() {
        this(McpWorkspacePolicy.current(), McpProcessRunner.system());
    }

    TerminalFileMcpService(McpWorkspacePolicy workspacePolicy, McpProcessRunner processRunner) {
        this.workspacePolicy = workspacePolicy;
        this.processRunner = processRunner;
    }

    /** Executes a bounded local, Docker, or SSH shell command inside the workspace with secret redaction. */
    @Tool(name = "terminal_exec", description = "executes a bounded local, Docker, or SSH shell command inside the workspace with automatic secret redaction")
    public Map<String, Object> terminalExec(
            String command,
            @ToolParam(required = false, description = "workspace-relative working directory") String workingDir,
            @ToolParam(required = false, description = "target: local (default), docker, or ssh") String target,
            @ToolParam(required = false, description = "docker container name or SSH user@host when target is docker/ssh") String remoteTarget,
            @ToolParam(required = false, description = "timeout in seconds (default 30, max 300)") Integer timeoutSeconds) {
        if (command == null || command.isBlank()) {
            throw new IllegalArgumentException("command must not be blank.");
        }
        Path cwd = (workingDir == null || workingDir.isBlank())
                ? workspacePolicy.root()
                : workspacePolicy.existing(workingDir, "terminal working directory");
        int timeout = Math.max(1, Math.min(timeoutSeconds == null ? 30 : timeoutSeconds, 300));
        String resolvedTarget = (target == null || target.isBlank()) ? "local" : target.trim().toLowerCase(Locale.ROOT);
        List<String> argv = buildShellCommand(resolvedTarget, remoteTarget, command);
        McpProcessRunner.ProcessResult res = processRunner.run(argv, cwd, Map.of(), Duration.ofSeconds(timeout));
        return Map.of(
                "target", resolvedTarget,
                "exitCode", res.exitCode(),
                "timedOut", res.timedOut(),
                "stdout", trim(redactSecrets(res.stdout()), MAX_OUTPUT_CHARS),
                "stderr", trim(redactSecrets(res.stderr()), MAX_OUTPUT_CHARS));
    }

    /** Reads a workspace text, JSON, CSV, PDF, or SHA-256 checksum within bounded character limits. */
    @Tool(name = "file_read", description = "reads a workspace text, JSON, CSV, PDF, or SHA-256 checksum via SHAFT FileActions within bounded character limits")
    public Map<String, Object> fileRead(
            String path,
            @ToolParam(required = false, description = "mode: text (default), pdf, checksum") String mode,
            @ToolParam(required = false, description = "maximum characters to return (default 16000)") Integer maxChars) {
        Path resolved = workspacePolicy.existing(path, "file_read path");
        String resolvedMode = (mode == null || mode.isBlank()) ? "text" : mode.trim().toLowerCase(Locale.ROOT);
        int cap = Math.max(1, Math.min(maxChars == null ? MAX_OUTPUT_CHARS : maxChars, 64_000));
        try {
            return switch (resolvedMode) {
                case "checksum", "sha256" -> Map.of(
                        "path", resolved.toString(),
                        "mode", "checksum",
                        "sha256", sha256Hex(resolved));
                case "pdf" -> {
                    String pdfText = PdfFileManager.readFileContent(resolved.toString());
                    String masked = trim(redactSecrets(pdfText), cap);
                    yield Map.of("path", resolved.toString(), "mode", "pdf", "content", masked, "truncated", pdfText.length() > cap);
                }
                default -> {
                    String raw = Files.readString(resolved, StandardCharsets.UTF_8);
                    String masked = trim(redactSecrets(raw), cap);
                    yield Map.of("path", resolved.toString(), "mode", "text", "content", masked, "truncated", raw.length() > cap);
                }
            };
        } catch (IOException ex) {
            throw new IllegalStateException("Failed to read workspace file: " + ex.getMessage(), ex);
        }
    }

    /** Writes or appends UTF-8 content to a file inside the governed MCP workspace. */
    @Tool(name = "file_write", description = "writes or appends UTF-8 content to a file inside the governed MCP workspace")
    public Map<String, Object> fileWrite(
            String path,
            String content,
            @ToolParam(required = false, description = "true to append; false/omitted to overwrite") Boolean append) {
        Path dest = workspacePolicy.output(path, "file_write path");
        String body = content == null ? "" : content;
        try {
            if (dest.getParent() != null) {
                Files.createDirectories(dest.getParent());
            }
            if (Boolean.TRUE.equals(append)) {
                Files.writeString(dest, body, StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND);
            } else {
                Files.writeString(dest, body, StandardCharsets.UTF_8);
            }
            return Map.of("path", dest.toString(), "bytesWritten", body.getBytes(StandardCharsets.UTF_8).length,
                    "appended", Boolean.TRUE.equals(append));
        } catch (IOException ex) {
            throw new IllegalStateException("Failed to write workspace file: " + ex.getMessage(), ex);
        }
    }

    /** Asserts exists, not_exists, contains, matches_regex, or checksum_equals on a workspace file. */
    @Tool(name = "file_assert", description = "asserts exists, not_exists, contains, matches_regex, or checksum_equals on a governed workspace file")
    public Map<String, Object> fileAssert(
            String path,
            @ToolParam(required = false, description = "condition: exists (default), not_exists, contains, matches_regex, checksum_equals") String condition,
            @ToolParam(required = false, description = "expected substring, regex, or SHA-256 hex digest") String expected) {
        String cond = (condition == null || condition.isBlank()) ? "exists" : condition.trim().toLowerCase(Locale.ROOT);
        if ("not_exists".equals(cond)) {
            Path target = workspacePolicy.output(path, "file_assert path");
            boolean absent = !Files.exists(target);
            return Map.of("passed", absent, "condition", cond, "path", target.toString());
        }
        Path target = workspacePolicy.output(path, "file_assert path");
        boolean exists = Files.exists(target);
        if ("exists".equals(cond)) {
            return Map.of("passed", exists, "condition", cond, "path", target.toString());
        }
        if (!exists) {
            return Map.of("passed", false, "condition", cond, "path", target.toString(), "reason", "File does not exist");
        }
        return assertExistingFileContent(target, cond, condition, expected);
    }

    private static Map<String, Object> assertExistingFileContent(
            Path target, String cond, String rawCondition, String expected) {
        try {
            String exp = expected == null ? "" : expected;
            return switch (cond) {
                case "contains" -> {
                    String content = Files.readString(target, StandardCharsets.UTF_8);
                    yield Map.of("passed", content.contains(exp), "condition", cond, "path", target.toString());
                }
                case "matches_regex" -> {
                    String content = Files.readString(target, StandardCharsets.UTF_8);
                    yield Map.of("passed", Pattern.compile(exp, Pattern.DOTALL).matcher(content).find(),
                            "condition", cond, "path", target.toString());
                }
                case "checksum_equals" -> {
                    String actual = sha256Hex(target);
                    yield Map.of("passed", exp.equalsIgnoreCase(actual), "condition", cond,
                            "path", target.toString(), "actualChecksum", actual);
                }
                default -> throw new IllegalArgumentException("Unsupported file_assert condition: " + rawCondition);
            };
        } catch (IOException ex) {
            throw new IllegalStateException("file_assert failed: " + ex.getMessage(), ex);
        }
    }

    private static List<String> buildShellCommand(String target, String remoteTarget, String command) {
        boolean windows = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        return switch (target) {
            case "docker" -> {
                String safeContainer = sanitizeRemoteTarget(remoteTarget, "remoteTarget (container name)");
                yield List.of("docker", "exec", safeContainer, "sh", "-c", command);
            }
            case "ssh" -> {
                String safeHost = sanitizeRemoteTarget(remoteTarget, "remoteTarget (user@host)");
                yield List.of("ssh", "-o", "BatchMode=yes", "--", safeHost, command);
            }
            default -> windows
                    ? List.of("cmd", "/c", command)
                    : List.of("bash", "-lc", command);
        };
    }

    private static String sanitizeRemoteTarget(String remoteTarget, String label) {
        if (remoteTarget == null || remoteTarget.isBlank()) {
            throw new IllegalArgumentException(label + " is required.");
        }
        String trimmed = remoteTarget.trim();
        if (trimmed.startsWith("-") || !trimmed.matches("[A-Za-z0-9._:@-]+")) {
            throw new IllegalArgumentException("Invalid " + label + " (must not start with '-' or contain spaces/metacharacters).");
        }
        return trimmed;
    }

    static String redactSecrets(String text) {
        if (text == null || text.isEmpty()) {
            return "";
        }
        String redacted = BEARER_PATTERN.matcher(text).replaceAll("Authorization: Bearer ***");
        return SECRET_PATTERN.matcher(redacted).replaceAll("$1=***");
    }

    private static String sha256Hex(Path path) throws IOException {
        try {
            byte[] digest = MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(path));
            return HexFormat.of().formatHex(digest);
        } catch (java.security.NoSuchAlgorithmException ex) {
            throw new IllegalStateException("SHA-256 unavailable", ex);
        }
    }

    private static String trim(String text, int max) {
        if (text == null) {
            return "";
        }
        return text.length() <= max ? text : text.substring(0, max);
    }
}
