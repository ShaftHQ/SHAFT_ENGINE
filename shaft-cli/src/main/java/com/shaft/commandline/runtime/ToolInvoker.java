package com.shaft.commandline.runtime;

import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.util.Json;
import tools.jackson.core.JacksonException;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Shared execution path behind {@code call} and every curated CLI surface: supports zero-boot
 * in-process stateless execution, named daemon HTTP sessions, auto-session startup, compact
 * envelopes, and deterministic exit codes (0 pass, 1 fail, 2 usage/guardrail, 3 env, 4 heal).
 */
public final class ToolInvoker {
    private static final int COMPACT_MAX_INLINE_CHARS = 1600;
    private static final String CACHED_INDEX_RESOURCE = "/tool-index-cache.json";
    private static final Map<String, Set<String>> TOOL_STRING_PARAMS = new HashMap<>();
    private static final Map<String, Set<String>> TOOL_DECLARED_PARAMS = loadDeclaredParams();

    private ToolInvoker() {
        throw new IllegalStateException("Utility class");
    }

    /** Invokes a SHAFT MCP tool in-process when stateless and supported, or over MCP client transport. */
    public static int invoke(McpConnector connector, String toolName, ToolOptions options,
                             List<String> keyValues, boolean requiresSession, PrintWriter out, PrintWriter err) {
        ObjectNode arguments = buildArguments(toolName, options, keyValues);
        if (shouldRunInProcess(connector, toolName, options, requiresSession)) {
            InProcessStatelessEngine.ExecutionResult res;
            try {
                res = InProcessStatelessEngine.execute(toolName, arguments);
            } catch (McpException | JacksonException ex) {
                res = InProcessStatelessEngine.ExecutionResult.usageError(
                        ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getMessage());
            }
            renderPayload(res.payload(), options, res.exitCode() == 0 ? out : err);
            return res.exitCode();
        }
        return invokeRemote(connector, toolName, options, requiresSession, arguments, out, err);
    }

    /** Builds tool invocation arguments, gating sessionId/stateless/headless on the tool's declared parameters. */
    public static ObjectNode buildArguments(String toolName, ToolOptions options, List<String> keyValues) {
        ObjectNode arguments = ArgumentParser.parse(options.argsJson, keyValues,
                TOOL_STRING_PARAMS.getOrDefault(toolName, Set.of()));
        if (options.sessionName != null && !options.sessionName.isBlank()
                && !arguments.has("sessionId") && acceptsParam(toolName, "sessionId")) {
            arguments.put("sessionId", options.sessionName.trim());
        }
        if (options.stateless && !arguments.has("stateless") && acceptsParam(toolName, "stateless")) {
            arguments.put("stateless", true);
        }
        if (acceptsParam(toolName, "headless")) {
            if (options.headed) {
                arguments.put("headless", false);
            } else if (options.headless != null && !arguments.has("headless")) {
                arguments.put("headless", options.headless);
            }
        }
        return arguments;
    }

    private static boolean acceptsParam(String toolName, String paramName) {
        Set<String> declared = TOOL_DECLARED_PARAMS.get(toolName);
        return declared != null && declared.contains(paramName);
    }

    private static Map<String, Set<String>> loadDeclaredParams() {
        try (InputStream stream = ToolInvoker.class.getResourceAsStream(CACHED_INDEX_RESOURCE)) {
            if (stream == null) {
                return Map.of();
            }
            JsonNode root = Json.MAPPER.readTree(stream);
            Map<String, Set<String>> byTool = new HashMap<>();
            for (JsonNode tool : root.path("tools")) {
                registerDeclaredToolParams(tool, byTool);
            }
            return Map.copyOf(byTool);
        } catch (IOException | RuntimeException exception) {
            return Map.of();
        }
    }

    private static void registerDeclaredToolParams(JsonNode tool, Map<String, Set<String>> byTool) {
        String name = tool.path("name").asText("");
        if (name.isBlank()) {
            return;
        }
        Set<String> params = new HashSet<>();
        Set<String> strings = new HashSet<>();
        for (JsonNode param : tool.path("params")) {
            String paramName = param.path("name").asText("");
            if (paramName.isBlank()) {
                continue;
            }
            params.add(paramName);
            if ("string".equalsIgnoreCase(param.path("type").asText(""))) {
                strings.add(paramName);
            }
        }
        byTool.put(name, Set.copyOf(params));
        TOOL_STRING_PARAMS.put(name, Set.copyOf(strings));
    }

    private static int invokeRemote(McpConnector connector, String toolName, ToolOptions options,
                                    boolean requiresSession, ObjectNode arguments, PrintWriter out, PrintWriter err) {
        try (McpClient client = openClient(connector, requiresSession, options)) {
            if (options.json && !options.compact && !options.refsOnly) {
                JsonNode raw = client.callToolRaw(toolName, arguments);
                out.println(Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(raw));
                out.flush();
                String rawTxt = raw.path("content").isArray() && !raw.path("content").isEmpty()
                        ? raw.path("content").get(0).path("text").asText("") : "";
                return (raw.path("isError").asBoolean(false) || isApiPayloadFail(toolName, rawTxt)) ? 1 : 0;
            }
            CallToolResult result = client.callTool(toolName, arguments);
            boolean failed = result.isError() || isApiPayloadFail(toolName, result.text());
            PrintWriter target = failed ? err : out;
            target.println(renderText(result.text(), options));
            target.flush();
            return failed ? 1 : 0;
        }
    }

    private static boolean shouldRunInProcess(
            McpConnector connector, String toolName, ToolOptions options, boolean requiresSession) {
        if (!InProcessStatelessEngine.supports(toolName)) {
            return false;
        }
        if (options.stateless) {
            return true;
        }
        if (options.stdioOk || requiresSession || (options.sessionName != null && !options.sessionName.isBlank())) {
            return false;
        }
        return connector instanceof ConnectionFactory cf && !cf.hasLiveSession(options.sessionName);
    }

    private static boolean isApiPayloadFail(String toolName, String text) {
        if (!"api_request".equals(toolName) || text == null || !text.stripLeading().startsWith("{")) {
            return false;
        }
        try {
            JsonNode p = Json.MAPPER.readTree(text);
            return "FAIL".equalsIgnoreCase(p.path("status").asText(""))
                    || !p.path("assertionError").asText("").isBlank()
                    || (p.has("assertionErrors") && !p.path("assertionErrors").isEmpty());
        } catch (RuntimeException ignored) {
            return false;
        }
    }

    private static McpClient openClient(McpConnector connector, boolean requiresSession, ToolOptions options) {
        if (connector instanceof ConnectionFactory cf) {
            Boolean headless = options.headed ? Boolean.FALSE : options.headless;
            return cf.connect(requiresSession, options.stdioOk, options.sessionName, options.autoSession, null, headless);
        }
        return connector.connect(requiresSession, options.stdioOk);
    }

    private static void renderPayload(ObjectNode payload, ToolOptions options, PrintWriter writer) {
        String rendered = options.compact
                ? compactEnvelope(payload)
                : Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(payload);
        writer.println(rendered);
        writer.flush();
    }

    private static String renderText(String text, ToolOptions options) {
        String raw = text == null ? "" : text;
        if (options.refsOnly) {
            return extractRefLines(raw);
        }
        if (options.compact && raw.length() > COMPACT_MAX_INLINE_CHARS) {
            Path saved = persistLargePayload(raw);
            return raw.substring(0, COMPACT_MAX_INLINE_CHARS)
                    + "\n... [truncated " + raw.length() + " chars; full output saved to " + saved + "]";
        }
        return raw;
    }

    private static String compactEnvelope(ObjectNode payload) {
        String pretty = Json.MAPPER.writeValueAsString(payload);
        if (pretty.length() <= COMPACT_MAX_INLINE_CHARS) {
            return pretty;
        }
        Path saved = persistLargePayload(pretty);
        return pretty.substring(0, COMPACT_MAX_INLINE_CHARS) + " ... [full=" + saved + "]";
    }

    private static String extractRefLines(String raw) {
        List<String> lines = raw.lines()
                .map(String::trim)
                .filter(trimmed -> trimmed.contains("@e"))
                .toList();
        return lines.isEmpty() ? raw : String.join("\n", lines);
    }

    private static final java.util.regex.Pattern PAYLOAD_SECRET_PATTERN = java.util.regex.Pattern.compile(
            "(?i)(password|passwd|token|secret|api[-_]?key|access[-_]?token|authorization)\\s*[=:]\\s*\\S+");

    private static Path persistLargePayload(String raw) {
        try {
            Path dir = Path.of(System.getProperty("user.home"), ".shaft", "tmp");
            Files.createDirectories(dir);
            try {
                java.nio.file.attribute.PosixFilePermissions.fromString("rwx------");
                Files.setPosixFilePermissions(dir, java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"));
            } catch (UnsupportedOperationException | IOException ignored) {
                // Non-POSIX filesystems (Windows) ignore POSIX perms.
            }
            Instant cutoff = Instant.now().minusSeconds(24L * 3600L);
            try (var stream = Files.list(dir)) {
                stream.filter(p -> {
                            Path fileName = p.getFileName();
                            return fileName != null && fileName.toString().startsWith("cli-payload-");
                        })
                        .filter(p -> {
                            try {
                                return Files.getLastModifiedTime(p).toInstant().isBefore(cutoff);
                            } catch (IOException e) {
                                return false;
                            }
                        })
                        .forEach(p -> {
                            try {
                                Files.deleteIfExists(p);
                            } catch (IOException ignored) {
                                // Best-effort cleanup.
                            }
                        });
            }
            Path out = Files.createTempFile(dir, "cli-payload-", ".txt");
            try {
                Files.setPosixFilePermissions(out, java.nio.file.attribute.PosixFilePermissions.fromString("rw-------"));
            } catch (UnsupportedOperationException | IOException ignored) {
                // Best-effort owner-only permissions.
            }
            String masked = PAYLOAD_SECRET_PATTERN.matcher(raw == null ? "" : raw).replaceAll("$1=***");
            Files.writeString(out, masked, StandardCharsets.UTF_8);
            return out;
        } catch (IOException ignored) {
            return Path.of("(temp-save-unavailable)");
        }
    }
}
