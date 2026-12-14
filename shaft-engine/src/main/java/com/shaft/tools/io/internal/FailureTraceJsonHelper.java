package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.io.trace.TraceArtifactReference;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ObjectNode;

import javax.annotation.Nullable;
import org.openqa.selenium.WebDriver;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Package-private durable trace-mirroring, omission reconciliation, source-context, and JSON builder
 * utilities extracted from {@link FailureTraceReporter}.
 */
final class FailureTraceJsonHelper {
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final int MAX_SOURCE_FILE_CHARACTERS = 100_000;

    record SourceContext(String frame, String file, String line, String snippet, String fileContent) {
    }

    record Snapshot(String provider, String fidelity, String status, String reason, String type, String content,
                    int byteCount, boolean truncated) {
    }

    private FailureTraceJsonHelper() {
    }

    static String reconcileArtifactOmissions(String json, List<TraceArtifactReference> artifacts) {
        JsonNode root = JSON.readTree(json);
        JsonNode sessionArtifacts = root.path("session").path("artifacts");
        if (!sessionArtifacts.isArray()) {
            throw new IllegalStateException("Trace session artifacts must be an array.");
        }
        Map<String, TraceArtifactReference> byId = new LinkedHashMap<>();
        artifacts.forEach(reference -> byId.put(reference.id(), reference));
        sessionArtifacts.forEach(node -> {
            TraceArtifactReference reference = byId.get(node.path("id").asText());
            if (reference != null && node instanceof ObjectNode object) {
                object.put("omitted", reference.omitted());
                object.set("metadata", JSON.valueToTree(reference.metadata()));
            }
        });
        if (root instanceof ObjectNode objectRoot) {
            refreshInlineDomStatus(objectRoot, artifacts);
        }
        return JSON.writeValueAsString(root);
    }

    private static void refreshInlineDomStatus(ObjectNode root, List<TraceArtifactReference> artifacts) {
        Map<String, Boolean> availableByAction = new LinkedHashMap<>();
        artifacts.stream().filter(reference -> "dom-snapshot".equals(reference.kind())).forEach(reference -> {
            String actionId = reference.metadata().getOrDefault("actionId", "");
            if (!actionId.isEmpty()) {
                availableByAction.merge(actionId, !reference.omitted(), Boolean::logicalOr);
            }
        });
        JsonNode actions = root.path("evidence").path("actions");
        if (!actions.isArray()) {
            return;
        }
        actions.forEach(action -> {
            if (!(action instanceof ObjectNode object) || !object.has("domSnapshotInlineStatus")) {
                return;
            }
            boolean available = availableByAction.getOrDefault(object.path("id").asText(), false);
            object.put("domSnapshotInlineStatus", available ? "resource-only" : "omitted-budget");
            if (!available) {
                object.put("domSnapshotInlineReason",
                        "Inline and resource DOM snapshots exceeded the bounded trace archive budget.");
            }
        });
    }

    static SourceContext sourceContext(ExecutionMetadata info) {
        if (info == null || info.throwable() == null || !Properties.reporting.traceIncludeCodeContext()) {
            return new SourceContext("", "", "", "", "");
        }
        if (FailureTraceRedactor.containsSensitiveThrowable(info.throwable())) {
            return new SourceContext("", "", "", "", "");
        }
        StackTraceElement frame = relevantFrame(info.throwable());
        if (frame == null) {
            return new SourceContext("", "", "", "", "");
        }
        Path sourceFile = findSourceFile(frame);
        if (sourceFile == null) {
            return new SourceContext(frame.toString(), "", String.valueOf(frame.getLineNumber()), frame.toString(), "");
        }
        return new SourceContext(frame.toString(), relative(sourceFile), String.valueOf(frame.getLineNumber()),
                snippet(sourceFile, frame.getLineNumber()), fileContent(sourceFile));
    }

    private static String fileContent(Path sourceFile) {
        try {
            String content = Files.readString(sourceFile, StandardCharsets.UTF_8);
            return FailureTraceRedactor.redactSourceText(content.length() > MAX_SOURCE_FILE_CHARACTERS
                    ? content.substring(0, MAX_SOURCE_FILE_CHARACTERS)
                    : content);
        } catch (IOException | RuntimeException e) {
            return "";
        }
    }

    private static StackTraceElement relevantFrame(Throwable throwable) {
        for (Throwable current = throwable; current != null; current = current.getCause()) {
            for (StackTraceElement frame : current.getStackTrace()) {
                String className = frame.getClassName();
                if (!className.startsWith("com.shaft.")
                        && !className.startsWith("org.testng.")
                        && !className.startsWith("org.junit.")
                        && !className.startsWith("io.qameta.")
                        && !className.startsWith("java.")
                        && !className.startsWith("jdk.")) {
                    return frame;
                }
            }
        }
        return throwable.getStackTrace().length == 0 ? null : throwable.getStackTrace()[0];
    }

    @Nullable
    private static Path findSourceFile(StackTraceElement frame) {
        return SourceCodeContext.findSourceFile(frame);
    }

    private static String snippet(Path sourceFile, int lineNumber) {
        return FailureTraceRedactor.redactSourceText(SourceCodeContext.snippet(sourceFile, lineNumber));
    }

    static List<String> timeline(Throwable throwable, String logText) {
        if (logText == null || logText.isBlank()) {
            return List.of();
        }
        List<String> timeline = new ArrayList<>();
        for (String line : logText.split("\\R")) {
            if (!line.isBlank()) {
                timeline.add(FailureTraceRedactor.redactThrowableText(throwable, line));
            }
        }
        return timeline;
    }

    static List<String> attachmentEntries(List<String> attachments) {
        List<String> entries = new ArrayList<>();
        if (attachments != null) {
            attachments.stream()
                    .filter(attachment -> attachment != null && !attachment.isBlank())
                    .map(FailureTraceRedactor::redact)
                    .forEach(entries::add);
        }
        return entries;
    }

    static String relative(Path path) {
        Path absolute = path.toAbsolutePath().normalize();
        Path current = Path.of("").toAbsolutePath().normalize();
        if (absolute.startsWith(current)) {
            return current.relativize(absolute).toString().replace('\\', '/');
        }
        Path fileName = path.getFileName();
        return fileName != null ? fileName.toString() : absolute.toString();
    }

    static void mirrorTraceDirectoryToDurable(String testId, Path directory) {
        if (directory == null || !Files.isDirectory(directory)) {
            return;
        }
        Path current = directory.toAbsolutePath().normalize();
        Path workspace = findTargetEnclosingWorkspace(current);
        if (workspace == null) {
            return;
        }
        Path durableDir = workspace.resolve(".shaft").resolve("state").resolve("traces").resolve(testId);
        if (!durableDir.equals(current)) {
            copyTraceDirectoryTree(current, durableDir);
        }
    }

    private static Path findTargetEnclosingWorkspace(Path current) {
        for (Path cursor = current; cursor != null; cursor = cursor.getParent()) {
            Path name = cursor.getFileName();
            if (name != null && "target".equals(name.toString())) {
                return cursor.getParent();
            }
        }
        return null;
    }

    private static void copyTraceDirectoryTree(Path sourceRoot, Path durableDir) {
        try (var stream = Files.walk(sourceRoot, 2)) {
            for (Path source : stream.toList()) {
                copySingleTraceNode(source, durableDir.resolve(sourceRoot.relativize(source)));
            }
        } catch (IOException ignored) {
            // Best-effort durable trace mirror outside target/.
        }
    }

    private static void copySingleTraceNode(Path source, Path dest) throws IOException {
        if (Files.isDirectory(source)) {
            Files.createDirectories(dest);
        } else if (Files.isRegularFile(source)) {
            Files.createDirectories(Objects.requireNonNull(dest.getParent()));
            Files.copy(source, dest, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    static void objectStart(StringBuilder json, int indent, String key) {
        indent(json, indent).append("\"").append(key).append("\": {\n");
    }

    static void objectEnd(StringBuilder json, int indent, boolean comma) {
        indent(json, indent).append("}").append(comma ? "," : "").append("\n");
    }

    static void rawObject(StringBuilder json, int indent, String key, String value, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": ")
                .append(value(value).isBlank() ? "{}" : value.strip())
                .append(comma ? "," : "")
                .append("\n");
    }

    static void rawArray(StringBuilder json, int indent, String key, String value, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": ")
                .append(value(value).isBlank() ? "[]" : value.strip())
                .append(comma ? "," : "")
                .append("\n");
    }

    static String locatorHealthJson() {
        if (!RuntimeGuiBridge.isLocatorHealthEnabled()) {
            return "{\"enabled\": false}";
        }
        return RuntimeGuiBridge.locatorHealthSummaryJson();
    }

    static void field(StringBuilder json, int indent, String key, String value, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": \"")
                .append(JsonEscapes.escape(FailureTraceRedactor.redact(value)))
                .append("\"")
                .append(comma ? "," : "")
                .append("\n");
    }

    static void array(StringBuilder json, int indent, String key, List<String> values, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": [");
        for (int i = 0; i < values.size(); i++) {
            if (i > 0) {
                json.append(", ");
            }
            json.append("\"").append(JsonEscapes.escape(values.get(i))).append("\"");
        }
        json.append("]").append(comma ? "," : "").append("\n");
    }

    static StringBuilder indent(StringBuilder builder, int level) {
        return builder.append("  ".repeat(level));
    }

    static String value(String value) {
        return value == null ? "" : value;
    }

    static Snapshot snapshot() {
        if (!Properties.reporting.traceIncludeFullPageSnapshots()
                && !Properties.reporting.traceIncludeNativePageSource()) {
            return new Snapshot("none", "disabled", "disabled", "", "disabled", "", 0, false);
        }
        try {
            RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
            if (playwright != null && playwright.hasActiveSession()
                    && Properties.reporting.traceIncludeFullPageSnapshots()) {
                String content = playwright.currentPageContent();
                if (content != null) {
                    return snapshot(SeleniumTraceCapture.fromContent("playwright", "structural", "playwright-html",
                            content, FailureTraceRedactor::redactSourceText));
                }
            }
        } catch (RuntimeException ignored) {
            // Snapshot collection is best-effort; trace generation must never hide the original failure.
        }
        WebDriver driver = RuntimeGuiBridge.activeDriver();
        if (driver == null) {
            return new Snapshot("none", "unavailable", "unavailable",
                    "No active browser or native driver was registered for this thread.", "unavailable", "", 0, false);
        }
        if (RuntimeGuiBridge.isMobileNativeExecution()) {
            try {
                return snapshot(SeleniumTraceCapture.fromContent("appium", "structural", "native-page-source",
                        driver.getPageSource(), FailureTraceRedactor::redactSourceText));
            } catch (RuntimeException ignored) {
                return new Snapshot("appium", "unavailable", "unavailable", "Snapshot capture failed.",
                        "unavailable", "", 0, false);
            }
        }
        SeleniumTraceCapture.Result result = SeleniumTraceCapture.capture(driver,
                FailureTraceRedactor::redactSourceText,
                Properties.reporting.traceIncludeFullPageSnapshots());
        return snapshot(result);
    }

    static String reportedBrowser() {
        RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
        if (playwright != null && playwright.hasActiveSession()) {
            try {
                String runtimeBrowser = playwright.runtimeBrowserName();
                if (runtimeBrowser != null && !runtimeBrowser.isBlank()) return runtimeBrowser;
            } catch (RuntimeException ignored) {
                // Attached or closing sessions may no longer expose their browser type; use configured fallback.
            }
            String playwrightBrowser = safeProperty(() -> Properties.playwright.browserName());
            if (!playwrightBrowser.isBlank()) return playwrightBrowser;
        }
        return safeProperty(() -> Properties.web.targetBrowserName());
    }

    private static Snapshot snapshot(SeleniumTraceCapture.Result result) {
        String content = result.content();
        return new Snapshot(result.provider(), result.fidelity(), result.status(), result.reason(), result.type(),
                content, content.getBytes(StandardCharsets.UTF_8).length, result.truncated());
    }

    static String escapeJson(String value) {
        return JsonEscapes.escape(value);
    }

    static String safeProperty(java.util.function.Supplier<String> supplier) {
        try {
            return value(supplier.get());
        } catch (RuntimeException e) {
            return "";
        }
    }
}
