package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import io.qameta.allure.model.Status;
import org.apache.logging.log4j.Level;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Builds the agent-readable failure diagnostics bundle attached to failed tests.
 */
public final class FailureDiagnosticsReporter {
    private static final Pattern AUTHORIZATION_PATTERN = Pattern.compile(
            "(?i)(authorization|proxy-authorization)(\\s*[:=]\\s*)[^\\r\\n]+");
    private static final Pattern COOKIE_PATTERN = Pattern.compile(
            "(?i)(cookie|set-cookie)(\\s*[:=]\\s*)[^\\r\\n]+");
    private static final Pattern SECRET_ASSIGNMENT_PATTERN = Pattern.compile(
            "(?i)(password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)(\\s*[:=]\\s*)[^\\s,;&\"'<>]+");
    private static final Pattern SECRET_QUERY_PATTERN = Pattern.compile(
            "(?i)([?&](?:password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)=)[^&#\\s]+");
    // ponytail: bounded log list. Ceiling: the latest 200 lines only. Upgrade trigger: an agent
    // handoff needs older evidence that the bounded report demonstrably omits.
    private static final int MAX_LOG_LINES = 200;

    private FailureDiagnosticsReporter() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Attaches {@code shaft-diagnostics.zip} for failed or broken tests.
     *
     * @param info        current test metadata
     * @param logText     current test log
     * @param attachments generated artifact file paths already known to SHAFT
     */
    public static void attachOnFailure(ExecutionMetadata info, String logText, List<String> attachments) {
        try {
            if (!shouldAttachDiagnostics(info)) {
                return;
            }
            String diagnosticsJson = renderDiagnosticsJson(info, logText, attachments);
            persistDurableDiagnostics(info, diagnosticsJson);
            attach("zip", "shaft-diagnostics.zip",
                    renderDiagnosticsZip(diagnosticsJson),
                    "shaft-diagnostics");
        } catch (RuntimeException e) {
            ReportManagerHelper.logDiscrete("Could not attach SHAFT diagnostics bundle: " + e.getMessage(), Level.WARN);
        } finally {
            // This is the final native-trace consumer in both supported listener pipelines.
            RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
            if (playwright != null) {
                playwright.clearLastTracePath();
            }
        }
    }

    private static void persistDurableDiagnostics(ExecutionMetadata info, String diagnosticsJson) {
        if (diagnosticsJson == null || diagnosticsJson.isBlank()) {
            return;
        }
        Path dir = Path.of("").toAbsolutePath().normalize()
                .resolve(".shaft").resolve("state").resolve("doctor").resolve("diagnostics");
        writeDurableDiagnosticsFile(dir, dir.resolve(resolveDiagnosticsSafeId(info) + "-diagnostics.json"), diagnosticsJson);
    }

    private static String resolveDiagnosticsSafeId(ExecutionMetadata info) {
        if (info == null) {
            return "latest";
        }
        String stable = value(info.stableId());
        String raw = stable.isBlank() ? (value(info.className()) + "." + value(info.methodName())) : stable;
        String safe = raw.replaceAll("[^A-Za-z0-9._-]", "_");
        return (safe.isBlank() || ".".equals(safe)) ? "latest" : safe;
    }

    private static void writeDurableDiagnosticsFile(Path dir, Path dest, String diagnosticsJson) {
        Path temporary = null;
        try {
            Files.createDirectories(dir);
            temporary = Files.createTempFile(dir, ".shaft-diag-", ".tmp");
            writeAndForceChannel(temporary, diagnosticsJson.getBytes(StandardCharsets.UTF_8));
            moveDiagnosticsAtomically(temporary, dest);
            temporary = null;
        } catch (IOException ignored) {
            // Best-effort durable diagnostics persistence.
        } finally {
            cleanupTempQuietly(temporary);
        }
    }

    private static void writeAndForceChannel(Path temporary, byte[] bytes) throws IOException {
        try (FileChannel channel = FileChannel.open(
                temporary, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)) {
            ByteBuffer buffer = ByteBuffer.wrap(bytes);
            while (buffer.hasRemaining()) {
                channel.write(buffer);
            }
            channel.force(true);
        }
    }

    private static void moveDiagnosticsAtomically(Path source, Path dest) throws IOException {
        try {
            Files.move(source, dest, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException ignored) {
            Files.move(source, dest, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private static void cleanupTempQuietly(Path temporary) {
        if (temporary != null) {
            try {
                Files.deleteIfExists(temporary);
            } catch (IOException ignored) {
                // Best-effort temp cleanup.
            }
        }
    }

    static String renderDiagnosticsJson(ExecutionMetadata info, String logText, List<String> attachments) {
        Redactor redactor = new Redactor();
        Throwable throwable = info == null ? null : info.throwable();
        SourceContext source = FailureTraceReporter.containsSensitiveThrowable(throwable)
                ? new SourceContext("", "", "", "", "") : sourceContext(throwable);
        List<String> logLines = logLines(logText, redactor);
        List<ArtifactReference> artifactReferences = artifactReferences(attachments, redactor, info);

        String className = value(info == null ? null : info.className());
        String methodName = value(info == null ? null : info.methodName());
        String failureType = throwable == null ? "" : throwable.getClass().getName();
        String failureMessage = FailureTraceReporter.redactThrowableText(throwable,
                throwable == null ? "" : throwable.getMessage());
        List<Channel> channels = channels(artifactReferences, FailureTraceReporter.shouldAttachTrace(info));
        List<Omitted> omitted = omitted(channels, omittedLogLines(logText, logLines.size()));
        String fingerprint = sha256(failureType + '|' + source.clusterKey() + '|' + messageShape(failureMessage));
        String bundleId = sha256(className + '|' + methodName + '|' + failureType + '|' + source.clusterKey()
                + '|' + failureMessage + '|' + fingerprint + '|' + channels.stream()
                .map(channel -> channel.id() + ':' + channel.status())
                .reduce((left, right) -> left + ',' + right).orElse(""));
        String captureSessionId = captureSessionId(attachments, redactor);

        StringBuilder json = new StringBuilder();
        json.append("{\n");
        numberField(json, 1, "schemaVersion", 2, true);
        stringField(json, 1, "generatedAt", Instant.now().toString(), true, redactor);
        objectStart(json, 1, "correlation");
        stringField(json, 2, "runId", value(info == null ? null : info.stableId()), true, redactor);
        stringField(json, 2, "bundleId", bundleId, true, null);
        stringField(json, 2, "captureSessionId", captureSessionId, false, null);
        objectEnd(json, 1, true);
        objectStart(json, 1, "provenance");
        stringField(json, 2, "adapter", "shaft-engine-failure-diagnostics", true, null);
        stringField(json, 2, "sourceReference", "allure-attachment/shaft-diagnostics.zip", false, null);
        objectEnd(json, 1, true);
        objectStart(json, 1, "test");
        stringField(json, 2, "className", className, true, redactor);
        stringField(json, 2, "methodName", methodName, true, redactor);
        stringField(json, 2, "displayName", value(info == null ? null : info.displayName()), true, redactor);
        stringField(json, 2, "description", value(info == null ? null : info.description()), true, redactor);
        numberField(json, 2, "retryAttempt", info != null && info.retried() ? 1 : 0, true);
        booleanField(json, 2, "retried", info != null && info.retried(), true);
        stringField(json, 2, "thread", Thread.currentThread().getName(), false, redactor);
        objectEnd(json, 1, true);
        objectStart(json, 1, "failure");
        stringField(json, 2, "status", status(), true, redactor);
        stringField(json, 2, "type", failureType, true, redactor);
        stringField(json, 2, "message", failureMessage, true, redactor);
        stringField(json, 2, "stacktrace", FailureTraceReporter.redactThrowableText(throwable,
                ReportManagerHelper.formatStackTraceToLogEntry(throwable)), true, redactor);
        stringField(json, 2, "topProjectFrame", source.frame(), true, redactor);
        stringArray(json, 2, "causes", causes(throwable), false, redactor);
        objectEnd(json, 1, true);
        objectStart(json, 1, "codeContext");
        stringField(json, 2, "file", source.file(), true, redactor);
        stringField(json, 2, "line", source.line(), true, redactor);
        stringField(json, 2, "snippet", FailureTraceReporter.redactSourceText(source.snippet()), false, redactor);
        objectEnd(json, 1, true);
        objectStart(json, 1, "configuration");
        booleanField(json, 2, "diagnosticsBundleEnabled", Properties.reporting.diagnosticsBundleEnabled(), true);
        numberField(json, 2, "diagnosticsMaxArtifactMb", Properties.reporting.diagnosticsMaxArtifactMb(), true);
        booleanField(json, 2, "traceEnabled", Properties.reporting.traceEnabled(), true);
        stringField(json, 2, "traceMode", Properties.reporting.traceMode(), false, redactor);
        objectEnd(json, 1, true);
        objectStart(json, 1, "environment");
        stringField(json, 2, "javaRuntime", Runtime.version().toString(), true, redactor);
        numberField(json, 2, "availableProcessors", Runtime.getRuntime().availableProcessors(), false);
        objectEnd(json, 1, true);
        objectStart(json, 1, "limits");
        numberField(json, 2, "maxArtifactMb", Properties.reporting.diagnosticsMaxArtifactMb(), true);
        numberField(json, 2, "logLinesIncluded", logLines.size(), true);
        numberField(json, 2, "logLinesOmitted", omittedLogLines(logText, logLines.size()), false);
        objectEnd(json, 1, true);
        stringArray(json, 1, "logs", logLines, true, redactor);
        artifacts(json, 1, artifactReferences, true);
        writeChannels(json, 1, channels, true);
        writeOmitted(json, 1, omitted, true);
        objectStart(json, 1, "cluster");
        stringField(json, 2, "fingerprint", fingerprint, false, null);
        objectEnd(json, 1, true);
        stringArray(json, 1, "nextCommands", List.of(
                "shaft-doctor analyze --input allure-results --allowed-root . --output-dir target/shaft-doctor",
                "doctor_analyze_failed_allure(allureResultPaths=[\"allure-results\"])"), true, redactor);
        objectStart(json, 1, "redaction");
        stringArray(json, 2, "rulesApplied", redactor.rulesApplied(), false, null);
        objectEnd(json, 1, false);
        json.append("}\n");
        return json.toString();
    }

    static byte[] renderDiagnosticsZip(String diagnosticsJson) {
        int maxBytes = Math.max(1, Properties.reporting.diagnosticsMaxArtifactMb()) * 1024 * 1024;
        try (ByteArrayOutputStream output = new ByteArrayOutputStream();
             ZipOutputStream zip = new ZipOutputStream(output)) {
            addZipEntry(zip, "diagnostics.json", diagnosticsJson.getBytes(StandardCharsets.UTF_8), maxBytes);
            zip.finish();
            return output.toByteArray();
        } catch (IOException e) {
            throw new IllegalStateException("Could not create SHAFT diagnostics zip.", e);
        }
    }

    static boolean shouldAttachDiagnostics(ExecutionMetadata info) {
        if (Properties.reporting == null
                || !Properties.reporting.diagnosticsBundleEnabled()
                || info == null
                || info.throwable() == null) {
            return false;
        }
        Status status = ReportContext.getStatus();
        return status == null || Status.FAILED.equals(status) || Status.BROKEN.equals(status);
    }

    private static void addZipEntry(ZipOutputStream zip, String name, byte[] bytes, int maxBytes) throws IOException {
        zip.putNextEntry(new ZipEntry(name));
        if (bytes.length <= maxBytes) {
            zip.write(bytes);
        } else {
            zip.write(("Omitted because artifact exceeded shaft.diagnostics.maxArtifactMb="
                    + Properties.reporting.diagnosticsMaxArtifactMb()).getBytes(StandardCharsets.UTF_8));
        }
        zip.closeEntry();
    }

    private static void attach(String type, String name, byte[] bytes, String description) {
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try {
            output.write(bytes);
        } catch (IOException e) {
            throw new IllegalStateException("Could not buffer diagnostics attachment.", e);
        }
        AttachmentReporter.attachBasedOnFileType(type, name, output, description);
    }

    private static List<String> causes(Throwable throwable) {
        List<String> causes = new ArrayList<>();
        for (Throwable current = throwable == null ? null : throwable.getCause();
             current != null;
             current = current.getCause()) {
            causes.add(current.getClass().getName() + ": "
                    + FailureTraceReporter.redactThrowableText(current, value(current.getMessage())));
        }
        return causes;
    }

    private static List<String> logLines(String logText, Redactor redactor) {
        if (logText == null || logText.isBlank()) {
            return List.of();
        }
        List<String> lines = new ArrayList<>();
        for (String line : logText.split("\\R")) {
            if (!line.isBlank()) {
                lines.add(redactor.redact(line));
                if (lines.size() == MAX_LOG_LINES) {
                    break;
                }
            }
        }
        return List.copyOf(lines);
    }

    private static int omittedLogLines(String logText, int included) {
        if (logText == null || logText.isBlank()) {
            return 0;
        }
        long total = logText.lines().filter(line -> !line.isBlank()).count();
        return Math.toIntExact(Math.max(0, total - included));
    }

    private static List<ArtifactReference> artifactReferences(
            List<String> attachments,
            Redactor redactor,
            ExecutionMetadata info) {
        List<ArtifactReference> references = new ArrayList<>();
        if (attachments != null) {
            for (String attachment : attachments) {
                if (attachment != null && !attachment.isBlank()) {
                    references.add(new ArtifactReference("artifact-" + (references.size() + 1),
                            mediaType(attachment), redactor.redact(attachment)));
                }
            }
        }
        if (FailureTraceReporter.shouldAttachTrace(info)) {
            references.add(new ArtifactReference("trace-zip", "application/zip", "shaft-trace.zip"));
        }
        RuntimeGuiBridge.PlaywrightAccess playwright = RuntimeGuiBridge.playwright();
        Path playwrightTrace = FailureTraceReporter.shouldOmitSensitiveBrowserEvidence() || playwright == null
                ? null : playwright.lastTracePath();
        if (playwrightTrace != null) {
            references.add(new ArtifactReference("playwright-trace", "application/zip",
                    redactor.redact(playwrightTrace.toString())));
        }
        return List.copyOf(references);
    }

    private static String mediaType(String path) {
        String lower = path.toLowerCase();
        if (lower.endsWith(".png")) {
            return "image/png";
        }
        if (lower.endsWith(".gif")) {
            return "image/gif";
        }
        if (lower.endsWith(".mp4")) {
            return "video/mp4";
        }
        if (lower.endsWith(".zip")) {
            return "application/zip";
        }
        if (lower.endsWith(".json")) {
            return "application/json";
        }
        if (lower.endsWith(".html") || lower.endsWith(".htm")) {
            return "text/html";
        }
        return "text/plain";
    }

    private static SourceContext sourceContext(Throwable throwable) {
        StackTraceElement frame = relevantFrame(throwable);
        if (frame == null) {
            return new SourceContext("", "", "", "", "");
        }
        Path sourceFile = findSourceFile(frame);
        String clusterKey = frame.getClassName() + "#" + frame.getMethodName();
        if (sourceFile == null) {
            return new SourceContext(frame.toString(), "", String.valueOf(frame.getLineNumber()), frame.toString(),
                    clusterKey);
        }
        return new SourceContext(frame.toString(), relative(sourceFile), String.valueOf(frame.getLineNumber()),
                snippet(sourceFile, frame.getLineNumber()), clusterKey);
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
        return throwable == null || throwable.getStackTrace().length == 0 ? null : throwable.getStackTrace()[0];
    }

    @javax.annotation.Nullable
    private static Path findSourceFile(StackTraceElement frame) {
        return SourceCodeContext.findSourceFile(frame);
    }

    private static String snippet(Path sourceFile, int lineNumber) {
        return SourceCodeContext.snippet(sourceFile, lineNumber);
    }

    private static String status() {
        Status status = ReportContext.getStatus();
        if (Status.BROKEN.equals(status)) {
            return "broken";
        }
        return "failed";
    }

    private static void objectStart(StringBuilder json, int indent, String key) {
        indent(json, indent).append("\"").append(key).append("\": {\n");
    }

    private static void objectEnd(StringBuilder json, int indent, boolean comma) {
        indent(json, indent).append("}").append(comma ? "," : "").append("\n");
    }

    private static void stringField(
            StringBuilder json,
            int indent,
            String key,
            String value,
            boolean comma,
            Redactor redactor) {
        String safe = redactor == null ? value(value) : redactor.redact(value);
        indent(json, indent).append("\"").append(key).append("\": \"")
                .append(escapeJson(safe))
                .append("\"")
                .append(comma ? "," : "")
                .append("\n");
    }

    private static void numberField(StringBuilder json, int indent, String key, int value, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": ")
                .append(value)
                .append(comma ? "," : "")
                .append("\n");
    }

    private static void booleanField(StringBuilder json, int indent, String key, boolean value, boolean comma) {
        indent(json, indent).append("\"").append(key).append("\": ")
                .append(value)
                .append(comma ? "," : "")
                .append("\n");
    }

    private static void stringArray(
            StringBuilder json,
            int indent,
            String key,
            List<String> values,
            boolean comma,
            Redactor redactor) {
        indent(json, indent).append("\"").append(key).append("\": [");
        for (int i = 0; i < values.size(); i++) {
            if (i > 0) {
                json.append(", ");
            }
            String safe = redactor == null ? value(values.get(i)) : redactor.redact(values.get(i));
            json.append("\"").append(escapeJson(safe)).append("\"");
        }
        json.append("]").append(comma ? "," : "").append("\n");
    }

    private static List<Channel> channels(List<ArtifactReference> references, boolean traceAttached) {
        boolean screenshot = hasArtifact(references, ".png", ".gif", ".jpg", ".jpeg", ".webp");
        boolean network = hasArtifact(references, ".har", "network");
        boolean console = hasArtifact(references, "console");
        return List.of(
                new Channel("framework", "present", ""),
                channel("browser", traceAttached, traceAttached ? "" : "partial-capture"),
                channel("network", network, network ? "" : "partial-capture"),
                channel("console", console, console ? "" : "partial-capture"),
                channel("screenshot", screenshot, screenshot ? "" : "partial-capture"),
                channel("agent-action", traceAttached, traceAttached ? "" : "partial-capture"));
    }

    private static Channel channel(String id, boolean present, String omittedReason) {
        return present ? new Channel(id, "present", "") : new Channel(id, "omitted", omittedReason);
    }

    private static boolean hasArtifact(List<ArtifactReference> references, String... needles) {
        for (ArtifactReference reference : references) {
            String path = reference.path().toLowerCase(Locale.ROOT);
            for (String needle : needles) {
                if (path.contains(needle)) {
                    return true;
                }
            }
        }
        return false;
    }

    private static List<Omitted> omitted(List<Channel> channels, int omittedLogLines) {
        List<Omitted> omitted = new ArrayList<>();
        for (Channel channel : channels) {
            if ("omitted".equals(channel.status())) {
                omitted.add(new Omitted(channel.id(), channel.reason()));
            }
        }
        if (omittedLogLines > 0) {
            omitted.add(new Omitted("logs", "budget"));
        }
        return List.copyOf(omitted);
    }

    private static String captureSessionId(List<String> attachments, Redactor redactor) {
        if (attachments == null) {
            return "";
        }
        for (String attachment : attachments) {
            if (attachment != null && attachment.toLowerCase(Locale.ROOT).contains("capture")
                    && attachment.toLowerCase(Locale.ROOT).endsWith(".json")) {
                return redactor.redact(Path.of(attachment).getFileName().toString());
            }
        }
        return "";
    }

    private static String messageShape(String message) {
        return value(message).toLowerCase(Locale.ROOT)
                .replaceAll("0x[0-9a-f]+", "<hex>")
                .replaceAll("\\b\\d+\\b", "<n>")
                .replaceAll("\\s+", " ")
                .trim();
    }

    private static String sha256(String value) {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256")
                    .digest(value.getBytes(StandardCharsets.UTF_8)));
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 is unavailable.", exception);
        }
    }

    private static void writeChannels(
            StringBuilder json,
            int indent,
            List<Channel> channels,
            boolean comma) {
        indent(json, indent).append("\"channels\": [");
        for (int i = 0; i < channels.size(); i++) {
            Channel channel = channels.get(i);
            if (i > 0) {
                json.append(", ");
            }
            json.append("{\"id\": \"").append(escapeJson(channel.id())).append("\", ")
                    .append("\"status\": \"").append(escapeJson(channel.status())).append("\", ")
                    .append("\"reason\": \"").append(escapeJson(channel.reason())).append("\"}");
        }
        json.append("]").append(comma ? "," : "").append("\n");
    }

    private static void writeOmitted(
            StringBuilder json,
            int indent,
            List<Omitted> omitted,
            boolean comma) {
        indent(json, indent).append("\"omitted\": [");
        for (int i = 0; i < omitted.size(); i++) {
            Omitted item = omitted.get(i);
            if (i > 0) {
                json.append(", ");
            }
            json.append("{\"id\": \"").append(escapeJson(item.id())).append("\", ")
                    .append("\"reason\": \"").append(escapeJson(item.reason())).append("\"}");
        }
        json.append("]").append(comma ? "," : "").append("\n");
    }

    private static void artifacts(
            StringBuilder json,
            int indent,
            List<ArtifactReference> references,
            boolean comma) {
        indent(json, indent).append("\"artifacts\": [");
        for (int i = 0; i < references.size(); i++) {
            ArtifactReference reference = references.get(i);
            if (i > 0) {
                json.append(", ");
            }
            json.append("{\"id\": \"").append(escapeJson(reference.id())).append("\", ")
                    .append("\"type\": \"").append(escapeJson(reference.type())).append("\", ")
                    .append("\"path\": \"").append(escapeJson(reference.path())).append("\"}");
        }
        json.append("]").append(comma ? "," : "").append("\n");
    }

    private static StringBuilder indent(StringBuilder builder, int level) {
        return builder.append("  ".repeat(level));
    }

    private static String escapeJson(String value) {
        return JsonEscapes.escape(value);
    }

    private static String relative(Path path) {
        Path absolute = path.toAbsolutePath().normalize();
        Path current = Path.of("").toAbsolutePath().normalize();
        if (absolute.startsWith(current)) {
            return current.relativize(absolute).toString().replace('\\', '/');
        }
        return path.getFileName().toString();
    }

    private static String value(String value) {
        return value == null ? "" : value;
    }

    private record SourceContext(String frame, String file, String line, String snippet, String clusterKey) {
    }

    private record ArtifactReference(String id, String type, String path) {
    }

    private record Channel(String id, String status, String reason) {
    }

    private record Omitted(String id, String reason) {
    }

    static final class Redactor {
        private final Set<String> rulesApplied = new LinkedHashSet<>();

        String redact(String value) {
            String redacted = value(value);
            redacted = replace(redacted, AUTHORIZATION_PATTERN, "$1$2********", "authorization-header");
            redacted = replace(redacted, COOKIE_PATTERN, "$1$2********", "cookie-header");
            redacted = replace(redacted, SECRET_ASSIGNMENT_PATTERN, "$1$2********", "secret-assignment");
            return replace(redacted, SECRET_QUERY_PATTERN, "$1********", "secret-url-query");
        }

        private String replace(String input, Pattern pattern, String replacement, String rule) {
            String output = pattern.matcher(input).replaceAll(replacement);
            if (!output.equals(input)) {
                rulesApplied.add(rule);
            }
            return output;
        }

        List<String> rulesApplied() {
            return rulesApplied.stream().sorted().toList();
        }
    }
}
