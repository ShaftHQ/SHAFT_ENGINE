package com.shaft.mcp;

import com.shaft.capture.generate.CaptureGenerator.CodegenBackend;
import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Confidence;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.model.DoctorAnalysisResult;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.EvidenceCategory;
import com.shaft.doctor.model.EvidenceItem;
import com.shaft.doctor.model.EvidenceProvenance;
import com.shaft.doctor.model.Finding;
import com.shaft.doctor.model.RedactionSummary;
import com.shaft.doctor.model.Remediation;
import com.shaft.pilot.ai.ApprovalPolicy;
import org.jspecify.annotations.Nullable;
import org.springframework.stereotype.Component;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ObjectNode;

import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * Spring-injected helper executing deterministic SHAFT trace summarization and Doctor diagnosis
 * delegated from {@link TraceService}.
 */
@Component
class McpTraceAnalysisHelper {
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final int MAX_FINDINGS = 10;
    private static final Pattern AUTHORIZATION_PATTERN = Pattern.compile("(?i)(authorization\\s*[:=]\\s*)(bearer\\s+)?[^\\s,;]+");
    private static final Pattern COOKIE_PATTERN = Pattern.compile("(?i)(cookie|set-cookie)(\\s*[:=]\\s*)[^\\n\\r]+");
    private static final Pattern URL_CREDENTIAL_PATTERN = Pattern.compile("(?i)(://[^:/\\s]+:)[^@/\\s]+(@)");
    private static final Pattern SECRET_JSON_PATTERN = Pattern.compile(
            "(?i)(\"(?:password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)\"\\s*:\\s*\")[^\"]*(\")");
    private static final Pattern SECRET_ASSIGNMENT_PATTERN = Pattern.compile(
            "(?i)(password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)(\\s*[:=]\\s*)[^\\s,;&\"'<>]+");

    record TraceDocument(Path path, String content, JsonNode root) {
    }

    record ActionSummaryData(
            String id,
            String category,
            String name,
            String status,
            String locator,
            String url,
            String message,
            String exceptionType,
            String exceptionMessage,
            long durationMs) {
    }

    record TraceSummaryData(
            String schemaVersion,
            String tracePath,
            String status,
            String testClass,
            String testMethod,
            String displayName,
            ActionSummaryData failedAction,
            String exceptionType,
            String exceptionMessage,
            String sourceFile,
            String sourceLine,
            String sourceSnippet,
            JsonNode actionability,
            JsonNode locatorHealth,
            List<String> networkFindings,
            List<String> consoleFindings,
            List<String> recommendations,
            List<String> warnings) {
    }

    private record TraceEvidence(JsonNode test, JsonNode actions, JsonNode network, JsonNode console, JsonNode source,
                                 boolean publicV2) {
    }

    McpAnalysisReport doctorAnalyzeTrace(
            McpWorkspacePolicy workspacePolicy,
            McpDoctorRemediationService remediationService,
            TraceDocument trace,
            @Nullable String backend) {
        TraceSummaryData summary = summarize(workspacePolicy, trace);
        CauseCategory cause = cause(summary);
        List<String> evidenceIds = List.of("trace-failed-action", "trace-exception", "trace-source");
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                cause,
                List.of(),
                summary.failedAction().name().isBlank() ? Confidence.MEDIUM : Confidence.HIGH,
                diagnosisSummary(summary),
                "Trace analysis uses the failed structured action, exception, source context, and optional trace evidence.",
                List.of(new Finding(
                        "trace-failure",
                        Finding.Kind.OBSERVATION,
                        cause,
                        Finding.Severity.ERROR,
                        "SHAFT trace captured the failed action",
                        findingDetail(summary),
                        "mcp-trace-failure",
                        evidenceIds)),
                List.of(new Remediation(
                        "trace-next-step",
                        remediationTitle(cause),
                        remediationAction(summary, cause),
                        List.of("trace-failure"),
                        evidenceIds)),
                missingEvidence(summary));
        DoctorAnalysisResult result = new DoctorAnalysisResult(
                evidenceBundle(workspacePolicy, trace, summary, evidenceIds),
                diagnosis,
                relative(workspacePolicy, trace.path()),
                relative(workspacePolicy, trace.path()),
                "");
        return remediationService.build(
                result,
                null,
                List.of(),
                false,
                ApprovalPolicy.denyAll(),
                "driver",
                backend(backend));
    }

    TraceSummaryData summarize(McpWorkspacePolicy workspacePolicy, TraceDocument trace) {
        JsonNode root = trace.root();
        TraceEvidence evidence = traceEvidence(root);
        JsonNode test = evidence.test();
        JsonNode source = evidence.source();
        JsonNode exception = root.path("exception");
        JsonNode actionNode = failedAction(evidence.actions());
        ActionSummaryData action = action(actionNode, evidence.publicV2());
        String exceptionType = action.exceptionType().isBlank() ? text(exception.path("type")) : action.exceptionType();
        String exceptionMessage = action.exceptionMessage().isBlank()
                ? text(exception.path("message"))
                : action.exceptionMessage();
        ObjectNode actionability = JSON.createObjectNode();
        if (actionNode.path("actionability").isObject()) {
            actionability.setAll((ObjectNode) redactedJson(actionNode.path("actionability")));
        }
        ObjectNode locatorHealth = JSON.createObjectNode();
        if (root.path("locatorHealth").isObject()) {
            locatorHealth.setAll((ObjectNode) redactedJson(root.path("locatorHealth")));
        }
        return new TraceSummaryData(
                "1.0",
                relative(workspacePolicy, trace.path()),
                text(test.path("status")),
                text(test.path("className")),
                text(test.path("methodName")),
                text(test.path("displayName")),
                action,
                exceptionType,
                exceptionMessage,
                text(source.path("file")),
                text(source.path("line")),
                text(source.path("snippet")),
                actionability,
                locatorHealth,
                networkFindings(evidence.network()),
                consoleFindings(evidence.console()),
                recommendations(action, exceptionType, exceptionMessage),
                List.of());
    }

    private TraceEvidence traceEvidence(JsonNode root) {
        String schemaVersion = text(root.path("schemaVersion"));
        if (schemaVersion.startsWith("3.")) {
            JsonNode evidence = root.path("evidence");
            if (!evidence.path("actions").isArray()) {
                throw new IllegalArgumentException("Trace v3 evidence.actions must be an array.");
            }
            return new TraceEvidence(root.path("test"), evidence.path("actions"),
                    evidence.path("network"), evidence.path("console"), root.path("source"), false);
        }
        if (schemaVersion.startsWith("2.")) {
            if (!root.path("events").isArray()) {
                throw new IllegalArgumentException("Trace v2 events must be an array.");
            }
            ObjectNode test = JSON.createObjectNode();
            String testId = text(root.path("testId"));
            JsonNode primaryAction = failedAction(root.path("events"));
            test.put("className", "");
            test.put("methodName", "");
            test.put("displayName", testId);
            test.put("status", text(primaryAction.path("status")).toLowerCase(Locale.ROOT));
            return new TraceEvidence(test, root.path("events"), root.path("network"), root.path("console"),
                    source(primaryAction), true);
        }
        if (!schemaVersion.isBlank() && !schemaVersion.startsWith("1.")) {
            throw new IllegalArgumentException("Unsupported trace schema major version "
                    + schemaVersion.split("\\.", 2)[0] + ".");
        }
        return new TraceEvidence(root.path("test"), root.path("actions"), root.path("network"),
                root.path("console"), root.path("source"), false);
    }

    private ObjectNode source(JsonNode action) {
        String frame = text(action.path("source"));
        ObjectNode source = JSON.createObjectNode();
        source.put("frame", frame);
        java.util.regex.Matcher matcher = Pattern.compile("\\(([^():]+):(\\d+)\\)$").matcher(frame);
        boolean matched = matcher.find();
        source.put("file", matched ? matcher.group(1) : "");
        source.put("line", matched ? matcher.group(2) : "");
        source.put("snippet", "");
        return source;
    }

    private JsonNode failedAction(JsonNode actions) {
        if (!actions.isArray()) {
            return JSON.createObjectNode();
        }
        for (JsonNode action : actions) {
            if (!"passed".equalsIgnoreCase(textOr(action.path("status"), ""))) {
                return action;
            }
        }
        return actions.isEmpty() ? JSON.createObjectNode() : actions.get(0);
    }

    private ActionSummaryData action(JsonNode action, boolean publicV2) {
        JsonNode exception = action.path("exception");
        JsonNode metadata = action.path("metadata");
        return new ActionSummaryData(
                text(action.path("id")),
                text(action.path("category")),
                text(action.path("name")),
                text(action.path("status")).toLowerCase(Locale.ROOT),
                publicV2 ? text(action.path("target")) : text(action.path("locator")),
                publicV2 ? text(metadata.path("url")) : text(action.path("url")),
                text(action.path("message")),
                publicV2 ? text(metadata.path("exceptionType")) : text(exception.path("type")),
                publicV2 ? text(metadata.path("exceptionMessage")) : text(exception.path("message")),
                action.path("durationMs").asLong(0L));
    }

    private List<String> networkFindings(JsonNode network) {
        if (!network.isArray()) {
            return List.of();
        }
        List<String> findings = new ArrayList<>();
        for (JsonNode entry : network) {
            int status = entry.path("status").asInt(-1);
            String failureReason = text(entry.path("failureReason"));
            if (status >= 400 || status <= 0 || !failureReason.isBlank()) {
                String method = text(entry.path("method"));
                String url = text(entry.path("url"));
                String suffix = failureReason.isBlank() ? "" : " " + failureReason;
                findings.add((method + " " + status + " " + url + suffix).trim());
            }
            if (findings.size() >= MAX_FINDINGS) {
                break;
            }
        }
        return List.copyOf(findings);
    }

    private List<String> consoleFindings(JsonNode console) {
        if (!console.isArray()) {
            return List.of();
        }
        List<String> findings = new ArrayList<>();
        for (JsonNode entry : console) {
            String level = text(entry.path("level"));
            String message = text(entry.path("message"));
            if (!level.isBlank() || !message.isBlank()) {
                findings.add((level + " " + message).trim());
            }
            if (findings.size() >= MAX_FINDINGS) {
                break;
            }
        }
        return List.copyOf(findings);
    }

    private List<String> recommendations(
            ActionSummaryData action, String exceptionType, String exceptionMessage) {
        LinkedHashSet<String> recommendations = new LinkedHashSet<>();
        recommendations.add("Use trace_read on the returned tracePath for full bounded evidence.");
        recommendations.add("Use doctor_analyze_trace for deterministic remediation guidance.");
        if (!action.locator().isBlank()) {
            recommendations.add("Inspect the current DOM before changing locator: browser_get_page_dom (dispatches to the active engine).");
        }
        String combined = (exceptionType + " " + exceptionMessage).toLowerCase(Locale.ROOT);
        if (combined.contains("timeout") || combined.contains("clickable") || combined.contains("interactable")) {
            recommendations.add("Check page readiness and add an evidence-backed SHAFT wait or assertion before the action.");
        }
        return List.copyOf(recommendations);
    }

    private CauseCategory cause(TraceSummaryData summary) {
        String combined = (summary.failedAction().locator() + " " + summary.exceptionType() + " "
                + summary.exceptionMessage() + " " + summary.failedAction().message()).toLowerCase(Locale.ROOT);
        if (combined.contains("nosuchelement") || combined.contains("no such element")
                || combined.contains("staleelement") || combined.contains("locator")
                || combined.contains("by.cssselector") || combined.contains("by.id")
                || combined.contains("by.xpath")) {
            return CauseCategory.LOCATOR;
        }
        if (combined.contains("timeout") || combined.contains("clickable") || combined.contains("interactable")
                || combined.contains("displayed") || combined.contains("enabled")) {
            return CauseCategory.TIMING_SYNCHRONIZATION;
        }
        if (combined.contains("assert")) {
            return CauseCategory.TEST;
        }
        return CauseCategory.UNKNOWN;
    }

    private EvidenceBundle evidenceBundle(
            McpWorkspacePolicy workspacePolicy,
            TraceDocument trace,
            TraceSummaryData summary,
            List<String> evidenceIds) {
        List<EvidenceItem> evidence = List.of(
                evidence(workspacePolicy, evidenceIds.get(0), EvidenceCategory.OTHER, trace.path(), failedActionEvidence(summary),
                        Map.of("failureMessage", summary.failedAction().message() + " " + summary.exceptionMessage(),
                                "traceTop", summary.failedAction().locator())),
                evidence(workspacePolicy, evidenceIds.get(1), EvidenceCategory.EXCEPTION_CHAIN, trace.path(),
                        summary.exceptionType() + ": " + summary.exceptionMessage(), Map.of()),
                evidence(workspacePolicy, evidenceIds.get(2), EvidenceCategory.OTHER, trace.path(),
                        summary.sourceFile() + ":" + summary.sourceLine() + System.lineSeparator()
                                + summary.sourceSnippet(), Map.of()));
        String rel = relative(workspacePolicy, trace.path());
        return new EvidenceBundle(
                EvidenceBundle.CURRENT_SCHEMA_VERSION,
                "trace-" + sha256((rel + summary.failedAction().id()).getBytes(StandardCharsets.UTF_8)).substring(0, 16),
                evidence,
                new RedactionSummary(List.of("mcp-trace-output-redaction"), List.of(), 0),
                Map.of("tracePath", rel));
    }

    private EvidenceItem evidence(
            McpWorkspacePolicy workspacePolicy,
            String id,
            EvidenceCategory category,
            Path tracePath,
            String content,
            Map<String, String> attributes) {
        String safeContent = clip(redact(content), 8_000);
        String digest = sha256(safeContent.getBytes(StandardCharsets.UTF_8));
        String rel = relative(workspacePolicy, tracePath);
        return new EvidenceItem(
                id,
                category,
                "text/plain",
                rel,
                digest,
                safeContent.getBytes(StandardCharsets.UTF_8).length,
                safeContent,
                true,
                content.length() > safeContent.length(),
                attributes,
                new EvidenceProvenance("mcp-trace", rel, digest));
    }

    private String failedActionEvidence(TraceSummaryData summary) {
        try {
            ObjectNode node = JSON.createObjectNode();
            node.put("action", summary.failedAction().name());
            node.put("status", summary.failedAction().status());
            node.put("locator", summary.failedAction().locator());
            node.put("url", summary.failedAction().url());
            node.put("message", summary.failedAction().message());
            node.put("exceptionType", summary.exceptionType());
            node.put("exceptionMessage", summary.exceptionMessage());
            node.set("actionability", summary.actionability());
            node.set("locatorHealth", summary.locatorHealth());
            node.set("networkFindings", JSON.valueToTree(summary.networkFindings()));
            node.set("consoleFindings", JSON.valueToTree(summary.consoleFindings()));
            return JSON.writeValueAsString(node);
        } catch (RuntimeException exception) {
            return findingDetail(summary);
        }
    }

    private String diagnosisSummary(TraceSummaryData summary) {
        String action = summary.failedAction().name().isBlank() ? "trace action" : summary.failedAction().name();
        String locator = summary.failedAction().locator().isBlank() ? "without locator" : "on " + summary.failedAction().locator();
        String exception = summary.exceptionType().isBlank() ? summary.exceptionMessage() : summary.exceptionType();
        return (action + " failed " + locator + " in " + summary.testClass() + "." + summary.testMethod()
                + (exception.isBlank() ? "." : " with " + exception + ".")).trim();
    }

    private String findingDetail(TraceSummaryData summary) {
        return "Failed action=" + summary.failedAction().name()
                + ", locator=" + summary.failedAction().locator()
                + ", exception=" + summary.exceptionType()
                + ", source=" + summary.sourceFile() + ":" + summary.sourceLine();
    }

    private String remediationTitle(CauseCategory cause) {
        return switch (cause) {
            case LOCATOR -> "Inspect and repair the failing locator";
            case TIMING_SYNCHRONIZATION -> "Add an evidence-backed wait or state assertion";
            default -> "Inspect trace evidence before changing test code";
        };
    }

    private String remediationAction(TraceSummaryData summary, CauseCategory cause) {
        String base = "Start from trace_read, then inspect the failed action and source line "
                + summary.sourceFile() + ":" + summary.sourceLine() + ". ";
        return switch (cause) {
            case LOCATOR -> base + "Use DOM/screenshot evidence before replacing locator "
                    + summary.failedAction().locator() + ".";
            case TIMING_SYNCHRONIZATION -> base + "Add the smallest SHAFT wait or assertion before "
                    + summary.failedAction().name() + ".";
            default -> base + "Classify whether this is product, test data, environment, or locator behavior.";
        };
    }

    private List<String> missingEvidence(TraceSummaryData summary) {
        List<String> missing = new ArrayList<>();
        if (summary.failedAction().locator().isBlank()) {
            missing.add("No failed action locator was present in the trace.");
        }
        if (summary.sourceFile().isBlank()) {
            missing.add("No source context was present in the trace.");
        }
        return List.copyOf(missing);
    }

    private CodegenBackend backend(@Nullable String value) {
        String backend = value == null ? "" : value.trim();
        return "playwright".equalsIgnoreCase(backend) ? CodegenBackend.PLAYWRIGHT : CodegenBackend.WEBDRIVER;
    }

    private static String relative(McpWorkspacePolicy workspacePolicy, Path path) {
        Path absolute = path.toAbsolutePath().normalize();
        if (absolute.startsWith(workspacePolicy.root())) {
            return workspacePolicy.root().relativize(absolute).toString().replace('\\', '/');
        }
        Path fileName = path.getFileName();
        return fileName != null ? fileName.toString() : absolute.toString();
    }

    static String text(JsonNode node) {
        return node == null || node.isMissingNode() || node.isNull() ? "" : clip(redact(node.asText()), 2_000);
    }

    static String textOr(JsonNode node, String fallback) {
        if (node == null || node.isMissingNode() || node.isNull()) {
            return fallback;
        }
        String value = node.asText();
        return value.isBlank() ? fallback : value;
    }

    static String redact(String value) {
        String redacted = value == null ? "" : value;
        redacted = AUTHORIZATION_PATTERN.matcher(redacted).replaceAll("$1********");
        redacted = COOKIE_PATTERN.matcher(redacted).replaceAll("$1$2********");
        redacted = URL_CREDENTIAL_PATTERN.matcher(redacted).replaceAll("$1********$2");
        redacted = SECRET_JSON_PATTERN.matcher(redacted).replaceAll("$1********$2");
        return SECRET_ASSIGNMENT_PATTERN.matcher(redacted).replaceAll("$1$2********");
    }

    private static JsonNode redactedJson(JsonNode node) {
        try {
            return JSON.readTree(redact(JSON.writeValueAsString(node)));
        } catch (RuntimeException exception) {
            return JSON.createObjectNode();
        }
    }

    private static String clip(String value, int maxLength) {
        String safe = value == null ? "" : value;
        return safe.length() <= maxLength ? safe : safe.substring(0, maxLength);
    }

    private static String sha256(byte[] bytes) {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 is unavailable.", exception);
        }
    }
}
