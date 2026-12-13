package com.shaft.capture.generate;

import com.shaft.capture.model.CaptureEvent;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.EventContext;
import com.shaft.capture.model.ExternalTestDataReference;
import tools.jackson.core.util.DefaultIndenter;
import tools.jackson.core.util.DefaultPrettyPrinter;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AccessDeniedException;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Pattern;

/**
 * Shared package-private data structures and low-level text/JSON/file helpers for {@link CaptureGenerator}.
 */
final class CaptureGeneratorModels {
    static final Pattern JAVA_IDENTIFIER = Pattern.compile("[A-Za-z_$][A-Za-z0-9_$]*");
    static final Pattern JAVA_PACKAGE = Pattern.compile(
            "[A-Za-z_$][A-Za-z0-9_$]*(\\.[A-Za-z_$][A-Za-z0-9_$]*)*");
    static final ObjectMapper JSON = JsonMapper.builder()
            .enable(SerializationFeature.ORDER_MAP_ENTRIES_BY_KEYS)
            .build();
    private static final DefaultPrettyPrinter PRINTER = printer();

    private CaptureGeneratorModels() {
    }

    record ArtifactPaths(Path root, Path source, Path data, Path classes) {
    }

    record DataPlan(
            ObjectNode root,
            Map<String, String> keys,
            Map<String, String> environment,
            Map<String, ExternalTestDataReference> references) {
    }

    record TargetPlan(
            String logicalElementId,
            ElementSnapshot target,
            EventContext context,
            LocatorRanker.LocatorSelection selection,
            List<String> eventIds) {
    }

    record FlowSegment(
            String methodName,
            List<CaptureEvent> events) {
    }

    static final class MutableTargetPlan {
        ElementSnapshot target;
        EventContext context;
        LocatorRanker.LocatorSelection selection;
        final List<String> eventIds = new ArrayList<>();

        MutableTargetPlan(
                ElementSnapshot target,
                EventContext context,
                LocatorRanker.LocatorSelection selection) {
            this.target = target;
            this.context = context;
            this.selection = selection;
        }

        TargetPlan immutable(String logicalElementId) {
            return new TargetPlan(logicalElementId, target, context, selection, List.copyOf(eventIds));
        }
    }

    record GenerationState(
            List<TargetPlan> targets,
            DataPlan data,
            CaptureReadiness readiness,
            List<String> unsupported,
            List<String> flaky,
            List<String> fallback,
            List<CaptureGenerationReport.ControlFlowSuggestion> controlFlow,
            List<String> required,
            List<String> warnings) {
        static GenerationState failure(String message) {
            ObjectNode root = JSON.createObjectNode();
            root.put("schemaVersion", "1.0");
            root.putObject("values");
            return new GenerationState(
                    List.of(),
                    new DataPlan(root, Map.of(), Map.of(), Map.of()),
                    CaptureReadiness.ready(),
                    new ArrayList<>(List.of(message)),
                    new ArrayList<>(),
                    new ArrayList<>(),
                    new ArrayList<>(),
                    new ArrayList<>(),
                    new ArrayList<>());
        }

        GenerationState withUnsupported(List<String> additional) {
            List<String> merged = new ArrayList<>(unsupported);
            merged.addAll(additional);
            return new GenerationState(targets, data, readiness, merged, flaky, fallback, controlFlow,
                    required, warnings);
        }

        GenerationState withControlFlow(
                List<CaptureGenerationReport.ControlFlowSuggestion> suggestions) {
            return new GenerationState(targets, data, readiness, unsupported, flaky, fallback, suggestions,
                    required, warnings);
        }
    }

    static Optional<ElementSnapshot> target(CaptureEvent event) {
        if (event instanceof CaptureEvent.ClickEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.TypeEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.ClearEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.SelectEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.ToggleEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.UploadEvent value) {
            return Optional.of(value.target());
        }
        if (event instanceof CaptureEvent.KeyboardEvent value) {
            return Optional.ofNullable(value.target());
        }
        if (event instanceof CaptureEvent.FrameEvent value) {
            return Optional.ofNullable(value.target());
        }
        if (event instanceof CaptureEvent.WaitEvent value) {
            return Optional.ofNullable(value.target());
        }
        if (event instanceof CaptureEvent.VerificationEvent value) {
            return Optional.ofNullable(value.target());
        }
        return Optional.empty();
    }

    static List<ExternalTestDataReference> eventReferences(CaptureEvent event) {
        List<ExternalTestDataReference> references = new ArrayList<>();
        if (event instanceof CaptureEvent.TypeEvent value) {
            references.add(value.value());
        } else if (event instanceof CaptureEvent.SelectEvent value) {
            references.add(value.value());
        } else if (event instanceof CaptureEvent.UploadEvent value) {
            references.add(value.file());
        } else if (event instanceof CaptureEvent.AlertEvent value && value.text() != null) {
            references.add(value.text());
        } else if (event instanceof CaptureEvent.WaitEvent value && value.expected() != null) {
            references.add(value.expected());
        } else if (event instanceof CaptureEvent.VerificationEvent value && value.expected() != null) {
            references.add(value.expected());
        }
        return references;
    }

    static boolean isSecret(ExternalTestDataReference reference) {
        return reference != null
                && (reference.classification() == ExternalTestDataReference.DataClassification.SECRET
                || reference.classification() == ExternalTestDataReference.DataClassification.SENSITIVE);
    }

    static boolean hasShadowContext(EventContext context) {
        JsonNode shadowHosts = context.extensions().get("shadowHosts");
        return shadowHosts != null && shadowHosts.isArray() && !shadowHosts.isEmpty();
    }

    static String extensionText(EventContext context, String name) {
        JsonNode value = context.extensions().get(name);
        return value == null ? "" : value.asText("");
    }

    static String eventId(CaptureEvent event) {
        return "event-" + event.context().sequence();
    }

    static String javaClassName(String value) {
        StringBuilder result = new StringBuilder();
        for (String part : splitWords(value)) {
            if (!part.isBlank()) {
                result.append(Character.toUpperCase(part.charAt(0)));
                if (part.length() > 1) {
                    result.append(part.substring(1).toLowerCase(Locale.ROOT));
                }
            }
        }
        if (result.isEmpty()) {
            result.append("CapturedJourney");
        }
        if (!Character.isJavaIdentifierStart(result.charAt(0))) {
            result.insert(0, "Capture");
        }
        return result.toString();
    }

    static String javaMethodName(String value) {
        String className = javaClassName(value);
        return Character.toLowerCase(className.charAt(0)) + className.substring(1);
    }

    static String constantName(String value) {
        String normalized = value == null ? "ELEMENT" : value.replaceAll("[^A-Za-z0-9]+", "_")
                .replaceAll("^_+|_+$", "")
                .toUpperCase(Locale.ROOT);
        if (normalized.isBlank()) {
            normalized = "ELEMENT";
        }
        if (!Character.isJavaIdentifierStart(normalized.charAt(0))) {
            normalized = "ELEMENT_" + normalized;
        }
        return normalized;
    }

    static String dataFileName(String className) {
        return className.replaceAll("([a-z0-9])([A-Z])", "$1-$2")
                .replace('_', '-')
                .toLowerCase(Locale.ROOT) + ".json";
    }

    static List<String> splitWords(String value) {
        if (value == null) {
            return List.of();
        }
        return Arrays.stream(value.split("[^A-Za-z0-9]+"))
                .filter(part -> !part.isBlank())
                .toList();
    }

    static String javaString(String value) {
        if (value == null) {
            return "";
        }
        return value.replace("\\", "\\\\")
                .replace("\"", "\\\"")
                .replace("\r", "\\r")
                .replace("\n", "\\n")
                .replace("\t", "\\t");
    }

    static String safeComment(String value) {
        return (value == null ? "" : value).replace("*/", "* /")
                .replace('\r', ' ')
                .replace('\n', ' ');
    }

    static String safeMessage(RuntimeException exception) {
        String message = exception.getMessage();
        return message == null || message.isBlank()
                ? "an unhandled " + exception.getClass().getSimpleName() + " with no further detail"
                : message;
    }

    static void line(StringBuilder source, String value) {
        source.append(value).append('\n');
    }

    static String relative(Path root, Path target) {
        try {
            return root.toAbsolutePath().normalize()
                    .relativize(target.toAbsolutePath().normalize())
                    .toString()
                    .replace('\\', '/');
        } catch (IllegalArgumentException exception) {
            return target.getFileName() == null ? "" : target.getFileName().toString();
        }
    }

    static String writeJson(Object value) {
        try {
            return JSON.writer().with(PRINTER).writeValueAsString(value) + "\n";
        } catch (RuntimeException exception) {
            throw new IllegalStateException("Generated JSON could not be serialized.", exception);
        }
    }

    static void atomicWrite(Path destination, String content) {
        Path absolute = destination.toAbsolutePath().normalize();
        Path parent = absolute.getParent();
        if (parent == null) {
            throw new IllegalArgumentException("Generated artifact requires a parent directory.");
        }
        Path temporary = null;
        try {
            Files.createDirectories(parent);
            temporary = Files.createTempFile(parent, "." + absolute.getFileName(), ".tmp");
            Files.writeString(temporary, content, StandardCharsets.UTF_8);
            moveReplacing(temporary, absolute);
        } catch (IOException exception) {
            throw new IllegalStateException("Generated artifact could not be written atomically.", exception);
        } finally {
            if (temporary != null) {
                try {
                    Files.deleteIfExists(temporary);
                } catch (IOException ignored) {
                    // Best-effort cleanup of an unpublished temporary artifact.
                }
            }
        }
    }

    private static void moveReplacing(Path temporary, Path destination) throws IOException {
        boolean atomic = true;
        for (int attempt = 1; attempt <= 50; attempt++) {
            try {
                if (atomic) {
                    Files.move(temporary, destination, StandardCopyOption.ATOMIC_MOVE,
                            StandardCopyOption.REPLACE_EXISTING);
                } else {
                    Files.move(temporary, destination, StandardCopyOption.REPLACE_EXISTING);
                }
                return;
            } catch (AtomicMoveNotSupportedException ignored) {
                atomic = false;
            } catch (AccessDeniedException exception) {
                if (attempt == 50) {
                    throw exception;
                }
                try {
                    Thread.sleep(10);
                } catch (InterruptedException interrupted) {
                    Thread.currentThread().interrupt();
                    throw new IOException("Interrupted while publishing generated artifact.", interrupted);
                }
            }
        }
    }

    private static DefaultPrettyPrinter printer() {
        DefaultPrettyPrinter printer = new DefaultPrettyPrinter();
        DefaultIndenter indenter = new DefaultIndenter("  ", "\n");
        printer.indentArraysWith(indenter);
        printer.indentObjectsWith(indenter);
        return printer;
    }
}
