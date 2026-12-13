package com.shaft.capture.generate;

import com.shaft.capture.generate.CaptureGeneratorModels.DataPlan;
import com.shaft.capture.generate.CaptureGeneratorModels.GenerationState;
import com.shaft.capture.generate.CaptureGeneratorModels.MutableTargetPlan;
import com.shaft.capture.generate.CaptureGeneratorModels.TargetPlan;
import com.shaft.capture.model.CaptureEvent;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.Checkpoint;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.EventContext;
import com.shaft.capture.model.ExternalTestDataReference;
import com.shaft.capture.model.LocatorCandidate;
import tools.jackson.core.JsonPointer;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Pattern;

import static com.shaft.capture.generate.CaptureGeneratorModels.JSON;
import static com.shaft.capture.generate.CaptureGeneratorModels.constantName;
import static com.shaft.capture.generate.CaptureGeneratorModels.eventId;
import static com.shaft.capture.generate.CaptureGeneratorModels.eventReferences;
import static com.shaft.capture.generate.CaptureGeneratorModels.extensionText;
import static com.shaft.capture.generate.CaptureGeneratorModels.hasShadowContext;
import static com.shaft.capture.generate.CaptureGeneratorModels.isSecret;
import static com.shaft.capture.generate.CaptureGeneratorModels.javaClassName;
import static com.shaft.capture.generate.CaptureGeneratorModels.javaMethodName;
import static com.shaft.capture.generate.CaptureGeneratorModels.safeMessage;
import static com.shaft.capture.generate.CaptureGeneratorModels.target;
import static com.shaft.capture.generate.CaptureGeneratorReportSupport.reviewWarning;
import static com.shaft.capture.generate.CaptureGeneratorReportSupport.safeReviewText;
import static com.shaft.capture.generate.CaptureGeneratorReportSupport.selectedPlan;

/**
 * Package-private event validation, locator planning, test-data resolution, and review-warning
 * analysis helpers for {@link CaptureGenerator}.
 */
final class CaptureGeneratorAnalysis {
    private static final Pattern INDEXED_LOCATOR = Pattern.compile("\\[\\d+]|:nth-(?:child|of-type)\\(");
    private static final Set<String> RESERVED_TEST_METHOD_NAMES = Set.of(
            "setUp", "tearDown", "requiredData", "requiredEnvironment", "captureReplayLocator");

    private CaptureGeneratorAnalysis() {
    }

    static GenerationState analyze(
            CaptureSession session,
            Path sessionPath,
            boolean playwrightBackend,
            LocatorRanker locatorRanker) {
        List<String> unsupported = new ArrayList<>();
        List<String> flaky = new ArrayList<>();
        List<String> fallback = new ArrayList<>();
        List<String> required = new ArrayList<>();
        List<String> warnings = new ArrayList<>();
        Map<String, MutableTargetPlan> targets = new LinkedHashMap<>();
        Set<Long> verificationSequences = new HashSet<>();
        Set<String> knownWindows = new LinkedHashSet<>();
        if (!session.events().isEmpty()) {
            knownWindows.add(session.events().getFirst().context().page().logicalWindowId());
        }
        for (CaptureEvent event : session.events()) {
            analyzeEvent(event, playwrightBackend, locatorRanker,
                    unsupported, flaky, required, knownWindows, targets, verificationSequences);
        }
        validateAssertionCheckpoints(session.checkpoints(), verificationSequences, unsupported);
        List<TargetPlan> immutableTargets = targets.entrySet().stream()
                .map(entry -> entry.getValue().immutable(entry.getKey()))
                .sorted(Comparator.comparing(TargetPlan::logicalElementId))
                .toList();
        summarizeTargets(immutableTargets, fallback, flaky, warnings);
        DataPlan data = data(session, sessionPath, required, unsupported);
        warnings.addAll(missingAssertionWarnings(session, verificationSequences));
        warnings.addAll(waitReviewWarnings(session.events()));
        warnings.addAll(testDataReviewWarnings(data.references()));
        List<CaptureGenerationReport.ControlFlowSuggestion> controlFlow =
                controlFlowSuggestions(session.events(), session.checkpoints());
        addSessionWarnings(session, warnings);
        return new GenerationState(
                immutableTargets, data, CaptureReadiness.from(session),
                unsupported, flaky, fallback, controlFlow, required, warnings);
    }

    private static void analyzeEvent(
            CaptureEvent event,
            boolean playwrightBackend,
            LocatorRanker locatorRanker,
            List<String> unsupported,
            List<String> flaky,
            List<String> required,
            Set<String> knownWindows,
            Map<String, MutableTargetPlan> targets,
            Set<Long> verificationSequences) {
        String id = eventId(event);
        recordReplayStatus(event, id, unsupported, flaky);
        validateEvent(event, unsupported, required, knownWindows, playwrightBackend);
        if (event instanceof CaptureEvent.VerificationEvent) {
            verificationSequences.add(event.context().sequence());
        }
        target(event).ifPresent(snapshot ->
                recordTargetPlan(event, id, snapshot, locatorRanker, unsupported, targets));
    }

    private static void recordReplayStatus(
            CaptureEvent event, String id, List<String> unsupported, List<String> flaky) {
        if (event.context().replayStatus() == EventContext.ReplayStatus.UNSUPPORTED) {
            unsupported.add(id + ": the recorder marked this step unsupported. "
                    + "Record a supported equivalent action.");
        } else if (event.context().replayStatus() == EventContext.ReplayStatus.FAILED
                || event.context().replayStatus() == EventContext.ReplayStatus.SKIPPED) {
            flaky.add(id + ": recorded replay status is " + event.context().replayStatus() + ".");
        }
    }

    private static void recordTargetPlan(
            CaptureEvent event,
            String id,
            ElementSnapshot target,
            LocatorRanker locatorRanker,
            List<String> unsupported,
            Map<String, MutableTargetPlan> targets) {
        if (target.locatorCandidates().isEmpty()) {
            unsupported.add(id + ": element " + target.logicalElementId()
                    + " has no locator evidence. Re-record the step with a visible target.");
            return;
        }
        LocatorRanker.LocatorSelection selection = selectLocator(id, target, event, locatorRanker);
        Optional<LocatorRanker.LocatorSelection> laddered = ladderSelection(selection);
        if (laddered.isEmpty()) {
            unsupported.add(id + ": element " + target.logicalElementId()
                    + " has no unique stable id, no self-verified ARIA role, and no self-verified "
                    + "relative XPath. Re-record with a stable id or ARIA role/accessible name so "
                    + "the recorder can compute a trustworthy locator.");
            return;
        }
        LocatorRanker.LocatorSelection ladderedSelection = laddered.get();
        MutableTargetPlan existing = targets.computeIfAbsent(
                target.logicalElementId(),
                ignored -> new MutableTargetPlan(target, event.context(), ladderedSelection));
        existing.eventIds.add(id);
        if (LocatorRanker.BEST_FIRST.compare(ladderedSelection.selected(), existing.selection.selected()) < 0) {
            existing.target = target;
            existing.context = event.context();
            existing.selection = ladderedSelection;
        }
    }

    private static LocatorRanker.LocatorSelection selectLocator(
            String id, ElementSnapshot target, CaptureEvent event, LocatorRanker locatorRanker) {
        try {
            return locatorRanker.select(target, event.context(), interaction(event));
        } catch (RuntimeException cause) {
            throw new IllegalStateException(
                    "Locator analysis failed for " + id + " (element "
                            + target.logicalElementId() + "). Re-record the step or report this as a "
                            + "SHAFT codegen defect: " + safeMessage(cause),
                    cause);
        }
    }

    private static void validateAssertionCheckpoints(
            List<Checkpoint> checkpoints, Set<Long> verificationSequences, List<String> unsupported) {
        for (Checkpoint checkpoint : checkpoints) {
            if (checkpoint.kind() == Checkpoint.CheckpointKind.ASSERTION
                    && !verificationSequences.contains(checkpoint.sequence())) {
                String description = checkpoint.description().isBlank()
                        ? ""
                        : " (" + checkpoint.description() + ")";
                unsupported.add("checkpoint-" + checkpoint.id() + description + ": assertion checkpoints require a "
                        + "VerificationEvent at sequence " + checkpoint.sequence()
                        + ". Record the expected target and value explicitly so generated code uses SHAFT "
                        + "assertion builders only.");
            }
        }
    }

    private static void summarizeTargets(
            List<TargetPlan> targets, List<String> fallback, List<String> flaky, List<String> warnings) {
        for (TargetPlan target : targets) {
            if (!target.selection().alternatives().isEmpty()) {
                LocatorRanker.ScoredLocator alternative = target.selection().alternatives().getFirst();
                fallback.add(target.logicalElementId() + ": "
                        + alternative.candidate().strategy() + " "
                        + alternative.candidate().expression() + " (score " + alternative.score() + ")");
            }
            LocatorCandidate selected = target.selection().selected().candidate();
            if (selected.uniquenessCount() != 1 || !selected.stable()
                    || target.selection().selected().score() < 500) {
                flaky.add(target.logicalElementId() + ": selected "
                        + selected.strategy() + " locator has score "
                        + target.selection().selected().score() + ".");
            }
            brittleLocatorWarning(target).ifPresent(warnings::add);
        }
    }

    private static void addSessionWarnings(CaptureSession session, List<String> warnings) {
        if (session.status() != CaptureSession.SessionStatus.COMPLETED) {
            warnings.add("The source Capture session is INCOMPLETE: the recording ended unexpectedly "
                    + "(it was never stopped cleanly), so the generated test may be missing the end of "
                    + "the journey. Re-record the flow and confirm the recording reports COMPLETED "
                    + "before generating code from it.");
        }
        if (session.events().isEmpty()) {
            warnings.add("The source Capture session contains no events.");
        }
    }

    static void validateEvent(
            CaptureEvent event,
            List<String> unsupported,
            List<String> required,
            Set<String> knownWindows,
            boolean playwrightBackend) {
        String id = eventId(event);
        if (hasShadowContext(event.context())) {
            unsupported.add(id + ": shadow-root replay requires a recorded host-selector chain. "
                    + "Re-record after enabling shadow-host evidence.");
        }
        if (event instanceof CaptureEvent.ClickEvent || event instanceof CaptureEvent.SelectEvent) {
            validateInteractionEvent(id, event, unsupported);
        } else if (event instanceof CaptureEvent.WindowEvent
                || event instanceof CaptureEvent.FrameEvent
                || event instanceof CaptureEvent.AlertEvent) {
            validateContextEvent(id, event, knownWindows, playwrightBackend, unsupported);
        } else if (event instanceof CaptureEvent.WaitEvent value) {
            validateWaitEvent(id, value, unsupported);
        } else if (event instanceof CaptureEvent.VerificationEvent value) {
            validateVerification(id, value.verification(), value.target(), value.expected(),
                    value.negated(), value.context(), unsupported);
        } else if (event instanceof CaptureEvent.NavigationEvent value
                && value.targetUrl().contains("[data:")) {
            required.add(id + ": replace sanitized URL data placeholders before replay.");
        } else if (event instanceof CaptureEvent.NetworkEvent) {
            unsupported.add(id + ": network capture requires ApiCaptureGenerator (P2 feature).");
        }
    }

    private static void validateInteractionEvent(String id, CaptureEvent event, List<String> unsupported) {
        if (event instanceof CaptureEvent.ClickEvent value) {
            if (value.button() != CaptureEvent.MouseButton.PRIMARY) {
                unsupported.add(id + ": only primary-button clicks are generated in v1.");
            }
            if (value.clickCount() > 2) {
                unsupported.add(id + ": click counts above two are unsupported.");
            }
        } else if (event instanceof CaptureEvent.SelectEvent value) {
            if (value.mode() == CaptureEvent.SelectMode.INDEX) {
                unsupported.add(id + ": index-based selection is volatile. Record value or visible text.");
            } else if (isSecret(value.value())) {
                unsupported.add(id + ": secret select values are not generated because selection diagnostics "
                        + "could expose them.");
            }
        }
    }

    private static void validateContextEvent(
            String id,
            CaptureEvent event,
            Set<String> knownWindows,
            boolean playwrightBackend,
            List<String> unsupported) {
        if (event instanceof CaptureEvent.WindowEvent value) {
            if (value.action() == CaptureEvent.WindowAction.OPEN_TAB
                    || value.action() == CaptureEvent.WindowAction.OPEN_WINDOW) {
                knownWindows.add(value.logicalWindowId());
            } else if (value.action() == CaptureEvent.WindowAction.SWITCH
                    && !knownWindows.contains(value.logicalWindowId())) {
                unsupported.add(id + ": logical window " + value.logicalWindowId()
                        + " was not opened earlier in the session.");
            }
        } else if (event instanceof CaptureEvent.FrameEvent value
                && playwrightBackend
                && value.action() != CaptureEvent.FrameAction.TOP) {
            unsupported.add(id + ": Playwright codegen cannot replay WebDriver frame switching yet.");
        } else if (event instanceof CaptureEvent.AlertEvent value
                && value.action() == CaptureEvent.AlertAction.VERIFY_TEXT
                && isSecret(value.text())) {
            unsupported.add(id + ": secret alert text cannot be asserted without exposing it in reports.");
        }
    }

    private static void validateWaitEvent(String id, CaptureEvent.WaitEvent value, List<String> unsupported) {
        boolean elementCondition = switch (value.condition()) {
            case ELEMENT_PRESENT, ELEMENT_VISIBLE, ELEMENT_CLICKABLE, ELEMENT_ABSENT -> true;
            default -> false;
        };
        if (elementCondition && value.target() == null) {
            unsupported.add(id + ": element wait requires target evidence.");
        }
        boolean textWait = value.condition() == CaptureEvent.WaitCondition.URL_CONTAINS
                || value.condition() == CaptureEvent.WaitCondition.TITLE_CONTAINS;
        if (textWait && value.expected() == null) {
            unsupported.add(id + ": URL/title wait requires an expected data reference.");
        } else if (textWait && isSecret(value.expected())) {
            unsupported.add(id + ": secret URL/title wait values are not generated because wait "
                    + "diagnostics could expose them.");
        }
    }

    private static void validateVerification(
            String eventId,
            CaptureEvent.VerificationKind verification,
            ElementSnapshot target,
            ExternalTestDataReference expected,
            boolean negated,
            EventContext context,
            List<String> unsupported) {
        if (verificationNeedsTarget(verification) && target == null) {
            unsupported.add(eventId + ": " + verification + " requires target evidence.");
        }
        validateExpectedOperand(eventId, verification, expected, unsupported);
        validateVerificationAttributesAndNegation(eventId, verification, negated, context, unsupported);
    }

    private static boolean verificationNeedsTarget(CaptureEvent.VerificationKind verification) {
        return switch (verification) {
            case URL_EQUALS, URL_CONTAINS, TITLE_EQUALS, TITLE_CONTAINS, PAGE_TEXT_CONTAINS -> false;
            default -> true;
        };
    }

    private static void validateExpectedOperand(
            String eventId,
            CaptureEvent.VerificationKind verification,
            ExternalTestDataReference expected,
            List<String> unsupported) {
        boolean expectedRequired = switch (verification) {
            case TEXT_EQUALS, TEXT_CONTAINS, ATTRIBUTE_EQUALS, URL_EQUALS, URL_CONTAINS,
                 TITLE_EQUALS, TITLE_CONTAINS, PAGE_TEXT_CONTAINS, ARIA_SNAPSHOT_MATCHES -> true;
            default -> false;
        };
        if (!expectedRequired) {
            return;
        }
        if (expected == null) {
            unsupported.add(eventId + ": " + verification + " requires an expected data reference.");
        } else if (isSecret(expected)) {
            unsupported.add(eventId + ": secret values cannot be rendered as assertion expectations.");
        }
    }

    private static void validateVerificationAttributesAndNegation(
            String eventId,
            CaptureEvent.VerificationKind verification,
            boolean negated,
            EventContext context,
            List<String> unsupported) {
        if (verification == CaptureEvent.VerificationKind.ATTRIBUTE_EQUALS
                && extensionText(context, "attributeName").isBlank()) {
            unsupported.add(eventId + ": ATTRIBUTE_EQUALS requires context.extensions.attributeName.");
        }
        if ((verification == CaptureEvent.VerificationKind.ARIA_SNAPSHOT_MATCHES
                || verification == CaptureEvent.VerificationKind.SCREENSHOT_MATCHES) && negated) {
            unsupported.add(eventId + ": " + verification + " does not support negated verification.");
        }
    }

    private static Optional<LocatorRanker.LocatorSelection> ladderSelection(LocatorRanker.LocatorSelection raw) {
        List<LocatorRanker.ScoredLocator> ranked = new ArrayList<>();
        ranked.add(raw.selected());
        ranked.addAll(raw.alternatives());
        List<LocatorRanker.ScoredLocator> eligible = ranked.stream()
                .filter(scored -> scored.plan().isPresent())
                .toList();
        if (eligible.isEmpty()) {
            return Optional.empty();
        }
        return Optional.of(new LocatorRanker.LocatorSelection(
                eligible.getFirst(), eligible.subList(1, eligible.size())));
    }

    private static Optional<String> brittleLocatorWarning(TargetPlan target) {
        LocatorCandidate candidate = target.selection().selected().candidate();
        String rendered = selectedPlan(target).source();
        if (!INDEXED_LOCATOR.matcher(rendered).find()) {
            return Optional.empty();
        }
        String evidence = String.join(",", target.eventIds());
        String summary = "Brittle " + candidate.strategy() + " locator selected for "
                + target.logicalElementId() + ": " + rendered + ".";
        return Optional.of(reviewWarning(
                "LOCATOR",
                "WARNING",
                evidence.isBlank() ? target.logicalElementId() : evidence,
                summary,
                semanticLocatorRecommendation(target.target())));
    }

    private static String semanticLocatorRecommendation(ElementSnapshot target) {
        String semantic = target.accessibleName().isBlank() ? target.label() : target.accessibleName();
        if (!semantic.isBlank()) {
            return "Prefer semantic locator text \"" + safeReviewText(semantic) + "\" when unique.";
        }
        if (target.normalizedAttributes().containsKey("data-testid")) {
            return "Prefer the captured data-testid locator when unique.";
        }
        return "Prefer role, label, test-id, or stable CSS locator evidence.";
    }

    private static List<String> missingAssertionWarnings(CaptureSession session, Set<Long> verificationSequences) {
        List<String> warnings = new ArrayList<>();
        for (CaptureEvent event : session.events()) {
            if (!needsPostActionAssertion(event) || hasLaterAssertion(event.context().sequence(), verificationSequences)) {
                continue;
            }
            warnings.add(reviewWarning(
                    "ASSERTION",
                    "WARNING",
                    eventId(event),
                    "No recorded SHAFT assertion-builder verification follows a navigation or form-submission action.",
                    "Record a verification for the post-action page state."));
        }
        return warnings;
    }

    private static boolean hasLaterAssertion(long sequence, Set<Long> assertionSequences) {
        return assertionSequences.stream().anyMatch(assertion -> assertion > sequence);
    }

    private static boolean needsPostActionAssertion(CaptureEvent event) {
        if (event instanceof CaptureEvent.NavigationEvent) {
            return true;
        }
        if (!(event instanceof CaptureEvent.ClickEvent)) {
            return false;
        }
        return target(event).map(CaptureGeneratorAnalysis::looksLikeFormSubmission).orElse(false);
    }

    private static boolean looksLikeFormSubmission(ElementSnapshot target) {
        String type = target.normalizedAttributes().getOrDefault("type", "");
        String text = (target.accessibleName() + " " + target.label() + " "
                + target.normalizedAttributes().getOrDefault("value", "")).toLowerCase(Locale.ROOT);
        return "submit".equalsIgnoreCase(type)
                || text.contains("submit") || text.contains("pay") || text.contains("checkout")
                || text.contains("place order") || text.contains("confirm")
                || text.contains("sign in") || text.contains("log in") || text.contains("continue");
    }

    private static List<String> waitReviewWarnings(List<CaptureEvent> events) {
        List<String> warnings = new ArrayList<>();
        for (CaptureEvent event : events) {
            if (event instanceof CaptureEvent.WaitEvent value
                    && value.condition() == CaptureEvent.WaitCondition.FIXED_DURATION) {
                warnings.add(reviewWarning(
                        "WAIT",
                        "WARNING",
                        eventId(event),
                        "Generated replay uses a fixed-duration wait of " + value.timeout().toMillis() + " ms.",
                        "Replace it with a SHAFT action, wait condition, or assertion tied to page state."));
            }
        }
        return warnings;
    }

    private static List<String> testDataReviewWarnings(Map<String, ExternalTestDataReference> references) {
        List<String> warnings = new ArrayList<>();
        for (ExternalTestDataReference reference : references.values()) {
            if (reference.source() == ExternalTestDataReference.DataSource.JSON && isSecret(reference)) {
                warnings.add(reviewWarning(
                        "TEST_DATA",
                        "WARNING",
                        reference.id(),
                        "Sensitive data reference " + reference.id()
                                + " is written to generated JSON test data.",
                        "Use an environment variable, secret provider, or masked fixture before committing."));
            }
        }
        return warnings;
    }

    private static List<CaptureGenerationReport.ControlFlowSuggestion> controlFlowSuggestions(
            List<CaptureEvent> events, List<Checkpoint> checkpoints) {
        Map<String, CaptureGenerationReport.ControlFlowSuggestion> suggestions = new LinkedHashMap<>();
        repeatedGroupSuggestion(events).ifPresent(suggestion -> suggestions.put(suggestion.id(), suggestion));
        addOptionalGuardSuggestions(events, suggestions);
        addRecoverySuggestions(events, checkpoints, suggestions);
        return List.copyOf(suggestions.values());
    }

    private static void addOptionalGuardSuggestions(
            List<CaptureEvent> events, Map<String, CaptureGenerationReport.ControlFlowSuggestion> suggestions) {
        for (CaptureEvent event : events) {
            if (optionalCloseClick(event)) {
                var s = suggestion(
                        "control-flow-optional-guard-" + event.context().sequence(),
                        CaptureGenerationReport.ControlFlowKind.OPTIONAL_GUARD,
                        List.of(eventId(event)),
                        "Optional modal or banner close action can be guarded without changing the default replay.",
                        "Review the preview, then apply it to wrap this close action in an if-displayed guard.");
                suggestions.put(s.id(), s);
            }
        }
    }

    private static void addRecoverySuggestions(
            List<CaptureEvent> events,
            List<Checkpoint> checkpoints,
            Map<String, CaptureGenerationReport.ControlFlowSuggestion> suggestions) {
        for (int index = 0; index + 1 < events.size(); index++) {
            CaptureEvent event = events.get(index);
            if (event.context().replayStatus() == EventContext.ReplayStatus.FAILED
                    || event.context().replayStatus() == EventContext.ReplayStatus.SKIPPED) {
                var s = suggestion(
                        "control-flow-recovery-" + event.context().sequence(),
                        CaptureGenerationReport.ControlFlowKind.RECOVERY_REVIEW,
                        List.of(eventId(event), eventId(events.get(index + 1))),
                        "A recorded failed or skipped action is followed by another step that may be recovery logic.",
                        "Review the follow-up step manually before turning it into generated control flow.");
                suggestions.put(s.id(), s);
            }
        }
        for (Checkpoint checkpoint : checkpoints) {
            if (checkpoint.kind() == Checkpoint.CheckpointKind.RECOVERY) {
                var s = suggestion(
                        "control-flow-recovery-checkpoint-" + checkpoint.id(),
                        CaptureGenerationReport.ControlFlowKind.RECOVERY_REVIEW,
                        List.of("checkpoint-" + checkpoint.id()),
                        "A RECOVERY checkpoint marks this section as manual-review control flow.",
                        "Review the marked recovery path before adding generated branching.");
                suggestions.put(s.id(), s);
            }
        }
    }

    private static Optional<CaptureGenerationReport.ControlFlowSuggestion> repeatedGroupSuggestion(
            List<CaptureEvent> events) {
        int maxLength = Math.min(5, events.size() / 2);
        for (int length = maxLength; length >= 2; length--) {
            for (int start = 0; start + length * 2 <= events.size(); start++) {
                List<String> first = events.subList(start, start + length).stream()
                        .map(CaptureGeneratorAnalysis::eventSignature).toList();
                List<String> second = events.subList(start + length, start + length * 2).stream()
                        .map(CaptureGeneratorAnalysis::eventSignature).toList();
                if (first.equals(second)) {
                    List<String> evidence = events.subList(start, start + length * 2).stream()
                            .map(CaptureGeneratorModels::eventId).toList();
                    return Optional.of(suggestion(
                            "control-flow-repeat-" + events.get(start).context().sequence() + "-" + length,
                            CaptureGenerationReport.ControlFlowKind.REPEATED_GROUP,
                            evidence,
                            "Repeated " + length + "-step action group detected with identical recorded steps.",
                            "Approve only if this should become a helper method or loop; otherwise keep replay linear."));
                }
            }
        }
        return Optional.empty();
    }

    private static String eventSignature(CaptureEvent event) {
        String target = target(event).map(ElementSnapshot::logicalElementId).orElse("");
        return switch (event) {
            case CaptureEvent.ClickEvent value -> "click:" + target + ":" + value.button() + ":" + value.clickCount();
            case CaptureEvent.TypeEvent value -> "type:" + target + ":" + value.value().id();
            case CaptureEvent.ClearEvent ignored -> "clear:" + target;
            case CaptureEvent.SelectEvent value -> "select:" + target + ":" + value.mode() + ":" + value.value().id();
            case CaptureEvent.ToggleEvent value -> "toggle:" + target + ":" + value.checked();
            case CaptureEvent.UploadEvent value -> "upload:" + target + ":" + value.file().id();
            default -> nonElementEventSignature(event, target);
        };
    }

    private static String nonElementEventSignature(CaptureEvent event, String target) {
        return switch (event) {
            case CaptureEvent.KeyboardEvent value -> "keyboard:" + target + ":" + String.join("+", value.keys());
            case CaptureEvent.NavigationEvent value -> "navigation:" + value.action() + ":" + value.targetUrl();
            case CaptureEvent.WaitEvent value -> "wait:" + target + ":" + value.condition();
            case CaptureEvent.VerificationEvent value ->
                    "verification:" + target + ":" + value.verification() + ":" + value.negated();
            default -> event.getClass().getSimpleName() + ":" + target;
        };
    }

    private static boolean optionalCloseClick(CaptureEvent event) {
        return event instanceof CaptureEvent.ClickEvent value
                && value.button() == CaptureEvent.MouseButton.PRIMARY
                && value.clickCount() == 1
                && looksLikeOptionalClose(value.target());
    }

    private static boolean looksLikeOptionalClose(ElementSnapshot target) {
        String text = (target.logicalElementId() + " " + target.accessibleName() + " " + target.label() + " "
                + String.join(" ", target.normalizedAttributes().values())).toLowerCase(Locale.ROOT);
        boolean closeAction = text.contains("close") || text.contains("dismiss")
                || text.contains("accept cookie") || text.contains("accept all")
                || text.contains("got it") || text.contains("no thanks");
        boolean optionalSurface = text.contains("cookie") || text.contains("banner")
                || text.contains("modal") || text.contains("dialog") || text.contains("overlay")
                || text.contains("popup") || text.contains("toast") || text.contains("consent");
        return closeAction && (optionalSurface || "button".equals(target.role()));
    }

    private static CaptureGenerationReport.ControlFlowSuggestion suggestion(
            String id,
            CaptureGenerationReport.ControlFlowKind kind,
            List<String> evidenceIds,
            String summary,
            String recommendation) {
        return new CaptureGenerationReport.ControlFlowSuggestion(
                id, kind, evidenceIds, summary, recommendation, false);
    }

    private static DataPlan data(
            CaptureSession session,
            Path sessionPath,
            List<String> required,
            List<String> unsupported) {
        Map<String, ExternalTestDataReference> references = new TreeMap<>();
        session.dataReferences().forEach(reference -> references.put(reference.id(), reference));
        session.events().forEach(event -> eventReferences(event)
                .forEach(reference -> references.put(reference.id(), reference)));
        Map<String, String> keys = new LinkedHashMap<>();
        Map<String, String> environment = new LinkedHashMap<>();
        Set<String> usedKeys = new HashSet<>();
        Set<String> usedEnvironmentNames = new HashSet<>();
        ObjectNode root = JSON.createObjectNode();
        root.put("schemaVersion", "1.0");
        ObjectNode values = root.putObject("values");
        Map<Path, JsonNode> sourceFiles = new HashMap<>();
        for (ExternalTestDataReference reference : references.values()) {
            String key = uniqueDataKey(reference.logicalName(), usedKeys);
            keys.put(reference.id(), key);
            resolveDataReference(reference, key, sessionPath, sourceFiles, values, environment,
                    usedEnvironmentNames, required, unsupported);
        }
        return new DataPlan(root, Map.copyOf(keys), Map.copyOf(environment), Map.copyOf(references));
    }

    private static void resolveDataReference(
            ExternalTestDataReference reference,
            String key,
            Path sessionPath,
            Map<Path, JsonNode> sourceFiles,
            ObjectNode values,
            Map<String, String> environment,
            Set<String> usedEnvironmentNames,
            List<String> required,
            List<String> unsupported) {
        if (reference.source() == ExternalTestDataReference.DataSource.JSON) {
            resolveJsonDataReference(reference, key, sessionPath, sourceFiles, values, required, unsupported);
        } else if (reference.source() == ExternalTestDataReference.DataSource.ENVIRONMENT
                || reference.source() == ExternalTestDataReference.DataSource.SECRET_PROVIDER) {
            String name = uniqueEnvironmentName(reference.id(), usedEnvironmentNames);
            environment.put(reference.id(), name);
            required.add(reference.id() + ": set environment variable " + name + " before replay.");
        } else if (reference.source() == ExternalTestDataReference.DataSource.FILE_FIXTURE) {
            required.add(reference.id() + ": provide fixture src/test/resources/"
                    + reference.relativePath() + " before replay.");
        }
    }

    private static void resolveJsonDataReference(
            ExternalTestDataReference reference,
            String key,
            Path sessionPath,
            Map<Path, JsonNode> sourceFiles,
            ObjectNode values,
            List<String> required,
            List<String> unsupported) {
        Path sessionDirectory = sessionPath.getParent();
        if (sessionDirectory == null) {
            required.add(reference.id() + ": source test data file is unavailable.");
            return;
        }
        Path source = sessionDirectory.resolve(reference.relativePath()).normalize();
        try {
            JsonNode sourceRoot = sourceFiles.computeIfAbsent(source, CaptureGeneratorAnalysis::readJsonUnchecked);
            JsonNode value = sourceRoot.at(JsonPointer.compile(reference.jsonPointer()));
            if (value.isMissingNode() || value.isNull()) {
                required.add(reference.id() + ": provide JSON test data for " + reference.logicalName() + ".");
            } else if (value.isObject() || value.isArray()) {
                unsupported.add(reference.id() + ": generated test data values must be scalar.");
            } else {
                values.set(key, value.deepCopy());
            }
        } catch (RuntimeException exception) {
            required.add(reference.id() + ": source test data file is unavailable.");
        }
    }

    private static JsonNode readJsonUnchecked(Path path) {
        try {
            return JSON.readTree(Files.readString(path, StandardCharsets.UTF_8));
        } catch (IOException exception) {
            throw new IllegalStateException("External test data could not be read.", exception);
        }
    }

    private static boolean interaction(CaptureEvent event) {
        return event instanceof CaptureEvent.ClickEvent
                || event instanceof CaptureEvent.TypeEvent
                || event instanceof CaptureEvent.ClearEvent
                || event instanceof CaptureEvent.SelectEvent
                || event instanceof CaptureEvent.ToggleEvent
                || event instanceof CaptureEvent.UploadEvent
                || event instanceof CaptureEvent.KeyboardEvent
                || event instanceof CaptureEvent.FrameEvent;
    }

    static Map<String, String> defaultElementNames(List<TargetPlan> targets) {
        Map<String, String> names = new LinkedHashMap<>();
        Set<String> used = new HashSet<>();
        for (TargetPlan target : targets) {
            String base = constantName(target.logicalElementId()) + "_LOCATOR";
            String name = base;
            int suffix = 2;
            while (!used.add(name)) {
                name = base + "_" + suffix++;
            }
            names.put(target.logicalElementId(), name);
        }
        return Map.copyOf(names);
    }

    static String defaultClassName(CaptureSession session) {
        return javaClassName(defaultNameSeed(session)) + "Test";
    }

    static String defaultMethodName(CaptureSession session) {
        String goal = sessionGoal(session);
        if (!goal.isBlank()) {
            String intentName = javaMethodName(goal);
            if (!RESERVED_TEST_METHOD_NAMES.contains(intentName)) {
                return intentName;
            }
        }
        return "replay" + javaClassName(defaultNameSeed(session));
    }

    private static String defaultNameSeed(CaptureSession session) {
        String goal = sessionGoal(session);
        if (!goal.isBlank()) {
            return goal;
        }
        for (Checkpoint checkpoint : session.checkpoints()) {
            if (!checkpoint.description().isBlank()) {
                return checkpoint.description();
            }
        }
        for (CaptureEvent event : session.events()) {
            String title = event.context().page().title();
            if (!title.isBlank()) {
                return title;
            }
            String urlSeed = urlNameSeed(event.context().page().url());
            if (!urlSeed.isBlank()) {
                return urlSeed;
            }
        }
        return session.sessionId();
    }

    private static String urlNameSeed(String url) {
        if (url == null || url.isBlank()) {
            return "";
        }
        String path = url.replaceFirst("^[a-zA-Z][a-zA-Z0-9+.-]*://[^/]+/?", "");
        path = path.replaceFirst("[?#].*$", "").replace('/', ' ').trim();
        return path.isBlank() ? "" : path;
    }

    static String sessionGoal(CaptureSession session) {
        JsonNode value = session.extensions().get("sessionGoal");
        return value == null ? "" : value.asText("").trim();
    }

    static Map<String, String> mergeElementNames(Map<String, String> deterministic, Map<String, String> proposed) {
        Map<String, String> result = new LinkedHashMap<>(deterministic);
        proposed.forEach((key, value) -> {
            if (result.containsKey(key) && value != null && !value.isBlank()) {
                result.put(key, value);
            }
        });
        return Map.copyOf(result);
    }

    private static String uniqueDataKey(String value, Set<String> used) {
        String base = value == null ? "value" : value.trim().toLowerCase(Locale.ROOT)
                .replaceAll("[^a-z0-9]+", "_")
                .replaceAll("^_+|_+$", "");
        if (base.isBlank()) {
            base = "value";
        }
        if (Character.isDigit(base.charAt(0))) {
            base = "value_" + base;
        }
        String candidate = base;
        int suffix = 2;
        while (!used.add(candidate)) {
            candidate = base + "_" + suffix++;
        }
        return candidate;
    }

    private static String uniqueEnvironmentName(String id, Set<String> used) {
        String stableId = id == null ? "" : id.replaceFirst("-\\d+$", "");
        String base = "SHAFT_CAPTURE_" + constantName(stableId);
        String candidate = base;
        int suffix = 2;
        while (!used.add(candidate)) {
            candidate = base + "_" + suffix++;
        }
        return candidate;
    }
}
