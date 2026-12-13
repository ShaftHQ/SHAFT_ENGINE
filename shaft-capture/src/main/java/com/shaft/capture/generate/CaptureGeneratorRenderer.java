package com.shaft.capture.generate;

import com.shaft.capture.generate.CaptureGeneratorModels.DataPlan;
import com.shaft.capture.generate.CaptureGeneratorModels.FlowSegment;
import com.shaft.capture.generate.CaptureGeneratorModels.TargetPlan;
import com.shaft.capture.model.CaptureEvent;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.Checkpoint;
import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.EventContext;
import com.shaft.capture.model.ExternalTestDataReference;
import tools.jackson.databind.JsonNode;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;

import static com.shaft.capture.generate.CaptureGeneratorModels.dataFileName;
import static com.shaft.capture.generate.CaptureGeneratorModels.extensionText;
import static com.shaft.capture.generate.CaptureGeneratorModels.isSecret;
import static com.shaft.capture.generate.CaptureGeneratorModels.javaMethodName;
import static com.shaft.capture.generate.CaptureGeneratorModels.javaString;
import static com.shaft.capture.generate.CaptureGeneratorModels.line;
import static com.shaft.capture.generate.CaptureGeneratorModels.safeComment;
import static com.shaft.capture.generate.CaptureGeneratorModels.target;
import static com.shaft.capture.generate.CaptureGeneratorReportSupport.locatorExpression;
import static com.shaft.capture.generate.CaptureGeneratorReportSupport.selectedPlan;

/**
 * Package-private TestNG Java source renderer for {@link CaptureGenerator}.
 */
final class CaptureGeneratorRenderer {

    private CaptureGeneratorRenderer() {
    }

    static String renderSource(
            CaptureSession session,
            String packageName,
            String className,
            String methodName,
            List<TargetPlan> targets,
            DataPlan data,
            List<CaptureEnrichmentPreview.AssertionSuggestion> extraAssertions,
            boolean playwrightBackend,
            String driverClassName,
            boolean fallbackLocators,
            Set<Long> optionalGuardSequences,
            Path healingHistoryPath) {
        boolean fallbackReplay = fallbackLocators && hasFallbackTargets(targets);
        StringBuilder source = new StringBuilder();
        renderImportsAndHeader(source, session, packageName, className, targets, fallbackReplay,
                playwrightBackend, driverClassName);
        renderSetUp(source, session, className, playwrightBackend, healingHistoryPath);
        Map<Long, List<Checkpoint>> checkpoints = checkpoints(session.checkpoints());
        List<FlowSegment> flows = flowSegments(session.checkpoints(), session.events(), methodName);
        Map<Long, FlowSegment> flowsByFirstSequence = flowsByFirstSequence(flows);
        Set<Long> flowEventSequences = flowEventSequences(flows);
        Map<Long, List<CaptureEnrichmentPreview.AssertionSuggestion>> assertions = extraAssertions(extraAssertions);
        Map<Long, CaptureEvent> eventsBySequence = new HashMap<>();
        session.events().forEach(event -> eventsBySequence.put(event.context().sequence(), event));

        line(source, "    @Test");
        line(source, "    public void " + methodName + "() throws Exception {");
        for (CaptureEvent event : session.events()) {
            FlowSegment flow = flowsByFirstSequence.get(event.context().sequence());
            if (flow != null) {
                line(source, "        " + flow.methodName() + "();");
                continue;
            }
            if (!flowEventSequences.contains(event.context().sequence())) {
                renderEventWithAnnotations(source, event, targets, data, playwrightBackend, fallbackReplay,
                        optionalGuardSequences, checkpoints, assertions, eventsBySequence);
            }
        }
        line(source, "    }");
        line(source, "");
        renderFlowsAndSupportMethods(source, flows, targets, data, playwrightBackend, fallbackReplay,
                optionalGuardSequences, checkpoints, assertions, eventsBySequence);
        return source.toString();
    }

    private static void renderImportsAndHeader(
            StringBuilder source,
            CaptureSession session,
            String packageName,
            String className,
            List<TargetPlan> targets,
            boolean fallbackReplay,
            boolean playwrightBackend,
            String driverClassName) {
        line(source, "package " + packageName + ";");
        line(source, "");
        if (!playwrightBackend) {
            line(source, "import com.shaft.driver.DriverFactory;");
        }
        line(source, "import com.shaft.driver.SHAFT;");
        if (needsByImport(targets, fallbackReplay)) {
            line(source, "import org.openqa.selenium.By;");
        }
        if (needsRoleImport(targets, fallbackReplay)) {
            line(source, "import com.shaft.gui.internal.locator.Role;");
        }
        line(source, "import org.testng.annotations.AfterMethod;");
        line(source, "import org.testng.annotations.BeforeMethod;");
        line(source, "import org.testng.annotations.Test;");
        line(source, "");
        line(source, "import java.nio.file.Path;");
        line(source, "import java.util.HashMap;");
        line(source, "import java.util.Map;");
        line(source, "");
        line(source, "public class " + className + " {");
        line(source, "    // Capture review: readiness=" + CaptureReadiness.from(session).state()
                + ", events=" + session.events().size()
                + ", fallback locators=" + fallbackLocatorCount(targets) + ".");
        String sessionGoal = sessionGoal(session);
        if (!sessionGoal.isBlank()) {
            line(source, "    // Capture goal: " + safeComment(sessionGoal));
        }
        if (authenticatedStorageReuse(session)) {
            line(source, "    // Authenticated storage reuse: inject path at runtime "
                    + "(e.g. -Dshaft.storageStatePath=...); do not commit storage-state JSON.");
            line(source, "    // Placeholder path: " + safeComment(storageStatePathPlaceholder(session)));
        }
        line(source, "    private SHAFT.GUI." + driverClassName + " driver;");
        line(source, "    private SHAFT.TestData.JSON testData;");
        line(source, "    private final Map<String, String> windows = new HashMap<>();");
        line(source, "");
    }

    private static void renderSetUp(
            StringBuilder source,
            CaptureSession session,
            String className,
            boolean playwrightBackend,
            Path healingHistoryPath) {
        line(source, "    @BeforeMethod");
        line(source, "    public void setUp() {");
        line(source, "        SHAFT.Properties.healing.set()");
        line(source, "                .strategy(\"shaft-heal\")");
        line(source, "                .historyPath(\"" + javaString(healingHistoryPath.toString()) + "\")");
        line(source, "                .aiTrigger(\"below-threshold\")");
        line(source, "                .ladderBudgetSeconds(60);");
        if (!playwrightBackend) {
            line(source, "        driver = new SHAFT.GUI.WebDriver(DriverFactory.DriverType."
                    + driverType(session.browser().browserName()) + ");");
        } else {
            line(source, "        SHAFT.Properties.playwright.set().browserName(\""
                    + javaString(playwrightBrowserName(session.browser().browserName())) + "\");");
            line(source, "        driver = new SHAFT.GUI.Playwright();");
        }
        line(source, "        testData = new SHAFT.TestData.JSON(\"" + javaString(dataFileName(className)) + "\");");
        if (!session.events().isEmpty()) {
            line(source, "        windows.put(\""
                    + javaString(session.events().getFirst().context().page().logicalWindowId())
                    + "\", " + currentWindowHandleExpression() + ");");
        }
        line(source, "    }");
        line(source, "");
    }

    private static void renderFlowsAndSupportMethods(
            StringBuilder source,
            List<FlowSegment> flows,
            List<TargetPlan> targets,
            DataPlan data,
            boolean playwrightBackend,
            boolean fallbackReplay,
            Set<Long> optionalGuardSequences,
            Map<Long, List<Checkpoint>> checkpoints,
            Map<Long, List<CaptureEnrichmentPreview.AssertionSuggestion>> assertions,
            Map<Long, CaptureEvent> eventsBySequence) {
        for (FlowSegment flow : flows) {
            line(source, "    private void " + flow.methodName() + "() throws Exception {");
            for (CaptureEvent event : flow.events()) {
                renderEventWithAnnotations(source, event, targets, data, playwrightBackend, fallbackReplay,
                        optionalGuardSequences, checkpoints, assertions, eventsBySequence);
            }
            line(source, "    }");
            line(source, "");
        }
        line(source, "    private String requiredData(String key) {");
        line(source, "        String value = testData.getTestData(\"values.\" + key);");
        line(source, "        if (value == null) {");
        line(source, "            throw new IllegalStateException(\"Missing generated test data: \" + key);");
        line(source, "        }");
        line(source, "        return value;");
        line(source, "    }");
        line(source, "");
        line(source, "    private String requiredEnvironment(String name) {");
        line(source, "        String value = System.getenv(name);");
        line(source, "        if (value == null || value.isBlank()) {");
        line(source, "            throw new IllegalStateException(\"Missing required environment variable: \" + name);");
        line(source, "        }");
        line(source, "        return value;");
        line(source, "    }");
        line(source, "");
        if (fallbackReplay) {
            renderFallbackHelper(source);
        }
        line(source, "    @AfterMethod(alwaysRun = true)");
        line(source, "    public void tearDown() {");
        line(source, "        if (driver != null) {");
        line(source, "            driver.quit();");
        line(source, "        }");
        line(source, "    }");
        line(source, "}");
    }

    static boolean hasFallbackTargets(List<TargetPlan> targets) {
        return targets.stream().anyMatch(target -> !target.selection().alternatives().isEmpty());
    }

    private static long fallbackLocatorCount(List<TargetPlan> targets) {
        return targets.stream()
                .filter(target -> !target.selection().alternatives().isEmpty())
                .count();
    }

    private static boolean authenticatedStorageReuse(CaptureSession session) {
        JsonNode value = session.extensions().get("authenticatedStorageReuse");
        return value != null && !value.isNull() && "true".equalsIgnoreCase(value.asText());
    }

    private static String storageStatePathPlaceholder(CaptureSession session) {
        JsonNode value = session.extensions().get("storageStatePathPlaceholder");
        if (value == null || value.isNull() || value.asText().isBlank()) {
            return "${shaft.storageStatePath}";
        }
        return value.asText();
    }

    private static String sessionGoal(CaptureSession session) {
        JsonNode value = session.extensions().get("sessionGoal");
        return value == null ? "" : value.asText("").trim();
    }

    private static void renderFallbackHelper(StringBuilder source) {
        line(source, "    private By captureReplayLocator(By primary, By... alternatives) {");
        line(source, "        if (driver.element().getElementsCount(primary) > 0) {");
        line(source, "            return primary;");
        line(source, "        }");
        line(source, "        for (By alternative : alternatives) {");
        line(source, "            if (driver.element().getElementsCount(alternative) > 0) {");
        line(source, "                return alternative;");
        line(source, "            }");
        line(source, "        }");
        line(source, "        return primary;");
        line(source, "    }");
        line(source, "");
    }

    private static void renderEventWithAnnotations(
            StringBuilder source,
            CaptureEvent event,
            List<TargetPlan> targets,
            DataPlan data,
            boolean playwrightBackend,
            boolean fallbackReplay,
            Set<Long> optionalGuardSequences,
            Map<Long, List<Checkpoint>> checkpoints,
            Map<Long, List<CaptureEnrichmentPreview.AssertionSuggestion>> assertions,
            Map<Long, CaptureEvent> eventsBySequence) {
        String userDescription = extensionText(event.context(), "userDescription");
        if (!userDescription.isBlank()) {
            line(source, "        // Captured step: " + safeComment(userDescription));
        }
        target(event).filter(target -> isXpathFallbackSelection(target, targets)).ifPresent(ignored ->
                line(source, "        // SHAFT: no verified ARIA role, using recorded XPath"));
        if (optionalGuardSequences.contains(event.context().sequence())
                && event instanceof CaptureEvent.ClickEvent value) {
            renderOptionalGuardedClick(source, value, targets, fallbackReplay);
        } else {
            renderEvent(source, event, targets, data, playwrightBackend, fallbackReplay);
        }
        for (Checkpoint checkpoint : checkpoints.getOrDefault(event.context().sequence(), List.of())) {
            if (!flowBoundary(checkpoint)) {
                String description = checkpoint.description().isBlank()
                        ? ""
                        : " " + safeComment(checkpoint.description());
                line(source, "        // Recorded checkpoint " + safeComment(checkpoint.id())
                        + " (" + checkpoint.kind() + ")." + description);
            }
        }
        for (CaptureEnrichmentPreview.AssertionSuggestion assertion :
                assertions.getOrDefault(event.context().sequence(), List.of())) {
            CaptureEvent targetEvent = eventsBySequence.get(assertion.eventSequence());
            if (targetEvent != null) {
                renderSuggestedAssertion(source, targetEvent, assertion, targets, fallbackReplay);
            }
        }
    }

    private static void renderEvent(
            StringBuilder source,
            CaptureEvent event,
            List<TargetPlan> targets,
            DataPlan data,
            boolean playwrightBackend,
            boolean fallbackReplay) {
        String locator = target(event)
                .map(target -> locatorReference(target, targets, fallbackReplay))
                .orElse("");
        if (!renderElementEvent(source, event, locator, data)) {
            renderBrowserOrAssertionEvent(source, event, locator, data, playwrightBackend);
        }
    }

    private static boolean renderElementEvent(
            StringBuilder source, CaptureEvent event, String locator, DataPlan data) {
        return switch (event) {
            case CaptureEvent.ClickEvent value -> {
                line(source, "        driver.element()."
                        + (value.clickCount() == 2 ? "doubleClick" : "click") + "(" + locator + ");");
                yield true;
            }
            case CaptureEvent.TypeEvent value -> {
                line(source, "        driver.element()."
                        + (isSecret(value.value()) ? "typeSecure" : "type")
                        + "(" + locator + ", " + dataExpression(value.value(), data) + ");");
                yield true;
            }
            case CaptureEvent.ClearEvent ignored -> {
                line(source, "        driver.element().clear(" + locator + ");");
                yield true;
            }
            default -> renderSecondaryElementEvent(source, event, locator, data);
        };
    }

    private static boolean renderSecondaryElementEvent(
            StringBuilder source, CaptureEvent event, String locator, DataPlan data) {
        return switch (event) {
            case CaptureEvent.SelectEvent value -> {
                line(source, "        driver.element().select(" + locator + ", "
                        + dataExpression(value.value(), data) + ");");
                yield true;
            }
            case CaptureEvent.ToggleEvent ignored -> {
                line(source, "        driver.element().click(" + locator + ");");
                yield true;
            }
            case CaptureEvent.UploadEvent value -> {
                line(source, "        driver.element().typeFileLocationForUpload(" + locator + ", "
                        + dataExpression(value.file(), data) + ");");
                yield true;
            }
            case CaptureEvent.KeyboardEvent value -> {
                renderKeyboardEvent(source, value, locator);
                yield true;
            }
            default -> false;
        };
    }

    private static void renderKeyboardEvent(
            StringBuilder source, CaptureEvent.KeyboardEvent value, String locator) {
        if (value.target() == null) {
            line(source, "        // Global keyboard shortcut omitted by SHAFT-only codegen.");
        } else if (containsNonTextKey(value.keys())) {
            line(source, "        // Targeted keyboard shortcut omitted by SHAFT-only codegen.");
        } else {
            line(source, "        driver.element().typeAppend(" + locator + ", "
                    + keyboardTextExpression(value.keys()) + ");");
        }
    }

    private static void renderBrowserOrAssertionEvent(
            StringBuilder source,
            CaptureEvent event,
            String locator,
            DataPlan data,
            boolean playwrightBackend) {
        if (event instanceof CaptureEvent.NavigationEvent value) {
            String statement = switch (value.action()) {
                case OPEN -> "driver.browser().navigateToURL(\"" + javaString(value.targetUrl()) + "\");";
                case BACK -> "driver.browser().navigateBack();";
                case FORWARD -> "driver.browser().navigateForward();";
                case REFRESH -> "driver.browser().refreshCurrentPage();";
            };
            line(source, "        " + statement);
        } else if (event instanceof CaptureEvent.WindowEvent value) {
            renderWindow(source, value);
        } else if (event instanceof CaptureEvent.FrameEvent value) {
            renderFrame(source, value, locator);
        } else if (event instanceof CaptureEvent.AlertEvent value) {
            renderAlert(source, value, data);
        } else if (event instanceof CaptureEvent.WaitEvent value) {
            renderWait(source, value, locator, data, playwrightBackend);
        } else if (event instanceof CaptureEvent.VerificationEvent value) {
            renderVerification(source, value.verification(), Optional.ofNullable(value.expected()),
                    value.negated(), value.context(), locator, Optional.of(data));
        }
    }

    private static void renderFrame(StringBuilder source, CaptureEvent.FrameEvent value, String locator) {
        if (value.action() == CaptureEvent.FrameAction.TOP) {
            line(source, "        driver.element().switchToDefaultContent();");
        } else if (value.action() == CaptureEvent.FrameAction.EXIT) {
            line(source, "        driver.element().switchToParentFrame();");
        } else if (value.target() != null) {
            line(source, "        driver.element().switchToIframe(" + locator + ");");
        } else {
            line(source, "        driver.element().switchToIframe(SHAFT.GUI.Locator.hasAnyTagName().hasId(\""
                    + javaString(value.logicalFrameId()) + "\").build());");
        }
    }

    private static void renderOptionalGuardedClick(
            StringBuilder source,
            CaptureEvent.ClickEvent value,
            List<TargetPlan> targets,
            boolean fallbackReplay) {
        String locator = locatorReference(value.target(), targets, fallbackReplay);
        line(source, "        if (driver.element().getElementsCount(" + locator + ") > 0) {");
        line(source, "            driver.element()."
                + (value.clickCount() == 2 ? "doubleClick" : "click")
                + "(" + locator + ");");
        line(source, "        }");
    }

    private static void renderWindow(StringBuilder source, CaptureEvent.WindowEvent value) {
        switch (value.action()) {
            case OPEN_TAB, OPEN_WINDOW -> {
                line(source, "        driver.browser()."
                        + (value.action() == CaptureEvent.WindowAction.OPEN_TAB ? "openNewTab" : "openNewWindow")
                        + "(\"about:blank\");");
                line(source, "        windows.put(\"" + javaString(value.logicalWindowId())
                        + "\", " + currentWindowHandleExpression() + ");");
            }
            case SWITCH -> line(source, "        driver.browser().switchToWindow(windows.get(\""
                    + javaString(value.logicalWindowId()) + "\"));");
            case CLOSE -> line(source, "        driver.browser().closeCurrentWindow();");
        }
    }

    private static void renderAlert(StringBuilder source, CaptureEvent.AlertEvent value, DataPlan data) {
        switch (value.action()) {
            case ACCEPT -> line(source, "        driver.browser().acceptAlert();");
            case DISMISS -> line(source, "        driver.browser().dismissAlert();");
            case TYPE -> line(source, "        driver.browser().typeIntoPromptAlert("
                    + dataExpression(value.text(), data) + ");");
            case VERIFY_TEXT -> line(source, "        driver.browser().assertThat().alertText().isEqualTo("
                    + dataExpression(value.text(), data) + ");");
        }
    }

    private static void renderWait(
            StringBuilder source,
            CaptureEvent.WaitEvent value,
            String locator,
            DataPlan data,
            boolean playwrightBackend) {
        if (playwrightBackend) {
            renderPlaywrightWait(source, value, locator, data);
            return;
        }
        switch (value.condition()) {
            case ELEMENT_PRESENT -> line(source, "        driver.element().assertThat(" + locator + ").exists();");
            case ELEMENT_VISIBLE -> line(source, "        driver.element().assertThat(" + locator + ").isVisible();");
            case ELEMENT_CLICKABLE -> {
                line(source, "        driver.element().assertThat(" + locator + ").isVisible();");
                line(source, "        driver.element().assertThat(" + locator + ").isEnabled();");
            }
            case ELEMENT_ABSENT -> line(source, "        driver.element().assertThat(" + locator + ").doesNotExist();");
            case URL_CONTAINS -> nativeAssertion(source, "driver.browser().assertThat().url()",
                    "contains", dataExpression(value.expected(), data));
            case TITLE_CONTAINS -> nativeAssertion(source, "driver.browser().assertThat().title()",
                    "contains", dataExpression(value.expected(), data));
            case DOCUMENT_READY, FIXED_DURATION -> line(source, "        driver.browser().waitForLazyLoading();");
        }
    }

    private static void renderPlaywrightWait(
            StringBuilder source, CaptureEvent.WaitEvent value, String locator, DataPlan data) {
        switch (value.condition()) {
            case ELEMENT_PRESENT, ELEMENT_VISIBLE, ELEMENT_CLICKABLE ->
                    line(source, "        driver.element().assertThat(" + locator + ").isVisible();");
            case ELEMENT_ABSENT ->
                    line(source, "        driver.element().assertThat(" + locator + ").doesNotExist();");
            case URL_CONTAINS -> nativeAssertion(source, "driver.browser().assertThat().url()",
                    "contains", dataExpression(value.expected(), data));
            case TITLE_CONTAINS -> nativeAssertion(source, "driver.browser().assertThat().title()",
                    "contains", dataExpression(value.expected(), data));
            case DOCUMENT_READY, FIXED_DURATION -> line(source, "        driver.browser().waitForLazyLoading();");
        }
    }

    private static void renderVerification(
            StringBuilder source,
            CaptureEvent.VerificationKind verification,
            Optional<ExternalTestDataReference> expected,
            boolean negated,
            EventContext context,
            String locator,
            Optional<DataPlan> data) {
        if (renderElementStateVerification(source, verification, negated, locator)) {
            return;
        }
        if (renderBrowserAssertion(source, verification, expected, negated, data)) {
            return;
        }
        Optional<String> assertionMethod = elementValueMethod(verification, negated);
        if (assertionMethod.isPresent()) {
            String targetExpr = elementValueBuilder(verification, context, locator);
            nativeAssertion(source, targetExpr, assertionMethod.get(), dataExpression(expected, data));
            return;
        }
        if (verification == CaptureEvent.VerificationKind.ELEMENT_IMAGE_MATCHES) {
            line(source, "        driver.element().assertThat(" + locator + ")."
                    + (negated ? "doesNotMatchReferenceImage" : "matchesReferenceImage") + "();");
        } else if (verification == CaptureEvent.VerificationKind.ARIA_SNAPSHOT_MATCHES) {
            line(source, "        driver.element().assertThat(" + locator
                    + ").matchesAriaSnapshot(" + dataExpression(expected, data) + ");");
        } else if (verification == CaptureEvent.VerificationKind.SCREENSHOT_MATCHES) {
            line(source, "        driver.element().assertThat(" + locator + ").matchesScreenshot();");
        }
    }

    private static boolean renderElementStateVerification(
            StringBuilder source,
            CaptureEvent.VerificationKind verification,
            boolean negated,
            String locator) {
        String method = switch (verification) {
            case ELEMENT_PRESENT -> negated ? "doesNotExist" : "exists";
            case ELEMENT_VISIBLE -> negated ? "isHidden" : "isVisible";
            case ELEMENT_ENABLED -> negated ? "isDisabled" : "isEnabled";
            case ELEMENT_SELECTED -> negated ? "isNotSelected" : "isSelected";
            default -> null;
        };
        if (method == null) {
            return false;
        }
        line(source, "        driver.element().assertThat(" + locator + ")." + method + "();");
        return true;
    }

    private static boolean renderBrowserAssertion(
            StringBuilder source,
            CaptureEvent.VerificationKind verification,
            Optional<ExternalTestDataReference> expected,
            boolean negated,
            Optional<DataPlan> data) {
        String builder = switch (verification) {
            case URL_EQUALS, URL_CONTAINS -> "driver.browser().assertThat().url()";
            case TITLE_EQUALS, TITLE_CONTAINS -> "driver.browser().assertThat().title()";
            case PAGE_TEXT_CONTAINS -> "driver.browser().assertThat().text()";
            default -> null;
        };
        if (builder == null) {
            return false;
        }
        boolean equalsCheck = verification == CaptureEvent.VerificationKind.URL_EQUALS
                || verification == CaptureEvent.VerificationKind.TITLE_EQUALS;
        String method = equalsCheck
                ? (negated ? "doesNotEqual" : "isEqualTo")
                : (negated ? "doesNotContain" : "contains");
        nativeAssertion(source, builder, method, dataExpression(expected, data));
        return true;
    }

    private static Optional<String> elementValueMethod(CaptureEvent.VerificationKind verification, boolean negated) {
        return switch (verification) {
            case TEXT_EQUALS, ATTRIBUTE_EQUALS -> Optional.of(negated ? "doesNotEqual" : "isEqualTo");
            case TEXT_CONTAINS -> Optional.of(negated ? "doesNotContain" : "contains");
            default -> Optional.empty();
        };
    }

    private static String elementValueBuilder(
            CaptureEvent.VerificationKind verification, EventContext context, String locator) {
        if (verification == CaptureEvent.VerificationKind.ATTRIBUTE_EQUALS) {
            return "driver.element().assertThat(" + locator + ").attribute(\""
                    + javaString(extensionText(context, "attributeName")) + "\")";
        }
        return "driver.element().assertThat(" + locator + ").text()";
    }

    private static void nativeAssertion(
            StringBuilder source, String builder, String comparison, String expected) {
        line(source, "        " + builder + "." + comparison + "(" + expected + ");");
    }

    private static void renderSuggestedAssertion(
            StringBuilder source,
            CaptureEvent event,
            CaptureEnrichmentPreview.AssertionSuggestion suggestion,
            List<TargetPlan> targets,
            boolean fallbackReplay) {
        Optional<ElementSnapshot> target = target(event);
        if (target.isEmpty()) {
            return;
        }
        CaptureEvent.VerificationKind verification =
                CaptureEvent.VerificationKind.valueOf(suggestion.verification());
        String locator = locatorReference(target.get(), targets, fallbackReplay);
        renderVerification(source, verification, Optional.empty(), suggestion.negated(),
                event.context(), locator, Optional.empty());
    }

    private static boolean needsByImport(List<TargetPlan> targets, boolean fallbackReplay) {
        return fallbackReplay || targets.stream().anyMatch(CaptureGeneratorRenderer::usesNativeBy);
    }

    private static boolean needsRoleImport(List<TargetPlan> targets, boolean fallbackReplay) {
        return targets.stream().anyMatch(plan ->
                tier(plan).filter(t -> t == LocatorPolicy.Tier.VERIFIED_ROLE).isPresent()
                        || (fallbackReplay && plan.selection().alternatives().stream()
                        .anyMatch(alternative -> alternative.tier().orElse(null)
                                == LocatorPolicy.Tier.VERIFIED_ROLE)));
    }

    private static Optional<LocatorPolicy.Tier> tier(TargetPlan plan) {
        return plan.selection().selected().tier();
    }

    private static boolean isXpathFallbackSelection(ElementSnapshot target, List<TargetPlan> targets) {
        return targets.stream()
                .filter(plan -> plan.logicalElementId().equals(target.logicalElementId()))
                .findFirst()
                .flatMap(CaptureGeneratorRenderer::tier)
                .filter(t -> t == LocatorPolicy.Tier.VERIFIED_XPATH)
                .isPresent();
    }

    private static boolean usesNativeBy(TargetPlan plan) {
        return tier(plan)
                .map(t -> t != LocatorPolicy.Tier.UNIQUE_ID && t != LocatorPolicy.Tier.VERIFIED_ROLE)
                .orElse(true);
    }

    private static String locatorReference(ElementSnapshot target, List<TargetPlan> targets, boolean fallbackReplay) {
        return targets.stream()
                .filter(plan -> plan.logicalElementId().equals(target.logicalElementId()))
                .findFirst()
                .map(plan -> locatorExpression(plan, fallbackReplay))
                .orElseThrow(() -> new IllegalStateException(
                        "Element " + target.logicalElementId() + " was rendered without a planned "
                                + "locator selection. This is a SHAFT codegen defect."));
    }

    private static String locatorExpression(TargetPlan plan, boolean fallbackReplay) {
        String primary = selectedPlan(plan).source();
        if (!fallbackReplay || plan.selection().alternatives().isEmpty()) {
            return primary;
        }
        String alternatives = plan.selection().alternatives().stream()
                .map(alternative -> CaptureGeneratorReportSupport.locatorExpression(
                        plan.target(), alternative.candidate()))
                .reduce((left, right) -> left + ", " + right)
                .orElse("");
        if (alternatives.isBlank()) {
            return primary;
        }
        return "captureReplayLocator(" + primary + ", " + alternatives + ")";
    }

    private static String dataExpression(ExternalTestDataReference reference, DataPlan data) {
        return dataExpression(Optional.ofNullable(reference), Optional.ofNullable(data));
    }

    private static String dataExpression(
            Optional<ExternalTestDataReference> maybeReference, Optional<DataPlan> maybeData) {
        if (maybeReference.isEmpty() || maybeData.isEmpty()) {
            return "\"\"";
        }
        ExternalTestDataReference reference = maybeReference.get();
        DataPlan data = maybeData.get();
        return switch (reference.source()) {
            case JSON -> "requiredData(\""
                    + javaString(Objects.requireNonNullElse(data.keys().get(reference.id()), "")) + "\")";
            case ENVIRONMENT, SECRET_PROVIDER -> "requiredEnvironment(\""
                    + javaString(Objects.requireNonNullElse(data.environment().get(reference.id()), "")) + "\")";
            case FILE_FIXTURE -> "Path.of(\"src/test/resources/"
                    + javaString(reference.relativePath()) + "\").toString()";
        };
    }

    private static String keyboardTextExpression(List<String> values) {
        StringBuilder text = new StringBuilder();
        for (String value : values) {
            text.append(keyboardText(value));
        }
        return "\"" + javaString(text.toString()) + "\"";
    }

    private static boolean containsNonTextKey(List<String> values) {
        return values.stream().anyMatch(CaptureGeneratorRenderer::nonTextKey);
    }

    private static boolean nonTextKey(String value) {
        String normalized = value == null ? "" : value.trim().toUpperCase(Locale.ROOT);
        return Set.of("NULL", "CANCEL", "HELP", "BACK_SPACE", "CLEAR", "SHIFT", "CONTROL", "ALT",
                "PAUSE", "ESCAPE", "PAGE_UP", "PAGE_DOWN", "END", "HOME", "ARROW_LEFT", "LEFT",
                "ARROW_UP", "UP", "ARROW_RIGHT", "RIGHT", "ARROW_DOWN", "DOWN", "INSERT", "DELETE",
                "NUMPAD0", "NUMPAD1", "NUMPAD2", "NUMPAD3", "NUMPAD4", "NUMPAD5", "NUMPAD6",
                "NUMPAD7", "NUMPAD8", "NUMPAD9", "F1", "F2", "F3", "F4", "F5", "F6", "F7",
                "F8", "F9", "F10", "F11", "F12", "META", "COMMAND", "ZENKAKU_HANKAKU")
                .contains(normalized);
    }

    private static String keyboardText(String value) {
        String normalized = value == null ? "" : value.trim().toUpperCase(Locale.ROOT);
        return switch (normalized) {
            case "ENTER", "RETURN" -> "\n";
            case "TAB" -> "\t";
            case "SPACE" -> " ";
            default -> value == null ? "" : value;
        };
    }

    private static Map<Long, List<Checkpoint>> checkpoints(List<Checkpoint> checkpoints) {
        Map<Long, List<Checkpoint>> result = new TreeMap<>();
        checkpoints.forEach(checkpoint ->
                result.computeIfAbsent(checkpoint.sequence(), ignored -> new ArrayList<>()).add(checkpoint));
        return result;
    }

    private static List<FlowSegment> flowSegments(
            List<Checkpoint> checkpoints, List<CaptureEvent> events, String testMethodName) {
        List<FlowSegment> flows = new ArrayList<>();
        Set<String> usedNames = new HashSet<>(Set.of(
                testMethodName, "setUp", "tearDown", "requiredData", "requiredEnvironment",
                "captureReplayLocator", "matchesCaptureTarget"));
        Checkpoint open = null;
        for (Checkpoint checkpoint : checkpoints) {
            if (checkpoint.kind() == Checkpoint.CheckpointKind.FLOW_START) {
                open = checkpoint;
            } else if (checkpoint.kind() == Checkpoint.CheckpointKind.FLOW_END && open != null) {
                Checkpoint start = open;
                List<CaptureEvent> flowEvents = events.stream()
                        .filter(event -> event.context().sequence() > start.sequence())
                        .filter(event -> event.context().sequence() <= checkpoint.sequence())
                        .toList();
                if (!flowEvents.isEmpty()) {
                    String name = open.description().isBlank() ? "captured flow" : open.description();
                    flows.add(new FlowSegment(uniqueFlowMethodName(name, usedNames), flowEvents));
                }
                open = null;
            }
        }
        return List.copyOf(flows);
    }

    private static Map<Long, FlowSegment> flowsByFirstSequence(List<FlowSegment> flows) {
        Map<Long, FlowSegment> result = new HashMap<>();
        flows.forEach(flow -> result.put(flow.events().getFirst().context().sequence(), flow));
        return result;
    }

    private static Set<Long> flowEventSequences(List<FlowSegment> flows) {
        Set<Long> result = new HashSet<>();
        flows.forEach(flow -> flow.events().forEach(event -> result.add(event.context().sequence())));
        return result;
    }

    private static boolean flowBoundary(Checkpoint checkpoint) {
        return checkpoint.kind() == Checkpoint.CheckpointKind.FLOW_START
                || checkpoint.kind() == Checkpoint.CheckpointKind.FLOW_END;
    }

    private static String uniqueFlowMethodName(String name, Set<String> used) {
        String base = javaMethodName(name);
        String candidate = base;
        int suffix = 2;
        while (!used.add(candidate)) {
            candidate = base + suffix++;
        }
        return candidate;
    }

    private static Map<Long, List<CaptureEnrichmentPreview.AssertionSuggestion>> extraAssertions(
            List<CaptureEnrichmentPreview.AssertionSuggestion> assertions) {
        Map<Long, List<CaptureEnrichmentPreview.AssertionSuggestion>> result = new TreeMap<>();
        assertions.stream()
                .sorted(Comparator.comparingLong(CaptureEnrichmentPreview.AssertionSuggestion::eventSequence)
                        .thenComparing(CaptureEnrichmentPreview.AssertionSuggestion::verification))
                .forEach(assertion -> result.computeIfAbsent(
                        assertion.eventSequence(), ignored -> new ArrayList<>()).add(assertion));
        return result;
    }

    private static String driverType(String browserName) {
        return "edge".equalsIgnoreCase(browserName) ? "EDGE" : "CHROME";
    }

    private static String playwrightBrowserName(String browserName) {
        String normalized = browserName == null || browserName.isBlank() ? "chromium" : browserName.toLowerCase(Locale.ROOT);
        return "edge".equals(normalized) ? "chromium" : normalized;
    }

    private static String currentWindowHandleExpression() {
        return "driver.browser().getWindowHandle()";
    }
}
