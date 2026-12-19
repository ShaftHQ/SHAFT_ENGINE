package com.shaft.gui.playwright.validation;

import com.shaft.properties.internal.Properties;
import com.microsoft.playwright.Locator;
import com.microsoft.playwright.Page;
import com.microsoft.playwright.BrowserContext;
import com.microsoft.playwright.TimeoutError;
import com.microsoft.playwright.assertions.LocatorAssertions;
import com.microsoft.playwright.assertions.PageAssertions;
import com.microsoft.playwright.assertions.PlaywrightAssertions;
import com.shaft.gui.driver.ElementRectangle;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.gui.internal.aria.AriaSnapshotHelper;
import com.shaft.gui.internal.image.ImageProcessingActions;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.internal.image.VisualProcessingProvider;
import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.tools.io.internal.TraceEventRecorder;
import com.shaft.tools.io.internal.BrowserPerformanceExecutionReport;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.ProgressBarLogger;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.internal.ValidationsBuilder;
import com.shaft.validation.internal.ValidationsExecutor;
import com.shaft.validation.internal.ValidationsHelper;
import io.qameta.allure.Allure;
import com.shaft.tools.io.internal.AllureAttachments;
import io.qameta.allure.Step;
import io.qameta.allure.model.Parameter;
import org.apache.logging.log4j.Level;
import org.jspecify.annotations.Nullable;
import org.json.JSONException;
import org.json.JSONObject;

import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.BooleanSupplier;
import java.util.function.Supplier;
import java.util.regex.Pattern;

final class PlaywrightValidationsExecutor extends ValidationsExecutor {
    record NativeValidationSpec(
            ValidationEnums.ValidationCategory validationCategory,
            PlaywrightSession session,
            Locator locator,
            String locatorDescription,
            String validationMethod,
            ValidationEnums.ValidationType validationType,
            ValidationEnums.VisualValidationEngine visualValidationEngine,
            ValidationEnums.ValidationComparisonType validationComparisonType,
            Object expectedValue,
            String elementAttribute,
            String elementCssProperty,
            String browserAttribute,
            Supplier<Object> browserValueReader,
            String browserValueName,
            StringBuilder reportMessageBuilder,
            String ariaSnapshotFileName) {
    }

    record VisualValidationSpec(
            ValidationEnums.ValidationCategory validationCategory,
            PlaywrightSession session,
            Locator locator,
            String locatorDescription,
            boolean pageLevel,
            StringBuilder reportMessageBuilder,
            Integer maxDiffPixels,
            Double maxDiffPixelRatio,
            List<Locator> maskLocators) {
    }

    private static final String VISUAL_COMPARISON_ATTACHMENT_NAME = "Visual Comparison";
    private final ValidationEnums.ValidationCategory validationCategory;
    private final PlaywrightSession session;
    private final Locator locator;
    private final String locatorDescription;
    private final ValidationEnums.ValidationType validationType;
    private final String validationMethod;
    private final ValidationEnums.VisualValidationEngine visualValidationEngine;
    private final String elementAttribute;
    private final String elementCssProperty;
    private final String browserAttribute;
    private final Supplier<Object> browserValueReader;
    private final String browserValueName;
    private final ValidationEnums.ValidationComparisonType validationComparisonType;
    private final Object expectedValue;
    private final StringBuilder reportMessageBuilder;
    private final Integer maxDiffPixels;
    private final Double maxDiffPixelRatio;
    private final List<Locator> maskLocators;
    private final String ariaSnapshotFileName;
    private String validationCategoryString;
    private String customReportMessage = "";
    private boolean suppliedCustomReportMessage;

    PlaywrightValidationsExecutor(NativeValidationSpec spec) {
        super(new SeedBuilder(spec.validationCategory()));
        this.validationCategory = spec.validationCategory();
        this.session = spec.session();
        this.locator = spec.locator();
        this.locatorDescription = spec.locatorDescription();
        this.validationMethod = spec.validationMethod();
        this.validationType = spec.validationType();
        this.visualValidationEngine = spec.visualValidationEngine();
        this.validationComparisonType = spec.validationComparisonType();
        this.expectedValue = spec.expectedValue();
        this.elementAttribute = spec.elementAttribute();
        this.elementCssProperty = spec.elementCssProperty();
        this.browserAttribute = spec.browserAttribute();
        this.browserValueReader = spec.browserValueReader();
        this.browserValueName = spec.browserValueName();
        this.reportMessageBuilder = spec.reportMessageBuilder();
        this.maxDiffPixels = null;
        this.maxDiffPixelRatio = null;
        this.maskLocators = List.of();
        this.ariaSnapshotFileName = spec.ariaSnapshotFileName();
    }

    PlaywrightValidationsExecutor(VisualValidationSpec spec) {
        super(new SeedBuilder(spec.validationCategory()));
        this.validationCategory = spec.validationCategory();
        this.session = spec.session();
        this.locator = spec.locator();
        this.locatorDescription = spec.locatorDescription();
        this.validationMethod = spec.pageLevel() ? "pageMatchesScreenshot" : "elementMatchesScreenshot";
        this.validationType = ValidationEnums.ValidationType.POSITIVE;
        this.visualValidationEngine = null;
        this.validationComparisonType = null;
        this.expectedValue = null;
        this.elementAttribute = null;
        this.elementCssProperty = null;
        this.browserAttribute = null;
        this.browserValueReader = null;
        this.browserValueName = null;
        this.reportMessageBuilder = spec.reportMessageBuilder();
        this.maxDiffPixels = spec.maxDiffPixels();
        this.maxDiffPixelRatio = spec.maxDiffPixelRatio();
        this.maskLocators = spec.maskLocators();
        this.ariaSnapshotFileName = null;
    }

    @Override
    public ValidationsExecutor withCustomReportMessage(String customReportMessage) {
        this.customReportMessage = customReportMessage == null ? "" : customReportMessage;
        this.suppliedCustomReportMessage = customReportMessage != null && !customReportMessage.isBlank();
        return settleUnlessChained();
    }

    @Override
    public void perform() {
        runDeferredNow();
    }

    @Override
    public void internalPerform() {
        boolean generatedCustomReportMessage = false;
        if (customReportMessage.isBlank()) {
            customReportMessage = generatedReportMessage();
            generatedCustomReportMessage = true;
        }
        validationCategoryString = validationCategory == ValidationEnums.ValidationCategory.HARD_ASSERT ? "Assert" : "Verify";
        ReportManager.logDiscrete(validationCategoryString + " that " + customReportMessage);
        String progressTaskName = validationCategoryString.equals("Assert") ? "Asserting..." : "Verifying...";
        long start = System.nanoTime();
        try {
            try (ProgressBarLogger ignored = new ProgressBarLogger(progressTaskName)) {
                performPlaywrightValidation();
            }
        } finally {
            BrowserPerformanceExecutionReport.recordBrowserAction(
                    "playwright.validation." + validationMethod,
                    System.nanoTime() - start);
            if (generatedCustomReportMessage) {
                customReportMessage = "";
            }
        }
    }

    private String generatedReportMessage() {
        if ("browserAttributeEquals".equals(validationMethod)
                && browserAttribute != null
                && List.of("pagesource", "windowsource", "source")
                .contains(browserAttribute.toLowerCase(Locale.ROOT))) {
            return "the browser page source payload matches the requested comparison.";
        }
        return reportMessageBuilder.toString();
    }

    @Step("{this.validationCategoryString} that {this.customReportMessage}")
    private void performPlaywrightValidation() {
        long validationStartTime = System.currentTimeMillis();
        Outcome outcome = evaluate();
        updateAllureParameters(outcome.parameters());
        reportValidationState(outcome, validationStartTime);
    }

    private Outcome evaluate() {
        if ("elementMatches".equals(validationMethod)) {
            return evaluateElementMatches();
        }
        if ("elementMatchesScreenshot".equals(validationMethod) || "pageMatchesScreenshot".equals(validationMethod)) {
            return evaluateMatchesScreenshot();
        }
        if ("elementAriaSnapshotMatches".equals(validationMethod)) {
            return evaluateAriaSnapshot();
        }
        Object reportedExpected = expectedValue;
        Supplier<Object> actualSupplier = this::readActual;
        Runnable assertion = createPlaywrightAssertion();
        if (assertion != null) {
            return runPlaywrightAssertion(assertion, actualSupplier, reportedExpected);
        }
        if (isFocusedElementValue()) {
            return pollFocusedElementValue(actualSupplier, reportedExpected);
        }
        if (isFocusedBrowserValue()) {
            return pollFocusedBrowserValue(reportedExpected);
        }
        Object actual = safelyRead(actualSupplier);
        return new Outcome(compare(reportedExpected, actual), reportedExpected, actual,
                commonParameters(reportedExpected, actual), List.of());
    }

    private Runnable createPlaywrightAssertion() {
        return switch (validationMethod) {
            case "elementExists" -> () -> locatorAssertions().isAttached();
            case "elementSelected" -> () -> locatorAssertions().hasJSProperty("selected", true);
            case "elementChecked" -> () -> locatorAssertions().isChecked();
            case "elementVisible" -> () -> locatorAssertions().isVisible();
            case "elementEnabled" -> () -> locatorAssertions().isEnabled();
            case "elementAttributeEquals", "elementDomAttributeEquals" -> elementAttributeAssertion();
            case "elementDomPropertyEquals", "elementPropertyEquals" -> elementPropertyAssertion();
            case "elementCssPropertyEquals" -> elementCssAssertion();
            case "elementCountEquals" -> exactNativeCountExpectation()
                    .map(count -> (Runnable) () -> locatorAssertions().hasCount(count))
                    .orElse(null);
            case "elementAccessibleNameEquals" -> validationType == ValidationEnums.ValidationType.POSITIVE
                    && validationComparisonType == ValidationEnums.ValidationComparisonType.EQUALS
                    && expectedValue instanceof String expectedName
                    ? () -> locatorAssertions().hasAccessibleName(expectedName)
                    : null;
            case "browserAttributeEquals" -> browserAssertion();
            default -> null;
        };
    }

    private Runnable elementAttributeAssertion() {
        if ("text".equalsIgnoreCase(elementAttribute)) {
            return textAssertion(locator);
        }
        if (expectedValue == null) {
            return null;
        }
        return switch (validationComparisonType) {
            case EQUALS -> () -> locatorAssertions().hasAttribute(elementAttribute, String.valueOf(expectedValue));
            case CONTAINS -> () -> locatorAssertions().hasAttribute(elementAttribute, containsPattern(expectedValue));
            case MATCHES -> () -> locatorAssertions().hasAttribute(elementAttribute, Pattern.compile(String.valueOf(expectedValue)));
            case CASE_INSENSITIVE -> () -> locatorAssertions().hasAttribute(elementAttribute, equalsIgnoreCasePattern(expectedValue));
        };
    }

    private Runnable elementPropertyAssertion() {
        if (validationComparisonType != ValidationEnums.ValidationComparisonType.EQUALS) {
            return null;
        }
        return () -> locatorAssertions().hasJSProperty(elementAttribute, expectedValue);
    }

    private Runnable elementCssAssertion() {
        if (expectedValue == null) {
            return null;
        }
        return switch (validationComparisonType) {
            case EQUALS -> () -> locatorAssertions().hasCSS(elementCssProperty, String.valueOf(expectedValue));
            case CONTAINS -> () -> locatorAssertions().hasCSS(elementCssProperty, containsPattern(expectedValue));
            case MATCHES -> () -> locatorAssertions().hasCSS(elementCssProperty, Pattern.compile(String.valueOf(expectedValue)));
            case CASE_INSENSITIVE -> () -> locatorAssertions().hasCSS(elementCssProperty, equalsIgnoreCasePattern(expectedValue));
        };
    }

    private Runnable browserAssertion() {
        String normalizedAttribute = browserAttribute.toLowerCase(Locale.ROOT);
        return switch (normalizedAttribute) {
            case "currenturl", "pageurl", "windowurl", "url" -> pageAssertion(true);
            case "title", "windowtitle", "pagetitle" -> pageAssertion(false);
            case "text", "pagetext", "windowtext" -> textAssertion(session.page().locator("body"));
            default -> null;
        };
    }

    private Runnable pageAssertion(boolean url) {
        if (expectedValue == null) {
            return null;
        }
        PageAssertions assertions = pageAssertions();
        return switch (validationComparisonType) {
            case EQUALS -> () -> {
                if (url) {
                    assertions.hasURL(String.valueOf(expectedValue));
                } else {
                    assertions.hasTitle(String.valueOf(expectedValue));
                }
            };
            case CONTAINS -> () -> {
                Pattern pattern = containsPattern(expectedValue);
                if (url) {
                    assertions.hasURL(pattern);
                } else {
                    assertions.hasTitle(pattern);
                }
            };
            case MATCHES -> () -> {
                Pattern pattern = Pattern.compile(String.valueOf(expectedValue));
                if (url) {
                    assertions.hasURL(pattern);
                } else {
                    assertions.hasTitle(pattern);
                }
            };
            case CASE_INSENSITIVE -> () -> {
                Pattern pattern = equalsIgnoreCasePattern(expectedValue);
                if (url) {
                    assertions.hasURL(pattern);
                } else {
                    assertions.hasTitle(pattern);
                }
            };
        };
    }

    private Runnable textAssertion(Locator textLocator) {
        if (expectedValue == null || "textTrimmed".equalsIgnoreCase(elementAttribute)) {
            return null;
        }
        return switch (validationComparisonType) {
            case EQUALS -> () -> locatorAssertions(textLocator).hasText(String.valueOf(expectedValue));
            case CONTAINS -> () -> locatorAssertions(textLocator).containsText(String.valueOf(expectedValue));
            case MATCHES -> () -> locatorAssertions(textLocator).hasText(Pattern.compile(String.valueOf(expectedValue)));
            case CASE_INSENSITIVE -> () -> locatorAssertions(textLocator).hasText(equalsIgnoreCasePattern(expectedValue));
        };
    }

    private Outcome runPlaywrightAssertion(Runnable assertion, Supplier<Object> actualSupplier, Object reportedExpected) {
        boolean passed = true;
        try {
            assertion.run();
        } catch (AssertionError | RuntimeException e) {
            passed = false;
        }
        Object actual = safelyRead(actualSupplier);
        return new Outcome(passed, reportedExpected, actual, commonParameters(reportedExpected, actual), List.of());
    }

    private Outcome evaluateElementMatches() {
        boolean expected = validationType.getValue();
        List<List<Object>> visualAttachments = new ArrayList<>();
        byte[] referenceImage = ImageProcessingActions.getReferenceImage(locatorDescription);
        boolean hasReferenceImage = referenceImage != null && referenceImage.length > 0;

        byte[] elementScreenshot = locator.screenshot();
        Boolean actualResult = ImageProcessingActions.compareAgainstBaseline(locatorDescription, elementScreenshot,
                ImageProcessingActions.VisualValidationEngine.valueOf(visualValidationEngine.name()));

        byte[] shutterbugDifferencesImage = new byte[0];
        if (visualValidationEngine.equals(ValidationEnums.VisualValidationEngine.EXACT_SHUTTERBUG)
                && !Boolean.TRUE.equals(actualResult)) {
            shutterbugDifferencesImage = ImageProcessingActions.getShutterbugDifferencesImage(locatorDescription);
        }

        boolean visualComparisonAttached = hasReferenceImage
                && attachVisualComparison(referenceImage, elementScreenshot, shutterbugDifferencesImage);
        boolean actual = Boolean.TRUE.equals(actualResult);
        return new Outcome(expected == actual, expected, actual, commonParameters(expected, actual),
                visualAttachments, visualComparisonAttached);
    }

    private Outcome evaluateMatchesScreenshot() {
        boolean pageLevel = "pageMatchesScreenshot".equals(validationMethod);
        byte[] actualScreenshot = pageLevel
                ? session.page().screenshot(new Page.ScreenshotOptions().setFullPage(true))
                : locator.screenshot();

        String baselineKey = pageLevel ? "page_" + ReportManagerHelper.getCallingMethodFullName() : locatorDescription;
        byte[] baselineImage = ImageProcessingActions.getReferenceImage(baselineKey);
        List<int[]> maskRects = resolveMaskRects();

        VisualProcessingProvider.ScreenshotComparisonResult comparisonResult = ImageProcessingActions
                .compareScreenshotAgainstBaseline(baselineKey, actualScreenshot, maskRects, maxDiffPixels, maxDiffPixelRatio);

        boolean visualComparisonAttached = baselineImage != null && baselineImage.length > 0
                && attachVisualComparison(baselineImage, actualScreenshot, comparisonResult.diffImage());

        boolean expected = true;
        boolean actual = comparisonResult.matched();
        return new Outcome(expected == actual, expected, actual, commonParameters(expected, actual), List.of(), visualComparisonAttached);
    }

    private Outcome evaluateAriaSnapshot() {
        String actualYaml = AriaSnapshotHelper.captureAriaSnapshot(locator);
        String baselinePath = resolveAriaSnapshotPath(ariaSnapshotFileName);
        boolean updateSnapshots = Properties.visuals.updateSnapshots();
        boolean baselineExists = InternalCliBridge.files().doesFileExist(baselinePath);
        boolean matched;
        String baselineYaml;
        List<List<Object>> attachments = new ArrayList<>();

        if (!baselineExists || updateSnapshots) {
            InternalCliBridge.files().writeToFile(baselinePath, actualYaml);
            matched = true;
            baselineYaml = actualYaml;
        } else {
            baselineYaml = InternalCliBridge.files().readFile(baselinePath);
            var matchResult = AriaSnapshotHelper.match(baselineYaml, actualYaml);
            matched = matchResult.matched();
            if (!matched) {
                attachments.add(List.of("Aria Snapshot Diff", "aria-snapshot-diff.txt", matchResult.diffMessage()));
            }
        }
        attachments.add(List.of("Expected Aria Snapshot", ariaSnapshotFileName + ".yaml", baselineYaml));
        attachments.add(List.of("Actual Aria Snapshot", ariaSnapshotFileName + "_actual.yaml", actualYaml));

        boolean expected = true;
        return new Outcome(expected == matched, expected, matched, commonParameters(expected, matched), attachments, false);
    }

    private static String resolveAriaSnapshotPath(String snapshotFileName) {
        String fileName = snapshotFileName.endsWith(".yaml") || snapshotFileName.endsWith(".yml")
                ? snapshotFileName : snapshotFileName + ".yaml";
        return Properties.paths.ariaSnapshot() + fileName;
    }

    private List<int[]> resolveMaskRects() {
        if (maskLocators == null || maskLocators.isEmpty()) {
            return List.of();
        }
        List<int[]> rects = new ArrayList<>();
        for (Locator mask : maskLocators) {
            var box = mask.boundingBox();
            if (box == null) {
                continue;
            }
            rects.add(new int[]{
                    (int) Math.round(box.x),
                    (int) Math.round(box.y),
                    (int) Math.round(box.width),
                    (int) Math.round(box.height)
            });
        }
        return rects;
    }

    private static boolean attachVisualComparison(byte[] expectedImage, byte[] actualImage, byte[] differenceImage) {
        TraceEventRecorder.recordVisualComparison(VISUAL_COMPARISON_ATTACHMENT_NAME, expectedImage, actualImage,
                differenceImage);
        try {
            var content = new JSONObject()
                    .put("expected", "data:image/png;base64," + Base64.getEncoder().encodeToString(expectedImage))
                    .put("actual", "data:image/png;base64," + Base64.getEncoder().encodeToString(actualImage));
            if (differenceImage != null && differenceImage.length > 0) {
                content.put("diff", "data:image/png;base64," + Base64.getEncoder().encodeToString(differenceImage));
            }
            AllureAttachments.add(VISUAL_COMPARISON_ATTACHMENT_NAME, "application/vnd.allure.image.diff", content.toString());
            return true;
        } catch (JSONException jsonException) {
            ReportManagerHelper.logDiscrete(jsonException, Level.DEBUG);
            return false;
        }
    }

    private Object readActual() {
        return switch (validationMethod) {
            case "elementExists" -> locator.count() > 0;
            case "elementSelected" -> locator.evaluate("element => !!element.selected");
            case "elementChecked" -> locator.isChecked();
            case "elementVisible" -> locator.isVisible();
            case "elementEnabled" -> locator.isEnabled();
            case "elementAttributeEquals" -> locator.getAttribute(elementAttribute);
            case "elementDomAttributeEquals" -> readElementDomAttribute();
            case "elementDomPropertyEquals", "elementPropertyEquals" ->
                    locator.evaluate("(element, property) => element[property]", elementAttribute);
            case "elementCssPropertyEquals" ->
                    locator.evaluate("(element, property) => getComputedStyle(element).getPropertyValue(property)",
                            elementCssProperty);
            case "elementCountEquals" -> locator.count();
            case "elementRectangleEquals" -> readElementRectangle();
            case "elementAccessibleNameEquals" -> readAriaField(true);
            case "elementRoleEquals" -> readAriaField(false);
            case "browserAttributeEquals" -> readBrowserAttribute();
            case "browserValueEquals" -> browserValueReader.get();
            default -> null;
        };
    }

    private Object readElementDomAttribute() {
        if ("text".equalsIgnoreCase(elementAttribute)) {
            return locator.textContent();
        }
        if ("textTrimmed".equalsIgnoreCase(elementAttribute)) {
            String text = locator.textContent();
            return text == null ? null : text.trim();
        }
        return locator.getAttribute(elementAttribute);
    }

    private java.util.Optional<Integer> exactNativeCountExpectation() {
        if (validationType != ValidationEnums.ValidationType.POSITIVE
                || validationComparisonType != ValidationEnums.ValidationComparisonType.EQUALS
                || !(expectedValue instanceof Number number)) {
            return java.util.Optional.empty();
        }
        try {
            int count = switch (number) {
                case Byte value -> value.intValue();
                case Short value -> value.intValue();
                case Integer value -> value;
                case Long value -> Math.toIntExact(value);
                case BigInteger value -> value.intValueExact();
                case BigDecimal value -> value.intValueExact();
                case Float value when Float.isFinite(value) && value == Math.rint(value) -> Math.toIntExact(value.longValue());
                case Double value when Double.isFinite(value) && value == Math.rint(value) -> Math.toIntExact(value.longValue());
                default -> throw new ArithmeticException("Unsupported count representation.");
            };
            return count < 0 ? java.util.Optional.empty() : java.util.Optional.of(count);
        } catch (ArithmeticException exception) {
            return java.util.Optional.empty();
        }
    }

    private boolean isFocusedElementValue() {
        return List.of("elementCountEquals", "elementRectangleEquals", "elementAccessibleNameEquals", "elementRoleEquals")
                .contains(validationMethod);
    }

    private Outcome pollFocusedElementValue(Supplier<Object> actualSupplier, Object reportedExpected) {
        AtomicReference<Object> actual = new AtomicReference<>();
        AtomicReference<RuntimeException> failure = new AtomicReference<>();
        AtomicBoolean matched = new AtomicBoolean();
        try {
            locator.page().waitForCondition(() -> {
                try {
                    actual.set(actualSupplier.get());
                    failure.set(null);
                    matched.set(compare(reportedExpected, actual.get()));
                    return matched.get();
                } catch (RuntimeException exception) {
                    failure.set(exception);
                    return false;
                }
            });
        } catch (RuntimeException exception) {
            ReportManagerHelper.logDiscrete(exception);
        }
        if (!matched.get()) {
            if (failure.get() != null) {
                ReportManagerHelper.logDiscrete(failure.get());
            }
            return new Outcome(false, reportedExpected, null,
                    commonParameters(reportedExpected, null), List.of());
        }
        Object reportedActual = actual.get();
        return new Outcome(compare(reportedExpected, reportedActual), reportedExpected, reportedActual,
                commonParameters(reportedExpected, reportedActual), List.of());
    }

    private boolean isFocusedBrowserValue() {
        if ("browserValueEquals".equals(validationMethod)) {
            return true;
        }
        if (!"browserAttributeEquals".equals(validationMethod) || browserAttribute == null) {
            return false;
        }
        return List.of("pagesource", "windowsource", "source", "windowhandle", "pagehandle", "handle",
                        "windowposition", "pageposition", "position", "windowsize", "pagesize", "size",
                        "browsingcontextcount", "windowcount", "pagecount")
                .contains(browserAttribute.toLowerCase(Locale.ROOT));
    }

    private Outcome pollFocusedBrowserValue(Object reportedExpected) {
        boolean contextCount = isBrowsingContextCount();
        boolean contextOwnedValue = "browserValueEquals".equals(validationMethod);
        boolean useContext = contextCount || contextOwnedValue;
        Object comparisonExpected = contextCount ? String.valueOf(reportedExpected) : reportedExpected;
        Page activePage = useContext ? null : requireLivePage();
        BrowserContext activeContext = useContext ? requireLiveContext() : null;
        AtomicReference<Object> actual = new AtomicReference<>();
        AtomicReference<RuntimeException> failure = new AtomicReference<>();
        RuntimeException waitFailure = null;
        AtomicBoolean matched = new AtomicBoolean();
        BooleanSupplier condition = () -> {
            try {
                actual.set(contextOwnedValue ? browserValueReader.get() : readBrowserAttribute(activePage));
                failure.set(null);
                matched.set(compare(comparisonExpected, actual.get()));
                return matched.get();
            } catch (RuntimeException exception) {
                failure.set(exception);
                if (exception instanceof UnsupportedOperationException) {
                    throw exception;
                }
                return false;
            }
        };
        try {
            if (useContext) {
                Objects.requireNonNull(activeContext).waitForCondition(condition);
            } else {
                Objects.requireNonNull(activePage).waitForCondition(condition);
            }
        } catch (RuntimeException exception) {
            waitFailure = exception;
            ReportManagerHelper.logDiscrete(exception);
        }
        if (!matched.get()) {
            return buildUnmatchedBrowserOutcome(contextOwnedValue, comparisonExpected, failure.get(), waitFailure, activePage);
        }
        Object reportedActual = actual.get();
        Object safeExpected = reportedBrowserValue(comparisonExpected);
        Object safeActual = reportedBrowserValue(reportedActual);
        return new Outcome(compare(comparisonExpected, reportedActual), safeExpected, safeActual,
                commonParameters(safeExpected, safeActual), List.of(), activePage);
    }

    private BrowserContext requireLiveContext() {
        BrowserContext context = session.browserContext();
        if (context == null || context.isClosed()) {
            throw new UnsupportedOperationException("Browser validations require a live Playwright browser context.");
        }
        return context;
    }

    private Page requireLivePage() {
        Page page = session.page();
        if (page == null || page.isClosed()) {
            throw new UnsupportedOperationException("Browser validations require a live Playwright page.");
        }
        return page;
    }

    private Outcome buildUnmatchedBrowserOutcome(
            boolean contextOwnedValue,
            Object comparisonExpected,
            @Nullable RuntimeException failure,
            @Nullable RuntimeException waitFailure,
            @Nullable Page page) {
        if (contextOwnedValue && failure != null) {
            throw failure;
        }
        if (contextOwnedValue && waitFailure != null && !(waitFailure instanceof TimeoutError)) {
            throw waitFailure;
        }
        if (failure != null) {
            ReportManagerHelper.logDiscrete(failure);
        }
        Object safeExpected = reportedBrowserValue(comparisonExpected);
        return new Outcome(false, safeExpected, null,
                commonParameters(safeExpected, null), List.of(), page);
    }

    private boolean isBrowsingContextCount() {
        return browserAttribute != null && List.of("browsingcontextcount", "windowcount", "pagecount")
                .contains(browserAttribute.toLowerCase(Locale.ROOT));
    }

    private Object reportedBrowserValue(Object value) {
        if (browserAttribute == null || !List.of("pagesource", "windowsource", "source")
                .contains(browserAttribute.toLowerCase(Locale.ROOT))) {
            return value;
        }
        return value == null ? null : "page source payload (" + String.valueOf(value).length() + " characters)";
    }

    private ElementRectangle readElementRectangle() {
        var box = locator.boundingBox();
        return box == null ? null : new ElementRectangle(box.x, box.y, box.width, box.height);
    }

    private String readAriaField(boolean name) {
        var nodes = AriaSnapshotHelper.parse(locator.ariaSnapshot());
        if (nodes.isEmpty()) {
            return "";
        }
        return name ? nodes.getFirst().name() : nodes.getFirst().role();
    }

    private Object readBrowserAttribute() {
        return readBrowserAttribute(session.page());
    }

    private Object readBrowserAttribute(Page page) {
        return switch (browserAttribute.toLowerCase(Locale.ROOT)) {
            case "currenturl", "pageurl", "windowurl", "url" -> page.url();
            case "pagesource", "windowsource", "source" -> page.content();
            case "title", "windowtitle", "pagetitle" -> page.title();
            case "alerttext", "alert", "dialogtext" -> session.lastDialogText();
            case "text", "pagetext", "windowtext" ->
                    page.evaluate("() => document.body ? document.body.innerText : ''");
            case "useragent", "user-agent", "navigator.useragent" -> page.evaluate("() => navigator.userAgent");
            case "windowwidth", "innerwidth", "viewportwidth", "width" -> page.evaluate("() => window.innerWidth");
            case "windowheight", "innerheight", "viewportheight", "height" -> page.evaluate("() => window.innerHeight");
            case "devicepixelratio", "device-scale-factor", "devicescalefactor" ->
                    page.evaluate("() => window.devicePixelRatio");
            case "windowhandle", "pagehandle", "handle" -> session.pageHandle(page);
            case "windowposition", "pageposition", "position" ->
                    page.evaluate("() => `(${window.screenX}, ${window.screenY})`");
            case "windowsize", "pagesize", "size" ->
                    page.evaluate("() => `(${window.outerWidth}, ${window.outerHeight})`");
            case "browsingcontextcount", "windowcount", "pagecount" ->
                    String.valueOf(session.browserContext().pages().size());
            default -> page.evaluate("(attribute) => document.documentElement.getAttribute(attribute)", browserAttribute);
        };
    }

    private Object safelyRead(Supplier<Object> actualSupplier) {
        try {
            return actualSupplier.get();
        } catch (RuntimeException e) {
            ReportManagerHelper.logDiscrete(e);
            return e.getMessage();
        }
    }

    private boolean compare(Object expected, Object actual) {
        return JavaHelper.compareTwoObjects(expected, actual, validationComparisonType.getValue(), validationType.getValue()) == 1;
    }

    private LocatorAssertions locatorAssertions() {
        return locatorAssertions(locator);
    }

    private LocatorAssertions locatorAssertions(Locator targetLocator) {
        LocatorAssertions assertions = PlaywrightAssertions.assertThat(targetLocator);
        return validationType == ValidationEnums.ValidationType.POSITIVE ? assertions : assertions.not();
    }

    private PageAssertions pageAssertions() {
        PageAssertions assertions = PlaywrightAssertions.assertThat(session.page());
        return validationType == ValidationEnums.ValidationType.POSITIVE ? assertions : assertions.not();
    }

    private Pattern containsPattern(Object value) {
        return Pattern.compile(".*" + regexLiteral(value) + ".*", Pattern.DOTALL);
    }

    private Pattern equalsIgnoreCasePattern(Object value) {
        return Pattern.compile("^" + regexLiteral(value) + "$",
                Pattern.CASE_INSENSITIVE | Pattern.DOTALL);
    }

    private String regexLiteral(Object value) {
        return String.valueOf(value).replaceAll("([\\\\.\\[\\]{}()*+\\-?^$|])", "\\\\$1");
    }

    private LinkedHashMap<String, String> commonParameters(Object expected, Object actual) {
        LinkedHashMap<String, String> parameters = new LinkedHashMap<>();
        if (locator != null) {
            parameters.put("Locator", String.valueOf(locator));
        }
        switch (validationMethod) {
            case "elementExists" -> {
                parameters.put("Should exist", String.valueOf(expected));
                parameters.put("Actual value", String.valueOf(actual));
                return parameters;
            }
            case "elementMatches" -> {
                parameters.put("Should match", String.valueOf(expected));
                parameters.put("Visual engine", visualValidationEngine.name());
                parameters.put("Actual value", String.valueOf(actual));
                return parameters;
            }
            case "elementMatchesScreenshot", "pageMatchesScreenshot" -> {
                parameters.put("Should match", String.valueOf(expected));
                parameters.put("Actual value", String.valueOf(actual));
                return parameters;
            }
            case "elementAriaSnapshotMatches" -> {
                parameters.put("Snapshot file", ariaSnapshotFileName);
                parameters.put("Should match", String.valueOf(expected));
                parameters.put("Actual value", String.valueOf(actual));
                return parameters;
            }
            default -> putSubjectParameter(parameters);
        }
        parameters.put("Expected value", String.valueOf(expected));
        parameters.put("Comparison type", JavaHelper.convertToSentenceCase(formatComparisonType(expected)));
        parameters.put("Actual value", String.valueOf(actual));
        return parameters;
    }

    private void putSubjectParameter(java.util.Map<String, String> parameters) {
        switch (validationMethod) {
            case "elementAttributeEquals" -> parameters.put("Attribute", elementAttribute);
            case "elementDomAttributeEquals" -> parameters.put("DOM Attribute", elementAttribute);
            case "elementDomPropertyEquals", "elementPropertyEquals" -> parameters.put("DOM Property", elementAttribute);
            case "elementSelected" -> parameters.put("DOM Property", "selected");
            case "elementChecked" -> parameters.put("DOM Property", "checked");
            case "elementVisible" -> parameters.put("State", "visible");
            case "elementEnabled" -> parameters.put("State", "enabled");
            case "elementCssPropertyEquals" -> parameters.put("CSS Property", elementCssProperty);
            case "browserAttributeEquals" -> parameters.put("Attribute", browserAttribute);
            case "browserValueEquals" -> parameters.put("Browser value", browserValueName);
            default -> {
            }
        }
    }

    private String formatComparisonType(Object expected) {
        return validationType == ValidationEnums.ValidationType.NEGATIVE && !reportsAdjustedExpected(expected)
                ? "not " + validationComparisonType.name()
                : validationComparisonType.name();
    }

    private boolean reportsAdjustedExpected(Object expected) {
        return expected instanceof Boolean && List.of(
                "elementExists",
                "elementSelected",
                "elementChecked",
                "elementVisible",
                "elementEnabled").contains(validationMethod);
    }

    private void updateAllureParameters(LinkedHashMap<String, String> parameters) {
        List<Parameter> allureParameters = new ArrayList<>();
        parameters.forEach((key, value) -> allureParameters.add(new Parameter()
                .setName(key)
                .setValue(String.valueOf(value))
                .setMode(Parameter.Mode.DEFAULT)));
        Allure.getLifecycle().updateStep(stepResult -> stepResult.setParameters(allureParameters));
    }

    private void reportValidationState(Outcome outcome, long validationStartTime) {
        ValidationsHelper.reportValidationState(validationCategory, outcome.passed(), outcome.expected(),
                outcome.actual(), attachments(outcome), validationStartTime, outcome.visualComparisonAttached(),
                suppliedCustomReportMessage ? customReportMessage : null);
    }

    private List<List<Object>> attachments(Outcome outcome) {
        List<List<Object>> attachments = new ArrayList<>(outcome.attachments());
        boolean attachScreenshot = !outcome.visualComparisonAttached() && shouldAttachScreenshot(outcome.passed());
        boolean attachPageSnapshot = shouldAttachPageSnapshot(outcome.passed());
        Page evidencePage = attachScreenshot || attachPageSnapshot
                ? resolveEvidencePage(outcome)
                : null;
        if (evidencePage == null) {
            return attachments;
        }
        if (attachScreenshot) {
            try {
                byte[] screenshot = evidencePage.screenshot(new Page.ScreenshotOptions().setFullPage(true)
                        .setMask(com.shaft.gui.internal.image.SecretScreenMask.playwrightMask(evidencePage)));
                List<Object> screenshotAttachment = new ScreenshotManager()
                        .prepareImageForReport(screenshot, validationCategoryString);
                if (screenshotAttachment != null && !screenshotAttachment.isEmpty()) {
                    attachments.add(screenshotAttachment);
                }
            } catch (RuntimeException e) {
                ReportManagerHelper.logDiscrete(e);
            }
        }
        if (attachPageSnapshot) {
            try {
                attachments.add(List.of(validationCategoryString, "page HTML", evidencePage.content()));
            } catch (RuntimeException e) {
                ReportManagerHelper.logDiscrete(e);
            }
        }
        return attachments;
    }

    private Page resolveEvidencePage(Outcome outcome) {
        if (outcome.evidencePage() != null) {
            return outcome.evidencePage();
        }
        return locator == null ? session.page() : locator.page();
    }

    private boolean shouldAttachScreenshot(boolean passed) {
        if (!passed) {
            return true;
        }
        String policy = Properties.visuals.screenshotParamsWhenToTakeAScreenshot().toLowerCase(Locale.ROOT);
        return List.of("always", "validationpointsonly").contains(policy);
    }

    private boolean shouldAttachPageSnapshot(boolean passed) {
        String policy = Properties.visuals.whenToTakePageSourceSnapshot().toLowerCase(Locale.ROOT);
        return switch (policy) {
            case "never" -> false;
            case "always", "validationpointsonly" -> true;
            default -> !passed;
        };
    }

    private record Outcome(boolean passed,
                           Object expected,
                           Object actual,
                           LinkedHashMap<String, String> parameters,
                           List<List<Object>> attachments,
                           boolean visualComparisonAttached,
                           Page evidencePage) {
        private Outcome(boolean passed, Object expected, Object actual, LinkedHashMap<String, String> parameters,
                        List<List<Object>> attachments) {
            this(passed, expected, actual, parameters, attachments, false, null);
        }

        private Outcome(boolean passed, Object expected, Object actual, LinkedHashMap<String, String> parameters,
                        List<List<Object>> attachments, boolean visualComparisonAttached) {
            this(passed, expected, actual, parameters, attachments, visualComparisonAttached, null);
        }

        private Outcome(boolean passed, Object expected, Object actual, LinkedHashMap<String, String> parameters,
                        List<List<Object>> attachments, Page evidencePage) {
            this(passed, expected, actual, parameters, attachments, false, evidencePage);
        }
    }

    private static final class SeedBuilder extends ValidationsBuilder {
        SeedBuilder(ValidationEnums.ValidationCategory validationCategory) {
            super(validationCategory);
        }
    }
}
