package com.shaft.gui.playwright.validation;

import com.microsoft.playwright.Locator;
import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.validation.ValidationEnums;
import com.shaft.validation.internal.NativeValidationsBuilder;
import com.shaft.validation.internal.ValidationsBuilder;
import com.shaft.validation.internal.ValidationsExecutor;

import java.util.Objects;
import java.util.function.Supplier;

final class PlaywrightNativeValidationsBuilder extends NativeValidationsBuilder {
    private final PlaywrightSession session;
    private final Supplier<Locator> playwrightLocator;
    private final String playwrightLocatorDescription;
    private final String playwrightElementAttribute;
    private final String playwrightElementCssProperty;
    private final String playwrightBrowserAttribute;
    private final Supplier<Object> browserValueReader;
    private final String browserValueName;
    private ValidationEnums.VisualValidationEngine visualValidationEngine;
    private String ariaSnapshotFileName;

    PlaywrightNativeValidationsBuilder(ValidationEnums.ValidationCategory validationCategory,
                                       PlaywrightSession session,
                                       Locator playwrightLocator,
                                       String playwrightLocatorDescription,
                                       String validationMethod,
                                       String elementAttribute,
                                       String elementCssProperty,
                                       String browserAttribute,
                                       StringBuilder reportMessageBuilder) {
        this(validationCategory, session, () -> playwrightLocator, playwrightLocatorDescription, validationMethod,
                elementAttribute, elementCssProperty, browserAttribute, reportMessageBuilder);
    }

    PlaywrightNativeValidationsBuilder(ValidationEnums.ValidationCategory validationCategory,
                                       PlaywrightSession session,
                                       Supplier<Locator> playwrightLocator,
                                       String playwrightLocatorDescription,
                                       String validationMethod,
                                       String elementAttribute,
                                       String elementCssProperty,
                                       String browserAttribute,
                                       StringBuilder reportMessageBuilder) {
        super(new SeedBuilder(validationCategory, validationMethod, reportMessageBuilder));
        this.session = session;
        this.playwrightLocator = Objects.requireNonNull(playwrightLocator, "playwrightLocator");
        this.playwrightLocatorDescription = playwrightLocatorDescription;
        this.playwrightElementAttribute = elementAttribute;
        this.playwrightElementCssProperty = elementCssProperty;
        this.playwrightBrowserAttribute = browserAttribute;
        this.browserValueReader = null;
        this.browserValueName = null;
        this.elementAttribute = elementAttribute;
        this.elementCssProperty = elementCssProperty;
        this.browserAttribute = browserAttribute;
    }

    PlaywrightNativeValidationsBuilder(ValidationEnums.ValidationCategory validationCategory,
                                       PlaywrightSession session, Supplier<Object> browserValueReader,
                                       String browserValueName, StringBuilder reportMessageBuilder) {
        super(new SeedBuilder(validationCategory, "browserValueEquals", reportMessageBuilder));
        this.session = session;
        this.playwrightLocator = () -> null;
        this.playwrightLocatorDescription = null;
        this.playwrightElementAttribute = null;
        this.playwrightElementCssProperty = null;
        this.playwrightBrowserAttribute = null;
        this.browserValueReader = Objects.requireNonNull(browserValueReader, "browserValueReader");
        this.browserValueName = Objects.requireNonNull(browserValueName, "browserValueName");
    }

    @Override
    protected ValidationsExecutor createExecutor() {
        return buildExecutor();
    }

    PlaywrightValidationsExecutor createVisualExecutor(ValidationEnums.ValidationType validationType,
                                                       ValidationEnums.VisualValidationEngine visualValidationEngine) {
        this.validationType = validationType;
        this.validationComparisonType = ValidationEnums.ValidationComparisonType.EQUALS;
        this.expectedValue = validationType.getValue();
        this.visualValidationEngine = visualValidationEngine;
        return buildExecutor();
    }

    PlaywrightValidationsExecutor createAriaSnapshotExecutor(String snapshotFileName) {
        this.validationType = ValidationEnums.ValidationType.POSITIVE;
        this.validationComparisonType = ValidationEnums.ValidationComparisonType.EQUALS;
        this.expectedValue = true;
        this.ariaSnapshotFileName = snapshotFileName;
        return buildExecutor();
    }

    PlaywrightValidationsExecutor createExecutor(ValidationEnums.ValidationType validationType,
                                                 ValidationEnums.ValidationComparisonType validationComparisonType,
                                                 Object expectedValue) {
        this.validationType = validationType;
        this.validationComparisonType = validationComparisonType;
        this.expectedValue = expectedValue;
        return buildExecutor();
    }

    private PlaywrightValidationsExecutor buildExecutor() {
        return new PlaywrightValidationsExecutor(new PlaywrightValidationsExecutor.NativeValidationSpec(
                validationCategory,
                session,
                playwrightLocator(),
                playwrightLocatorDescription,
                validationMethod,
                validationType,
                visualValidationEngine,
                validationComparisonType,
                expectedValue,
                playwrightElementAttribute,
                playwrightElementCssProperty,
                playwrightBrowserAttribute,
                browserValueReader,
                browserValueName,
                reportMessageBuilder,
                ariaSnapshotFileName));
    }

    PlaywrightSession session() {
        return session;
    }

    Locator playwrightLocator() {
        return playwrightLocator.get();
    }

    String playwrightLocatorDescription() {
        return playwrightLocatorDescription;
    }

    String playwrightElementAttribute() {
        return playwrightElementAttribute;
    }

    String playwrightElementCssProperty() {
        return playwrightElementCssProperty;
    }

    String playwrightBrowserAttribute() {
        return playwrightBrowserAttribute;
    }

    Supplier<Object> browserValueReader() {
        return browserValueReader;
    }

    String browserValueName() {
        return browserValueName;
    }

    ValidationEnums.ValidationCategory validationCategory() {
        return validationCategory;
    }

    ValidationEnums.ValidationType validationType() {
        return validationType;
    }

    String validationMethod() {
        return validationMethod;
    }

    ValidationEnums.ValidationComparisonType validationComparisonType() {
        return validationComparisonType;
    }

    Object expectedValue() {
        return expectedValue;
    }

    ValidationEnums.VisualValidationEngine visualValidationEngine() {
        return visualValidationEngine;
    }

    String ariaSnapshotFileName() {
        return ariaSnapshotFileName;
    }

    StringBuilder reportMessageBuilder() {
        return reportMessageBuilder;
    }

    private static final class SeedBuilder extends ValidationsBuilder {
        SeedBuilder(ValidationEnums.ValidationCategory validationCategory,
                    String validationMethod,
                    StringBuilder reportMessageBuilder) {
            super(validationCategory);
            this.validationMethod = validationMethod;
            this.reportMessageBuilder.append(reportMessageBuilder);
        }
    }
}
