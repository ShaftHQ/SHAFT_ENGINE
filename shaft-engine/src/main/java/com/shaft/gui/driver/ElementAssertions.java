package com.shaft.gui.driver;

import com.shaft.validation.ValidationEnums;
import com.shaft.validation.VisualComparisonOptions;
import com.shaft.validation.internal.NativeValidationsBuilder;
import com.shaft.validation.internal.ValidationsExecutor;
import com.shaft.gui.ocr.OcrOptions;
import javax.annotation.CheckReturnValue;

/**
 * Public contract for element-level hard/soft validation starters.
 */
public interface ElementAssertions {
    /** Starts a comparison against the number of elements resolved by this target. */
    @CheckReturnValue
    default NativeValidationsBuilder elementCount() {
        throw unsupported("elementCount");
    }

    /** Starts a comparison against the element's backend-neutral rectangle. */
    @CheckReturnValue
    default NativeValidationsBuilder elementRectangle() {
        throw unsupported("elementRectangle");
    }

    /** Starts a comparison against the element's computed accessible name. */
    @CheckReturnValue
    default NativeValidationsBuilder elementAccessibleName() {
        throw unsupported("elementAccessibleName");
    }

    /** Starts a comparison against the element's computed accessibility role. */
    @CheckReturnValue
    default NativeValidationsBuilder elementRole() {
        throw unsupported("elementRole");
    }

    /**
     * Validates that the element exists.
     */
    ValidationsExecutor exists();

    /**
     * Validates that the element does not exist.
     */
    ValidationsExecutor doesNotExist();

    /**
     * Validates that the element matches its stored reference image.
     */
    ValidationsExecutor matchesReferenceImage();

    /**
     * Waits until the element is visually stable (two consecutive identical screenshots, bounded by the
     * element timeout) and then validates that it matches its stored reference image (#6823). Backends
     * whose screenshots already wait for stable rendering behave like {@link #matchesReferenceImage()}.
     */
    default ValidationsExecutor matchesReferenceImageWhenStable() {
        return matchesReferenceImage();
    }

    /**
     * Validates that the element matches its stored reference image using diff budgets, masks, and/or an
     * explicit {@link VisualComparisonOptions#baselineKey(String)} (#8280).
     *
     * @param options visual comparison options (diff budgets, masks, baselineKey), or {@code null} for defaults
     * @return a {@link ValidationsExecutor} for optional custom report messaging
     */
    default ValidationsExecutor matchesReferenceImage(VisualComparisonOptions options) {
        return matchesScreenshot(options);
    }

    /**
     * Validates that the element matches the baseline identified by {@code baselineKey} using the supplied
     * {@link VisualComparisonOptions} (#8280).
     *
     * @param baselineKey explicit baseline key (for example per-locale {@code "card_row_" + lang})
     * @param options     visual comparison options, or {@code null} for defaults
     * @return a {@link ValidationsExecutor} for optional custom report messaging
     */
    default ValidationsExecutor matchesReferenceImage(String baselineKey, VisualComparisonOptions options) {
        VisualComparisonOptions effective = options == null ? VisualComparisonOptions.create() : options.copy();
        if (baselineKey != null && !baselineKey.isBlank()) {
            effective.baselineKey(baselineKey);
        }
        return matchesReferenceImage(effective);
    }

    /**
     * Waits until the element is visually stable and then validates it against its reference baseline using
     * the supplied {@link VisualComparisonOptions} (#8280).
     *
     * @param options visual comparison options (diff budgets, masks, baselineKey), or {@code null}
     * @return a {@link ValidationsExecutor} for optional custom report messaging
     */
    default ValidationsExecutor matchesReferenceImageWhenStable(VisualComparisonOptions options) {
        return matchesReferenceImage(options);
    }

    /**
     * Validates that the element matches its stored reference image using the given visual engine.
     */
    ValidationsExecutor matchesReferenceImage(ValidationEnums.VisualValidationEngine visualValidationEngine);

    /**
     * Validates that the element does not match its stored reference image.
     */
    ValidationsExecutor doesNotMatchReferenceImage();

    /**
     * Validates that the element does not match its stored reference image using the given visual
     * engine.
     */
    ValidationsExecutor doesNotMatchReferenceImage(ValidationEnums.VisualValidationEngine visualValidationEngine);

    /**
     * Validates the given element attribute.
     */
    @CheckReturnValue
    NativeValidationsBuilder attribute(String attribute);

    /**
     * Validates the given DOM attribute.
     */
    @CheckReturnValue
    NativeValidationsBuilder domAttribute(String domAttribute);

    /**
     * Validates the given DOM property.
     */
    @CheckReturnValue
    NativeValidationsBuilder domProperty(String domProperty);

    /**
     * Validates the given element property.
     */
    @CheckReturnValue
    NativeValidationsBuilder property(String domProperty);

    /**
     * Validates that the element is selected.
     */
    ValidationsExecutor isSelected();

    /**
     * Validates that the element is checked.
     */
    ValidationsExecutor isChecked();

    /**
     * Validates that the element is visible.
     */
    ValidationsExecutor isVisible();

    /**
     * Validates that the element is enabled.
     */
    ValidationsExecutor isEnabled();

    /**
     * Validates that the element is not selected.
     */
    ValidationsExecutor isNotSelected();

    /**
     * Validates that the element is not checked.
     */
    ValidationsExecutor isNotChecked();

    /**
     * Validates that the element is hidden.
     */
    ValidationsExecutor isHidden();

    /**
     * Validates that the element is disabled.
     */
    ValidationsExecutor isDisabled();

    /**
     * Validates the element text.
     */
    @CheckReturnValue
    NativeValidationsBuilder text();

    /**
     * Validates the element text with surrounding whitespace removed.
     */
    @CheckReturnValue
    NativeValidationsBuilder textTrimmed();

    /** Recognizes the target element screenshot and starts a native string assertion. */
    @CheckReturnValue
    default NativeValidationsBuilder ocrText() {
        return ocrText(OcrOptions.defaults());
    }

    /** Recognizes the target element screenshot with explicit OCR options. */
    @CheckReturnValue
    default NativeValidationsBuilder ocrText(OcrOptions options) {
        throw unsupported("ocrText");
    }

    /**
     * Validates the given CSS property of the element.
     */
    @CheckReturnValue
    NativeValidationsBuilder cssProperty(String elementCssProperty);

    /**
     * Asserts that the element matches its baseline screenshot. Executes immediately, like every other
     * assertion.
     *
     * @return a ValidationsExecutor object to optionally set a custom validation message
     */
    default ValidationsExecutor matchesScreenshot() {
        throw new UnsupportedOperationException("matchesScreenshot is not supported by this element assertions implementation.");
    }

    /**
     * Asserts that the element matches its baseline screenshot, using the given diff-budget/mask
     * options (see {@link VisualComparisonOptions}). Executes immediately.
     *
     * @param options the visual comparison options (diff budgets, masks), or {@code null} for defaults
     * @return a ValidationsExecutor object to optionally set a custom validation message
     */
    default ValidationsExecutor matchesScreenshot(VisualComparisonOptions options) {
        throw new UnsupportedOperationException("matchesScreenshot is not supported by this element assertions implementation.");
    }

    /**
     * Starts an accessible-name-tree regression assertion against the element's baseline aria snapshot.
     *
     * @param snapshotFileName the baseline file name (under the configured aria snapshot folder) to compare against or create
     * @return a ValidationsExecutor object retained for source compatibility
     */
    default ValidationsExecutor matchesAriaSnapshot(String snapshotFileName) {
        throw new UnsupportedOperationException("matchesAriaSnapshot is not supported by this element assertions implementation.");
    }

    private static UnsupportedOperationException unsupported(String operation) {
        return new UnsupportedOperationException(operation + " is not supported by this element assertions implementation.");
    }

}
