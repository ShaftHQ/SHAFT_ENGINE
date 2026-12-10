package com.shaft.validation.internal;

import com.shaft.validation.ValidationEnums;
import com.shaft.validation.VisualComparisonOptions;
import org.openqa.selenium.By;
import org.openqa.selenium.WebDriver;

import javax.annotation.Nullable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Fluent options builder for the {@code matchesScreenshot()} visual-regression assertion.
 *
 * <p>This builder gathers optional diff-budget and mask options before the visual comparison
 * runs, mirroring Playwright's {@code toHaveScreenshot()} options.</p>
 */
@SuppressWarnings("unused")
public class VisualValidationsBuilder {
    protected final ValidationEnums.ValidationCategory validationCategory;
    protected final WebDriver driver;
    protected final By locator;
    protected final boolean pageLevel;
    protected final StringBuilder reportMessageBuilder;
    protected final ValidationEnums.ValidationType validationType = ValidationEnums.ValidationType.POSITIVE;
    protected final List<By> maskLocators = new ArrayList<>();
    @Nullable
    protected Integer maxDiffPixels;
    @Nullable
    protected Double maxDiffPixelRatio;
    @Nullable
    protected String baselineKey;

    public VisualValidationsBuilder(ValidationEnums.ValidationCategory validationCategory, WebDriver driver, By locator,
                                    boolean pageLevel, StringBuilder reportMessageBuilder) {
        this.validationCategory = validationCategory;
        this.driver = driver;
        this.locator = locator;
        this.pageLevel = pageLevel;
        this.reportMessageBuilder = reportMessageBuilder;
    }

    /**
     * Caps the number of differing pixels allowed for the comparison to still pass.
     *
     * @param maxDiffPixels maximum allowed differing pixel count
     * @return this builder, to continue chaining options
     */
    public VisualValidationsBuilder maxDiffPixels(int maxDiffPixels) {
        this.maxDiffPixels = maxDiffPixels;
        return this;
    }

    /**
     * Caps the ratio of differing pixels (0.0-1.0) allowed for the comparison to still pass.
     *
     * @param maxDiffPixelRatio maximum allowed differing pixel ratio
     * @return this builder, to continue chaining options
     */
    public VisualValidationsBuilder maxDiffPixelRatio(double maxDiffPixelRatio) {
        this.maxDiffPixelRatio = maxDiffPixelRatio;
        return this;
    }

    /**
     * Excludes the region(s) covered by the given locators from the pixel comparison.
     *
     * @param masks locators of elements whose bounding boxes should be excluded from the diff
     * @return this builder, to continue chaining options
     */
    public VisualValidationsBuilder mask(By... masks) {
        this.maskLocators.addAll(Arrays.asList(masks));
        return this;
    }

    /**
     * Copies the diff-budget and mask settings from a public {@link VisualComparisonOptions} object
     * onto this internal builder. Playwright {@code Locator}-based masks are handled separately by
     * the Playwright entry points.
     *
     * @param options the caller-supplied options, or {@code null} for defaults
     * @return this builder, to continue chaining
     */
    public VisualValidationsBuilder applyOptions(@Nullable VisualComparisonOptions options) {
        if (options != null) {
            if (options.getMaxDiffPixels() != null) {
                this.maxDiffPixels = options.getMaxDiffPixels();
            }
            if (options.getMaxDiffPixelRatio() != null) {
                this.maxDiffPixelRatio = options.getMaxDiffPixelRatio();
            }
            this.maskLocators.addAll(options.getMaskLocators());
            if (options.getBaselineKey() != null && !options.getBaselineKey().isBlank()) {
                this.baselineKey = options.getBaselineKey().trim();
            }
        }
        return this;
    }

    /**
     * Executes the visual-regression comparison (or saves a new baseline on first run / when
     * {@code -Dshaft.updateSnapshots=true} is set).
     *
     * @return a ValidationsExecutor object retained for source compatibility
     */
    public ValidationsExecutor perform() {
        var executor = new ValidationsExecutor(this);
        return executor.finishOrDefer();
    }
}
