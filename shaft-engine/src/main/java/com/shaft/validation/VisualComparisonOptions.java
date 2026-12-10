package com.shaft.validation;

import org.openqa.selenium.By;

import javax.annotation.Nullable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

/**
 * Options for the {@code matchesScreenshot(...)} visual-regression assertion, mirroring Playwright's
 * {@code toHaveScreenshot()} options.
 *
 * <p>Build with {@link #create()} and the fluent setters, then pass the result to
 * {@code assertThat(...).matchesScreenshot(options)}. The comparison runs when the terminal
 * assertion is called.</p>
 *
 * <pre>{@code
 * driver.element().assertThat(By.id("logo"))
 *       .matchesScreenshot(VisualComparisonOptions.create()
 *               .maxDiffPixelRatio(0.01)
 *               .mask(By.id("timestamp")));
 * }</pre>
 */
public class VisualComparisonOptions {
    private final List<By> maskLocators = new ArrayList<>();
    @Nullable
    private Integer maxDiffPixels;
    @Nullable
    private Double maxDiffPixelRatio;
    @Nullable
    private String baselineKey;

    /**
     * Creates a new empty {@link VisualComparisonOptions} instance.
     *
     * @return a new, empty options object to configure and pass to {@code matchesScreenshot(...)}
     */
    public static VisualComparisonOptions create() {
        return new VisualComparisonOptions();
    }

    /**
     * Caps the number of differing pixels allowed for the comparison to still pass.
     *
     * @param maxDiffPixels maximum allowed differing pixel count
     * @return this options object, to continue chaining
     */
    public VisualComparisonOptions maxDiffPixels(int maxDiffPixels) {
        this.maxDiffPixels = maxDiffPixels;
        return this;
    }

    /**
     * Caps the ratio of differing pixels (0.0-1.0) allowed for the comparison to still pass.
     *
     * @param maxDiffPixelRatio maximum allowed differing pixel ratio
     * @return this options object, to continue chaining
     */
    public VisualComparisonOptions maxDiffPixelRatio(double maxDiffPixelRatio) {
        this.maxDiffPixelRatio = maxDiffPixelRatio;
        return this;
    }

    /**
     * Excludes the region(s) covered by the given locators from the pixel comparison.
     *
     * @param masks locators of elements whose bounding boxes should be excluded from the diff
     * @return this options object, to continue chaining
     */
    public VisualComparisonOptions mask(By... masks) {
        this.maskLocators.addAll(Arrays.asList(masks));
        return this;
    }

    /**
     * Returns the configured pixel diff ceiling, if set.
     *
     * @return the configured maximum differing pixel count, or {@code null} if unset
     */
    @Nullable
    public Integer getMaxDiffPixels() {
        return maxDiffPixels;
    }

    /**
     * Returns the configured diff ratio ceiling, if set.
     *
     * @return the configured maximum differing pixel ratio, or {@code null} if unset
     */
    @Nullable
    public Double getMaxDiffPixelRatio() {
        return maxDiffPixelRatio;
    }

    /**
     * Returns the immutable list of mask locators.
     *
     * @return the (possibly empty) list of locators whose regions are excluded from the diff
     */
    public List<By> getMaskLocators() {
        return Collections.unmodifiableList(maskLocators);
    }

    /**
     * Overrides the stored reference-image baseline key (e.g. {@code "service_row_" + lang}) instead of
     * deriving the baseline filename solely from {@code By.toString()} (#8280).
     *
     * @param baselineKey explicit baseline key or locale-qualified identifier
     * @return this options object, to continue chaining
     */
    public VisualComparisonOptions baselineKey(@Nullable String baselineKey) {
        this.baselineKey = baselineKey;
        return this;
    }

    /**
     * Creates a defensive copy of these comparison options.
     *
     * @return a defensive copy of these options so callers can override fields per assertion (#8280)
     */
    public VisualComparisonOptions copy() {
        VisualComparisonOptions clone = new VisualComparisonOptions();
        clone.maskLocators.addAll(this.maskLocators);
        clone.maxDiffPixels = this.maxDiffPixels;
        clone.maxDiffPixelRatio = this.maxDiffPixelRatio;
        clone.baselineKey = this.baselineKey;
        return clone;
    }

    /**
     * Returns the explicit baseline key override, if set.
     *
     * @return explicit baseline key override, or {@code null} when locator-derived naming is used
     */
    @Nullable
    public String getBaselineKey() {
        return baselineKey;
    }
}
