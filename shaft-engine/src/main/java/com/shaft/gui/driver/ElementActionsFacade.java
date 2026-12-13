package com.shaft.gui.driver;

import com.shaft.gui.element.internal.Actions;
import org.openqa.selenium.By;

/**
 * Public facade over {@code com.shaft.gui.element.internal.Actions} inspection and upload helpers
 * that are not exposed directly on {@link ElementActionsContract}, keeping downstream modules
 * decoupled from internal element action classes.
 */
public final class ElementActionsFacade {
    private ElementActionsFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Drops a local file onto an upload dropzone element. */
    public static void dropFileToUpload(DriverContract driver, By locator, String filePath) {
        actions(driver).dropFileToUpload(locator, filePath);
    }

    /** Reads visible text from the located element. */
    public static String text(DriverContract driver, By locator) {
        return actions(driver).get().text(locator);
    }

    /** Reads a DOM attribute from the located element. */
    public static String domAttribute(DriverContract driver, By locator, String domAttributeName) {
        return actions(driver).get().domAttribute(locator, domAttributeName);
    }

    /** Reads a DOM JavaScript property from the located element. */
    public static String domProperty(DriverContract driver, By locator, String domPropertyName) {
        return actions(driver).get().domProperty(locator, domPropertyName);
    }

    /** Reads a computed CSS property from the located element. */
    public static String cssValue(DriverContract driver, By locator, String cssPropertyName) {
        return actions(driver).get().cssValue(locator, cssPropertyName);
    }

    /** Checks whether the located element is displayed. */
    public static boolean isDisplayed(DriverContract driver, By locator) {
        return actions(driver).get().isDisplayed(locator);
    }

    /** Checks whether the located element is enabled. */
    public static boolean isEnabled(DriverContract driver, By locator) {
        return actions(driver).get().isEnabled(locator);
    }

    /** Checks whether the located element is selected. */
    public static boolean isSelected(DriverContract driver, By locator) {
        return actions(driver).get().isSelected(locator);
    }

    private static Actions actions(DriverContract driver) {
        if (driver != null && driver.element() instanceof Actions actions) {
            return actions;
        }
        throw new UnsupportedOperationException(
                "Element inspection and upload helpers require an Actions-backed DriverContract.");
    }
}
