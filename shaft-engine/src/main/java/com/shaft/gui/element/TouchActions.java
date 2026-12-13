package com.shaft.gui.element;

import com.shaft.properties.internal.Properties;
import com.google.common.collect.ImmutableList;
import com.google.common.collect.ImmutableMap;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.driver.internal.FluentWebDriverAction;
import com.shaft.driver.internal.WizardHelpers;
import com.shaft.gui.element.internal.ElementActionsHelper;
import com.shaft.gui.element.internal.MobileSessionStateManager;
import com.shaft.gui.element.internal.IosScrollView;
import com.shaft.gui.element.internal.ScrollMotion;
import com.shaft.gui.element.internal.WebScroll;
import com.shaft.gui.internal.image.ScreenshotManager;
import com.shaft.gui.internal.ocr.OcrWebDriverPointerActions;
import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageTarget;
import com.shaft.gui.ocr.OcrTarget;
import com.shaft.tools.io.ReportManager;
import com.shaft.validation.internal.WebDriverElementValidationsBuilder;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.flutter.SupportsFlutterCameraMocking;
import io.appium.java_client.flutter.SupportsGestureOnFlutterElements;
import io.appium.java_client.flutter.SupportsWaitingForFlutterElements;
import io.appium.java_client.flutter.commands.DoubleClickParameter;
import io.appium.java_client.flutter.commands.DragAndDropParameter;
import io.appium.java_client.flutter.commands.LongPressParameter;
import io.appium.java_client.flutter.commands.ScrollParameter;
import io.appium.java_client.flutter.commands.WaitParameter;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.ios.IOSDriver;
import org.openqa.selenium.*;
import org.openqa.selenium.interactions.*;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.time.Duration;
import java.util.HashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Locale;
import java.util.Optional;
import java.util.Base64;
import java.util.Collections;
import java.util.Arrays;

import javax.annotation.Nullable;

/**
 * Provides touch and gesture actions for mobile test automation, including
 * tap, swipe, pinch, and scroll operations on Android and iOS devices.
 *
 * <p>This class extends {@link FluentWebDriverAction} and supports method
 * chaining for fluent test composition. It works with Appium drivers for
 * native, hybrid, and mobile-web applications.
 *
 * <p><b>Usage example:</b>
 * <pre>{@code
 * driver.touch().swipeElementIntoView(targetLocator, TouchActions.SwipeDirection.DOWN)
 *       .and().element().assertThat(targetLocator).isVisible();
 * }</pre>
 *
 * @see com.shaft.driver.SHAFT.GUI.WebDriver#touch()
 */
@SuppressWarnings({"unused", "UnusedReturnValue"})
public class TouchActions extends FluentWebDriverAction {
    private Boolean appiumImagesAvailable;
    /**
     * Creates touch actions for the current driver of this thread.
     */
    public TouchActions() {
        initialize();
    }

    /**
     * Creates touch actions for the given driver.
     */
    public TouchActions(WebDriver driver) {
        initialize(driver);
    }

    /**
     * Creates touch actions for the driver managed by the given helper.
     */
    public TouchActions(DriverFactoryHelper helper) {
        initialize(helper);
    }

    @Override
    public TouchActions and() {
        return this;
    }

    /**
     * Starts a hard assertion on the located element.
     */
    public WebDriverElementValidationsBuilder assertThat(By elementLocator) {
        return new WizardHelpers.WebDriverAssertions(driverFactoryHelper).element(elementLocator);
    }

    /**
     * Starts a soft verification on the located element.
     */
    public WebDriverElementValidationsBuilder verifyThat(By elementLocator) {
        return new WizardHelpers.WebDriverVerifications(driverFactoryHelper).element(elementLocator);
    }

    /**
     * Sends a key-press via the device soft keyboard.
     *
     * @param key the key that should be pressed
     * @return a self-reference to be used to chain actions
     */
    public TouchActions nativeKeyboardKeyPress(KeyboardKeys key) {
        String testData = String.valueOf(key);
        try {
            if (driverFactoryHelper.getDriver() instanceof JavascriptExecutor javascriptExecutor) {
                new SynchronizationManager(driverFactoryHelper.getDriver()).fluentWait(false).until(d -> {
                    boolean isKeyboardShown = Boolean.parseBoolean(String.valueOf(javascriptExecutor.executeScript("mobile: isKeyboardShown")));
                    if (isKeyboardShown)
                        javascriptExecutor.executeScript("mobile: performEditorAction", key.getValue());
                    return isKeyboardShown;
                });
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Sends a key-press via the device soft keyboard.
     *
     * @param key the key name that should be pressed
     * @return a self-reference to be used to chain actions
     * @throws IllegalArgumentException when the key name is blank or unsupported
     */
    public TouchActions nativeKeyboardKeyPress(String key) {
        return nativeKeyboardKeyPress(enumValue(KeyboardKeys.class, key, "key"));
    }

    /**
     * Hides the device native soft keyboard.
     *
     * @return a self-reference to be used to chain actions
     */
    public TouchActions hideNativeKeyboard() {
        try {
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.hideKeyboard();
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                hideIosKeyboard(iosDriver);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null, rootCauseException);
        }
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), null, null, null);
        return this;
    }

    private static void hideIosKeyboard(IOSDriver iosDriver) {
        try {
            iosDriver.hideKeyboard();
            return;
        } catch (Exception hideKeyboardException) {
            for (Object args : Arrays.asList(
                    null,
                    Map.of("keys", List.of("Done")),
                    Map.of("keys", List.of("Return")))) {
                try {
                    if (args == null) {
                        iosDriver.executeScript("mobile: hideKeyboard");
                    } else {
                        iosDriver.executeScript("mobile: hideKeyboard", args);
                    }
                    return;
                } catch (Exception fallback) {
                    hideKeyboardException.addSuppressed(fallback);
                }
            }
            try {
                if (!iosDriver.isKeyboardShown()) {
                    return;
                }
            } catch (Exception shown) {
                hideKeyboardException.addSuppressed(shown);
            }
            if (hideKeyboardException instanceof RuntimeException runtime) {
                throw runtime;
            }
            throw new IllegalStateException("Failed to hide the iOS keyboard.", hideKeyboardException);
        }
    }

    /**
     * Taps an element once on a touch-enabled screen
     *
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("unchecked")
    public TouchActions tap(String elementReferenceScreenshot) {
        // Wait for element presence and get the needed data
        var objects = elementActionsHelper.waitForElementPresence(driverFactoryHelper.getDriver(), elementReferenceScreenshot);
        byte[] currentScreenImage = (byte[]) objects.get(0);
        byte[] referenceImage = (byte[]) objects.get(1);
        List<Integer> coordinates = (List<Integer>) objects.get(2);

        // Prepare screenshots for reporting
        var screenshotManager = new ScreenshotManager();
        var screenshot = screenshotManager.prepareImageForReport(currentScreenImage, "tap - Current Screen Image");
        var referenceScreenshot = screenshotManager.prepareImageForReport(referenceImage, "tap - Reference Screenshot");
        List<List<Object>> attachments = new LinkedList<>();
        attachments.add(referenceScreenshot);
        attachments.add(screenshot);

        // If coordinates are empty then OpenCV couldn't find the element on screen
        if (Collections.emptyList().equals(coordinates)) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "Couldn't find reference element on the current screen. If you can see it in the attached image then kindly consider cropping it and updating your reference image under this path \"" + elementReferenceScreenshot + "\".", null, attachments);
        } else {
            // Perform tap action by coordinates
            try {
                performCoordinateTap(coordinates);
            } catch (UnsupportedCommandException exception) {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(),
                        "referenceImage=" + elementReferenceScreenshot + ", coordinates=" + coordinates,
                        null, exception);
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(),
                    "referenceImage=" + elementReferenceScreenshot + ", coordinates=" + coordinates, attachments, null);
        }
        return this;
    }

    /**
     * Taps a screenshot target. On Appium sessions prefer Appium Images (element click in
     * driver coordinates) before OpenCV+scale mapping — BrowserStack iOS/Android window size
     * vs screenshot pixels still drifts after #5778.
     */
    public TouchActions tap(ImageTarget target) {
        try {
            if (driverFactoryHelper.getDriver() instanceof AppiumDriver) {
                try {
                    if (tapUsingAppiumImages(target)) {
                        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                                Thread.currentThread().getStackTrace()[1].getMethodName(), "typed image target", null, null);
                        return this;
                    }
                } catch (RuntimeException imagesProbeFailed) {
                    ReportManager.logDiscrete("Appium Images probe failed; falling back to local visual match.");
                }
            }
            byte[] screenshot = new ScreenshotManager().takeViewportScreenshot(driverFactoryHelper.getDriver());
            Optional<ImageMatch> match = findLocalImage(target, screenshot);
            if (match.isPresent()) {
                performCoordinateTap(mapImageCoordinates(match.orElseThrow(), screenshot));
            } else {
                throw new IllegalStateException("Image target was not found by OpenCV or Appium Images.");
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), "typed image target", null, null);
        } catch (Throwable throwable) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "typed image target", null, throwable);
        }
        return this;
    }

    /** Taps visible text resolved from a screenshot by the configured OCR provider. */
    public TouchActions tap(OcrTarget target) {
        try {
            OcrWebDriverPointerActions.click(driverFactoryHelper.getDriver(), target);
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), "OCR target=" + target.expectedText(), null, null);
        } catch (Throwable throwable) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "OCR target=" + target.expectedText(), null, throwable);
        }
        return this;
    }

    /**
     * Taps an element found by reference image, then types into the active field.
     *
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @param text                       one or more {@link CharSequence} values to type into the focused element
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("unchecked")
    public TouchActions type(String elementReferenceScreenshot, CharSequence... text) {
        var objects = elementActionsHelper.waitForElementPresence(driverFactoryHelper.getDriver(), elementReferenceScreenshot);
        byte[] currentScreenImage = (byte[]) objects.get(0);
        byte[] referenceImage = (byte[]) objects.get(1);
        List<Integer> coordinates = (List<Integer>) objects.get(2);

        var screenshotManager = new ScreenshotManager();
        var screenshot = screenshotManager.prepareImageForReport(currentScreenImage, "type - Current Screen Image");
        var referenceScreenshot = screenshotManager.prepareImageForReport(referenceImage, "type - Reference Screenshot");
        List<List<Object>> attachments = new LinkedList<>();
        attachments.add(referenceScreenshot);
        attachments.add(screenshot);

        if (Collections.emptyList().equals(coordinates)) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "Couldn't find reference element on the current screen. If you can see it in the attached image then kindly consider cropping it and updating your reference image under this path \"" + elementReferenceScreenshot + "\".", null, attachments);
        } else {
            String testData = "referenceImage=" + elementReferenceScreenshot + ", coordinates=" + coordinates;
            try {
                performCoordinateTap(coordinates);
                new Actions(driverFactoryHelper.getDriver()).sendKeys(text).perform();
            } catch (Exception exception) {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, exception);
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, attachments, null);
        }
        return this;
    }

    /**
     * Taps an element once on a touch-enabled screen
     *
     * @param elementLocator the locator of the webElement under test (By xpath, id,
     *                       selector, name ...etc.)
     * @return a self-reference to be used to chain actions
     */
    public TouchActions tap(By elementLocator) {
        new com.shaft.gui.element.internal.Actions(driverFactoryHelper).click(elementLocator);
        return this;
    }

    /**
     * Taps viewport coordinates once on a touch-enabled screen.
     *
     * @param x viewport x coordinate
     * @param y viewport y coordinate
     * @return a self-reference to be used to chain actions
     */
    public TouchActions tapByCoordinates(int x, int y) {
        String testData = "x=" + x + ", y=" + y;
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        Sequence tap = new Sequence(finger, 0);
        tap.addAction(finger.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), x, y));
        tap.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        tap.addAction(new Pause(finger, Duration.ofMillis(100)));
        tap.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        try {
            ((Interactive) driverFactoryHelper.getDriver()).perform(ImmutableList.of(tap));
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Double-Taps an element on a touch-enabled screen
     *
     * @param elementLocator the locator of the webElement under test (By xpath, id,
     *                       selector, name ...etc.)
     * @return a self-reference to be used to chain actions
     */
    public TouchActions doubleTap(By elementLocator) {
        new com.shaft.gui.element.internal.Actions(driverFactoryHelper).doubleClick(elementLocator);
        return this;
    }

    /**
     * Performs a long-tap on an element to trigger the context menu on a
     * touch-enabled screen
     *
     * @param elementLocator the locator of the webElement under test (By xpath, id,
     *                       selector, name ...etc.)
     * @return a self-reference to be used to chain actions
     */
    public TouchActions longTap(By elementLocator) {
        new com.shaft.gui.element.internal.Actions(driverFactoryHelper).clickAndHold(elementLocator);
        return this;
    }

    /**
     * Send the currently active app to the background, and return after a certain number of seconds.
     *
     * @param secondsToSpendInTheBackground number of seconds before returning to the app
     * @return a self-reference to be used to chain actions
     */
    public TouchActions sendAppToBackground(int secondsToSpendInTheBackground) {
        String testData = "seconds=" + secondsToSpendInTheBackground;
        try {
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.runAppInBackground(Duration.ofSeconds(secondsToSpendInTheBackground));
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                iosDriver.runAppInBackground(Duration.ofSeconds(secondsToSpendInTheBackground));
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null);
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Send the currently active app to the background and leave the app deactivated.
     *
     * @return a self-reference to be used to chain actions
     */
    public TouchActions sendAppToBackground() {
        return sendAppToBackground(-1);
    }

    /**
     * Activates an app that has been previously deactivated or sent to the background.
     *
     * @param appPackageName the full name for the app package that you want to activate. for example [com.apple.Preferences] or [io.appium.android.apis]
     * @return a self-reference to be used to chain actions
     */
    public TouchActions activateAppFromBackground(String appPackageName) {
        String testData = "appId=" + appPackageName;
        try {
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.activateApp(appPackageName);
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                iosDriver.activateApp(appPackageName);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null);
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Uploads a file to the device or simulator/emulator. This is particularly useful for BrowserStack
     * and other cloud-based mobile testing platforms that require files to be uploaded to the device
     * before they can be used in tests (e.g., for file upload scenarios, camera roll testing, etc.).
     * <p>
     * For Android: Uploads the file to the device's external storage or specified path.
     * For iOS: Uploads the file to the app's sandbox container.
     * <p>
     * Note: The file path on the device and the actual behavior may vary depending on the platform
     * and testing environment (local Appium vs BrowserStack vs other cloud providers).
     *
     * @param deviceFilePath the absolute path where the file should be stored on the device.
     *                       For Android example: "/sdcard/Download/sample.pdf" or "@com.example.app:id/files/sample.pdf"
     *                       For iOS example: "@com.example.app/Documents/sample.pdf"
     * @param localFilePath  the absolute or relative path to the file on the local machine that should be uploaded
     * @return a self-reference to be used to chain actions
     */
    public TouchActions pushFile(String deviceFilePath, String localFilePath) {
        try {
            File localFile = new File(localFilePath);
            if (!localFile.exists()) {
                throw new IOException("Local file not found: " + localFile.getAbsolutePath());
            }
            
            byte[] fileContent = Files.readAllBytes(localFile.toPath());
            
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.pushFile(deviceFilePath, fileContent);
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                iosDriver.pushFile(deviceFilePath, fileContent);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
                return this;
            }
            
            String testData = "Device Path: \"" + deviceFilePath + "\", Local File: \"" + localFile.getAbsolutePath() + "\"";
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null, rootCauseException);
        }
        return this;
    }

    /**
     * Uploads a file to the device or simulator/emulator using a File object. This is particularly useful for BrowserStack
     * and other cloud-based mobile testing platforms that require files to be uploaded to the device
     * before they can be used in tests (e.g., for file upload scenarios, camera roll testing, etc.).
     * <p>
     * For Android: Uploads the file to the device's external storage or specified path.
     * For iOS: Uploads the file to the app's sandbox container.
     * <p>
     * Note: The file path on the device and the actual behavior may vary depending on the platform
     * and testing environment (local Appium vs BrowserStack vs other cloud providers).
     *
     * @param deviceFilePath the absolute path where the file should be stored on the device.
     *                       For Android example: "/sdcard/Download/sample.pdf" or "@com.example.app:id/files/sample.pdf"
     *                       For iOS example: "@com.example.app/Documents/sample.pdf"
     * @param localFile      the File object representing the file on the local machine that should be uploaded
     * @return a self-reference to be used to chain actions
     */
    public TouchActions pushFile(String deviceFilePath, File localFile) {
        try {
            if (!localFile.exists()) {
                throw new IOException("Local file not found: " + localFile.getAbsolutePath());
            }
            
            byte[] fileContent = Files.readAllBytes(localFile.toPath());
            
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.pushFile(deviceFilePath, fileContent);
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                iosDriver.pushFile(deviceFilePath, fileContent);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
                return this;
            }
            
            String testData = "Device Path: \"" + deviceFilePath + "\", Local File: \"" + localFile.getAbsolutePath() + "\"";
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null, rootCauseException);
        }
        return this;
    }

    /**
     * Downloads a file from the device or simulator/emulator to the local machine. This is useful for
     * retrieving files that were generated or modified during test execution on mobile devices.
     * <p>
     * For Android: Downloads the file from the device's file system.
     * For iOS: Downloads the file from the app's sandbox container.
     * <p>
     * Note: The file path on the device and the actual behavior may vary depending on the platform
     * and testing environment (local Appium vs BrowserStack vs other cloud providers).
     *
     * @param deviceFilePath    the absolute path to the file on the device that should be downloaded.
     *                          For Android example: "/sdcard/Download/sample.pdf"
     *                          For iOS example: "@com.example.app/Documents/sample.pdf"
     * @param localFilePath     the absolute or relative path where the downloaded file should be saved on the local machine
     * @return a self-reference to be used to chain actions
     */
    public TouchActions pullFile(String deviceFilePath, String localFilePath) {
        try {
            byte[] fileContent;
            
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                fileContent = androidDriver.pullFile(deviceFilePath);
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                fileContent = iosDriver.pullFile(deviceFilePath);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null);
                return this;
            }
            
            File localFile = new File(localFilePath);
            File parentDir = localFile.getParentFile();
            if (parentDir != null && !parentDir.exists()) {
                Files.createDirectories(parentDir.toPath());
            }
            
            Files.write(localFile.toPath(), fileContent);
            
            String testData = "Device Path: \"" + deviceFilePath + "\", Local File: \"" + localFile.getAbsolutePath() + "\"";
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), null, rootCauseException);
        }
        return this;
    }

    /**
     * Swipes the sourceElement onto the destinationElement on a touch-enabled
     * screen
     *
     * @param sourceElementLocator      the locator of the webElement that needs to
     *                                  be swiped (By xpath, id, selector, name
     *                                  ...etc.)
     * @param destinationElementLocator the locator of the webElement that you'll
     *                                  drop the sourceElement on (By xpath, id,
     *                                  selector, name ...etc.)
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeToElement(By sourceElementLocator, By destinationElementLocator) {
        new com.shaft.gui.element.internal.Actions(driverFactoryHelper).dragAndDrop(sourceElementLocator, destinationElementLocator);
        return this;
    }

    /**
     * Swipes an element with the desired x and y offset. Swiping direction is
     * determined by the positive/negative nature of the offset. Swiping destination
     * is determined by the value of the offset.
     *
     * @param elementLocator the locator of the webElement under test (By xpath, id,
     *                       selector, name ...etc.)
     * @param xOffset        the horizontal offset by which the element should be
     *                       swiped. positive value is "right" and negative value is
     *                       "left"
     * @param yOffset        the vertical offset by which the element should be
     *                       swiped. positive value is "down" and negative value is
     *                       "up"
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeByOffset(By elementLocator, int xOffset, int yOffset) {
        new com.shaft.gui.element.internal.Actions(driverFactoryHelper).dragAndDropByOffset(elementLocator, xOffset, yOffset);
        return this;
    }

    /**
     * Swipes between viewport coordinates on a touch-enabled screen.
     *
     * @param startX starting viewport x coordinate
     * @param startY starting viewport y coordinate
     * @param endX ending viewport x coordinate
     * @param endY ending viewport y coordinate
     * @param durationMillis swipe duration in milliseconds
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeByCoordinates(int startX, int startY, int endX, int endY, int durationMillis) {
        String testData = "startX=" + startX + ", startY=" + startY + ", endX=" + endX
                + ", endY=" + endY + ", durationMillis=" + Math.max(durationMillis, 100);
        PointerInput finger = new PointerInput(PointerInput.Kind.TOUCH, "finger");
        Sequence swipe = new Sequence(finger, 0);
        swipe.addAction(finger.createPointerMove(Duration.ZERO, PointerInput.Origin.viewport(), startX, startY));
        swipe.addAction(finger.createPointerDown(PointerInput.MouseButton.LEFT.asArg()));
        swipe.addAction(finger.createPointerMove(Duration.ofMillis(Math.max(durationMillis, 100)),
                PointerInput.Origin.viewport(), endX, endY));
        swipe.addAction(finger.createPointerUp(PointerInput.MouseButton.LEFT.asArg()));
        try {
            ((Interactive) driverFactoryHelper.getDriver()).perform(ImmutableList.of(swipe));
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Attempts to scroll the element into view in case of native mobile elements.
     *
     * @param targetElementLocator the locator of the webElement under test (By xpath, id,
     *                             selector, name ...etc.)
     * @param swipeDirection       SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeElementIntoView(By targetElementLocator, SwipeDirection swipeDirection) {
        return swipeElementIntoView(null, targetElementLocator, swipeDirection);
    }

    /**
     * Attempts to scroll the element into view in case of native mobile elements.
     *
     * @param targetElementLocator the locator of the target element
     * @param swipeDirection       swipe direction name: DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     * @throws IllegalArgumentException when the swipe direction is blank or unsupported
     */
    public TouchActions swipeElementIntoView(By targetElementLocator, String swipeDirection) {
        return swipeElementIntoView(targetElementLocator,
                enumValue(SwipeDirection.class, swipeDirection, "swipeDirection"));
    }

    /**
     * Swipes until the current view can no longer scroll in the requested direction.
     *
     * @param swipeDirection SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeToEndOfView(SwipeDirection swipeDirection) {
        return swipeToEndOfView(null, swipeDirection);
    }

    /**
     * Swipes inside a scrollable element until it can no longer scroll in the requested direction.
     *
     * @param scrollableElementLocator the locator of the scrollable element, or {@code null} for the whole view
     * @param swipeDirection SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeToEndOfView(By scrollableElementLocator, SwipeDirection swipeDirection) {
        String testData = "direction=" + swipeDirection;
        try {
            swipeToEndOfViewInternal(scrollableElementLocator, swipeDirection);
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), scrollableElementLocator,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Throwable throwable) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, scrollableElementLocator, throwable);
        }
        return this;
    }

    /**
     * Waits until a specific element is now visible on the current screen
     *
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("unchecked")
    public TouchActions waitUntilElementIsVisible(String elementReferenceScreenshot) {
        var visualIdentificationObjects = elementActionsHelper.waitForElementPresence(driverFactoryHelper.getDriver(), elementReferenceScreenshot);
        byte[] currentScreenImage = (byte[]) visualIdentificationObjects.get(0);
        byte[] referenceImage = (byte[]) visualIdentificationObjects.get(1);
        List<Integer> coordinates = (List<Integer>) visualIdentificationObjects.get(2);

        // prepare attachments
        var screenshotManager = new ScreenshotManager();
        var screenshot = screenshotManager.prepareImageForReport(currentScreenImage, "waitUntilElementIsVisible - Current Screen Image");
        var referenceScreenshot = screenshotManager.prepareImageForReport(referenceImage, "waitUntilElementIsVisible - Reference Screenshot");
        List<List<Object>> attachments = new LinkedList<>();
        attachments.add(referenceScreenshot);
        attachments.add(screenshot);

        if (!Collections.emptyList().equals(coordinates)) {
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), null, attachments, null);
        } else {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "Couldn't find reference element on the current screen. If you can see it in the attached image then kindly consider cropping it and updating your reference image under this path \"" + elementReferenceScreenshot + "\".", null, attachments);
        }
        return this;
    }

    /**
     * Waits until a specific reference image is no longer visible on the current screen.
     *
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("unchecked")
    public TouchActions waitUntilElementIsNotVisible(String elementReferenceScreenshot) {
        var visualIdentificationObjects = elementActionsHelper.waitForElementInvisibility(driverFactoryHelper.getDriver(), elementReferenceScreenshot);
        byte[] currentScreenImage = (byte[]) visualIdentificationObjects.get(0);
        byte[] referenceImage = (byte[]) visualIdentificationObjects.get(1);
        List<Integer> coordinates = (List<Integer>) visualIdentificationObjects.get(2);

        var screenshotManager = new ScreenshotManager();
        var screenshot = screenshotManager.prepareImageForReport(currentScreenImage, "waitUntilElementIsNotVisible - Current Screen Image");
        var referenceScreenshot = screenshotManager.prepareImageForReport(referenceImage, "waitUntilElementIsNotVisible - Reference Screenshot");
        List<List<Object>> attachments = new LinkedList<>();
        attachments.add(referenceScreenshot);
        attachments.add(screenshot);

        if (Collections.emptyList().equals(coordinates)) {
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), null, attachments, null);
        } else {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(),
                    "Reference element is still visible on the current screen or the reference image is missing: \""
                            + elementReferenceScreenshot + "\".",
                    null, attachments);
        }
        return this;
    }

    /**
     * Attempts to scroll element into view using the new W3C compliant actions for android and ios and AI for image identification
     *
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @param swipeDirection             SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeElementIntoView(String elementReferenceScreenshot, SwipeDirection swipeDirection) {
        return swipeElementIntoView(null, elementReferenceScreenshot, swipeDirection);
    }

    /** Scrolls in any supported direction until a screenshot target is visible. */
    public TouchActions swipeElementIntoView(ImageTarget target, SwipeDirection swipeDirection) {
        return swipeImageOrTextIntoView(null, target, null, swipeDirection);
    }

    /** Scrolls inside a container in any supported direction until a screenshot target is visible. */
    public TouchActions swipeElementIntoView(By scrollableElementLocator, ImageTarget target,
                                             SwipeDirection swipeDirection) {
        return swipeImageOrTextIntoView(scrollableElementLocator, target, null, swipeDirection);
    }

    /** Scrolls in any supported direction until OCR resolves the requested visible text. */
    public TouchActions swipeElementIntoView(OcrTarget target, SwipeDirection swipeDirection) {
        return swipeImageOrTextIntoView(null, null, target, swipeDirection);
    }

    /** Scrolls inside a container in any supported direction until OCR resolves the visible text. */
    public TouchActions swipeElementIntoView(By scrollableElementLocator, OcrTarget target,
                                             SwipeDirection swipeDirection) {
        return swipeImageOrTextIntoView(scrollableElementLocator, null, target, swipeDirection);
    }

    private static final TouchActionsScrollHelper.SwipeBridge SWIPE_BRIDGE = new TouchActionsScrollHelper.SwipeBridge(
            (direction, width, height) -> {
                ScrollMotion.Box box = ScrollMotion.nullContainerBox(SwipeDirection.valueOf(direction), width, height);
                return new int[]{box.left(), box.top(), box.width(), box.height()};
            },
            direction -> ScrollMotion.opposite(SwipeDirection.valueOf(direction)).name(),
            (direction, rect) -> IosScrollView.dragParameters(SwipeDirection.valueOf(direction), rect),
            IosScrollView.SCROLL_VIEW,
            IosScrollView.DRAG_DURATION_SECONDS,
            IosScrollView::pickTallest,
            (moved, movedEarlier, oppositeTried) -> ScrollMotion.classify(moved, movedEarlier, oppositeTried).name(),
            (moved, movedEarlier, oppositeTried) -> ScrollMotion.step(moved, movedEarlier, oppositeTried).name());

    private TouchActions swipeImageOrTextIntoView(By scrollableElementLocator, ImageTarget imageTarget, OcrTarget ocrTarget,
                                                   SwipeDirection swipeDirection) {
        try {
            if (TouchActionsVisualHelper.swipeImageOrTextIntoView(driverFactoryHelper, elementActionsHelper, SWIPE_BRIDGE,
                    () -> appiumImagesAvailable, val -> appiumImagesAvailable = val,
                    scrollableElementLocator, imageTarget, ocrTarget, swipeDirection.name())) {
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), "direction=" + swipeDirection, null, null);
                return this;
            }
        } catch (Throwable throwable) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "direction=" + swipeDirection, null, throwable);
        }
        return this;
    }

    /**
     * Attempts to scroll element into view using the new W3C compliant actions for android and ios and AI for image identification
     *
     * @param scrollableElementLocator   the locator of the container/view/scrollable webElement that the scroll action will be performed inside
     * @param elementReferenceScreenshot relative path to the reference image from the local object repository
     * @param swipeDirection             SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    @SuppressWarnings("unchecked")
    public TouchActions swipeElementIntoView(By scrollableElementLocator, String elementReferenceScreenshot, SwipeDirection swipeDirection) {
        // Prepare attachments for reporting
        List<List<Object>> attachments = new LinkedList<>();
        try {
            //noinspection CaughtExceptionImmediatelyRethrown
            try {
                var visualIdentificationObjects = attemptToSwipeElementIntoViewByImage(scrollableElementLocator, elementReferenceScreenshot, swipeDirection);
                byte[] currentScreenImage = (byte[]) visualIdentificationObjects.get(0);
                byte[] referenceImage = (byte[]) visualIdentificationObjects.get(1);
                List<Integer> coordinates = (List<Integer>) visualIdentificationObjects.get(2);

                // prepare attachments
                var screenshotManager = new ScreenshotManager();
                var screenshot = screenshotManager.prepareImageForReport(currentScreenImage, "swipeElementIntoView - Current Screen Image");
                var referenceScreenshot = screenshotManager.prepareImageForReport(referenceImage, "swipeElementIntoView - Reference Screenshot");
                attachments.add(referenceScreenshot);
                attachments.add(screenshot);

                // If coordinates are empty then OpenCV couldn't find the element on screen
                if (Collections.emptyList().equals(coordinates)) {
                    elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "Couldn't find reference element on the current screen. If you can see it in the attached image then kindly consider cropping it and updating your reference image.", null, attachments);
                }
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), null, attachments, null);
            } catch (RuntimeException runtimeException) {
                // issue #4341: ElementActionsHelper#failAction (called above on the empty-coordinates
                // branch) now throws RuntimeException instead of AssertionError -- bubble it up as-is
                // instead of falling into the generic Exception handler below and re-reporting/re-wrapping
                // an already-reported failure a redundant extra time.
                throw runtimeException;
            } catch (Exception exception) {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), "Couldn't find reference element on the current screen. If you can see it in the attached image then kindly consider cropping it and updating your reference image.", null, attachments, exception);
            }
        } catch (Throwable throwable) {
            // has to be throwable to catch assertion errors in case element was not found
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), scrollableElementLocator, throwable);
        }
        return this;
    }

    /**
     * Attempts to scroll element into view using the new W3C compliant actions for android and ios
     *
     * @param scrollableElementLocator the locator of the container/view/scrollable webElement that the scroll action will be performed inside
     * @param targetElementLocator     the locator of the webElement that you want to scroll to under test (By xpath, id,
     *                                 selector, name ...etc.)
     * @param swipeDirection           SwipeDirection.DOWN, UP, RIGHT, or LEFT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeElementIntoView(By scrollableElementLocator, By targetElementLocator, SwipeDirection swipeDirection) {
        // Fix issue #641 Element locator is NULL by make internalScrollableElementLocator can be null and the condition become 'OR' not 'AND'
        String testData = "direction=" + swipeDirection;
        try {
            try {
                if (driverFactoryHelper.getDriver() instanceof AppiumDriver appiumDriver) {
                    // appium native application
                    boolean isElementFound = targetElementLocator instanceof AppiumBy.FlutterBy flutterTarget
                            ? attemptFlutterScrollTillVisible(appiumDriver, flutterTarget, scrollableElementLocator, swipeDirection)
                            : attemptW3cCompliantActionsScroll(swipeDirection, scrollableElementLocator, targetElementLocator);
                    if (!isElementFound) {
                        elementActionsHelper.failAction(appiumDriver, testData, targetElementLocator);
                    }
                } else {
                    // regular touch screen device
                    WebElement targetElement = (WebElement) elementActionsHelper.identifyUniqueElement(
                            driverFactoryHelper.getDriver(), targetElementLocator).get(1);
                    WebElement containerElement = scrollableElementLocator == null ? null
                            : (WebElement) elementActionsHelper.identifyUniqueElement(
                            driverFactoryHelper.getDriver(), scrollableElementLocator).get(1);
                    if (!WebScroll.scrollIntoView(driverFactoryHelper.getDriver(), targetElement, containerElement)) {
                        throw new IllegalStateException("Element is still outside the viewport after scrolling.");
                    }
                }
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), targetElementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } catch (UnsupportedCommandException unsupportedCommandException) {
                throw unsupportedCommandException;
            } catch (Exception e) {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, targetElementLocator, e);
            }
        } catch (Throwable throwable) {
            // has to be throwable to catch assertion errors in case element was not found
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, scrollableElementLocator, throwable);
        }
        return this;
    }

    /**
     * Attempts to scroll element into view using androidUIAutomator
     *
     * @param targetText element text to be used to swipe it into view
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeElementIntoView(String targetText) {
        String testData = "targetText=" + targetText + ", movement=VERTICAL";
        try {
            ElementActionsHelper.safeFindElement(driverFactoryHelper.getDriver(), AppiumBy.androidUIAutomator("new UiScrollable(new UiSelector().scrollable(true))"
                    + ".scrollIntoView(new UiSelector().textContains(\"" + targetText + "\"))"));
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Throwable rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Attempts to scroll element into view using androidUIAutomator
     *
     * @param targetText element text to be used to swipe it into view
     * @param movement   SwipeMovement.VERTICAL or HORIZONTAL
     * @return a self-reference to be used to chain actions
     */
    public TouchActions swipeElementIntoView(String targetText, SwipeMovement movement) {
        String testData = "targetText=" + targetText + ", movement=" + movement;
        try {
            switch (movement) {
                case VERTICAL:
                    ElementActionsHelper.safeFindElement(driverFactoryHelper.getDriver(), AppiumBy.androidUIAutomator("new UiScrollable(new UiSelector().scrollable(true))"
                            + ".scrollIntoView(new UiSelector().textContains(\"" + targetText + "\"))"));
                    break;
                case HORIZONTAL:
                    ElementActionsHelper.safeFindElement(driverFactoryHelper.getDriver(), AppiumBy.androidUIAutomator("new UiScrollable(new UiSelector().scrollable(true)).setAsHorizontalList().scrollIntoView("
                            + "new UiSelector().textContains(\"" + targetText + "\"));"));
                    break;
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Throwable rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Attempts to scroll Android text into view using androidUIAutomator.
     *
     * @param targetText target text to be used to swipe it into view
     * @param movement   swipe movement name: VERTICAL or HORIZONTAL
     * @return a self-reference to be used to chain actions
     * @throws IllegalArgumentException when the movement is blank or unsupported
     */
    public TouchActions swipeElementIntoView(String targetText, String movement) {
        return swipeElementIntoView(targetText, enumValue(SwipeMovement.class, movement, "movement"));
    }

    /**
     * Rotate between portrait and landscape modes
     *
     * @param orientation ScreenOrientation.LANDSCAPE or PORTRAIT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions rotate(ScreenOrientation orientation) {
        String testData = "orientation=" + orientation;
        try {
            if (driverFactoryHelper.getDriver() instanceof AndroidDriver androidDriver) {
                androidDriver.rotate(orientation);
            } else if (driverFactoryHelper.getDriver() instanceof IOSDriver iosDriver) {
                iosDriver.rotate(orientation);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null);
            }
            elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                    Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Rotate between portrait and landscape modes.
     *
     * @param orientation orientation name: PORTRAIT or LANDSCAPE
     * @return a self-reference to be used to chain actions
     * @throws IllegalArgumentException when the orientation is blank or unsupported
     */
    public TouchActions rotate(String orientation) {
        return rotate(enumValue(ScreenOrientation.class, orientation, "orientation"));
    }

    /**
     * Waits for a Flutter widget to become visible, using {@link SupportsWaitingForFlutterElements#waitForVisible}
     * against the Flutter integration driver's own widget tree -- unlike native visibility waits, this works
     * against a bare FlutterView with no native scrollable/overlay. Requires both a Flutter integration driver
     * session and an {@link AppiumBy.FlutterBy} locator; anything else fails the action.
     *
     * @param elementLocator an {@link AppiumBy.FlutterBy} locator identifying the target Flutter widget
     * @return a self-reference to be used to chain actions
     */
    public TouchActions waitForVisible(By elementLocator) {
        return waitForVisible(elementLocator, null);
    }

    /**
     * Waits for a Flutter widget to become visible within the given timeout, using
     * {@link SupportsWaitingForFlutterElements#waitForVisible}.
     *
     * @param elementLocator an {@link AppiumBy.FlutterBy} locator identifying the target Flutter widget
     * @param timeout        the maximum duration to wait, or {@code null} to use the Flutter driver default
     * @return a self-reference to be used to chain actions
     */
    public TouchActions waitForVisible(By elementLocator, Duration timeout) {
        String testData = "locator=" + elementLocator + (timeout != null ? ", timeout=" + timeout : "");
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsWaitingForFlutterElements flutterDriver
                    && elementLocator instanceof AppiumBy.FlutterBy flutterLocator) {
                var parameter = new WaitParameter().setLocator(flutterLocator);
                if (timeout != null) {
                    parameter.setTimeout(timeout);
                }
                flutterDriver.waitForVisible(parameter);
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), elementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator, rootCauseException);
        }
        return this;
    }

    /**
     * Waits for a Flutter widget to become absent, using {@link SupportsWaitingForFlutterElements#waitForInVisible}
     * against the Flutter integration driver's own widget tree. Requires both a Flutter integration driver
     * session and an {@link AppiumBy.FlutterBy} locator; anything else fails the action.
     *
     * @param elementLocator an {@link AppiumBy.FlutterBy} locator identifying the target Flutter widget
     * @return a self-reference to be used to chain actions
     */
    public TouchActions waitForAbsent(By elementLocator) {
        return waitForAbsent(elementLocator, null);
    }

    /**
     * Waits for a Flutter widget to become absent within the given timeout, using
     * {@link SupportsWaitingForFlutterElements#waitForInVisible}.
     *
     * @param elementLocator an {@link AppiumBy.FlutterBy} locator identifying the target Flutter widget
     * @param timeout        the maximum duration to wait, or {@code null} to use the Flutter driver default
     * @return a self-reference to be used to chain actions
     */
    public TouchActions waitForAbsent(By elementLocator, Duration timeout) {
        String testData = "locator=" + elementLocator + (timeout != null ? ", timeout=" + timeout : "");
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsWaitingForFlutterElements flutterDriver
                    && elementLocator instanceof AppiumBy.FlutterBy flutterLocator) {
                var parameter = new WaitParameter().setLocator(flutterLocator);
                if (timeout != null) {
                    parameter.setTimeout(timeout);
                }
                flutterDriver.waitForInVisible(parameter);
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), elementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator, rootCauseException);
        }
        return this;
    }

    /**
     * Performs a Flutter-native double-click on the target widget, using
     * {@link SupportsGestureOnFlutterElements#performDoubleClick}. Unlike {@link #doubleTap(By)}, this drives
     * Flutter's own synthetic gesture command instead of native touch events, so it works against a bare
     * FlutterView. Requires a Flutter integration driver session; anything else fails the action.
     *
     * @param elementLocator the locator of the target Flutter widget
     * @return a self-reference to be used to chain actions
     */
    public TouchActions performDoubleClick(By elementLocator) {
        String testData = "locator=" + elementLocator;
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsGestureOnFlutterElements flutterDriver) {
                WebElement element = (WebElement) elementActionsHelper.identifyUniqueElement(driverFactoryHelper.getDriver(), elementLocator).get(1);
                flutterDriver.performDoubleClick(new DoubleClickParameter().setElement(element));
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), elementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator, rootCauseException);
        }
        return this;
    }

    /**
     * Performs a Flutter-native long-press on the target widget, using
     * {@link SupportsGestureOnFlutterElements#performLongPress}. Unlike {@link #longTap(By)}, this drives
     * Flutter's own synthetic gesture command instead of native touch events, so it works against a bare
     * FlutterView. Requires a Flutter integration driver session; anything else fails the action.
     *
     * @param elementLocator the locator of the target Flutter widget
     * @return a self-reference to be used to chain actions
     */
    public TouchActions performLongPress(By elementLocator) {
        String testData = "locator=" + elementLocator;
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsGestureOnFlutterElements flutterDriver) {
                WebElement element = (WebElement) elementActionsHelper.identifyUniqueElement(driverFactoryHelper.getDriver(), elementLocator).get(1);
                flutterDriver.performLongPress(new LongPressParameter().setElement(element));
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), elementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, elementLocator, rootCauseException);
        }
        return this;
    }

    /**
     * Performs a Flutter-native drag-and-drop between two widgets, using
     * {@link SupportsGestureOnFlutterElements#performDragAndDrop}. Unlike {@link #swipeToElement(By, By)}, this
     * drives Flutter's own synthetic gesture command instead of native touch events, so it works against a bare
     * FlutterView. Requires a Flutter integration driver session; anything else fails the action.
     *
     * @param sourceElementLocator the locator of the widget to drag
     * @param targetElementLocator the locator of the widget to drop onto
     * @return a self-reference to be used to chain actions
     */
    public TouchActions performDragAndDrop(By sourceElementLocator, By targetElementLocator) {
        String testData = "source=" + sourceElementLocator + ", target=" + targetElementLocator;
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsGestureOnFlutterElements flutterDriver) {
                WebElement source = (WebElement) elementActionsHelper.identifyUniqueElement(driverFactoryHelper.getDriver(), sourceElementLocator).get(1);
                WebElement target = (WebElement) elementActionsHelper.identifyUniqueElement(driverFactoryHelper.getDriver(), targetElementLocator).get(1);
                flutterDriver.performDragAndDrop(new DragAndDropParameter(source, target));
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), targetElementLocator,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, targetElementLocator);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, targetElementLocator, rootCauseException);
        }
        return this;
    }

    /**
     * Injects a mock camera image into the Flutter application, using
     * {@link SupportsFlutterCameraMocking#injectMockImage(File)}. Useful for QR/scanner flow testing. Requires a
     * Flutter integration driver session; anything else fails the action and returns {@code null}.
     * <p>
     * Intentionally breaks the fluent chain (like {@link com.shaft.gui.element.AlertActions#getAlertText()}):
     * the returned image id is required by {@link #activateInjectedImage(String)}.
     *
     * @param image the image file to inject (must be in PNG format)
     * @return a unique id for the injected image, or {@code null} if the action failed
     */
    public String injectMockImage(File image) {
        String testData = "image=" + image;
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsFlutterCameraMocking flutterDriver) {
                String imageId = flutterDriver.injectMockImage(image);
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
                return imageId;
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null);
                return null;
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
            return null;
        }
    }

    /**
     * Activates a previously injected mock camera image, using
     * {@link SupportsFlutterCameraMocking#activateInjectedImage(String)}. Requires a Flutter integration driver
     * session; anything else fails the action.
     *
     * @param imageId the id returned by {@link #injectMockImage(File)}
     * @return a self-reference to be used to chain actions
     */
    public TouchActions activateInjectedImage(String imageId) {
        String testData = "imageId=" + imageId;
        try {
            if (driverFactoryHelper.getDriver() instanceof SupportsFlutterCameraMocking flutterDriver) {
                flutterDriver.activateInjectedImage(imageId);
                elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null,
                        Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
            } else {
                elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null);
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        return this;
    }

    /**
     * Saves the active Appium session capabilities to a JSON file, so a later test run can reuse
     * the same device/app configuration without re-resolving it.
     *
     * <p>Example:
     * <pre>{@code
     * driver.touch().saveSessionCapabilities("target/mobile-session-cache/device.json");
     * }</pre>
     *
     * @param filePath target JSON file path
     * @return a self-reference to be used to chain actions
     */
    public TouchActions saveSessionCapabilities(String filePath) {
        WebDriver driver = driverFactoryHelper.getDriver();
        try {
            MobileSessionStateManager.saveCapabilities(driver, filePath);
            elementActionsHelper.passAction(driver, null, Thread.currentThread().getStackTrace()[1].getMethodName(), filePath, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driver, filePath, null, rootCauseException);
        }
        return this;
    }

    /**
     * Loads previously saved Appium session capabilities from a JSON file.
     *
     * <p>This is a static method because capabilities must be known before a driver session exists.
     * Example:
     * <pre>{@code
     * MutableCapabilities capabilities = TouchActions.loadSessionCapabilities("target/mobile-session-cache/device.json");
     * SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver(DriverFactory.DriverType.APPIUM_MOBILE_NATIVE, capabilities);
     * }</pre>
     *
     * @param filePath source JSON file path
     * @return capabilities restored from the file
     */
    public static MutableCapabilities loadSessionCapabilities(String filePath) {
        return MobileSessionStateManager.loadCapabilities(filePath);
    }

    /**
     * Saves a snapshot of the current mobile app state (active app, context, orientation, window size)
     * to a JSON file.
     *
     * <p>Example:
     * <pre>{@code
     * driver.touch().saveAppState("target/mobile-session-cache/app-state.json");
     * }</pre>
     *
     * @param filePath target JSON file path
     * @return a self-reference to be used to chain actions
     */
    public TouchActions saveAppState(String filePath) {
        WebDriver driver = driverFactoryHelper.getDriver();
        try {
            MobileSessionStateManager.saveAppState(driver, filePath);
            elementActionsHelper.passAction(driver, null, Thread.currentThread().getStackTrace()[1].getMethodName(), filePath, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driver, filePath, null, rootCauseException);
        }
        return this;
    }

    /**
     * Restores what is restorable of a previously saved mobile app-state snapshot on the current
     * live session: re-activates the app, switches context, and rotates the device when supported.
     * Unsupported restore steps are skipped silently.
     *
     * <p>Example:
     * <pre>{@code
     * driver.touch().loadAppState("target/mobile-session-cache/app-state.json");
     * }</pre>
     *
     * @param filePath source JSON file path
     * @return a self-reference to be used to chain actions
     */
    public TouchActions loadAppState(String filePath) {
        WebDriver driver = driverFactoryHelper.getDriver();
        try {
            MobileSessionStateManager.loadAppState(driver, filePath);
            elementActionsHelper.passAction(driver, null, Thread.currentThread().getStackTrace()[1].getMethodName(), filePath, null, null);
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driver, filePath, null, rootCauseException);
        }
        return this;
    }

    private static <T extends Enum<T>> T enumValue(Class<T> enumType, String value, String parameterName) {
        if (value == null || value.isBlank()) {
            throw new IllegalArgumentException(parameterName + " must not be blank.");
        }
        try {
            return Enum.valueOf(enumType, value.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException exception) {
            throw new IllegalArgumentException("Unsupported " + parameterName + ": " + value, exception);
        }
    }

    private List<Object> attemptToSwipeElementIntoViewByImage(By scrollableElementLocator, String targetElementImage, SwipeDirection swipeDirection) {
        return TouchActionsVisualHelper.attemptToSwipeElementIntoViewByImage(
                driverFactoryHelper, elementActionsHelper, SWIPE_BRIDGE, scrollableElementLocator, targetElementImage, swipeDirection.name());
    }

    private void performCoordinateTap(List<Integer> coordinates) {
        TouchActionsVisualHelper.performCoordinateTap(driverFactoryHelper, coordinates);
    }

    private Optional<ImageMatch> findLocalImage(ImageTarget target, byte[] screenshot) {
        return TouchActionsVisualHelper.findLocalImage(driverFactoryHelper, target, screenshot);
    }

    private List<Integer> mapImageCoordinates(ImageMatch match, byte[] screenshot) {
        return TouchActionsVisualHelper.mapImageCoordinates(driverFactoryHelper, match, screenshot);
    }

    private Optional<WebElement> findUsingAppiumImages(ImageTarget target) {
        return TouchActionsVisualHelper.findUsingAppiumImages(
                driverFactoryHelper, () -> appiumImagesAvailable, val -> appiumImagesAvailable = val, target);
    }

    private boolean tapUsingAppiumImages(ImageTarget target) {
        Optional<WebElement> element = findUsingAppiumImages(target);
        element.ifPresent(WebElement::click);
        return element.isPresent();
    }

    boolean displayedExactText(String text) {
        return TouchActionsVisualHelper.displayedExactText(driverFactoryHelper, text);
    }

    private void swipeToEndOfViewInternal(By scrollableElementLocator, SwipeDirection swipeDirection) {
        TouchActionsScrollHelper.swipeToEndOfViewInternal(
                driverFactoryHelper::getDriver, elementActionsHelper, SWIPE_BRIDGE, scrollableElementLocator, swipeDirection.name());
    }

    private boolean attemptW3cCompliantActionsScroll(SwipeDirection swipeDirection, By scrollableElementLocator, By targetElementLocator) {
        return TouchActionsScrollHelper.attemptW3cCompliantActionsScroll(
                driverFactoryHelper::getDriver, elementActionsHelper, SWIPE_BRIDGE, swipeDirection.name(), scrollableElementLocator, targetElementLocator);
    }

    // Invoked reflectively by AndroidTouchActionsCoverageUnitTest.
    @SuppressWarnings({"UnusedMethod", "NonApiType"})
    private HashMap<Object, Object> prepareParameters(SwipeDirection direction,
                                                      @Nullable By scrollableElementLocator,
                                                      @Nullable By targetElementLocator) {
        return new HashMap<>(TouchActionsScrollHelper.prepareParameters(
                driverFactoryHelper::getDriver, elementActionsHelper, SWIPE_BRIDGE,
                direction.name(), scrollableElementLocator, targetElementLocator));
    }

    // Invoked reflectively by AndroidTouchActionsCoverageUnitTest.
    @SuppressWarnings({"UnusedMethod", "NonApiType"})
    private boolean performW3cCompliantScroll(HashMap<Object, Object> scrollParameters, boolean isFirstAttempt) {
        return TouchActionsScrollHelper.performW3cCompliantScroll(
                driverFactoryHelper::getDriver, scrollParameters, isFirstAttempt);
    }

    // Invoked reflectively by AndroidTouchActionsCoverageUnitTest.
    @SuppressWarnings("UnusedMethod")
    private static ScrollParameter.ScrollDirection mapToFlutterScrollDirection(SwipeDirection direction) {
        return TouchActionsScrollHelper.mapToFlutterScrollDirection(direction.name());
    }

    private boolean attemptFlutterScrollTillVisible(AppiumDriver appiumDriver, AppiumBy.FlutterBy targetElementLocator,
                                                      By scrollableElementLocator, SwipeDirection swipeDirection) {
        return TouchActionsScrollHelper.attemptFlutterScrollTillVisible(
                appiumDriver, targetElementLocator, scrollableElementLocator, swipeDirection.name());
    }

    private void attemptPinchToZoomIn() {
        TouchActionsScrollHelper.attemptPinchToZoomIn(driverFactoryHelper::getDriver);
    }

    private void attemptPinchToZoomOut() {
        TouchActionsScrollHelper.attemptPinchToZoomOut(driverFactoryHelper::getDriver);
    }

    /**
     * Attempts to zoom the current screen IN/ OUT in case of zoom enabled screen.
     *
     * @param zoomDirection ZoomDirection.IN or OUT
     * @return a self-reference to be used to chain actions
     */
    public TouchActions pinchToZoom(ZoomDirection zoomDirection) {
        String testData = String.valueOf(zoomDirection);
        try {
            switch (zoomDirection) {
                case IN -> attemptPinchToZoomIn();
                case OUT -> attemptPinchToZoomOut();
            }
        } catch (Exception rootCauseException) {
            elementActionsHelper.failAction(driverFactoryHelper.getDriver(), testData, null, rootCauseException);
        }
        elementActionsHelper.passAction(driverFactoryHelper.getDriver(), null, Thread.currentThread().getStackTrace()[1].getMethodName(), testData, null, null);
        return this;
    }

    public enum ZoomDirection {
        IN, OUT
    }

    /**
     * SwipeDirection; swiping UP means the screen will move downwards
     */
    public enum SwipeDirection {
        UP, DOWN, LEFT, RIGHT
    }

    public enum SwipeMovement {
        HORIZONTAL, VERTICAL
    }

    public enum KeyboardKeys {
        GO(ImmutableMap.of("action", "go")), DONE(ImmutableMap.of("action", "done")), SEARCH(ImmutableMap.of("action", "search")), SEND(ImmutableMap.of("action", "send")),
        NEXT(ImmutableMap.of("action", "next")), PREVIOUS(ImmutableMap.of("action", "previous")), NORMAL(ImmutableMap.of("action", "normal")), UNSPECIFIED(ImmutableMap.of("action", "unspecified")), NONE(ImmutableMap.of("action", "none"));

        private final ImmutableMap<?, ?> value;

        KeyboardKeys(ImmutableMap<?, ?> type) {
            this.value = type;
        }

        private ImmutableMap<?, ?> getValue() {
            return value;
        }
    }
}
