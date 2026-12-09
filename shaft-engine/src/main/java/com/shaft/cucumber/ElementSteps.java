package com.shaft.cucumber;

import com.shaft.driver.SHAFT;
import com.shaft.enums.internal.ClipboardAction;
import com.shaft.gui.element.internal.ElementActionsHelper;
import io.appium.java_client.AppiumBy;
import io.cucumber.java.en.When;
import org.openqa.selenium.By;
import org.openqa.selenium.Keys;

import java.util.Objects;

/**
 * Cucumber step definitions for element-level interactions.
 */
public class ElementSteps {
    private final ThreadLocal<SHAFT.GUI.WebDriver> driver;

    /**
     * Creates element steps with the provided thread-local driver container.
     *
     * @param driver thread-local SHAFT web driver holder
     */
    public ElementSteps(ThreadLocal<SHAFT.GUI.WebDriver> driver) {
        this.driver = Objects.requireNonNullElseGet(driver, ThreadLocal::new);
    }

    /**
     * Resolves a Cucumber locator type string to a Selenium/Appium {@link By}.
     * Supports web strategies plus mobile/Flutter aliases that mirror
     * {@link com.shaft.driver.SHAFT.GUI.Locator}. Unknown types default to XPath
     * (historical web behaviour).
     *
     * @param locatorType  type alias (id, xpath, accessibilityid, flutterkey, ...)
     * @param locatorValue locator expression/value
     * @return resolved {@link By}
     */
    protected static By getLocatorFromTypeAndValue(String locatorType, String locatorValue) {
        switch (locatorType.toLowerCase()) {
            case "id" -> {
                return By.id(locatorValue);
            }
            case "tagname", "tag_name", "tag name" -> {
                return By.tagName(locatorValue);
            }
            case "classname", "class_name", "class name" -> {
                return By.className(locatorValue);
            }
            case "name" -> {
                return By.name(locatorValue);
            }
            case "linktext", "link_text", "link text" -> {
                return By.linkText(locatorValue);
            }
            case "partiallinktext", "partial_link_text", "partial link text" -> {
                return By.partialLinkText(locatorValue);
            }
            case "cssselector", "css", "selector", "css_selector", "css selector" -> {
                return By.cssSelector(locatorValue);
            }
            case "accessibilityid", "accessibility_id", "accessibility id" -> {
                return AppiumBy.accessibilityId(locatorValue);
            }
            case "androiduiautomator", "android_uiautomator", "android uiautomator" -> {
                return AppiumBy.androidUIAutomator(locatorValue);
            }
            case "iospredicatestring", "ios_predicate_string", "ios predicate string" -> {
                return AppiumBy.iOSNsPredicateString(locatorValue);
            }
            case "iosclasschain", "ios_class_chain", "ios class chain" -> {
                return AppiumBy.iOSClassChain(locatorValue);
            }
            case "flutterkey", "flutter_key", "flutter key" -> {
                return AppiumBy.flutterKey(locatorValue);
            }
            case "fluttertext", "flutter_text", "flutter text" -> {
                return AppiumBy.flutterText(locatorValue);
            }
            case "fluttertextcontaining", "flutter_text_containing", "flutter text containing" -> {
                return AppiumBy.flutterTextContaining(locatorValue);
            }
            case "fluttertype", "flutter_type", "flutter type" -> {
                return AppiumBy.flutterType(locatorValue);
            }
            case "fluttersemanticslabel", "flutter_semantics_label", "flutter semantics label" -> {
                return AppiumBy.flutterSemanticsLabel(locatorValue);
            }
            default -> {
                return By.xpath(locatorValue);
            }
        }
    }

    /**
     * Checks if there is any text in an element, clears it, then types the required
     * string into the target element.
     *
     * @param text         the target text that needs to be typed into the target
     *                     webElement
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @SuppressWarnings("SpellCheckingInspection")
    @When("I Type {string} into the element found by {string}: {string}")
//    @عندما("اقوم بكتابة {string} بداخل مربع الكتابة المحدد بإستخدام {string} بقيمة {string}")
    /**
     * Types the given text into the located element, replacing its current value.
     */
    public void type(String text, String locatorType, String locatorValue) {
        driver.get().element().type(getLocatorFromTypeAndValue(locatorType, locatorValue), text);
    }

    /**
     * Presses a specific keyboard key into the target element.
     *
     * @param key          the target key that needs to be pressed into the target webElement. Supported keys are defined in the org.openqa.selenium.Keys enum
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Press {string} into the element found by {string}: {string}")
//    @عندما("اقوم بكتابة {string} بداخل مربع الكتابة المحدد بإستخدام {string} بقيمة {string}")
    /**
     * Presses the given keyboard key on the located element.
     */
    public void keyPress(String key, String locatorType, String locatorValue) {
        driver.get().element().type(getLocatorFromTypeAndValue(locatorType, locatorValue), Keys.valueOf(key.toUpperCase()));
    }

    /**
     * Checks if there is any text in an element, clears it, then types the required string into the target element. Obfuscates the written text in the output report. This action should be used for writing passwords and secure text.
     *
     * @param text         the target text that needs to be typed into the target
     *                     webElement
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Type {string} securely into the element found by {string}: {string}")
    public void typeSecure(String text, String locatorType, String locatorValue) {
        driver.get().element().typeSecure(getLocatorFromTypeAndValue(locatorType, locatorValue), text);
    }

    /**
     * Appends the required string into the target element, regardless of the
     * current text value.
     *
     * @param text         the target text that needs to be appended into the target webElement
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Append the text {string} to the element found by {string}: {string}")
    public void typeAppend(String text, String locatorType, String locatorValue) {
        driver.get().element().typeAppend(getLocatorFromTypeAndValue(locatorType, locatorValue), text);
    }

    /**
     * ValidationEnums the required file path into an input[type='file'] button, to
     * successfully upload the target file.
     *
     * @param absoluteFilePath the full path to the file that needs to be uploaded
     * @param locatorType      can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue     the value/expression of the desired element locator
     */
    @When("I Upload the file {string} to the element found by {string}: {string}")
    public void typeFileLocationForUpload(String absoluteFilePath, String locatorType, String locatorValue) {
        driver.get().element().typeFileLocationForUpload(getLocatorFromTypeAndValue(locatorType, locatorValue), absoluteFilePath);
    }

    /**
     * Clicks on a certain element using Selenium WebDriver, or JavaScript.
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Click the element found by {string}: {string}")
    public void click(String locatorType, String locatorValue) {
        driver.get().element().click(getLocatorFromTypeAndValue(locatorType, locatorValue));
    }

    /**
     * Waits for the element to be clickable, and then clicks and holds it.
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Click and hold the element found by {string}: {string}")
    public void clickAndHold(String locatorType, String locatorValue) {
        driver.get().element().clickAndHold(getLocatorFromTypeAndValue(locatorType, locatorValue));
    }

    /**
     * Attempts to perform a native clipboard action on the text from a certain web
     * element, like copy/cut/paste
     *
     * @param action       supports the following actions "COPY", "PASTE", "CUT",
     *                     "SELECT_ALL", "UNSELECT_ALL"
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I use the clipboard to perform {string} on the element found by {string}: {string}")
    public void clipboardActions(String action, String locatorType, String locatorValue) {
        var clipboardAction = ClipboardAction.valueOf(action);
        new ElementActionsHelper(false).performClipboardActions(driver.get().getDriver(), clipboardAction);
    }

    /**
     * Double-clicks on an element using Selenium WebDriver's Actions Library
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Double-click the element found by {string}: {string}")
    public void doubleClick(String locatorType, String locatorValue) {
        driver.get().element().doubleClick(getLocatorFromTypeAndValue(locatorType, locatorValue));
    }

    /**
     * Drags the source element and drops it onto the destination element
     *
     * @param sourceLocatorType       can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param sourceLocatorValue      the value/expression of the source element locator that's draggable
     * @param destinationLocatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param destinationLocatorValue the value/expression of the target element locator that's droppable
     */
    @When("I Drag the element found by {string}: {string} and drop it on the element found by {string}: {string}")
    public void dragAndDrop(String sourceLocatorType, String sourceLocatorValue, String destinationLocatorType, String destinationLocatorValue) {
        driver.get().element().dragAndDrop(getLocatorFromTypeAndValue(sourceLocatorType, sourceLocatorValue), getLocatorFromTypeAndValue(destinationLocatorType, destinationLocatorValue));
    }

    /**
     * Drags the source element and drops it onto the determined offset
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     * @param xOffset      the horizontal offset by which the element should
     *                     be moved
     * @param yOffset      the vertical offset by which the element should
     *                     be moved
     */
    @When("I Drag the element found by {string}: {string} and drop it by offset x={int} and y={int}")
    public void dragAndDropByOffset(String locatorType, String locatorValue, int xOffset, int yOffset) {
        driver.get().element().dragAndDropByOffset(getLocatorFromTypeAndValue(locatorType, locatorValue), xOffset, yOffset);
    }

    /**
     * Hovers over target element.
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Hover over the element found by {string}: {string}")
    public void hover(String locatorType, String locatorValue) {
        driver.get().element().hover(getLocatorFromTypeAndValue(locatorType, locatorValue));
    }

    /**
     * Selects an element from a dropdown list using its displayed text
     *
     * @param text         the text of the choice that you need to select from the target dropDown menu
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Select {string} from the drop-down list element found by {string}: {string}")
    public void select(String text, String locatorType, String locatorValue) {
        driver.get().element().select(getLocatorFromTypeAndValue(locatorType, locatorValue), text);
    }

    /**
     * Used to SetProperty value for an element (hidden or visible) using javascript
     *
     * @param value        the desired value that should be SetProperty for the target element
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Set the value {string} into the element found by {string}: {string}")
    public void setValueUsingJavaScript(String value, String locatorType, String locatorValue) {
        driver.get().element().setValueUsingJavaScript(getLocatorFromTypeAndValue(locatorType, locatorValue), value);
    }

    /**
     * Used to submit a form using javascript
     *
     * @param locatorType  can be {id, tagname, classname, name, linktext, partiallinktext, cssselector, xpath}
     * @param locatorValue the value/expression of the desired element locator
     */
    @When("I Submit the form found by {string}: {string}")
    public void submitFormUsingJavaScript(String locatorType, String locatorValue) {
        driver.get().element().submitFormUsingJavaScript(getLocatorFromTypeAndValue(locatorType, locatorValue));
    }

    @SuppressWarnings("unused")
    protected enum LocatorType {
        ID("id"), TAG_NAME("tagname"), CLASS_NAME("classname"), NAME("name"), LINK_TEXT("linktext"),
        PARTIAL_LINK_TEXT("partiallinktext"), CSS_SELECTOR("cssselector"), XPATH("xpath"),
        ACCESSIBILITY_ID("accessibilityid"), ANDROID_UIAUTOMATOR("androiduiautomator"),
        IOS_PREDICATE_STRING("iospredicatestring"), IOS_CLASS_CHAIN("iosclasschain"),
        FLUTTER_KEY("flutterkey"), FLUTTER_TEXT("fluttertext"),
        FLUTTER_TEXT_CONTAINING("fluttertextcontaining"), FLUTTER_TYPE("fluttertype"),
        FLUTTER_SEMANTICS_LABEL("fluttersemanticslabel");

        private final String value;

        LocatorType(String type) {
            this.value = type;
        }

        private String getValue() {
            return value;
        }
    }

    /** Clears the thread-local driver reference retained by this steps instance. */
    public void clearDriver() {
        driver.remove();
    }
}
