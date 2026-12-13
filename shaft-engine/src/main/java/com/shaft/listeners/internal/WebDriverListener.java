package com.shaft.listeners.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.driver.internal.DriverFactory.SynchronizationManager;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.ReportManagerHelper;
import com.shaft.tools.io.internal.TestFrameworkBridge;
import org.openqa.selenium.Alert;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Keys;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.support.ui.ExpectedConditions;
import org.openqa.selenium.support.ui.WebDriverWait;

import java.time.Duration;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.URL;
import java.util.Arrays;

public class WebDriverListener implements org.openqa.selenium.support.events.WebDriverListener, io.appium.java_client.proxy.MethodCallListener {
    static {
        TestFrameworkBridge.registerWebDriverListenerSupplier(WebDriverListener::new);
    }

    private static WebDriver currentWebDriver;
    // Global

    public void afterAnyCall(Object target, Method method, Object[] args, Object result) {
//        ReportManager.log(JavaHelper.convertToSentenceCase(method.getName() )+ " action performed.");
    }

    public void onError(Object target, Method method, Object[] args, InvocationTargetException e) {
//        ReportManager.log(JavaHelper.convertToSentenceCase(method.getName()) + " action failed.");
//        ReportManagerHelper.attach(ScreenshotManager.takeScreenshot(currentWebDriver, null, method.getName(), false));
//        ReportManagerHelper.logDiscrete(e);
    }

    // WebDriver

    public void afterGet(WebDriver driver, String url) {
        currentWebDriver = driver;
        ReportManager.log("Navigate to \"" + url + "\".");
        waitForSafariDocument();
    }

    public void afterGetCurrentUrl(String result, WebDriver driver) {
        currentWebDriver = driver;
        ReportManager.log("Current url is: \"" + result + "\".");
    }

    public void afterGetTitle(WebDriver driver, String result) {
        currentWebDriver = driver;
        ReportManager.log("Current Window Title is: \"" + result + "\".");
    }

    public void beforeFindElement(WebDriver driver, By locator) {
        currentWebDriver = driver;
        if (Properties.flags.respectBuiltInWaitsInNativeMode()) {
            try {
                new SynchronizationManager(driver).fluentWait(false)
                        .until(f -> driver.findElement(locator));
            } catch (org.openqa.selenium.TimeoutException timeoutException) {
                // In case the element was not found / not visible and the timeout expired
                ReportManager.logDiscrete(timeoutException.getMessage() + " || " + timeoutException.getCause().getMessage().substring(0, timeoutException.getCause().getMessage().indexOf("\n")));
                throw timeoutException;
            }
        }
    }

    public void afterClose(WebDriver driver) {
        currentWebDriver = driver;
        ReportManager.log("Closed the WebDriver window.");
    }

    public void afterQuit(WebDriver driver) {
        currentWebDriver = driver;
        ReportManager.log("Quit the WebDriver session.");
    }

    // WebElement

    public void beforeClick(WebElement element) {
        if (Properties.flags.respectBuiltInWaitsInNativeMode()) {
            try {
                new SynchronizationManager(currentWebDriver).fluentWait(false)
                        .until(f -> ExpectedConditions.elementToBeClickable(element));
            } catch (org.openqa.selenium.TimeoutException timeoutException) {
                ReportManagerHelper.logDiscrete(timeoutException);
                throw timeoutException;
            }
        }
        try {
            ReportManager.log("Click " + getElementName(element) + ".");
        } catch (Exception throwable) {
            ReportManager.log("Click.");
        }
    }

    public void beforeSubmit(WebElement element) {
        try {
            ReportManager.log("Submit " + getElementName(element) + ".");
        } catch (Exception throwable) {
            ReportManager.log("Submit.");
        }
    }

    public void beforeSendKeys(WebElement element, CharSequence... keysToSend) {
        var stringBuilder = new StringBuilder();
        Arrays.stream(keysToSend).toList().forEach(stringBuilder::append);
        try {
            ReportManager.log("Type \"" + stringBuilder + "\" into " + getElementName(element) + ".");
        } catch (Exception throwable) {
            ReportManager.log("Type \"" + stringBuilder + "\".");
        }
    }

    public void afterSendKeys(WebElement element, CharSequence... keysToSend) {
        if (!isSafariBrowser() || currentWebDriver == null) {
            return;
        }
        String typed = printableTypedText(keysToSend);
        if (typed.isEmpty()) {
            return;
        }
        try {
            String value = element.getAttribute("value");
            if (value != null && !value.isEmpty()) {
                return;
            }
            if (currentWebDriver instanceof JavascriptExecutor executor) {
                executor.executeScript("""
                        arguments[0].focus();
                        arguments[0].value = arguments[1];
                        arguments[0].dispatchEvent(new Event('input', {bubbles: true}));
                        arguments[0].dispatchEvent(new Event('change', {bubbles: true}));
                        """, element, typed);
            }
        } catch (RuntimeException ignored) {
            ReportManager.logDiscrete("Safari sendKeys value restore skipped.");
        }
    }

    static String printableTypedText(CharSequence... keysToSend) {
        if (keysToSend == null) {
            return "";
        }
        var typed = new StringBuilder();
        for (CharSequence sequence : keysToSend) {
            if (sequence == null || sequence instanceof Keys) {
                continue;
            }
            for (int index = 0; index < sequence.length(); index++) {
                char character = sequence.charAt(index);
                if (Keys.getKeyFromUnicode(character) != null) {
                    continue;
                }
                typed.append(character);
            }
        }
        return typed.toString();
    }

    public void beforeClear(WebElement element) {
        try {
            ReportManager.log("Clear " + getElementName(element) + ".");
        } catch (Exception throwable) {
            ReportManager.log("Clear.");
        }
    }

    public void afterGetAttribute(WebElement element, String name, String result) {
        try {
            ReportManager.log("Get Attribute \"" + name + "\" from " + getElementName(element) + ", value is \"" + result + "\".");
        } catch (Exception throwable) {
            ReportManager.log("Get Attribute \"" + name + "\", value is \"" + result + "\".");
        }
    }

    public void afterGetText(WebElement element, String result) {
        try {
            ReportManager.log("Get Text from " + getElementName(element) + ", text is \"" + result + "\".");
        } catch (Exception throwable) {
            ReportManager.log("Get Text, text is :\"" + result + "\".");
        }
    }

    // Navigation

    public void afterTo(WebDriver.Navigation navigation, String url) {
        ReportManager.log("Navigate to url \"" + url + "\".");
        waitForSafariDocument();
    }

    public void afterTo(WebDriver.Navigation navigation, URL url) {
        ReportManager.log("Navigate to url \"" + url + "\".");
        waitForSafariDocument();
    }

    public void afterBack(WebDriver.Navigation navigation) {
        ReportManager.log("Navigate back.");
        waitForSafariDocument();
    }

    public void afterForward(WebDriver.Navigation navigation) {
        ReportManager.log("Navigate forward.");
        waitForSafariDocument();
    }

    public void afterRefresh(WebDriver.Navigation navigation) {
        ReportManager.log("Refresh current page.");
        waitForSafariDocument();
    }

    // Alert

    public void beforeSendKeys(Alert alert, String text) {
        ReportManager.log("Type \"" + text + "\" into Alert.");
    }

    // Options

    // Timeouts

    // Window

    public void afterMaximize(WebDriver.Window window) {
        ReportManager.log("Maximize Current Window.");
    }

    private static boolean isSafariBrowser() {
        String browserName = Properties.web.targetBrowserName();
        return browserName != null && ("safari".equalsIgnoreCase(browserName) || "webkit".equalsIgnoreCase(browserName));
    }

    private void waitForSafariDocument() {
        if (!isSafariBrowser() || currentWebDriver == null) {
            return;
        }
        try {
            new WebDriverWait(currentWebDriver, Duration.ofSeconds(15)).until(driver -> {
                if (!(driver instanceof JavascriptExecutor executor)) {
                    return true;
                }
                Object state = executor.executeScript("return document.readyState");
                return "complete".equals(String.valueOf(state));
            });
        } catch (TimeoutException ignored) {
            ReportManager.logDiscrete("Safari document readiness wait expired after native navigation.");
        }
    }

    private String getElementName(WebElement element) {
        // getAccessibleName() triggers GET .../computedlabel which is unsupported
        // by Appium native sessions (returns 404)
        if (DriverFactoryHelper.isMobileNativeExecution()) {
            return "element";
        }
        var accessibleName = element.getAccessibleName();
        if ("".equals(accessibleName)) {
            return "element";
        } else {
            return "\"" + accessibleName + "\"";
        }
    }
}
