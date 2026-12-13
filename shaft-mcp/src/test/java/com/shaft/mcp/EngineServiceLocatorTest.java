package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.openqa.selenium.By;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class EngineServiceLocatorTest {

    @Test
    void idStrategyUsesNativeWebDriverIdLocator() {
        assertEquals(By.id("com.example:id/list").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.ID, "com.example:id/list").toString());
    }

    @Test
    void cssSelectorStrategyUsesNativeWebDriverCssLocator() {
        assertEquals(By.cssSelector(".list-item").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.CSSSELECTOR, ".list-item").toString());
    }

    @Test
    void cssAliasStrategyUsesNativeWebDriverCssLocator() {
        assertEquals(By.cssSelector(".list-item").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.CSS, ".list-item").toString());
    }

    @Test
    void selectorAliasStrategyUsesNativeWebDriverCssLocator() {
        assertEquals(By.cssSelector(".list-item").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.SELECTOR, ".list-item").toString());
    }

    @Test
    void xpathStrategyUsesNativeWebDriverXpathLocator() {
        assertEquals(By.xpath("//div").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.XPATH, "//div").toString());
    }

    @Test
    void androidUiAutomatorStrategyUsesAppiumLocator() {
        assertEquals(io.appium.java_client.AppiumBy.androidUIAutomator("new UiSelector().text(\"OK\")").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.ANDROID_UIAUTOMATOR, "new UiSelector().text(\"OK\")")
                        .toString());
    }

    @Test
    void iosPredicateStrategyUsesAppiumLocator() {
        assertEquals(io.appium.java_client.AppiumBy.iOSNsPredicateString("type == 'XCUIElementTypeButton'")
                        .toString(),
                McpEngineSessionState.getLocator(locatorStrategy.IOS_PREDICATE, "type == 'XCUIElementTypeButton'")
                        .toString());
    }

    @Test
    void iosClassChainStrategyUsesAppiumLocator() {
        assertEquals(io.appium.java_client.AppiumBy.iOSClassChain("**/XCUIElementTypeButton").toString(),
                McpEngineSessionState.getLocator(locatorStrategy.IOS_CLASS_CHAIN, "**/XCUIElementTypeButton").toString());
    }

    @Test
    void nameStrategyBuildsANameAttributeLocator() {
        By locator = McpEngineSessionState.getLocator(locatorStrategy.NAME, "email");

        assertTrue(locator.toString().contains("name"), locator.toString());
        assertTrue(locator.toString().contains("email"), locator.toString());
    }

    @Test
    void tagNameStrategyBuildsATagNameLocator() {
        By locator = McpEngineSessionState.getLocator(locatorStrategy.TAGNAME, "button");

        assertTrue(locator.toString().contains("button"), locator.toString());
    }

    @Test
    void classNameStrategyBuildsAClassAttributeLocator() {
        By locator = McpEngineSessionState.getLocator(locatorStrategy.CLASSNAME, "primary-button");

        assertTrue(locator.toString().contains("class"), locator.toString());
        assertTrue(locator.toString().contains("primary-button"), locator.toString());
    }
}
