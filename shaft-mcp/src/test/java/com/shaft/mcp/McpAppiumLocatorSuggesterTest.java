package com.shaft.mcp;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpAppiumLocatorSuggesterTest {

    @Test
    void prefersAccessibilityIdFromContentDescription() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <android.widget.Button content-desc="login" resource-id="com.example:id/login" bounds="[10,20][110,70]"/>
                </hierarchy>
                """).locatorAt(50, 40).orElseThrow();

        assertEquals(locatorStrategy.ACCESSIBILITY_ID, suggestion.strategy());
        assertEquals("login", suggestion.value());
    }

    @Test
    void fallsBackToAndroidUiAutomatorBeforeXPath() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <android.widget.TextView text="Save" class="android.widget.TextView" bounds="[0,0][100,50]"/>
                  <android.widget.TextView text="Save" class="android.widget.TextView" bounds="[0,60][100,110]"/>
                </hierarchy>
                """).locatorAt(20, 20).orElseThrow();

        assertEquals(locatorStrategy.ANDROID_UIAUTOMATOR, suggestion.strategy());
        assertEquals("new UiSelector().text(\"Save\").instance(0)", suggestion.value());
    }

    @Test
    void treatsClassLikeTagNamesAsClassNameCandidates() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <android.widget.Button bounds="[0,0][100,50]"/>
                  <android.widget.TextView bounds="[0,60][100,110]"/>
                </hierarchy>
                """).locatorAt(20, 20).orElseThrow();

        assertEquals(locatorStrategy.CLASSNAME, suggestion.strategy());
        assertEquals("android.widget.Button", suggestion.value());
    }

    @Test
    void uiautomatorInstanceCountsAllElementsMatchingTheEmittedSelector() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <node text="Save" bounds="[0,0][100,50]"/>
                  <other text="Save" bounds="[0,60][100,110]"/>
                </hierarchy>
                """).locatorAt(20, 20).orElseThrow();

        assertEquals(locatorStrategy.ANDROID_UIAUTOMATOR, suggestion.strategy());
        assertEquals("new UiSelector().text(\"Save\").instance(0)", suggestion.value());
    }

    @Test
    void usesHierarchicalXPathOnlyAfterNativeLocatorOptionsFail() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <node bounds="[0,0][100,50]"/>
                  <node bounds="[0,60][100,110]"/>
                </hierarchy>
                """).locatorAt(20, 20).orElseThrow();

        assertEquals(locatorStrategy.XPATH, suggestion.strategy());
        assertEquals("/hierarchy/node[1]", suggestion.value());
    }

    @Test
    void ignoresBoundsThatOverflowIntegers() {
        assertTrue(suggester("""
                <hierarchy>
                  <node bounds="[0,0][999999999999,50]"/>
                </hierarchy>
                """).locatorAt(20, 20).isEmpty());
    }

    @Test
    void bareComposeResourceIdPrefersUiAutomatorResourceIdOverAutoPrefixedById() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <android.view.View resource-id="dashboard_main_serviceRow" bounds="[0,0][200,80]"/>
                </hierarchy>
                """).locatorAt(40, 40).orElseThrow();

        assertEquals(locatorStrategy.ANDROID_UIAUTOMATOR, suggestion.strategy());
        assertEquals("new UiSelector().resourceId(\"dashboard_main_serviceRow\")", suggestion.value());
    }

    @Test
    void namespacedAndroidResourceIdKeepsIdStrategy() {
        McpAppiumLocatorSuggester.LocatorSuggestion suggestion = suggester("""
                <hierarchy>
                  <android.widget.Button resource-id="com.example:id/pay_now" bounds="[0,0][200,80]"/>
                </hierarchy>
                """).locatorAt(40, 40).orElseThrow();

        assertEquals(locatorStrategy.ID, suggestion.strategy());
        assertEquals("com.example:id/pay_now", suggestion.value());
    }

    @Test
    void lintAndroidXpathFlagsPrecedingSiblingUnionInversionOverlayPruningAndCrossPlatformUnions() {
        var unionWarnings = McpAppiumLocatorSuggester.lintAndroidXpath(
                "(//*[@content-desc='title2'] | //*[@resource-id='item1']/preceding-sibling::android.widget.TextView[1])[1]");
        assertTrue(unionWarnings.stream().anyMatch(msg -> msg.contains("#8284")));

        var siblingWarnings = McpAppiumLocatorSuggester.lintAndroidXpath(
                "//android.widget.TextView[following-sibling::android.widget.TextView[1][@resource-id='card_item3']]");
        assertTrue(siblingWarnings.stream().anyMatch(msg -> msg.contains("not(starts-with")));

        var unionPerfWarnings = McpAppiumLocatorSuggester.lintAndroidXpath(
                "//*[@content-desc='x' or @resource-id='x' or contains(@resource-id, ':id/x') or @name='x']");
        assertTrue(unionPerfWarnings.stream().anyMatch(msg -> msg.contains("#8283")));

        assertTrue(McpAppiumLocatorSuggester.lintAndroidXpath("").isEmpty());
        assertTrue(McpAppiumLocatorSuggester.lintAndroidXpath(null).isEmpty());
        assertTrue(McpAppiumLocatorSuggester.lintAndroidXpath("com.example:id/plain_button").isEmpty());
    }

    private static McpAppiumLocatorSuggester suggester(String sourceXml) {
        return McpAppiumLocatorSuggester.parse(sourceXml).orElseThrow();
    }
}
