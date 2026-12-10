package com.shaft.gui.internal.locator;

import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.Properties;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.ios.IOSDriver;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.SearchContext;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.WrapsDriver;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.util.List;

public class MobilePlatformLocatorUnitTest {
    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        Properties.clearForCurrentThread();
    }

    @Test
    public void mobilePlatformLocatorRoutesStrictlyToActiveDriverOrConfiguredPlatform() {
        By androidBy = AppiumBy.androidUIAutomator("new UiSelector().resourceId(\"card_row\")");
        By iosBy = AppiumBy.accessibilityId("card_row");
        MobilePlatformLocator locator = SHAFT.GUI.Locator.mobile().android(androidBy).ios(iosBy).build();

        Assert.assertEquals(locator.androidLocator(), androidBy);
        Assert.assertEquals(locator.iosLocator(), iosBy);
        Assert.assertEquals(locator, SHAFT.GUI.Locator.mobilePlatform(androidBy, iosBy));
        Assert.assertEquals(locator.hashCode(), SHAFT.GUI.Locator.mobilePlatform(androidBy, iosBy).hashCode());
        Assert.assertTrue(locator.toString().contains("By.mobilePlatform("));

        AndroidDriver androidDriver = Mockito.mock(AndroidDriver.class);
        IOSDriver iosDriver = Mockito.mock(IOSDriver.class);
        Assert.assertEquals(locator.resolveFor(androidDriver), androidBy);
        Assert.assertEquals(locator.resolveFor(iosDriver), iosBy);

        SHAFT.Properties.platform.set().targetPlatform("iOS");
        Assert.assertEquals(locator.resolveFor(null), iosBy);
        SHAFT.Properties.platform.set().targetPlatform("Android");
        Assert.assertEquals(locator.resolveFor(null), androidBy);
    }

    @Test
    public void unwrapsNestedWrapsDriverAndValidatesBuilderAndEqualityBranches() {
        By androidBy = AppiumBy.androidUIAutomator("new UiSelector().resourceId(\"row\")");
        By iosBy = AppiumBy.accessibilityId("row");
        MobilePlatformLocator locator = SHAFT.GUI.Locator.mobile().android(androidBy).ios(iosBy).build();

        Assert.assertEquals(locator, locator);
        Assert.assertNotEquals(locator, "not-a-locator");
        Assert.assertNotEquals(locator, SHAFT.GUI.Locator.mobilePlatform(By.id("other"), iosBy));

        IOSDriver iosDriver = Mockito.mock(IOSDriver.class);
        WebElement foundElement = Mockito.mock(WebElement.class);
        Mockito.when(iosDriver.findElements(iosBy)).thenReturn(List.of(foundElement));

        WrapsDriver outerWrapper = Mockito.mock(WrapsDriver.class,
                Mockito.withSettings().extraInterfaces(SearchContext.class));
        Mockito.when(outerWrapper.getWrappedDriver()).thenReturn(iosDriver);
        Assert.assertEquals(locator.resolveFor((SearchContext) outerWrapper), iosBy);
        Assert.assertEquals(locator.findElements(iosDriver), List.of(foundElement));

        WrapsDriver selfLoopWrapper = Mockito.mock(WrapsDriver.class,
                Mockito.withSettings().extraInterfaces(WebDriver.class));
        Mockito.when(selfLoopWrapper.getWrappedDriver()).thenReturn((WebDriver) selfLoopWrapper);
        SHAFT.Properties.platform.set().targetPlatform("Android");
        Assert.assertEquals(locator.resolveFor((SearchContext) selfLoopWrapper), androidBy);

        WebDriver plainInner = Mockito.mock(WebDriver.class);
        WrapsDriver plainWrapper = Mockito.mock(WrapsDriver.class,
                Mockito.withSettings().extraInterfaces(SearchContext.class));
        Mockito.when(plainWrapper.getWrappedDriver()).thenReturn(plainInner);
        SHAFT.Properties.platform.set().targetPlatform("iOS");
        Assert.assertEquals(locator.resolveFor((SearchContext) plainWrapper), iosBy);

        WrapsDriver nullInnerWrapper = Mockito.mock(WrapsDriver.class,
                Mockito.withSettings().extraInterfaces(SearchContext.class));
        Mockito.when(nullInnerWrapper.getWrappedDriver()).thenReturn(null);
        SHAFT.Properties.platform.set().targetPlatform("");
        Assert.assertEquals(locator.resolveFor((SearchContext) nullInnerWrapper), androidBy);

        try {
            SHAFT.GUI.Locator.mobile().android(androidBy).build();
            Assert.fail("expected IllegalStateException when ios locator missing");
        } catch (IllegalStateException expected) {
            Assert.assertTrue(expected.getMessage().contains("ios(...)"));
        }
        try {
            SHAFT.GUI.Locator.mobile().ios(iosBy).build();
            Assert.fail("expected IllegalStateException when android locator missing");
        } catch (IllegalStateException expected) {
            Assert.assertTrue(expected.getMessage().contains("android(...)"));
        }
    }
}
