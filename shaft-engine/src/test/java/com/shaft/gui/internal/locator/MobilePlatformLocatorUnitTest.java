package com.shaft.gui.internal.locator;

import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.Properties;
import io.appium.java_client.AppiumBy;
import io.appium.java_client.android.AndroidDriver;
import io.appium.java_client.ios.IOSDriver;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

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
}
