package com.shaft.driver.internal.DriverFactory;

import com.shaft.driver.SHAFT;
import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.ThreadLocalPropertiesManager;
import io.appium.java_client.android.options.UiAutomator2Options;
import io.appium.java_client.ios.options.XCUITestOptions;
import org.openqa.selenium.MutableCapabilities;
import org.openqa.selenium.Platform;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

@Test(singleThreaded = true)
public class MobilePlatformResolverUnitTest {

    @BeforeMethod(alwaysRun = true)
    public void setUp() {
        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().executionAddress("local").targetPlatform("Linux");
        SHAFT.Properties.mobile.set()
                .platformName("")
                .automationName("UiAutomator2")
                .bundleId("")
                .appPackage("")
                .appActivity("")
                .app("");
    }

    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        Properties.clearForCurrentThread();
    }

    @Test
    public void xcuiTestOptionsOverridesAndroidTemplateDefaults() {
        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        XCUITestOptions options = new XCUITestOptions().setDeviceName("iPhone 16 Pro");

        Assert.assertEquals(
                MobilePlatformResolver.resolve(options),
                MobilePlatformResolver.MobilePlatform.IOS);

        MobilePlatformResolver.synchronize(options);
        Assert.assertEquals(Properties.platform.targetPlatform(), "IOS");
        Assert.assertEquals(Properties.mobile.platformName(), "iOS");
    }

    @Test
    public void mobilePlatformNameAndTopLevelPlatformNameResolveIosOverAndroid() {
        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        ThreadLocalPropertiesManager.setProperty("mobile_platformName", "iOS");

        Assert.assertEquals(
                MobilePlatformResolver.resolve(null),
                MobilePlatformResolver.MobilePlatform.IOS);

        MobilePlatformResolver.synchronize(null);
        Assert.assertEquals(Properties.platform.targetPlatform(), "IOS");
        Assert.assertEquals(Properties.mobile.platformName(), "iOS");

        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().targetPlatform("Linux");
        SHAFT.Properties.mobile.set().platformName("iOS");
        Assert.assertEquals(
                MobilePlatformResolver.resolve(null),
                MobilePlatformResolver.MobilePlatform.IOS);
    }

    @Test
    public void targetPlatformAliasesAndIosSignalsResolveToIos() {
        for (String alias : new String[]{"ios", "IOS", "iphone", "iPad", "tvOS", "iOS Simulator"}) {
            Properties.clearForCurrentThread();
            SHAFT.Properties.platform.set().targetPlatform(alias);
            Assert.assertEquals(
                    MobilePlatformResolver.resolve(null),
                    MobilePlatformResolver.MobilePlatform.IOS,
                    "Expected alias '" + alias + "' to resolve to IOS");
        }

        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        SHAFT.Properties.mobile.set().automationName("XCUITest");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.IOS);

        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().targetPlatform("ANDROID");
        SHAFT.Properties.mobile.set().bundleId("com.example.ios");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.IOS);

        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().targetPlatform("Linux");
        SHAFT.Properties.mobile.set().app("target/apps/MyApp.app/");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.IOS);

        Properties.clearForCurrentThread();
        SHAFT.Properties.platform.set().targetPlatform("Linux");
        SHAFT.Properties.mobile.set().app("builds/Demo.ipa?build=42");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.IOS);
    }

    @Test
    public void explicitConflictingCapabilitiesFailFast() {
        MutableCapabilities iosWithUiAutomator = new MutableCapabilities();
        iosWithUiAutomator.setCapability("platformName", Platform.IOS);
        iosWithUiAutomator.setCapability("appium:automationName", "UiAutomator2");
        IllegalArgumentException e1 = Assert.expectThrows(
                IllegalArgumentException.class, () -> MobilePlatformResolver.resolve(iosWithUiAutomator));
        Assert.assertTrue(String.valueOf(e1.getMessage()).contains("Conflicting"), e1.getMessage());

        UiAutomator2Options androidWithBundle = new UiAutomator2Options();
        androidWithBundle.setCapability("appium:bundleId", "com.example.ios");
        IllegalArgumentException e2 = Assert.expectThrows(
                IllegalArgumentException.class, () -> MobilePlatformResolver.resolve(androidWithBundle));
        Assert.assertTrue(String.valueOf(e2.getMessage()).contains("Conflicting"), e2.getMessage());

        MutableCapabilities mismatchedPlatformCaps = new MutableCapabilities();
        mismatchedPlatformCaps.setCapability("platformName", "iOS");
        mismatchedPlatformCaps.setCapability("appium:platformName", "Android");
        IllegalArgumentException e3 = Assert.expectThrows(
                IllegalArgumentException.class, () -> MobilePlatformResolver.resolve(mismatchedPlatformCaps));
        Assert.assertTrue(String.valueOf(e3.getMessage()).contains("Conflicting"), e3.getMessage());

        ThreadLocalPropertiesManager.setProperty("mobile_platformName", "iOS");
        SHAFT.Properties.mobile.set().platformName("Android");
        IllegalArgumentException e4 = Assert.expectThrows(
                IllegalArgumentException.class, () -> MobilePlatformResolver.resolve(null));
        Assert.assertTrue(String.valueOf(e4.getMessage()).contains("Conflicting"), e4.getMessage());
    }

    @Test
    public void windowsAndDesktopTargetsRemainNonMobile() {
        SHAFT.Properties.platform.set().targetPlatform("Windows");
        SHAFT.Properties.mobile.set().automationName("Windows").app("C:\\Windows\\System32\\notepad.exe");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.NONE);

        SHAFT.Properties.platform.set().targetPlatform("Linux");
        SHAFT.Properties.mobile.set().automationName("UiAutomator2").app("");
        Assert.assertEquals(MobilePlatformResolver.resolve(null), MobilePlatformResolver.MobilePlatform.NONE);
    }
}
