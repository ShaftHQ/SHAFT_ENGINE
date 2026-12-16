package com.shaft.driver.internal.DriverFactory;

import com.shaft.driver.SHAFT;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

public class MobilePreflightPropertiesUnitTest {
    @AfterMethod(alwaysRun = true)
    public void restore() {
        SHAFT.Properties.mobile.set()
                .preflight(true)
                .preflightResolveHosts("")
                .verifyRunningLocale(true)
                .wdaLaunchTimeout(120000)
                .wdaStartupRetries(4)
                .wdaStartupRetryInterval(15000)
                .wdaLocalPort(0)
                .simulatorStartupTimeout(180000);
    }

    @Test
    public void preflightPropertiesHaveSafeDefaultsAndCanBeOverridden() {
        Assert.assertTrue(SHAFT.Properties.mobile.preflight());
        Assert.assertEquals(SHAFT.Properties.mobile.preflightResolveHosts(), "");
        Assert.assertTrue(SHAFT.Properties.mobile.verifyRunningLocale());
        Assert.assertEquals(SHAFT.Properties.mobile.wdaLaunchTimeout(), 120000);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaStartupRetries(), 4);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaStartupRetryInterval(), 15000);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaLocalPort(), 0);
        Assert.assertEquals(SHAFT.Properties.mobile.simulatorStartupTimeout(), 180000);

        SHAFT.Properties.mobile.set()
                .preflight(false)
                .preflightResolveHosts("api.example.com")
                .verifyRunningLocale(false)
                .wdaLaunchTimeout(90000)
                .wdaStartupRetries(6)
                .wdaStartupRetryInterval(10000)
                .wdaLocalPort(8105)
                .simulatorStartupTimeout(240000);
        Assert.assertFalse(SHAFT.Properties.mobile.preflight());
        Assert.assertEquals(SHAFT.Properties.mobile.preflightResolveHosts(), "api.example.com");
        Assert.assertFalse(SHAFT.Properties.mobile.verifyRunningLocale());
        Assert.assertEquals(SHAFT.Properties.mobile.wdaLaunchTimeout(), 90000);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaStartupRetries(), 6);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaStartupRetryInterval(), 10000);
        Assert.assertEquals(SHAFT.Properties.mobile.wdaLocalPort(), 8105);
        Assert.assertEquals(SHAFT.Properties.mobile.simulatorStartupTimeout(), 240000);
    }
}
