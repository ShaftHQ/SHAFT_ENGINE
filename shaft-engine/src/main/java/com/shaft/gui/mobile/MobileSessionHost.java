package com.shaft.gui.mobile;

import com.shaft.gui.driver.MobileActionsContract;
import com.shaft.gui.element.TouchActions;
import io.appium.java_client.AppiumDriver;

/**
 * Package-private host contract implemented by {@link MobileActions} so mobile sub-action
 * facades do not depend back on the concrete {@link MobileActions} / {@code SHAFT} owner graph.
 */
interface MobileSessionHost {
    MobileActionsContract contract();

    AppiumDriver driver();

    AppiumDriver traceDriver();

    TouchActions touchActions();
}
