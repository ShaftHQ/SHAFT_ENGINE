package com.shaft.gui.mobile;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.DriverContract;
import com.shaft.gui.driver.MobileActionsContract;
import com.shaft.gui.driver.MobileApplicationActionsContract;
import com.shaft.gui.driver.MobileBiometricActionsContract;
import com.shaft.gui.driver.MobileContextActionsContract;
import com.shaft.gui.driver.MobileDeviceActionsContract;
import com.shaft.gui.driver.MobileEvidenceActionsContract;
import com.shaft.gui.driver.MobileFileActionsContract;
import com.shaft.gui.driver.MobileGestureActionsContract;
import com.shaft.gui.driver.MobileLogActionsContract;
import com.shaft.gui.driver.MobilePerformanceActionsContract;
import com.shaft.gui.driver.MobileRecordingActionsContract;
import io.appium.java_client.AppiumDriver;
import io.appium.java_client.android.ListensToLogcatMessages;
import io.appium.java_client.android.HasSupportedPerformanceDataType;
import io.appium.java_client.android.AuthenticatesByFinger;
import io.appium.java_client.ios.ListensToSyslogMessages;
import io.appium.java_client.ios.PerformsTouchID;
import com.shaft.gui.element.TouchActions;

/** Selenium/Appium implementation of the categorized mobile facade. */
public final class MobileActions implements MobileActionsContract {
    private final SHAFT.GUI.WebDriver owner;
    private final AppiumDriver driver;
    private final MobileSessionHost sessionHost = new SessionHost();

    /**
     * Creates mobile actions bound to the given SHAFT WebDriver.
     */
    public MobileActions(SHAFT.GUI.WebDriver owner) {
        this.driver = liveAppiumDriver(owner);
        this.owner = owner;
    }

    @Override
    public MobileApplicationActionsContract app() {
        return new ApplicationActions(sessionHost);
    }

    @Override
    public MobileDeviceActionsContract device() {
        return new DeviceActions(sessionHost);
    }

    @Override
    public MobileGestureActionsContract gestures() {
        return new GestureActions(sessionHost);
    }

    @Override
    public MobileContextActionsContract context() {
        return new ContextActions(sessionHost);
    }

    @Override
    public MobileFileActionsContract files() {
        return new FileActions(sessionHost);
    }

    @Override
    @SuppressWarnings("removal")
    public MobileLogActionsContract logs() {
        AppiumDriver liveDriver = driver();
        if (!(liveDriver instanceof ListensToLogcatMessages)
                && !(liveDriver instanceof ListensToSyslogMessages)) {
            throw new UnsupportedOperationException(
                    "The live Appium session does not support continuous device logs.");
        }
        return new LogActions(sessionHost);
    }

    @Override
    public MobileBiometricActionsContract biometrics() {
        AppiumDriver liveDriver = driver();
        if (!(liveDriver instanceof AuthenticatesByFinger)
                && !(liveDriver instanceof PerformsTouchID)) {
            throw new UnsupportedOperationException(
                    "The live Appium session does not support biometric simulation.");
        }
        return new BiometricActions(sessionHost);
    }

    @Override
    public MobilePerformanceActionsContract performance() {
        AppiumDriver liveDriver = driver();
        if (!(liveDriver instanceof HasSupportedPerformanceDataType)) {
            throw new UnsupportedOperationException(
                    "The live Appium session does not support performance data.");
        }
        return new PerformanceActions(sessionHost);
    }

    @Override
    public MobileRecordingActionsContract recording() {
        AppiumDriver liveDriver = driver();
        if (!(liveDriver instanceof io.appium.java_client.screenrecording.CanRecordScreen)) {
            throw new UnsupportedOperationException(
                    "The live Appium session does not support screen recording.");
        }
        return new RecordingActions(sessionHost);
    }

    @Override
    public MobileEvidenceActionsContract evidence() {
        return new EvidenceActions(sessionHost);
    }

    @Override
    public DriverContract and() {
        return owner;
    }

    MobileSessionHost sessionHost() {
        return sessionHost;
    }

    AppiumDriver driver() {
        if (driver.getSessionId() == null) {
            throw new UnsupportedOperationException("Mobile actions require a live Appium session.");
        }
        return driver;
    }

    AppiumDriver traceDriver() {
        return driver;
    }

    TouchActions touchActions() {
        // Appium java-client 11 removed PerformsTouchActions; W3C Interactive + mobile: gestures
        // remain on every live AppiumDriver (see v10-to-v11 migration guide).
        driver();
        return owner.touch();
    }

    private final class SessionHost implements MobileSessionHost {
        @Override public MobileActionsContract contract() { return MobileActions.this; }
        @Override public AppiumDriver driver() { return MobileActions.this.driver(); }
        @Override public AppiumDriver traceDriver() { return MobileActions.this.traceDriver(); }
        @Override public TouchActions touchActions() { return MobileActions.this.touchActions(); }
    }

    private UnsupportedOperationException unsupported(String category) {
        return new UnsupportedOperationException("Mobile " + category + " actions are not available yet for this session.");
    }

    private static AppiumDriver liveAppiumDriver(SHAFT.GUI.WebDriver owner) {
        if (owner == null) {
            throw new UnsupportedOperationException("Mobile actions require a live Appium session.");
        }
        Object candidate;
        try {
            candidate = owner.getNativeDriver();
        } catch (RuntimeException closedSession) {
            throw new UnsupportedOperationException("Mobile actions require a live Appium session.");
        }
        if (!(candidate instanceof AppiumDriver appiumDriver) || appiumDriver.getSessionId() == null) {
            throw new UnsupportedOperationException("Mobile actions require a live Appium session.");
        }
        return appiumDriver;
    }
}
