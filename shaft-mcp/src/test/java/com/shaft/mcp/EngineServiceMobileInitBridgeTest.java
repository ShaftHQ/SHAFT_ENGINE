package com.shaft.mcp;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyDouble;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

/**
 * {@code driver_initialize} dispatches {@code engine=MOBILE_NATIVE} and {@code engine=MOBILE_WEB}
 * directly to {@link MobileService} without a static bridge workaround (cycle removed in #8359).
 */
class EngineServiceMobileInitBridgeTest {

    @Test
    // assert-justified: static mobileInitBridge removed in #8359; direct MobileService dispatch verified via Mockito verify
    void initializeDriverDispatchesMobileNativeDirectlyToMobileService() {
        MobileService mobileService = mock(MobileService.class);
        EngineService engineService = new EngineService(mock(PlaywrightService.class), mobileService);
        McpMobileInitOptions options = new McpMobileInitOptions(
                null, null, "Pixel 6", null, null, null, null, null,
                "Android", null, null, null, null, null, null, null, null);

        engineService.initializeDriver(null, ActiveEngine.MOBILE_NATIVE, options);

        verify(mobileService).initializeNative(
                eq("Android"), eq("Pixel 6"), anyString(), anyString(),
                anyString(), anyString(), anyString(), anyString(), anyString(), anyString());
    }

    @Test
    // assert-justified: static mobileInitBridge removed in #8359; direct MobileService dispatch verified via Mockito verify
    void initializeDriverDispatchesMobileWebDirectlyAndDefaultsOptionsWhenOmitted() {
        MobileService mobileService = mock(MobileService.class);
        EngineService engineService = new EngineService(mock(PlaywrightService.class), mobileService);

        engineService.initializeDriver(null, ActiveEngine.MOBILE_WEB, null);

        verify(mobileService).initializeWebEmulation(
                eq(""), eq(""), eq(""), eq(0), eq(0), anyDouble(), eq(""), anyBoolean());
    }

    @Test
    void initializeDriverExplainsMissingMobileServiceInsteadOfThrowingNpe() {
        EngineService engineService = new EngineService(
                mock(PlaywrightService.class), null, McpEngineSessionState.shared());

        IllegalStateException failure = assertThrows(IllegalStateException.class,
                () -> engineService.initializeDriver(null, ActiveEngine.MOBILE_NATIVE, null));

        assertEquals(true, failure.getMessage().contains("mobile"));
    }
}
