package com.shaft.mcp;

import com.microsoft.playwright.BrowserContext;
import com.microsoft.playwright.Mouse;
import com.microsoft.playwright.Page;
import com.shaft.capture.model.CaptureReadiness;
import com.shaft.driver.SHAFT;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.Mockito;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyDouble;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class McpDemoOverlayHelperTest {
    private static final ObjectMapper MAPPER = new ObjectMapper();

    @Test
    void demoOverlayInitScriptIsCspSafeAndMountsCursorAndRipple() {
        String script = McpDemoOverlayHelper.demoOverlayInitScript();
        assertTrue(script.contains("shaft-demo-cursor"));
        assertTrue(script.contains("shaft-demo-ripple"));
        assertTrue(script.contains("pointermove"));
        assertTrue(script.contains("pointerdown"));
        assertFalse(script.contains("eval("), "must remain CSP-safe");
        assertFalse(script.contains("<style"), "must rely on inline element styles");
        assertFalse(script.contains("http://") || script.contains("https://"), "must not reference external URLs");
    }

    @Test
    void easeCursorPathInterpolatesMonotonicallyToExactTarget() {
        List<double[]> path = McpDemoOverlayHelper.easeCursorPath(10.0, 20.0, 210.0, 120.0, 6);
        assertEquals(6, path.size());
        assertEquals(210.0, path.getLast()[0], 1e-6);
        assertEquals(120.0, path.getLast()[1], 1e-6);
        double prevX = 10.0;
        for (double[] pt : path) {
            assertTrue(pt[0] >= prevX && pt[0] <= 210.0);
            prevX = pt[0];
        }
    }

    @Test
    void sessionAndPlaywrightRecordStopEmitTimingSidecarJson(@TempDir Path temp) throws Exception {
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(temp);
        PlaywrightService playwright = new PlaywrightService(policy);
        Path expectedSidecar = temp.resolve("recordings/demo-walkthrough-timings.json");
        McpSessionRegistry.runInScope("demo-session", false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            session.setDemoOverlay(true);
            session.recordDemoTiming("click", "ID:submit", 120.0, 340.0, "ok");
            session.recordDemoTiming("hover", "CSS:.menu", 60.0, 42.0, "ok");

            playwright.recordStart("recordings/demo-walkthrough.json", "demo", false);
            McpMobileRecordingStatus stopped = playwright.recordStop(false);
            assertEquals(CaptureReadiness.State.BLOCKED, stopped.readiness());
        });
        assertTrue(Files.isRegularFile(expectedSidecar), "expected timing sidecar next to recording");
        JsonNode tree = MAPPER.readTree(expectedSidecar.toFile());
        assertEquals("demo-session", tree.path("sessionId").asText());
        assertEquals(2, tree.path("eventCount").asInt());
        assertEquals("click", tree.path("events").get(0).path("action").asText());
        assertEquals(120.0, tree.path("events").get(0).path("x").asDouble());
    }

    @Test
    void playwrightDemoOverlayAttachesInitScriptGlidesCursorAndResetsOnDiscard(@TempDir Path temp) {
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(temp);
        PlaywrightService playwright = new PlaywrightService(policy);

        SHAFT.GUI.Playwright driver = mock(SHAFT.GUI.Playwright.class);
        Page page = mock(Page.class);
        BrowserContext context = mock(BrowserContext.class);
        Mouse mouse = mock(Mouse.class);
        com.microsoft.playwright.Locator pwLocator = mock(com.microsoft.playwright.Locator.class);
        com.microsoft.playwright.options.BoundingBox box = new com.microsoft.playwright.options.BoundingBox();
        box.x = 100.0;
        box.y = 200.0;
        box.width = 40.0;
        box.height = 20.0;
        com.shaft.gui.playwright.element.ElementActions elementActions =
                mock(com.shaft.gui.playwright.element.ElementActions.class);

        when(driver.getDriver()).thenReturn(page);
        when(driver.element()).thenReturn(elementActions);
        when(page.context()).thenReturn(context);
        when(page.mouse()).thenReturn(mouse);
        when(page.locator(any())).thenReturn(pwLocator);
        when(pwLocator.boundingBox(any())).thenReturn(box);
        when(pwLocator.count()).thenReturn(1);

        Path defaultSidecar = McpDemoOverlayHelper.sidecarPathForRecording(null, temp);
        McpDemoOverlayHelper.writeTimingSidecar(defaultSidecar, "", -1L, null);
        assertTrue(Files.isRegularFile(defaultSidecar));

        McpSessionRegistry.runInScope("playwright-demo", false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            session.setPlaywrightDriver(driver);
            playwright.enableDemoOverlay();
            assertTrue(session.demoOverlay());

            playwright.click(locatorStrategy.ID, "btnSave");
            playwright.doubleClick(locatorStrategy.ID, "btnOpen");
            playwright.hover(locatorStrategy.ID, "menuItem");
            playwright.type(locatorStrategy.ID, "searchBox", "hello");
            playwright.clickUsingJavaScript(locatorStrategy.ID, "jsBtn");
            assertEquals(5, session.demoTimingsSnapshot().size());

            playwright.recordStart("recordings/discarded.json", "demo", false);
            McpMobileRecordingStatus stopped = playwright.recordStop(true);
            assertFalse(stopped.active());
            assertTrue(session.demoTimingsSnapshot().isEmpty());
            session.setPlaywrightDriver(null);
        });
        verify(context).addInitScript(Mockito.contains("shaft-demo-cursor"));
        verify(mouse, atLeast(6)).move(anyDouble(), anyDouble());

        var normalized = new McpDemoOverlayHelper.ActionTiming(-5L, null, null, null, null, " ");
        assertEquals(0L, normalized.offsetMs());
        assertEquals("", normalized.action());
        assertEquals("", normalized.target());
        assertEquals("ok", normalized.status());
        assertEquals(2, McpDemoOverlayHelper.easeCursorPath(0, 0, 10, 10, 1).size());
        assertEquals(temp.resolve("plain-timings.json"),
                McpDemoOverlayHelper.sidecarPathForRecording(temp.resolve("plain"), temp));
    }
}
