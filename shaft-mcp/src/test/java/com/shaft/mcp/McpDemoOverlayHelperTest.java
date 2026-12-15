package com.shaft.mcp;

import com.shaft.capture.model.CaptureReadiness;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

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
        McpSessionRegistry.runInScope("demo-session", false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            session.setDemoOverlay(true);
            session.recordDemoTiming("click", "ID:submit", 120.0, 340.0, "ok");
            session.recordDemoTiming("hover", "CSS:.menu", 60.0, 42.0, "ok");

            playwright.recordStart("recordings/demo-walkthrough.json", "demo", false);
            McpMobileRecordingStatus stopped = playwright.recordStop(false);
            assertEquals(CaptureReadiness.State.BLOCKED, stopped.readiness());

            Path expectedSidecar = temp.resolve("recordings/demo-walkthrough-timings.json");
            assertTrue(Files.isRegularFile(expectedSidecar), "expected timing sidecar next to recording");
            JsonNode tree = MAPPER.readTree(expectedSidecar.toFile());
            assertEquals("demo-session", tree.path("sessionId").asText());
            assertEquals(2, tree.path("eventCount").asInt());
            assertEquals("click", tree.path("events").get(0).path("action").asText());
            assertEquals(120.0, tree.path("events").get(0).path("x").asDouble());
        });
    }
}
