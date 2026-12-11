package com.shaft.mcp;

import com.shaft.capture.runtime.CaptureManager;
import com.shaft.capture.runtime.CaptureStatus;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Path;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave1CaptureAndApiParityTest {

    @Test
    void interactiveCaptureDefaultsToHeadedWhileApiCaptureStaysHeadless() {
        assertFalse(CaptureService.resolveInteractiveHeadless(null));
        assertTrue(CaptureService.resolveInteractiveHeadless(true));
        assertFalse(CaptureService.resolveInteractiveHeadless(false));

        assertTrue(CaptureService.resolveHeadless(null));
        assertTrue(CaptureService.resolveHeadless(true));
        assertFalse(CaptureService.resolveHeadless(false));
    }

    @Test
    void managerSupportsAssertAndPausedModesAndUnionStatusTracksOverlayStop(@TempDir Path temp) {
        CaptureManager manager = new CaptureManager();
        CaptureService service = new CaptureService(manager, McpWorkspacePolicy.of(temp), new McpCaptureCodeBlockService());
        try {
            assertEquals("assert", service.setMode("assert"));
            assertEquals("paused", service.setMode("paused"));
            assertEquals("record", service.setMode("record"));

            McpCaptureUnionStatus union = new McpCaptureUnionStatus(
                    ActiveEngine.WEB, CaptureStatus.notRunning(), null, null, true);
            assertTrue(union.recorderStoppedByUser());
        } finally {
            service.close();
        }
    }

    @Test
    void apiGenerateSnippetReturnsFluentShaftApiChain(@TempDir Path temp) {
        ApiMcpService api = new ApiMcpService(McpWorkspacePolicy.of(temp));
        Map<String, Object> out = api.generateSnippet(
                "https://api.example.test",
                "/users",
                "GET",
                "{}",
                "",
                "",
                200,
                "$.status=ok");
        String snippet = String.valueOf(out.get("javaSnippet"));
        assertTrue(snippet.contains("new SHAFT.API(\"https://api.example.test\")"));
        assertTrue(snippet.contains(".get(\"/users\")"));
        assertTrue(snippet.contains(".statusCode().isEqualTo(200)"));
        assertTrue(snippet.contains(".extractedJsonValue(\"$.status\").isEqualTo(\"ok\")"));
    }
}
