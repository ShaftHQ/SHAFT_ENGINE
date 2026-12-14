package com.shaft.tools.io;

import com.shaft.tools.io.internal.AllureManager;
import com.shaft.tools.io.internal.BrowserObservabilityRecorder;
import com.shaft.tools.io.internal.MobileTraceMetadata;
import com.shaft.tools.io.internal.TraceArchiveReader;
import com.shaft.tools.io.internal.TraceEventRecorder;
import org.openqa.selenium.WebDriver;

import javax.annotation.Nullable;
import java.io.IOException;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Public facade over internal reporting, observability snapshots, and mobile trace recorders
 * for downstream modules such as {@code shaft-mcp} so they never import {@code com.shaft.tools.io.internal.*}.
 */
public final class EngineReportingFacade {
    /** Read-only network transaction snapshot projected for external consumers. */
    public record NetworkSnapshot(
            int id,
            String method,
            String url,
            int status,
            String mimeType,
            long durationMs,
            long requestSizeBytes,
            long responseSizeBytes,
            String failureReason,
            long timestamp,
            String bodyPreview,
            Map<String, String> requestHeaders,
            Map<String, String> responseHeaders,
            String requestBodyPreview) {
        public NetworkSnapshot {
            requestHeaders = requestHeaders == null ? Map.of() : Map.copyOf(requestHeaders);
            responseHeaders = responseHeaders == null ? Map.of() : Map.copyOf(responseHeaders);
        }
    }

    private EngineReportingFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Opens the generated Allure report after execution when configured. */
    public static void openAllureReportAfterExecution() {
        AllureManager.openAllureReportAfterExecution();
    }

    /** Returns a snapshot of observed browser network requests on the current thread. */
    public static List<NetworkSnapshot> networkSnapshot() {
        return BrowserObservabilityRecorder.snapshot().stream()
                .map(e -> new NetworkSnapshot(
                        e.id(), e.method(), e.url(), e.status(), e.mimeType(),
                        e.durationMs(), e.requestSizeBytes(), e.responseSizeBytes(),
                        e.failureReason(), e.timestamp(), e.bodyPreview(),
                        e.requestHeaders(), e.responseHeaders(), e.requestBodyPreview()))
                .toList();
    }

    /** Returns the MCP mobile device profile map for the active driver and browser name. */
    public static Map<String, String> mcpDeviceProfile(@Nullable WebDriver driver, @Nullable String browserName) {
        return MobileTraceMetadata.mcpDeviceProfile(driver, browserName);
    }

    /** Returns the MCP mobile device profile map when only a browser name is available. */
    public static Map<String, String> mcpDeviceProfile(@Nullable String browserName) {
        return MobileTraceMetadata.mcpDeviceProfile(browserName);
    }

    /** Collects mobile session trace metadata for the given driver. */
    public static Map<String, String> mobileMetadata(@Nullable WebDriver driver, boolean includeNativeSource) {
        return MobileTraceMetadata.mobileMetadata(driver, includeNativeSource);
    }

    /** Records an instant trace event without exposing {@code TraceEventRecorder}. */
    public static void recordTraceEvent(
            String category,
            String name,
            String status,
            String target,
            @Nullable WebDriver driver,
            String summary,
            @Nullable Throwable error,
            Map<String, String> metadata,
            List<String> attachments) {
        TraceEventRecorder.record(category, name, status, target, driver, summary, error, metadata, attachments);
    }

    /** Extracts a named entry from a bounded SHAFT trace ZIP archive. */
    public static long extractTraceArchiveEntry(Path archive, String name, Path target, long maxEntryBytes)
            throws IOException {
        return TraceArchiveReader.extractNamed(archive, name, target, maxEntryBytes);
    }
}
