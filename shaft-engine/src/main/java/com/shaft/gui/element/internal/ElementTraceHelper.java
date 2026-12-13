package com.shaft.gui.element.internal;

import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.internal.MobileTraceMetadata;
import com.shaft.tools.io.internal.TraceEventRecorder;
import org.openqa.selenium.By;
import org.openqa.selenium.WebDriver;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Package-private trace formatting helper extracted from {@link ElementActionsHelper}.
 */
final class ElementTraceHelper {
    private ElementTraceHelper() {
    }

    static void recordElementTrace(WebDriver driver, String actionName, String testData, By elementLocator,
                                   String message, String elementName, Boolean passFailStatus,
                                   List<List<Object>> attachments, Throwable... rootCauseException) {
        if (calledFromElementActions()) {
            return;
        }
        String category = traceCategory();
        TraceEventRecorder.record(category, actionName, Boolean.TRUE.equals(passFailStatus) ? "passed" : "failed",
                elementLocator == null ? "" : JavaHelper.formatLocatorToString(elementLocator), driver, message,
                firstThrowable(rootCauseException), traceMetadata(driver, testData, elementName, category,
                        !Boolean.TRUE.equals(passFailStatus)), summarizeAttachments(attachments));
    }

    private static boolean calledFromElementActions() {
        for (StackTraceElement frame : Thread.currentThread().getStackTrace()) {
            if ("com.shaft.gui.element.internal.Actions".equals(frame.getClassName())) {
                return true;
            }
        }
        return false;
    }

    private static String traceCategory() {
        for (StackTraceElement frame : Thread.currentThread().getStackTrace()) {
            if ("com.shaft.gui.element.TouchActions".equals(frame.getClassName())) {
                return "touch";
            }
        }
        return "element";
    }

    private static Throwable firstThrowable(Throwable[] throwables) {
        return throwables == null || throwables.length == 0 ? null : throwables[0];
    }

    private static Map<String, String> traceMetadata(WebDriver driver, String testData, String elementName,
                                                     String category, boolean includeNativeSource) {
        Map<String, String> metadata = new LinkedHashMap<>();
        if (testData != null && !testData.isBlank()) {
            metadata.put("testDataLength", String.valueOf(testData.length()));
            if ("touch".equals(category)) {
                metadata.put("gestureParameters", testData);
            }
        }
        if (elementName != null && !elementName.isBlank()) {
            metadata.put("elementName", elementName);
        }
        metadata.putAll(MobileTraceMetadata.mobileMetadata(driver, includeNativeSource));
        return metadata;
    }

    private static List<String> summarizeAttachments(List<List<Object>> attachments) {
        if (attachments == null || attachments.isEmpty()) {
            return List.of();
        }
        List<String> summaries = new ArrayList<>();
        for (List<Object> attachment : attachments) {
            if (attachment == null || attachment.isEmpty()) {
                continue;
            }
            String description = String.valueOf(attachment.getFirst());
            String name = attachment.size() > 1 ? String.valueOf(attachment.get(1)) : "";
            Object payload = attachment.size() > 2 ? attachment.get(2) : null;
            summaries.add(description + (name.isBlank() ? "" : " - " + name) + payloadSize(payload));
        }
        return summaries;
    }

    private static String payloadSize(Object payload) {
        if (payload instanceof byte[] bytes) {
            return " (" + bytes.length + " bytes)";
        }
        if (payload instanceof CharSequence text) {
            return " (" + text.length() + " chars)";
        }
        return "";
    }
}
