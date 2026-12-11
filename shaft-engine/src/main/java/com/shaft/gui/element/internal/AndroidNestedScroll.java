package com.shaft.gui.element.internal;

import org.openqa.selenium.By;
import org.openqa.selenium.Rectangle;
import org.openqa.selenium.WebElement;

import javax.annotation.Nullable;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Helpers for Android Compose / nested-scroll swipe-into-view (#7623).
 *
 * <p>Compose controls often stay in the accessibility tree with {@code displayed=false}
 * and inverted or empty clip bounds until a real nested scrollable moves. Null-container
 * {@code mobile: scrollGesture} can report no movement while {@code scrollable=true}
 * (e.g. {@code nestedScrollView}) would move under an {@code elementId}-bound gesture.
 */
public final class AndroidNestedScroll {
    /** UiAutomator2 nodes that advertise they can scroll. */
    public static final By SCROLLABLE = By.xpath("//*[@scrollable='true']");
    private static final Pattern NODE_TAG = Pattern.compile("<[^/?!][^>]*>");
    private static final Pattern BOUNDS_ATTR = Pattern.compile("bounds=\"\\[(-?\\d+),(-?\\d+)]\\[(-?\\d+),(-?\\d+)]\"");
    private static final Pattern RESOURCE_ID_ATTR = Pattern.compile("resource-id=\"([^\"]+)\"");
    private static final Pattern TEXT_ATTR = Pattern.compile("text=\"([^\"]+)\"");
    private static final Pattern DESC_ATTR = Pattern.compile("content-desc=\"([^\"]+)\"");

    private AndroidNestedScroll() {
    }

    /**
     * Snapshot of a swipe target that is already in the tree but may not be in the viewport.
     */
    public record TargetPresence(boolean displayed, int x, int y, int width, int height) {
        public boolean invertedOrEmpty() {
            return width <= 0 || height <= 0;
        }

        public boolean clippedOutOfView() {
            return !displayed || invertedOrEmpty();
        }

        /**
         * Short diagnosis for failure messages, or {@code null} when the target looks fine.
         */
        public String diagnosis() {
            if (!clippedOutOfView()) {
                return null;
            }
            return "target has inverted / non-displayed bounds (displayed=" + displayed
                    + ", x=" + x + ", y=" + y + ", w=" + width + ", h=" + height + ")";
        }
    }

    public static TargetPresence inspect(WebElement element) {
        boolean displayed;
        Rectangle rect;
        try {
            displayed = element.isDisplayed();
        } catch (RuntimeException ignored) {
            displayed = false;
        }
        try {
            rect = element.getRect();
        } catch (RuntimeException ignored) {
            return new TargetPresence(displayed, 0, 0, 0, 0);
        }
        return new TargetPresence(displayed, rect.getX(), rect.getY(), rect.getWidth(), rect.getHeight());
    }

    /**
     * Prefer a displayed nested-scroll resource-id, else the largest positive-area displayed
     * scrollable that intersects the screen.
     */
    public static WebElement pickScrollable(List<WebElement> candidates, int screenWidth, int screenHeight) {
        if (candidates == null || candidates.isEmpty()) {
            return null;
        }
        int safeWidth = Math.max(screenWidth, 1);
        int safeHeight = Math.max(screenHeight, 1);
        List<Scored> scored = new ArrayList<>();
        for (WebElement candidate : candidates) {
            Scored score = score(candidate, safeWidth, safeHeight);
            if (score != null) {
                scored.add(score);
            }
        }
        if (scored.isEmpty()) {
            return null;
        }
        scored.sort(Comparator
                .comparingInt((Scored s) -> s.nestedScroll ? 0 : 1)
                .thenComparing(Comparator.comparingInt((Scored s) -> s.area).reversed()));
        return scored.getFirst().element;
    }

    public static String resourceId(WebElement element) {
        try {
            String dom = element.getDomAttribute("resource-id");
            if (dom != null && !dom.isBlank()) {
                return dom;
            }
        } catch (RuntimeException ignored) {
            // fall through to getAttribute
        }
        try {
            String attr = element.getAttribute("resource-id");
            return attr == null ? "" : attr;
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    /**
     * Resolves an Android element's {@code resource-id}, falling back to XML page-source bounds
     * correlation when UiAutomator2 returns {@code null} for bare Compose {@code testTagsAsResourceId=true} tags (#8278).
     *
     * @param element    target Android element
     * @param pageSource current XML hierarchy dump, or {@code null}
     * @return resolved resource-id or empty string
     */
    public static String resolveResourceId(WebElement element, String pageSource) {
        String direct = resourceId(element);
        if (!direct.isBlank() || element == null || pageSource == null || pageSource.isBlank()) {
            return direct;
        }
        Rectangle rect;
        try {
            rect = element.getRect();
        } catch (RuntimeException ignored) {
            return "";
        }
        String targetBounds = "[" + rect.getX() + "," + rect.getY() + "]["
                + (rect.getX() + rect.getWidth()) + "," + (rect.getY() + rect.getHeight()) + "]";
        Matcher matcher = NODE_TAG.matcher(pageSource);
        while (matcher.find()) {
            String tag = matcher.group();
            if (tag.contains(targetBounds)) {
                Matcher idMatcher = RESOURCE_ID_ATTR.matcher(tag);
                if (idMatcher.find() && !idMatcher.group(1).isBlank()) {
                    return idMatcher.group(1);
                }
            }
        }
        return "";
    }

    /**
     * Extracts visible row identity -> top-Y coordinates across the entire Android viewport (#8277).
     * Inspecting all visible rows prevents sticky or top-clamped Row-0 headers from masking real scroll progress.
     *
     * @param pageSource Android UiAutomator2 XML dump
     * @return ordered map of visible row key to top-Y pixel coordinate
     */
    public static Map<String, Integer> extractVisibleRowTops(String pageSource) {
        Map<String, Integer> rows = new LinkedHashMap<>();
        for (Map.Entry<String, RowOrigin> entry : extractVisibleRowOrigins(pageSource).entrySet()) {
            rows.put(entry.getKey(), entry.getValue().top());
        }
        return rows;
    }

    private static Map<String, RowOrigin> extractVisibleRowOrigins(@Nullable String pageSource) {
        Map<String, RowOrigin> rows = new LinkedHashMap<>();
        if (pageSource == null || pageSource.isBlank()) {
            return rows;
        }
        Map<String, Integer> counts = new LinkedHashMap<>();
        Matcher matcher = NODE_TAG.matcher(pageSource);
        while (matcher.find()) {
            String tag = matcher.group();
            Matcher bounds = BOUNDS_ATTR.matcher(tag);
            if (!bounds.find()) {
                continue;
            }
            int left;
            int top;
            int right;
            int bottom;
            try {
                left = Integer.parseInt(bounds.group(1));
                top = Integer.parseInt(bounds.group(2));
                right = Integer.parseInt(bounds.group(3));
                bottom = Integer.parseInt(bounds.group(4));
            } catch (NumberFormatException ignored) {
                continue;
            }
            if (right <= left || bottom <= top) {
                continue;
            }
            String label = rowLabel(tag);
            if (!label.isBlank()) {
                int occurrence = counts.merge(label, 1, Integer::sum);
                String key = occurrence == 1 ? label : label + "#" + occurrence;
                rows.put(key, new RowOrigin(left, top));
            }
        }
        return rows;
    }

    /**
     * Returns {@code true} when an Android scroll step either changed the visible row label set or shifted
     * any tracked row vertically or horizontally by at least {@code minPixelShift} pixels (#8277).
     *
     * @param beforePageSource XML page source before the scroll gesture
     * @param afterPageSource  XML page source after the scroll gesture
     * @param minPixelShift    minimum pixel delta to count as movement
     * @return {@code true} when viewport progress occurred or page source was unavailable
     */
    public static boolean hasViewportMoved(@Nullable String beforePageSource,
                                           @Nullable String afterPageSource,
                                           int minPixelShift) {
        if (beforePageSource == null || afterPageSource == null) {
            return true;
        }
        if (beforePageSource.equals(afterPageSource)) {
            return false;
        }
        Map<String, RowOrigin> beforeRows = extractVisibleRowOrigins(beforePageSource);
        Map<String, RowOrigin> afterRows = extractVisibleRowOrigins(afterPageSource);
        if (beforeRows.isEmpty() && afterRows.isEmpty()) {
            return true;
        }
        if (!beforeRows.keySet().equals(afterRows.keySet())) {
            return true;
        }
        int threshold = Math.max(1, minPixelShift);
        for (Map.Entry<String, RowOrigin> entry : beforeRows.entrySet()) {
            RowOrigin before = entry.getValue();
            RowOrigin after = afterRows.get(entry.getKey());
            if (after != null && (Math.abs(after.top() - before.top()) >= threshold
                    || Math.abs(after.left() - before.left()) >= threshold)) {
                return true;
            }
        }
        return false;
    }

    private static String rowLabel(String tag) {
        // Combine resource-id with text/content-desc so uniform Android ListView item ids
        // (e.g. android:id/text1) stay distinct across different visible rows.
        String resourceId = firstMatch(RESOURCE_ID_ATTR, tag);
        String text = firstMatch(TEXT_ATTR, tag);
        String desc = firstMatch(DESC_ATTR, tag);
        if (!resourceId.isBlank()) {
            if (!text.isBlank()) {
                return resourceId + "|" + text;
            }
            if (!desc.isBlank()) {
                return resourceId + "|" + desc;
            }
            return resourceId;
        }
        return !text.isBlank() ? text : desc;
    }

    private static String firstMatch(Pattern pattern, String tag) {
        Matcher matcher = pattern.matcher(tag);
        if (matcher.find() && !matcher.group(1).isBlank()) {
            return matcher.group(1).trim();
        }
        return "";
    }

    private record RowOrigin(int left, int top) {
    }

    public static boolean looksLikeNestedScroll(String resourceId) {
        if (resourceId == null || resourceId.isBlank()) {
            return false;
        }
        String lower = resourceId.toLowerCase(Locale.ROOT);
        return lower.contains("nestedscroll");
    }

    private static Scored score(WebElement element, int screenWidth, int screenHeight) {
        TargetPresence presence = inspect(element);
        if (!presence.displayed() || presence.invertedOrEmpty()) {
            return null;
        }
        int left = Math.max(presence.x(), 0);
        int top = Math.max(presence.y(), 0);
        int right = Math.min(presence.x() + presence.width(), screenWidth);
        int bottom = Math.min(presence.y() + presence.height(), screenHeight);
        int area = Math.max(0, right - left) * Math.max(0, bottom - top);
        if (area <= 0) {
            return null;
        }
        return new Scored(element, area, looksLikeNestedScroll(resourceId(element)));
    }

    private record Scored(WebElement element, int area, boolean nestedScroll) {
    }
}
