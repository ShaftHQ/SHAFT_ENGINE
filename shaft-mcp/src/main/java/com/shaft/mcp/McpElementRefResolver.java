package com.shaft.mcp;

import org.openqa.selenium.By;

/**
 * Resolves either explicit (strategy, value) locators or compact ARIA/A11y {@code @eN} element
 * reference tokens cached in the active {@link McpSessionContext}.
 */
final class McpElementRefResolver {
    private McpElementRefResolver() {
    }

    static ResolvedLocator resolve(locatorStrategy strategy, String value) {
        if (value != null && value.trim().matches("@e\\d+")) {
            McpSessionContext.ElementRefEntry entry = McpSessionRegistry.currentSession().elementRef(value.trim());
            if (entry == null) {
                throw new IllegalArgumentException(
                        "Element ref " + value.trim() + " is not cached in the active session; "
                                + "capture a fresh browser_aria_snapshot or desktop_inspect_tree first.");
            }
            if (entry.xpath() != null && !entry.xpath().isBlank()) {
                return new ResolvedLocator(locatorStrategy.XPATH, entry.xpath(), By.xpath(entry.xpath()));
            }
            if (entry.cssSelector() != null && !entry.cssSelector().isBlank()) {
                return new ResolvedLocator(locatorStrategy.CSSSELECTOR, entry.cssSelector(), By.cssSelector(entry.cssSelector()));
            }
            if (entry.strategy() != null && !entry.strategy().isBlank() && entry.value() != null) {
                locatorStrategy parsed = locatorStrategy.valueOf(entry.strategy());
                return new ResolvedLocator(parsed, entry.value(), McpEngineSessionState.getLocator(parsed, entry.value()));
            }
        }
        if (strategy == null) {
            throw new IllegalArgumentException("locatorStrategy is required unless locatorValue is an @eN element ref.");
        }
        return new ResolvedLocator(strategy, value, McpEngineSessionState.getLocator(strategy, value));
    }

    record ResolvedLocator(locatorStrategy strategy, String value, By by) {
    }
}
