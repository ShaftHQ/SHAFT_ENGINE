package com.shaft.mcp;

import com.shaft.driver.SHAFT;
import com.shaft.gui.driver.ElementActionsFacade;
import com.shaft.properties.PropertyCatalog;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.util.List;

import static com.shaft.mcp.McpEngineSessionState.driverContract;
import static com.shaft.mcp.McpEngineSessionState.elementActions;
import static com.shaft.mcp.McpEngineSessionState.getDriver;
import static com.shaft.mcp.McpEngineSessionState.getLocator;

/**
 * MCP-safe element actions. Sensitive values are returned only to direct callers and are never logged.
 */
@Service
@SuppressWarnings("VariableNameSameAsType")
public class ElementService {
    private static final Logger logger = LoggerFactory.getLogger(ElementService.class);
    /** Outlines {@code arguments[0]} for two seconds, then restores each element's own outline. */
    static final String HIGHLIGHT_SCRIPT = "arguments[0].forEach(function (e) {"
            + "var outline = e.style.outline, offset = e.style.outlineOffset;"
            + "e.style.outline = '3px solid #e8178a'; e.style.outlineOffset = '2px';"
            + "setTimeout(function () { e.style.outline = outline; e.style.outlineOffset = offset; }, 2000);"
            + "});";
    private final PlaywrightService playwrightService;
    private final MobileService mobileService;

    /**
     * Creates the default element service, wiring default Playwright/mobile services for direct
     * Java callers and tests that construct this class without Spring.
     */
    public ElementService() {
        this(new PlaywrightService(), new MobileService());
    }

    @Autowired
    ElementService(PlaywrightService playwrightService, MobileService mobileService) {
        this.playwrightService = playwrightService;
        this.mobileService = mobileService;
    }

    /**
     * Hovers over an element, dispatching to whichever engine is currently active. Mobile engines
     * (MOBILE_NATIVE/MOBILE_WEB) share the same WebDriver-backed session as WEB and use the same
     * code path; only Playwright uses a distinct driver instance.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and, when a Playwright recording is active, the recorded step's code block
     */
    @Tool(name = "element_hover", description = "hovers over an element; dispatches to the active engine and "
            + "records the step when a Playwright recording is active")
    /**
     * Hovers over the located element.
     */
    public ElementActionResult hover(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        if (engine == ActiveEngine.PLAYWRIGHT) {
            return fromDispatchResult(engine, playwrightService.hover(locatorStrategy, locatorValue));
        }
        withLocator(locatorStrategy, locatorValue, "hover", locator -> elementActions().hover(locator));
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /**
     * Clicks an element, dispatching to whichever engine is currently active (web/mobile WebDriver
     * or Playwright) and routing through that engine's recording wrapper when a mobile or Playwright
     * recording is active.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param mode click gesture; blank/omitted defaults to {@link ClickMode#SINGLE}. {@link ClickMode#DOUBLE}
     *             and {@link ClickMode#LONG} absorb the former element_double_click/element_click_and_hold/
     *             mobile_double_tap/mobile_long_tap tools; {@link ClickMode#LONG} is not supported on the
     *             Playwright engine.
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    @Tool(name = "element_click", description = "clicks an element; mode is single (default), double, or long, and records the step on mobile or Playwright")
    /**
     * Clicks the located element with the given click mode.
     */
    public ElementActionResult click(
            locatorStrategy locatorStrategy,
            String locatorValue,
            @ToolParam(required = false) ClickMode mode) {
        ClickMode resolvedMode = mode == null ? ClickMode.SINGLE : mode;
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        return switch (engine) {
            case PLAYWRIGHT -> fromDispatchResult(engine,
                    playwrightService.dispatchClick(locatorStrategy, locatorValue, resolvedMode));
            case MOBILE_NATIVE, MOBILE_WEB -> fromDispatchResult(engine,
                    mobileService.dispatchClick(locatorStrategy, locatorValue, resolvedMode));
            case WEB, NONE, DESKTOP -> {
                webClick(locatorStrategy, locatorValue, resolvedMode);
                yield new ElementActionResult(engine.name(), false, null, List.of());
            }
        };
    }

    /**
     * Java-caller convenience overload defaulting {@code mode} to {@link ClickMode#SINGLE}; not an
     * MCP tool.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    public ElementActionResult click(locatorStrategy locatorStrategy, String locatorValue) {
        return click(locatorStrategy, locatorValue, null);
    }

    private static void webClick(locatorStrategy locatorStrategy, String locatorValue, ClickMode mode) {
        withLocator(locatorStrategy, locatorValue, "click", locator -> {
            switch (mode) {
                case DOUBLE -> elementActions().doubleClick(locator);
                case LONG -> elementActions().clickAndHold(locator);
                case SINGLE -> elementActions().click(locator);
            }
        });
    }

    private static ElementActionResult fromDispatchResult(ActiveEngine engine, McpMobileActionResult result) {
        return new ElementActionResult(engine.name(), result.recorded(), result.codeBlock(), result.warnings());
    }

    /**
     * Clicks an element using SHAFT semantic locator behavior for direct Java callers.
     * Not exposed as an MCP tool because semantic names may contain sensitive application text.
     *
     * @param elementName semantic element name
     */
    public void clickSemantic(String elementName) {
        try {
            elementActions().click(elementName);
            logger.info("Semantic click completed (name length: {})", safeLength(elementName));
        } catch (Exception exception) {
            logger.error("Semantic click failed (name redacted)", exception);
            throw exception;
        }
    }

    /**
     * Compatibility alias for older clients; not exposed as an MCP tool.
     *
     * @param elementName semantic element name
     */
    @Deprecated(forRemoval = false)
    public void clickUsingAI(String elementName) {
        clickSemantic(elementName);
    }

    /**
     * Types text into an element, dispatching to whichever engine is currently active and routing
     * through that engine's recording wrapper when a mobile or Playwright recording is active.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param text text to type
     * @param append when true, appends instead of clearing first; blank/omitted defaults to false
     * @param clear when false, types without clearing first (equivalent to {@code append=true});
     *              blank/omitted defaults to true
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    @Tool(name = "element_type", description = "types text into an element; append adds text and clear=false keeps existing text; records the step on mobile or Playwright")
    /**
     * Types text into the located element, optionally appending.
     */
    public ElementActionResult type(
            locatorStrategy locatorStrategy,
            String locatorValue,
            String text,
            @ToolParam(required = false) Boolean append,
            @ToolParam(required = false) Boolean clear) {
        boolean resolvedAppend = Boolean.TRUE.equals(append) || Boolean.FALSE.equals(clear);
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        return switch (engine) {
            case PLAYWRIGHT -> fromDispatchResult(engine, resolvedAppend
                    ? playwrightService.appendText(locatorStrategy, locatorValue, text)
                    : playwrightService.type(locatorStrategy, locatorValue, text));
            case MOBILE_NATIVE, MOBILE_WEB -> fromDispatchResult(engine,
                    mobileService.dispatchType(locatorStrategy, locatorValue, text, resolvedAppend));
            case WEB, NONE, DESKTOP -> {
                webType(locatorStrategy, locatorValue, text, resolvedAppend);
                yield new ElementActionResult(engine.name(), false, null, List.of());
            }
        };
    }

    /**
     * Java-caller convenience overload defaulting {@code append}/{@code clear}; not an MCP tool.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param text text to type
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    public ElementActionResult type(locatorStrategy locatorStrategy, String locatorValue, String text) {
        return type(locatorStrategy, locatorValue, text, null, null);
    }

    private static void webType(locatorStrategy locatorStrategy, String locatorValue, String text, boolean append) {
        withLocator(locatorStrategy, locatorValue, append ? "type-append" : "type", locator -> {
            if (append) {
                elementActions().typeAppend(locator, text);
            } else {
                elementActions().type(locator, text);
            }
            logger.info("Typed into element (append: {}, length: {})", append, safeLength(text));
        });
    }

    /**
     * Types text using SHAFT semantic locator behavior for direct Java callers.
     * Not exposed as an MCP tool because semantic names and typed values may contain sensitive application text.
     *
     * @param elementName semantic element name
     * @param textValue text values
     */
    public void typeSemantic(String elementName, CharSequence... textValue) {
        try {
            elementActions().type(elementName, textValue);
            logger.info("Semantic type completed (name length: {}, value count: {}, total length: {})",
                    safeLength(elementName), textValue == null ? 0 : textValue.length, totalLength(textValue));
        } catch (Exception exception) {
            logger.error("Semantic type failed (values redacted)", exception);
            throw exception;
        }
    }

    /**
     * Compatibility alias for older clients; not exposed as an MCP tool.
     *
     * @param elementName semantic element name
     * @param textValue text values
     */
    @Deprecated(forRemoval = false)
    public void typeUsingAI(String elementName, CharSequence... textValue) {
        typeSemantic(elementName, textValue);
    }

    /**
     * Clears an element, dispatching to whichever engine is currently active and routing through
     * that engine's recording wrapper when a mobile or Playwright recording is active.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    @Tool(name = "element_clear", description = "clears text from an element; dispatches to the active engine "
            + "and records the step when a mobile or Playwright recording is active")
    /**
     * Clears the located element.
     */
    public ElementActionResult clear(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        return switch (engine) {
            case PLAYWRIGHT -> fromDispatchResult(engine, playwrightService.clear(locatorStrategy, locatorValue));
            case MOBILE_NATIVE, MOBILE_WEB -> fromDispatchResult(engine, mobileService.clear(locatorStrategy, locatorValue));
            case WEB, NONE, DESKTOP -> {
                withLocator(locatorStrategy, locatorValue, "clear", locator -> elementActions().clear(locator));
                yield new ElementActionResult(engine.name(), false, null, List.of());
            }
        };
    }

    /**
     * Drops a file onto an upload element, dispatching to whichever engine is currently active.
     * Mobile engines (MOBILE_NATIVE/MOBILE_WEB) share the same WebDriver-backed session as WEB and
     * use the same code path; only Playwright uses a distinct driver instance.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param filePath local file path
     * @return the active engine and, when a Playwright recording is active, the recorded step's code block
     */
    @Tool(name = "element_upload_file", description = "drops file to an element to upload; dispatches to "
            + "the active engine and records the step when a Playwright recording is active")
    /**
     * Drops a file onto the located upload element.
     */
    public ElementActionResult dropFileToUpload(locatorStrategy locatorStrategy, String locatorValue, String filePath) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        if (engine == ActiveEngine.PLAYWRIGHT) {
            return fromDispatchResult(engine, playwrightService.uploadFile(locatorStrategy, locatorValue, filePath));
        }
        withLocator(locatorStrategy, locatorValue, "drop-file", locator -> {
            ElementActionsFacade.dropFileToUpload(driverContract(), locator, filePath);
            logger.info("Dropped file to upload element (path length: {})", safeLength(filePath));
        });
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /**
     * Drags one element to another, or drags a source element by an offset when no target locator is
     * given, dispatching to whichever engine is currently active. Mobile engines (MOBILE_NATIVE/
     * MOBILE_WEB) share the same WebDriver-backed session as WEB and use the same code path; only
     * Playwright uses a distinct driver instance.
     *
     * @param sourceLocatorStrategy source locator strategy
     * @param sourceLocatorValue source locator value
     * @param targetLocatorStrategy target locator strategy; omit together with targetLocatorValue to
     *                              use offsetX/offsetY instead
     * @param targetLocatorValue target locator value; omit to use offsetX/offsetY instead
     * @param offsetX horizontal offset from the source element; used only when no target locator is given
     * @param offsetY vertical offset from the source element; used only when no target locator is given
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    @Tool(name = "element_drag_and_drop", description = "drags an element onto a target locator, or by offsetX and offsetY when no target is given; records the step on Playwright")
    /**
     * Drags the source element onto the target element or by an offset.
     */
    public ElementActionResult dragAndDrop(
            locatorStrategy sourceLocatorStrategy,
            String sourceLocatorValue,
            @ToolParam(required = false) locatorStrategy targetLocatorStrategy,
            @ToolParam(required = false) String targetLocatorValue,
            @ToolParam(required = false) Integer offsetX,
            @ToolParam(required = false) Integer offsetY) {
        boolean hasTarget = targetLocatorStrategy != null && targetLocatorValue != null && !targetLocatorValue.isBlank();
        boolean hasOffset = offsetX != null && offsetY != null;
        if (!hasTarget && !hasOffset) {
            throw new IllegalArgumentException(
                    "element_drag_and_drop requires either a target locator or offsetX/offsetY.");
        }
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        if (engine == ActiveEngine.PLAYWRIGHT) {
            return fromDispatchResult(engine, hasTarget
                    ? playwrightService.dragAndDrop(sourceLocatorStrategy, sourceLocatorValue,
                            targetLocatorStrategy, targetLocatorValue)
                    : playwrightService.dragAndDropByOffset(sourceLocatorStrategy, sourceLocatorValue, offsetX, offsetY));
        }
        if (hasTarget) {
            webDragAndDrop(sourceLocatorStrategy, sourceLocatorValue, targetLocatorStrategy, targetLocatorValue);
        } else {
            webDragAndDropByOffset(sourceLocatorStrategy, sourceLocatorValue, offsetX, offsetY);
        }
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /**
     * Java-caller convenience overload for the element-to-element drag shape; not an MCP tool.
     *
     * @param sourceLocatorStrategy source locator strategy
     * @param sourceLocatorValue source locator value
     * @param targetLocatorStrategy target locator strategy
     * @param targetLocatorValue target locator value
     * @return the active engine and, when a recording is active, the recorded step's code block
     */
    public ElementActionResult dragAndDrop(
            locatorStrategy sourceLocatorStrategy,
            String sourceLocatorValue,
            locatorStrategy targetLocatorStrategy,
            String targetLocatorValue) {
        return dragAndDrop(sourceLocatorStrategy, sourceLocatorValue, targetLocatorStrategy, targetLocatorValue, null, null);
    }

    private static void webDragAndDrop(
            locatorStrategy sourceLocatorStrategy,
            String sourceLocatorValue,
            locatorStrategy targetLocatorStrategy,
            String targetLocatorValue) {
        try {
            By sourceLocator = getLocator(sourceLocatorStrategy, sourceLocatorValue);
            By targetLocator = getLocator(targetLocatorStrategy, targetLocatorValue);
            elementActions().dragAndDrop(sourceLocator, targetLocator);
            logger.info("Drag-and-drop completed (strategies: {} -> {})",
                    sourceLocatorStrategy, targetLocatorStrategy);
        } catch (Exception exception) {
            logger.error("Drag-and-drop failed (locators redacted)", exception);
            throw exception;
        }
    }

    private static void webDragAndDropByOffset(
            locatorStrategy locatorStrategy, String locatorValue, int xOffset, int yOffset) {
        withLocator(locatorStrategy, locatorValue, "drag-and-drop-by-offset", locator -> {
            elementActions().dragAndDropByOffset(locator, xOffset, yOffset);
            logger.info("Offset drag completed (x: {}, y: {})", xOffset, yOffset);
        });
    }

    /**
     * Gets text for direct Java callers. Not exposed as an MCP tool because text may be sensitive.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return element text
     */
    public String getText(locatorStrategy locatorStrategy, String locatorValue) {
        try {
            String text = ElementActionsFacade.text(driverContract(), getLocator(locatorStrategy, locatorValue));
            logger.info("Retrieved element text (length: {})", safeLength(text));
            return text;
        } catch (Exception exception) {
            logger.error("Failed to retrieve element text (locator redacted)", exception);
            throw exception;
        }
    }

    /**
     * Gets a DOM attribute for direct Java callers. Not exposed as an MCP tool.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param domAttributeName attribute name
     * @return attribute value
     */
    public String getDomAttribute(locatorStrategy locatorStrategy, String locatorValue, String domAttributeName) {
        try {
            String value = ElementActionsFacade.domAttribute(
                    driverContract(), getLocator(locatorStrategy, locatorValue), domAttributeName);
            logger.info("Retrieved DOM attribute (name length: {}, value length: {})",
                    safeLength(domAttributeName), safeLength(value));
            return value;
        } catch (Exception exception) {
            logger.error("Failed to retrieve DOM attribute (values redacted)", exception);
            throw exception;
        }
    }

    /**
     * Gets a DOM property for direct Java callers. Not exposed as an MCP tool.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param domPropertyName property name
     * @return property value
     */
    public String getDomProperty(locatorStrategy locatorStrategy, String locatorValue, String domPropertyName) {
        try {
            String value = ElementActionsFacade.domProperty(
                    driverContract(), getLocator(locatorStrategy, locatorValue), domPropertyName);
            logger.info("Retrieved DOM property (name length: {}, value length: {})",
                    safeLength(domPropertyName), safeLength(value));
            return value;
        } catch (Exception exception) {
            logger.error("Failed to retrieve DOM property (values redacted)", exception);
            throw exception;
        }
    }

    /**
     * Gets a CSS value for direct Java callers. Not exposed as an MCP tool.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @param cssPropertyName CSS property name
     * @return CSS value
     */
    public String getCssValue(locatorStrategy locatorStrategy, String locatorValue, String cssPropertyName) {
        try {
            String value = ElementActionsFacade.cssValue(
                    driverContract(), getLocator(locatorStrategy, locatorValue), cssPropertyName);
            logger.info("Retrieved CSS value (name length: {}, value length: {})",
                    safeLength(cssPropertyName), safeLength(value));
            return value;
        } catch (Exception exception) {
            logger.error("Failed to retrieve CSS value (values redacted)", exception);
            throw exception;
        }
    }

    /**
     * Counts the live elements a locator matches on the active engine, so editors can validate a
     * locator in place without acting on the page (issue #6421).
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and the match count
     */
    @Tool(name = "element_count", description = "counts the elements a locator matches on the live page; dispatches to the active engine")
    public ElementCountResult count(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        int count = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.count(locatorStrategy, locatorValue)
                : elementActions().getElementsCount(getLocator(locatorStrategy, locatorValue));
        logger.info("Element match count retrieved: {}", count);
        return new ElementCountResult(engine.name(), count);
    }

    /**
     * Outlines the live elements a locator matches for two seconds and returns the match count, so
     * editors can show which element a locator points at (issue #6640). Native mobile sessions have
     * no DOM to outline and only return the count.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine, the match count, and whether the matches were outlined
     */
    @Tool(name = "element_highlight", description = "briefly outlines the elements a locator matches on the "
            + "live page and returns the match count; dispatches to the active engine")
    /**
     * Highlights the located elements.
     */
    public ElementHighlightResult highlight(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        if (engine == ActiveEngine.PLAYWRIGHT) {
            int count = playwrightService.highlight(locatorStrategy, locatorValue);
            return new ElementHighlightResult(engine.name(), count, count > 0);
        }
        WebDriver driver = getDriver().getDriver();
        List<WebElement> elements = driver.findElements(getLocator(locatorStrategy, locatorValue));
        boolean highlighted = false;
        if (!elements.isEmpty() && engine != ActiveEngine.MOBILE_NATIVE && driver instanceof JavascriptExecutor executor) {
            executor.executeScript(HIGHLIGHT_SCRIPT, elements);
            highlighted = true;
        }
        logger.info("Element highlight: {} matches, highlighted {}", elements.size(), highlighted);
        return new ElementHighlightResult(engine.name(), elements.size(), highlighted);
    }

    /**
     * Checks whether an element is displayed, dispatching to whichever engine is currently active.
     * Mobile engines (MOBILE_NATIVE/MOBILE_WEB) share the same WebDriver-backed session as WEB and use
     * the same code path; only Playwright uses a distinct driver instance.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and true when displayed
     */
    @Tool(name = "element_is_displayed", description = "checks if an element is displayed; dispatches to the "
            + "active engine")
    /**
     * Returns whether the located element is displayed.
     */
    public ElementQueryResult isDisplayed(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        try {
            boolean displayed = engine == ActiveEngine.PLAYWRIGHT
                    ? playwrightService.isDisplayed(locatorStrategy, locatorValue)
                    : ElementActionsFacade.isDisplayed(driverContract(), getLocator(locatorStrategy, locatorValue));
            logger.info("Element displayed state retrieved: {}", displayed);
            return new ElementQueryResult(engine.name(), displayed);
        } catch (Exception exception) {
            logger.error("Failed to check displayed state (locator redacted)", exception);
            throw exception;
        }
    }

    /**
     * Checks whether an element is enabled, dispatching to whichever engine is currently active.
     * Mobile engines (MOBILE_NATIVE/MOBILE_WEB) share the same WebDriver-backed session as WEB and use
     * the same code path; only Playwright uses a distinct driver instance.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and true when enabled
     */
    @Tool(name = "element_is_enabled", description = "checks if an element is enabled; dispatches to the active "
            + "engine")
    /**
     * Returns whether the located element is enabled.
     */
    public ElementQueryResult isEnabled(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        try {
            boolean enabled = engine == ActiveEngine.PLAYWRIGHT
                    ? playwrightService.isEnabled(locatorStrategy, locatorValue)
                    : ElementActionsFacade.isEnabled(driverContract(), getLocator(locatorStrategy, locatorValue));
            logger.info("Element enabled state retrieved: {}", enabled);
            return new ElementQueryResult(engine.name(), enabled);
        } catch (Exception exception) {
            logger.error("Failed to check enabled state (locator redacted)", exception);
            throw exception;
        }
    }

    /**
     * Checks whether an element (for example a checkbox or radio button) is selected, dispatching to
     * whichever engine is currently active. Mobile engines (MOBILE_NATIVE/MOBILE_WEB) share the same
     * WebDriver-backed session as WEB and use the same code path; Playwright uses a small dedicated
     * implementation via the raw {@code Locator.isChecked()} (design doc amendment A8), since no
     * SHAFT Playwright {@code ElementActions} equivalent existed before this commit.
     *
     * @param locatorStrategy locator strategy
     * @param locatorValue locator value
     * @return the active engine and true when selected
     */
    @Tool(name = "element_is_selected", description = "checks if an element is selected; dispatches to the "
            + "active engine")
    /**
     * Returns whether the located element is selected.
     */
    public ElementQueryResult isSelected(locatorStrategy locatorStrategy, String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        try {
            McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
            boolean selected = engine == ActiveEngine.PLAYWRIGHT
                    ? playwrightService.isSelected(resolved.strategy(), resolved.value())
                    : ElementActionsFacade.isSelected(driverContract(), resolved.by());
            logger.info("Element selected state retrieved: {}", selected);
            return new ElementQueryResult(engine.name(), selected);
        } catch (Exception exception) {
            logger.error("Failed to check selected state (locator redacted)", exception);
            throw exception;
        }
    }

    /** Selects a dropdown option by visible text or value on the active engine. */
    @Tool(name = "element_select", description = "selects a dropdown option by visible text or value on the active engine")
    @SuppressWarnings("VariableNameSameAsType")
    public ElementActionResult select(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            String valueOrVisibleText) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        if (engine == ActiveEngine.PLAYWRIGHT) {
            playwrightService.select(resolved.strategy(), resolved.value(), valueOrVisibleText);
        } else {
            elementActions().select(resolved.by(), valueOrVisibleText);
        }
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /** Reads visible text from an element and returns it with secret masking on logs. */
    @Tool(name = "element_get_text", description = "reads visible text from an element and returns it with secret masking on logs")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> readElementText(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        String text = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.readText(resolved.strategy(), resolved.value())
                : ElementActionsFacade.text(driverContract(), resolved.by());
        return java.util.Map.of("activeEngine", engine.name(), "text", text == null ? "" : text);
    }

    /** Reads a DOM or native attribute value from the located element. */
    @Tool(name = "element_get_attribute", description = "reads a DOM or native attribute value from the located element")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> readElementAttribute(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            String attributeName) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        String value = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.readAttribute(resolved.strategy(), resolved.value(), attributeName)
                : ElementActionsFacade.domAttribute(driverContract(), resolved.by(), attributeName);
        return java.util.Map.of("activeEngine", engine.name(), "attribute", attributeName, "value", value == null ? "" : value);
    }

    /** Reads a computed CSS style property from the located element. */
    @Tool(name = "element_get_css_value", description = "reads a computed CSS style property from the located element")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> readElementCssValue(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            String cssPropertyName) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        String value = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.readCssValue(resolved.strategy(), resolved.value(), cssPropertyName)
                : ElementActionsFacade.cssValue(driverContract(), resolved.by(), cssPropertyName);
        return java.util.Map.of("activeEngine", engine.name(), "property", cssPropertyName, "value", value == null ? "" : value);
    }

    /** Reads a live DOM JavaScript property value from the located element. */
    @Tool(name = "element_get_dom_property", description = "reads a live DOM JavaScript property value from the located element")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> readElementDomProperty(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            String domPropertyName) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        String value = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.readDomProperty(resolved.strategy(), resolved.value(), domPropertyName)
                : ElementActionsFacade.domProperty(driverContract(), resolved.by(), domPropertyName);
        return java.util.Map.of("activeEngine", engine.name(), "property", domPropertyName, "value", value == null ? "" : value);
    }

    /** Scrolls the located element into the visible viewport. */
    @Tool(name = "element_scroll_into_view", description = "scrolls the located element into the visible viewport")
    @SuppressWarnings("VariableNameSameAsType")
    public ElementActionResult scrollIntoView(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        if (engine == ActiveEngine.PLAYWRIGHT) {
            playwrightService.scrollIntoView(resolved.strategy(), resolved.value());
        } else {
            elementActions().scrollToElement(resolved.by());
        }
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /** Performs a context right-click on the located element. */
    @Tool(name = "element_right_click", description = "performs a context right-click on the located element")
    @SuppressWarnings("VariableNameSameAsType")
    public ElementActionResult rightClick(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        if (engine == ActiveEngine.PLAYWRIGHT) {
            playwrightService.rightClick(resolved.strategy(), resolved.value());
        } else {
            WebDriver raw = getDriver().getDriver();
            WebElement target = raw.findElement(resolved.by());
            new org.openqa.selenium.interactions.Actions(raw).contextClick(target).perform();
        }
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /** Sends keyboard keys to the target element or currently focused control. */
    @Tool(name = "element_press_keys", description = "sends keyboard keys (for example ENTER, TAB, ESCAPE, or shortcuts) to an element or active focus")
    @SuppressWarnings("VariableNameSameAsType")
    public ElementActionResult pressKeys(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            @ToolParam(required = false) String locatorValue,
            String keys) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        if (engine == ActiveEngine.PLAYWRIGHT) {
            if (locatorStrategy != null || (locatorValue != null && !locatorValue.isBlank())) {
                McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
                playwrightService.pressKeys(resolved.strategy(), resolved.value(), keys);
            } else {
                playwrightService.pressKeys(null, null, keys);
            }
            return new ElementActionResult(engine.name(), false, null, List.of());
        }
        CharSequence seleniumKeys = resolveSeleniumKey(keys);
        if (locatorStrategy != null || (locatorValue != null && !locatorValue.isBlank())) {
            McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
            getDriver().getDriver().findElement(resolved.by()).sendKeys(seleniumKeys);
        } else {
            new org.openqa.selenium.interactions.Actions(getDriver().getDriver()).sendKeys(seleniumKeys).perform();
        }
        return new ElementActionResult(engine.name(), false, null, List.of());
    }

    /** Switches frame context between an iframe element, parent frame, and default top-level content. */
    @Tool(name = "element_switch_frame", description = "switches frame context: action is iframe (default), parent, or default")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> switchFrame(
            @ToolParam(required = false, description = "iframe, parent, or default (top-level)") String action,
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            @ToolParam(required = false) String locatorValue) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        String mode = action == null || action.isBlank() ? "default" : action.trim().toLowerCase(java.util.Locale.ROOT);
        if (engine == ActiveEngine.PLAYWRIGHT) {
            McpElementRefResolver.ResolvedLocator resolved = "iframe".equals(mode)
                    ? McpElementRefResolver.resolve(locatorStrategy, locatorValue)
                    : null;
            playwrightService.switchFrame(mode,
                    resolved == null ? null : resolved.strategy(),
                    resolved == null ? null : resolved.value());
            return java.util.Map.of("activeEngine", engine.name(), "action", mode);
        }
        switch (mode) {
            case "iframe", "enter", "child" -> {
                McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
                elementActions().switchToIframe(resolved.by());
            }
            case "parent" -> elementActions().switchToParentFrame();
            default -> elementActions().switchToDefaultContent();
        }
        return java.util.Map.of(
                "activeEngine", engine.name(),
                "action", mode,
                "currentFrame", safeCurrentFrame());
    }

    /** Reads an HTML table into a bounded list of header-keyed row maps. */
    @Tool(name = "element_get_table_rows", description = "reads an HTML table into a bounded list of header-keyed row maps")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> getTableRows(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            @ToolParam(required = false, description = "maximum rows to return (default 50)") Integer limit) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        List<java.util.Map<String, String>> rows = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.tableRows(resolved.strategy(), resolved.value())
                : elementActions().getTableRowsData(resolved.by());
        int cap = Math.max(1, Math.min(limit == null ? 50 : limit, 200));
        List<java.util.Map<String, String>> bounded = rows.size() > cap ? rows.subList(0, cap) : rows;
        return java.util.Map.of("activeEngine", engine.name(), "totalRows", rows.size(), "rows", bounded);
    }

    /** Captures a PNG screenshot of the located element and optionally saves it inside the workspace. */
    @Tool(name = "element_capture_screenshot", description = "captures a PNG screenshot of the located element and optionally saves it inside the workspace")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> captureElementScreenshot(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            @ToolParam(required = false, description = "optional workspace-relative PNG output path") String outputPath) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        byte[] png = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.elementScreenshot(resolved.strategy(), resolved.value())
                : getDriver().getDriver().findElement(resolved.by()).getScreenshotAs(org.openqa.selenium.OutputType.BYTES);
        String savedPath = "";
        if (outputPath != null && !outputPath.isBlank()) {
            java.nio.file.Path dest = McpWorkspacePolicy.current().output(outputPath, "element screenshot path");
            try {
                if (dest.getParent() != null) {
                    java.nio.file.Files.createDirectories(dest.getParent());
                }
                java.nio.file.Files.write(dest, png);
                savedPath = dest.toString();
            } catch (java.io.IOException e) {
                throw new IllegalArgumentException("Failed to write element screenshot to workspace path.", e);
            }
        }
        return java.util.Map.of(
                "activeEngine", engine.name(),
                "bytes", png.length,
                "savedPath", savedPath,
                "base64Png", java.util.Base64.getEncoder().encodeToString(png));
    }

    /** Compares a live element PNG against a workspace reference image using byte and pixel similarity metrics. */
    @Tool(name = "element_visual_assert", description = "compares a live element PNG against a workspace reference image using byte and pixel similarity metrics")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> visualAssertElement(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            String referenceImagePath,
            @ToolParam(required = false, description = "minimum pixel similarity ratio 0.0..1.0 (default 0.98)") Double minSimilarity) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        byte[] actualPng = engine == ActiveEngine.PLAYWRIGHT
                ? playwrightService.elementScreenshot(resolved.strategy(), resolved.value())
                : getDriver().getDriver().findElement(resolved.by()).getScreenshotAs(org.openqa.selenium.OutputType.BYTES);
        java.nio.file.Path refPath = McpWorkspacePolicy.current().existing(referenceImagePath, "reference screenshot path");
        try {
            byte[] expectedPng = java.nio.file.Files.readAllBytes(refPath);
            double threshold = minSimilarity == null ? 0.98 : Math.max(0.0, Math.min(1.0, minSimilarity));
            double similarity = computeImageSimilarity(expectedPng, actualPng);
            return java.util.Map.of(
                    "activeEngine", engine.name(),
                    "passed", similarity >= threshold,
                    "similarity", similarity,
                    "threshold", threshold,
                    "referencePath", refPath.toString());
        } catch (java.io.IOException e) {
            throw new IllegalArgumentException("Could not read reference image from workspace.", e);
        }
    }

    /** Waits until an element reaches visible, hidden, enabled, or present state within timeoutSeconds. */
    @Tool(name = "element_wait_until", description = "waits until an element reaches visible, hidden, enabled, or present state within timeoutSeconds")
    @SuppressWarnings("VariableNameSameAsType")
    public java.util.Map<String, Object> waitUntil(
            @ToolParam(required = false) locatorStrategy locatorStrategy,
            String locatorValue,
            @ToolParam(required = false, description = "visible (default), hidden, enabled, or present") String condition,
            @ToolParam(required = false, description = "timeout in seconds (default 15)") Integer timeoutSeconds) {
        ActiveEngine engine = McpEngineSessionState.activeEngine();
        McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
        int timeout = Math.max(1, Math.min(timeoutSeconds == null ? 15 : timeoutSeconds, 120));
        String mode = condition == null || condition.isBlank() ? "visible" : condition.trim().toLowerCase(java.util.Locale.ROOT);
        if (engine == ActiveEngine.PLAYWRIGHT) {
            boolean met = playwrightService.waitUntil(resolved.strategy(), resolved.value(), mode, timeout);
            return java.util.Map.of("activeEngine", engine.name(), "condition", mode, "satisfied", met);
        }
        org.openqa.selenium.support.ui.WebDriverWait wait =
                new org.openqa.selenium.support.ui.WebDriverWait(getDriver().getDriver(), java.time.Duration.ofSeconds(timeout));
        switch (mode) {
            case "hidden", "invisible" -> wait.until(org.openqa.selenium.support.ui.ExpectedConditions.invisibilityOfElementLocated(resolved.by()));
            case "enabled", "clickable" -> wait.until(org.openqa.selenium.support.ui.ExpectedConditions.elementToBeClickable(resolved.by()));
            case "present", "attached" -> wait.until(org.openqa.selenium.support.ui.ExpectedConditions.presenceOfElementLocated(resolved.by()));
            default -> wait.until(org.openqa.selenium.support.ui.ExpectedConditions.visibilityOfElementLocated(resolved.by()));
        }
        return java.util.Map.of("activeEngine", engine.name(), "condition", mode, "satisfied", true);
    }

    /** Inspects the live DOM, Shadow/iframe, Native XML, or Desktop tree into compact @eN element refs. */
    @Tool(name = "element_inspect", description = "inspects live DOM, Shadow/iframe, Native XML, or Desktop tree into @e1..@eN refs, 3-tier SHAFT locators, and optional Set-of-Mark overlays")
    public java.util.Map<String, Object> inspectElements(
            @ToolParam(required = false, description = "capture numbered Set-of-Mark overlay PNG inside target/shaft-inspect/") Boolean setOfMarkOverlay,
            @ToolParam(required = false, description = "return unchanged delta flag when DOM hash matches previous snapshot") Boolean deltaOnly,
            @ToolParam(required = false, description = "optional named MCP session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            ActiveEngine engine = session.activeEngine();
            McpElementInspector.InspectionBundle bundle;
            if (engine == ActiveEngine.MOBILE_NATIVE) {
                String xml = getDriver().browser().getPageSource();
                String plat = PropertyCatalog.mobilePlatformName();
                bundle = McpElementInspector.inspectNativeXml(xml, plat);
            } else if (engine == ActiveEngine.PLAYWRIGHT) {
                String html = playwrightService.pageSourceForInspection();
                bundle = McpElementInspector.inspectHtmlDom(html, "main");
            } else if (engine == ActiveEngine.DESKTOP) {
                return java.util.Map.of(
                        "sessionId", session.sessionId,
                        "surface", "DESKTOP",
                        "cachedRefs", session.elementRefCount(),
                        "snapshot", session.lastAriaSnapshotText());
            } else {
                String html = getDriver().browser().getPageSource();
                bundle = McpElementInspector.inspectHtmlDom(html, safeCurrentFrame());
            }

            boolean unchanged = Boolean.TRUE.equals(deltaOnly)
                    && bundle.snapshotHash().equals(session.lastAriaSnapshotHash());
            session.replaceElementRefs(bundle.refEntries(), bundle.snapshotHash(), bundle.compactSummary());
            if (unchanged) {
                return java.util.Map.of(
                        "sessionId", session.sessionId,
                        "surface", bundle.surface(),
                        "unchanged", true,
                        "snapshotHash", bundle.snapshotHash(),
                        "refCount", bundle.nodes().size());
            }

            String overlayPath = "";
            if (Boolean.TRUE.equals(setOfMarkOverlay) && engine != ActiveEngine.MOBILE_NATIVE) {
                try {
                    byte[] rawPng = engine == ActiveEngine.PLAYWRIGHT
                            ? playwrightService.captureFullPagePng()
                            : ((org.openqa.selenium.TakesScreenshot) getDriver().getDriver())
                            .getScreenshotAs(org.openqa.selenium.OutputType.BYTES);
                    List<McpElementInspector.MarkBox> boxes = new java.util.ArrayList<>();
                    int step = 0;
                    for (McpElementInspector.InspectedNode node : bundle.nodes()) {
                        if (step >= 25) {
                            break;
                        }
                        boxes.add(new McpElementInspector.MarkBox(node.ref(), 24, 24 + step * 28, 180, 22));
                        step++;
                    }
                    byte[] annotated = McpElementInspector.renderSetOfMarkOverlay(rawPng, boxes);
                    java.nio.file.Path dest = McpWorkspacePolicy.current()
                            .output("target/shaft-inspect/som-" + bundle.snapshotHash().substring(0, 8) + ".png",
                                    "Set-of-Mark screenshot");
                    if (dest.getParent() != null) {
                        java.nio.file.Files.createDirectories(dest.getParent());
                    }
                    java.nio.file.Files.write(dest, annotated);
                    overlayPath = dest.toString();
                } catch (Exception ignored) {
                    // Best-effort overlay capture when live display supports screenshots.
                }
            }
            return java.util.Map.of(
                    "sessionId", session.sessionId,
                    "surface", bundle.surface(),
                    "unchanged", false,
                    "snapshotHash", bundle.snapshotHash(),
                    "refCount", bundle.nodes().size(),
                    "overlayPath", overlayPath,
                    "snapshot", bundle.compactSummary());
        });
    }

    private String safeCurrentFrame() {
        try {
            String frame = elementActions().getCurrentFrame();
            return frame == null ? "" : frame;
        } catch (RuntimeException ignored) {
            return "";
        }
    }

    private static CharSequence resolveSeleniumKey(String keys) {
        if (keys == null || keys.isBlank()) {
            return "";
        }
        String trimmed = keys.trim().toUpperCase(java.util.Locale.ROOT);
        try {
            return org.openqa.selenium.Keys.valueOf(trimmed);
        } catch (IllegalArgumentException ignored) {
            return keys;
        }
    }

    private static double computeImageSimilarity(byte[] expectedPng, byte[] actualPng) {
        if (java.util.Arrays.equals(expectedPng, actualPng)) {
            return 1.0;
        }
        try {
            java.awt.image.BufferedImage expected = javax.imageio.ImageIO.read(new java.io.ByteArrayInputStream(expectedPng));
            java.awt.image.BufferedImage actual = javax.imageio.ImageIO.read(new java.io.ByteArrayInputStream(actualPng));
            if (expected == null || actual == null) {
                return 0.0;
            }
            if (expected.getWidth() != actual.getWidth() || expected.getHeight() != actual.getHeight()) {
                return 0.0;
            }
            long total = (long) expected.getWidth() * expected.getHeight();
            if (total == 0) {
                return 1.0;
            }
            long matching = 0;
            for (int y = 0; y < expected.getHeight(); y++) {
                for (int x = 0; x < expected.getWidth(); x++) {
                    if (expected.getRGB(x, y) == actual.getRGB(x, y)) {
                        matching++;
                    }
                }
            }
            return (double) matching / (double) total;
        } catch (java.io.IOException e) {
            return 0.0;
        }
    }

    @SuppressWarnings("VariableNameSameAsType")
    private static void withLocator(
            locatorStrategy locatorStrategy,
            String locatorValue,
            String operation,
            LocatorOperation locatorOperation) {
        try {
            McpElementRefResolver.ResolvedLocator resolved = McpElementRefResolver.resolve(locatorStrategy, locatorValue);
            locatorOperation.execute(resolved.by());
            logger.info("Element operation completed (operation: {}, strategy: {}, locator length: {})",
                    operation, resolved.strategy(), safeLength(resolved.value()));
        } catch (Exception exception) {
            logger.error("Element operation failed (operation: {}, locator redacted)", operation, exception);
            throw exception;
        }
    }

    private static int safeLength(String value) {
        return value == null ? 0 : value.length();
    }

    private static int totalLength(CharSequence... values) {
        if (values == null) {
            return 0;
        }
        int total = 0;
        for (CharSequence value : values) {
            total += value == null ? 0 : value.length();
        }
        return total;
    }

    @FunctionalInterface
    private interface LocatorOperation {
        void execute(By locator);
    }
}
