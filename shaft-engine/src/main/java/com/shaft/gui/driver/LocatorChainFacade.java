package com.shaft.gui.driver;

import com.shaft.gui.internal.locator.Locator;
import com.shaft.gui.internal.locator.LocatorBuilder;
import org.openqa.selenium.By;

import java.util.List;

/**
 * Public facade for constructing SHAFT locator builder chains from validated step arrays without
 * exposing {@code com.shaft.gui.internal.locator.*}.
 */
public final class LocatorChainFacade {
    private LocatorChainFacade() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Builds a Selenium {@link By} by starting and chaining allowlisted SHAFT locator steps.
     *
     * @param steps non-empty list of method-name + arguments tuples
     * @return built Selenium locator
     */
    public static By build(List<List<String>> steps) {
        if (steps == null || steps.isEmpty()) {
            throw new IllegalArgumentException("Locator chain steps must be non-empty.");
        }
        LocatorBuilder builder = start(steps.getFirst());
        for (List<String> step : steps.subList(1, steps.size())) {
            builder = apply(builder, step);
        }
        return builder.build();
    }

    private static LocatorBuilder start(List<String> step) {
        return switch (signature(step)) {
            case "hasTagName/1" -> Locator.hasTagName(step.get(1));
            case "hasAnyTagName/0" -> Locator.hasAnyTagName();
            default -> throw unsupported(step);
        };
    }

    private static LocatorBuilder apply(LocatorBuilder builder, List<String> step) {
        return switch (signature(step)) {
            case "hasAttribute/1" -> builder.hasAttribute(step.get(1));
            case "hasAttribute/2" -> builder.hasAttribute(step.get(1), step.get(2));
            case "containsAttribute/2" -> builder.containsAttribute(step.get(1), step.get(2));
            case "hasId/1" -> builder.hasId(step.get(1));
            case "containsId/1" -> builder.containsId(step.get(1));
            case "hasClass/1" -> builder.hasClass(step.get(1));
            case "containsClass/1" -> builder.containsClass(step.get(1));
            case "hasText/1" -> builder.hasText(step.get(1));
            case "hasNormalizedText/1" -> builder.hasNormalizedText(step.get(1));
            case "containsText/1" -> builder.containsText(step.get(1));
            case "hasIndex/1" -> builder.hasIndex(parseIndex(step.get(1)));
            case "isFirst/0" -> builder.isFirst();
            case "isLast/0" -> builder.isLast();
            case "and/0" -> builder.and();
            default -> throw unsupported(step);
        };
    }

    private static String signature(List<String> step) {
        return step.getFirst() + "/" + (step.size() - 1);
    }

    private static int parseIndex(String value) {
        try {
            return Integer.parseInt(value);
        } catch (NumberFormatException bad) {
            throw new IllegalArgumentException("hasIndex requires an integer argument, got: " + value, bad);
        }
    }

    private static IllegalArgumentException unsupported(List<String> step) {
        return new IllegalArgumentException(
                "Unsupported SHAFT Locator step \"" + step.getFirst() + "\" with " + (step.size() - 1) + " argument(s)");
    }
}
