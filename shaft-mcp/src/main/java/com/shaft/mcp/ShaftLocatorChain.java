package com.shaft.mcp;

import com.shaft.gui.driver.LocatorChainFacade;
import org.openqa.selenium.By;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.util.ArrayList;
import java.util.List;

/**
 * Builds a SHAFT {@code Locator} builder chain, sent as a JSON array of steps such as
 * {@code [["hasTagName","button"],["containsText","Save"],["isFirst"]]}, with the engine itself,
 * so callers like the IntelliJ plugin get exactly the locator the test builds (issue #6445).
 * Only the allowlisted builder steps below are accepted.
 */
final class ShaftLocatorChain {
    private static final ObjectMapper MAPPER = new ObjectMapper();

    private ShaftLocatorChain() {
    }

    static By build(String chainJson) {
        return LocatorChainFacade.build(parse(chainJson));
    }

    /** Java source for the chain, for example {@code SHAFT.GUI.Locator.hasTagName("a").isFirst().build()}. */
    static String code(String chainJson) {
        build(chainJson);
        StringBuilder code = new StringBuilder("SHAFT.GUI.Locator");
        for (List<String> step : parse(chainJson)) {
            code.append('.').append(step.getFirst()).append('(');
            for (int i = 1; i < step.size(); i++) {
                code.append(i > 1 ? ", " : "");
                code.append("hasIndex".equals(step.getFirst()) ? String.valueOf(index(step.get(i))) : literal(step.get(i)));
            }
            code.append(')');
        }
        return code.append(".build()").toString();
    }

    private static String literal(String value) {
        return '"' + value.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n") + '"';
    }

    private static List<List<String>> parse(String chainJson) {
        JsonNode root;
        try {
            root = MAPPER.readTree(chainJson == null ? "" : chainJson);
        } catch (RuntimeException malformed) {
            throw new IllegalArgumentException("SHAFT_LOCATOR value must be a JSON array of builder steps", malformed);
        }
        if (root == null || !root.isArray() || root.isEmpty()) {
            throw new IllegalArgumentException("SHAFT_LOCATOR value must be a non-empty JSON array of builder steps");
        }
        List<List<String>> steps = new ArrayList<>();
        for (JsonNode step : root) {
            if (!step.isArray() || step.isEmpty()) {
                throw new IllegalArgumentException("each SHAFT_LOCATOR step must be [method, args...]");
            }
            List<String> parts = new ArrayList<>();
            step.forEach(part -> parts.add(part.asString()));
            steps.add(parts);
        }
        return steps;
    }

    private static int index(String value) {
        try {
            return Integer.parseInt(value.strip());
        } catch (NumberFormatException notANumber) {
            throw new IllegalArgumentException("hasIndex needs an integer, got: " + value, notANumber);
        }
    }
}
