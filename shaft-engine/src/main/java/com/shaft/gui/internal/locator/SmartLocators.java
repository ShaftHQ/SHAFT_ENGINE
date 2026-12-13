package com.shaft.gui.internal.locator;

import com.shaft.tools.internal.support.JavaHelper;
import lombok.NonNull;
import org.openqa.selenium.By;
import org.openqa.selenium.support.locators.RelativeLocator;
import org.openqa.selenium.support.pagefactory.ByAll;

import java.util.Arrays;
import java.util.List;
import java.util.Map;

public class SmartLocators {
    static {
        JavaHelper.registerLocatorFormatter(SmartLocators::format);
    }

    public static By inputField(@NonNull String elementName) {
        return new SmartLocator(elementName,
                // input
                xpathBuilder(PathStrategy.INPUT_CONTAINS_PLACEHOLDER, elementName),
                xpathBuilder(PathStrategy.INPUT_CONTAINS_ARIA_LABEL, elementName),
                xpathBuilder(PathStrategy.INPUT_CONTAINS_ID, elementName),
                xpathBuilder(PathStrategy.INPUT_CHILD_OF_CONTAINS_TEXT, elementName),
                // text area
                xpathBuilder(PathStrategy.TEXTAREA_CONTAINS_PLACEHOLDER, elementName),
                xpathBuilder(PathStrategy.TEXTAREA_CONTAINS_ARIA_LABEL, elementName),
                xpathBuilder(PathStrategy.TEXTAREA_CONTAINS_ID, elementName),
                xpathBuilder(PathStrategy.TEXTAREA_CHILD_OF_CONTAINS_TEXT, elementName),
                // relative input, straight right of
                xpathBuilder(PathStrategy.INPUT_RELATIVE_STRAIGHT_RIGHT_OF_CONTAINS_TEXT, elementName),
                // axis input
                xpathBuilder(PathStrategy.INPUT_FOLLOWING_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.INPUT_PRECEDING_CONTAINS_TEXT, elementName)
        );
    }

    public static By clickableField(@NonNull String elementName) {
        return new SmartLocator(elementName,
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_ID, elementName),
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_TITLE, elementName),
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_VALUE, elementName),
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_NAME, elementName),
                xpathBuilder(PathStrategy.BUTTON_CONTAINS_ARIA_LABEL, elementName),

                xpathBuilder(PathStrategy.LINK_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.LINK_CONTAINS_ID, elementName),
                xpathBuilder(PathStrategy.LINK_CONTAINS_TITLE, elementName),
                xpathBuilder(PathStrategy.LINK_CONTAINS_VALUE, elementName),
                xpathBuilder(PathStrategy.LINK_CONTAINS_NAME, elementName),
                xpathBuilder(PathStrategy.LINK_CONTAINS_ARIA_LABEL, elementName),

                xpathBuilder(PathStrategy.INPUT_TYPE_SUBMIT_CONTAINS_VALUE, elementName),
                xpathBuilder(PathStrategy.INPUT_TYPE_BUTTON_CONTAINS_VALUE, elementName),
                xpathBuilder(PathStrategy.INPUT_IMAGE_CONTAINS_ALT, elementName),

                xpathBuilder(PathStrategy.ROLE_BUTTON_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.ROLE_LINK_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.ROLE_TAB_CONTAINS_TEXT, elementName),
                xpathBuilder(PathStrategy.ROLE_MENUITEM_CONTAINS_TEXT, elementName),

                xpathBuilder(PathStrategy.ANY_EXACT_TEXT_CLICKABLE, elementName),
                xpathBuilder(PathStrategy.INPUT_CONTAINS_ID, elementName),

                xpathBuilder(PathStrategy.ANY_CONTAINS_TEXT_FOLLOWING_BUTTON, elementName),
                xpathBuilder(PathStrategy.ANY_CONTAINS_TEXT_FOLLOWING_LINK, elementName)
        );
    }

    public static String format(By locator) {
        return locator instanceof SmartLocator smartLocator ? "Smart Locator: \"" + smartLocator.elementName + "\"" : null;
    }

    private record XpathTemplate(String prefix, String suffix) {
    }

    private static final Map<PathStrategy, XpathTemplate> XPATH_TEMPLATES = Map.ofEntries(
            Map.entry(PathStrategy.INPUT_CONTAINS_PLACEHOLDER, new XpathTemplate("//input[contains(@placeholder,", ")]")),
            Map.entry(PathStrategy.INPUT_CONTAINS_ID, new XpathTemplate("//input[contains(@id,", ")]")),
            Map.entry(PathStrategy.INPUT_CONTAINS_ARIA_LABEL, new XpathTemplate("//input[contains(@aria-label,", ")]")),
            Map.entry(PathStrategy.INPUT_CHILD_OF_CONTAINS_TEXT, new XpathTemplate("(//*[contains(text(),", ")]/input)[1]")),
            Map.entry(PathStrategy.TEXTAREA_CONTAINS_PLACEHOLDER, new XpathTemplate("//textarea[contains(@placeholder,", ")]")),
            Map.entry(PathStrategy.TEXTAREA_CONTAINS_ID, new XpathTemplate("//textarea[contains(@id,", ")]")),
            Map.entry(PathStrategy.TEXTAREA_CONTAINS_ARIA_LABEL, new XpathTemplate("//textarea[contains(@aria-label,", ")]")),
            Map.entry(PathStrategy.TEXTAREA_CHILD_OF_CONTAINS_TEXT, new XpathTemplate("(//*[contains(text(),", ")]/textarea)[1]")),
            Map.entry(PathStrategy.INPUT_FOLLOWING_CONTAINS_TEXT, new XpathTemplate("(//*[contains(text(),", ")]/following::input)[1]")),
            Map.entry(PathStrategy.INPUT_PRECEDING_CONTAINS_TEXT, new XpathTemplate("(//*[contains(text(),", ")]/preceding::input)[1]")),
            Map.entry(PathStrategy.INPUT_TYPE_SUBMIT_CONTAINS_VALUE, new XpathTemplate("//input[@type='submit' and contains(@value,", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_TEXT, new XpathTemplate("//button[contains(text(),", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_ID, new XpathTemplate("//button[contains(@id,", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_NAME, new XpathTemplate("//button[contains(@name,", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_ARIA_LABEL, new XpathTemplate("//button[contains(@aria-label,", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_TITLE, new XpathTemplate("//button[contains(@title,", ")]")),
            Map.entry(PathStrategy.BUTTON_CONTAINS_VALUE, new XpathTemplate("//button[contains(@value,", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_ID, new XpathTemplate("//a[contains(@id,", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_TEXT, new XpathTemplate("//a[contains(text(),", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_TITLE, new XpathTemplate("//a[contains(@title,", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_VALUE, new XpathTemplate("//a[contains(@value,", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_NAME, new XpathTemplate("//a[contains(@name,", ")]")),
            Map.entry(PathStrategy.LINK_CONTAINS_ARIA_LABEL, new XpathTemplate("//a[contains(@aria-label,", ")]")),
            Map.entry(PathStrategy.ANY_EXACT_TEXT_CLICKABLE, new XpathTemplate("//*[text()=", " and (@role='button' or @type='submit')]")),
            Map.entry(PathStrategy.INPUT_IMAGE_CONTAINS_ALT, new XpathTemplate("//input[@type='image' and contains(@alt,", ")]")),
            Map.entry(PathStrategy.INPUT_TYPE_BUTTON_CONTAINS_VALUE, new XpathTemplate("//input[@type='button' and contains(@value,", ")]")),
            Map.entry(PathStrategy.ROLE_BUTTON_CONTAINS_TEXT, new XpathTemplate("//*[contains(@role,'button') and contains(text(),", ")]")),
            Map.entry(PathStrategy.ROLE_LINK_CONTAINS_TEXT, new XpathTemplate("//*[contains(@role,'link') and contains(text(),", ")]")),
            Map.entry(PathStrategy.ROLE_TAB_CONTAINS_TEXT, new XpathTemplate("//*[contains(@role,'tab') and contains(text(),", ")]")),
            Map.entry(PathStrategy.ROLE_MENUITEM_CONTAINS_TEXT, new XpathTemplate("//*[contains(@role,'menuitem') and contains(text(),", ")]")),
            Map.entry(PathStrategy.ANY_CONTAINS_TEXT_FOLLOWING_BUTTON, new XpathTemplate("(//*[contains(text(),", ")]/following::button)[1]")),
            Map.entry(PathStrategy.ANY_CONTAINS_TEXT_FOLLOWING_LINK, new XpathTemplate("(//*[contains(text(),", ")]/following::a)[1]"))
    );

    private static By xpathBuilder(@NonNull PathStrategy strategy, @NonNull String elementName) {
        var potentialFieldNames = new String[]{
                elementName,
                elementName.toLowerCase(),
                elementName.toUpperCase(),
                elementName.toLowerCase().replace(elementName.charAt(0), Character.toUpperCase(elementName.charAt(0)))
        };
        if (strategy == PathStrategy.INPUT_RELATIVE_STRAIGHT_RIGHT_OF_CONTAINS_TEXT) {
            String xpath = joinXpathClauses(potentialFieldNames, "//*[contains(text(),", ")]");
            return RelativeLocator.with(By.tagName("input")).straightRightOf(By.xpath(xpath));
        }
        XpathTemplate template = XPATH_TEMPLATES.get(strategy);
        if (template == null) {
            throw new IllegalArgumentException("Unsupported smart locator strategy: " + strategy);
        }
        return By.xpath(joinXpathClauses(potentialFieldNames, template.prefix(), template.suffix()));
    }

    private static String joinXpathClauses(String[] names, String prefix, String suffix) {
        StringBuilder xpath = new StringBuilder();
        for (String name : names) {
            xpath.append(prefix).append(xpathLiteral(name)).append(suffix).append('|');
        }
        xpath.deleteCharAt(xpath.length() - 1);
        return xpath.toString();
    }

    private static String xpathLiteral(String value) {
        if (!value.contains("'")) {
            return "'" + value + "'";
        }
        if (!value.contains("\"")) {
            return "\"" + value + "\"";
        }
        String[] parts = value.split("'", -1);
        StringBuilder literal = new StringBuilder("concat(");
        for (int index = 0; index < parts.length; index++) {
            if (index > 0) {
                literal.append(", \"'\", ");
            }
            literal.append("'").append(parts[index]).append("'");
        }
        return literal.append(")").toString();
    }

    private enum PathStrategy {
        //inputField_exclusive
        INPUT_CONTAINS_PLACEHOLDER, INPUT_CHILD_OF_CONTAINS_TEXT,
        TEXTAREA_CONTAINS_PLACEHOLDER, TEXTAREA_CONTAINS_ID, TEXTAREA_CHILD_OF_CONTAINS_TEXT,
        INPUT_RELATIVE_STRAIGHT_RIGHT_OF_CONTAINS_TEXT,
        INPUT_FOLLOWING_CONTAINS_TEXT,
        //inputField_exclusive; generated by Claude 3.5 Sonnet
        INPUT_CONTAINS_ARIA_LABEL, INPUT_PRECEDING_CONTAINS_TEXT, TEXTAREA_CONTAINS_ARIA_LABEL,
        //shared
        INPUT_CONTAINS_ID,
        //clickableField_exclusive
        BUTTON_CONTAINS_TEXT, BUTTON_CONTAINS_ID,
        //clickableFeild_exclusive; generated by Claude 3.5 Sonnet
        LINK_CONTAINS_TEXT, INPUT_TYPE_SUBMIT_CONTAINS_VALUE, ANY_EXACT_TEXT_CLICKABLE,
        BUTTON_CONTAINS_TITLE, BUTTON_CONTAINS_VALUE, BUTTON_CONTAINS_NAME, BUTTON_CONTAINS_ARIA_LABEL,
        LINK_CONTAINS_TITLE, LINK_CONTAINS_VALUE, LINK_CONTAINS_NAME, LINK_CONTAINS_ARIA_LABEL, LINK_CONTAINS_ID,
        INPUT_IMAGE_CONTAINS_ALT, INPUT_TYPE_BUTTON_CONTAINS_VALUE,
        ROLE_BUTTON_CONTAINS_TEXT, ROLE_LINK_CONTAINS_TEXT, ROLE_TAB_CONTAINS_TEXT, ROLE_MENUITEM_CONTAINS_TEXT,
        // CLICKABLE FIELD, ADDED AFTER REALISTIC TESTING
        ANY_CONTAINS_TEXT_FOLLOWING_BUTTON, ANY_CONTAINS_TEXT_FOLLOWING_LINK
    }

    private static class SmartLocator extends ByAll implements CompositeLocator {
        private final String elementName;
        private final List<By> alternatives;

        private SmartLocator(String elementName, By... bys) {
            super(bys);
            this.elementName = elementName;
            this.alternatives = List.copyOf(Arrays.asList(bys));
        }

        @Override
        public List<By> alternatives() {
            return alternatives;
        }
    }
}
