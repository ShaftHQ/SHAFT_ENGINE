package com.shaft.mcp;

import com.shaft.gui.driver.SemanticLocatorFacade;
import org.jsoup.Jsoup;
import org.jsoup.nodes.Document;
import org.jsoup.nodes.Element;
import org.jsoup.select.Elements;

import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Font;
import java.awt.Graphics2D;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;
import javax.imageio.ImageIO;

/**
 * Normalizes Web DOM (including frames/shadow markers), Mobile Native XML (Android/iOS hittable
 * attributes), and Desktop Accessibility trees into compact {@code @e1..@eN} element refs paired
 * with strict 3-Tier SHAFT Java locators and optional Set-of-Mark overlay PNG rendering.
 */
final class McpElementInspector {
    private static final Pattern FRAMEWORK_RECYCLED_ID = Pattern.compile(
            "^(:r\\d+:|mat-input-\\d+|cdk-overlay-\\d+|ember\\d+|j_idt\\d+|ctl00_.*|sc-[A-Za-z]{4,})$");
    private static final int MAX_REFS = 150;

    private McpElementInspector() {
    }

    static InspectionBundle inspectHtmlDom(String html, String frameContext) {
        Document doc = Jsoup.parse(html == null ? "" : html);
        Elements candidates = doc.select("a, button, input, select, textarea, [role], [data-testid]");
        List<InspectedNode> nodes = new ArrayList<>();
        Map<String, McpSessionContext.ElementRefEntry> refEntries = new LinkedHashMap<>();
        int index = 1;
        for (Element el : candidates) {
            if (index > MAX_REFS) {
                break;
            }
            String ref = "@e" + index++;
            String tag = el.tagName();
            String id = el.id().trim();
            String role = resolveRole(el, tag);
            String name = resolveAccessibleName(doc, el);
            String shaftLocator = recommendThreeTierWebLocator(tag, id, role, name, el);
            String css = (!id.isBlank() && !FRAMEWORK_RECYCLED_ID.matcher(id).matches())
                    ? "#" + cssEscape(id)
                    : tag + (el.hasAttr("name") ? "[name=\"" + el.attr("name") + "\"]" : "");
            boolean enabled = !el.hasAttr("disabled") && !"true".equalsIgnoreCase(el.attr("aria-disabled"));
            boolean hittable = enabled && !"hidden".equalsIgnoreCase(el.attr("type")) && !"none".equalsIgnoreCase(el.attr("display"));

            nodes.add(new InspectedNode(ref, role, name, tag, frameContext == null ? "main" : frameContext,
                    shaftLocator, css, hittable, List.of()));
            refEntries.put(ref, new McpSessionContext.ElementRefEntry(
                    ref, role, name, css, "", locatorStrategy.CSSSELECTOR.name(), css));
        }
        return buildBundle("WEB_DOM", nodes, refEntries);
    }

    static InspectionBundle inspectNativeXml(String pageSourceXml, String platform) {
        Document doc = Jsoup.parse(pageSourceXml == null ? "" : pageSourceXml, "", org.jsoup.parser.Parser.xmlParser());
        List<InspectedNode> nodes = new ArrayList<>();
        Map<String, McpSessionContext.ElementRefEntry> refEntries = new LinkedHashMap<>();
        boolean isIos = "IOS".equalsIgnoreCase(platform);
        int index = 1;
        for (Element el : doc.getAllElements()) {
            if (index > MAX_REFS) {
                break;
            }
            if (appendNativeNode(el, index, isIos, nodes, refEntries)) {
                index++;
            }
        }
        return buildBundle(isIos ? "IOS_NATIVE" : "ANDROID_NATIVE", nodes, refEntries);
    }

    private static boolean appendNativeNode(
            Element el, int index, boolean isIos,
            List<InspectedNode> nodes, Map<String, McpSessionContext.ElementRefEntry> refEntries) {
        if ("#root".equals(el.tagName()) || "hierarchy".equalsIgnoreCase(el.tagName())) {
            return false;
        }
        String resourceId = el.attr("resource-id").trim();
        String contentDesc = el.attr("content-desc").trim();
        String text = el.attr("text").trim();
        String iosName = el.attr("name").trim();
        String iosLabel = el.attr("label").trim();
        boolean clickable = "true".equalsIgnoreCase(el.attr("clickable")) || el.tagName().contains("Button");
        if (resourceId.isBlank() && contentDesc.isBlank() && text.isBlank() && iosName.isBlank() && !clickable) {
            return false;
        }
        String ref = "@e" + index;
        String displayName = firstNonBlank(contentDesc, iosLabel, text, iosName);
        boolean hittable = !isIos || !"false".equalsIgnoreCase(el.attr("hittable"));
        String strategy = (!contentDesc.isBlank() || !iosName.isBlank())
                ? locatorStrategy.ACCESSIBILITY_ID.name()
                : locatorStrategy.XPATH.name();
        String val = resolveNativeValue(el.tagName(), contentDesc, iosName, text);
        String shaftLocator = buildNativeShaftLocator(contentDesc, iosName, resourceId, val);

        nodes.add(new InspectedNode(ref, el.tagName(), displayName, el.tagName(), "NATIVE_APP",
                shaftLocator, "", hittable, hittable ? List.of() : List.of("ios_hittable_false")));
        refEntries.put(ref, new McpSessionContext.ElementRefEntry(
                ref, el.tagName(), displayName, "", val, strategy, val));
        return true;
    }

    private static String firstNonBlank(String... values) {
        for (String v : values) {
            if (v != null && !v.isBlank()) {
                return v;
            }
        }
        return "";
    }

    private static String resolveNativeValue(String tagName, String contentDesc, String iosName, String text) {
        if (!contentDesc.isBlank()) {
            return contentDesc;
        }
        if (!iosName.isBlank()) {
            return iosName;
        }
        return "//" + tagName + (text.isBlank() ? "" : "[@text='" + text + "']");
    }

    private static String buildNativeShaftLocator(String contentDesc, String iosName, String resourceId, String val) {
        if (!contentDesc.isBlank() || !iosName.isBlank()) {
            return "AppiumBy.accessibilityId(\"" + javaEscape(val) + "\")";
        }
        if (!resourceId.isBlank()) {
            return "AppiumBy.id(\"" + javaEscape(resourceId) + "\")";
        }
        return "By.xpath(\"" + javaEscape(val) + "\")";
    }

    static byte[] renderSetOfMarkOverlay(byte[] pngBytes, List<MarkBox> boxes) throws IOException {
        BufferedImage base = ImageIO.read(new ByteArrayInputStream(pngBytes));
        if (base == null) {
            return pngBytes;
        }
        BufferedImage copy = new BufferedImage(base.getWidth(), base.getHeight(), BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = copy.createGraphics();
        try {
            g.drawImage(base, 0, 0, null);
            g.setStroke(new BasicStroke(2f));
            g.setFont(new Font(Font.MONOSPACED, Font.BOLD, 12));
            for (MarkBox box : boxes) {
                g.setColor(new Color(0, 110, 192, 230));
                g.drawRect(box.x(), box.y(), Math.max(10, box.width()), Math.max(10, box.height()));
                int labelW = Math.max(28, box.ref().length() * 8 + 8);
                int labelY = Math.max(0, box.y() - 16);
                g.fillRect(box.x(), labelY, labelW, 16);
                g.setColor(Color.WHITE);
                g.drawString(box.ref(), box.x() + 4, labelY + 12);
            }
        } finally {
            g.dispose();
        }
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        ImageIO.write(copy, "png", out);
        return out.toByteArray();
    }

    static String recommendThreeTierWebLocator(String tag, String id, String role, String name, Element el) {
        if (!id.isBlank() && !FRAMEWORK_RECYCLED_ID.matcher(id).matches()) {
            return "SHAFT.GUI.Locator.hasAnyTagName().hasId(\"" + javaEscape(id) + "\").build()";
        }
        if (!role.isBlank() && !name.isBlank() && !SemanticLocatorFacade.isMaskedSecret(name)) {
            return "SHAFT.GUI.Locator.hasRole(\"" + javaEscape(role)
                    + "\").hasNormalizedText(\"" + javaEscape(name) + "\").build()";
        }
        String attrName = el.attr("name").trim();
        if (!attrName.isBlank()) {
            return "SHAFT.GUI.Locator.hasTagName(\"" + javaEscape(tag)
                    + "\").hasAttribute(\"name\", \"" + javaEscape(attrName) + "\").build()";
        }
        String safeTag = tag == null || tag.isBlank() ? "*" : tag;
        return "By.xpath(\"//" + safeTag + (name.isBlank() ? "" : "[normalize-space()='" + name.replace("'", "\\'") + "']") + "\")";
    }

    private static InspectionBundle buildBundle(
            String surface, List<InspectedNode> nodes, Map<String, McpSessionContext.ElementRefEntry> refEntries) {
        StringBuilder compact = new StringBuilder();
        for (InspectedNode n : nodes) {
            compact.append(n.ref()).append(' ').append(n.role());
            if (!n.name().isBlank()) {
                compact.append(" \"").append(SemanticLocatorFacade.isMaskedSecret(n.name()) ? "***" : n.name()).append('"');
            }
            compact.append(" -> ").append(n.recommendedLocator());
            if (!n.hittable()) {
                compact.append(" [not-hittable]");
            }
            compact.append('\n');
        }
        String text = compact.toString();
        return new InspectionBundle(surface, sha256(text), nodes, refEntries, text);
    }

    private static String resolveRole(Element el, String tag) {
        String explicit = el.attr("role").trim();
        if (!explicit.isBlank()) {
            return explicit;
        }
        return switch (tag.toLowerCase(Locale.ROOT)) {
            case "a" -> "link";
            case "button" -> "button";
            case "select" -> "combobox";
            case "textarea" -> "textbox";
            case "input" -> {
                String type = el.attr("type").toLowerCase(Locale.ROOT);
                yield switch (type) {
                    case "checkbox" -> "checkbox";
                    case "radio" -> "radio";
                    case "submit", "button", "reset" -> "button";
                    default -> "textbox";
                };
            }
            default -> tag;
        };
    }

    private static String resolveAccessibleName(Document doc, Element el) {
        String ariaLabel = el.attr("aria-label").trim();
        if (!ariaLabel.isBlank()) {
            return ariaLabel;
        }
        String id = el.id().trim();
        if (!id.isBlank()) {
            Element label = doc.selectFirst("label[for=\"" + cssEscape(id) + "\"]");
            if (label != null && !label.text().isBlank()) {
                return label.text().trim();
            }
        }
        String text = el.text().trim();
        if (!text.isBlank()) {
            return text.length() <= 60 ? text : text.substring(0, 60);
        }
        return el.attr("placeholder").trim();
    }

    private static String cssEscape(String id) {
        return id.replace("\"", "\\\"");
    }

    private static String javaEscape(String value) {
        return value == null ? "" : value.replace("\\", "\\\\").replace("\"", "\\\"");
    }

    private static String sha256(String value) {
        try {
            return HexFormat.of().formatHex(
                    MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8)));
        } catch (java.security.NoSuchAlgorithmException ex) {
            return String.format(Locale.ROOT, "%08x", value.hashCode());
        }
    }

    record MarkBox(String ref, int x, int y, int width, int height) {
    }

    record InspectedNode(
            String ref,
            String role,
            String name,
            String tag,
            String frame,
            String recommendedLocator,
            String selector,
            boolean hittable,
            List<String> badges) {
    }

    record InspectionBundle(
            String surface,
            String snapshotHash,
            List<InspectedNode> nodes,
            Map<String, McpSessionContext.ElementRefEntry> refEntries,
            String compactSummary) {
    }
}
