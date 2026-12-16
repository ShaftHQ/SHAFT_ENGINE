package com.shaft.dashboard.catalog;

import com.shaft.dashboard.internal.DashboardRunValidator;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;
import org.xml.sax.SAXException;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilder;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import javax.xml.stream.XMLOutputFactory;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamWriter;
import javax.xml.transform.OutputKeys;
import javax.xml.transform.Transformer;
import javax.xml.transform.TransformerException;
import javax.xml.transform.TransformerFactory;
import javax.xml.transform.dom.DOMSource;
import javax.xml.transform.stream.StreamResult;
import java.io.IOException;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;

/**
 * Generates transient TestNG XML suites safely under {@code target/shaft-dashboard/suites/}
 * for multi-select group, tag, or class executions without ever polluting {@code src/test/resources/}.
 */
public final class TransientSuiteXmlBuilder {

    /** Relative directory under repoRoot for generated transient TestNG suite XML files. */
    public static final String TRANSIENT_SUITES_REL = "target/shaft-dashboard/suites";

    private TransientSuiteXmlBuilder() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Writes a transient TestNG XML file combining {@code groups}, {@code classes}, and {@code parameters}
     * inside {@code target/shaft-dashboard/suites/} and returns its repository-relative path.
     *
     * @param repoRoot   repository root
     * @param suiteName  TestNG suite name
     * @param groups     optional included TestNG group names
     * @param classes    optional included FQCNs
     * @param parameters optional TestNG suite {@code <parameter>} entries
     * @return relative path under {@code target/shaft-dashboard/suites/}
     * @throws IOException if writing fails
     */
    public static String writeTransientSuite(
            Path repoRoot,
            String suiteName,
            List<String> groups,
            List<String> classes,
            Map<String, String> parameters) throws IOException {
        return writeTransientSuite(repoRoot, suiteName, groups, classes, List.of(), parameters);
    }

    /**
     * Writes a transient TestNG XML file combining {@code groups}, {@code classes}, optional
     * {@code methods}, and {@code parameters} inside {@code target/shaft-dashboard/suites/}.
     */
    public static String writeTransientSuite(
            Path repoRoot,
            String suiteName,
            List<String> groups,
            List<String> classes,
            List<String> methods,
            Map<String, String> parameters) throws IOException {
        Path normRoot = repoRoot.toAbsolutePath().normalize();
        Path target = allocateTransientFile(normRoot);
        String xml = renderXml(suiteName, groups, classes, methods, parameters);
        Files.writeString(target, xml, StandardCharsets.UTF_8);
        return normRoot.relativize(target).toString().replace('\\', '/');
    }

    /**
     * Non-destructively clones an existing TestNG suite XML into {@code target/shaft-dashboard/suites/}
     * with injected or overridden {@code <parameter>} entries using an XXE-hardened DOM parser.
     */
    public static String transformExistingSuite(
            Path repoRoot,
            String sourceSuiteRel,
            Map<String, String> parameters) throws IOException {
        Path normRoot = repoRoot.toAbsolutePath().normalize();
        Path source = normRoot.resolve(sourceSuiteRel).normalize();
        if (!source.startsWith(normRoot) || Files.isSymbolicLink(source) || !Files.isRegularFile(source)) {
            throw new SecurityException("Invalid source suite XML: " + sourceSuiteRel);
        }
        try {
            Document doc = parseHardenedXml(source);
            Element root = doc.getDocumentElement();
            if (root == null || !"suite".equalsIgnoreCase(root.getTagName())) {
                throw new IllegalArgumentException("Suite XML root element must be <suite>: " + sourceSuiteRel);
            }
            upsertSuiteParameters(doc, root, parameters);
            Path target = allocateTransientFile(normRoot);
            String rendered = serializeXml(doc);
            Files.writeString(target, rendered, StandardCharsets.UTF_8);
            return normRoot.relativize(target).toString().replace('\\', '/');
        } catch (ParserConfigurationException | SAXException | TransformerException e) {
            throw new IllegalArgumentException("Failed to transform suite XML: " + e.getMessage(), e);
        }
    }

    private static Path allocateTransientFile(Path normRoot) throws IOException {
        Path suitesDir = normRoot.resolve(TRANSIENT_SUITES_REL).normalize();
        Files.createDirectories(suitesDir);
        Path realSuitesDir = suitesDir.toRealPath();
        String fileName = "suite-" + UUID.randomUUID().toString().substring(0, 8) + ".xml";
        Path target = realSuitesDir.resolve(fileName).normalize();
        if (!target.startsWith(realSuitesDir) || !realSuitesDir.equals(target.getParent())) {
            throw new SecurityException("Transient suite path escapes " + TRANSIENT_SUITES_REL);
        }
        return target;
    }

    private static Document parseHardenedXml(Path source)
            throws ParserConfigurationException, SAXException, IOException {
        DocumentBuilderFactory dbf = DocumentBuilderFactory.newInstance();
        dbf.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
        dbf.setFeature("http://xml.org/sax/features/external-general-entities", false);
        dbf.setFeature("http://xml.org/sax/features/external-parameter-entities", false);
        dbf.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false);
        dbf.setXIncludeAware(false);
        dbf.setExpandEntityReferences(false);
        DocumentBuilder builder = dbf.newDocumentBuilder();
        builder.setEntityResolver((publicId, systemId) -> new org.xml.sax.InputSource(new java.io.StringReader("")));
        return builder.parse(source.toFile());
    }

    private static void upsertSuiteParameters(Document doc, Element suite, Map<String, String> parameters) {
        Map<String, Element> existing = new LinkedHashMap<>();
        NodeList children = suite.getChildNodes();
        for (int i = 0; i < children.getLength(); i++) {
            if (children.item(i) instanceof Element el && "parameter".equals(el.getTagName())) {
                existing.put(el.getAttribute("name"), el);
            }
        }
        for (Map.Entry<String, String> entry : parameters.entrySet()) {
            String key = entry.getKey();
            if (!DashboardRunValidator.SAFE_TOKEN.matcher(key).matches()) {
                throw new IllegalArgumentException("Invalid parameter name: " + key);
            }
            Element paramEl = existing.get(key);
            if (paramEl == null) {
                paramEl = doc.createElement("parameter");
                paramEl.setAttribute("name", key);
                suite.insertBefore(paramEl, suite.getFirstChild());
            }
            paramEl.setAttribute("value", entry.getValue());
        }
    }

    private static String serializeXml(Document doc) throws TransformerException {
        TransformerFactory tf = TransformerFactory.newInstance();
        tf.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "");
        tf.setAttribute(XMLConstants.ACCESS_EXTERNAL_STYLESHEET, "");
        Transformer t = tf.newTransformer();
        t.setOutputProperty(OutputKeys.ENCODING, "UTF-8");
        t.setOutputProperty(OutputKeys.INDENT, "yes");
        t.setOutputProperty(OutputKeys.DOCTYPE_SYSTEM, "https://testng.org/testng-1.0.dtd");
        StringWriter sw = new StringWriter();
        t.transform(new DOMSource(doc), new StreamResult(sw));
        return sw.toString();
    }

    /**
     * Renders a TestNG XML suite document using {@link XMLStreamWriter} so all attribute values are safely escaped.
     */
    public static String renderXml(
            String suiteName,
            List<String> groups,
            List<String> classes,
            Map<String, String> parameters) {
        return renderXml(suiteName, groups, classes, List.of(), parameters);
    }

    /**
     * Renders a TestNG XML suite document with optional class-method includes.
     */
    public static String renderXml(
            String suiteName,
            List<String> groups,
            List<String> classes,
            List<String> methods,
            Map<String, String> parameters) {
        String safeName = suiteName.isBlank() ? "SHAFT Transient Suite" : suiteName.trim();
        StringWriter sw = new StringWriter();
        try {
            XMLOutputFactory factory = XMLOutputFactory.newInstance();
            XMLStreamWriter xw = factory.createXMLStreamWriter(sw);
            xw.writeStartDocument("UTF-8", "1.0");
            xw.writeCharacters("\n");
            xw.writeDTD("<!DOCTYPE suite SYSTEM \"https://testng.org/testng-1.0.dtd\">");
            xw.writeCharacters("\n");
            xw.writeStartElement("suite");
            xw.writeAttribute("name", safeName);
            xw.writeCharacters("\n");

            for (Map.Entry<String, String> p : parameters.entrySet()) {
                if (!DashboardRunValidator.SAFE_TOKEN.matcher(p.getKey()).matches()) {
                    throw new IllegalArgumentException("Invalid parameter name: " + p.getKey());
                }
                xw.writeCharacters("  ");
                xw.writeEmptyElement("parameter");
                xw.writeAttribute("name", p.getKey());
                xw.writeAttribute("value", p.getValue());
                xw.writeCharacters("\n");
            }

            xw.writeCharacters("  ");
            xw.writeStartElement("test");
            xw.writeAttribute("name", "DashboardSelection");
            xw.writeCharacters("\n");

            if (!groups.isEmpty()) {
                writeGroupsBlock(xw, groups);
            }
            writeClassesOrPackages(xw, classes, methods);

            xw.writeCharacters("  ");
            xw.writeEndElement();
            xw.writeCharacters("\n");
            xw.writeEndElement();
            xw.writeCharacters("\n");
            xw.writeEndDocument();
            xw.flush();
            xw.close();
            return sw.toString();
        } catch (XMLStreamException e) {
            throw new IllegalStateException("Failed to serialize transient TestNG XML", e);
        }
    }

    private static void writeGroupsBlock(XMLStreamWriter xw, List<String> groups) throws XMLStreamException {
        xw.writeCharacters("    ");
        xw.writeStartElement("groups");
        xw.writeStartElement("run");
        xw.writeCharacters("\n");
        for (String g : groups) {
            if (!DashboardRunValidator.SAFE_TOKEN.matcher(g).matches()) {
                throw new IllegalArgumentException("Invalid TestNG group name: " + g);
            }
            xw.writeCharacters("      ");
            xw.writeEmptyElement("include");
            xw.writeAttribute("name", g);
            xw.writeCharacters("\n");
        }
        xw.writeCharacters("    ");
        xw.writeEndElement();
        xw.writeEndElement();
        xw.writeCharacters("\n");
    }

    private static void writeClassesOrPackages(
            XMLStreamWriter xw, List<String> classes, List<String> methods) throws XMLStreamException {
        if (classes.isEmpty()) {
            writeDefaultPackages(xw);
            return;
        }
        xw.writeCharacters("    ");
        xw.writeStartElement("classes");
        xw.writeCharacters("\n");
        for (int idx = 0; idx < classes.size(); idx++) {
            writeClassEntry(xw, classes.get(idx), idx == 0 ? methods : List.of());
        }
        xw.writeCharacters("    ");
        xw.writeEndElement();
        xw.writeCharacters("\n");
    }

    private static void writeDefaultPackages(XMLStreamWriter xw) throws XMLStreamException {
        xw.writeCharacters("    ");
        xw.writeStartElement("packages");
        xw.writeEmptyElement("package");
        xw.writeAttribute("name", ".*");
        xw.writeEndElement();
        xw.writeCharacters("\n");
    }

    private static void writeClassEntry(
            XMLStreamWriter xw, String className, List<String> methods) throws XMLStreamException {
        if (!DashboardRunValidator.SAFE_CLASS.matcher(className).matches()) {
            throw new IllegalArgumentException("Invalid TestNG class name: " + className);
        }
        xw.writeCharacters("      ");
        if (methods.isEmpty()) {
            xw.writeEmptyElement("class");
            xw.writeAttribute("name", className);
            xw.writeCharacters("\n");
            return;
        }
        xw.writeStartElement("class");
        xw.writeAttribute("name", className);
        writeClassMethods(xw, methods);
        xw.writeCharacters("\n      ");
        xw.writeEndElement();
        xw.writeCharacters("\n");
    }

    private static void writeClassMethods(XMLStreamWriter xw, List<String> methods) throws XMLStreamException {
        xw.writeCharacters("\n        ");
        xw.writeStartElement("methods");
        xw.writeCharacters("\n");
        for (String m : methods) {
            if (!DashboardRunValidator.SAFE_METHOD.matcher(m).matches()) {
                throw new IllegalArgumentException("Invalid TestNG method name: " + m);
            }
            xw.writeCharacters("          ");
            xw.writeEmptyElement("include");
            xw.writeAttribute("name", m);
            xw.writeCharacters("\n");
        }
        xw.writeCharacters("        ");
        xw.writeEndElement();
    }
}
