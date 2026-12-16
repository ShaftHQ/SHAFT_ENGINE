package com.shaft.dashboard.catalog;

import com.shaft.dashboard.internal.DashboardRunValidator;

import javax.xml.stream.XMLOutputFactory;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamWriter;
import java.io.IOException;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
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
        Path normRoot = repoRoot.toAbsolutePath().normalize();
        Path suitesDir = normRoot.resolve(TRANSIENT_SUITES_REL).normalize();
        Files.createDirectories(suitesDir);
        Path realSuitesDir = suitesDir.toRealPath();

        String fileName = "suite-" + UUID.randomUUID().toString().substring(0, 8) + ".xml";
        Path target = realSuitesDir.resolve(fileName).normalize();
        if (!target.startsWith(realSuitesDir) || !realSuitesDir.equals(target.getParent())) {
            throw new SecurityException("Transient suite path escapes " + TRANSIENT_SUITES_REL);
        }

        String xml = renderXml(suiteName, groups, classes, parameters);
        Files.writeString(target, xml, StandardCharsets.UTF_8);
        return normRoot.relativize(target).toString().replace('\\', '/');
    }

    /**
     * Renders a TestNG XML suite document using {@link XMLStreamWriter} so all attribute values are safely escaped.
     */
    public static String renderXml(
            String suiteName,
            List<String> groups,
            List<String> classes,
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
            writeClassesOrPackages(xw, classes);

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

    private static void writeClassesOrPackages(XMLStreamWriter xw, List<String> classes) throws XMLStreamException {
        if (!classes.isEmpty()) {
            xw.writeCharacters("    ");
            xw.writeStartElement("classes");
            xw.writeCharacters("\n");
            for (String c : classes) {
                if (!DashboardRunValidator.SAFE_CLASS.matcher(c).matches()) {
                    throw new IllegalArgumentException("Invalid TestNG class name: " + c);
                }
                xw.writeCharacters("      ");
                xw.writeEmptyElement("class");
                xw.writeAttribute("name", c);
                xw.writeCharacters("\n");
            }
            xw.writeCharacters("    ");
            xw.writeEndElement();
            xw.writeCharacters("\n");
        } else {
            xw.writeCharacters("    ");
            xw.writeStartElement("packages");
            xw.writeEmptyElement("package");
            xw.writeAttribute("name", ".*");
            xw.writeEndElement();
            xw.writeCharacters("\n");
        }
    }
}
