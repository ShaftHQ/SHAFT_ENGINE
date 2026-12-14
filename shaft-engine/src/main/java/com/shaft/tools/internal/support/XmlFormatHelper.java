package com.shaft.tools.internal.support;

import javax.xml.XMLConstants;
import javax.xml.transform.OutputKeys;
import javax.xml.transform.Source;
import javax.xml.transform.Transformer;
import javax.xml.transform.TransformerException;
import javax.xml.transform.TransformerFactory;
import javax.xml.transform.stream.StreamResult;
import javax.xml.transform.stream.StreamSource;
import java.io.StringReader;
import java.io.StringWriter;

/**
 * Shared XML formatting utility used by reporting and API helpers without pulling API classes
 * into {@code com.shaft.tools}.
 */
public final class XmlFormatHelper {
    private XmlFormatHelper() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Pretty-prints an XML string with 2-space indentation, returning the original input unchanged
     * when parsing or transformation fails.
     *
     * @param input raw XML content
     * @return formatted XML string, or {@code input} on failure
     */
    public static String formatXml(String input) {
        Source xmlInput = new StreamSource(new StringReader(input));
        StringWriter stringWriter = new StringWriter();
        try {
            TransformerFactory transformerFactory = TransformerFactory.newInstance();
            transformerFactory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
            Transformer transformer = transformerFactory.newTransformer();
            transformer.setOutputProperty(OutputKeys.INDENT, "yes");
            transformer.setOutputProperty(OutputKeys.DOCTYPE_PUBLIC, "yes");
            transformer.setOutputProperty("{http://xml.apache.org/xslt}indent-amount", "2");
            transformer.transform(xmlInput, new StreamResult(stringWriter));
            return stringWriter.toString().trim();
        } catch (TransformerException | RuntimeException e) {
            return input;
        }
    }
}
