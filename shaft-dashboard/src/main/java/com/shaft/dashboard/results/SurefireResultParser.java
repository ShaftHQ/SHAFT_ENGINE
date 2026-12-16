package com.shaft.dashboard.results;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;
import org.xml.sax.SAXException;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Parses Maven Surefire {@code TEST-*.xml} reports with XXE protection enabled.
 */
final class SurefireResultParser {

    private SurefireResultParser() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> parse(
            Path dir, String statusFilter, String query, int page, int pageSize, List<Pattern> customPatterns) {
        int[] counters = new int[4]; // total, failures, errors, skipped
        double[] timeSec = new double[1];
        List<Map<String, Object>> allCases = new ArrayList<>();
        for (Path xml : listSurefireXmls(dir)) {
            parseSingleSurefireXml(xml, counters, timeSec, allCases, customPatterns);
        }
        List<Map<String, Object>> filtered = ResultParseSupport.filterRows(allCases, statusFilter, query);
        ResultParseSupport.PageSlice slice = ResultParseSupport.paginate(filtered, page, pageSize);
        int passed = Math.max(0, counters[0] - counters[1] - counters[2] - counters[3]);

        Map<String, Object> m = new LinkedHashMap<>();
        m.put("hasResults", counters[0] > 0);
        m.put("total", counters[0]);
        m.put("passed", passed);
        m.put("failures", counters[1]);
        m.put("errors", counters[2]);
        m.put("skipped", counters[3]);
        m.put("durationSeconds", Math.round(timeSec[0] * 10.0) / 10.0);
        m.put("filteredTotal", filtered.size());
        m.put("page", slice.page());
        m.put("pageSize", slice.pageSize());
        m.put("totalPages", slice.totalPages());
        m.put("cases", slice.items());
        return m;
    }

    private static List<Path> listSurefireXmls(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(dir)) {
            return s.filter(p -> {
                String n = DashboardJson.fileNameOf(p);
                return n.startsWith("TEST-") && n.endsWith(".xml");
            }).sorted().toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    private static void parseSingleSurefireXml(
            Path xml, int[] counters, double[] timeSec, List<Map<String, Object>> allCases, List<Pattern> customPatterns) {
        try {
            DocumentBuilderFactory dbf = DocumentBuilderFactory.newInstance();
            dbf.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
            dbf.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
            Document doc = dbf.newDocumentBuilder().parse(xml.toFile());
            Element root = doc.getDocumentElement();
            counters[0] += parseInt(root.getAttribute("tests"));
            counters[1] += parseInt(root.getAttribute("failures"));
            counters[2] += parseInt(root.getAttribute("errors"));
            counters[3] += parseInt(root.getAttribute("skipped"));
            timeSec[0] += parseDouble(root.getAttribute("time"));

            NodeList nodes = root.getElementsByTagName("testcase");
            for (int i = 0; i < nodes.getLength() && allCases.size() < ResultParseSupport.MAX_CASES_RETURNED; i++) {
                allCases.add(buildSurefireCaseRow((Element) nodes.item(i), customPatterns));
            }
        } catch (ParserConfigurationException | SAXException | IOException ignored) {
            // Skip malformed Surefire XML cleanly.
        }
    }

    private static Map<String, Object> buildSurefireCaseRow(Element tc, List<Pattern> customPatterns) {
        String status = "passed";
        String message = "";
        String trace = "";
        Element detailEl = firstChildTag(tc, "failure");
        if (detailEl != null) {
            status = "failed";
        } else if ((detailEl = firstChildTag(tc, "error")) != null) {
            status = "error";
        } else if ((detailEl = firstChildTag(tc, "skipped")) != null) {
            status = "skipped";
        }
        if (detailEl != null) {
            message = detailEl.getAttribute("message");
            trace = detailEl.getTextContent();
        }
        String className = tc.getAttribute("classname");
        String name = tc.getAttribute("name");
        String blob = name + "\n" + className + "\n" + message + "\n" + trace;
        List<String> tags = ResultParseSupport.classifyFailureTags(status, blob, customPatterns);
        boolean classified = "passed".equals(status) || !tags.isEmpty();

        Map<String, Object> c = new LinkedHashMap<>();
        c.put("className", className);
        c.put("name", name);
        c.put("time", tc.getAttribute("time"));
        c.put("status", status);
        c.put("classified", classified);
        c.put("classificationTags", tags);
        c.put("message", ResultParseSupport.truncateSingleLine(message, ResultParseSupport.MAX_MESSAGE_CHARS));
        c.put("trace", ResultParseSupport.truncateMultiline(trace, ResultParseSupport.MAX_TRACE_CHARS));
        c.put("attachments", List.of());
        return c;
    }

    private static @Nullable Element firstChildTag(Element parent, String tag) {
        NodeList list = parent.getElementsByTagName(tag);
        return list.getLength() > 0 ? (Element) list.item(0) : null;
    }

    private static int parseInt(String s) {
        try {
            return Integer.parseInt(s);
        } catch (NumberFormatException e) {
            return 0;
        }
    }

    private static double parseDouble(String s) {
        try {
            return Double.parseDouble(s);
        } catch (NumberFormatException e) {
            return 0.0;
        }
    }
}
