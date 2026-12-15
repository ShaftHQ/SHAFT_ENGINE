package com.shaft.integration.browserstack;

import org.junit.jupiter.api.Test;

import java.io.InputStream;
import java.lang.reflect.Constructor;
import java.lang.reflect.InvocationTargetException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class BrowserStackModuleTest {
    @Test
    void constructorRejectsInstantiation() throws Exception {
        Constructor<BrowserStackModule> constructor = BrowserStackModule.class.getDeclaredConstructor();
        constructor.setAccessible(true);

        InvocationTargetException thrown = assertThrows(InvocationTargetException.class, constructor::newInstance);

        assertEquals(IllegalStateException.class, thrown.getCause().getClass());
        assertEquals("Utility class", thrown.getCause().getMessage());
    }

    @Test
    void aopXmlExcludesBrowserStackMonitoringFromLoadTimeWeaving() throws Exception {
        try (InputStream stream = BrowserStackModule.class.getResourceAsStream("/META-INF/aop.xml")) {
            assertNotNull(stream, "META-INF/aop.xml must be present on classpath");
            var factory = javax.xml.parsers.DocumentBuilderFactory.newInstance();
            factory.setFeature(javax.xml.XMLConstants.FEATURE_SECURE_PROCESSING, true);
            var doc = factory.newDocumentBuilder().parse(stream);
            var weavers = doc.getElementsByTagName("weaver");
            assertTrue(weavers.getLength() > 0, "Expected <weaver> element in META-INF/aop.xml");
            boolean excluded = false;
            var excludes = doc.getElementsByTagName("exclude");
            for (int i = 0; i < excludes.getLength(); i++) {
                var node = excludes.item(i);
                var within = node.getAttributes() != null ? node.getAttributes().getNamedItem("within") : null;
                if (within != null && "com.browserstack.monitoring..*".equals(within.getNodeValue())) {
                    excluded = true;
                    break;
                }
            }
            assertTrue(excluded, "META-INF/aop.xml <weaver> must exclude com.browserstack.monitoring..*");
        }
    }
}
