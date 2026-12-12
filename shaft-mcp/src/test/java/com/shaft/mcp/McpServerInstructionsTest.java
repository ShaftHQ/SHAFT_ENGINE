package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.springframework.ai.mcp.server.common.autoconfigure.properties.McpServerProperties;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.io.ClassPathResource;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Verifies {@code spring.ai.mcp.server.instructions} stays compact (&lt;= 350 UTF-8 bytes) across
 * {@code application.properties}, {@code application-http.properties}, and
 * {@code application-stateless.properties} while preserving locator policy, capture/replay/verify
 * ordering, per-surface routing, gateway discovery hints, and status semantics.
 */
class McpServerInstructionsTest {

    private static final int MAX_INSTRUCTIONS_BYTES = 350;

    @Configuration
    @EnableConfigurationProperties(McpServerProperties.class)
    static class McpServerPropertiesTestConfig {
    }

    @Test
    void applicationPropertiesInstructionsDistillLocatorPolicyOrderingRoutingAndStatusSemantics() throws IOException {
        assertInstructionsFromPropertiesFile("application.properties");
    }

    @Test
    void applicationHttpPropertiesInstructionsDistillLocatorPolicyOrderingRoutingAndStatusSemantics()
            throws IOException {
        assertInstructionsFromPropertiesFile("application-http.properties");
    }

    @Test
    void applicationStatelessPropertiesInstructionsDistillLocatorPolicyOrderingRoutingAndStatusSemantics()
            throws IOException {
        assertInstructionsFromPropertiesFile("application-stateless.properties");
    }

    private void assertInstructionsFromPropertiesFile(String classpathResource) throws IOException {
        new ApplicationContextRunner()
                .withUserConfiguration(McpServerPropertiesTestConfig.class)
                .withPropertyValues(loadPropertyValues(classpathResource))
                .run(context -> {
                    McpServerProperties properties = context.getBean(McpServerProperties.class);
                    String instructions = properties.getInstructions();

                    assertTrue(instructions != null && !instructions.isBlank(),
                            classpathResource + ": spring.ai.mcp.server.instructions must be populated: "
                                    + instructions);
                    int byteLength = instructions.getBytes(StandardCharsets.UTF_8).length;
                    assertTrue(byteLength <= MAX_INSTRUCTIONS_BYTES,
                            classpathResource + ": instructions must be <= " + MAX_INSTRUCTIONS_BYTES
                                    + " UTF-8 bytes, got " + byteLength + ": " + instructions);
                    assertTrue(instructions.contains("shaft_find_tools"),
                            classpathResource + ": instructions must include gateway discovery hint: "
                                    + instructions);
                    assertTrue(instructions.contains("hasRole"),
                            classpathResource + ": instructions must state the locator policy "
                                    + "(SHAFT locator builder ARIA role hasRole(...)): " + instructions);
                    assertTrue(instructions.contains("capture_start") && instructions.contains("verify"),
                            classpathResource + ": instructions must state the record -> confirm-replay -> "
                                    + "generate -> verify ordering: " + instructions);
                    assertTrue(instructions.contains("browser_") && instructions.contains("mobile_"),
                            classpathResource + ": instructions must state per-surface tool routing "
                                    + "(web vs mobile tool families): " + instructions);
                    assertTrue(instructions.contains("SUCCESS") && instructions.contains("UNCONFIRMED"),
                            classpathResource + ": instructions must explain how to read successful/status "
                                    + "(SUCCESS vs UNCONFIRMED): " + instructions);
                });
    }

    private static String[] loadPropertyValues(String classpathResource) throws IOException {
        Properties fileProperties = new Properties();
        try (InputStream in = new ClassPathResource(classpathResource).getInputStream()) {
            fileProperties.load(in);
        }
        List<String> values = new ArrayList<>();
        for (String name : fileProperties.stringPropertyNames()) {
            values.add(name + "=" + fileProperties.getProperty(name));
        }
        return values.toArray(new String[0]);
    }
}
