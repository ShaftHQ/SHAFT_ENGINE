package com.shaft.mcp;


import static org.junit.jupiter.api.Assertions.assertThrows;
import com.shaft.infrastructure.InfrastructureSetupService;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Wave 2 MCP parity tests covering Healer, Doctor, Guardrails, Project CI, Cloud, Properties, and Visual tools.
 */
class Wave2McpParityTest {

    @Test
    void healerVerifyFocusedSupportsGradleAndDisablesAllureOpen(@TempDir Path temp) {
        HealerService healer = new HealerService(
                McpWorkspacePolicy.of(temp),
                (command, dir, timeout) -> new HealerService.ProcessResult(0, false, "BUILD SUCCESSFUL"));

        McpVerificationResult result = healer.verifyFocused(
                ".",
                List.of("./gradlew", "test", "--tests", "com.example.SampleTest", "-DheadlessExecution=false"),
                false);

        assertEquals("PASSED", result.status());
        assertTrue(result.command().contains("./gradlew"));
        assertTrue(result.command().contains("--no-daemon"));
        assertTrue(result.command().contains("-DheadlessExecution=false"));
        assertTrue(result.command().contains("-Dallure.report.open=false"));
    }

    @Test
    void doctorCollapsesSlf4jNoiseAndExtractsFirstRealError() {
        String noisyLog = String.join("\n",
                "SLF4J: Failed to load class \"org.slf4j.impl.StaticLoggerBinder\".",
                "[INFO] Downloading from central: https://repo.maven.apache.org/maven2/...",
                "java.lang.AssertionError: expected [Login] but found [404]",
                "[DEBUG] noise tail");

        assertEquals("java.lang.AssertionError: expected [Login] but found [404]",
                DoctorService.firstRealError(noisyLog));

        List<String> collapsed = DoctorService.collapseFailureNoise(noisyLog, 5);
        assertFalse(collapsed.isEmpty());
        assertTrue(collapsed.getFirst().startsWith("FIRST_ERROR: "));
        assertFalse(collapsed.stream().anyMatch(line -> line.contains("SLF4J")));
    }

    @Test
    void testAutomationGuardrailsScanDirectoryForSleepAndDeprecatedApis(@TempDir Path temp) throws Exception {
        Path srcTest = temp.resolve("src/test/java/sample");
        Files.createDirectories(srcTest);
        String sleepCall = "Thread." + "sleep(100);";
        Files.writeString(
                srcTest.resolve("BadTest.java"),
                "package sample;\n"
                        + "import com.shaft.validation.Validations;\n"
                        + "class BadTest {\n"
                        + "  void broken() throws Exception {\n"
                        + "    " + sleepCall + "\n"
                        + "  }\n"
                        + "}\n");

        TestAutomationService service = new TestAutomationService(McpWorkspacePolicy.of(temp));
        McpCodeGuardrailResult result = service.checkGeneratedCode("java", "", "src/test/java");

        assertFalse(result.passed());
        List<String> kinds = result.violations().stream().map(McpCodeGuardrailViolation::kind).toList();
        assertTrue(kinds.contains("THREAD_SLEEP"));
        assertTrue(kinds.contains("DEPRECATED_SHAFT_API"));
    }

    @Test
    void shaftProjectInitCiScaffoldsGithubWorkflow(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>");
        ShaftProjectService projectService = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                McpProcessRunner.system(),
                temp.resolve("upgrade.py"),
                List.of("python3"));
        Map<String, Object> out = projectService.initCi(".", List.of("chrome", "firefox"), "25", "maven", "ubuntu-latest", true);
        assertTrue(Files.exists(temp.resolve(".github/workflows/shaft-tests.yml")));
        assertEquals("CREATED", out.get("outcome"));
    }

    @Test
    void cloudSessionStatusHandlesMissingCredentialsSafely(@TempDir Path temp) throws Exception {
        InfrastructureMcpService infra = new InfrastructureMcpService(
                InfrastructureSetupService.builtIn(),
                McpWorkspacePolicy.of(temp),
                (method, uri, user, key, file) -> new InfrastructureMcpService.HttpResponseSnapshot(200, "{}"));
        Map<String, Object> status = infra.cloudSessionStatus("browserstack");
        assertEquals("browserstack", status.get("provider"));
        assertTrue(status.containsKey("configured"));
        assertFalse(infra.setupCatalog().profiles().isEmpty());

        Path fakeApk = temp.resolve("sample.apk");
        try {
            Files.writeString(fakeApk, "apk");
            infra.cloudAppUpload("browserstack", "sample.apk", "alias-1");
        } catch (IllegalStateException expectedMissingEnv) {
            assertTrue(String.valueOf(expectedMissingEnv.getMessage()).contains("credentials"));
        }
    }

    @Test
    void propertiesAndVisualMcpServicesExposeWave2Tools(@TempDir Path temp) throws Exception {
        Files.createDirectories(temp.resolve("src/test/resources/properties"));
        Files.writeString(temp.resolve("src/test/resources/properties/execution.properties"), "targetBrowserName=chrome\n");

        PropertiesMcpService props = new PropertiesMcpService(McpWorkspacePolicy.of(temp));
        Map<String, Object> listed = props.listProperties("web", "targetBrowserName");
        assertTrue(((List<?>) listed.get("properties")).size() >= 1);

        Map<String, Object> validated = props.validateProperties(".", null, "web", "local", null, null);
        assertEquals(Boolean.TRUE, validated.get("passed"));
        Map<String, Object> effective = props.effectiveProperties(".", null, "{\"targetBrowserName\":\"firefox\"}");
        assertTrue(effective.containsKey("effective"));
        assertThrows(IllegalArgumentException.class, () -> PropertiesMcpService.parseOverrides("{bad"));
        assertThrows(IllegalArgumentException.class, () -> PropertiesMcpService.parseOverrides("[]"));
        Map<String, Object> profiles = props.listProfiles(".");
        assertTrue(profiles.containsKey("profiles"));
        Map<String, Object> secrets = props.initSecrets(".");
        assertTrue(secrets.containsKey("createdExample"));

        VisualMcpService visual = new VisualMcpService(McpWorkspacePolicy.of(temp));
        Map<String, Object> diffs = visual.listDiffs(".");
        assertEquals(0, diffs.get("diffCount"));
        Map<String, Object> resolved = visual.resolveDiffs("reject", List.of(), false, ".");
        assertEquals("reject", resolved.get("action"));
    }
}
