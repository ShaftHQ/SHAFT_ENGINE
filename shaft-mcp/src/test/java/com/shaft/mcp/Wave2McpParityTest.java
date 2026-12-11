package com.shaft.mcp;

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

class Wave2McpParityTest {

    @Test
    void propertiesToolsListValidateResolveProfilesAndInitSecrets(@TempDir Path temp) throws Exception {
        Files.createDirectories(temp.resolve("src/main/resources/properties/staging"));
        Files.writeString(
                temp.resolve("src/main/resources/properties/executionPlatform.properties"),
                "targetBrowserName=chrome\nbrowserStack.accessKey=plaintext-secret\n");
        Files.writeString(
                temp.resolve("src/main/resources/properties/staging/staging.properties"),
                "targetBrowserName=firefox\n");

        PropertiesMcpService props = new PropertiesMcpService(McpWorkspacePolicy.of(temp));

        Map<String, Object> listed = props.listProperties(null, "targetBrowserName");
        assertTrue(((Number) listed.get("count")).intValue() >= 1);

        Map<String, Object> validated = props.validateProperties(".", "staging", "web", "local", null, null);
        assertFalse((Boolean) validated.get("passed"));
        assertTrue(String.valueOf(validated.get("findings")).contains("PLAINTEXT_SECRET"));

        Map<String, Object> effective = props.effectiveProperties(
                ".", "staging", "{\"targetBrowserName\":\"edge\"}");
        assertEquals("edge", extractEffectiveValue(effective, "targetBrowserName"));

        Map<String, Object> profiles = props.listProfiles(".");
        assertTrue(String.valueOf(profiles).contains("staging"));

        Map<String, Object> secretsInit = props.initSecrets(".");
        assertTrue(Files.exists(temp.resolve(".gitignore")));
        assertTrue(Files.exists(temp.resolve("src/main/resources/secrets.properties.example")));
        assertEquals(Boolean.TRUE, secretsInit.get("createdExample"));
    }

    @Test
    void visualBaselinesListAndResolveRoundTrip(@TempDir Path temp) throws Exception {
        Path diffDir = temp.resolve("allure-results/visual");
        Files.createDirectories(diffDir);
        VisualMcpService visual = new VisualMcpService(McpWorkspacePolicy.of(temp));

        Map<String, Object> listed = visual.listDiffs(".");
        assertEquals(0, ((Number) listed.get("diffCount")).intValue());

        Map<String, Object> resolved = visual.resolveDiffs("reject", List.of(), true, ".");
        assertEquals("reject", resolved.get("action"));
    }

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
            assertTrue(expectedMissingEnv.getMessage().contains("credentials"));
        }
    }

    @SuppressWarnings("unchecked")
    private static String extractEffectiveValue(Map<String, Object> effective, String key) {
        Object entries = effective.get("effective");
        if (entries instanceof Map<?, ?> map && map.get(key) instanceof Map<?, ?> prop) {
            return String.valueOf(prop.get("value"));
        }
        return String.valueOf(effective);
    }
}
