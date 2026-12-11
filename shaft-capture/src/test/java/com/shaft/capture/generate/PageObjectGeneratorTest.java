package com.shaft.capture.generate;

import com.shaft.capture.guardrail.GeneratedCodeGuardrails;
import com.shaft.capture.runtime.CaptureManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PageObjectGeneratorTest {

    @Test
    void emitsCompilablePageObjectAndCompanionTest(@TempDir Path temp) throws Exception {
        Path fixture = Path.of("src/test/resources/fixtures/golden-session-1.0.json").toAbsolutePath().normalize();
        if (!Files.isRegularFile(fixture)) {
            fixture = Path.of("shaft-capture/src/test/resources/fixtures/golden-session-1.0.json").toAbsolutePath().normalize();
        }
        CaptureGenerationRequest request = new CaptureGenerationRequest(
                fixture,
                temp,
                "tests.generated",
                "CheckoutFlowTest",
                true,
                true,
                false,
                Duration.ofMinutes(2),
                CaptureGenerationRequest.EnrichmentMode.NONE,
                null,
                false,
                com.shaft.pilot.ai.ApprovalPolicy.denyAll(),
                true,
                CaptureGenerationRequest.ControlFlowMode.NONE,
                null,
                true,
                "pages.checkout");

        CaptureGenerationResult result = new CaptureGenerator().generate(request);

        assertNotNull(result.pageObjectPath());
        assertTrue(Files.isRegularFile(result.pageObjectPath()), "Page Object file should be written");
        assertTrue(Files.isRegularFile(result.sourcePath()), "Companion test file should be written");
        assertEquals(CaptureGenerationReport.Validation.ValidationStatus.PASSED,
                result.report().compilation().status(),
                "Page Object + Test must compile together: " + result.report().compilation().diagnostics());

        String pageSrc = Files.readString(result.pageObjectPath());
        String testSrc = Files.readString(result.sourcePath());
        assertTrue(pageSrc.contains("package pages.checkout;"));
        assertTrue(pageSrc.contains("public final class CheckoutFlowPage"));
        assertTrue(pageSrc.contains("return this;"));
        assertTrue(testSrc.contains("import pages.checkout.CheckoutFlowPage;"));
        assertTrue(testSrc.contains("new CheckoutFlowPage("));
    }

    @Test
    void apiCodeGeneratorEmitsFluentChainWithMaskedAuth(@TempDir Path temp) throws Exception {
        List<ApiCodeGenerator.JsonAssertion> parsed = ApiCodeGenerator.parseAssertions("$.id=ord-1");
        assertEquals(1, parsed.size());
        String snippet = ApiCodeGenerator.generateSnippet(
                "https://api.example.test",
                "/v1/orders",
                "POST",
                Map.of("Authorization", "Bearer super-secret", "X-Trace", "abc"),
                "{\"item\":\"book\"}",
                "application/json",
                201,
                parsed);

        assertTrue(snippet.contains("new SHAFT.API(\"https://api.example.test\")"));
        assertTrue(snippet.contains("api.post(\"/v1/orders\")"));
        assertTrue(snippet.contains("\"<AUTHORIZATION>\""));
        assertFalse(snippet.contains("super-secret"));
        assertTrue(snippet.contains(".setTargetStatusCode(201)"));
        assertTrue(snippet.contains(".extractedJsonValue(\"$.id\").isEqualTo(\"ord-1\")"));

        assertEquals("SamplePage", PageObjectGenerator.pageClassName("SampleTest"));
        PageObjectGenerator.GeneratedPagePair pair = PageObjectGenerator.fromRenderedTestSource(
                "tests.generated",
                "pages.sample",
                "SampleTest",
                "package tests.generated;\nimport com.shaft.driver.SHAFT;\nimport org.openqa.selenium.By;\nimport org.testng.annotations.Test;\npublic class SampleTest {\n    private SHAFT.GUI.WebDriver driver;\n    @Test\n    public void flow() throws Exception {\n        driver.element().click(By.id(\"go\"));\n    }\n}\n");
        assertEquals("SamplePage", pair.pageClassName());

        Path pageFile = temp.resolve("SamplePage.java");
        Path testFile = temp.resolve("SampleTest.java");
        Files.writeString(pageFile, pair.pageSource());
        Files.writeString(testFile, pair.testSource());
        CaptureGenerationReport.Validation compiled = new GeneratedTestValidator()
                .compileAll(List.of(pageFile, testFile), temp.resolve("classes"));
        assertNotNull(compiled);

        var guardrail = GeneratedCodeGuardrails.checkPath(temp);
        assertNotNull(guardrail);

        try (CaptureManager manager = new CaptureManager()) {
            assertFalse(manager.hasActiveRecorder());
            assertFalse(manager.isRecorderStoppedByUser());
        }
    }
}
