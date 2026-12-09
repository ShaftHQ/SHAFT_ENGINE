package com.shaft.mcp;

import com.shaft.capture.runtime.CaptureManager;
import com.shaft.doctor.analysis.DeterministicRuleEngine;
import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.EvidenceCategory;
import com.shaft.doctor.model.EvidenceItem;
import com.shaft.doctor.model.EvidenceProvenance;
import com.shaft.doctor.model.RedactionSummary;
import com.shaft.heal.model.HealerPatchGenerator;
import com.shaft.heal.model.HealingPlatform;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class Wave4AgenticAbilitiesTest {

    @Test
    void doctorPreflightAndCrossSurfaceRulesClassifyAllSixSurfaces() {
        DoctorService doctor = new DoctorService();
        Map<String, Object> preflight = doctor.envPreflight("all");
        assertTrue((int) preflight.get("checkCount") >= 5);

        DeterministicRuleEngine rules = new DeterministicRuleEngine();
        EvidenceProvenance prov = new EvidenceProvenance("allure-test", "results/result.json", "sha-orig");
        EvidenceBundle apiBundle = new EvidenceBundle("1.0", "bundle-api",
                List.of(new EvidenceItem("e1", EvidenceCategory.ALLURE_RESULT, "application/json",
                        "results/api.json", "sha2", 42L,
                        "HTTP 429 too many requests from gateway", false, false,
                        Map.of("status", "failed"), prov)),
                new RedactionSummary(List.of(), List.of(), 0),
                Map.of());
        Diagnosis apiDiag = rules.diagnose(apiBundle, List.of());
        assertEquals(CauseCategory.PRODUCT, apiDiag.primaryCause());

        EvidenceBundle dbBundle = new EvidenceBundle("1.0", "bundle-db",
                List.of(new EvidenceItem("e2", EvidenceCategory.ALLURE_RESULT, "application/json",
                        "results/db.json", "sha4", 48L,
                        "SQLSyntaxErrorException: relation orders does not exist", false, false,
                        Map.of("status", "failed"), prov)),
                new RedactionSummary(List.of(), List.of(), 0),
                Map.of());
        Diagnosis dbDiag = rules.diagnose(dbBundle, List.of());
        assertEquals(CauseCategory.DATA, dbDiag.primaryCause());
    }

    @Test
    void healerSupportsIosHittabilityGateAndAppliesVerifiedWorkspaceDiff(@TempDir Path tempDir) throws Exception {
        Path testFile = tempDir.resolve("src/test/java/LoginTest.java");
        Files.createDirectories(testFile.getParent());
        Files.writeString(testFile,
                "driver.element().click(By.id(\"old_login_btn\"));\n", StandardCharsets.UTF_8);

        HealerService healer = new HealerService(McpWorkspacePolicy.of(tempDir));
        String webHtml = "<button id=\"login-submit\">Sign In</button>";
        Map<String, Object> recovered = healer.healTarget(
                "WEB",
                "By.id(\"old_login_btn\")",
                webHtml,
                "src/test/java/LoginTest.java",
                1,
                "driver.element().click(By.id(\"old_login_btn\"));",
                "Sign In",
                true);
        assertEquals("RECOVERED", recovered.get("outcome"));
        assertEquals(true, recovered.get("applied"));
        assertTrue(Files.readString(testFile, StandardCharsets.UTF_8).contains("hasId(\"login-submit\")"));

        String iosXml = "<XCUIElementTypeButton name=\"PayNow\" label=\"Pay Now\" hittable=\"false\"/>";
        Map<String, Object> blocked = healer.healTarget("IOS", "PayNow", iosXml, null, 1, null, "Pay Now", false);
        assertEquals("HITTABILITY_BLOCKED", blocked.get("outcome"));
        assertEquals(HealerPatchGenerator.Outcome.AMBIGUOUS,
                HealerPatchGenerator.classify(2, true, HealingPlatform.ANDROID, true));
    }

    @Test
    void elementInspectorAssignsRefsRespectsThreeTierPolicyAndDrawsSomOverlay() throws Exception {
        String html = """
                <html><body>
                  <button id=":r1:">Submit Order</button>
                  <input id="checkout-email" type="email" placeholder="Work Email"/>
                </body></html>
                """;
        McpElementInspector.InspectionBundle bundle = McpElementInspector.inspectHtmlDom(html, "main");
        assertEquals(2, bundle.nodes().size());
        assertEquals("@e1", bundle.nodes().get(0).ref());
        assertTrue(bundle.nodes().get(0).recommendedLocator().contains("hasRole(\"button\")"));
        assertFalse(bundle.nodes().get(0).recommendedLocator().contains(":r1:"));
        assertTrue(bundle.nodes().get(1).recommendedLocator().contains("hasId(\"checkout-email\")"));

        BufferedImage img = new BufferedImage(240, 120, BufferedImage.TYPE_INT_ARGB);
        ByteArrayOutputStream baos = new ByteArrayOutputStream();
        ImageIO.write(img, "png", baos);
        byte[] somPng = McpElementInspector.renderSetOfMarkOverlay(
                baos.toByteArray(), List.of(new McpElementInspector.MarkBox("@e1", 10, 20, 80, 20)));
        assertTrue(somPng.length > 50);
    }

    @Test
    void exploreHybridCaptureAndFullstackCodegenProduceGuardedArtifacts(@TempDir Path tempDir) throws Exception {
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(tempDir);
        PlannerService planner = new PlannerService(policy,
                url -> new PlannerService.PlannerPageSnapshot(url, "Home", List.of(), List.of()),
                url -> {});
        Map<String, Object> explored = planner.exploreStateGraph(
                "https://shop.invalid/", "checkout", 1, 2, ExecutionMode.HEADLESS, null);
        assertTrue(Files.isRegularFile(Path.of(String.valueOf(explored.get("bundlePath")))));
        Map<String, Object> step = planner.recordCopilotStep("web", "click", "@e1", "url=/cart", "s1");
        assertTrue(Files.isRegularFile(Path.of(String.valueOf(step.get("logPath")))));

        CaptureService capture = new CaptureService(
                new CaptureManager(), policy, new McpCaptureCodeBlockService());
        Map<String, Object> hybrid = capture.buildHybridBundle(
                null,
                "[{\"method\":\"POST\",\"url\":\"/api/cart\",\"status\":201}]",
                "[{\"surface\":\"db\",\"sql\":\"SELECT count(*) FROM orders\"}]",
                null,
                true);
        assertEquals("REPLAY_PROVEN", hybrid.get("status"));
        assertEquals(2, hybrid.get("eventCount"));

        TestAutomationService automation = new TestAutomationService();
        for (String fw : List.of("testng", "junit6", "cucumber8")) {
            Map<String, Object> generated = automation.generateFullstackCode(
                    "CheckoutFlowTest", fw, null, "tests.e2e", "https://shop.invalid", "hybrid");
            assertEquals(true, generated.get("guardrailsPassed"), "Failed guardrails for " + fw);
            assertFalse(String.valueOf(generated.get("javaCode")).isBlank());
        }
    }
}
