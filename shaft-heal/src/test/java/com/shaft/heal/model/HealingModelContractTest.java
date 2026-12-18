package com.shaft.heal.model;

import org.testng.annotations.Test;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertNotEquals;
import static org.testng.Assert.assertTrue;

/**
 * Issue #6375: direct contract tests for healing history keys and platform classification.
 */
public class HealingModelContractTest {
    @Test
    public void stableKeyIsDeterministicAndSeparatesContexts() {
        HealingContext checkout = new HealingContext(null, HealingPlatform.WEB, "shop", "checkout",
                null, "main", "#frame", null, null);
        HealingContext sameCheckout = new HealingContext(null, HealingPlatform.WEB, "shop", "checkout",
                null, "main", "#frame", null, null);
        HealingContext cart = new HealingContext(null, HealingPlatform.WEB, "shop", "cart",
                null, "main", "#frame", null, null);

        assertEquals(checkout.stableKey(), sameCheckout.stableKey());
        assertNotEquals(checkout.stableKey(), cart.stableKey());
        assertTrue(checkout.stableKey().startsWith("platform=WEB;app=shop;screen=checkout;"));
    }

    @Test
    public void onlyMobileAndNativePlatformsUseTheAccessibilityTree() {
        assertTrue(HealingPlatform.ANDROID.nativePlatform());
        assertTrue(HealingPlatform.IOS.nativePlatform());
        assertTrue(HealingPlatform.NATIVE.nativePlatform());
        assertFalse(HealingPlatform.WEB.nativePlatform());
        assertFalse(HealingPlatform.UNKNOWN.nativePlatform());
    }

    @Test
    public void healerPatchGeneratorClassifiesOutcomesAndFormatsDiffs() {
        assertEquals(HealerPatchGenerator.Outcome.PRODUCT_DEFECT, HealerPatchGenerator.classify(1, false, HealingPlatform.WEB, true));
        assertEquals(HealerPatchGenerator.Outcome.PRODUCT_DEFECT, HealerPatchGenerator.classify(0, true, HealingPlatform.WEB, true));
        assertEquals(HealerPatchGenerator.Outcome.HITTABILITY_BLOCKED, HealerPatchGenerator.classify(1, true, HealingPlatform.IOS, false));
        assertEquals(HealerPatchGenerator.Outcome.RECOVERED, HealerPatchGenerator.classify(1, true, HealingPlatform.IOS, true));
        assertEquals(HealerPatchGenerator.Outcome.AMBIGUOUS, HealerPatchGenerator.classify(3, true, HealingPlatform.DESKTOP, true));

        String diff = HealerPatchGenerator.unifiedDiff("src\\test\\java\\LoginTest.java", 42, "By.id(\"old\")", "By.id(\"new\")");
        assertTrue(diff.contains("--- a/src/test/java/LoginTest.java"));
        assertTrue(diff.contains("@@ -42,1 +42,1 @@"));
        assertTrue(diff.contains("+By.id(\"new\")"));

        String fallback = HealerPatchGenerator.unifiedDiff("  ", 0, null, null);
        assertTrue(fallback.contains("--- a/src/test/java/UnknownTest.java"));

        HealingReport.ActionMetadata pendingAction = HealingReport.ActionMetadata.pending("click");
        assertEquals(pendingAction.name(), "click");
        assertEquals(pendingAction.outcome(), "PENDING");
        assertTrue(pendingAction.recoveryUsed());

        HealingDecision decision = new HealingDecision(
                HealingDecision.Status.NO_CANDIDATES, "", 0.0, "none", true, false);
        HealingReport.ProviderMetadata providerMeta = new HealingReport.ProviderMetadata(
                false, "none", "", "DISABLED", "");
        HealingReport.PrivacyMetadata privacyMeta = HealingReport.PrivacyMetadata.minimized();
        HealingReport twelveArg = new HealingReport("2.0", "a1", "2026-12-18T00:00:00Z", "By.id(\"x\")",
                "LOCATOR_NOT_FOUND", "page", "main", java.util.List.of(), decision, providerMeta, privacyMeta,
                pendingAction);
        HealingReport thirteenArg = new HealingReport("2.0", "a2", "2026-12-18T00:00:00Z", "By.id(\"x\")",
                "LOCATOR_NOT_FOUND", "page", "main", twelveArg.contextMetadata(), java.util.List.of(), decision,
                providerMeta, privacyMeta, pendingAction);
        HealingReport fourteenArg = new HealingReport("2.0", "a3", "2026-12-18T00:00:00Z", "By.id(\"x\")",
                "LOCATOR_NOT_FOUND", "page", "main", twelveArg.contextMetadata(), java.util.List.of(), decision,
                providerMeta, privacyMeta, pendingAction, HealingReport.LadderMetadata.disabled());
        assertTrue(fourteenArg.visibilityRequired());
        assertEquals("a1", twelveArg.attemptId());
        assertEquals("a2", thirteenArg.attemptId());
    }
}
