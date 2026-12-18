package com.shaft.doctor.model;

import com.shaft.doctor.format.DoctorFormatException;
import com.shaft.doctor.report.DoctorReportWriter;
import com.shaft.pilot.ai.AiResponseStatus;
import com.shaft.pilot.ai.AiUsage;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Verifies the normalization and validation branches of the {@link Diagnosis} and
 * {@link RankedCause} records: null-defaulting of enum fields, null-to-empty list
 * normalization, and {@link RankedCause#trustPercentage()} bounds clamping.
 */
class DiagnosisAndRankedCauseValidationTest {

    @Test
    void nullPrimaryCauseAndConfidenceDefaultToUnknown() {
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                null,
                null,
                null,
                "Summary text",
                "Rationale text",
                null,
                null,
                null,
                null);

        assertEquals(CauseCategory.UNKNOWN, diagnosis.primaryCause());
        assertEquals(Confidence.UNKNOWN, diagnosis.confidence());
        assertTrue(diagnosis.contributingCauses().isEmpty());
        assertTrue(diagnosis.findings().isEmpty());
        assertTrue(diagnosis.remediations().isEmpty());
        assertTrue(diagnosis.missingEvidence().isEmpty());
        assertTrue(diagnosis.rankedCauses().isEmpty());
    }

    @Test
    void nonNullPrimaryCauseAndConfidenceArePreserved() {
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                CauseCategory.LOCATOR,
                List.of(CauseCategory.TEST),
                Confidence.HIGH,
                "Summary text",
                "Rationale text",
                List.of(),
                List.of(),
                List.of(),
                List.of());

        assertEquals(CauseCategory.LOCATOR, diagnosis.primaryCause());
        assertEquals(Confidence.HIGH, diagnosis.confidence());
        assertEquals(List.of(CauseCategory.TEST), diagnosis.contributingCauses());
    }

    @Test
    void backwardCompatibleNineArgConstructorDelegatesWithEmptyRankedCauses() {
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                CauseCategory.TIMING_SYNCHRONIZATION,
                List.of(),
                Confidence.MEDIUM,
                "Summary text",
                "Rationale text",
                List.of(),
                List.of(),
                List.of());

        assertEquals(CauseCategory.TIMING_SYNCHRONIZATION, diagnosis.primaryCause());
        assertTrue(diagnosis.rankedCauses().isEmpty(),
                "The legacy 9-arg constructor must delegate to an empty ranked-causes list.");
    }

    @Test
    void rankedCauseNullCategoryAndConfidenceDefaultToUnknown() {
        RankedCause cause = new RankedCause(null, 50, null, "Rationale text", null, "Fix prompt text");

        assertEquals(CauseCategory.UNKNOWN, cause.category());
        assertEquals(Confidence.UNKNOWN, cause.confidence());
        assertTrue(cause.evidenceIds().isEmpty());
    }

    @Test
    void rankedCauseTrustPercentageBelowZeroIsClampedToZero() {
        RankedCause cause = new RankedCause(
                CauseCategory.LOCATOR, -10, Confidence.HIGH, "Rationale text", List.of("e-1"), "Fix prompt text");

        assertEquals(0, cause.trustPercentage());
    }

    @Test
    void rankedCauseTrustPercentageAboveHundredIsClampedToHundred() {
        RankedCause cause = new RankedCause(
                CauseCategory.LOCATOR, 250, Confidence.HIGH, "Rationale text", List.of("e-1"), "Fix prompt text");

        assertEquals(100, cause.trustPercentage());
    }

    @Test
    void rankedCauseTrustPercentageWithinBoundsIsPreserved() {
        RankedCause cause = new RankedCause(
                CauseCategory.DATA, 42, Confidence.MEDIUM, "Rationale text", List.of("e-1"), "Fix prompt text");

        assertEquals(42, cause.trustPercentage());
        assertEquals(List.of("e-1"), cause.evidenceIds());
    }

    @Test
    void advisoryCompatHelpersFormatExceptionAndReportWriterWork(@TempDir Path temp) throws Exception {
        IllegalStateException cause = new IllegalStateException("root");
        assertEquals("bad format", new DoctorFormatException("bad format").getMessage());
        assertEquals(cause, new DoctorFormatException("wrapped", cause).getCause());

        DoctorAdvisory.RecommendedAction legacyAction = new DoctorAdvisory.RecommendedAction(
                "Review", "Check locator", List.of("e-1"), true);
        DoctorAdvisory.RecommendedAction structuredAction = new DoctorAdvisory.RecommendedAction(
                DoctorAdvisory.RecommendedAction.ActionOperation.COLLECT_EVIDENCE,
                DoctorAdvisory.RecommendedAction.ActionTarget.DOM_SNAPSHOT,
                List.of("e-1"),
                true);
        assertTrue(structuredAction.structured());
        assertEquals("Review", legacyAction.title());

        DoctorAdvisory.Metadata metadata = new DoctorAdvisory.Metadata(
                AiResponseStatus.SUCCESS, "openai", "gpt", "cfg", 10L, AiUsage.empty(), "", false, List.of());
        assertTrue(metadata.asCacheHit().cacheHit());

        EvidenceBundle bundle = new EvidenceBundle(
                EvidenceBundle.CURRENT_SCHEMA_VERSION, "bundle-1", List.of(), null, Map.of());
        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION, CauseCategory.LOCATOR, List.of(), Confidence.HIGH,
                "Summary", "Rationale", List.of(), List.of(), List.of(), List.of());
        Path reportPath = temp.resolve("doctor-report.md");
        new DoctorReportWriter().writeMarkdown(reportPath, bundle, diagnosis);
        String report = Files.readString(reportPath);
        assertTrue(report.contains("# SHAFT Doctor Report"));
        assertTrue(report.contains("bundle-1"));
    }
}
