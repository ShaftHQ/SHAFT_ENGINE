package com.shaft.doctor.api;

import com.shaft.doctor.internal.DoctorProviderDiagnosis;
import com.shaft.doctor.internal.DoctorRedactor;
import com.shaft.doctor.model.Diagnosis;

/**
 * Public facade over internal {@code shaft-doctor} redaction and provider-diagnosis helpers
 * so downstream modules such as {@code shaft-mcp} never import {@code com.shaft.doctor.internal.*}.
 */
public final class DoctorFacade {
    private DoctorFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Redacts secrets and sensitive patterns from textual diagnostics output. */
    public static String redactText(String rawText) {
        return rawText == null ? "" : new DoctorRedactor().redact(rawText);
    }

    /** Formats a bounded diagnosis block suitable for provider prompts. */
    public static String boundedText(Diagnosis diagnosis) {
        return DoctorProviderDiagnosis.boundedText(diagnosis);
    }

    /** Sanitizes secret-like tokens and raw locator dialects from provider-bound text. */
    public static String sanitize(String content) {
        return DoctorProviderDiagnosis.sanitize(content);
    }

    /** Returns {@code true} when the supplied content contains a secret-like token. */
    public static boolean containsSecret(String content) {
        return DoctorProviderDiagnosis.containsSecret(content);
    }

    /** Extracts the first failed-locator pattern from diagnostic text. */
    public static String firstFailedLocator(String text) {
        return DoctorProviderDiagnosis.firstFailedLocator(text);
    }
}
