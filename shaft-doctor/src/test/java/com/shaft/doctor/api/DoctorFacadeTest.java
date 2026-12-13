package com.shaft.doctor.api;

import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Confidence;
import com.shaft.doctor.model.Diagnosis;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DoctorFacadeTest {

    @Test
    void redactionAndDiagnosisHelpersHandleNormalAndSensitiveInputs() {
        assertEquals("", DoctorFacade.redactText(null));
        assertFalse(DoctorFacade.containsSecret("plain diagnostic message"));
        assertTrue(DoctorFacade.containsSecret("Bearer " + "sample-token-" + "value"));

        String sanitized = DoctorFacade.sanitize("Click failed on By.id: submit_btn");
        assertNotNull(sanitized);
        assertFalse(sanitized.isBlank());
        assertNotNull(DoctorFacade.firstFailedLocator("Unable to locate By.id: login_btn"));

        Diagnosis diagnosis = new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                CauseCategory.UNKNOWN,
                List.of(),
                Confidence.LOW,
                "Element not found",
                "Timed out waiting for locator",
                List.of(),
                List.of(),
                List.of(),
                List.of());
        String bounded = DoctorFacade.boundedText(diagnosis);
        assertTrue(bounded.contains("Element not found"));
    }
}
