package com.shaft.pilot.config;

import com.shaft.pilot.ai.ProcessingLocation;
import com.shaft.driver.SHAFT;
import org.junit.jupiter.api.Test;

import java.net.URI;
import java.util.HashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ProviderConfigurationTest {
    @Test
    void compactConstructorDefaultsLocationByProviderId() {
        ProviderConfiguration local = new ProviderConfiguration(
                "ollama", URI.create("http://localhost:11434"), " model ", "", Map.of("header", "value"));
        ProviderConfiguration remote = new ProviderConfiguration(
                "openai", URI.create("https://example.test"), null, null, null);

        assertEquals(ProcessingLocation.LOCAL, local.processingLocation());
        assertEquals("model", local.model());
        assertEquals("value", local.option("header"));
        assertEquals("", local.option("missing"));
        assertEquals(ProcessingLocation.REMOTE, remote.processingLocation());
        assertEquals("", remote.model());
        assertEquals("", remote.apiKeyEnvironmentVariable());
    }

    @Test
    void canonicalConstructorDefaultsNullLocationAndCopiesOptions() {
        Map<String, String> options = new HashMap<>();
        options.put("base", "one");

        ProviderConfiguration configuration = new ProviderConfiguration(
                "custom", URI.create("https://example.test"), "model", " API_KEY ",
                null, options);
        options.put("base", "two");

        assertEquals(ProcessingLocation.NONE, configuration.processingLocation());
        assertEquals("API_KEY", configuration.apiKeyEnvironmentVariable());
        assertEquals("one", configuration.option("base"));
        assertThrows(UnsupportedOperationException.class, () -> configuration.options().put("x", "y"));
    }

    @Test
    void requiredFieldsRejectNulls() {
        assertThrows(NullPointerException.class,
                () -> new ProviderConfiguration(null, URI.create("https://example.test"), "", "", Map.of()));
        assertThrows(NullPointerException.class,
                () -> new ProviderConfiguration("id", null, "", "", Map.of()));
    }

    @Test
    void currentConfigurationIncludesGitHubModelsProvider() {
        SHAFT.Properties.pilot.set()
                .githubEndpoint("https://models.github.ai/inference/chat/completions")
                .githubModel("openai/gpt-4.1");

        ProviderConfiguration configuration = PilotConfiguration.current().provider("github");

        assertEquals(URI.create("https://models.github.ai/inference/chat/completions"), configuration.endpoint());
        assertEquals("openai/gpt-4.1", configuration.model());
        assertEquals("GITHUB_TOKEN", configuration.apiKeyEnvironmentVariable());
        assertEquals(ProcessingLocation.REMOTE, configuration.processingLocation());
        SHAFT.Properties.clearForCurrentThread();
    }

    @Test
    void currentConfigurationUsesGeminiFlashAsDefaultModel() {
        SHAFT.Properties.clearForCurrentThread();

        ProviderConfiguration configuration = PilotConfiguration.current().provider("gemini");

        assertEquals(URI.create("https://generativelanguage.googleapis.com/v1beta/models"), configuration.endpoint());
        assertEquals("gemini-3.5-flash", configuration.model());
        assertEquals("GEMINI_API_KEY", configuration.apiKeyEnvironmentVariable());
        assertEquals(ProcessingLocation.REMOTE, configuration.processingLocation());
        SHAFT.Properties.clearForCurrentThread();
    }

    @Test
    void managedLocalEnablementSelectsManagedProviderAndGrantsOnlyLocalConsent() {
        SHAFT.Properties.managedLocalAi.set().enabled(true).model("qwen3-1.7b-q8_0");

        PilotConfiguration current = PilotConfiguration.current();
        ProviderConfiguration managed = current.provider("managed-local");

        assertTrue(current.enabled());
        assertEquals("managed-local", current.provider());
        assertTrue(current.approvalPolicy().localInferenceAllowed());
        assertFalse(current.approvalPolicy().onPremInferenceAllowed());
        assertFalse(current.approvalPolicy().remoteInferenceAllowed());
        assertEquals("qwen3-1.7b-q8_0", managed.model());
        assertEquals(ProcessingLocation.LOCAL, managed.processingLocation());
        assertEquals("", managed.apiKeyEnvironmentVariable());
        SHAFT.Properties.clearForCurrentThread();
    }

    @Test
    void pilotConfigurationDefensivelyCopiesProvidersAndNormalizesNull() {
        ProviderConfiguration first = new ProviderConfiguration(
                "z-first", URI.create("https://example.test/z"), "m1", "", Map.of());
        ProviderConfiguration second = new ProviderConfiguration(
                "a-second", URI.create("https://example.test/a"), "m2", "", Map.of());
        Map<String, ProviderConfiguration> mutable = new java.util.LinkedHashMap<>();
        mutable.put("z-first", first);
        mutable.put("a-second", second);

        PilotConfiguration copy = new PilotConfiguration(
                true, "z-first", null, false, java.time.Duration.ofSeconds(5),
                1024, 100, 100, java.math.BigDecimal.ONE, 1, 1, 1,
                java.time.Duration.ofSeconds(5), null, mutable);
        mutable.put("mutated", first);

        assertEquals(java.util.List.of("z-first", "a-second"), java.util.List.copyOf(copy.providers().keySet()));
        assertThrows(UnsupportedOperationException.class, () -> copy.providers().clear());

        PilotConfiguration empty = new PilotConfiguration(
                false, "", null, false, java.time.Duration.ofSeconds(5),
                1024, 100, 100, java.math.BigDecimal.ONE, 1, 1, 1,
                java.time.Duration.ofSeconds(5), null, null);
        assertTrue(empty.providers().isEmpty());
    }
}
