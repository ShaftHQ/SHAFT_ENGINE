package com.shaft.properties.internal;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class PropertyCatalogServiceTest {

    @Test
    void loadsCatalogFiltersAndComputesLevenshteinSuggestions() {
        List<PropertyCatalogService.PropertyEntry> loaded = PropertyCatalogService.loadCatalog();
        assertTrue(loaded.size() >= 450, "Expected full @Key catalog, got " + loaded.size());
        List<PropertyCatalogService.PropertyEntry> all = PropertyCatalogService.list(null, null);
        assertEquals(loaded.size(), all.size());
        assertTrue(all.stream().anyMatch(e -> "targetBrowserName".equals(e.key())));
        assertEquals(2, PropertyCatalogService.levenshtein("headlessExecution", "headlesExecuton"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void validatesTyposTypesPlaintextSecretsProfilesAndTargetMatrix(@TempDir Path temp) throws Exception {
        Path propsDir = Files.createDirectories(temp.resolve("src/main/resources/properties"));
        Files.writeString(propsDir.resolve("WebCapabilities.properties"), """
                headlessExecuton=true
                headlessExecution=notABoolean
                apiAccessToken=super-secret-value
                """, StandardCharsets.UTF_8);
        Path staging = Files.createDirectories(propsDir.resolve("staging"));
        Files.writeString(staging.resolve("custom.properties"), "targetBrowserName=firefox\n", StandardCharsets.UTF_8);

        Map<String, Object> validation = PropertyCatalogService.validate(
                temp, "staging", "web", "local", "Android", "bs://app");
        assertFalse((Boolean) validation.get("passed"));
        List<PropertyCatalogService.ValidationFinding> findings =
                (List<PropertyCatalogService.ValidationFinding>) validation.get("findings");
        assertTrue(findings.stream().anyMatch(f -> "UNKNOWN_PROPERTY_KEY".equals(f.code())
                && f.suggestion().contains("headlessExecution")));
        assertTrue(findings.stream().anyMatch(f -> "INVALID_BOOLEAN_VALUE".equals(f.code())));
        assertTrue(findings.stream().anyMatch(f -> "PLAINTEXT_SECRET".equals(f.code())));
        assertTrue(findings.stream().anyMatch(f -> "INVALID_TARGET_COMBINATION".equals(f.code())));

        Map<String, Object> init = PropertyCatalogService.initSecrets(temp);
        assertTrue((Boolean) init.get("createdExample"));
        assertTrue((Boolean) init.get("updatedGitignore"));
        assertTrue(Files.readString(temp.resolve(".gitignore")).contains("secrets.properties"));

        Map<String, Object> profiles = PropertyCatalogService.profiles(temp);
        assertEquals(1, profiles.get("profileCount"));

        Map<String, Object> effective = PropertyCatalogService.effective(
                temp, "staging", Map.of("targetBrowserName", "edge", "browserStack.accessKey", "secret123"));
        Map<String, Map<String, Object>> effMap = (Map<String, Map<String, Object>>) effective.get("effective");
        assertEquals("edge", effMap.get("targetBrowserName").get("value"));
        assertEquals("***REDACTED***", effMap.get("browserStack.accessKey").get("value"));
    }

    @Test
    @SuppressWarnings("unchecked")
    void validatesCloudMobileMatrixIdempotentSecretsAndEmptyProfiles(@TempDir Path temp) throws Exception {
        assertFalse(PropertyCatalogService.list("web", "headless").isEmpty());
        assertEquals(0, PropertyCatalogService.profiles(temp).get("profileCount"));

        Map<String, Object> validAndroid = PropertyCatalogService.validate(
                temp, null, "android", "browserstack", "Pixel 8", "bs://app-id");
        assertTrue((Boolean) validAndroid.get("passed"));

        Map<String, Object> missingCloudApp = PropertyCatalogService.validate(
                temp, null, "ios", "lambdatest", "iPhone 15", "");
        assertFalse((Boolean) missingCloudApp.get("passed"));
        List<PropertyCatalogService.ValidationFinding> findings =
                (List<PropertyCatalogService.ValidationFinding>) missingCloudApp.get("findings");
        assertTrue(findings.stream().anyMatch(f -> "INVALID_TARGET_COMBINATION".equals(f.code())));

        Path propsDir = Files.createDirectories(temp.resolve("src/test/resources/properties"));
        Files.writeString(propsDir.resolve("bad.properties"),
                """
                        allure.keepLatestReports=notAnInt
                        defaultElementIdentificationTimeout=notANumber
                        appender.console.filter.threshold.level=verbose
                        browserStack.sdk.project=demo
                        capabilities.customFlag=true
                        apiAccessToken=${SECRET_ENV}
                        unknownTypoKey=value
                        """,
                StandardCharsets.UTF_8);
        Path defaultIgnored = Files.createDirectories(propsDir.resolve("default"));
        Files.writeString(defaultIgnored.resolve("ignored.properties"), "targetBrowserName=chrome\n", StandardCharsets.UTF_8);
        Path customSecrets = Files.createDirectories(temp.resolve("src/main/resources"));
        Files.writeString(customSecrets.resolve("custom.properties"), "targetBrowserName=chrome\n", StandardCharsets.UTF_8);
        Files.writeString(customSecrets.resolve("secrets.properties"), "apiAccessToken=localOnly\n", StandardCharsets.UTF_8);

        Map<String, Object> badInt = PropertyCatalogService.validate(temp, null, "web", "remote", null, null);
        assertFalse((Boolean) badInt.get("passed"));
        List<PropertyCatalogService.ValidationFinding> badFindings =
                (List<PropertyCatalogService.ValidationFinding>) badInt.get("findings");
        assertTrue(badFindings.stream().anyMatch(f -> "INVALID_INTEGER_VALUE".equals(f.code())));
        assertTrue(badFindings.stream().anyMatch(f -> "INVALID_NUMBER_VALUE".equals(f.code())));
        assertTrue(badFindings.stream().anyMatch(f -> "UNLISTED_ENUM_VALUE".equals(f.code())));
        assertTrue(badFindings.stream().anyMatch(f -> "UNKNOWN_PROPERTY_KEY".equals(f.code())));
        assertTrue(badFindings.stream().anyMatch(f -> "SECRETS_NOT_GITIGNORED".equals(f.code())));

        Map<String, Object> localAndroidMissingOs = PropertyCatalogService.validate(
                temp, null, "android", "local", "", "");
        assertFalse((Boolean) localAndroidMissingOs.get("passed"));
        Map<String, Object> sauceMissingApp = PropertyCatalogService.validate(
                temp, null, "android", "saucelabs", "Pixel 8", "");
        assertFalse((Boolean) sauceMissingApp.get("passed"));
        assertTrue(PropertyCatalogService.list("Log4j", "threshold").stream()
                .anyMatch(e -> "appender.console.filter.threshold.level".equals(e.key())));
        assertEquals(3, PropertyCatalogService.levenshtein(null, "abc"));
        assertEquals(0, PropertyCatalogService.levenshtein("", null));
        Map<String, Object> defaultEff = PropertyCatalogService.effective(temp, null, null);
        assertTrue((int) defaultEff.get("propertyCount") >= 450);

        Map<String, Object> firstInit = PropertyCatalogService.initSecrets(temp);
        assertTrue((Boolean) firstInit.get("createdExample"));
        assertFalse((Boolean) firstInit.get("createdSecrets"));
        Map<String, Object> secondInit = PropertyCatalogService.initSecrets(temp);
        assertFalse((Boolean) secondInit.get("createdExample"));
    }
}
