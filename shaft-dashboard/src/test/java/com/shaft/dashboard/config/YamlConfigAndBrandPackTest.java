package com.shaft.dashboard.config;

import com.shaft.dashboard.internal.DashboardRunValidator;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class YamlConfigAndBrandPackTest {

    @Test
    void returnsZeroConfigDefaultsWhenYamlAbsent(@TempDir Path repo) {
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repo);
        assertFalse(cfg.presentOnDisk());
        assertEquals(BrandPack.DEFAULT_ACCENT_COLOR, cfg.brand().accentColor());
        assertNull(cfg.brand().logoPath());
        assertTrue(cfg.parameters().isEmpty());
        assertTrue(cfg.taxonomy().isEmpty());
    }

    @Test
    void parsesValidYamlWithBrandTaxonomyParametersClassificationAndHooks(@TempDir Path repo) throws Exception {
        Path assets = Files.createDirectories(repo.resolve("assets"));
        Files.writeString(assets.resolve("logo.svg"), "<svg/>", StandardCharsets.UTF_8);
        Files.writeString(assets.resolve("allure.css"), "body{}", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);

        Files.writeString(repo.resolve("shaft-dashboard.yaml"), """
                version: 1
                project:
                  name: Acme QA
                  buildTool: maven
                  frameworks: [testng, cucumber]
                  platforms: [web, android]
                brand:
                  accentColor: "#1D4ED8"
                  logo: assets/logo.svg
                  allureCss: assets/allure.css
                taxonomy:
                  - id: smoke
                    label: Smoke Suites
                    source: suite-dir
                    path: src/test/resources/suites
                parameters:
                  - key: env
                    label: Environment
                    type: select
                    options: [qa, staging, prod]
                    default: qa
                    injectAs: systemProperty
                    propertyName: targetEnv
                  - key: tag
                    label: Custom Tag
                    type: text
                    default: nightly
                    injectAs: suiteParameter
                    propertyName: suiteTag
                classification:
                  customTagPatterns:
                    - "(JIRA-[0-9]+)"
                hooks:
                  preflight:
                    - id: check-vpn
                      type: http
                      url: http://127.0.0.1:9999/health
                      blockOnFailure: false
                """, StandardCharsets.UTF_8);

        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repo);
        assertTrue(cfg.presentOnDisk());
        assertEquals("Acme QA", cfg.projectName());
        assertEquals("#1D4ED8", cfg.brand().accentColor());
        assertNotNull(cfg.brand().logoPath());
        assertEquals("image/svg+xml", cfg.brand().logoMimeType());
        assertNotNull(cfg.brand().allureCssPath());
        assertEquals(1, cfg.taxonomy().size());
        assertEquals(2, cfg.parameters().size());
        assertEquals(1, cfg.customTagPatterns().size());
        assertEquals(1, cfg.hooks().size());

        Map<String, String> sysProps = cfg.resolveParameterSystemProperties(Map.of("env", "staging"));
        assertEquals("staging", sysProps.get("targetEnv"));
        Map<String, String> suiteParams = cfg.resolveSuiteParameters(Map.of("tag", "smoke"));
        assertEquals("smoke", suiteParams.get("suiteTag"));

        assertThrows(IllegalArgumentException.class,
                () -> cfg.resolveParameterSystemProperties(Map.of("env", "invalid-env")));
        assertThrows(IllegalArgumentException.class,
                () -> cfg.resolveSuiteParameters(Map.of("tag", "bad;rm -rf /")));

        Map<String, Object> publicMap = cfg.toPublicConfigMap();
        assertEquals(true, publicMap.get("configPresent"));
        assertEquals(true, ((Map<?, ?>) publicMap.get("brand")).get("hasLogo"));
    }

    @Test
    void rejectsMalformedColorsPathTraversalSymlinkEscapeAndYamlTags(@TempDir Path repo, @TempDir Path outside)
            throws Exception {
        assertThrows(IllegalArgumentException.class, () -> BrandPack.validateAccentColor("red"));
        assertThrows(IllegalArgumentException.class, () -> new BrandPack("#12345", null, null, null));
        assertThrows(SecurityException.class,
                () -> BrandPack.resolveContainedAsset(repo, "../outside.png", true));
        assertThrows(SecurityException.class,
                () -> BrandPack.resolveContainedAsset(repo, "/etc/passwd", true));

        Path extFile = Files.createDirectories(repo.resolve("assets")).resolve("bad.exe");
        Files.writeString(extFile, "bin", StandardCharsets.UTF_8);
        assertThrows(IllegalArgumentException.class,
                () -> BrandPack.resolveContainedAsset(repo, "assets/bad.exe", true));

        Path outsideLogo = outside.resolve("secret.png");
        Files.writeString(outsideLogo, "png", StandardCharsets.UTF_8);
        try {
            Files.createSymbolicLink(repo.resolve("assets/esc.png"), outsideLogo);
            assertThrows(SecurityException.class,
                    () -> BrandPack.resolveContainedAsset(repo, "assets/esc.png", true));
        } catch (UnsupportedOperationException | SecurityException ignored) {
            // Symlink creation restricted on some filesystems.
        }

        // SnakeYAML SafeConstructor blocks arbitrary Java gadget tags
        assertThrows(RuntimeException.class, () -> YamlConfigLoader.parseStrict(repo,
                "!!javax.script.ScriptEngineManager [!!java.net.URLClassLoader [[!!java.net.URL [\"http://127.0.0.1\"]]]]"));

        // Invalid command hook shell/metachar rejected in strict parse
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, """
                version: 1
                hooks:
                  preflight:
                    - id: bad-cmd
                      type: command
                      argv: ["sh", "-c", "rm -rf /; echo hi"]
                """));

        // loadOrDefault falls back gracefully with warning when YAML on disk is broken
        Files.writeString(repo.resolve("shaft-dashboard.yaml"), "brand:\n  accentColor: not-hex\n", StandardCharsets.UTF_8);
        ShaftDashboardConfig fallback = YamlConfigLoader.loadOrDefault(repo);
        assertEquals(BrandPack.DEFAULT_ACCENT_COLOR, fallback.brand().accentColor());
        assertFalse(fallback.configWarnings().isEmpty());
        assertTrue(DashboardRunValidator.SAFE_CLI_ARG.matcher("qa-env_1").matches());

        // Empty YAML returns defaults; invalid root / taxonomy / parameter / pattern rejected in strict mode
        assertFalse(YamlConfigLoader.parseStrict(repo, "").presentOnDisk());
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, "- list-root"));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, """
                version: 1
                taxonomy:
                  - id: bad
                    source: unknown-source
                """));
        assertThrows(SecurityException.class, () -> YamlConfigLoader.parseStrict(repo, """
                version: 1
                taxonomy:
                  - id: escape
                    source: suite-dir
                    path: ../outside
                """));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, """
                version: 1
                parameters:
                  - key: bad
                    type: unknown-type
                """));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, """
                version: 1
                classification:
                  customTagPatterns:
                    - "[unclosed"
                """));

        // Lenient YAML loading skips malformed entries cleanly while recording warnings
        Files.writeString(repo.resolve("shaft-dashboard.yaml"), """
                version: 2
                project:
                  buildTool: unknown
                  frameworks: auto
                  platforms: auto
                taxonomy:
                  - id: good
                    source: tag-prefix
                  - id: bad
                    source: nope
                parameters:
                  - key: bad
                    type: bogus
                classification:
                  customTagPatterns:
                    - "[broken"
                hooks:
                  preflight:
                    - id: "bad;hook"
                      type: http
                """, StandardCharsets.UTF_8);
        ShaftDashboardConfig lenient = YamlConfigLoader.loadOrDefault(repo);
        assertEquals("auto", lenient.buildTool());
        assertEquals(1, lenient.taxonomy().size());
        assertTrue(lenient.configWarnings().size() >= 4);

        // Broken YAML syntax triggers loadOrDefault catch fallback with warning
        Files.writeString(repo.resolve("shaft-dashboard.yaml"), ":\n  - [unclosed", StandardCharsets.UTF_8);
        ShaftDashboardConfig syntaxFallback = YamlConfigLoader.loadOrDefault(repo);
        assertFalse(syntaxFallback.configWarnings().isEmpty());

        // Strict parse with argv hook, clamped timeout, feature-dir & tag-prefix taxonomy
        ShaftDashboardConfig strictFull = YamlConfigLoader.parseStrict(repo, """
                version: 1
                project:
                  name: "  "
                  frameworks: [testng]
                  platforms: [web]
                  siblingRepos:
                    - ../api-suite
                taxonomy:
                  - id: feat
                    source: feature-dir
                    path: src/test/resources/features
                  - id: tag
                    source: tag-prefix
                    path: "@smoke"
                hooks:
                  preflight:
                    - id: hook-1
                      type: command
                      argv: ["java", "-version"]
                      timeoutSeconds: 999
                      severity: error
                    - id: hook-2
                      type: http-session-refresh
                      url: "https://auth.example.com/session"
                      activeField: sessionState
                      tokenField: access_token
                """);
        assertEquals(2, strictFull.taxonomy().size());
        assertEquals(60, strictFull.hooks().getFirst().timeoutSeconds());
        assertEquals("sessionState", strictFull.hooks().get(1).options().get("activeField"));
        assertEquals(List.of("../api-suite"), strictFull.siblingRepos());
        ShaftDashboardConfig.HookConfig compatHook = new ShaftDashboardConfig.HookConfig(
                "compat", "http", "https://example.com", List.of(), 5, "warn");
        assertTrue(compatHook.options().isEmpty());

        // Empty YAML -> defaults; scalar root & invalid strict entries throw
        assertFalse(YamlConfigLoader.parseStrict(repo, "").presentOnDisk());
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo, "just-a-string"));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo,
                "brand:\n  accentColor: not-hex\n"));
        assertThrows(SecurityException.class, () -> YamlConfigLoader.parseStrict(repo,
                "brand:\n  logo: ../../etc/passwd\n"));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo,
                "taxonomy:\n  - id: bad\n    source: nope\n"));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo,
                "parameters:\n  - key: bad\n    type: invalid\n"));
        assertThrows(IllegalArgumentException.class, () -> YamlConfigLoader.parseStrict(repo,
                "classification:\n  customTagPatterns:\n    - \"[unclosed\"\n"));
    }
}
