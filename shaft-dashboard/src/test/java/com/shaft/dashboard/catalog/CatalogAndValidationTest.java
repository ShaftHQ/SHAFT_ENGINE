package com.shaft.dashboard.catalog;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CatalogAndValidationTest {

    @Test
    void discoversTestNgJUnit5CucumberFeaturesGroupConstantsAndTransientSuiteXml(@TempDir Path repo, @TempDir Path scratch)
            throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path suitesDir = Files.createDirectories(repo.resolve("src/test/resources/suites"));
        Files.writeString(suitesDir.resolve("regression.xml"), """
                <suite name="Regression Suite">
                  <test name="Web"><groups><run><include name="smoke"/></run></groups></test>
                </suite>
                """, StandardCharsets.UTF_8);

        Path featuresDir = Files.createDirectories(repo.resolve("src/test/resources/features"));
        Files.writeString(featuresDir.resolve("checkout.feature"), """
                @e2e @checkout
                Feature: Checkout Flow
                  @happy
                  Scenario: Complete order
                    Given a cart
                """, StandardCharsets.UTF_8);

        Path javaDir = Files.createDirectories(repo.resolve("src/test/java/com/example"));
        Files.writeString(javaDir.resolve("TestGroups.java"), """
                package com.example;
                public interface TestGroups {
                    String SANITY = "sanity";
                }
                """, StandardCharsets.UTF_8);
        String annTest = "@" + "Test";
        Files.writeString(javaDir.resolve("LoginTest.java"),
                "package com.example;\nimport org.testng.annotations.Test;\npublic class LoginTest {\n"
                        + "  " + annTest + "(groups = {\"smoke\", TestGroups.SANITY})\n"
                        + "  public void loginWorks() {}\n}\n",
                StandardCharsets.UTF_8);
        Files.writeString(javaDir.resolve("FastJunitTest.java"),
                "package com.example;\nimport org.junit.jupiter.api.Tag;\nimport org.junit.jupiter.api.Test;\n"
                        + "@Tag(\"fast\")\npublic class FastJunitTest {\n"
                        + "  " + annTest + " @Tag(\"api\")\n  void fastCall() {}\n}\n",
                StandardCharsets.UTF_8);

        Path propsProfile = Files.createDirectories(repo.resolve("src/test/resources/properties/ci"));
        Files.writeString(propsProfile.resolve("custom.properties"), "headlessExecution=true", StandardCharsets.UTF_8);

        Map<String, Object> cat = new SuiteCatalog(repo).buildCatalog();
        assertEquals("maven", cat.get("buildTool"));
        assertEquals(1, cat.get("totalSuites"));
        assertEquals(1, cat.get("totalFeatures"));
        assertEquals(2, cat.get("totalTestClasses"));
        List<?> groups = (List<?>) cat.get("groups");
        assertTrue(groups.containsAll(List.of("smoke", "fast", "api", "@e2e", "@checkout", "@happy", "sanity")));

        // Transient suite XML builder writes strictly under target/shaft-dashboard/suites/
        String relSuite = TransientSuiteXmlBuilder.writeTransientSuite(
                repo, "Selected Groups", List.of("smoke", "sanity"), List.of(), Map.of("targetEnv", "qa"));
        assertTrue(relSuite.startsWith("target/shaft-dashboard/suites/"));
        String xmlText = Files.readString(repo.resolve(relSuite), StandardCharsets.UTF_8);
        assertTrue(xmlText.contains("<include name=\"smoke\"/>"));
        assertTrue(xmlText.contains("<parameter name=\"targetEnv\" value=\"qa\"/>"));
        assertThrows(IllegalArgumentException.class,
                () -> TransientSuiteXmlBuilder.writeTransientSuite(repo, "Bad", List.of("bad group!"), List.of(), Map.of()));

        // Validator + Json checks
        assertEquals("none", DashboardRunValidator.detectBuildTool(scratch.resolve("missing-repo")));
        assertFalse(DashboardRunValidator.areCliArgsSafe(List.of("mvn", "-Dtest=Foo;rm -rf /")));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of("mvn", "test|cat")));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of()));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeScope("UNKNOWN"));
        assertEquals("all", DashboardRunValidator.normalizeScope(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizePlatform("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeBrowser("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeRunType("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeTarget("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep(500));
        assertEquals(List.of("X"), DashboardRunValidator.extractBatchItems(
                Map.of("batchItems", Arrays.asList(null, "../bad", "X"))));

        assertEquals(Map.of(), DashboardJson.parseObject("  "));
        assertThrows(IllegalArgumentException.class, () -> DashboardJson.parseObject("{bad"));
        assertNotNull(DashboardJson.pretty(Map.of("a", 1)));
        assertTrue(DashboardJson.bool(Map.of("b", "true"), "b", false));
        assertFalse(DashboardJson.bool(Map.of("b", "false"), "b", true));
        assertTrue(DashboardJson.bool(Map.of("b", "maybe"), "b", true));
        assertFalse(DashboardJson.bool(null, "b", false));
        assertEquals(7, DashboardJson.intVal("bad", 7));
        assertEquals(9L, DashboardJson.longVal("bad", 9L));
        assertTrue(DashboardJson.asObjectMap("not-map").isEmpty());
        assertTrue(DashboardJson.asStringMap("not-map").isEmpty());
        assertTrue(DashboardJson.asStringList("not-list").isEmpty());

        // Build-tool & validator edge branches
        Path gradleDir = Files.createDirectories(scratch.resolve("gradle-proj"));
        Files.writeString(gradleDir.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);
        assertEquals("gradle", DashboardRunValidator.detectBuildTool(gradleDir));
        assertTrue(DashboardRunValidator.resolveGradleExecutable(gradleDir, "linux").endsWith("gradlew"));
        assertFalse(DashboardRunValidator.resolveGradleExecutable(scratch.resolve("no-grad"), "windows").isEmpty());
        assertFalse(DashboardRunValidator.resolveMavenExecutable(scratch.resolve("no-mvn"), "linux").isEmpty());
        assertFalse(DashboardRunValidator.resolveMavenExecutable(scratch.resolve("no-mvn"), "windows").isEmpty());

        assertEquals(5, DashboardRunValidator.normalizeAutoPruneKeep("5"));
        assertEquals(0, DashboardRunValidator.normalizeAutoPruneKeep("  "));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep("abc"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep(-1));
        assertTrue(DashboardRunValidator.areCliArgsSafe(List.of()));
        assertFalse(DashboardRunValidator.formatCommand(List.of("mvn", "test", "-Dmsg=a b")).isEmpty());

        // #8416: Windows wrapper paths (drive colon, backslash, 8.3 ~ short name, spaces) at argv[0]
        String winRunnerWrapper = "C:\\Users\\RUNNER~1\\AppData\\Local\\Temp\\demo repo\\mvnw.cmd";
        assertTrue(DashboardRunValidator.isSafeExecutablePath(winRunnerWrapper));
        assertTrue(DashboardRunValidator.isSafeExecutablePath("C:\\Program Files (x86)\\Maven\\bin\\mvn.cmd"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath(null));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("   "));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("C:\\repo\\..\\mvnw.cmd"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("\\\\server\\share\\mvnw.cmd"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("//server/share/mvnw"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvn:bad"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("C:mvnw.cmd"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("C:\\repo\\a:b\\mvnw.cmd"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvn&whoami"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvn|cat"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvn;id"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvn$HOME"));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("\"mvnw.cmd\""));
        assertFalse(DashboardRunValidator.isSafeExecutablePath("mvnw.cmd\necho"));
        assertTrue(DashboardRunValidator.areCliArgsSafe(List.of(winRunnerWrapper, "-B", "-ntp", "test")));
        assertEquals(winRunnerWrapper,
                DashboardRunValidator.validateCommandArgs(List.of(winRunnerWrapper, "-B", "test")).get(0));
        assertFalse(DashboardRunValidator.areCliArgsSafe(List.of("mvn&whoami", "test")));
        assertFalse(DashboardRunValidator.areCliArgsSafe(List.of("mvn", winRunnerWrapper)));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of("C:\\repo\\mvnw.cmd&calc", "test")));

        // Custom YAML taxonomy scopes (suite-dir, feature-dir, tag-prefix)
        Files.writeString(repo.resolve("shaft-dashboard.yaml"), """
                version: 1
                taxonomy:
                  - id: smokeSuites
                    label: Smoke XMLs
                    source: suite-dir
                    path: src/test/resources/suites
                  - id: checkoutFeat
                    label: Checkout Specs
                    source: feature-dir
                    path: src/test/resources/features
                  - id: e2eTags
                    label: E2E Tags
                    source: tag-prefix
                    path: "@e2e"
                """, StandardCharsets.UTF_8);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> customScopes = (List<Map<String, Object>>) new SuiteCatalog(repo).buildCatalog().get("scopes");
        assertTrue(customScopes.stream().anyMatch(s -> String.valueOf(s.get("label")).contains("Smoke XMLs")));

        // GroupConstantCatalogAdapter constant resolution + XML metadata + XXE-hardened transformExistingSuite
        Files.writeString(javaDir.resolve("GroupTags.java"), """
                package com.example;
                public final class GroupTags {
                    public static final String REGRESSION = "nightly-reg";
                    public static final String SMOKE_TAG = "smoke-const";
                }
                """, StandardCharsets.UTF_8);
        String testAnno = "@" + "Test";
        Files.writeString(javaDir.resolve("ConstTaggedTest.java"),
                "package com.example;\n"
                        + "import org.testng.annotations.Test;\n"
                        + "import org.junit.jupiter.api.Tag;\n"
                        + "public class ConstTaggedTest {\n"
                        + "    " + testAnno + "(groups = {GroupTags.REGRESSION})\n"
                        + "    @Tag(GroupTags.SMOKE_TAG)\n"
                        + "    public void checkConst() {}\n"
                        + "}\n",
                StandardCharsets.UTF_8);
        Files.writeString(suitesDir.resolve("meta.xml"), """
                <!DOCTYPE suite SYSTEM "https://testng.org/testng-1.0.dtd">
                <!-- Plan: Nightly Smoke -->
                <!-- Category: Core -->
                <suite name="MetaSuite">
                  <parameter name="browser" value="chrome"/>
                  <test name="Smoke">
                    <groups><run><include name="smoke"/></run></groups>
                  </test>
                </suite>
                """, StandardCharsets.UTF_8);
        Map<String, Object> enrichedCat = new SuiteCatalog(repo).buildCatalog();
        List<?> enrichedGroups = (List<?>) enrichedCat.get("groups");
        assertTrue(enrichedGroups.containsAll(List.of("nightly-reg", "smoke-const")));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> suitesList = (List<Map<String, Object>>) enrichedCat.get("suites");
        assertTrue(suitesList.stream().anyMatch(s -> "Core".equals(s.get("category"))));

        String txPath = TransientSuiteXmlBuilder.transformExistingSuite(
                repo, "src/test/resources/suites/meta.xml", Map.of("browser", "firefox", "env", "staging"));
        String txXml = Files.readString(repo.resolve(txPath), StandardCharsets.UTF_8);
        assertTrue(txXml.contains("value=\"firefox\""));
        assertTrue(txXml.contains("name=\"env\" value=\"staging\""));
    }

    @Test
    void rendersTransientSuiteWithClassesMethodsAndValidationErrors() {
        String xml = TransientSuiteXmlBuilder.renderXml(
                "ClassesAndMethods",
                List.of(),
                List.of("com.example.LoginTest", "com.example.OtherTest"),
                List.of("loginWorks"),
                Map.of());
        assertTrue(xml.contains("<class name=\"com.example.LoginTest\">"));
        assertTrue(xml.contains("<include name=\"loginWorks\"/>"));
        assertTrue(xml.contains("<class name=\"com.example.OtherTest\"/>"));

        assertThrows(IllegalArgumentException.class, () -> TransientSuiteXmlBuilder.renderXml(
                "BadClass", List.of(), List.of("bad class!"), List.of(), Map.of()));
        assertThrows(IllegalArgumentException.class, () -> TransientSuiteXmlBuilder.renderXml(
                "BadMethod", List.of(), List.of("com.example.LoginTest"), List.of("bad method!"), Map.of()));
    }
}
