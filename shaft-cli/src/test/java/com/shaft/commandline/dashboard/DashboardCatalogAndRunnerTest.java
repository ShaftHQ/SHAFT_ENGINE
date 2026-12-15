package com.shaft.commandline.dashboard;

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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardCatalogAndRunnerTest {

    @Test
    void scansMavenSuitesClassesGroupsAndPropertiesDynamically(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path suitesDir = repo.resolve("src/test/resources/suites");
        Files.createDirectories(suitesDir);
        String suiteXml = String.join("\n",
                "<suite name=\"Regression Suite\">",
                "  <test name=\"Web\">",
                "    <groups><run><include name=\"smoke\"/></run></groups>",
                "  </test>",
                "</suite>");
        Files.writeString(suitesDir.resolve("regression.xml"), suiteXml, StandardCharsets.UTF_8);
        Files.writeString(suitesDir.resolve("not-a-suite.xml"), "<config/>", StandardCharsets.UTF_8);
        Files.writeString(suitesDir.resolve("class-suite.xml"), """
                <suite name="ByClass">
                  <test name="T">
                    <classes>
                      <class name="com.example.LoginTest"/>
                    </classes>
                  </test>
                </suite>
                """, StandardCharsets.UTF_8);

        Path propsProfile = repo.resolve("src/test/resources/properties/ci");
        Files.createDirectories(propsProfile);
        Files.writeString(propsProfile.resolve("custom.properties"), "headlessExecution=true", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("src/test/resources/properties/app.properties"),
                "browser=chrome", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo off\r\n", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);

        Path javaDir = repo.resolve("src/test/java/com/example");
        Files.createDirectories(javaDir);
        Files.writeString(javaDir.resolve("Empty.java"), "", StandardCharsets.UTF_8);
        Files.writeString(javaDir.resolve("Helper.java"), "package com.example; public class Helper {}", StandardCharsets.UTF_8);
        Files.writeString(javaDir.resolve("LoginTest.java"),
                "package com.example;\nimport org.testng.annotations.Test;\npublic class LoginTest {\n"
                        + "  @Test(groups = {\"smoke\"}) public void loginWorks() {}\n"
                        + "  @Test public void logoutWorks() {}\n}\n",
                StandardCharsets.UTF_8);
        Files.writeString(javaDir.resolve("FastJunitTest.java"),
                "package com.example;\nimport org.junit.jupiter.api.Tag;\nimport org.junit.jupiter.api.Test;\n"
                        + "@Tag(\"fast\") public class FastJunitTest {\n"
                        + "  @Test @Tag(\"api\") void fastCall() {}\n}\n",
                StandardCharsets.UTF_8);
        Path featuresDir = repo.resolve("src/test/resources/features");
        Files.createDirectories(featuresDir);
        Files.writeString(featuresDir.resolve("login.feature"), "Feature: Login\n  Scenario: Ok\n", StandardCharsets.UTF_8);

        Map<String, Object> cat = new DashboardSuiteCatalog(repo).buildCatalog();
        assertEquals("maven", cat.get("buildTool"));
        assertEquals(2, cat.get("totalSuites"));
        assertEquals(2, cat.get("totalTestClasses"));
        assertEquals(3, cat.get("totalTestMethods"));
        assertTrue(((List<?>) cat.get("groups")).containsAll(List.of("smoke", "fast", "api")));
        assertEquals(List.of("ci"), cat.get("profiles"));
        assertFalse(((List<?>) cat.get("propertyFiles")).isEmpty());

        DashboardTestRunner runner = new DashboardTestRunner(repo, new DashboardProcessStreamer(repo));
        Map<String, Object> suitePreview = runner.preview(Map.of(
                "testScope", "suite",
                "scopeId", "src/test/resources/suites/regression.xml",
                "browser", "chrome",
                "headless", true,
                "profile", "ci"));
        assertTrue(Boolean.TRUE.equals(suitePreview.get("suiteValid")));
        String cmd = String.valueOf(suitePreview.get("commandPreview"));
        assertTrue(cmd.contains("-Dsurefire.suiteXmlFiles=src/test/resources/suites/regression.xml"));
        assertTrue(cmd.contains("-DtargetBrowserName=chrome"));
        assertTrue(cmd.contains("-DpropertiesFolderPath=src/test/resources/properties/ci"));

        Map<String, Object> classPreview = runner.preview(Map.of(
                "testScope", "class",
                "customClass", "com.example.LoginTest",
                "customMethod", "loginWorks"));
        assertTrue(Boolean.TRUE.equals(classPreview.get("suiteValid")));
        assertTrue(String.valueOf(classPreview.get("commandPreview"))
                .contains("-Dtest=com.example.LoginTest#loginWorks"));

        // Additional scope & validation previews (group, failed, all, empty repo, main properties)
        Path mainProps = repo.resolve("src/main/resources/properties/staging");
        Files.createDirectories(mainProps);
        Files.writeString(mainProps.resolve("custom.properties"), "headlessExecution=true", StandardCharsets.UTF_8);
        Map<String, Object> groupPreview = runner.preview(Map.of(
                "testScope", "group",
                "scopeId", "smoke",
                "headless", false,
                "profile", "staging"));
        assertTrue(Boolean.TRUE.equals(groupPreview.get("suiteValid")));
        assertTrue(String.valueOf(groupPreview.get("commandPreview")).contains("-Dgroups=smoke"));
        assertTrue(String.valueOf(groupPreview.get("commandPreview"))
                .contains("-DpropertiesFolderPath=src/main/resources/properties/staging"));

        Map<String, Object> badSuite = runner.preview(Map.of("testScope", "suite", "scopeId", "missing.xml"));
        assertFalse(Boolean.TRUE.equals(badSuite.get("suiteValid")));
        Map<String, Object> badClass = runner.preview(Map.of("testScope", "class", "customClass", " "));
        assertFalse(Boolean.TRUE.equals(badClass.get("suiteValid")));
        Map<String, Object> badMethod = runner.preview(
                Map.of("testScope", "class", "customClass", "com.example.A", "customMethod", "bad method!"));
        assertFalse(Boolean.TRUE.equals(badMethod.get("suiteValid")));
        Map<String, Object> badGroup = runner.preview(Map.of("testScope", "group", "scopeId", "bad group!"));
        assertFalse(Boolean.TRUE.equals(badGroup.get("suiteValid")));
        assertFalse(Boolean.TRUE.equals(runner.preview(Map.of("testScope", "failed")).get("suiteValid")));
        assertFalse(Boolean.TRUE.equals(runner.preview(null).get("headless")) == false);
    }

    @Test
    void detectsGradleRepoAndRejectsUnsafeCliArgs(@TempDir Path gradleRepo) throws Exception {
        Files.writeString(gradleRepo.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        DashboardTestRunner runner = new DashboardTestRunner(gradleRepo, new DashboardProcessStreamer(gradleRepo));
        Map<String, Object> preview = runner.preview(Map.of(
                "testScope", "class",
                "customClass", "com.example.ApiTest",
                "customMethod", "checksHealth"));
        assertEquals("gradle", preview.get("buildTool"));
        assertTrue(String.valueOf(preview.get("commandPreview")).contains("--tests com.example.ApiTest.checksHealth"));
        assertTrue(String.valueOf(runner.preview(Map.of("testScope", "group", "scopeId", "smoke")).get("commandPreview"))
                .contains("-Dgroups=smoke"));
        assertFalse(Boolean.TRUE.equals(
                runner.preview(Map.of("testScope", "suite", "scopeId", "x.xml")).get("suiteValid")));

        assertEquals("none", DashboardRunValidator.detectBuildTool(gradleRepo.getParent().resolve("nonexistent-repo")));
        assertFalse(DashboardRunValidator.areCliArgsSafe(List.of("mvn", "-Dtest=Foo;rm -rf /")));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of("mvn", "test|cat")));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of()));
    }

    @Test
    void archivesAndPrunesRunsSafely(@TempDir Path repo, @TempDir Path scratch) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path allureDir = repo.resolve("allure-results");
        Files.createDirectories(allureDir);
        Files.writeString(allureDir.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"t1\",\"status\":\"passed\"}", StandardCharsets.UTF_8);

        Path archiveRoot = repo.resolve("target/run-archive");
        Files.createDirectories(archiveRoot.resolve("20261201-000000-000-old-web"));
        Files.createDirectories(archiveRoot.resolve("20261202-000000-000-mid-web"));
        Files.createDirectories(allureDir.resolve("nested"));
        Files.writeString(allureDir.resolve("nested/extra.txt"), "nested", StandardCharsets.UTF_8);
        Path sfDir = Files.createDirectories(repo.resolve("target/surefire-reports"));
        Files.writeString(sfDir.resolve("TEST-demo.SampleTest.xml"), "<testsuite name=\"S\" tests=\"1\"/>", StandardCharsets.UTF_8);

        DashboardRunArchiver archiver = new DashboardRunArchiver();
        String newest = archiver.archiveRunResults(repo, "smoke", "web", s -> { });
        assertNotNull(newest);
        String second = archiver.archiveRunResults(repo, "smoke", "web", null);
        assertNotNull(second);
        assertNull(archiver.archiveRunResults(repo.resolve("empty-sub"), "", "", null));

        Map<String, Object> pruned = archiver.pruneArchives(repo, 2);
        assertEquals(2, pruned.get("keptCount"));
        assertEquals(2, pruned.get("deletedCount"));
        assertFalse(Files.exists(archiveRoot.resolve("20261201-000000-000-old-web")));
        assertTrue(Files.isDirectory(archiveRoot.resolve(newest)));

        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeScope("UNKNOWN"));
        assertEquals("all", DashboardRunValidator.normalizeScope(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizePlatform("UNKNOWN"));
        assertEquals("web", DashboardRunValidator.normalizePlatform(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeBrowser("UNKNOWN"));
        assertEquals("", DashboardRunValidator.normalizeBrowser(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeRunType("UNKNOWN"));
        assertEquals("immediate", DashboardRunValidator.normalizeRunType(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep(500));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep(-1));
        assertEquals(0, DashboardRunValidator.normalizeAutoPruneKeep(null));
        assertEquals(5, DashboardRunValidator.normalizeAutoPruneKeep(5));
        assertEquals(12, DashboardRunValidator.normalizeAutoPruneKeep("12"));
        assertEquals(List.of("X"), DashboardRunValidator.extractBatchItems(
                Map.of("batchItems", Arrays.asList(null, "../bad", "X"))));

        Path gwRepo = Files.createDirectories(scratch.resolve("gw-repo"));
        Files.writeString(gwRepo.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);
        Files.writeString(gwRepo.resolve("gradlew.bat"), "@echo off\r\n", StandardCharsets.UTF_8);
        assertEquals("gradle", DashboardRunValidator.detectBuildTool(gwRepo));
        assertTrue(DashboardRunValidator.resolveGradleExecutable(gwRepo, "linux").endsWith("gradlew"));
        assertTrue(DashboardRunValidator.resolveGradleExecutable(gwRepo, "windows").endsWith("gradlew.bat"));

        // Special characters in scopeTag/platform + Surefire-only archiver
        assertNotNull(archiver.archiveRunResults(repo, "!!!", "!!!", null));
        Path sfOnlyArch = Files.createDirectories(scratch.resolve("sf-arch-repo"));
        Files.createDirectories(sfOnlyArch.resolve("target/surefire-reports"));
        Files.writeString(sfOnlyArch.resolve("target/surefire-reports/TEST-a.xml"), "<testsuite/>", StandardCharsets.UTF_8);
        assertNotNull(archiver.archiveRunResults(sfOnlyArch, "smoke", "api", null));
        assertFalse(DashboardRunValidator.formatCommand(List.of("mvn", "hello world")).isEmpty());

        assertFalse(DashboardRunValidator.resolveMavenExecutable(repo, "linux").isBlank());
        assertFalse(DashboardRunValidator.resolveMavenExecutable(repo, "windows").isBlank());
        assertFalse(DashboardRunValidator.resolveGradleExecutable(repo, "linux").isBlank());
        assertFalse(DashboardRunValidator.resolveGradleExecutable(repo, "windows").isBlank());
        assertEquals(List.of("A", "B"), DashboardRunValidator.extractBatchItems(
                Map.of("batchItems", List.of("A", " ", "A", "B"))));
        assertEquals(List.of(), DashboardRunValidator.extractBatchItems(null));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep("bad"));
        assertEquals(0, DashboardRunValidator.normalizeAutoPruneKeep(" "));

        // DashboardJson branches
        assertEquals(Map.of(), DashboardJson.parseObject("  "));
        assertThrows(IllegalArgumentException.class, () -> DashboardJson.parseObject("{bad"));
        assertEquals("fallback", DashboardJson.str(null, "k", "fallback"));
        assertTrue(DashboardJson.bool(null, "k", true));
        assertFalse(DashboardJson.bool(Map.of("k", "false"), "k", true));
        assertTrue(DashboardJson.bool(Map.of("k", "other"), "k", true));
        assertEquals(7, DashboardJson.intVal("7", 0));
        assertEquals(5, DashboardJson.intVal("bad", 5));
        assertEquals(5, DashboardJson.intVal(Boolean.TRUE, 5));
        assertEquals(99L, DashboardJson.longVal("99", 0L));
        assertEquals(3L, DashboardJson.longVal("bad", 3L));
        assertEquals(3L, DashboardJson.longVal(Boolean.TRUE, 3L));
        assertEquals(Map.of("a", "b"), DashboardJson.asStringMap(Map.of("a", "b")));
        assertEquals(Map.of(), DashboardJson.asStringMap(null));
        assertEquals(List.of(), DashboardJson.asStringList(null));
        assertEquals(List.of("a"), DashboardJson.asStringList(List.of(" a ", " ")));
        assertEquals(Map.of(), DashboardJson.asObjectMap(null));
        assertThrows(IllegalArgumentException.class, () -> archiver.pruneArchives(repo, 0));
    }
}
