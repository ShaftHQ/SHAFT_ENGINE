package com.shaft.commandline.dashboard;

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

        Path propsProfile = repo.resolve("src/test/resources/properties/ci");
        Files.createDirectories(propsProfile);
        Files.writeString(propsProfile.resolve("custom.properties"), "headlessExecution=true", StandardCharsets.UTF_8);

        Path javaDir = repo.resolve("src/test/java/com/example");
        Files.createDirectories(javaDir);
        Files.writeString(javaDir.resolve("LoginTest.java"),
                "package com.example;\nimport org.testng.annotations.Test;\npublic class LoginTest {\n"
                        + "  @Test(groups = {\"smoke\"}) public void loginWorks() {}\n"
                        + "  @Test public void logoutWorks() {}\n}\n",
                StandardCharsets.UTF_8);

        Map<String, Object> cat = new DashboardSuiteCatalog(repo).buildCatalog();
        assertEquals("maven", cat.get("buildTool"));
        assertEquals(1, cat.get("totalSuites"));
        assertEquals(1, cat.get("totalTestClasses"));
        assertEquals(2, cat.get("totalTestMethods"));
        assertEquals(List.of("smoke"), cat.get("groups"));
        assertEquals(List.of("ci"), cat.get("profiles"));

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

        assertFalse(DashboardRunValidator.areCliArgsSafe(List.of("mvn", "-Dtest=Foo;rm -rf /")));
        assertThrows(IllegalArgumentException.class,
                () -> DashboardRunValidator.validateCommandArgs(List.of("mvn", "test|cat")));
    }

    @Test
    void archivesAndPrunesRunsSafely(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path allureDir = repo.resolve("allure-results");
        Files.createDirectories(allureDir);
        Files.writeString(allureDir.resolve("a-result.json"),
                "{\"uuid\":\"a\",\"name\":\"t1\",\"status\":\"passed\"}", StandardCharsets.UTF_8);

        Path archiveRoot = repo.resolve("target/run-archive");
        Files.createDirectories(archiveRoot.resolve("20261201-000000-000-old-web"));
        Files.createDirectories(archiveRoot.resolve("20261202-000000-000-mid-web"));

        DashboardRunArchiver archiver = new DashboardRunArchiver();
        String newest = archiver.archiveRunResults(repo, "smoke", "web", null);
        assertNotNull(newest);

        Map<String, Object> pruned = archiver.pruneArchives(repo, 2);
        assertEquals(2, pruned.get("keptCount"));
        assertEquals(1, pruned.get("deletedCount"));
        assertFalse(Files.exists(archiveRoot.resolve("20261201-000000-000-old-web")));
        assertTrue(Files.isDirectory(archiveRoot.resolve(newest)));

        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeScope("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizePlatform("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeBrowser("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeRunType("UNKNOWN"));
        assertThrows(IllegalArgumentException.class, () -> DashboardRunValidator.normalizeAutoPruneKeep(500));
        assertEquals(0, DashboardRunValidator.normalizeAutoPruneKeep(null));
        assertEquals(5, DashboardRunValidator.normalizeAutoPruneKeep(5));
        assertFalse(DashboardRunValidator.formatCommand(List.of("mvn", "hello world")).isEmpty());

        assertFalse(DashboardRunValidator.resolveMavenExecutable(repo, "linux").isBlank());
        assertFalse(DashboardRunValidator.resolveMavenExecutable(repo, "windows").isBlank());
        assertFalse(DashboardRunValidator.resolveGradleExecutable(repo, "linux").isBlank());
        assertFalse(DashboardRunValidator.resolveGradleExecutable(repo, "windows").isBlank());
        assertEquals(List.of("A", "B"), DashboardRunValidator.extractBatchItems(
                Map.of("batchItems", List.of("A", " ", "A", "B"))));
        assertEquals(7, DashboardJson.intVal("7", 0));
        assertEquals(99L, DashboardJson.longVal("99", 0L));
        assertTrue(DashboardJson.bool(Map.of("k", "true"), "k", false));
        assertEquals(List.of(), DashboardJson.asStringList(null));
        assertEquals(Map.of(), DashboardJson.asObjectMap(null));
    }
}
