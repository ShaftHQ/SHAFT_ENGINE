package com.shaft.dashboard.ci;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.ScheduleManager;
import com.shaft.dashboard.secrets.SecretsStore;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.yaml.snakeyaml.LoaderOptions;
import org.yaml.snakeyaml.Yaml;
import org.yaml.snakeyaml.constructor.SafeConstructor;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CiExportersTest {

    private static final Pattern LITERAL_SECRET_REGEX = Pattern.compile(
            "(?i)(super-secret-value|bs-secret-token|smtp-pass-987)");

    @Test
    void exportsSyntaxValidZeroSecretWorkflowsForAllProviders(@TempDir Path temp) throws Exception {
        Path mavenRepo = Files.createDirectories(temp.resolve("maven-proj"));
        Files.writeString(mavenRepo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Files.writeString(mavenRepo.resolve("mvnw"), "#!/bin/sh\nexit 0\n", StandardCharsets.UTF_8);

        SecretsStore secrets = new SecretsStore(mavenRepo);
        secrets.updateSecrets(Map.of(
                "BROWSERSTACK_ACCESS_KEY", "bs-secret-token",
                "SMTP_PASSWORD", "smtp-pass-987"));

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(mavenRepo);
        TestRunner runner = new TestRunner(mavenRepo, streamer, new ResultInspector(mavenRepo), secrets);
        ScheduleManager mgr = new ScheduleManager(mavenRepo, runner, streamer, new ResultInspector(mavenRepo));

        Map<String, Object> saved = mgr.upsertSchedule(Map.of(
                "id", "nightly-web",
                "name", "Nightly Web Gate",
                "scheduleType", "nightly",
                "timeOfDay", "02:30",
                "runConfig", Map.of("testScope", "all", "targetPlatform", "web", "autoAllure", true)));
        assertTrue(Boolean.TRUE.equals(saved.get("saved")));

        assertEquals(5, CiExporters.listProviders().size());
        assertThrows(IllegalArgumentException.class, () -> CiExporters.requireProvider("bitbucket"));

        Yaml yaml = new Yaml(new SafeConstructor(new LoaderOptions()));

        // GitHub Actions
        Map<String, Object> gh = mgr.exportCiSchedule("nightly-web", "github", secrets);
        assertEquals(".github/workflows/shaft-pipeline-nightly-web.yml", gh.get("fileName"));
        String ghContent = String.valueOf(gh.get("content"));
        assertTrue(yaml.load(ghContent) instanceof Map<?, ?>);
        assertTrue(ghContent.contains("${{ secrets.BROWSERSTACK_ACCESS_KEY }}"));
        assertTrue(ghContent.contains("${{ secrets.SMTP_PASSWORD }}"));
        assertTrue(ghContent.contains("@3d3c42e5aac5ba805825da76410c181273ba90b1"));
        assertFalse(LITERAL_SECRET_REGEX.matcher(ghContent).find());
        assertEquals(true, gh.get("zeroLiteralSecrets"));

        // Azure DevOps
        Map<String, Object> az = mgr.exportCiSchedule("nightly-web", "azure", secrets);
        assertEquals("azure-pipelines-nightly-web.yml", az.get("fileName"));
        String azContent = String.valueOf(az.get("content"));
        assertTrue(yaml.load(azContent) instanceof Map<?, ?>);
        assertTrue(azContent.contains("- group: shaft-dashboard-secrets"));
        assertTrue(azContent.contains("$(BROWSERSTACK_ACCESS_KEY)"));
        assertTrue(azContent.contains("$(SMTP_PASSWORD)"));
        assertFalse(LITERAL_SECRET_REGEX.matcher(azContent).find());
        assertEquals(true, az.get("zeroLiteralSecrets"));

        // GitLab CI
        Map<String, Object> gl = mgr.exportCiSchedule("nightly-web", "gitlab", secrets);
        assertEquals(".gitlab-ci-shaft-nightly-web.yml", gl.get("fileName"));
        String glContent = String.valueOf(gl.get("content"));
        assertTrue(yaml.load(glContent) instanceof Map<?, ?>);
        assertTrue(glContent.contains("$BROWSERSTACK_ACCESS_KEY"));
        assertTrue(glContent.contains("$SMTP_PASSWORD"));
        assertFalse(LITERAL_SECRET_REGEX.matcher(glContent).find());
        assertEquals(true, gl.get("zeroLiteralSecrets"));

        // Jenkinsfile
        Map<String, Object> jk = mgr.exportCiSchedule("nightly-web", "jenkins", secrets);
        assertEquals("Jenkinsfile.shaft-nightly-web", jk.get("fileName"));
        String jkContent = String.valueOf(jk.get("content"));
        JenkinsfileExporter.verifyBalancedDeclarativeBlocks(jkContent);
        assertTrue(jkContent.contains("credentials('shaft-browserstack-access-key')"));
        assertTrue(jkContent.contains("credentials('shaft-smtp-password')"));
        assertFalse(LITERAL_SECRET_REGEX.matcher(jkContent).find());
        assertEquals(true, jk.get("zeroLiteralSecrets"));

        // OS Exporter via CiExporter SPI
        Map<String, Object> os = mgr.exportCiSchedule("nightly-web", "os", secrets);
        assertNotNull(os.get("metadata"));
        assertTrue(String.valueOf(os.get("content")).contains("shaft-cli dashboard"));

        // Gradle + iOS/Desktop platform branches + fallback secret placeholders
        Path gradleRepo = Files.createDirectories(temp.resolve("gradle-proj"));
        Files.writeString(gradleRepo.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        Files.writeString(gradleRepo.resolve("gradlew"), "#!/bin/sh\nexit 0\n", StandardCharsets.UTF_8);
        CiExporter.ExportRequest desktopReq = new CiExporter.ExportRequest(
                gradleRepo,
                "desk-1",
                Map.of("name", "Desktop Suite", "effectiveCron", "0 4 * * *",
                        "runConfig", Map.of("targetPlatform", "desktop")),
                Map.of("buildTool", "gradle", "cmdArgs", List.of("./gradlew", "test")),
                List.of("MON"),
                java.util.Set.of());
        String desktopJenkins = new JenkinsfileExporter().export(desktopReq).content();
        JenkinsfileExporter.verifyBalancedDeclarativeBlocks(desktopJenkins);
        assertTrue(desktopJenkins.contains("bat './gradlew test -DheadlessExecution=true'"));
        assertTrue(new GitHubActionsExporter().export(desktopReq).content().contains("windows-latest"));

        Path emptyGradleRepo = Files.createDirectories(temp.resolve("empty-gradle-proj"));
        Files.writeString(emptyGradleRepo.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        CiExporter.ExportRequest iosReq = new CiExporter.ExportRequest(
                emptyGradleRepo, "!!!", Map.of("name", "  ", "runConfig", Map.of("targetPlatform", "ios")),
                Map.of(), List.of(), java.util.Set.of("CUSTOM_SECRET"));
        assertTrue(new GitHubActionsExporter().export(iosReq).content().contains("macos-latest"));
        assertEquals("gradle", CiExportSupport.detectBuildTool(iosReq));
        assertTrue(CiExportSupport.buildCiCommand(iosReq, "maven").contains("./mvnw"));
        assertTrue(CiExportSupport.buildCiCommand(iosReq, "gradle").contains("./gradlew"));

        assertThrows(IllegalStateException.class, () -> JenkinsfileExporter.verifyBalancedDeclarativeBlocks("broken"));
        assertThrows(IllegalStateException.class,
                () -> JenkinsfileExporter.verifyBalancedDeclarativeBlocks("pipeline { stages { stage('x') { steps { }"));
        assertThrows(IllegalStateException.class,
                () -> JenkinsfileExporter.verifyBalancedDeclarativeBlocks(
                        "pipeline { stages { stage('x\\'y') { steps { } } } } }"));
        assertNotNull(DashboardJson.stringify(gh));
    }
}
