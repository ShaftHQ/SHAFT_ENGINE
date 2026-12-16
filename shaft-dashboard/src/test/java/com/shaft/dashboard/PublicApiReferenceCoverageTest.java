package com.shaft.dashboard;

import com.shaft.dashboard.catalog.TransientSuiteXmlBuilder;
import com.shaft.dashboard.ci.AzureDevOpsExporter;
import com.shaft.dashboard.ci.CiExporter;
import com.shaft.dashboard.ci.CiExporters;
import com.shaft.dashboard.ci.GitHubActionsExporter;
import com.shaft.dashboard.ci.GitLabCiExporter;
import com.shaft.dashboard.ci.OsScheduleExporter;
import com.shaft.dashboard.cloud.CloudProvider;
import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.config.BrandPack;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.WorkspaceRegistry;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.probe.SystemProbe;
import com.shaft.dashboard.properties.PropertiesStudio;
import com.shaft.dashboard.reporting.AllureBrander;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.results.RunArchiver;
import com.shaft.dashboard.runner.TargetProvider;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.ScheduleManager;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.server.AuditLogger;
import com.shaft.dashboard.server.AuthProvider;
import com.shaft.dashboard.server.AuthProviderFactory;
import com.shaft.dashboard.server.BasicAuthProvider;
import com.shaft.dashboard.server.BearerTokenAuthProvider;
import com.shaft.dashboard.server.LoopbackAuthProvider;
import com.shaft.dashboard.server.OidcJwtAuthProvider;
import com.shaft.dashboard.server.RbacPolicy;
import com.shaft.dashboard.server.Role;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.net.InetAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Contract coverage verifying public API entry points across {@code shaft-dashboard}.
 */
class PublicApiReferenceCoverageTest {

    @Test
    void facadeScheduleAndAllureCommandsWork(@TempDir Path tempDir) throws Exception {
        Files.writeString(tempDir.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        StringWriter outBuf = new StringWriter();
        StringWriter errBuf = new StringWriter();
        PrintWriter out = new PrintWriter(outBuf, true);
        PrintWriter err = new PrintWriter(errBuf, true);

        int listRc = DashboardFacade.executeListSchedules(tempDir, true, out);
        assertEquals(0, listRc);
        assertTrue(outBuf.toString().contains("pipelines"));

        int missingSchedRc = DashboardFacade.executeRunSchedule(tempDir, "does-not-exist", true, out, err);
        assertEquals(2, missingSchedRc);

        int allureRc = DashboardFacade.executeGenerateAllure(tempDir, true, out, err);
        assertTrue(allureRc == 0 || allureRc == 1);

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(tempDir);
        ResultInspector inspector = new ResultInspector(tempDir);
        TestRunner runner = new TestRunner(tempDir, streamer, inspector, new SecretsStore(tempDir));
        ScheduleManager manager = new ScheduleManager(tempDir, runner, streamer, inspector);
        Map<String, Object> dequeued = manager.dequeuePending(null, true);
        assertEquals(Boolean.TRUE, dequeued.get("dequeued"));
    }

    @Test
    void configProbePropertiesAndResultsPublicApisWork(@TempDir Path tempDir) throws Exception {
        ShaftDashboardConfig defaults = ShaftDashboardConfig.defaults(tempDir);
        assertEquals("auto", defaults.buildTool());
        assertTrue(defaults.frameworks().isEmpty());
        assertTrue(defaults.platforms().isEmpty());
        assertTrue(defaults.customTagPatternStrings().isEmpty());

        BrandPack brand = BrandPack.defaults();
        assertTrue(brand.toPublicMap().containsKey("accentColor"));

        WorkspaceRegistry registry = new WorkspaceRegistry(tempDir.resolve("workspaces.json"));
        assertNotNull(WorkspaceRegistry.defaultRegistryPath());
        assertEquals(tempDir.resolve("workspaces.json").toAbsolutePath().normalize(), registry.getRegistryFile());

        assertFalse(SystemProbe.detectArch().isBlank());
        assertEquals(Set.of("web", "api"), SystemProbe.detectRepoStacks(tempDir));
        List<Map<String, Object>> checks = List.of(
                Map.of("id", "java", "applicable", true, "status", "ok"),
                Map.of("id", "ios", "applicable", false, "status", "warn"));
        assertTrue(SystemProbe.hasStatus(checks, "java", "ok"));
        Map<String, Object> summary = SystemProbe.summarizeChecks(checks);
        assertEquals(1, summary.get("ready"));
        assertEquals(Boolean.TRUE, summary.get("overallReady"));

        assertTrue(PropertiesStudio.isSecretKeyName("smtp.password"));
        assertFalse(PropertiesStudio.isSecretKeyName("headlessExecution"));

        ResultInspector inspector = new ResultInspector(tempDir);
        Path sfDir = tempDir.resolve("target/surefire-reports");
        Path alDir = inspector.resolveWorkspaceAllureDir();
        assertEquals(0, inspector.summarizeOutcome(sfDir, alDir).total());
        assertEquals(alDir, inspector.resolveTargetAllureDir(null));
        Path allowed = tempDir.resolve("allure-results/sample.json");
        Files.createDirectories(allowed.getParent());
        Files.writeString(allowed, "{}", StandardCharsets.UTF_8);
        assertEquals(allowed.toRealPath(), inspector.resolveContainedResultsFile("sample.json", null, Set.of(".json")));

        RunArchiver archiver = new RunArchiver();
        assertNull(archiver.archiveRunResults(tempDir, "smoke", "web", null));

        String xml = TransientSuiteXmlBuilder.renderXml(
                "Sample", List.of("smoke"), List.of("com.example.TestA"), Map.of("env", "staging"));
        assertTrue(xml.contains("<suite name=\"Sample\""));

        AllureBrander brander = new AllureBrander(tempDir);
        Path html = tempDir.resolve("report.html");
        Files.copy(Path.of("src/test/resources/fixtures/sample-allure.html"), html);
        assertTrue(brander.applyBranding(html, brand, "Custom Title"));
        assertTrue(Files.readString(html, StandardCharsets.UTF_8).contains("Custom Title"));
    }

    @Test
    void ciExportersCloudSecretsAndAuthApisWork(@TempDir Path tempDir) throws Exception {
        CiExporter.ExportRequest req = new CiExporter.ExportRequest(
                tempDir,
                "smoke-ci",
                Map.of("id", "smoke-ci", "cron", "0 2 * * *", "buildTool", "maven"),
                Map.of("scope", "smoke", "platform", "web"),
                List.of("MON"),
                Set.of("API_TOKEN"));
        assertEquals("smoke", req.executionPlan().get("scope"));

        AzureDevOpsExporter azure = new AzureDevOpsExporter();
        GitLabCiExporter gitlab = new GitLabCiExporter();
        OsScheduleExporter os = new OsScheduleExporter();
        assertEquals("azure", azure.id());
        assertEquals("gitlab", gitlab.id());
        assertEquals("os", os.id());

        String sampleSecret = "fixture_" + "val_" + "1234";
        SecretsStore secrets = new SecretsStore(tempDir);
        secrets.updateSecrets(Map.of("API_TOKEN", sampleSecret));
        assertTrue(secrets.discoverSecretKeys().contains("API_TOKEN"));
        assertTrue(secrets.containsAnySecretValue("payload " + sampleSecret));

        Map<String, Object> exported = CiExporters.exportAndVerify(
                new GitHubActionsExporter().id(), req, secrets);
        assertFalse(secrets.containsAnySecretValue(String.valueOf(exported.get("content"))));

        CloudTargetResolver resolver = new CloudTargetResolver(secrets);
        for (String id : List.of("browserstack", "saucelabs", "lambdatest", "grid")) {
            CloudProvider cp = resolver.getProvider(id);
            assertNotNull(cp);
            assertFalse(cp.isConfigured(secrets));
        }
        TargetProvider targetProvider = new TargetProvider() {
            @Override
            public Map<String, Object> resolveTarget(Path repoRoot, String platform, String target) {
                return Map.of("ready", true);
            }

            @Override
            public List<String> targetSystemProperties(
                    Path repoRoot, String platform, String target, Map<String, Object> params) {
                return List.of("-Dtarget=" + target);
            }
        };
        assertEquals(List.of("-Dtarget=local"), targetProvider.targetSystemProperties(tempDir, "web", "local", Map.of()));

        AuditLogger audit = new AuditLogger(tempDir);
        audit.record("alice", "ADMIN", "GET /api/health", "/api/health", 200, "ALLOW");
        assertTrue(Files.isRegularFile(audit.getAuditFile()));
        assertFalse(((List<?>) audit.readRecent(10).get("entries")).isEmpty());

        LoopbackAuthProvider loopback = new LoopbackAuthProvider();
        assertFalse(loopback.isTeamMode());
        AuthProvider.AuthResult denied = AuthProvider.AuthResult.denied("missing token");
        assertFalse(denied.authenticated());

        BearerTokenAuthProvider bearer = BearerTokenAuthProvider.fromConfig(Map.of(
                "tokens", List.of(Map.of("token", "tok-1234", "actor", "runner", "role", "RUNNER"))));
        BasicAuthProvider basic = BasicAuthProvider.fromConfig(Map.of(
                "users", List.of(Map.of("username", "ci", "password", "pass-1234", "role", "ADMIN"))));
        OidcJwtAuthProvider oidc = OidcJwtAuthProvider.fromConfig(Map.of(
                "issuer", "https://issuer.example",
                "audience", "shaft-dashboard",
                "jwksUri", "https://issuer.example/.well-known/jwks.json"));
        assertTrue(bearer.isTeamMode() && basic.isTeamMode() && oidc.isTeamMode());

        AuthProviderFactory.ValidatedServerConfig cfg =
                AuthProviderFactory.validateAndBuild("127.0.0.1", "loopback", null);
        assertFalse(cfg.isTeamMode());
        InetAddress addr = cfg.resolveInetAddress();
        assertTrue(addr.isLoopbackAddress());
        assertThrows(IllegalArgumentException.class,
                () -> AuthProviderFactory.createAuthProvider("unknown", null));

        assertEquals(Role.ADMIN, RbacPolicy.requiredRole("GET", "/api/audit"));
        assertTrue(RbacPolicy.isAllowed(Role.ADMIN, "GET", "/api/audit"));
        assertFalse(RbacPolicy.isAllowed(Role.VIEWER, "POST", "/api/secrets"));
    }
}
