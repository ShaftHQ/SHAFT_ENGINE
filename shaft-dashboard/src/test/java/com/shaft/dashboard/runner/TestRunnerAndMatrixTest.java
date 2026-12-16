package com.shaft.dashboard.runner;

import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.results.RunArchiver;
import com.shaft.dashboard.secrets.SecretsStore;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class TestRunnerAndMatrixTest {

    private static void createFakeMavenWrapper(Path repo, boolean passTests) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        String status = passTests ? "passed" : "failed";
        String posixScript = String.join("\n",
                "#!/bin/sh",
                "mkdir -p allure-results",
                "printf '{\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"" + status + "\"}' > allure-results/r1-result.json",
                "echo 'Tests run: 1, Failures: " + (passTests ? "0" : "1") + ", Errors: 0, Skipped: 0'",
                "exit " + (passTests ? "0" : "1"));
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, posixScript + "\n", StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);

        String winScript = String.join("\r\n",
                "@echo off",
                "if not exist allure-results mkdir allure-results",
                "echo {\"uuid\":\"r1\",\"name\":\"sample\",\"status\":\"" + status + "\"} > allure-results\\r1-result.json",
                "echo Tests run: 1, Failures: " + (passTests ? "0" : "1") + ", Errors: 0, Skipped: 0",
                "exit /b " + (passTests ? "0" : "1"));
        Files.writeString(repo.resolve("mvnw.cmd"), winScript + "\r\n", StandardCharsets.UTF_8);
    }

    @Test
    void appliesContextAwareHeadedVsHeadlessDefaultsAndSupportsGradleAndCucumber(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("ctx-repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path featuresDir = Files.createDirectories(repo.resolve("src/test/resources/features"));
        Files.writeString(featuresDir.resolve("login.feature"), "Feature: Login\n  Scenario: Ok\n", StandardCharsets.UTF_8);

        ResultInspector inspector = new ResultInspector(repo);
        SecretsStore sec = new SecretsStore(repo);
        DefaultTargetProvider targetProvider = new DefaultTargetProvider(new CloudTargetResolver(sec), sec);

        DefaultExecutionPlanBuilder desktopLinux =
                new DefaultExecutionPlanBuilder(inspector, Map.of("DISPLAY", ":0"), "linux");
        Map<String, Object> immediateDesktop = desktopLinux.buildPlan(
                repo, Map.of("runType", "immediate", "testScope", "all"), targetProvider);
        assertEquals(false, immediateDesktop.get("headless"));
        assertTrue(String.valueOf(immediateDesktop.get("commandPreview")).contains("-DheadlessExecution=false"));

        Map<String, Object> nightlyDesktop = desktopLinux.buildPlan(
                repo, Map.of("runType", "nightly", "testScope", "all"), targetProvider);
        assertEquals(true, nightlyDesktop.get("headless"));
        assertTrue(String.valueOf(nightlyDesktop.get("commandPreview")).contains("-DheadlessExecution=true"));

        DefaultExecutionPlanBuilder ciBuilder =
                new DefaultExecutionPlanBuilder(inspector, Map.of("CI", "true", "DISPLAY", ":0"), "linux");
        assertEquals(true, ciBuilder.buildPlan(repo, Map.of("runType", "immediate"), targetProvider).get("headless"));
        assertEquals(false, ciBuilder.buildPlan(
                repo, Map.of("runType", "immediate", "headless", false), targetProvider).get("headless"));

        DefaultExecutionPlanBuilder noDisplayLinux =
                new DefaultExecutionPlanBuilder(inspector, Map.of(), "linux");
        assertEquals(true, noDisplayLinux.buildPlan(repo, Map.of("runType", "immediate"), targetProvider).get("headless"));

        Map<String, Object> featPlan = desktopLinux.buildPlan(
                repo, Map.of("testScope", "feature", "scopeId", "src/test/resources/features/login.feature"), targetProvider);
        assertTrue(Boolean.TRUE.equals(featPlan.get("suiteValid")));
        assertTrue(String.valueOf(featPlan.get("commandPreview")).contains("-Dcucumber.features="));
        Map<String, Object> tagPlan = desktopLinux.buildPlan(
                repo, Map.of("testScope", "feature", "scopeId", "@smoke"), targetProvider);
        assertTrue(Boolean.TRUE.equals(tagPlan.get("suiteValid")));
        assertTrue(String.valueOf(tagPlan.get("commandPreview")).contains("-Dcucumber.filter.tags=@smoke"));

        // Multi-group preview
        Map<String, Object> multiGroupPlan = desktopLinux.buildPlan(
                repo, Map.of("testScope", "group", "groups", List.of("smoke", "fast")), targetProvider);
        assertTrue(Boolean.TRUE.equals(multiGroupPlan.get("suiteValid")));
        assertTrue(String.valueOf(multiGroupPlan.get("commandPreview")).contains("smoke,fast")
                || String.valueOf(multiGroupPlan.get("commandPreview")).contains("target/shaft-dashboard/suites/"));

        Path gradleRepo = Files.createDirectories(temp.resolve("gradle-repo"));
        Files.writeString(gradleRepo.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        TestRunner gradleRunner = new TestRunner(gradleRepo, new DashboardProcessStreamer(gradleRepo));
        Map<String, Object> gradlePreview = gradleRunner.preview(Map.of(
                "testScope", "class",
                "customClass", "com.example.ApiTest",
                "customMethod", "checksHealth"));
        assertEquals("gradle", gradlePreview.get("buildTool"));
        assertTrue(String.valueOf(gradlePreview.get("commandPreview")).contains("--tests com.example.ApiTest.checksHealth"));
        assertTrue(String.valueOf(gradleRunner.preview(Map.of("testScope", "group", "scopeId", "smoke")).get("commandPreview"))
                .contains("-Dgroups=smoke"));
        assertTrue(Boolean.FALSE.equals(gradleRunner.preview(Map.of("testScope", "suite")).get("suiteValid")));
        assertTrue(Boolean.FALSE.equals(gradleRunner.preview(Map.of("testScope", "failed")).get("suiteValid")));
        assertTrue(Boolean.FALSE.equals(gradleRunner.preview(Map.of("testScope", "group", "scopeId", "")).get("suiteValid")));
        assertTrue(Boolean.FALSE.equals(gradleRunner.preview(Map.of("testScope", "feature", "scopeId", "")).get("suiteValid")));

        // Class + method scope + main properties fallback + invalid profile warning
        Path mainProps = Files.createDirectories(repo.resolve("src/main/resources/properties/staging"));
        Files.writeString(mainProps.resolve("custom.properties"), "env=staging\n", StandardCharsets.UTF_8);
        Map<String, Object> classPlan = desktopLinux.buildPlan(repo, Map.of(
                "testScope", "class",
                "customClass", "com.example.LoginTest",
                "customMethod", "canSignIn",
                "browser", "chrome",
                "profile", "staging"), targetProvider);
        assertEquals(true, classPlan.get("suiteValid"));
        String classCmd = String.valueOf(classPlan.get("commandPreview"));
        assertTrue(classCmd.contains("-Dtest=com.example.LoginTest#canSignIn"));
        assertTrue(classCmd.contains("-DtargetBrowserName=chrome"));
        assertTrue(classCmd.contains("-DpropertiesFolderPath=src/main/resources/properties/staging"));

        Map<String, Object> badProfilePlan = desktopLinux.buildPlan(repo, Map.of(
                "testScope", "all",
                "profile", "../escape",
                "headless", false), targetProvider);
        assertFalse(((List<?>) badProfilePlan.get("warnings")).isEmpty());

        Map<String, Object> transientPlan = desktopLinux.buildPlan(repo, Map.of(
                "testScope", "class",
                "customClass", "com.example.SmokeTest",
                "generateTransientSuite", true), targetProvider);
        assertTrue(String.valueOf(transientPlan.get("transientSuitePath")).contains("target/shaft-dashboard/suites/"));
    }

    @Test
    void executesSingleBatchMatrixRerunFailedAndArchives(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("exec-repo"));
        createFakeMavenWrapper(repo, true);
        Path suites = Files.createDirectories(repo.resolve("src/test/resources/suites"));
        Files.writeString(suites.resolve("smoke.xml"), "<suite name=\"Smoke\"/>", StandardCharsets.UTF_8);

        DashboardProcessStreamer streamer = new DashboardProcessStreamer(repo);
        ResultInspector inspector = new ResultInspector(repo);
        SecretsStore secrets = new SecretsStore(repo);
        TestRunner runner = new TestRunner(repo, streamer, inspector, secrets);
        MatrixRunner matrixRunner = new MatrixRunner(repo, streamer, runner, inspector);

        assertThrows(IllegalArgumentException.class, () -> runner.previewBatch(Map.of()));
        assertThrows(IllegalArgumentException.class, () -> runner.startRun(Map.of(
                "testScope", "suite", "scopeId", "missing.xml")));
        assertThrows(IllegalArgumentException.class, () -> matrixRunner.previewMatrix(Map.of(
                "browsers", List.of("chrome", "firefox", "edge", "safari", "b5"),
                "targets", List.of("local", "browserstack", "saucelabs", "grid"))));

        // Batch preview & start
        Map<String, Object> batchPlan = runner.previewBatch(Map.of(
                "batchItems", List.of("src/test/resources/suites/smoke.xml", "com.example.SmokeTest"),
                "targetPlatform", "api"));
        assertEquals(true, batchPlan.get("suiteValid"));
        CountDownLatch batchDone = latchForTaskEnd(streamer);
        Map<String, Object> batchStarted = runner.startBatchRun(Map.of(
                "batchItems", List.of("src/test/resources/suites/smoke.xml"),
                "targetPlatform", "web"));
        assertEquals(true, batchStarted.get("accepted"));
        assertTrue(batchDone.await(15, TimeUnit.SECONDS));
        assertEquals("succeeded", streamer.getTask(String.valueOf(batchStarted.get("taskId"))).status);

        // Matrix preview & start (2 browsers)
        Map<String, Object> matrixPlan = matrixRunner.previewMatrix(Map.of(
                "browsers", List.of("chrome", "firefox"),
                "targets", List.of("local"),
                "platforms", List.of("web"),
                "devices", List.of("Pixel_8"),
                "profiles", List.of("qa"),
                "testScope", "all"));
        assertEquals(2, matrixPlan.get("legCount"));
        assertEquals(true, matrixPlan.get("suiteValid"));

        CountDownLatch matrixDone = latchForTaskEnd(streamer);
        Map<String, Object> matrixStarted = matrixRunner.startMatrix(Map.of(
                "browsers", List.of("chrome", "firefox"),
                "targets", List.of("local"),
                "testScope", "all",
                "autoAllure", true));
        assertEquals(true, matrixStarted.get("accepted"));
        assertTrue(matrixDone.await(15, TimeUnit.SECONDS));
        DashboardProcessStreamer.TaskInfo matrixTask = streamer.getTask(String.valueOf(matrixStarted.get("taskId")));
        assertNotNull(matrixTask);
        assertEquals("succeeded", matrixTask.status);
        assertFalse(matrixTask.snapshotArchivedFolders().isEmpty());

        // Explicit legs preview + fail matrix stopOnFailure
        Map<String, Object> explicitLegs = matrixRunner.previewMatrix(Map.of(
                "legs", List.of(Map.of("browser", "chrome"), Map.of("browser", "edge")),
                "testScope", "all"));
        assertEquals(2, explicitLegs.get("legCount"));

        assertEquals(false, runner.preview(Map.of("testScope", "failed")).get("suiteValid"));
        assertEquals(false, runner.preview(Map.of("testScope", "class", "customClass", "bad;class")).get("suiteValid"));
        assertEquals(false, runner.preview(Map.of("testScope", "class", "customClass", "com.example.Ok", "customMethod", "bad;method")).get("suiteValid"));
        assertEquals(false, runner.preview(Map.of("testScope", "feature", "scopeId", "missing.feature")).get("suiteValid"));
        assertEquals(false, runner.preview(Map.of("testScope", "feature", "scopeId", "@bad;tag")).get("suiteValid"));
        assertEquals(false, runner.preview(Map.of("testScope", "group", "groups", List.of("bad;grp"))).get("suiteValid"));

        // Single run
        CountDownLatch singleDone = latchForTaskEnd(streamer);
        Map<String, Object> singleStarted = runner.startRun(Map.of(
                "testScope", "suite",
                "scopeId", "src/test/resources/suites/smoke.xml",
                "autoAllure", false));
        assertTrue(singleDone.await(15, TimeUnit.SECONDS));
        assertEquals("succeeded", streamer.getTask(String.valueOf(singleStarted.get("taskId"))).status);

        // Re-run failed
        Path surefire = Files.createDirectories(repo.resolve("target/surefire-reports"));
        Files.writeString(surefire.resolve("testng-failed.xml"), """
                <suite name="Failed">
                  <test name="T">
                    <classes>
                      <class name="com.example.FailTest"/>
                    </classes>
                  </test>
                </suite>
                """, StandardCharsets.UTF_8);
        CountDownLatch rerunDone = latchForTaskEnd(streamer);
        Map<String, Object> rerunStarted = runner.reRunFailed(Map.of("autoAllure", false));
        assertTrue(rerunDone.await(15, TimeUnit.SECONDS));
        assertNotNull(streamer.getTask(String.valueOf(rerunStarted.get("taskId"))));

        // Fail wrapper stopOnFailure + lock contention + RunArchiver pruning
        Path failRepo = Files.createDirectories(temp.resolve("fail-repo"));
        createFakeMavenWrapper(failRepo, false);
        DashboardProcessStreamer failStreamer = new DashboardProcessStreamer(failRepo);
        TestRunner failRunner = new TestRunner(failRepo, failStreamer);
        assertTrue(failStreamer.tryReserveTestRun());
        try {
            assertThrows(IllegalStateException.class, () -> failRunner.startRun(Map.of("testScope", "all")));
            assertThrows(IllegalStateException.class, () -> failRunner.startBatchRun(Map.of("batchItems", List.of("com.example.A"))));
        } finally {
            failStreamer.releaseTestRunReservation();
        }
        CountDownLatch failBatchDone = latchForTaskEnd(failStreamer);
        Map<String, Object> failBatch = failRunner.startBatchRun(Map.of(
                "batchItems", List.of("com.example.A", "com.example.B"),
                "stopOnFailure", true,
                "autoAllure", false));
        assertTrue(failBatchDone.await(15, TimeUnit.SECONDS));
        assertEquals("failed", failStreamer.getTask(String.valueOf(failBatch.get("taskId"))).status);

        RunArchiver archiver = runner.getRunArchiver();
        assertNull(archiver.archiveRunResults(temp.resolve("empty-sub"), "", "", null));
        Map<String, Object> pruned = archiver.pruneArchives(repo, 1);
        assertEquals(1, pruned.get("keptCount"));
        assertThrows(IllegalArgumentException.class, () -> archiver.pruneArchives(repo, 0));

        // Single run with autoAllure=true + expired session JSON triggers warn-level preflight + Allure report generation
        String expJwt = java.util.Base64.getUrlEncoder().withoutPadding()
                .encodeToString("{\"alg\":\"HS256\"}".getBytes(StandardCharsets.UTF_8))
                + "." + java.util.Base64.getUrlEncoder().withoutPadding()
                .encodeToString("{\"exp\":1000}".getBytes(StandardCharsets.UTF_8)) + ".sig";
        Files.writeString(repo.resolve("auth-session.json"),
                "{\"token\":\"" + expJwt + "\"}", StandardCharsets.UTF_8);
        CountDownLatch autoAllureDone = latchForTaskEnd(streamer);
        Map<String, Object> startedWithAllure = runner.startRun(Map.of(
                "testScope", "all",
                "autoAllure", true));
        assertTrue(autoAllureDone.await(15, TimeUnit.SECONDS));
        assertNotNull(streamer.getTask(String.valueOf(startedWithAllure.get("taskId"))));

        // MatrixRunner fail-fast stopOnFailure, lock contention, invalid leg, macOS headless & empty buildTool
        MatrixRunner failMatrix = new MatrixRunner(failRepo, failStreamer, failRunner, new ResultInspector(failRepo));
        assertTrue(failStreamer.tryReserveTestRun());
        try {
            assertThrows(IllegalStateException.class, () -> failMatrix.startMatrix(Map.of("testScope", "all")));
        } finally {
            failStreamer.releaseTestRunReservation();
        }
        assertThrows(IllegalArgumentException.class, () -> failMatrix.startMatrix(Map.of(
                "testScope", "suite", "scopeId", "missing.xml")));
        CountDownLatch failMatrixDone = latchForTaskEnd(failStreamer);
        Map<String, Object> fmRes = failMatrix.startMatrix(Map.of(
                "browsers", List.of("chrome", "firefox"),
                "testScope", "all",
                "stopOnFailure", true,
                "autoAllure", false));
        assertTrue(failMatrixDone.await(15, TimeUnit.SECONDS));
        assertEquals("failed", failStreamer.getTask(String.valueOf(fmRes.get("taskId"))).status);

        DefaultExecutionPlanBuilder macBuilder = new DefaultExecutionPlanBuilder(inspector, Map.of(), "macos");
        SecretsStore emptySecrets = new SecretsStore(repo);
        TargetProvider unreadyTarget = new DefaultTargetProvider(
                new CloudTargetResolver(emptySecrets), emptySecrets);
        assertEquals(false, macBuilder.buildPlan(repo, Map.of("runType", "immediate"), unreadyTarget).get("headless"));
        Path emptyRepo = Files.createDirectories(temp.resolve("no-build-repo"));
        assertEquals("none", macBuilder.buildPlan(
                emptyRepo, Map.of("testScope", "all", "target", "browserstack"), unreadyTarget).get("buildTool"));

        // #8414: local iOS emits -DtargetOperatingSystem=IOS & -Dmobile_automationName=XCUITest, and iphone normalizes to ios
        assertEquals("ios", com.shaft.dashboard.internal.DashboardRunValidator.normalizePlatform("iPhone"));
        Map<String, Object> iosLocalPlan = macBuilder.buildPlan(
                repo, Map.of("targetPlatform", "iphone", "target", "local", "testScope", "all"), unreadyTarget);
        @SuppressWarnings("unchecked")
        List<String> iosCmd = (List<String>) iosLocalPlan.get("cmdArgs");
        assertTrue(iosCmd.contains("-DtargetOperatingSystem=IOS"));
        assertTrue(iosCmd.contains("-Dmobile_automationName=XCUITest"));

        // Nightly / regression enables surefire rerunFailingTestsCount=1, preflight cache & recommended target resolution
        Map<String, Object> regPlan = macBuilder.buildPlan(
                repo, Map.of("runType", "regression", "testScope", "all"), unreadyTarget);
        @SuppressWarnings("unchecked")
        List<String> regCmd = (List<String>) regPlan.get("cmdArgs");
        assertTrue(regCmd.contains("-Dsurefire.rerunFailingTestsCount=1"));

        runner.clearPreflightCache();
        Map<String, Object> recWeb = runner.resolveRecommendedTarget("web");
        assertFalse(recWeb.isEmpty());
        assertEquals("local", recWeb.get("target"));
        assertTrue(Boolean.TRUE.equals(runner.preview(Map.of("targetPlatform", "web", "target", "local"))
                .get("canExecuteLocally")));

        // #8416: Windows OS family resolves mvnw.cmd (including spaces) and passes local execution safety check
        Path winRepo = Files.createDirectories(temp.resolve("win demo repo"));
        createFakeMavenWrapper(winRepo, true);
        DefaultExecutionPlanBuilder winBuilder = new DefaultExecutionPlanBuilder(
                new ResultInspector(winRepo), Map.of(), "windows");
        Map<String, Object> winPlan = winBuilder.buildPlan(winRepo, Map.of("testScope", "all"), unreadyTarget);
        assertEquals(true, winPlan.get("canExecuteLocally"));
        @SuppressWarnings("unchecked")
        List<String> winCmd = (List<String>) winPlan.get("cmdArgs");
        assertNotNull(winCmd);
        assertTrue(winCmd.get(0).endsWith("mvnw.cmd"));
    }

    private static CountDownLatch latchForTaskEnd(DashboardProcessStreamer streamer) {
        CountDownLatch latch = new CountDownLatch(1);
        streamer.addListener(entry -> {
            if ("end".equals(entry.eventType()) && "test-run".equals(entry.taskKind())) {
                latch.countDown();
            }
        });
        return latch;
    }
}
