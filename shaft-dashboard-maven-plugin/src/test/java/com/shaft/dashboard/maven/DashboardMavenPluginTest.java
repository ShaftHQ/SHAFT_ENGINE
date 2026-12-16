package com.shaft.dashboard.maven;

import com.shaft.dashboard.DashboardFacade;
import org.apache.maven.plugin.MojoFailureException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardMavenPluginTest {

    private static final Pattern RUNNING_URL = Pattern.compile("running at (http://[^\\s]+)");

    @Test
    void executesStartGenerateAllureAndRunScheduleMojosOnMavenFixture(@TempDir Path repo) throws Exception {
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Path mvnw = repo.resolve("mvnw");
        Files.writeString(mvnw, "#!/bin/sh\necho 'Tests run: 1, Failures: 0, Errors: 0, Skipped: 0'\nexit 0\n",
                StandardCharsets.UTF_8);
        mvnw.toFile().setExecutable(true);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo off\r\nexit /b 0\r\n", StandardCharsets.UTF_8);

        // generate-allure fails cleanly when no results exist, then succeeds once populated
        GenerateAllureMojo allureMojo = new GenerateAllureMojo();
        allureMojo.configureForTest(repo.toFile(), false);
        assertThrows(MojoFailureException.class, allureMojo::execute);

        Path allureDir = Files.createDirectories(repo.resolve("allure-results"));
        Files.writeString(allureDir.resolve("1-result.json"),
                "{\"uuid\":\"1\",\"name\":\"mojoTest\",\"status\":\"passed\"}", StandardCharsets.UTF_8);
        allureMojo.configureForTest(repo.toFile(), true);
        allureMojo.execute();
        assertTrue(Files.isDirectory(repo.resolve("target/allure-report")));

        // run-schedule fails on missing ID and succeeds on configured schedule
        RunScheduleMojo runMojo = new RunScheduleMojo();
        runMojo.configureForTest(repo.toFile(), "missing-id", false);
        assertThrows(MojoFailureException.class, runMojo::execute);

        DashboardFacade.upsertSchedule(repo, Map.of(
                "id", "mojo-smoke",
                "name", "Mojo Smoke",
                "scheduleType", "nightly",
                "timeOfDay", "02:00",
                "runConfig", Map.of("testScope", "all", "autoAllure", false)));
        runMojo.configureForTest(repo.toFile(), "mojo-smoke", true);
        runMojo.execute();

        // start refuses unauthenticated non-loopback bind (exit 2 -> MojoFailureException)
        StartDashboardMojo failClosedMojo = new StartDashboardMojo();
        failClosedMojo.configureForTest(repo.toFile(), 0, true, "0.0.0.0", "loopback", null);
        assertThrows(MojoFailureException.class, failClosedMojo::execute);

        // start binds ephemeral port and serves /api/health
        StartDashboardMojo startMojo = new StartDashboardMojo();
        startMojo.configureForTest(repo.toFile(), 0, true, "127.0.0.1", "loopback", null);
        CountDownLatch ready = new CountDownLatch(1);
        AtomicReference<String> urlRef = new AtomicReference<>();
        AtomicReference<Throwable> threadErr = new AtomicReference<>();
        PrintWriter out = DashboardMojoSupport.lineWriter(line -> {
            Matcher m = RUNNING_URL.matcher(line);
            if (m.find()) {
                urlRef.set(m.group(1));
                ready.countDown();
            }
        });
        StringWriter errBuf = new StringWriter();
        Thread t = new Thread(() -> {
            try {
                startMojo.executeWithWriters(out, new PrintWriter(errBuf, true), errBuf);
            } catch (Throwable ex) {
                threadErr.set(ex);
            }
        }, "mojo-start-test");
        t.setDaemon(true);
        t.start();

        assertTrue(ready.await(10, TimeUnit.SECONDS), "Mojo did not log dashboard URL");
        String healthUrl = urlRef.get() + "api/health";
        HttpResponse<String> health = HttpClient.newHttpClient().send(
                HttpRequest.newBuilder(URI.create(healthUrl)).GET().build(),
                HttpResponse.BodyHandlers.ofString());
        assertEquals(200, health.statusCode());
        assertTrue(health.body().contains("\"status\":\"ok\""));

        t.interrupt();
        t.join(5000);
        assertNull(threadErr.get());
    }
}
