package com.shaft.commandline.dashboard;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DashboardSystemProbeTest {

    @Test
    void probesWorkspaceFastAndSlowAndProbesAppiumHttp(@TempDir Path temp) throws Exception {
        Path repo = Files.createDirectories(temp.resolve("repo"));
        Files.writeString(repo.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("mvnw"), "#!/bin/sh\necho Apache Maven 3.9\n", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("mvnw.cmd"), "@echo Apache Maven 3.9\r\n", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("gradlew"), "#!/bin/sh\necho Gradle 8\n", StandardCharsets.UTF_8);
        Files.writeString(repo.resolve("gradlew.bat"), "@echo Gradle 8\r\n", StandardCharsets.UTF_8);

        DashboardSystemProbe probe = new DashboardSystemProbe(repo);
        Map<String, Object> fast = probe.probe(true);
        assertNotNull(fast.get("host"));
        assertNotNull(fast.get("checks"));
        assertNotNull(fast.get("runtime"));
        assertNotNull(fast.get("capabilities"));
        assertNotNull(fast.get("summary"));

        Map<String, Object> slow = probe.probe(false);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> checks = (List<Map<String, Object>>) slow.get("checks");
        assertTrue(DashboardSystemProbe.hasStatus(checks, "jdk", "ok")
                || DashboardSystemProbe.hasStatus(checks, "jdk", "warn"));
        assertTrue(DashboardSystemProbe.hasStatus(checks, "maven", "ok"));
        assertFalse(DashboardSystemProbe.hasStatus(checks, "unknown", "ok"));
        assertFalse(DashboardSystemProbe.hasStatus(List.of(), "jdk", "ok"));

        assertEquals(true, DashboardSystemProbe.summarizeChecks(
                List.of(Map.of("id", "jdk", "applicable", true, "status", "ok"))).get("overallReady"));
        assertEquals("", DashboardSystemProbe.firstNonEmptyLine("\n  \n"));
        assertEquals("", DashboardSystemProbe.firstNonEmptyLine(""));
        assertFalse(DashboardSystemProbe.hasStatus(checks, "jdk", "missing"));

        // Local HTTP server simulating Appium 200 vs 503 vs unreachable port
        HttpServer okServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        okServer.createContext("/status", ex -> {
            byte[] b = "{\"value\":{\"ready\":true}}".getBytes(StandardCharsets.UTF_8);
            ex.sendResponseHeaders(200, b.length);
            ex.getResponseBody().write(b);
            ex.close();
        });
        okServer.start();
        int closedPort;
        try {
            closedPort = okServer.getAddress().getPort();
            Map<String, Object> ready = probe.probeAppiumStatus("http://127.0.0.1:" + closedPort + "/");
            assertEquals(true, ready.get("ready"));
        } finally {
            okServer.stop(0);
        }

        HttpServer errServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        errServer.createContext("/status", ex -> {
            ex.sendResponseHeaders(503, -1);
            ex.close();
        });
        errServer.start();
        try {
            Map<String, Object> notReady = probe.probeAppiumStatus("http://127.0.0.1:" + errServer.getAddress().getPort());
            assertEquals(false, notReady.get("ready"));
        } finally {
            errServer.stop(0);
        }

        Map<String, Object> refused = probe.probeAppiumStatus("http://127.0.0.1:" + closedPort);
        assertEquals(false, refused.get("ready"));
    }

    @Test
    void buildsPathsCollectsSimulatorsAndReadsPlaywrightCache(@TempDir Path temp) throws Exception {
        String osFamily = DashboardSystemProbe.detectOsFamily();
        assertTrue(List.of("linux", "macos", "windows").contains(osFamily));
        assertFalse(DashboardSystemProbe.detectArch().isBlank());

        Map<String, String> childEnv = DashboardSystemProbe.buildChildEnv(osFamily);
        assertTrue(childEnv.containsKey("PATH"));
        assertTrue(DashboardSystemProbe.buildChildEnv("macos").containsKey("PATH"));
        assertTrue(DashboardSystemProbe.buildChildEnv("windows").containsKey("PATH"));

        Path sdk = Files.createDirectories(temp.resolve("sdk"));
        String macPath = DashboardSystemProbe.buildEnhancedPath("macos", "/usr/bin:/bin", "/Users/u", sdk);
        assertTrue(macPath.contains("/opt/homebrew/bin"));
        assertTrue(macPath.contains("platform-tools"));
        String winPath = DashboardSystemProbe.buildEnhancedPath("windows", "C:\\Windows;; ", "", null);
        assertTrue(winPath.contains("C:\\Windows"));
        String linuxPath = DashboardSystemProbe.buildEnhancedPath("linux", null, "/home/u", null);
        assertTrue(linuxPath.contains(".local"));

        List<Map<String, Object>> sims = new ArrayList<>();
        DashboardSystemProbe.collectSimulators("iOS-26", "not-a-list", sims);
        DashboardSystemProbe.collectSimulators("iOS-26", List.of("bad-entry",
                Map.of("name", "Dead", "isAvailable", false),
                Map.of("name", "iPhone 17", "udid", "U1", "state", "Booted", "isAvailable", true)), sims);
        assertEquals(1, sims.size());
        assertEquals("iPhone 17", sims.get(0).get("name"));

        Map<String, Object> sum = DashboardSystemProbe.summarizeChecks(List.of(
                Map.of("id", "a", "applicable", true, "status", "ok"),
                Map.of("id", "b", "applicable", true, "status", "warn"),
                Map.of("id", "c", "applicable", false, "status", "info")));
        assertEquals(1, sum.get("ready"));
        assertEquals(2, sum.get("applicable"));
        assertEquals(false, sum.get("overallReady"));

        Path pwCache = Files.createDirectories(temp.resolve("ms-playwright"));
        Files.createDirectories(pwCache.resolve("chromium-1140"));
        Files.createDirectories(pwCache.resolve("firefox-1400"));
        Files.createDirectories(pwCache.resolve("ffmpeg-1000"));
        assertEquals(List.of("chromium-1140", "firefox-1400"), DashboardSystemProbe.listPlaywrightBrowsers(pwCache));
        Path webkitDir = Files.createDirectories(pwCache.resolve("webkit-2000"));
        assertTrue(DashboardSystemProbe.listPlaywrightBrowsers(pwCache).contains("webkit-2000"));
        assertTrue(DashboardSystemProbe.listPlaywrightBrowsers(null).isEmpty());
        Path notADir = Files.createTempFile(temp, "pw-file", ".txt");
        assertTrue(DashboardSystemProbe.listPlaywrightBrowsers(notADir).isEmpty());
        assertNotNull(webkitDir);

        assertEquals("", DashboardSystemProbe.firstNonEmptyLine(null));
        assertEquals("hello", DashboardSystemProbe.firstNonEmptyLine("\n  hello \nworld"));
        assertNotNull(DashboardSystemProbe.resolveExecutable(osFamily, "java"));

        // Empty workspace & Gradle-only workspace branches
        Path emptyRepo = Files.createDirectories(temp.resolve("empty-repo"));
        assertFalse(new DashboardSystemProbe(emptyRepo).probe(true).isEmpty());
        Path gradleOnly = Files.createDirectories(temp.resolve("gradle-only"));
        Files.writeString(gradleOnly.resolve("build.gradle"), "plugins { java }", StandardCharsets.UTF_8);
        assertFalse(new DashboardSystemProbe(gradleOnly).probe(true).isEmpty());
    }
}
