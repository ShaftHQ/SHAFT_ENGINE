package com.shaft.dashboard.probe;

import com.shaft.dashboard.internal.HostEnvSupport;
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
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SystemProbeAndPluginsTest {

    @Test
    void probesWorkspaceHidesMobileClutterForWebOnlyRepoAndProbesAppiumAndGridHttp(@TempDir Path temp)
            throws Exception {
        Path webRepo = Files.createDirectories(temp.resolve("web-only-repo"));
        Files.writeString(webRepo.resolve("pom.xml"), """
                <project>
                  <dependencies>
                    <dependency>
                      <artifactId>playwright</artifactId>
                    </dependency>
                  </dependencies>
                </project>
                """, StandardCharsets.UTF_8);
        Files.writeString(webRepo.resolve("mvnw"), "#!/bin/sh\necho Apache Maven 3.9\n", StandardCharsets.UTF_8);
        Files.writeString(webRepo.resolve("mvnw.cmd"), "@echo Apache Maven 3.9\r\n", StandardCharsets.UTF_8);

        SystemProbe probe = new SystemProbe(webRepo);
        Map<String, Object> fast = probe.probe(true);
        assertNotNull(fast.get("host"));
        assertNotNull(fast.get("checks"));
        assertNotNull(fast.get("runtime"));
        assertNotNull(fast.get("summary"));

        @SuppressWarnings("unchecked")
        List<Map<String, Object>> fastChecks = (List<Map<String, Object>>) fast.get("checks");
        assertTrue(fastChecks.stream()
                .filter(c -> "android".equals(c.get("id")))
                .allMatch(c -> Boolean.FALSE.equals(c.get("applicable"))));

        // Slow probe + grid + docker plugins
        Map<String, Object> slow = probe.probe(false);
        assertNotNull(slow.get("summary"));
        assertFalse(new DockerProbe().probe(webRepo, "linux", true).isEmpty());
        assertFalse(new WebBrowserProbe().probe(webRepo, "linux", false).isEmpty());

        SeleniumGridProbe gridProbe = new SeleniumGridProbe(java.net.http.HttpClient.newHttpClient());
        assertFalse(gridProbe.probe(webRepo, "linux", false).isEmpty());
        assertTrue(gridProbe.isApplicable(webRepo, Set.of("grid")));

        // Mobile repo marks mobile probes applicable=true
        Path mobileRepo = Files.createDirectories(temp.resolve("mobile-repo"));
        Files.writeString(mobileRepo.resolve("pom.xml"),
                "<project>\n  <description>Android Appium</description>\n</project>", StandardCharsets.UTF_8);
        Path propsDir = Files.createDirectories(mobileRepo.resolve("src/test/resources/properties"));
        Files.writeString(propsDir.resolve("MobileCapabilities.properties"),
                "mobile_platformName=Android\n", StandardCharsets.UTF_8);
        Map<String, Object> mobileFast = new SystemProbe(mobileRepo).probe(true);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> mobileChecks = (List<Map<String, Object>>) mobileFast.get("checks");
        assertTrue(mobileChecks.stream()
                .anyMatch(c -> "android".equals(c.get("id")) && Boolean.TRUE.equals(c.get("applicable"))));

        // Appium HTTP probe (200 vs closed port)
        HttpServer okServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        okServer.createContext("/status", ex -> {
            byte[] b = "{\"value\":{\"ready\":true}}".getBytes(StandardCharsets.UTF_8);
            ex.sendResponseHeaders(200, b.length);
            ex.getResponseBody().write(b);
            ex.close();
        });
        okServer.start();
        int closedPort = okServer.getAddress().getPort();
        try {
            assertEquals(true, probe.probeAppiumStatus("http://127.0.0.1:" + closedPort + "/").get("ready"));
        } finally {
            okServer.stop(0);
        }
        assertEquals(false, probe.probeAppiumStatus("http://127.0.0.1:" + closedPort).get("ready"));

        List<Map<String, Object>> sims = new ArrayList<>();
        ProbeSupport.collectSimulators("iOS-26", List.of("bad",
                Map.of("name", "iPhone 17", "udid", "U1", "state", "Booted", "isAvailable", true)), sims);
        assertEquals(1, sims.size());

        Path pwCache = Files.createDirectories(temp.resolve("ms-playwright"));
        Files.createDirectories(pwCache.resolve("chromium-1140"));
        Files.createDirectories(pwCache.resolve("ffmpeg-1000"));
        assertEquals(List.of("chromium-1140"), ProbeSupport.listPlaywrightBrowsers(pwCache));
        assertFalse(HostEnvSupport.detectOsFamily().isBlank());

        // Stack detection across build.gradle.kts, properties, feature files, and Java test files
        Path fullRepo = Files.createDirectories(temp.resolve("full-stack-repo"));
        Files.writeString(fullRepo.resolve("build.gradle.kts"),
                "dependencies { testImplementation(\"io.appium:java-client:9.0\"); implementation(\"io.rest-assured:rest-assured\") }\n",
                StandardCharsets.UTF_8);
        Path fullProps = Files.createDirectories(fullRepo.resolve("src/main/resources/properties"));
        Files.writeString(fullProps.resolve("custom.properties"),
                "targetBrowserName=chrome\nbaseURI=https://example.org\nmobile_platformName=Android\n",
                StandardCharsets.UTF_8);
        Path features = Files.createDirectories(fullRepo.resolve("src/test/resources/features"));
        Files.writeString(features.resolve("smoke.feature"), "Feature: Smoke\n", StandardCharsets.UTF_8);
        Path javaDir = Files.createDirectories(fullRepo.resolve("src/test/java/com/acme"));
        Files.writeString(javaDir.resolve("MobileTest.java"),
                "import io.appium.java_client.ios.IOSDriver; class MobileTest { SHAFT.GUI.Web d; }",
                StandardCharsets.UTF_8);
        Files.writeString(fullRepo.resolve("gradlew"), "#!/bin/sh\necho Gradle 8.10\n", StandardCharsets.UTF_8);
        Set<String> detected = SystemProbe.detectRepoStacks(fullRepo);
        assertTrue(detected.containsAll(Set.of("mobile", "cucumber", "api", "web", "android", "ios")));
        assertEquals(Set.of("web", "api"), SystemProbe.detectRepoStacks(temp.resolve("nonexistent-repo")));

        Map<String, Object> gradleFast = new SystemProbe(fullRepo).probe(true);
        assertNotNull(gradleFast.get("capabilities"));

        // Non-200 Appium status + SystemProbe helper methods
        HttpServer errServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        errServer.createContext("/status", ex -> {
            byte[] b = "error".getBytes(StandardCharsets.UTF_8);
            ex.sendResponseHeaders(500, b.length);
            ex.getResponseBody().write(b);
            ex.close();
        });
        errServer.start();
        try {
            Map<String, Object> bad = probe.probeAppiumStatus("http://127.0.0.1:" + errServer.getAddress().getPort());
            assertEquals(false, bad.get("ready"));
            assertTrue(String.valueOf(bad.get("message")).contains("500"));
        } finally {
            errServer.stop(0);
        }

        List<Map<String, Object>> sampleChecks = List.of(
                ProbeSupport.checkItem("jdk", "JDK", true, "ok", "JDK 25", ""),
                ProbeSupport.checkItem("docker", "Docker", false, "warn", "Not running", ""));
        assertTrue(SystemProbe.hasStatus(sampleChecks, "jdk", "ok"));
        assertFalse(SystemProbe.hasStatus(sampleChecks, "jdk", "warn"));
        assertFalse(SystemProbe.hasStatus(sampleChecks, "missing", "ok"));
        assertEquals(1, SystemProbe.summarizeChecks(sampleChecks).get("ready"));
        assertEquals("hello", SystemProbe.firstNonEmptyLine("\n  hello \nworld"));
        assertEquals(List.of(), SystemProbe.listPlaywrightBrowsers(null));
        assertFalse(HostEnvSupport.detectArch().isBlank());
        assertEquals(null, HostEnvSupport.resolveExecutable(HostEnvSupport.detectOsFamily(), "nonexistent_tool_xyz_12345"));

        // Explicit shaft-dashboard.yaml project.platforms override heuristic stack scan
        Path yamlRepo = Files.createDirectories(temp.resolve("yaml-platforms-repo"));
        Files.writeString(yamlRepo.resolve("shaft-dashboard.yaml"),
                "version: 1\nproject:\n  platforms:\n    - Android\n    - API\n", StandardCharsets.UTF_8);
        assertEquals(Set.of("android", "api"), SystemProbe.detectRepoStacks(yamlRepo));

        // pom.xml cucumber + rest-assured + AndroidDriver/SHAFT.API java scan
        Path mavenStackRepo = Files.createDirectories(temp.resolve("maven-stack-repo"));
        Files.writeString(mavenStackRepo.resolve("pom.xml"), """
                <project>
                  <dependencies>
                    <dependency>
                      <artifactId>cucumber-testng</artifactId>
                    </dependency>
                    <dependency>
                      <artifactId>rest-assured</artifactId>
                    </dependency>
                  </dependencies>
                </project>
                """, StandardCharsets.UTF_8);
        Path mJava = Files.createDirectories(mavenStackRepo.resolve("src/test/java/demo"));
        Files.writeString(mJava.resolve("AndroidApiTest.java"),
                "class AndroidApiTest { AndroidDriver d; SHAFT.API api; }", StandardCharsets.UTF_8);
        assertTrue(SystemProbe.detectRepoStacks(mavenStackRepo).containsAll(Set.of("cucumber", "api", "android")));
    }
}
