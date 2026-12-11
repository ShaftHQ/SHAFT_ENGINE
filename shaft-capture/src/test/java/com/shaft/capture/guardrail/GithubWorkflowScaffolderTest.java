package com.shaft.capture.guardrail;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class GithubWorkflowScaffolderTest {

    @Test
    void scaffoldsMavenWorkflowWithWrapperAndBrowserMatrix(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("pom.xml"), "<project/>", StandardCharsets.UTF_8);
        Files.writeString(temp.resolve("mvnw"), "#!/bin/sh\n", StandardCharsets.UTF_8);

        Map<String, Object> result = GithubWorkflowScaffolder.initCi(
                temp, List.of("chrome", "firefox"), "25", "auto", "ubuntu-latest", false);

        assertEquals("CREATED", result.get("outcome"));
        assertEquals("maven", result.get("buildTool"));
        Path workflow = temp.resolve(GithubWorkflowScaffolder.RELATIVE_PATH);
        assertTrue(Files.isRegularFile(workflow));
        String yaml = Files.readString(workflow, StandardCharsets.UTF_8);
        assertTrue(yaml.contains("./mvnw -B test"));
        assertTrue(yaml.contains("browser: [\"chrome\", \"firefox\"]"));
        assertTrue(yaml.contains("-DheadlessExecution=true"));
    }

    @Test
    void scaffoldsGradleWorkflowAndRespectsOverwriteFlag(@TempDir Path temp) throws Exception {
        Files.writeString(temp.resolve("build.gradle.kts"), "", StandardCharsets.UTF_8);
        Files.writeString(temp.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);

        Map<String, Object> created = GithubWorkflowScaffolder.initCi(
                temp, List.of(), "", "auto", "", false);
        assertEquals("CREATED", created.get("outcome"));
        assertEquals("gradle", created.get("buildTool"));
        String yaml = Files.readString(temp.resolve(GithubWorkflowScaffolder.RELATIVE_PATH), StandardCharsets.UTF_8);
        assertTrue(yaml.contains("./gradlew test --no-daemon"));
        assertTrue(yaml.contains("browser: [\"chrome\"]"));

        Map<String, Object> existing = GithubWorkflowScaffolder.initCi(
                temp, List.of("edge"), "25", "gradle", "macos-latest", false);
        assertEquals("ALREADY_EXISTS", existing.get("outcome"));

        Map<String, Object> overwritten = GithubWorkflowScaffolder.initCi(
                temp, List.of("edge"), "25", "gradle", "macos-latest", true);
        assertEquals("CREATED", overwritten.get("outcome"));
        String updated = Files.readString(temp.resolve(GithubWorkflowScaffolder.RELATIVE_PATH), StandardCharsets.UTF_8);
        assertTrue(updated.contains("runs-on: macos-latest"));
        assertTrue(updated.contains("browser: [\"edge\"]"));
    }

    @Test
    void rejectsDirectoryWithoutMavenOrGradleBuildFiles(@TempDir Path temp) {
        assertThrows(IllegalArgumentException.class,
                () -> GithubWorkflowScaffolder.initCi(temp, List.of("chrome"), "25", "auto", "ubuntu-latest", false));
    }
}
