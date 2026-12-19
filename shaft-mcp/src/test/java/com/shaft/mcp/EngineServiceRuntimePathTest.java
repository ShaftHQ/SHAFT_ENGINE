package com.shaft.mcp;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class EngineServiceRuntimePathTest {
    private static final List<String> RUNTIME_PATH_PROPERTIES = List.of(
            "aiAgentWorkspaceRoot",
            "allureResultsFolderPath",
            "propertiesFolderPath",
            "downloadsFolderPath",
            "video.folder",
            "servicesFolderPath",
            "dynamicObjectRepositoryPath",
            "testDataFolderPath",
            "extentReportsFolderPath",
            "executionSummaryReportFolderPath",
            "PerformanceReportFolderPath");

    @TempDir
    Path temp;

    private Map<String, String> originalProperties;
    private String originalUserDir;

    @BeforeEach
    void captureOriginalProperties() {
        originalProperties = new HashMap<>();
        originalUserDir = System.getProperty("user.dir");
        RUNTIME_PATH_PROPERTIES.forEach(property -> originalProperties.put(property, System.getProperty(property)));
        RUNTIME_PATH_PROPERTIES.forEach(System::clearProperty);
    }

    @AfterEach
    void restoreOriginalProperties() {
        RUNTIME_PATH_PROPERTIES.forEach(System::clearProperty);
        originalProperties.forEach((property, value) -> {
            if (value != null) {
                System.setProperty(property, value);
            }
        });
        if (originalUserDir == null) {
            System.clearProperty("user.dir");
        } else {
            System.setProperty("user.dir", originalUserDir);
        }
    }

    @Test
    void configureRuntimePathsShouldResolveRelativePropertiesUnderRuntimeRoot() {
        Path runtimeRoot = temp.resolve("runtime-root");
        System.setProperty("allureResultsFolderPath", "custom-results");
        System.setProperty("downloadsFolderPath", "downloads");

        Path resolvedRoot = McpEngineSessionState.configureRuntimePaths(runtimeRoot);

        assertEquals(runtimeRoot.toAbsolutePath().normalize(), resolvedRoot);
        assertEquals(resolvedRoot.toString(), System.getProperty("aiAgentWorkspaceRoot"));
        assertEquals(resolvedRoot.toString(), System.getProperty("user.dir"));
        assertEquals(resolvedRoot.resolve("custom-results").toString(),
                System.getProperty("allureResultsFolderPath"));
        assertEquals(resolvedRoot.resolve("downloads").toString(),
                System.getProperty("downloadsFolderPath"));
        assertEquals(resolvedRoot.resolve("src/main/resources/properties").toString(),
                System.getProperty("propertiesFolderPath"));
        assertTrue(Files.isDirectory(resolvedRoot.resolve("custom-results")));
        assertTrue(Files.isDirectory(resolvedRoot.resolve("downloads")));
        assertTrue(Files.isDirectory(resolvedRoot.resolve("src/main/resources/properties")));
    }

    @Test
    void configureRuntimePathsShouldPreserveExplicitAbsoluteOverrides() {
        Path runtimeRoot = temp.resolve("runtime-root");
        Path absoluteResults = temp.resolve("absolute-results");
        Path absoluteServices = temp.resolve("absolute-services");
        System.setProperty("allureResultsFolderPath", absoluteResults.toString());
        System.setProperty("servicesFolderPath", absoluteServices.toString());

        McpEngineSessionState.configureRuntimePaths(runtimeRoot);

        assertEquals(absoluteResults.toAbsolutePath().normalize().toString(),
                System.getProperty("allureResultsFolderPath"));
        assertEquals(absoluteServices.toAbsolutePath().normalize().toString(),
                System.getProperty("servicesFolderPath"));
        assertTrue(Files.isDirectory(absoluteResults));
        assertTrue(Files.isDirectory(absoluteServices));
    }

    @Test
    void configureRuntimePathsWrapsIoExceptionWhenAPathPropertyCollidesWithARegularFile() throws Exception {
        Path runtimeRoot = temp.resolve("runtime-root");
        // "downloads" must resolve to a directory, but a same-named regular file already occupies
        // that path -- Files.createDirectories() then fails with FileAlreadyExistsException, which
        // configureRuntimePaths wraps into an IllegalStateException naming the offending property.
        Files.createDirectories(runtimeRoot);
        Files.writeString(runtimeRoot.resolve("downloads"), "not a directory");
        System.setProperty("downloadsFolderPath", "downloads");

        IllegalStateException failure = assertThrows(IllegalStateException.class,
                () -> McpEngineSessionState.configureRuntimePaths(runtimeRoot));

        assertTrue(failure.getMessage().contains("downloadsFolderPath"), failure.getMessage());
    }

    @Test
    void configureRuntimePathsSeparatesNonProjectWorkspaceFromArtifactDirectories() throws Exception {
        Path workspaceRoot = Files.createDirectories(temp.resolve("auth-workspace"));
        Path artifactRoot = temp.resolve("isolated-artifacts");

        Path resolvedArtifacts = McpEngineSessionState.configureRuntimePaths(workspaceRoot, artifactRoot);

        assertEquals(artifactRoot.toAbsolutePath().normalize(), resolvedArtifacts);
        assertEquals(workspaceRoot.toAbsolutePath().normalize().toString(),
                System.getProperty("aiAgentWorkspaceRoot"));
        assertEquals(artifactRoot.toAbsolutePath().normalize().toString(),
                System.getProperty("user.dir"));
        assertTrue(Files.isDirectory(artifactRoot.resolve("allure-results")));
        assertTrue(Files.isDirectory(artifactRoot.resolve("src/main/resources/properties")));
        assertEquals(0L, Files.list(workspaceRoot).count());
    }
}
