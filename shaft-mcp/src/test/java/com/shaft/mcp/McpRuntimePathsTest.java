package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpRuntimePathsTest {
    @TempDir
    Path temp;

    @Test
    void configuredWorkspaceRootShouldWinAndBeCreated() {
        Path configuredWorkspace = temp.resolve("configured-workspace");
        Map<String, String> environment = Map.of(
                McpRuntimePaths.WORKSPACE_ENVIRONMENT_VARIABLE, configuredWorkspace.toString());

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                environment,
                temp.resolve("current-directory"),
                "Windows 11",
                temp.resolve("home"));

        assertEquals(configuredWorkspace.toAbsolutePath().normalize(), resolvedRoot);
        assertTrue(Files.isDirectory(resolvedRoot));
    }

    @Test
    void configuredWorkspaceSystemPropertyShouldWinOverEnvironment() {
        Path configuredWorkspace = temp.resolve("configured-property-workspace");
        Map<String, String> environment = Map.of(
                McpRuntimePaths.WORKSPACE_ENVIRONMENT_VARIABLE, temp.resolve("environment-workspace").toString());

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                configuredWorkspace.toString(),
                null,
                environment,
                temp.resolve("current-directory"),
                "Windows 11",
                temp.resolve("home"));

        assertEquals(configuredWorkspace.toAbsolutePath().normalize(), resolvedRoot);
        assertTrue(Files.isDirectory(resolvedRoot));
    }

    @Test
    void nonProjectCurrentDirectoryShouldFallBackInsteadOfScaffoldingInCwd() throws Exception {
        Path currentDirectory = Files.createDirectories(temp.resolve("auth-directory"));
        Files.writeString(currentDirectory.resolve("storage-state.json"), "{}");
        Path localData = temp.resolve("xdg-data");
        Map<String, String> environment = Map.of("XDG_DATA_HOME", localData.toString());

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                environment,
                currentDirectory,
                "Linux",
                temp.resolve("home"));

        Path expectedRoot = localData.resolve("shafthq").resolve("shaft-mcp").resolve("work")
                .toAbsolutePath().normalize();
        assertEquals(expectedRoot, resolvedRoot);
        assertEquals(1L, Files.list(currentDirectory).count());
    }

    @Test
    void writableProjectDirectoryShouldBeUsed() throws Exception {
        Path currentDirectory = Files.createDirectories(temp.resolve("current-directory"));
        Files.writeString(currentDirectory.resolve("pom.xml"), "<project/>");

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                Map.of(),
                currentDirectory,
                "Linux",
                temp.resolve("home"));

        assertEquals(currentDirectory.toAbsolutePath().normalize(), resolvedRoot);
    }

    @Test
    void resolveArtifactRootShouldRedirectNonProjectExplicitWorkspaceRoot() throws Exception {
        Path authDirectory = Files.createDirectories(temp.resolve("explicit-auth-dir"));
        Path projectDirectory = Files.createDirectories(temp.resolve("real-project"));
        Files.createDirectories(projectDirectory.resolve("src"));
        Path localData = temp.resolve("xdg-data");
        Map<String, String> environment = Map.of("XDG_DATA_HOME", localData.toString());

        Path authArtifacts = McpRuntimePaths.resolveArtifactRoot(
                authDirectory, environment, "Linux", temp.resolve("home"));
        Path projectArtifacts = McpRuntimePaths.resolveArtifactRoot(
                projectDirectory, environment, "Linux", temp.resolve("home"));

        Path expectedFallback = localData.resolve("shafthq").resolve("shaft-mcp").resolve("work")
                .toAbsolutePath().normalize();
        assertEquals(expectedFallback, authArtifacts);
        assertEquals(projectDirectory.toAbsolutePath().normalize(), projectArtifacts);
        assertEquals(0L, Files.list(authDirectory).count());
    }

    @Test
    void storageStateRootPrecedenceAndStrictProjectMarkers() throws Exception {
        Path propDir = temp.resolve("prop-auth");
        Path envDir = temp.resolve("env-auth");
        assertEquals(propDir.toAbsolutePath().normalize(),
                McpRuntimePaths.resolveStorageStateRoot(propDir.toString(),
                        Map.of(McpRuntimePaths.STORAGE_STATE_ROOT_ENVIRONMENT_VARIABLE, envDir.toString())));
        assertEquals(envDir.toAbsolutePath().normalize(),
                McpRuntimePaths.resolveStorageStateRoot(null,
                        Map.of(McpRuntimePaths.STORAGE_STATE_ROOT_ENVIRONMENT_VARIABLE, envDir.toString())));
        assertEquals(null, McpRuntimePaths.resolveStorageStateRoot(" ", Map.of()));

        Path fakeSrcFile = Files.createDirectories(temp.resolve("fake-src"));
        Files.writeString(fakeSrcFile.resolve("src"), "not a directory");
        Path fakePomDir = Files.createDirectories(temp.resolve("fake-pom"));
        Files.createDirectories(fakePomDir.resolve("pom.xml"));
        assertTrue(!McpRuntimePaths.isProjectDirectory(fakeSrcFile));
        assertTrue(!McpRuntimePaths.isProjectDirectory(fakePomDir));

        Path realFallback = temp.resolve("fallback-artifacts");
        assertEquals(realFallback.toAbsolutePath().normalize(),
                McpRuntimePaths.resolveArtifactRoot(fakeSrcFile, realFallback.toString(), Map.of(), "Linux", temp.resolve("home")));
    }

    @Test
    void fallbackWorkspaceShouldOnlyApplyWhenCurrentDirectoryIsUnusable() throws Exception {
        Path windowsRoot = Files.createDirectories(temp.resolve("Windows"));
        Path protectedDirectory = Files.createDirectories(windowsRoot.resolve("System32"));
        Path fallbackWorkspace = temp.resolve("installer-work");
        Map<String, String> environment = Map.of("SystemRoot", windowsRoot.toString());

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                null,
                fallbackWorkspace.toString(),
                environment,
                protectedDirectory,
                "Windows 11",
                temp.resolve("home"));

        assertEquals(fallbackWorkspace.toAbsolutePath().normalize(), resolvedRoot);
        assertTrue(Files.isDirectory(resolvedRoot));
    }

    @Test
    void projectCurrentDirectoryShouldBeatTheInstallerFallback() throws Exception {
        Path projectDirectory = Files.createDirectories(temp.resolve("user-project"));
        Files.writeString(projectDirectory.resolve("package.json"), "{}");

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                null,
                temp.resolve("installer-work").toString(),
                Map.of(),
                projectDirectory,
                "Linux",
                temp.resolve("home"));

        assertEquals(projectDirectory.toAbsolutePath().normalize(), resolvedRoot);
    }

    @Test
    void bareUserHomeCurrentDirectoryShouldNotBecomeTheWorkspace() throws Exception {
        Path home = Files.createDirectories(temp.resolve("home"));
        Path fallbackWorkspace = temp.resolve("installer-work");

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                null,
                fallbackWorkspace.toString(),
                Map.of(),
                home,
                "Mac OS X",
                home);

        assertEquals(fallbackWorkspace.toAbsolutePath().normalize(), resolvedRoot);
    }

    @Test
    void protectedWindowsDirectoryShouldFallBackToLocalAppData() throws Exception {
        Path windowsRoot = Files.createDirectories(temp.resolve("Windows"));
        Path currentDirectory = Files.createDirectories(windowsRoot.resolve("System32"));
        Path localAppData = temp.resolve("local-app-data");
        Map<String, String> environment = new HashMap<>();
        environment.put("SystemRoot", windowsRoot.toString());
        environment.put("LOCALAPPDATA", localAppData.toString());

        Path resolvedRoot = McpRuntimePaths.resolveRoot(
                environment,
                currentDirectory,
                "Windows 11",
                temp.resolve("home"));

        Path expectedRoot = localAppData
                .resolve("ShaftHQ")
                .resolve("shaft-mcp")
                .resolve("work")
                .toAbsolutePath()
                .normalize();
        assertEquals(expectedRoot, resolvedRoot);
        assertTrue(Files.isDirectory(resolvedRoot));
    }
}
