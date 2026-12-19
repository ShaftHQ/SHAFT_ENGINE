package com.shaft.mcp;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Resolves the writable local root used by the MCP server for generated engine artifacts.
 */
final class McpRuntimePaths {
    static final String WORKSPACE_ENVIRONMENT_VARIABLE = "SHAFT_MCP_WORKSPACE_ROOT";
    static final String WORKSPACE_SYSTEM_PROPERTY = "shaft.mcp.workspaceRoot";
    static final String FALLBACK_WORKSPACE_ENVIRONMENT_VARIABLE = "SHAFT_MCP_FALLBACK_WORKSPACE_ROOT";
    static final String FALLBACK_WORKSPACE_SYSTEM_PROPERTY = "shaft.mcp.fallbackWorkspaceRoot";
    static final String STORAGE_STATE_ROOT_ENVIRONMENT_VARIABLE = "SHAFT_MCP_STORAGE_STATE_ROOT";
    static final String STORAGE_STATE_ROOT_SYSTEM_PROPERTY = "shaft.mcp.storageStateRoot";

    private static final List<String> PROJECT_FILE_MARKERS = List.of(
            "pom.xml",
            "build.gradle",
            "build.gradle.kts",
            "settings.gradle",
            "settings.gradle.kts",
            "package.json",
            "pyproject.toml",
            "shaft.properties");

    private McpRuntimePaths() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Resolves and creates the effective MCP runtime root for the current process.
     *
     * @return writable runtime root
     */
    static Path currentRoot() {
        return resolveRoot(
                System.getProperty(WORKSPACE_SYSTEM_PROPERTY),
                System.getProperty(FALLBACK_WORKSPACE_SYSTEM_PROPERTY),
                System.getenv(),
                Path.of("").toAbsolutePath().normalize(),
                System.getProperty("os.name", ""),
                Path.of(System.getProperty("user.home")).toAbsolutePath().normalize());
    }

    static Path applicationDataRoot() {
        return applicationDataRoot(
                System.getenv(),
                System.getProperty("os.name", ""),
                Path.of(System.getProperty("user.home")).toAbsolutePath().normalize());
    }

    static Path resolveRoot(
            Map<String, String> environment,
            Path currentDirectory,
            String operatingSystemName,
            Path userHome) {
        return resolveRoot(null, null, environment, currentDirectory, operatingSystemName, userHome);
    }

    static Path resolveRoot(
            String configuredWorkspace,
            String configuredFallbackWorkspace,
            Map<String, String> environment,
            Path currentDirectory,
            String operatingSystemName,
            Path userHome) {
        configuredWorkspace = firstNonBlank(configuredWorkspace, environment.get(WORKSPACE_ENVIRONMENT_VARIABLE));
        if (configuredWorkspace != null && !configuredWorkspace.isBlank()) {
            return ensureWritableDirectory(Path.of(configuredWorkspace));
        }

        // The launch directory is the best available signal for "the project the user is working
        // in": agent clients such as Claude Code and Codex start stdio MCP servers from the open
        // project. Skip directories without project markers so standalone CLI/MCP calls from
        // arbitrary or sensitive folders (e.g., auth directories) never drop scaffold/report dirs.
        Path normalizedCurrentDirectory = currentDirectory.toAbsolutePath().normalize();
        if (!isProtectedWindowsDirectory(normalizedCurrentDirectory, environment, operatingSystemName)
                && !normalizedCurrentDirectory.equals(userHome.toAbsolutePath().normalize())
                && isProjectDirectory(normalizedCurrentDirectory)
                && isWritableDirectory(normalizedCurrentDirectory)) {
            return normalizedCurrentDirectory;
        }

        String fallbackWorkspace = firstNonBlank(
                configuredFallbackWorkspace, environment.get(FALLBACK_WORKSPACE_ENVIRONMENT_VARIABLE));
        if (fallbackWorkspace != null && !fallbackWorkspace.isBlank()) {
            return ensureWritableDirectory(Path.of(fallbackWorkspace));
        }

        return ensureWritableDirectory(applicationDataRoot(environment, operatingSystemName, userHome)
                .resolve("work"));
    }

    static Path resolveArtifactRoot(Path workspaceRoot) {
        return resolveArtifactRoot(
                workspaceRoot,
                System.getProperty(FALLBACK_WORKSPACE_SYSTEM_PROPERTY),
                System.getenv(),
                System.getProperty("os.name", ""),
                Path.of(System.getProperty("user.home")).toAbsolutePath().normalize());
    }

    static Path resolveArtifactRoot(
            Path workspaceRoot,
            Map<String, String> environment,
            String operatingSystemName,
            Path userHome) {
        return resolveArtifactRoot(workspaceRoot, null, environment, operatingSystemName, userHome);
    }

    static Path resolveArtifactRoot(
            Path workspaceRoot,
            @Nullable String configuredFallbackWorkspace,
            Map<String, String> environment,
            String operatingSystemName,
            Path userHome) {
        Path normalizedWorkspace = workspaceRoot.toAbsolutePath().normalize();
        if (isProjectDirectory(normalizedWorkspace)) {
            return normalizedWorkspace;
        }
        String fallbackWorkspace = firstNonBlank(
                configuredFallbackWorkspace, environment.get(FALLBACK_WORKSPACE_ENVIRONMENT_VARIABLE));
        if (fallbackWorkspace != null && !fallbackWorkspace.isBlank()) {
            return ensureWritableDirectory(Path.of(fallbackWorkspace));
        }
        return ensureWritableDirectory(applicationDataRoot(environment, operatingSystemName, userHome)
                .resolve("work"));
    }

    static @Nullable Path configuredStorageStateRoot() {
        return resolveStorageStateRoot(System.getProperty(STORAGE_STATE_ROOT_SYSTEM_PROPERTY), System.getenv());
    }

    static @Nullable Path resolveStorageStateRoot(@Nullable String configuredProperty, Map<String, String> environment) {
        String configured = firstNonBlank(configuredProperty, environment.get(STORAGE_STATE_ROOT_ENVIRONMENT_VARIABLE));
        if (configured == null || configured.isBlank()) {
            return null;
        }
        return Path.of(configured).toAbsolutePath().normalize();
    }

    static boolean isProjectDirectory(Path directory) {
        if (directory == null || !Files.isDirectory(directory)) {
            return false;
        }
        if (Files.isDirectory(directory.resolve("src")) || Files.exists(directory.resolve(".git"))) {
            return true;
        }
        for (String marker : PROJECT_FILE_MARKERS) {
            if (Files.isRegularFile(directory.resolve(marker))) {
                return true;
            }
        }
        return false;
    }

    private static Path applicationDataRoot(
            Map<String, String> environment,
            String operatingSystemName,
            Path userHome) {
        String normalizedOperatingSystem = operatingSystemName.toLowerCase(Locale.ROOT);
        if (normalizedOperatingSystem.contains("win")) {
            String localAppData = environment.get("LOCALAPPDATA");
            Path base = localAppData == null || localAppData.isBlank()
                    ? userHome.resolve("AppData").resolve("Local")
                    : Path.of(localAppData);
            return base.resolve("ShaftHQ").resolve("shaft-mcp");
        }
        if (normalizedOperatingSystem.contains("mac") || normalizedOperatingSystem.contains("darwin")) {
            return userHome.resolve("Library").resolve("Application Support")
                    .resolve("ShaftHQ").resolve("shaft-mcp");
        }
        String xdgDataHome = environment.get("XDG_DATA_HOME");
        Path base = xdgDataHome == null || xdgDataHome.isBlank()
                ? userHome.resolve(".local").resolve("share")
                : Path.of(xdgDataHome);
        return base.resolve("shafthq").resolve("shaft-mcp");
    }

    private static boolean isProtectedWindowsDirectory(
            Path directory,
            Map<String, String> environment,
            String operatingSystemName) {
        if (!operatingSystemName.toLowerCase(Locale.ROOT).contains("win")) {
            return false;
        }
        String windowsRoot = firstNonBlank(environment.get("SystemRoot"), environment.get("WINDIR"));
        if (windowsRoot == null) {
            Path root = directory.getRoot();
            windowsRoot = root == null ? "C:\\Windows" : root.resolve("Windows").toString();
        }
        return directory.startsWith(Path.of(windowsRoot).toAbsolutePath().normalize());
    }

    private static @Nullable String firstNonBlank(@Nullable String first, @Nullable String second) {
        if (first != null && !first.isBlank()) {
            return first;
        }
        if (second != null && !second.isBlank()) {
            return second;
        }
        return null;
    }

    private static boolean isWritableDirectory(Path directory) {
        if (!Files.isDirectory(directory)) {
            return false;
        }
        try {
            Path marker = Files.createTempFile(directory, ".shaft-mcp-write-test", ".tmp");
            Files.deleteIfExists(marker);
            return true;
        } catch (IOException | RuntimeException ignored) {
            return false;
        }
    }

    private static Path ensureWritableDirectory(Path directory) {
        Path normalized = directory.toAbsolutePath().normalize();
        try {
            Files.createDirectories(normalized);
        } catch (IOException exception) {
            throw new IllegalStateException("MCP runtime root cannot be created: " + normalized, exception);
        }
        if (!isWritableDirectory(normalized)) {
            throw new IllegalStateException("MCP runtime root is not writable: " + normalized);
        }
        return normalized;
    }
}
