package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class McpWorkspacePolicyTest {

    @Test
    void existingReportsNotFoundInsteadOfSandboxWordingForAMissingPath(@TempDir Path workspace) {
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(workspace);

        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class,
                () -> policy.existing("allure-results", "Allure result path"));

        assertTrue(failure.getMessage().contains("Allure result path was not found in this project"));
        assertTrue(failure.getMessage().contains("SHAFT reporting enabled"));
        assertFalse(failure.getMessage().contains("outside the MCP workspace"));
    }

    @Test
    void existingStillFailsClosedForAGenuineWorkspaceEscape(@TempDir Path workspace) throws Exception {
        Path outside = Files.createTempDirectory("mcp-workspace-policy-escape");
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(workspace);

        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class,
                () -> policy.existing(outside.toString(), "Repository root"));

        assertTrue(failure.getMessage().contains("Repository root is outside the MCP workspace"));
        assertFalse(failure.getMessage().contains("was not found in this project"));
    }

    @Test
    void workspaceEscapeMessageExplainsTheBoundaryAndTheFix(@TempDir Path workspace) throws Exception {
        Path outside = Files.createTempDirectory("mcp-workspace-policy-remediation");
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(workspace);

        IllegalArgumentException failure = assertThrows(IllegalArgumentException.class,
                () -> policy.output(outside.resolve("generated-tests").toString(),
                        "Capture generation output directory"));

        assertTrue(failure.getMessage().contains("Requested path: "));
        assertTrue(failure.getMessage().contains("Current workspace root: " + policy.root()));
        assertTrue(failure.getMessage().contains("SHAFT_MCP_WORKSPACE_ROOT"));
        assertTrue(failure.getMessage().contains("-Dshaft.mcp.workspaceRoot"));
    }

    @Test
    void existingResolvesAPathThatActuallyExists(@TempDir Path workspace) throws Exception {
        Path allureResults = Files.createDirectories(workspace.resolve("allure-results"));
        McpWorkspacePolicy policy = McpWorkspacePolicy.of(workspace);

        Path resolved = policy.existing("allure-results", "Allure result path");

        assertTrue(Files.isSameFile(resolved, allureResults));
    }

    @Test
    void existingStorageStateAllowsConfiguredStorageStateRootAndBlocksEscapes(
            @TempDir Path workspace, @TempDir Path storageRoot, @TempDir Path outside) throws Exception {
        Path stateFile = Files.writeString(storageRoot.resolve("state.json"), "{}");
        Path outsideFile = Files.writeString(outside.resolve("secret.json"), "{}");
        Path escapingLink = storageRoot.resolve("escape.json");
        Files.createSymbolicLink(escapingLink, outsideFile);

        McpWorkspacePolicy scopedPolicy = McpWorkspacePolicy.of(workspace, storageRoot);
        assertTrue(Files.isSameFile(stateFile,
                scopedPolicy.existingStorageState(stateFile.toString(), "Storage state input path")));
        assertTrue(Files.isSameFile(stateFile,
                scopedPolicy.existingStorageState("state.json", "Storage state input path")));
        assertThrows(IllegalArgumentException.class,
                () -> scopedPolicy.existingStorageState(outsideFile.toString(), "Storage state input path"));
        assertThrows(IllegalArgumentException.class,
                () -> scopedPolicy.existingStorageState(escapingLink.toString(), "Storage state input path"));
        assertThrows(IllegalArgumentException.class,
                () -> scopedPolicy.existingStorageState(storageRoot.toString(), "Storage state input path"));

        McpWorkspacePolicy unscopedPolicy = McpWorkspacePolicy.of(workspace);
        assertThrows(IllegalArgumentException.class,
                () -> unscopedPolicy.existingStorageState(stateFile.toString(), "Storage state input path"));
    }

    @Test
    void existingStorageStateHandlesPrefixCollisionDanglingLinksAndLazyRootValidation(
            @TempDir Path temp) throws Exception {
        Path workspace = Files.createDirectories(temp.resolve("workspace"));
        Path storageRoot = Files.createDirectories(temp.resolve("auth"));
        Path siblingPrefix = Files.createDirectories(temp.resolve("auth2"));
        Path siblingFile = Files.writeString(siblingPrefix.resolve("state.json"), "{}");
        Path storageFile = Files.writeString(storageRoot.resolve("ok.json"), "{}");
        Path workspaceLinkToStorage = workspace.resolve("jump.json");
        Files.createSymbolicLink(workspaceLinkToStorage, storageFile);
        Path danglingLink = workspace.resolve("dangling.json");
        Files.createSymbolicLink(danglingLink, temp.resolve("missing-target.json"));
        Path missingStorageRoot = temp.resolve("does-not-exist-root");

        McpWorkspacePolicy scoped = McpWorkspacePolicy.of(workspace, storageRoot);
        assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState(siblingFile.toString(), "Storage state input path"));
        assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState(workspaceLinkToStorage.toString(), "Storage state input path"));
        IllegalArgumentException danglingFailure = assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState(danglingLink.toString(), "Storage state input path"));
        String danglingMsg = danglingFailure.getMessage();
        assertTrue(danglingMsg != null && danglingMsg.contains("was not found"));

        Path outsideFile = Files.writeString(siblingPrefix.resolve("escape-target.json"), "{}");
        Path escapeLink = storageRoot.resolve("out.json");
        Files.createSymbolicLink(escapeLink, outsideFile);
        IllegalArgumentException escapeFailure = assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState(escapeLink.toString(), "Storage state input path"));
        String escapeMsg = escapeFailure.getMessage();
        assertTrue(escapeMsg != null && escapeMsg.contains("configured storage-state root"));
        assertFalse(escapeMsg.contains(outsideFile.toString()));

        // Constructing with a missing storage-state root must not fail unrelated MCP services.
        McpWorkspacePolicy lazyPolicy = McpWorkspacePolicy.of(workspace, missingStorageRoot);
        assertThrows(IllegalArgumentException.class,
                () -> lazyPolicy.existingStorageState("ok.json", "Storage state input path"));

        Path regularFileRoot = Files.writeString(temp.resolve("not-a-dir"), "x");
        McpWorkspacePolicy fileRootPolicy = McpWorkspacePolicy.of(workspace, regularFileRoot);
        assertThrows(IllegalArgumentException.class,
                () -> fileRootPolicy.existingStorageState("ok.json", "Storage state input path"));

        Path workspaceFile = Files.writeString(workspace.resolve("ws.json"), "{}");
        assertTrue(Files.isSameFile(workspaceFile,
                scoped.existingStorageState("ws.json", "Storage state input path")));
        assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState("   ", "Storage state input path"));
        assertThrows(IllegalArgumentException.class,
                () -> scoped.existingStorageState("missing-in-storage.json", "Storage state input path"));
        assertThrows(IllegalArgumentException.class,
                () -> McpWorkspacePolicy.of(workspace).existingStorageState(workspace.toString(), "Storage state input path"));
    }
}
