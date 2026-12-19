package com.shaft.mcp;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.util.List;

/**
 * Local MCP workspace boundary for user-supplied filesystem paths.
 */
final class McpWorkspacePolicy {
    private final Path root;
    private final @Nullable Path storageStateRoot;

    private McpWorkspacePolicy(Path root, @Nullable Path storageStateRoot) {
        this.root = realDirectory(root, "MCP workspace root");
        this.storageStateRoot = storageStateRoot == null ? null : storageStateRoot.toAbsolutePath().normalize();
    }

    /**
     * Creates a policy from the effective MCP runtime root.
     *
     * @return effective workspace policy
     */
    static McpWorkspacePolicy current() {
        return new McpWorkspacePolicy(McpRuntimePaths.currentRoot(), McpRuntimePaths.configuredStorageStateRoot());
    }

    /**
     * Creates a policy for tests or explicitly scoped services.
     *
     * @param root workspace root
     * @return policy for the supplied root
     */
    static McpWorkspacePolicy of(Path root) {
        return new McpWorkspacePolicy(root, null);
    }

    /**
     * Creates a policy with an explicit read-only root scoped to browser storage-state inputs.
     *
     * @param root workspace root
     * @param storageStateRoot optional root permitted for storage-state reads
     * @return policy for the supplied roots
     */
    static McpWorkspacePolicy of(Path root, @Nullable Path storageStateRoot) {
        return new McpWorkspacePolicy(root, storageStateRoot);
    }

    /**
     * Returns the resolved workspace root.
     *
     * @return real workspace root
     */
    Path root() {
        return root;
    }

    /**
     * Resolves an existing path inside the workspace.
     *
     * @param value user path
     * @param label diagnostic label
     * @return real path under the workspace root
     */
    Path existing(String value, String label) {
        Path candidate = resolveRaw(value, label);
        try {
            Path real = candidate.toRealPath();
            if (!real.startsWith(root)) {
                throw outside(label, real);
            }
            return real;
        } catch (IOException exception) {
            throw new IllegalArgumentException(notFoundMessage(label), exception);
        }
    }

    /**
     * Resolves an existing regular storage-state JSON file inside either the workspace root or
     * the explicitly configured storage-state root ({@code SHAFT_MCP_STORAGE_STATE_ROOT} /
     * {@code -Dshaft.mcp.storageStateRoot}). Fails closed against traversal and symlink escapes.
     */
    /**
     * Resolves an existing regular storage-state JSON file inside either the workspace root or
     * the explicitly configured storage-state root ({@code SHAFT_MCP_STORAGE_STATE_ROOT} /
     * {@code -Dshaft.mcp.storageStateRoot}). The storage-state root is resolved lazily so a
     * misconfigured value never prevents unrelated MCP services from starting.
     */
    Path existingStorageState(String value, String label) {
        String normalized = requireNonBlankPath(value, label);
        if (storageStateRoot == null) {
            return requireRegularFile(existing(normalized, label), label);
        }
        Path path = Path.of(normalized);
        Path candidateInWorkspace = resolveUnder(root, path);
        if (candidateInWorkspace.startsWith(root)
                && Files.exists(candidateInWorkspace, LinkOption.NOFOLLOW_LINKS)) {
            return resolveRegularUnder(candidateInWorkspace, root, label);
        }
        Path realStorageRoot = realDirectory(storageStateRoot, "MCP storage-state root");
        Path candidateInStorageRoot = resolveUnder(realStorageRoot, path);
        if (candidateInStorageRoot.startsWith(realStorageRoot)) {
            return resolveRegularUnder(candidateInStorageRoot, realStorageRoot, label);
        }
        throw storageStateOutside(label, candidateInWorkspace);
    }

    private static String requireNonBlankPath(String value, String label) {
        String normalized = value == null ? "" : value.trim();
        if (normalized.isBlank()) {
            throw new IllegalArgumentException(label + " is required.");
        }
        return normalized;
    }

    private static Path resolveUnder(Path base, Path path) {
        return (path.isAbsolute() ? path : base.resolve(path)).toAbsolutePath().normalize();
    }

    private static Path requireRegularFile(Path resolved, String label) {
        if (!Files.isRegularFile(resolved)) {
            throw new IllegalArgumentException(label + " must be a regular file.");
        }
        return resolved;
    }

    private IllegalArgumentException storageStateOutside(String label, Path candidate) {
        return new IllegalArgumentException(label + " is outside the MCP workspace and configured storage-state root. "
                + "Requested path: " + candidate + ". Current workspace root: " + root
                + ". Configured storage-state root: " + storageStateRoot + ". Set "
                + McpRuntimePaths.STORAGE_STATE_ROOT_ENVIRONMENT_VARIABLE + " (or -D"
                + McpRuntimePaths.STORAGE_STATE_ROOT_SYSTEM_PROPERTY + ") or "
                + McpRuntimePaths.WORKSPACE_ENVIRONMENT_VARIABLE + " (or -D"
                + McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY + ") to allow that directory.");
    }

    private Path resolveRegularUnder(Path candidate, Path allowedRoot, String label) {
        try {
            Path real = candidate.toRealPath();
            if (!real.startsWith(allowedRoot)) {
                if (allowedRoot.equals(root)) {
                    throw outside(label, real);
                }
                throw new IllegalArgumentException(label + " escapes the configured storage-state root.");
            }
            if (!Files.isRegularFile(real)) {
                throw new IllegalArgumentException(label + " must be a regular file.");
            }
            return real;
        } catch (IOException exception) {
            String message = allowedRoot.equals(root)
                    ? notFoundMessage(label)
                    : label + " was not found under " + allowedRoot + ".";
            throw new IllegalArgumentException(message, exception);
        }
    }

    /**
     * Resolves an output path inside the workspace; the final path may not exist yet.
     *
     * @param value user path
     * @param label diagnostic label
     * @return normalized output path under the workspace root
     */
    Path output(String value, String label) {
        Path candidate = resolveRaw(value, label);
        Path ancestor = candidate;
        while (ancestor != null && !Files.exists(ancestor, LinkOption.NOFOLLOW_LINKS)) {
            ancestor = ancestor.getParent();
        }
        if (ancestor == null) {
            throw new IllegalArgumentException(label + " has no resolvable workspace ancestor.");
        }
        try {
            Path realAncestor = ancestor.toRealPath();
            if (!realAncestor.startsWith(root)) {
                throw outside(label, candidate);
            }
            Path resolved = realAncestor.resolve(ancestor.relativize(candidate)).normalize();
            if (!resolved.startsWith(root)) {
                throw outside(label, resolved);
            }
            return resolved;
        } catch (IOException exception) {
            throw new IllegalArgumentException(notFoundMessage(label), exception);
        }
    }

    /**
     * Resolves optional existing paths inside the workspace.
     *
     * @param values path values
     * @param label diagnostic label
     * @return resolved paths
     */
    List<Path> existingList(List<String> values, String label) {
        if (values == null) {
            return List.of();
        }
        return values.stream()
                .map(value -> existing(value, label))
                .toList();
    }

    /**
     * Resolves repository-relative approved source paths and rejects escapes.
     *
     * @param repository repository root already inside workspace
     * @param values approved source paths
     * @return normalized repository-relative paths
     */
    List<String> sourceAllowlist(Path repository, List<String> values) {
        if (values == null) {
            return List.of();
        }
        Path realRepository = realDirectory(repository, "Repository root");
        if (!realRepository.startsWith(root)) {
            throw outside("Repository root", realRepository);
        }
        return values.stream()
                .map(value -> sourcePath(realRepository, value))
                .toList();
    }

    private String sourcePath(Path repository, String value) {
        String normalized = value == null ? "" : value.trim().replace('\\', '/');
        if (normalized.isBlank()) {
            throw new IllegalArgumentException("Approved source path is required.");
        }
        Path relative = Path.of(normalized).normalize();
        if (relative.isAbsolute() || relative.startsWith("..")) {
            throw outside("Approved source path", relative);
        }
        Path resolved = repository.resolve(relative).normalize();
        if (!resolved.startsWith(repository) || !resolved.startsWith(root)) {
            throw outside("Approved source path", resolved);
        }
        return relative.toString().replace('\\', '/');
    }

    private Path resolveRaw(String value, String label) {
        String normalized = value == null ? "" : value.trim();
        if (normalized.isBlank()) {
            throw new IllegalArgumentException(label + " is required.");
        }
        Path path = Path.of(normalized);
        Path resolved = path.isAbsolute() ? path : root.resolve(path);
        resolved = resolved.toAbsolutePath().normalize();
        if (!resolved.startsWith(root)) {
            throw outside(label, resolved);
        }
        return resolved;
    }

    private static Path realDirectory(Path path, String label) {
        try {
            Path real = path.toAbsolutePath().normalize().toRealPath();
            if (!Files.isDirectory(real)) {
                throw new IllegalArgumentException(label + " must be a directory.");
            }
            return real;
        } catch (IOException exception) {
            throw new IllegalArgumentException(label + " cannot be resolved.", exception);
        }
    }

    private IllegalArgumentException outside(String label, Path candidate) {
        return new IllegalArgumentException(label + " is outside the MCP workspace. Requested path: "
                + candidate + ". Current workspace root: " + root + ". Start your agent from the project "
                + "directory you want SHAFT to work in, or set the " + McpRuntimePaths.WORKSPACE_ENVIRONMENT_VARIABLE
                + " environment variable (or -D" + McpRuntimePaths.WORKSPACE_SYSTEM_PROPERTY
                + ") to that project's root and restart the MCP server.");
    }

    private String notFoundMessage(String label) {
        return label + " was not found in this project (" + root + "). If this project has not run SHAFT yet, "
                + "there is no SHAFT output to analyze here — run the test with SHAFT reporting enabled first.";
    }
}
