package com.shaft.dashboard.config;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;

/**
 * Persists and switches registered SHAFT workspace repositories in
 * {@code ~/.config/shaft-dashboard/workspaces.json} (POSIX {@code 0600}).
 * Enforces canonical {@code Path.toRealPath()} validation and per-workspace isolation.
 */
public final class WorkspaceRegistry {

    /**
     * Registered workspace metadata entry.
     *
     * @param id           stable workspace identifier
     * @param name         display label
     * @param path         canonical real directory path
     * @param confirmed    whether a non-build root was explicitly confirmed
     * @param registeredAt ISO-8601 registration timestamp
     * @param lastUsedAt   ISO-8601 last-active timestamp
     */
    public record WorkspaceEntry(
            String id,
            String name,
            String path,
            boolean confirmed,
            String registeredAt,
            String lastUsedAt) {

        /** Converts this entry to a JSON-serializable map. */
        public Map<String, Object> toMap(boolean active) {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("id", id);
            m.put("name", name);
            m.put("path", path);
            m.put("confirmed", confirmed);
            m.put("registeredAt", registeredAt);
            m.put("lastUsedAt", lastUsedAt);
            m.put("active", active);
            return m;
        }
    }

    private final Path registryFile;
    private final Map<String, WorkspaceEntry> entries = new LinkedHashMap<>();
    private @Nullable String activeId;

    /** Creates a workspace registry backed by {@code ~/.config/shaft-dashboard/workspaces.json}. */
    public WorkspaceRegistry() {
        this(defaultRegistryPath());
    }

    /** Creates a workspace registry backed by an explicit {@code registryFile} path (useful for tests). */
    public WorkspaceRegistry(Path registryFile) {
        this.registryFile = Objects.requireNonNull(registryFile, "registryFile").toAbsolutePath().normalize();
        loadQuiet();
    }

    /** Returns the default user-scoped workspace registry path. */
    public static Path defaultRegistryPath() {
        String home = System.getProperty("user.home", ".");
        return Path.of(home, ".config", "shaft-dashboard", "workspaces.json").toAbsolutePath().normalize();
    }

    /** Returns the backing registry file path. */
    public Path getRegistryFile() {
        return registryFile;
    }

    /**
     * Ensures {@code repoRoot} is registered and marked active on startup.
     *
     * @param repoRoot initial repository root
     * @return active workspace entry
     * @throws IOException if canonicalization or persistence fails
     */
    public synchronized WorkspaceEntry ensureInitialWorkspace(Path repoRoot) throws IOException {
        Path canonical = validateDirectory(repoRoot, true);
        WorkspaceEntry existing = findByPath(canonical.toString());
        String now = Instant.now().toString();
        WorkspaceEntry active;
        if (existing != null) {
            active = new WorkspaceEntry(
                    existing.id(), existing.name(), existing.path(),
                    existing.confirmed(), existing.registeredAt(), now);
        } else {
            String baseName = DashboardJson.fileNameOf(canonical);
            String label = baseName.isEmpty() ? canonical.toString() : baseName;
            String id = generateUniqueId(label);
            active = new WorkspaceEntry(id, label, canonical.toString(), true, now, now);
        }
        entries.put(active.id(), active);
        this.activeId = active.id();
        save();
        return active;
    }

    /** Lists all registered workspaces and current active workspace metadata. */
    public synchronized Map<String, Object> listWorkspaces() {
        loadQuiet();
        List<Map<String, Object>> list = new ArrayList<>(entries.size());
        String activePath = null;
        for (WorkspaceEntry entry : entries.values()) {
            boolean isActive = entry.id().equals(activeId);
            if (isActive) {
                activePath = entry.path();
            }
            list.add(entry.toMap(isActive));
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("activeId", activeId);
        out.put("activePath", activePath);
        out.put("registryFile", registryFile.toString());
        out.put("workspaces", list);
        return out;
    }

    /** Returns the currently active workspace entry, or {@code null} when none is active. */
    public synchronized @Nullable WorkspaceEntry getActiveWorkspace() {
        return activeId != null ? entries.get(activeId) : null;
    }

    /**
     * Registers a workspace directory after canonicalizing via {@code Path.toRealPath()} and
     * validating build-file presence (unless {@code confirmed} is {@code true}).
     */
    public synchronized Map<String, Object> register(
            @Nullable String rawPath, @Nullable String rawName, boolean confirmed) throws IOException {
        if (rawPath == null || rawPath.isBlank()) {
            throw new IllegalArgumentException("Workspace path is required");
        }
        return register(Path.of(rawPath.trim()), rawName, confirmed);
    }

    /**
     * Registers a workspace {@link Path} after canonicalization and build-root validation.
     */
    public synchronized Map<String, Object> register(
            Path dir, @Nullable String rawName, boolean confirmed) throws IOException {
        Path canonical = validateDirectory(dir, confirmed);
        String now = Instant.now().toString();
        WorkspaceEntry existing = findByPath(canonical.toString());
        String fallbackName = DashboardJson.fileNameOf(canonical);
        String cleanName = (rawName == null || rawName.isBlank())
                ? (fallbackName.isEmpty() ? canonical.toString() : fallbackName)
                : rawName.trim();
        if (cleanName.length() > 80) {
            cleanName = cleanName.substring(0, 80);
        }

        WorkspaceEntry saved;
        if (existing != null) {
            saved = new WorkspaceEntry(
                    existing.id(), cleanName, existing.path(),
                    existing.confirmed() || confirmed, existing.registeredAt(), now);
        } else {
            String id = generateUniqueId(cleanName);
            saved = new WorkspaceEntry(id, cleanName, canonical.toString(), confirmed, now, now);
        }
        entries.put(saved.id(), saved);
        if (activeId == null) {
            activeId = saved.id();
        }
        save();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("registered", true);
        out.put("workspace", saved.toMap(saved.id().equals(activeId)));
        out.put("workspaces", listWorkspaces().get("workspaces"));
        out.put("activeId", activeId);
        return out;
    }

    /**
     * Switches the active workspace atomically by workspace ID or canonical path.
     */
    public synchronized Map<String, Object> switchTo(@Nullable String idOrPath) throws IOException {
        long startNs = System.nanoTime();
        WorkspaceEntry target = resolveExistingEntry(idOrPath);
        Path canonical = validateDirectory(Path.of(target.path()), target.confirmed());
        String now = Instant.now().toString();
        WorkspaceEntry updated = new WorkspaceEntry(
                target.id(), target.name(), canonical.toString(),
                target.confirmed(), target.registeredAt(), now);
        entries.put(updated.id(), updated);
        this.activeId = updated.id();
        save();
        long elapsedMs = Math.max(0L, (System.nanoTime() - startNs) / 1_000_000L);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("switched", true);
        out.put("switchMs", elapsedMs);
        out.put("activeId", updated.id());
        out.put("activePath", updated.path());
        out.put("workspace", updated.toMap(true));
        out.put("workspaces", listWorkspaces().get("workspaces"));
        return out;
    }

    /**
     * Removes a registered non-active workspace by ID or canonical path.
     */
    public synchronized Map<String, Object> remove(@Nullable String idOrPath) throws IOException {
        WorkspaceEntry target = resolveExistingEntry(idOrPath);
        if (target.id().equals(activeId)) {
            throw new IllegalArgumentException(
                    "Cannot remove the currently active workspace; switch to another workspace first");
        }
        entries.remove(target.id());
        save();
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("removed", true);
        out.put("id", target.id());
        out.put("activeId", activeId);
        out.put("workspaces", listWorkspaces().get("workspaces"));
        return out;
    }

    private WorkspaceEntry resolveExistingEntry(@Nullable String idOrPath) {
        if (idOrPath == null || idOrPath.isBlank()) {
            throw new IllegalArgumentException("Workspace id or path is required");
        }
        String clean = idOrPath.trim();
        WorkspaceEntry byId = entries.get(clean);
        if (byId != null) {
            return byId;
        }
        try {
            Path real = Path.of(clean).toRealPath();
            WorkspaceEntry byPath = findByPath(real.toString());
            if (byPath != null) {
                return byPath;
            }
        } catch (IOException ignored) {
            // Fall through to not-found error.
        }
        throw new IllegalArgumentException("Registered workspace not found: " + clean);
    }

    private @Nullable WorkspaceEntry findByPath(String canonicalPath) {
        for (WorkspaceEntry e : entries.values()) {
            if (e.path().equals(canonicalPath)) {
                return e;
            }
        }
        return null;
    }

    private static Path validateDirectory(Path candidate, boolean confirmed) throws IOException {
        if (!Files.exists(candidate) || !Files.isDirectory(candidate)) {
            throw new IllegalArgumentException("Workspace path is not an existing directory: " + candidate);
        }
        Path real = candidate.toRealPath();
        if (!Files.isDirectory(real)) {
            throw new IllegalArgumentException("Canonical workspace path is not a directory: " + real);
        }
        if (!confirmed && !hasBuildRootMarker(real)) {
            throw new IllegalArgumentException(
                    "Directory does not contain pom.xml, build.gradle(.kts), or shaft-dashboard.yaml; "
                            + "pass confirmed=true to register explicitly");
        }
        return real;
    }

    private static boolean hasBuildRootMarker(Path dir) {
        return Files.isRegularFile(dir.resolve("pom.xml"))
                || Files.isRegularFile(dir.resolve("build.gradle"))
                || Files.isRegularFile(dir.resolve("build.gradle.kts"))
                || Files.isRegularFile(dir.resolve("gradlew"))
                || Files.isRegularFile(dir.resolve("gradlew.bat"))
                || Files.isRegularFile(dir.resolve("shaft-dashboard.yaml"));
    }

    private String generateUniqueId(String name) {
        String slug = name.toLowerCase(Locale.ROOT)
                .replaceAll("[^a-z0-9]+", "-")
                .replaceAll("^-+|-+$", "");
        if (slug.isEmpty()) {
            slug = "workspace";
        }
        if (slug.length() > 48) {
            slug = slug.substring(0, 48);
        }
        String candidate = slug;
        int n = 2;
        while (entries.containsKey(candidate)) {
            candidate = slug + "-" + n++;
        }
        return candidate;
    }

    private void loadQuiet() {
        if (!Files.isRegularFile(registryFile) || Files.isSymbolicLink(registryFile)) {
            return;
        }
        try {
            Map<String, Object> root = DashboardJson.parseObject(Files.readString(registryFile, StandardCharsets.UTF_8));
            entries.clear();
            Object rawList = root.get("workspaces");
            if (rawList instanceof List<?> list) {
                for (Object item : list) {
                    if (item instanceof Map<?, ?> m) {
                        Map<String, Object> row = DashboardJson.asObjectMap(m);
                        String id = DashboardJson.str(row, "id", "").trim();
                        String path = DashboardJson.str(row, "path", "").trim();
                        if (id.isEmpty() || path.isEmpty()) {
                            continue;
                        }
                        entries.put(id, new WorkspaceEntry(
                                id,
                                DashboardJson.str(row, "name", id),
                                path,
                                DashboardJson.bool(row, "confirmed", false),
                                DashboardJson.str(row, "registeredAt", ""),
                                DashboardJson.str(row, "lastUsedAt", "")));
                    }
                }
            }
            String storedActive = DashboardJson.str(root, "activeId", "").trim();
            this.activeId = (!storedActive.isEmpty() && entries.containsKey(storedActive))
                    ? storedActive
                    : (entries.isEmpty() ? null : entries.keySet().iterator().next());
        } catch (IOException | RuntimeException ignored) {
            // Corrupt registry starts clean without crashing dashboard startup.
        }
    }

    private void save() throws IOException {
        List<Map<String, Object>> rows = new ArrayList<>(entries.size());
        for (WorkspaceEntry e : entries.values()) {
            rows.add(e.toMap(e.id().equals(activeId)));
        }
        Map<String, Object> root = new LinkedHashMap<>();
        root.put("version", 1);
        root.put("activeId", activeId);
        root.put("workspaces", rows);
        HostEnvSupport.writeOwnerOnly(registryFile, DashboardJson.pretty(root) + "\n");
    }
}
