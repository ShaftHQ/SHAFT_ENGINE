package com.shaft.commandline.session;

import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.util.Json;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * Persists the current {@link SessionInfo} as JSON at {@code <baseDir>/cli-session.json}.
 */
public final class SessionStore {

    private static final String FILE_NAME = "cli-session.json";

    private final Path baseDir;

    /**
     * Creates a store rooted at {@code <user.home>/.shaft}.
     */
    public SessionStore() {
        this(Path.of(System.getProperty("user.home"), ".shaft"));
    }

    /**
     * Creates a store rooted at the given directory, for tests.
     *
     * @param baseDir the directory the session file lives in
     */
    public SessionStore(Path baseDir) {
        this.baseDir = baseDir;
    }

    /**
     * @return the path to the session file, whether or not it currently exists
     */
    public Path path() {
        return baseDir.resolve(FILE_NAME);
    }

    static String sanitizeSessionName(@Nullable String sessionName) {
        if (sessionName == null || sessionName.isBlank() || "default".equalsIgnoreCase(sessionName.trim())) {
            return "default";
        }
        String sanitized = sessionName.trim().replaceAll("[^A-Za-z0-9._-]", "-");
        if (".".equals(sanitized) || "..".equals(sanitized) || sanitized.contains("..")) {
            throw new IllegalArgumentException("Invalid session name: " + sessionName);
        }
        return sanitized;
    }

    /** Returns a named session store while keeping "default" at cli-session.json. */
    public SessionStore forName(@Nullable String sessionName) {
        String sanitized = sanitizeSessionName(sessionName);
        if ("default".equals(sanitized)) {
            return this;
        }
        Path sessionsRoot = baseDir.resolve("sessions").normalize();
        Path target = sessionsRoot.resolve(sanitized).normalize();
        if (!target.startsWith(sessionsRoot) || target.equals(sessionsRoot)) {
            throw new IllegalArgumentException("Invalid session name: " + sessionName);
        }
        return new SessionStore(target);
    }

    /** Returns the base directory storing persisted session files. */
    public Path rootDir() {
        return baseDir;
    }

    /** Lists all persisted session names under this store. */
    public List<String> listSessionNames() {
        List<String> names = new ArrayList<>();
        if (Files.isRegularFile(path())) {
            names.add("default");
        }
        Path sessionsRoot = baseDir.resolve("sessions");
        if (Files.isDirectory(sessionsRoot)) {
            try (var stream = Files.list(sessionsRoot)) {
                stream.filter(Files::isDirectory)
                        .filter(dir -> Files.isRegularFile(dir.resolve(FILE_NAME)))
                        .map(Path::getFileName)
                        .filter(java.util.Objects::nonNull)
                        .map(Path::toString)
                        .sorted()
                        .forEach(names::add);
            } catch (IOException ignored) {
                // Best-effort enumeration.
            }
        }
        return names;
    }

    /** Returns the active selected session name (defaults to {@code "default"}). */
    public String currentSessionName() {
        Path marker = baseDir.resolve("current-session");
        if (!Files.isRegularFile(marker)) {
            return "default";
        }
        try {
            return sanitizeSessionName(Files.readString(marker, StandardCharsets.UTF_8).trim());
        } catch (IOException | IllegalArgumentException ignored) {
            return "default";
        }
    }

    /** Persists the active selected session name. */
    public void setCurrentSessionName(String sessionName) {
        String target = sanitizeSessionName(sessionName);
        Path dest = baseDir.resolve("current-session");
        Path tmp = baseDir.resolve(".current-session." + ProcessHandle.current().pid() + "." + System.nanoTime() + ".tmp");
        try {
            Files.createDirectories(baseDir);
            Files.writeString(tmp, target + System.lineSeparator(), StandardCharsets.UTF_8);
            moveReplacing(tmp, dest);
        } catch (IOException exception) {
            throw new McpException("Could not save active session selection: " + exception.getMessage(), exception);
        } finally {
            try {
                Files.deleteIfExists(tmp);
            } catch (IOException ignored) {
                // Best-effort temp cleanup.
            }
        }
    }

    /**
     * Loads the persisted session, tolerating a missing or corrupt file.
     *
     * @return the persisted session, or empty if none is stored or it cannot be parsed
     */
    public Optional<SessionInfo> load() {
        Path file = path();
        if (!Files.isRegularFile(file)) {
            return Optional.empty();
        }
        try {
            return Optional.ofNullable(Json.MAPPER.readValue(file.toFile(), SessionInfo.class));
        } catch (RuntimeException exception) {
            return Optional.empty();
        }
    }

    /**
     * Persists the session, writing atomically via a temp file plus move-replace.
     *
     * @param info the session to persist
     */
    public void save(SessionInfo info) {
        try {
            Files.createDirectories(baseDir);
        } catch (IOException exception) {
            throw new McpException("Could not create session directory '" + baseDir + "': "
                    + exception.getMessage(), exception);
        }
        Path destination = path();
        Path temporary = baseDir.resolve("." + FILE_NAME + "." + ProcessHandle.current().pid() + ".tmp");
        try {
            Json.MAPPER.writeValue(temporary.toFile(), info);
            moveReplacing(temporary, destination);
        } catch (RuntimeException | IOException exception) {
            throw new McpException("Could not write session file '" + destination + "': "
                    + exception.getMessage(), exception);
        } finally {
            try {
                Files.deleteIfExists(temporary);
            } catch (IOException ignored) {
                // Best-effort cleanup; the move already published or failed above.
            }
        }
    }

    /**
     * Deletes the session file if present.
     */
    public void clear() {
        try {
            Files.deleteIfExists(path());
        } catch (IOException exception) {
            throw new McpException("Could not remove session file '" + path() + "': "
                    + exception.getMessage(), exception);
        }
    }

    private static void moveReplacing(Path temporary, Path destination) throws IOException {
        try {
            Files.move(temporary, destination, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException exception) {
            Files.move(temporary, destination, StandardCopyOption.REPLACE_EXISTING);
        }
    }
}
