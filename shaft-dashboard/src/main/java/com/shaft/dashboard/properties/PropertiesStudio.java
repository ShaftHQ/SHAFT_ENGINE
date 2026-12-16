package com.shaft.dashboard.properties;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Secret-safe, comment- and order-preserving editor for tracked SHAFT property files
 * ({@code custom.properties}, {@code TestNG.properties}, {@code cucumber.properties},
 * {@code junit-platform.properties}, {@code Allure.properties}, {@code ExecutionPlatform.properties})
 * under {@code src/main/resources/properties/} and {@code src/test/resources/properties/}.
 *
 * <p>Blocks path traversal and rejects writing credential/secret keys into tracked files (HTTP 400),
 * directing callers to {@link com.shaft.dashboard.secrets.SecretsStore}.
 */
public final class PropertiesStudio {

    /** Allowed tracked SHAFT property filenames (case-insensitive match against canonical names). */
    public static final List<String> ALLOWED_FILENAMES = List.of(
            "custom.properties",
            "TestNG.properties",
            "cucumber.properties",
            "junit-platform.properties",
            "Allure.properties",
            "ExecutionPlatform.properties");

    private static final Set<String> ALLOWED_LOWER = Set.of(
            "custom.properties",
            "testng.properties",
            "cucumber.properties",
            "junit-platform.properties",
            "allure.properties",
            "executionplatform.properties");

    private static final List<String> PROPERTY_ROOTS = List.of(
            "src/main/resources/properties",
            "src/test/resources/properties");

    private static final Pattern SAFE_PROP_KEY = Pattern.compile("^[A-Za-z0-9._-]+$");
    private static final Set<String> NON_SECRET_BOOLEAN_FLAGS = Set.of(
            "capture.api.storesecretslocally");

    private final Path repoRoot;

    /** Creates a properties studio rooted at {@code repoRoot}. */
    public PropertiesStudio(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /**
     * Lists discovered tracked SHAFT property files and their ordered non-secret entries.
     */
    public Map<String, Object> listProperties() throws IOException {
        List<Map<String, Object>> files = new ArrayList<>();
        for (String rootRel : PROPERTY_ROOTS) {
            Path rootDir = repoRoot.resolve(rootRel).normalize();
            if (!Files.isDirectory(rootDir) || Files.isSymbolicLink(rootDir)) {
                continue;
            }
            collectDir(rootDir, rootRel, "", files);
            try (Stream<Path> sub = Files.list(rootDir)) {
                List<Path> profileDirs = sub
                        .filter(p -> Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS) && !Files.isSymbolicLink(p))
                        .sorted()
                        .toList();
                for (Path profDir : profileDirs) {
                    String profName = DashboardJson.fileNameOf(profDir);
                    if (!"default".equals(profName) && DashboardRunValidator.SAFE_TOKEN.matcher(profName).matches()) {
                        collectDir(profDir, rootRel + "/" + profName, profName, files);
                    }
                }
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("allowedFiles", ALLOWED_FILENAMES);
        out.put("allowedRoots", PROPERTY_ROOTS);
        out.put("files", files);
        return out;
    }

    /**
     * Updates or adds keys in a tracked SHAFT property file while preserving comments, blank lines,
     * and existing key ordering. Rejects secret keys with {@link IllegalArgumentException} (HTTP 400)
     * and traversal/disallowed files with {@link SecurityException} (HTTP 403).
     */
    public Map<String, Object> updateProperties(Map<String, Object> body) throws IOException {
        String rawFile = DashboardJson.str(body, "file", "").trim();
        Path target = resolveSafePropertyFile(rawFile);

        Map<String, Object> rawUpdates = DashboardJson.asObjectMap(
                body.containsKey("updates") ? body.get("updates") : body.get("properties"));
        List<String> removals = DashboardJson.asStringList(body.get("removals"));
        if (rawUpdates.isEmpty() && removals.isEmpty()) {
            throw new IllegalArgumentException("No property updates or removals supplied");
        }

        Map<String, String> validatedUpdates = validateUpdates(rawUpdates);
        for (String rem : removals) {
            validateKeySyntax(rem);
        }

        Path parent = target.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }

        List<String> existing = Files.isRegularFile(target)
                ? new ArrayList<>(Files.readAllLines(target, StandardCharsets.UTF_8))
                : new ArrayList<>();
        List<String> merged = mergePreservingCommentsAndOrder(existing, validatedUpdates, Set.copyOf(removals));
        String content = merged.isEmpty() ? "" : String.join("\n", merged) + "\n";
        atomicWrite(target, content);

        Path realRepo = repoRoot.toRealPath();
        String relPath = realRepo.relativize(target).toString().replace('\\', '/');
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("saved", true);
        out.put("file", relPath);
        out.put("updatedKeys", new ArrayList<>(validatedUpdates.keySet()));
        out.put("removedKeys", removals);
        out.put("entries", parseOrderedEntries(merged));
        return out;
    }

    /**
     * Resolves and validates a tracked SHAFT property path strictly inside
     * {@code src/main/resources/properties/} or {@code src/test/resources/properties/}.
     */
    public Path resolveSafePropertyFile(@Nullable String rawRelPath) throws IOException {
        String clean = validatePropertyRelPath(rawRelPath);
        Path realRepo = repoRoot.toRealPath();
        Path candidate = realRepo.resolve(clean).normalize();
        if (!candidate.startsWith(realRepo)) {
            throw new SecurityException("Property file path escapes repository root: " + clean);
        }
        String fileName = DashboardJson.fileNameOf(candidate);
        if (!ALLOWED_LOWER.contains(fileName.toLowerCase(Locale.ROOT))) {
            throw new SecurityException(
                    "File '" + fileName + "' is not an editable tracked SHAFT property file. "
                            + "Secrets belong in SecretsStore (secrets.properties).");
        }
        verifyNoSymlinkEscape(candidate, realRepo, clean);
        return candidate;
    }

    private static String validatePropertyRelPath(@Nullable String rawRelPath) {
        if (rawRelPath == null || rawRelPath.isBlank()) {
            throw new IllegalArgumentException("Property file path ('file') is required");
        }
        String clean = rawRelPath.trim().replace('\\', '/');
        if (clean.indexOf('\0') >= 0 || clean.contains("..") || Path.of(clean).isAbsolute()) {
            throw new SecurityException("Rejected unsafe property file path: " + clean);
        }
        boolean underAllowedRoot = PROPERTY_ROOTS.stream().anyMatch(r -> clean.startsWith(r + "/"));
        if (!underAllowedRoot) {
            throw new SecurityException(
                    "Property file must reside under src/main/resources/properties/ or src/test/resources/properties/: "
                            + clean);
        }
        return clean;
    }

    private static void verifyNoSymlinkEscape(Path candidate, Path realRepo, String clean) throws IOException {
        Path rel = realRepo.relativize(candidate);
        Path cursor = realRepo;
        Path nearestExisting = realRepo;
        for (Path part : rel) {
            cursor = cursor.resolve(part);
            if (Files.isSymbolicLink(cursor)) {
                throw new SecurityException("Rejected symlinked property path component: " + clean);
            }
            if (Files.exists(cursor, LinkOption.NOFOLLOW_LINKS)) {
                nearestExisting = cursor;
            }
        }
        if (!nearestExisting.toRealPath().startsWith(realRepo)) {
            throw new SecurityException("Property file escapes repository root via symlink: " + clean);
        }
    }

    /** Checks whether a property key name represents a secret or credential that must live in SecretsStore. */
    public static boolean isSecretKeyName(String key) {
        String trimmed = key.trim();
        String lower = trimmed.toLowerCase(Locale.ROOT);
        if (NON_SECRET_BOOLEAN_FLAGS.contains(lower)) {
            return false;
        }
        return lower.contains("password")
                || lower.contains("passwd")
                || lower.contains("secret")
                || lower.contains("token")
                || lower.contains("accesskey")
                || lower.contains("access_key")
                || lower.contains("apikey")
                || lower.contains("api_key")
                || lower.contains("privatekey")
                || lower.contains("private_key")
                || lower.contains("credential")
                || lower.contains("passphrase")
                || lower.contains("authkey")
                || lower.contains("auth_key");
    }

    private void collectDir(
            Path dir, String relDir, String profile, List<Map<String, Object>> out) throws IOException {
        try (Stream<Path> s = Files.list(dir)) {
            List<Path> propFiles = s
                    .filter(p -> Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS) && !Files.isSymbolicLink(p))
                    .filter(p -> ALLOWED_LOWER.contains(DashboardJson.fileNameOf(p).toLowerCase(Locale.ROOT)))
                    .sorted()
                    .toList();
            for (Path file : propFiles) {
                List<String> lines = Files.readAllLines(file, StandardCharsets.UTF_8);
                String fileName = DashboardJson.fileNameOf(file);
                Map<String, Object> item = new LinkedHashMap<>();
                item.put("file", relDir + "/" + fileName);
                item.put("fileName", fileName);
                item.put("profile", profile);
                item.put("entries", parseOrderedEntries(lines));
                item.put("lineCount", lines.size());
                out.add(item);
            }
        }
    }

    private static Map<String, String> validateUpdates(Map<String, Object> rawUpdates) {
        Map<String, String> validated = new LinkedHashMap<>();
        for (Map.Entry<String, Object> entry : rawUpdates.entrySet()) {
            String key = validateKeySyntax(entry.getKey());
            if (isSecretKeyName(key)) {
                throw new IllegalArgumentException(
                        "Cannot write secret/credential key '" + key
                                + "' into tracked property files. Store it in SecretsStore (secrets.properties) instead.");
            }
            String val = entry.getValue() == null ? "" : String.valueOf(entry.getValue());
            if (hasControlChars(val)) {
                throw new IllegalArgumentException(
                        "Property value for '" + key + "' contains disallowed control characters");
            }
            validated.put(key, val);
        }
        return validated;
    }

    private static String validateKeySyntax(@Nullable String rawKey) {
        if (rawKey == null || rawKey.isBlank()) {
            throw new IllegalArgumentException("Property key cannot be blank");
        }
        String key = rawKey.trim();
        if (hasControlChars(key) || !SAFE_PROP_KEY.matcher(key).matches()) {
            throw new IllegalArgumentException("Invalid property key syntax: " + key);
        }
        return key;
    }

    private static boolean hasControlChars(String s) {
        return s.indexOf('\r') >= 0 || s.indexOf('\n') >= 0 || s.indexOf('\0') >= 0;
    }

    static List<String> mergePreservingCommentsAndOrder(
            List<String> existingLines, Map<String, String> updates, Set<String> removals) {
        Map<String, String> remaining = new LinkedHashMap<>(updates);
        List<String> out = new ArrayList<>(existingLines.size() + remaining.size());
        for (String line : existingLines) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("#") || trimmed.startsWith("!")) {
                out.add(line);
                continue;
            }
            int sep = findSeparator(line);
            if (sep <= 0) {
                out.add(line);
                continue;
            }
            String key = line.substring(0, sep).trim();
            if (removals.contains(key) && !remaining.containsKey(key)) {
                continue;
            }
            if (remaining.containsKey(key)) {
                String newVal = remaining.remove(key);
                char sepChar = line.charAt(sep);
                out.add(key + sepChar + newVal);
            } else {
                out.add(line);
            }
        }
        for (Map.Entry<String, String> extra : remaining.entrySet()) {
            out.add(extra.getKey() + "=" + extra.getValue());
        }
        return out;
    }

    private static List<Map<String, String>> parseOrderedEntries(List<String> lines) {
        List<Map<String, String>> entries = new ArrayList<>();
        StringBuilder pendingComment = new StringBuilder();
        for (String line : lines) {
            String trimmed = line.trim();
            if (trimmed.isEmpty()) {
                pendingComment.setLength(0);
                continue;
            }
            if (trimmed.startsWith("#") || trimmed.startsWith("!")) {
                if (!pendingComment.isEmpty()) {
                    pendingComment.append(' ');
                }
                pendingComment.append(trimmed.substring(1).trim());
                continue;
            }
            int sep = findSeparator(line);
            if (sep <= 0) {
                pendingComment.setLength(0);
                continue;
            }
            String key = line.substring(0, sep).trim();
            String val = line.substring(sep + 1);
            Map<String, String> row = new LinkedHashMap<>();
            row.put("key", key);
            row.put("value", isSecretKeyName(key) ? "***" : val);
            row.put("comment", pendingComment.toString());
            entries.add(row);
            pendingComment.setLength(0);
        }
        return entries;
    }

    private static int findSeparator(String line) {
        int eq = line.indexOf('=');
        int colon = line.indexOf(':');
        if (eq < 0) {
            return colon;
        }
        if (colon < 0) {
            return eq;
        }
        return Math.min(eq, colon);
    }

    private static void atomicWrite(Path dest, String content) throws IOException {
        Path parent = dest.getParent();
        if (parent == null) {
            throw new IOException("No parent directory for " + dest);
        }
        Path tmp = Files.createTempFile(parent, "shaft-props-", ".tmp");
        try {
            Files.writeString(tmp, content, StandardCharsets.UTF_8);
            try {
                Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (AtomicMoveNotSupportedException ignored) {
                Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING);
            }
        } finally {
            Files.deleteIfExists(tmp);
        }
    }
}
