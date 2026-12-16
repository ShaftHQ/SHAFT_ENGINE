package com.shaft.dashboard.secrets;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.DashboardRunValidator;
import com.shaft.dashboard.internal.HostEnvSupport;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.stream.Stream;

/**
 * Schema-driven, masked secrets and session-JWT store backed by
 * {@code src/main/resources/properties/secrets.properties} (POSIX {@code 0600}).
 * Never returns raw secret values in HTTP responses or SSE logs.
 */
public final class SecretsStore {

    private static final String SECRETS_REL = "src/main/resources/properties/secrets.properties";

    /**
     * Parsed JWT claims metadata (never includes the raw token).
     */
    public record JwtMetadata(long iatEpochSec, long expEpochSec, long remainingMinutes, boolean expired) {}

    private final Path repoRoot;

    /** Creates a secrets store rooted at {@code repoRoot}. */
    public SecretsStore(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /** Returns masked status of all discovered secret keys and session JWT files (zero raw secret values). */
    public Map<String, Object> getMaskedStatus() {
        Path secretsFile = repoRoot.resolve(SECRETS_REL);
        Properties stored = loadPropertiesQuiet(secretsFile);
        Map<String, String> schemaHints = discoverExampleKeys();

        Set<String> allKeys = new LinkedHashSet<>(schemaHints.keySet());
        for (String name : stored.stringPropertyNames()) {
            allKeys.add(name);
        }

        List<Map<String, Object>> keyRows = new ArrayList<>();
        for (String key : allKeys) {
            String val = stored.getProperty(key);
            String envVal = System.getenv(key);
            boolean configuredInFile = isConfiguredValue(val);
            boolean configuredInEnv = isConfiguredValue(envVal);
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("key", key);
            row.put("configured", configuredInFile || configuredInEnv);
            row.put("source", configuredInFile ? "secrets.properties" : (configuredInEnv ? "env" : "unset"));
            row.put("hint", schemaHints.getOrDefault(key, ""));
            keyRows.add(row);
        }

        List<Map<String, Object>> sessionTokens = discoverSessionTokens();

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("secretsFile", SECRETS_REL);
        out.put("exists", Files.isRegularFile(secretsFile));
        out.put("keys", keyRows);
        out.put("sessionTokens", sessionTokens);
        return out;
    }

    /**
     * Returns all discovered secret key names (from {@code secrets.properties} and {@code .example} schemas)
     * without exposing any secret values.
     *
     * @return ordered set of secret key names
     */
    public Set<String> discoverSecretKeys() {
        Properties stored = loadPropertiesQuiet(repoRoot.resolve(SECRETS_REL));
        Set<String> allKeys = new LinkedHashSet<>(discoverExampleKeys().keySet());
        allKeys.addAll(stored.stringPropertyNames());
        return Set.copyOf(allKeys);
    }

    /**
     * Checks whether {@code text} contains any non-trivial literal secret stored in {@code secrets.properties}.
     *
     * @param text text to scan (e.g. an exported CI workflow)
     * @return {@code true} when a stored secret value appears literally
     */
    public boolean containsAnySecretValue(@Nullable String text) {
        if (text == null || text.isEmpty()) {
            return false;
        }
        Properties stored = loadPropertiesQuiet(repoRoot.resolve(SECRETS_REL));
        for (String name : stored.stringPropertyNames()) {
            String val = stored.getProperty(name);
            if (val != null && val.length() >= 4 && text.contains(val)) {
                return true;
            }
        }
        return false;
    }

    /**
     * Updates or clears keys in {@code secrets.properties} with POSIX {@code 0600} permissions,
     * rejecting control characters ({@code \r}, {@code \n}, {@code \0}) with {@link IllegalArgumentException}.
     *
     * @param updates map of secret key to new value (blank removes/unsets value)
     * @return masked confirmation map (never echoes secret values)
     * @throws IOException if writing fails
     */
    public Map<String, Object> updateSecrets(@Nullable Map<String, Object> updates) throws IOException {
        if (updates == null || updates.isEmpty()) {
            throw new IllegalArgumentException("No secret keys supplied");
        }
        String sessionFile = DashboardJson.str(updates, "sessionFile", "").trim();
        if (!sessionFile.isEmpty()) {
            return updateSessionJson(sessionFile, updates);
        }
        Map<String, Object> rawProps = updates.get("properties") instanceof Map<?, ?> pm
                ? DashboardJson.asObjectMap(pm)
                : updates;
        Map<String, String> validated = validateUpdates(rawProps);
        Path secretsFile = repoRoot.resolve(SECRETS_REL).normalize();
        if (!secretsFile.startsWith(repoRoot)) {
            throw new SecurityException("Secrets path escapes repository root");
        }
        Path parent = secretsFile.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }

        if (Files.isSymbolicLink(secretsFile)) {
            throw new SecurityException("Refusing to read or overwrite symlinked secrets.properties");
        }
        List<String> lines = Files.isRegularFile(secretsFile)
                ? new ArrayList<>(Files.readAllLines(secretsFile, StandardCharsets.UTF_8))
                : new ArrayList<>();
        List<String> merged = mergePropertyLines(lines, validated);
        HostEnvSupport.writeOwnerOnly(secretsFile, String.join("\n", merged) + "\n");

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("saved", true);
        out.put("updatedKeys", new ArrayList<>(validated.keySet()));
        out.put("status", getMaskedStatus());
        return out;
    }

    private Map<String, Object> updateSessionJson(String sessionRel, Map<String, Object> body) throws IOException {
        Path target = resolveSafeSessionJsonPath(sessionRel);
        String field = DashboardJson.str(body, "field", "token").trim();
        if (!DashboardRunValidator.SAFE_TOKEN.matcher(field).matches() || hasControlChars(field)) {
            throw new IllegalArgumentException("Invalid session field name: " + field);
        }
        String rawToken = resolveIncomingSessionToken(body);
        if (hasControlChars(rawToken)) {
            throw new IllegalArgumentException("Session token contains disallowed control characters");
        }
        Path parent = target.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Map<String, Object> payload = Files.isRegularFile(target)
                ? DashboardJson.parseObject(Files.readString(target, StandardCharsets.UTF_8))
                : new LinkedHashMap<>();
        if (rawToken.isBlank()) {
            payload.remove(field);
        } else {
            payload.put(field, rawToken.trim());
        }
        HostEnvSupport.writeOwnerOnly(target, DashboardJson.pretty(payload) + "\n");
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("saved", true);
        out.put("sessionFile", repoRoot.relativize(target).toString().replace('\\', '/'));
        out.put("status", getMaskedStatus());
        return out;
    }

    private Path resolveSafeSessionJsonPath(String sessionRel) {
        if (sessionRel.contains("..") || sessionRel.contains("\\") || hasControlChars(sessionRel)
                || !sessionRel.toLowerCase(Locale.ROOT).endsWith(".json")) {
            throw new IllegalArgumentException("Invalid session JSON path: " + sessionRel);
        }
        Path target = repoRoot.resolve(sessionRel).normalize();
        if (!target.startsWith(repoRoot) || Files.isSymbolicLink(target)) {
            throw new SecurityException("Session JSON path escapes repository or is a symlink");
        }
        return target;
    }

    private static String resolveIncomingSessionToken(Map<String, Object> body) {
        return DashboardJson.str(body, "sessionToken",
                DashboardJson.str(body, "sessionId", DashboardJson.str(body, "token", "")));
    }

    /**
     * Resolves a secret value for internal execution (e.g., {@code CloudProvider}),
     * preferring {@code secrets.properties} and falling back to environment variables.
     *
     * @param key secret property key
     * @return secret value or {@code null} when unconfigured
     */
    public @Nullable String resolveSecret(String key) {
        if (key.isBlank()) {
            return null;
        }
        Properties stored = loadPropertiesQuiet(repoRoot.resolve(SECRETS_REL));
        String fileVal = stored.getProperty(key);
        if (isConfiguredValue(fileVal)) {
            return fileVal;
        }
        String envVal = System.getenv(key);
        return isConfiguredValue(envVal) ? envVal : null;
    }

    private static boolean isConfiguredValue(@Nullable String val) {
        if (val == null || val.isBlank()) {
            return false;
        }
        String upper = val.trim().toUpperCase(Locale.ROOT);
        return !upper.startsWith("YOUR_") && !upper.contains("PASTE");
    }

    /** Redacts any configured secret values from {@code text} before emitting logs. */
    public String redact(@Nullable String text) {
        if (text == null || text.isEmpty()) {
            return "";
        }
        String out = text;
        Properties stored = loadPropertiesQuiet(repoRoot.resolve(SECRETS_REL));
        for (String name : stored.stringPropertyNames()) {
            String val = stored.getProperty(name);
            if (val != null && val.length() >= 4) {
                out = out.replace(val, "***");
            }
        }
        return out;
    }

    /** Discovers JWT session files and parses {@code exp}/{@code iat} metadata without exposing tokens. */
    public List<Map<String, Object>> discoverSessionTokens() {
        List<Map<String, Object>> out = new ArrayList<>();
        List<Path> candidates = findSessionJsonFiles();
        for (Path file : candidates) {
            inspectSessionFile(file, out);
        }
        return out;
    }

    private void inspectSessionFile(Path file, List<Map<String, Object>> out) {
        try {
            Map<String, Object> parsed = DashboardJson.parseObject(Files.readString(file, StandardCharsets.UTF_8));
            String rel = repoRoot.relativize(file).toString().replace('\\', '/');
            inspectSessionMap(rel, parsed, out);
            Object nestedProps = parsed.get("properties");
            if (nestedProps instanceof Map<?, ?> propsMap) {
                inspectSessionMap(rel, DashboardJson.asObjectMap(propsMap), out);
            }
        } catch (IOException | RuntimeException ignored) {
            // Malformed or unreadable session JSON skipped cleanly.
        }
    }

    private static void inspectSessionMap(String rel, Map<String, Object> map, List<Map<String, Object>> out) {
        for (Map.Entry<String, Object> entry : map.entrySet()) {
            if (!(entry.getValue() instanceof String s)) {
                continue;
            }
            String keyLower = entry.getKey().toLowerCase(Locale.ROOT);
            boolean placeholderToken = !isConfiguredValue(s)
                    && (keyLower.contains("token") || keyLower.contains("jwt") || keyLower.contains("session"));
            if (!placeholderToken && !looksLikeJwt(s)) {
                continue;
            }
            JwtMetadata meta = looksLikeJwt(s) ? parseJwtMetadata(s, Instant.now().getEpochSecond()) : null;
            Map<String, Object> row = new LinkedHashMap<>();
            row.put("file", rel);
            row.put("key", entry.getKey());
            row.put("configured", isConfiguredValue(s));
            if (meta != null) {
                row.put("hasExpClaim", true);
                row.put("iat", meta.iatEpochSec());
                row.put("exp", meta.expEpochSec());
                row.put("remainingMinutes", meta.remainingMinutes());
                row.put("expired", meta.expired());
            } else {
                row.put("hasExpClaim", false);
                row.put("iat", 0L);
                row.put("exp", 0L);
                row.put("remainingMinutes", 0L);
                row.put("expired", placeholderToken);
            }
            out.add(row);
        }
    }

    /** Parses JWT {@code iat} and {@code exp} claims without logging or retaining raw token bytes. */
    public static @Nullable JwtMetadata parseJwtMetadata(@Nullable String jwt, long nowEpochSec) {
        if (!looksLikeJwt(jwt) || jwt == null) {
            return null;
        }
        String[] parts = jwt.trim().split("\\.", -1);
        if (parts.length < 2) {
            return null;
        }
        try {
            byte[] decoded = Base64.getUrlDecoder().decode(parts[1]);
            Map<String, Object> claims = DashboardJson.parseObject(new String(decoded, StandardCharsets.UTF_8));
            long exp = DashboardJson.longVal(claims.get("exp"), 0L);
            long iat = DashboardJson.longVal(claims.get("iat"), 0L);
            if (exp <= 0L) {
                return null;
            }
            long remSec = exp - nowEpochSec;
            long remMin = Math.floorDiv(remSec, 60L);
            return new JwtMetadata(iat, exp, remMin, remSec <= 0L);
        } catch (IllegalArgumentException e) {
            return null;
        }
    }

    private static boolean looksLikeJwt(@Nullable String s) {
        if (s == null) {
            return false;
        }
        String trimmed = s.trim();
        int first = trimmed.indexOf('.');
        int second = first >= 0 ? trimmed.indexOf('.', first + 1) : -1;
        return first > 0 && second > first + 1 && trimmed.length() > 20;
    }

    private List<Path> findSessionJsonFiles() {
        Set<Path> out = new LinkedHashSet<>();
        for (String dirRel : List.of(".", ".shaft-dashboard", "target", "src/test/resources", "src/test/resources/testDataFiles")) {
            Path dir = ".".equals(dirRel) ? repoRoot : repoRoot.resolve(dirRel);
            if (!Files.isDirectory(dir)) {
                continue;
            }
            int depth = dirRel.endsWith("testDataFiles") ? 2 : 1;
            try (Stream<Path> s = Files.walk(dir, depth)) {
                s.filter(p -> !Files.isSymbolicLink(p) && Files.isRegularFile(p))
                        .filter(p -> {
                            String n = DashboardJson.fileNameOf(p).toLowerCase(Locale.ROOT);
                            return n.endsWith(".json") && (n.contains("session") || n.startsWith("login"));
                        })
                        .sorted()
                        .forEach(out::add);
            } catch (IOException ignored) {
                // Ignore unreadable directory.
            }
        }
        return new ArrayList<>(out);
    }

    private Map<String, String> discoverExampleKeys() {
        Map<String, String> hints = new LinkedHashMap<>();
        for (String rel : List.of(
                "src/main/resources/properties/secrets.properties.example",
                "src/test/resources/properties/secrets.properties.example",
                "src/main/resources/properties/secrets.example.properties")) {
            Path example = repoRoot.resolve(rel);
            if (!Files.isRegularFile(example) || Files.isSymbolicLink(example)) {
                continue;
            }
            Properties p = loadPropertiesQuiet(example);
            for (String key : p.stringPropertyNames()) {
                hints.putIfAbsent(key, rel);
            }
        }
        return hints;
    }

    private static Map<String, String> validateUpdates(Map<String, Object> updates) {
        Map<String, String> clean = new LinkedHashMap<>();
        for (Map.Entry<String, Object> entry : updates.entrySet()) {
            String key = entry.getKey();
            if (key == null || hasControlChars(key) || !DashboardRunValidator.SAFE_TOKEN.matcher(key.trim()).matches()) {
                throw new IllegalArgumentException("Invalid secret key: " + key);
            }
            String val = entry.getValue() == null ? "" : String.valueOf(entry.getValue());
            if (hasControlChars(val)) {
                throw new IllegalArgumentException(
                        "Secret value for '" + key.trim() + "' contains disallowed control characters");
            }
            clean.put(key.trim(), val);
        }
        return clean;
    }

    private static boolean hasControlChars(String s) {
        return s.indexOf('\r') >= 0 || s.indexOf('\n') >= 0 || s.indexOf('\0') >= 0;
    }

    private static List<String> mergePropertyLines(List<String> existing, Map<String, String> updates) {
        Map<String, String> remaining = new LinkedHashMap<>(updates);
        List<String> out = new ArrayList<>(existing.size() + remaining.size());
        for (String line : existing) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("#") || trimmed.startsWith("!")) {
                out.add(line);
                continue;
            }
            int sep = findKeySeparator(line);
            if (sep <= 0) {
                out.add(line);
                continue;
            }
            String key = line.substring(0, sep).trim();
            if (remaining.containsKey(key)) {
                String newVal = remaining.remove(key);
                if (newVal != null && !newVal.isEmpty()) {
                    out.add(key + "=" + escapePropertyValue(newVal));
                }
            } else {
                out.add(line);
            }
        }
        for (Map.Entry<String, String> extra : remaining.entrySet()) {
            if (!extra.getValue().isEmpty()) {
                out.add(extra.getKey() + "=" + escapePropertyValue(extra.getValue()));
            }
        }
        return out;
    }

    private static int findKeySeparator(String line) {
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

    private static String escapePropertyValue(String v) {
        return v.replace("\\", "\\\\");
    }

    private static Properties loadPropertiesQuiet(Path file) {
        Properties props = new Properties();
        if (!Files.isRegularFile(file) || Files.isSymbolicLink(file)) {
            return props;
        }
        try (InputStream is = Files.newInputStream(file)) {
            props.load(new java.io.InputStreamReader(is, StandardCharsets.UTF_8));
        } catch (IOException ignored) {
            // Unreadable secrets file returns empty properties.
        }
        return props;
    }
}
