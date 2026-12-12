package com.shaft.properties.internal;

import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import javax.annotation.Nullable;
import java.io.IOException;
import java.io.InputStream;
import java.io.StringReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Shared SHAFT property catalog, static validator, Levenshtein suggestion engine, profile
 * inspector, {@code Platform x Execution} target matrix validator, and secrets guardrail helper (#8339).
 */
public final class PropertyCatalogService {
    private static final ObjectMapper MAPPER = new ObjectMapper();
    private static final String CATALOG_RESOURCE = "/META-INF/shaft-engine/property-catalog.json";
    private static final Pattern SECRET_KEY = Pattern.compile(
            "(?i).*(password|passwd|secret|token|access[._-]?key|api[._-]?key|private[._-]?key).*");
    private static final String REDACTED = "[REDACTED]";
    private static final Set<String> IGNORED_PROFILE_DIRS = Set.of("default", "custom");
    private static final Set<String> SKIPPED_FILES = Set.of("log4j2.properties", "junit-platform.properties",
            "reportportal.properties", "cucumber.properties", "customwebdrivercapabilities.properties");
    private static final List<String> PASS_THROUGH_PREFIXES = List.of(
            "mobile_", "appium:", "browserStack.", "lambdaTest.", "capabilities.");
    private static final List<String> LEGACY_SECRETS = List.of(
            "src/main/resources/secrets.properties", "src/test/resources/secrets.properties");

    private static final class CatalogHolder {
        static final List<PropertyEntry> ENTRIES = parseCatalog();
        static final Map<String, PropertyEntry> BY_KEY = indexByKey(ENTRIES);
    }

    /** One property entry loaded from {@code META-INF/shaft-engine/property-catalog.json}. */
    public record PropertyEntry(
            String key,
            String ownerInterface,
            String category,
            String type,
            String defaultValue,
            List<String> enumValues,
            boolean secret,
            String description) {
    }

    /** Validation diagnostic with optional closest-key suggestion. */
    public record ValidationFinding(
            String severity,
            String code,
            String file,
            String key,
            String message,
            String suggestion) {
    }

    private PropertyCatalogService() {
        throw new IllegalStateException("Utility class");
    }

    /** Loads all bundled SHAFT {@code @Key} definitions from classpath resources. */
    public static List<PropertyEntry> loadCatalog() {
        return CatalogHolder.ENTRIES;
    }

    private static List<PropertyEntry> parseCatalog() {
        try (InputStream stream = PropertyCatalogService.class.getResourceAsStream(CATALOG_RESOURCE)) {
            if (stream == null) {
                return List.of();
            }
            JsonNode root = MAPPER.readTree(stream);
            List<PropertyEntry> entries = new ArrayList<>();
            for (JsonNode node : root.path("properties")) {
                List<String> enumValues = new ArrayList<>();
                for (JsonNode val : node.path("enumValues")) {
                    enumValues.add(val.asText(""));
                }
                entries.add(new PropertyEntry(
                        node.path("key").asText(""),
                        node.path("ownerInterface").asText(""),
                        node.path("category").asText(""),
                        node.path("type").asText("String"),
                        node.path("defaultValue").asText(""),
                        List.copyOf(enumValues),
                        node.path("secret").asBoolean(false),
                        node.path("description").asText("")));
            }
            return List.copyOf(entries);
        } catch (IOException | RuntimeException exception) {
            throw new IllegalStateException("Failed to load bundled property-catalog.json", exception);
        }
    }

    /** Filters catalog properties by optional category/owner interface and search query. */
    public static List<PropertyEntry> list(@Nullable String category, @Nullable String query) {
        String cat = category == null ? "" : category.trim().toLowerCase(Locale.ROOT);
        String q = query == null ? "" : query.trim().toLowerCase(Locale.ROOT);
        return loadCatalog().stream()
                .filter(entry -> cat.isEmpty()
                        || entry.category().equalsIgnoreCase(cat)
                        || entry.ownerInterface().equalsIgnoreCase(cat))
                .filter(entry -> q.isEmpty()
                        || entry.key().toLowerCase(Locale.ROOT).contains(q)
                        || entry.description().toLowerCase(Locale.ROOT).contains(q))
                .toList();
    }

    /** Validates project properties, profiles, secret hygiene, and Platform x Execution target matrix. */
    public static Map<String, Object> validate(
            @Nullable Path projectRoot,
            @Nullable String profile,
            @Nullable String platform,
            @Nullable String execution,
            @Nullable String deviceOs,
            @Nullable String appAlias) {
        Path root = normalizeRoot(projectRoot);
        Map<String, PropertyEntry> byKey = catalogByKey();
        List<ValidationFinding> findings = new ArrayList<>();
        List<Path> propFiles = discoverPropertyFiles(root, profile);

        if (!isGitignoreSecretsConfigured(root) && hasAnySecretsFile(root)) {
            findings.add(new ValidationFinding("WARN", "SECRETS_NOT_GITIGNORED", ".gitignore", "",
                    "secrets.properties exists without an entry in .gitignore.",
                    "Run `shaft-cli properties init-secrets` to update .gitignore."));
        }
        for (String leg : LEGACY_SECRETS) {
            if (Files.isRegularFile(root.resolve(leg))) {
                findings.add(new ValidationFinding("WARN", "DEPRECATED_SECRETS_LOCATION", leg, "",
                        "Legacy secrets location is deprecated.",
                        "Move secrets to `src/main/resources/properties/secrets.properties`."));
            }
        }

        for (Path file : propFiles) {
            validatePropertyFile(root, file, byKey, findings);
        }
        validateTargetMatrix(platform, execution, deviceOs, appAlias, findings);

        boolean hasErrors = findings.stream().anyMatch(f -> "ERROR".equals(f.severity()));
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("passed", !hasErrors);
        out.put("filesScanned", propFiles.size());
        out.put("findingCount", findings.size());
        out.put("findings", findings);
        return out;
    }

    private static void validatePropertyFile(
            Path root,
            Path file,
            Map<String, PropertyEntry> byKey,
            List<ValidationFinding> findings) {
        String rel = root.relativize(file).toString().replace('\\', '/');
        boolean isSecretsFile = isSecretsFileName(file);
        Path fn = file.getFileName();
        boolean skipUnknown = fn != null && SKIPPED_FILES.contains(fn.toString().toLowerCase(Locale.ROOT));
        Map<String, String> loaded = loadPropertiesFile(file);
        for (Map.Entry<String, String> entry : loaded.entrySet()) {
            String key = entry.getKey();
            String val = entry.getValue();
            if (!isSecretsFile && isSecretKey(key, byKey) && isPlaintextSecret(val)) {
                findings.add(new ValidationFinding("ERROR", "PLAINTEXT_SECRET", rel, key,
                        "Plaintext credential in committed properties file.",
                        "Move `" + key + "` to gitignored `src/main/resources/properties/secrets.properties`."));
            }
            if (PASS_THROUGH_PREFIXES.stream().anyMatch(key::startsWith)) {
                continue;
            }
            PropertyEntry spec = byKey.get(key);
            if (spec == null) {
                if (!skipUnknown) {
                    String closest = findClosestKey(key, byKey.keySet());
                    findings.add(new ValidationFinding("WARN", "UNKNOWN_PROPERTY_KEY", rel, key,
                            "Unrecognized SHAFT property key `" + key + "`.",
                            closest.isBlank() ? "" : "Did you mean `" + closest + "`?"));
                }
                continue;
            }
            validateValueTypeAndEnum(spec, val, rel, findings);
        }
    }

    /** Computes resolved effective properties with provenance and masked secret values. */
    public static Map<String, Object> effective(
            @Nullable Path projectRoot,
            @Nullable String profile,
            @Nullable Map<String, String> jvmOverrides) {
        Path root = normalizeRoot(projectRoot);
        Map<String, PropertyEntry> byKey = catalogByKey();
        Map<String, Map<String, Object>> resolved = new TreeMap<>();
        for (PropertyEntry entry : byKey.values()) {
            resolved.put(entry.key(), effectiveEntry(
                    entry.defaultValue(), "default", entry.secret()));
        }
        for (String res : List.of("src/main/resources", "src/test/resources")) {
            applySingleFile(root.resolve(res + "/custom.properties"), "custom.properties", false, resolved, byKey);
            applySingleFile(root.resolve(res + "/secrets.properties"), "secrets.properties", true, resolved, byKey);
        }
        applyFileLayer(root.resolve("src/main/resources/properties"), "properties", resolved, byKey);
        applyFileLayer(root.resolve("src/test/resources/properties"), "properties", resolved, byKey);
        if (profile != null && !profile.isBlank()) {
            String p = profile.trim();
            applyFileLayer(root.resolve("src/main/resources/properties/" + p), "profile:" + p, resolved, byKey);
            applyFileLayer(root.resolve("src/test/resources/properties/" + p), "profile:" + p, resolved, byKey);
        }
        if (jvmOverrides != null) {
            for (Map.Entry<String, String> ov : jvmOverrides.entrySet()) {
                Map<String, Object> prev = resolved.get(ov.getKey());
                boolean secret = (prev != null && Boolean.TRUE.equals(prev.get("secret"))) || isSecretKey(ov.getKey(), byKey);
                resolved.put(ov.getKey(), effectiveEntry(ov.getValue(), "jvm_arg", secret));
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("profile", profile == null ? "" : profile.trim());
        out.put("propertyCount", resolved.size());
        out.put("effective", resolved);
        return out;
    }

    /** Discovers profile directories under {@code src/{main,test}/resources/properties/*} and overridden keys. */
    public static Map<String, Object> profiles(@Nullable Path projectRoot) {
        Path root = normalizeRoot(projectRoot);
        Map<String, Map<String, String>> discovered = new TreeMap<>();
        for (String sourceRoot : List.of("src/main/resources/properties", "src/test/resources/properties")) {
            Path dir = root.resolve(sourceRoot);
            if (!Files.isDirectory(dir)) {
                continue;
            }
            try (Stream<Path> children = Files.list(dir)) {
                children.filter(Files::isDirectory).forEach(sub -> {
                    Path namePath = sub.getFileName();
                    if (namePath == null) {
                        return;
                    }
                    String name = namePath.toString();
                    if (IGNORED_PROFILE_DIRS.contains(name.toLowerCase(Locale.ROOT))) {
                        return;
                    }
                    Map<String, String> overrides = discovered.computeIfAbsent(name, ignored -> new TreeMap<>());
                    Map<String, PropertyEntry> byKey = catalogByKey();
                    for (Path prop : discoverInDir(sub)) {
                        boolean secFile = isSecretsFileName(prop);
                        loadPropertiesFile(prop).forEach((k, v) ->
                                overrides.put(k, (secFile || isSecretKey(k, byKey)) ? REDACTED : v));
                    }
                });
            } catch (IOException ignored) {
                // Unreadable property directory yields no profile overrides for that subtree.
            }
        }
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("schemaVersion", "1.0");
        out.put("profileCount", discovered.size());
        out.put("profiles", discovered);
        return out;
    }

    /** Creates or verifies {@code secrets.properties.example}, gitignored {@code secrets.properties}, and {@code .gitignore}. */
    public static Map<String, Object> initSecrets(@Nullable Path projectRoot) {
        Path root = normalizeRoot(projectRoot);
        try {
            Path resources = root.resolve("src/main/resources/properties");
            Files.createDirectories(resources);
            Path example = resources.resolve("secrets.properties.example");
            boolean createdExample = false;
            if (!Files.isRegularFile(example)) {
                Files.writeString(example,
                        "# Copy values to gitignored src/main/resources/properties/secrets.properties.\n"
                                + "# browserStack.accessKey=\n"
                                + "# jiraAccessToken=\n",
                        StandardCharsets.UTF_8);
                createdExample = true;
            }
            Path secrets = resources.resolve("secrets.properties");
            boolean createdSecrets = false;
            if (!Files.isRegularFile(secrets)) {
                Files.writeString(secrets,
                        "# Local secrets only (gitignored). Never commit credentials.\n",
                        StandardCharsets.UTF_8);
                createdSecrets = true;
            }
            boolean updatedGitignore = ensureGitignoreSecrets(root);
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("schemaVersion", "1.0");
            out.put("examplePath", root.relativize(example).toString().replace('\\', '/'));
            out.put("secretsPath", root.relativize(secrets).toString().replace('\\', '/'));
            out.put("createdExample", createdExample);
            out.put("createdSecrets", createdSecrets);
            out.put("updatedGitignore", updatedGitignore);
            List<String> warnings = LEGACY_SECRETS.stream().filter(p -> Files.isRegularFile(root.resolve(p)))
                    .map(p -> "Deprecated secrets file at `" + p + "`; migrate to `src/main/resources/properties/secrets.properties`.")
                    .toList();
            if (!warnings.isEmpty()) {
                out.put("warnings", warnings);
            }
            return out;
        } catch (IOException exception) {
            throw new IllegalStateException("Failed to initialize SHAFT secrets configuration.", exception);
        }
    }

    /** Computes Levenshtein edit distance (exposed for tests and closest-key hints). */
    public static int levenshtein(@Nullable String left, @Nullable String right) {
        String a = left == null ? "" : left;
        String b = right == null ? "" : right;
        int[] prev = new int[b.length() + 1];
        int[] curr = new int[b.length() + 1];
        for (int j = 0; j <= b.length(); j++) {
            prev[j] = j;
        }
        for (int i = 1; i <= a.length(); i++) {
            curr[0] = i;
            for (int j = 1; j <= b.length(); j++) {
                int cost = Character.toLowerCase(a.charAt(i - 1)) == Character.toLowerCase(b.charAt(j - 1)) ? 0 : 1;
                curr[j] = Math.min(Math.min(curr[j - 1] + 1, prev[j] + 1), prev[j - 1] + cost);
            }
            int[] tmp = prev;
            prev = curr;
            curr = tmp;
        }
        return prev[b.length()];
    }

    private static Map<String, PropertyEntry> catalogByKey() {
        return CatalogHolder.BY_KEY;
    }

    private static Map<String, PropertyEntry> indexByKey(List<PropertyEntry> entries) {
        Map<String, PropertyEntry> map = new LinkedHashMap<>();
        for (PropertyEntry entry : entries) {
            map.put(entry.key(), entry);
        }
        return Collections.unmodifiableMap(map);
    }

    private static void validateValueTypeAndEnum(
            PropertyEntry spec, @Nullable String value, String file, List<ValidationFinding> findings) {
        String val = value == null ? "" : value.trim();
        if (val.isEmpty() || val.startsWith("${")) {
            return;
        }
        String type = spec.type().toLowerCase(Locale.ROOT);
        if ("boolean".equals(type) && !"true".equalsIgnoreCase(val) && !"false".equalsIgnoreCase(val)) {
            findings.add(new ValidationFinding("ERROR", "INVALID_BOOLEAN_VALUE", file, spec.key(),
                    "Expected boolean (true|false) for `" + spec.key() + "` but got `" + val + "`.", ""));
        } else if (("int".equals(type) || "long".equals(type)) && !isInteger(val)) {
            findings.add(new ValidationFinding("ERROR", "INVALID_INTEGER_VALUE", file, spec.key(),
                    "Expected integer for `" + spec.key() + "` but got `" + val + "`.", ""));
        } else if ("double".equals(type) && !isDouble(val)) {
            findings.add(new ValidationFinding("ERROR", "INVALID_NUMBER_VALUE", file, spec.key(),
                    "Expected numeric value for `" + spec.key() + "` but got `" + val + "`.", ""));
        } else if (!spec.enumValues().isEmpty() && spec.enumValues().stream()
                .noneMatch(allowed -> allowed.equalsIgnoreCase(val))) {
            findings.add(new ValidationFinding("WARN", "UNLISTED_ENUM_VALUE", file, spec.key(),
                    "Value `" + val + "` is outside documented options for `" + spec.key() + "`.",
                    "Allowed: " + String.join(", ", spec.enumValues())));
        }
    }

    private static void validateTargetMatrix(
            @Nullable String platform,
            @Nullable String execution,
            @Nullable String deviceOs,
            @Nullable String appAlias,
            List<ValidationFinding> findings) {
        String p = platform == null ? "" : platform.trim().toLowerCase(Locale.ROOT);
        if ("web".equals(p)) {
            validateWebMatrix(deviceOs, appAlias, findings);
        } else if ("android".equals(p) || "ios".equals(p)) {
            validateMobileMatrix(platform, execution, deviceOs, appAlias, findings);
        }
    }

    private static void validateWebMatrix(@Nullable String deviceOs, @Nullable String appAlias, List<ValidationFinding> findings) {
        String dev = deviceOs == null ? "" : deviceOs.trim().toLowerCase(Locale.ROOT);
        if (dev.contains("android") || dev.contains("ios") || dev.contains("iphone")) {
            findings.add(new ValidationFinding("ERROR", "INVALID_TARGET_COMBINATION", "target-matrix", "targetOperatingSystem",
                    "Web platform cannot use a mobile device/OS (`" + deviceOs + "`).", ""));
        }
        if (appAlias != null && !appAlias.isBlank()) {
            findings.add(new ValidationFinding("ERROR", "INVALID_TARGET_COMBINATION", "target-matrix", "mobile_app",
                    "Web platform cannot specify a mobile app alias (`" + appAlias.trim() + "`).", ""));
        }
    }

    private static void validateMobileMatrix(
            @Nullable String platform,
            @Nullable String execution,
            @Nullable String deviceOs,
            @Nullable String appAlias,
            List<ValidationFinding> findings) {
        String exec = execution == null ? "" : execution.trim().toLowerCase(Locale.ROOT);
        boolean cloud = "browserstack".equals(exec) || "lambdatest".equals(exec) || "saucelabs".equals(exec);
        if ("local".equals(exec) && (deviceOs == null || deviceOs.isBlank())) {
            findings.add(new ValidationFinding("ERROR", "INVALID_TARGET_COMBINATION", "target-matrix", "targetOperatingSystem",
                    "Local " + platform + " execution requires device/OS (`ANDROID` or `IOS`).", ""));
        }
        if (cloud && (appAlias == null || appAlias.isBlank())) {
            findings.add(new ValidationFinding("ERROR", "INVALID_TARGET_COMBINATION", "target-matrix", "mobile_app",
                    "Cloud " + platform + " execution requires an app URL/alias.", ""));
        }
    }

    private static String findClosestKey(String unknown, Set<String> knownKeys) {
        String best = "";
        int bestDist = 4;
        for (String candidate : knownKeys) {
            int d = levenshtein(unknown, candidate);
            if (d < bestDist) {
                bestDist = d;
                best = candidate;
            }
        }
        return best;
    }

    private static List<Path> discoverPropertyFiles(Path root, @Nullable String profile) {
        Set<Path> found = new LinkedHashSet<>();
        for (String dir : List.of("src/main/resources", "src/test/resources")) {
            Path base = root.resolve(dir);
            if (Files.isRegularFile(base.resolve("custom.properties"))) {
                found.add(base.resolve("custom.properties"));
            }
            if (Files.isRegularFile(base.resolve("secrets.properties"))) {
                found.add(base.resolve("secrets.properties"));
            }
            found.addAll(discoverTopLevelProperties(base.resolve("properties")));
            if (profile != null && !profile.isBlank()) {
                found.addAll(discoverInDir(base.resolve("properties").resolve(profile.trim())));
            }
        }
        return new ArrayList<>(found);
    }

    private static List<Path> discoverTopLevelProperties(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> files = Files.list(dir)) {
            return files.filter(Files::isRegularFile)
                    .filter(PropertyCatalogService::isPropertiesFile)
                    .sorted()
                    .toList();
        } catch (IOException ignored) {
            return List.of();
        }
    }

    private static List<Path> discoverInDir(Path dir) {
        if (!Files.isDirectory(dir)) {
            return List.of();
        }
        try (Stream<Path> walk = Files.walk(dir, 3)) {
            return walk.filter(Files::isRegularFile)
                    .filter(PropertyCatalogService::isPropertiesFile)
                    .sorted()
                    .toList();
        } catch (IOException ignored) {
            return List.of();
        }
    }

    private static boolean isPropertiesFile(Path path) {
        Path fileName = path.getFileName();
        return fileName != null && fileName.toString().endsWith(".properties");
    }

    private static Map<String, String> loadPropertiesFile(Path file) {
        Map<String, String> out = new LinkedHashMap<>();
        try {
            Properties props = new Properties();
            props.load(new StringReader(Files.readString(file, StandardCharsets.UTF_8)));
            props.stringPropertyNames().stream().sorted(Comparator.naturalOrder())
                    .forEach(k -> out.put(k, props.getProperty(k, "")));
        } catch (IOException ignored) {
            // Unreadable properties file is treated as empty during best-effort static scan.
        }
        return out;
    }

    private static void applyFileLayer(
            Path dir, String source, Map<String, Map<String, Object>> target, Map<String, PropertyEntry> byKey) {
        boolean baseLayer = "properties".equals(source);
        for (Path prop : discoverTopLevelProperties(dir)) {
            String fn = prop.getFileName() == null ? "" : prop.getFileName().toString();
            if (!"custom.properties".equalsIgnoreCase(fn) && !isSecretsFileName(prop)) {
                applySingleFile(prop, source, false, target, byKey);
            }
        }
        applySingleFile(dir.resolve("custom.properties"),
                baseLayer ? "properties/custom.properties" : source, false, target, byKey);
        for (Path prop : discoverTopLevelProperties(dir)) {
            if (isSecretsFileName(prop)) {
                String fn = prop.getFileName() == null ? "secrets.properties" : prop.getFileName().toString();
                applySingleFile(prop, baseLayer ? "properties/" + fn : source, true, target, byKey);
            }
        }
    }

    private static void applySingleFile(
            Path file, String source, boolean secretFile,
            Map<String, Map<String, Object>> target, Map<String, PropertyEntry> byKey) {
        if (!Files.isRegularFile(file)) {
            return;
        }
        loadPropertiesFile(file).forEach((k, v) -> {
            Map<String, Object> prev = target.get(k);
            boolean secret = secretFile || (prev != null && Boolean.TRUE.equals(prev.get("secret"))) || isSecretKey(k, byKey);
            Map<String, Object> entry = effectiveEntry(v, source, secret);
            if (secretFile) {
                entry.put("value", REDACTED);
            }
            target.put(k, entry);
        });
    }

    private static Map<String, Object> effectiveEntry(@Nullable String value, String source, boolean secret) {
        Map<String, Object> entry = new LinkedHashMap<>();
        entry.put("value", secret && value != null && !value.isBlank() ? REDACTED : (value == null ? "" : value));
        entry.put("source", source);
        entry.put("secret", secret);
        return entry;
    }

    private static boolean isSecretKey(String key, Map<String, PropertyEntry> byKey) {
        PropertyEntry spec = byKey.get(key);
        return (spec != null && spec.secret()) || looksLikeSecretKey(key);
    }

    private static boolean looksLikeSecretKey(@Nullable String key) {
        return key != null && SECRET_KEY.matcher(key.trim()).matches();
    }

    private static boolean isPlaintextSecret(@Nullable String val) {
        if (val == null || val.isBlank()) {
            return false;
        }
        String trimmed = val.trim();
        return !(trimmed.startsWith("${") || trimmed.startsWith("<") || "null".equalsIgnoreCase(trimmed));
    }

    private static boolean isSecretsFileName(Path file) {
        Path fileName = file.getFileName();
        if (fileName == null) {
            return false;
        }
        String name = fileName.toString().toLowerCase(Locale.ROOT);
        return name.contains("secret") || name.contains("credential");
    }

    private static boolean hasAnySecretsFile(Path root) {
        return Files.isRegularFile(root.resolve("secrets.properties"))
                || Files.isRegularFile(root.resolve("src/main/resources/secrets.properties"))
                || Files.isRegularFile(root.resolve("src/test/resources/secrets.properties"))
                || Files.isRegularFile(root.resolve("src/main/resources/properties/secrets.properties"))
                || Files.isRegularFile(root.resolve("src/test/resources/properties/secrets.properties"));
    }

    private static boolean isGitignoreSecretsConfigured(Path root) {
        Path gi = root.resolve(".gitignore");
        if (!Files.isRegularFile(gi)) {
            return false;
        }
        try {
            String text = Files.readString(gi, StandardCharsets.UTF_8).toLowerCase(Locale.ROOT);
            return text.contains("secrets.properties");
        } catch (IOException ignored) {
            return false;
        }
    }

    private static boolean ensureGitignoreSecrets(Path root) throws IOException {
        if (isGitignoreSecretsConfigured(root)) {
            return false;
        }
        Path gi = root.resolve(".gitignore");
        String existing = Files.isRegularFile(gi) ? Files.readString(gi, StandardCharsets.UTF_8) : "";
        String addition = (existing.isEmpty() || existing.endsWith("\n") ? "" : "\n")
                + "# SHAFT secrets (never commit local credentials)\n"
                + "secrets.properties\n"
                + "**/secrets.properties\n";
        Files.writeString(gi, existing + addition, StandardCharsets.UTF_8);
        return true;
    }

    private static boolean isInteger(String value) {
        try {
            Long.parseLong(value);
            return true;
        } catch (NumberFormatException ignored) {
            return false;
        }
    }

    private static boolean isDouble(String value) {
        try {
            Double.parseDouble(value);
            return true;
        } catch (NumberFormatException ignored) {
            return false;
        }
    }

    private static Path normalizeRoot(@Nullable Path root) {
        return (root == null ? Path.of(".") : root).toAbsolutePath().normalize();
    }
}
