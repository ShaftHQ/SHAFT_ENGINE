package com.shaft.gui.browser.internal;

import tools.jackson.core.JacksonException;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import org.jspecify.annotations.Nullable;
import org.openqa.selenium.Cookie;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;

import java.io.IOException;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Saves and restores browser cookies, localStorage, and sessionStorage for one WebDriver context.
 */
public final class BrowserStorageStateManager {
    private static final ObjectMapper JSON = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT)
            .build();
    private static final String STORAGE_SNAPSHOT_SCRIPT = "return {localStorage: Object.fromEntries(Object.entries(window.localStorage)), "
            + "sessionStorage: Object.fromEntries(Object.entries(window.sessionStorage))};";
    private static final String LOAD_STORAGE_SCRIPT = "window.localStorage.clear(); window.sessionStorage.clear(); "
            + "for (const [key, value] of Object.entries(arguments[0])) { window.localStorage.setItem(key, value); } "
            + "for (const [key, value] of Object.entries(arguments[1])) { window.sessionStorage.setItem(key, value); }";

    private BrowserStorageStateManager() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Saves cookies, localStorage, and sessionStorage to a JSON file.
     *
     * @param driver   active WebDriver
     * @param filePath target JSON file
     */
    public static void save(WebDriver driver, String filePath) {
        requireDriver(driver);
        Path path = path(filePath);
        StorageState state = new StorageState();
        state.schemaVersion = "1.0";
        state.origin = origin(driver);
        state.cookies = driver.manage().getCookies().stream()
                .map(BrowserStorageStateManager::cookieState)
                .toList();
        OriginStorage originStorage = new OriginStorage();
        originStorage.origin = state.origin;
        Map<String, Map<String, String>> storage = storageSnapshot(driver);
        originStorage.localStorage = storage.getOrDefault("localStorage", Map.of());
        originStorage.sessionStorage = storage.getOrDefault("sessionStorage", Map.of());
        state.origins = List.of(originStorage);
        try {
            if (path.getParent() != null) {
                Files.createDirectories(path.getParent());
            }
            JSON.writeValue(path.toFile(), state);
        } catch (IOException e) {
            throw new IllegalStateException("Could not save browser storage state to `" + path + "`.", e);
        }
    }

    /**
     * Loads cookies, localStorage, and sessionStorage from a JSON file.
     *
     * @param driver   active WebDriver
     * @param filePath source JSON file
     */
    public static void load(WebDriver driver, String filePath) {
        requireDriver(driver);
        Path path = path(filePath);
        StorageState state = readState(path);
        try {
            driver.manage().deleteAllCookies();
            for (CookieState cookie : nullSafe(state.cookies)) {
                driver.manage().addCookie(toCookie(cookie));
            }
            OriginStorage origin = selectOriginStorage(state, driver.getCurrentUrl());
            javascript(driver).executeScript(LOAD_STORAGE_SCRIPT,
                    origin.localStorage == null ? Map.of() : origin.localStorage,
                    origin.sessionStorage == null ? Map.of() : origin.sessionStorage);
        } catch (RuntimeException e) {
            throw new IllegalStateException(
                    "Could not load browser storage state from `" + path + "` (" + e.getClass().getSimpleName() + ").");
        }
    }

    /**
     * Reads either SHAFT v1.0 storage-state JSON ({@code localStorage} map, {@code expiry} ms) or
     * standard Playwright storage-state JSON ({@code localStorage} {@code {name,value}} array,
     * {@code expires} epoch seconds) without leaking raw cookie/token content in exceptions.
     */
    public static StorageState readState(Path path) {
        if (!Files.isRegularFile(path)) {
            throw new IllegalStateException("Could not load browser storage state from `" + path + "`: file does not exist.");
        }
        JsonNode root;
        try {
            root = JSON.readTree(path.toFile());
        } catch (JacksonException e) {
            throw new IllegalStateException("Could not load browser storage state from `" + path + "`: invalid JSON format.");
        } catch (RuntimeException e) {
            throw new IllegalStateException("Could not load browser storage state from `" + path
                    + "`: unreadable JSON (" + e.getClass().getSimpleName() + ").");
        }
        if (root == null || !root.isObject()) {
            throw new IllegalStateException("Could not load browser storage state from `" + path + "`: expected a JSON object.");
        }
        StorageState state = new StorageState();
        state.schemaVersion = optionalText(root, "schemaVersion", path);
        state.origin = optionalText(root, "origin", path);
        state.cookies = parseCookies(root.get("cookies"), path);
        state.origins = parseOrigins(root.get("origins"), path);
        return state;
    }

    /**
     * Returns the origin recorded in a SHAFT v1.0 ({@code origin}) or standard Playwright
     * ({@code origins[0].origin}) storage-state file, or an empty string if absent/unreadable.
     */
    public static String peekOrigin(@Nullable String filePath) {
        if (filePath == null || filePath.isBlank()) {
            return "";
        }
        try {
            StorageState state = readState(Path.of(filePath).toAbsolutePath().normalize());
            String topLevel = extractOrigin(state.origin);
            if (!topLevel.isBlank()) {
                return topLevel;
            }
            for (OriginStorage entry : nullSafe(state.origins)) {
                String candidate = extractOrigin(entry.origin);
                if (!candidate.isBlank()) {
                    return candidate;
                }
            }
            return "";
        } catch (RuntimeException exception) {
            return "";
        }
    }

    /**
     * Selects the {@link OriginStorage} matching {@code currentUrl}'s normalized origin.
     * Falls back to the single recorded origin only when {@code currentUrl} has no hierarchical
     * origin (e.g., {@code about:blank} or unstubbed test mocks) or when the single entry itself
     * has no origin; never cross-loads a different origin's storage.
     */
    public static OriginStorage selectOriginStorage(@Nullable StorageState state, @Nullable String currentUrl) {
        List<OriginStorage> origins = nullSafe(state == null ? null : state.origins);
        if (origins.isEmpty()) {
            return new OriginStorage();
        }
        String currentOrigin = extractOrigin(currentUrl);
        if (!currentOrigin.isBlank()) {
            for (OriginStorage entry : origins) {
                if (currentOrigin.equals(extractOrigin(entry.origin))) {
                    return entry;
                }
            }
            if (origins.size() == 1 && (origins.getFirst().origin == null || origins.getFirst().origin.isBlank())) {
                return origins.getFirst();
            }
            return new OriginStorage();
        }
        return origins.size() == 1 ? origins.getFirst() : new OriginStorage();
    }

    /**
     * Extracts a normalized {@code scheme://host[:port]} origin from a URL, returning {@code ""}
     * for blank, malformed, or non-hierarchical URLs such as {@code about:blank}.
     */
    public static String extractOrigin(@Nullable String rawUrl) {
        if (rawUrl == null || rawUrl.isBlank()) {
            return "";
        }
        try {
            return formatOrigin(URI.create(rawUrl.trim()));
        } catch (IllegalArgumentException e) {
            return "";
        }
    }

    private static String formatOrigin(URI uri) {
        String scheme = uri.getScheme();
        String authority = uri.getAuthority();
        if (scheme == null || scheme.isBlank() || authority == null || authority.isBlank()) {
            return "";
        }
        String lowerScheme = scheme.toLowerCase(Locale.ROOT);
        if (!"http".equals(lowerScheme) && !"https".equals(lowerScheme)) {
            return "";
        }
        String host = uri.getHost();
        if (host != null && !host.isBlank()) {
            int port = uri.getPort();
            String portSuffix = port > 0 && !isDefaultPort(lowerScheme, port) ? ":" + port : "";
            return lowerScheme + "://" + host.toLowerCase(Locale.ROOT) + portSuffix;
        }
        return lowerScheme + "://" + stripUserInfo(authority).toLowerCase(Locale.ROOT);
    }

    private static boolean isDefaultPort(String scheme, int port) {
        return (port == 80 && "http".equals(scheme)) || (port == 443 && "https".equals(scheme));
    }

    private static String stripUserInfo(String authority) {
        int at = authority.lastIndexOf('@');
        return at >= 0 ? authority.substring(at + 1) : authority;
    }

    private static List<CookieState> parseCookies(JsonNode cookiesNode, Path path) {
        if (cookiesNode == null || cookiesNode.isNull()) {
            return List.of();
        }
        if (!cookiesNode.isArray()) {
            throw invalidFormat(path, "cookies must be an array");
        }
        List<CookieState> cookies = new ArrayList<>();
        for (JsonNode entry : cookiesNode) {
            if (!entry.isObject()) {
                throw invalidFormat(path, "each cookie entry must be an object");
            }
            CookieState cookie = new CookieState();
            cookie.name = optionalText(entry, "name", path);
            cookie.value = optionalText(entry, "value", path);
            cookie.domain = optionalText(entry, "domain", path);
            cookie.path = optionalText(entry, "path", path);
            cookie.expiry = parseCookieExpiryMillis(entry, path);
            cookie.secure = optionalBoolean(entry, "secure", path);
            cookie.httpOnly = optionalBoolean(entry, "httpOnly", path);
            cookie.sameSite = optionalText(entry, "sameSite", path);
            cookies.add(cookie);
        }
        return cookies;
    }

    private static @Nullable Long parseCookieExpiryMillis(JsonNode cookieNode, Path path) {
        JsonNode expiryNode = cookieNode.get("expiry");
        if (expiryNode != null && !expiryNode.isNull()) {
            return parseExpiryNode(expiryNode, path);
        }
        JsonNode expiresNode = cookieNode.get("expires");
        if (expiresNode != null && !expiresNode.isNull()) {
            return parseExpiresSecondsNode(expiresNode, path);
        }
        return null;
    }

    private static @Nullable Long parseExpiryNode(JsonNode expiryNode, Path path) {
        if (!expiryNode.isNumber()) {
            throw invalidFormat(path, "cookie expiry must be a number");
        }
        if (expiryNode.isIntegralNumber()) {
            if (!expiryNode.canConvertToLong()) {
                throw invalidFormat(path, "cookie expiry value is out of range");
            }
            long ms = expiryNode.asLong();
            return ms < 0 ? null : ms;
        }
        return toBoundedMillis(expiryNode.asDouble(), 1.0, path, "cookie expiry");
    }

    private static @Nullable Long parseExpiresSecondsNode(JsonNode expiresNode, Path path) {
        if (!expiresNode.isNumber()) {
            throw invalidFormat(path, "cookie expires must be a number");
        }
        return toBoundedMillis(expiresNode.asDouble(), 1000.0, path, "cookie expires");
    }

    private static @Nullable Long toBoundedMillis(double value, double scale, Path path, String fieldName) {
        if (!Double.isFinite(value) || value > Long.MAX_VALUE / scale) {
            throw invalidFormat(path, fieldName + " value is out of range");
        }
        if (value < 0 || Double.compare(value, -0.0) == 0) {
            return null;
        }
        return Math.round(value * scale);
    }

    private static List<OriginStorage> parseOrigins(JsonNode originsNode, Path path) {
        if (originsNode == null || originsNode.isNull()) {
            return List.of();
        }
        if (!originsNode.isArray()) {
            throw invalidFormat(path, "origins must be an array");
        }
        List<OriginStorage> origins = new ArrayList<>();
        for (JsonNode entry : originsNode) {
            if (!entry.isObject()) {
                throw invalidFormat(path, "each origin entry must be an object");
            }
            OriginStorage origin = new OriginStorage();
            origin.origin = optionalText(entry, "origin", path);
            origin.localStorage = parseStorageMap(entry.get("localStorage"), "localStorage", path);
            origin.sessionStorage = parseStorageMap(entry.get("sessionStorage"), "sessionStorage", path);
            origins.add(origin);
        }
        return origins;
    }

    private static Map<String, String> parseStorageMap(JsonNode storageNode, String fieldName, Path path) {
        if (storageNode == null || storageNode.isNull()) {
            return Map.of();
        }
        if (storageNode.isObject()) {
            return parseStorageObject(storageNode, fieldName, path);
        }
        if (storageNode.isArray()) {
            return parseStorageArray(storageNode, fieldName, path);
        }
        throw invalidFormat(path, fieldName + " must be an object or array");
    }

    private static Map<String, String> parseStorageObject(JsonNode storageNode, String fieldName, Path path) {
        Map<String, String> values = new LinkedHashMap<>();
        storageNode.properties().forEach(entry ->
                values.put(entry.getKey(), scalarText(entry.getValue(), fieldName + " values must be scalar", path)));
        return values;
    }

    private static Map<String, String> parseStorageArray(JsonNode storageNode, String fieldName, Path path) {
        Map<String, String> values = new LinkedHashMap<>();
        for (JsonNode item : storageNode) {
            if (!item.isObject()) {
                throw invalidFormat(path, fieldName + " array entries must be objects");
            }
            String name = optionalText(item, "name", path);
            if (name != null) {
                values.put(name, scalarText(item.get("value"), fieldName + " value must be scalar", path));
            }
        }
        return values;
    }

    private static String scalarText(JsonNode val, String errorDetail, Path path) {
        if (val == null || val.isNull()) {
            return "";
        }
        if (!val.isValueNode()) {
            throw invalidFormat(path, errorDetail);
        }
        return val.asText();
    }

    private static @Nullable String optionalText(JsonNode parent, String field, Path path) {
        JsonNode node = parent.get(field);
        if (node == null || node.isNull()) {
            return null;
        }
        if (!node.isValueNode() || node.isBoolean() || node.isNumber()) {
            throw invalidFormat(path, field + " must be a string");
        }
        return node.asText();
    }

    private static boolean optionalBoolean(JsonNode parent, String field, Path path) {
        JsonNode node = parent.get(field);
        if (node == null || node.isNull()) {
            return false;
        }
        if (!node.isBoolean()) {
            throw invalidFormat(path, field + " must be a boolean");
        }
        return node.asBoolean();
    }

    private static IllegalStateException invalidFormat(Path path, String detail) {
        return new IllegalStateException("Could not load browser storage state from `" + path + "`: " + detail + ".");
    }

    private static void requireDriver(WebDriver driver) {
        if (driver == null) {
            throw new IllegalArgumentException("A WebDriver session is required for browser storage state.");
        }
    }

    private static Path path(String filePath) {
        if (filePath == null || filePath.isBlank()) {
            throw new IllegalArgumentException("Storage state path must not be blank.");
        }
        return Path.of(filePath).toAbsolutePath().normalize();
    }

    @SuppressWarnings("unchecked")
    private static Map<String, Map<String, String>> storageSnapshot(WebDriver driver) {
        Object result = javascript(driver).executeScript(STORAGE_SNAPSHOT_SCRIPT);
        if (!(result instanceof Map<?, ?> root)) {
            return Map.of("localStorage", Map.of(), "sessionStorage", Map.of());
        }
        Map<String, Map<String, String>> storage = new LinkedHashMap<>();
        Object localStorage = root.get("localStorage");
        Object sessionStorage = root.get("sessionStorage");
        storage.put("localStorage", localStorage instanceof Map<?, ?> values ? stringMap(values) : Map.of());
        storage.put("sessionStorage", sessionStorage instanceof Map<?, ?> values ? stringMap(values) : Map.of());
        return storage;
    }

    private static JavascriptExecutor javascript(WebDriver driver) {
        if (driver instanceof JavascriptExecutor executor) {
            return executor;
        }
        throw new IllegalArgumentException("Browser storage state requires a JavaScript-capable WebDriver.");
    }

    private static String origin(WebDriver driver) {
        return extractOrigin(driver.getCurrentUrl());
    }

    private static Map<String, String> stringMap(Map<?, ?> source) {
        if (source == null || source.isEmpty()) {
            return Map.of();
        }
        Map<String, String> values = new LinkedHashMap<>();
        source.forEach((key, value) -> values.put(String.valueOf(key), value == null ? "" : String.valueOf(value)));
        return values;
    }

    private static CookieState cookieState(Cookie cookie) {
        CookieState state = new CookieState();
        state.name = cookie.getName();
        state.value = cookie.getValue();
        state.domain = cookie.getDomain();
        state.path = cookie.getPath();
        state.expiry = cookie.getExpiry() == null ? null : cookie.getExpiry().getTime();
        state.secure = cookie.isSecure();
        state.httpOnly = cookie.isHttpOnly();
        state.sameSite = cookie.getSameSite();
        return state;
    }

    private static Cookie toCookie(CookieState state) {
        Cookie.Builder builder = new Cookie.Builder(value(state.name), value(state.value));
        addDomain(builder, state);
        addPath(builder, state);
        addExpiry(builder, state);
        addSecureFlag(builder, state);
        addHttpOnlyFlag(builder, state);
        addSameSite(builder, state);
        return builder.build();
    }

    private static void addDomain(Cookie.Builder builder, CookieState state) {
        if (state.domain != null && !state.domain.isBlank()) {
            builder.domain(state.domain);
        }
    }

    private static void addPath(Cookie.Builder builder, CookieState state) {
        if (state.path != null && !state.path.isBlank()) {
            builder.path(state.path);
        }
    }

    private static void addExpiry(Cookie.Builder builder, CookieState state) {
        if (state.expiry != null) {
            builder.expiresOn(Date.from(Instant.ofEpochMilli(state.expiry)));
        }
    }

    private static void addSecureFlag(Cookie.Builder builder, CookieState state) {
        if (state.secure) {
            builder.isSecure(true);
        }
    }

    private static void addHttpOnlyFlag(Cookie.Builder builder, CookieState state) {
        if (state.httpOnly) {
            builder.isHttpOnly(true);
        }
    }

    private static void addSameSite(Cookie.Builder builder, CookieState state) {
        if (state.sameSite == null || state.sameSite.isBlank()) {
            return;
        }
        String normalized = switch (state.sameSite.trim().toUpperCase(Locale.ROOT)) {
            case "STRICT" -> "Strict";
            case "LAX" -> "Lax";
            case "NONE" -> "None";
            default -> null;
        };
        if (normalized != null) {
            builder.sameSite(normalized);
        }
    }

    private static <T> List<T> nullSafe(@Nullable List<T> values) {
        return values == null ? List.of() : values;
    }

    private static String value(@Nullable String value) {
        return value == null ? "" : value;
    }

    @SuppressWarnings("java:S1104")
    public static class StorageState {
        public @Nullable String schemaVersion;
        public @Nullable String origin;
        public List<CookieState> cookies = List.of();
        public List<OriginStorage> origins = List.of();
    }

    @SuppressWarnings("java:S1104")
    public static class CookieState {
        public @Nullable String name;
        public @Nullable String value;
        public @Nullable String domain;
        public @Nullable String path;
        public @Nullable Long expiry;
        public boolean secure;
        public boolean httpOnly;
        public @Nullable String sameSite;
    }

    @SuppressWarnings("java:S1104")
    public static class OriginStorage {
        public @Nullable String origin;
        public Map<String, String> localStorage = Map.of();
        public Map<String, String> sessionStorage = Map.of();
    }
}
