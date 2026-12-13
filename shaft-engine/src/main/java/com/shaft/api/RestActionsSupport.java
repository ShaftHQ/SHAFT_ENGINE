package com.shaft.api;

import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonParser;
import io.restassured.builder.MultiPartSpecBuilder;
import io.restassured.builder.RequestSpecBuilder;
import io.restassured.http.Cookie;
import io.restassured.response.ResponseBody;
import org.json.JSONException;
import org.skyscreamer.jsonassert.JSONAssert;
import org.skyscreamer.jsonassert.JSONCompare;
import org.skyscreamer.jsonassert.JSONCompareMode;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.net.URLConnection;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.Date;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Supplier;

/**
 * Package-private JSON parsing/comparison, multipart assembly, and cookie helpers extracted from
 * {@code RestActions}.
 */
final class RestActionsSupport {
    private static final ObjectMapper JACKSON_MAPPER = new ObjectMapper();
    private static final Gson GSON = new Gson();
    private static final Gson PRETTY_GSON = new GsonBuilder().setPrettyPrinting().create();

    private RestActionsSupport() {
    }

    static InputStream parseJsonBody(Object body) throws IOException {
        ObjectNode actualJsonObject = null;
        ArrayNode actualJsonArray = null;
        if (body.getClass().getName().toLowerCase().contains("restassured")) {
            String bodyString = ((ResponseBody<?>) body).asString();
            if (!bodyString.isEmpty()) {
                var root = JACKSON_MAPPER.readTree(bodyString);
                if (root instanceof ObjectNode obj) actualJsonObject = obj;
                else actualJsonArray = (ArrayNode) root;
            }
        } else if (body instanceof InputStream bodyStream) {
            var root = JACKSON_MAPPER.readTree(bodyStream);
            if (root instanceof ObjectNode obj) actualJsonObject = obj;
            else actualJsonArray = (ArrayNode) root;
        } else if (body instanceof ObjectNode obj) {
            actualJsonObject = obj;
        } else if (body instanceof ArrayNode arr) {
            actualJsonArray = arr;
        } else if (body.getClass().getName().toLowerCase().contains("jsonobject")) {
            var root = JACKSON_MAPPER.readTree(body.toString());
            if (root instanceof ObjectNode obj) actualJsonObject = obj;
            else if (root instanceof ArrayNode arr) actualJsonArray = arr;
            else actualJsonObject = JACKSON_MAPPER.createObjectNode().set("value", root);
        } else if (body instanceof Map<?, ?> bodyMap) {
            actualJsonObject = JACKSON_MAPPER.valueToTree(bodyMap);
        } else {
            var root = JACKSON_MAPPER.readTree(body.toString());
            if (root instanceof ObjectNode obj) actualJsonObject = obj;
            else actualJsonArray = (ArrayNode) root;
        }
        if (actualJsonObject != null) {
            return new ByteArrayInputStream((PRETTY_GSON.toJson(
                    JsonParser.parseString(actualJsonObject.toString()))).getBytes());
        }
        if (actualJsonArray != null) {
            return new ByteArrayInputStream((PRETTY_GSON.toJson(
                    JsonParser.parseString(actualJsonArray.toString()))).getBytes());
        }
        return new ByteArrayInputStream(("").getBytes());
    }

    static boolean compareJSONEquals(
            ObjectNode expectedJsonObject, ArrayNode expectedJsonArray,
            ObjectNode actualJsonObject, ArrayNode actualJsonArray) {
        if (expectedJsonObject != null && actualJsonObject != null) {
            return actualJsonObject.toString().equals(expectedJsonObject.toString());
        }
        if (expectedJsonArray != null && actualJsonArray != null) {
            return actualJsonArray.toString().equals(expectedJsonArray.toString());
        }
        return false;
    }

    static boolean compareJSONEqualsIgnoringOrder(
            ObjectNode expectedJsonObject, ArrayNode expectedJsonArray,
            ObjectNode actualJsonObject, ArrayNode actualJsonArray) {
        if (expectedJsonObject != null && actualJsonObject != null) {
            try {
                JSONAssert.assertEquals(expectedJsonObject.toString(), actualJsonObject.toString(),
                        JSONCompareMode.NON_EXTENSIBLE);
                return true;
            } catch (JSONException | AssertionError e) {
                return false;
            }
        }
        if (expectedJsonArray != null && actualJsonArray != null) {
            try {
                JSONAssert.assertEquals(expectedJsonArray.toString(), actualJsonArray.toString(),
                        JSONCompareMode.NON_EXTENSIBLE);
                return true;
            } catch (JSONException | AssertionError e) {
                return false;
            }
        }
        return false;
    }

    @FunctionalInterface
    interface JsonPathArraySupplier {
        ArrayNode get() throws IOException;
    }

    static boolean compareJsonRoots(
            JsonNode actualRoot,
            JsonNode expectedRoot,
            String comparisonTypeName,
            String jsonPathToTargetArray,
            JsonPathArraySupplier jsonPathArraySupplier,
            Supplier<List<Object>> actualJsonListSupplier) throws JSONException, IOException {
        ObjectNode actualJsonObject = actualRoot instanceof ObjectNode obj ? obj : null;
        ArrayNode actualJsonArray = actualRoot instanceof ArrayNode arr ? arr : null;
        ObjectNode expectedJsonObject = expectedRoot instanceof ObjectNode obj ? obj : null;
        ArrayNode expectedJsonArray = expectedRoot instanceof ArrayNode arr ? arr : null;
        if (!jsonPathToTargetArray.isEmpty() && expectedJsonArray != null && !"CONTAINS".equals(comparisonTypeName)) {
            actualJsonObject = null;
            actualJsonArray = jsonPathArraySupplier.get();
        }
        return dispatchJsonComparison(actualRoot, expectedRoot, expectedJsonObject, expectedJsonArray,
                actualJsonObject, actualJsonArray, comparisonTypeName, jsonPathToTargetArray, actualJsonListSupplier);
    }

    private static boolean dispatchJsonComparison(
            JsonNode actualRoot,
            JsonNode expectedRoot,
            ObjectNode expectedJsonObject,
            ArrayNode expectedJsonArray,
            ObjectNode actualJsonObject,
            ArrayNode actualJsonArray,
            String comparisonTypeName,
            String jsonPathToTargetArray,
            Supplier<List<Object>> actualJsonListSupplier) throws JSONException, IOException {
        boolean scalarRoots = expectedJsonObject == null && expectedJsonArray == null
                && actualJsonObject == null && actualJsonArray == null;
        return switch (comparisonTypeName) {
            case "EQUALS" -> scalarRoots ? java.util.Objects.equals(expectedRoot, actualRoot)
                    : compareJSONEquals(expectedJsonObject, expectedJsonArray, actualJsonObject, actualJsonArray);
            case "CONTAINS" -> compareJSONContains(expectedJsonObject, expectedJsonArray, actualJsonObject,
                    actualJsonArray, jsonPathToTargetArray, actualJsonListSupplier);
            case "EQUALS_IGNORING_ORDER" -> scalarRoots ? java.util.Objects.equals(expectedRoot, actualRoot)
                    : compareJSONEqualsIgnoringOrder(expectedJsonObject, expectedJsonArray, actualJsonObject, actualJsonArray);
            default -> false;
        };
    }

    static boolean compareJSONContains(
            ObjectNode expectedJsonObject,
            ArrayNode expectedJsonArray,
            ObjectNode actualJsonObject,
            ArrayNode actualJsonArray,
            String jsonPathToTargetArray,
            Supplier<List<Object>> actualJsonListSupplier) throws JSONException, IOException {
        if (hasIncompatibleTypes(expectedJsonObject, expectedJsonArray, actualJsonObject, actualJsonArray, jsonPathToTargetArray)) {
            return false;
        }
        if (expectedJsonArray != null) {
            if (!jsonPathToTargetArray.isEmpty()) {
                return containsAllArrayElements(expectedJsonArray, actualJsonArrayFromList(actualJsonListSupplier.get()));
            }
            String actual = actualJsonArray == null ? GSON.toJson(actualJsonObject) : actualJsonArray.toString();
            String expected = GSON.toJson(JACKSON_MAPPER.readTree(expectedJsonArray.toString()));
            return actual.contains(expected.substring(1));
        }
        if (expectedJsonObject != null) {
            boolean initial = JSONCompare.compareJSON(
                    expectedJsonObject.toString(), actualJsonObject.toString(), JSONCompareMode.LENIENT).passed();
            return Boolean.FALSE.equals(initial)
                    ? actualJsonObject.toString().contains(expectedJsonObject.toString())
                    : initial;
        }
        return false;
    }

    private static boolean hasIncompatibleTypes(ObjectNode expectedJsonObject, ArrayNode expectedJsonArray,
                                                ObjectNode actualJsonObject, ArrayNode actualJsonArray,
                                                String jsonPathToTargetArray) {
        return (expectedJsonArray != null && actualJsonArray == null && jsonPathToTargetArray.isEmpty())
                || (expectedJsonObject != null && actualJsonObject == null);
    }

    private static boolean containsAllArrayElements(ArrayNode expectedJsonArray, ArrayNode actualFromPath) {
        for (JsonNode expectedElement : expectedJsonArray) {
            if (!arrayContainsElement(actualFromPath, expectedElement)) {
                return false;
            }
        }
        return true;
    }

    private static boolean arrayContainsElement(ArrayNode actualFromPath, JsonNode expectedElement) {
        for (JsonNode actualElement : actualFromPath) {
            if (expectedElement.equals(actualElement)) {
                return true;
            }
        }
        return false;
    }

    static ArrayNode actualJsonArrayFromList(List<Object> items) throws IOException {
        return (ArrayNode) JACKSON_MAPPER.readTree(GSON.toJsonTree(items).getAsJsonArray().toString());
    }

    static void prepareMultipartBody(RequestSpecBuilder builder, List<List<Object>> parameters) {
        boolean hasAnyPart = false;
        for (List<Object> param : parameters) {
            String name = String.valueOf(param.get(0));
            Object value = param.get(1);
            if (value instanceof File file) {
                MultiPartSpecBuilder mp = new MultiPartSpecBuilder(file)
                        .controlName(name)
                        .fileName(file.getName())
                        .mimeType(probeMimeType(file));
                builder.addMultiPart(mp.build());
                hasAnyPart = true;
            } else {
                MultiPartSpecBuilder mp = new MultiPartSpecBuilder(String.valueOf(value))
                        .controlName(name)
                        .mimeType("text/plain")
                        .charset(StandardCharsets.UTF_8);
                builder.addMultiPart(mp.build());
                hasAnyPart = true;
            }
        }
        if (hasAnyPart) {
            builder.setContentType("multipart/form-data");
        }
    }

    private static String probeMimeType(File file) {
        String mimeType = URLConnection.guessContentTypeFromName(file.getName());
        if (mimeType == null) {
            try {
                mimeType = Files.probeContentType(file.toPath());
            } catch (IOException ignored) {
                // Fall through to application/octet-stream.
            }
        }
        return mimeType == null ? "application/octet-stream" : mimeType;
    }

    static Cookie withOriginHost(Cookie cookie, String originHost) {
        if (cookie.hasDomain() || originHost == null || originHost.isBlank()) {
            return cookie;
        }
        Cookie.Builder builder = new Cookie.Builder(cookie.getName(), cookie.hasValue() ? cookie.getValue() : "");
        builder.setDomain(originHost);
        if (cookie.hasPath()) builder.setPath(cookie.getPath());
        if (cookie.hasExpiryDate()) builder.setExpiryDate(cookie.getExpiryDate());
        builder.setSecured(cookie.isSecured());
        builder.setHttpOnly(cookie.isHttpOnly());
        if (cookie.hasSameSite()) builder.setSameSite(cookie.getSameSite());
        return builder.build();
    }

    static Cookie toRestAssuredCookie(org.openqa.selenium.Cookie cookie) {
        Cookie.Builder builder = new Cookie.Builder(cookie.getName(), cookie.getValue());
        if (cookie.getDomain() != null) builder.setDomain(cookie.getDomain());
        if (cookie.getPath() != null) builder.setPath(cookie.getPath());
        if (cookie.getExpiry() != null) builder.setExpiryDate(cookie.getExpiry());
        builder.setSecured(cookie.isSecure());
        builder.setHttpOnly(cookie.isHttpOnly());
        if (cookie.getSameSite() != null) builder.setSameSite(cookie.getSameSite());
        return builder.build();
    }

    static Cookie toRestAssuredCookie(StorageStateCookieEntry cookie) {
        Cookie.Builder builder = new Cookie.Builder(cookie.name, cookie.value == null ? "" : cookie.value);
        if (cookie.domain != null && !cookie.domain.isBlank()) builder.setDomain(cookie.domain);
        if (cookie.path != null && !cookie.path.isBlank()) builder.setPath(cookie.path);
        if (cookie.expiry != null) builder.setExpiryDate(new Date(cookie.expiry));
        builder.setSecured(cookie.secure);
        builder.setHttpOnly(cookie.httpOnly);
        if (cookie.sameSite != null && !cookie.sameSite.isBlank()) builder.setSameSite(cookie.sameSite);
        return builder.build();
    }

    static boolean matchesBrowserCookieFilter(
            org.openqa.selenium.Cookie cookie, String domainFilter, String pathFilter) {
        return matchesFilter(cookie.getDomain(), domainFilter, true)
                && matchesFilter(cookie.getPath(), pathFilter, false);
    }

    private static boolean matchesFilter(String actual, String filter, boolean domain) {
        if (filter == null || filter.isBlank()) return true;
        if (actual == null || actual.isBlank()) return false;
        String normalizedActual = domain ? normalizeDomain(actual) : actual;
        String normalizedFilter = domain ? normalizeDomain(filter) : filter;
        return normalizedActual.equals(normalizedFilter);
    }

    private static String normalizeDomain(String domain) {
        String normalized = domain.toLowerCase(Locale.ROOT);
        while (normalized.startsWith(".")) {
            normalized = normalized.substring(1);
        }
        return normalized;
    }

    @SuppressWarnings("java:S1104")
    static class StorageStateCookies {
        public String schemaVersion;
        public String origin;
        public List<StorageStateCookieEntry> cookies = List.of();
        public List<Object> origins = List.of();
    }

    @SuppressWarnings("java:S1104")
    static class StorageStateCookieEntry {
        public String name;
        public String value;
        public String domain;
        public String path;
        public Long expiry;
        public boolean secure;
        public boolean httpOnly;
        public String sameSite;
    }
}
