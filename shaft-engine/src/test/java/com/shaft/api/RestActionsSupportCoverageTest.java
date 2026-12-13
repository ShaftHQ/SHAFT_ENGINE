package com.shaft.api;

import io.restassured.builder.RequestSpecBuilder;
import io.restassured.http.Cookie;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Date;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RestActionsSupportCoverageTest {

    private static final ObjectMapper MAPPER = new ObjectMapper();

    @TempDir
    Path temp;

    @Test
    void parseJsonBodyHandlesInputStreamNodesMapsAndStrings() throws Exception {
        InputStream streamArr = new ByteArrayInputStream("[1,2]".getBytes(StandardCharsets.UTF_8));
        assertTrue(new String(RestActionsSupport.parseJsonBody(streamArr).readAllBytes(), StandardCharsets.UTF_8)
                .contains("1"));

        InputStream streamObj = new ByteArrayInputStream("{\"a\":1}".getBytes(StandardCharsets.UTF_8));
        assertTrue(new String(RestActionsSupport.parseJsonBody(streamObj).readAllBytes(), StandardCharsets.UTF_8)
                .contains("\"a\""));

        ObjectNode obj = MAPPER.createObjectNode().put("k", "v");
        assertTrue(new String(RestActionsSupport.parseJsonBody(obj).readAllBytes(), StandardCharsets.UTF_8)
                .contains("\"k\""));

        ArrayNode arr = MAPPER.createArrayNode().add("x");
        assertTrue(new String(RestActionsSupport.parseJsonBody(arr).readAllBytes(), StandardCharsets.UTF_8)
                .contains("\"x\""));

        assertTrue(new String(RestActionsSupport.parseJsonBody(Map.of("m", 42)).readAllBytes(), StandardCharsets.UTF_8)
                .contains("42"));
        assertTrue(new String(RestActionsSupport.parseJsonBody("[10]").readAllBytes(), StandardCharsets.UTF_8)
                .contains("10"));
    }

    @Test
    void compareJsonRootsCoversScalarsArraysAndContainsBranches() throws Exception {
        var scalarA = MAPPER.readTree("42");
        var scalarB = MAPPER.readTree("42");
        assertTrue(RestActionsSupport.compareJsonRoots(scalarA, scalarB, "EQUALS", "",
                MAPPER::createArrayNode, List::of));
        assertTrue(RestActionsSupport.compareJsonRoots(scalarA, scalarB, "EQUALS_IGNORING_ORDER", "",
                MAPPER::createArrayNode, List::of));
        assertFalse(RestActionsSupport.compareJsonRoots(scalarA, scalarB, "UNKNOWN", "",
                MAPPER::createArrayNode, List::of));

        ArrayNode actualArr = (ArrayNode) MAPPER.readTree("[{\"id\":2},{\"id\":1}]");
        ArrayNode expectedArr = (ArrayNode) MAPPER.readTree("[{\"id\":1},{\"id\":2}]");
        ArrayNode wrongArr = (ArrayNode) MAPPER.readTree("[{\"id\":3}]");
        assertTrue(RestActionsSupport.compareJSONEqualsIgnoringOrder(null, expectedArr, null, actualArr));
        assertFalse(RestActionsSupport.compareJSONEqualsIgnoringOrder(null, wrongArr, null, actualArr));

        ObjectNode badActual = (ObjectNode) MAPPER.readTree("{\"x\":1}");
        ObjectNode badExpected = (ObjectNode) MAPPER.readTree("{\"x\":2}");
        assertFalse(RestActionsSupport.compareJSONEqualsIgnoringOrder(badExpected, null, badActual, null));
        assertFalse(RestActionsSupport.compareJSONEqualsIgnoringOrder(null, null, null, null));

        assertTrue(RestActionsSupport.compareJsonRoots(actualArr, expectedArr, "EQUALS_IGNORING_ORDER", "$.items",
                () -> actualArr, List::of));
        assertTrue(RestActionsSupport.compareJsonRoots(badActual, badActual, "CONTAINS", "",
                MAPPER::createArrayNode, List::of));
        assertFalse(RestActionsSupport.compareJsonRoots(badActual, expectedArr, "CONTAINS", "",
                MAPPER::createArrayNode, List::of));
        assertTrue(RestActionsSupport.compareJSONContains(null, wrongArr, null, null, "$.items",
                () -> List.of(Map.of("id", 3))));
        assertFalse(RestActionsSupport.compareJSONContains(null, wrongArr, null, null, "$.items",
                () -> List.of(Map.of("id", 99))));
        assertFalse(RestActionsSupport.compareJSONContains(null, null, null, null, "", List::of));
    }

    @Test
    void prepareMultipartAndCookieConversionsCoverAllBranches() throws Exception {
        Path file = temp.resolve("sample.txt");
        Files.writeString(file, "hello");
        RequestSpecBuilder builder = new RequestSpecBuilder();
        RestActionsSupport.prepareMultipartBody(builder, List.of(
                List.of("upload", file.toFile()),
                List.of("field", "value")));
        assertNotNull(builder.build());

        Cookie bare = new Cookie.Builder("sid", "abc").build();
        Cookie withDomain = RestActionsSupport.withOriginHost(bare, "example.test");
        assertEquals("example.test", withDomain.getDomain());
        assertEquals("example.test", RestActionsSupport.withOriginHost(withDomain, "other.test").getDomain());

        var entry = new RestActionsSupport.StorageStateCookieEntry();
        entry.name = "auth";
        entry.domain = ".example.test";
        entry.path = "/app";
        entry.expiry = 1_800_000_000_000L;
        entry.secure = true;
        entry.httpOnly = true;
        entry.sameSite = "Lax";
        Cookie converted = RestActionsSupport.toRestAssuredCookie(entry);
        assertEquals("auth", converted.getName());
        assertEquals("/app", converted.getPath());

        org.openqa.selenium.Cookie selCookie = new org.openqa.selenium.Cookie.Builder("sel", "v")
                .domain(".Example.Test")
                .path("/root")
                .expiresOn(new Date(1_800_000_000_000L))
                .isSecure(true)
                .isHttpOnly(true)
                .sameSite("Strict")
                .build();
        assertEquals("sel", RestActionsSupport.toRestAssuredCookie(selCookie).getName());
        assertTrue(RestActionsSupport.matchesBrowserCookieFilter(selCookie, "example.test", "/root"));
        assertFalse(RestActionsSupport.matchesBrowserCookieFilter(selCookie, "other.test", "/root"));
    }
}
