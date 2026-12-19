package com.shaft.capture.proxy;

import org.junit.jupiter.api.Test;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

class ProxyTransactionTest {
    @Test
    void defensiveCopiesProtectHeadersAndBodiesFromExternalMutation() {
        Map<String, String> reqHeaders = new LinkedHashMap<>();
        reqHeaders.put("Z-First", "1");
        reqHeaders.put("A-Second", null);
        Map<String, String> respHeaders = new LinkedHashMap<>();
        respHeaders.put("Content-Type", "application/json");
        respHeaders.put("X-Second", "2");
        byte[] reqBody = new byte[]{1, 2, 3};
        byte[] respBody = new byte[]{4, 5};

        ProxyTransaction tx = new ProxyTransaction("POST", "https://example.test/api",
                reqHeaders, reqBody, 200, respHeaders, respBody);

        reqHeaders.put("X-Mutated", "true");
        respHeaders.put("X-Mutated", "true");
        reqBody[0] = 99;
        respBody[0] = 88;

        assertEquals(List.of("Z-First", "A-Second"), List.copyOf(tx.requestHeaders().keySet()));
        assertEquals("1", tx.requestHeaders().get("Z-First"));
        assertNull(tx.requestHeaders().get("A-Second"));
        assertEquals(List.of("Content-Type", "X-Second"), List.copyOf(tx.responseHeaders().keySet()));
        assertArrayEquals(new byte[]{1, 2, 3}, tx.requestBody());
        assertArrayEquals(new byte[]{4, 5}, tx.responseBody());
        assertThrows(UnsupportedOperationException.class, () -> tx.requestHeaders().put("a", "b"));
        assertThrows(UnsupportedOperationException.class, () -> tx.responseHeaders().put("a", "b"));

        byte[] readReq = tx.requestBody();
        byte[] readResp = tx.responseBody();
        readReq[0] = 77;
        readResp[0] = 66;
        assertArrayEquals(new byte[]{1, 2, 3}, tx.requestBody());
        assertArrayEquals(new byte[]{4, 5}, tx.responseBody());
    }

    @Test
    void nullsNormalizeToEmptyMapsAndArrays() {
        ProxyTransaction tx = new ProxyTransaction("GET", "https://example.test",
                null, null, 0, null, null);
        assertEquals(Map.of(), tx.requestHeaders());
        assertEquals(Map.of(), tx.responseHeaders());
        assertArrayEquals(new byte[0], tx.requestBody());
        assertArrayEquals(new byte[0], tx.responseBody());
    }
}
