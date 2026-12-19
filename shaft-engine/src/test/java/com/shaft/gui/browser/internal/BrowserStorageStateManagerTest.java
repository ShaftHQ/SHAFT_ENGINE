package com.shaft.gui.browser.internal;

import org.openqa.selenium.Cookie;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;
import tools.jackson.databind.json.JsonMapper;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.Set;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

public class BrowserStorageStateManagerTest {
    private static final String STORAGE_SNAPSHOT_SCRIPT = "return {localStorage: Object.fromEntries(Object.entries(window.localStorage)), "
            + "sessionStorage: Object.fromEntries(Object.entries(window.sessionStorage))};";
    private static final String LOAD_STORAGE_SCRIPT = "window.localStorage.clear(); window.sessionStorage.clear(); "
            + "for (const [key, value] of Object.entries(arguments[0])) { window.localStorage.setItem(key, value); } "
            + "for (const [key, value] of Object.entries(arguments[1])) { window.sessionStorage.setItem(key, value); }";
    private static final JsonMapper JSON = JsonMapper.builder().build();

    private final ThreadLocal<Path> storageStateFile = new ThreadLocal<>();

    @AfterMethod(alwaysRun = true)
    public void tearDown() throws Exception {
        Path file = storageStateFile.get();
        if (file != null) {
            Files.deleteIfExists(file);
            storageStateFile.remove();
        }
    }

    @Test
    public void shouldRejectNullDriver() {
        Assert.assertThrows(IllegalArgumentException.class, () -> BrowserStorageStateManager.save(null, "target/state.json"));
        Assert.assertThrows(IllegalArgumentException.class, () -> BrowserStorageStateManager.load(null, "target/state.json"));
    }

    @Test
    public void shouldRejectBlankPath() {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        Assert.assertThrows(IllegalArgumentException.class, () -> BrowserStorageStateManager.save(driver, " "));
        Assert.assertThrows(IllegalArgumentException.class, () -> BrowserStorageStateManager.load(driver, null));
    }

    @Test
    public void shouldRejectNonJavascriptCapableDriver() {
        WebDriver driver = mock(WebDriver.class);
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);
        Assert.assertThrows(IllegalArgumentException.class, () -> BrowserStorageStateManager.save(driver, "target/state.json"));
    }

    @Test
    public void shouldSaveCookiesAndStorageToJsonFile() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);
        when(driver.getCurrentUrl()).thenReturn("https://example.com/app");

        Cookie cookie = new Cookie.Builder("authToken", "secret")
                .domain("example.com")
                .path("/")
                .isSecure(true)
                .isHttpOnly(true)
                .sameSite("Strict")
                .build();
        when(options.getCookies()).thenReturn(Set.of(cookie));
        when(((JavascriptExecutor) driver).executeScript(STORAGE_SNAPSHOT_SCRIPT)).thenReturn(Map.of(
                "localStorage", Map.of("authToken", "storage-secret"),
                "sessionStorage", Map.of("tab", "checkout")));

        storageStateFile.set(Files.createTempFile("shaft-storage-state", ".json"));
        BrowserStorageStateManager.save(driver, storageStateFile.get().toString());

        BrowserStorageStateManager.StorageState state =
                JSON.readValue(storageStateFile.get().toFile(), BrowserStorageStateManager.StorageState.class);

        Assert.assertEquals(state.schemaVersion, "1.0");
        Assert.assertEquals(state.origin, "https://example.com");
        Assert.assertEquals(state.cookies.size(), 1);
        BrowserStorageStateManager.CookieState savedCookie = state.cookies.getFirst();
        Assert.assertEquals(savedCookie.name, "authToken");
        Assert.assertEquals(savedCookie.value, "secret");
        Assert.assertEquals(savedCookie.domain, "example.com");
        Assert.assertTrue(savedCookie.secure);
        Assert.assertTrue(savedCookie.httpOnly);
        Assert.assertEquals(state.origins.size(), 1);
        BrowserStorageStateManager.OriginStorage originStorage = state.origins.getFirst();
        Assert.assertEquals(originStorage.localStorage, Map.of("authToken", "storage-secret"));
        Assert.assertEquals(originStorage.sessionStorage, Map.of("tab", "checkout"));
    }

    @Test
    public void shouldLoadCookiesAndStorageFromJsonFile() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);

        storageStateFile.set(Files.createTempFile("shaft-storage-state", ".json"));
        Files.writeString(storageStateFile.get(), """
                {
                  "schemaVersion" : "1.0",
                  "origin" : "https://example.com",
                  "cookies" : [ {
                    "name" : "authToken",
                    "value" : "secret",
                    "domain" : "example.com",
                    "path" : "/",
                    "expiry" : null,
                    "secure" : true,
                    "httpOnly" : true,
                    "sameSite" : "Strict"
                  } ],
                  "origins" : [ {
                    "origin" : "https://example.com",
                    "localStorage" : { "authToken" : "storage-secret" },
                    "sessionStorage" : { "tab" : "checkout" }
                  } ]
                }
                """);

        BrowserStorageStateManager.load(driver, storageStateFile.get().toString());

        verify(options, times(1)).deleteAllCookies();
        var cookieCaptor = org.mockito.ArgumentCaptor.forClass(Cookie.class);
        verify(options, times(1)).addCookie(cookieCaptor.capture());
        Cookie addedCookie = cookieCaptor.getValue();
        Assert.assertEquals(addedCookie.getName(), "authToken");
        Assert.assertEquals(addedCookie.getValue(), "secret");
        Assert.assertEquals(addedCookie.getDomain(), "example.com");
        Assert.assertTrue(addedCookie.isSecure());
        Assert.assertTrue(addedCookie.isHttpOnly());

        verify((JavascriptExecutor) driver).executeScript(
                LOAD_STORAGE_SCRIPT,
                Map.of("authToken", "storage-secret"),
                Map.of("tab", "checkout"));
    }

    @Test
    public void shouldRaiseIllegalStateWhenLoadFileMissing() {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);

        Assert.assertThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, "target/does-not-exist-" + System.nanoTime() + ".json"));
    }

    @Test
    public void shouldDefaultToEmptyStorageWhenNoOriginsPresent() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);

        storageStateFile.set(Files.createTempFile("shaft-storage-state-empty", ".json"));
        Files.writeString(storageStateFile.get(), """
                {
                  "schemaVersion" : "1.0",
                  "origin" : "https://example.com",
                  "cookies" : [ ],
                  "origins" : [ ]
                }
                """);

        BrowserStorageStateManager.load(driver, storageStateFile.get().toString());

        verify(options, times(1)).deleteAllCookies();
        verify(options, never()).addCookie(any(Cookie.class));
        verify((JavascriptExecutor) driver).executeScript(LOAD_STORAGE_SCRIPT, Map.of(), Map.of());
    }

    @Test
    public void shouldLoadStandardPlaywrightStorageStateWithWebDriverParity() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);
        when(driver.getCurrentUrl()).thenReturn("https://app.example.com/home");

        storageStateFile.set(Files.createTempFile("shaft-wd-pw-format", ".json"));
        Files.writeString(storageStateFile.get(), """
                {
                  "cookies": [
                    {
                      "name": "sid",
                      "value": "val",
                      "domain": "app.example.com",
                      "path": "/",
                      "expires": 1790000000.5,
                      "secure": true,
                      "httpOnly": true,
                      "sameSite": "Strict"
                    },
                    {
                      "name": "sess",
                      "value": "tmp",
                      "domain": "app.example.com",
                      "path": "/",
                      "expires": -1
                    }
                  ],
                  "origins": [
                    { "origin": "https://other.example.com", "localStorage": [ { "name": "x", "value": "1" } ] },
                    { "origin": "https://app.example.com", "localStorage": [ { "name": "k", "value": "v" } ] }
                  ]
                }
                """);

        BrowserStorageStateManager.load(driver, storageStateFile.get().toString());

        Assert.assertEquals(BrowserStorageStateManager.readState(storageStateFile.get()).cookies.getFirst().expiry,
                Long.valueOf(1790000000500L));
        var cookieCaptor = org.mockito.ArgumentCaptor.forClass(Cookie.class);
        verify(options, times(2)).addCookie(cookieCaptor.capture());
        Cookie first = cookieCaptor.getAllValues().get(0);
        Assert.assertEquals(first.getName(), "sid");
        Assert.assertEquals(first.getValue(), "val");
        Assert.assertEquals(first.getDomain(), "app.example.com");
        Assert.assertEquals(first.getPath(), "/");
        Assert.assertTrue(first.isSecure());
        Assert.assertTrue(first.isHttpOnly());
        Assert.assertEquals(first.getSameSite(), "Strict");
        // Selenium's Cookie truncates expiry dates to whole seconds.
        Assert.assertEquals(first.getExpiry().getTime(), 1790000000000L);
        Assert.assertNull(cookieCaptor.getAllValues().get(1).getExpiry());
        verify((JavascriptExecutor) driver).executeScript(LOAD_STORAGE_SCRIPT, Map.of("k", "v"), Map.of());
    }

    @Test
    public void peekOriginShouldSupportBothSchemasAndRejectNonHierarchicalOrLegacyBogusOrigins() throws Exception {
        storageStateFile.set(Files.createTempFile("shaft-origin-peek", ".json"));
        Files.writeString(storageStateFile.get(), """
                { "origin": "about://null", "cookies": [], "origins": [ { "origin": "https://playwright.example.com", "localStorage": [] } ] }
                """);

        Assert.assertEquals(BrowserStorageStateManager.peekOrigin(storageStateFile.get().toString()),
                "https://playwright.example.com");
        Files.writeString(storageStateFile.get(), """
                { "origin": "about:blank", "cookies": [], "origins": [ { "origin": "javascript:alert(1)" } ] }
                """);
        Assert.assertEquals(BrowserStorageStateManager.peekOrigin(storageStateFile.get().toString()), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("about:blank"), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("data:text/html,hi"), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("file:///tmp/index.html"), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("https://EXAMPLE.COM:443/app"),
                "https://example.com");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("http://example.com:8080/app"),
                "http://example.com:8080");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("https://user:pass@bad_host:8443/x"),
                "https://bad_host:8443");
    }

    @Test
    public void shouldFailLoudlyWithoutLeakingSecretsOnMalformedOrInvalidExpiryJson() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        String secret = "LEAK_CHECK_SECRET_VALUE_42";

        storageStateFile.set(Files.createTempFile("shaft-wd-malformed", ".json"));
        Files.writeString(storageStateFile.get(), "{\"cookies\":[\"" + secret);

        IllegalStateException malformed = Assert.expectThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));
        String malformedMsg = malformed.getMessage();
        Assert.assertNotNull(malformedMsg);
        Assert.assertFalse(malformedMsg.contains(secret));
        Assert.assertNull(malformed.getCause());

        Files.writeString(storageStateFile.get(), """
                { "cookies": [ { "name": "sid", "value": "SECRET_EXP", "expiry": 99999999999999999999999 } ] }
                """);
        IllegalStateException bigExpiry = Assert.expectThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));
        String bigExpiryMsg = bigExpiry.getMessage();
        Assert.assertNotNull(bigExpiryMsg);
        Assert.assertTrue(bigExpiryMsg.contains("out of range"));
        Assert.assertFalse(bigExpiryMsg.contains("99999999999999999999999"));
        Assert.assertNull(bigExpiry.getCause());

        Files.writeString(storageStateFile.get(), """
                { "cookies": [ { "name": "sid", "value": "v", "expiry": 1e30 } ] }
                """);
        IllegalStateException fpExpiry = Assert.expectThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));
        String fpExpiryMsg = fpExpiry.getMessage();
        Assert.assertNotNull(fpExpiryMsg);
        Assert.assertTrue(fpExpiryMsg.contains("out of range"));
        Assert.assertNull(fpExpiry.getCause());

        Files.writeString(storageStateFile.get(), """
                { "cookies": [ null ] }
                """);
        Assert.assertThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));

        Files.writeString(storageStateFile.get(), """
                { "origins": [ { "origin": "https://a.example", "localStorage": { "bad": { "nested": 1 } } } ] }
                """);
        Assert.assertThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));

        for (String badJson : new String[]{
                "[]",
                "{\"cookies\":{}}",
                "{\"origins\":{}}",
                "{\"origins\":[null]}",
                "{\"cookies\":[{\"name\":\"a\",\"expiry\":\"bad\"}]}",
                "{\"cookies\":[{\"name\":\"a\",\"expires\":\"bad\"}]}",
                "{\"cookies\":[{\"name\":\"a\",\"expires\":1e30}]}",
                "{\"origins\":[{\"origin\":\"https://a.example\",\"localStorage\":\"bad\"}]}",
                "{\"origins\":[{\"origin\":\"https://a.example\",\"localStorage\":[null]}]}",
                "{\"origins\":[{\"origin\":\"https://a.example\",\"localStorage\":[{\"name\":\"k\",\"value\":{}}]}]}",
                "{\"origin\":123}",
                "{\"cookies\":[{\"name\":\"a\",\"secure\":\"yes\"}]}"
        }) {
            Files.writeString(storageStateFile.get(), badJson);
            IllegalStateException ex = Assert.expectThrows(IllegalStateException.class,
                    () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));
            Assert.assertNull(ex.getCause());
        }

        Assert.assertEquals(BrowserStorageStateManager.peekOrigin(""), "");
        Assert.assertEquals(BrowserStorageStateManager.peekOrigin(null), "");
        Assert.assertEquals(BrowserStorageStateManager.peekOrigin(storageStateFile.get().resolveSibling("missing.json").toString()), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin("http://exa mple.com"), "");
        Assert.assertEquals(BrowserStorageStateManager.extractOrigin(" "), "");
        Assert.assertTrue(BrowserStorageStateManager.selectOriginStorage(null, "https://a.example").localStorage.isEmpty());
        BrowserStorageStateManager.StorageState singleBlank = new BrowserStorageStateManager.StorageState();
        BrowserStorageStateManager.OriginStorage blankOriginEntry = new BrowserStorageStateManager.OriginStorage();
        blankOriginEntry.localStorage = Map.of("only", "one");
        singleBlank.origins = java.util.List.of(blankOriginEntry);
        Assert.assertEquals(BrowserStorageStateManager.selectOriginStorage(singleBlank, "https://a.example").localStorage,
                Map.of("only", "one"));
        BrowserStorageStateManager.StorageState twoOrigins = new BrowserStorageStateManager.StorageState();
        twoOrigins.origins = java.util.List.of(blankOriginEntry, new BrowserStorageStateManager.OriginStorage());
        Assert.assertTrue(BrowserStorageStateManager.selectOriginStorage(twoOrigins, "about:blank").localStorage.isEmpty());
    }

    @Test
    public void shouldNormalizeSameSiteExpiresEdgeCasesEmptyKeyAndRedactRuntimeErrors() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);
        when(driver.getCurrentUrl()).thenReturn("https://app.example.com");

        storageStateFile.set(Files.createTempFile("shaft-wd-edges", ".json"));
        Files.writeString(storageStateFile.get(), """
                {
                  "cookies": [
                    { "name": "c1", "value": "v1", "domain": "app.example.com", "expires": 0, "sameSite": "lax" },
                    { "name": "c1", "value": "v2", "domain": "app.example.com", "expires": -0.0, "sameSite": "unknown" },
                    { "name": "c2", "value": "v3", "domain": "app.example.com", "expiry": -5 },
                    { "name": "c3", "value": "v4", "domain": "app.example.com", "expiry": 1790000000000.0 }
                  ],
                  "origins": [
                    { "origin": "https://app.example.com", "localStorage": [ { "name": "", "value": "empty-key" }, { "name": "n", "value": null } ] }
                  ]
                }
                """);

        BrowserStorageStateManager.load(driver, storageStateFile.get().toString());
        var captor = org.mockito.ArgumentCaptor.forClass(Cookie.class);
        verify(options, times(4)).addCookie(captor.capture());
        Assert.assertEquals(captor.getAllValues().get(0).getExpiry().getTime(), 0L);
        Assert.assertEquals(captor.getAllValues().get(0).getSameSite(), "Lax");
        Assert.assertNull(captor.getAllValues().get(1).getExpiry());
        Assert.assertNull(captor.getAllValues().get(1).getSameSite());
        Assert.assertNull(captor.getAllValues().get(2).getExpiry());
        Assert.assertEquals(captor.getAllValues().get(3).getExpiry().getTime(), 1790000000000L);
        verify((JavascriptExecutor) driver).executeScript(LOAD_STORAGE_SCRIPT, Map.of("", "empty-key", "n", ""), Map.of());

        String secret = "RUNTIME_COOKIE_SECRET_999";
        org.mockito.Mockito.doThrow(new RuntimeException("rejected cookie " + secret))
                .when(options).addCookie(any(Cookie.class));
        IllegalStateException runtimeFail = Assert.expectThrows(IllegalStateException.class,
                () -> BrowserStorageStateManager.load(driver, storageStateFile.get().toString()));
        String runtimeMsg = runtimeFail.getMessage();
        Assert.assertNotNull(runtimeMsg);
        Assert.assertFalse(runtimeMsg.contains(secret));
        Assert.assertNull(runtimeFail.getCause());
    }

    @Test
    public void shouldWriteEmptyOriginOnAboutBlankSave() throws Exception {
        WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
        WebDriver.Options options = mock(WebDriver.Options.class);
        when(driver.manage()).thenReturn(options);
        when(driver.getCurrentUrl()).thenReturn("about:blank");
        when(options.getCookies()).thenReturn(Set.of());
        when(((JavascriptExecutor) driver).executeScript(STORAGE_SNAPSHOT_SCRIPT))
                .thenReturn(Map.of("localStorage", Map.of(), "sessionStorage", Map.of()));

        storageStateFile.set(Files.createTempFile("shaft-wd-about-blank", ".json"));
        BrowserStorageStateManager.save(driver, storageStateFile.get().toString());
        BrowserStorageStateManager.StorageState state =
                JSON.readValue(storageStateFile.get().toFile(), BrowserStorageStateManager.StorageState.class);
        Assert.assertEquals(state.origin, "");
        Assert.assertEquals(state.origins.getFirst().origin, "");
    }
}
