package com.shaft.gui.browser.internal;

import com.microsoft.playwright.BrowserContext;
import com.microsoft.playwright.Page;
import com.microsoft.playwright.options.Cookie;
import com.microsoft.playwright.options.SameSiteAttribute;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;
import tools.jackson.databind.json.JsonMapper;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

public class PlaywrightStorageStateManagerTest {
    private static final String STORAGE_SNAPSHOT_SCRIPT = "() => ({localStorage: Object.fromEntries(Object.entries(window.localStorage)), "
            + "sessionStorage: Object.fromEntries(Object.entries(window.sessionStorage))})";
    private static final String LOAD_STORAGE_SCRIPT = "(state) => { window.localStorage.clear(); window.sessionStorage.clear(); "
            + "for (const [key, value] of Object.entries(state.localStorage)) { window.localStorage.setItem(key, value); } "
            + "for (const [key, value] of Object.entries(state.sessionStorage)) { window.sessionStorage.setItem(key, value); } }";
    private static final JsonMapper JSON = JsonMapper.builder().build();

    private Path storageStateFile;

    @AfterMethod(alwaysRun = true)
    public void tearDown() throws Exception {
        if (storageStateFile != null) {
            Files.deleteIfExists(storageStateFile);
        }
    }

    @Test
    public void shouldRejectNullSession() {
        Page page = mock(Page.class);
        BrowserContext context = mock(BrowserContext.class);
        Assert.assertThrows(IllegalArgumentException.class, () -> PlaywrightStorageStateManager.save(null, page, "target/state.json"));
        Assert.assertThrows(IllegalArgumentException.class, () -> PlaywrightStorageStateManager.save(context, null, "target/state.json"));
        Assert.assertThrows(IllegalArgumentException.class, () -> PlaywrightStorageStateManager.load(null, page, "target/state.json"));
    }

    @Test
    public void shouldRejectBlankPath() {
        Page page = mock(Page.class);
        BrowserContext context = mock(BrowserContext.class);
        Assert.assertThrows(IllegalArgumentException.class, () -> PlaywrightStorageStateManager.save(context, page, " "));
        Assert.assertThrows(IllegalArgumentException.class, () -> PlaywrightStorageStateManager.load(context, page, null));
    }

    @Test
    public void shouldSaveCookiesAndStorageToJsonFile() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("https://example.com/app");

        Cookie cookie = new Cookie("authToken", "secret")
                .setDomain("example.com")
                .setPath("/")
                .setSecure(true)
                .setHttpOnly(true)
                .setSameSite(SameSiteAttribute.STRICT);
        when(context.cookies()).thenReturn(List.of(cookie));
        when(page.evaluate(STORAGE_SNAPSHOT_SCRIPT)).thenReturn(Map.of(
                "localStorage", Map.of("authToken", "storage-secret"),
                "sessionStorage", Map.of("tab", "checkout")));

        storageStateFile = Files.createTempFile("shaft-pw-storage-state", ".json");
        PlaywrightStorageStateManager.save(context, page, storageStateFile.toString());

        BrowserStorageStateManager.StorageState state =
                JSON.readValue(storageStateFile.toFile(), BrowserStorageStateManager.StorageState.class);

        Assert.assertEquals(state.schemaVersion, "1.0");
        Assert.assertEquals(state.origin, "https://example.com");
        Assert.assertEquals(state.cookies.size(), 1);
        BrowserStorageStateManager.CookieState savedCookie = state.cookies.getFirst();
        Assert.assertEquals(savedCookie.name, "authToken");
        Assert.assertEquals(savedCookie.value, "secret");
        Assert.assertEquals(savedCookie.domain, "example.com");
        Assert.assertEquals(savedCookie.sameSite, "Strict");
        Assert.assertTrue(savedCookie.secure);
        Assert.assertTrue(savedCookie.httpOnly);
        Assert.assertEquals(state.origins.size(), 1);
        BrowserStorageStateManager.OriginStorage originStorage = state.origins.getFirst();
        Assert.assertEquals(originStorage.localStorage, Map.of("authToken", "storage-secret"));
        Assert.assertEquals(originStorage.sessionStorage, Map.of("tab", "checkout"));
    }

    /**
     * The fixture below is the exact JSON shape written by {@link BrowserStorageStateManager} (the WebDriver
     * backend), proving that a storage-state file produced by one backend loads correctly through the other.
     */
    @Test
    public void shouldLoadCookiesAndStorageFromWebDriverProducedJsonFile() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("https://example.com/app");

        storageStateFile = Files.createTempFile("shaft-pw-storage-state", ".json");
        Files.writeString(storageStateFile, """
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

        PlaywrightStorageStateManager.load(context, page, storageStateFile.toString());

        verify(context, times(1)).clearCookies();
        var cookiesCaptor = org.mockito.ArgumentCaptor.forClass(List.class);
        verify(context, times(1)).addCookies(cookiesCaptor.capture());
        @SuppressWarnings("unchecked")
        List<Cookie> addedCookies = (List<Cookie>) cookiesCaptor.getValue();
        Assert.assertEquals(addedCookies.size(), 1);
        Cookie addedCookie = addedCookies.getFirst();
        Assert.assertEquals(addedCookie.name, "authToken");
        Assert.assertEquals(addedCookie.value, "secret");
        Assert.assertEquals(addedCookie.domain, "example.com");
        Assert.assertEquals(addedCookie.sameSite, SameSiteAttribute.STRICT);
        Assert.assertEquals(addedCookie.secure, Boolean.TRUE);
        Assert.assertEquals(addedCookie.httpOnly, Boolean.TRUE);
        Assert.assertEquals(addedCookie.expires, Double.valueOf(-1));

        verify(page).evaluate(LOAD_STORAGE_SCRIPT,
                Map.of("localStorage", Map.of("authToken", "storage-secret"),
                        "sessionStorage", Map.of("tab", "checkout")));
    }

    @Test
    public void shouldRaiseIllegalStateWhenLoadFileMissing() {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);

        Assert.assertThrows(IllegalStateException.class,
                () -> PlaywrightStorageStateManager.load(context, page, "target/does-not-exist-" + System.nanoTime() + ".json"));
    }

    @Test
    public void shouldDefaultToEmptyStorageAndSkipCookiesWhenNonePresent() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);

        storageStateFile = Files.createTempFile("shaft-pw-storage-state-empty", ".json");
        Files.writeString(storageStateFile, """
                {
                  "schemaVersion" : "1.0",
                  "origin" : "https://example.com",
                  "cookies" : [ ],
                  "origins" : [ ]
                }
                """);

        PlaywrightStorageStateManager.load(context, page, storageStateFile.toString());

        verify(context, times(1)).clearCookies();
        verify(context, never()).addCookies(any());
        verify(page).evaluate(LOAD_STORAGE_SCRIPT, Map.of("localStorage", Map.of(), "sessionStorage", Map.of()));
    }

    @Test
    public void shouldLoadStandardPlaywrightStorageStateWithMatchingOriginAndExpiresSeconds() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("https://app.example.com/dashboard");

        storageStateFile = Files.createTempFile("shaft-pw-native-storage-state", ".json");
        Files.writeString(storageStateFile, """
                {
                  "cookies": [
                    {
                      "name": "persistent",
                      "value": "p-val",
                      "domain": ".example.com",
                      "path": "/app",
                      "expires": 1790000000.5,
                      "httpOnly": true,
                      "secure": true,
                      "sameSite": "Lax"
                    },
                    {
                      "name": "sessionOnly",
                      "value": "s-val",
                      "domain": "app.example.com",
                      "path": "/",
                      "expires": -1,
                      "httpOnly": false,
                      "secure": false,
                      "sameSite": "None"
                    }
                  ],
                  "origins": [
                    {
                      "origin": "https://other.example.com",
                      "localStorage": [ { "name": "wrong", "value": "nope" } ]
                    },
                    {
                      "origin": "https://app.example.com",
                      "localStorage": [ { "name": "token", "value": "abc-123" } ]
                    }
                  ]
                }
                """);

        PlaywrightStorageStateManager.load(context, page, storageStateFile.toString());

        verify(context, times(1)).clearCookies();
        var cookiesCaptor = org.mockito.ArgumentCaptor.forClass(List.class);
        verify(context, times(1)).addCookies(cookiesCaptor.capture());
        @SuppressWarnings("unchecked")
        List<Cookie> addedCookies = (List<Cookie>) cookiesCaptor.getValue();
        Assert.assertEquals(addedCookies.size(), 2);

        Cookie persistent = addedCookies.get(0);
        Assert.assertEquals(persistent.name, "persistent");
        Assert.assertEquals(persistent.value, "p-val");
        Assert.assertEquals(persistent.domain, ".example.com");
        Assert.assertEquals(persistent.path, "/app");
        Assert.assertEquals(persistent.expires, Double.valueOf(1790000000.5));
        Assert.assertEquals(persistent.httpOnly, Boolean.TRUE);
        Assert.assertEquals(persistent.secure, Boolean.TRUE);
        Assert.assertEquals(persistent.sameSite, SameSiteAttribute.LAX);

        Cookie sessionOnly = addedCookies.get(1);
        Assert.assertEquals(sessionOnly.name, "sessionOnly");
        Assert.assertEquals(sessionOnly.expires, Double.valueOf(-1));
        Assert.assertEquals(sessionOnly.sameSite, SameSiteAttribute.NONE);

        verify(page).evaluate(LOAD_STORAGE_SCRIPT,
                Map.of("localStorage", Map.of("token", "abc-123"), "sessionStorage", Map.of()));
    }

    @Test
    public void shouldNotCrossLoadUnmatchedMultiOriginStorage() throws Exception {
        // assert-justified: Mockito verify checks empty localStorage/sessionStorage map passed to page.evaluate
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("https://unrelated.example.org");

        storageStateFile = Files.createTempFile("shaft-pw-unmatched-origin", ".json");
        Files.writeString(storageStateFile, """
                {
                  "cookies": [],
                  "origins": [
                    { "origin": "https://a.example.com", "localStorage": [ { "name": "k", "value": "v1" } ] },
                    { "origin": "https://b.example.com", "localStorage": [ { "name": "k", "value": "v2" } ] }
                  ]
                }
                """);

        PlaywrightStorageStateManager.load(context, page, storageStateFile.toString());

        verify(page).evaluate(LOAD_STORAGE_SCRIPT, Map.of("localStorage", Map.of(), "sessionStorage", Map.of()));
    }

    @Test
    public void shouldFailLoudlyWithoutLeakingSecretsOnMalformedJson() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        String secret = "SUPER_SECRET_COOKIE_TOKEN_987654";

        storageStateFile = Files.createTempFile("shaft-pw-malformed", ".json");
        Files.writeString(storageStateFile, "{\"cookies\":[{\"name\":\"sid\",\"value\":\"" + secret + "\"");

        IllegalStateException thrown = Assert.expectThrows(IllegalStateException.class,
                () -> PlaywrightStorageStateManager.load(context, page, storageStateFile.toString()));

        String message = thrown.getMessage();
        Assert.assertNotNull(message);
        Assert.assertFalse(message.contains(secret), "Exception message must not echo raw JSON content.");
        Assert.assertNull(thrown.getCause(), "Malformed JSON exception must not attach raw parser cause.");
    }

    @Test
    public void shouldWriteEmptyOriginOnAboutBlankInsteadOfAboutNull() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("about:blank");
        when(context.cookies()).thenReturn(List.of());
        when(page.evaluate(STORAGE_SNAPSHOT_SCRIPT)).thenReturn(Map.of("localStorage", Map.of(), "sessionStorage", Map.of()));

        storageStateFile = Files.createTempFile("shaft-pw-about-blank", ".json");
        PlaywrightStorageStateManager.save(context, page, storageStateFile.toString());

        BrowserStorageStateManager.StorageState state =
                JSON.readValue(storageStateFile.toFile(), BrowserStorageStateManager.StorageState.class);
        Assert.assertEquals(state.origin, "");
        Assert.assertEquals(state.origins.getFirst().origin, "");
    }

    @Test
    public void shouldTrimSameSiteAndRedactRuntimeApplyFailures() throws Exception {
        BrowserContext context = mock(BrowserContext.class);
        Page page = mock(Page.class);
        when(page.url()).thenReturn("https://app.example.com");
        String secret = "PW_RUNTIME_SECRET_777";

        storageStateFile = Files.createTempFile("shaft-pw-runtime-edges", ".json");
        Files.writeString(storageStateFile, """
                {
                  "cookies": [ { "name": "c", "value": "v", "domain": "app.example.com", "sameSite": " Lax " } ],
                  "origins": []
                }
                """);

        PlaywrightStorageStateManager.load(context, page, storageStateFile.toString());
        var captor = org.mockito.ArgumentCaptor.forClass(List.class);
        verify(context, times(1)).addCookies(captor.capture());
        @SuppressWarnings("unchecked")
        List<Cookie> cookies = (List<Cookie>) captor.getValue();
        Assert.assertEquals(cookies.getFirst().sameSite, SameSiteAttribute.LAX);

        org.mockito.Mockito.doThrow(new RuntimeException("failed adding cookie " + secret))
                .when(context).addCookies(any());
        IllegalStateException thrown = Assert.expectThrows(IllegalStateException.class,
                () -> PlaywrightStorageStateManager.load(context, page, storageStateFile.toString()));
        String msg = thrown.getMessage();
        Assert.assertNotNull(msg);
        Assert.assertFalse(msg.contains(secret));
        Assert.assertNull(thrown.getCause());
    }
}
