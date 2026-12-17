package com.shaft.mcp;

import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.net.URI;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class GuideServiceTest {
    @Test
    void searchReturnsOfficialPomLocatorGuidanceAndCode() {
        FakeGuideHttpClient http = new FakeGuideHttpClient(baseResponses());
        GuideService service = new GuideService(http);

        McpGuideSearchResult result = service.search("page object model locators SHAFT.GUI.Locator", 5);

        assertEquals(McpGuideSearchResult.CURRENT_SCHEMA_VERSION, result.schemaVersion());
        assertTrue(result.matches().stream()
                .anyMatch(match -> match.url().contains("Solution_Design#page-object-model-pom")));
        assertTrue(result.matches().stream()
                .anyMatch(match -> match.url().contains("Shaft_Locator_Builder#basic-syntax")
                        && match.codeBlocks().stream()
                        .anyMatch(block -> block.code().contains("SHAFT.GUI.Locator"))));
        assertTrue(result.guidanceRules().stream().anyMatch(rule -> rule.contains("avoid @FindBy")));
        assertTrue(result.guidanceRules().stream().anyMatch(rule -> rule.contains("do not invent APIs")));
        assertTrue(result.guidanceRules().stream().anyMatch(rule -> rule.contains("Thread.sleep")));
        assertTrue(result.guidanceRules().stream().anyMatch(rule -> rule.contains("request builders")));
        assertTrue(http.requested().stream()
                .allMatch(uri -> "docs.automatest.org".equalsIgnoreCase(uri.getHost())));
    }

    @Test
    void searchSupportsShaftChaosAndLegacyRoutesAndBlocksTagArchiveAndInvalidRoutes() throws IOException {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {"id": 1, "pageTitle": "SHAFT Start", "sectionTitle": "Overview", "sectionRoute": "/shaft/start/overview"},
                    {"id": 2, "pageTitle": "Chaos Start", "sectionTitle": "Quickstart", "sectionRoute": "/chaos/install/quickstart"},
                    {"id": 3, "pageTitle": "Legacy Docs", "sectionTitle": "Legacy", "sectionRoute": "/docs/start/legacy"},
                    {"id": 4, "pageTitle": "SHAFT Tag", "sectionTitle": "Tag", "sectionRoute": "/shaft/tags/web"},
                    {"id": 5, "pageTitle": "Chaos Tag", "sectionTitle": "Tag", "sectionRoute": "/chaos/tags/cli"},
                    {"id": 6, "pageTitle": "Archived", "sectionTitle": "Old", "sectionRoute": "/shaft/archive/v9"}
                  ],
                  "index": {"invertedIndex": [["portal", {"title": {"1": {}, "2": {}, "3": {}, "4": {}, "5": {}, "6": {}}}]]}
                }
                """);
        responses.put("https://docs.automatest.org/shaft/start/overview",
                "<html><body><main><p>Canonical SHAFT overview.</p></main></body></html>");
        responses.put("https://docs.automatest.org/chaos/install/quickstart",
                "<html><body><main><p>Canonical Chaos quickstart.</p></main></body></html>");
        responses.put("https://docs.automatest.org/docs/start/legacy",
                "<html><body><main><p>Legacy compatible SHAFT route.</p></main></body></html>");

        FakeGuideHttpClient http = new FakeGuideHttpClient(responses);
        McpGuideSearchResult result = new GuideService(http).search("portal", 5);

        assertEquals(3, result.matches().size());
        assertFalse(GuideService.isPublicDocsRoute(null));
        assertEquals(URI.create("https://shafthq.github.io/docs/start/legacy"),
                GuideService.officialUri("https://shafthq.github.io/docs/start/legacy"));
        assertThrows(IllegalArgumentException.class,
                () -> GuideService.officialUri("http://docs.automatest.org/shaft/start/overview"));
        assertThrows(IllegalArgumentException.class,
                () -> GuideService.officialUri("https:///shaft/start/overview"));
        assertThrows(IllegalArgumentException.class,
                () -> GuideService.officialUri("https://evil.test/shaft/start/overview"));
        assertThrows(IllegalArgumentException.class,
                () -> GuideService.officialUri("https://docs.automatest.org/shaft/tags/web"));

        java.nio.file.Path tempWorkspace = java.nio.file.Files.createTempDirectory("shaft-guide-ctor");
        try {
            assertNotNull(new GuideService(tempWorkspace));
        } finally {
            java.nio.file.Files.deleteIfExists(tempWorkspace);
        }
    }

    @Test
    void searchDoesNotFetchNonOfficialRoutesFromIndex() {
        FakeGuideHttpClient http = new FakeGuideHttpClient(baseResponses());
        GuideService service = new GuideService(http);

        McpGuideSearchResult result = service.search("external provider", 5);

        assertTrue(result.matches().isEmpty());
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("No official guide sections")));
        assertFalse(http.requested().stream().anyMatch(uri -> uri.toString().contains("evil.test")));
    }

    @Test
    void searchReturnsWarningWhenIndexIsUnavailable() {
        GuideService service = new GuideService(uri -> {
            throw new IOException("offline");
        });

        McpGuideSearchResult result = service.search("api testing", 5);

        assertTrue(result.matches().isEmpty());
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("Could not read")));
    }

    @Test
    void searchClampsRequestedResultCount() {
        Map<String, String> responses = manyApiResponses();
        GuideService service = new GuideService(new FakeGuideHttpClient(responses));

        McpGuideSearchResult result = service.search("api", 99);

        assertEquals(5, result.matches().size());
    }

    @Test
    void searchSkipsDuplicateRoutesAndUnreadablePages() {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {"id": 1, "pageTitle": "Locators", "sectionTitle": "One", "sectionRoute": "/docs/reference/locators#one"},
                    {"id": 2, "pageTitle": "Locators", "sectionTitle": "Duplicate", "sectionRoute": "/docs/reference/locators#one"},
                    {"id": 3, "pageTitle": "Actions", "sectionTitle": "Click", "sectionRoute": "/docs/reference/actions#click"}
                  ],
                  "index": {"invertedIndex": [
                    ["only"],
                    ["locat", {"title": {"1": {}, "2": {}}}],
                    ["action", {"content": {"3": {}}}]
                  ]}
                }
                """);
        responses.put("https://docs.automatest.org/docs/reference/actions", """
                <html><body><main><h2 id="click">Click</h2><p>Click the control.</p></main></body></html>
                """);
        FakeGuideHttpClient http = new FakeGuideHttpClient(responses);
        McpGuideSearchResult result = new GuideService(http).search("locat action", 5);

        assertEquals(1, result.matches().size());
        assertTrue(result.matches().getFirst().url().contains("/docs/reference/actions#click"));
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("Skipped an unreadable official guide page")));
        assertEquals(1, http.requested().stream().filter(uri -> uri.getPath().endsWith("/locators")).count());
    }

    @Test
    void searchKeepsOtherMatchesWhenAPageFetchIsInterrupted() {
        Map<String, String> responses = pageResponses();
        InterruptGuideClient http = new InterruptGuideClient(
                responses, Set.of("https://docs.automatest.org/docs/reference/locators"));
        try {
            McpGuideSearchResult result = new GuideService(http).search("locat action", 5);

            assertEquals(1, result.matches().size());
            assertTrue(result.matches().getFirst().excerpt().contains("Click the control"));
            assertTrue(result.warnings().stream()
                    .anyMatch(warning -> warning.contains("Skipped an unreadable official guide page")));
            assertTrue(Thread.currentThread().isInterrupted());
        } finally {
            Thread.interrupted();
        }
    }

    @Test
    void searchWarnsWhenTheIndexFetchIsInterrupted() {
        InterruptGuideClient http = new InterruptGuideClient(Map.of(), Set.of(GuideService.GUIDE_INDEX_URI.toString()));
        try {
            McpGuideSearchResult result = new GuideService(http).search("api testing", 5);

            assertTrue(result.matches().isEmpty());
            assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("Could not read")));
            assertTrue(Thread.currentThread().isInterrupted());
        } finally {
            Thread.interrupted();
        }
    }

    @Test
    void searchClassifiesHeadingsCodeAndClampsABlankQuery() {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {"id": 1, "pageTitle": "Headings", "sectionTitle": "Present", "sectionRoute": "/docs/guides/headings#present"},
                    {"id": 2, "pageTitle": "Headings", "sectionTitle": "Missing", "sectionRoute": "/docs/guides/missing#absent"}
                  ],
                  "index": {"invertedIndex": [["heading", {"title": {"1": {}, "2": {}}, "mystery": {"1": {}}}]]}
                }
                """);
        responses.put("https://docs.automatest.org/docs/guides/headings", """
                <html><body>
                  <h2 id="present">Present</h2>
                  <p>%s</p>
                  <pre>public class SamplePage {}</pre>
                  <pre>   </pre>
                  <pre>int value = 1;</pre>
                  <h2 id="next">Next</h2>
                  <p>Should stay outside the present section.</p>
                </body></html>
                """.formatted("x".repeat(950)));
        responses.put("https://docs.automatest.org/docs/guides/missing", """
                <html><body><p>Whole page body for the missing fragment.</p></body></html>
                """);
        McpGuideSearchResult result = new GuideService(new FakeGuideHttpClient(responses)).search("heading", 5);
        McpGuideSearchResult defaults = new GuideService(new FakeGuideHttpClient(responses)).search("   ", 0);
        McpGuideSearchResult nullQuery = new GuideService(new FakeGuideHttpClient(manyApiResponses())).search(null, -1);

        McpGuideMatch present = result.matches().stream()
                .filter(match -> match.url().contains("#present")).findFirst().orElseThrow();
        McpGuideMatch missing = result.matches().stream()
                .filter(match -> match.url().contains("#absent")).findFirst().orElseThrow();
        assertTrue(present.excerpt().startsWith("Present"));
        assertTrue(present.excerpt().endsWith("..."));
        assertFalse(present.excerpt().contains("Should stay outside"));
        assertEquals(McpCodeBlock.Kind.FULL_CLASS, present.codeBlocks().get(0).kind());
        assertEquals(McpCodeBlock.Kind.ACTION, present.codeBlocks().get(1).kind());
        assertEquals(2, present.codeBlocks().size());
        assertTrue(missing.excerpt().contains("Whole page body"));
        assertEquals(
                "SHAFT guide best practices locators actions API GUI CLI troubleshooting",
                defaults.query());
        assertEquals(5, nullQuery.matches().size());
        assertEquals(
                "SHAFT guide best practices locators actions API GUI CLI troubleshooting",
                nullQuery.query());
    }

    @Test
    void searchDoesNotFetchArchiveTagOrMaintainerRoutesAndMatchesPrefixes() {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {"id": 1, "pageTitle": "Tags", "sectionTitle": "Api", "sectionRoute": "/docs/tags/api"},
                    {"id": 2, "pageTitle": "Archive", "sectionTitle": "Api", "sectionRoute": "/docs/archive/old/api"},
                    {"id": 3, "pageTitle": "Maintainer", "sectionTitle": "Api", "sectionRoute": "/docs/maintainers/api"},
                    {"id": 4, "pageTitle": "Other", "sectionTitle": "Topic", "sectionRoute": "/docs/reference/other"}
                  ],
                  "index": {"invertedIndex": [["locators", {"content": {"4": {}}}]]}
                }
                """);
        responses.put("https://docs.automatest.org/docs/reference/other", """
                <html><body><main><p>Prefix matched guide text.</p></main></body></html>
                """);
        FakeGuideHttpClient http = new FakeGuideHttpClient(responses);

        McpGuideSearchResult prefixed = new GuideService(http).search("locat", 5);

        assertEquals(1, prefixed.matches().size());
        assertTrue(prefixed.matches().getFirst().excerpt().contains("Prefix matched"));
        assertTrue(http.requested().stream().noneMatch(uri -> uri.getPath().contains("/docs/tags")
                || uri.getPath().contains("/docs/archive/")
                || uri.getPath().contains("/docs/maintainers/")));
    }

    private static Map<String, String> pageResponses() {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {"id": 1, "pageTitle": "Locators", "sectionTitle": "One", "sectionRoute": "/docs/reference/locators#one"},
                    {"id": 3, "pageTitle": "Actions", "sectionTitle": "Click", "sectionRoute": "/docs/reference/actions#click"}
                  ],
                  "index": {"invertedIndex": [
                    ["locat", {"title": {"1": {}}}],
                    ["action", {"content": {"3": {}}}]
                  ]}
                }
                """);
        responses.put("https://docs.automatest.org/docs/reference/locators", """
                <html><body><main><h2 id="one">One</h2><p>Locator text.</p></main></body></html>
                """);
        responses.put("https://docs.automatest.org/docs/reference/actions", """
                <html><body><main><h2 id="click">Click</h2><p>Click the control.</p></main></body></html>
                """);
        return responses;
    }

    private static Map<String, String> baseResponses() {
        Map<String, String> responses = new HashMap<>();
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {
                  "documents": [
                    {
                      "id": 1,
                      "pageTitle": "Test Automation Solution Design Patterns",
                      "sectionTitle": "Page Object Model (POM)",
                      "sectionRoute": "/docs/reference/guides/Solution_Design#page-object-model-pom",
                      "type": "docs"
                    },
                    {
                      "id": 2,
                      "pageTitle": "SHAFT Locator Builder",
                      "sectionTitle": "Basic Syntax",
                      "sectionRoute": "/docs/reference/actions/GUI/didYouKnow/Shaft_Locator_Builder#basic-syntax",
                      "type": "docs"
                    },
                    {
                      "id": 3,
                      "pageTitle": "Element Identification Best Practices",
                      "sectionTitle": "Use By Objects, Not FindBy",
                      "sectionRoute": "/docs/reference/guides/Element_Identification#use-by-objects-not-findby",
                      "type": "docs"
                    },
                    {
                      "id": 4,
                      "pageTitle": "External Provider",
                      "sectionTitle": "External Provider",
                      "sectionRoute": "https://evil.test/docs/external",
                      "type": "docs"
                    }
                  ],
                  "index": {
                    "invertedIndex": [
                      ["page", {"title": {"1": {}}, "content": {"1": {}}}],
                      ["object", {"title": {"1": {}}, "content": {"1": {}}}],
                      ["model", {"title": {"1": {}}, "content": {"1": {}}}],
                      ["pom", {"title": {"1": {}}, "content": {"1": {}}}],
                      ["locat", {"title": {"2": {}}, "content": {"2": {}, "3": {}}}],
                      ["shaft", {"content": {"1": {}, "2": {}, "3": {}}}],
                      ["gui", {"content": {"1": {}, "2": {}}}],
                      ["external", {"title": {"4": {}}, "content": {"4": {}}}]
                    ]
                  }
                }
                """);
        responses.put("https://docs.automatest.org/docs/reference/guides/Solution_Design", """
                <html><body><main>
                  <h1>Test Automation Solution Design Patterns</h1>
                  <h2 id="page-object-model-pom">Page Object Model (POM)</h2>
                  <p>The Page Object Model encapsulates each page in a class.</p>
                  <pre><code>public class LoginPage {
                    private final SHAFT.GUI.WebDriver driver;
                    public LoginPage(SHAFT.GUI.WebDriver driver) { this.driver = driver; }
                  }</code></pre>
                  <h2 id="fluent-page-object-method-chaining">Fluent Page Object</h2>
                </main></body></html>
                """);
        responses.put("https://docs.automatest.org/docs/reference/actions/GUI/didYouKnow/Shaft_Locator_Builder", """
                <html><body><main>
                  <h1>SHAFT Locator Builder</h1>
                  <h2 id="basic-syntax">Basic Syntax</h2>
                  <p>SHAFT.GUI.Locator builds Selenium By locators.</p>
                  <pre><code>By button = SHAFT.GUI.Locator
                      .hasTagName("button")
                      .hasText("Login")
                      .build();</code></pre>
                  <h2 id="available-builder-methods">Available Builder Methods</h2>
                </main></body></html>
                """);
        responses.put("https://docs.automatest.org/docs/reference/guides/Element_Identification", """
                <html><body><main>
                  <h1>Element Identification Best Practices</h1>
                  <h2 id="use-by-objects-not-findby">Use By Objects, Not FindBy</h2>
                  <p>Use By objects because SHAFT element handling already provides waits and retries.</p>
                </main></body></html>
                """);
        return responses;
    }

    private static Map<String, String> manyApiResponses() {
        Map<String, String> responses = new HashMap<>();
        StringBuilder documents = new StringBuilder();
        StringBuilder postings = new StringBuilder();
        for (int index = 1; index <= 6; index++) {
            if (index > 1) {
                documents.append(",");
                postings.append(",");
            }
            documents.append("""
                    {"id":%d,"pageTitle":"API Testing %d","sectionTitle":"API Section %d","sectionRoute":"/docs/testing/api-%d","type":"docs"}\
                    """.formatted(index, index, index, index));
            postings.append("\"").append(index).append("\":{}");
            responses.put("https://docs.automatest.org/docs/testing/api-" + index, """
                    <html><body><main><h1>API Testing</h1><p>Use official SHAFT API guide examples.</p></main></body></html>
                    """);
        }
        responses.put(GuideService.GUIDE_INDEX_URI.toString(), """
                {"documents":[%s],"index":{"invertedIndex":[["api",{"title":{%s},"content":{%s}}]]}}
                """.formatted(documents, postings, postings));
        return responses;
    }

    private static final class FakeGuideHttpClient implements GuideService.GuideHttpClient {
        private final Map<String, String> responses;
        private final List<URI> requested = new java.util.ArrayList<>();

        private FakeGuideHttpClient(Map<String, String> responses) {
            this.responses = responses;
        }

        @Override
        public String get(URI uri) throws IOException {
            requested.add(uri);
            String response = responses.get(uri.toString());
            if (response == null) {
                throw new IOException("No fixture for " + uri);
            }
            return response;
        }

        private List<URI> requested() {
            return List.copyOf(requested);
        }
    }

    @Test
    void diskCacheServesWithin24hTtlAndFallsBackWhenOffline(@org.junit.jupiter.api.io.TempDir java.nio.file.Path temp) throws Exception {
        org.junit.jupiter.api.Assertions.assertNotNull(new GuideService(temp));
        java.nio.file.Path cacheFile = temp.resolve(".shaft/state/cache/guide-index.json");
        java.util.concurrent.atomic.AtomicInteger indexCalls = new java.util.concurrent.atomic.AtomicInteger();
        String indexPayload = """
                {
                  "documents": [
                    {"id": "1", "pageTitle": "Locators", "sectionTitle": "Builder", "sectionRoute": "/docs/guides/locators#builder", "type": "docs"}
                  ],
                  "index": {"invertedIndex": [["locators", {"title": {"1": {}}}]]}
                }
                """;
        GuideService.GuideHttpClient countingClient = uri -> {
            if (GuideService.GUIDE_INDEX_URI.equals(uri)) {
                if (indexCalls.incrementAndGet() > 1) {
                    throw new IOException("offline");
                }
                return indexPayload;
            }
            return "<html><body><main><h2 id=\"builder\">Builder</h2><p>Use SHAFT.GUI.Locator</p></main></body></html>";
        };
        java.time.Instant t0 = java.time.Instant.parse("2026-12-12T00:00:00Z");
        GuideService freshService = new GuideService(countingClient, cacheFile, java.time.Clock.fixed(t0, java.time.ZoneOffset.UTC));
        McpGuideSearchResult first = freshService.search("locators", Integer.valueOf(3));
        assertEquals(1, first.matches().size());
        assertEquals(1, indexCalls.get());
        assertTrue(java.nio.file.Files.isRegularFile(cacheFile));

        // Within 24h TTL -> does not re-fetch GUIDE_INDEX_URI
        McpGuideSearchResult second = freshService.search("locators", (Integer) null);
        assertEquals(1, second.matches().size());
        assertEquals(1, indexCalls.get());

        // Past 24h TTL + offline -> falls back to stale disk cache cleanly
        GuideService expiredOffline = new GuideService(
                countingClient,
                cacheFile,
                java.time.Clock.fixed(t0.plus(java.time.Duration.ofHours(25)), java.time.ZoneOffset.UTC));
        McpGuideSearchResult third = expiredOffline.search("locators", 2);
        assertEquals(1, third.matches().size());
        assertEquals(2, indexCalls.get());
        assertTrue(third.warnings().stream().anyMatch(w -> w.contains("cached SHAFT guide index")));

        java.nio.file.Files.writeString(cacheFile, "   ", java.nio.charset.StandardCharsets.UTF_8);
        GuideService blankCache = new GuideService(
                new FakeGuideHttpClient(Map.of()),
                cacheFile,
                java.time.Clock.fixed(t0, java.time.ZoneOffset.UTC));
        assertTrue(blankCache.search("locators", 2).matches().isEmpty());
    }

    @Test
    void catalogSearchCoversConfigDesktopEngineRetroAndMultiTokenAndScoring() {
        Map<String, Object> configHits = McpToolCatalogSearch.search("properties", "config", 20);
        assertTrue(((Integer) configHits.get("matchCount")) > 0);

        Map<String, Object> visualDiffHits = McpToolCatalogSearch.search("visual baseline", "all", 20);
        assertTrue(((Integer) visualDiffHits.get("matchCount")) > 0);

        Map<String, Object> retroHits = McpToolCatalogSearch.search("", "retro", 20);
        assertEquals(3, retroHits.get("matchCount"));
    }

    private static final class InterruptGuideClient implements GuideService.GuideHttpClient {
        private final Map<String, String> responses;
        private final Set<String> interruptedUris;

        private InterruptGuideClient(Map<String, String> responses, Set<String> interruptedUris) {
            this.responses = responses;
            this.interruptedUris = interruptedUris;
        }

        @Override
        public String get(URI uri) throws IOException, InterruptedException {
            if (interruptedUris.contains(uri.toString())) {
                throw new InterruptedException("stopped");
            }
            String response = responses.get(uri.toString());
            if (response == null) {
                throw new IOException("No fixture for " + uri);
            }
            return response;
        }
    }
}
