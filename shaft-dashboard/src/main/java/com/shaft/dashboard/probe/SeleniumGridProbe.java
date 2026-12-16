package com.shaft.dashboard.probe;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Probes local or configured Selenium Grid readiness via {@code /status}.
 */
final class SeleniumGridProbe implements ProbePlugin {

    private final HttpClient http;

    SeleniumGridProbe(HttpClient http) {
        this.http = http;
    }

    @Override
    public String id() {
        return "selenium-grid";
    }

    @Override
    public boolean isApplicable(Path repoRoot, Set<String> detectedStacks) {
        return detectedStacks.contains("grid");
    }

    @Override
    public List<Map<String, Object>> probe(Path repoRoot, String osFamily, boolean fast) {
        String gridUrl = System.getenv("SELENIUM_GRID_URL");
        boolean configured = gridUrl != null && !gridUrl.isBlank();
        String target = configured ? gridUrl.trim() : "http://127.0.0.1:4444";
        if (fast && !configured) {
            return List.of(ProbeSupport.checkItem("grid", "Selenium Grid", false, "info",
                    "Selenium Grid URL not configured (optional)", ""));
        }
        boolean ready = checkStatus(target);
        return List.of(ProbeSupport.checkItem("grid", "Selenium Grid", configured,
                ready ? "ok" : "info",
                ready ? "Grid ready at " + target : "Not listening at " + target,
                configured ? "Start Selenium Grid or switch target to local/cloud." : ""));
    }

    private boolean checkStatus(String baseUrl) {
        String norm = baseUrl.endsWith("/") ? baseUrl.substring(0, baseUrl.length() - 1) : baseUrl;
        try {
            HttpRequest req = HttpRequest.newBuilder()
                    .uri(URI.create(norm + "/status"))
                    .timeout(Duration.ofMillis(900))
                    .GET()
                    .build();
            HttpResponse<String> resp = http.send(req, HttpResponse.BodyHandlers.ofString());
            return resp.statusCode() == 200;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return false;
        } catch (Exception e) {
            return false;
        }
    }
}
