package com.shaft.dashboard.server;

import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpExchange;
import org.jspecify.annotations.Nullable;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.SecureRandom;
import java.util.List;
import java.util.Locale;
import java.util.Objects;

/**
 * Loopback HTTP security guard enforcing Host, Origin/Sec-Fetch-Site, CSRF token,
 * request body size limits, and baseline response security headers.
 */
final class SecurityGuard {

    static final int MAX_JSON_BODY_BYTES = 1_048_576;
    static final int MAX_ATTACHMENT_TEXT_BYTES = 131_072;
    static final long MAX_ATTACHMENT_IMAGE_BYTES = 25L * 1024L * 1024L;
    static final String TOKEN_HEADER = "X-SHAFT-Token";

    private static final String CSP_HTML =
            "default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline'; "
                    + "img-src 'self' data:; connect-src 'self'; object-src 'none'; "
                    + "frame-ancestors 'none'; base-uri 'self'";
    private static final String CSP_SANDBOX_IMAGE = "default-src 'none'; sandbox";
    private static final SecureRandom TOKEN_RNG = new SecureRandom();

    private final String authToken;

    SecurityGuard() {
        this(generateToken());
    }

    SecurityGuard(String authToken) {
        this.authToken = Objects.requireNonNull(authToken, "authToken");
    }

    String token() {
        return authToken;
    }

    static String generateToken() {
        byte[] bytes = new byte[24];
        TOKEN_RNG.nextBytes(bytes);
        StringBuilder sb = new StringBuilder(bytes.length * 2);
        for (byte b : bytes) {
            sb.append(String.format(Locale.ROOT, "%02x", b));
        }
        return sb.toString();
    }

    @Nullable
    String validateRequest(HttpExchange exchange, int actualPort, boolean mutating) {
        Headers headers = exchange.getRequestHeaders();
        if (!isAllowedHost(headers, actualPort) || !isAllowedOrigin(headers, actualPort)) {
            return "Forbidden Host or Origin";
        }
        if (mutating && !hasValidToken(headers)) {
            return "Missing or invalid " + TOKEN_HEADER;
        }
        return null;
    }

    @Nullable
    String validateTeamRequest(HttpExchange exchange) {
        Headers headers = exchange.getRequestHeaders();
        List<String> hosts = headers.get("Host");
        if (hosts == null || hosts.size() != 1) {
            return "Missing or ambiguous Host header";
        }
        String host = hosts.getFirst();
        if (host == null || host.isBlank()) {
            return "Blank Host header";
        }
        String secFetchSite = firstHeader(headers, "Sec-Fetch-Site");
        if (secFetchSite != null && !secFetchSite.isBlank()) {
            String s = secFetchSite.trim().toLowerCase(Locale.ROOT);
            if (!"same-origin".equals(s) && !"none".equals(s)) {
                return "Forbidden Sec-Fetch-Site";
            }
        }
        String origin = firstHeader(headers, "Origin");
        if (origin != null && !origin.isBlank() && !matchesHostHeader(origin, host.trim())) {
            return "Forbidden cross-origin request";
        }
        return null;
    }

    private static boolean matchesHostHeader(String rawOrigin, String hostHeader) {
        try {
            URI uri = URI.create(rawOrigin.trim());
            String scheme = uri.getScheme();
            if (!"http".equalsIgnoreCase(scheme) && !"https".equalsIgnoreCase(scheme)) {
                return false;
            }
            String originHost = uri.getHost();
            if (originHost == null) {
                return false;
            }
            int originPort = uri.getPort();
            String authority = originPort > 0
                    ? originHost.toLowerCase(Locale.ROOT) + ":" + originPort
                    : originHost.toLowerCase(Locale.ROOT);
            String normalizedHeader = hostHeader.toLowerCase(Locale.ROOT);
            return authority.equals(normalizedHeader)
                    || (originPort < 0 && normalizedHeader.startsWith(originHost.toLowerCase(Locale.ROOT) + ":"));
        } catch (IllegalArgumentException e) {
            return false;
        }
    }

    boolean isAllowedHost(Headers headers, int actualPort) {
        List<String> hosts = headers.get("Host");
        if (hosts == null || hosts.size() != 1) {
            return false;
        }
        String host = hosts.getFirst();
        if (host == null || host.isBlank()) {
            return false;
        }
        String normalized = host.trim().toLowerCase(Locale.ROOT);
        return normalized.equals("127.0.0.1:" + actualPort)
                || normalized.equals("localhost:" + actualPort)
                || normalized.equals("[::1]:" + actualPort)
                || normalized.equals("127.0.0.1")
                || normalized.equals("localhost")
                || normalized.equals("[::1]");
    }

    boolean isAllowedOrigin(Headers headers, int actualPort) {
        String secFetchSite = firstHeader(headers, "Sec-Fetch-Site");
        if (secFetchSite != null && !secFetchSite.isBlank()) {
            String s = secFetchSite.trim().toLowerCase(Locale.ROOT);
            if (!s.equals("same-origin") && !s.equals("none")) {
                return false;
            }
        }
        String origin = firstHeader(headers, "Origin");
        if (origin != null && !origin.isBlank() && !isLoopbackOrigin(origin, actualPort)) {
            return false;
        }
        String referer = firstHeader(headers, "Referer");
        if ((origin == null || origin.isBlank()) && referer != null && !referer.isBlank()) {
            return isLoopbackOrigin(referer, actualPort);
        }
        return true;
    }

    boolean hasValidToken(Headers headers) {
        String provided = firstHeader(headers, TOKEN_HEADER);
        if (provided == null || provided.isBlank()) {
            return false;
        }
        return constantTimeEquals(authToken, provided.trim());
    }

    static boolean constantTimeEquals(String expected, String actual) {
        return MessageDigest.isEqual(
                expected.getBytes(StandardCharsets.UTF_8),
                actual.getBytes(StandardCharsets.UTF_8));
    }

    static boolean isLoopbackOrigin(String rawUrl, int actualPort) {
        try {
            URI uri = URI.create(rawUrl.trim());
            String scheme = uri.getScheme();
            if (!"http".equalsIgnoreCase(scheme) && !"https".equalsIgnoreCase(scheme)) {
                return false;
            }
            String host = uri.getHost();
            if (host == null) {
                return false;
            }
            String lowerHost = host.toLowerCase(Locale.ROOT);
            if (!lowerHost.equals("127.0.0.1")
                    && !lowerHost.equals("localhost")
                    && !lowerHost.equals("[::1]")
                    && !lowerHost.equals("::1")) {
                return false;
            }
            int port = uri.getPort();
            return port == -1 || port == actualPort;
        } catch (IllegalArgumentException e) {
            return false;
        }
    }

    static void applyStandardHeaders(Headers responseHeaders, boolean isHtmlUi) {
        responseHeaders.set("Cache-Control", "no-store");
        responseHeaders.set("X-Content-Type-Options", "nosniff");
        responseHeaders.set("X-Frame-Options", "DENY");
        responseHeaders.set("Referrer-Policy", "no-referrer");
        if (isHtmlUi) {
            responseHeaders.set("Content-Security-Policy", CSP_HTML);
        }
    }

    static void applySandboxImageHeaders(Headers responseHeaders) {
        responseHeaders.set("Cache-Control", "no-store");
        responseHeaders.set("X-Content-Type-Options", "nosniff");
        responseHeaders.set("X-Frame-Options", "DENY");
        responseHeaders.set("Referrer-Policy", "no-referrer");
        responseHeaders.set("Content-Security-Policy", CSP_SANDBOX_IMAGE);
    }

    private static @Nullable String firstHeader(Headers headers, String name) {
        List<String> values = headers.get(name);
        if (values == null || values.isEmpty()) {
            return null;
        }
        return values.getFirst();
    }
}
