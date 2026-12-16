package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
import com.sun.net.httpserver.HttpExchange;
import org.jspecify.annotations.Nullable;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Constant-time {@code Authorization: Bearer <token>} authentication provider backed by
 * a configured JSON credential file. Raw tokens are hashed with SHA-256 in memory.
 */
public final class BearerTokenAuthProvider implements AuthProvider {

    private static final class TokenEntry {
        private final byte[] sha256Digest;
        private final String actor;
        private final Role role;

        TokenEntry(byte[] sha256Digest, String actor, Role role) {
            this.sha256Digest = sha256Digest;
            this.actor = actor;
            this.role = role;
        }
    }

    private final List<TokenEntry> entries;

    private BearerTokenAuthProvider(List<TokenEntry> entries) {
        if (entries.isEmpty()) {
            throw new IllegalArgumentException("Bearer token auth config must define at least one token entry");
        }
        this.entries = List.copyOf(entries);
    }

    /** Builds a {@link BearerTokenAuthProvider} from parsed {@code --auth-config} JSON. */
    public static BearerTokenAuthProvider fromConfig(Map<String, Object> config) {
        List<TokenEntry> loaded = new ArrayList<>();
        Object rawTokens = config.get("tokens");
        if (rawTokens instanceof List<?> list) {
            for (Object item : list) {
                if (item instanceof Map<?, ?> m) {
                    Map<String, Object> row = DashboardJson.asObjectMap(m);
                    String actor = DashboardJson.str(row, "actor", "token-user").trim();
                    Role role = Role.parse(DashboardJson.str(row, "role", "VIEWER"));
                    byte[] digest = resolveDigest(
                            DashboardJson.str(row, "token", ""),
                            DashboardJson.str(row, "tokenHash", ""));
                    loaded.add(new TokenEntry(digest, actor.isEmpty() ? "token-user" : actor, role));
                }
            }
        } else if (rawTokens instanceof Map<?, ?> map) {
            for (Map.Entry<?, ?> entry : map.entrySet()) {
                if (entry.getKey() == null) {
                    continue;
                }
                String rawTok = String.valueOf(entry.getKey());
                Map<String, Object> row = DashboardJson.asObjectMap(entry.getValue());
                String actor = DashboardJson.str(row, "actor", "token-user").trim();
                Role role = Role.parse(DashboardJson.str(row, "role", "VIEWER"));
                loaded.add(new TokenEntry(resolveDigest(rawTok, ""), actor.isEmpty() ? "token-user" : actor, role));
            }
        }
        return new BearerTokenAuthProvider(loaded);
    }

    @Override
    public String mode() {
        return "token";
    }

    @Override
    public AuthResult authenticate(HttpExchange exchange) {
        String header = exchange.getRequestHeaders().getFirst("Authorization");
        if (header == null || header.isBlank()) {
            return AuthResult.denied("Missing Authorization Bearer token");
        }
        if (!header.regionMatches(true, 0, "Bearer ", 0, 7)) {
            return AuthResult.denied("Authorization header must use Bearer scheme");
        }
        String token = header.substring(7).trim();
        if (token.isEmpty()) {
            return AuthResult.denied("Empty Bearer token");
        }
        byte[] presentedDigest = sha256(token);
        TokenEntry matched = null;
        for (TokenEntry candidate : entries) {
            if (MessageDigest.isEqual(candidate.sha256Digest, presentedDigest)) {
                matched = candidate;
            }
        }
        if (matched == null) {
            return AuthResult.denied("Invalid Bearer token");
        }
        return AuthResult.ok(new AuthPrincipal(matched.actor, matched.role, mode()));
    }

    static byte[] resolveDigest(@Nullable String plain, @Nullable String prefixedHash) {
        if (prefixedHash != null && !prefixedHash.isBlank()) {
            String clean = prefixedHash.trim().toLowerCase(Locale.ROOT);
            if (!clean.startsWith("sha256:") || clean.length() != 71) {
                throw new IllegalArgumentException("tokenHash must be formatted as sha256:<64-hex>");
            }
            return HexFormat.of().parseHex(clean.substring("sha256:".length()));
        }
        if (plain == null || plain.isBlank()) {
            throw new IllegalArgumentException("Each token entry requires 'token' or 'tokenHash'");
        }
        return sha256(plain);
    }

    static byte[] sha256(String value) {
        try {
            return MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException("SHA-256 unavailable", e);
        }
    }

    static boolean constantTimeDigestEquals(byte[] expected, byte[] actual) {
        return Arrays.equals(expected, actual) && MessageDigest.isEqual(expected, actual);
    }
}
