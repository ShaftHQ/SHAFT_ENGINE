package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
import com.sun.net.httpserver.HttpExchange;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import java.util.Map;

/**
 * HTTP Basic authentication provider backed by configured user records in {@code --auth-config}.
 * Password comparisons are performed constant-time over SHA-256 digests.
 */
public final class BasicAuthProvider implements AuthProvider {

    private final List<UserEntry> users;

    private static final class UserEntry {
        private final String username;
        private final byte[] passwordSha256;
        private final Role role;

        UserEntry(String username, byte[] passwordSha256, Role role) {
            this.username = username;
            this.passwordSha256 = passwordSha256;
            this.role = role;
        }
    }

    private BasicAuthProvider(List<UserEntry> users) {
        if (users.isEmpty()) {
            throw new IllegalArgumentException("Basic auth config must define at least one user entry");
        }
        this.users = List.copyOf(users);
    }

    /** Builds a {@link BasicAuthProvider} from parsed {@code --auth-config} JSON. */
    public static BasicAuthProvider fromConfig(Map<String, Object> config) {
        List<UserEntry> loaded = new ArrayList<>();
        Object rawUsers = config.get("users");
        if (rawUsers instanceof List<?> list) {
            for (Object item : list) {
                if (item instanceof Map<?, ?> m) {
                    Map<String, Object> row = DashboardJson.asObjectMap(m);
                    String username = DashboardJson.str(row, "username", "").trim();
                    if (username.isEmpty() || username.indexOf(':') >= 0) {
                        throw new IllegalArgumentException("Invalid Basic auth username: " + username);
                    }
                    Role role = Role.parse(DashboardJson.str(row, "role", "VIEWER"));
                    byte[] digest = BearerTokenAuthProvider.resolveDigest(
                            DashboardJson.str(row, "password", ""),
                            DashboardJson.str(row, "passwordHash", ""));
                    loaded.add(new UserEntry(username, digest, role));
                }
            }
        }
        return new BasicAuthProvider(loaded);
    }

    @Override
    public String mode() {
        return "basic";
    }

    @Override
    public AuthResult authenticate(HttpExchange exchange) {
        String header = exchange.getRequestHeaders().getFirst("Authorization");
        if (header == null || header.isBlank()) {
            return AuthResult.denied("Missing Authorization Basic credentials");
        }
        if (!header.regionMatches(true, 0, "Basic ", 0, 6)) {
            return AuthResult.denied("Authorization header must use Basic scheme");
        }
        String encoded = header.substring(6).trim();
        String decoded;
        try {
            decoded = new String(Base64.getDecoder().decode(encoded), StandardCharsets.UTF_8);
        } catch (IllegalArgumentException e) {
            return AuthResult.denied("Malformed Basic credentials");
        }
        int colon = decoded.indexOf(':');
        if (colon <= 0) {
            return AuthResult.denied("Malformed Basic username:password pair");
        }
        String user = decoded.substring(0, colon);
        String pass = decoded.substring(colon + 1);
        byte[] presentedDigest = BearerTokenAuthProvider.sha256(pass);

        UserEntry matched = null;
        for (UserEntry candidate : users) {
            if (MessageDigest.isEqual(
                    candidate.username.getBytes(StandardCharsets.UTF_8),
                    user.getBytes(StandardCharsets.UTF_8))
                    && MessageDigest.isEqual(candidate.passwordSha256, presentedDigest)) {
                matched = candidate;
            }
        }
        if (matched == null) {
            return AuthResult.denied("Invalid Basic username or password");
        }
        return AuthResult.ok(new AuthPrincipal(matched.username, matched.role, mode()));
    }
}
