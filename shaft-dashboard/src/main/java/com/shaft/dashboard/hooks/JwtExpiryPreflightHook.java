package com.shaft.dashboard.hooks;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.secrets.SecretsStore;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Checks discovered session JWT tokens via {@link SecretsStore} and warns when expired or expiring soon.
 */
final class JwtExpiryPreflightHook implements PreflightHook {

    private final SecretsStore secretsStore;

    JwtExpiryPreflightHook(SecretsStore secretsStore) {
        this.secretsStore = secretsStore;
    }

    @Override
    public String id() {
        return "jwt-expiry-check";
    }

    @Override
    public HookResult check(Path repoRoot, Map<String, Object> context) {
        List<Map<String, Object>> tokens = secretsStore.discoverSessionTokens();
        if (tokens.isEmpty()) {
            return new HookResult(id(), true, "info", "No session JWT tokens detected");
        }
        for (Map<String, Object> tok : tokens) {
            boolean expired = Boolean.TRUE.equals(tok.get("expired"));
            long rem = DashboardJson.longVal(tok.get("remainingMinutes"), 0L);
            String file = DashboardJson.str(tok, "file", "session.json");
            if (expired) {
                return new HookResult(id(), false, "warn",
                        "Session JWT expired in " + file + " — refresh before running authenticated suites.");
            }
            if (rem < 5L) {
                return new HookResult(id(), false, "warn",
                        "Session JWT in " + file + " expires in " + rem + " minute(s).");
            }
        }
        return new HookResult(id(), true, "info", "Session JWT token(s) valid");
    }
}
