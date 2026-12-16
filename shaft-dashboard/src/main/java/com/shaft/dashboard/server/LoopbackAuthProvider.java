package com.shaft.dashboard.server;

import com.sun.net.httpserver.HttpExchange;

/**
 * Default local-only loopback authentication provider granting {@link Role#ADMIN}
 * to requests validated by {@link SecurityGuard} on {@code 127.0.0.1}.
 */
public final class LoopbackAuthProvider implements AuthProvider {

    private static final AuthPrincipal LOCAL_ADMIN =
            new AuthPrincipal("local-operator", Role.ADMIN, "loopback");

    /** Creates the default loopback auth provider. */
    public LoopbackAuthProvider() {
    }

    @Override
    public String mode() {
        return "loopback";
    }

    @Override
    public AuthResult authenticate(HttpExchange exchange) {
        return AuthResult.ok(LOCAL_ADMIN);
    }
}
