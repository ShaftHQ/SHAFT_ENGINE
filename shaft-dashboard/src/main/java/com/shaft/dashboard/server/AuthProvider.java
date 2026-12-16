package com.shaft.dashboard.server;

import com.sun.net.httpserver.HttpExchange;
import org.jspecify.annotations.Nullable;

/**
 * Service Provider Interface (SPI) for authenticating incoming dashboard HTTP requests.
 */
public interface AuthProvider {

    /**
     * Authenticated caller identity and assigned RBAC role.
     *
     * @param actor      non-secret caller identifier
     * @param role       assigned RBAC role
     * @param authMethod authentication mode identifier
     */
    record AuthPrincipal(String actor, Role role, String authMethod) {}

    /**
     * Authentication outcome returned by {@link #authenticate(HttpExchange)}.
     *
     * @param authenticated {@code true} when caller credentials succeeded
     * @param principal     authenticated principal when {@code authenticated} is {@code true}
     * @param reason        human-readable denial reason when unauthenticated
     */
    record AuthResult(boolean authenticated, @Nullable AuthPrincipal principal, String reason) {

        /** Creates a successful authentication result. */
        public static AuthResult ok(AuthPrincipal principal) {
            return new AuthResult(true, principal, "");
        }

        /** Creates an unauthenticated result with {@code reason}. */
        public static AuthResult denied(String reason) {
            return new AuthResult(false, null, reason);
        }
    }

    /**
     * Returns the normalized authentication mode identifier
     * ({@code loopback}, {@code token}, {@code basic}, or {@code oidc}).
     */
    String mode();

    /**
     * Authenticates an incoming HTTP exchange without logging or returning raw credentials.
     *
     * @param exchange HTTP request exchange
     * @return authentication result
     */
    AuthResult authenticate(HttpExchange exchange);

    /** Returns {@code true} when operating in team server mode (non-loopback auth). */
    default boolean isTeamMode() {
        return !"loopback".equals(mode());
    }
}
