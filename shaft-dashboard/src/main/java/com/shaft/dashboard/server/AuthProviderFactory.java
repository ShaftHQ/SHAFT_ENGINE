package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.net.InetAddress;
import java.net.UnknownHostException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * Validates server bind address, authentication mode, and {@code --auth-config}
 * fail-closed BEFORE any HTTP socket is bound.
 */
public final class AuthProviderFactory {

    /** Default loopback bind address. */
    public static final String DEFAULT_BIND_ADDRESS = "127.0.0.1";

    /** Default loopback auth mode. */
    public static final String DEFAULT_AUTH_MODE = "loopback";

    private static final Set<String> VALID_MODES = Set.of("loopback", "token", "basic", "oidc");

    /**
     * Validated server bind and authentication mode configuration.
     *
     * @param bindHost     normalized bind host string
     * @param authMode     normalized auth mode
     * @param loopbackBind whether {@code bindHost} resolves to a loopback address
     */
    public record ValidatedServerConfig(
            String bindHost,
            String authMode,
            boolean loopbackBind) {

        /** Returns {@code true} when running in team authentication mode. */
        public boolean isTeamMode() {
            return !"loopback".equals(authMode);
        }

        /** Resolves the validated {@link InetAddress} for binding. */
        public InetAddress resolveInetAddress() {
            return resolveBindAddress(bindHost);
        }
    }

    private AuthProviderFactory() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Validates bind address + auth mode + auth config fail-closed.
     * Non-loopback binds without explicit {@code token|basic|oidc} auth and valid config throw
     * {@link IllegalArgumentException}.
     */
    public static ValidatedServerConfig validateAndBuild(
            @Nullable String rawBindAddress,
            @Nullable String rawAuthMode,
            @Nullable Path authConfigPath) {
        String bindHost = (rawBindAddress == null || rawBindAddress.isBlank())
                ? DEFAULT_BIND_ADDRESS
                : rawBindAddress.trim();
        String authMode = (rawAuthMode == null || rawAuthMode.isBlank())
                ? DEFAULT_AUTH_MODE
                : rawAuthMode.trim().toLowerCase(Locale.ROOT);
        if (!VALID_MODES.contains(authMode)) {
            throw new IllegalArgumentException(
                    "Invalid --auth-mode '" + authMode + "' (expected loopback, token, basic, or oidc)");
        }
        InetAddress addr = resolveBindAddress(bindHost);
        if (!addr.isLoopbackAddress() && "loopback".equals(authMode)) {
            throw new IllegalArgumentException(
                    "FAIL-CLOSED: Refusing non-loopback --bind '" + bindHost
                            + "' with --auth-mode=loopback. Specify --auth-mode token|basic|oidc and --auth-config <path>.");
        }
        if (!"loopback".equals(authMode)) {
            loadTeamAuthProvider(authMode, authConfigPath);
        }
        return new ValidatedServerConfig(bindHost, authMode, addr.isLoopbackAddress());
    }

    /**
     * Creates the {@link AuthProvider} for {@code authMode} and {@code authConfigPath}.
     */
    public static AuthProvider createAuthProvider(String authMode, @Nullable Path authConfigPath) {
        if ("loopback".equals(authMode)) {
            return new LoopbackAuthProvider();
        }
        return loadTeamAuthProvider(authMode, authConfigPath);
    }

    private static InetAddress resolveBindAddress(String bindHost) {
        try {
            return InetAddress.getByName(bindHost);
        } catch (UnknownHostException e) {
            throw new IllegalArgumentException("Invalid --bind address '" + bindHost + "': " + e.getMessage(), e);
        }
    }

    private static AuthProvider loadTeamAuthProvider(String authMode, @Nullable Path authConfigPath) {
        if (authConfigPath == null) {
            throw new IllegalArgumentException(
                    "FAIL-CLOSED: --auth-config <path> is required when --auth-mode=" + authMode);
        }
        Path normalized = authConfigPath.toAbsolutePath().normalize();
        if (!Files.isRegularFile(normalized) || Files.isSymbolicLink(normalized)) {
            throw new IllegalArgumentException(
                    "FAIL-CLOSED: --auth-config file does not exist or is not a regular file: " + normalized);
        }
        Map<String, Object> config;
        try {
            config = DashboardJson.parseObject(Files.readString(normalized, StandardCharsets.UTF_8));
        } catch (IOException e) {
            throw new IllegalArgumentException(
                    "FAIL-CLOSED: Cannot read --auth-config file " + normalized + ": " + e.getMessage(), e);
        }
        return switch (authMode) {
            case "token" -> BearerTokenAuthProvider.fromConfig(config);
            case "basic" -> BasicAuthProvider.fromConfig(config);
            case "oidc" -> OidcJwtAuthProvider.fromConfig(config);
            default -> throw new IllegalArgumentException("Unsupported --auth-mode: " + authMode);
        };
    }
}
