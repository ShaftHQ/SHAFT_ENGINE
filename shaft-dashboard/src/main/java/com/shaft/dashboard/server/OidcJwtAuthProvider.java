package com.shaft.dashboard.server;

import com.shaft.dashboard.internal.DashboardJson;
import com.sun.net.httpserver.HttpExchange;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.math.BigInteger;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.security.AlgorithmParameters;
import java.security.GeneralSecurityException;
import java.security.KeyFactory;
import java.security.PublicKey;
import java.security.Signature;
import java.security.spec.ECGenParameterSpec;
import java.security.spec.ECParameterSpec;
import java.security.spec.ECPoint;
import java.security.spec.ECPublicKeySpec;
import java.security.spec.RSAPublicKeySpec;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Pure-JDK OIDC / JWT Bearer authentication provider validating RSA ({@code RS256/384/512})
 * and EC ({@code ES256/384/512}) signatures against configured or HTTP-fetched JWKS keys
 * using {@link java.security} and {@link HttpClient}.
 */
public final class OidcJwtAuthProvider implements AuthProvider {

    private record JwkEntry(@Nullable String kid, String kty, PublicKey publicKey) {}

    private final String issuer;
    private final @Nullable String audience;
    private final @Nullable String jwksUri;
    private final String roleClaim;
    private final String actorClaim;
    private final Map<String, Role> roleMapping;
    private final @Nullable Role defaultRole;
    private final long clockSkewSeconds;
    private final HttpClient httpClient;
    private final Object jwksLock = new Object();
    private volatile List<JwkEntry> cachedKeys;
    private volatile long lastFetchedEpochSec;

    private OidcJwtAuthProvider(
            String issuer,
            @Nullable String audience,
            @Nullable String jwksUri,
            List<JwkEntry> initialKeys,
            String roleClaim,
            String actorClaim,
            Map<String, Role> roleMapping,
            @Nullable Role defaultRole,
            long clockSkewSeconds) {
        this.issuer = issuer;
        this.audience = audience;
        this.jwksUri = jwksUri;
        this.cachedKeys = List.copyOf(initialKeys);
        this.roleClaim = roleClaim;
        this.actorClaim = actorClaim;
        this.roleMapping = Map.copyOf(roleMapping);
        this.defaultRole = defaultRole;
        this.clockSkewSeconds = clockSkewSeconds;
        this.httpClient = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(10)).build();
    }

    /** Builds an {@link OidcJwtAuthProvider} from parsed {@code --auth-config} JSON. */
    public static OidcJwtAuthProvider fromConfig(Map<String, Object> config) {
        String issuer = DashboardJson.str(config, "issuer", "").trim();
        if (issuer.isEmpty()) {
            throw new IllegalArgumentException("OIDC auth config requires 'issuer'");
        }
        String rawAud = DashboardJson.str(config, "audience", "").trim();
        String audience = rawAud.isEmpty() ? null : rawAud;
        String rawUri = DashboardJson.str(config, "jwksUri", "").trim();
        String jwksUri = rawUri.isEmpty() ? null : validateJwksUri(rawUri);
        List<JwkEntry> inlineKeys = parseJwksMap(DashboardJson.asObjectMap(config.get("jwks")));
        if (jwksUri == null && inlineKeys.isEmpty()) {
            throw new IllegalArgumentException("OIDC auth config requires 'jwksUri' or non-empty inline 'jwks.keys'");
        }
        String roleClaim = DashboardJson.str(config, "roleClaim", "roles").trim();
        String actorClaim = DashboardJson.str(config, "actorClaim", "sub").trim();
        Map<String, Role> mapping = parseRoleMapping(DashboardJson.asStringMap(config.get("roleMapping")));
        String rawDefaultRole = DashboardJson.str(config, "defaultRole", "").trim();
        Role defaultRole = rawDefaultRole.isEmpty() ? null : Role.parse(rawDefaultRole);
        long skew = Math.max(0L, Math.min(300L, DashboardJson.longVal(config.get("clockSkewSeconds"), 60L)));
        return new OidcJwtAuthProvider(
                issuer, audience, jwksUri, inlineKeys,
                roleClaim.isEmpty() ? "roles" : roleClaim,
                actorClaim.isEmpty() ? "sub" : actorClaim,
                mapping, defaultRole, skew);
    }

    @Override
    public String mode() {
        return "oidc";
    }

    @Override
    public AuthResult authenticate(HttpExchange exchange) {
        String header = exchange.getRequestHeaders().getFirst("Authorization");
        if (header == null || !header.regionMatches(true, 0, "Bearer ", 0, 7)) {
            return AuthResult.denied("Missing OIDC Bearer JWT");
        }
        String token = header.substring(7).trim();
        String[] parts = token.split("\\.", -1);
        if (parts.length != 3 || parts[0].isEmpty() || parts[1].isEmpty() || parts[2].isEmpty()) {
            return AuthResult.denied("Malformed JWT structure");
        }
        return verifyAndAuthorizeJwt(parts);
    }

    private AuthResult verifyAndAuthorizeJwt(String[] parts) {
        try {
            Map<String, Object> jwtHeader = decodeJsonSegment(parts[0]);
            Map<String, Object> claims = decodeJsonSegment(parts[1]);
            String alg = DashboardJson.str(jwtHeader, "alg", "").trim().toUpperCase(Locale.ROOT);
            if (alg.isEmpty() || "NONE".equals(alg)) {
                return AuthResult.denied("Unsupported or unsigned JWT algorithm");
            }
            String kid = DashboardJson.str(jwtHeader, "kid", "").trim();
            byte[] sigBytes = Base64.getUrlDecoder().decode(parts[2]);
            byte[] signingInput = (parts[0] + "." + parts[1]).getBytes(StandardCharsets.US_ASCII);

            if (!verifyWithJwks(alg, kid.isEmpty() ? null : kid, signingInput, sigBytes)) {
                return AuthResult.denied("JWT signature verification failed");
            }
            String claimErr = validateStandardClaims(claims);
            if (claimErr != null) {
                return AuthResult.denied(claimErr);
            }
            Role role = resolveRole(claims);
            if (role == null) {
                return AuthResult.denied("JWT lacks an authorized role claim");
            }
            String actor = resolveActor(claims);
            return AuthResult.ok(new AuthPrincipal(actor, role, mode()));
        } catch (IllegalArgumentException e) {
            return AuthResult.denied("Invalid OIDC JWT: " + e.getMessage());
        }
    }

    private @Nullable String validateStandardClaims(Map<String, Object> claims) {
        String tokenIss = DashboardJson.str(claims, "iss", "").trim();
        if (!issuer.equals(tokenIss)) {
            return "JWT issuer mismatch";
        }
        if (audience != null && !audienceMatches(claims.get("aud"), audience)) {
            return "JWT audience mismatch";
        }
        long now = Instant.now().getEpochSecond();
        long exp = DashboardJson.longVal(claims.get("exp"), -1L);
        if (exp <= 0L || now - clockSkewSeconds >= exp) {
            return "JWT expired or missing exp claim";
        }
        long nbf = DashboardJson.longVal(claims.get("nbf"), -1L);
        if (nbf > 0L && now + clockSkewSeconds < nbf) {
            return "JWT not valid yet";
        }
        return null;
    }

    private static boolean audienceMatches(@Nullable Object rawAud, String expectedAud) {
        if (rawAud instanceof String s) {
            return expectedAud.equals(s.trim());
        }
        if (rawAud instanceof List<?> list) {
            for (Object item : list) {
                if (item != null && expectedAud.equals(String.valueOf(item).trim())) {
                    return true;
                }
            }
        }
        return false;
    }

    private @Nullable Role resolveRole(Map<String, Object> claims) {
        List<String> candidates = new ArrayList<>();
        collectRoleTokens(claims.get(roleClaim), candidates);
        if (!"role".equals(roleClaim)) {
            collectRoleTokens(claims.get("role"), candidates);
        }
        Role best = null;
        for (String token : candidates) {
            Role mapped = mapRoleToken(token);
            if (mapped != null && (best == null || mapped.includes(best))) {
                best = mapped;
            }
        }
        return best != null ? best : defaultRole;
    }

    private static void collectRoleTokens(@Nullable Object raw, List<String> out) {
        if (raw instanceof String s && !s.isBlank()) {
            for (String part : s.split("[,\\s]+", -1)) {
                if (!part.isBlank()) {
                    out.add(part.trim());
                }
            }
        } else if (raw instanceof List<?> list) {
            for (Object item : list) {
                if (item != null && !String.valueOf(item).isBlank()) {
                    out.add(String.valueOf(item).trim());
                }
            }
        }
    }

    private @Nullable Role mapRoleToken(String raw) {
        Role mapped = roleMapping.get(raw);
        if (mapped != null) {
            return mapped;
        }
        String upper = raw.toUpperCase(Locale.ROOT);
        if ("VIEWER".equals(upper) || "RUNNER".equals(upper) || "ADMIN".equals(upper)) {
            return Role.valueOf(upper);
        }
        return null;
    }

    private String resolveActor(Map<String, Object> claims) {
        for (String key : List.of(actorClaim, "preferred_username", "email", "sub")) {
            String val = DashboardJson.str(claims, key, "").trim();
            if (!val.isEmpty()) {
                return val;
            }
        }
        return "oidc-user";
    }

    private boolean verifyWithJwks(String alg, @Nullable String kid, byte[] signingInput, byte[] sigBytes) {
        List<JwkEntry> keys = ensureKeys(kid);
        for (JwkEntry entry : keys) {
            if (kid != null && entry.kid() != null && !kid.equals(entry.kid())) {
                continue;
            }
            if (verifySignature(alg, entry, signingInput, sigBytes)) {
                return true;
            }
        }
        return false;
    }

    private List<JwkEntry> ensureKeys(@Nullable String kid) {
        List<JwkEntry> current = cachedKeys;
        boolean needFetch = jwksUri != null && (current.isEmpty()
                || (kid != null && current.stream().noneMatch(k -> kid.equals(k.kid()))));
        if (!needFetch || jwksUri == null) {
            return current;
        }
        synchronized (jwksLock) {
            long now = Instant.now().getEpochSecond();
            if (!cachedKeys.isEmpty() && now - lastFetchedEpochSec < 30L
                    && (kid == null || cachedKeys.stream().anyMatch(k -> kid.equals(k.kid())))) {
                return cachedKeys;
            }
            try {
                HttpRequest req = HttpRequest.newBuilder(URI.create(jwksUri))
                        .timeout(Duration.ofSeconds(10))
                        .GET()
                        .build();
                HttpResponse<String> res = httpClient.send(req, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
                if (res.statusCode() >= 200 && res.statusCode() < 300) {
                    List<JwkEntry> fetched = parseJwksMap(DashboardJson.parseObject(res.body()));
                    if (!fetched.isEmpty()) {
                        cachedKeys = fetched;
                        lastFetchedEpochSec = now;
                    }
                }
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            } catch (IOException | RuntimeException ignored) {
                // Keep existing keys if JWKS refresh fails.
            }
            return cachedKeys;
        }
    }

    private static boolean verifySignature(String alg, JwkEntry key, byte[] input, byte[] sigBytes) {
        try {
            return switch (alg) {
                case "RS256" -> "RSA".equals(key.kty()) && verifyJdk("SHA256withRSA", key.publicKey(), input, sigBytes);
                case "RS384" -> "RSA".equals(key.kty()) && verifyJdk("SHA384withRSA", key.publicKey(), input, sigBytes);
                case "RS512" -> "RSA".equals(key.kty()) && verifyJdk("SHA512withRSA", key.publicKey(), input, sigBytes);
                case "ES256" -> "EC".equals(key.kty())
                        && verifyJdk("SHA256withECDSA", key.publicKey(), input, jwsConcatToDer(sigBytes, 32));
                case "ES384" -> "EC".equals(key.kty())
                        && verifyJdk("SHA384withECDSA", key.publicKey(), input, jwsConcatToDer(sigBytes, 48));
                case "ES512" -> "EC".equals(key.kty())
                        && verifyJdk("SHA512withECDSA", key.publicKey(), input, jwsConcatToDer(sigBytes, 66));
                default -> false;
            };
        } catch (GeneralSecurityException | IllegalArgumentException e) {
            return false;
        }
    }

    private static boolean verifyJdk(String jcaAlg, PublicKey key, byte[] input, byte[] sigBytes)
            throws GeneralSecurityException {
        Signature sig = Signature.getInstance(jcaAlg);
        sig.initVerify(key);
        sig.update(input);
        return sig.verify(sigBytes);
    }

    /** Converts JWS IEEE P1363 {@code R || S} ECDSA signature into ASN.1 DER sequence expected by JCA. */
    static byte[] jwsConcatToDer(byte[] concat, int coordSize) {
        if (concat.length != coordSize * 2) {
            throw new IllegalArgumentException("Invalid ECDSA signature length");
        }
        byte[] r = unsignedIntToDerBytes(concat, 0, coordSize);
        byte[] s = unsignedIntToDerBytes(concat, coordSize, coordSize);
        int seqLen = 2 + r.length + 2 + s.length;
        byte[] der = new byte[seqLen + (seqLen >= 128 ? 3 : 2)];
        int idx = 0;
        der[idx++] = 0x30;
        if (seqLen >= 128) {
            der[idx++] = (byte) 0x81;
        }
        der[idx++] = (byte) seqLen;
        der[idx++] = 0x02;
        der[idx++] = (byte) r.length;
        System.arraycopy(r, 0, der, idx, r.length);
        idx += r.length;
        der[idx++] = 0x02;
        der[idx++] = (byte) s.length;
        System.arraycopy(s, 0, der, idx, s.length);
        return der;
    }

    private static byte[] unsignedIntToDerBytes(byte[] src, int offset, int len) {
        int firstNonZero = offset;
        int end = offset + len;
        while (firstNonZero < end - 1 && src[firstNonZero] == 0) {
            firstNonZero++;
        }
        int magLen = end - firstNonZero;
        boolean needLeadingZero = (src[firstNonZero] & 0x80) != 0;
        byte[] out = new byte[magLen + (needLeadingZero ? 1 : 0)];
        System.arraycopy(src, firstNonZero, out, needLeadingZero ? 1 : 0, magLen);
        return out;
    }

    private static List<JwkEntry> parseJwksMap(Map<String, Object> jwks) {
        Object rawKeys = jwks.get("keys");
        if (!(rawKeys instanceof List<?> list)) {
            return List.of();
        }
        List<JwkEntry> out = new ArrayList<>();
        for (Object item : list) {
            if (!(item instanceof Map<?, ?> m)) {
                continue;
            }
            Map<String, Object> row = DashboardJson.asObjectMap(m);
            String kty = DashboardJson.str(row, "kty", "").trim().toUpperCase(Locale.ROOT);
            String kid = DashboardJson.str(row, "kid", "").trim();
            PublicKey key = buildPublicKey(kty, row);
            if (key != null) {
                out.add(new JwkEntry(kid.isEmpty() ? null : kid, kty, key));
            }
        }
        return List.copyOf(out);
    }

    private static @Nullable PublicKey buildPublicKey(String kty, Map<String, Object> row) {
        try {
            if ("RSA".equals(kty)) {
                BigInteger n = new BigInteger(1, Base64.getUrlDecoder().decode(DashboardJson.str(row, "n", "")));
                BigInteger e = new BigInteger(1, Base64.getUrlDecoder().decode(DashboardJson.str(row, "e", "")));
                return KeyFactory.getInstance("RSA").generatePublic(new RSAPublicKeySpec(n, e));
            }
            if ("EC".equals(kty)) {
                String crv = DashboardJson.str(row, "crv", "P-256").trim();
                String stdCurve = switch (crv) {
                    case "P-256" -> "secp256r1";
                    case "P-384" -> "secp384r1";
                    case "P-521" -> "secp521r1";
                    default -> throw new IllegalArgumentException("Unsupported EC curve: " + crv);
                };
                BigInteger x = new BigInteger(1, Base64.getUrlDecoder().decode(DashboardJson.str(row, "x", "")));
                BigInteger y = new BigInteger(1, Base64.getUrlDecoder().decode(DashboardJson.str(row, "y", "")));
                AlgorithmParameters params = AlgorithmParameters.getInstance("EC");
                params.init(new ECGenParameterSpec(stdCurve));
                ECParameterSpec spec = params.getParameterSpec(ECParameterSpec.class);
                return KeyFactory.getInstance("EC").generatePublic(new ECPublicKeySpec(new ECPoint(x, y), spec));
            }
            return null;
        } catch (GeneralSecurityException | IllegalArgumentException e) {
            return null;
        }
    }

    private static Map<String, Object> decodeJsonSegment(String base64Url) {
        byte[] bytes = Base64.getUrlDecoder().decode(base64Url);
        return DashboardJson.parseObject(new String(bytes, StandardCharsets.UTF_8));
    }

    private static Map<String, Role> parseRoleMapping(Map<String, String> raw) {
        Map<String, Role> out = new LinkedHashMap<>();
        raw.forEach((k, v) -> out.put(k, Role.parse(v)));
        return out;
    }

    private static String validateJwksUri(String rawUri) {
        URI uri = URI.create(rawUri);
        String scheme = uri.getScheme();
        if (!"https".equalsIgnoreCase(scheme) && !"http".equalsIgnoreCase(scheme)) {
            throw new IllegalArgumentException("OIDC jwksUri must use http or https scheme");
        }
        return rawUri;
    }
}
