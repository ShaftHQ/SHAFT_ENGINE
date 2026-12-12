package com.shaft.doctor.retro;

import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;
import java.util.Locale;
import java.util.regex.Pattern;

/**
 * Redacts secrets and machine-local paths before computing deterministic post-redaction
 * SHA-256 retrospective fingerprints ({@code RETRO-<12hex>}).
 */
public final class RetroRedactor {
    /** Redaction replacement marker. */
    public static final String MASK = "[REDACTED]";

    private static final Pattern AUTHORIZATION_HEADER = Pattern.compile(
            "(?i)((?:proxy-)?authorization\\s*[:=]\\s*(?:bearer\\s+|basic\\s+)?)[^\\s,;\"'\\r\\n]+");
    private static final Pattern COOKIE_HEADER = Pattern.compile(
            "(?i)(\\b(?:set-cookie|cookie)\\s*[:=]\\s*)[^\\r\\n\"']+");
    private static final Pattern URL_CREDENTIALS = Pattern.compile(
            "(?i)(://[^:/\\s\"']+: )?://([^:/@\\s\"']+):[^@/\\s\"']+(@)");
    private static final Pattern SECRET_JSON_FIELD = Pattern.compile(
            "(?i)(\"(?:password|passwd|pwd|secret|token|access[_-]?token|refresh[_-]?token|"
                    + "api[_-]?key|apikey|access[_-]?key|client[_-]?secret|private[_-]?key)\"\\s*:\\s*\")[^\"]*(\")");
    private static final Pattern SECRET_QUERY_PARAM = Pattern.compile(
            "(?i)([?&](?:password|passwd|pwd|secret|token|access[_-]?token|api[_-]?key|apikey|access[_-]?key)=)[^&#\\s\"']+");
    private static final Pattern SECRET_ASSIGNMENT = Pattern.compile(
            "(?i)(\\b(?:password|passwd|pwd|secret|token|access[_-]?token|api[_-]?key|apikey|"
                    + "access[_-]?key|client[_-]?secret)\\s*[:=]\\s*)[^\\s,;&\"'<>()\\[\\]{}]+");
    private static final Pattern KNOWN_TOKEN_PREFIX = Pattern.compile(
            "\\b(?:gh[pousr]_[A-Za-z0-9_]{16,}|github_pat_[A-Za-z0-9_]{20,}|sk-[A-Za-z0-9_-]{16,}|"
                    + "AKIA[0-9A-Z]{16}|eyJ[A-Za-z0-9_-]{10,}\\.[A-Za-z0-9_-]{10,}\\.[A-Za-z0-9_-]{8,})\\b");
    private static final Pattern MACHINE_USER_PATH = Pattern.compile(
            "(?:[A-Za-z]:[\\\\/]Users[\\\\/][^\\\\/\\s\"']+|[\\\\/](?:Users|home)[\\\\/][^\\\\/\\s\"']+)"
                    + "([\\\\/][^\\s\"']*)?");
    private static final Pattern TEMP_RUN_PATH = Pattern.compile(
            "(?:/private)?/(?:tmp|var/folders)/[^\\s\"']+");
    private static final Pattern UUID_PATTERN = Pattern.compile(
            "(?i)\\b[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}\\b");
    private static final Pattern HEX_PATTERN = Pattern.compile("(?i)\\b0x[0-9a-f]+\\b");
    private static final Pattern LONG_NUMBER_PATTERN = Pattern.compile("\\b\\d{4,}\\b");

    private RetroRedactor() {
    }

    /**
     * Redacts credentials, tokens, cookies, and machine-local home/temp paths from free text.
     *
     * @param raw input text (nullable)
     * @return sanitized UTF-8 string safe for git-tracked retrospective artifacts
     */
    public static String redact(String raw) {
        if (raw == null || raw.isEmpty()) {
            return "";
        }
        String sanitized = raw;
        sanitized = AUTHORIZATION_HEADER.matcher(sanitized).replaceAll("$1" + MASK);
        sanitized = COOKIE_HEADER.matcher(sanitized).replaceAll("$1" + MASK);
        sanitized = URL_CREDENTIALS.matcher(sanitized).replaceAll("://$2:" + MASK + "$3");
        sanitized = SECRET_JSON_FIELD.matcher(sanitized).replaceAll("$1" + MASK + "$2");
        sanitized = SECRET_QUERY_PARAM.matcher(sanitized).replaceAll("$1" + MASK);
        sanitized = SECRET_ASSIGNMENT.matcher(sanitized).replaceAll("$1" + MASK);
        sanitized = KNOWN_TOKEN_PREFIX.matcher(sanitized).replaceAll(MASK);
        sanitized = MACHINE_USER_PATH.matcher(sanitized).replaceAll("<user-home>");
        sanitized = TEMP_RUN_PATH.matcher(sanitized).replaceAll("<tmp>");
        return sanitized.trim();
    }

    /**
     * Sanitizes and normalizes a workspace file reference into a portable relative forward-slash path.
     *
     * @param workspaceRoot workspace root (nullable)
     * @param rawPath raw file path
     * @return portable relative path without user-home or secret segments
     */
    public static String sanitizeRelativePath(Path workspaceRoot, String rawPath) {
        if (rawPath == null || rawPath.isBlank()) {
            return "";
        }
        String trimmed = redact(rawPath).replace('\\', '/').trim();
        if (workspaceRoot != null) {
            String rootPrefix = workspaceRoot.toAbsolutePath().normalize().toString().replace('\\', '/');
            if (!rootPrefix.endsWith("/")) {
                rootPrefix = rootPrefix + "/";
            }
            String rawForward = rawPath.replace('\\', '/').trim();
            if (rawForward.startsWith(rootPrefix)) {
                trimmed = redact(rawForward.substring(rootPrefix.length()));
            }
        }
        while (trimmed.startsWith("./")) {
            trimmed = trimmed.substring(2);
        }
        if (trimmed.startsWith("/") || trimmed.matches("^[A-Za-z]:/.*")) {
            int lastSlash = trimmed.lastIndexOf('/');
            return lastSlash >= 0 ? trimmed.substring(lastSlash + 1) : trimmed;
        }
        return trimmed;
    }

    /**
     * Normalizes a failure signature or title AFTER secret redaction so volatile numbers,
     * timestamps, hex addresses, and UUIDs collapse to a deterministic cluster key.
     *
     * @param raw signature or error summary
     * @return normalized lowercase signature shape
     */
    public static String normalizeSignatureShape(String raw) {
        String redacted = redact(raw).toLowerCase(Locale.ROOT);
        redacted = UUID_PATTERN.matcher(redacted).replaceAll("<uuid>");
        redacted = HEX_PATTERN.matcher(redacted).replaceAll("<hex>");
        redacted = LONG_NUMBER_PATTERN.matcher(redacted).replaceAll("<n>");
        return redacted.replaceAll("\\s+", " ").trim();
    }

    /**
     * Computes the full 64-character lowercase SHA-256 hex digest over the post-redaction
     * surface, cause category, and normalized signature shape.
     *
     * @param surface normalized surface token (e.g. {@code web}, {@code mobile}, {@code api})
     * @param causeCategory normalized cause category (e.g. {@code LOCATOR}, {@code TIMING})
     * @param signatureOrTitle failure signature or title
     * @return 64-character lowercase SHA-256 hex string
     */
    public static String fingerprintHex(String surface, String causeCategory, String signatureOrTitle) {
        String safeSurface = normalizeToken(surface, "general");
        String safeCause = normalizeToken(causeCategory, "unknown");
        String shape = normalizeSignatureShape(signatureOrTitle);
        String canonical = safeSurface + "|" + safeCause + "|" + shape;
        return sha256Hex(canonical);
    }

    /**
     * Derives the canonical {@code RETRO-<12hex>} identifier from a 64-character fingerprint.
     *
     * @param fingerprintHex post-redaction SHA-256 hex string
     * @return {@code RETRO-<12hex>} identifier
     */
    public static String retroIdFromFingerprint(String fingerprintHex) {
        String clean = fingerprintHex == null ? "" : fingerprintHex.trim().toLowerCase(Locale.ROOT);
        if (clean.length() < 12 || !clean.substring(0, 12).matches("[0-9a-f]{12}")) {
            clean = sha256Hex(clean);
        }
        return "RETRO-" + clean.substring(0, 12);
    }

    /**
     * Computes {@code RETRO-<12hex>} directly from surface, cause category, and signature/title.
     *
     * @param surface surface token
     * @param causeCategory cause category token
     * @param signatureOrTitle failure signature or title
     * @return {@code RETRO-<12hex>} identifier
     */
    public static String computeRetroId(String surface, String causeCategory, String signatureOrTitle) {
        return retroIdFromFingerprint(fingerprintHex(surface, causeCategory, signatureOrTitle));
    }

    private static String normalizeToken(String raw, String fallback) {
        if (raw == null || raw.isBlank()) {
            return fallback;
        }
        return redact(raw).toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9_-]+", "-");
    }

    private static String sha256Hex(String payload) {
        try {
            byte[] digest = MessageDigest.getInstance("SHA-256")
                    .digest(payload.getBytes(StandardCharsets.UTF_8));
            return HexFormat.of().formatHex(digest);
        } catch (NoSuchAlgorithmException exception) {
            throw new IllegalStateException("SHA-256 is required by the Java platform.", exception);
        }
    }
}
