package com.shaft.dashboard.config;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Validated branding configuration from {@code shaft-dashboard.yaml}.
 */
public record BrandPack(
        String accentColor,
        @Nullable Path logoPath,
        @Nullable String logoMimeType,
        @Nullable Path allureCssPath) {

    /** Default SHAFT Cyan accent color. */
    public static final String DEFAULT_ACCENT_COLOR = "#0891B2";

    /** Strict hex color pattern ({@code #RRGGBB}). */
    public static final Pattern HEX_COLOR = Pattern.compile("^#[0-9A-Fa-f]{6}$");

    private static final Set<String> ALLOWED_LOGO_EXTS = Set.of(".png", ".jpg", ".jpeg", ".webp", ".svg");

    /** Validates {@code accentColor} in the canonical constructor. */
    public BrandPack {
        if (accentColor == null || !HEX_COLOR.matcher(accentColor.trim()).matches()) {
            throw new IllegalArgumentException(
                    "Invalid brand.accentColor (expected #RRGGBB): " + accentColor);
        }
        accentColor = accentColor.trim();
    }

    /** Returns the default zero-config brand pack. */
    public static BrandPack defaults() {
        return new BrandPack(DEFAULT_ACCENT_COLOR, null, null, null);
    }

    /** Validates {@code #RRGGBB} hex color or throws {@link IllegalArgumentException}. */
    public static String validateAccentColor(@Nullable String raw) {
        if (raw == null || raw.isBlank()) {
            return DEFAULT_ACCENT_COLOR;
        }
        String trimmed = raw.trim();
        if (!HEX_COLOR.matcher(trimmed).matches()) {
            throw new IllegalArgumentException("Invalid brand.accentColor (expected #RRGGBB): " + raw);
        }
        return trimmed;
    }

    /** Resolves and validates a relative asset path inside {@code repoRoot} via {@code toRealPath()}. */
    public static @Nullable Path resolveContainedAsset(
            Path repoRoot, @Nullable String rawPath, boolean requireLogoExt) throws IOException {
        String clean = sanitizeRelativeAssetPath(rawPath);
        if (clean == null) {
            return null;
        }
        Path realRoot = repoRoot.toAbsolutePath().normalize().toRealPath();
        Path candidate = realRoot.resolve(clean).normalize();
        if (!candidate.startsWith(realRoot)) {
            throw new SecurityException("Brand asset escapes repository root: " + clean);
        }
        if (!Files.exists(candidate)) {
            return null;
        }
        return verifyRealAssetFile(realRoot, candidate, clean, requireLogoExt);
    }

    private static @Nullable String sanitizeRelativeAssetPath(@Nullable String rawPath) {
        if (rawPath == null || rawPath.isBlank()) {
            return null;
        }
        String clean = rawPath.trim();
        if (clean.indexOf('\0') >= 0 || clean.contains("\\") || Path.of(clean).isAbsolute()) {
            throw new SecurityException("Rejected non-relative brand asset path: " + clean);
        }
        return clean;
    }

    private static Path verifyRealAssetFile(
            Path realRoot, Path candidate, String clean, boolean requireLogoExt) throws IOException {
        Path realFile = candidate.toRealPath();
        if (!realFile.startsWith(realRoot) || !Files.isRegularFile(realFile)) {
            throw new SecurityException("Brand asset escapes repository root via symlink: " + clean);
        }
        if (requireLogoExt) {
            String ext = extensionOf(realFile);
            if (!ALLOWED_LOGO_EXTS.contains(ext)) {
                throw new IllegalArgumentException("Unsupported brand.logo extension: " + ext);
            }
        }
        return realFile;
    }

    /** Determines safe MIME type for a validated logo path. */
    public static @Nullable String detectLogoMimeType(@Nullable Path logo) {
        if (logo == null) {
            return null;
        }
        return switch (extensionOf(logo)) {
            case ".png" -> "image/png";
            case ".jpg", ".jpeg" -> "image/jpeg";
            case ".webp" -> "image/webp";
            case ".svg" -> "image/svg+xml";
            default -> "application/octet-stream";
        };
    }

    /** Serializes non-sensitive brand metadata for {@code /api/config}. */
    public Map<String, Object> toPublicMap() {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("accentColor", accentColor);
        m.put("hasLogo", logoPath != null && Files.isRegularFile(logoPath));
        m.put("logoUrl", logoPath != null ? "/api/brand/logo" : null);
        m.put("hasAllureCss", allureCssPath != null && Files.isRegularFile(allureCssPath));
        return m;
    }

    private static String extensionOf(Path p) {
        Path fn = p.getFileName();
        String name = fn == null ? "" : fn.toString().toLowerCase(Locale.ROOT);
        int dot = name.lastIndexOf('.');
        return dot >= 0 ? name.substring(dot) : "";
    }
}
