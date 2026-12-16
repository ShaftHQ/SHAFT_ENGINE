package com.shaft.dashboard.reporting;

import com.shaft.dashboard.config.BrandPack;
import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.tools.io.AllureBatchReportHelper;
import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Base64;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.function.Function;
import java.util.zip.Deflater;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Wraps {@link AllureBatchReportHelper#generateFromDirs(List, Path, boolean)} and applies optional
 * {@link BrandPack} styling ({@code brand.logo}, {@code brand.allureCss}, accent color, and report title)
 * into a self-contained single-file HTML report under {@code target/allure-report/}.
 */
public final class AllureBrander {

    /** Maximum size (15 MB) for zipped single-file Allure email attachments. */
    public static final long MAX_ZIP_BYTES = 15L * 1024L * 1024L;
    private static final long MAX_BRAND_CSS_BYTES = 512L * 1024L;
    private static final long MAX_BRAND_LOGO_BYTES = 2L * 1024L * 1024L;

    /** Result of generating and branding a single-file Allure report. */
    public record BrandedReport(
            Path reportFile,
            int mergedResultFiles,
            boolean branded,
            String title,
            long sizeBytes) {}

    private final Path repoRoot;

    /** Creates an Allure brander rooted at {@code repoRoot}. */
    public AllureBrander(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
    }

    /**
     * Generates a consolidated single-file Allure HTML report under {@code target/allure-report/}
     * and applies branding from {@code shaft-dashboard.yaml}.
     */
    public BrandedReport generateAndBrand(List<Path> resultDirs, @Nullable String reportTitle) throws IOException {
        ShaftDashboardConfig cfg = YamlConfigLoader.loadOrDefault(repoRoot);
        String title = (reportTitle == null || reportTitle.isBlank())
                ? cfg.projectName() + " — Allure Report"
                : reportTitle.trim();
        return generateAndBrand(resultDirs, cfg.brand(), title, null);
    }

    /**
     * Generates a consolidated single-file Allure HTML report and applies the supplied {@link BrandPack}.
     * Optional {@code customGenerator} allows deterministic testing without invoking the external Allure CLI.
     */
    public BrandedReport generateAndBrand(
            List<Path> resultDirs,
            @Nullable BrandPack brand,
            @Nullable String reportTitle,
            @Nullable Function<Path, Path> customGenerator) throws IOException {
        Objects.requireNonNull(resultDirs, "resultDirs");
        Path outputDir = repoRoot.resolve("target/allure-report").normalize();
        Files.createDirectories(outputDir);
        AllureBatchReportHelper.BatchReportResult batch = customGenerator != null
                ? AllureBatchReportHelper.generateFromDirs(resultDirs, outputDir, customGenerator)
                : AllureBatchReportHelper.generateFromDirs(resultDirs, outputDir, true);
        Path reportFile = batch.reportFile();
        if (reportFile == null || !Files.isRegularFile(reportFile)) {
            throw new IllegalStateException("Allure report file was not generated");
        }
        String effectiveTitle = (reportTitle == null || reportTitle.isBlank())
                ? "SHAFT Allure Report"
                : reportTitle.trim();
        boolean branded = applyBranding(reportFile, brand, effectiveTitle);
        return new BrandedReport(
                reportFile,
                batch.mergedResultFiles(),
                branded,
                effectiveTitle,
                Files.size(reportFile));
    }

    /**
     * Applies {@link BrandPack} styling, title, custom CSS, and inline base64 logo directly into
     * a single-file Allure HTML report.
     */
    public boolean applyBranding(
            Path htmlFile, @Nullable BrandPack brand, @Nullable String reportTitle) throws IOException {
        if (!Files.isRegularFile(htmlFile) || Files.isSymbolicLink(htmlFile)) {
            throw new IllegalArgumentException("Invalid Allure HTML report path: " + htmlFile);
        }
        String html = Files.readString(htmlFile, StandardCharsets.UTF_8);
        BrandPack effectiveBrand = brand != null ? brand : BrandPack.defaults();
        String safeTitle = escapeHtml((reportTitle == null || reportTitle.isBlank())
                ? "SHAFT Allure Report"
                : reportTitle.trim());

        String updated = stripExistingBranding(html);
        updated = replaceTitle(updated, safeTitle);
        String styleBlock = buildBrandStyleBlock(effectiveBrand);
        String bannerBlock = buildBrandBanner(effectiveBrand, safeTitle);

        updated = injectBeforeTag(updated, "</head>", styleBlock);
        updated = injectAfterBodyOpen(updated, bannerBlock);

        Files.writeString(htmlFile, updated, StandardCharsets.UTF_8);
        return true;
    }

    private static String stripExistingBranding(String html) {
        String cleaned = html.replaceAll("(?is)\\s*<style id=\"shaft-brand-css\">.*?</style>\\s*", "\n");
        return cleaned.replaceAll("(?is)<div id=\"shaft-brand-banner\">.*?</div>\\s*", "");
    }

    /**
     * Zips a single-file Allure HTML report and enforces {@code maxZipBytes} (default {@link #MAX_ZIP_BYTES}).
     */
    public Path zipReport(Path htmlFile, Path zipOut, long maxZipBytes) throws IOException {
        if (!Files.isRegularFile(htmlFile) || Files.isSymbolicLink(htmlFile)) {
            throw new IllegalArgumentException("Cannot zip missing or symlinked report file: " + htmlFile);
        }
        Path parent = zipOut.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        String entryName = DashboardJson.fileNameOf(htmlFile);
        if (entryName.isBlank()) {
            entryName = "allure-report.html";
        }
        try (OutputStream fos = Files.newOutputStream(zipOut);
                ZipOutputStream zos = new ZipOutputStream(fos, StandardCharsets.UTF_8);
                InputStream in = Files.newInputStream(htmlFile)) {
            zos.setLevel(Deflater.BEST_COMPRESSION);
            zos.putNextEntry(new ZipEntry(entryName));
            in.transferTo(zos);
            zos.closeEntry();
        }
        long zipSize = Files.size(zipOut);
        if (zipSize > maxZipBytes) {
            Files.deleteIfExists(zipOut);
            throw new IllegalArgumentException(
                    "Branded Allure report zip (" + (zipSize / (1024 * 1024))
                            + " MB) exceeds the " + (maxZipBytes / (1024 * 1024)) + " MB attachment limit");
        }
        return zipOut;
    }

    private String buildBrandStyleBlock(BrandPack brand) throws IOException {
        String customCss = "";
        Path cssPath = brand.allureCssPath();
        if (cssPath != null && Files.isRegularFile(cssPath) && !Files.isSymbolicLink(cssPath)
                && Files.size(cssPath) <= MAX_BRAND_CSS_BYTES) {
            customCss = Files.readString(cssPath, StandardCharsets.UTF_8)
                    .replaceAll("(?i)</style", "<\\\\/style") + "\n";
        }
        String accent = brand.accentColor();
        String template = "\n<style id=\"shaft-brand-css\">\n"
                + ":root { --shaft-brand-accent: __ACCENT__; }\n"
                + "#shaft-brand-banner { display:flex; align-items:center; gap:12px; padding:10px 18px; "
                + "background:#0B1B2B; color:#FFFFFF; border-bottom:3px solid __ACCENT__; "
                + "font-family:-apple-system,BlinkMacSystemFont,Segoe UI,Roboto,sans-serif; "
                + "font-size:14px; font-weight:600; }\n"
                + "#shaft-brand-banner img { height:28px; width:auto; border-radius:4px; "
                + "background:#FFFFFF; padding:2px; }\n"
                + "__CUSTOM_CSS__"
                + "</style>\n";
        return template.replace("__ACCENT__", accent).replace("__CUSTOM_CSS__", customCss);
    }

    private String buildBrandBanner(BrandPack brand, String safeTitle) throws IOException {
        String logoTag = "";
        Path logo = brand.logoPath();
        String mime = brand.logoMimeType();
        if (logo != null && mime != null && Files.isRegularFile(logo) && !Files.isSymbolicLink(logo)
                && Files.size(logo) <= MAX_BRAND_LOGO_BYTES) {
            String b64 = Base64.getEncoder().encodeToString(Files.readAllBytes(logo));
            logoTag = "<img src=\"data:" + mime + ";base64," + b64 + "\" alt=\"Brand Logo\">";
        }
        return "<div id=\"shaft-brand-banner\">__LOGO__<span>__TITLE__</span></div>"
                .replace("__LOGO__", logoTag)
                .replace("__TITLE__", safeTitle);
    }

    private static String replaceTitle(String html, String safeTitle) {
        String lower = html.toLowerCase(Locale.ROOT);
        int start = lower.indexOf("<title>");
        int end = lower.indexOf("</title>");
        if (start >= 0 && end > start) {
            return html.substring(0, start + "<title>".length()) + safeTitle + html.substring(end);
        }
        return injectBeforeTag(html, "</head>", "<title>" + safeTitle + "</title>");
    }

    private static String injectBeforeTag(String html, String tag, String snippet) {
        String lower = html.toLowerCase(Locale.ROOT);
        int idx = lower.indexOf(tag.toLowerCase(Locale.ROOT));
        if (idx >= 0) {
            return html.substring(0, idx) + snippet + html.substring(idx);
        }
        return snippet + html;
    }

    private static String injectAfterBodyOpen(String html, String snippet) {
        String lower = html.toLowerCase(Locale.ROOT);
        int bodyIdx = lower.indexOf("<body");
        if (bodyIdx >= 0) {
            int close = html.indexOf('>', bodyIdx);
            if (close >= 0) {
                return html.substring(0, close + 1) + snippet + html.substring(close + 1);
            }
        }
        return html + snippet;
    }

    private static String escapeHtml(String text) {
        return text.replace("&", "&amp;")
                .replace("<", "&lt;")
                .replace(">", "&gt;")
                .replace("\"", "&quot;")
                .replace("'", "&#39;");
    }
}
