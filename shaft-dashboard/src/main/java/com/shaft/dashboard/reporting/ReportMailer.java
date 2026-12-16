package com.shaft.dashboard.reporting;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.config.YamlConfigLoader;
import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.secrets.SecretsStore;
import org.jspecify.annotations.Nullable;

import javax.net.ssl.SSLSocket;
import javax.net.ssl.SSLSocketFactory;
import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.Socket;
import java.net.URLEncoder;
import java.nio.channels.SocketChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.time.ZoneOffset;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.UUID;

/**
 * Pure-JDK RFC-compliant SMTP/STARTTLS ({@code 587}), SSL ({@code 465}), and plain ({@code 25})
 * email delivery client reading credentials exclusively from {@link SecretsStore} or environment
 * variables. Enforces CRLF header-injection rejection, a {@code 20s} socket timeout, and a
 * {@code 15 MB} Allure HTML zip cap, with {@code dryRun} preview and {@code mailto:} fallback.
 */
public final class ReportMailer {

    /** Socket connect and read timeout (20 seconds). */
    public static final int SOCKET_TIMEOUT_MS = 20_000;

    /** Maximum zipped Allure HTML attachment size (15 MB). */
    public static final long MAX_ATTACHMENT_BYTES = AllureBrander.MAX_ZIP_BYTES;

    private final Path repoRoot;
    private final SecretsStore secretsStore;
    private final ResultInspector resultInspector;
    private final AllureBrander allureBrander;
    private final SSLSocketFactory sslSocketFactory;

    /** SMTP transport mode. */
    public enum TlsMode {
        STARTTLS,
        SSL,
        PLAIN
    }

    /** Resolved SMTP configuration (password is never exposed in maps or logs). */
    record SmtpConfig(
            String host,
            int port,
            TlsMode tlsMode,
            @Nullable String username,
            @Nullable String password,
            String fromAddress) {
        boolean isConfigured() {
            return !host.isBlank() && !fromAddress.isBlank();
        }
    }

    /** Creates a report mailer rooted at {@code repoRoot} using default JDK TLS sockets. */
    public ReportMailer(Path repoRoot, SecretsStore secretsStore) {
        this(repoRoot, secretsStore, (SSLSocketFactory) SSLSocketFactory.getDefault());
    }

    ReportMailer(Path repoRoot, SecretsStore secretsStore, SSLSocketFactory sslSocketFactory) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.secretsStore = secretsStore;
        this.resultInspector = new ResultInspector(this.repoRoot);
        this.allureBrander = new AllureBrander(this.repoRoot);
        this.sslSocketFactory = sslSocketFactory;
    }

    /** Returns masked SMTP configuration readiness without exposing credentials. */
    public Map<String, Object> getSmtpStatus() {
        SmtpConfig cfg = loadSmtpConfig();
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("configured", cfg.isConfigured());
        out.put("host", cfg.host());
        out.put("port", cfg.port());
        out.put("tlsMode", cfg.tlsMode().name().toLowerCase(Locale.ROOT));
        out.put("from", cfg.fromAddress());
        String user = cfg.username();
        String pass = cfg.password();
        out.put("hasAuth", user != null && !user.isBlank() && pass != null && !pass.isBlank());
        return out;
    }

    /**
     * Builds a preview or sends a branded Allure summary email.
     *
     * @param body request map with {@code to}, optional {@code subject}, {@code note},
     *             {@code archive}, {@code attachAllureZip}, and {@code dryRun}
     * @return delivery/preview response map (never includes SMTP password)
     */
    public Map<String, Object> sendOrPreview(Map<String, Object> body) throws IOException {
        String rawTo = DashboardJson.str(body, "to", "").trim();
        List<String> recipients = parseAndValidateRecipients(rawTo);
        SmtpConfig cfg = loadSmtpConfig();

        ShaftDashboardConfig dashCfg = YamlConfigLoader.loadOrDefault(repoRoot);
        String defaultSubject = dashCfg.projectName() + " — SHAFT Test Execution Report";
        String subject = DashboardJson.str(body, "subject", defaultSubject).trim();
        if (subject.isEmpty()) {
            subject = defaultSubject;
        }
        rejectControlChars(subject, "subject");

        String note = DashboardJson.str(body, "note", "").trim();
        String archive = DashboardJson.str(body, "archive", "").trim();
        boolean attachZip = DashboardJson.bool(body, "attachAllureZip", true);
        boolean dryRun = DashboardJson.bool(body, "dryRun", false);

        String archiveArg = archive.isEmpty() ? null : archive;
        Map<String, Object> inspected = resultInspector.inspect(archiveArg, "all", "", 0, 0);
        ResultInspector.ExportPayload mdPayload = resultInspector.exportSummary(archiveArg, "md");
        String emailBody = buildEmailTextBody(dashCfg.projectName(), note, mdPayload.body());
        String htmlSummary = buildHtmlSummary(dashCfg, inspected, archive, note);
        writeHtmlSummaryArtifact(htmlSummary);
        String mailtoUrl = buildMailtoUri(recipients, subject, emailBody);

        ZipPreparation zipPrep = attachZip
                ? prepareAllureZipAttachment(dashCfg, archive)
                : new ZipPreparation(null, "");

        if (dryRun || !cfg.isConfigured()) {
            return buildDryRunOrFallbackResponse(
                    dryRun, cfg, recipients, subject, emailBody, mailtoUrl, zipPrep, inspected);
        }

        rejectControlChars(cfg.fromAddress(), "from");
        String mime = buildMimeMessage(cfg.fromAddress(), recipients, subject, htmlSummary, zipPrep.bundle());
        sendSmtp(cfg, recipients, mime);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("sent", true);
        out.put("dryRun", false);
        out.put("smtpConfigured", true);
        out.put("to", recipients);
        out.put("from", cfg.fromAddress());
        out.put("subject", subject);
        out.put("tlsMode", cfg.tlsMode().name().toLowerCase(Locale.ROOT));
        AttachmentBundle zipBundle = zipPrep.bundle();
        out.put("attachmentIncluded", zipBundle != null);
        out.put("attachmentBytes", zipBundle != null ? zipBundle.rawLength() : 0L);
        if (!zipPrep.note().isEmpty()) {
            out.put("attachNote", zipPrep.note());
        }
        putNumericCounts(out, inspected);
        out.put("mailtoUrl", mailtoUrl);
        return out;
    }

    private record ZipPreparation(@Nullable AttachmentBundle bundle, String note) {}

    private Map<String, Object> buildDryRunOrFallbackResponse(
            boolean dryRun,
            SmtpConfig cfg,
            List<String> recipients,
            String subject,
            String emailBody,
            String mailtoUrl,
            ZipPreparation zipPrep,
            Map<String, Object> inspected) {
        AttachmentBundle attachment = zipPrep.bundle();
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("sent", false);
        out.put("dryRun", dryRun);
        out.put("smtpConfigured", cfg.isConfigured());
        out.put("fallback", cfg.isConfigured() ? "preview" : "mailto");
        out.put("to", recipients);
        out.put("from", cfg.fromAddress());
        out.put("subject", subject);
        out.put("previewBody", emailBody);
        out.put("mailtoUrl", mailtoUrl);
        out.put("attachmentIncluded", attachment != null);
        out.put("attachmentName", attachment != null ? attachment.fileName() : "");
        out.put("attachmentBytes", attachment != null ? attachment.rawLength() : 0L);
        if (!zipPrep.note().isEmpty()) {
            out.put("attachNote", zipPrep.note());
        }
        putNumericCounts(out, inspected);
        out.put("smtpStatus", getSmtpStatus());
        if (!dryRun && !cfg.isConfigured()) {
            out.put("message", "SMTP is not configured in SecretsStore or environment; "
                    + "use the mailto: fallback or configure SHAFT_SMTP_HOST.");
        }
        return out;
    }

    private ZipPreparation prepareAllureZipAttachment(
            ShaftDashboardConfig cfg, String archive) throws IOException {
        Path html = resolveReportHtmlForArchive(archive);
        if (html == null || !Files.isRegularFile(html) || Files.isSymbolicLink(html)) {
            return new ZipPreparation(null, "No Allure report available to attach.");
        }
        Path tempDir = Files.createTempDirectory("shaft-mail-zip-");
        try {
            Path brandedCopy = tempDir.resolve(DashboardJson.fileNameOf(html));
            Files.copy(html, brandedCopy);
            String title = cfg.projectName() + (archive.isEmpty() ? "" : " (" + archive + ")");
            allureBrander.applyBranding(brandedCopy, cfg.brand(), title);
            Path zipFile = tempDir.resolve("allure-report.zip");
            try {
                allureBrander.zipReport(brandedCopy, zipFile, MAX_ATTACHMENT_BYTES);
            } catch (IllegalArgumentException tooLarge) {
                return new ZipPreparation(null, tooLarge.getMessage() != null
                        ? tooLarge.getMessage()
                        : "Allure zip exceeded 15 MB attachment cap; omitted.");
            }
            byte[] zipBytes = Files.readAllBytes(zipFile);
            String base64 = Base64.getMimeEncoder(76, new byte[]{'\r', '\n'}).encodeToString(zipBytes);
            return new ZipPreparation(new AttachmentBundle("allure-report.zip", base64, zipBytes.length), "");
        } finally {
            deleteDirQuietly(tempDir);
        }
    }

    private @Nullable Path resolveReportHtmlForArchive(String archive) {
        if (archive.isEmpty()) {
            return resultInspector.findExistingAllureHtml();
        }
        Path archiveAllureDir = resultInspector.resolveTargetAllureDir(archive);
        Path archiveParent = archiveAllureDir.getParent();
        Path archiveHtml = archiveParent != null
                ? archiveParent.resolve("allure-report/index.html")
                : null;
        if (archiveHtml != null && Files.isRegularFile(archiveHtml) && !Files.isSymbolicLink(archiveHtml)) {
            return archiveHtml;
        }
        if (Files.isDirectory(archiveAllureDir)) {
            Path generated = ResultInspector.generateAllureReport(repoRoot, List.of(archiveAllureDir), null);
            if (generated != null) {
                return generated;
            }
        }
        return resultInspector.findExistingAllureHtml();
    }

    private SmtpConfig loadSmtpConfig() {
        String host = firstSecret("SHAFT_SMTP_HOST", "SMTP_HOST");
        String rawPort = firstSecret("SHAFT_SMTP_PORT", "SMTP_PORT");
        String user = firstSecret("SHAFT_SMTP_USER", "SMTP_USER", "SHAFT_SMTP_USERNAME");
        String pass = firstSecret("SHAFT_SMTP_PASSWORD", "SMTP_PASSWORD", "SHAFT_SMTP_PASS");
        String from = firstSecret("SHAFT_SMTP_FROM", "SMTP_FROM");
        if (from.isBlank() && user.contains("@")) {
            from = user;
        }
        int port = 587;
        if (!rawPort.isBlank()) {
            try {
                port = Integer.parseInt(rawPort.trim());
            } catch (NumberFormatException e) {
                throw new IllegalArgumentException("Invalid SMTP port: " + rawPort);
            }
        }
        String rawTls = firstSecret("SHAFT_SMTP_TLS", "SMTP_TLS").toLowerCase(Locale.ROOT);
        TlsMode mode = switch (rawTls) {
            case "ssl", "smtps" -> TlsMode.SSL;
            case "starttls", "tls" -> TlsMode.STARTTLS;
            case "plain", "none" -> TlsMode.PLAIN;
            default -> port == 465 ? TlsMode.SSL : (port == 25 ? TlsMode.PLAIN : TlsMode.STARTTLS);
        };
        return new SmtpConfig(host.trim(), port, mode, user.trim(), pass, from.trim());
    }

    private String firstSecret(String... keys) {
        for (String key : keys) {
            String val = secretsStore.resolveSecret(key);
            if (val != null && !val.isBlank()) {
                return val;
            }
        }
        return "";
    }

    static List<String> parseAndValidateRecipients(String rawTo) {
        if (rawTo == null || rawTo.isBlank()) {
            throw new IllegalArgumentException("Recipient email address ('to') is required");
        }
        rejectControlChars(rawTo, "to");
        List<String> list = new ArrayList<>();
        for (String part : rawTo.split(",", -1)) {
            String addr = part.trim();
            if (addr.isEmpty()) {
                continue;
            }
            if (!isValidEmailAddress(addr)) {
                throw new IllegalArgumentException("Invalid recipient email address: " + addr);
            }
            list.add(addr);
        }
        if (list.isEmpty()) {
            throw new IllegalArgumentException("Recipient email address ('to') is required");
        }
        return list;
    }

    static void rejectControlChars(String value, String fieldName) {
        if (value.indexOf('\r') >= 0 || value.indexOf('\n') >= 0 || value.indexOf('\0') >= 0) {
            throw new IllegalArgumentException(
                    "Disallowed CR/LF control character rejected in SMTP header '" + fieldName + "'");
        }
    }

    private static boolean isValidEmailAddress(String addr) {
        int at = addr.indexOf('@');
        if (at <= 0 || at != addr.lastIndexOf('@') || at >= addr.length() - 1) {
            return false;
        }
        return addr.indexOf('<') < 0 && addr.indexOf('>') < 0 && addr.indexOf(' ') < 0;
    }

    static String buildMailtoUri(List<String> recipients, String subject, String body) {
        String toPart = String.join(",", recipients);
        String cleanSubj = subject.replace("\r", " ").replace("\n", " ");
        String truncatedBody = body.length() > 1400 ? body.substring(0, 1400) + "\n..." : body;
        return "mailto:" + toPart
                + "?subject=" + urlEncode(cleanSubj)
                + "&body=" + urlEncode(truncatedBody);
    }

    private static String urlEncode(String s) {
        return URLEncoder.encode(s, StandardCharsets.UTF_8).replace("+", "%20");
    }

    private static String buildEmailTextBody(String projectName, String note, String markdownSummary) {
        StringBuilder sb = new StringBuilder();
        sb.append("SHAFT Execution Report — ").append(projectName).append('\n');
        sb.append("Generated: ").append(Instant.now()).append("\n\n");
        if (!note.isBlank()) {
            sb.append("Note:\n").append(note).append("\n\n");
        }
        sb.append(markdownSummary);
        return sb.toString();
    }

    static String buildMimeMessage(
            String from,
            List<String> recipients,
            String subject,
            String htmlOrTextBody,
            @Nullable AttachmentBundle attachment) {
        String safeFrom = stripCrlf(from);
        String safeSubject = encodeSubjectHeader(stripCrlf(subject));
        List<String> safeRecipients = recipients.stream().map(ReportMailer::stripCrlf).toList();
        String boundary = "----=_SHAFT_PART_" + UUID.randomUUID().toString().replace("-", "");
        String trimmedBody = htmlOrTextBody.stripLeading();
        boolean isHtml = trimmedBody.startsWith("<!DOCTYPE") || trimmedBody.startsWith("<html");

        StringBuilder msg = new StringBuilder();
        msg.append("From: ").append(safeFrom).append("\r\n");
        msg.append("To: ").append(String.join(", ", safeRecipients)).append("\r\n");
        msg.append("Subject: ").append(safeSubject).append("\r\n");
        msg.append("Date: ").append(DateTimeFormatter.RFC_1123_DATE_TIME
                .withZone(ZoneOffset.UTC).format(Instant.now())).append("\r\n");
        msg.append("MIME-Version: 1.0\r\n");

        if (attachment == null) {
            appendBodyPart(msg, htmlOrTextBody, isHtml);
            return msg.toString();
        }

        msg.append("Content-Type: multipart/mixed; boundary=\"").append(boundary).append("\"\r\n\r\n");
        msg.append("--").append(boundary).append("\r\n");
        appendBodyPart(msg, htmlOrTextBody, isHtml);
        msg.append("\r\n");

        msg.append("--").append(boundary).append("\r\n");
        msg.append("Content-Type: application/zip; name=\"").append(attachment.fileName()).append("\"\r\n");
        msg.append("Content-Disposition: attachment; filename=\"").append(attachment.fileName()).append("\"\r\n");
        msg.append("Content-Transfer-Encoding: base64\r\n\r\n");
        msg.append(attachment.base64Content()).append("\r\n");
        msg.append("--").append(boundary).append("--\r\n");
        return msg.toString();
    }

    private static void appendBodyPart(StringBuilder msg, String body, boolean isHtml) {
        if (isHtml) {
            String b64 = Base64.getMimeEncoder(76, new byte[]{'\r', '\n'})
                    .encodeToString(body.getBytes(StandardCharsets.UTF_8));
            msg.append("Content-Type: text/html; charset=UTF-8\r\n");
            msg.append("Content-Transfer-Encoding: base64\r\n\r\n");
            msg.append(b64).append("\r\n");
        } else {
            msg.append("Content-Type: text/plain; charset=UTF-8\r\n");
            msg.append("Content-Transfer-Encoding: 8bit\r\n\r\n");
            msg.append(normalizeCrlf(body)).append("\r\n");
        }
    }

    private static String encodeSubjectHeader(String subject) {
        boolean asciiOnly = subject.chars().allMatch(c -> c >= 32 && c <= 126);
        if (asciiOnly) {
            return subject;
        }
        return "=?UTF-8?B?" + Base64.getEncoder().encodeToString(subject.getBytes(StandardCharsets.UTF_8)) + "?=";
    }

    private static void putNumericCounts(Map<String, Object> out, Map<String, Object> inspected) {
        Map<String, Object> al = DashboardJson.asObjectMap(inspected.get("allure"));
        Map<String, Object> sf = DashboardJson.asObjectMap(inspected.get("surefire"));
        boolean useAllure = Boolean.TRUE.equals(al.get("hasResults")) || !Boolean.TRUE.equals(sf.get("hasResults"));
        Map<String, Object> primary = useAllure ? al : sf;
        int total = DashboardJson.intVal(primary.get("total"), 0);
        int passed = DashboardJson.intVal(primary.get("passed"), 0);
        int failed = useAllure
                ? DashboardJson.intVal(al.get("failed"), 0)
                : DashboardJson.intVal(sf.get("failures"), 0) + DashboardJson.intVal(sf.get("errors"), 0);
        int broken = useAllure ? DashboardJson.intVal(al.get("broken"), 0) : 0;
        int skipped = DashboardJson.intVal(primary.get("skipped"), 0);
        out.put("totalTests", total);
        out.put("passed", passed);
        out.put("failed", failed);
        out.put("broken", broken);
        out.put("skipped", skipped);
    }

    private static String buildHtmlSummary(
            ShaftDashboardConfig cfg, Map<String, Object> inspected, String archive, String note) {
        Map<String, Object> counts = new LinkedHashMap<>();
        putNumericCounts(counts, inspected);
        int total = DashboardJson.intVal(counts.get("totalTests"), 0);
        int passed = DashboardJson.intVal(counts.get("passed"), 0);
        int failed = DashboardJson.intVal(counts.get("failed"), 0) + DashboardJson.intVal(counts.get("broken"), 0);
        int skipped = DashboardJson.intVal(counts.get("skipped"), 0);
        int rate = total > 0 ? (int) Math.round((passed * 100.0) / total) : 0;
        String accent = cfg.brand().accentColor();
        String noteBlock = note.isBlank()
                ? ""
                : String.format(Locale.ROOT,
                        "<p style=\"background:#F8FAFC;border-left:3px solid %s;padding:8px 12px;\">%s</p>",
                        accent, escHtml(note));
        String failedTable = buildFailedCasesHtml(inspected);
        return String.format(Locale.ROOT,
                "<!DOCTYPE html><html><body style=\"font-family:Segoe UI,Arial,sans-serif;color:#12263A;"
                        + "background:#F3F6FA;padding:20px;\"><div style=\"max-width:720px;margin:0 auto;"
                        + "background:#FFFFFF;border-radius:10px;border-top:4px solid %s;padding:20px;\">"
                        + "<h2 style=\"margin:0 0 6px;\">%s — Test Execution Report</h2>"
                        + "<p style=\"color:#55697D;font-size:13px;margin:0 0 14px;\">Source: %s · Generated %s</p>"
                        + "%s<p><strong>Pass Rate: %d%%</strong> · Total: %d · Passed: %d · Failed/Broken: %d"
                        + " · Skipped: %d</p>%s</div></body></html>",
                accent,
                escHtml(cfg.projectName()),
                escHtml(archive.isEmpty() ? "Current Workspace" : archive),
                Instant.now(),
                noteBlock,
                rate,
                total,
                passed,
                failed,
                skipped,
                failedTable);
    }

    private static String buildFailedCasesHtml(Map<String, Object> inspected) {
        Map<String, Object> al = DashboardJson.asObjectMap(inspected.get("allure"));
        Object rawItems = al.get("items");
        if (!(rawItems instanceof List<?> items) || items.isEmpty()) {
            return "";
        }
        List<String> rows = new ArrayList<>();
        for (Object o : items) {
            if (o instanceof Map<?, ?> m) {
                Map<String, Object> row = DashboardJson.asObjectMap(m);
                String st = DashboardJson.str(row, "status", "");
                if ("failed".equals(st) || "broken".equals(st)) {
                    rows.add(String.format(Locale.ROOT,
                            "<tr><td style=\"padding:4px;border-top:1px solid #D7E2EC;\">%s</td>"
                                    + "<td style=\"padding:4px;border-top:1px solid #D7E2EC;\">%s</td>"
                                    + "<td style=\"padding:4px;border-top:1px solid #D7E2EC;\">%s</td></tr>",
                            escHtml(st),
                            escHtml(DashboardJson.str(row, "name", "")),
                            escHtml(DashboardJson.str(row, "message", ""))));
                    if (rows.size() >= 40) {
                        break;
                    }
                }
            }
        }
        if (rows.isEmpty()) {
            return "";
        }
        return "<h3>Failing / Broken Cases</h3><table style=\"width:100%;border-collapse:collapse;font-size:12px;\">"
                + "<tr><th align=\"left\">Status</th><th align=\"left\">Test</th><th align=\"left\">Message</th></tr>"
                + String.join("", rows)
                + "</table>";
    }

    private void writeHtmlSummaryArtifact(String htmlSummary) {
        try {
            Path dir = repoRoot.resolve("target/shaft-dashboard/email-report").normalize();
            if (dir.startsWith(repoRoot)) {
                Files.createDirectories(dir);
                Files.writeString(dir.resolve("summary.html"), htmlSummary, StandardCharsets.UTF_8);
            }
        } catch (IOException ignored) {
            // Non-fatal preview artifact write.
        }
    }

    private static String escHtml(String s) {
        return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;");
    }

    private void sendSmtp(SmtpConfig cfg, List<String> recipients, String mimeMessage) throws IOException {
        try (Socket socket = openSmtpSocket(cfg)) {
            SmtpSession session = new SmtpSession(socket);
            session.expectCode(220, "SMTP greeting");
            List<String> capabilities = session.ehlo("localhost");
            if (cfg.tlsMode() == TlsMode.STARTTLS) {
                session.sendCommand("STARTTLS");
                session.expectCode(220, "STARTTLS");
                SSLSocket tls = upgradeToTls(socket, cfg.host(), cfg.port());
                session = new SmtpSession(tls);
                capabilities = session.ehlo("localhost");
            }
            authenticateIfConfigured(session, cfg, capabilities);
            session.sendCommand("MAIL FROM:<" + cfg.fromAddress() + ">");
            session.expectCode(250, "MAIL FROM");
            for (String rcpt : recipients) {
                session.sendCommand("RCPT TO:<" + rcpt + ">");
                session.expectAnyCode(List.of(250, 251), "RCPT TO");
            }
            session.sendCommand("DATA");
            session.expectCode(354, "DATA");
            session.sendDataPayload(mimeMessage);
            session.expectCode(250, "DATA termination");
            session.sendCommand("QUIT");
        }
    }

    private Socket openSmtpSocket(SmtpConfig cfg) throws IOException {
        SocketChannel channel = SocketChannel.open();
        Socket plain = channel.socket();
        plain.connect(new InetSocketAddress(cfg.host(), cfg.port()), SOCKET_TIMEOUT_MS);
        plain.setSoTimeout(SOCKET_TIMEOUT_MS);
        if (cfg.tlsMode() == TlsMode.SSL) {
            return upgradeToTls(plain, cfg.host(), cfg.port());
        }
        return plain;
    }

    private SSLSocket upgradeToTls(Socket base, String host, int port) throws IOException {
        SSLSocket ssl = (SSLSocket) sslSocketFactory.createSocket(base, host, port, true);
        ssl.setSoTimeout(SOCKET_TIMEOUT_MS);
        ssl.startHandshake();
        return ssl;
    }

    private static void authenticateIfConfigured(
            SmtpSession session, SmtpConfig cfg, List<String> capabilities) throws IOException {
        String user = cfg.username();
        String pass = cfg.password();
        if (user == null || user.isBlank() || pass == null || pass.isBlank()) {
            return;
        }
        boolean supportsLogin = capabilities.stream()
                .anyMatch(c -> c.toUpperCase(Locale.ROOT).contains("AUTH")
                        && c.toUpperCase(Locale.ROOT).contains("LOGIN")
                        && !c.toUpperCase(Locale.ROOT).contains("PLAIN"));
        if (supportsLogin) {
            session.sendCommand("AUTH LOGIN");
            session.expectCode(334, "AUTH LOGIN username prompt");
            session.sendCommand(Base64.getEncoder().encodeToString(user.getBytes(StandardCharsets.UTF_8)));
            session.expectCode(334, "AUTH LOGIN password prompt");
            session.sendCommand(Base64.getEncoder().encodeToString(pass.getBytes(StandardCharsets.UTF_8)));
            session.expectCode(235, "AUTH LOGIN verification");
            return;
        }
        byte[] plainBytes = ("\0" + user + "\0" + pass).getBytes(StandardCharsets.UTF_8);
        session.sendCommand("AUTH PLAIN " + Base64.getEncoder().encodeToString(plainBytes));
        session.expectCode(235, "AUTH PLAIN verification");
    }

    private static String stripCrlf(String s) {
        return s.replace("\r", "").replace("\n", "").replace("\0", "");
    }

    private static String normalizeCrlf(String s) {
        return s.replace("\r\n", "\n").replace("\r", "\n").replace("\n", "\r\n");
    }

    private static void deleteDirQuietly(Path dir) {
        try (var walk = Files.walk(dir)) {
            for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
                Files.deleteIfExists(p);
            }
        } catch (IOException ignored) {
            // Best-effort cleanup of temp mail zip directory.
        }
    }

    record AttachmentBundle(String fileName, String base64Content, long rawLength) {}

    private static final class SmtpSession {
        private final InputStream in;
        private final OutputStream out;

        SmtpSession(Socket socket) throws IOException {
            this.in = new BufferedInputStream(socket.getInputStream());
            this.out = new BufferedOutputStream(socket.getOutputStream());
        }

        List<String> ehlo(String domain) throws IOException {
            sendCommand("EHLO " + domain);
            return expectAnyCode(List.of(250), "EHLO");
        }

        void sendCommand(String cmd) throws IOException {
            out.write((cmd + "\r\n").getBytes(StandardCharsets.US_ASCII));
            out.flush();
        }

        void sendDataPayload(String mime) throws IOException {
            String[] lines = mime.split("\r\n", -1);
            for (String line : lines) {
                String safeLine = line.startsWith(".") ? "." + line : line;
                out.write((safeLine + "\r\n").getBytes(StandardCharsets.UTF_8));
            }
            out.write(".\r\n".getBytes(StandardCharsets.US_ASCII));
            out.flush();
        }

        void expectCode(int expected, String stage) throws IOException {
            expectAnyCode(List.of(expected), stage);
        }

        List<String> expectAnyCode(List<Integer> allowedCodes, String stage) throws IOException {
            List<String> lines = new ArrayList<>();
            int code = -1;
            while (true) {
                String line = readLine();
                if (line == null) {
                    throw new IOException("SMTP connection closed unexpectedly during " + stage);
                }
                lines.add(line);
                if (line.length() >= 3 && Character.isDigit(line.charAt(0))
                        && Character.isDigit(line.charAt(1)) && Character.isDigit(line.charAt(2))) {
                    try {
                        code = Integer.parseInt(line.substring(0, 3));
                    } catch (NumberFormatException nfe) {
                        throw new IOException("Malformed SMTP status code during " + stage + ": " + line, nfe);
                    }
                    if (line.length() == 3 || line.charAt(3) != '-') {
                        break;
                    }
                } else {
                    break;
                }
            }
            if (!allowedCodes.contains(code)) {
                throw new IOException("SMTP error during " + stage + " (code " + code + "): "
                        + (lines.isEmpty() ? "" : lines.getLast()));
            }
            return lines;
        }

        private @Nullable String readLine() throws IOException {
            StringBuilder sb = new StringBuilder();
            int b;
            while ((b = in.read()) != -1) {
                if (b == '\n') {
                    break;
                }
                if (b != '\r') {
                    sb.append((char) b);
                }
            }
            if (b == -1 && sb.isEmpty()) {
                return null;
            }
            return sb.toString();
        }
    }
}
