package com.shaft.tools.io.internal;

import com.shaft.tools.internal.support.ReportHtmlTheme;
import com.shaft.tools.io.ReportManager;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Comparator;
import java.util.List;

/**
 * Package-private helper holding Allure report HTML/CSS/JS theme patches and streaming
 * {@code index.html} marker scanning/rewriting logic.
 */
final class AllureManagerThemePatches {
    static final int INDEX_PATCH_BUFFER_SIZE = 64 * 1024;
    static final String ALLURE_ATTACHMENT_PREVIEW_FIX_ID = "shaft-allure-attachment-preview-fix";
    static final String ALLURE_ATTACHMENT_PREVIEW_SCRIPT_ID = "shaft-allure-attachment-preview-script";
    static final String ALLURE_THEME_COLORS_ID = "shaft-allure-theme-colors";
    static final String ALLURE_OVERVIEW_PANEL_ID = "shaft-overview-panel-style";
    static final String ALLURE_HEADER_BUTTONS_ID = "shaft-header-buttons";
    static final String ALLURE_APP_ROOT_TAG = "<div id=\"app\"";

    private AllureManagerThemePatches() {
    }

    static final String ALLURE_ATTACHMENT_PREVIEW_FIX_STYLE = """
            <style id="shaft-allure-attachment-preview-fix">
            .shaft-allure-image-modal {
              overflow-y: auto !important;
              overflow-x: hidden !important;
            }
            .shaft-allure-image-preview-wrapper {
              display: block !important;
              overflow: visible !important;
              width: 100% !important;
              height: auto !important;
              max-height: none !important;
            }
            .shaft-allure-image-preview {
              display: block !important;
              width: 100% !important;
              max-width: 100% !important;
              height: auto !important;
              max-height: none !important;
              object-fit: contain !important;
            }
            .shaft-allure-html-modal {
              overflow-y: auto !important;
              overflow-x: hidden !important;
            }
            .shaft-allure-html-preview-wrapper {
              display: block !important;
              overflow: hidden !important;
              width: 100% !important;
              height: min(78vh, 1000px) !important;
              max-width: 100% !important;
            }
            .shaft-allure-html-preview {
              display: block !important;
              width: 100% !important;
              min-width: 0 !important;
              height: 100% !important;
              border: 0 !important;
              background: #fff !important;
            }
            /* Allure 2's own inline (non-fullscreen) HTML attachment preview renders a bare
               <iframe class="attachment__iframe"> with only "width:100%" and no height in its
               shipped CSS — it collapses to the browser's ~150px default iframe height, showing as
               a compressed strip with a scrollbar until the user manually opens the "fullscreen"
               view (whose "attachment__iframe_fullscreen" modifier does set height:85vh). Verified
               against a real generated report's decoded CSS bundle (issue reported 2026-07-18).
               ":not()" keeps the existing fullscreen modifier's own sizing untouched. */
            .attachment__iframe:not(.attachment__iframe_fullscreen) {
              width: 100% !important;
              height: min(78vh, 1000px) !important;
              min-height: 400px !important;
            }
            </style>
            """;

    static final String ALLURE_ATTACHMENT_PREVIEW_FIX_SCRIPT = """
            <script id="shaft-allure-attachment-preview-script">
            (() => {
              const imageSelector = 'img[src^="blob:"], img[src^="data:image/"], img[src*="/attachments/"]';
              const htmlSelector = 'iframe[src^="blob:"], iframe[src*="/attachments/"]';
              const isModalRoot = (element) => {
                const style = window.getComputedStyle(element);
                const rect = element.getBoundingClientRect();
                const zIndex = Number.parseInt(style.zIndex, 10);
                return element.matches('[role="dialog"], [aria-modal="true"]')
                  || style.position === 'fixed'
                  || (['absolute', 'fixed'].includes(style.position)
                    && Number.isFinite(zIndex)
                    && zIndex > 10
                    && rect.width > window.innerWidth * 0.5
                    && rect.height > window.innerHeight * 0.5);
              };
              const findModalRoot = (element) => {
                for (let node = element.parentElement, depth = 0; node && depth < 16; node = node.parentElement, depth += 1) {
                  if (isModalRoot(node)) {
                    return node;
                  }
                }
                return null;
              };
              const markAncestors = (element, modalRoot, className) => {
                for (let node = element.parentElement, depth = 0; node && depth < 16; node = node.parentElement, depth += 1) {
                  const style = window.getComputedStyle(node);
                  const scrollableOverflow = ['auto', 'scroll'].includes(style.overflow)
                    || ['auto', 'scroll'].includes(style.overflowY);
                  const clippedOverflow = style.overflow === 'hidden' || style.overflowY === 'hidden';
                  if (node === modalRoot || scrollableOverflow || clippedOverflow) {
                    node.classList.add(className);
                  }
                  if (node === modalRoot) {
                    break;
                  }
                }
              };
              const patch = () => {
                document.querySelectorAll(imageSelector).forEach((img) => {
                  const modalRoot = findModalRoot(img);
                  if (!modalRoot) {
                    return;
                  }
                  img.classList.add('shaft-allure-image-preview');
                  if (img.parentElement) {
                    img.parentElement.classList.add('shaft-allure-image-preview-wrapper');
                  }
                  markAncestors(img, modalRoot, 'shaft-allure-image-modal');
                });
                document.querySelectorAll(htmlSelector).forEach((frame) => {
                  const modalRoot = findModalRoot(frame);
                  if (!modalRoot) {
                    return;
                  }
                  frame.classList.add('shaft-allure-html-preview');
                  if (frame.parentElement) {
                    frame.parentElement.classList.add('shaft-allure-html-preview-wrapper');
                  }
                  markAncestors(frame, modalRoot, 'shaft-allure-html-modal');
                });
              };
              new MutationObserver(patch).observe(document.documentElement, { childList: true, subtree: true });
              document.addEventListener('click', () => window.setTimeout(patch, 0), true);
              patch();
            })();
            </script>
            """;

    static final String ALLURE_THEME_COLORS_STYLE = """
            <style id="shaft-allure-theme-colors">
            :root:not([data-theme="dark"]) {
              --color-text-primary: #102a31;
              --color-text-secondary: #181f2a;
              --color-text-muted: #405765;
              --color-text-inverse: #ffffff;
              --color-text-inverse-secondary: #c8d6e7;
              --color-text-on-accent: #ffffff;
              --color-icon-primary: #102a31;
              --color-icon-secondary: #405765;
              --color-icon-muted: #66788a;
              --color-border-subtle: rgba(16, 42, 49, 0.10);
              --color-border-default: rgba(16, 42, 49, 0.18);
              --color-border-medium: rgba(16, 42, 49, 0.28);
              --color-border-control: rgba(16, 42, 49, 0.28);
              --color-border-strong: #102a31;
              --color-focus-ring: #006ec0;
              --color-control-bg: rgba(200, 214, 231, 0.55);
              --color-control-bg-hover: rgba(200, 214, 231, 0.75);
              --color-control-bg-active: rgba(200, 214, 231, 0.92);
              --color-control-bg-ghost-hover: rgba(0, 110, 192, 0.08);
              --color-control-bg-ghost-active: rgba(0, 110, 192, 0.14);
              --color-nav-item-bg-hover: rgba(0, 110, 192, 0.08);
              --color-nav-item-bg-active: rgba(0, 110, 192, 0.14);
              --color-nav-item-bg-active-hover: rgba(0, 110, 192, 0.20);
              --color-nav-item-text-active: #006ec0;
              --color-nav-item-icon-active: #006ec0;
              --color-row-bg-hover: rgba(0, 110, 192, 0.06);
              --color-row-bg-selected: rgba(0, 110, 192, 0.10);
              --color-row-bg-selected-hover: rgba(0, 110, 192, 0.14);
              --color-sorter-fg-active: #006ec0;
              --color-link-text: #006ec0;
              --color-link-text-hover: #006ec0;
              --color-link-text-active: #004d86;
              --color-intent-primary-bg: #006ec0;
              --color-intent-primary-bg-hover: #005da3;
              --color-intent-primary-bg-active: #004d86;
              --color-intent-primary-text: #006ec0;
              --color-intent-primary-on-bg: #ffffff;
              --color-chart-categorical-1: #006ec0;
              --color-chart-categorical-2: #102a31;
              --color-chart-categorical-3: #4b9bd6;
              --color-chart-categorical-4: #181f2a;
              --color-chart-categorical-5: #c8d6e7;
              --color-tag-default-bg: rgba(200, 214, 231, 0.65);
              --color-tag-default-text: #102a31;
            }
            :root[data-theme="dark"] {
              --color-text-primary: #f5fdff;
              --color-text-secondary: #dff5f4;
              --color-text-muted: #c8d6e7;
              --color-text-inverse: #f5fdff;
              --color-text-inverse-secondary: #dff5f4;
              --color-text-on-accent: #07111f;
              --color-icon-primary: #f5fdff;
              --color-icon-secondary: #dff5f4;
              --color-icon-muted: #c8d6e7;
              --color-border-subtle: rgba(223, 245, 244, 0.10);
              --color-border-default: rgba(223, 245, 244, 0.18);
              --color-border-medium: rgba(223, 245, 244, 0.28);
              --color-border-control: rgba(223, 245, 244, 0.28);
              --color-border-strong: #dff5f4;
              --color-focus-ring: #4cc2ff;
              --color-control-bg: rgba(223, 245, 244, 0.08);
              --color-control-bg-hover: rgba(223, 245, 244, 0.13);
              --color-control-bg-active: rgba(223, 245, 244, 0.18);
              --color-control-bg-ghost-hover: rgba(76, 194, 255, 0.10);
              --color-control-bg-ghost-active: rgba(76, 194, 255, 0.16);
              --color-nav-item-bg-hover: rgba(76, 194, 255, 0.10);
              --color-nav-item-bg-active: rgba(76, 194, 255, 0.16);
              --color-nav-item-bg-active-hover: rgba(76, 194, 255, 0.22);
              --color-nav-item-text-active: #4cc2ff;
              --color-nav-item-icon-active: #4cc2ff;
              --color-row-bg-hover: rgba(76, 194, 255, 0.08);
              --color-row-bg-selected: rgba(76, 194, 255, 0.12);
              --color-row-bg-selected-hover: rgba(76, 194, 255, 0.18);
              --color-sorter-fg-active: #4cc2ff;
              --color-link-text: #4cc2ff;
              --color-link-text-hover: #7bcfff;
              --color-link-text-active: #a9dfff;
              --color-intent-primary-bg: #4cc2ff;
              --color-intent-primary-bg-hover: #7bcfff;
              --color-intent-primary-bg-active: #a9dfff;
              --color-intent-primary-text: #4cc2ff;
              --color-intent-primary-on-bg: #07111f;
              --color-chart-categorical-1: #4cc2ff;
              --color-chart-categorical-2: #dff5f4;
              --color-chart-categorical-3: #102a31;
              --color-chart-categorical-4: #f5fdff;
              --color-chart-categorical-5: #c8d6e7;
              --color-tag-default-bg: rgba(223, 245, 244, 0.10);
              --color-tag-default-text: #f5fdff;
            }
            </style>
            """;

    private static final String ALLURE_OVERVIEW_PANEL_STYLE = """
            <style id="shaft-overview-panel-style">
            #shaft-overview-toggle-wrap {
                position: fixed;
                right: 20px;
                bottom: 20px;
                z-index: 2147483000;
            }

            #shaft-overview-toggle {
                font-family: inherit;
                font-size: 14px;
                font-weight: 600;
                line-height: 1.2;
                padding: 10px 18px;
                border: none;
                border-radius: 999px;
                cursor: pointer;
                background: var(--color-intent-primary-bg);
                color: var(--color-intent-primary-on-bg);
                box-shadow: 0 4px 14px rgba(0, 0, 0, 0.3);
                transition: background-color 0.15s ease;
            }

            #shaft-overview-toggle:hover {
                background: var(--color-intent-primary-bg-hover);
            }

            #shaft-overview-toggle:active {
                background: var(--color-intent-primary-bg-active);
            }

            #shaft-overview-toggle:focus-visible {
                outline: 2px solid var(--color-focus-ring);
                outline-offset: 2px;
            }

            #shaft-overview-backdrop {
                display: none;
                position: fixed;
                inset: 0;
                align-items: center;
                justify-content: center;
                padding: 24px;
                background: rgba(0, 0, 0, 0.5);
                z-index: 2147483001;
            }

            #shaft-overview-panel {
                position: relative;
                display: flex;
                flex-direction: column;
                width: min(1100px, 92vw);
                height: min(88vh, 900px);
                border: 1px solid var(--color-border-default);
                border-radius: 16px;
                background: var(--color-control-bg-active);
                box-shadow: 0 20px 60px rgba(0, 0, 0, 0.4);
                overflow: hidden;
            }

            #shaft-overview-close {
                position: absolute;
                top: 8px;
                right: 8px;
                z-index: 1;
                width: 34px;
                height: 34px;
                display: flex;
                align-items: center;
                justify-content: center;
                border: none;
                border-radius: 50%;
                cursor: pointer;
                font-size: 20px;
                line-height: 1;
                background: var(--color-control-bg);
                color: var(--color-icon-primary);
            }

            #shaft-overview-close:hover {
                background: var(--color-control-bg-hover);
            }

            #shaft-overview-close:focus-visible {
                outline: 2px solid var(--color-focus-ring);
                outline-offset: 2px;
            }

            #shaft-overview-frame {
                flex: 1 1 auto;
                width: 100%;
                height: 100%;
                border: 0;
                border-radius: 15px;
                background: #fff;
            }

            @media (max-width: 640px) {
                #shaft-overview-toggle {
                    padding: 8px 14px;
                    font-size: 13px;
                }

                #shaft-overview-panel {
                    width: 96vw;
                    height: 92vh;
                }
            }
            </style>
            """;

    private static final String ALLURE_OVERVIEW_PANEL_SCRIPT = """
            <script id="shaft-overview-panel-script">
            (function () {
                var toggle = document.getElementById('shaft-overview-toggle');
                var closeBtn = document.getElementById('shaft-overview-close');
                var backdrop = document.getElementById('shaft-overview-backdrop');
                var root = document.documentElement;

                if (!backdrop) return;

                function openPanel() {
                    backdrop.style.display = 'flex';
                    root.classList.add('shaft-overview-open');
                }

                function closePanel() {
                    backdrop.style.display = 'none';
                    root.classList.remove('shaft-overview-open');
                }

                if (toggle) toggle.addEventListener('click', openPanel);
                if (closeBtn) closeBtn.addEventListener('click', closePanel);

                backdrop.addEventListener('click', function (event) {
                    if (event.target === backdrop) closePanel();
                });

                document.addEventListener('keydown', function (event) {
                    if (event.key === 'Escape' && backdrop.style.display === 'flex') closePanel();
                });
            })();
            </script>
            """;

    private static final String ALLURE_HEADER_BUTTONS_STYLE = """
            <style id="shaft-header-buttons-style">
            #shaft-header-buttons {
              display: flex;
              justify-content: flex-end;
              align-items: center;
              flex-wrap: wrap;
              gap: 8px;
              box-sizing: border-box;
              padding: 10px 24px;
              font-family: inherit;
              background: var(--color-bg-canvas, #ffffff);
              border-bottom: 1px solid var(--color-border-subtle, rgba(16, 42, 49, 0.10));
            }

            .shaft-header-brand {
              display: block;
              width: 32px;
              height: 32px;
              margin-right: auto;
              border-radius: 6px;
              object-fit: contain;
            }

            :root[data-theme="dark"] .shaft-header-brand {
              filter: brightness(0) invert(1);
            }

            .shaft-header-btn {
              display: inline-flex;
              align-items: center;
              gap: 6px;
              padding: 6px 14px;
              border-radius: 999px;
              font-family: inherit;
              font-size: 13px;
              font-weight: 600;
              line-height: 1.2;
              white-space: nowrap;
              text-decoration: none;
              cursor: pointer;
              transition: background-color 0.15s ease, border-color 0.15s ease;
            }

            .shaft-header-btn:focus-visible {
              outline: 2px solid var(--color-focus-ring, #006ec0);
              outline-offset: 2px;
            }

            .shaft-header-btn--primary {
              background: var(--color-intent-primary-bg, #006ec0);
              color: var(--color-intent-primary-on-bg, #ffffff);
              border: 1px solid transparent;
            }

            .shaft-header-btn--primary:hover {
              background: var(--color-intent-primary-bg-hover, #005da3);
            }

            .shaft-header-btn--primary:active {
              background: var(--color-intent-primary-bg-active, #004d86);
            }

            .shaft-header-btn--secondary {
              background: var(--color-control-bg, rgba(200, 214, 231, 0.55));
              color: var(--color-text-primary, #102a31);
              border: 1px solid var(--color-border-default, rgba(16, 42, 49, 0.18));
            }

            .shaft-header-btn--secondary:hover {
              background: var(--color-control-bg-hover, rgba(200, 214, 231, 0.75));
            }

            .shaft-header-btn--secondary:active {
              background: var(--color-control-bg-active, rgba(200, 214, 231, 0.92));
            }

            .shaft-header-btn-star {
              font-size: 13px;
              line-height: 1;
            }

            @media (max-width: 480px) {
              #shaft-header-buttons {
                padding: 8px 12px;
                gap: 6px;
              }

              .shaft-header-btn {
                padding: 5px 10px;
                font-size: 12px;
              }
            }
            </style>
            """;

    static String allureOverviewPanelPatch() {
        String overviewHtml = CheckpointCounter.overviewReportHtml();
        if (overviewHtml.isEmpty()) {
            return "";
        }
        String escapedOverviewHtml = ReportHtmlTheme.escapeHtml(overviewHtml);
        return ALLURE_OVERVIEW_PANEL_STYLE
                + "<div id=\"shaft-overview-toggle-wrap\">"
                + "<button type=\"button\" id=\"shaft-overview-toggle\" aria-label=\"Open SHAFT Overview\">SHAFT Overview</button>"
                + "</div>"
                + "<div id=\"shaft-overview-backdrop\">"
                + "<div id=\"shaft-overview-panel\" role=\"dialog\" aria-modal=\"true\" aria-label=\"SHAFT Overview\">"
                + "<button type=\"button\" id=\"shaft-overview-close\" aria-label=\"Close SHAFT Overview\">&times;</button>"
                + "<iframe id=\"shaft-overview-frame\" title=\"SHAFT Overview\" srcdoc=\"" + escapedOverviewHtml + "\"></iframe>"
                + "</div>"
                + "</div>"
                + ALLURE_OVERVIEW_PANEL_SCRIPT;
    }

    static String allureHeaderButtonsPatch() {
        return ALLURE_HEADER_BUTTONS_STYLE
                + "<div id=\"" + ALLURE_HEADER_BUTTONS_ID + "\">"
                + "<img class=\"shaft-header-brand\" src=\"" + shaftHeaderLogoDataUri()
                + "\" width=\"32\" height=\"32\" alt=\"SHAFT logo\">"
                + "<a class=\"shaft-header-btn shaft-header-btn--primary\" href=\"https://shafthq.github.io\""
                + " target=\"_blank\" rel=\"noopener\">User Guide</a>"
                + "<a class=\"shaft-header-btn shaft-header-btn--secondary\" href=\"https://github.com/ShaftHQ/SHAFT_ENGINE\""
                + " target=\"_blank\" rel=\"noopener\" aria-label=\"Star SHAFT on GitHub\">"
                + "<span class=\"shaft-header-btn-star\" aria-hidden=\"true\">&#9733;</span> Star SHAFT</a>"
                + "</div>";
    }

    static String shaftHeaderLogoDataUri() {
        try (InputStream logo = AllureManagerThemePatches.class.getResourceAsStream("/images/shaft_report_logo.png")) {
            if (logo == null) {
                throw new IllegalStateException("Bundled SHAFT report logo is missing.");
            }
            return "data:image/png;base64," + Base64.getEncoder().encodeToString(logo.readAllBytes());
        } catch (IOException exception) {
            throw new IllegalStateException("Failed to embed the SHAFT report logo.", exception);
        }
    }

    record RawScanResult(boolean previewFixPresent, boolean previewScriptPresent, boolean themeColorsPresent,
                         boolean overviewPanelPresent, boolean headerButtonsPresent,
                         long headEndOffset, long bodyEndOffset, long appRootOffset) {
    }

    private record IndexInsertion(long offset, byte[] bytes) {
    }

    private static final class ScanState {
        final byte[] previewFixMarker = markerId(ALLURE_ATTACHMENT_PREVIEW_FIX_ID);
        final byte[] previewScriptMarker = markerId(ALLURE_ATTACHMENT_PREVIEW_SCRIPT_ID);
        final byte[] themeColorsMarker = markerId(ALLURE_THEME_COLORS_ID);
        final byte[] overviewPanelMarker = markerId(ALLURE_OVERVIEW_PANEL_ID);
        final byte[] headerButtonsMarker = markerId(ALLURE_HEADER_BUTTONS_ID);
        final byte[] appRootMarker = ALLURE_APP_ROOT_TAG.getBytes(StandardCharsets.UTF_8);
        final byte[] headEndMarker = "</head>".getBytes(StandardCharsets.UTF_8);
        final byte[] bodyEndMarker = "</body>".getBytes(StandardCharsets.UTF_8);

        boolean previewFixPresent;
        boolean previewScriptPresent;
        boolean themeColorsPresent;
        boolean overviewPanelPresent;
        boolean headerButtonsPresent;
        boolean headFound;
        boolean appRootFound;
        long headEndOffset = -1;
        long bodyEndOffset = -1;
        long appRootOffset = -1;

        int maxMarkerLength() {
            int max = previewFixMarker.length;
            for (byte[] m : new byte[][]{previewScriptMarker, themeColorsMarker, overviewPanelMarker,
                    headerButtonsMarker, appRootMarker, headEndMarker, bodyEndMarker}) {
                max = Math.max(max, m.length);
            }
            return max;
        }

        private static byte[] markerId(String id) {
            return ("id=\"" + id + "\"").getBytes(StandardCharsets.UTF_8);
        }
    }

    static void patchGeneratedAllureReportIndex(Path reportDirectory) {
        Path indexPath = reportDirectory.resolve("index.html");
        if (!Files.isRegularFile(indexPath)) {
            return;
        }
        applyThemePatches(indexPath);
        guardPublishedReport(indexPath);
    }

    private static void applyThemePatches(Path indexPath) {
        try {
            RawScanResult scan;
            try (InputStream in = new BufferedInputStream(Files.newInputStream(indexPath), INDEX_PATCH_BUFFER_SIZE)) {
                scan = scanIndexMarkers(in);
            }
            String headPatch = missingHeadPatch(scan);
            String bodyPatch = missingBodyPatch(scan);
            String appRootPatch = scan.headerButtonsPresent() ? "" : allureHeaderButtonsPatch();
            if (!headPatch.isEmpty() || !bodyPatch.isEmpty() || !appRootPatch.isEmpty()) {
                writePatchedIndex(indexPath, scan, headPatch, bodyPatch, appRootPatch);
            }
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not patch Allure report styling: " + e.getMessage());
        }
    }

    private static String missingHeadPatch(RawScanResult scan) {
        String fix = scan.previewFixPresent() ? "" : ALLURE_ATTACHMENT_PREVIEW_FIX_STYLE;
        String script = scan.previewScriptPresent() ? "" : ALLURE_ATTACHMENT_PREVIEW_FIX_SCRIPT;
        return fix + script;
    }

    private static String missingBodyPatch(RawScanResult scan) {
        String theme = scan.themeColorsPresent() ? "" : ALLURE_THEME_COLORS_STYLE;
        String panel = scan.overviewPanelPresent() ? "" : allureOverviewPanelPatch();
        return theme + panel;
    }

    private static void guardPublishedReport(Path indexPath) {
        try {
            ReportPublishGuard.prepare(indexPath);
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not scan the Allure report before publish: " + e.getMessage());
        }
    }

    static RawScanResult scanIndexMarkers(InputStream in) throws IOException {
        ScanState state = new ScanState();
        int carryLength = state.maxMarkerLength() - 1;
        byte[] window = new byte[carryLength + INDEX_PATCH_BUFFER_SIZE];
        int carried = 0;
        long windowStartOffset = 0;

        while (true) {
            int read = in.read(window, carried, window.length - carried);
            if (read < 0) {
                break;
            }
            if (read == 0) {
                continue;
            }
            int windowLength = carried + read;
            scanChunkMarkers(state, window, windowLength, carried, windowStartOffset);
            int newCarry = Math.min(carryLength, windowLength);
            System.arraycopy(window, windowLength - newCarry, window, 0, newCarry);
            windowStartOffset += windowLength - newCarry;
            carried = newCarry;
        }
        return new RawScanResult(state.previewFixPresent, state.previewScriptPresent, state.themeColorsPresent,
                state.overviewPanelPresent, state.headerButtonsPresent,
                state.headEndOffset, state.bodyEndOffset, state.appRootOffset);
    }

    private static void scanChunkMarkers(ScanState s, byte[] window, int len, int carried, long startOffset) {
        s.previewFixPresent = s.previewFixPresent || hasMarker(window, len, carried, s.previewFixMarker);
        s.previewScriptPresent = s.previewScriptPresent || hasMarker(window, len, carried, s.previewScriptMarker);
        s.themeColorsPresent = s.themeColorsPresent || hasMarker(window, len, carried, s.themeColorsMarker);
        s.overviewPanelPresent = s.overviewPanelPresent || hasMarker(window, len, carried, s.overviewPanelMarker);
        s.headerButtonsPresent = s.headerButtonsPresent || hasMarker(window, len, carried, s.headerButtonsMarker);
        if (!s.headFound) {
            int idx = indexOfMarker(window, len, Math.max(0, carried - s.headEndMarker.length + 1), s.headEndMarker, false);
            if (idx >= 0) {
                s.headEndOffset = startOffset + idx;
                s.headFound = true;
            }
        }
        if (!s.appRootFound) {
            int idx = indexOfMarker(window, len, Math.max(0, carried - s.appRootMarker.length + 1), s.appRootMarker, false);
            if (idx >= 0) {
                s.appRootOffset = startOffset + idx;
                s.appRootFound = true;
            }
        }
        int bodyIdx = indexOfMarker(window, len, Math.max(0, carried - s.bodyEndMarker.length + 1), s.bodyEndMarker, true);
        if (bodyIdx >= 0) {
            s.bodyEndOffset = startOffset + bodyIdx;
        }
    }

    private static boolean hasMarker(byte[] window, int len, int carried, byte[] marker) {
        return indexOfMarker(window, len, Math.max(0, carried - marker.length + 1), marker, false) >= 0;
    }

    static int indexOfMarker(byte[] window, int windowLength, int minStart, byte[] marker, boolean findLast) {
        int maxStart = windowLength - marker.length;
        int result = -1;
        for (int i = minStart; i <= maxStart; i++) {
            if (!matchesAt(window, i, marker)) {
                continue;
            }
            result = i;
            if (!findLast) {
                return result;
            }
        }
        return result;
    }

    private static boolean matchesAt(byte[] window, int offset, byte[] marker) {
        for (int j = 0; j < marker.length; j++) {
            if (window[offset + j] != marker[j]) {
                return false;
            }
        }
        return true;
    }

    private static void writePatchedIndex(Path indexPath, RawScanResult scan, String headPatch, String bodyPatch,
                                          String appRootPatch) throws IOException {
        List<IndexInsertion> insertions = buildIndexInsertions(scan, headPatch, bodyPatch, appRootPatch);
        Path tempPath = indexPath.resolveSibling(indexPath.getFileName() + ".shaft-patch.tmp");
        try {
            try (InputStream in = new BufferedInputStream(Files.newInputStream(indexPath), INDEX_PATCH_BUFFER_SIZE);
                 OutputStream out = new BufferedOutputStream(Files.newOutputStream(tempPath), INDEX_PATCH_BUFFER_SIZE)) {
                long position = 0;
                for (IndexInsertion insertion : insertions) {
                    position = copyIndexBytes(in, out, position, insertion.offset());
                    out.write(insertion.bytes());
                }
                copyIndexBytes(in, out, position, Long.MAX_VALUE);
            }
        } catch (IOException e) {
            Files.deleteIfExists(tempPath);
            throw e;
        }
        replaceIndexAtomically(tempPath, indexPath);
    }

    private static void replaceIndexAtomically(Path tempPath, Path indexPath) throws IOException {
        try {
            Files.move(tempPath, indexPath, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        } catch (AtomicMoveNotSupportedException e) {
            Files.move(tempPath, indexPath, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private static List<IndexInsertion> buildIndexInsertions(RawScanResult scan, String headPatch, String bodyPatch,
                                                             String appRootPatch) {
        long bodyInsertionOffset = scan.bodyEndOffset() >= 0 ? scan.bodyEndOffset() : Long.MAX_VALUE;
        List<IndexInsertion> insertions = new ArrayList<>(3);
        if (!headPatch.isEmpty()) {
            long offset = scan.headEndOffset() >= 0 ? scan.headEndOffset() : 0L;
            insertions.add(new IndexInsertion(offset, headPatch.getBytes(StandardCharsets.UTF_8)));
        }
        if (!appRootPatch.isEmpty()) {
            long offset = scan.appRootOffset() >= 0 ? scan.appRootOffset() : bodyInsertionOffset;
            insertions.add(new IndexInsertion(offset, appRootPatch.getBytes(StandardCharsets.UTF_8)));
        }
        if (!bodyPatch.isEmpty()) {
            insertions.add(new IndexInsertion(bodyInsertionOffset, bodyPatch.getBytes(StandardCharsets.UTF_8)));
        }
        insertions.sort(Comparator.comparingLong(IndexInsertion::offset));
        return insertions;
    }

    private static long copyIndexBytes(InputStream in, OutputStream out, long position, long targetOffset) throws IOException {
        byte[] buffer = new byte[INDEX_PATCH_BUFFER_SIZE];
        long currentPosition = position;
        while (targetOffset == Long.MAX_VALUE || currentPosition < targetOffset) {
            long remaining = targetOffset == Long.MAX_VALUE ? buffer.length : targetOffset - currentPosition;
            int toRead = (int) Math.min(buffer.length, remaining);
            int read = in.read(buffer, 0, toRead);
            if (read < 0) {
                break;
            }
            out.write(buffer, 0, read);
            currentPosition += read;
        }
        return currentPosition;
    }

    static String defaultAllureCategoriesJson() {
        return """
                [
                  {
                    "name": "Assertion / validation failure",
                    "matchedStatuses": ["failed"],
                    "messageRegex": ".*(Assertion|Assert|Verification|expected .* actual|expected .* but found).*"
                  },
                  {
                    "name": "Locator / element interaction",
                    "matchedStatuses": ["failed", "broken"],
                    "traceRegex": ".*(NoSuchElementException|StaleElementReferenceException|TimeoutException|ElementClickInterceptedException|ElementNotInteractableException|locator|element).*"
                  },
                  {
                    "name": "API contract or response mismatch",
                    "matchedStatuses": ["failed", "broken"],
                    "messageRegex": ".*(OpenAPI|Swagger|JSON|XML|schema|status code|response).*"
                  },
                  {
                    "name": "Accessibility violation",
                    "matchedStatuses": ["failed", "broken"],
                    "messageRegex": ".*(Accessibility|axe|WCAG|violation).*"
                  },
                  {
                    "name": "Performance budget violation",
                    "matchedStatuses": ["failed", "broken"],
                    "messageRegex": ".*(performance budget|p95|latency|duration).*"
                  },
                  {
                    "name": "Provider / grid / device issue",
                    "matchedStatuses": ["broken"],
                    "traceRegex": ".*(SessionNotCreatedException|UnreachableBrowserException|WebDriverException|BrowserStack|LambdaTest|Appium|Selenium Grid|connection refused).*"
                  },
                  {
                    "name": "Environment / configuration issue",
                    "matchedStatuses": ["broken"],
                    "messageRegex": ".*(configuration|property|missing|not found|permission denied|invalid).*"
                  },
                  {
                    "name": "SHAFT: flaky (passed on retry)",
                    "matchedStatuses": ["passed"],
                    "messageRegex": ".*(retry|retried|flaky|passed on attempt).*"
                  },
                  {
                    "name": "SHAFT: self-healed locator",
                    "matchedStatuses": ["passed", "failed", "broken"],
                    "messageRegex": ".*(self-healed|self healing|healed locator|locator healing|Healenium).*"
                  },
                  {
                    "name": "SHAFT: soft verification failure",
                    "matchedStatuses": ["failed"],
                    "messageRegex": ".*(Verification failed|verifyThat|soft assert).*"
                  }
                ]
                """;
    }
}
