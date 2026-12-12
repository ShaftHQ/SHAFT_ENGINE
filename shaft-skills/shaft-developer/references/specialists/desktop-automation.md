# Desktop automation

Use when automating or verifying native Windows, macOS, or Linux desktop windows, OS dialogs, WinAppDriver/Mac2/Linux AT-SPI controls, OpenCV image templates, or Tess4J OCR via SHAFT.

Tool index: [tool catalog](../shaft-mcp-tools.md). Command forms: [CLI cache](../cli-cache.md). Mode choice: [execution modes](execution-modes.md).

## Ten practices

1. Keep desktop UI checks narrow and hermetic; push business logic to API or unit layers and reserve native window automation for OS-level flows. [`ISTQB-CTFL`, `GOOGLE-SRE-TESTING`]
2. Prefer accessibility tree locators (accessibility id, name, automation id, window title) from `desktop_inspect_tree` before image template matching or OCR. [`SHAFT-MCP`, `W3C-ACT`]
3. Declare explicit execution mode (`headed` on an active desktop session or `headless` on Linux Xvfb) up front via `executionMode` or `--headed`/`--headless`. [`SHAFT-MCP`]
4. Anchor every desktop launch with explicit executable path or bundle id via `desktop_session_start` and always tear down with `driver_quit` on failure paths. [`SHAFT-GUIDE`, `ISTQB-CTFL`]
5. Wait for window focus and settled UI bounds after launches, modal dialogs, or workspace switches rather than chaining blind keystrokes. [`SELENIUM-PRACTICES`, `GOOGLE-SRE-TESTING`]
6. Use `desktop_visual_click` only for canvas, system tray, or custom-drawn controls lacking accessibility nodes, pairing deterministic DPI/scale baselines with confidence thresholds. [`SHAFT-GUIDE`]
7. Use `desktop_ocr_read` for assertion or state extraction on rendered regions, never as a brittle click substitute when an accessibility handle exists. [`SHAFT-GUIDE`, `W3C-ACT`]
8. Keep `desktop_hotkey` combinations platform-aware (`Command` on macOS vs `Control` on Windows/Linux) inside named helpers rather than inline literals. [`SHAFT-GUIDE`]
9. Redact screen captures, OCR transcripts, and window titles containing user tokens or filesystem paths before attaching Allure or MCP evidence. [`SHAFT-REPORTING`, `OWASP-WSTG`]
10. Gate OS-modifying actions (file saves, installers, global hotkeys, system dialogs) behind explicit test workspace isolation and pre-approved targets. [`SHAFT-MCP`, `ISTQB-TM`]

## Valid examples

- Start a desktop session with `desktop_session_start`, capture its accessibility tree via `desktop_inspect_tree`, click with `desktop_click`, type with `desktop_type`, and tear down with `driver_quit`.
- Use `shaft-cli desktop start`, `shaft-cli desktop inspect --session desk1 --headed --json`, and `shaft-cli desktop match` for stateful multi-step desktop exploration.
- Assert rendered canvas text cleanly with `desktop_ocr_read` or click a template match via `desktop_visual_click` when accessibility nodes are absent.

## Boundary

- Do not load `shaft-web-actions` or browser CSS/XPath locators for native OS desktop controls.
- Route browser-hosted UI (including Electron WebViews once switched to DOM) to [web actions](web-actions.md), and command-line tools under test to [terminal and file testing](terminal-and-file-testing.md).
