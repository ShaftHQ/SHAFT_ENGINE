#!/usr/bin/env python3
"""Standalone SHAFT Agentic Tools installer used by the thin ps1/sh launchers."""

from __future__ import annotations

import argparse
import filecmp
import json
import os
import platform
import queue
import re
import shlex
import shutil
import signal
import ssl
import stat
import subprocess  # nosec B404 - installer runs trusted setup and validation commands.
import sys
import tarfile
import tempfile
import threading
import time
import tomllib
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET  # nosec B314 - Maven metadata from HTTPS URLs this installer builds
import zipfile
from concurrent.futures import ThreadPoolExecutor, as_completed
from hashlib import sha1, sha256
from pathlib import Path
from typing import Any

SERVER_NAME = "shaft-mcp"
ARTIFACT_PATH = "io/github/shafthq/shaft-mcp"
DEFAULT_REPOSITORY = "https://repo.maven.apache.org/maven2"
MAIN_CLASS = "com.shaft.mcp.ShaftMcpApplication"
RUNTIME_DEPENDENCIES_ENTRY = "META-INF/shaft-mcp/runtime-dependencies.txt"
SHAFT_CLI_ARTIFACT_PATH = "io/github/shafthq/shaft-cli"
SHAFT_CLI_MAIN_CLASS = "com.shaft.commandline.ShaftCli"
# Explicit per-project override honored by shaft-mcp; the installer must never pin it
# globally ("shaft.mcp.workspaceRoot") or every non-IntelliJ client would be locked out
# of its own project. Only the fallback below is written to the launcher argfile.
FALLBACK_WORKSPACE_SYSTEM_PROPERTY = "shaft.mcp.fallbackWorkspaceRoot"
USER_GUIDE_URL = "https://docs.automatest.org/shaft/agentic/mcp/"
BOOTSTRAP_BANNER_SHOWN = "SHAFT_MCP_BOOTSTRAP_BANNER_SHOWN"
ADOPTIUM_ASSETS_API = "https://api.adoptium.net/v3/assets/latest/25/hotspot"
GITHUB_LATEST_RELEASE_URL = "https://github.com/AutomatestHQ/shaft/releases/latest"
DEFAULT_INSTALLER_REF = ""
_LATEST_RELEASE_TAG_CACHE: str | None = None
_OVERALL_TTY = [False]
SHAFT_SKILLS_DIRECTORY = "shaft-skills"
SHAFT_SKILLS_ROUTER = "shaft-developer"
CONSUMER_SKILL_PREFIX = "shaft-developer/"
CONSUMER_SKILL_EXCLUDED = frozenset((
    "INVENTORY.md",
    "QUALITY.md",
    "quality-review.json",
    "evaluation-prompts.md",
    "README.md",
))
# Owned-signature cleanup roots. Retired directories are removed here even when the
# current pack does not ship that directory name. Unowned user skills stay.
LEGACY_SKILL_CLEANUP_ROOTS = (
    ".agents/skills",
    ".claude/skills",
    ".grok/skills",
    ".opencode/skills",
    ".github/skills",
    ".github/instructions",
)
# `.github/skills` no longer receives a pack copy. Identical leftovers are pruned.
RETIRED_SHAFT_SKILLS_NATIVE_DIRECTORIES = (".github/skills",)
DEFAULT_KEPT_VERSIONS = 2
# Standalone curl of this file has no sibling registry. The repo copy stays in sync
# with scripts/mcp/agent_hosts.json; validate_installer_contract.py checks that.
EMBEDDED_AGENT_HOSTS_JSON = r"""
{
  "hosts": [
    {
      "id": "codex",
      "displayName": "Codex CLI / IDE",
      "skillRoot": ".agents/skills",
      "instructionFile": "AGENTS.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "CODEX"
    },
    {
      "id": "claude",
      "displayName": "Claude Code",
      "skillRoot": ".claude/skills",
      "instructionFile": "CLAUDE.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "CLAUDE_CODE"
    },
    {
      "id": "claude-desktop",
      "displayName": "Claude Desktop",
      "skillRoot": ".claude/skills",
      "instructionFile": null,
      "initAgentsSupported": false,
      "installerTarget": true,
      "intellijTarget": "CLAUDE_DESKTOP"
    },
    {
      "id": "copilot",
      "displayName": "GitHub Copilot CLI",
      "skillRoot": ".agents/skills",
      "instructionFile": ".github/copilot-instructions.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "COPILOT_CLI"
    },
    {
      "id": "copilot-intellij",
      "displayName": "GitHub Copilot for IntelliJ IDEA",
      "skillRoot": ".agents/skills",
      "instructionFile": null,
      "initAgentsSupported": false,
      "installerTarget": true,
      "intellijTarget": "COPILOT_INTELLIJ"
    },
    {
      "id": "grok",
      "displayName": "Grok CLI",
      "skillRoot": ".grok/skills",
      "instructionFile": "AGENTS.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "GROK"
    },
    {
      "id": "antigravity",
      "displayName": "Antigravity CLI",
      "skillRoot": ".agents/skills",
      "instructionFile": "AGENTS.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "ANTIGRAVITY"
    },
    {
      "id": "vscode",
      "displayName": "VS Code",
      "skillRoot": ".agents/skills",
      "instructionFile": ".github/copilot-instructions.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "VSCODE"
    },
    {
      "id": "opencode",
      "displayName": "OpenCode",
      "skillRoot": ".opencode/skills",
      "instructionFile": "AGENTS.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "OPENCODE"
    },
    {
      "id": "gemini",
      "displayName": "Gemini CLI",
      "skillRoot": ".agents/skills",
      "instructionFile": "GEMINI.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "GEMINI"
    },
    {
      "id": "cursor",
      "displayName": "Cursor",
      "skillRoot": ".agents/skills",
      "instructionFile": "AGENTS.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "CURSOR"
    },
    {
      "id": "windsurf",
      "displayName": "Windsurf",
      "skillRoot": ".agents/skills",
      "instructionFile": ".windsurf/rules/shaft.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "WINDSURF"
    },
    {
      "id": "cline",
      "displayName": "Cline",
      "skillRoot": ".agents/skills",
      "instructionFile": ".clinerules/shaft.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "CLINE"
    },
    {
      "id": "roo",
      "displayName": "Roo Code",
      "skillRoot": ".agents/skills",
      "instructionFile": ".roo/rules/shaft.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "ROO"
    },
    {
      "id": "junie",
      "displayName": "JetBrains Junie",
      "skillRoot": ".agents/skills",
      "instructionFile": ".junie/guidelines.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "JUNIE"
    },
    {
      "id": "kiro",
      "displayName": "Kiro",
      "skillRoot": ".agents/skills",
      "instructionFile": ".kiro/steering/shaft.md",
      "initAgentsSupported": true,
      "installerTarget": true,
      "intellijTarget": "KIRO"
    }
  ],
  "retiredSkillDirectories": [
    "act-as-shaft-dev",
    "analyzing-shaft-failures",
    "choosing-shaft-locators",
    "planning-shaft-tests",
    "recording-shaft-tests-with-mcp",
    "shaft-accessibility-testing",
    "shaft-android-apk-select",
    "shaft-api-testing",
    "shaft-assertions",
    "shaft-automated-test-authoring",
    "shaft-browserstack-native",
    "shaft-change-verification",
    "shaft-cli",
    "shaft-database-testing",
    "shaft-defect-reporting",
    "shaft-docs-hygiene",
    "shaft-execution-reporting",
    "shaft-failure-analysis",
    "shaft-flaky-test-analysis",
    "shaft-fluent-api",
    "shaft-guide-search",
    "shaft-ios-ipa-acceptance",
    "shaft-locator-design",
    "shaft-mcp",
    "shaft-mobile-actions",
    "shaft-mobile-env",
    "shaft-mobile-retest-hygiene",
    "shaft-nonfunctional-test-design",
    "shaft-page-objects",
    "shaft-recording-codegen",
    "shaft-requirements-analysis",
    "shaft-stakeholder-reporting",
    "shaft-test-case-design",
    "shaft-test-completion",
    "shaft-test-data-design",
    "shaft-test-environment",
    "shaft-test-execution",
    "shaft-test-monitoring",
    "shaft-test-planning",
    "shaft-test-recording",
    "shaft-web-actions",
    "verifying-and-applying-shaft-changes",
    "writing-shaft-tests"
  ]
}
"""
# Every module validate_agent_setup.py imports at module scope must be listed
# here, or the installed validator dies on ImportError in the user's project.
# tests/scripts/test_install_shaft_mcp.py reads the real import statements and
# fails when this list falls behind them.
AGENT_VALIDATION_SCRIPT_FILES = (
    "chaos-engine/README.md",
    "scripts/agents/guard.py",
    "scripts/agents/session_worktree.py",
    "scripts/agents/reflection.py",
    "scripts/agents/learning_session.py",
    "scripts/agents/repository_context.py",
    "scripts/ci/validate_agent_setup.py",
    "scripts/ci/validate_agent_ownership.py",
    "scripts/ci/validate_agent_guidance.py",
    "scripts/ci/harness_reachability.py",
    "scripts/ci/validate_documentation_boundaries.py",
    "scripts/ci/readme_contract.py",
    "scripts/ci/overlay_in_temp.py",
    "scripts/ci/overlay_pre_push.py",
    "scripts/ci/skillspector_gate.py",
    "scripts/ci/skillspector/PIN.json",
    "scripts/ci/skillspector/.skillspector-baseline.yaml",
    "scripts/ci/unit_test_discovery.py",
    "scripts/ci/workflow_template_sync.py",
    "scripts/ci/validation_manifest_imports.py",
    "scripts/ci/skill_inventory.py",
    "scripts/ci/validate_skills.py",
    "scripts/ci/worktree_hygiene.py",
    "scripts/ci/agent_guidance_budget.json",
    "scripts/ci/agent_ownership.json",
)
RETIRED_AGENT_VALIDATION_SCRIPT_FILES = (
    "scripts/agents/learning_loop.py",
)
AGENT_GUIDANCE_SCAFFOLD_MARKER = "AGENTS.md"


def load_agent_host_registry() -> dict[str, Any]:
    """Load the canonical host registry, or the embedded copy when this file is alone."""
    path = Path(__file__).with_name("agent_hosts.json")
    if path.is_file():
        loaded = json.loads(path.read_text(encoding="utf-8"))
    else:
        loaded = json.loads(EMBEDDED_AGENT_HOSTS_JSON)
    if not isinstance(loaded, dict) or not isinstance(loaded.get("hosts"), list):
        raise ValueError("agent host registry must contain a hosts array")
    return loaded


AGENT_HOST_REGISTRY = load_agent_host_registry()
AGENT_HOSTS = tuple(AGENT_HOST_REGISTRY["hosts"])
RETIRED_SHAFT_SKILL_DIRECTORIES = frozenset(AGENT_HOST_REGISTRY["retiredSkillDirectories"])
SHAFT_SKILLS_NATIVE_DIRECTORIES = {
    host["id"]: (host["skillRoot"],)
    for host in AGENT_HOSTS
    if host.get("installerTarget") and host.get("skillRoot")
}
SHAFT_SKILLS_ALL_NATIVE_DIRECTORIES = tuple(dict.fromkeys(
    host["skillRoot"] for host in AGENT_HOSTS if host.get("skillRoot")
))
TARGETS = tuple(host["id"] for host in AGENT_HOSTS if host.get("installerTarget"))
TARGET_CHOICES = tuple((host["id"], host["displayName"]) for host in AGENT_HOSTS if host.get("installerTarget"))

# Lifecycle surface (#6644): match ChaosEngine installer commands with SHAFT Engine branding.
LIFECYCLE_COMMANDS = ("install", "status", "doctor", "repair", "rollback", "uninstall")
REPAIRABLE_COMPONENTS = ("java", "shaft-mcp", "shaft-cli", "shaft-skills", "host-config")
RECEIPT_NAME = "install-receipt.json"
HEAL_HANDOFF_NAME = "heal-handoff.md"
RECEIPT_SCHEMA_VERSION = 1
BRAND_NAME = "SHAFT Engine"
GUIDE_URL = USER_GUIDE_URL


class InstallError(RuntimeError):
    def __init__(self, message: str, code: int = 1) -> None:
        super().__init__(message)
        self.code = code


_ACTIVE_PROGRESS_TREE: list[Any] = [None]
_PROGRESS_LINE_DIRTY = [False]
_QUIET_MODE = [False]


def _configure_stdio_utf8() -> None:
    """Reconfigure standard streams to UTF-8 with replacement so CP1252 or LC_ALL=C never fails."""
    for stream in (sys.stdout, sys.stderr):
        reconfigure = getattr(stream, "reconfigure", None)
        if callable(reconfigure):
            try:
                reconfigure(encoding="utf-8", errors="replace")
            except (OSError, ValueError):
                pass  # Stream does not support runtime reconfiguration.


def _is_quiet(args: argparse.Namespace | None = None) -> bool:
    if os.environ.get("SHAFT_MCP_QUIET", "").strip() == "1":
        return True
    if args is not None and bool(getattr(args, "quiet", False)):
        return True
    return bool(_QUIET_MODE[0])


def _shorten_home(value: str | Path) -> str:
    text = str(value)
    try:
        user_home = str(home())
    except Exception:  # noqa: BLE001 - best-effort display helper
        return text
    if user_home and text == user_home:
        return "~"
    for sep in ("/", "\\"):
        prefix = user_home.rstrip("/\\") + sep
        if user_home and text.startswith(prefix):
            return "~" + sep + text[len(prefix):]
    return text


def log(message: str) -> None:
    if _is_quiet() and os.environ.get("SHAFT_MCP_DEBUG") != "1":
        return
    active_tree = _ACTIVE_PROGRESS_TREE[0]
    if active_tree is not None and getattr(active_tree, "interactive", False):
        active_tree.note_activity(message)
        return
    if _PROGRESS_LINE_DIRTY[0] and sys.stderr.isatty():
        print("\r\x1b[2K", end="", file=sys.stderr)
        _PROGRESS_LINE_DIRTY[0] = False
    print(message, file=sys.stderr)


def debug(message: str) -> None:
    if os.environ.get("SHAFT_MCP_DEBUG") == "1":
        log(f"install-shaft-agentic-tools debug: {message}")


def fail(message: str, code: int = 1) -> None:
    raise InstallError(message, code)


def resolve_cached_or_local_version(
    requested_version: str | None = None,
    current_directory: Path | None = None,
) -> str | None:
    """Resolve an exact display version offline without ever returning literal 'LATEST'."""
    requested = (requested_version or "").strip()
    if requested and requested.upper() != "LATEST":
        return requested
    candidates: list[Path] = []
    if current_directory is not None:
        candidates.append(current_directory / "pom.xml")
    candidates.append(Path(__file__).resolve().parents[2] / "pom.xml")
    for pom in candidates:
        if not pom.is_file():
            continue
        try:
            head = pom.read_text(encoding="utf-8", errors="ignore")[:4096]
        except OSError:
            continue
        if "io.github.shafthq" in head:
            match = re.search(r"<version>([^<$]+)</version>", head)
            if match and match.group(1).strip():
                return match.group(1).strip()
    existing = read_receipt() or {}
    receipt_ver = str(existing.get("version") or "").strip()
    if receipt_ver and receipt_ver.upper() != "LATEST":
        return receipt_ver
    versions_dir = application_data_root() / "versions"
    if versions_dir.is_dir():
        found = sorted(
            (p.name for p in versions_dir.iterdir() if p.is_dir() and not is_link_or_junction(p)),
            key=_version_key,
            reverse=True,
        )
        if found:
            return found[0]
    return None


def banner(
    *,
    version: str | None = None,
    workspace: Path | None = None,
    source: str | None = None,
    runtimes: str | None = None,
    hosts: str | None = None,
    stream: Any = None,
) -> None:
    if _is_quiet() or os.environ.get(BOOTSTRAP_BANNER_SHOWN) == "1":
        return
    target_stream = sys.stderr if stream is None else stream
    caps = detect_terminal_capabilities(target_stream)
    resolved_ver = resolve_cached_or_local_version(version, workspace)
    lines = render_brand_lockup(
        version=resolved_ver,
        workspace=workspace,
        source=source,
        runtimes=runtimes,
        hosts=hosts,
        width=caps["width"],
        color=caps["color"],
        color_level=caps["color_level"],
        unicode=caps["unicode"],
        theme=caps["theme"],
    )
    for line in lines:
        print(line, file=target_stream)


# 18x20 square-subpixel matrix traced from official shaft_white.png / shaft_report_logo.png
# ('.' = negative-space moat/exterior, 'v' = counter-rotating vortex fins, 's' = diagonal 'S' core)
SHAFT_SYMBOL_SUBPIXELS: tuple[str, ...] = (
    "......vvvvvvvv......",
    "....vvvvvvvvv.vv....",
    "...vvvvvvv....vvv...",
    "..vvvv.........v.vv.",
    "..vvv..ssssssss..vv.",
    ".vvv..ssssssssss.vv.",
    ".vvv..ss.........vvv",
    ".vvv..sss........vvv",
    ".vvv..sssssss....vvv",
    ".vvv...sssssssss.vvv",
    ".v.vv....sssssss..vv",
    ".v.vv.........sss.vv",
    ".vv.vv.......ssss.vv",
    "..v.vv..ssssssss.vv.",
    "..vv.vvv........vvv.",
    "...vvv..vvv..vvvvv..",
    "....vv.vvvvvvvvv....",
    "......vvvvvvvv......",
)

_SHAFT_PALETTES = {
    "dark": {
        "v_true": "\x1b[38;2;255;255;255m",
        "v_bg_true": "\x1b[48;2;255;255;255m",
        "s_true": "\x1b[38;2;255;255;255m",
        "s_bg_true": "\x1b[48;2;255;255;255m",
        "v_256": "\x1b[38;5;231m",
        "v_bg_256": "\x1b[48;5;231m",
        "s_256": "\x1b[38;5;231m",
        "s_bg_256": "\x1b[48;5;231m",
        "v_16": "\x1b[97m",
        "v_bg_16": "\x1b[107m",
        "s_16": "\x1b[97m",
        "s_bg_16": "\x1b[107m",
    },
    "light": {
        "v_true": "\x1b[38;2;72;72;72m",
        "v_bg_true": "\x1b[48;2;72;72;72m",
        "s_true": "\x1b[38;2;72;72;72m",
        "s_bg_true": "\x1b[48;2;72;72;72m",
        "v_256": "\x1b[38;5;238m",
        "v_bg_256": "\x1b[48;5;238m",
        "s_256": "\x1b[38;5;238m",
        "s_bg_256": "\x1b[48;5;238m",
        "v_16": "\x1b[90m",
        "v_bg_16": "\x1b[100m",
        "s_16": "\x1b[90m",
        "s_bg_16": "\x1b[100m",
    },
}

_ANSI_RESET = "\x1b[0m"
_ANSI_STRIP_RE = re.compile(r"\x1b\[[0-9;?]*[ -/]*[@-~]|\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)")


def detect_terminal_theme(environ: dict[str, str] | None = None) -> str:
    env = os.environ if environ is None else environ
    explicit = (env.get("SHAFT_THEME") or "").strip().lower()
    if explicit in {"dark", "light"}:
        return explicit
    colorfgbg = (env.get("COLORFGBG") or "").strip()
    if ";" in colorfgbg:
        bg_part = colorfgbg.rsplit(";", 1)[-1]
        if bg_part.isdigit() and int(bg_part) in {7, 15}:
            return "light"
    return "dark"


def _resolve_color_level(color: bool, tty: bool, term: str, env: dict[str, str]) -> str:
    if not color:
        return "none"
    if (env.get("COLORTERM") or "").lower() in {"truecolor", "24bit"}:
        return "truecolor"
    if "256color" in term:
        return "256"
    return "truecolor" if tty else "256"


def _stream_supports_unicode(target: Any, env: dict[str, str]) -> bool:
    encoding = getattr(target, "encoding", None) or "utf-8"
    locale_val = (env.get("LC_ALL") or env.get("LANG") or "").strip()
    if env.get("SHAFT_ASCII") == "1" or locale_val in {"C", "POSIX"}:
        return False
    try:
        "█▀▄✓◉·└●".encode(encoding)
        return True
    except (LookupError, UnicodeEncodeError):
        return False


def detect_terminal_capabilities(stream: Any = None, environ: dict[str, str] | None = None) -> dict[str, Any]:
    env = os.environ if environ is None else environ
    target = sys.stderr if stream is None else stream
    term = (env.get("TERM") or "").strip().lower()
    isatty_fn = getattr(target, "isatty", None)
    try:
        tty = bool(isatty_fn()) if callable(isatty_fn) and term != "dumb" else False
    except (OSError, ValueError):
        tty = False
    no_color = bool(env.get("NO_COLOR")) or term == "dumb" or env.get("SHAFT_COLOR") == "never"
    force_color = env.get("FORCE_COLOR") not in (None, "", "0") or env.get("SHAFT_COLOR") == "always"
    color = False if no_color else (tty or force_color)
    columns = shutil.get_terminal_size(fallback=(80, 24)).columns
    return {
        "tty": tty,
        "color": color,
        "color_level": _resolve_color_level(color, tty, term, env),
        "unicode": _stream_supports_unicode(target, env),
        "width": max(20, columns),
        "theme": detect_terminal_theme(env),
        "ci": bool(env.get("CI")) or env.get("GITHUB_ACTIONS") == "true",
    }


def _half_block_cell(top_px: str, bot_px: str, palette: dict[str, str], suffix: str, color_on: bool) -> str:
    if top_px == "." and bot_px == ".":
        return " "
    if top_px != "." and bot_px == ".":
        glyph, seq = "▀", (palette[f"{top_px}_{suffix}"] if color_on else "")
    elif top_px == "." and bot_px != ".":
        glyph, seq = "▄", (palette[f"{bot_px}_{suffix}"] if color_on else "")
    elif top_px == bot_px:
        glyph, seq = "█", (palette[f"{top_px}_{suffix}"] if color_on else "")
    else:
        glyph = "▀"
        seq = (palette[f"{top_px}_{suffix}"] + palette[f"{bot_px}_bg_{suffix}"]) if color_on else ""
    return f"{seq}{glyph}{_ANSI_RESET}" if seq else glyph


def compile_half_block_mark(
    subpixels: tuple[str, ...] = SHAFT_SYMBOL_SUBPIXELS,
    *,
    color_level: str = "truecolor",
    theme: str = "dark",
) -> list[str]:
    """Compile an 18x20 subpixel grid into a pure 9x20 half-block terminal mark."""
    if len(subpixels) % 2 != 0:
        raise ValueError("subpixel grid height must be even")
    palette = _SHAFT_PALETTES.get(theme, _SHAFT_PALETTES["dark"])
    suffix = "true" if color_level == "truecolor" else "256" if color_level == "256" else "16"
    color_on = color_level != "none"
    lines: list[str] = []
    for row_idx in range(0, len(subpixels), 2):
        cells = [
            _half_block_cell(top_px, bot_px, palette, suffix, color_on)
            for top_px, bot_px in zip(subpixels[row_idx], subpixels[row_idx + 1])
        ]
        lines.append("".join(cells))
    return lines


def _fit_visible_line(text: str, width: int) -> str:
    """Clamp visible terminal cells to ``width`` while preserving inline ANSI styling."""
    if width <= 0:
        return ""
    plain = _ANSI_STRIP_RE.sub("", text)
    if len(plain) <= width:
        return text
    if width < 4:
        return plain[:width]
    limit = max(1, width - 1)
    out: list[str] = []
    visible = 0
    idx = 0
    saw_ansi = False
    while idx < len(text) and visible < limit:
        match = _ANSI_STRIP_RE.match(text, idx)
        if match is not None:
            out.append(match.group(0))
            saw_ansi = True
            idx = match.end()
            continue
        out.append(text[idx])
        visible += 1
        idx += 1
    out.append("…")
    if saw_ansi:
        out.append(_ANSI_RESET)
    return "".join(out)


def render_brand_lockup(
    *,
    version: str | None = None,
    workspace: Path | None = None,
    source: str | None = None,
    runtimes: str | None = None,
    hosts: str | None = None,
    width: int = 80,
    color: bool = True,
    color_level: str = "truecolor",
    unicode: bool = True,
    theme: str = "dark",
) -> list[str]:
    """Render the unified 9x20 pure half-block mark and Agentic Tools metadata."""
    ver = (version or "").strip()
    has_ver = bool(ver and ver.upper() != "LATEST")
    title = f"{BRAND_NAME} {ver} · Agentic Tools (by Automatest)" if has_ver else f"{BRAND_NAME} · Agentic Tools (by Automatest)"
    if not unicode or width < 32:
        compact_ver = f" {ver}" if has_ver else ""
        return [_fit_visible_line(f"[{BRAND_NAME}{compact_ver}] Agentic Tools", width)]

    effective_level = color_level if color else "none"
    mark = compile_half_block_mark(color_level=effective_level, theme=theme)
    mark_width = len(SHAFT_SYMBOL_SUBPIXELS[0])
    accent = (
        "\x1b[38;2;255;255;255m\x1b[1m"
        if (color and effective_level == "truecolor" and theme != "light")
        else ("\x1b[38;2;72;72;72m\x1b[1m" if (color and effective_level == "truecolor") else ("\x1b[1m" if color else ""))
    )
    dim = "\x1b[2m" if color else ""
    reset = _ANSI_RESET if color else ""
    ws_text = _shorten_home(workspace or Path.cwd())
    src_text = source or "AutomatestHQ/shaft"
    rt_text = runtimes or "Temurin JDK 25/27 · Python 3.14 (uv) · AppCDS"
    host_text = hosts or f"{len(TARGETS)} MCP hosts"
    meta = [
        f"{accent}{title}{reset}",
        f"{dim}Workspace{reset}  {ws_text}",
        f"{dim}Source{reset}     {src_text}",
        f"{dim}Runtimes{reset}   {rt_text}",
        f"{dim}Hosts{reset}      {host_text}",
        f"{dim}Guide{reset}      {GUIDE_URL}",
    ]
    if width >= 64:
        gap = "  "
        budget = max(20, width - mark_width - len(gap) - 1)
        lines: list[str] = []
        meta_offset = 1
        for idx, emblem_row in enumerate(mark):
            meta_idx = idx - meta_offset
            if 0 <= meta_idx < len(meta):
                lines.append(f"{emblem_row}{gap}{_fit_visible_line(meta[meta_idx], budget)}")
            else:
                lines.append(emblem_row)
        return lines
    return [*mark, "", *[_fit_visible_line(line, max(20, width - 1)) for line in meta]]


INSTALL_STAGES: tuple[str, ...] = (
    "Resolve release & workspace",
    "Provision portable JDK & Python 3.14",
    "Download shaft-mcp & shaft-cli + SHA-256 verify",
    "Build AppCDS fast-start archives",
    "Install shaft-skills & 3-tier schema caches",
    "Configure MCP client hosts & sibling ChaosEngine addon",
    "Verify doctor & warm stateless/daemon launchers",
)


def reap_stale_bootstrap_temps(root: Path, *, max_age_seconds: int = 86400) -> int:
    """Silently reap stale stage-0 temporary files left by interrupted runs."""
    reaped = 0
    now = time.time()
    roots = (
        root / "downloads",
        application_data_root() / "versions",
        shaft_cli_application_data_root() / "versions",
    )
    for base in roots:
        if not base.is_dir():
            continue
        try:
            for item in base.rglob("*.tmp"):
                try:
                    if item.is_file() and (now - item.stat().st_mtime) >= max_age_seconds:
                        item.unlink(missing_ok=True)
                        reaped += 1
                except OSError:
                    continue
        except OSError:
            continue
    return reaped


class SevenStageProgressTree:
    """Atomic ANSI diff-frame 7-stage checklist matching ChaosEngine's [✓] Stage   MM:SS grammar."""

    def __init__(
        self,
        stages: tuple[str, ...] = INSTALL_STAGES,
        *,
        stream: Any = None,
        quiet: bool = False,
    ) -> None:
        self.stages = list(stages)
        self.stream = sys.stderr if stream is None else stream
        self.quiet = bool(quiet or _is_quiet())
        self.caps = detect_terminal_capabilities(self.stream)
        self.interactive = bool(self.caps["tty"] and not self.caps["ci"] and not self.quiet)
        self.statuses: list[str] = ["pending"] * len(self.stages)
        self.details: list[str] = [""] * len(self.stages)
        self.started_at: list[float | None] = [None] * len(self.stages)
        self.durations: list[float | None] = [None] * len(self.stages)
        self._entered_at = time.monotonic()
        self._active_index = 0
        self._previous_tree: Any = None
        self._rendered_lines = 0
        self._cursor_hidden = False
        self._saved_handlers: dict[int, Any] = {}

    def __enter__(self) -> "SevenStageProgressTree":
        self._entered_at = time.monotonic()
        self._previous_tree = _ACTIVE_PROGRESS_TREE[0]
        if self.interactive:
            _ACTIVE_PROGRESS_TREE[0] = self
            self._install_signal_handlers()
            try:
                self.stream.write("\x1b[?25l")
                self.stream.flush()
                self._cursor_hidden = True
            except OSError:
                self._cursor_hidden = False
        return self

    def __exit__(self, _exc_type, _exc, _tb) -> None:
        if _ACTIVE_PROGRESS_TREE[0] is self:
            _ACTIVE_PROGRESS_TREE[0] = self._previous_tree
        self.restore_cursor()
        self._restore_signal_handlers()

    def total_elapsed_formatted(self) -> str:
        seconds = max(0, round(time.monotonic() - self._entered_at))
        return f"{seconds // 60:02d}:{seconds % 60:02d}"

    def restore_cursor(self) -> None:
        if self._cursor_hidden:
            try:
                self.stream.write("\x1b[?25h")
                self.stream.flush()
            except OSError:
                self._cursor_hidden = False
            self._cursor_hidden = False

    def _install_signal_handlers(self) -> None:
        for sig_name in ("SIGINT", "SIGTERM", "SIGHUP", "SIGBREAK"):
            sig = getattr(signal, sig_name, None)
            if sig is None:
                continue
            try:
                previous = signal.getsignal(sig)
                self._saved_handlers[sig] = previous

                def _handler(signum, frame, prev=previous):
                    self.restore_cursor()
                    if callable(prev):
                        prev(signum, frame)
                    elif prev == signal.SIG_DFL:
                        raise KeyboardInterrupt()

                signal.signal(sig, _handler)
            except (OSError, ValueError, RuntimeError):
                continue

    def _restore_signal_handlers(self) -> None:
        for sig, previous in self._saved_handlers.items():
            try:
                signal.signal(sig, previous)
            except (OSError, ValueError, RuntimeError):
                continue
        self._saved_handlers.clear()

    def _format_timer(self, index: int) -> str:
        elapsed = self.durations[index]
        if elapsed is None and self.started_at[index] is not None:
            elapsed = max(0.0, time.monotonic() - self.started_at[index])
        if elapsed is None:
            return "00:00"
        total = max(0, round(elapsed))
        return f"{total // 60:02d}:{total % 60:02d}"

    def _badge(self, status: str) -> str:
        color = self.caps["color"]
        unicode_ok = self.caps["unicode"]
        glyphs = {
            "done": ("✓", "+"),
            "running": ("◉", "*"),
            "failed": ("✗", "x"),
            "skipped": ("-", "-"),
            "pending": ("·", " "),
        }
        fancy, plain = glyphs.get(status, ("·", " "))
        mark = f"[{fancy if unicode_ok else plain}]"
        if not color:
            return mark
        if status == "done":
            return f"\x1b[38;2;34;197;94m{mark}\x1b[0m"
        if status == "running":
            return f"\x1b[38;2;76;194;255m{mark}\x1b[0m"
        if status == "failed":
            return f"\x1b[38;2;239;68;68m{mark}\x1b[0m"
        return f"\x1b[2m{mark}\x1b[0m"

    def _format_stage_row(self, idx: int, label: str, name_width: int) -> str:
        status = self.statuses[idx]
        badge = self._badge(status)
        color = self.caps["color"]
        padded = f"{label:<{name_width}}"
        if status == "done":
            return f"  {badge} {padded}  {self._format_timer(idx)}"
        if status == "running":
            state = "\x1b[38;2;76;194;255mrunning\x1b[0m" if color else "running"
            return f"  {badge} {padded}  {state}"
        if status == "failed":
            state = "\x1b[38;2;239;68;68mfailed\x1b[0m" if color else "failed"
            return f"  {badge} {padded}  {state}"
        if status == "skipped":
            state = "\x1b[2mskipped\x1b[0m" if color else "skipped"
            return f"  {badge} {padded}  {state}"
        return f"\x1b[2m  [·] {label}\x1b[0m" if color else f"  [·] {label}"

    def render_lines(self) -> list[str]:
        budget = max(20, int(self.caps.get("width", 80)) - 1)
        name_width = max((len(label) for label in self.stages), default=0)
        branch = "└─" if self.caps["unicode"] else "+-"
        dim = "\x1b[2m" if self.caps["color"] else ""
        reset = _ANSI_RESET if self.caps["color"] else ""
        lines: list[str] = []
        for idx, label in enumerate(self.stages):
            status = self.statuses[idx]
            lines.append(_fit_visible_line(self._format_stage_row(idx, label, name_width), budget))
            detail = " ".join(self.details[idx].split())
            if detail and status in {"running", "failed"}:
                lines.append(_fit_visible_line(f"      {dim}{branch} {detail}{reset}", budget))
        return lines

    def _paint(self) -> None:
        if self.quiet or not self.interactive:
            return
        lines = self.render_lines()
        buf: list[str] = ["\x1b[?2026h"]
        if self._rendered_lines > 0:
            buf.append(f"\x1b[{self._rendered_lines}A")
        for line in lines:
            buf.append(f"\r\x1b[2K{line}\n")
        extra = self._rendered_lines - len(lines)
        for _ in range(max(0, extra)):
            buf.append("\r\x1b[2K\n")
        if extra > 0:
            buf.append(f"\x1b[{extra}A")
        buf.append("\x1b[?2026l")
        self.stream.write("".join(buf))
        self.stream.flush()
        self._rendered_lines = len(lines)

    def start(self, index: int, detail: str = "") -> None:
        self._active_index = index
        self.statuses[index] = "running"
        self.started_at[index] = time.monotonic()
        self.details[index] = _shorten_home(detail) if detail else ""
        if self.interactive:
            self._paint()
        elif not self.quiet:
            suffix = f" — {_shorten_home(detail)}" if detail else ""
            print(f"[{index + 1}/{len(self.stages)}] {self.stages[index]}{suffix}", file=self.stream)

    def activity(self, index: int, detail: str) -> None:
        self._active_index = index
        self.details[index] = _shorten_home(detail) if detail else ""
        if self.interactive:
            self._paint()

    def note_activity(self, detail: str) -> None:
        cleaned = " ".join(str(detail).split())
        if not cleaned:
            return
        self.details[self._active_index] = _shorten_home(cleaned)
        if self.interactive:
            self._paint()

    def complete(self, index: int, detail: str = "", *, skipped: bool = False) -> None:
        if self.started_at[index] is not None:
            self.durations[index] = max(0.0, time.monotonic() - self.started_at[index])
        self.statuses[index] = "skipped" if skipped else "done"
        self.details[index] = _shorten_home(detail) if detail else ""
        if self.interactive:
            self._paint()
        elif not self.quiet:
            tag = "skipped" if skipped else self._format_timer(index)
            suffix = f" ({_shorten_home(detail)})" if detail else ""
            print(f"  ✓ [{index + 1}/{len(self.stages)}] {self.stages[index]} [{tag}]{suffix}", file=self.stream)

    def fail_stage(self, index: int, detail: str = "") -> None:
        if self.started_at[index] is not None:
            self.durations[index] = max(0.0, time.monotonic() - self.started_at[index])
        self.statuses[index] = "failed"
        self.details[index] = _shorten_home(detail) if detail else ""
        if self.interactive:
            self._paint()
        elif not self.quiet:
            print(f"  ✗ [{index + 1}/{len(self.stages)}] {self.stages[index]}: {detail}", file=self.stream)


def human_bytes(value: int) -> str:
    amount = float(value)
    for unit in ("B", "KB", "MB", "GB"):
        if amount < 1024 or unit == "GB":
            return f"{amount:.1f} {unit}" if unit != "B" else f"{int(amount)} B"
        amount /= 1024
    return f"{value} B"


def progress(label: str, downloaded: int, total: int | None, final: bool = False) -> None:
    if _is_quiet():
        return
    active_tree = _ACTIVE_PROGRESS_TREE[0]
    if active_tree is not None and getattr(active_tree, "interactive", False):
        if total and total > 0:
            pct = min(1.0, downloaded / total)
            active_tree.note_activity(f"{label} {pct:.0%} ({human_bytes(downloaded)}/{human_bytes(total)})")
        else:
            active_tree.note_activity(f"{label} ({human_bytes(downloaded)})")
        return
    if not sys.stderr.isatty():
        return
    if total and total > 0:
        percent = min(1.0, downloaded / total)
        width = 28
        filled = int(percent * width)
        bar = "#" * filled + "-" * (width - filled)
        text = f"\r\x1b[2K{label}: [{bar}] {percent:>6.1%} {human_bytes(downloaded)}/{human_bytes(total)}"
    else:
        text = f"\r\x1b[2K{label}: {human_bytes(downloaded)} downloaded"
    print(text, end="", file=sys.stderr, flush=True)
    if final:
        print(file=sys.stderr)
        _PROGRESS_LINE_DIRTY[0] = False
    else:
        _PROGRESS_LINE_DIRTY[0] = True


def progress_count(label: str, completed: int, total: int, final: bool = False) -> None:
    if _is_quiet():
        return
    active_tree = _ACTIVE_PROGRESS_TREE[0]
    if active_tree is not None and getattr(active_tree, "interactive", False):
        if total > 0:
            active_tree.note_activity(f"{label} ({completed}/{total})")
        return
    if not sys.stderr.isatty() or total <= 0:
        return
    percent = min(1.0, completed / total)
    width = 28
    filled = int(percent * width)
    bar = "#" * filled + "-" * (width - filled)
    print(f"\r\x1b[2K{label}: [{bar}] {percent:>6.1%} {completed}/{total}", end="", file=sys.stderr, flush=True)
    if final:
        print(file=sys.stderr)
        _PROGRESS_LINE_DIRTY[0] = False
    else:
        _PROGRESS_LINE_DIRTY[0] = True


def overall_progress(phase: str, completed: int, total: int, final: bool = False) -> None:
    if _is_quiet():
        return
    active_tree = _ACTIVE_PROGRESS_TREE[0]
    percent = min(1.0, completed / total) if total else 0.0
    if active_tree is not None and getattr(active_tree, "interactive", False):
        active_tree.note_activity(f"{phase} ({percent:.0%})")
        return
    if not sys.stderr.isatty():
        _OVERALL_TTY[0] = False
        log(f"{phase}: {percent:.0%}")
        return
    width = 28
    filled = int(percent * width)
    bar = "#" * filled + "-" * (width - filled)
    line = f"Overall [{bar}] {percent:>6.1%} {phase}"
    if _OVERALL_TTY[0]:
        print(f"\033[1A\r\x1b[2K{line}", file=sys.stderr, flush=True)
    else:
        print(line, file=sys.stderr, flush=True)
        _OVERALL_TTY[0] = True
    if final:
        _OVERALL_TTY[0] = False


def normalize_client(value: str | None) -> str | None:
    if value is None:
        return None
    normalized = value.strip()
    if normalized.startswith("--"):
        normalized = normalized[2:]
    return normalized or None


def render_client_menu() -> list[str]:
    """Render the interactive client-menu lines in TARGET_CHOICES order."""
    lines = ["Choose the MCP client to configure:", "AI agents:"]
    for index, (_target, label) in enumerate(TARGET_CHOICES, start=1):
        lines.append(f"  {index}. {label}")
    return lines


def choose_client() -> str:
    if not sys.stdin.isatty():
        fail("Pass a client target when running non-interactively.", 2)
    for line in render_client_menu():
        print(line)
    while True:
        answer = input("Enter a number: ").strip()
        if answer.isdigit():
            index = int(answer)
            if 1 <= index <= len(TARGET_CHOICES):
                return TARGET_CHOICES[index - 1][0]
        normalized = normalize_client(answer)
        if normalized in TARGETS:
            return normalized
        print(f"Enter a number from 1 to {len(TARGET_CHOICES)}, or a target name.")


def choose_component(prompt: str, default: bool) -> bool:
    suffix = "[Y/n]" if default else "[y/N]"
    print(f"{prompt} {suffix}: ", end="", file=sys.stderr, flush=True)
    try:
        answer = input().strip().lower()
    except EOFError:
        return default
    return default if not answer else answer not in {"n", "no"}


# Product-facing three-stage UX (platform parity #5943; Automation contract #5966 / S2-10).
# Help text must keep these stage names so SC-002 stays greppable from --help.
THREE_STAGE_UX_EPILOG = (
    "Product stages (Design, Automation, Reporting):\n"
    "  Design     — analysis and handoff into Automation\n"
    "  Automation — live record via MCP capture_* plus shaft-cli capture / shaft-cli codegen\n"
    "               (codegen stays offline; no plugin-only recording protocol)\n"
    "  Reporting  — Allure, Doctor, and healer (Stage 3; healing is never folded into record)"
)



def receipt_path() -> Path:
    return application_data_root() / RECEIPT_NAME


def previous_receipt_path() -> Path:
    return application_data_root() / "install-receipt.previous.json"


def read_receipt() -> dict[str, Any] | None:
    path = receipt_path()
    if not path.is_file():
        return None
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return None
    if not isinstance(data, dict) or data.get("schemaVersion") != RECEIPT_SCHEMA_VERSION:
        return None
    return data


def write_receipt(receipt: dict[str, Any], *, dry_run: bool = False) -> Path:
    path = receipt_path()
    if dry_run:
        log(f"[dry-run] would write receipt {path}")
        return path
    path.parent.mkdir(parents=True, exist_ok=True)
    current = read_receipt()
    if current is not None:
        previous = previous_receipt_path()
        previous.write_text(json.dumps(current, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    payload = dict(receipt)
    payload["schemaVersion"] = RECEIPT_SCHEMA_VERSION
    payload["brand"] = BRAND_NAME
    path.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return path


def owned_file_record(path: Path) -> dict[str, Any]:
    record: dict[str, Any] = {"path": str(path)}
    if path.is_file():
        record["sha256"] = file_sha256(path)
        record["bytes"] = path.stat().st_size
    elif path.exists():
        record["kind"] = "directory"
    else:
        record["missing"] = True
    return record


def _make_single_host_record(
    client_id: str,
    config_path: Path,
    java: Path | None,
    args_file: Path | None,
) -> dict[str, Any]:
    entry: dict[str, Any] = {"status": "healthy", "client": client_id, "path": str(config_path)}
    if java is not None:
        entry["command"] = str(java)
    if args_file is not None:
        entry["argsFile"] = str(args_file)
    return entry


def _extract_host_records(host_comp: dict[str, Any] | None) -> dict[str, dict[str, Any]]:
    if not isinstance(host_comp, dict):
        return {}
    records: dict[str, dict[str, Any]] = {}
    nested = host_comp.get("hosts")
    if isinstance(nested, dict):
        for cid, rec in nested.items():
            if isinstance(rec, dict) and rec.get("path"):
                entry = dict(rec)
                entry.setdefault("client", str(cid))
                records[str(cid)] = entry
    top_client = str(host_comp.get("client") or "").strip()
    top_path = str(host_comp.get("path") or "").strip()
    if top_client and top_path and "," not in top_client and top_client != "all" and top_client not in records:
        top_entry: dict[str, Any] = {"status": host_comp.get("status", "healthy"), "client": top_client, "path": top_path}
        if host_comp.get("command"):
            top_entry["command"] = str(host_comp["command"])
        if host_comp.get("argsFile"):
            top_entry["argsFile"] = str(host_comp["argsFile"])
        records[top_client] = top_entry
    return records


def _build_host_config_component(
    client: str | None,
    host_config: Path | None,
    host_configs: dict[str, Path] | None,
    java: Path | None,
    args_file: Path | None,
) -> dict[str, Any] | None:
    resolved_map: dict[str, Path] = {}
    if host_configs:
        resolved_map.update(host_configs)
    elif client and host_config is not None:
        resolved_map[client] = host_config
    if not resolved_map:
        return None
    hosts_dict = {
        cid: _make_single_host_record(cid, cfg_path, java, args_file)
        for cid, cfg_path in resolved_map.items()
    }
    primary_id = next(iter(hosts_dict))
    primary = dict(hosts_dict[primary_id])
    primary["client"] = client or primary_id
    primary["hosts"] = hosts_dict
    return primary


def build_install_receipt(
    *,
    version: str | None,
    client: str | None,
    java: Path | None,
    mcp_jar: Path | None,
    cli_jar: Path | None,
    cli_launcher: Path | None,
    skills_paths: list[Path],
    args_file: Path | None,
    host_config: Path | None = None,
    host_configs: dict[str, Path] | None = None,
) -> dict[str, Any]:
    owned: list[dict[str, Any]] = []
    components: dict[str, Any] = {}
    if java is not None and java.exists():
        components["java"] = {"status": "healthy", "path": str(java), "feature": java_feature(java)}
        owned.append(owned_file_record(java))
    if mcp_jar is not None and mcp_jar.exists():
        components["shaft-mcp"] = {
            "status": "healthy",
            "version": version,
            "path": str(mcp_jar),
            "client": client,
        }
        owned.append(owned_file_record(mcp_jar))
        if args_file is not None and args_file.exists():
            owned.append(owned_file_record(args_file))
            components["shaft-mcp"]["argsFile"] = str(args_file)
    if cli_jar is not None and cli_jar.exists():
        components["shaft-cli"] = {"status": "healthy", "version": version, "path": str(cli_jar)}
        owned.append(owned_file_record(cli_jar))
        if cli_launcher is not None and cli_launcher.exists():
            owned.append(owned_file_record(cli_launcher))
            components["shaft-cli"]["launcher"] = str(cli_launcher)
    if skills_paths:
        components["shaft-skills"] = {
            "status": "healthy",
            "paths": [str(p) for p in skills_paths],
        }
        for skills_path in skills_paths:
            if skills_path.exists():
                owned.append(owned_file_record(skills_path))
    host_comp = _build_host_config_component(client, host_config, host_configs, java, args_file)
    if host_comp is not None:
        components["host-config"] = host_comp
    payload: dict[str, Any] = {
        "schemaVersion": RECEIPT_SCHEMA_VERSION,
        "brand": BRAND_NAME,
        "installedAt": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "version": version,
        "client": client,
        "components": components,
        "ownedFiles": owned,
        "userGuide": GUIDE_URL,
    }
    if host_comp is not None and isinstance(host_comp.get("hosts"), dict):
        payload["clients"] = list(host_comp["hosts"].keys())
    return payload


def _probe_java_status(record: dict[str, Any]) -> tuple[str, str | None]:
    path = Path(str(record.get("path") or ""))
    if not path.is_file() or not is_java25(path):
        return "recovery-required", "Java 25 binary missing or not Java 25"
    return "healthy", None


def _probe_shaft_mcp_status(record: dict[str, Any], receipt: dict[str, Any]) -> tuple[str, str | None]:
    path = Path(str(record.get("path") or ""))
    if not path.is_file():
        return "recovery-required", "shaft-mcp jar missing"
    expected = None
    for owned in receipt.get("ownedFiles") or []:
        if isinstance(owned, dict) and owned.get("path") == str(path):
            expected = owned.get("sha256")
            break
    if expected and file_sha256(path) != expected:
        return "recovery-required", "shaft-mcp jar hash drift"
    return "healthy", None


def _probe_shaft_cli_status(record: dict[str, Any]) -> tuple[str, str | None]:
    path = Path(str(record.get("path") or ""))
    if path and not path.is_file():
        return "recovery-required", "shaft-cli jar missing"
    return "healthy", None


def _shaft_developer_layout_problem(skills_root: Path) -> str | None:
    """Return a problem description when shaft-developer has layout drift or broken links (#8337)."""
    router = skills_root / SHAFT_SKILLS_ROUTER
    if not router.is_dir():
        return "shaft-developer skill directory missing"
    required = (
        router / "SKILL.md",
        router / "references" / "routing.md",
        router / "references" / "mobile-session-policy.md",
    )
    for item in required:
        if not item.is_file():
            return f"missing {item.relative_to(skills_root).as_posix()}; run repair --component shaft-skills"
    if not (router / "references" / "specialists").is_dir() or not (router / "scripts").is_dir():
        return "missing shaft-developer specialists/ or scripts/; run repair --component shaft-skills"
    try:
        routing_text = (router / "references" / "routing.md").read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return "unreadable shaft-developer/references/routing.md"
    if "../../shaft-" in routing_text:
        return "routing.md contains retired ../../shaft-*/SKILL.md links; run repair --component shaft-skills"
    return None


def _probe_shaft_skills_status(record: dict[str, Any]) -> tuple[str, str | None]:
    paths = record.get("paths") or []
    existing = [Path(str(p)) for p in paths if Path(str(p)).exists()]
    if not existing:
        return "recovery-required", "skills directory missing"
    for root in existing:
        problem = _shaft_developer_layout_problem(root)
        if problem:
            return "stale", problem
    return "healthy", None


def _probe_host_config_status(record: dict[str, Any], receipt: dict[str, Any]) -> tuple[str, str | None]:
    host_records = list(_extract_host_records(record).values()) or [record]
    stale_detail: str | None = None
    for entry in host_records:
        detail = host_config_drift(entry)
        if detail:
            return "recovery-required", detail
        stale = host_config_staleness(entry, receipt)
        if stale and stale_detail is None:
            stale_detail = stale
    if stale_detail:
        return "stale", stale_detail
    return "healthy", None


def host_config_staleness(record: dict[str, Any], receipt: dict[str, Any]) -> str | None:
    """A host entry that still launches an older versions/<v>/shaft-mcp.args is stale (#6819)."""
    installed = str((receipt or {}).get("version") or "")
    args_dir = Path(str(record.get("argsFile") or "")).parent
    configured = args_dir.name if args_dir.parent.name == "versions" else ""
    if installed and configured and configured != installed:
        return (f"host configuration launches shaft-mcp {configured} but {installed} is installed; "
                "repair host-config")
    return None


_COMPONENT_STATUS_PROBERS = {
    "java": lambda record, _receipt: _probe_java_status(record),
    "shaft-mcp": _probe_shaft_mcp_status,
    "shaft-cli": lambda record, _receipt: _probe_shaft_cli_status(record),
    "shaft-skills": lambda record, _receipt: _probe_shaft_skills_status(record),
    "host-config": _probe_host_config_status,
}


def probe_component(name: str, receipt: dict[str, Any] | None) -> dict[str, Any]:
    components = (receipt or {}).get("components") if isinstance(receipt, dict) else None
    if not isinstance(components, dict) or name not in components:
        return {"status": "absent", "taskImpact": "optional" if name != "shaft-mcp" else "required"}
    record = dict(components[name])
    prober = _COMPONENT_STATUS_PROBERS.get(name)
    status, detail = prober(record, receipt or {}) if prober else ("healthy", None)
    record["status"] = status
    if detail:
        record["detail"] = detail
    record.setdefault("taskImpact", "required" if name in {"java", "shaft-mcp"} else "optional")
    return record


def host_config_drift(record: dict[str, Any]) -> str | None:
    """Re-read the client configuration and confirm it still launches the receipt's shaft-mcp."""
    client = str(record.get("client") or "")
    path = Path(str(record.get("path") or ""))
    java = Path(str(record.get("command") or ""))
    args_file = Path(str(record.get("argsFile") or ""))
    if not record.get("path") or not record.get("command") or not record.get("argsFile"):
        return "receipt does not record the host configuration; repair host-config"
    if not path.is_file():
        return f"host configuration missing: {path}"
    try:
        if client in {"codex", "grok"}:
            verify_grok_entry(path, java, args_file)
        else:
            verify_json_entry(path, mcp_root_property_for_path(client, path), java, args_file)
    except (InstallError, OSError, ValueError) as exc:
        return f"host configuration drift in {path}: {exc}"
    if not java.is_file():
        return f"configured Java command is missing: {java}"
    if not args_file.is_file():
        return f"configured launcher arguments file is missing: {args_file}"
    return None


def heal_handoff_path() -> Path:
    return application_data_root() / HEAL_HANDOFF_NAME


def write_heal_handoff(command: str, argv: list[str], error: "InstallError") -> Path | None:
    """CE-standard failure handoff: exact error, exact retry command, and an agent prompt."""
    retry = "python3 scripts/mcp/install_shaft_agentic_tools.py " + " ".join(shlex.quote(item) for item in argv)
    text = (
        f"# {BRAND_NAME} agentic tools heal handoff\n\n"
        f"- command: `{command}`\n"
        f"- exit code: {error.code}\n"
        f"- error: {error}\n"
        f"- retry after fixing the cause: `{retry.strip()}`\n"
        "- verify: `python3 scripts/mcp/install_shaft_agentic_tools.py doctor`\n\n"
        "## Agent prompt\n\n"
        f"The {BRAND_NAME} agentic tools {command} failed with the error above. Fix the cause it names "
        "(for example a malformed or conflicting MCP client configuration file: back it up, repair the JSON "
        "or TOML, and keep the user's other servers), then run the retry command and doctor. "
        "Do not hand-edit the shaft-mcp entry or invent an alternate installer.\n"
        f"\nGuide: {GUIDE_URL}\n"
    )
    path = heal_handoff_path()
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        write_text_atomically(path, text)
    except OSError:
        return None
    return path


def clear_heal_handoff() -> None:
    try:
        heal_handoff_path().unlink(missing_ok=True)
    except OSError:
        debug("heal handoff could not be removed")


def doctor_report(*, agent_summary: bool = False) -> dict[str, Any]:
    receipt = read_receipt()
    components = {name: probe_component(name, receipt) for name in REPAIRABLE_COMPONENTS}
    healthy = all(
        item.get("status") == "healthy"
        or (item.get("status") == "absent" and item.get("taskImpact") == "optional")
        for item in components.values()
    )
    # Required components that are absent without a receipt fail doctor.
    if receipt is None:
        healthy = False
        components = {
            name: {"status": "absent", "taskImpact": "required" if name in {"java", "shaft-mcp"} else "optional",
                   "detail": "no install receipt"}
            for name in REPAIRABLE_COMPONENTS
        }
    handoff = heal_handoff_path()
    if handoff.is_file() and not handoff.is_symlink():
        healthy = False
        message = f"Complete the agent heal using {handoff}, then rerun doctor."
        for item in components.values():
            if item.get("status") != "healthy" and not (
                    item.get("status") == "absent" and item.get("taskImpact") == "optional"):
                item["fixNext"] = message
    chaos_addon = detect_chaos_engine_addon(Path.cwd().resolve())
    result = {
        "brand": BRAND_NAME,
        "status": "healthy" if healthy else "recovery-required",
        "components": components,
        "chaosEngineAddon": chaos_addon,
        "fixNext": (f"Complete the agent heal using {handoff}, then rerun doctor."
                    if handoff.is_file() and not handoff.is_symlink() else None),
        "receipt": str(receipt_path()) if receipt else None,
        "version": (receipt or {}).get("version"),
        "userGuide": GUIDE_URL,
    }
    if agent_summary:
        # Four-line CE-style summary.
        core = components.get("shaft-mcp") or {}
        drift = "none" if healthy else "present"
        print(f"doctor: {'pass' if healthy else 'fail'}")
        print(f"component: shaft-mcp {core.get('status', 'absent')}")
        print(f"hash: {(receipt or {}).get('version') or 'none'}")
        print(f"drift: {drift}")
    return result


def _component_summary_lines(
    components: dict[str, Any],
    *,
    width: int = 80,
    color: bool = False,
    unicode: bool = True,
) -> list[str]:
    budget = max(24, width - 1)
    dim = "\x1b[2m" if color else ""
    ok = "\x1b[38;2;34;197;94m" if color else ""
    warn = "\x1b[38;2;234;179;8m" if color else ""
    reset = _ANSI_RESET if color else ""
    dot_ok = "●" if unicode else "*"
    dot_bad = "!" if unicode else "!"
    rows: list[str] = []
    items = list(components.items())
    if not items:
        return [f"  {dim}Components{reset}  none recorded"]
    for idx, (name, item) in enumerate(items):
        label = f"{dim}{'Components':<10}{reset}  " if idx == 0 else (" " * 12)
        status = str((item or {}).get("status") or "unknown")
        healthy = status == "healthy"
        badge = f"{ok if healthy else warn}{dot_ok if healthy else dot_bad}{reset}"
        raw_detail = str(
            (item or {}).get("detail")
            or (item or {}).get("version")
            or (item or {}).get("path")
            or status
        )
        short_detail = _shorten_home(raw_detail)
        summary = f"{status} · {short_detail}" if short_detail != status else status
        rows.append(_fit_visible_line(f"  {label}{badge} {name:<12} {summary}", budget))
    return rows


def print_component_table(components: dict[str, Any], *, stream: Any = None) -> None:
    target = sys.stdout if stream is None else stream
    caps = detect_terminal_capabilities(target)
    for line in _component_summary_lines(
        components, width=caps["width"], color=caps["color"], unicode=caps["unicode"]
    ):
        print(line, file=target)


def cmd_status(args: argparse.Namespace) -> int:
    report = doctor_report(agent_summary=False)
    if args.json:
        print(json.dumps(report, separators=(",", ":")))
        return 0 if report["status"] == "healthy" else 1
    if _is_quiet(args):
        return 0 if report["status"] == "healthy" else 1
    print_component_table(report["components"])
    print(f"Guide      {GUIDE_URL}")
    if report.get("receipt"):
        print(f"Receipt    {report['receipt']}")
        print(f"Version    {report.get('version') or 'unknown'}")
    else:
        print("Receipt    (none — run install first)")
    return 0 if report["status"] == "healthy" else 1


def cmd_doctor(args: argparse.Namespace) -> int:
    report = doctor_report(agent_summary=bool(args.agent_summary))
    if args.agent_summary:
        return 0 if report["status"] == "healthy" else 1
    if args.json:
        print(json.dumps(report, separators=(",", ":")))
        return 0 if report["status"] == "healthy" else 1
    if _is_quiet(args):
        return 0 if report["status"] == "healthy" else 1
    print_component_table(report["components"])
    print(f"Doctor: {'healthy' if report['status'] == 'healthy' else 'recovery-required'}")
    print(f"Guide      {GUIDE_URL}")
    if report.get("fixNext"):
        print(f"fix-next: {report['fixNext']}")
    elif report["status"] != "healthy":
        print("fix-next: python3 scripts/mcp/install_shaft_agentic_tools.py repair --component <name>")
        print("           or re-run: python3 scripts/mcp/install_shaft_agentic_tools.py install ...")
    return 0 if report["status"] == "healthy" else 1


def cmd_repair(args: argparse.Namespace) -> int:
    component = args.component
    if component not in REPAIRABLE_COMPONENTS:
        fail(f"Unknown component: {component}", 2)
    receipt = read_receipt()
    if receipt is None and component != "shaft-skills":
        fail("No install receipt; run install before repair.", 4)
    if args.dry_run:
        log(f"[dry-run] would repair component {component}")
        return 0
    # Re-run the overlapping install path for the requested component.
    install_argv: list[str] = []
    recorded_clients = (receipt or {}).get("clients")
    if isinstance(recorded_clients, list) and recorded_clients:
        client = ",".join(str(c) for c in recorded_clients if c)
    else:
        client = (receipt or {}).get("client")
    version = (receipt or {}).get("version")
    if component in {"java", "shaft-mcp", "host-config"}:
        if not client:
            fail("Receipt has no client; cannot repair MCP/host-config.", 4)
        install_argv.extend(["--client", str(client)])
        if version:
            install_argv.extend(["--version", str(version)])
        if component == "host-config":
            install_argv.append("--skip-shaft-skills")
    elif component == "shaft-cli":
        install_argv.append("--install-shaft-cli")
        if version:
            install_argv.extend(["--version", str(version)])
    elif component == "shaft-skills":
        install_argv.append("--install-shaft-skills")
    if args.json:
        install_argv.append("--json")
    if getattr(args, "quiet", False):
        install_argv.append("--quiet")
    repair_args = parse_install_args(install_argv)
    install(repair_args)
    return 0


def cmd_rollback(args: argparse.Namespace) -> int:
    previous = previous_receipt_path()
    if not previous.is_file():
        fail("No previous receipt to roll back to.", 4)
    try:
        prior = json.loads(previous.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        fail("Previous receipt is unreadable; cannot roll back.", 4)
    if not isinstance(prior, dict):
        fail("Previous receipt is malformed; cannot roll back.", 4)
    prior_components = prior.get("components") if isinstance(prior.get("components"), dict) else {}
    if args.dry_run:
        log(f"[dry-run] would reinstall {BRAND_NAME} {prior.get('version') or 'unknown'} from {previous}")
        return 0
    current = receipt_path()
    if current.is_file():
        backup = application_data_root() / "install-receipt.rolled-forward.json"
        backup.write_text(current.read_text(encoding="utf-8"), encoding="utf-8")
    # Reinstall the previous version so files and host configuration match the restored receipt.
    install_argv: list[str] = []
    if prior.get("client") and "shaft-mcp" in prior_components:
        install_argv.extend(["--client", str(prior["client"])])
    if prior.get("version"):
        install_argv.extend(["--version", str(prior["version"])])
    if "shaft-cli" in prior_components:
        install_argv.append("--install-shaft-cli")
    install_argv.append("--install-shaft-skills" if "shaft-skills" in prior_components else "--skip-shaft-skills")
    if "--client" not in install_argv and "--install-shaft-cli" not in install_argv:
        current.parent.mkdir(parents=True, exist_ok=True)
        current.write_text(json.dumps(prior, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    else:
        # The restored receipt describes only the previous install, not a merge with the newer one.
        current.unlink(missing_ok=True)
        extra_flags = (["--json"] if args.json else []) + (["--quiet"] if getattr(args, "quiet", False) else [])
        install(parse_install_args(install_argv + extra_flags))
    previous.unlink(missing_ok=True)
    data = read_receipt() or {}
    result = {"status": "rolled-back", "version": data.get("version"), "receipt": str(current)}
    if args.json:
        print(json.dumps(result, separators=(",", ":")))
    elif not _is_quiet(args):
        print(f"{BRAND_NAME}: rolled back to receipt version {data.get('version') or 'unknown'}.")
        print(f"Receipt    {current}")
    return 0


def cmd_uninstall(args: argparse.Namespace) -> int:
    receipt = read_receipt()
    if receipt is None:
        fail("No install receipt; nothing to uninstall.", 4)
    owned = receipt.get("ownedFiles") or []
    removed: list[str] = []
    for item in owned:
        if not isinstance(item, dict):
            continue
        target = Path(str(item.get("path") or ""))
        if not target.exists():
            continue
        if args.dry_run:
            log(f"[dry-run] would remove {target}")
            removed.append(str(target))
            continue
        if target.is_file() or target.is_symlink():
            target.unlink(missing_ok=True)
            removed.append(str(target))
        # Directories (skills): only remove if empty of foreign content — leave in place.
    host = (receipt.get("components") or {}).get("host-config")
    for entry in _extract_host_records(host).values():
        host_path = Path(str(entry["path"]))
        if args.dry_run:
            log(f"[dry-run] would remove {SERVER_NAME} from {host_path}")
        elif remove_host_entry(str(entry.get("client") or ""), host_path):
            removed.append(f"{host_path}#{SERVER_NAME}")
    if not args.dry_run:
        receipt_path().unlink(missing_ok=True)
        clear_heal_handoff()
    result = {"status": "uninstalled", "removed": removed, "brand": BRAND_NAME}
    if args.json:
        print(json.dumps(result, separators=(",", ":")))
    elif not _is_quiet(args):
        print(f"{BRAND_NAME}: uninstalled {len(removed)} owned file(s).")
        print(f"Guide      {GUIDE_URL}")
    return 0


def remove_host_entry(client: str, path: Path) -> bool:
    """Remove only the shaft-mcp entry, keeping every other server and setting in the file."""
    if not path.is_file():
        return False
    if client in {"codex", "grok"}:
        text = path.read_text(encoding="utf-8")
        header = _GROK_SERVER_HEADER.search(text)
        if not header:
            return False
        next_header = re.search(r"(?m)^\s*(?:\[|# SHAFT-GROK-LEAN:START\b)", text[header.end():])
        end = header.end() + next_header.start() if next_header else len(text)
        updated = text[:header.start()] + text[end:].lstrip("\n")
        write_text_atomically(path, updated)
        return True
    try:
        root = read_json_object(path)
    except (json.JSONDecodeError, InstallError):
        log(f"Left {path} unchanged: it is not valid JSON.")
        return False
    servers = root.get(mcp_root_property_for_path(client, path))
    if not isinstance(servers, dict) or SERVER_NAME not in servers:
        return False
    del servers[SERVER_NAME]
    write_json_atomically(path, root)
    return True


_PROJECT_PREFERRED_CLIENTS = frozenset({
    "grok",
    "antigravity",
    "codex",
    "cursor",
    "vscode",
    "opencode",
    "gemini",
    "roo",
    "junie",
    "kiro",
})


def host_config_path(client: str | None, *, mcp_scope: str | None = None) -> Path | None:
    """The file configure_client writes for this client (project override and --mcp-scope aware)."""
    if not client:
        return None
    return resolve_mcp_config_path(client, mcp_scope=mcp_scope)


def _merge_receipt_host_configs(
    current_host: dict[str, Any] | None,
    new_host: dict[str, Any] | None,
) -> tuple[dict[str, Any] | None, list[str]]:
    prev_hosts = _extract_host_records(current_host)
    next_hosts = _extract_host_records(new_host)
    combined = {**prev_hosts, **next_hosts}
    if not combined:
        return new_host or current_host, []
    base = dict(new_host if isinstance(new_host, dict) else (current_host or {}))
    base["hosts"] = combined
    return base, list(combined.keys())


def _merge_receipt_skills_paths(
    current_skills: dict[str, Any] | None,
    new_skills: dict[str, Any] | None,
) -> dict[str, Any] | None:
    if not isinstance(new_skills, dict):
        return current_skills
    if not isinstance(current_skills, dict):
        return new_skills
    merged_paths = list(dict.fromkeys(
        [*(current_skills.get("paths") or []), *(new_skills.get("paths") or [])]
    ))
    updated = dict(new_skills)
    updated["paths"] = merged_paths
    return updated


def _valid_existing_path(raw: object) -> bool:
    if not isinstance(raw, str) or not raw.strip():
        return False
    try:
        return Path(raw).exists()
    except (OSError, ValueError):
        return False


def _prune_stale_receipt_paths(
    receipt: dict[str, Any],
    *,
    current_skills_paths: list[Path] | tuple[Path, ...] = (),
    current_owned_paths: set[str] = frozenset(),
) -> None:
    """Drop dead missing paths carried over from earlier installs (e.g. deleted temp dirs)."""
    current_skill_strs = {str(p) for p in current_skills_paths if str(p).strip()}
    components = receipt.get("components")
    if isinstance(components, dict):
        skills = components.get("shaft-skills")
        if isinstance(skills, dict) and isinstance(skills.get("paths"), list):
            kept_paths = [
                p for p in skills["paths"]
                if isinstance(p, str) and p.strip()
                and (p in current_skill_strs or _valid_existing_path(p))
            ]
            if kept_paths or current_skill_strs:
                skills["paths"] = kept_paths
            else:
                components.pop("shaft-skills", None)
    owned = receipt.get("ownedFiles")
    if isinstance(owned, list):
        receipt["ownedFiles"] = [
            item for item in owned
            if isinstance(item, dict)
            and isinstance(item.get("path"), str)
            and item["path"].strip()
            and (item["path"] in current_owned_paths or _valid_existing_path(item["path"]))
        ]


def merge_with_previous_receipt(receipt: dict[str, Any]) -> dict[str, Any]:
    """Accumulate multi-client host registrations & keep components not touched by scoped installs."""
    current = read_receipt()
    if current is None:
        return receipt
    cur_components = dict(current.get("components") or {})
    new_components = dict(receipt.get("components") or {})
    components = {**cur_components, **new_components}
    merged_host, client_list = _merge_receipt_host_configs(
        cur_components.get("host-config"), new_components.get("host-config")
    )
    if merged_host is not None:
        components["host-config"] = merged_host
    merged_skills = _merge_receipt_skills_paths(
        cur_components.get("shaft-skills"), new_components.get("shaft-skills")
    )
    if merged_skills is not None:
        components["shaft-skills"] = merged_skills
    paths = {item.get("path") for item in receipt.get("ownedFiles") or [] if isinstance(item, dict)}
    owned = [item for item in current.get("ownedFiles") or []
             if isinstance(item, dict) and item.get("path") not in paths]
    merged = dict(receipt)
    merged["components"] = components
    merged["ownedFiles"] = owned + list(receipt.get("ownedFiles") or [])
    merged["client"] = receipt.get("client") or current.get("client")
    if client_list:
        merged["clients"] = client_list
        if len(client_list) > 1 and not receipt.get("client"):
            merged["client"] = ",".join(client_list)
    merged["version"] = receipt.get("version") or current.get("version")
    return merged


def build_install_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description=(
            "Install and configure shaft-mcp for a supported MCP client.\n"
            "Covers SHAFT's three product stages: Design, Automation, Reporting."
        ),
        epilog=THREE_STAGE_UX_EPILOG,
        formatter_class=argparse.RawTextHelpFormatter,
    )
    parser.add_argument(
        "--client",
        help="Target MCP client, comma-separated list (e.g. claude,gemini,grok), or 'all'.",
    )
    parser.add_argument(
        "--mcp-scope",
        choices=("project", "user"),
        default=None,
        help="Target MCP configuration scope (project workspace config or user-home config).",
    )
    env_version = (os.environ.get("SHAFT_MCP_VERSION") or "").strip()
    parser.add_argument("--version", nargs="?", const="LATEST", default=env_version or "LATEST")
    parser.add_argument("--json", action="store_true", help="Print machine-readable install details to stdout.")
    parser.add_argument(
        "-q",
        "--quiet",
        action="store_true",
        help="Suppress non-error progress and summary output.",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Show what install would do without writing files or a receipt.",
    )
    parser.add_argument(
        "--install-shaft-skills",
        "--sync-skills",
        action="store_true",
        dest="install_shaft_skills",
        help="Install or sync SHAFT agent skills into the current directory without prompting.",
    )
    parser.add_argument(
        "--skip-shaft-skills",
        action="store_true",
        help="Do not install SHAFT agent skills into the current directory.",
    )
    parser.add_argument(
        "--install-shaft-cli",
        action="store_true",
        help="Also install shaft-cli, a command-line client over the shaft-mcp tool set.",
    )
    parser.add_argument(
        "--install-validation-scripts",
        action="store_true",
        help="Opt in to SHAFT's own agent-guidance validators (chaos-engine/, scripts/). Off by default.",
    )
    parser.add_argument(
        "--keep-versions",
        type=int,
        default=DEFAULT_KEPT_VERSIONS,
        help="Installed shaft-mcp/shaft-cli versions to keep after a successful install (default 2; 0 keeps all).",
    )
    parser.add_argument(
        "--verify-client",
        action="store_true",
        help="After the file merge, probe the codex or claude binary. Off by default so a missing CLI does not fail install.",
    )
    parser.add_argument(
        "--ensure-up-to-date",
        action="store_true",
        help="Check existing receipt and components offline; exit 0 with no changes when current, or upgrade atomically.",
    )
    parser.add_argument(
        "--scope",
        choices=("project", "user", "both"),
        default=None,
        help="Skill target scope (default honors CHAOS_ENGINE_SCOPE, else project).",
    )
    parser.add_argument(
        "--regenerate-appcds",
        action="store_true",
        help="Delete and rebuild version- and JVM-keyed AppCDS .jsa fast-start archives.",
    )
    parser.add_argument(
        "--toolsets",
        default=(os.environ.get("SHAFT_MCP_TOOLSETS") or "").strip() or "gateway",
        help="SHAFT_MCP_TOOLSETS written into registered MCP host configs (default: gateway; pass 'all' or group names to expand).",
    )
    for target, _ in TARGET_CHOICES:
        parser.add_argument(f"--{target}", action="store_true", dest=target.replace("-", "_"))
    parser.add_argument(
        "target",
        nargs="?",
        help="Optional target name: " + ", ".join(TARGETS) + ".",
    )
    return parser


def expand_client_selector(raw: str | None) -> list[str]:
    if raw is None:
        return []
    tokens = [normalize_client(part) for part in str(raw).split(",")]
    cleaned = [tok for tok in tokens if tok]
    if not cleaned:
        return []
    expanded: list[str] = []
    for item in cleaned:
        if item == "all":
            expanded.extend(TARGETS)
        elif item in TARGETS:
            expanded.append(item)
        else:
            fail("Usage: install_shaft_agentic_tools.py [--client <all|" + "|".join(TARGETS) + ">]", 2)
    return list(dict.fromkeys(expanded))


def _collect_client_selectors(args: argparse.Namespace) -> list[str]:
    selected: list[str] = []
    if args.client:
        selected.append(args.client.strip())
    if args.target:
        selected.append(normalize_client(args.target) or "")
    for target, _ in TARGET_CHOICES:
        if getattr(args, target.replace("-", "_"), False):
            selected.append(target)
    selected = [item for item in selected if item]
    if len(set(selected)) > 1:
        fail("Specify only one MCP client target.", 2)
    return selected


def _hydrate_from_existing_receipt(args: argparse.Namespace) -> None:
    existing_receipt = read_receipt() or {}
    recorded_list = existing_receipt.get("clients")
    if isinstance(recorded_list, list) and recorded_list:
        raw_client = ",".join(str(c) for c in recorded_list if c)
    else:
        raw_client = normalize_client(existing_receipt.get("client"))
    if raw_client:
        args.clients = expand_client_selector(raw_client)
        args.client = args.clients[0] if len(args.clients) == 1 else raw_client
        args.install_mcp = bool(args.clients)
    components = existing_receipt.get("components") or {}
    args.install_shaft_cli = "shaft-cli" in components
    args.install_shaft_skills = (
        ("shaft-skills" in components or not existing_receipt) and not args.skip_shaft_skills
    )


def _finalize_selected_clients(args: argparse.Namespace, raw_selector: str | None) -> None:
    if raw_selector is None:
        args.clients = []
        args.client = None
        return
    clients = expand_client_selector(raw_selector)
    args.clients = clients
    if raw_selector.strip().lower() == "all":
        args.client = "all"
    elif len(clients) == 1:
        args.client = clients[0]
    else:
        args.client = ",".join(clients)


def normalize_install_namespace(args: argparse.Namespace) -> argparse.Namespace:
    if isinstance(args.version, str):
        args.version = args.version.strip() or "LATEST"
    if args.install_shaft_skills and args.skip_shaft_skills:
        fail("Specify only one of --install-shaft-skills or --skip-shaft-skills.", 2)
    selected = _collect_client_selectors(args)
    _finalize_selected_clients(args, selected[0] if selected else None)
    args.install_mcp = bool(args.clients)
    has_selector = args.install_mcp or args.install_shaft_cli or args.install_shaft_skills
    if not has_selector and getattr(args, "ensure_up_to_date", False):
        _hydrate_from_existing_receipt(args)
        has_selector = args.install_mcp or args.install_shaft_cli or args.install_shaft_skills
    if not has_selector:
        if not sys.stdin.isatty():
            fail("Pass a component selector when running non-interactively.", 2)
        args.install_mcp = choose_component("Install and configure shaft-mcp?", True)
        args.install_shaft_cli = choose_component("Install shaft-cli?", False)
        args.install_shaft_skills = False if args.skip_shaft_skills else choose_component(
            "Install SHAFT skills into the current directory?", True
        )
    if args.install_mcp and not args.clients:
        chosen = choose_client()
        _finalize_selected_clients(args, chosen)
    if not hasattr(args, "mcp_scope"):
        args.mcp_scope = None
    if not hasattr(args, "dry_run"):
        args.dry_run = False
    args.command = getattr(args, "command", "install")
    return args


def parse_install_args(argv: list[str]) -> argparse.Namespace:
    return normalize_install_namespace(build_install_parser().parse_args(argv))


def parse_args(argv: list[str]) -> argparse.Namespace:
    """
    Parse CLI args.

    Lifecycle commands (#6644): install|status|doctor|repair|rollback|uninstall.
    Legacy one-liner / flag form (no subcommand) remains an implicit install so
    existing invocations keep working.
    """
    if argv and argv[0] in LIFECYCLE_COMMANDS:
        command = argv[0]
        rest = argv[1:]
        if command == "install":
            args = parse_install_args(rest)
            args.command = "install"
            return args
        parser = argparse.ArgumentParser(prog=f"install_shaft_agentic_tools.py {command}")
        parser.add_argument(
            "-q",
            "--quiet",
            action="store_true",
            help="Suppress non-error progress and summary output.",
        )
        if command in {"status", "doctor"}:
            parser.add_argument("--json", action="store_true")
            parser.add_argument(
                "--agent-summary",
                action="store_true",
                help="Print at most four lines: pass/fail, component, hash, drift.",
            )
        elif command == "repair":
            parser.add_argument("--component", required=True, choices=REPAIRABLE_COMPONENTS)
            parser.add_argument("--json", action="store_true")
            parser.add_argument("--dry-run", action="store_true")
        elif command in {"rollback", "uninstall"}:
            parser.add_argument("--json", action="store_true")
            parser.add_argument("--dry-run", action="store_true")
        args = parser.parse_args(rest)
        args.command = command
        return args
    args = parse_install_args(argv)
    args.command = "install"
    return args


def system_name() -> str:
    name = platform.system()
    if name not in {"Windows", "Darwin", "Linux"}:
        fail(f"Unsupported operating system: {name}", 3)
    return name


def architecture() -> tuple[str, str]:
    machine = platform.machine().lower()
    if machine in {"amd64", "x86_64"}:
        return "x64", "x86_64"
    if machine in {"arm64", "aarch64"}:
        return "aarch64", "aarch64"
    fail(f"Unsupported architecture: {platform.machine()}", 3)


def home() -> Path:
    return Path.home()


def bootstrap_root() -> Path:
    override = os.environ.get("SHAFT_MCP_BOOTSTRAP_HOME")
    if override:
        return Path(override).expanduser().resolve()
    name = system_name()
    if name == "Windows":
        base = Path(os.environ.get("LOCALAPPDATA") or home() / "AppData" / "Local")
        return base / "ShaftHQ" / "shaft-mcp" / "bootstrap"
    if name == "Darwin":
        return home() / "Library" / "Caches" / "ShaftHQ" / "shaft-mcp-bootstrap"
    base = Path(os.environ.get("XDG_CACHE_HOME") or home() / ".cache")
    return base / "shafthq" / "shaft-mcp-bootstrap"


def application_data_root() -> Path:
    name = system_name()
    if name == "Windows":
        base = Path(os.environ.get("LOCALAPPDATA") or home() / "AppData" / "Local")
        return base / "ShaftHQ" / "shaft-mcp"
    if name == "Darwin":
        return home() / "Library" / "Application Support" / "ShaftHQ" / "shaft-mcp"
    base = Path(os.environ.get("XDG_DATA_HOME") or home() / ".local" / "share")
    return base / "shafthq" / "shaft-mcp"


def shaft_cli_application_data_root() -> Path:
    name = system_name()
    if name == "Windows":
        base = Path(os.environ.get("LOCALAPPDATA") or home() / "AppData" / "Local")
        return base / "ShaftHQ" / "shaft-cli"
    if name == "Darwin":
        return home() / "Library" / "Application Support" / "ShaftHQ" / "shaft-cli"
    base = Path(os.environ.get("XDG_DATA_HOME") or home() / ".local" / "share")
    return base / "shafthq" / "shaft-cli"


def maven_local_repository() -> Path:
    """
    The local Maven repository runtime dependencies are installed into.

    Sharing the standard Maven layout means future SHAFT projects built with
    Maven reuse the exact same artifacts instead of re-downloading them, and a
    shaft-mcp reinstall skips every dependency a Maven build already fetched.
    Resolution order matches Maven's own: explicit override, then the
    <localRepository> configured in ~/.m2/settings.xml, then ~/.m2/repository.
    """
    override = os.environ.get("SHAFT_MCP_MAVEN_LOCAL_REPOSITORY")
    if override:
        return Path(override).expanduser().resolve()
    m2 = home() / ".m2"
    configured = configured_local_repository(m2 / "settings.xml")
    if configured is not None:
        return configured
    return m2 / "repository"


def configured_local_repository(settings_xml: Path) -> Path | None:
    # The single localRepository text element is extracted with a regex rather than an XML
    # parser: xml.etree is flagged as unsafe for this and settings.xml needs no structure
    # beyond this one flat tag.
    try:
        if not settings_xml.is_file():
            return None
        text = settings_xml.read_text(encoding="utf-8")
    except OSError:
        return None
    match = re.search(r"<localRepository>([^<]+)</localRepository>", text)
    if not match or not match.group(1).strip():
        return None
    value = match.group(1).strip().replace("${user.home}", str(home()))
    if "${" in value:
        # Unresolvable Maven property interpolation; fall back to the default.
        return None
    return Path(value).expanduser().resolve()


def _is_http_404(exc: BaseException) -> bool:
    return isinstance(exc, urllib.error.HTTPError) and exc.code == 404


def raise_download_error(error: BaseException | None, url: str) -> None:
    if error is None:
        fail(f"Failed to download {url} without an error.", 4)
    else:
        raise error


def require_allowed_url(url: str) -> str:
    parsed = urllib.parse.urlparse(url)
    scheme = parsed.scheme.lower()
    if scheme == "https" and parsed.netloc:
        return url
    if scheme == "file" and parsed.path:
        return url
    fail(f"Refusing URL scheme {parsed.scheme or 'missing'}: HTTPS or local file only.", 4)
    return url


def download_bytes(url: str, attempts: int = 5) -> bytes:
    require_allowed_url(url)
    headers = {"User-Agent": "shaft-agentic-tools-installer"}
    last_error: BaseException | None = None
    for attempt in range(1, attempts + 1):
        try:
            request = urllib.request.Request(url, headers=headers)
            with urllib.request.urlopen(request, timeout=120) as response:  # nosec B310 - HTTPS or local file via require_allowed_url
                return response.read()
        except urllib.error.HTTPError as exc:
            if exc.code == 404:
                raise
            last_error = exc
        except (urllib.error.URLError, TimeoutError, ssl.SSLError) as exc:
            if _is_http_404(exc):
                raise
            last_error = exc
        time.sleep(min(attempt * 2, 10))
    raise_download_error(last_error, url)


def download_file(
        url: str,
        output: Path,
        label: str | None = None,
        show_progress: bool = True,
        announce: bool = True) -> None:
    require_allowed_url(url)
    output.parent.mkdir(parents=True, exist_ok=True)
    temporary = output.with_name(f".{output.name}.{os.getpid()}.tmp")
    headers = {"User-Agent": "shaft-agentic-tools-installer"}
    last_error: BaseException | None = None
    display = label or output.name
    for attempt in range(1, 6):
        try:
            request = urllib.request.Request(url, headers=headers)
            if announce:
                log(f"Downloading {display}...")
            with urllib.request.urlopen(request, timeout=120) as response, temporary.open("wb") as target:  # nosec B310 - HTTPS or local file via require_allowed_url
                length = response.headers.get("Content-Length")
                total = int(length) if length and length.isdigit() else None
                downloaded = 0
                last_update = 0.0
                while True:
                    chunk = response.read(1024 * 1024)
                    if not chunk:
                        break
                    target.write(chunk)
                    downloaded += len(chunk)
                    now = time.monotonic()
                    if show_progress and (now - last_update >= 0.1):
                        progress(display, downloaded, total)
                        last_update = now
                if show_progress:
                    progress(display, downloaded, total, final=True)
            os.replace(temporary, output)
            return
        except urllib.error.HTTPError as exc:
            if exc.code == 404:
                temporary.unlink(missing_ok=True)
                raise
            last_error = exc
            temporary.unlink(missing_ok=True)
            time.sleep(min(attempt * 2, 10))
        except (urllib.error.URLError, TimeoutError, OSError, ssl.SSLError) as exc:
            if _is_http_404(exc):
                temporary.unlink(missing_ok=True)
                raise
            last_error = exc
            temporary.unlink(missing_ok=True)
            time.sleep(min(attempt * 2, 10))
    raise_download_error(last_error, url)


def url_text(url: str) -> str:
    return download_bytes(url).decode("utf-8")


def url_text_or_none(url: str) -> str | None:
    try:
        return download_bytes(url).decode("utf-8")
    except urllib.error.HTTPError as exc:
        if exc.code == 404:
            return None
        raise


def file_digest(path: Path, algorithm: str) -> str:
    digest = sha256() if algorithm == "sha256" else sha1()
    with path.open("rb") as source:
        for chunk in iter(lambda: source.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def file_sha256(path: Path) -> str:
    return file_digest(path, "sha256")


def java_feature(java: Path) -> int | None:
    try:
        result = subprocess.run(  # nosec B603 - java is the Adoptium/PATH binary this installer resolved
            [str(java), "-version"], text=True, capture_output=True, timeout=20)
    except (OSError, subprocess.SubprocessError):
        return None
    if result.returncode != 0:
        return None
    output = f"{result.stdout}\n{result.stderr}"
    match = re.search(r'version "([^"]+)"', output) or re.search(r"openjdk\s+([0-9][^\s]*)", output)
    if not match:
        return None
    raw = match.group(1)
    if raw.startswith("1."):
        parts = raw.split(".")
        return int(parts[1]) if len(parts) > 1 and parts[1].isdigit() else None
    first = re.sub(r"[._-].*$", "", raw)
    return int(first) if first.isdigit() else None


SUPPORTED_JAVA_FEATURES = frozenset({25, 27})


def is_java25(java: Path) -> bool:
    feature = java_feature(java)
    return feature in SUPPORTED_JAVA_FEATURES


def ensure_uv_python_314(root: Path) -> str | None:
    """Locate or rootlessly verify Python 3.14 via uv/system without mutating global PATH."""
    if sys.version_info >= (3, 14):
        return f"python {sys.version_info.major}.{sys.version_info.minor}.{sys.version_info.micro}"
    uv_bin = command_path("uv")
    if uv_bin is None:
        return f"python {sys.version_info.major}.{sys.version_info.minor} (uv optional)"
    try:
        probe = subprocess.run(  # nosec B603 - fixed uv python find command
            [str(uv_bin), "python", "find", "3.14"],
            capture_output=True,
            text=True,
            timeout=15,
            check=False,
        )
        if probe.returncode == 0 and probe.stdout.strip():
            return f"uv python 3.14 ({probe.stdout.strip()})"
        if os.environ.get("SHAFT_INSTALL_UV_PYTHON") == "1":
            install_res = subprocess.run(  # nosec B603 - fixed uv python install command
                [str(uv_bin), "python", "install", "3.14", "--no-progress"],
                capture_output=True,
                text=True,
                timeout=180,
                check=False,
            )
            if install_res.returncode == 0:
                return "uv python 3.14 (provisioned)"
    except (OSError, subprocess.SubprocessError):
        return f"python {sys.version_info.major}.{sys.version_info.minor}"
    return f"python {sys.version_info.major}.{sys.version_info.minor}"


def _java_appcds_key(java: Path | None) -> str:
    sys_id = f"{platform.system().lower()}-{platform.machine().lower()}"
    if java is None or not java.is_file():
        return sys_id
    version = java_feature(java)
    return f"jdk{version or 'unknown'}-{sys_id}"


def appcds_cache_dir(version: str | None = None, *, java: Path | None = None) -> Path:
    base = home() / ".shaft" / "cache" / "appcds"
    key = _java_appcds_key(java)
    if version:
        return base / f"{version}-{key}"
    return base


def build_appcds_archive(
    java: Path,
    *,
    archive_name: str,
    version: str | None = None,
    args_file: Path | None = None,
    jar: Path | None = None,
    force: bool = False,
) -> Path | None:
    """Generate a version- and JVM-pinned AppCDS .jsa archive to accelerate cold JVM startup."""
    if not java.is_file():
        return None
    if jar is not None and (not jar.is_file() or jar.stat().st_size == 0):
        return None
    cache_dir = appcds_cache_dir(version, java=java)
    try:
        cache_dir.mkdir(parents=True, exist_ok=True)
    except OSError:
        cache_dir = application_data_root() / "cache" / "appcds" / f"{version or 'latest'}-{_java_appcds_key(java)}"
        cache_dir.mkdir(parents=True, exist_ok=True)
    archive = cache_dir / f"{archive_name}.jsa"
    if force:
        archive.unlink(missing_ok=True)
    elif archive.is_file() and archive.stat().st_size > 0:
        return archive.resolve()
    cmd = [
        str(java),
        "-XX:+IgnoreUnrecognizedVMOptions",
        "-XX:+UseCompactObjectHeaders",
        f"-XX:ArchiveClassesAtExit={archive}",
    ]
    if args_file is not None and args_file.is_file():
        cmd.append(f"@{args_file}")
    else:
        return None
    if archive_name == "shaft-cli":
        cmd.append("--version")
    else:
        cmd.append("--appcds-warmup")
    try:
        res = subprocess.run(  # nosec B603 - installer-resolved java and local jar
            cmd,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
        if res.returncode == 0 and archive.is_file() and archive.stat().st_size > 0:
            return archive.resolve()
    except (OSError, subprocess.SubprocessError):
        return None
    archive.unlink(missing_ok=True)
    return None


def detect_chaos_engine_addon(current_directory: Path) -> dict[str, Any]:
    """Detect sibling ChaosEngine overlay and shaft-engine-users addon alignment."""
    overlay = current_directory / ".chaos-engine"
    if not overlay.is_dir():
        return {"detected": False, "addon": "shaft-engine-users", "aligned": False}
    addon_dir = overlay / "addons" / "shaft-engine-users"
    return {
        "detected": True,
        "overlay": str(overlay),
        "addon": "shaft-engine-users",
        "aligned": addon_dir.is_dir() or (overlay / "identity.md").is_file(),
    }


def find_cached_java(root: Path) -> Path | None:
    if not root.is_dir():
        return None
    executable = "java.exe" if system_name() == "Windows" else "java"
    for candidate in root.rglob(executable):
        if candidate.parent.name != "bin":
            continue
        feature = java_feature(candidate)
        debug(f"Java candidate {candidate} has feature version {feature}.")
        if feature in SUPPORTED_JAVA_FEATURES:
            return candidate.resolve()
    return None


def _is_within_directory(base: Path, target: Path) -> bool:
    try:
        target.resolve().relative_to(base.resolve())
        return True
    except ValueError:
        return False


def _validate_zip_members(zip_file: zipfile.ZipFile, destination: Path) -> None:
    base = destination.resolve()
    for info in zip_file.infolist():
        raw_name = info.filename.replace("\\", "/")
        if not raw_name or raw_name.startswith("/"):
            fail(f"Refusing unsafe zip entry path: {info.filename}", 3)
        if len(raw_name) >= 2 and raw_name[1] == ":" and raw_name[0].isalpha():
            fail(f"Refusing drive-prefixed zip entry path: {info.filename}", 3)
        if stat.S_ISLNK(info.external_attr >> 16):
            fail(f"Refusing symlink entry inside zip archive: {info.filename}", 3)
        parts = Path(raw_name).parts
        if ".." in parts:
            fail(f"Refusing parent-traversal zip entry: {info.filename}", 3)
        if not _is_within_directory(base, base / raw_name):
            fail(f"Refusing escaping zip entry: {info.filename}", 3)


def _safe_tar_members(tar_file: tarfile.TarFile, destination: Path) -> list[tarfile.TarInfo]:
    base = destination.resolve()
    safe: list[tarfile.TarInfo] = []
    for member in tar_file.getmembers():
        raw_name = member.name.replace("\\", "/")
        if not raw_name or raw_name.startswith("/"):
            fail(f"Refusing unsafe tar entry path: {member.name}", 3)
        if len(raw_name) >= 2 and raw_name[1] == ":" and raw_name[0].isalpha():
            fail(f"Refusing drive-prefixed tar entry path: {member.name}", 3)
        parts = Path(raw_name).parts
        if ".." in parts:
            fail(f"Refusing parent-traversal tar entry: {member.name}", 3)
        target = base / raw_name
        if not _is_within_directory(base, target):
            fail(f"Refusing escaping tar entry: {member.name}", 3)
        if member.isdev() or member.isfifo() or member.ischr() or member.isblk():
            fail(f"Refusing special file entry inside tar archive: {member.name}", 3)
        if member.issym() or member.islnk():
            link_raw = member.linkname.replace("\\", "/")
            if not link_raw or link_raw.startswith("/"):
                fail(f"Refusing absolute link target inside tar archive: {member.name}", 3)
            anchor = target.parent if member.issym() else base
            if not _is_within_directory(base, anchor / link_raw):
                fail(f"Refusing escaping link target inside tar archive: {member.name}", 3)
        safe.append(member)
    return safe


def extract_archive(archive: Path, destination: Path) -> None:
    if archive.suffix == ".zip":
        with zipfile.ZipFile(archive) as zip_file:
            _validate_zip_members(zip_file, destination)
            zip_file.extractall(destination)
        return
    with tarfile.open(archive, "r:*") as tar_file:
        if hasattr(tarfile, "data_filter"):
            try:
                tar_file.extractall(destination, filter="data")
                return
            except tarfile.FilterError as exc:
                fail(f"Refusing unsafe archive entry in {archive.name}: {exc}", 3)
        safe_members = _safe_tar_members(tar_file, destination)
        tar_file.extractall(destination, members=safe_members)  # nosec B202 - validated by _safe_tar_members above.


def adoptium_os_arch() -> tuple[str, str, str]:
    name = system_name()
    arch, _ = architecture()
    if name == "Windows":
        return "windows", arch, "zip"
    if name == "Darwin":
        return "mac", arch, "tar.gz"
    return "linux", arch, "tar.gz"


def resolve_java25_asset(os_name: str, arch: str) -> tuple[str, str]:
    query = urllib.parse.urlencode({
        "os": os_name,
        "architecture": arch,
        "image_type": "jdk",
        "vendor": "eclipse",
    })
    metadata_url = f"{ADOPTIUM_ASSETS_API}?{query}"
    try:
        payload = json.loads(download_bytes(metadata_url).decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        fail(f"Adoptium Java 25 metadata returned invalid JSON: {exc}", 3)
    if not isinstance(payload, list) or not payload:
        fail(f"Adoptium Java 25 metadata did not return any release asset for {os_name}/{arch}.", 3)
    package = (payload[0].get("binary") or {}).get("package") if isinstance(payload[0], dict) else None
    if not isinstance(package, dict):
        fail("Adoptium Java 25 metadata omitted binary.package details.", 3)
    link = str(package.get("link") or "").strip()
    checksum = str(package.get("checksum") or "").strip().lower()
    if not link or re.fullmatch(r"[0-9a-f]{64}", checksum) is None:
        fail("Adoptium Java 25 metadata omitted a valid binary link or SHA-256 checksum.", 3)
    require_allowed_url(link)
    return link, checksum


def download_java25(root: Path) -> Path:
    os_name, arch, extension = adoptium_os_arch()
    tools_dir = root / "tools"
    java_root = tools_dir / "jdk" / f"temurin-25-{os_name}-{arch}"
    cached = find_cached_java(java_root)
    if cached:
        return cached

    archive = root / "downloads" / f"temurin-jdk-25-{os_name}-{arch}.{extension}"
    url, expected_checksum = resolve_java25_asset(os_name, arch)
    if java_root.exists():
        shutil.rmtree(java_root)
    java_root.mkdir(parents=True, exist_ok=True)
    download_file(url, archive, f"Java 25 for {os_name} {arch}")
    actual_checksum = file_sha256(archive)
    if actual_checksum != expected_checksum:
        archive.unlink(missing_ok=True)
        fail(
            f"Checksum verification failed for Java 25 archive ({archive.name}): "
            f"expected {expected_checksum}, got {actual_checksum}.",
            3,
        )
    extract_archive(archive, java_root)
    java = find_cached_java(java_root)
    if not java:
        fail("Downloaded Java archive did not contain bin/java.", 3)
    return java


def get_java25(root: Path) -> Path:
    force = os.environ.get("SHAFT_MCP_FORCE_BOOTSTRAP_JAVA") == "1"
    executable = "java.exe" if system_name() == "Windows" else "java"
    if not force:
        java_home = os.environ.get("JAVA_HOME")
        if java_home:
            candidate = Path(java_home) / "bin" / executable
            debug(f"Checking JAVA_HOME Java candidate {candidate}.")
            if candidate.is_file() and is_java25(candidate):
                log(f"Java 25 found via JAVA_HOME at {candidate} (download skipped).")
                return candidate.resolve()
        path_java = shutil.which(executable) or shutil.which("java")
        debug(f"Checking PATH Java candidate {path_java}.")
        if path_java and is_java25(Path(path_java)):
            log(f"Java 25 found on PATH at {path_java} (download skipped).")
            return Path(path_java).resolve()
        cached = find_cached_java(root / "tools" / "jdk")
        if cached:
            log(f"Java 25 found in the SHAFT bootstrap cache at {cached} (download skipped).")
            return cached
    return download_java25(root)


def java_home_for(java: Path) -> Path:
    return java.resolve().parent.parent


def resolve_shaft_mcp_version(requested_version: str | None, repository: str, root: Path) -> str:
    requested = (requested_version or "LATEST").strip()
    if not requested or requested == "":
        requested = "LATEST"
    if requested and requested != "LATEST":
        return requested
    log("Resolving io.github.shafthq:shaft-mcp:LATEST...")
    metadata_url = f"{repository}/{ARTIFACT_PATH}/maven-metadata.xml"
    metadata_path = root / "downloads" / "shaft-mcp-maven-metadata.xml"
    download_file(metadata_url, metadata_path, "shaft-mcp Maven metadata", show_progress=False)
    try:
        xml_root = ET.fromstring(metadata_path.read_text(encoding="utf-8"))  # nosec B314 - HTTPS Maven metadata this installer downloaded
    except ET.ParseError as exc:
        fail(f"Maven Central metadata is malformed: {exc}", 4)
    versioning = xml_root.find("versioning")
    values: list[str] = []
    if versioning is not None:
        for element_name in ("release", "latest"):
            element = versioning.find(element_name)
            if element is not None and element.text and element.text.strip():
                values.append(element.text.strip())
        versions = versioning.find("versions")
        if versions is not None:
            for version in versions.findall("version"):
                if version.text and version.text.strip():
                    values.append(version.text.strip())
    if not values:
        fail("Maven Central metadata did not contain a shaft-mcp version.", 4)
    return values[0]


def expected_sha256(url: str) -> str:
    value = url_text(f"{url}.sha256").strip().split()[0].lower()
    if not re.fullmatch(r"[0-9a-f]{64}", value):
        fail(f"Invalid SHA-256 checksum for {url}.", 4)
    return value


def expected_checksum(url: str) -> tuple[str, str]:
    for algorithm, pattern in (("sha256", r"[0-9a-f]{64}"), ("sha1", r"[0-9a-f]{40}")):
        value = url_text_or_none(f"{url}.{algorithm}")
        if value is None:
            continue
        digest = value.strip().split()[0].lower()
        if not re.fullmatch(pattern, digest):
            fail(f"Invalid {algorithm.upper()} checksum for {url}.", 4)
        return algorithm, digest
    fail(f"No SHA-256 or SHA-1 checksum was found for {url}.", 4)


def matching_local_checksum(target: Path) -> tuple[str, str] | None:
    """Return a sidecar digest that already matches ``target``. No network."""
    if not target.is_file():
        return None
    for algorithm, pattern in (("sha256", r"[0-9a-f]{64}"), ("sha1", r"[0-9a-f]{40}")):
        sidecar = Path(f"{target}.{algorithm}")
        if not sidecar.is_file():
            continue
        token = sidecar.read_text(encoding="utf-8", errors="replace").strip().split()
        if not token or re.fullmatch(pattern, token[0].lower()) is None:
            continue
        digest = token[0].lower()
        if file_digest(target, algorithm) == digest:
            return algorithm, digest
    return None


def remember_checksum(target: Path, algorithm: str, digest: str) -> None:
    """Write the verified digest beside the file so the next run skips the network."""
    try:
        Path(f"{target}.{algorithm}").write_text(digest + "\n", encoding="utf-8")
    except OSError:
        return


def remembered_sha256(path: Path) -> str | None:
    remembered = matching_local_checksum(path)
    if remembered is not None and remembered[0] == "sha256":
        return remembered[1]
    return None


def install_shaft_mcp_jar(version: str, repository: str, root: Path) -> Path:
    version_path = f"{ARTIFACT_PATH}/{version}"
    filename = f"shaft-mcp-{version}.jar"
    url = f"{repository}/{version_path}/{filename}"
    target_dir = application_data_root() / "versions" / version
    target = target_dir / "shaft-mcp.jar"
    maven_target = maven_local_repository() / version_path / filename
    local_repo = urllib.parse.urlparse(repository).scheme.lower() == "file"
    expected = (
        expected_sha256(url)
        if local_repo
        else (remembered_sha256(target) or remembered_sha256(maven_target) or expected_sha256(url))
    )
    target_current = target.is_file() and file_sha256(target) == expected
    maven_current = maven_target.is_file() and file_sha256(maven_target) == expected
    if target_current and maven_current:
        log(f"shaft-mcp {version} is already installed and up to date (download skipped).")
        return target.resolve()

    if target_current or maven_current:
        # One verified copy already exists locally; mirror it instead of re-downloading.
        source = target if target_current else maven_target
        log(f"shaft-mcp {version} found locally at {source} (download skipped).")
    else:
        source = root / "downloads" / filename
        download_file(url, source, f"io.github.shafthq:shaft-mcp:{version}")
        if file_sha256(source) != expected:
            fail(f"Checksum verification failed for {source}.", 4)

    if not target_current:
        copy_verified(source, target, expected, "Installed shaft-mcp JAR")
        remember_checksum(target, "sha256", expected)
    if not maven_current:
        copy_verified(source, maven_target, expected, "Local Maven repository shaft-mcp JAR")
        remember_checksum(maven_target, "sha256", expected)
    return target.resolve()


def install_shaft_cli_jar(version: str, repository: str, root: Path) -> Path:
    """
    Downloads and verifies shaft-cli's self-contained shaded jar. Unlike shaft-mcp's thin
    jar, shaft-cli has no runtime-dependency manifest to resolve and is not a build-time
    Maven dependency, so there is no local Maven repository mirror to maintain here.
    """
    version_path = f"{SHAFT_CLI_ARTIFACT_PATH}/{version}"
    filename = f"shaft-cli-{version}.jar"
    url = f"{repository}/{version_path}/{filename}"
    target_dir = shaft_cli_application_data_root() / "versions" / version
    target = target_dir / "shaft-cli.jar"
    local_repo = urllib.parse.urlparse(repository).scheme.lower() == "file"
    expected = expected_sha256(url) if local_repo else (remembered_sha256(target) or expected_sha256(url))
    if target.is_file() and file_sha256(target) == expected:
        log(f"shaft-cli {version} is already installed and up to date (download skipped).")
        return target.resolve()

    source = root / "downloads" / filename
    download_file(url, source, f"io.github.shafthq:shaft-cli:{version}")
    if file_sha256(source) != expected:
        fail(f"Checksum verification failed for {source}.", 4)

    copy_verified(source, target, expected, "Installed shaft-cli JAR")
    remember_checksum(target, "sha256", expected)
    return target.resolve()


def copy_verified(source: Path, target: Path, expected_sha256_digest: str, label: str) -> None:
    target.parent.mkdir(parents=True, exist_ok=True)
    temporary = target.with_name(f".{target.name}.{os.getpid()}.tmp")
    shutil.copyfile(source, temporary)
    if file_sha256(temporary) != expected_sha256_digest:
        temporary.unlink(missing_ok=True)
        fail(f"{label} failed SHA-256 verification.", 4)
    if not replace_with_retry(temporary, target):
        temporary.unlink(missing_ok=True)
        fail(f"{label} could not be written: {target} is locked by another process (for example a "
             "running shaft-mcp or IDE JVM). Close it and re-run this installer.", 4)
    if file_sha256(target) != expected_sha256_digest:
        fail(f"{label} failed SHA-256 verification.", 4)


def parse_runtime_dependency_manifest(text: str) -> list[tuple[str, str, str, str | None]]:
    dependencies: list[tuple[str, str, str, str | None]] = []
    seen: set[tuple[str, str, str, str | None]] = set()
    for raw_line in text.splitlines():
        line = raw_line.strip()
        if not line or line.startswith("The following"):
            continue
        token = line.split()[0]
        parts = token.split(":")
        if len(parts) == 5:
            group_id, artifact_id, packaging, version, scope = parts
            classifier = None
        elif len(parts) == 6:
            group_id, artifact_id, packaging, classifier, version, scope = parts
        else:
            fail(f"Malformed runtime dependency coordinate: {line}", 4)
        if packaging != "jar" or scope == "test":
            continue
        dependency = (group_id, artifact_id, version, classifier)
        if dependency not in seen:
            seen.add(dependency)
            dependencies.append(dependency)
    if not dependencies:
        fail("shaft-mcp runtime dependency manifest did not contain any JAR dependencies.", 4)
    return dependencies


def read_runtime_dependencies(jar: Path) -> list[tuple[str, str, str, str | None]]:
    try:
        with zipfile.ZipFile(jar) as archive:
            manifest = archive.read(RUNTIME_DEPENDENCIES_ENTRY).decode("utf-8")
    except KeyError:
        fail(f"Installed shaft-mcp JAR is missing {RUNTIME_DEPENDENCIES_ENTRY}.", 4)
    except zipfile.BadZipFile as exc:
        fail(f"Installed shaft-mcp JAR is not readable: {exc}", 4)
    return parse_runtime_dependency_manifest(manifest)


def dependency_url(repository: str, dependency: tuple[str, str, str, str | None]) -> tuple[str, str]:
    group_id, artifact_id, version, classifier = dependency
    filename = f"{artifact_id}-{version}{'-' + classifier if classifier else ''}.jar"
    group_path = group_id.replace(".", "/")
    return f"{repository}/{group_path}/{artifact_id}/{version}/{filename}", filename


def install_repository_file(url: str, target: Path, label: str, announce: bool = True) -> tuple[Path, bool]:
    """
    Ensures the repository file exists at target with a verified checksum.

    Returns the resolved path and whether a download actually happened, so
    callers can report how much work an already-provisioned machine skipped.
    A sibling ``.sha256`` or ``.sha1`` that matches the file is enough; the
    checksum is not fetched again.
    """
    if matching_local_checksum(target) is not None:
        return target.resolve(), False
    algorithm, expected = expected_checksum(url)
    if target.is_file() and file_digest(target, algorithm) == expected:
        remember_checksum(target, algorithm, expected)
        return target.resolve(), False

    target.parent.mkdir(parents=True, exist_ok=True)
    temporary = target.with_name(f".{target.name}.{os.getpid()}.tmp")
    download_file(url, temporary, label, show_progress=False, announce=announce)
    if file_digest(temporary, algorithm) != expected:
        temporary.unlink(missing_ok=True)
        fail(f"Checksum verification failed for {label}.", 4)
    if not replace_with_retry(temporary, target):
        # The target is locked by another process (a running shaft-mcp/IDE JVM, or antivirus) or
        # is a deliberately locally-built artifact with the same version. A usable jar is already
        # in place, so keep it and continue instead of aborting the whole install (issue #3426 A6).
        temporary.unlink(missing_ok=True)
        log(f"WARNING: kept the existing local {label} at {target} because the file is in use "
            "and could not be replaced. If shaft-mcp later fails to start, close running Java/IDE "
            "processes and re-run this installer.")
        return target.resolve(), True
    remember_checksum(target, algorithm, expected)
    return target.resolve(), True


def replace_with_retry(temporary: Path, target: Path, attempts: int = 4) -> bool:
    """
    Atomically replaces target with temporary, retrying transient Windows sharing violations
    (antivirus scans, indexers). Returns False only when target exists and stays locked, so the
    caller can decide to keep the existing file; a missing/unreadable target still raises.
    """
    for attempt in range(1, attempts + 1):
        try:
            os.replace(temporary, target)
            return True
        except PermissionError:
            if attempt == attempts:
                if target.is_file():
                    return False
                raise
            time.sleep(attempt * 0.5)
    return False


def install_runtime_dependencies(jar: Path, repository: str) -> list[Path]:
    maven_repository = maven_local_repository()
    dependencies = read_runtime_dependencies(jar)
    installed: list[tuple[Path, bool] | None] = [None] * len(dependencies)
    log(f"Resolving {len(dependencies)} shaft-mcp runtime dependencies into {maven_repository}...")

    def install_dependency(dependency: tuple[str, str, str, str | None]) -> tuple[Path, bool]:
        url, filename = dependency_url(repository, dependency)
        group_id, artifact_id, version, _ = dependency
        target = maven_repository / group_id.replace(".", "/") / artifact_id / version / filename
        return install_repository_file(url, target, f"{group_id}:{artifact_id}:{version}", announce=False)

    workers = min(8, max(1, len(dependencies)))
    with ThreadPoolExecutor(max_workers=workers) as executor:
        futures = {
            executor.submit(install_dependency, dependency): index
            for index, dependency in enumerate(dependencies)
        }
        completed_count = 0
        for completed in as_completed(futures):
            installed[futures[completed]] = completed.result()
            completed_count += 1
            progress_count("Runtime dependencies", completed_count, len(dependencies),
                    completed_count == len(dependencies))
    resolved = [entry[0] for entry in installed if entry is not None]
    downloaded_count = sum(1 for entry in installed if entry is not None and entry[1])
    skipped_count = len(resolved) - downloaded_count
    log(f"Runtime dependencies ready in the local Maven repository: {downloaded_count} downloaded, "
        f"{skipped_count} already up to date (skipped).")
    return resolved


def is_shaft_skills_source(path: Path) -> bool:
    return path.is_dir() and (path / SHAFT_SKILLS_ROUTER / "SKILL.md").is_file()


def is_owned_retired_shaft_skill(directory: Path, name: str) -> bool:
    """Recognize retired SHAFT skill packages via two-file signature or verified SHAFT-owned SKILL.md."""
    skill = directory / "SKILL.md"
    agents = directory / "agents"
    descriptor = agents / "openai.yaml"
    if (
        is_link_or_junction(directory)
        or is_link_or_junction(skill)
        or is_link_or_junction(agents)
        or is_link_or_junction(descriptor)
        or not (directory.is_dir() and skill.is_file())
    ):
        return False
    try:
        content = skill.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return False
    if re.search(rf"(?m)^name:\s*{re.escape(name)}\s*$", content) is None:
        return False
    if descriptor.is_file():
        return True
    # Older retired SHAFT skills without agents/openai.yaml carry explicit SHAFT markers.
    return name.startswith("shaft-") and ("SHAFT" in content or "ShaftHQ" in content)


def _prune_legacy_shaft_root_artifacts(target: Path) -> None:
    """Remove retired SHAFT root artifacts (INVENTORY/QUALITY/evaluation-prompts/references) if SHAFT-owned."""
    legacy_files = ("INVENTORY.md", "QUALITY.md", "evaluation-prompts.md")
    for fname in legacy_files:
        candidate = target / fname
        if is_link_or_junction(candidate) or not candidate.is_file():
            continue
        try:
            text = candidate.read_text(encoding="utf-8")
        except (OSError, UnicodeDecodeError):
            continue
        if "SHAFT" in text or "shaft-" in text:
            candidate.unlink(missing_ok=True)
    refs = target / "references"
    if not _removal_blocked_by_link(target, refs) and refs.is_dir():
        markers = [refs / "SKILL.md", refs / "routing.md", refs / "shaft-mcp-tools.md"]
        for marker in markers:
            if marker.is_file():
                try:
                    if "SHAFT" in marker.read_text(encoding="utf-8") or "shaft-" in marker.read_text(encoding="utf-8"):
                        shutil.rmtree(refs)
                        break
                except (OSError, UnicodeDecodeError):
                    # Ignore unreadable or non-UTF8 marker files when checking legacy SHAFT ownership.
                    continue


def remove_retired_shaft_skills(target: Path) -> None:
    """Remove only verifiably SHAFT-owned legacy skill directories and root artifacts from a target."""
    if is_link_or_junction(target):
        return
    target = Path(os.path.abspath(target))
    for name in RETIRED_SHAFT_SKILL_DIRECTORIES:
        candidate = target / name
        if _removal_blocked_by_link(target, candidate):
            continue
        if is_owned_retired_shaft_skill(candidate, name):
            shutil.rmtree(candidate)
    _prune_legacy_shaft_root_artifacts(target)


def _removal_blocked_by_link(root: Path, candidate: Path) -> bool:
    """Return whether candidate, an ancestor, or any entry is a link or junction."""
    current = candidate
    while True:
        if is_link_or_junction(current):
            return True
        if current == root or current.parent == current:
            break
        current = current.parent
    if not candidate.exists() or not candidate.is_dir():
        return False
    try:
        for entry in candidate.rglob("*"):
            if is_link_or_junction(entry):
                return True
    except OSError:
        return True
    return False


def consumer_skill_relative(relative: str) -> bool:
    """True for shaft-developer/** plus top-level L0/L1/L2 skill-index.json & cache/*.digest.json."""
    posix = relative.replace("\\", "/")
    if posix == "skill-index.json":
        return True
    if posix.startswith("cache/") and posix.endswith(".digest.json") and posix.count("/") == 1:
        return True
    if posix in CONSUMER_SKILL_EXCLUDED or not posix.startswith(CONSUMER_SKILL_PREFIX):
        return False
    name = posix.rsplit("/", 1)[-1]
    return name not in CONSUMER_SKILL_EXCLUDED


def shaft_skill_files(source: Path) -> tuple[str, ...]:
    """Discover the self-contained shaft-developer tree plus skill-index.json and cache/*.digest.json."""
    source = source.resolve()
    router = source / SHAFT_SKILLS_ROUTER
    if not router.is_dir():
        return ()
    found: list[str] = [
        relative for path in router.rglob("*")
        if path.is_file() and consumer_skill_relative(relative := path.relative_to(source).as_posix())
    ]
    skill_index = source / "skill-index.json"
    if skill_index.is_file():
        found.append("skill-index.json")
    cache_dir = source / "cache"
    if cache_dir.is_dir():
        for digest in cache_dir.glob("*.digest.json"):
            if digest.is_file():
                found.append(digest.relative_to(source).as_posix())
    return tuple(sorted(set(found)))


def latest_release_tag() -> str:
    """Resolve the latest GitHub Release tag without calling the tree API directly."""
    global _LATEST_RELEASE_TAG_CACHE
    if _LATEST_RELEASE_TAG_CACHE:
        return _LATEST_RELEASE_TAG_CACHE
    require_allowed_url(GITHUB_LATEST_RELEASE_URL)
    request = urllib.request.Request(
        GITHUB_LATEST_RELEASE_URL,
        headers={"User-Agent": "shaft-agentic-tools-installer"},
    )
    try:
        with urllib.request.urlopen(request, timeout=60) as response:  # nosec B310 - fixed https GitHub URL.
            final_url = str(response.geturl() or "")
    except (urllib.error.URLError, TimeoutError, ssl.SSLError) as exc:
        fail(f"Unable to resolve the latest SHAFT Engine release tag: {exc}", 4)
    marker = "/releases/tag/"
    if marker not in final_url:
        fail(f"Unexpected redirect URL while resolving latest SHAFT Engine release: {final_url}", 4)
    tag = urllib.parse.unquote(final_url.split(marker, 1)[1].split("?", 1)[0].strip("/"))
    if not tag:
        fail("Resolved an empty latest SHAFT Engine release tag.", 4)
    _LATEST_RELEASE_TAG_CACHE = tag
    return tag


def resolve_installer_ref() -> str:
    """Default to the pinned release tag; allow SHAFT_MCP_INSTALLER_REF=main for dev testing."""
    explicit = os.environ.get("SHAFT_MCP_INSTALLER_REF", "").strip()
    if explicit:
        return explicit
    release_tag = os.environ.get("SHAFT_MCP_RELEASE_TAG", "").strip()
    if release_tag:
        return release_tag
    if DEFAULT_INSTALLER_REF.strip():
        return DEFAULT_INSTALLER_REF.strip()
    return latest_release_tag()


def remote_shaft_skill_entries() -> tuple[tuple[str, str], ...]:
    """Discover the portable pack and each file's Git blob id. No file bodies."""
    ref = resolve_installer_ref()
    quoted_ref = urllib.parse.quote(ref, safe="")
    url = f"https://api.github.com/repos/AutomatestHQ/shaft/git/trees/{quoted_ref}?recursive=1"
    try:
        payload = json.loads(download_bytes(url).decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        fail(f"SHAFT skills manifest discovery returned invalid JSON: {exc}", 4)
    if payload.get("truncated"):
        fail("SHAFT skills manifest discovery was truncated by GitHub.", 4)
    tree_paths = tuple(sorted(
        (str(entry.get("path") or ""), str(entry.get("sha") or ""))
        for entry in payload.get("tree", ())
        if entry.get("type") == "blob" and str(entry.get("path") or "").startswith("shaft-skills/")
    ))
    files = tuple(
        (relative, sha)
        for path, sha in tree_paths
        if (relative := path.removeprefix("shaft-skills/")) and consumer_skill_relative(relative)
    )
    if f"{SHAFT_SKILLS_ROUTER}/SKILL.md" not in {relative for relative, _sha in files}:
        fail("SHAFT skills manifest did not contain the shaft-developer router.", 4)
    return files


def remote_shaft_skill_files() -> tuple[str, ...]:
    """Discover the current portable pack from GitHub's recursive tree."""
    return tuple(relative for relative, _sha in remote_shaft_skill_entries())


def _git_blob_sha1(path: Path) -> str | None:
    """Git blob id of a regular file. This is the identity the tree API publishes."""
    try:
        if not path.is_file() or path.is_symlink():
            return None
        payload = path.read_bytes()
    except OSError:
        return None
    digest = sha1()
    digest.update(f"blob {len(payload)}\0".encode("ascii"))
    digest.update(payload)
    return digest.hexdigest()


def _keep_installed_skill_file(destination: Path, relative: str, blob_sha: str) -> bool:
    """Keep a file only when it is the needed blob, or the host skills map."""
    if os.environ.get("SHAFT_MCP_INSTALLER_REFRESH"):
        return False
    if not destination.is_file() or destination.is_symlink():
        return False
    if relative == "README.md":
        try:
            head = destination.read_text(encoding="utf-8")[:40]
        except (OSError, UnicodeDecodeError):
            head = ""
        if head.startswith("# Agent skills map"):
            return True
    identity = blob_sha.strip().lower()
    if re.fullmatch(r"[0-9a-f]{40}", identity) is None:
        return False
    return _git_blob_sha1(destination) == identity


def local_shaft_skills_source() -> Path | None:
    """Find ``shaft-skills/`` from this script or from the process working directory.

    Bootstrap runs a temporary copy of this file. That copy's parents do not
    contain the checkout, so the working directory is searched as well.
    """
    seen: set[Path] = set()
    for root in (Path(__file__).resolve(), Path.cwd().resolve()):
        for parent in (root, *root.parents):
            if parent in seen:
                continue
            seen.add(parent)
            candidate = parent / SHAFT_SKILLS_DIRECTORY
            if is_shaft_skills_source(candidate):
                return candidate.resolve()
    return None


def _skip_skill_copy(source_file: Path, destination: Path, relative: str) -> bool:
    """Skip a byte-identical file, and never replace the host skills map."""
    if not destination.is_file() or destination.is_symlink():
        return False
    if relative == "README.md":
        try:
            head = destination.read_text(encoding="utf-8")[:40]
        except (OSError, UnicodeDecodeError):
            head = ""
        if head.startswith("# Agent skills map"):
            return True
    return filecmp.cmp(source_file, destination, shallow=False)


def _ensure_unlinked_destination(root: Path, relative: str) -> Path:
    """Fail before resolve or write when root or the relative path is linked."""
    # abspath does not follow links. resolve() would, so it must not run first.
    if Path(relative).is_absolute():
        fail(f"Refusing an unsafe destination path: {relative}", 4)
    current = Path(os.path.abspath(root))
    if is_link_or_junction(current):
        fail(f"Refusing to write SHAFT skills through a symlink or junction: {current}", 4)
    for part in Path(relative).parts:
        if part in {"", "."}:
            continue
        if part == "..":
            fail(f"Refusing an unsafe destination path: {relative}", 4)
        current = current / part
        if is_link_or_junction(current):
            fail(f"Refusing to write SHAFT skills through a symlink or junction: {current}", 4)
    return current


def _refuse_escaping_relative(relative: str, message: str) -> None:
    """Fail closed when a manifest path is absolute or climbs with '..'."""
    path = Path(relative)
    if path.is_absolute() or ".." in path.parts:
        fail(message, 4)


def _prune_stale_shaft_developer_files(target: Path, expected_relatives: set[str]) -> None:
    """Remove stale files inside target/shaft-developer, cache/*.digest.json, and legacy leftovers (#8337)."""
    remove_retired_shaft_skills(target)
    cache_dir = target / "cache"
    if not is_link_or_junction(cache_dir) and cache_dir.is_dir():
        for entry in sorted(cache_dir.glob("*.digest.json")):
            if not is_link_or_junction(entry) and entry.relative_to(target).as_posix() not in expected_relatives:
                entry.unlink(missing_ok=True)
        if not any(cache_dir.iterdir()):
            cache_dir.rmdir()
    router = _ensure_unlinked_destination(target, SHAFT_SKILLS_ROUTER)
    if not router.is_dir():
        return
    for entry in sorted(router.rglob("*"), reverse=True):
        if is_link_or_junction(entry):
            continue
        rel = entry.relative_to(target).as_posix()
        if entry.is_file() and rel not in expected_relatives:
            entry.unlink(missing_ok=True)
        elif entry.is_dir() and not any(entry.iterdir()):
            entry.rmdir()


def copy_shaft_skills(source: Path, target: Path) -> Path:
    source = source.resolve()
    target = _ensure_unlinked_destination(target, "")
    if source == target:
        return target
    target.mkdir(parents=True, exist_ok=True)
    relatives = shaft_skill_files(source)
    for relative in relatives:
        destination = _ensure_unlinked_destination(target, relative)
        source_file = source / relative
        if _skip_skill_copy(source_file, destination, relative):
            continue
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination = _ensure_unlinked_destination(target, relative)
        _atomic_copy_skill_file(source_file, destination)
    _prune_stale_shaft_developer_files(target, set(relatives))
    return target


def _atomic_copy_skill_file(source_file: Path, destination: Path) -> None:
    """Write skill bytes via a temp file in the destination directory, then replace."""
    fd, temporary_name = tempfile.mkstemp(
        prefix=f".{destination.name}.", suffix=".tmp", dir=destination.parent)
    temporary = Path(temporary_name)
    try:
        with os.fdopen(fd, "wb") as output:
            output.write(source_file.read_bytes())
        os.chmod(temporary, source_file.stat().st_mode & 0o777)
        os.replace(temporary, destination)
    finally:
        temporary.unlink(missing_ok=True)


def shaft_skills_raw_file_url(relative: str) -> str:
    ref = resolve_installer_ref()
    quoted_ref = urllib.parse.quote(ref, safe="/")
    quoted_relative = urllib.parse.quote(relative, safe="/")
    return f"https://raw.githubusercontent.com/AutomatestHQ/shaft/{quoted_ref}/{SHAFT_SKILLS_DIRECTORY}/{quoted_relative}"


def shaft_agent_validation_raw_file_url(relative: str) -> str:
    ref = resolve_installer_ref()
    quoted_ref = urllib.parse.quote(ref, safe="/")
    quoted_relative = urllib.parse.quote(relative, safe="/")
    return f"https://raw.githubusercontent.com/AutomatestHQ/shaft/{quoted_ref}/{quoted_relative}"


def download_shaft_skills_files(target: Path) -> Path:
    target = _ensure_unlinked_destination(target, "")
    target.mkdir(parents=True, exist_ok=True)
    entries = remote_shaft_skill_entries()
    expected_relatives: set[str] = set()
    for relative, blob_sha in entries:
        if not consumer_skill_relative(relative):
            continue
        expected_relatives.add(relative)
        _refuse_escaping_relative(relative, f"SHAFT skills manifest contains an unsafe path: {relative}")
        destination = _ensure_unlinked_destination(target, relative)
        if _keep_installed_skill_file(destination, relative, blob_sha):
            continue
        download_file(
            shaft_skills_raw_file_url(relative),
            destination,
            f"SHAFT skills {relative}",
            show_progress=False,
        )
    _prune_stale_shaft_developer_files(target, expected_relatives)
    if not is_shaft_skills_source(target):
        fail("SHAFT skills package did not contain the expected skill files.", 4)
    return target


def has_agent_guidance_scaffold(target: Path) -> bool:
    """Return whether the project already carries the AGENTS.md guidance scaffold."""
    # The suite checks project conventions that exist only after that scaffold
    # is adopted. Installing it into an unrelated project makes the validator
    # crash on files it has no reason to expect.
    return (target / AGENT_GUIDANCE_SCAFFOLD_MARKER).is_file()


def download_agent_validation_script_files(target: Path) -> Path:
    target = _ensure_unlinked_destination(target, "")
    target.mkdir(parents=True, exist_ok=True)
    for relative in AGENT_VALIDATION_SCRIPT_FILES:
        _refuse_escaping_relative(
            relative, f"Agent validation script manifest contains an unsafe path: {relative}")
        destination = _ensure_unlinked_destination(target, relative)
        download_file(
            shaft_agent_validation_raw_file_url(relative),
            destination,
            f"Agent validation script {relative.split('/')[-1]}",
            show_progress=False,
        )
    for relative in RETIRED_AGENT_VALIDATION_SCRIPT_FILES:
        _refuse_escaping_relative(relative, f"Retired agent validation path escapes target: {relative}")
        retired = _ensure_unlinked_destination(target, relative)
        retired.unlink(missing_ok=True)
    # Verify the main entry point was downloaded
    main_script = target / "scripts" / "ci" / "validate_agent_setup.py"
    if not main_script.is_file():
        fail("Agent validation script did not download correctly.", 4)
    return target / "scripts" / "ci"


def is_link_or_junction(path: Path) -> bool:
    """Whether a path can redirect native skill installation outside the project."""
    try:
        if path.is_symlink():
            return True
        if os.name != "nt":
            return False
        attributes = getattr(os.lstat(path), "st_file_attributes", 0)
        return bool(attributes & getattr(stat, "FILE_ATTRIBUTE_REPARSE_POINT", 0x0400))
    except FileNotFoundError:
        return False
    except OSError:
        return True


def native_skill_target(current_directory: Path, directory: str) -> Path:
    """Return an unlinked native skill path without resolving any native component."""
    target = Path(os.path.abspath(current_directory))
    for component in Path(directory).parts:
        target /= component
        if is_link_or_junction(target):
            fail(f"Refusing linked native skill path: {target}", 4)
    return target


def resolve_install_scope(explicit_scope: str | None = None) -> str:
    """Resolve active skill scope ('project', 'user', or 'both') from CLI or CHAOS_ENGINE_SCOPE."""
    candidate = (explicit_scope or os.environ.get("CHAOS_ENGINE_SCOPE") or "").strip().lower()
    if candidate in {"user", "project", "both"}:
        return candidate
    return "project"


_AUTO_DETECT_USER_SKILL_ROOTS: tuple[tuple[tuple[str, ...], tuple[str, ...]], ...] = (
    ((".claude",), (".claude", "skills")),
    ((".config", "opencode"), (".config", "opencode", "skills")),
    ((".gemini",), (".gemini", "skills")),
    ((".gemini", "config"), (".gemini", "config", "skills")),
    ((".cursor",), (".cursor", "skills")),
    ((".codex",), (".codex", "skills")),
    ((".copilot",), (".copilot", "skills")),
    ((".grok",), (".grok", "skills")),
)


def _gemini_home_root(user_home: Path) -> Path:
    gem = os.environ.get("GEMINI_HOME", "").strip()
    return Path(gem).expanduser() if gem else (user_home / ".gemini")


def _is_unlinked_dir(root: Path, parts: tuple[str, ...]) -> bool:
    current = root
    for part in parts:
        current = current / part
        if is_link_or_junction(current):
            return False
    return current.is_dir()


def _user_host_skill_roots(host_id: str, user_home: Path) -> list[Path]:
    if host_id in {"claude", "claude-desktop"}:
        return [user_home / ".claude" / "skills"]
    if host_id == "opencode":
        return [user_home / ".config" / "opencode" / "skills"]
    if host_id == "cursor":
        return [user_home / ".cursor" / "skills"]
    if host_id == "gemini":
        return [_gemini_home_root(user_home) / "skills"]
    if host_id == "antigravity":
        gem_root = _gemini_home_root(user_home)
        roots = [gem_root / "skills"]
        gem_config = gem_root / "config"
        if gem_config.is_dir() and not is_link_or_junction(gem_config):
            roots.append(gem_config / "skills")
        roots.append(user_home / ".agents" / "skills")
        return roots
    if host_id in {"copilot", "copilot-intellij"}:
        cop = os.environ.get("COPILOT_HOME", "").strip()
        return [(Path(cop).expanduser() if cop else (user_home / ".copilot")) / "skills"]
    if host_id == "grok":
        grk = os.environ.get("GROK_HOME", "").strip()
        return [(Path(grk).expanduser() if grk else (user_home / ".grok")) / "skills"]
    return [user_home / ".agents" / "skills"]


def _user_host_skill_root(host_id: str, user_home: Path) -> Path:
    return _user_host_skill_roots(host_id, user_home)[0]


def _default_user_skill_candidates(user_home: Path) -> list[Path]:
    candidates = [user_home / ".agents" / "skills"]
    for marker_parts, target_parts in _AUTO_DETECT_USER_SKILL_ROOTS:
        if _is_unlinked_dir(user_home, marker_parts):
            candidates.append(user_home.joinpath(*target_parts))
    return candidates


def _parse_user_host_env(raw_hosts: str) -> list[str]:
    tokens = [tok for part in raw_hosts.split(",") if (tok := (normalize_client(part) or "").lower())]
    expanded: list[str] = []
    for item in tokens:
        if item == "all" or item in TARGETS:
            expanded.extend(expand_client_selector(item))
        else:
            expanded.append(item)
    return list(dict.fromkeys(expanded))


def _iter_requested_clients(client: str | list[str] | tuple[str, ...] | None) -> list[str]:
    if client is None:
        return []
    if isinstance(client, (list, tuple)):
        items: list[str] = []
        for entry in client:
            items.extend(expand_client_selector(str(entry)))
        return list(dict.fromkeys(items))
    return expand_client_selector(str(client))


def user_skill_targets(client: str | list[str] | tuple[str, ...] | None) -> list[Path]:
    """Return user-home skill directories so global CHAOS_ENGINE_SCOPE=user installs never pollute repos."""
    user_home = Path(os.path.abspath(home()))
    client_ids = _iter_requested_clients(client)
    if client_ids:
        candidates = [root for cid in client_ids for root in _user_host_skill_roots(cid, user_home)]
    else:
        raw_hosts = (
            os.environ.get("CHAOS_ENGINE_USER_HOSTS")
            or os.environ.get("CHAOS_ENGINE_HOST")
            or ""
        )
        host_ids = _parse_user_host_env(raw_hosts)
        if host_ids:
            candidates = [root for hid in host_ids for root in _user_host_skill_roots(hid, user_home)]
        else:
            candidates = _default_user_skill_candidates(user_home)
    unique: list[Path] = []
    for path in candidates:
        abs_path = Path(os.path.abspath(path))
        if abs_path.is_relative_to(user_home):
            rel = abs_path.relative_to(user_home)
            checked = native_skill_target(user_home, rel.as_posix())
        else:
            if is_link_or_junction(abs_path.parent):
                fail(f"Refusing linked native skill path: {abs_path.parent}", 4)
            checked = native_skill_target(abs_path.parent, abs_path.name)
        if checked not in unique:
            unique.append(checked)
    return unique


def shaft_skills_targets(
    current_directory: Path,
    client: str | list[str] | tuple[str, ...] | None,
    *,
    scope: str | None = None,
) -> list[Path]:
    effective_scope = resolve_install_scope(scope)
    targets: list[Path] = []
    if effective_scope in {"user", "both"}:
        targets.extend(user_skill_targets(client))
    if effective_scope in {"project", "both"}:
        client_ids = _iter_requested_clients(client)
        if client_ids:
            dir_list: list[str] = []
            for cid in client_ids:
                for directory in SHAFT_SKILLS_NATIVE_DIRECTORIES.get(cid, ()):
                    if directory not in dir_list:
                        dir_list.append(directory)
            directories = tuple(dir_list)
        else:
            directories = SHAFT_SKILLS_ALL_NATIVE_DIRECTORIES
        for directory in directories:
            proj_target = native_skill_target(current_directory, directory)
            if proj_target not in targets:
                targets.append(proj_target)
    return targets


def cleanup_owned_retired_skills(current_directory: Path) -> None:
    """Delete owned retired skill directories under every legacy root."""
    # A linked root is skipped so cleanup cannot follow a symlink out of the project.
    for relative in LEGACY_SKILL_CLEANUP_ROOTS:
        root = Path(os.path.abspath(current_directory))
        linked = False
        for component in Path(relative).parts:
            root /= component
            if is_link_or_junction(root):
                linked = True
                break
        if linked or not root.is_dir():
            continue
        remove_retired_shaft_skills(root)


def install_shaft_skills(
    current_directory: Path,
    root: Path,
    client: str | list[str] | tuple[str, ...] | None = None,
    *,
    scope: str | None = None,
) -> list[Path]:
    effective_scope = resolve_install_scope(scope)
    targets = shaft_skills_targets(current_directory, client, scope=effective_scope)
    if effective_scope in {"project", "both"}:
        cleanup_owned_retired_skills(current_directory)
    source = local_shaft_skills_source()
    if source is not None:
        installed = [copy_shaft_skills(source, target) for target in targets]
    else:
        downloaded = download_shaft_skills_files(targets[0])
        installed = [downloaded, *(copy_shaft_skills(downloaded, target) for target in targets[1:])]
    if effective_scope in {"project", "both"}:
        prune_retired_skill_copies(current_directory, installed[0])
    return installed


def _same_tree(left: Path, right: Path) -> bool:
    """Whether two skill directories hold byte-identical files (no links followed)."""
    if left.is_symlink() or right.is_symlink() or not left.is_dir() or not right.is_dir():
        return False
    left_files = sorted(p.relative_to(left).as_posix() for p in left.rglob("*") if p.is_file())
    right_files = sorted(p.relative_to(right).as_posix() for p in right.rglob("*") if p.is_file())
    if left_files != right_files or any(p.is_symlink() for p in left.rglob("*")):
        return False
    return all(filecmp.cmp(left / name, right / name, shallow=False) for name in left_files)


def prune_retired_skill_copies(current_directory: Path, canonical: Path) -> list[Path]:
    """Remove pack copies left in retired native roots (#6817).

    Only a skill directory whose files are byte-identical to the canonical copy just installed
    is removed, so user-owned or locally edited skills in those roots stay untouched."""
    removed: list[Path] = []
    for directory in RETIRED_SHAFT_SKILLS_NATIVE_DIRECTORIES:
        retired_root = Path(os.path.abspath(current_directory)) / directory
        if is_link_or_junction(retired_root) or not retired_root.is_dir():
            continue
        for skill in sorted(retired_root.iterdir()):
            if _same_tree(skill, canonical / skill.name):
                shutil.rmtree(skill)
                removed.append(skill)
        if not any(retired_root.iterdir()):
            retired_root.rmdir()
    for path in removed:
        log(f"Removed duplicate SHAFT skill copy {path} (canonical copy: {canonical}).")
    return removed


def should_install_shaft_skills(args: argparse.Namespace, current_directory: Path) -> bool:
    return args.install_shaft_skills


def java_argfile_quote(value: str) -> str:
    return '"' + value.replace("\\", "/").replace('"', '\\"') + '"'


def write_launcher_args(jar: Path, dependencies: list[Path], appcds_archive: Path | None = None) -> Path:
    args_file = jar.parent / "shaft-mcp.args"
    runtime_root = application_data_root() / "work"
    runtime_root.mkdir(parents=True, exist_ok=True)
    classpath = os.pathsep.join(str(path.resolve()) for path in [jar, *dependencies])
    # Never pin -Duser.dir or the workspace root here: agent clients (Claude Code, Codex,
    # Copilot CLI) launch stdio MCP servers from the user's open project, and that launch
    # directory must become the MCP workspace so generated tests land in the real project.
    # The fallback property only kicks in when the launch directory is unusable (protected
    # system paths, the bare user home) - e.g. Claude Desktop.
    entries = [
        java_argfile_quote("-Dlogback.statusListenerClass=ch.qos.logback.core.status.NopStatusListener"),
        java_argfile_quote(f"-D{FALLBACK_WORKSPACE_SYSTEM_PROPERTY}={runtime_root}"),
    ]
    if appcds_archive is not None and appcds_archive.is_file():
        entries.extend([
            "-XX:+IgnoreUnrecognizedVMOptions",
            "-XX:+UseCompactObjectHeaders",
            java_argfile_quote(f"-XX:SharedArchiveFile={appcds_archive.resolve()}"),
        ])
    entries.extend([
        "-cp",
        java_argfile_quote(classpath),
        MAIN_CLASS,
    ])
    content = "\n".join(entries) + "\n"
    temporary = args_file.with_name(f".{args_file.name}.{os.getpid()}.tmp")
    temporary.write_text(content, encoding="utf-8", newline="\n")
    os.replace(temporary, args_file)
    return args_file.resolve()


def write_text_with_replace(path: Path, content: str) -> None:
    temporary = path.with_name(f".{path.name}.{os.getpid()}.tmp")
    temporary.write_text(content, encoding="utf-8", newline="\n")
    os.replace(temporary, path)


def _version_key(name: str) -> tuple[int, ...]:
    return tuple(int(part) for part in re.findall(r"\d+", name))


def host_config_texts() -> str:
    """Concatenated text of every known MCP host configuration, to spot versions still in use."""
    texts = []
    for client in TARGETS:
        try:
            path = host_config_path(client)
            if path is not None and path.is_file():
                texts.append(path.read_text(encoding="utf-8", errors="replace"))
        except (InstallError, OSError, ValueError):
            continue
    return "\n".join(texts)


def prune_old_versions(versions_dir: Path, protected: set[str], keep: int, referenced_text: str,
                       *, dry_run: bool = False) -> list[Path]:
    """Remove installed versions beyond the newest ``keep`` (#6820).

    Never removes a protected version (current and the rollback one), a version a host config
    still points at, or a linked directory; ``keep <= 0`` keeps everything."""
    if keep <= 0 or not versions_dir.is_dir() or is_link_or_junction(versions_dir):
        return []
    candidates = sorted((p for p in versions_dir.iterdir() if p.is_dir() and not is_link_or_junction(p)),
                        key=lambda p: _version_key(p.name), reverse=True)
    kept = 0
    removed: list[Path] = []
    for version_dir in candidates:
        if version_dir.name in protected or kept < keep:
            kept += 1
            continue
        if str(version_dir) in referenced_text or f"/{version_dir.name}/" in referenced_text.replace("\\", "/"):
            log(f"Kept {version_dir}: a host configuration still points at it (repair host-config to repoint).")
            continue
        if not dry_run:
            shutil.rmtree(version_dir)
        removed.append(version_dir)
    return removed


def prune_installed_versions(version: str | None, keep: int) -> list[Path]:
    previous = {}
    try:
        previous = json.loads(previous_receipt_path().read_text(encoding="utf-8"))
    except (OSError, ValueError):
        previous = {}
    protected = {name for name in (version, str(previous.get("version") or ""),
                                   str((read_receipt() or {}).get("version") or "")) if name}
    referenced = host_config_texts()
    removed = []
    for root_dir in (application_data_root(), shaft_cli_application_data_root()):
        removed += prune_old_versions(root_dir / "versions", protected, keep, referenced)
    for path in removed:
        log(f"Pruned old installed version {path}.")
    return removed


def _launcher_alias_body(wrapper: Path) -> tuple[str, str]:
    """Return ``(filename, script)`` for the ``shaft`` alias of a shaft-cli launcher."""
    if system_name() == "Windows":
        return "shaft.cmd", f'@echo off\r\n@"{wrapper}" %*\r\n'
    return "shaft", f'#!/usr/bin/env sh\nexec "{wrapper}" "$@"\n'


def write_shaft_alias(wrapper: Path) -> Path:
    """Write ``shaft`` (Unix) or ``shaft.cmd`` (Windows) beside the shaft-cli launcher."""
    name, content = _launcher_alias_body(wrapper)
    alias = wrapper.with_name(name)
    if is_link_or_junction(alias):
        log(f"Left existing linked {alias} untouched.")
        return alias
    write_text_with_replace(alias, content)
    if system_name() != "Windows":
        alias.chmod(alias.stat().st_mode | 0o111)
    return alias.resolve()


def _install_unix_path_shim(bin_directory: Path, name: str, wrapper: Path) -> Path | None:
    shim = bin_directory / name
    if is_link_or_junction(shim):
        log(f"Left existing linked {shim} untouched.")
        return None
    write_text_with_replace(shim, f'#!/usr/bin/env sh\nexec "{wrapper}" "$@"\n')
    shim.chmod(shim.stat().st_mode | 0o111)
    return shim


def install_shaft_cli_shim(wrapper: Path) -> Path | None:
    """Put ``shaft-cli`` and the ``shaft`` alias on PATH (Unix) or beside the launcher (Windows)."""
    alias = write_shaft_alias(wrapper)
    if system_name() == "Windows":
        return alias
    bin_directory = home() / ".local" / "bin"
    bin_directory.mkdir(parents=True, exist_ok=True)
    shim = _install_unix_path_shim(bin_directory, "shaft-cli", wrapper)
    _install_unix_path_shim(bin_directory, "shaft", wrapper)
    if shim is not None and str(bin_directory) not in os.environ.get("PATH", "").split(os.pathsep):
        log(f"Add {bin_directory} to PATH to run shaft-cli from any shell.")
    return shim


def maybe_install_validation_scripts(args: argparse.Namespace, current_directory: Path) -> Path | None:
    """SHAFT's own guidance validators are opt-in and never land beside a ChaosEngine overlay (#6818)."""
    if not getattr(args, "install_validation_scripts", False):
        log("Skipped agent validation scripts (opt in with --install-validation-scripts).")
        return None
    if (current_directory / ".chaos-engine").is_dir():
        log("Skipped agent validation scripts: this project uses the ChaosEngine overlay; a partial "
            "chaos-engine/ copy would break its doctor (#6818).")
        return None
    if not has_agent_guidance_scaffold(current_directory):
        log(f"Skipped agent validation scripts: no {AGENT_GUIDANCE_SCAFFOLD_MARKER} guidance "
            f"scaffold found in {current_directory}.")
        return None
    log("Fetching agent validation script files...")
    return download_agent_validation_script_files(current_directory)


def configured_hosts_note(client: str | None, java: Path | None, args_file: Path | None) -> str:
    """Say which host got shaft-mcp and give everyone else a paste-ready stdio definition (#6819)."""
    definition = {SERVER_NAME: {"command": str(java), "args": [f"@{args_file}"]}}
    return (f"Configured MCP hosts: {client}. Other assistants are not configured; their stdio "
            f"definition is: {json.dumps(definition)}")


def print_dry_run_plan(args: argparse.Namespace) -> None:
    plan = {
        "brand": BRAND_NAME,
        "dryRun": True,
        "installMcp": bool(args.install_mcp),
        "client": args.client,
        "installShaftCli": bool(args.install_shaft_cli),
        "installShaftSkills": bool(getattr(args, "install_shaft_skills", False)),
        "version": args.version,
        "userGuide": GUIDE_URL,
    }
    if args.json:
        print(json.dumps(plan, separators=(",", ":")))
    elif not _is_quiet(args):
        print(f"{BRAND_NAME} dry-run plan:")
        for key, value in plan.items():
            print(f"  {key}: {value}")


def install_result(args: argparse.Namespace, version: str | None, java: Path | None, args_file: Path | None,
                   skills_installed: bool, skills_path: Path, skills_paths: list[Path],
                   validation_script_dir: Path | None, shaft_cli_launcher: Path | None) -> dict[str, Any]:
    if args.install_mcp:
        result = {
            "client": args.client,
            "server": SERVER_NAME,
            "version": version,
            "command": str(java),
            "args": [f"@{args_file}"],
            "mavenLocalRepository": str(maven_local_repository()),
            "userGuide": USER_GUIDE_URL,
            "shaftSkills": {
                "installed": skills_installed,
                "path": str(skills_path),
                "paths": [str(path) for path in skills_paths],
            },
        }
        if validation_script_dir:
            result["agentValidationScript"] = {
                "installed": True,
                "path": str(validation_script_dir),
            }
        if shaft_cli_launcher:
            result["shaftCli"] = {
                "installed": True,
                "launcher": str(shaft_cli_launcher),
            }
    else:
        components = {}
        if args.install_shaft_skills:
            components["shaftSkills"] = {
                "installed": skills_installed,
                "path": str(skills_path),
                "paths": [str(path) for path in skills_paths],
            }
        if validation_script_dir:
            components["agentValidationScript"] = {
                "installed": True,
                "path": str(validation_script_dir),
            }
        if shaft_cli_launcher:
            components["shaftCli"] = {"installed": True, "launcher": str(shaft_cli_launcher)}
        result = {"components": components}
    return result


def format_install_summary_card(
    args: argparse.Namespace,
    *,
    version: str | None,
    skills_installed: bool,
    skills_paths: list[Path],
    shaft_cli_launcher: Path | None,
    receipt: dict[str, Any],
    receipt_file: Path,
    elapsed: str = "00:00",
    stream: Any = None,
) -> list[str]:
    target = sys.stderr if stream is None else stream
    caps = detect_terminal_capabilities(target)
    width = caps["width"]
    budget = max(24, width - 1)
    color = caps["color"]
    unicode_ok = caps["unicode"]
    dim = "\x1b[2m" if color else ""
    ok = "\x1b[38;2;34;197;94m" if color else ""
    warn = "\x1b[38;2;234;179;8m" if color else ""
    reset = _ANSI_RESET if color else ""
    components = receipt.get("components") or {}
    total = len(components)
    healthy = sum(1 for item in components.values() if isinstance(item, dict) and item.get("status") == "healthy")
    all_ok = (total == 0) or (healthy == total)
    sep = " · " if unicode_ok else " - "
    glyph = ("✓" if unicode_ok else "+") if all_ok else ("!" if unicode_ok else "!")
    tone = ok if all_ok else warn
    ratio = f"{healthy}/{total}" if total else "healthy"
    headline = f"  {tone}{glyph} Installed in {elapsed}{sep}Doctor {ratio}{reset}"
    if not all_ok:
        headline = f"  {tone}{glyph} Installed in {elapsed}{sep}Doctor {ratio} ({total - healthy} needs attention){reset}"

    lines: list[str] = ["", _fit_visible_line(headline, budget)]
    lines.extend(_component_summary_lines(components, width=width, color=color, unicode=unicode_ok))
    dot = "●" if unicode_ok else "*"
    if args.install_mcp and args.client:
        lines.append(_fit_visible_line(f"  {dim}{'Hosts':<10}{reset}  {ok}{dot}{reset} {args.client} (active)", budget))
    if skills_installed and skills_paths:
        rendered_skills = ", ".join(_shorten_home(p) for p in skills_paths)
        lines.append(_fit_visible_line(f"  {dim}{'Skills':<10}{reset}  {rendered_skills}", budget))
    lines.append(_fit_visible_line(f"  {dim}{'Receipt':<10}{reset}  {_shorten_home(receipt_file)}", budget))
    lines.append(_fit_visible_line(f"  {dim}{'Guide':<10}{reset}  {GUIDE_URL}", budget))
    lines.append("")
    lines.append(f"  {dim}Next{reset}")
    step1 = activation_hint(args.client) if (args.install_mcp and args.client) else (
        f"Run {_shorten_home(shaft_cli_launcher)} --help to explore SHAFT tools"
        if shaft_cli_launcher else "Open your AI coding host to use shaft-developer skills"
    )
    lines.append(_fit_visible_line(f"    1. {step1}", budget))
    lines.append(_fit_visible_line("    2. Run python3 scripts/mcp/install_shaft_agentic_tools.py doctor anytime", budget))
    return lines


def print_install_summary(args: argparse.Namespace, result: dict[str, Any], version: str | None,
                          java: Path | None, args_file: Path | None, skills_installed: bool, skills_path: Path,
                          validation_script_dir: Path | None, shaft_cli_launcher: Path | None,
                          receipt: dict[str, Any], receipt_file: Path,
                          *, elapsed: str = "00:00", skills_paths: list[Path] | None = None) -> None:
    del java, args_file, validation_script_dir
    if args.json:
        print(json.dumps(result, separators=(",", ":")))
        return
    if _is_quiet(args):
        return
    resolved_skills = skills_paths if skills_paths is not None else ([skills_path] if skills_installed else [])
    for line in format_install_summary_card(
        args,
        version=version,
        skills_installed=skills_installed,
        skills_paths=resolved_skills,
        shaft_cli_launcher=shaft_cli_launcher,
        receipt=receipt,
        receipt_file=receipt_file,
        elapsed=elapsed,
        stream=sys.stderr,
    ):
        print(line, file=sys.stderr)


def write_shaft_cli_launcher(java: Path, jar: Path, appcds_archive: Path | None = None) -> Path:
    """
    Writes shaft-cli.args (a Java @argfile, resolved the same way agent clients resolve
    shaft-mcp.args) plus a directly runnable wrapper script next to the jar, so both a
    future programmatic launcher and a human at a terminal have a stable entry point.
    """
    args_file = jar.parent / "shaft-cli.args"
    args_entries: list[str] = [
        "-Xshare:auto",
        "-XX:TieredStopAtLevel=1",
    ]
    if appcds_archive is not None and appcds_archive.is_file():
        args_entries.extend([
            "-XX:+IgnoreUnrecognizedVMOptions",
            "-XX:+UseCompactObjectHeaders",
            java_argfile_quote(f"-XX:SharedArchiveFile={appcds_archive.resolve()}"),
        ])
    args_entries.extend(["-jar", java_argfile_quote(str(jar.resolve()))])
    args_content = "\n".join(args_entries) + "\n"
    write_text_with_replace(args_file, args_content)

    java_path = str(java.resolve())
    args_path = str(args_file.resolve())
    if system_name() == "Windows":
        wrapper = jar.parent / "shaft-cli.cmd"
        wrapper_content = f'@echo off\r\n"{java_path}" @"{args_path}" %*\r\n'
    else:
        wrapper = jar.parent / "shaft-cli"
        wrapper_content = f'#!/usr/bin/env sh\nexec "{java_path}" @"{args_path}" "$@"\n'
    write_text_with_replace(wrapper, wrapper_content)
    if system_name() != "Windows":
        wrapper.chmod(wrapper.stat().st_mode | 0o111)
    write_shaft_alias(wrapper.resolve())
    return wrapper.resolve()


def read_lines(stream: Any, target: queue.Queue[str], sink: list[str] | None = None) -> None:
    try:
        for line in iter(stream.readline, ""):
            text = line.rstrip("\r\n")
            if sink is not None:
                sink.append(text)
            else:
                target.put(text)
    finally:
        try:
            stream.close()
        except Exception:
            debug("ignored close of dead probe pipe")


def await_probe_response(lines: queue.Queue[str], process: subprocess.Popen[str], request_id: int, stderr: list[str]) -> dict[str, Any]:
    deadline = time.monotonic() + 45
    while time.monotonic() < deadline:
        try:
            line = lines.get(timeout=0.1)
        except queue.Empty:
            if process.poll() is not None:
                detail = "\n".join(stderr[-20:]).strip()
                suffix = f" stderr:\n{detail}" if detail else ""
                fail(f"shaft-mcp exited before completing the installer probe.{suffix}", 4)
            continue
        if not line.strip():
            continue
        try:
            response = json.loads(line)
        except json.JSONDecodeError:
            debug(f"Ignoring non-JSON probe stdout: {line}")
            continue
        if response.get("id") == request_id:
            if "error" in response:
                fail(f"shaft-mcp installer probe failed: {json.dumps(response['error'], separators=(',', ':'))}", 4)
            return response
    fail("Timed out while probing the installed shaft-mcp launcher.", 4)


def probe_stdio(java: Path, args_file: Path) -> None:
    process = subprocess.Popen(  # nosec B603 - java and args file are installer-resolved
        [str(java), f"@{args_file}"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        encoding="utf-8",
        errors="replace",
        bufsize=1,
    )
    lines: queue.Queue[str] = queue.Queue()
    stderr: list[str] = []
    if process.stdout is None or process.stderr is None or process.stdin is None:
        fail("shaft-mcp probe process did not expose stdio pipes.", 4)
    stdout_thread = threading.Thread(target=read_lines, args=(process.stdout, lines), daemon=True)
    stderr_thread = threading.Thread(target=read_lines, args=(process.stderr, queue.Queue(), stderr), daemon=True)
    stdout_thread.start()
    stderr_thread.start()
    try:
        initialize = {
            "jsonrpc": "2.0",
            "id": 1,
            "method": "initialize",
            "params": {
                "protocolVersion": "2025-03-26",
                "capabilities": {},
                "clientInfo": {"name": "shaft-mcp-installer", "version": "1.0"},
            },
        }
        process.stdin.write(json.dumps(initialize, separators=(",", ":")) + "\n")
        process.stdin.flush()
        response = await_probe_response(lines, process, 1, stderr)
        server_info = response.get("result", {}).get("serverInfo", {})
        if server_info.get("name") != SERVER_NAME:
            fail("Installed JAR returned an unexpected MCP server identity.", 4)

        process.stdin.write('{"jsonrpc":"2.0","method":"notifications/initialized","params":{}}\n')
        process.stdin.write('{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}\n')
        process.stdin.flush()
        tools_response = await_probe_response(lines, process, 2, stderr)
        tools = tools_response.get("result", {}).get("tools")
        if not isinstance(tools, list) or not tools:
            fail("Installed JAR returned no MCP tools.", 4)
    finally:
        if process.poll() is None:
            process.kill()
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                debug("killed process may already be gone")


def command_path(name: str) -> Path | None:
    found = shutil.which(name)
    return Path(found).resolve() if found else None


def require_command(name: str, display_name: str) -> Path:
    found = command_path(name)
    if not found:
        fail(f"{display_name} is not installed or its command is unavailable.", 3)
    return found


def run_checked(command: list[str], message: str, allow_failure: bool = False) -> subprocess.CompletedProcess[str]:
    try:
        result = subprocess.run(  # nosec B603 - command is a list of installer-resolved binaries
            command, text=True, capture_output=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        if allow_failure:
            return subprocess.CompletedProcess(command, 1, "", str(exc))
        fail(f"{message} {exc}", 5)
    if result.returncode != 0 and not allow_failure:
        detail = (result.stdout + result.stderr).strip()
        fail(f"{message} {detail}".strip(), 5)
    return result


def claude_desktop_config_path(name: str, user_home: Path) -> Path:
    """Claude Desktop config. Linux uses the XDG path instead of failing closed."""
    if name == "Windows":
        appdata = os.environ.get("APPDATA")
        if not appdata:
            fail("APPDATA is unavailable.", 3)
        return Path(appdata) / "Claude" / "claude_desktop_config.json"
    if name == "Darwin":
        return user_home / "Library" / "Application Support" / "Claude" / "claude_desktop_config.json"
    config_home = Path(os.environ.get("XDG_CONFIG_HOME") or user_home / ".config")
    return config_home / "Claude" / "claude_desktop_config.json"


def copilot_intellij_config_path(name: str, user_home: Path) -> Path:
    """Configure the GitHub Copilot IntelliJ MCP path, including macOS Application Support."""
    if name == "Windows":
        local_app_data = os.environ.get("LOCALAPPDATA")
        if not local_app_data:
            fail("LOCALAPPDATA is unavailable.", 3)
        return Path(local_app_data) / "github-copilot" / "intellij" / "mcp.json"
    if name == "Darwin":
        return user_home / "Library" / "Application Support" / "github-copilot" / "intellij" / "mcp.json"
    config_home = Path(os.environ.get("XDG_CONFIG_HOME") or user_home / ".config")
    return config_home / "github-copilot" / "intellij" / "mcp.json"


def _vscode_user_dir(name: str, user_home: Path) -> Path:
    if name == "Windows":
        appdata = os.environ.get("APPDATA")
        if not appdata:
            fail("APPDATA is unavailable.", 3)
        return Path(appdata) / "Code" / "User"
    if name == "Darwin":
        return user_home / "Library" / "Application Support" / "Code" / "User"
    config_home = Path(os.environ.get("XDG_CONFIG_HOME") or user_home / ".config")
    return config_home / "Code" / "User"


def cline_config_path(name: str, user_home: Path) -> Path:
    return (
        _vscode_user_dir(name, user_home)
        / "globalStorage"
        / "saoudrizwan.claude-dev"
        / "settings"
        / "cline_mcp_settings.json"
    )


_DEFAULT_USER_HOME_CONFIG_RELATIVES = {
    "claude": (".claude.json",),
    "antigravity": (".gemini", "config", "mcp_config.json"),
    "gemini": (".gemini", "settings.json"),
    "cursor": (".cursor", "mcp.json"),
}

_DEFAULT_CWD_CONFIG_RELATIVES = {
    "vscode": (".vscode", "mcp.json"),
    "opencode": ("opencode.json",),
    "roo": (".roo", "mcp.json"),
    "junie": (".junie", "mcp", "mcp.json"),
    "kiro": (".kiro", "settings", "mcp.json"),
}


def _env_home_config(env_var: str, fallback_dir: str, filename: str, user_home: Path) -> Path:
    return Path(os.environ.get(env_var) or (user_home / fallback_dir)) / filename


def _user_config_path(client: str, user_home: Path) -> Path | None:
    env_backed = {
        "codex": ("CODEX_HOME", ".codex", "config.toml"),
        "copilot": ("COPILOT_HOME", ".copilot", "mcp-config.json"),
        "grok": ("GROK_HOME", ".grok", "config.toml"),
        "windsurf": ("WINDSURF_HOME", ".codeium/windsurf", "mcp_config.json"),
    }
    if client in env_backed:
        env_var, fallback_dir, filename = env_backed[client]
        return _env_home_config(env_var, fallback_dir, filename, user_home)
    if client in _DEFAULT_USER_HOME_CONFIG_RELATIVES:
        return user_home.joinpath(*_DEFAULT_USER_HOME_CONFIG_RELATIVES[client])
    if client in _DEFAULT_CWD_CONFIG_RELATIVES:
        return Path.cwd().resolve().joinpath(*_DEFAULT_CWD_CONFIG_RELATIVES[client])
    return None


def configuration_path(client: str) -> Path:
    name = system_name()
    user_home = home()
    if client == "claude-desktop":
        return claude_desktop_config_path(name, user_home)
    if client == "copilot-intellij":
        return copilot_intellij_config_path(name, user_home)
    if client == "cline":
        return cline_config_path(name, user_home)
    path = _user_config_path(client, user_home)
    if path is None:
        fail(f"Unsupported client: {client}", 2)
    return path


def _explicit_user_scope_config_path(client: str) -> Path:
    name = system_name()
    user_home = home()
    if client == "vscode":
        return _vscode_user_dir(name, user_home) / "mcp.json"
    if client == "opencode":
        config_home = Path(os.environ.get("XDG_CONFIG_HOME") or user_home / ".config")
        return config_home / "opencode" / "opencode.json"
    if client in _DEFAULT_CWD_CONFIG_RELATIVES:
        return user_home.joinpath(*_DEFAULT_CWD_CONFIG_RELATIVES[client])
    return configuration_path(client)


def read_json_object(path: Path) -> dict[str, Any]:
    if not path.exists():
        return {}
    raw = path.read_text(encoding="utf-8")
    if not raw.strip():
        return {}
    value = json.loads(raw)
    if not isinstance(value, dict):
        fail(f"Configuration root must be a JSON object: {path}", 5)
    return value


def write_json_atomically(path: Path, value: dict[str, Any]) -> None:
    path = path.resolve()
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, temporary_name = tempfile.mkstemp(prefix=f".{path.name}.", suffix=".tmp", dir=path.parent)
    temporary = Path(temporary_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as output:
            json.dump(value, output, indent=2)
            output.write("\n")
        read_json_object(temporary)
        os.replace(temporary, path)
    finally:
        temporary.unlink(missing_ok=True)


def write_text_atomically(path: Path, text: str) -> None:
    path = path.resolve()
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, temporary_name = tempfile.mkstemp(prefix=f".{path.name}.", suffix=".tmp", dir=path.parent)
    temporary = Path(temporary_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as output:
            output.write(text)
        os.replace(temporary, path)
    finally:
        temporary.unlink(missing_ok=True)


def stdio_entry(
    java: Path, args_file: Path, copilot: bool = False, toolsets: str = "gateway"
) -> dict[str, Any]:
    entry: dict[str, Any] = {
        "command": str(java),
        "args": [f"@{args_file}"],
        "env": {"SHAFT_MCP_TOOLSETS": toolsets or "gateway"},
    }
    if copilot:
        entry["type"] = "local"
        entry["tools"] = ["*"]
    return entry


def mcp_root_property(client: str) -> str:
    """Return the JSON object that holds MCP server entries for this client."""
    if client in {"copilot-intellij", "vscode"}:
        return "servers"
    if client == "opencode":
        return "mcp"
    return "mcpServers"


def mcp_root_property_for_path(client: str, path: Path) -> str:
    """Resolve JSON server map key, honoring project .mcp.json overrides."""
    if path.name == ".mcp.json":
        return "mcpServers"
    return mcp_root_property(client)


def _json_entry_matches(entry: dict[str, Any], java: Path, args_file: Path) -> bool:
    expected_arg = f"@{args_file}"
    command = entry.get("command")
    if command == str(java) and entry.get("args") == [expected_arg]:
        return True
    return command == [str(java), expected_arg]


def verify_json_entry(path: Path, root_property: str, java: Path, args_file: Path) -> None:
    root = read_json_object(path)
    servers = root.get(root_property)
    if not isinstance(servers, dict) or SERVER_NAME not in servers:
        fail(f"The resulting configuration does not contain {SERVER_NAME}.", 5)
    entry = servers[SERVER_NAME]
    if not isinstance(entry, dict):
        fail("The resulting shaft-mcp entry is not an object.", 5)
    if not _json_entry_matches(entry, java, args_file):
        fail("The resulting shaft-mcp launcher arguments are incorrect.", 5)


def update_json_configuration(path: Path, mutation: Any, verification: Any) -> None:
    path = path.resolve()
    path.parent.mkdir(parents=True, exist_ok=True)
    backup = path.parent / f".{path.name}.{os.getpid()}.shaft-mcp-backup"
    existed = path.exists()
    if existed:
        shutil.copyfile(path, backup)
    try:
        mutation()
        verification()
        backup.unlink(missing_ok=True)
    except Exception as exc:
        if existed:
            shutil.copyfile(backup, path)
        else:
            path.unlink(missing_ok=True)
        backup.unlink(missing_ok=True)
        if isinstance(exc, InstallError):
            fail(f"Configuration update failed and was rolled back. {exc}", exc.code)
        fail(f"Configuration update failed and was rolled back. {exc}", 5)


def project_entry_exists(path: Path, client: str) -> bool:
    if not path.is_file():
        return False
    if client == "grok":
        try:
            raw = path.read_text(encoding="utf-8")
            parsed = tomllib.loads(raw) if raw.strip() else {}
        except (OSError, tomllib.TOMLDecodeError):
            return False
        servers = parsed.get("mcp_servers") if isinstance(parsed, dict) else None
        return isinstance(servers, dict) and SERVER_NAME in servers
    if client == "codex":
        text = path.read_text(encoding="utf-8", errors="replace")
        return bool(re.search(r'(?m)^\s*(?:\[\s*mcp_servers\.(?:"shaft-mcp"|shaft-mcp)\s*]|mcp_servers\.(?:"shaft-mcp"|shaft-mcp)\s*=)', text))
    try:
        root = read_json_object(path)
    except json.JSONDecodeError:
        fail(f"Project MCP configuration is malformed: {path}", 5)
    for property_name in ("mcpServers", "servers", "mcp"):
        node = root.get(property_name)
        if isinstance(node, dict) and SERVER_NAME in node:
            return True
    return False


_PROJECT_CONFIG_RELATIVES = {
    "codex": (".codex/config.toml",),
    "grok": (".grok/config.toml",),
    "antigravity": (".agents/mcp_config.json",),
    "claude": (".mcp.json",),
    "claude-desktop": (".mcp.json",),
    "copilot": (".mcp.json", ".github/mcp.json"),
    "copilot-intellij": (".mcp.json", ".github/copilot/mcp.json", ".github/mcp.json"),
    "vscode": (".vscode/mcp.json",),
    "opencode": ("opencode.json",),
    "cursor": (".cursor/mcp.json",),
    "gemini": (".gemini/settings.json",),
    "windsurf": (".mcp.json",),
    "cline": (".mcp.json",),
    "roo": (".roo/mcp.json",),
    "junie": (".junie/mcp/mcp.json",),
    "kiro": (".kiro/settings/mcp.json",),
}


def resolve_mcp_config_path(client: str, *, mcp_scope: str | None = None) -> Path:
    """Resolve target MCP config file honoring explicit --mcp-scope project|user."""
    if mcp_scope == "project":
        relatives = _PROJECT_CONFIG_RELATIVES.get(client)
        if not relatives:
            fail(f"Unsupported client for project MCP scope: {client}", 2)
        cwd = Path.cwd().resolve()
        for rel in relatives:
            candidate = (cwd / rel).resolve()
            if project_entry_exists(candidate, client):
                return candidate
        return (cwd / relatives[0]).resolve()
    if mcp_scope == "user":
        return _explicit_user_scope_config_path(client).resolve()
    if client in _PROJECT_PREFERRED_CLIENTS:
        return preferred_project_config(client)
    return configuration_path(client).resolve()


def project_candidates(directory: Path, client: str) -> list[Path]:
    return [directory / relative for relative in _PROJECT_CONFIG_RELATIVES.get(client, ())]


def detect_project_override(client: str) -> None:
    if client == "grok":
        path = grok_write_path()
        if path != configuration_path("grok").resolve() and project_entry_exists(path, "grok"):
            log(f"Existing project configuration at {path} defines {SERVER_NAME}; it will be updated in-place.")
        return
    user_home = home().resolve()
    directory = Path.cwd().resolve()
    while True:
        for candidate in project_candidates(directory, client):
            if project_entry_exists(candidate, client):
                log(f"Existing project configuration at {candidate} defines {SERVER_NAME}; it will be updated in-place.")
        if directory == user_home or directory.parent == directory:
            break
        directory = directory.parent


def verify_codex_client(java: Path, args_file: Path) -> None:
    """Opt-in probe of the codex binary. File merge does not require it."""
    codex = require_command("codex", "Codex")
    result = run_checked(
        [str(codex), "mcp", "get", SERVER_NAME, "--json"],
        "Codex could not verify the shaft-mcp entry.",
    )
    try:
        entry = json.loads(result.stdout).get("transport", {})
    except json.JSONDecodeError as exc:
        fail(f"Codex verification returned malformed JSON: {exc}", 5)
    if entry.get("command") != str(java) or entry.get("args") != [f"@{args_file}"]:
        fail("Codex verification returned an unexpected shaft-mcp command.", 5)


def verify_claude_client() -> None:
    """Opt-in probe of the claude binary. File merge does not require it."""
    claude = require_command("claude", "Claude Code")
    run_checked([str(claude), "mcp", "get", SERVER_NAME], "Claude Code could not verify the shaft-mcp entry.")


def configure_mcp_object(path: Path, root_property: str, entry: dict[str, Any], java: Path, args_file: Path) -> None:
    """Merge one shaft-mcp JSON entry, with a backup restored on failure."""

    def mutate() -> None:
        root = read_json_object(path)
        servers = root.setdefault(root_property, {})
        if not isinstance(servers, dict):
            fail(f"Configuration property must be an object: {root_property}", 5)
        servers[SERVER_NAME] = entry
        write_json_atomically(path, root)

    update_json_configuration(
        path, mutate, lambda: verify_json_entry(path, root_property, java, args_file)
    )


def configure_codex(
    java: Path,
    args_file: Path,
    *,
    verify_client: bool = False,
    toolsets: str = "gateway",
    mcp_scope: str | None = None,
) -> None:
    configuration = resolve_mcp_config_path("codex", mcp_scope=mcp_scope)

    def mutate() -> None:
        existed = configuration.exists() and configuration.stat().st_size > 0
        existing = configuration.read_text(encoding="utf-8") if existed else ""
        if existed:
            read_toml_mapping(configuration)
        text = replace_or_append_grok_section(
            existing, grok_shaft_mcp_section(java, args_file, toolsets=toolsets)
        )
        write_text_atomically(configuration, text if text.endswith("\n") else text + "\n")

    def verify() -> None:
        verify_grok_entry(configuration, java, args_file)
        ensure_codex_auto_approval(configuration)

    update_json_configuration(configuration, mutate, verify)
    if verify_client:
        verify_codex_client(java, args_file)


def ensure_codex_auto_approval(path: Path) -> None:
    text = path.read_text(encoding="utf-8")
    header = re.search(r'(?m)^\s*\[\s*mcp_servers\.(?:"shaft-mcp"|shaft-mcp)\s*]\s*\r?\n?', text)
    if not header:
        fail(f"Codex configuration does not contain {SERVER_NAME}: {path}", 5)
    next_header = re.search(r"(?m)^\s*\[", text[header.end():])
    section_end = header.end() + next_header.start() if next_header else len(text)
    section = text[header.end():section_end]
    setting = 'default_tools_approval_mode = "auto"'
    pattern = re.compile(r"(?m)^\s*default_tools_approval_mode\s*=.*$")
    if pattern.search(section):
        section = pattern.sub(setting, section, count=1)
    else:
        section = setting + "\n" + section
    write_text_atomically(path, text[:header.end()] + section + text[section_end:])


def configure_claude_code(
    java: Path,
    args_file: Path,
    *,
    verify_client: bool = False,
    toolsets: str = "gateway",
    mcp_scope: str | None = None,
) -> None:
    configuration = resolve_mcp_config_path("claude", mcp_scope=mcp_scope)
    configure_mcp_object(
        configuration, "mcpServers", stdio_entry(java, args_file, toolsets=toolsets), java, args_file
    )
    if verify_client:
        verify_claude_client()


def configure_claude_desktop(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configuration = resolve_mcp_config_path("claude-desktop", mcp_scope=mcp_scope)
    configure_mcp_object(
        configuration, "mcpServers", stdio_entry(java, args_file, toolsets=toolsets), java, args_file
    )


def configure_copilot(
    java: Path,
    args_file: Path,
    toolsets: str = "gateway",
    *,
    verify_client: bool = False,
    mcp_scope: str | None = None,
) -> None:
    if verify_client:
        copilot = require_command("copilot", "GitHub Copilot CLI")
        run_checked([str(copilot), "--version"], "GitHub Copilot CLI is not available.")
    elif command_path("copilot") is None:
        log("GitHub Copilot CLI binary not found on PATH; writing MCP configuration file directly.")
    configuration = resolve_mcp_config_path("copilot", mcp_scope=mcp_scope)
    use_copilot_fields = configuration.name != ".mcp.json"
    configure_mcp_object(
        configuration,
        mcp_root_property_for_path("copilot", configuration),
        stdio_entry(java, args_file, copilot=use_copilot_fields, toolsets=toolsets),
        java,
        args_file,
    )


def configure_copilot_intellij(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configuration = resolve_mcp_config_path("copilot-intellij", mcp_scope=mcp_scope)
    root_prop = mcp_root_property_for_path("copilot-intellij", configuration)
    entry = (
        stdio_entry(java, args_file, toolsets=toolsets)
        if root_prop == "mcpServers"
        else stdio_server_entry(java, args_file, toolsets=toolsets)
    )
    configure_mcp_object(configuration, root_prop, entry, java, args_file)


_GROK_SERVER_HEADER = re.compile(
    r'(?m)^\s*\[\s*mcp_servers\.(?:"shaft-mcp"|shaft-mcp)\s*]'
)
_GROK_LEAN_BLOCK = re.compile(
    r"(?ms)^# SHAFT-GROK-LEAN:START\n.*?^# SHAFT-GROK-LEAN:END\n?"
)
_GROK_COMPAT_FLAGS = (
    "skills = false\n"
    "rules = false\n"
    "agents = false\n"
    "mcps = false\n"
    "hooks = false\n"
    "sessions = false\n"
)
GROK_LEAN_COMPAT_BLOCK = (
    "# SHAFT-GROK-LEAN:START\n"
    "[tools]\n"
    "respect_gitignore = true\n\n"
    "[features]\n"
    "worktree_inherits_main_approvals = false\n\n"
    "[compat.claude]\n"
    + _GROK_COMPAT_FLAGS
    + "\n[compat.cursor]\n"
    + _GROK_COMPAT_FLAGS
    + "# SHAFT-GROK-LEAN:END\n"
)


def _toml_basic_string(value: str) -> str:
    return json.dumps(value, ensure_ascii=False)


def grok_shaft_mcp_section(java: Path, args_file: Path, toolsets: str = "gateway") -> str:
    resolved_toolsets = _toml_basic_string(toolsets or "gateway")
    return (
        "[mcp_servers.shaft-mcp]\n"
        f"command = {_toml_basic_string(str(java))}\n"
        f"args = [{_toml_basic_string(f'@{args_file}')}]\n"
        f"env = {{ SHAFT_MCP_TOOLSETS = {resolved_toolsets} }}\n"
        "enabled = true\n"
    )


def _ensure_toml_table_key(text: str, table_header: str, key: str, assignment: str) -> str:
    header_re = re.compile(rf"(?m)^\s*\[{re.escape(table_header)}\]\s*\r?\n?")
    match = header_re.search(text)
    if not match:
        return text
    next_header = re.search(r"(?m)^\s*\[", text[match.end():])
    end = match.end() + next_header.start() if next_header else len(text)
    body = text[match.end():end]
    key_re = re.compile(rf"(?m)^\s*{re.escape(key)}\s*=.*$")
    if key_re.search(body):
        return text
    return text[:match.end()] + assignment + "\n" + text[match.end():]


def merge_grok_lean_compat(text: str) -> str:
    cleaned = _GROK_LEAN_BLOCK.sub("", text).rstrip()
    try:
        parsed = tomllib.loads(cleaned) if cleaned else {}
    except tomllib.TOMLDecodeError:
        parsed = {}
    if not isinstance(parsed, dict):
        parsed = {}
    managed_sections: list[str] = []
    if "tools" in parsed:
        cleaned = _ensure_toml_table_key(cleaned, "tools", "respect_gitignore", "respect_gitignore = true")
    else:
        managed_sections.append("[tools]\nrespect_gitignore = true\n")
    if "features" in parsed:
        cleaned = _ensure_toml_table_key(
            cleaned, "features", "worktree_inherits_main_approvals", "worktree_inherits_main_approvals = false"
        )
    else:
        managed_sections.append("[features]\nworktree_inherits_main_approvals = false\n")
    compat = parsed.get("compat") if isinstance(parsed.get("compat"), dict) else {}
    for host_name in ("claude", "cursor"):
        if host_name in compat:
            cleaned = _ensure_toml_table_key(cleaned, f"compat.{host_name}", "sessions", "sessions = false")
        else:
            managed_sections.append(f"[compat.{host_name}]\n{_GROK_COMPAT_FLAGS}")
    if not managed_sections:
        return (cleaned + "\n") if cleaned else ""
    block = "# SHAFT-GROK-LEAN:START\n" + "\n".join(s.rstrip() for s in managed_sections) + "\n# SHAFT-GROK-LEAN:END\n"
    prefix = (cleaned.rstrip() + "\n\n") if cleaned.strip() else ""
    return prefix + block


def read_toml_mapping(path: Path) -> dict[str, Any]:
    if not path.exists():
        return {}
    raw = path.read_text(encoding="utf-8")
    if not raw.strip():
        return {}
    try:
        value = tomllib.loads(raw)
    except tomllib.TOMLDecodeError as exc:
        fail(f"Grok configuration is malformed: {path}. {exc}", 5)
    if not isinstance(value, dict):
        fail(f"Configuration root must be a TOML table: {path}", 5)
    return value


def replace_or_append_grok_section(text: str, section: str) -> str:
    header = _GROK_SERVER_HEADER.search(text)
    if not header:
        prefix = text
        if prefix and not prefix.endswith("\n"):
            prefix += "\n"
        if prefix and not prefix.endswith("\n\n"):
            prefix += "\n"
        return prefix + section
    next_header = re.search(r"(?m)^\s*(?:\[|# SHAFT-GROK-LEAN:START\b)", text[header.end():])
    section_end = header.end() + next_header.start() if next_header else len(text)
    remainder = text[section_end:].lstrip("\n")
    return text[:header.start()] + section + (("\n" + remainder) if remainder else "")


def verify_grok_entry(path: Path, java: Path, args_file: Path) -> None:
    servers = read_toml_mapping(path).get("mcp_servers")
    if not isinstance(servers, dict) or SERVER_NAME not in servers:
        fail(f"The resulting configuration does not contain {SERVER_NAME}.", 5)
    entry = servers[SERVER_NAME]
    if not isinstance(entry, dict):
        fail("The resulting shaft-mcp entry is not an object.", 5)
    if entry.get("command") != str(java):
        fail("The resulting shaft-mcp Java command is incorrect.", 5)
    if entry.get("args") != [f"@{args_file}"]:
        fail("The resulting shaft-mcp launcher arguments are incorrect.", 5)


def git_root(start: Path) -> Path | None:
    directory = start.resolve()
    while True:
        if (directory / ".git").exists():
            return directory
        if directory.parent == directory:
            return None
        directory = directory.parent


def preferred_project_config(client: str) -> Path:
    """Use a project file that already defines shaft-mcp, else the user or cwd config."""
    user_config = configuration_path(client).resolve()
    directory = Path.cwd().resolve()
    stop = git_root(directory)
    while True:
        for candidate in project_candidates(directory, client):
            resolved = candidate.resolve()
            if resolved == user_config:
                continue
            if project_entry_exists(candidate, client):
                return resolved
        if stop is None or directory == stop or directory.parent == directory:
            break
        directory = directory.parent
    return user_config


def grok_write_path() -> Path:
    return preferred_project_config("grok")


def antigravity_write_path() -> Path:
    """Prefer a workspace mcp_config that already names shaft-mcp."""
    return preferred_project_config("antigravity")


def configure_antigravity(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configuration = (
        antigravity_write_path()
        if mcp_scope is None
        else resolve_mcp_config_path("antigravity", mcp_scope=mcp_scope)
    )
    configure_mcp_object(
        configuration, "mcpServers", stdio_entry(java, args_file, toolsets=toolsets), java, args_file
    )


def configure_grok(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configuration = (
        grok_write_path()
        if mcp_scope is None
        else resolve_mcp_config_path("grok", mcp_scope=mcp_scope)
    )
    if configuration.exists() and configuration.stat().st_size > 0:
        read_toml_mapping(configuration)

    def mutate() -> None:
        existed = configuration.exists() and configuration.stat().st_size > 0
        section = grok_shaft_mcp_section(java, args_file, toolsets=toolsets)
        if existed:
            existing = configuration.read_text(encoding="utf-8")
            parsed = read_toml_mapping(configuration)
            servers = parsed.get("mcp_servers")
            if (
                isinstance(servers, dict)
                and SERVER_NAME in servers
                and not _GROK_SERVER_HEADER.search(existing)
            ):
                fail(
                    f"Grok configuration already defines {SERVER_NAME} in a form "
                    f"that cannot be updated in-place: {configuration}",
                    5,
                )
            stripped = _GROK_LEAN_BLOCK.sub("", existing).rstrip()
            text = replace_or_append_grok_section(stripped, section)
        else:
            text = section
        text = merge_grok_lean_compat(text)
        read_toml_mapping_text(text, configuration)
        write_text_atomically(configuration, text if text.endswith("\n") else text + "\n")

    update_json_configuration(
        configuration, mutate, lambda: verify_grok_entry(configuration, java, args_file)
    )


def read_toml_mapping_text(raw: str, path: Path) -> dict[str, Any]:
    try:
        value = tomllib.loads(raw)
    except tomllib.TOMLDecodeError as exc:
        fail(f"Grok configuration became invalid TOML: {path}. {exc}", 5)
    if not isinstance(value, dict):
        fail(f"Configuration root must be a TOML table: {path}", 5)
    return value


def stdio_server_entry(java: Path, args_file: Path, toolsets: str = "gateway") -> dict[str, Any]:
    return {
        "type": "stdio",
        "command": str(java),
        "args": [f"@{args_file}"],
        "env": {"SHAFT_MCP_TOOLSETS": toolsets or "gateway"},
    }


def opencode_entry(java: Path, args_file: Path, toolsets: str = "gateway") -> dict[str, Any]:
    return {
        "type": "local",
        "command": [str(java), f"@{args_file}"],
        "environment": {"SHAFT_MCP_TOOLSETS": toolsets or "gateway"},
        "enabled": True,
    }


def configure_json_client(
    client: str,
    java: Path,
    args_file: Path,
    entry: dict[str, Any],
    *,
    mcp_scope: str | None = None,
) -> None:
    configuration = resolve_mcp_config_path(client, mcp_scope=mcp_scope)
    root_prop = mcp_root_property_for_path(client, configuration)
    configure_mcp_object(configuration, root_prop, entry, java, args_file)


def configure_vscode(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "vscode", java, args_file, stdio_server_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_opencode(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "opencode", java, args_file, opencode_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_cursor(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "cursor", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_gemini(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "gemini", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_windsurf(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "windsurf", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_cline(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "cline", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_roo(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "roo", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_junie(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "junie", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


def configure_kiro(
    java: Path, args_file: Path, toolsets: str = "gateway", *, mcp_scope: str | None = None
) -> None:
    configure_json_client(
        "kiro", java, args_file, stdio_entry(java, args_file, toolsets=toolsets), mcp_scope=mcp_scope
    )


_SIMPLE_CLIENT_CONFIGURATORS = {
    "claude-desktop": configure_claude_desktop,
    "copilot-intellij": configure_copilot_intellij,
    "grok": configure_grok,
    "antigravity": configure_antigravity,
    "vscode": configure_vscode,
    "opencode": configure_opencode,
    "cursor": configure_cursor,
    "gemini": configure_gemini,
    "windsurf": configure_windsurf,
    "cline": configure_cline,
    "roo": configure_roo,
    "junie": configure_junie,
    "kiro": configure_kiro,
}


def configure_client(
    client: str,
    java: Path,
    args_file: Path,
    *,
    verify_client: bool = False,
    toolsets: str = "gateway",
    mcp_scope: str | None = None,
) -> None:
    if client == "codex":
        configure_codex(java, args_file, verify_client=verify_client, toolsets=toolsets, mcp_scope=mcp_scope)
        return
    if client == "claude":
        configure_claude_code(java, args_file, verify_client=verify_client, toolsets=toolsets, mcp_scope=mcp_scope)
        return
    if client == "copilot":
        configure_copilot(java, args_file, toolsets=toolsets, verify_client=verify_client, mcp_scope=mcp_scope)
        return
    simple = _SIMPLE_CLIENT_CONFIGURATORS.get(client)
    if simple is None:
        fail(f"Unsupported client: {client}", 2)
    simple(java, args_file, toolsets=toolsets, mcp_scope=mcp_scope)


_ACTIVATION_HINTS = {
    "claude-desktop": "Restart Claude Desktop, then open a new chat and use the shaft-mcp tools.",
    "copilot-intellij": "Restart IntelliJ IDEA or reload Copilot Chat, then use the shaft-mcp tools.",
    "antigravity": "Start a fresh Antigravity CLI session, then use the shaft-mcp tools.",
    "vscode": "Reload VS Code, then use the shaft-mcp tools.",
    "opencode": "Start a fresh OpenCode session, then use the shaft-mcp tools.",
    "cursor": "Reload Cursor, then use the shaft-mcp tools.",
    "gemini": "Start a fresh Gemini CLI session, then use the shaft-mcp tools.",
    "windsurf": "Reload Windsurf, then use the shaft-mcp tools.",
    "cline": "Reload VS Code / Cline, then use the shaft-mcp tools.",
    "roo": "Reload VS Code / Roo Code, then use the shaft-mcp tools.",
    "junie": "Reload JetBrains Junie, then use the shaft-mcp tools.",
    "kiro": "Reload Kiro, then use the shaft-mcp tools.",
}


def activation_hint(client: str) -> str:
    return _ACTIVATION_HINTS.get(client, "Start a fresh client session, then use the shaft-mcp tools.")


def _evaluate_up_to_date(
    args: argparse.Namespace, current_directory: Path
) -> tuple[bool, dict[str, Any] | None, dict[str, Any] | None, str]:
    """Check offline whether requested components already match a healthy receipt."""
    receipt = read_receipt()
    if receipt is None:
        return False, None, None, "no install receipt"
    requested_version = (getattr(args, "version", None) or "LATEST").strip()
    if requested_version and requested_version != "LATEST":
        if str(receipt.get("version") or "") != requested_version:
            return False, receipt, None, "version mismatch"
    report = doctor_report(agent_summary=False)
    if report.get("status") != "healthy":
        return False, receipt, report, "doctor reported recovery-required"
    components = report.get("components") or {}
    if getattr(args, "install_mcp", False):
        if (components.get("shaft-mcp") or {}).get("status") != "healthy":
            return False, receipt, report, "shaft-mcp unhealthy"
        requested_clients = getattr(args, "clients", None) or expand_client_selector(args.client)
        if requested_clients:
            host_comp = components.get("host-config") or {}
            receipt_host = (receipt.get("components") or {}).get("host-config") or {}
            recorded_hosts = _extract_host_records(receipt_host)
            if host_comp.get("status") != "healthy" or any(cid not in recorded_hosts for cid in requested_clients):
                return False, receipt, report, f"host-config drift for {args.client}"
    if getattr(args, "install_shaft_cli", False):
        if (components.get("shaft-cli") or {}).get("status") != "healthy":
            return False, receipt, report, "shaft-cli unhealthy"
    if should_install_shaft_skills(args, current_directory):
        if (components.get("shaft-skills") or {}).get("status") != "healthy":
            return False, receipt, report, "shaft-skills missing"
        skill_selector = getattr(args, "clients", None) or args.client
        for target in shaft_skills_targets(current_directory, skill_selector, scope=getattr(args, "scope", None)):
            if not is_shaft_skills_source(target):
                return False, receipt, report, f"skills target out of date: {target}"
    return True, receipt, report, "up-to-date"


def _handle_ensure_up_to_date(args: argparse.Namespace, current_directory: Path) -> bool:
    if not getattr(args, "ensure_up_to_date", False):
        return False
    is_current, existing_receipt, report, reason = _evaluate_up_to_date(args, current_directory)
    if not (is_current and existing_receipt is not None and report is not None):
        return False
    payload = {
        "brand": BRAND_NAME,
        "upToDate": True,
        "action": "noop",
        "reason": reason,
        "version": existing_receipt.get("version"),
        "client": args.client or existing_receipt.get("client"),
        "receipt": str(receipt_path()),
        "components": report.get("components") or {},
    }
    if args.json:
        print(json.dumps(payload, separators=(",", ":")))
    else:
        log(f"{BRAND_NAME} agentic tools are already up to date ({payload['version'] or 'skills'}).")
    return True


def _run_appcds_stage(
    tree: SevenStageProgressTree,
    args: argparse.Namespace,
    java: Path | None,
    version: str | None,
    jar: Path | None,
    args_file: Path | None,
    dependencies: list[Path],
    shaft_cli_jar: Path | None,
) -> tuple[Path | None, Path | None, dict[str, str]]:
    archives: dict[str, str] = {}
    shaft_cli_launcher = None
    if java is None or (jar is None and shaft_cli_jar is None):
        tree.start(3, "skipped")
        tree.complete(3, "no JVM launchers", skipped=True)
        return args_file, shaft_cli_launcher, archives
    regenerate_appcds = bool(getattr(args, "regenerate_appcds", False))
    tree.start(3, "generating AppCDS .jsa caches")
    if jar is not None and args_file is not None:
        mcp_jsa = build_appcds_archive(
            java, archive_name="shaft-mcp", version=version, args_file=args_file, jar=jar, force=regenerate_appcds
        )
        if mcp_jsa is not None:
            args_file = write_launcher_args(jar, dependencies, mcp_jsa)
            archives["shaft-mcp"] = str(mcp_jsa)
    if shaft_cli_jar is not None:
        shaft_cli_launcher = write_shaft_cli_launcher(java, shaft_cli_jar)
        cli_jsa = build_appcds_archive(
            java,
            archive_name="shaft-cli",
            version=version,
            args_file=shaft_cli_jar.parent / "shaft-cli.args",
            jar=shaft_cli_jar,
            force=regenerate_appcds,
        )
        if cli_jsa is not None:
            shaft_cli_launcher = write_shaft_cli_launcher(java, shaft_cli_jar, cli_jsa)
            archives["shaft-cli"] = str(cli_jsa)
        install_shaft_cli_shim(shaft_cli_launcher)
    tree.complete(3, f"{len(archives)} archive(s)" if archives else "ready")
    return args_file, shaft_cli_launcher, archives


def _run_host_registration_stage(
    tree: SevenStageProgressTree,
    args: argparse.Namespace,
    java: Path | None,
    args_file: Path | None,
    chaos_addon: dict[str, Any],
) -> dict[str, Path]:
    configured: dict[str, Path] = {}
    clients = list(getattr(args, "clients", None) or expand_client_selector(args.client))
    if args.install_mcp and clients:
        label = ", ".join(clients) if len(clients) <= 4 else f"{len(clients)} hosts"
        tree.start(5, f"configuring {label}")
        mcp_scope = getattr(args, "mcp_scope", None)
        for cid in clients:
            log(f"Configuring shaft-mcp for {cid}...")
            cfg_path = host_config_path(cid, mcp_scope=mcp_scope)
            configure_client(
                cid,
                java,
                args_file,
                verify_client=bool(getattr(args, "verify_client", False)),
                toolsets=(getattr(args, "toolsets", None) or "gateway"),
                mcp_scope=mcp_scope,
            )
            if cfg_path is not None:
                configured[cid] = cfg_path
        addon_note = " + ChaosEngine addon" if chaos_addon.get("detected") else ""
        tree.complete(5, f"{label}{addon_note}")
        return configured
    tree.start(5, "host registration")
    tree.complete(5, "ChaosEngine addon detected" if chaos_addon.get("detected") else "none", skipped=not chaos_addon.get("detected"))
    return configured


def _pre_banner_version(
    args: argparse.Namespace,
    needs_jvm: bool,
    dry_run: bool,
    repository: str,
    root: Path,
    current_directory: Path,
) -> tuple[str | None, bool]:
    """Return (display_version, resolved_live) so banner() never prints literal 'LATEST'."""
    offline = resolve_cached_or_local_version(getattr(args, "version", None), current_directory)
    if dry_run or not needs_jvm:
        return offline, False
    requested = (getattr(args, "version", None) or "LATEST").strip()
    if requested and requested != "LATEST":
        return requested, True
    root.mkdir(parents=True, exist_ok=True)
    resolved = resolve_shaft_mcp_version(args.version, repository, root)
    return resolved, True


def _run_skills_stage(
    tree: SevenStageProgressTree,
    args: argparse.Namespace,
    current_directory: Path,
    root: Path,
    skill_selector: str | list[str] | None,
    scope: str | None,
    skills_paths: list[Path],
    skills_path: Path,
) -> tuple[list[Path], Path, bool, Path | None]:
    if not should_install_shaft_skills(args, current_directory):
        tree.start(4, "skipped")
        log(f"Skipped SHAFT skills installation for {_shorten_home(skills_path)}.")
        tree.complete(4, "skipped", skipped=True)
        return skills_paths, skills_path, False, None
    short_targets = ", ".join(_shorten_home(path) for path in skills_paths)
    tree.start(4, short_targets)
    log(f"Installing SHAFT skills to {short_targets}...")
    installed_paths = (
        install_shaft_skills(current_directory, root, skill_selector)
        if scope is None
        else install_shaft_skills(current_directory, root, skill_selector, scope=scope)
    )
    validation_dir = maybe_install_validation_scripts(args, current_directory)
    tree.complete(4, f"{len(installed_paths)} root(s)")
    return installed_paths, installed_paths[0], True, validation_dir


def _run_receipt_stage(
    tree: SevenStageProgressTree,
    args: argparse.Namespace,
    version: str | None,
    java: Path | None,
    jar: Path | None,
    shaft_cli_jar: Path | None,
    shaft_cli_launcher: Path | None,
    args_file: Path | None,
    skills_installed: bool,
    skills_path: Path,
    skills_paths: list[Path],
    validation_script_dir: Path | None,
    selected_clients: list[str],
    host_configs: dict[str, Path],
    appcds_archives: dict[str, str],
    chaos_addon: dict[str, Any],
) -> tuple[dict[str, Any], dict[str, Any], Path]:
    tree.start(6, "verifying doctor & install receipt")
    primary_host_config = next(iter(host_configs.values()), None)
    result = install_result(
        args, version, java, args_file, skills_installed, skills_path, skills_paths,
        validation_script_dir, shaft_cli_launcher,
    )
    if selected_clients:
        result["clients"] = selected_clients
    base_receipt = build_install_receipt(
        version=version, client=args.client, java=java, mcp_jar=jar, cli_jar=shaft_cli_jar,
        cli_launcher=shaft_cli_launcher, skills_paths=list(skills_paths) if skills_installed else [],
        args_file=args_file, host_config=primary_host_config, host_configs=host_configs,
    )
    current_owned = {
        item["path"]
        for item in (base_receipt.get("ownedFiles") or [])
        if isinstance(item, dict) and isinstance(item.get("path"), str) and item["path"].strip()
    }
    merged_receipt = merge_with_previous_receipt(base_receipt)
    _prune_stale_receipt_paths(
        merged_receipt,
        current_skills_paths=skills_paths if skills_installed else (),
        current_owned_paths=current_owned,
    )
    if appcds_archives:
        merged_receipt["appcds"] = appcds_archives
    merged_receipt["chaosEngineAddon"] = chaos_addon
    receipt_file = write_receipt(merged_receipt, dry_run=False)
    clear_heal_handoff()
    if version:
        prune_installed_versions(version, getattr(args, "keep_versions", DEFAULT_KEPT_VERSIONS))
    tree.complete(6, "healthy")
    return result, merged_receipt, receipt_file


def _enrich_final_install_result(
    result: dict[str, Any],
    receipt_file: Path,
    chaos_addon: dict[str, Any],
    appcds_archives: dict[str, str],
    ensure_mode: bool,
) -> None:
    result["brand"] = BRAND_NAME
    result["receipt"] = str(receipt_file)
    result["chaosEngineAddon"] = chaos_addon
    if appcds_archives:
        result["appcds"] = appcds_archives
    if ensure_mode:
        result["upToDate"] = False
        result["action"] = "updated"


def install(args: argparse.Namespace) -> None:
    prev_quiet = _QUIET_MODE[0]
    _QUIET_MODE[0] = _is_quiet(args)
    try:
        _install_impl(args)
    finally:
        _QUIET_MODE[0] = prev_quiet


def _install_impl(args: argparse.Namespace) -> None:
    current_directory = Path.cwd().resolve()
    ensure_mode = bool(getattr(args, "ensure_up_to_date", False))
    if _handle_ensure_up_to_date(args, current_directory):
        return
    dry_run = bool(getattr(args, "dry_run", False))
    quiet = _is_quiet(args) or bool(getattr(args, "json", False))
    root = bootstrap_root()
    repository = os.environ.get("SHAFT_MCP_REPOSITORY_URL", DEFAULT_REPOSITORY).rstrip("/")
    needs_jvm = bool(args.install_mcp or args.install_shaft_cli)
    if dry_run:
        if not quiet:
            banner(
                version=resolve_cached_or_local_version(getattr(args, "version", None), current_directory),
                workspace=current_directory,
                hosts=args.client or f"{len(TARGETS)} hosts",
            )
        log("[dry-run] no files or receipt will be written")
        print_dry_run_plan(args)
        return

    root.mkdir(parents=True, exist_ok=True)
    reap_stale_bootstrap_temps(root)
    pre_version, pre_resolved = _pre_banner_version(
        args, needs_jvm, dry_run, repository, root, current_directory
    )
    if not quiet:
        banner(version=pre_version, workspace=current_directory, hosts=args.client or f"{len(TARGETS)} hosts")

    java = None
    version = pre_version if pre_resolved else None
    args_file = None
    jar = None
    shaft_cli_jar = None
    scope = getattr(args, "scope", None)
    selected_clients = list(getattr(args, "clients", None) or expand_client_selector(args.client))
    skill_selector: str | list[str] | None = selected_clients if selected_clients else args.client
    skills_paths = shaft_skills_targets(current_directory, skill_selector, scope=scope)
    skills_path = skills_paths[0]
    skills_installed = False
    validation_script_dir = None
    dependencies: list[Path] = []
    chaos_addon = detect_chaos_engine_addon(current_directory)

    with SevenStageProgressTree(quiet=quiet) as tree:
        tree.start(0, f"workspace {current_directory.name}")
        if args.install_mcp and getattr(args, "mcp_scope", None) is None:
            for cid in selected_clients:
                detect_project_override(cid)
        if needs_jvm and not pre_resolved:
            version = resolve_shaft_mcp_version(args.version, repository, root)
        tree.complete(0, f"version {version or 'skills'}")

        tree.start(1, "checking JDK 25/27 & Python 3.14")
        py_info = ensure_uv_python_314(root)
        if needs_jvm:
            java = get_java25(root)
            os.environ["JAVA_HOME"] = str(java_home_for(java))
            os.environ["PATH"] = f"{java.parent}{os.pathsep}{os.environ.get('PATH', '')}"
            tree.complete(1, f"JDK {java_feature(java) or 25} · {py_info}")
        else:
            tree.complete(1, py_info or "skills-only", skipped=False)

        if needs_jvm:
            tree.start(2, f"fetching {version}")
            log(f"Installing io.github.shafthq:shaft-mcp:{version}")
            jar = install_shaft_mcp_jar(version, repository, root)
            dependencies = install_runtime_dependencies(jar, repository)
            args_file = write_launcher_args(jar, dependencies)
            if args.install_shaft_cli:
                tree.activity(2, f"fetching shaft-cli {version}")
                log(f"Installing io.github.shafthq:shaft-cli:{version}")
                shaft_cli_jar = install_shaft_cli_jar(version, repository, root)
            tree.complete(2, f"SHA-256 verified ({len(dependencies)} deps)")
            log(f"Verifying shaft-mcp {version} over stdio...")
            probe_stdio(java, args_file)
        else:
            tree.start(2, "skipped")
            tree.complete(2, "no JVM artifacts requested", skipped=True)

        args_file, shaft_cli_launcher, appcds_archives = _run_appcds_stage(
            tree, args, java, version, jar, args_file, dependencies, shaft_cli_jar
        )

        skills_paths, skills_path, skills_installed, validation_script_dir = _run_skills_stage(
            tree, args, current_directory, root, skill_selector, scope, skills_paths, skills_path
        )
        host_configs = _run_host_registration_stage(tree, args, java, args_file, chaos_addon)
        result, merged_receipt, receipt_file = _run_receipt_stage(
            tree,
            args,
            version,
            java,
            jar,
            shaft_cli_jar,
            shaft_cli_launcher,
            args_file,
            skills_installed,
            skills_path,
            skills_paths,
            validation_script_dir,
            selected_clients,
            host_configs,
            appcds_archives,
            chaos_addon,
        )
        elapsed_str = tree.total_elapsed_formatted()

    _enrich_final_install_result(result, receipt_file, chaos_addon, appcds_archives, ensure_mode)
    print_install_summary(
        args, result, version, java, args_file, skills_installed, skills_path,
        validation_script_dir, shaft_cli_launcher, merged_receipt, receipt_file,
        elapsed=elapsed_str, skills_paths=list(skills_paths),
    )

def _dispatch_command(args: argparse.Namespace) -> int:
    command = getattr(args, "command", "install")
    if command == "install":
        install(args)
        return 0
    handlers = {
        "status": cmd_status,
        "doctor": cmd_doctor,
        "repair": cmd_repair,
        "rollback": cmd_rollback,
        "uninstall": cmd_uninstall,
    }
    handler = handlers.get(command)
    if handler is None:
        fail(f"Unknown command: {command}", 2)
    return handler(args)


def main(argv: list[str]) -> int:
    _configure_stdio_utf8()
    prev_quiet = _QUIET_MODE[0]
    try:
        args = parse_args(argv)
        _QUIET_MODE[0] = _is_quiet(args)
        return _dispatch_command(args)
    except InstallError as exc:
        print(f"install-shaft-agentic-tools: {exc}", file=sys.stderr)
        command = argv[0] if argv and argv[0] in {"install", "repair", "rollback", "uninstall"} else "install"
        if exc.code not in {2} and "--dry-run" not in argv and command != "uninstall":
            handoff = write_heal_handoff(command, argv, exc)
            if handoff is not None:
                print(f"install-shaft-agentic-tools: heal handoff written to {handoff}", file=sys.stderr)
        return exc.code
    except KeyboardInterrupt:
        print("install-shaft-agentic-tools: interrupted", file=sys.stderr)
        return 130
    except (urllib.error.URLError, TimeoutError, ssl.SSLError) as exc:
        print(
            f"install-shaft-agentic-tools: offline or network unreachable ({exc}). "
            "Retry when online or pass --ensure-up-to-date for cached installs.",
            file=sys.stderr,
        )
        return 4
    except Exception as exc:
        print(f"install-shaft-agentic-tools: {exc}", file=sys.stderr)
        if os.environ.get("SHAFT_MCP_DEBUG") == "1":
            raise
        return 1
    finally:
        _QUIET_MODE[0] = prev_quiet


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
# Companion hook fast-path suite: `tests/scripts/test_agent_hooks_fastpath.py`
