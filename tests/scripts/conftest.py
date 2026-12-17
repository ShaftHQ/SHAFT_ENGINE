"""Suite-wide guard: tests never mutate the developer's checkout (#6239).

Before collection it marks the invoking checkout (and its primary checkout)
as protected for ChaosEngine session-worktree code, disables detached store
refreshes in test subprocesses, and snapshots branch, HEAD, status, and
registered worktrees. After the run it fails the session when any of them
changed. Under xdist only the controller snapshots and compares.
"""

from __future__ import annotations

import os
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import repo_state_guard  # noqa: E402

_ROOTS: list[Path] = []
_BEFORE: dict[Path, dict] = {}
_SANDBOX_DIR: tempfile.TemporaryDirectory[str] | None = None
_SAVED_ENV: dict[str, str | None] = {}


def _install_home_sandbox() -> None:
    global _SANDBOX_DIR
    if _SANDBOX_DIR is not None:
        return
    _SANDBOX_DIR = tempfile.TemporaryDirectory(prefix="shaft-pytest-home-")
    home = Path(_SANDBOX_DIR.name)
    overrides = {
        "HOME": str(home),
        "USERPROFILE": str(home),
        "CODEX_HOME": str(home / ".codex"),
        "GROK_HOME": str(home / ".grok"),
        "COPILOT_HOME": str(home / ".copilot"),
        "GEMINI_HOME": str(home / ".gemini"),
        "WINDSURF_HOME": str(home / ".codeium" / "windsurf"),
        "XDG_CONFIG_HOME": str(home / ".config"),
        "XDG_DATA_HOME": str(home / ".local" / "share"),
        "XDG_CACHE_HOME": str(home / ".cache"),
        "APPDATA": str(home / "AppData" / "Roaming"),
        "LOCALAPPDATA": str(home / "AppData" / "Local"),
        "SHAFT_MCP_BOOTSTRAP_HOME": str(home / ".cache" / "shaft-mcp-bootstrap"),
        "CHAOS_ENGINE_SCOPE": "project",
    }
    for key, value in overrides.items():
        _SAVED_ENV[key] = os.environ.get(key)
        os.environ[key] = value


def pytest_configure(config):
    os.environ.setdefault("CHAOS_ENGINE_STORE_REFRESH", "0")
    _install_home_sandbox()
    roots = repo_state_guard.checkout_roots(Path(__file__).resolve().parent)
    repo_state_guard.protect(roots)
    if hasattr(config, "workerinput"):
        return
    _ROOTS[:] = roots
    for root in roots:
        _BEFORE[root] = repo_state_guard.snapshot(root)


def pytest_unconfigure(config):
    global _SANDBOX_DIR
    for key, original in _SAVED_ENV.items():
        if original is None:
            os.environ.pop(key, None)
        else:
            os.environ[key] = original
    _SAVED_ENV.clear()
    if _SANDBOX_DIR is not None:
        try:
            _SANDBOX_DIR.cleanup()
        except OSError:
            pass  # Best-effort cleanup for temp sandbox directory.
        _SANDBOX_DIR = None


def pytest_sessionfinish(session, exitstatus):
    if hasattr(session.config, "workerinput"):
        return
    problems = []
    for root in _ROOTS:
        changed = repo_state_guard.differences(_BEFORE[root], repo_state_guard.snapshot(root))
        problems.extend(f"{root}: {item}" for item in changed)
    if problems:
        session.config._repo_state_guard_problems = problems
        session.exitstatus = 1


def pytest_terminal_summary(terminalreporter, exitstatus, config):
    problems = getattr(config, "_repo_state_guard_problems", None)
    if problems:
        terminalreporter.section("repo-state guard (#6239)", red=True)
        terminalreporter.line("The test run mutated the invoking checkout:", red=True)
        for item in problems:
            terminalreporter.line(f"  {item}", red=True)



