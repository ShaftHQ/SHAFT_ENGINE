#!/bin/sh
# ==============================================================================
# SHAFT Agent Hook Fast-Path Launcher (<150ms cross-platform POSIX entrypoint)
#
# Usage (Claude Code, Codex, Gemini, Grok, Copilot, Windsurf, Cursor):
#   POSIX / Git Bash / WSL:  tools/agent-hooks/run-guard.sh [guard-args...]
#   Windows cmd / PowerShell: tools\agent-hooks\run-guard.cmd [guard-args...]
#
# Behavior:
#   1. Resolves repository root from this script's location (cwd-independent)
#      and prepends it to PYTHONPATH so Python loads cached `.pyc` bytecode via
#      `-S -m scripts.agents.guard` (<30ms warm execution).
#   2. Probes `py -3` BEFORE `python3` / `python` and skips Microsoft Store
#      0-byte `WindowsApps` app-execution-alias stubs (exit 9009).
#   3. Fails closed with a structured JSON block payload (exit 2) if no real
#      Python 3.9+ runtime is available.
# ==============================================================================
set -eu

HOOK_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
REPO_ROOT=$(CDPATH= cd -- "$HOOK_DIR/../.." && pwd)
if [ -n "${PYTHONPATH:-}" ]; then
    PYTHONPATH="$REPO_ROOT:$PYTHONPATH"
else
    PYTHONPATH="$REPO_ROOT"
fi
export PYTHONPATH

is_valid_python() {
    "$1" -S -c "import sys; raise SystemExit(0 if sys.version_info >= (3, 9) else 1)" >/dev/null 2>&1
}

if [ -n "${SHAFT_HOOK_PYTHON:-}" ]; then
    case "$SHAFT_HOOK_PYTHON" in
        *WindowsApps*|*windowsapps*) ;;
        *)
            if [ -f "$SHAFT_HOOK_PYTHON" ] && [ -x "$SHAFT_HOOK_PYTHON" ]; then
                if [ -L "$SHAFT_HOOK_PYTHON" ] || [ -s "$SHAFT_HOOK_PYTHON" ]; then
                    if is_valid_python "$SHAFT_HOOK_PYTHON"; then
                        exec "$SHAFT_HOOK_PYTHON" -S -m scripts.agents.guard "$@"
                    fi
                fi
            fi
            ;;
    esac
fi

if command -v py >/dev/null 2>&1; then
    if py -3 -S -c "import sys; raise SystemExit(0 if sys.version_info >= (3, 9) else 1)" >/dev/null 2>&1; then
        exec py -3 -S -m scripts.agents.guard "$@"
    fi
fi

OLD_IFS="$IFS"
IFS=":"
for dir in $PATH; do
    [ -n "$dir" ] || continue
    case "$dir" in
        *WindowsApps*|*windowsapps*) continue ;;
    esac
    for name in python3 python python3.exe python.exe; do
        cand="$dir/$name"
        if [ -f "$cand" ] && [ -x "$cand" ]; then
            if [ ! -L "$cand" ] && [ ! -s "$cand" ]; then
                continue
            fi
            if is_valid_python "$cand"; then
                IFS="$OLD_IFS"
                exec "$cand" -S -m scripts.agents.guard "$@"
            fi
        fi
    done
done
IFS="$OLD_IFS"

printf '%s\n' '{"decision":"block","reason":"Python 3.9+ required for SHAFT agent guard (install Python 3 or py -3 launcher)."}'
exit 2
