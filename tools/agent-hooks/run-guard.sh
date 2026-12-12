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
#      using `pwd -W` + `;`-joined PYTHONPATH under MINGW/MSYS/CYGWIN or when
#      invoking Windows Python (`py` / `*.exe`), so Python loads cached `.pyc`
#      bytecode via `-S -m scripts.agents.guard` (<30ms warm execution).
#   2. Probes `py -3` in a single spawn BEFORE `python3` / `python` and skips
#      Microsoft Store 0-byte `WindowsApps` app-execution-alias stubs (exit 9009).
#   3. Fails closed with a structured JSON block payload (exit 2) if no real
#      Python 3.9+ runtime is available.
# ==============================================================================
set -eu

HOOK_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
POSIX_REPO_ROOT=$(CDPATH= cd -- "$HOOK_DIR/../.." && pwd)
WIN_REPO_ROOT=""

IS_WIN_SHELL=0
case "${MSYSTEM:-}:${OSTYPE:-}:${OS:-}" in
    MINGW*|MSYS*|CYGWIN*|*:msys*|*:cygwin*|*:Windows_NT) IS_WIN_SHELL=1 ;;
    *)
        if [ -f /msys2.ico ] || [ -d /mingw64 ]; then
            IS_WIN_SHELL=1
        elif command -v uname >/dev/null 2>&1; then
            case "$(uname -s 2>/dev/null || printf '')" in
                MINGW*|MSYS*|CYGWIN*) IS_WIN_SHELL=1 ;;
            esac
        fi
        ;;
esac

resolve_win_root() {
    if [ -z "$WIN_REPO_ROOT" ]; then
        WIN_REPO_ROOT=$(CDPATH= cd -- "$HOOK_DIR/../.." && (pwd -W 2>/dev/null || pwd))
    fi
}

build_pythonpath() {
    target_bin="$1"
    use_win=0
    if [ "$IS_WIN_SHELL" -eq 1 ]; then
        use_win=1
    else
        case "$target_bin" in
            py|*.exe|*.EXE) use_win=1 ;;
        esac
    fi
    if [ "$use_win" -eq 1 ]; then
        resolve_win_root
        REPO_ROOT="$WIN_REPO_ROOT"
        SEP=";"
    else
        REPO_ROOT="$POSIX_REPO_ROOT"
        SEP=":"
    fi
    if [ -n "${ORIG_PYTHONPATH:-}" ]; then
        PYTHONPATH="${REPO_ROOT}${SEP}${ORIG_PYTHONPATH}"
    else
        PYTHONPATH="$REPO_ROOT"
    fi
    export PYTHONPATH
}

ORIG_PYTHONPATH="${PYTHONPATH:-}"
if [ "$IS_WIN_SHELL" -eq 1 ]; then
    resolve_win_root
    REPO_ROOT="$WIN_REPO_ROOT"
else
    REPO_ROOT="$POSIX_REPO_ROOT"
fi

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
                        build_pythonpath "$SHAFT_HOOK_PYTHON"
                        exec "$SHAFT_HOOK_PYTHON" -S -m scripts.agents.guard "$@"
                    fi
                fi
            fi
            ;;
    esac
fi

if [ "$IS_WIN_SHELL" -eq 1 ] && command -v py >/dev/null 2>&1; then
    build_pythonpath "py"
    py_rc=0
    py -3 -S -m scripts.agents.guard "$@" || py_rc=$?
    case "$py_rc" in
        9009|103|126|127) ;;
        *) exit "$py_rc" ;;
    esac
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
                build_pythonpath "$cand"
                exec "$cand" -S -m scripts.agents.guard "$@"
            fi
        fi
    done
done
IFS="$OLD_IFS"

printf '%s\n' '{"decision":"block","reason":"Python 3.9+ required for SHAFT agent guard (install Python 3 or py -3 launcher)."}'
exit 2
