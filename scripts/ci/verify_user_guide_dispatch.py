#!/usr/bin/env python3
"""Verify target listener, dispatch repository_dispatch, and confirm a workflow run started (#8199)."""

from __future__ import annotations

import argparse
import base64
from datetime import datetime, timezone
import json
import re
import shutil
import subprocess  # nosec B404 - fixed gh api argv calls, no shell.
import sys
import time
from typing import Callable


def _run_gh_api(
    args: list[str], *, gh_executable: str, input_text: str | None = None
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(  # nosec B603 - resolved gh executable with fixed API paths.
        [gh_executable, "api", *args],
        input=input_text,
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )


def _workflow_declares_event(yaml_text: str, event_type: str) -> bool:
    return bool(
        re.search(r"(?m)^\s*repository_dispatch\s*:", yaml_text)
        and re.search(rf"\b{re.escape(event_type)}\b", yaml_text)
    )


def find_listening_workflows(
    repo: str,
    event_type: str,
    *,
    api_caller: Callable[[list[str]], subprocess.CompletedProcess[str]],
) -> list[str]:
    """Return active workflow paths in `repo` that declare repository_dispatch for `event_type`."""
    wf_list = api_caller([f"repos/{repo}/actions/workflows?per_page=100"])
    if wf_list.returncode != 0:
        raise RuntimeError(
            f"Failed to list workflows for {repo}: {wf_list.stderr.strip() or wf_list.stdout.strip()}"
        )
    try:
        workflows = json.loads(wf_list.stdout or "{}").get("workflows") or []
    except json.JSONDecodeError as exc:
        raise RuntimeError(f"Invalid workflow list JSON from {repo}: {exc}") from exc

    active_paths = [
        str(wf.get("path") or "")
        for wf in workflows
        if isinstance(wf, dict)
        and wf.get("state") == "active"
        and str(wf.get("path") or "").endswith((".yml", ".yaml"))
    ]
    listeners: list[str] = []
    for path in active_paths:
        content_proc = api_caller([f"repos/{repo}/contents/{path}"])
        if content_proc.returncode != 0:
            continue
        try:
            payload = json.loads(content_proc.stdout or "{}")
            encoded = str(payload.get("content") or "")
            yaml_text = base64.b64decode(encoded).decode("utf-8", errors="replace")
        except (json.JSONDecodeError, ValueError):
            continue
        if _workflow_declares_event(yaml_text, event_type):
            listeners.append(path)
    return listeners


def dispatch_and_verify(
    repo: str,
    event_type: str,
    client_payload: dict[str, object],
    *,
    timeout_seconds: int = 45,
    poll_interval_seconds: int = 5,
    api_caller: Callable[..., subprocess.CompletedProcess[str]] | None = None,
    sleeper: Callable[[float], None] = time.sleep,
    now_fn: Callable[[], datetime] | None = None,
) -> int:
    """Verify active listener, send dispatch, and poll until a workflow run is created."""
    if api_caller is None:
        gh = shutil.which("gh")
        if not gh:
            raise RuntimeError("gh executable not found")
        caller = lambda args, input_text=None: _run_gh_api(args, gh_executable=gh, input_text=input_text)  # noqa: E731
    else:
        caller = api_caller

    listeners = find_listening_workflows(repo, event_type, api_caller=caller)
    if not listeners:
        raise RuntimeError(
            f"No active workflow in {repo} declares on.repository_dispatch for event '{event_type}'"
        )

    clock = now_fn or (lambda: datetime.now(timezone.utc))
    started_at = clock().strftime("%Y-%m-%dT%H:%M:%SZ")
    payload_body = json.dumps({"event_type": event_type, "client_payload": client_payload}, separators=(",", ":"))
    dispatch_argv = ["--method", "POST", f"repos/{repo}/dispatches", "--input", "-"]
    try:
        dispatch_proc = caller(dispatch_argv, input_text=payload_body)
    except TypeError:
        dispatch_proc = caller(dispatch_argv)
    if dispatch_proc.returncode != 0:
        raise RuntimeError(
            f"repository_dispatch POST to {repo} failed: "
            f"{dispatch_proc.stderr.strip() or dispatch_proc.stdout.strip()}"
        )

    elapsed = 0
    while True:
        runs_proc = caller(
            [f"repos/{repo}/actions/runs?event=repository_dispatch&created=%3E%3D{started_at}&per_page=10"]
        )
        if runs_proc.returncode == 0:
            try:
                runs = json.loads(runs_proc.stdout or "{}").get("workflow_runs") or []
                for run in runs:
                    if isinstance(run, dict) and isinstance(run.get("id"), int):
                        return int(run["id"])
            except json.JSONDecodeError:
                # Poll again until workflow run metadata returns valid JSON or timeout elapses.
                continue
        if elapsed >= timeout_seconds:
            raise RuntimeError(
                f"Dispatched '{event_type}' to {repo} (listeners={listeners}) at {started_at}, "
                f"but no workflow run started within {timeout_seconds}s"
            )
        step = min(poll_interval_seconds, max(1, timeout_seconds - elapsed))
        sleeper(step)
        elapsed += step


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True)
    parser.add_argument("--event-type", required=True)
    parser.add_argument("--payload-json", required=True)
    parser.add_argument("--timeout-seconds", type=int, default=45)
    parser.add_argument("--poll-interval-seconds", type=int, default=5)
    args = parser.parse_args(argv)
    try:
        payload = json.loads(args.payload_json)
        if not isinstance(payload, dict):
            raise ValueError("--payload-json must be a JSON object")
        run_id = dispatch_and_verify(
            args.repo,
            args.event_type,
            payload,
            timeout_seconds=args.timeout_seconds,
            poll_interval_seconds=args.poll_interval_seconds,
        )
    except Exception as exc:  # noqa: BLE001
        print(f"::error::{exc}", file=sys.stderr)
        return 1
    print(f"Verified {args.repo} started workflow run {run_id} for event {args.event_type}.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
