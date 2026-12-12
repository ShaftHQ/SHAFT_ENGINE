#!/usr/bin/env python3
"""Count-based and diff-scoped ratchet for archify code-analysis results (#8358).

Reads ``overview.json``, ``findings.json``, and ``module-graph.json`` from
``--out-dir`` and enforces:
1. Monotonic non-regression against ``.github/archify-baseline.json`` for
   aggregate rule counts, per-module rule counts, largest import cycle size,
   and maximum single-function complexity.
2. Shrink-tighten: when any tracked metric improves below its baseline, the run
   fails until ``--write`` lowers the baseline to lock progress in.
3. Diff-scoped complexity cap: any Java method added or modified relative to
   ``--base-ref`` (or ``--diff-file``) with cyclomatic complexity above
   ``--max-complexity`` (default 15) fails.
"""

from __future__ import annotations

import argparse
import collections
import json
import re
import shutil
import subprocess  # nosec B404 - fixed git argv only.
import sys
from pathlib import Path
from typing import Any, Iterable

REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_BASELINE = REPO_ROOT / ".github/archify-baseline.json"
DEFAULT_MAX_COMPLEXITY = 15
_HUNK_RE = re.compile(r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@")

DEFAULT_NOTES = {
    "spike_ticket_3": (
        "archify --baseline stores per-finding evidenceDigest.sha256 and re-raises "
        "accepted findings whenever any participating file changes (including all "
        "214 files in the shaft-engine cycle or any edit to an oversized file); "
        "--new-only compares only against a prior findings.json without monotonic "
        "count locking or diff-scoped <=15 enforcement. This ratchet script replaces both."
    ),
    "cross_check_ticket_6": (
        "jdeps -verbose:class on compiled shaft-engine/target/classes confirms the "
        "shaft-engine SCC (134 bytecode-coupled classes vs 214 source-import files, "
        "because source imports and SHAFT.Properties references widen the source graph) "
        "and identifies LocatorBuilder<->ShaftLocator at bytecode level."
    ),
}


def load_json(path: Path) -> dict[str, Any]:
    """Read and parse a UTF-8 JSON object."""
    return json.loads(path.read_text(encoding="utf-8"))


def _module_for_file(file_path: str, module_paths: list[str]) -> str:
    """Resolve the owning module id for a repository-relative file path."""
    normalized = file_path.replace("\\", "/")
    for mod_path in module_paths:
        prefix = mod_path.rstrip("/") + "/"
        if normalized.startswith(prefix):
            return mod_path.replace("/", "-")
    return normalized.split("/", 1)[0]


def _cycle_module(files: list[str], module_paths: list[str]) -> str:
    """Resolve the module owning an import-cycle file list."""
    owners = {_module_for_file(path, module_paths) for path in files if path}
    if len(owners) == 1:
        return next(iter(owners))
    return "multi-module" if owners else "unknown"


def _complexity_bucket(diag: dict[str, Any]) -> tuple[str, str]:
    """Return (rule_key, module_suffix) for a complexity/function diagnostic."""
    severity = str(diag.get("severity") or "info")
    comp = int((diag.get("evidence") or {}).get("complexity") or 0)
    if severity == "warning":
        suffix = "warning_complexity_ge_25" if comp >= 25 else "warning_nesting_only"
        return "complexity/function::warning", suffix
    return "complexity/function::info", ""


def _record_concentration(
    diag: dict[str, Any],
    module_paths: list[str],
    rule_counts: collections.Counter[str],
    module_counts: collections.Counter[str],
    oversized_files: list[str],
) -> None:
    """Accumulate one coupling/concentration finding into rule and module counters."""
    subject = diag.get("subject") or {}
    severity = str(diag.get("severity") or "warning")
    if "file" in subject:
        file_path = str(subject["file"])
        oversized_files.append(file_path)
        rule_counts["coupling/concentration::file"] += 1
        module = _module_for_file(file_path, module_paths)
        module_counts[f"{module}::coupling/concentration::file"] += 1
        return
    if "module" in subject:
        module = str(subject["module"])
        key = f"coupling/concentration::module_{severity}"
        rule_counts[key] += 1
        module_counts[f"{module}::{key}"] += 1


def summarize_run(out_dir: Path) -> dict[str, Any]:
    """Summarize archify overview, findings, and module-graph outputs into ratchet counts."""
    overview = load_json(out_dir / "overview.json")
    findings = load_json(out_dir / "findings.json")
    graph = load_json(out_dir / "module-graph.json")

    module_paths = sorted(
        (str(m.get("path") or m.get("id") or "") for m in graph.get("modules", [])),
        key=len,
        reverse=True,
    )
    rule_counts: collections.Counter[str] = collections.Counter()
    module_counts: collections.Counter[str] = collections.Counter()
    oversized_files: list[str] = []
    max_cycle = 0
    max_complexity = 0

    for diag in findings.get("diagnostics", []):
        code = str(diag.get("code") or "")
        subject = diag.get("subject") or {}
        if code == "complexity/function":
            comp = int((diag.get("evidence") or {}).get("complexity") or 0)
            max_complexity = max(max_complexity, comp)
            rule_key, extra_key = _complexity_bucket(diag)
            rule_counts[rule_key] += 1
            if extra_key:
                rule_counts[f"complexity/function::{extra_key}"] += 1
            module = _module_for_file(str(subject.get("file") or ""), module_paths)
            module_counts[f"{module}::{rule_key}"] += 1
        elif code == "coupling/concentration":
            _record_concentration(diag, module_paths, rule_counts, module_counts, oversized_files)
        elif code == "coupling/import-cycle":
            files = [str(item) for item in (subject.get("files") or [])]
            max_cycle = max(max_cycle, len(files))
            rule_counts["coupling/import-cycle::warning"] += 1
            module = _cycle_module(files, module_paths)
            module_counts[f"{module}::coupling/import-cycle::warning"] += 1

    analyzed = int(((overview.get("coverage") or {}).get("files") or {}).get("analyzed") or 0)
    return {
        "schema_version": 1,
        "analyzed_files": analyzed,
        "max_import_cycle_files": max_cycle,
        "max_function_complexity": max_complexity,
        "rule_counts": dict(sorted(rule_counts.items())),
        "module_rule_counts": dict(sorted(module_counts.items())),
        "oversized_files": sorted(oversized_files),
    }


def _compare_scalar(name: str, current: int, allowed: int, regressions: list[str], stale: list[str]) -> None:
    if current > allowed:
        regressions.append(f"{name}: {current} > baseline {allowed}")
    elif current < allowed:
        stale.append(f"{name}: {current} < baseline {allowed}")


def _compare_map(
    prefix: str,
    current: dict[str, int],
    allowed: dict[str, int],
    regressions: list[str],
    stale: list[str],
) -> None:
    for key in sorted(set(current) | set(allowed)):
        curr_val = int(current.get(key, 0))
        base_val = int(allowed.get(key, 0))
        if curr_val > base_val:
            regressions.append(f"{prefix}[{key}]: {curr_val} > baseline {base_val}")
        elif curr_val < base_val:
            stale.append(f"{prefix}[{key}]: {curr_val} < baseline {base_val}")


def compare_baseline(current: dict[str, Any], baseline: dict[str, Any]) -> tuple[list[str], list[str]]:
    """Return (regressions, stale_entries) comparing ``current`` against ``baseline``."""
    regressions: list[str] = []
    stale: list[str] = []
    _compare_scalar(
        "max_import_cycle_files",
        int(current.get("max_import_cycle_files", 0)),
        int(baseline.get("max_import_cycle_files", 0)),
        regressions,
        stale,
    )
    _compare_scalar(
        "max_function_complexity",
        int(current.get("max_function_complexity", 0)),
        int(baseline.get("max_function_complexity", 0)),
        regressions,
        stale,
    )
    _compare_map("rule_counts", current.get("rule_counts", {}), baseline.get("rule_counts", {}), regressions, stale)
    _compare_map(
        "module_rule_counts",
        current.get("module_rule_counts", {}),
        baseline.get("module_rule_counts", {}),
        regressions,
        stale,
    )
    return regressions, stale


def parse_diff_lines(diff_text: str, untracked_paths: Iterable[str] = ()) -> dict[str, set[int]]:
    """Return {repo_rel_path: changed_1_based_lines} for Java files from a unified -U0 diff."""
    changed: dict[str, set[int]] = {}
    current: str | None = None
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            target = line[4:].strip()
            rel = target[2:] if target.startswith("b/") else target
            current = rel if rel != "/dev/null" and rel.endswith(".java") else None
            continue
        match = _HUNK_RE.match(line)
        if current and match:
            start = int(match.group(1))
            count = int(match.group(2) or "1")
            if count > 0:
                changed.setdefault(current, set()).update(range(start, start + count))
    for raw in untracked_paths:
        rel = raw.replace("\\", "/")
        if rel.endswith(".java"):
            changed[rel] = {0}
    return changed


def _git(root: Path, *args: str) -> str:
    git = shutil.which("git")
    if git is None:
        return ""
    completed = subprocess.run(  # nosec B603 - resolved git binary, fixed args
        [git, *args],
        cwd=root,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
        check=False,
    )
    return completed.stdout if completed.returncode == 0 else ""


def git_changed_java_lines(root: Path, base_ref: str) -> dict[str, set[int]]:
    """Collect added/modified Java lines against ``base_ref`` plus untracked Java files."""
    merge_base = _git(root, "merge-base", base_ref, "HEAD").strip() or base_ref
    diff_text = _git(root, "diff", "-U0", "--no-color", merge_base, "--", "*.java")
    untracked = _git(root, "ls-files", "--others", "--exclude-standard", "--", "*.java").splitlines()
    return parse_diff_lines(diff_text, untracked)


def find_complex_changed_methods(
    findings: dict[str, Any],
    changed_lines: dict[str, set[int]],
    max_complexity: int = DEFAULT_MAX_COMPLEXITY,
) -> list[str]:
    """Flag any changed or new Java method whose cyclomatic complexity exceeds ``max_complexity``."""
    violations: list[str] = []
    for diag in findings.get("diagnostics", []):
        if diag.get("code") != "complexity/function":
            continue
        comp = int((diag.get("evidence") or {}).get("complexity") or 0)
        if comp <= max_complexity:
            continue
        subject = diag.get("subject") or {}
        file_path = str(subject.get("file") or "").replace("\\", "/")
        lines = changed_lines.get(file_path)
        if not lines:
            continue
        start = int(subject.get("line") or 0)
        end = int(subject.get("endLine") or start)
        if 0 in lines or any(start <= ln <= end for ln in lines):
            fn = str(subject.get("function") or "<unknown>")
            violations.append(f"{file_path}:{start} {fn} has complexity {comp} > {max_complexity}")
    return violations


def write_baseline(path: Path, summary: dict[str, Any]) -> None:
    """Write ``summary`` to ``path``, preserving existing ``notes`` or seeding ``DEFAULT_NOTES``."""
    notes = DEFAULT_NOTES
    if path.exists():
        try:
            existing = load_json(path)
            if isinstance(existing.get("notes"), dict):
                notes = existing["notes"]
        except (OSError, ValueError):
            # Fall back to DEFAULT_NOTES when regenerating over a missing/corrupt baseline.
            pass
    payload = {**summary, "notes": notes}
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")


def _resolve_changed_lines(args: argparse.Namespace) -> dict[str, set[int]] | None:
    if args.diff_file is not None:
        return parse_diff_lines(args.diff_file.read_text(encoding="utf-8", errors="replace"))
    if args.base_ref:
        return git_changed_java_lines(args.root, args.base_ref)
    return None


def main(argv: list[str] | None = None) -> int:
    """Run the archify count and diff-scoped complexity ratchet."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out-dir", required=True, type=Path, help="directory containing archify JSON outputs")
    parser.add_argument("--baseline", type=Path, default=DEFAULT_BASELINE, help="path to archify-baseline.json")
    parser.add_argument("--write", action="store_true", help="write or update the baseline file and exit 0")
    parser.add_argument("--base-ref", default="", help="git base ref/SHA for diff-scoped complexity <= 15")
    parser.add_argument("--diff-file", type=Path, default=None, help="optional unified -U0 diff file")
    parser.add_argument("--max-complexity", type=int, default=DEFAULT_MAX_COMPLEXITY)
    parser.add_argument("--root", type=Path, default=REPO_ROOT)
    args = parser.parse_args(argv)

    summary = summarize_run(args.out_dir)
    if args.write:
        write_baseline(args.baseline, summary)
        print(
            f"archify baseline written: analyzed={summary['analyzed_files']}, "
            f"max_cycle={summary['max_import_cycle_files']}, "
            f"max_complexity={summary['max_function_complexity']}"
        )
        return 0

    baseline = load_json(args.baseline)
    regressions, stale = compare_baseline(summary, baseline)
    changed_violations: list[str] = []
    changed_lines = _resolve_changed_lines(args)
    if changed_lines is not None:
        findings = load_json(args.out_dir / "findings.json")
        changed_violations = find_complex_changed_methods(findings, changed_lines, args.max_complexity)

    for item in regressions:
        print(f"::error::archify regression: {item}", file=sys.stderr)
    for item in changed_violations:
        print(f"::error::archify changed-method complexity > {args.max_complexity}: {item}", file=sys.stderr)
    if stale:
        print(
            "archify metrics improved; lower .github/archify-baseline.json with "
            "`python3 scripts/ci/archify_ratchet.py --out-dir <dir> --write`:",
            file=sys.stderr,
        )
        for item in stale:
            print(f"  {item}", file=sys.stderr)

    if regressions or stale or changed_violations:
        return 1
    print(
        f"archify ratchet OK: analyzed={summary['analyzed_files']}, "
        f"max_cycle={summary['max_import_cycle_files']}, "
        f"max_complexity={summary['max_function_complexity']}"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
