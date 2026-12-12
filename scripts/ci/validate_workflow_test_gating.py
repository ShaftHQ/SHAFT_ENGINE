#!/usr/bin/env python3
"""Fail when a workflow test step can stay green on test failures (issue #6870).

shaft-engine's Surefire profile sets testFailureIgnore=true, and E2E steps use continue-on-error so reports
still publish. Either way the job only goes red if a later step asserts the results. This guard requires one.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
_MAVEN_TEST = re.compile(r"\bmvnw?\b[^\n]*\s(test|verify)\b")
_GRADLE_TEST = re.compile(r"\bgradlew?\b[^\n]*\stest\b")
_ASSERTION = re.compile(
    r"post-test-report|testng-results\.xml|surefire-reports|failsafe-reports|TEST-\*\.xml|summary\.json"
)
# Steps that are deliberately non-gating; each entry is "workflow:job:step name".
ALLOWED: frozenset[str] = frozenset()


def ignores_failures(root: Path, run: str) -> bool:
    """Whether a Maven test command reaches a module whose Surefire config sets testFailureIgnore."""
    selected = re.search(r"-pl\s+(\S+)", run)
    modules = selected.group(1).split(",") if selected else ["."]
    for module in modules:
        pom = root / module.strip("'\"") / "pom.xml"
        if pom.is_file() and "<testFailureIgnore>true</testFailureIgnore>" in pom.read_text(encoding="utf-8"):
            return True
    return False


def _step_text(step: dict) -> str:
    return " ".join(str(step.get(key, "")) for key in ("uses", "run", "with"))


def job_findings(root: Path, workflow: str, job_name: str, steps: list) -> list[str]:
    """Findings for one job's steps."""
    findings = []
    for index, step in enumerate(steps):
        if not isinstance(step, dict):
            continue
        run = str(step.get("run") or "")
        runs_tests = bool(_MAVEN_TEST.search(run) or _GRADLE_TEST.search(run)) and "skipTests" not in run
        if not runs_tests:
            continue
        masked = step.get("continue-on-error") is True or (_MAVEN_TEST.search(run) and ignores_failures(root, run))
        if not masked or f"{workflow}:{job_name}:{step.get('name')}" in ALLOWED:
            continue
        later = " ".join(_step_text(item) for item in steps[index + 1:] if isinstance(item, dict))
        if not _ASSERTION.search(later):
            findings.append(f"{workflow}: job {job_name}, step {step.get('name')!r} can pass with failing tests; "
                            "add a later result assertion (e.g. ./.github/actions/post-test-report)")
    return findings




def _wired_script_test_modules(root: Path) -> set[str]:
    """Return all tests.scripts.test_* modules wired in workflows or harness_pr_gate.py."""
    wired: set[str] = set()
    wf_dir = root / ".github/workflows"
    if wf_dir.is_dir():
        for wf in sorted(wf_dir.glob("*.yml")):
            doc = yaml.safe_load(wf.read_text(encoding="utf-8")) or {}
            for job in (doc.get("jobs") or {}).values():
                if not isinstance(job, dict):
                    continue
                for step in job.get("steps") or []:
                    if isinstance(step, dict):
                        run_txt = str(step.get("run") or "")
                        wired.update(re.findall(r"tests\.scripts\.(test_[A-Za-z0-9_]+)", run_txt))
    gate_py = root / "scripts/ci/harness_pr_gate.py"
    if gate_py.is_file():
        wired.update(re.findall(r"tests\.scripts\.(test_[A-Za-z0-9_]+)", gate_py.read_text(encoding="utf-8")))
    return wired


def pr_gate_path_filter_findings(root: Path = ROOT) -> list[str]:
    """Assert every literal tests/scripts/test_*.py in pr-gate.yml paths-filter exists and is wired."""
    pr_gate = root / ".github/workflows/pr-gate.yml"
    if not pr_gate.is_file():
        return []
    doc = yaml.safe_load(pr_gate.read_text(encoding="utf-8")) or {}
    changes_steps = ((doc.get("jobs") or {}).get("changes") or {}).get("steps") or []
    filters_raw = ""
    for step in changes_steps:
        if isinstance(step, dict) and step.get("id") == "filter":
            filters_raw = str((step.get("with") or {}).get("filters") or "")
            break
    if not filters_raw:
        return []
    filters_doc = yaml.safe_load(filters_raw) or {}
    wired = _wired_script_test_modules(root)
    findings: list[str] = []
    seen: set[str] = set()
    for group_patterns in filters_doc.values():
        if not isinstance(group_patterns, list):
            continue
        for pat in group_patterns:
            s = str(pat).strip()
            if not s.startswith("tests/scripts/test_") or not s.endswith(".py") or "*" in s or "?" in s:
                continue
            if s in seen:
                continue
            seen.add(s)
            if not (root / s).is_file():
                findings.append(f"pr-gate.yml: paths-filter references non-existent test {s!r}")
                continue
            if Path(s).stem not in wired:
                findings.append(f"pr-gate.yml: paths-filter test {s!r} is not wired to any CI runner or harness check")
    return findings

def validate(root: Path = ROOT) -> list[str]:
    """Return every masked test step across .github/workflows."""
    findings = []
    for path in sorted((root / ".github/workflows").glob("*.yml")):
        document = yaml.safe_load(path.read_text(encoding="utf-8")) or {}
        for job_name, job in (document.get("jobs") or {}).items():
            if isinstance(job, dict):
                findings.extend(job_findings(root, path.name, job_name, job.get("steps") or []))
    findings.extend(pr_gate_path_filter_findings(root))
    return findings


def main() -> int:
    """Exit 1 when any workflow test step can stay green on failures."""
    findings = validate()
    for finding in findings:
        print(f"::error::{finding}")
    if not findings:
        print("Workflow test gating OK: every masked test step has a later result assertion.")
    return 1 if findings else 0


if __name__ == "__main__":
    sys.exit(main())
