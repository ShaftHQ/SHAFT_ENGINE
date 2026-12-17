#!/usr/bin/env python3
"""Shift-left JaCoCo diff-coverage checker against Codecov patch thresholds (#8434).

Inspects changed ``*/src/main/java/**/*.java`` lines against each touched Maven
module's ``target/jacoco/jacoco.xml`` (falling back to
``report-aggregate/target/site/jacoco-aggregate/jacoco.xml``), evaluating line +
branch patch coverage across Codecov's ``default`` (``!shaft-mcp/``) and
``shaft-mcp`` boundaries.
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import re
import shutil
import subprocess  # nosec B404 - fixed git argv only.
import sys
import xml.etree.ElementTree as ET  # nosec B405 - trusted local build output only.
from dataclasses import dataclass, field
from pathlib import Path

DEFAULT_PATCH_THRESHOLD = 80.0
_HUNK = re.compile(r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@")


def _pit_diff_scope():
    spec = importlib.util.spec_from_file_location(
        "pit_diff_scope", Path(__file__).with_name("pit_diff_scope.py")
    )
    if spec is None or spec.loader is None:
        raise ImportError("Unable to load pit_diff_scope.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def _git(root: Path, *args: str) -> str | None:
    git = shutil.which("git")
    if git is None:
        return None
    try:
        completed = subprocess.run(  # nosec B603 - resolved git binary and fixed argv.
            [git, *args], cwd=root, capture_output=True, text=True, check=False
        )
    except OSError:
        return None
    return completed.stdout if completed.returncode == 0 else None


def _is_main_java_parts(parts: list[str], reactor: set[str] | None) -> bool:
    if len(parts) < 5 or parts[1:4] != ["src", "main", "java"]:
        return False
    filename = parts[-1]
    if not filename.endswith(".java") or filename in ("package-info.java", "module-info.java"):
        return False
    return reactor is None or parts[0] in reactor


def parse_diff_lines(diff_text: str, reactor: set[str] | None = None) -> dict[str, dict[str, set[int]]]:
    """Parse ``git diff -U0`` output into ``{module: {rel_path: {line_numbers}}}``."""
    changed: dict[str, dict[str, set[int]]] = {}
    current_module: str | None = None
    current_path: str | None = None
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            raw = line[4:].strip()
            rel = raw[2:] if raw.startswith("b/") else None
            parts = rel.split("/") if rel else []
            if rel and _is_main_java_parts(parts, reactor):
                current_module, current_path = parts[0], rel
            else:
                current_module, current_path = None, None
            continue
        match = _HUNK.match(line)
        if current_module and current_path and match:
            start = int(match.group(1))
            count = int(match.group(2) or "1")
            if count > 0:
                changed.setdefault(current_module, {}).setdefault(current_path, set()).update(
                    range(start, start + count)
                )
    return changed


def collect_changed_java_lines(root: Path, base: str = "origin/main") -> dict[str, dict[str, set[int]]]:
    """Return changed main Java line numbers grouped by Maven module."""
    reactor = _pit_diff_scope().reactor_modules(root / "pom.xml")
    if ".." in base:
        diff_text = _git(root, "diff", "-U0", "--no-color", base)
    else:
        merge_base = (_git(root, "merge-base", base, "HEAD") or "").strip()
        diff_text = _git(root, "diff", "-U0", "--no-color", merge_base or base)
    if diff_text is None:
        raise RuntimeError(f"Unable to compute git diff against base ref {base!r}")
    changed = parse_diff_lines(diff_text, reactor=reactor)
    untracked = _git(root, "ls-files", "--others", "--exclude-standard")
    if untracked is None:
        raise RuntimeError(f"Unable to list untracked files under {root}")
    for rel in untracked.splitlines():
        parts = rel.strip().split("/")
        if not _is_main_java_parts(parts, reactor):
            continue
        path = root / rel
        if path.is_file():
            line_count = len(path.read_text(encoding="utf-8", errors="replace").splitlines())
            if line_count > 0:
                changed.setdefault(parts[0], {}).setdefault(rel, set()).update(range(1, line_count + 1))
    return changed


def _parse_patch_target_fallback(text: str) -> float | None:
    """Indentation-aware fallback to read coverage.status.patch.default.target."""
    path: list[tuple[int, str]] = []
    for raw in text.splitlines():
        stripped = raw.split("#", 1)[0].strip()
        if not stripped or ":" not in stripped or stripped.startswith("-"):
            continue
        indent = len(raw) - len(raw.lstrip(" "))
        key, _, val = stripped.partition(":")
        key = key.strip()
        val = val.strip().strip("'\"")
        while path and path[-1][0] >= indent:
            path.pop()
        if not val:
            path.append((indent, key))
            continue
        if [name for _, name in path] == ["coverage", "status", "patch", "default"] and key == "target":
            cleaned = val[:-1].strip() if val.endswith("%") else val
            try:
                return float(cleaned)
            except ValueError:
                return None
    return None


def patch_threshold_from_codecov(root: Path, default: float = DEFAULT_PATCH_THRESHOLD) -> float:
    """Read patch coverage target percentage from ``codecov.yml`` when present."""
    codecov = root / "codecov.yml"
    if not codecov.is_file():
        return default
    text = codecov.read_text(encoding="utf-8")
    try:
        import yaml  # type: ignore[import-untyped]

        data = yaml.safe_load(text) or {}
        target = data.get("coverage", {}).get("status", {}).get("patch", {}).get("default", {}).get("target")
        if isinstance(target, (int, float)):
            return float(target)
        if isinstance(target, str) and target.rstrip().endswith("%"):
            return float(target.rstrip()[:-1])
    except (ImportError, ValueError, TypeError, AttributeError):
        pass  # Fallback to indentation-aware parser when PyYAML is unavailable or target is non-numeric.
    parsed = _parse_patch_target_fallback(text)
    return parsed if parsed is not None else default


def _report_path_for_module(root: Path, module: str) -> Path | None:
    per_module = root / module / "target" / "jacoco" / "jacoco.xml"
    if per_module.is_file():
        return per_module
    aggregate = root / "report-aggregate" / "target" / "site" / "jacoco-aggregate" / "jacoco.xml"
    if aggregate.is_file():
        return aggregate
    return None


def _select_packages(root_elem: ET.Element, module: str | None) -> list[ET.Element]:
    groups = root_elem.findall("group")
    if module and groups:
        matched = [
            group
            for group in groups
            if group.get("name") == module or (group.get("name") or "").endswith(f":{module}")
        ]
        return [pkg for group in matched for pkg in group.findall("package")]
    return list(root_elem.iter("package"))


def parse_jacoco_xml(
    xml_path: Path, module: str | None = None
) -> dict[tuple[str, str], dict[int, tuple[int, int, int, int]]]:
    """Parse JaCoCo XML into ``{(package, sourcefile): {line_nr: (mi, ci, mb, cb)}}``."""
    root_elem = ET.parse(xml_path).getroot()  # nosec B314 - trusted local build output.
    sources: dict[tuple[str, str], dict[int, tuple[int, int, int, int]]] = {}
    for pkg in _select_packages(root_elem, module):
        pkg_name = pkg.get("name", "")
        for src in pkg.findall("sourcefile"):
            src_name = src.get("name", "")
            lines = sources.setdefault((pkg_name, src_name), {})
            for line_elem in src.findall("line"):
                nr = int(line_elem.get("nr", "0"))
                lines[nr] = (
                    int(line_elem.get("mi", "0")),
                    int(line_elem.get("ci", "0")),
                    int(line_elem.get("mb", "0")),
                    int(line_elem.get("cb", "0")),
                )
    return sources


def boundary_for_module(module: str) -> str:
    """Map a Maven module to its Codecov coverage boundary (``shaft-mcp`` vs ``default``)."""
    return "shaft-mcp" if module == "shaft-mcp" else "default"


@dataclass(frozen=True)
class UncoveredLine:
    """A changed executable line with missed line or branch coverage."""

    file: str
    line: int
    mi: int
    ci: int
    mb: int
    cb: int

    def detail(self) -> str:
        line_state = "missed" if self.ci == 0 and self.mi > 0 else "covered"
        total_branches = self.cb + self.mb
        if total_branches > 0:
            return f"line={line_state}, branches={self.cb}/{total_branches} (missed={self.mb})"
        return f"line={line_state}"


@dataclass
class BoundaryStats:
    """Aggregated line + branch patch coverage counters for one Codecov boundary."""

    name: str
    lines_covered: int = 0
    lines_missed: int = 0
    branches_covered: int = 0
    branches_missed: int = 0
    modules: list[str] = field(default_factory=list)

    @property
    def covered(self) -> int:
        return self.lines_covered + self.branches_covered

    @property
    def missed(self) -> int:
        return self.lines_missed + self.branches_missed

    @property
    def total(self) -> int:
        return self.covered + self.missed

    @property
    def coverage_pct(self) -> float:
        return 100.0 if self.total == 0 else (100.0 * self.covered / self.total)


@dataclass(frozen=True)
class DiffCoverageReport:
    """Result of evaluating JaCoCo diff coverage across changed modules."""

    threshold: float
    boundaries: dict[str, BoundaryStats]
    missing_modules: list[str]
    uncovered_lines: list[UncoveredLine]
    total_changed_lines: int

    @property
    def below_threshold_boundaries(self) -> list[str]:
        return [
            name
            for name, stats in sorted(self.boundaries.items())
            if stats.total > 0 and stats.coverage_pct < self.threshold
        ]

    @property
    def passed(self) -> bool:
        return not self.missing_modules and not self.below_threshold_boundaries


def _accumulate_file_lines(
    rel_path: str,
    line_numbers: set[int],
    line_map: dict[int, tuple[int, int, int, int]],
    stats: BoundaryStats,
    uncovered: list[UncoveredLine],
) -> None:
    for nr in sorted(line_numbers):
        metrics = line_map.get(nr)
        if metrics is None:
            continue
        mi, ci, mb, cb = metrics
        if mi + ci > 0:
            if ci > 0:
                stats.lines_covered += 1
            else:
                stats.lines_missed += 1
        stats.branches_covered += cb
        stats.branches_missed += mb
        if (mi > 0 and ci == 0) or mb > 0:
            uncovered.append(UncoveredLine(rel_path, nr, mi, ci, mb, cb))


def evaluate_diff_coverage(
    root: Path,
    base: str = "origin/main",
    threshold: float | None = None,
    changed: dict[str, dict[str, set[int]]] | None = None,
) -> DiffCoverageReport:
    """Compute JaCoCo line + branch diff coverage for changed main Java lines."""
    resolved_threshold = patch_threshold_from_codecov(root) if threshold is None else float(threshold)
    changed_map = collect_changed_java_lines(root, base) if changed is None else changed
    total_changed_lines = sum(
        len(lines) for files in changed_map.values() for lines in files.values()
    )
    boundaries: dict[str, BoundaryStats] = {}
    missing_modules: list[str] = []
    uncovered: list[UncoveredLine] = []

    for module in sorted(changed_map):
        xml_path = _report_path_for_module(root, module)
        if xml_path is None:
            missing_modules.append(module)
            continue
        b_name = boundary_for_module(module)
        stats = boundaries.setdefault(b_name, BoundaryStats(b_name))
        if module not in stats.modules:
            stats.modules.append(module)
        parsed = parse_jacoco_xml(xml_path, module=module)
        for rel_path, line_numbers in sorted(changed_map[module].items()):
            parts = rel_path.split("/")
            pkg_name = "/".join(parts[4:-1])
            src_name = parts[-1]
            _accumulate_file_lines(
                rel_path, line_numbers, parsed.get((pkg_name, src_name), {}), stats, uncovered
            )

    return DiffCoverageReport(
        threshold=resolved_threshold,
        boundaries=boundaries,
        missing_modules=missing_modules,
        uncovered_lines=uncovered,
        total_changed_lines=total_changed_lines,
    )


def format_human(report: DiffCoverageReport, advisory: bool = False) -> str:
    """Render human-readable diff-coverage summary."""
    if report.total_changed_lines == 0:
        return "jacoco-diff: no changed main Java lines; pass\n"
    lines: list[str] = []
    for name in sorted(report.boundaries):
        stats = report.boundaries[name]
        status = "PASS" if stats.coverage_pct >= report.threshold or stats.total == 0 else "FAIL"
        lines.append(
            f"jacoco-diff [{name}] {status}: {stats.coverage_pct:.2f}% "
            f"({stats.covered}/{stats.total}; lines={stats.lines_covered}/{stats.lines_covered + stats.lines_missed}, "
            f"branches={stats.branches_covered}/{stats.branches_covered + stats.branches_missed}) "
            f"target={report.threshold:.2f}% modules={','.join(stats.modules)}"
        )
    for module in report.missing_modules:
        mode = "advisory skip" if advisory else "missing report"
        lines.append(
            f"jacoco-diff: {mode} for `{module}` (expected {module}/target/jacoco/jacoco.xml)"
        )
    if report.uncovered_lines:
        lines.append("Uncovered changed lines:")
        for item in report.uncovered_lines:
            lines.append(f"  {item.file}:{item.line} ({item.detail()})")
    return "\n".join(lines) + "\n"


def format_json(report: DiffCoverageReport, advisory: bool = False) -> str:
    """Render JSON diff-coverage report."""
    payload = {
        "threshold": report.threshold,
        "advisory": advisory,
        "passed": True if advisory else report.passed,
        "totalChangedLines": report.total_changed_lines,
        "missingModules": report.missing_modules,
        "belowThresholdBoundaries": report.below_threshold_boundaries,
        "boundaries": {
            name: {
                "modules": stats.modules,
                "linesCovered": stats.lines_covered,
                "linesMissed": stats.lines_missed,
                "branchesCovered": stats.branches_covered,
                "branchesMissed": stats.branches_missed,
                "coveragePct": round(stats.coverage_pct, 2),
            }
            for name, stats in sorted(report.boundaries.items())
        },
        "uncoveredLines": [
            {
                "file": item.file,
                "line": item.line,
                "mi": item.mi,
                "ci": item.ci,
                "mb": item.mb,
                "cb": item.cb,
            }
            for item in report.uncovered_lines
        ],
    }
    return json.dumps(payload, indent=2) + "\n"


def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for shift-left JaCoCo diff-coverage verification."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", type=Path, default=Path.cwd(), help="Repository root directory")
    parser.add_argument("--base", default="origin/main", help="Git base ref for diffing (default: origin/main)")
    parser.add_argument("--threshold", type=float, default=None, help="Override patch coverage percentage target")
    parser.add_argument("--advisory", action="store_true", help="Report findings without failing exit status")
    parser.add_argument("--json", action="store_true", dest="as_json", help="Emit machine-readable JSON summary")
    args = parser.parse_args(argv)

    try:
        report = evaluate_diff_coverage(args.root.resolve(), base=args.base, threshold=args.threshold)
    except RuntimeError as exc:
        print(f"jacoco-diff: {exc}", file=sys.stderr)
        return 2
    output = format_json(report, advisory=args.advisory) if args.as_json else format_human(report, advisory=args.advisory)
    stream = sys.stdout if args.as_json or args.advisory or report.passed else sys.stderr
    print(output, end="", file=stream)

    if args.advisory:
        return 0
    if report.missing_modules:
        return 2
    return 0 if report.passed else 1


if __name__ == "__main__":
    raise SystemExit(main())
