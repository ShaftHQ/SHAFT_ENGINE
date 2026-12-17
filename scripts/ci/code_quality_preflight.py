#!/usr/bin/env python3
"""Local mirror of the static-analysis findings that block merge after CI is green.

Codacy and GitHub code quality run only after a push, so each finding costs a
full CI cycle. This stdlib-only check flags the same classes on the Python lines
a branch changes, before the push:

- complexity: a function whose McCabe complexity exceeds the gate (Codacy MC0001)
- empty-except: an ``except`` that only passes, with no comment saying why
- unnecessary-lambda: ``lambda x: f(x)`` that should be ``f``
- f-string-without-placeholders: an f-string with nothing to format (F541)
- weak-assert: ``assertTrue``/``assertFalse`` wrapping a comparison or ``in``
  (prefer ``assertGreater``/``assertIn``/etc. for informative failures)

and, on the Java methods a branch changes:

- npath: a method whose PMD NPath exceeds the gate (Codacy NPathComplexity),
  estimated by ``scripts/ci/java_npath.py``
- java-length-gt-zero: ``Assert.assertTrue(x.length() > 0)`` /
  ``x.size() > 0`` (GitHub code-quality "Container size compared to zero" /
  "Useless comparison"); prefer ``assertFalse(x.isEmpty())``

``chaos-engine/vendor/`` is an upstream copy. It is not checked. Scripts we
own, including this directory, still are.

Usage: ``python3 scripts/ci/code_quality_preflight.py [--base REF] [paths...]``
"""

from __future__ import annotations

import argparse
import ast
import importlib.util
import re
import shutil
import subprocess  # nosec B404 - fixed git argv only.
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

MAX_COMPLEXITY = 15
MAX_NPATH = 200
# Codacy / github-code-quality: AssertTrue(expr.length() > 0) on String/Collection.
_JAVA_LENGTH_GT_ZERO = re.compile(
    r"assertTrue\s*\(\s*[^;]*?\.(?:length|size)\s*\(\s*\)\s*>\s*0\s*\)",
    re.IGNORECASE,
)
_SOURCES = (".py", ".java")
_SET_ACCESSIBLE = re.compile(r"\.setAccessible\s*\(\s*true\s*\)")
_IMPORT_SIMPLE = re.compile(r"^\s*import\s+(?!static\b)([a-zA-Z0-9_.]+\.([A-Z][A-Za-z0-9_]*))\s*;")
_JAVA_SCRUB = re.compile(
    r"//[^\n]*|/\*[\s\S]*?\*/"
    r'|"""(?:\\.|(?!""")[\s\S])*?(?:"""|\Z)'
    r'|"(?:\\.|[^"\\\n])*"?'
    r"|'(?:\\.|[^'\\\n])*'?"
)
_HADOLINT_DL3008 = re.compile(r"^\s*#\s*hadolint\s+ignore\s*=[^\n]*\bDL3008\b", re.IGNORECASE)
_DOCKER_RUN = re.compile(r"^\s*RUN\b", re.IGNORECASE)
_APT_INSTALL = re.compile(r"\bapt-get(?:\s+(?:-[oO]\s+\S+|-\S+))*\s+install\b([^;&|\n#]*)")
_HUNK = re.compile(r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@")
_BRANCHES = (ast.If, ast.For, ast.AsyncFor, ast.While, ast.ExceptHandler, ast.match_case)


def _is_checked_source(name: str) -> bool:
    base = name.rsplit("/", 1)[-1]
    return name.endswith(_SOURCES) or base == "Dockerfile" or base.startswith("Dockerfile.")


def _scrub_java_lines(source: str) -> list[str]:
    return _JAVA_SCRUB.sub(
        lambda m: ('""' if m.group(0).startswith(('"', "'")) else " ") + "\n" * m.group(0).count("\n"),
        source,
    ).splitlines()


def _imported_fqns(code_lines: list[str]) -> dict[str, tuple[str, re.Pattern[str]]]:
    mapping: dict[str, tuple[str, re.Pattern[str]]] = {}
    for line in code_lines:
        match = _IMPORT_SIMPLE.match(line)
        if match:
            fqn = match.group(1)
            mapping[fqn] = (match.group(2), re.compile(rf"(?<![\w.]){re.escape(fqn)}(?!\w)"))
    return mapping


def _java_line_hygiene(
    raw_line: str, code_line: str, lineno: int, display: str, imported: dict[str, tuple[str, re.Pattern[str]]]
) -> list[str]:
    stripped = code_line.strip()
    if not stripped or stripped.startswith(("import ", "package ")) or "NOPMD" in raw_line:
        return []
    out: list[str] = []
    if _SET_ACCESSIBLE.search(code_line):
        out.append(
            f"{display}:{lineno} java-avoid-accessibility-alteration: "
            "`.setAccessible(true)` trips PMD AvoidAccessibilityAlteration; use package-private access instead"
        )
    for fqn, (simple, pat) in imported.items():
        if pat.search(code_line):
            out.append(f"{display}:{lineno} java-unnecessary-fqn: `{fqn}` is already imported; use `{simple}`")
            break
    return out


def _consume_docker_instruction(
    raw_lines: list[str], idx: int, ignored: bool
) -> tuple[int, int, set[int], str, bool]:
    start_ln, span, parts = idx + 1, set(), []
    while idx < len(raw_lines):
        cur = raw_lines[idx]
        span.add(idx + 1)
        idx += 1
        if cur.strip().startswith("#"):
            ignored = ignored or bool(_HADOLINT_DL3008.match(cur))
            continue
        rstripped = cur.rstrip()
        if rstripped.endswith("\\"):
            parts.append(rstripped[:-1])
            continue
        parts.append(cur)
        break
    return idx, start_ln, span, " ".join(parts), ignored


def _apt_unpinned(joined: str) -> bool:
    for m in _APT_INSTALL.finditer(joined):
        skip, pkgs = False, []
        for tok in m.group(1).split():
            if skip:
                skip = False
            elif tok in ("-o", "--option", "-t", "--target-release", "-c", "--config-file"):
                skip = True
            elif not tok.startswith("-") and tok != "\\" and not tok.endswith(".deb") and "/" not in tok:
                pkgs.append(tok)
        if any("=" not in pkg for pkg in pkgs):
            return True
    return False


def dockerfile_findings(path: Path, lines: set[int], display: str) -> list[str]:
    """Flag unpinned apt-get install commands without per-RUN `# hadolint ignore=DL3008` (#8286)."""
    try:
        raw_lines = path.read_text(encoding="utf-8").splitlines()
    except (OSError, UnicodeDecodeError):
        return []
    findings, pending_ignore, idx = [], False, 0
    while idx < len(raw_lines):
        raw = raw_lines[idx]
        stripped = raw.strip()
        if not stripped or stripped.startswith("#"):
            pending_ignore = bool(stripped) and (pending_ignore or bool(_HADOLINT_DL3008.match(raw)))
            idx += 1
            continue
        idx, start_ln, span, joined, ignored = _consume_docker_instruction(raw_lines, idx, pending_ignore)
        pending_ignore = False
        if not ignored and _DOCKER_RUN.match(joined) and (0 in lines or (span & lines)) and _apt_unpinned(joined):
            findings.append(
                f"{display}:{start_ln} dockerfile-dl3008: unpinned `apt-get install` package(s); "
                "pin versions or document `# hadolint ignore=DL3008` above the RUN instruction"
            )
    return findings


def _git(root: Path, *args: str) -> str | None:
    git = shutil.which("git")
    if git is None:
        return None
    try:
        completed = subprocess.run(  # nosec B603 - absolute git from shutil.which, fixed argv.
            [git, *args], cwd=root, capture_output=True, text=True, check=False
        )
    except OSError:
        return None
    return completed.stdout if completed.returncode == 0 else None


def changed_python_lines(root: Path, base: str = "origin/main") -> dict[str, set[int]]:
    """Added or modified Python and Java lines versus the merge base, worktree included."""
    merge_base = (_git(root, "merge-base", base, "HEAD") or "").strip()
    diff = _git(root, "diff", "-U0", "--no-color", merge_base) if merge_base else None
    changed: dict[str, set[int]] = {}
    current: str | None = None
    for line in (diff or "").splitlines():
        if line.startswith("+++ "):
            name = line[4:].strip()
            current = name[2:] if name.startswith("b/") and _is_checked_source(name[2:]) else None
            continue
        match = _HUNK.match(line)
        if current and match:
            start, count = int(match.group(1)), int(match.group(2) or "1")
            changed.setdefault(current, set()).update(range(start, start + count))
    for name in (_git(root, "ls-files", "--others", "--exclude-standard") or "").splitlines():
        if _is_checked_source(name):
            changed[name] = {0}  # untracked: whole file is new
    return changed


def complexity(function: ast.AST) -> int:
    """McCabe complexity of one function body, not counting nested functions.

    Counts decision statements only (no boolean operators, conditional
    expressions or comprehensions), which reproduces Codacy's MC0001 numbers.
    """
    score = 1
    stack = list(ast.iter_child_nodes(function))
    while stack:
        node = stack.pop()
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda, ast.ClassDef)):
            continue
        if isinstance(node, _BRANCHES):
            score += 1
        if isinstance(node, (ast.For, ast.AsyncFor, ast.While, ast.Try)) and node.orelse:
            score += 1
        stack.extend(ast.iter_child_nodes(node))
    return score


def _touches(node: ast.AST, lines: set[int]) -> bool:
    if 0 in lines:
        return True
    end = getattr(node, "end_lineno", None) or node.lineno
    return any(node.lineno <= line <= end for line in lines)


def _is_unnecessary_lambda(node: ast.Lambda) -> bool:
    args = node.args
    if args.defaults or args.kw_defaults or args.vararg or args.kwarg or args.kwonlyargs or args.posonlyargs:
        return False
    call = node.body
    if not isinstance(call, ast.Call) or call.keywords:
        return False
    names = [arg.arg for arg in args.args]
    passed = [item.id if isinstance(item, ast.Name) else None for item in call.args]
    if names != passed:
        return False
    # The callee must not use the lambda's own parameters (e.g. lambda x: x.f(x)).
    return not any(isinstance(item, ast.Name) and item.id in names for item in ast.walk(call.func))


def _has_comment(source_lines: list[str], node: ast.ExceptHandler) -> bool:
    end = getattr(node, "end_lineno", None) or node.lineno
    return any("#" in source_lines[index - 1] for index in range(node.lineno, min(end, len(source_lines)) + 1))


_ASSERT_OPS = {
    (True, ast.Eq): "assertEqual",
    (True, ast.NotEq): "assertNotEqual",
    (True, ast.Lt): "assertLess",
    (True, ast.LtE): "assertLessEqual",
    (True, ast.Gt): "assertGreater",
    (True, ast.GtE): "assertGreaterEqual",
    (True, ast.In): "assertIn",
    (True, ast.NotIn): "assertNotIn",
    (True, ast.Is): "assertIs",
    (True, ast.IsNot): "assertIsNot",
    (False, ast.Eq): "assertNotEqual",
    (False, ast.NotEq): "assertEqual",
    (False, ast.Lt): "assertGreaterEqual",
    (False, ast.LtE): "assertGreater",
    (False, ast.Gt): "assertLessEqual",
    (False, ast.GtE): "assertLess",
    (False, ast.In): "assertNotIn",
    (False, ast.NotIn): "assertIn",
    (False, ast.Is): "assertIsNot",
    (False, ast.IsNot): "assertIs",
}


def _assert_method_name(func: ast.AST) -> str | None:
    if isinstance(func, ast.Attribute):
        return func.attr
    if isinstance(func, ast.Name):
        return func.id
    return None


def _weak_assert_suggestion(node: ast.Call) -> str | None:
    """Return the preferred assert* name when assertTrue/False wraps a Compare."""
    name = _assert_method_name(node.func)
    if name not in ("assertTrue", "assertFalse") or not node.args:
        return None
    first = node.args[0]
    if not isinstance(first, ast.Compare) or len(first.ops) != 1:
        return None
    return _ASSERT_OPS.get((name == "assertTrue", type(first.ops[0])))



def _java_npath():
    spec = importlib.util.spec_from_file_location("java_npath", Path(__file__).with_name("java_npath.py"))
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def _jacoco_diff_coverage():
    spec = importlib.util.spec_from_file_location(
        "jacoco_diff_coverage", Path(__file__).with_name("jacoco_diff_coverage.py")
    )
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def jacoco_diff_findings(root: Path, base: str = "origin/main") -> list[str]:
    """Return JaCoCo diff-coverage findings when main Java lines lack coverage."""
    report = _jacoco_diff_coverage().evaluate_diff_coverage(root, base=base)
    if report.total_changed_lines == 0 or report.passed:
        return []
    findings: list[str] = []
    for name in report.below_threshold_boundaries:
        stats = report.boundaries[name]
        findings.append(
            f"jacoco-diff [{name}]: {stats.coverage_pct:.2f}% below target {report.threshold:.2f}% "
            f"({stats.covered}/{stats.total})"
        )
    for module in report.missing_modules:
        findings.append(f"jacoco-diff: missing {module}/target/jacoco/jacoco.xml")
    for item in report.uncovered_lines[:20]:
        findings.append(f"{item.file}:{item.line} jacoco-diff: uncovered ({item.detail()})")
    return findings


def _npaths(source: str) -> list[tuple[str, int, int, int]]:
    try:
        return list(_java_npath().methods(source))
    except (ValueError, IndexError, RecursionError):
        return []  # unparseable Java: leave it to CI rather than block the push


def java_findings(path: Path, lines: set[int], display: str, baseline: str | None = None) -> list[str]:
    """Changed Java methods whose estimated NPath newly exceeds Codacy's PMD gate.

    With ``baseline`` (the file at the merge base), a method that was already over
    the gate is flagged only when its NPath grew, matching Codacy's new-issue rule.
    Also flags ``assertTrue(...length()/size() > 0)`` on changed lines (#7736).
    """
    try:
        source = path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return []
    before = {name: npath for name, _first, _last, npath in _npaths(baseline or "")}
    findings = [
        f"{display}:{first} npath: `{name}` is {npath} (gate {MAX_NPATH}); "
        "extract helpers so sequential branches stop multiplying before pushing"
        for name, first, last, npath in _npaths(source)
        if npath > max(MAX_NPATH, before.get(name, 0))
        and (0 in lines or any(first <= line <= last for line in lines))
    ]
    raw_lines = source.splitlines()
    code_lines = _scrub_java_lines(source)
    imported = _imported_fqns(code_lines)
    for lineno, raw_line in enumerate(raw_lines, start=1):
        if 0 not in lines and lineno not in lines:
            continue
        code_line = code_lines[lineno - 1] if lineno <= len(code_lines) else ""
        if _JAVA_LENGTH_GT_ZERO.search(code_line):
            findings.append(
                f"{display}:{lineno} java-length-gt-zero: "
                "Assert.assertTrue(...length()/size() > 0) trips code-quality; "
                "use Assert.assertFalse(...isEmpty()) instead"
            )
        findings.extend(_java_line_hygiene(raw_line, code_line, lineno, display, imported))
    return findings


def file_findings(path: Path, lines: set[int], display: str) -> list[str]:
    base = display.rsplit("/", 1)[-1]
    if base == "Dockerfile" or base.startswith("Dockerfile."):
        return dockerfile_findings(path, lines, display)
    if display.endswith(".java"):
        return java_findings(path, lines, display)
    try:
        source = path.read_text(encoding="utf-8")
        tree = ast.parse(source, filename=display)
    except (OSError, SyntaxError, UnicodeDecodeError, ValueError):
        return []
    source_lines = source.splitlines()
    format_specs = {id(node.format_spec) for node in ast.walk(tree)
                    if isinstance(node, ast.FormattedValue) and node.format_spec is not None}
    findings: list[str] = []
    for node in ast.walk(tree):
        if not hasattr(node, "lineno") or not _touches(node, lines):
            continue
        where = f"{display}:{node.lineno}"
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            score = complexity(node)
            if score > MAX_COMPLEXITY:
                findings.append(
                    f"{where} complexity: `{node.name}` is {score} (gate {MAX_COMPLEXITY}); "
                    "extract helpers or a dispatch table before pushing"
                )
        elif isinstance(node, ast.ExceptHandler):
            if all(isinstance(item, ast.Pass) for item in node.body) and not _has_comment(source_lines, node):
                findings.append(f"{where} empty-except: handle the error or add a comment saying why it is ignored")
        elif isinstance(node, ast.Lambda) and _is_unnecessary_lambda(node):
            findings.append(f"{where} unnecessary-lambda: pass the callee directly instead of wrapping it")
        elif (isinstance(node, ast.JoinedStr) and id(node) not in format_specs
              and not any(isinstance(item, ast.FormattedValue) for item in node.values)):
            findings.append(f"{where} f-string-without-placeholders: drop the f prefix")
        elif isinstance(node, ast.Call):
            preferred = _weak_assert_suggestion(node)
            if preferred is not None:
                used = _assert_method_name(node.func)
                findings.append(
                    f"{where} weak-assert: `{used}` wrapping a comparison or `in` "
                    f"cannot give an informative message; use `{preferred}` instead"
                )
    return findings


def _findings_for_changed_file(
    root: Path, name: str, lines: set[int], merge_base: str
) -> list[str]:
    """Findings for one changed path; safe to call from a worker thread."""
    if name.replace("\\", "/").startswith("chaos-engine/vendor/"):
        return []
    path = root / name
    if not path.is_file():
        return []
    if name.endswith(".java") and merge_base:
        baseline = _git(root, "show", f"{merge_base}:{name}")
        return java_findings(path, lines, name, baseline)
    return file_findings(path, lines, name)


def preflight_findings(root: Path, changed: dict[str, set[int]] | None = None,
                       base: str = "origin/main") -> list[str]:
    """Scan changed Python/Java lines; parallelize per-file work when many files change."""
    diffed = changed is None
    changed = changed_python_lines(root, base) if diffed else changed
    merge_base = (_git(root, "merge-base", base, "HEAD") or "").strip() if diffed else ""
    names = sorted(changed)
    if len(names) < 4:
        findings: list[str] = []
        for name in names:
            findings.extend(_findings_for_changed_file(root, name, changed[name], merge_base))
        return findings
    findings = []
    with ThreadPoolExecutor(max_workers=min(8, len(names))) as pool:
        futures = [
            pool.submit(_findings_for_changed_file, root, name, changed[name], merge_base)
            for name in names
        ]
        for future in futures:
            findings.extend(future.result())
    return findings



def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", type=Path, default=Path.cwd())
    parser.add_argument("--base", default="origin/main")
    parser.add_argument("--jacoco-diff", action="store_true",
                        help="also enforce JaCoCo diff-coverage when main Java lines changed")
    parser.add_argument("paths", nargs="*", help="check these whole files instead of the branch diff")
    args = parser.parse_args(argv)
    root = args.root.resolve()
    changed = {path: {0} for path in args.paths} if args.paths else None
    findings = preflight_findings(root, changed, args.base)
    if args.jacoco_diff and not args.paths:
        findings.extend(jacoco_diff_findings(root, args.base))
    for finding in findings:
        print(f"code-quality preflight: {finding}", file=sys.stderr)
    if findings:
        print(f"code-quality preflight: {len(findings)} finding(s); fix them, then push. "
              "Do not push to let CI find them.", file=sys.stderr)
        return 1
    print("code-quality preflight: pass")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
