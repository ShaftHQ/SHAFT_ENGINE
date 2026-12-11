#!/usr/bin/env python3
"""Local pre-push contract for overlay markdown, skills, and hook entrypoints."""

from __future__ import annotations

import hashlib
import re
import time

import importlib.util
import os
import shutil
import subprocess  # nosec B404 - fixed git invocations, list args only.
import sys
from concurrent.futures import ThreadPoolExecutor, as_completed
from contextlib import contextmanager
from pathlib import Path

# #6195: running this file directly must not need PYTHONPATH=. -- the repo
# root is two levels up and owns the `scripts.ci` package imports below.
REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.ci.unit_test_discovery import is_non_unit_test_relative_path  # noqa: E402
from scripts.ci.workflow_template_sync import stale_template_actions, touches_workflows  # noqa: E402

PLAYBOOK = "chaos-engine/references/work-github-playbook.md"
TIP_PREFLIGHT = "chaos-engine/skills/local-agency/scripts/tip_preflight.py"
BYTE_BUDGET = 16384
PLAYBOOK_HEADROOM = 1024  # room for the next lesson; CI asserts the same (#6846)
PINNED_CLAUSES = (
    "Before committing any subagent's work",
    "Before reviewing or shipping any nontrivial diff",
    "deferred/out-of-scope/adjacent-finding/follow-up",
)


def touches_overlay_contract(path: str) -> bool:
    """True for overlay markdown or a hook/skill entrypoint."""
    normalized = path.replace("\\", "/").removeprefix("./")
    if normalized.startswith("chaos-engine/") and normalized.endswith(".md"):
        return True
    if normalized.startswith("chaos-engine/hooks/") and normalized.endswith(".py"):
        return True
    return normalized.startswith("chaos-engine/skills/") and normalized.endswith("SKILL.md")


def playbook_contract_failures(text: str, *, budget: int = BYTE_BUDGET) -> list[str]:
    """Fail an over-budget playbook and a playbook that drops a pinned clause."""
    failures: list[str] = []
    size = len(text.encode("utf-8"))
    if size > budget:
        failures.append(f"playbook is {size} bytes; budget is {budget}")
    elif budget == BYTE_BUDGET and size + PLAYBOOK_HEADROOM > budget:
        failures.append(f"playbook is {size} bytes; keep {PLAYBOOK_HEADROOM} bytes headroom under {budget} "
                        "(move detail into references/details/)")
    for clause in PINNED_CLAUSES:
        if clause not in text:
            failures.append(f"dropped pinned clause: {clause}")
    return failures


NEAR_CAP_BYTES = 512


def _safe_exists(path: Path) -> bool:
    try:
        return path.exists()
    except OSError:
        return False


def _safe_is_file(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_resolve(path: Path) -> Path:
    try:
        return path.resolve()
    except OSError:
        return path


def skill_budget_findings(root: Path) -> tuple[list[str], list[str]]:
    """#6176: SKILL.md over its `skill_budgets` cap fails; within 512 B warns."""
    import json

    budget_path = root / "scripts/ci/agent_guidance_budget.json"
    try:
        budgets = json.loads(budget_path.read_text(encoding="utf-8")).get("skill_budgets", {})
    except (OSError, ValueError):
        return [], []
    failures: list[str] = []
    warnings: list[str] = []
    for key, limits in sorted(budgets.items()):
        cap = limits.get("max_skill_md_bytes") if isinstance(limits, dict) else None
        if not isinstance(cap, int):
            continue
        try:
            candidates = sorted((root / key).glob("*/SKILL.md"))
        except OSError:
            continue
        for skill in candidates:
            try:
                size = len(skill.read_bytes())
            except OSError:
                continue
            name = skill.relative_to(root).as_posix()
            if size > cap:
                failures.append(f"{name}: {size} bytes exceeds skill cap {cap}")
            elif size > cap - NEAR_CAP_BYTES:
                warnings.append(f"{name}: {size} bytes is within {NEAR_CAP_BYTES} B of cap {cap}")
    return failures, warnings


def _unique(paths: list[str]) -> list[str]:
    seen: set[str] = set()
    ordered: list[str] = []
    for path in paths:
        if path and path not in seen:
            seen.add(path)
            ordered.append(path)
    return ordered


def changed_overlay_paths(root: Path) -> list[str]:
    """Names changed versus origin/main plus the uncommitted worktree."""
    names: list[str] = []
    git = shutil.which("git")
    if git is None:
        return names
    for args in (
        ["diff", "--name-only", "origin/main...HEAD"],
        ["diff", "--name-only", "HEAD"],
        ["diff", "--name-only", "--cached"],
    ):
        try:
            completed = subprocess.run(  # nosec B603 - absolute git from shutil.which, fixed argv.
                [git, *args],
                cwd=root,
                capture_output=True,
                text=True,
                check=False,
            )
        except OSError:
            continue
        if completed.returncode == 0:
            names.extend(line.strip() for line in completed.stdout.splitlines() if line.strip())
    return _unique(names)


def tip_preflight_failures(root: Path, paths: list[str]) -> list[str]:
    """Same-tip B607 + README inventory + Memory content_hash preflight (#6164/#6165/#6169)."""
    script = root / TIP_PREFLIGHT
    if not script.is_file():
        return []
    spec = importlib.util.spec_from_file_location("chaos_engine_tip_preflight", script)
    if spec is None or spec.loader is None:
        return ["tip preflight: checker unavailable"]
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return [f"tip preflight: {failure}" for failure in module.preflight_failures(root, paths)]


def code_quality_failures(root: Path) -> list[str]:
    """Codacy / code-quality classes on changed Python lines, before CI finds them."""
    script = root / "scripts/ci/code_quality_preflight.py"
    if not script.is_file():
        return []
    spec = importlib.util.spec_from_file_location("chaos_engine_code_quality_preflight", script)
    if spec is None or spec.loader is None:
        return ["code-quality preflight: checker unavailable"]
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    findings = module.preflight_findings(root)
    if not findings:
        return []
    more = f" (+{len(findings) - 1} more; run python3 scripts/ci/code_quality_preflight.py)" if len(findings) > 1 else ""
    return [f"code-quality preflight: {findings[0]}{more}"]



RELEASE_NOTE_LABELS = frozenset(
    {"breaking-change", "enhancement", "bug", "skip-release-notes"}
)


_GH_PR_CACHE: dict[str, dict | None] = {}
GH_PR_VIEW_TIMEOUT_SECONDS = 20
FULL_SUITE_LOCK_NAME = "full-scripts-unittest.lock"


def clear_gh_pr_cache() -> None:
    """Drop the cached open-PR payload (tests call this between fixtures)."""
    _GH_PR_CACHE.clear()


def _gh_open_pr_for_head(root: Path) -> dict | None:
    """Return gh JSON for the open PR on HEAD, or None when unavailable.

    Caches one result per root so release-note / PR-body / scope / version-bump
    collectors share a single ``gh pr view`` (was 4 serial network calls).
    """
    key = str(root.resolve())
    if key in _GH_PR_CACHE:
        return _GH_PR_CACHE[key]
    git = shutil.which("git")
    gh = shutil.which("gh")
    if git is None or gh is None:
        _GH_PR_CACHE[key] = None
        return None
    try:
        branch = subprocess.run(  # nosec B603 - absolute git, fixed argv.
            [git, "rev-parse", "--abbrev-ref", "HEAD"],
            cwd=root,
            capture_output=True,
            text=True,
            check=False,
            timeout=GH_PR_VIEW_TIMEOUT_SECONDS,
        )
    except (OSError, subprocess.SubprocessError):
        _GH_PR_CACHE[key] = None
        return None
    if branch.returncode != 0:
        _GH_PR_CACHE[key] = None
        return None
    name = (branch.stdout or "").strip()
    if not name or name == "HEAD" or name in {"main", "master"}:
        _GH_PR_CACHE[key] = None
        return None
    try:
        completed = subprocess.run(  # nosec B603 - absolute gh, fixed argv.
            [
                gh,
                "pr",
                "view",
                name,
                "--json",
                "number,labels,author,isDraft,body,title,state",
            ],
            cwd=root,
            capture_output=True,
            text=True,
            check=False,
            timeout=GH_PR_VIEW_TIMEOUT_SECONDS,
        )
    except (OSError, subprocess.SubprocessError):
        _GH_PR_CACHE[key] = None
        return None
    if completed.returncode != 0 or not (completed.stdout or "").strip():
        _GH_PR_CACHE[key] = None
        return None
    try:
        import json

        payload = json.loads(completed.stdout)
    except (ValueError, TypeError):
        _GH_PR_CACHE[key] = None
        return None
    result = payload if isinstance(payload, dict) else None
    # `gh pr view <branch>` can return a merged/closed PR for a reused branch name.
    # A missing state is not an open pull request.
    if result is not None and str(result.get("state") or "").upper() != "OPEN":
        result = None
    _GH_PR_CACHE[key] = result
    return result


@contextmanager
def full_scripts_unittest_lock(root: Path, *, blocking: bool = True):
    """Exclusive lock so two ``unittest discover -s tests/scripts`` cannot overlap.

    Parallel full suites on this box overlapped for ~30 minutes (mega-A + mega-C,
    then mega-C + mega-cleanup), each ~40 minutes — past the 35-minute session
    cap — and drove swap to near-full. Callers hold this lock around the suite.
    Non-blocking mode raises ``BlockingIOError`` when another suite holds it.
    """
    import fcntl

    lock_dir = root / ".chaos-engine-state"
    lock_dir.mkdir(parents=True, exist_ok=True)
    lock_path = lock_dir / FULL_SUITE_LOCK_NAME
    handle = lock_path.open("a+", encoding="utf-8")
    flags = fcntl.LOCK_EX if blocking else (fcntl.LOCK_EX | fcntl.LOCK_NB)
    try:
        # Survive exec of the suite so a second runner still sees the lock.
        os.set_inheritable(handle.fileno(), True)
        fcntl.flock(handle.fileno(), flags)
        handle.seek(0)
        handle.truncate()
        handle.write(f"pid={os.getpid()}\n")
        handle.flush()
        yield lock_path
    finally:
        try:
            fcntl.flock(handle.fileno(), fcntl.LOCK_UN)
        finally:
            handle.close()


def _skillspector_fingerprint(root: Path, paths: list[str]) -> str:
    """Hash skill dirs + baseline *contents* so repeat pre-push can skip a 60s scan.

    Content sha256 (not mtime) keeps the cache valid across checkout/touch/copy
    that preserve bytes but rewrite timestamps.
    """
    from scripts.ci.skillspector_gate import skill_dirs_from_paths

    digest = hashlib.sha256()
    for rel in skill_dirs_from_paths(paths):
        skill = root / rel
        digest.update(rel.as_posix().encode())
        if not skill.is_dir():
            continue
        for path in sorted(skill.rglob("*")):
            if not path.is_file() or "__pycache__" in path.parts:
                continue
            digest.update(path.relative_to(skill).as_posix().encode())
            try:
                digest.update(hashlib.sha256(path.read_bytes()).digest())
            except OSError:
                continue
    baseline = root / "scripts/ci/skillspector/.skillspector-baseline.yaml"
    if baseline.is_file():
        try:
            digest.update(hashlib.sha256(baseline.read_bytes()).digest())
        except OSError:
            pass  # baseline vanished mid-read; fingerprint still covers skill contents
    return digest.hexdigest()


def skillspector_gate_failures(root: Path, paths: list[str]) -> list[str]:
    """Run the static SkillSpector gate when first-party skill paths change.

    Caches the last result under ``.chaos-engine-state/`` keyed by skill+baseline
    fingerprint so iterative mega-PR pushes do not pay the ~60s scan twice.
    """
    from scripts.ci.skillspector_gate import gate_failures, skill_dirs_from_paths

    if not skill_dirs_from_paths(paths):
        return []
    fingerprint = _skillspector_fingerprint(root, paths)
    cache_dir = root / ".chaos-engine-state"
    cache_dir.mkdir(parents=True, exist_ok=True)
    cache_path = cache_dir / "skillspector-prepush-cache.json"
    try:
        import json

        cached = json.loads(cache_path.read_text(encoding="utf-8"))
        if cached.get("fingerprint") == fingerprint and isinstance(cached.get("failures"), list):
            return [f"skillspector: {item}" if not str(item).startswith("skillspector") else str(item)
                    for item in cached["failures"]]
    except (OSError, ValueError, TypeError):
        pass  # missing or corrupt cache: fall through to a fresh scan
    raw = list(gate_failures(root, paths=paths))
    try:
        import json

        cache_path.write_text(
            json.dumps({"fingerprint": fingerprint, "failures": raw}, indent=2) + "\n",
            encoding="utf-8",
        )
    except OSError:
        pass  # cache is best-effort; a full scan already succeeded
    return [f"skillspector: {item}" if not item.startswith("skillspector") else item for item in raw]


def head_branch_name(root: Path) -> str:
    """Current branch, or empty when git cannot name it."""
    git = shutil.which("git")
    if git is None:
        return ""
    try:
        completed = subprocess.run(  # nosec B603 - absolute git, fixed argv.
            [git, "rev-parse", "--abbrev-ref", "HEAD"],
            cwd=root,
            capture_output=True,
            text=True,
            check=False,
            timeout=GH_PR_VIEW_TIMEOUT_SECONDS,
        )
    except (OSError, subprocess.SubprocessError):
        return ""
    if completed.returncode != 0:
        return ""
    return (completed.stdout or "").strip()


def cursor_branch_failures(root: Path) -> list[str]:
    """Refuse a cursor/ branch even when no pull request is open yet."""
    name = head_branch_name(root)
    if name.startswith("cursor/"):
        return [f"branch `{name}` must be ChaosEngine/<short-slug>, never cursor/"]
    return []


def _restore_env(key: str, previous: str | None) -> None:
    if previous is None:
        os.environ.pop(key, None)
    else:
        os.environ[key] = previous


def pr_body_failures(root: Path, *, pr_fetcher=_gh_open_pr_for_head) -> list[str]:
    """Fail when the open PR body would fail CI's PR Body guard (#6995 miss).

    The guard reads the event payload, so fixing the body after a red run
    still costs a push and a full CI round trip. Fix the body first; hosts
    without the guard hook (bots) get the same check here.
    """
    pr = pr_fetcher(root)
    if not pr or not isinstance(pr.get("body"), str):
        return []
    # Loaded by path: consumer copies of this hook ship without the CI validator.
    validator = root / "scripts" / "ci" / "validate_pr_closing_keywords.py"
    if not validator.is_file():
        return []
    spec = importlib.util.spec_from_file_location("chaos_engine_pr_body_validator", validator)
    if spec is None or spec.loader is None:
        return []
    module = importlib.util.module_from_spec(spec)
    try:
        spec.loader.exec_module(module)
    except Exception:  # nosec B110 - an unloadable validator must not block a push.
        return []
    mindset_body_errors = module.mindset_body_errors
    previous_title = os.environ.get("PR_TITLE")
    previous_head = os.environ.get("PR_HEAD_REF")
    os.environ["PR_TITLE"] = str(pr.get("title") or "")
    os.environ["PR_HEAD_REF"] = head_branch_name(root)
    try:
        findings = mindset_body_errors(pr["body"])
    finally:
        _restore_env("PR_TITLE", previous_title)
        _restore_env("PR_HEAD_REF", previous_head)
    number = pr.get("number") or "?"
    return [
        f"PR #{number} body would fail the PR Body guard: {item.get('message', item)}; "
        f"fix it with `gh api -X PATCH repos/OWNER/REPO/pulls/{number} -F body=@FILE`, then push"
        for item in findings
    ]


def release_note_label_failures(root: Path, *, pr_fetcher=_gh_open_pr_for_head) -> list[str]:
    """Fail when the open human PR for HEAD lacks exactly one release-note label.

    Catches the #6702 failure mode (governance red until a label is added)
    before the next push. No open PR, bots, and missing gh are soft skips —
    first create still applies the label via ``gh pr create --label``.
    """
    pr = pr_fetcher(root)
    if not pr:
        return []
    author = pr.get("author") if isinstance(pr.get("author"), dict) else {}
    login = str(author.get("login") or "").casefold()
    if login.endswith("[bot]") or str(author.get("is_bot") or "").lower() in {"true", "1"}:
        return []
    labels = {
        str(item.get("name"))
        for item in (pr.get("labels") or [])
        if isinstance(item, dict) and item.get("name")
    }
    selected = sorted(labels & RELEASE_NOTE_LABELS)
    if len(selected) == 1:
        return []
    number = pr.get("number") or "?"
    return [
        "release-note label: open PR #"
        + str(number)
        + " needs exactly one of "
        + ", ".join(sorted(RELEASE_NOTE_LABELS))
        + f"; found {selected or 'none'}. "
        + "Apply with: gh pr edit "
        + str(number)
        + " --add-label <label> (or REST labels API)."
    ]


def portable_core_path_failures(root: Path) -> list[str]:
    """Reject a chaos-engine tree that contains a machine-specific path (#6284).

    This is the same check as
    ``ChaosEnginePortableCoreTest.test_generic_core_has_no_shaft_or_machine_specific_paths``.
    A checkout without the portable installer is not that tree.
    """
    if not (root / "chaos-engine" / "install.py").is_file():
        return []
    import unittest

    from tests.scripts.test_chaos_engine_portable_core import ChaosEnginePortableCoreTest

    case = ChaosEnginePortableCoreTest("test_generic_core_has_no_shaft_or_machine_specific_paths")
    result = unittest.TestResult()
    case.run(result)
    if result.wasSuccessful():
        return []
    detail = ""
    if result.failures or result.errors:
        detail = (result.failures + result.errors)[0][1].strip().splitlines()[-1]
    return [f"portable core path check failed: {detail}"]


# CI-only cheap contract tests that missed pre-push in #6979/#6981, costing a
# CI round trip each. (path predicate, module, test id) run in-process.
CHEAP_CI_CONTRACTS = (
    (lambda p: p == "scripts/ci/harness_pr_gate.py",
     "tests.scripts.test_harness_pr_gate", "UngatedModulesRunInCiTest.test_allowlist_never_exceeds_the_ceiling"),
    # A new workflow missing from .github/workflows/README.md failed CI (#6993 miss).
    (lambda p: p.startswith(".github/workflows/"),
     "tests.scripts.test_validate_quality_configuration",
     "ValidateQualityConfigurationTest.test_repository_configuration_is_valid"),
    # The harness-tree lesson tests moved to ShaftHQ/chaosengine-harness (#8057).
    # These rows are the SHAFT contracts that still execute.
    (lambda p: p in {".agents/skills/README.md", "chaos-engine/references/ce-upgrade-on-release.md"}
     or p.startswith("chaos-engine/references/"),
     "tests.scripts.test_agent_router_contract",
     "SkillsMapTest.test_the_map_covers_every_skill_playbook_and_chapter"),
    # #7791: the chain-budget proof still lives in the SHAFT guidance validator.
    (lambda p: p.startswith("chaos-engine/") and p.endswith(".md"),
     "tests.scripts.test_validate_agent_guidance",
     "TokenEconomyWave2GuidanceParityTest.test_mandated_chain_budget_holds_on_every_host"),
    (lambda p: p.startswith("chaos-engine/") and p.endswith("/README.md"),
     "tests.scripts.test_validate_documentation_boundaries",
     "ValidateDocumentationBoundariesTest.test_rejects_unapproved_nested_readme_inside_allowed_markdown_tree"),
)



def _added_test_left_off_selector(selector: str, paths: list[str]) -> list[str]:
    """Return added shaft-engine tests the PR Gate shards will not run (#8106).

    ``*UnitTest`` classes are covered by the full-tree scan. This catches a
    unit test such as ``WebScrollTest`` that does not end in ``UnitTest`` and
    was left off ``-Dtest``. End-to-end and acceptance classes stay off this
    list. JUnit smoke classes live under ``junitTestPackage``.
    """
    named: set[str] = set()
    for entry in selector.split(","):
        name = entry.strip()
        if not name or name.startswith("!") or "*" in name or "/" in name:
            continue
        named.add(name.rsplit(".", 1)[-1])
    prefix = "shaft-engine/src/test/java/"
    missing: list[str] = []
    for path in paths:
        norm = path.replace("\\", "/").removeprefix("./")
        if not norm.startswith(prefix) or not norm.endswith("Test.java"):
            continue
        relative = norm[len(prefix):]
        if (
            relative.startswith("com/shaft/test/unittests/")
            or is_non_unit_test_relative_path(relative)
        ):
            continue
        stem = relative.rsplit("/", 1)[-1][: -len(".java")]
        if stem.endswith("UnitTest"):
            continue
        if stem not in named:
            missing.append(norm)
    return missing


def unselected_unit_test_failures(root: Path, changed: list[str]) -> list[str]:
    """Refuse a *UnitTest that no PR Gate shard selects (#7310 / #7529).

    Mirrors ``tests.scripts.test_shard_test_selector.unselected_unit_test_classes``
    without importing PyYAML: the ``-Dtest`` selector is read with a regex from
    ``pr-gate.yml``. Classes under ``com/shaft/test/unittests/`` ride the shard-1
    glob; every other ``*UnitTest`` must be named in the selector. Discovery keeps
    a case-sensitive ``UnitTest.java`` suffix so Windows ``rglob`` cannot treat
    ``JunitTest.java`` as a unit-test class (#7627).
    """
    from scripts.ci.unit_test_discovery import is_unit_test_source_name, iter_shardable_unit_test_sources

    normalized = [path.replace("\\", "/").removeprefix("./") for path in changed]
    if not any(
        is_unit_test_source_name(path)
        or path.endswith(".github/workflows/pr-gate.yml")
        or (path.startswith("shaft-engine/src/test/java/") and path.endswith("Test.java"))
        for path in normalized
    ):
        return []
    pr_gate = root / ".github/workflows/pr-gate.yml"
    test_root = root / "shaft-engine/src/test/java"
    if not pr_gate.is_file() or not test_root.is_dir():
        return []
    match = re.search(r"'-Dtest=([^']*)'", pr_gate.read_text(encoding="utf-8"))
    if match is None:
        return ["PR Gate unit-test step lost its -Dtest selector"]
    named = {entry.strip().rsplit(".", 1)[-1] for entry in match.group(1).split(",")}
    left_off = _added_test_left_off_selector(match.group(1), normalized)
    left_off_relatives = {
        path.removeprefix("shaft-engine/src/test/java/") for path in left_off
    }
    missing = [
        relative
        for path in iter_shardable_unit_test_sources(test_root)
        for relative in (path.relative_to(test_root).as_posix(),)
        if not relative.startswith("com/shaft/test/unittests/")
        and path.stem not in named
        and relative not in left_off_relatives
    ]
    failures = []
    if missing:
        failures.append(
            "UnitTest class not selected by PR Gate shards (#7310, #8309): "
            + missing[0]
            + (" (+%d more)" % (len(missing) - 1) if len(missing) > 1 else "")
            + "; add the class name to -Dtest in .github/workflows/pr-gate.yml "
            "and a matching !%regex exclusion in e2eTests.yml / e2eLocalTests.yml"
        )
    if left_off:
        failures.append(
            "Test class added off the PR Gate shard list (#8106): "
            + left_off[0]
            + (" (+%d more)" % (len(left_off) - 1) if len(left_off) > 1 else "")
            + "; add the class name to -Dtest in .github/workflows/pr-gate.yml"
        )
    return failures


def _assertion_detail(trace: str) -> str:
    """Keep the failing assertion, not the last line of a multi-line file dump."""
    for line in trace.splitlines():
        stripped = line.strip()
        if "AssertionError" in stripped or stripped.startswith("FAIL:"):
            return stripped[:500]
    lines = [line.strip() for line in trace.splitlines() if line.strip()]
    return (lines[-1] if lines else "")[:500]


def nested_chaos_readme_failures(root: Path, changed: list[str]) -> list[str]:
    """An unallowlisted ``chaos-engine/**/README.md`` fails even when the unit module is absent."""
    try:
        from scripts.ci.validate_documentation_boundaries import ALLOWED_NESTED_READMES
    except (ImportError, OSError):
        ALLOWED_NESTED_READMES = {"chaos-engine/README.md", "chaos-engine/profiles/README.md"}
    failures = []
    for path in changed:
        if not path.startswith("chaos-engine/") or Path(path).name.lower() != "readme.md":
            continue
        if path in ALLOWED_NESTED_READMES:
            continue
        if (root / path).is_file():
            failures.append(f"non-root README is prohibited: {path}")
    return failures


# Same probe as tests.scripts.test_harness_isolated_imports.IsolatedImportsTest (#7197).
_ISOLATED_PROBE = (
    "import runpy, sys; sys.path.insert(0, sys.argv[1].rsplit('/', 1)[0]); "
    "runpy.run_path(sys.argv[1], run_name='isolated')"
)
_ISOLATED_THIRD_PARTY = re.compile(r"No module named '(?:yaml|jsonschema|requests)'")


def isolated_import_probe_failures(
    root: Path, changed: list[str], *, all_modules: bool = False
) -> list[str]:
    """
    Probe ``tests/scripts/test_*.py`` with ``python3 -I``.

    When ``all_modules`` is False, probes only changed test files; when True
    (pre-push enforcement for #8326 / #7197), probes every ``test_*.py`` module.
    """
    if all_modules:
        try:
            candidates = sorted((root / "tests" / "scripts").glob("test_*.py"))
        except OSError:
            candidates = []
    else:
        candidates = [
            root / path
            for path in changed
            if path.startswith("tests/scripts/test_") and path.endswith(".py")
        ]
    files = [file for file in candidates if _safe_is_file(file)]
    if not files:
        return []

    def _probe(file: Path) -> str | None:
        run = subprocess.run(  # nosec B603 - this interpreter, isolated, one test file.
            [sys.executable, "-I", "-c", _ISOLATED_PROBE, str(file)],
            cwd="/",
            capture_output=True,
            text=True,
            timeout=60,
            check=False,
        )
        last = (run.stderr.strip().splitlines() or [""])[-1]
        if run.returncode and "ModuleNotFoundError" in last and not _ISOLATED_THIRD_PARTY.search(last):
            rel = file.relative_to(root).as_posix()
            return f"{rel}: {last}"
        return None

    if len(files) <= 1:
        hit = _probe(files[0])
        return [hit] if hit else []
    failures: list[str] = []
    with ThreadPoolExecutor(max_workers=min(8, len(files))) as pool:
        for hit in pool.map(_probe, files):
            if hit:
                failures.append(hit)
    return failures


def cheap_ci_contract_failures(root: Path, changed: list[str]) -> list[str]:
    """Run the Agent Guidance Gate's cheap byte-budget/lint/allowlist tests before push."""
    import importlib
    import unittest

    normalized = [p.replace("\\", "/").removeprefix("./") for p in changed]
    failures = nested_chaos_readme_failures(root, normalized)
    for predicate, module_name, test_id in CHEAP_CI_CONTRACTS:
        if not any(predicate(p) for p in normalized):
            continue
        if not (root / (module_name.replace(".", "/") + ".py")).is_file():
            continue
        try:
            module = importlib.import_module(module_name)
            suite = unittest.defaultTestLoader.loadTestsFromName(test_id, module)
        except (ImportError, AttributeError) as error:
            failures.append(f"{module_name}.{test_id}: could not load ({error})")
            continue
        result = unittest.TestResult()
        suite.run(result)
        if not result.wasSuccessful():
            detail = _assertion_detail((result.failures + result.errors)[0][1])
            failures.append(f"{module_name}.{test_id} failed: {detail}")
    return failures


def ungated_script_module_failures(root: Path) -> list[str]:
    """Refuse a new tests/scripts module that no harness PR-gate check selects (#6839).

    Loads the stdlib checker by path. Importing the test module pulled PyYAML
    into the hook interpreter, and that crash was reported as invalid JSON.
    A consumer copy of this file has no harness gate and skips the check.
    """
    gate = root / "scripts/ci/harness_pr_gate.py"
    if not gate.is_file():
        return []
    name = "chaos_engine_harness_pr_gate"
    module = sys.modules.get(name)
    resolved_gate = _safe_resolve(gate)
    cached_path = getattr(module, "__file__", None) if module is not None else None
    same_file = bool(cached_path) and _safe_resolve(Path(str(cached_path))) == resolved_gate
    if module is None or not same_file or not hasattr(module, "ungated_script_modules"):
        spec = importlib.util.spec_from_file_location(name, gate)
        if spec is None or spec.loader is None:
            return ["ungated script modules: checker unavailable"]
        module = importlib.util.module_from_spec(spec)
        # Dataclasses look up the class module in sys.modules during class body.
        sys.modules[name] = module
        spec.loader.exec_module(module)
    missing = module.ungated_script_modules(root)
    if not missing:
        return []
    return [
        "script test module not selected by harness_pr_gate "
        "(add it to scripts/ci/harness_pr_gate.py): " + missing[0]
    ]


def shipped_validator_import_failures(root: Path, changed: list[str]) -> list[str]:
    """Shipped validators must ship every scripts.* module they import (#6843). Lazy import keeps the
    consumer copy of this file free of a new module-scope dependency."""
    if not (root / "scripts/mcp/install_shaft_agentic_tools.py").is_file():
        return []
    from scripts.ci import validation_manifest_imports as manifest

    if not manifest.touches_shipped_validators(root, changed):
        return []
    return [f"shipped validator import missing from AGENT_VALIDATION_SCRIPT_FILES (#6843): {item}"
            for item in manifest.missing_imports(root, manifest.shipped_files(root))]


COVERAGE_RATCHETS = ("scripts/ci/validate_javadoc_coverage.py", "scripts/ci/validate_test_reference_coverage.py")


def coverage_ratchet_failures(root: Path, changed: list[str]) -> list[str]:
    """New public Java API must be documented and test-called before push (#6851 ratchet miss)."""
    if not any(p.replace("\\", "/").endswith(".java") and "/src/" in p for p in changed):
        return []
    failures = []
    for script in COVERAGE_RATCHETS:
        if not (root / script).is_file():
            continue
        # nosec B603 - fixed in-repo ratchet scripts, list args only.
        result = subprocess.run([sys.executable, script], cwd=root, capture_output=True, text=True, check=False)  # nosec B603
        if result.returncode:
            lines = (result.stdout + result.stderr).strip().splitlines()
            failures.append(f"{script} failed (#6851): " + "; ".join(lines[:4]))
    return failures


def codecov_yml_failures(root: Path, changed: list[str]) -> list[str]:
    """#6990 lesson: Codecov ignores an invalid codecov.yml wholesale; validate it before push."""
    if "codecov.yml" not in {p.replace("\\", "/").removeprefix("./") for p in changed}:
        return []
    result = subprocess.run(  # nosec B603 - fixed script path
        [sys.executable, str(root / "scripts/ci/validate_codecov_yml.py"), "--soft"],
        cwd=root, capture_output=True, text=True, check=False)
    return [] if result.returncode == 0 else [result.stdout.strip() or "codecov.yml validation failed"]




def tracked_mobile_binary_failures(root: Path) -> list[str]:
    """Fail closed when Phase 0 fixture apk/ipa paths are tracked again (#7547)."""
    helper = root / "scripts" / "ci" / "fetch_mobile_test_apps.py"
    if not helper.is_file():
        return []
    sys.path.insert(0, str(helper.parent))
    import fetch_mobile_test_apps as fetch  # noqa: WPS433

    return list(fetch.tracked_mobile_binary_failures(root))


def no_push_guard_failures(root: Path) -> list[str]:
    """Fail closed when the tracked NO_PUSH guard is absent.

    Sparse fixtures that only copy this checker (OverlayPrePushTest) omit the
    helper; skip rather than shadow playbook failures. Full checkouts that ship
    ``chaos-engine/mobile_retro.py`` must keep ``scripts/ci/no_push_guard.py``
    tracked.
    """
    helper = root / "chaos-engine" / "mobile_retro.py"
    if not helper.is_file():
        return []
    sys.path.insert(0, str(root / "chaos-engine"))
    import mobile_retro  # noqa: WPS433

    return list(mobile_retro.no_push_guard_tracked(root))


def evidence_pin_failures(root: Path) -> list[str]:
    """
    Fail closed when a persisted mobile-retro evidence pin mismatches (#7498).

    Absent pin file → []. Sparse fixtures without mobile_retro skip.
    """
    helper = root / "chaos-engine" / "mobile_retro.py"
    runtime = root / "scripts" / "ci" / "mobile_retro_runtime.py"
    if not helper.is_file() or not runtime.is_file():
        return []
    sys.path.insert(0, str(root / "chaos-engine"))
    spec = importlib.util.spec_from_file_location("mobile_retro_runtime", runtime)
    if spec is None or spec.loader is None:
        return ["evidence pin checker unavailable"]
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return list(module.evidence_pin_failures(root))


def _ce_primary_checkout(root: Path) -> Path | None:
    """Return the primary checkout root when ``root`` is a linked git worktree (#8311)."""
    if not _safe_exists(root / ".git"):
        return None
    try:
        completed = subprocess.run(  # nosec B603 B607 - fixed git query on local repo root.
            ["git", "-C", str(root), "rev-parse", "--git-common-dir"],
            capture_output=True,
            text=True,
            timeout=5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if completed.returncode != 0:
        return None
    raw = completed.stdout.strip()
    if not raw:
        return None
    common = Path(raw)
    if not common.is_absolute():
        common = root / common
    primary = _safe_resolve(common).parent
    return primary if primary != _safe_resolve(root) and _safe_is_dir(primary) else None


def _ce_module_path(root: Path, relative: str) -> Path | None:
    """#8057: ChaosEngine moved to ShaftHQ/chaosengine-harness.

    Prefer a legacy ``chaos-engine/`` source tree, else the installed overlay
    ``.chaos-engine/`` (the harness installer ships these gate modules). When
    running in a linked git worktree without a local ``.chaos-engine/``, fall
    back to the primary checkout and ``CHAOS_ENGINE_USER_PAYLOAD`` (#8311).
    """
    roots = [root]
    primary = _ce_primary_checkout(root)
    if primary is not None:
        roots.append(primary)
    for candidate_root in roots:
        for base in (
            "chaos-engine",
            ".chaos-engine",
            ".chaos-engine/runtime",
            ".chaos-engine/harness",
            ".chaos-engine/harness/runtime",
        ):
            path = candidate_root / base / relative
            if _safe_is_file(path):
                return path
    user_payload = os.environ.get("CHAOS_ENGINE_USER_PAYLOAD", "").strip()
    if user_payload:
        payload_root = Path(user_payload)
        for candidate in (
            payload_root / relative,
            payload_root / "runtime" / relative,
            payload_root / "harness" / relative,
            payload_root / "harness" / "runtime" / relative,
        ):
            if _safe_is_file(candidate):
                return candidate
    return None


def _ce_moved(root: Path) -> bool:
    """True in a SHAFT checkout where chaos-engine/ is only the forwarding shim."""
    return _safe_is_file(root / "chaos-engine" / "install.sh") and not _safe_is_file(root / "chaos-engine" / "install.py")


_CE_MISSING = (
    "{gate} unavailable: ChaosEngine moved to ShaftHQ/chaosengine-harness; install it "
    "(.chaos-engine/) with the one-liner in chaos-engine/README.md, then push"
)


def client_name_scrub_failures(
    root: Path,
    *,
    environ: dict[str, str] | None = None,
) -> list[str]:
    """Fail closed when a configured client-name denylist matches PR-visible text.

    Unconfigured denylist → []. Sparse OverlayPrePush fixtures without the
    helper module skip. See references/client-name-scrub.md.
    """
    helper = _ce_module_path(root, "client_name_scrub.py")
    if helper is None:
        return [_CE_MISSING.format(gate="client-name scrub")] if _ce_moved(root) else []
    # Load by path: putting .chaos-engine/ first on sys.path would let the
    # harness's own ``tests`` package shadow SHAFT's (e2c, #8057).
    spec = importlib.util.spec_from_file_location("ce_client_name_scrub", helper)
    if spec is None or spec.loader is None:
        return ["client-name scrub unavailable: cannot load " + str(helper)]
    client_name_scrub = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(client_name_scrub)

    return list(client_name_scrub.client_name_scrub_failures(root, environ=environ))





def pr_scope_failures(root: Path, paths: list[str], *, pr_fetcher=_gh_open_pr_for_head) -> list[str]:
    """H-PR-SCOPE: agentic open PR diff must match ## Scope / scope comment.

    Soft-skips when there is no open PR, no gh, or the PR is not agentic.
    Loads via importlib so overlay stays free of a new scripts.* import (#6843).
    """
    pr = pr_fetcher(root)
    if not pr or not isinstance(pr.get("body"), str):
        return []
    helper = root / "scripts" / "ci" / "pr_scope_check.py"
    if not helper.is_file():
        return []
    try:
        spec = importlib.util.spec_from_file_location("chaos_engine_pr_scope_check", helper)
        if spec is None or spec.loader is None:
            return []
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    except Exception:  # nosec B110 - missing helper must not block push
        return []
    if not hasattr(module, "is_agentic_pr") or not hasattr(module, "evaluate"):
        return []
    if not module.is_agentic_pr(pr):
        return []
    result = module.evaluate(pr["body"], list(paths))
    if result.get("ok"):
        return []
    number = pr.get("number") or "?"
    error = result.get("error") or "diff outside stated scope"
    hits = result.get("hits") or []
    return [
        f"pr-scope (H-PR-SCOPE): PR #{number} {error}; "
        "declare ## Scope / <!-- chaos-engine:scope ... --> matching git diff paths"
    ] + [f"pr-scope: {h}" for h in hits]


def remote_credential_failures(root: Path) -> list[str]:
    """L77: refuse push when git remotes embed credentials (never print values)."""
    helper = _ce_module_path(root, "rules/remote_credential_guard.py")
    if helper is None:
        # Fail-closed when the rules package exists but the module was deleted;
        # incomplete test fixtures without rules/ stay silent.
        if _safe_is_dir(root / "chaos-engine" / "rules"):
            return ["L77-no-token-in-remote: remote_credential_guard.py missing"]
        if _ce_moved(root):
            return [_CE_MISSING.format(gate="L77-no-token-in-remote")]
        return []
    try:
        spec = importlib.util.spec_from_file_location(
            "chaos_engine_remote_credential_guard", helper
        )
        module = importlib.util.module_from_spec(spec)
        if spec is None or spec.loader is None:
            return ["L77-no-token-in-remote: load-failed (missing-loader)"]
        spec.loader.exec_module(module)
    except Exception as error:  # nosec B110
        return [f"L77-no-token-in-remote: load-failed ({type(error).__name__})"]
    return list(module.pre_push_failures(root))


def _overlay_markdown_failures(root: Path, changed: list[str]) -> list[str]:
    """Playbook budget, agent-guidance budgets, skill budgets, harness reachability."""
    if not any(touches_overlay_contract(path) for path in changed):
        return []
    failures: list[str] = []
    # #8057 e1: the ChaosEngine source (playbook, references) moved to
    # ShaftHQ/chaosengine-harness, which checks it there. e2 rewires this.
    moved = not _safe_is_dir(root / "chaos-engine" / "references")
    playbook = root / PLAYBOOK
    if _safe_is_file(playbook):
        try:
            failures.extend(playbook_contract_failures(playbook.read_text(encoding="utf-8")))
        except OSError as error:
            failures.append(f"{PLAYBOOK}: unreadable ({type(error).__name__})")
    elif not moved and any(path.replace("\\", "/").endswith(PLAYBOOK) for path in changed):
        failures.append("dropped pinned clause: playbook missing")
    budget_path = root / "scripts/ci/agent_guidance_budget.json"
    if _safe_is_file(budget_path):
        from scripts.ci.validate_agent_guidance import load_budget, validate_file_budgets

        for item in validate_file_budgets(root, load_budget(budget_path)):
            if moved and str(item.get("path", "")).startswith("chaos-engine/"):
                continue
            failures.append(f"{item.get('path')}: {item.get('message')}")
    skill_failures, skill_warnings = skill_budget_findings(root)
    failures.extend(skill_failures)
    for warning in skill_warnings:
        print(f"overlay pre-push: warning: {warning}", file=sys.stderr)
    skill = root / "chaos-engine/skills/chaos-engine/SKILL.md"
    if _safe_is_file(skill):
        from scripts.ci.validate_agent_setup import validate_harness_reachability

        for item in validate_harness_reachability(root):
            failures.append(f"{item.get('path')}: {item.get('message')}")
    return failures


def _run_named_collectors(
    collectors: list[tuple[str, callable]],
    *,
    parallel: bool,
    timings: list[tuple[str, float]] | None,
) -> list[str]:
    """Run named collectors; optionally in parallel. Always gather every failure."""
    failures: list[str] = []

    def _invoke(name: str, fn):
        started = time.perf_counter()
        try:
            result = list(fn())
        except Exception as error:  # nosec B110 - one collector must not abort the rest
            result = [f"{name}: collector crashed ({type(error).__name__}: {error})"]
        if timings is not None:
            timings.append((name, time.perf_counter() - started))
        return result

    if not parallel or len(collectors) <= 1:
        for name, fn in collectors:
            failures.extend(_invoke(name, fn))
        return failures
    with ThreadPoolExecutor(max_workers=min(8, len(collectors))) as pool:
        future_map = {pool.submit(_invoke, name, fn): name for name, fn in collectors}
        for future in as_completed(future_map):
            failures.extend(future.result())
    return failures


def overlay_pre_push_failures(
    root: Path,
    paths: list[str] | None = None,
    *,
    parallel: bool = True,
    timings: list[tuple[str, float]] | None = None,
) -> list[str]:
    """Return contract failures for one overlay diff. Empty means the push may proceed.

    Collects every failure in one pass (no fail-fast). Independent collectors run
    in parallel by default so a 60s SkillSpector scan overlaps cheap local gates.
    """
    changed = list(paths) if paths is not None else changed_overlay_paths(root)
    collectors: list[tuple[str, callable]] = [
        ("tip_preflight", lambda: tip_preflight_failures(root, changed)),
        ("skillspector", lambda: skillspector_gate_failures(root, changed)),
        ("remote_credential", lambda: remote_credential_failures(root)),
        ("cursor_branch", lambda: cursor_branch_failures(root)),
    ]
    if paths is None:
        collectors.extend(
            [
                ("tracked_mobile", lambda: tracked_mobile_binary_failures(root)),
                ("no_push_guard", lambda: no_push_guard_failures(root)),
                ("evidence_pin", lambda: evidence_pin_failures(root)),
                ("client_scrub", lambda: client_name_scrub_failures(root)),
                ("code_quality", lambda: code_quality_failures(root)),
                ("release_note", lambda: release_note_label_failures(root)),
                ("pr_body", lambda: pr_body_failures(root)),
                ("pr_scope", lambda: pr_scope_failures(root, changed)),
            ]
        )
    if any(path.replace("\\", "/").removeprefix("./").startswith("chaos-engine/") for path in changed):
        collectors.append(("portable_core", lambda: portable_core_path_failures(root)))
    normalized_changed = [path.replace("\\", "/").removeprefix("./") for path in changed]
    if any(path.startswith("tests/scripts/") or path.startswith("scripts/ci/") for path in normalized_changed):
        collectors.append(("ungated", lambda: ungated_script_module_failures(root)))
        collectors.append(
            ("isolated_import", lambda: isolated_import_probe_failures(root, normalized_changed, all_modules=True))
        )
    collectors.extend(
        [
            ("shipped_validator", lambda: shipped_validator_import_failures(root, changed)),
            ("unselected_ut", lambda: unselected_unit_test_failures(root, changed)),
            ("cheap_ci", lambda: cheap_ci_contract_failures(root, changed)),
            ("coverage", lambda: coverage_ratchet_failures(root, changed)),
            ("codecov", lambda: codecov_yml_failures(root, changed)),
            ("overlay_markdown", lambda: _overlay_markdown_failures(root, changed)),
        ]
    )
    failures = _run_named_collectors(collectors, parallel=parallel, timings=timings)
    if "scripts/mcp/install_shaft_agentic_tools.py" in {p.replace("\\", "/") for p in changed}:
        print(
            "overlay pre-push: warning: installer changed; run "
            "`python3 scripts/ci/verify_shaft_mcp_installer_release.py` before pushing",
            file=sys.stderr,
        )
    if any(touches_workflows(path) for path in changed):
        failures.extend(
            f"workflow template drift (#3798): {item}; sync shaft-engine/src/main/resources/examples/.github/workflows"
            for item in stale_template_actions(root)
        )
    failures.extend(_operation_disk_failures(root, changed))
    return failures


def _operation_disk_failures(root: Path, changed: list[str]) -> list[str]:
    """PDCA notes, secret-bearing files, and watcher loop caps at push time."""
    repository = Path(__file__).resolve().parents[2]
    relative = "rules/operation_boundary.py"
    script = _ce_module_path(root, relative) or _ce_module_path(repository, relative)
    if script is None:
        return [_CE_MISSING.format(gate="operation boundary")] if _ce_moved(root) else []
    resolved_script = _safe_resolve(script)
    digest = hashlib.sha256(str(resolved_script).encode("utf-8")).hexdigest()[:12]
    spec_name = f"chaos_engine_operation_boundary_{digest}"
    prefixes = ("operation_boundary_pkg", "ce_boundary_", "chaos_engine_operation_boundary")
    stashed = {
        key: sys.modules.pop(key)
        for key in list(sys.modules)
        if key == "operation_boundary_pkg"
        or key.startswith("operation_boundary_pkg.")
        or any(key.startswith(prefix) for prefix in prefixes[1:])
    }
    try:
        spec = importlib.util.spec_from_file_location(spec_name, script)
        if spec is None or spec.loader is None:
            return ["operation boundary failed: checker unavailable"]
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return [f"operation boundary: {item}" for item in module.disk_blocks(root, changed)]
    finally:
        for key in list(sys.modules):
            if (
                key == "operation_boundary_pkg"
                or key.startswith("operation_boundary_pkg.")
                or any(key.startswith(prefix) for prefix in prefixes[1:])
            ):
                sys.modules.pop(key, None)
        sys.modules.update(stashed)


def main(argv: list[str] | None = None) -> int:
    """Exit 1 when the overlay pre-push contract fails."""
    import argparse

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", nargs="?", default=".", help="repository root (default: cwd)")
    parser.add_argument(
        "--all-failures",
        action="store_true",
        help="print every failure and per-gate timings in one pass (default behavior; flag is explicit)",
    )
    parser.add_argument("--no-parallel", action="store_true", help="run collectors serially (debug)")
    args = parser.parse_args(argv[1:] if argv is not None else None)
    root = Path(args.root).resolve()
    timings: list[tuple[str, float]] = []
    failures = overlay_pre_push_failures(
        root, parallel=not args.no_parallel, timings=timings if args.all_failures else None
    )
    if args.all_failures and timings:
        for name, seconds in sorted(timings, key=lambda item: item[1], reverse=True):
            print(f"overlay pre-push: timing {name}={seconds:.3f}s", file=sys.stderr)
    if not failures:
        print("overlay pre-push: pass")
        return 0
    print(f"overlay pre-push: {len(failures)} failure(s)", file=sys.stderr)
    for failure in failures:
        print(f"overlay pre-push: {failure}", file=sys.stderr)
    return 1


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
