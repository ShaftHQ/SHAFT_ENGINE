#!/usr/bin/env python3
"""ChaosEngine lean-harness lints: core leaks, prose hygiene, near-duplicates.

Zero LLM, stdlib only. Allowlists in ``ce_lean_allowlist.json`` may only shrink.

    python3 scripts/ci/ce_lean_lint.py          # report + exit 1 on violations
"""

from __future__ import annotations

import importlib.util
import itertools
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CORE = "chaos-engine"
OVERLAY_CORE = ".chaos-engine"
ALLOWLIST = Path(__file__).with_name("ce_lean_allowlist.json")
LEAK_TERMS = re.compile(
    r"SHAFT|ShaftHQ|shafthq|shaft-|\bshaft\b|[Ss]urefire|"
    r"\b[Aa]llure\b|[Cc]odacy|TestNG|IntelliJ|Mohab|F79E3F65"
)
ECOSYSTEM_TERMS = re.compile(r"\bMaven\b|\bJava\b|pom\.xml")
ISSUE_TAG = re.compile(r"(?<![\w&/])#\d{4}\b")
ZERO_TAG_FILES = (
    "skills/chaos-engine/SKILL.md",
    "identity.md",
    "skills/kanban/SKILL.md",
    "companions/caveman-ultra.md",
    "companions/ponytail-ultra.md",
    "companions/ethics-card.md",
)
PLACEHOLDER_ROUTE = "Open the file."
DUPLICATE_THRESHOLD = 0.25
ORIGIN_SLUG = "ShaftHQ/SHAFT_ENGINE"


def _resolve_core_dir(root: Path) -> Path | None:
    """Return the active ChaosEngine directory containing install.py, or None on shim-only clones."""
    for folder in (CORE, OVERLAY_CORE):
        candidate = root / folder
        if (candidate / "install.py").is_file():
            return candidate
    return None


def _excluded(relative: str) -> bool:
    parts = relative.split("/")
    if len(parts) > 1 and parts[1] in {"vendor", "packs"}:
        return True
    return (
        len(parts) > 2
        and parts[1] == "profiles"
        and parts[2] != "portable"
        and parts[2] != "README.md"
    )


def core_files(root: Path = ROOT, suffixes: tuple[str, ...] | None = None) -> list[Path]:
    base = _resolve_core_dir(root)
    if base is None:
        return []
    files: list[Path] = []
    for path in sorted(base.rglob("*")):
        if not path.is_file() or "__pycache__" in path.parts:
            continue
        relative = f"{CORE}/{path.relative_to(base).as_posix()}"
        if _excluded(relative):
            continue
        if suffixes and path.suffix not in suffixes:
            continue
        files.append(path)
    return files


def _text(path: Path) -> str:
    try:
        return path.read_text(encoding="utf-8")
    except (UnicodeDecodeError, OSError):
        return ""


def _origin_only(root: Path):
    """The installer's own predicate for origin docs that never ship to adopters."""
    base = _resolve_core_dir(root)
    if base is None:
        return None
    install_py = base / "install.py"
    spec = importlib.util.spec_from_file_location("ce_lean_install", install_py)
    if spec is None or spec.loader is None:
        raise ImportError("ChaosEngine install.py cannot load")
    module = importlib.util.module_from_spec(spec)
    previous = sys.dont_write_bytecode
    sys.dont_write_bytecode = True
    try:
        spec.loader.exec_module(module)
    finally:
        sys.dont_write_bytecode = previous
    return module.is_origin_only


def _canonical_rel(path: Path, base: Path) -> str:
    return f"{CORE}/{path.relative_to(base).as_posix()}"


def _shipped_counts(root: Path, terms: re.Pattern[str]) -> dict[str, int]:
    base = _resolve_core_dir(root)
    origin_only = _origin_only(root)
    if base is None or origin_only is None:
        return {}
    counts: dict[str, int] = {}
    for path in core_files(root):
        if origin_only(path.relative_to(base)):
            continue
        hits = len(terms.findall(_text(path).replace(ORIGIN_SLUG, "")))
        if hits:
            counts[_canonical_rel(path, base)] = hits
    return counts


def ecosystem_counts(root: Path = ROOT) -> dict[str, int]:
    """Java-pack ecosystem names left in the shipped core (allowlisted, shrink-only)."""
    return _shipped_counts(root, ECOSYSTEM_TERMS)


def leak_counts(root: Path = ROOT) -> dict[str, int]:
    """SHAFT terms in the payload the installer ships to adopters (must be zero)."""
    return _shipped_counts(root, LEAK_TERMS)


def issue_tag_counts(root: Path = ROOT) -> dict[str, int]:
    """Issue-number tags in the shipped core. Origin-only transcripts may cite them."""
    base = _resolve_core_dir(root)
    origin_only = _origin_only(root)
    if base is None or origin_only is None:
        return {}
    counts: dict[str, int] = {}
    for path in core_files(root, (".md",)):
        if origin_only(path.relative_to(base)):
            continue
        hits = len(ISSUE_TAG.findall(_text(path)))
        if hits:
            counts[_canonical_rel(path, base)] = hits
    return counts


def placeholder_routes(root: Path = ROOT) -> int:
    base = _resolve_core_dir(root)
    if base is None:
        return 0
    return _text(base / ZERO_TAG_FILES[0]).count(PLACEHOLDER_ROUTE)


def _shingles(text: str, size: int = 8) -> set[str]:
    words = re.findall(r"\w+", text.lower())
    return {" ".join(words[i : i + size]) for i in range(len(words) - size)}


def near_duplicates(root: Path = ROOT) -> dict[str, float]:
    base = _resolve_core_dir(root)
    if base is None:
        return {}
    sets = {
        _canonical_rel(path, base): _shingles(_text(path))
        for path in core_files(root, (".md",))
    }
    sets = {
        key: value
        for key, value in sets.items()
        if len(value) > 50 and not key.endswith("references/catalog.md")
    }
    pairs: dict[str, float] = {}
    for left, right in itertools.combinations(sorted(sets), 2):
        shared = len(sets[left] & sets[right])
        ratio = shared / min(len(sets[left]), len(sets[right]))
        if ratio > DUPLICATE_THRESHOLD:
            pairs[f"{left} | {right}"] = round(ratio, 2)
    return pairs


def load_allowlist(path: Path = ALLOWLIST) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def _over(actual: dict, allowed: dict, label: str) -> list[str]:
    return [
        f"{label}: {key} has {value} (allowed {allowed.get(key, 0)})"
        for key, value in sorted(actual.items())
        if value > allowed.get(key, 0)
    ]


def violations(root: Path = ROOT, allowlist: dict | None = None) -> list[str]:
    if _resolve_core_dir(root) is None:
        return []
    allowed = allowlist if allowlist is not None else load_allowlist()
    errors = _over(leak_counts(root), allowed.get("leaks", {}), "core-leak")
    errors += _over(ecosystem_counts(root), allowed.get("ecosystemTerms", {}), "ecosystem-term")
    tags = issue_tag_counts(root)
    errors += _over(tags, allowed.get("issueTags", {}), "issue-tag")
    zero_tag_paths = tuple(f"{CORE}/{rel}" for rel in ZERO_TAG_FILES)
    errors += [f"issue-tag: {name} must carry none" for name in zero_tag_paths if tags.get(name)]
    if placeholder_routes(root):
        errors.append(f"route-row: router has placeholder '{PLACEHOLDER_ROUTE}' rows")
    dupes = near_duplicates(root)
    errors += [
        f"near-duplicate: {pair} overlap {ratio}"
        for pair, ratio in sorted(dupes.items())
        if pair not in allowed.get("nearDuplicates", [])
    ]
    return errors


def main(root: Path = ROOT) -> int:
    errors = violations(root)
    leaks, ecosystem = leak_counts(root), ecosystem_counts(root)
    print(f"core leaks: {sum(leaks.values())} hits in {len(leaks)} files")
    print(f"ecosystem terms (java pack wiring): {sum(ecosystem.values())} hits in {len(ecosystem)} files")
    for error in errors:
        print(error)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
