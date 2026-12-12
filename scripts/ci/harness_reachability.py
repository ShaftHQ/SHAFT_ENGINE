#!/usr/bin/env python3
"""The harness reachability walk, shared by the pull request gate and the local one."""

from __future__ import annotations

import argparse
import json
import re
import subprocess  # nosec B404 - the walk runs one trusted, read-only git query.
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

INLINE_SPAN = re.compile(r"`([^`\n]+)`")
FENCED_BLOCK = re.compile(r"(?ms)^```[^\n]*\n(.*?)^```")
MARKDOWN_LINK = re.compile(r"(?<!!)\[[^]]*\]\(([^)]+)\)")
URI_SCHEME = re.compile(r"^[a-z][a-z0-9+.-]*:", re.IGNORECASE)
PATH_TOKEN = re.compile(r"^[.A-Za-z0-9_][A-Za-z0-9_.*/-]*[A-Za-z0-9_*]$")


def glob_regex(pattern: str) -> re.Pattern[str]:
    """Compile one POSIX-style path glob, with `*` stopping at a separator."""
    parts: list[str] = []
    index = 0
    while index < len(pattern):
        if pattern.startswith("**/", index):
            parts.append("(?:[^/]+/)*")
            index += 3
        elif pattern.startswith("**", index):
            parts.append(".*")
            index += 2
        elif pattern[index] == "*":
            parts.append("[^/]*")
            index += 1
        elif pattern[index] == "?":
            parts.append("[^/]")
            index += 1
        else:
            parts.append(re.escape(pattern[index]))
            index += 1
    return re.compile("".join(parts) + r"\Z")


def _overlay_present(root: Path) -> bool:
    return (root / ".chaos-engine").is_dir()


def tracked_files(root: Path) -> list[str]:
    """Return every committed and every untracked-but-unignored path."""
    listed = subprocess.run(  # nosec B603 B607 - fixed read-only git command.
        ["git", "ls-files", "--cached", "--others", "--exclude-standard", "-z"],
        cwd=root,
        capture_output=True,
        text=True,
        check=True,
    )
    has_overlay = _overlay_present(root)
    results: set[str] = set()
    for path in listed.stdout.split("\0"):
        if not path:
            continue
        if (path == ".chaos-engine" or path.startswith(".chaos-engine/")) and not has_overlay:
            continue
        if (root / path).exists():
            results.add(path)
    return sorted(results)


def load_config(root: Path) -> dict:
    """Read the shipped reachability contract."""
    budget = json.loads(
        (root / "scripts/ci/agent_guidance_budget.json").read_text(encoding="utf-8")
    )
    return budget["harness_reachability"]


def _record_overlay_pointer(
    root: Path,
    path: Path,
    current: str,
    raw: str,
    target: str,
    reached: set[str],
    broken: list[str],
    queue: list[str],
) -> bool:
    """Record a `.chaos-engine/` link only when physically present or backed by a source twin."""
    lexical = path.parent / target
    try:
        relative = lexical.relative_to(root).as_posix()
    except ValueError:
        return False
    if relative != ".chaos-engine" and not relative.startswith(".chaos-engine/"):
        return False
    if ".." in Path(relative).parts:
        return False
    twin = root / "chaos-engine" / relative.removeprefix(".chaos-engine/")
    overlay_exists = _overlay_present(root) and lexical.exists()
    if overlay_exists or twin.exists():
        reached.add(relative)
        if twin.is_file():
            queue.append(twin.relative_to(root).as_posix())
        return True
    broken.append(f"{current} -> {raw}")
    return True


def _enqueue_target(
    root: Path,
    path: Path,
    current: str,
    raw: str,
    reached: set[str],
    broken: list[str],
    queue: list[str],
) -> None:
    target = raw.strip().strip("<>").split("#", 1)[0]
    if not target or URI_SCHEME.match(target):
        return
    if _record_overlay_pointer(root, path, current, raw, target, reached, broken, queue):
        return
    resolved = (path.parent / target).resolve()
    try:
        relative = resolved.relative_to(root).as_posix()
    except ValueError:
        broken.append(f"{current} -> {raw} (escapes the repository)")
        return
    if relative == ".chaos-engine" or relative.startswith(".chaos-engine/"):
        twin = root / "chaos-engine" / relative.removeprefix(".chaos-engine/")
        overlay_exists = _overlay_present(root) and resolved.exists()
        if overlay_exists or twin.exists():
            reached.add(relative)
            if twin.is_file():
                queue.append(twin.relative_to(root).as_posix())
            return
        broken.append(f"{current} -> {raw}")
        return
    if not resolved.exists():
        broken.append(f"{current} -> {raw}")
        return
    queue.append(relative)


def link_walk(root: Path, entrypoint: str) -> tuple[set[str], list[str]]:
    """Walk markdown links from the entrypoint, returning reached paths and broken links."""
    root = root.resolve()
    reached: set[str] = set()
    broken: list[str] = []
    queue = [entrypoint]
    while queue:
        current = queue.pop()
        if current in reached:
            continue
        reached.add(current)
        path = root / current
        if path.suffix != ".md" or not path.is_file() or "templates" in Path(current).parts:
            continue
        for raw in MARKDOWN_LINK.findall(path.read_text(encoding="utf-8")):
            _enqueue_target(root, path, current, raw, reached, broken, queue)
    return reached, broken


CLI_POINTERS = ("AGENTS.md", "CLAUDE.md")
BOT_POINTER = "chaos-engine/references/bot-entry.md"


def entry_roots(root: Path, deployable: str) -> dict[str, list[str]]:
    """Roots of the two real entries; the shared cards come from tool.py, the one source."""
    import importlib.util

    tool_py = root / deployable / "tool.py"
    if not tool_py.is_file():
        return {}
    spec = importlib.util.spec_from_file_location("_ce_tool", tool_py)
    if spec is None or spec.loader is None:
        return {}
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    cards = [f"{deployable}{relative}" for relative in module.entry_files()]
    return {"cli": [*CLI_POINTERS, *cards], "bot": [BOT_POINTER, *cards]}


def entry_reach(root: Path, deployable: str) -> dict[str, set[str]]:
    reach: dict[str, set[str]] = {}
    for name, starts in entry_roots(root, deployable).items():
        reached: set[str] = set()
        for start in starts:
            reached |= link_walk(root, start)[0]
        reach[name] = reached
    return reach


def entry_gap(element: str, deployable: str, entries: dict[str, set[str]]) -> str:
    """Name the entries a deployable element is missing from, or return ''."""
    if not element.startswith(deployable):
        return ""
    missing = sorted(name for name, seen in entries.items() if element not in seen)
    return f"{element} (not linked from the {'/'.join(missing)} entry)" if missing else ""


def named_token_has_ancestor_file(root: Path, token: str, source: str, nodes: set[str]) -> bool:
    """True when an ancestor of `source` holds `token` as a tracked file."""
    if "*" in token or not token or token.startswith("/") or ".." in Path(token).parts:
        return False
    current = (root / source).parent
    while True:
        candidate = current / token
        try:
            relative = candidate.relative_to(root).as_posix()
        except ValueError:
            return False
        if relative in nodes and candidate.is_file():
            return True
        if current == root:
            return False
        current = current.parent


def path_tokens(root: Path, reached: set[str], roots: set[str]) -> dict[str, str]:
    """Map each harness path token found in a reachable file to the file naming it."""
    found: dict[str, str] = {}
    has_overlay = _overlay_present(root)
    for relative in sorted(reached):
        if (relative == ".chaos-engine" or relative.startswith(".chaos-engine/")) and not has_overlay:
            continue
        path = root / relative
        if path.suffix != ".md" or not path.is_file():
            continue
        content = path.read_text(encoding="utf-8")
        spans = INLINE_SPAN.findall(FENCED_BLOCK.sub("", content))
        chunks = [*spans, *FENCED_BLOCK.findall(content)]
        for token in (word for chunk in chunks for word in chunk.split()):
            if not PATH_TOKEN.match(token):
                continue
            head = token.split("/", 1)[0]
            if head == ".chaos-engine" and not has_overlay:
                continue
            if head in roots:
                found.setdefault(token, relative)
    return found


def _validate_exemptions(
    exemptions: list, elements: list[str]
) -> tuple[list[str], list[re.Pattern[str]]]:
    problems: list[str] = []
    matchers: list[re.Pattern[str]] = []
    for index, entry in enumerate(exemptions):
        label = f"exemptions[{index}]"
        if not isinstance(entry, dict):
            problems.append(f"{label} is not an object")
            continue
        pattern = entry.get("path")
        reason = entry.get("reason")
        if not isinstance(pattern, str) or not pattern.strip():
            problems.append(f"{label} has no path")
            continue
        label = f"exemptions[{index}] {pattern}"
        if not isinstance(reason, str) or not reason.strip():
            problems.append(f"{label} states no reason")
            continue
        matcher = glob_regex(pattern)
        matchers.append(matcher)
        if not any(matcher.match(candidate) for candidate in elements):
            problems.append(f"{label} matches no tracked harness element")
    return problems, matchers


def _build_nodes(tracked: list[str]) -> set[str]:
    nodes = set(tracked)
    for path in tracked:
        parts = path.split("/")
        for depth in range(1, len(parts)):
            nodes.add("/".join(parts[:depth]))
    return nodes


def harness_report(root: Path) -> dict[str, list[str]]:
    """Return every reachability defect in the tree at `root`, each as one string."""
    root = root.resolve()
    config = load_config(root)
    entrypoint = config["entrypoint"]
    deployable = config["deployable_root"].rstrip("/") + "/"
    tracked = tracked_files(root)
    element_globs = [glob_regex(pattern) for pattern in config["element_globs"]]
    roots = {pattern.split("/", 1)[0] for pattern in config["element_globs"]}

    reached, broken = link_walk(root, entrypoint)
    tokens = path_tokens(root, reached, roots)
    token_matchers = {token: glob_regex(token) for token in tokens}

    tracked_set = set(tracked)
    named_elements = {
        token
        for token in tokens
        if "*" not in token and token in tracked_set and (root / token).is_file()
    }
    elements = [
        path
        for path in tracked
        if any(matcher.match(path) for matcher in element_globs) or path in named_elements
    ]

    nodes = _build_nodes(tracked)
    stale = sorted(
        f"{token} (named in {source}) matches no tracked path"
        for token, source in tokens.items()
        if not any(token_matchers[token].match(node) for node in nodes)
        and not named_token_has_ancestor_file(root, token, source, nodes)
    )
    absorbed_by_name = sorted(
        f"{path} (named in {tokens[path]})"
        for path in named_elements
        if not any(matcher.match(path) for matcher in element_globs)
    )
    exemption_problems, exemption_matchers = _validate_exemptions(
        config.get("exemptions", []), elements
    )

    exact_tokens = {token for token in tokens if "*" not in token}
    orphans: list[str] = []
    by_link: list[str] = []
    by_exact_token: list[str] = []
    wildcard_only: list[str] = []
    entries = entry_reach(root, deployable)
    for element in elements:
        if any(matcher.match(element) for matcher in exemption_matchers):
            continue
        one_sided = entry_gap(element, deployable, entries)
        if one_sided:
            orphans.append(one_sided)
            continue
        if element in reached:
            by_link.append(element)
            continue
        if element.startswith(deployable):
            orphans.append(f"{element} (no markdown link reaches it)")
            continue
        if element in exact_tokens:
            by_exact_token.append(element)
            continue
        if any(token_matchers[token].match(element) for token in tokens):
            wildcard_only.append(element)
            orphans.append(f"{element} (only a wildcard token names it)")
            continue
        orphans.append(f"{element} (no reachable file names it)")

    return {
        "orphans": sorted(orphans),
        "entry_reach": {name: sorted(seen) for name, seen in entries.items()},
        "broken_links": sorted(broken),
        "stale_named_paths": stale,
        "absorbed_by_name": absorbed_by_name,
        "exemption_problems": sorted(exemption_problems),
        "reached": sorted(reached),
        "elements": elements,
        "by_link": sorted(by_link),
        "by_exact_token": sorted(by_exact_token),
        "wildcard_only": sorted(wildcard_only),
    }


def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for standalone reachability checks."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT, help="Repository root to inspect.")
    args = parser.parse_args(argv)
    report = harness_report(args.root.resolve())
    defects: list[str] = []
    for key in ("orphans", "broken_links", "stale_named_paths", "exemption_problems"):
        for item in report.get(key, []):
            defects.append(f"{key}: {item}")
    if defects:
        for line in defects:
            print(line, file=sys.stderr)
        return 1
    print(
        f"Harness reachability is valid: {len(report['elements'])} elements reachable from "
        f"{load_config(args.root.resolve())['entrypoint']}."
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
