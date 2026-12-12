#!/usr/bin/env python3
"""Lint the canonical .agents/skills/*/SKILL.md files for structural hygiene.

Checks frontmatter presence/well-formedness, description quality (states
what the skill does and when to use it), dead `references/*.md` links
(resolved relative to each SKILL.md's own directory), and the per-skill byte
budget. The byte budget is read from the same `agent_guidance_budget.json`
`validate_agent_setup.py` already uses, not duplicated here — see
`skill_budgets[".agents/skills"].max_skill_md_bytes`.

Adapted (not copied) from bmad-method's `tools/skill-validator.md` rule
catalog (MIT-licensed), trimmed to the rules that fit this repo's skill
authoring conventions: no `bmad-`-prefixed name requirement, no step-file or
workflow-variable rules (SHAFT skills are prose, not the bmad step-machine).
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from scripts.ci.validate_agent_guidance import (  # noqa: E402
    load_budget,
    markdown_body,
    parse_frontmatter,
    relative,
)

SKILLS_ROOT = ".agents/skills"
# #6177: lint the real skill roots, not only the (empty in source) host map.
SKILLS_ROOTS = (SKILLS_ROOT, "chaos-engine/skills", "chaos-engine/vendor/*/skills")
NON_SKILL_SUPPORT_DIRS = frozenset({"references", "ce-pack", "ce-addons", "cache"})
MIN_DESCRIPTION_CHARS = 20
# Loose, deliberately broad signal set for "states when to use it" -- this is
# a MEDIUM-severity hygiene nudge, not a grammar check; see bmad's own
# SKILL-06 detection note ("absence of a trigger phrase suggests...").
WHEN_TO_USE_SIGNALS = (
    "use when",
    "use for",
    "use on",
    "use if",
    "use during",
    "before ",
    "trigger",
    "invoke",
    "load at",
    "start of",
    "when the",
    "when working",
    "when implementing",
)
REFERENCE_BACKTICK_PATTERN = re.compile(r"`(references/[^`]+\.md)`")
REFERENCE_LINK_PATTERN = re.compile(r"\[[^\]]*\]\((references/[^)#]+\.md)")


def issue(code: str, path: str, message: str) -> dict[str, str]:
    """Create a stable skill-hygiene issue."""
    return {"code": code, "path": path, "message": message}


def referenced_markdown_paths(content: str) -> list[str]:
    """Return every `references/*.md` path cited by backtick or Markdown link."""
    found = REFERENCE_BACKTICK_PATTERN.findall(content)
    found.extend(REFERENCE_LINK_PATTERN.findall(content))
    return found


def validate_skill(
    root: Path, skill_dir: Path, max_skill_md_bytes: int
) -> list[dict[str, str]]:
    """Validate one skill directory's SKILL.md against the hygiene rules."""
    skill_path = skill_dir / "SKILL.md"
    skill_relative = relative(root, skill_path)
    if not skill_path.is_file():
        return [
            issue("skill-missing", skill_relative, "skill directory must contain SKILL.md")
        ]

    content = skill_path.read_text(encoding="utf-8")
    frontmatter = parse_frontmatter(content)
    if frontmatter is None:
        return [
            issue(
                "frontmatter-malformed",
                skill_relative,
                "SKILL.md must open with a well-formed --- frontmatter block",
            )
        ]

    errors: list[dict[str, str]] = []

    name = frontmatter.get("name")
    if not name:
        errors.append(issue("frontmatter-name", skill_relative, "frontmatter name is required"))
    elif name != skill_dir.name:
        errors.append(
            issue(
                "frontmatter-name",
                skill_relative,
                f"frontmatter name '{name}' must match directory '{skill_dir.name}'",
            )
        )

    description = frontmatter.get("description", "")
    if not description:
        errors.append(
            issue("frontmatter-description", skill_relative, "frontmatter description is required")
        )
    else:
        if len(description) < MIN_DESCRIPTION_CHARS:
            errors.append(
                issue(
                    "description-too-thin",
                    skill_relative,
                    f"description is only {len(description)} characters; state what the skill does",
                )
            )
        lowered = description.lower()
        if not any(signal in lowered for signal in WHEN_TO_USE_SIGNALS):
            errors.append(
                issue(
                    "description-missing-trigger",
                    skill_relative,
                    "description must state when to use the skill "
                    "(e.g. 'Use when ...', 'before ...', a named trigger word/phrase)",
                )
            )

    if not markdown_body(content):
        errors.append(
            issue("body-empty", skill_relative, "SKILL.md must have body content after the frontmatter")
        )

    for raw_target in referenced_markdown_paths(content):
        target = skill_dir / raw_target
        if not target.is_file():
            errors.append(
                issue("dead-reference", skill_relative, f"references a missing file: {raw_target}")
            )

    actual_bytes = len(content.encode("utf-8"))
    if actual_bytes > max_skill_md_bytes:
        errors.append(
            issue(
                "byte-budget",
                skill_relative,
                f"{actual_bytes} bytes exceeds configured maximum {max_skill_md_bytes}",
            )
        )

    return errors


def product_skill_errors(root: Path, budget: dict) -> list[dict[str, str]]:
    """Fail closed unless the product pack has exactly one discoverable entrypoint."""
    skills = root / "shaft-skills"
    if not skills.is_dir():
        return []
    found = []
    for path in sorted(skills.rglob("SKILL.md")):
        relative = path.relative_to(skills)
        if relative.parts and relative.parts[0] in NON_SKILL_SUPPORT_DIRS:
            continue
        found.append(path)
    expected = skills / "shaft-developer" / "SKILL.md"
    if not found or not expected.is_file():
        shown = ", ".join(path.relative_to(root).as_posix() for path in found) or "none"
        return [
            issue(
                "product-entrypoint",
                "shaft-skills/shaft-developer/SKILL.md",
                f"expected exactly shaft-skills/shaft-developer/SKILL.md, found {shown}",
            )
        ]
    errors: list[dict[str, str]] = []
    if found != [expected]:
        shown = ", ".join(path.relative_to(root).as_posix() for path in found)
        errors.append(
            issue(
                "product-entrypoint",
                "shaft-skills/shaft-developer/SKILL.md",
                f"expected exactly shaft-skills/shaft-developer/SKILL.md, found {shown}",
            )
        )
    if expected.is_file():
        max_bytes = _root_budget(budget, expected.parent, root)
        if max_bytes is None:
            errors.append(
                issue(
                    "budget-config",
                    "scripts/ci/agent_guidance_budget.json",
                    f"skill_budgets[{SKILLS_ROOT!r}].max_skill_md_bytes is not configured",
                )
            )
        else:
            errors.extend(validate_skill(root, expected.parent, max_bytes))
    return errors


def skill_dirs(root: Path = ROOT) -> list[Path]:
    """Every skill directory under the configured roots (globs allowed)."""
    found: list[Path] = []
    for pattern in SKILLS_ROOTS:
        for skills_root in sorted(root.glob(pattern)):
            if skills_root.is_dir():
                found.extend(sorted(path for path in skills_root.iterdir() if path.is_dir()))
    return found


def _root_budget(budget: dict, skill_dir: Path, root: Path) -> int | None:
    budgets = budget.get("skill_budgets", {})
    parent = skill_dir.parent.relative_to(root).as_posix()
    for key in (parent, "chaos-engine/skills" if parent.startswith("chaos-engine/") else SKILLS_ROOT, SKILLS_ROOT):
        value = budgets.get(key, {}).get("max_skill_md_bytes")
        if value is not None:
            return value
    return None


MAX_DESCRIPTION_CHARS = 140
MAX_L2_REF_BYTES = 16384
MARKDOWN_LINK_NO_ANCHOR = re.compile(r"\[[^\]]*\]\(([^)]+)\)")
BACKTICK_SPAN = re.compile(r"`[^`]*`")


def _wave3_budget_errors(root: Path, hub: Path, skills_root: Path) -> list[dict[str, str]]:
    errors: list[dict[str, str]] = []
    fm = parse_frontmatter(hub.read_text(encoding="utf-8")) or {}
    desc = fm.get("description", "")
    if len(desc) > MAX_DESCRIPTION_CHARS:
        errors.append(
            issue(
                "description-too-long",
                relative(root, hub),
                f"description is {len(desc)} chars > {MAX_DESCRIPTION_CHARS} limit",
            )
        )
    for md_path in sorted(skills_root.rglob("*.md")):
        byte_len = len(md_path.read_text(encoding="utf-8").encode("utf-8"))
        if byte_len > MAX_L2_REF_BYTES:
            errors.append(
                issue(
                    "reference-byte-budget",
                    relative(root, md_path),
                    f"{byte_len} bytes exceeds {MAX_L2_REF_BYTES} B limit",
                )
            )
    return errors


def _wave3_bfs_errors(root: Path, hub: Path, dev_root: Path) -> list[dict[str, str]]:
    resolved_dev = dev_root.resolve()
    visited: dict[Path, int] = {hub.resolve(): 0}
    queue: list[tuple[Path, int]] = [(hub.resolve(), 0)]
    while queue:
        current, depth = queue.pop(0)
        if depth >= 2:
            continue
        _enqueue_md_neighbors(current, depth, resolved_dev, visited, queue)
    errors: list[dict[str, str]] = []
    for md_path in sorted(resolved_dev.rglob("*.md")):
        hop = visited.get(md_path.resolve())
        if hop is None or hop > 2:
            errors.append(
                issue(
                    "unreachable-or-3hop-l2",
                    relative(root, md_path),
                    f"must be reachable within <= 2 hops from shaft-developer/SKILL.md (hop={hop})",
                )
            )
    return errors


def _enqueue_md_neighbors(
    current: Path,
    depth: int,
    resolved_dev: Path,
    visited: dict[Path, int],
    queue: list[tuple[Path, int]],
) -> None:
    scrubbed = BACKTICK_SPAN.sub("", current.read_text(encoding="utf-8"))
    for raw in MARKDOWN_LINK_NO_ANCHOR.findall(scrubbed):
        target = raw.strip().strip("<>").split("#", 1)[0].split("?", 1)[0]
        if not target or target.startswith(("http://", "https://", "mailto:")) or not target.endswith(".md"):
            continue
        resolved = (current.parent / target).resolve()
        if resolved.is_file() and resolved.is_relative_to(resolved_dev):
            if resolved not in visited or depth + 1 < visited[resolved]:
                visited[resolved] = depth + 1
                queue.append((resolved, depth + 1))


def _wave3_contradiction_errors(root: Path, skills_root: Path, routing: Path) -> list[dict[str, str]]:
    errors: list[dict[str, str]] = []
    ce_entry = skills_root / "ce-pack" / "entrypoint.md"
    if ce_entry.is_file() and "reflection-checkpoints.md" in ce_entry.read_text(encoding="utf-8"):
        errors.append(issue("sync-contradiction", relative(root, ce_entry), "cites retired reflection-checkpoints.md"))
    ce_routing = skills_root / "ce-pack" / "references" / "routing.md"
    if ce_routing.is_file():
        rt = ce_routing.read_text(encoding="utf-8")
        for banned in ("consult-first.md", "tdd-failure-modes.md"):
            if banned in rt:
                errors.append(issue("sync-contradiction", relative(root, ce_routing), f"cites retired {banned}"))
    pdca = skills_root / "ce-pack" / "references" / "playbooks" / "agentic-pdca-loop.md"
    if pdca.is_file() and "two independent adversarial reviews" in " ".join(pdca.read_text(encoding="utf-8").split()).lower():
        errors.append(issue("sync-contradiction", relative(root, pdca), "hardcodes two independent adversarial reviews"))
    routing_text = routing.read_text(encoding="utf-8")
    rt_clean = BACKTICK_SPAN.sub("", routing_text).lower()
    if "must not publish" in rt_clean and ".mcp.json" in routing_text.lower():
        errors.append(issue("sync-contradiction", relative(root, routing), "triggers stale-installer-boundary phrase"))
    return errors


def _wave3_shaft_skills_errors(root: Path) -> list[dict[str, str]]:
    """Enforce #8340 L1/L2 contracts: <=140c desc, <=16,384 B L2 cap, <=2-hop BFS, 0 sync contradictions."""
    skills_root = root / "shaft-skills"
    hub = skills_root / "shaft-developer" / "SKILL.md"
    routing = skills_root / "shaft-developer" / "references" / "routing.md"
    if not hub.is_file() or not routing.is_file():
        return []
    return [
        *_wave3_budget_errors(root, hub, skills_root),
        *_wave3_bfs_errors(root, hub, skills_root / "shaft-developer"),
        *_wave3_contradiction_errors(root, skills_root, routing),
    ]


def validate_repository(
    root: Path = ROOT, budget_path: Path | None = None
) -> list[dict[str, str]]:
    """Run every skill-hygiene check across canonical skills and return sorted issues."""
    budget = load_budget(budget_path or root / "scripts/ci/agent_guidance_budget.json")
    product_errors = product_skill_errors(root, budget)
    directories = skill_dirs(root)
    if not directories and not any(any(root.glob(pattern)) for pattern in SKILLS_ROOTS):
        return sorted(
            [*product_errors, *_wave3_shaft_skills_errors(root), issue("skill-root-missing", SKILLS_ROOT, "skills root is missing")],
            key=lambda item: (item["path"], item["code"], item["message"]),
        )

    errors: list[dict[str, str]] = []
    for skill_dir in directories:
        max_skill_md_bytes = _root_budget(budget, skill_dir, root)
        if max_skill_md_bytes is None:
            return [
                issue(
                    "budget-config",
                    "scripts/ci/agent_guidance_budget.json",
                    f"skill_budgets[{SKILLS_ROOT!r}].max_skill_md_bytes is not configured",
                )
            ]
        errors.extend(validate_skill(root, skill_dir, max_skill_md_bytes))

    errors.extend(product_errors)
    errors.extend(_wave3_shaft_skills_errors(root))
    return sorted(errors, key=lambda item: (item["path"], item["code"], item["message"]))


def build_parser() -> argparse.ArgumentParser:
    """Build the command-line parser."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT, help="Repository root to validate.")
    parser.add_argument(
        "--budget",
        type=Path,
        help="Budget JSON path. Defaults to scripts/ci/agent_guidance_budget.json under --root.",
    )
    parser.add_argument("--format", choices=("text", "json"), default="text")
    return parser


def main() -> int:
    """Run the CLI."""
    args = build_parser().parse_args()
    root = args.root.resolve()
    budget_path = args.budget.resolve() if args.budget else None
    errors = validate_repository(root, budget_path)
    if args.format == "json":
        print(json.dumps({"valid": not errors, "errors": errors}, indent=2))
    elif errors:
        for error in errors:
            print(f"{error['code']}: {error['path']}: {error['message']}", file=sys.stderr)
    else:
        print(
            "Canonical skill hygiene is valid: frontmatter, descriptions, "
            "references, and byte budgets all pass."
        )
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
