#!/usr/bin/env python3
"""Validate agent guidance budgets, routing, and cost guardrails."""

from __future__ import annotations

import argparse
import json
import math
import re
import sys
from collections import defaultdict
from pathlib import Path
from urllib.parse import unquote

ROOT = Path(__file__).resolve().parents[2]
ALWAYS_LOADED_BUDGET_RELATIVE = "scripts/ci/always-loaded-budget.json"


def issue(code: str, path: str, message: str) -> dict[str, str]:
    """Create a stable validation issue."""
    return {"code": code, "path": path, "message": message}


def load_budget(path: Path) -> dict:
    """Load the JSON guidance budget."""
    return json.loads(path.read_text(encoding="utf-8"))


def relative(root: Path, path: Path) -> str:
    """Return a repository-relative POSIX path."""
    return path.resolve().relative_to(root.resolve()).as_posix()


def _overlay_present(root: Path) -> bool:
    """True only when the gitignored .chaos-engine/ overlay directory exists on disk."""
    return (root / ".chaos-engine").is_dir()


def _is_overlay_pattern(pattern: str) -> bool:
    normalized = pattern.lstrip("./") if pattern.startswith("./") else pattern
    return normalized == ".chaos-engine" or normalized.startswith(".chaos-engine/")


def expand_globs(root: Path, patterns: list[str]) -> list[Path]:
    """Expand configured repository-relative files and globs."""
    paths: set[Path] = set()
    has_overlay = _overlay_present(root)
    for pattern in patterns:
        if _is_overlay_pattern(pattern) and not has_overlay:
            continue
        if any(character in pattern for character in "*?["):
            paths.update(path for path in root.glob(pattern) if path.is_file())
        else:
            path = root / pattern
            if path.is_file():
                paths.add(path)
    return sorted(paths)


def expand_reported_globs(
    root: Path, patterns: list[str], config_key: str
) -> tuple[list[Path], list[dict[str, str]]]:
    """Expand a list-valued guidance glob, reporting any pattern matching nothing."""
    errors: list[dict[str, str]] = []
    paths: set[Path] = set()
    has_overlay = _overlay_present(root)
    for pattern in patterns:
        if _is_overlay_pattern(pattern) and not has_overlay:
            continue
        matched = expand_globs(root, [pattern])
        if not matched:
            errors.append(issue("empty-glob", pattern, f"{config_key} pattern matched no files"))
            continue
        paths.update(matched)
    return sorted(paths), errors


def require_glob_list(budget: dict, config_key: str) -> tuple[list[str], list[dict[str, str]]]:
    """Return a required list-valued glob key, or report why it cannot be scanned."""
    value = budget.get(config_key)
    if not isinstance(value, list) or not value:
        return [], [issue("empty-glob-list", config_key, "required guidance glob list is missing or empty")]
    return value, []


def _check_single_file_limits(reported: str, path: Path, limits: dict) -> list[dict[str, str]]:
    content = path.read_text(encoding="utf-8")
    checks = (
        ("max_bytes", len(content.encode("utf-8")), "size-budget", "bytes"),
        ("max_chars", len(content), "character-budget", "characters"),
        ("max_lines", len(content.splitlines()), "line-budget", "lines"),
    )
    errors: list[dict[str, str]] = []
    for key, actual, code, unit in checks:
        maximum = limits.get(key)
        if maximum is not None and actual > maximum:
            errors.append(issue(code, reported, f"{actual} {unit} exceeds configured maximum {maximum}"))
    return errors


def validate_file_budgets(root: Path, budget: dict) -> list[dict[str, str]]:
    """Validate byte, character, and line budgets."""
    errors: list[dict[str, str]] = []
    for configured_path, limits in budget.get("file_budgets", {}).items():
        if _is_overlay_pattern(configured_path) and not _overlay_present(root):
            continue
        if any(character in configured_path for character in "*?["):
            matches = []
            for path in expand_globs(root, [configured_path]):
                try:
                    matches.append((relative(root, path), path))
                except ValueError:
                    continue
        else:
            candidate = root / configured_path
            matches = [(configured_path, candidate)] if candidate.is_file() else []
        if not matches:
            errors.append(issue("missing-file", configured_path, "required guidance file is missing"))
            continue
        for reported, path in matches:
            errors.extend(_check_single_file_limits(reported, path, limits))
    return errors


def _is_positive_int(value: object) -> bool:
    return isinstance(value, int) and not isinstance(value, bool) and value > 0


def _validate_always_loaded_files(root: Path, files_cfg: object) -> list[dict[str, str]]:
    if not isinstance(files_cfg, dict) or not files_cfg:
        return [
            issue(
                "always-loaded-budget-config",
                ALWAYS_LOADED_BUDGET_RELATIVE,
                "files must be a non-empty mapping of path -> max_bytes",
            )
        ]
    errors: list[dict[str, str]] = []
    for rel_path, cap in files_cfg.items():
        max_bytes = cap.get("max_bytes") if isinstance(cap, dict) else cap
        if not isinstance(rel_path, str) or not rel_path or not _is_positive_int(max_bytes):
            errors.append(
                issue(
                    "always-loaded-budget-config",
                    ALWAYS_LOADED_BUDGET_RELATIVE,
                    f"invalid file cap for {rel_path!r}",
                )
            )
            continue
        target = root / rel_path
        if not target.is_file():
            errors.append(issue("missing-file", rel_path, "required always-loaded file is missing"))
            continue
        actual = len(target.read_text(encoding="utf-8").encode("utf-8"))
        if actual > max_bytes:
            errors.append(
                issue(
                    "always-loaded-file-budget",
                    rel_path,
                    f"{actual} bytes exceeds always-loaded cap {max_bytes}",
                )
            )
    return errors


def _validate_always_loaded_hosts(root: Path, hosts_cfg: object) -> list[dict[str, str]]:
    if not isinstance(hosts_cfg, dict) or not hosts_cfg:
        return [
            issue(
                "always-loaded-budget-config",
                ALWAYS_LOADED_BUDGET_RELATIVE,
                "hosts must be a non-empty mapping of host -> {files, max_bytes}",
            )
        ]
    errors: list[dict[str, str]] = []
    for host, spec in hosts_cfg.items():
        host_files = spec.get("files") if isinstance(spec, dict) else None
        max_bytes = spec.get("max_bytes") if isinstance(spec, dict) else None
        valid_files = (
            isinstance(host_files, list)
            and bool(host_files)
            and all(isinstance(item, str) and item for item in host_files)
        )
        if not valid_files or not _is_positive_int(max_bytes):
            errors.append(
                issue(
                    "always-loaded-budget-config",
                    ALWAYS_LOADED_BUDGET_RELATIVE,
                    f"invalid host startup budget for {host!r}",
                )
            )
            continue
        total, missing = always_loaded_body_chars(root, list(dict.fromkeys(host_files)))
        if missing:
            errors.append(
                issue(
                    "always-loaded-host-missing",
                    str(host),
                    f"missing startup files: {', '.join(missing)}",
                )
            )
            continue
        if total > max_bytes:
            errors.append(
                issue(
                    "always-loaded-host-budget",
                    str(host),
                    f"{total} startup bytes exceeds cap {max_bytes}",
                )
            )
    agent_hosts_path = root / "scripts/mcp/agent_hosts.json"
    if agent_hosts_path.is_file():
        try:
            hosts_manifest = json.loads(agent_hosts_path.read_text(encoding="utf-8"))
        except (OSError, UnicodeDecodeError, json.JSONDecodeError) as exc:
            errors.append(
                issue("always-loaded-budget-config", "scripts/mcp/agent_hosts.json", f"invalid JSON: {exc}")
            )
            return errors
        required_hosts = sorted(
            str(entry["id"])
            for entry in (hosts_manifest.get("hosts") or [])
            if isinstance(entry, dict) and entry.get("id") and entry.get("instructionFile")
        )
        for req_host in required_hosts:
            if req_host not in hosts_cfg:
                errors.append(
                    issue(
                        "always-loaded-host-coverage",
                        req_host,
                        "host with non-null instructionFile in scripts/mcp/agent_hosts.json is missing from always-loaded-budget.json",
                    )
                )
    return errors


def validate_always_loaded_budget(
    root: Path,
    always_budget_path: Path | None = None,
    *,
    require_present: bool = True,
) -> list[dict[str, str]]:
    """Enforce fail-closed per-file and per-host startup byte caps."""
    selected = always_budget_path or (root / ALWAYS_LOADED_BUDGET_RELATIVE)
    if not selected.is_file():
        if not require_present:
            return []
        return [
            issue(
                "always-loaded-budget-missing",
                ALWAYS_LOADED_BUDGET_RELATIVE,
                "required always-loaded budget file is missing",
            )
        ]
    try:
        payload = json.loads(selected.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, json.JSONDecodeError) as exc:
        return [issue("always-loaded-budget-config", ALWAYS_LOADED_BUDGET_RELATIVE, f"invalid JSON: {exc}")]
    if not isinstance(payload, dict):
        return [issue("always-loaded-budget-config", ALWAYS_LOADED_BUDGET_RELATIVE, "top-level JSON must be an object")]
    return [
        *_validate_always_loaded_files(root, payload.get("files")),
        *_validate_always_loaded_hosts(root, payload.get("hosts")),
    ]


def always_loaded_body_chars(root: Path, configured_paths: list[str]) -> tuple[int, list[str]]:
    """Count LF-normalized UTF-8 bytes a host loads before it sees the task."""
    characters = 0
    missing: list[str] = []
    for configured_path in configured_paths:
        path = root / configured_path
        if path.is_file():
            characters += len(path.read_text(encoding="utf-8").encode("utf-8"))
        else:
            missing.append(configured_path)
    return characters, missing


def skill_listing_chars(root: Path, patterns: list[str]) -> int:
    """Count the discovery metadata a host keeps resident for every skill."""
    characters = 0
    for path in expand_globs(root, patterns):
        frontmatter = parse_frontmatter(path.read_text(encoding="utf-8")) or {}
        characters += len(frontmatter.get("name", ""))
        characters += len(frontmatter.get("description", ""))
    return characters


def validate_host_contexts(root: Path, budget: dict) -> list[dict[str, str]]:
    """Check the two surfaces a host pays for, against documented host limits."""
    errors: list[dict[str, str]] = []
    body_maximum = budget.get("max_always_loaded_body_chars")
    listing_maximum = budget.get("max_skill_listing_chars")
    for host, configured_paths in budget.get("host_contexts", {}).items():
        characters, missing = always_loaded_body_chars(root, configured_paths)
        if missing:
            errors.append(
                issue("host-context-missing", host, f"missing context files: {', '.join(missing)}")
            )
            continue
        if body_maximum is not None and characters > body_maximum:
            errors.append(
                issue(
                    "host-body-budget",
                    host,
                    f"{characters} always-loaded UTF-8 bytes exceeds configured maximum {body_maximum}",
                )
            )
    if listing_maximum is None:
        return errors
    for host, patterns in budget.get("host_skill_metadata_globs", {}).items():
        _, pattern_errors = expand_reported_globs(
            root, patterns, f"host_skill_metadata_globs.{host}"
        )
        errors.extend(pattern_errors)
        characters = skill_listing_chars(root, patterns)
        if characters > listing_maximum:
            errors.append(
                issue(
                    "host-listing-budget",
                    host,
                    f"{characters} skill-listing characters exceeds configured maximum {listing_maximum}",
                )
            )
    return errors


ROUTED_SKILL_NAME = re.compile(r"`([a-z][a-z0-9]*(?:-[a-z0-9]+)+)`")


def routed_skill_names(content: str) -> list[str]:
    """Return every skill name the routing table hands off to."""
    return sorted(set(ROUTED_SKILL_NAME.findall(content)))


def validate_routing_bridges(root: Path, budget: dict) -> list[dict[str, str]]:
    """Prove every skill the router names resolves to a real SKILL.md."""
    configured = budget.get("routing_bridges")
    if not configured:
        return []
    source_relative = configured.get("source", "")
    source = root / source_relative
    if not source.is_file():
        return [issue("routing-bridge-source", source_relative, "routing source is missing")]
    content = source.read_text(encoding="utf-8")
    roots = configured.get("skill_roots", [])
    errors: list[dict[str, str]] = []

    def resolves(name: str) -> bool:
        return any((root / skills_root / name / "SKILL.md").is_file() for skills_root in roots)

    for name in routed_skill_names(content):
        if not resolves(name):
            errors.append(
                issue(
                    "routing-bridge-missing",
                    source_relative,
                    f"routed skill has no SKILL.md under {', '.join(roots)}: {name}",
                )
            )
    for name in configured.get("required_names", []):
        if name not in content:
            errors.append(
                issue(
                    "routing-bridge-unrouted",
                    source_relative,
                    f"required handoff is not routed: {name}",
                )
            )
    return errors


def validate_total_reduction(root: Path, budget: dict) -> list[dict[str, str]]:
    """Keep the consolidated guidance below the approved baseline reduction."""
    baseline = budget.get("reduction_baseline_bytes")
    minimum_reduction = budget.get("minimum_reduction_percent")
    if baseline is None or minimum_reduction is None:
        return []
    patterns, errors = require_glob_list(budget, "total_guidance_globs")
    if errors:
        return errors
    paths, glob_errors = expand_reported_globs(root, patterns, "total_guidance_globs")
    errors.extend(glob_errors)
    current = sum(len(path.read_text(encoding="utf-8").encode("utf-8")) for path in paths)
    maximum = math.floor(baseline * (1 - minimum_reduction / 100))
    if current > maximum:
        errors.append(
            issue(
                "total-reduction",
                "agent-guidance",
                f"{current} bytes exceeds {maximum}; minimum reduction is {minimum_reduction}%",
            )
        )
    return errors


_BLOCK_SCALAR_HEADER = re.compile(r"^[|>][+-]?\d*$")


def _fold_block_lines(block_lines: list[str], folded: bool) -> str:
    if not folded:
        return "\n".join(block_lines).strip()
    paragraphs: list[str] = []
    current: list[str] = []
    for block_line in block_lines:
        if block_line:
            current.append(block_line)
        elif current:
            paragraphs.append(" ".join(current))
            current = []
    if current:
        paragraphs.append(" ".join(current))
    return "\n\n".join(paragraphs)


def parse_frontmatter(content: str) -> dict[str, str] | None:
    """Parse simple top-level YAML frontmatter without external dependencies."""
    if not content.startswith("---\n"):
        return None
    marker = content.find("\n---\n", 4)
    if marker < 0:
        return None
    lines = content[4:marker].splitlines()
    values: dict[str, str] = {}
    index = 0
    while index < len(lines):
        raw_line = lines[index]
        index += 1
        if ":" not in raw_line or raw_line[:1].isspace():
            continue
        key, value = raw_line.split(":", 1)
        key = key.strip()
        value = value.strip()
        if _BLOCK_SCALAR_HEADER.match(value):
            block_lines: list[str] = []
            while index < len(lines) and (lines[index][:1].isspace() or not lines[index].strip()):
                block_lines.append(lines[index].strip())
                index += 1
            values[key] = _fold_block_lines(block_lines, value.startswith(">"))
        else:
            values[key] = value.strip("\"'")
    return values


def markdown_body(content: str) -> str:
    """Return Markdown after optional frontmatter."""
    if not content.startswith("---\n"):
        return content.strip()
    marker = content.find("\n---\n", 4)
    return content[marker + 5 :].strip() if marker >= 0 else content.strip()


def quoted_yaml_value(content: str, key: str) -> str | None:
    """Read one quoted scalar from the small agents/openai.yaml interface."""
    match = re.search(rf'(?m)^\s*{re.escape(key)}:\s*"([^"]*)"\s*$', content)
    return match.group(1) if match else None


def validate_skill_interface(
    root: Path, directory: Path, skill_name: str
) -> list[dict[str, str]]:
    """Validate concise Codex UI metadata for a discoverable skill."""
    metadata_path = directory / "agents/openai.yaml"
    metadata_relative = relative(root, metadata_path)
    if not metadata_path.is_file():
        return [issue("skill-metadata", metadata_relative, "agents/openai.yaml is required")]

    content = metadata_path.read_text(encoding="utf-8")
    display_name = quoted_yaml_value(content, "display_name")
    short_description = quoted_yaml_value(content, "short_description")
    default_prompt = quoted_yaml_value(content, "default_prompt")
    errors: list[dict[str, str]] = []
    if not display_name:
        errors.append(issue("skill-metadata", metadata_relative, "display_name is required"))
    if not short_description or not 25 <= len(short_description) <= 64:
        errors.append(
            issue(
                "skill-metadata",
                metadata_relative,
                "short_description must be 25 to 64 characters",
            )
        )
    if not default_prompt or f"${skill_name}" not in default_prompt:
        errors.append(
            issue(
                "skill-metadata",
                metadata_relative,
                f"default_prompt must mention ${skill_name}",
            )
        )
    if not re.search(r"(?m)^\s*allow_implicit_invocation:\s*true\s*$", content):
        errors.append(
            issue(
                "skill-metadata",
                metadata_relative,
                "allow_implicit_invocation must be true",
            )
        )
    return errors


def _validate_single_skill_dir(
    root: Path, directory: Path, limits: dict
) -> list[dict[str, str]]:
    skill_path = directory / "SKILL.md"
    skill_relative = relative(root, skill_path)
    if not skill_path.is_file():
        return [issue("skill-missing", skill_relative, "skill directory must contain SKILL.md")]
    content = skill_path.read_text(encoding="utf-8")
    frontmatter = parse_frontmatter(content)
    if frontmatter is None:
        return [issue("skill-frontmatter", skill_relative, "valid YAML frontmatter is required")]
    errors: list[dict[str, str]] = []
    if frontmatter.get("name") != directory.name:
        errors.append(issue("skill-name", skill_relative, "frontmatter name must match the skill directory"))
    description = frontmatter.get("description", "")
    if not description:
        errors.append(issue("skill-description", skill_relative, "frontmatter description is required"))
    max_desc = limits.get("max_description_chars")
    if max_desc is not None and len(description) > max_desc:
        errors.append(issue("skill-description-budget", skill_relative, f"description exceeds {max_desc} characters"))
    body = markdown_body(content)
    max_body = limits.get("max_body_chars")
    if max_body is not None and len(body) > max_body:
        errors.append(issue("skill-body-budget", skill_relative, f"body exceeds {max_body} characters"))
    max_lines = limits.get("max_skill_md_lines")
    if max_lines is not None and len(body.splitlines()) > max_lines:
        actual_lines = len(body.splitlines())
        errors.append(
            issue("skill-line-budget", skill_relative, f"{actual_lines} body lines exceeds configured maximum {max_lines}")
        )
    max_bytes = limits.get("max_skill_md_bytes")
    if max_bytes is not None and len(content.encode("utf-8")) > max_bytes:
        actual_bytes = len(content.encode("utf-8"))
        errors.append(
            issue("skill-md-byte-budget", skill_relative, f"{actual_bytes} bytes exceeds configured maximum {max_bytes}")
        )
    if limits.get("require_openai_yaml"):
        errors.extend(validate_skill_interface(root, directory, directory.name))
    return errors


def validate_skills(root: Path, budget: dict) -> list[dict[str, str]]:
    """Validate discoverable skill directories and required frontmatter."""
    errors: list[dict[str, str]] = []
    configured_roots = budget.get("skills_roots")
    if configured_roots is None:
        configured_roots = [budget.get("skills_root", ".github/skills")]
    for configured_root in configured_roots:
        skills_root = root / configured_root
        if not skills_root.is_dir():
            errors.append(issue("skill-root-missing", configured_root, "skills root is missing"))
            continue
        directories = sorted(path for path in skills_root.iterdir() if path.is_dir())
        non_empty = [d for d in directories if any(p.is_file() for p in d.rglob("*"))]
        actual_names = {d.name for d in non_empty}
        expected_names = set(budget.get("expected_skill_names", {}).get(configured_root, []))
        if expected_names:
            for missing in sorted(expected_names - actual_names):
                errors.append(issue("skill-set", configured_root, f"expected skill is missing: {missing}"))
            for unexpected in sorted(actual_names - expected_names):
                errors.append(issue("skill-set", configured_root, f"unexpected skill is present: {unexpected}"))
        limits = budget.get("skill_budgets", {}).get(configured_root, {})
        for directory in non_empty:
            errors.extend(_validate_single_skill_dir(root, directory, limits))
    return errors


def _origin_generated_overlay_target(root: Path, resolved: Path) -> bool:
    """True only when a `.chaos-engine/` link resolves inside a physically present overlay or source twin."""
    try:
        relative_path = resolved.relative_to(root.resolve()).as_posix()
    except ValueError:
        return False
    prefix = ".chaos-engine/"
    if not relative_path.startswith(prefix):
        return False
    if _overlay_present(root) and resolved.exists():
        return True
    source = root / "chaos-engine" / relative_path[len(prefix) :]
    return source.exists()


def local_link_targets(path: Path, content: str) -> list[str]:
    """Extract relative Markdown links and Claude-style imports."""
    del path
    targets = re.findall(r"\[[^\]]*\]\(([^)]+)\)", content)
    targets.extend(re.findall(r"(?m)^@([^\s]+)\s*$", content))
    return targets


def validate_local_references(root: Path, files: list[Path]) -> list[dict[str, str]]:
    """Validate local Markdown links and imported files."""
    errors: list[dict[str, str]] = []
    for path in files:
        content = path.read_text(encoding="utf-8")
        for raw_target in local_link_targets(path, content):
            target = unquote(raw_target.strip().strip("<>"))
            if not target or target.startswith(("#", "http://", "https://", "mailto:", "app://")):
                continue
            target = target.split("#", 1)[0]
            resolved = (path.parent / target).resolve()
            try:
                rel_target = resolved.relative_to(root.resolve()).as_posix()
            except ValueError:
                errors.append(
                    issue(
                        "reference-outside-root",
                        relative(root, path),
                        f"local reference leaves the repository: {raw_target}",
                    )
                )
                continue
            if _is_overlay_pattern(rel_target):
                if not _origin_generated_overlay_target(root, resolved):
                    errors.append(
                        issue(
                            "broken-reference",
                            relative(root, path),
                            f"local reference does not exist: {raw_target}",
                        )
                    )
                continue
            if not resolved.exists():
                errors.append(
                    issue(
                        "broken-reference",
                        relative(root, path),
                        f"local reference does not exist: {raw_target}",
                    )
                )
    return errors


def validate_scopes(root: Path, budget: dict) -> list[dict[str, str]]:
    """Ensure every path-scoped instruction matches repository files."""
    errors: list[dict[str, str]] = []
    for configured_path in budget.get("scope_files", []):
        path = root / configured_path
        if not path.is_file():
            continue
        frontmatter = parse_frontmatter(path.read_text(encoding="utf-8"))
        pattern = frontmatter.get("applyTo") if frontmatter else None
        if not pattern:
            errors.append(issue("scope-frontmatter", configured_path, "applyTo frontmatter is required"))
        elif not any(candidate.is_file() for candidate in root.glob(pattern)):
            errors.append(issue("unmatched-scope", configured_path, f"applyTo matches no files: {pattern}"))
    return errors


def validate_forbidden_patterns(
    root: Path, files: list[Path], budget: dict
) -> list[dict[str, str]]:
    """Reject costly mandates from active guidance."""
    errors: list[dict[str, str]] = []
    compiled = [
        (re.compile(entry["pattern"]), entry["message"])
        for entry in budget.get("forbidden_patterns", [])
    ]
    for path in files:
        content = path.read_text(encoding="utf-8")
        for pattern, message in compiled:
            if pattern.search(content):
                errors.append(issue("forbidden-mandate", relative(root, path), message))
    return errors


def validate_stale_references(
    root: Path, files: list[Path], budget: dict
) -> list[dict[str, str]]:
    """Reject references to retired active guidance surfaces."""
    errors: list[dict[str, str]] = []
    stale_references = budget.get("stale_references", [])
    for path in files:
        content = path.read_text(encoding="utf-8")
        for stale_reference in stale_references:
            if stale_reference in content:
                errors.append(
                    issue(
                        "stale-reference",
                        relative(root, path),
                        f"references retired path: {stale_reference}",
                    )
                )
    return errors


def normalized_paragraphs(content: str, minimum: int) -> list[str]:
    """Return normalized long prose paragraphs for duplicate detection."""
    paragraphs: list[str] = []
    for paragraph in re.split(r"\n\s*\n", content):
        normalized = re.sub(r"\s+", " ", paragraph).strip().lower()
        if len(normalized) >= minimum and not normalized.startswith("```"):
            paragraphs.append(normalized)
    return paragraphs


def validate_duplicate_paragraphs(
    root: Path, files: list[Path], budget: dict
) -> list[dict[str, str]]:
    """Reject exact long-paragraph duplication across active guidance."""
    minimum = budget.get("duplicate_paragraph_min_chars", 180)
    locations: dict[str, list[str]] = defaultdict(list)
    for path in files:
        for paragraph in normalized_paragraphs(path.read_text(encoding="utf-8"), minimum):
            locations[paragraph].append(relative(root, path))
    errors: list[dict[str, str]] = []
    for paths in locations.values():
        if len(paths) > 1:
            errors.append(
                issue(
                    "duplicate-paragraph",
                    paths[0],
                    f"long paragraph is duplicated in: {', '.join(paths)}",
                )
            )
    return errors


GUIDANCE_LINE_GLOBS = (
    "AGENTS.md",
    "CLAUDE.md",
    "GEMINI.md",
    ".agents/skills/README.md",
    "chaos-engine/skills/*/SKILL.md",
    "chaos-engine/references/**/*.md",
    "shaft-skills/ce-pack/references/**/*.md",
    ".github/copilot-instructions.md",
    ".github/instructions/*.instructions.md",
)
MIN_DUPLICATE_LINE_CHARS = 40
ALLOWED_GUIDANCE_REPEATS = (
    "Load [ChaosEngine](",
    "Load [act-as-mohab](",
    "Do not restate policy here.",
)
_GUIDANCE_TABLE_SEPARATOR = re.compile(r"^\|?\s*:?-{3,}")
_GUIDANCE_BARE_COMMAND = re.compile(r"^(?:[A-Z_]+=\S+ )*python3? \.chaos-engine/\S+\.py\b[^.;]*$")
_GUIDANCE_BARE_LINK = re.compile(r"^\[[^\]]+\]\([^)]+\)$")
SKILLS_MAP = ".agents/skills/README.md"


def _guidance_scaffold(line: str, following: list[str]) -> bool:
    if line.startswith("|") and following and _GUIDANCE_TABLE_SEPARATOR.match(following[0].strip()):
        return True
    return bool(_GUIDANCE_BARE_COMMAND.match(line) or _GUIDANCE_BARE_LINK.match(line))


def _guidance_line_key(line: str, following: list[str]) -> str | None:
    if len(line) < MIN_DUPLICATE_LINE_CHARS or set(line) <= set("|- "):
        return None
    if _guidance_scaffold(line, following):
        return None
    if any(line.startswith(prefix) for prefix in ALLOWED_GUIDANCE_REPEATS):
        return None
    return line


def duplicated_guidance_lines(root: Path, files: list[Path]) -> list[dict[str, str]]:
    """Return one issue per guidance line copied into a second file."""
    seen: dict[str, list[str]] = {}
    for path in files:
        lines = path.read_text(encoding="utf-8").splitlines()
        for index, raw in enumerate(lines):
            key = _guidance_line_key(raw.strip(), lines[index + 1 : index + 2])
            if key is None:
                continue
            seen.setdefault(key, []).append(relative(root, path))
    errors: list[dict[str, str]] = []
    for line, locations in seen.items():
        paths = sorted(set(locations))
        if len(paths) < 2:
            continue
        rendered = ", ".join(paths)
        errors.append(
            issue(
                "duplicate-guidance-line",
                paths[0],
                f"identical guidance line of {len(line)} characters in {rendered}: {line}",
            )
        )
    return errors


def validate_duplicate_guidance_lines(root: Path) -> list[dict[str, str]]:
    """Scan the guidance globs for a line repeated in a second file."""
    return duplicated_guidance_lines(root, expand_globs(root, list(GUIDANCE_LINE_GLOBS)))


def validate_reference_skills_map(root: Path) -> list[dict[str, str]]:
    """Fail when a reference, playbook, or mastery chapter is absent from the skills map."""
    readme = root / SKILLS_MAP
    content = readme.read_text(encoding="utf-8") if readme.is_file() else ""
    errors: list[dict[str, str]] = []
    patterns = (
        "chaos-engine/references/*.md",
        "chaos-engine/references/playbooks/*.md",
        "chaos-engine/references/shaft-mastery/*.md",
        "shaft-skills/ce-pack/references/playbooks/*.md",
        "shaft-skills/ce-pack/references/shaft-mastery/*.md",
    )
    paths = (path for pattern in patterns for path in root.glob(pattern))
    for path in sorted(paths):
        link = "../../" + path.relative_to(root).as_posix()
        if link in content:
            continue
        errors.append(
            issue(
                "skills-map-missing",
                path.relative_to(root).as_posix(),
                f"skills map is missing {link}",
            )
        )
    return errors


EXECUTABLE_SPEC_SCHEMA = (
    (
        "Resolved caller matrix",
        ("Site", "Effective cwd/path", "Runtime/version/platform", "Permissions/trust", "Configuration precedence", "Input existence"),
    ),
    (
        "State/failure matrix",
        ("State", "Immutable ownership", "Preflight", "Mutation order", "Mixed state", "Atomicity", "Concurrency", "Idempotency", "Recovery", "Fail-closed"),
    ),
    (
        "Acceptance-to-proof map",
        ("Criterion or invariant", "Positive proof", "Negative or mutation proof", "Command"),
    ),
)
EXECUTABLE_SPEC_CONSULT_CLAUSES = (
    "For cross-cutting or hard-to-reverse work, the three matrices below are mandatory.",
    "Every required cell must be resolved. Blank cells, TODO, TBD, placeholders, and guesses are invalid, even when qualified by explanatory text.",
    "Any unresolved cell blocks RED/GREEN.",
    "Every acceptance criterion and invariant must map to positive and negative proof.",
    "At least one sibling/caller omission mutation must fail.",
    "Record the completed matrices on the target GitHub issue comment before the first implementing commit.",
    "Add one resolved data row for every caller/site, every state/transition/failure mode, and every acceptance criterion/invariant.",
)
EXECUTABLE_SPEC_PLANNING_CLAUSE = (
    "Record the completed executable-specification matrices on the target GitHub issue comment before the first implementing commit."
)
EXECUTABLE_SPEC_REGRESSION_INTRO = (
    "Treat these as mandatory regression prompts when relevant. Cover each applicable scenario:"
)
EXECUTABLE_SPEC_REGRESSION_SCENARIOS = (
    "- Effective working-directory/path resolution.",
    "- Interpreter/version/conditional dependency marker.",
    "- Mixed owned+unknown preflight.",
    "- Immutable ownership.",
    "- Atomic backup/concurrent replacement.",
    "- Post-migration adapter/link resolution.",
)


def split_markdown_table_row(line: str) -> tuple[str, ...]:
    """Split one Markdown row while treating an escaped pipe as cell text."""
    stripped = line.strip()
    if not stripped.startswith("|") or not stripped.endswith("|"):
        return ()
    cells: list[str] = []
    current: list[str] = []
    index = 1
    end = len(stripped) - 1
    while index < end:
        character = stripped[index]
        if character == "|":
            slash_count = 0
            while slash_count < len(current) and current[-1 - slash_count] == "\\":
                slash_count += 1
            if slash_count:
                del current[-slash_count:]
                current.extend("\\" for _unused in range(slash_count // 2))
            if slash_count % 2:
                current.append("|")
                index += 1
                continue
            cells.append("".join(current).strip())
            current = []
        else:
            current.append(character)
        index += 1
    cells.append("".join(current).strip())
    return tuple(cells)


def _without_fenced_markdown(text: str) -> str:
    """Remove fenced code samples before interpreting operative guidance."""
    visible: list[str] = []
    fence_character: str | None = None
    fence_length = 0
    for line in text.splitlines(keepends=True):
        if fence_character is None:
            opener = re.match(r"^\s*(`{3,}|~{3,})", line)
            if opener:
                marker = opener.group(1)
                fence_character = marker[0]
                fence_length = len(marker)
                continue
            visible.append(line)
            continue
        closer = re.fullmatch(r"\s*(`{3,}|~{3,})\s*(?:\r?\n)?", line)
        if (
            closer
            and closer.group(1)[0] == fence_character
            and len(closer.group(1)) >= fence_length
        ):
            fence_character = None
            fence_length = 0
            continue
    return "".join(visible)


def executable_spec_cell_is_unresolved(cell: str) -> bool:
    """True when a cell leaves an executable-specification value unresolved."""
    value = cell.strip()
    if not value or value == "?" or value in {"—", "–"}:
        return True
    searchable = re.sub(r"https?://\S+|\b(?:query\s+)?\?\S+|\bglob\s+\S+", "", value, flags=re.IGNORECASE)
    negative_proof = re.fullmatch(
        r"negative\s+proof\s+(?:rejects?|blocks?|forbids?|fails?)\s+(.*)",
        searchable,
        re.IGNORECASE,
    )
    if negative_proof:
        marker_list = re.sub(
            r"\b(?:todo|tbd|tba|tbc|to\s+be\s+confirmed|pending|n\s*/\s*a|"
            r"guess\s+placeholders?|placeholders?)\b",
            "",
            negative_proof.group(1),
            flags=re.IGNORECASE,
        )
        if not re.sub(r"\b(?:and|or)\b|[\s,;/]+", "", marker_list, flags=re.IGNORECASE):
            return False
    searchable = re.sub(
        r"^unknown(?=\s+target\s+is\s+(?:rejected|verified)\s+by\b)",
        "",
        searchable,
        flags=re.IGNORECASE,
    )
    searchable = re.sub(
        r"^assumption(?=\s+is\s+(?:rejected|verified)\s+by\b)",
        "",
        searchable,
        flags=re.IGNORECASE,
    )
    return bool(
        re.search(
            r"\b(?:todo|tbd|tba|tbc|to\s+be\s+confirmed|pending|placeholder|n\s*/\s*a|"
            r"guess(?:es|ed|ing)?|probably|maybe|likely|unknown|"
            r"assum(?:e|ed|ing|ption))\b",
            searchable,
            re.IGNORECASE,
        )
        or re.search(r"(?:<[^>]+>|\[[^\]]+\])", searchable)
    )


def _executable_spec_section(text: str) -> str | None:
    matches = list(
        re.finditer(
            r"(?m)^## Executable specification for consequential work\s*$",
            text,
        )
    )
    if len(matches) != 1:
        return None
    tail = text[matches[0].end() :]
    next_section = re.search(r"(?m)^## (?!#)", tail)
    return tail[: next_section.start()] if next_section else tail


def _extract_table_groups(block: str) -> list[list[str]]:
    groups: list[list[str]] = []
    current: list[str] = []
    for line in block.splitlines():
        if line.strip().startswith("|"):
            current.append(line)
        elif current:
            groups.append(current)
            current = []
    if current:
        groups.append(current)
    return groups


def _validate_single_spec_table(
    name: str, columns: tuple[str, ...], table_lines: list[str], path: str
) -> list[dict[str, str]]:
    if len(table_lines) < 2:
        return [issue("executable-spec-structure", path, f"{name} table is missing")]
    header = split_markdown_table_row(table_lines[0])
    if header != columns:
        return [issue("executable-spec-structure", path, f"{name} columns must be exactly {columns}")]
    separator = split_markdown_table_row(table_lines[1])
    if len(separator) != len(columns) or any(not re.fullmatch(r":?-{3,}:?", cell) for cell in separator):
        return [issue("executable-spec-structure", path, f"{name} separator is invalid")]
    errors: list[dict[str, str]] = []
    for row_number, line in enumerate(table_lines[2:], 1):
        cells = split_markdown_table_row(line)
        repeated_sep = len(cells) == len(columns) and all(re.fullmatch(r":?-{3,}:?", c) for c in cells)
        if cells == columns or repeated_sep:
            errors.append(issue("executable-spec-structure", path, f"{name} contains a second table"))
            continue
        if len(cells) != len(columns):
            errors.append(
                issue(
                    "executable-spec-structure",
                    path,
                    f"{name} row {row_number} has {len(cells)} cells; expected {len(columns)}",
                )
            )
            continue
        for column, cell in zip(columns, cells):
            if executable_spec_cell_is_unresolved(cell):
                errors.append(
                    issue(
                        "executable-spec-unresolved",
                        path,
                        f"{name} row {row_number} column {column} is blank or unresolved",
                    )
                )
    return errors


def _validate_executable_spec_tables(section: str, path: str) -> list[dict[str, str]]:
    headings = re.findall(r"(?m)^### ([^\r\n]+?)\s*$", section)
    expected_names = [name for name, _columns in EXECUTABLE_SPEC_SCHEMA]
    if headings != expected_names:
        return [
            issue(
                "executable-spec-structure",
                path,
                f"matrix headings must be exactly {expected_names}",
            )
        ]
    errors: list[dict[str, str]] = []
    for name, columns in EXECUTABLE_SPEC_SCHEMA:
        marker = f"### {name}"
        start = section.index(marker) + len(marker)
        end = section.find("\n### ", start)
        block = section[start : end if end >= 0 else len(section)]
        table_groups = _extract_table_groups(block)
        if len(table_groups) != 1:
            errors.append(issue("executable-spec-structure", path, f"{name} must contain exactly one table"))
            continue
        errors.extend(_validate_single_spec_table(name, columns, table_groups[0], path))
    return errors


def validate_executable_spec_guidance(root: Path) -> list[dict[str, str]]:
    """Validate #4656's source-controlled structural planning contract."""
    consult_relative = "chaos-engine/references/consult-first.md"
    planning_relative = "chaos-engine/references/work-github-planning.md"
    consult_path = root / consult_relative
    planning_path = root / planning_relative
    if not consult_path.exists():
        return []
    try:
        consult = _without_fenced_markdown(consult_path.read_text(encoding="utf-8"))
        planning = _without_fenced_markdown(planning_path.read_text(encoding="utf-8"))
    except OSError as error:
        return [issue("executable-spec-guidance", consult_relative, f"guidance could not be read: {error}")]
    errors: list[dict[str, str]] = []
    compact_planning = " ".join(planning.split())
    if " ".join(EXECUTABLE_SPEC_PLANNING_CLAUSE.split()) not in compact_planning:
        errors.append(
            issue(
                "executable-spec-policy",
                planning_relative,
                f"mandatory clause changed or is missing: {EXECUTABLE_SPEC_PLANNING_CLAUSE}",
            )
        )
    section = _executable_spec_section(consult)
    if section is None:
        errors.append(
            issue(
                "executable-spec-structure",
                consult_relative,
                "exactly one executable-specification section is required",
            )
        )
        return errors
    compact_preamble = " ".join(section.split("###", 1)[0].split())
    for clause in EXECUTABLE_SPEC_CONSULT_CLAUSES:
        if " ".join(clause.split()) not in compact_preamble:
            errors.append(
                issue(
                    "executable-spec-policy",
                    consult_relative,
                    f"mandatory clause changed or is missing before the matrices: {clause}",
                )
            )
    normalized_lines = {" ".join(line.split()) for line in section.splitlines() if line.strip()}
    for clause in (EXECUTABLE_SPEC_REGRESSION_INTRO, *EXECUTABLE_SPEC_REGRESSION_SCENARIOS):
        if " ".join(clause.split()) not in normalized_lines:
            errors.append(
                issue(
                    "executable-spec-policy",
                    consult_relative,
                    f"mandatory regression prompt changed or is missing: {clause}",
                )
            )
    errors.extend(_validate_executable_spec_tables(section, consult_relative))
    return errors


def mandated_chain_bytes(root: Path, budget: dict, host: str) -> int:
    """Bytes a host must load before any task: pointer + core + identity + profile + SessionStart."""
    chain = budget.get("mandated_chain", {})
    files = [*chain.get("hosts", {}).get(host, []), *chain.get("common", [])]
    total = 0
    has_overlay = _overlay_present(root)
    for name in dict.fromkeys(files):
        if _is_overlay_pattern(name) and not has_overlay:
            continue
        path = root / name
        if path.is_file():
            total += len(path.read_text(encoding="utf-8").encode("utf-8"))
    if host in chain.get("session_start_hosts", []):
        total += int(chain.get("session_start_bytes", 0))
    return total


def mandated_chain_errors(root: Path, budget: dict) -> list[dict[str, str]]:
    """#6176: the whole mandated chain, not only host_contexts, fits one budget per host."""
    chain = budget.get("mandated_chain")
    if not isinstance(chain, dict):
        return []
    maximum = chain.get("max_bytes")
    if not isinstance(maximum, int) or maximum <= 0:
        return [
            issue(
                "mandated-chain-config",
                "scripts/ci/agent_guidance_budget.json",
                "mandated_chain.max_bytes must be a positive integer",
            )
        ]
    errors: list[dict[str, str]] = []
    for host in chain.get("hosts", {}):
        size = mandated_chain_bytes(root, budget, host)
        if size > maximum:
            errors.append(
                issue(
                    "mandated-chain-budget",
                    "scripts/ci/agent_guidance_budget.json",
                    f"{host} mandated chain is {size} bytes; budget is {maximum}",
                )
            )
    return errors


def validate_repository(root: Path = ROOT, budget_path: Path | None = None) -> list[dict[str, str]]:
    """Run every guidance validation and return sorted issues."""
    selected_budget = budget_path or root / "scripts/ci/agent_guidance_budget.json"
    budget = load_budget(selected_budget)
    active_patterns, active_key_errors = require_glob_list(budget, "active_guidance_globs")
    reference_patterns, reference_key_errors = require_glob_list(budget, "reference_scan_globs")
    active_files, active_glob_errors = expand_reported_globs(
        root, active_patterns, "active_guidance_globs"
    )
    reference_files, reference_glob_errors = expand_reported_globs(
        root, reference_patterns, "reference_scan_globs"
    )
    require_always_budget = budget_path is None or (root / ALWAYS_LOADED_BUDGET_RELATIVE).exists()
    errors = [
        *validate_file_budgets(root, budget),
        *validate_always_loaded_budget(root, require_present=require_always_budget),
        *validate_host_contexts(root, budget),
        *mandated_chain_errors(root, budget),
        *validate_total_reduction(root, budget),
        *validate_skills(root, budget),
        *validate_routing_bridges(root, budget),
        *validate_local_references(root, reference_files),
        *validate_scopes(root, budget),
        *validate_forbidden_patterns(root, active_files, budget),
        *validate_stale_references(root, reference_files, budget),
        *validate_duplicate_paragraphs(root, active_files, budget),
        *validate_duplicate_guidance_lines(root),
        *validate_reference_skills_map(root),
        *validate_executable_spec_guidance(root),
        *active_key_errors,
        *reference_key_errors,
        *active_glob_errors,
        *reference_glob_errors,
    ]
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
        print("Agent guidance budgets, routing, references, and refresh gates are valid.")
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
