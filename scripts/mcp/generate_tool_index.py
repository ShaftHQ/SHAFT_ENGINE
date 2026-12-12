#!/usr/bin/env python3
"""Merges the Java-dumped mechanical tool schema with the curated overlay into tool-index.json.

Inputs live outside packaged shaft-mcp resources under scripts/mcp/data/:
  1. scripts/mcp/data/tool-index-mechanical.json (dumped by ToolIndexMechanicalDumpTest)
  2. scripts/mcp/data/tool-index-overlay.json + optional scripts/mcp/data/overlay.d/*.json shards
Output:
  3. shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
DATA_DIR = REPO_ROOT / "scripts" / "mcp" / "data"
RESOURCE_DIR = REPO_ROOT / "shaft-mcp" / "src" / "main" / "resources" / "META-INF" / "shaft-mcp"
DEFAULT_MECHANICAL_PATH = DATA_DIR / "tool-index-mechanical.json"
DEFAULT_OVERLAY_PATH = DATA_DIR / "tool-index-overlay.json"
DEFAULT_OVERLAY_DIR = DATA_DIR / "overlay.d"
DEFAULT_OUTPUT_PATH = RESOURCE_DIR / "tool-index.json"
GENERATOR_RELATIVE_PATH = "scripts/mcp/generate_tool_index.py"


class ToolIndexMergeError(RuntimeError):
    """Raised when the mechanical dump and curated overlay inputs disagree or collide."""


def _merge_param(param: dict, curated_defaults: dict) -> dict:
    return {
        "name": param["name"],
        "type": param["type"],
        "required": param["required"],
        "default": curated_defaults.get(param["name"]),
        "description": param.get("description"),
    }


def _extract_shard_tools(shard: object, shard_path: Path) -> dict[str, dict]:
    if not isinstance(shard, dict):
        raise ToolIndexMergeError(f"overlay shard {shard_path.name} must be a JSON object")
    raw_tools = shard.get("tools") if isinstance(shard.get("tools"), dict) else None
    mapping = raw_tools if raw_tools is not None else {
        key: value for key, value in shard.items() if key != "schemaVersion"
    }
    extracted: dict[str, dict] = {}
    for name, entry in mapping.items():
        if not isinstance(name, str) or not name.strip() or not isinstance(entry, dict):
            raise ToolIndexMergeError(f"invalid tool entry {name!r} in overlay shard {shard_path.name}")
        extracted[name] = entry
    return extracted


def load_overlay(overlay_path: Path, overlay_dir: Path | None = None) -> dict:
    """Load base tool-index-overlay.json and merge any sorted overlay.d/*.json shards."""
    base = json.loads(overlay_path.read_text(encoding="utf-8"))
    if not isinstance(base, dict) or not isinstance(base.get("tools"), dict):
        raise ToolIndexMergeError(f"{overlay_path.name} must contain a 'tools' object")
    merged_tools = dict(base["tools"])
    effective_dir = overlay_dir if overlay_dir is not None else (overlay_path.parent / "overlay.d")
    if effective_dir.is_dir():
        seen_in_shards: dict[str, str] = {}
        for shard_path in sorted(effective_dir.glob("*.json")):
            shard_tools = _extract_shard_tools(
                json.loads(shard_path.read_text(encoding="utf-8")), shard_path
            )
            for name, entry in shard_tools.items():
                prior = seen_in_shards.get(name)
                if prior is not None:
                    raise ToolIndexMergeError(
                        f"duplicate overlay.d tool entry {name!r} in {prior} and {shard_path.name}"
                    )
                seen_in_shards[name] = shard_path.name
                merged_tools[name] = entry
    return {"schemaVersion": base.get("schemaVersion", "1.0"), "tools": merged_tools}


def merge(mechanical: dict, overlay: dict) -> dict:
    """Merges a mechanical-dump document and a curated-overlay document into one tool-index."""
    mechanical_tools = mechanical["tools"]
    overlay_tools = overlay["tools"]

    mechanical_names = {tool["name"] for tool in mechanical_tools}
    overlay_names = set(overlay_tools.keys())

    missing_from_overlay = sorted(mechanical_names - overlay_names)
    unknown_in_overlay = sorted(overlay_names - mechanical_names)
    if missing_from_overlay or unknown_in_overlay:
        problems = []
        if missing_from_overlay:
            problems.append(f"tool(s) with no curated overlay entry: {missing_from_overlay}")
        if unknown_in_overlay:
            problems.append(f"overlay entry/entries for tool(s) that no longer exist: {unknown_in_overlay}")
        raise ToolIndexMergeError(
            "tool-index-overlay.json is out of sync with tool-index-mechanical.json -- "
            + "; ".join(problems)
        )

    merged_tools = []
    for tool in mechanical_tools:
        curated = overlay_tools[tool["name"]]
        curated_defaults = curated.get("paramDefaults", {})
        merged_tools.append({
            "name": tool["name"],
            "service": tool["service"],
            "description": tool["description"],
            "params": [_merge_param(param, curated_defaults) for param in tool["params"]],
            "mutation": curated["mutation"],
            "sensitive": curated["sensitive"],
            "intentKeywords": curated.get("intentKeywords", []),
            "slashAlias": curated.get("slashAlias"),
            "cliCommand": curated.get("cliCommand"),
            "example": curated.get("example"),
        })

    return {"schemaVersion": "1.0", "tools": merged_tools}


def render(document: dict) -> str:
    return json.dumps(document, indent=2) + "\n"


def build(
    mechanical_path: Path, overlay_path: Path, overlay_dir: Path | None = None
) -> str:
    mechanical = json.loads(mechanical_path.read_text(encoding="utf-8"))
    overlay = load_overlay(overlay_path, overlay_dir=overlay_dir)
    return render(merge(mechanical, overlay))


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Merge the mechanical tool-index dump with the curated overlay into tool-index.json.",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Verify the checked-in tool-index.json matches the merge output; do not write.",
    )
    parser.add_argument("--mechanical-path", type=Path, default=DEFAULT_MECHANICAL_PATH)
    parser.add_argument("--overlay-path", type=Path, default=DEFAULT_OVERLAY_PATH)
    parser.add_argument(
        "--overlay-dir",
        type=Path,
        default=None,
        help="Optional overlay.d directory of *.json fragments (defaults to <overlay-path>/../overlay.d).",
    )
    parser.add_argument("--output-path", type=Path, default=DEFAULT_OUTPUT_PATH)
    parser.add_argument(
        "--cli-cache-path",
        type=Path,
        default=None,
        help="Optional explicit mirror path (shaft-cli packages canonical tool-index.json directly via pom.xml).",
    )
    return parser.parse_args(argv)


def _check_outputs(
    output_path: Path,
    cli_cache_path: Path | None,
    expected: bytes,
    mechanical_path: Path,
    overlay_path: Path,
) -> int:
    if not output_path.is_file():
        print(
            f"generate_tool_index: {output_path} does not exist; run "
            f"'python3 {GENERATOR_RELATIVE_PATH}' to generate it.",
            file=sys.stderr,
        )
        return 1
    existing = output_path.read_bytes().replace(b"\r\n", b"\n")
    if existing != expected:
        print(
            f"generate_tool_index: {output_path} is out of date with "
            f"{mechanical_path.name}/{overlay_path.name}. Re-run "
            f"'python3 {GENERATOR_RELATIVE_PATH}' and commit the result.",
            file=sys.stderr,
        )
        return 1
    if cli_cache_path is not None:
        if not cli_cache_path.is_file():
            print(
                f"generate_tool_index: {cli_cache_path} does not exist; run "
                f"'python3 {GENERATOR_RELATIVE_PATH}' to generate it.",
                file=sys.stderr,
            )
            return 1
        if cli_cache_path.read_bytes().replace(b"\r\n", b"\n") != expected:
            print(
                f"generate_tool_index: {cli_cache_path} is out of date with {output_path}.",
                file=sys.stderr,
            )
            return 1
    suffix = f" and {cli_cache_path}" if cli_cache_path is not None else ""
    print(f"{output_path}{suffix} are up to date.")
    return 0


def main(argv: list[str]) -> int:
    args = parse_args(argv)
    try:
        content = build(args.mechanical_path, args.overlay_path, args.overlay_dir)
    except (ToolIndexMergeError, FileNotFoundError, json.JSONDecodeError) as exc:
        print(f"generate_tool_index: {exc}", file=sys.stderr)
        return 1

    if args.check:
        return _check_outputs(
            args.output_path,
            args.cli_cache_path,
            content.encode("utf-8"),
            args.mechanical_path,
            args.overlay_path,
        )

    args.output_path.parent.mkdir(parents=True, exist_ok=True)
    args.output_path.write_text(content, encoding="utf-8", newline="\n")
    if args.cli_cache_path is not None:
        args.cli_cache_path.parent.mkdir(parents=True, exist_ok=True)
        args.cli_cache_path.write_text(content, encoding="utf-8", newline="\n")
    suffix = f" and {args.cli_cache_path}" if args.cli_cache_path is not None else ""
    print(f"Generated {args.output_path}{suffix}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
