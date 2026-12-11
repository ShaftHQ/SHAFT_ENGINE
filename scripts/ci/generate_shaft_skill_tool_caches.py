#!/usr/bin/env python3
"""Generate and verify 3-tier SHAFT agentic skill, MCP schema, and CLI command caches."""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from pathlib import Path
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from scripts.mcp import generate_shaft_skill_tool_caches as tier1_cache  # noqa: E402

TOOL_INDEX_PATH = REPO_ROOT / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json"
CLI_COMMAND_INDEX_PATH = REPO_ROOT / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json"
MCP_SCHEMA_CONTRACT_PATH = REPO_ROOT / "shaft-mcp/src/test/resources/contracts/mcp-tool-schemas.json"

TIER2_CACHE_DIR = REPO_ROOT / "shaft-skills/cache"
MCP_DIGEST_PATH = TIER2_CACHE_DIR / "mcp-tool-schemas.digest.json"
CLI_DIGEST_PATH = TIER2_CACHE_DIR / "cli-commands.digest.json"
FLUENT_DIGEST_PATH = TIER2_CACHE_DIR / "fluent-api.digest.json"
PROPERTIES_DIGEST_PATH = TIER2_CACHE_DIR / "properties.digest.json"
SKILL_INDEX_PATH = REPO_ROOT / "shaft-skills/skill-index.json"
PROPERTY_CATALOG_PATH = (
    REPO_ROOT / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
)
FLUENT_API_SOURCES: tuple[tuple[str, str], ...] = (
    ("SHAFT.GUI.WebDriver.browser", "shaft-engine/src/main/java/com/shaft/gui/browser/BrowserActions.java"),
    ("SHAFT.GUI.WebDriver.element", "shaft-engine/src/main/java/com/shaft/gui/element/ElementActions.java"),
    ("SHAFT.GUI.Locator", "shaft-engine/src/main/java/com/shaft/gui/internal/locator/Locator.java"),
    ("SHAFT.GUI.Mobile", "shaft-engine/src/main/java/com/shaft/gui/mobile/MobileActions.java"),
    ("SHAFT.API", "shaft-engine/src/main/java/com/shaft/api/RestActions.java"),
    ("SHAFT.API.RequestBuilder", "shaft-engine/src/main/java/com/shaft/api/RequestBuilder.java"),
    ("SHAFT.DB", "shaft-engine/src/main/java/com/shaft/db/DatabaseActions.java"),
    ("SHAFT.CLI.terminal", "shaft-engine/src/main/java/com/shaft/cli/TerminalActions.java"),
    ("SHAFT.CLI.file", "shaft-engine/src/main/java/com/shaft/cli/FileActions.java"),
    ("SHAFT.Validations", "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java"),
)

TOOLSET_PRESETS: dict[str, tuple[str, ...]] = {
    "web": ("engine", "browser", "element"),
    "mobile": ("engine", "mobile", "element"),
    "api-db": ("api", "db"),
    "desktop": ("engine", "desktop"),
    "cli-file": ("cli",),
    "triage": ("doctor", "trace", "healer"),
    "authoring": ("capture", "planner", "coding-partner", "design", "test-automation", "project", "guide"),
    "config": ("properties", "visual"),
}

IN_PROCESS_STATELESS_TOOLS = frozenset({
    "api_request",
    "api_generate_snippet",
    "api_graphql",
    "api_compare_json",
    "api_sse_sample",
    "db_query",
    "db_assert_query",
    "file_read",
    "file_write",
    "file_assert",
    "terminal_exec",
    "tools_search",
    "properties_list",
    "properties_validate",
    "properties_effective",
    "properties_profiles",
    "properties_init_secrets",
    "visual_baselines_list",
    "visual_baselines_resolve",
    "test_code_guardrails_check",
    "shaft_project_init_ci",
})


def _sha256_bytes(payload: bytes) -> str:
    return hashlib.sha256(payload).hexdigest()


def _canonical_json(value: Any) -> str:
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False) + "\n"


def _load_json(path: Path) -> dict[str, Any]:
    return json.loads(path.read_text(encoding="utf-8"))


def build_mcp_digest(tool_index: dict[str, Any], schema_bytes: bytes | None = None) -> dict[str, Any]:
    """Build deterministic content-addressed Tier-2 MCP schema digest."""
    tools = sorted(tool_index.get("tools") or [], key=lambda item: str(item.get("name") or ""))
    schema_hash = _sha256_bytes(
        schema_bytes if schema_bytes is not None else _canonical_json(tool_index).encode("utf-8")
    )
    by_service: dict[str, dict[str, Any]] = {}
    compact_tools: list[dict[str, Any]] = []
    for entry in tools:
        name = str(entry.get("name") or "")
        service = str(entry.get("service") or "")
        toolset = tier1_cache.SERVICE_TOOLSETS.get(service, service.lower())
        params = [str(param.get("name") or "") for param in (entry.get("params") or [])]
        required = [
            str(param.get("name") or "")
            for param in (entry.get("params") or [])
            if bool(param.get("required"))
        ]
        by_service.setdefault(service, {"toolset": toolset, "tools": []})["tools"].append(name)
        compact_tools.append(
            {
                "name": name,
                "params": params,
                "required": required,
                "service": service,
                "statelessHint": name in IN_PROCESS_STATELESS_TOOLS,
            }
        )

    payload: dict[str, Any] = {
        "schemaVersion": "2.0",
        "sourceSchemaSha256": schema_hash,
        "toolCount": len(compact_tools),
        "serviceCount": len(by_service),
        "presets": {key: list(value) for key, value in sorted(TOOLSET_PRESETS.items())},
        "services": {service: by_service[service] for service in sorted(by_service)},
        "tools": compact_tools,
        "tier3DeltaProtocol": {
            "elementRefPrefix": "@e",
            "etagHeader": "x-shaft-snapshot-etag",
            "unchangedField": "unchanged",
        },
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    return payload


def build_cli_digest(command_index: dict[str, Any], tool_index: dict[str, Any]) -> dict[str, Any]:
    """Build deterministic content-addressed Tier-2 CLI command digest."""
    commands = sorted(command_index.get("commands") or [], key=lambda item: str(item.get("name") or ""))
    compact_commands: list[dict[str, Any]] = []
    for cmd in commands:
        name = str(cmd.get("name") or "")
        desc = str(cmd.get("description") or "")
        subs = [
            token.strip().rstrip(".")
            for token in (desc.split(":", 1)[1].split(".", 1)[0].split("|") if ":" in desc and "|" in desc else [])
            if token.strip()
        ]
        compact_commands.append(
            {
                "description": desc,
                "name": name,
                "subcommands": subs,
                "supportsSession": name in {
                    "browser", "element", "mobile", "desktop", "explore", "capture", "session", "call",
                },
                "supportsStateless": name in {
                    "api", "db", "file", "terminal", "doctor", "triage", "report", "codegen",
                    "tools", "guide", "setup", "design", "project", "completion", "call",
                    "properties", "visual", "trace", "test",
                },
            }
        )

    stateless_tools = sorted(
        str(entry.get("name") or "")
        for entry in (tool_index.get("tools") or [])
        if str(entry.get("name") or "") in IN_PROCESS_STATELESS_TOOLS
    )
    payload: dict[str, Any] = {
        "schemaVersion": "2.0",
        "sourceCommandIndexSha256": _sha256_bytes(_canonical_json(command_index).encode("utf-8")),
        "commandCount": len(compact_commands),
        "commands": compact_commands,
        "inProcessStatelessTools": stateless_tools,
        "displayModes": ["headless", "headed"],
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    return payload


def _extract_public_methods(source_text: str, *, limit: int = 24) -> list[str]:
    pattern = re.compile(
        r"^\s{4,8}public\s+(?:static\s+)?(?:[\w.<>?\[\], ]+?)\s+([a-z][A-Za-z0-9_]*)\s*\(([^;{}]{0,120})\)"
    )
    seen: list[str] = []
    seen_set: set[str] = set()
    for line in source_text.splitlines():
        m = pattern.match(line)
        if not m:
            continue
        name = m.group(1)
        params = re.sub(r"\s+", " ", m.group(2).strip())
        # Compact parameter type-only list for tight offline digest size (<= 14 KB total)
        param_types = []
        if params:
            for part in params.split(","):
                tokens = part.strip().split()
                if len(tokens) >= 2:
                    param_types.append(tokens[-2].split("<", 1)[0])
        sig = f"{name}({', '.join(param_types)})"
        if sig not in seen_set:
            seen_set.add(sig)
            seen.append(sig)
            if len(seen) >= limit:
                break
    return seen


def build_fluent_api_digest(root: Path = REPO_ROOT) -> dict[str, Any]:
    """Build <= 14 KB content-addressed fluent SHAFT Java API signature digest."""
    hasher = hashlib.sha256()
    surfaces: dict[str, list[str]] = {}
    for label, rel_path in FLUENT_API_SOURCES:
        file_path = root / rel_path
        raw = file_path.read_bytes() if file_path.is_file() else b""
        hasher.update(rel_path.encode("utf-8") + b"\0" + raw)
        text = raw.decode("utf-8", errors="replace")
        # For SHAFT.Validations, focus on nested Validations static class or SHAFT entries
        if label == "SHAFT.Validations" and "public static class Validations" in text:
            text = text.split("public static class Validations", 1)[1][:6000]
        surfaces[label] = _extract_public_methods(text, limit=16)

    payload: dict[str, Any] = {
        "schemaVersion": "1.0",
        "sourceSha256": hasher.hexdigest(),
        "surfaces": surfaces,
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    if len(_canonical_json(payload).encode("utf-8")) > 14336:
        raise tier1_cache.CacheError("fluent-api.digest.json exceeded 14 KB ceiling")
    return payload


def build_properties_digest(root: Path = REPO_ROOT) -> dict[str, Any]:
    """Build <= 8 KB content-addressed digest of property-catalog.json categories and core keys."""
    cat_path = root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
    raw = cat_path.read_bytes() if cat_path.is_file() else b"{}"
    catalog = json.loads(raw.decode("utf-8"))
    entries = catalog.get("properties") or []
    by_category: dict[str, dict[str, Any]] = {}
    for entry in entries:
        cat = str(entry.get("category") or entry.get("ownerInterface") or "general")
        bucket = by_category.setdefault(cat, {"count": 0, "keys": []})
        bucket["count"] += 1
        key = str(entry.get("key") or "")
        if key and len(bucket["keys"]) < 4:
            bucket["keys"].append(key)
    payload: dict[str, Any] = {
        "schemaVersion": "1.0",
        "sourceCatalogSha256": _sha256_bytes(raw),
        "propertyCount": len(entries),
        "categories": {k: by_category[k] for k in sorted(by_category, key=str.casefold)},
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    if len(_canonical_json(payload).encode("utf-8")) > 8192:
        raise tier1_cache.CacheError("properties.digest.json exceeded 8 KB ceiling")
    return payload


def build_skill_index(
    root: Path = REPO_ROOT, overrides: dict[Path, bytes] | None = None
) -> dict[str, Any]:
    """Build casefold-sorted L1/L2 shaft-skills/skill-index.json with bytes, sha256, and <=7 keywords."""
    dev_root = root / "shaft-skills/shaft-developer"
    entries: list[dict[str, Any]] = []
    override_map = {p.resolve(): b for p, b in (overrides or {}).items()}
    for md_path in sorted(dev_root.rglob("*.md")):
        rel = md_path.relative_to(dev_root).as_posix()
        raw = override_map.get(md_path.resolve(), md_path.read_bytes())
        tier = "L1" if rel == "SKILL.md" else "L2"
        if rel == "SKILL.md":
            hop = 0
        elif "/" not in rel or rel.count("/") == 1:
            hop = 1
        else:
            hop = 2
        stem = md_path.stem.replace("-", " ").lower().split()
        keywords = [w for w in dict.fromkeys(stem) if len(w) > 1][:7]
        entries.append(
            {
                "bytes": len(raw),
                "hopDistance": hop,
                "keywords": keywords,
                "path": rel,
                "sha256": _sha256_bytes(raw),
                "tier": tier,
            }
        )
    entries.sort(key=lambda item: item["path"].casefold())
    return {
        "schemaVersion": "1.0",
        "entryCount": len(entries),
        "entries": entries,
    }


def expected_outputs(root: Path = REPO_ROOT) -> dict[Path, str]:
    """Compute exact expected contents for Tier-1, Tier-2 caches, and skill-index.json."""
    tool_index = _load_json(root / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json")
    command_index = _load_json(root / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json")
    schema_contract = root / "shaft-mcp/src/test/resources/contracts/mcp-tool-schemas.json"
    schema_bytes = schema_contract.read_bytes() if schema_contract.is_file() else None

    mcp_md = tier1_cache.render_mcp(tool_index)
    cli_md = tier1_cache.render_cli(tool_index)
    mcp_digest = _canonical_json(build_mcp_digest(tool_index, schema_bytes))
    cli_digest = _canonical_json(build_cli_digest(command_index, tool_index))

    outputs: dict[Path, str] = {
        root / "shaft-skills/shaft-developer/references/mcp-cache.md": mcp_md,
        root / "shaft-skills/shaft-developer/references/cli-cache.md": cli_md,
        root / "shaft-skills/cache/mcp-tool-schemas.digest.json": mcp_digest,
        root / "shaft-skills/cache/cli-commands.digest.json": cli_digest,
    }
    if (root / "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java").is_file():
        outputs[root / "shaft-skills/cache/fluent-api.digest.json"] = _canonical_json(build_fluent_api_digest(root))
    if (root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json").is_file():
        outputs[root / "shaft-skills/cache/properties.digest.json"] = _canonical_json(build_properties_digest(root))
    if (root / "shaft-skills/shaft-developer/SKILL.md").is_file():
        cache_overrides = {
            root / "shaft-skills/shaft-developer/references/mcp-cache.md": mcp_md.encode("utf-8"),
            root / "shaft-skills/shaft-developer/references/cli-cache.md": cli_md.encode("utf-8"),
        }
        outputs[root / "shaft-skills/skill-index.json"] = _canonical_json(
            build_skill_index(root, overrides=cache_overrides)
        )
    return outputs


def verify_caches(root: Path = REPO_ROOT) -> list[str]:
    """Return relative paths of missing or stale cache artifacts under root."""
    stale: list[str] = []
    for path, expected in expected_outputs(root).items():
        if not path.is_file() or path.read_text(encoding="utf-8") != expected:
            stale.append(path.relative_to(root).as_posix())
    return stale


def write_caches(root: Path = REPO_ROOT) -> list[str]:
    """Write all Tier-1 and Tier-2 cache artifacts cleanly."""
    written: list[str] = []
    for path, content in expected_outputs(root).items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8", newline="\n")
        written.append(path.relative_to(root).as_posix())
    return written


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--verify", "--check", dest="verify", action="store_true", help="verify zero cache drift without writing")
    parser.add_argument("--root", type=Path, default=REPO_ROOT, help="Repository root")
    args = parser.parse_args(argv)
    root = args.root.resolve()
    try:
        if args.verify:
            stale = verify_caches(root)
            if stale:
                print("stale shaft 3-tier caches: " + ", ".join(stale), file=sys.stderr)
                return 1
            print("SHAFT 3-tier skill, MCP schema, and CLI command caches are up to date.")
            return 0
        for rel in write_caches(root):
            print(rel)
        return 0
    except (OSError, json.JSONDecodeError, tier1_cache.CacheError) as exc:
        print(f"generate_shaft_skill_tool_caches: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
