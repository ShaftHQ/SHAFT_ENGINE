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

TOOL_INDEX_PATH = REPO_ROOT / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json"
CLI_COMMAND_INDEX_PATH = REPO_ROOT / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json"
MCP_SCHEMA_CONTRACT_PATH = REPO_ROOT / "shaft-mcp/src/test/resources/contracts/mcp-tool-schemas.json"
IN_PROCESS_STATELESS_ENGINE_REL = "shaft-cli/src/main/java/com/shaft/commandline/runtime/InProcessStatelessEngine.java"
CLI_COMMAND_DIR_REL = "shaft-cli/src/main/java/com/shaft/commandline/command"
MCP_CACHE_REL = "shaft-skills/shaft-developer/references/mcp-cache.md"
CLI_CACHE_REL = "shaft-skills/shaft-developer/references/cli-cache.md"
CATALOG_LINK = "[shaft-mcp-tools.md](shaft-mcp-tools.md)"

TIER2_CACHE_DIR = REPO_ROOT / "shaft-skills/cache"
MCP_DIGEST_PATH = TIER2_CACHE_DIR / "mcp-tool-schemas.digest.json"
CLI_DIGEST_PATH = TIER2_CACHE_DIR / "cli-commands.digest.json"
FLUENT_DIGEST_PATH = TIER2_CACHE_DIR / "fluent-api.digest.json"
PROPERTIES_DIGEST_PATH = TIER2_CACHE_DIR / "properties.digest.json"
SKILL_INDEX_PATH = REPO_ROOT / "shaft-skills/skill-index.json"
PROPERTY_CATALOG_PATH = (
    REPO_ROOT / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
)
SERVICE_TOOLSETS = {
    "ApiMcpService": "api",
    "AutobotService": "autobot",
    "BrowserService": "browser",
    "CaptureService": "capture",
    "CodingPartnerService": "coding-partner",
    "DatabaseMcpService": "db, database",
    "DesignService": "design",
    "DesktopMcpService": "desktop",
    "DoctorService": "doctor",
    "ElementService": "element",
    "EngineService": "engine",
    "GatewayMcpService": "gateway",
    "GuideService": "guide",
    "HealerService": "healer, heal",
    "InfrastructureMcpService": "infrastructure, setup",
    "MobileService": "mobile",
    "PlannerService": "planner",
    "PropertiesMcpService": "properties",
    "ShaftProjectService": "project",
    "TerminalFileMcpService": "cli, terminal, file",
    "TestAutomationService": "test-automation, report",
    "TraceService": "trace",
    "VisualMcpService": "visual",
}
COLLISION_TOOLS = (
    "generate_test_report",
    "healer_run_failed_test",
    "capture_start",
    "capture_stop",
    "capture_status",
)
CLI_FORMS = (
    "shaft-cli tools [--group <group>] [--compact] [--live]",
    "shaft-cli tools describe <tool> [--json]",
    "shaft-cli retro brief|list|record|resolve|promote [--surface <surface>] [--files <paths>]",
    "shaft-cli design ingest|analyze|gherkin|examples|lexicon|coverage|lint|gap-map|readiness|handoff",
    "shaft-cli report generate|open|summary|history|flake|tags|clusters|heal|mute|unmute|mutes",
    "shaft-cli dashboard [--port <port>] [--no-open] [--repo <path>] [--self-test] [--list-schedules] [--run-schedule <id>] [--generate-allure] [--json]",
    "shaft-cli doctor analyze|suggest|local-ai-status|cause-label",
    "shaft-cli browser navigate|screenshot|dom|url",
    "shaft-cli element click|type|hover",
    "shaft-cli capture record|record-at-target|start|stop|status|code|checkpoint|mode|pick-locator|candidates|step-delete|step-reorder|api-start|api-status|api-transactions|api-leaves|api-stop|api-generate",
    "shaft-cli codegen [--session <path>] [--emit-page-object [--pages-package <pkg>]]",
    "shaft-cli api request|graphql|grpc|sse|schema-check|diff [--assert-status <code>] [--assert-json <path=val>] [--emit-java]",
    "shaft-cli mobile inspector-start|inspector-status|inspector-stop|inspector-record",
    "shaft-cli setup catalog|profiles [--json]",
    "shaft-cli setup doctor|status|verify --profile REPORTING [--json]",
    "shaft-cli setup plan --profile REPORTING --mode MANAGED --output <absolute-plan.json>",
    "shaft-cli setup install|apply|update --plan <absolute-plan.json> --approve <sha256:digest>",
    "shaft-cli setup start|stop --profile <profile>",
    "shaft-cli setup logs --profile REPORTING",
    "shaft-cli guide search",
    "shaft-cli session start|status|stop",
    "shaft-cli call <tool> [json]",
    "shaft-cli call <TOOL> [key=value ...] [--args '<json>'] [--json] [--stdio-ok]",
)

FLUENT_API_SURFACE_SOURCES: tuple[tuple[str, tuple[str, ...], int], ...] = (
    (
        "SHAFT.GUI.WebDriver.browser",
        ("shaft-engine/src/main/java/com/shaft/gui/browser/BrowserActions.java",),
        14,
    ),
    (
        "SHAFT.GUI.WebDriver.element",
        (
            "shaft-engine/src/main/java/com/shaft/gui/element/internal/Actions.java",
            "shaft-engine/src/main/java/com/shaft/gui/element/ElementActions.java",
            "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java#SikuliActions",
        ),
        18,
    ),
    (
        "SHAFT.GUI.WebDriver.touch",
        ("shaft-engine/src/main/java/com/shaft/gui/element/TouchActions.java",),
        12,
    ),
    (
        "SHAFT.GUI.Locator",
        (
            "shaft-engine/src/main/java/com/shaft/gui/internal/locator/Locator.java",
            "shaft-engine/src/main/java/com/shaft/gui/internal/locator/LocatorBuilder.java",
        ),
        18,
    ),
    (
        "SHAFT.GUI.Playwright",
        (
            "shaft-engine/src/main/java/com/shaft/gui/playwright/browser/BrowserActions.java",
            "shaft-engine/src/main/java/com/shaft/gui/playwright/element/ElementActions.java",
            "shaft-engine/src/main/java/com/shaft/gui/playwright/validation/PlaywrightDriverAssertions.java",
        ),
        14,
    ),
    (
        "SHAFT.GUI.Mobile",
        ("shaft-engine/src/main/java/com/shaft/gui/mobile/MobileActions.java",),
        12,
    ),
    (
        "SHAFT.API",
        ("shaft-engine/src/main/java/com/shaft/api/RestActions.java",),
        12,
    ),
    (
        "SHAFT.API.RequestBuilder",
        ("shaft-engine/src/main/java/com/shaft/api/RequestBuilder.java",),
        14,
    ),
    (
        "SHAFT.DB",
        ("shaft-engine/src/main/java/com/shaft/db/DatabaseActions.java",),
        10,
    ),
    (
        "SHAFT.CLI.terminal",
        ("shaft-engine/src/main/java/com/shaft/cli/TerminalActions.java",),
        10,
    ),
    (
        "SHAFT.CLI.file",
        ("shaft-engine/src/main/java/com/shaft/cli/FileActions.java",),
        12,
    ),
    (
        "SHAFT.Validations",
        (
            "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java#Validations",
            "shaft-engine/src/main/java/com/shaft/validation/internal/ValidationsBuilder.java",
            "shaft-engine/src/main/java/com/shaft/validation/internal/WebDriverElementValidationsBuilder.java",
            "shaft-engine/src/main/java/com/shaft/validation/internal/ValidationsExecutor.java",
        ),
        14,
    ),
)

FORBIDDEN_LOCATOR_METHODS = frozenset({
    "xpath",
    "id",
    "name",
    "cssSelector",
    "className",
    "tagName",
    "clickableField",
    "inputField",
})
CORE_FLUENT_VERBS = (
    "navigateToURL",
    "click",
    "type",
    "select",
    "hover",
    "getText",
    "get",
    "performRequest",
    "hasRole",
    "hasTagName",
    "hasAnyTagName",
    "hasId",
    "hasNormalizedText",
    "hasText",
    "containsText",
    "hasAttribute",
    "build",
    "tap",
    "doubleTap",
    "longTap",
    "swipeElementIntoView",
    "assertThat",
    "verifyThat",
    "element",
    "browser",
    "object",
    "perform",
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
NON_DAEMON_STATELESS_COMMANDS = frozenset({
    "call",
    "codegen",
    "completion",
    "dashboard",
    "design",
    "doctor",
    "guide",
    "project",
    "report",
    "retro",
    "setup",
    "test",
    "tools",
    "trace",
    "triage",
})
SESSION_COMMANDS = frozenset({
    "browser", "element", "mobile", "desktop", "explore", "capture", "session", "call",
})
SKILL_STOP_WORDS = frozenset({
    "a", "an", "and", "are", "as", "at", "be", "by", "do", "for", "from", "how", "if",
    "in", "into", "is", "it", "no", "not", "of", "on", "or", "shaft", "that", "the",
    "this", "to", "use", "used", "using", "when", "with", "your",
})

_SUPPORTED_TOOLS_BLOCK_RE = re.compile(r"SUPPORTED_TOOLS\s*=\s*Set\.of\((.*?)\);", re.DOTALL)
_COMMAND_ANNOTATION_RE = re.compile(r"@Command\((.*?)\)\s*(?:(public)\s+)?(?:static\s+|final\s+)*class\s+(\w+)", re.DOTALL)
_COMMAND_NAME_ATTR_RE = re.compile(r'\bname\s*=\s*"([^"]+)"')
_COMMAND_SUBS_ATTR_RE = re.compile(r"\bsubcommands\s*=\s*\{([^}]*)\}")
_ACTIONS_MAP_RE = re.compile(r"ACTIONS\s*=\s*Map\.(ofEntries|of)\((.*?)\);", re.DOTALL)
_MAP_ENTRY_RE = re.compile(r'Map\.entry\(\s*"([^"]+)"\s*,\s*"([^"]+)"\s*\)')
_QUOTED_STRING_RE = re.compile(r'"([^"]+)"')
_TOOL_INVOKER_LITERAL_RE = re.compile(r'ToolInvoker\.invoke\([^,]+,\s*"([^"]+)"')
_LOCAL_ACTION_EQ_RE = re.compile(r'"([a-z][a-z0-9_-]*)"\.equals\((?:normalized|act|action)\)')
_SWITCH_CASE_ACTION_RE = re.compile(r'case\s+"([a-z][a-z0-9_-]*)"\s*(?:->|:)')
_BLOCK_COMMENT_RE = re.compile(r"/\*.*?\*/", re.DOTALL)
_LINE_COMMENT_RE = re.compile(r"//[^\n]*")


class CacheError(RuntimeError):
    """Raised when tool-index.json or Java sources cannot be projected into caches."""


def _tool_count(index: dict[str, Any]) -> int:
    return len(index.get("tools") or [])


def _counts(index: dict[str, Any]) -> dict[str, int]:
    counts: dict[str, int] = {}
    for tool in index.get("tools") or []:
        service = str(tool.get("service") or "").strip()
        if not service:
            raise CacheError("tool-index entry is missing a service")
        counts[service] = counts.get(service, 0) + 1
    unknown = sorted(set(counts) - set(SERVICE_TOOLSETS))
    missing = sorted(set(SERVICE_TOOLSETS) - set(counts))
    if unknown or missing:
        raise CacheError(
            "service groups drifted from SHAFT_MCP_TOOLSETS "
            f"(unknown={unknown}, missing={missing})"
        )
    return counts


def render_mcp(index: dict[str, Any]) -> str:
    """Render Tier-1 mcp-cache.md markdown summary from tool-index.json."""
    counts = _counts(index)
    count = _tool_count(index)
    lines = [
        "# MCP cache",
        "",
        (
            f"Do not paste the full {count}-tool catalog into prompts. "
            "Use `SHAFT_MCP_TOOLSETS=<groups>` for a focused session."
        ),
        "",
        "| Service | Toolset | Tools |",
        "| --- | --- | --- |",
    ]
    for service in sorted(counts):
        lines.append(f"| {service} | {SERVICE_TOOLSETS[service]} | {counts[service]} |")
    lines.extend([
        "",
        (
            f"Names and summaries: {CATALOG_LINK} (default `SHAFT_MCP_TOOLSETS=gateway`). "
            "One schema: `shaft-cli tools describe <tool> [--json]`."
        ),
        "",
    ])
    return "\n".join(lines)


def render_cli(index: dict[str, Any]) -> str:
    """Render Tier-1 cli-cache.md markdown summary from tool-index.json."""
    names = {str(tool.get("name") or "") for tool in index.get("tools") or []}
    missing = [name for name in COLLISION_TOOLS if name not in names]
    if missing:
        raise CacheError(f"slash-alias collision tools missing from tool-index.json: {missing}")
    count = _tool_count(index)
    forms = "\n".join(f"- `{form}`" for form in CLI_FORMS)
    return "\n".join([
        "# CLI cache",
        "",
        (
            "Do not run `--help` for ordinary discovery. "
            f"Do not paste the {count}-tool catalog into prompts. "
            f"Names and summaries: {CATALOG_LINK}."
        ),
        "",
        "## Command forms",
        "",
        forms,
        "",
        (
            "Browser, element, capture, and driver commands need "
            "`shaft-cli session start` unless the call is a deliberately "
            "disposable one-shot. `report generate` rebuilds the Allure HTML "
            "from `--results` inside this process."
        ),
        "",
        "## Slash aliases are not these CLI commands",
        "",
        "| Alias | MCP tool | CLI |",
        "| --- | --- | --- |",
        "| `/report` | `generate_test_report` | `shaft-cli report` |",
        "| `/heal` | `healer_run_failed_test` | `shaft-cli report heal` |",
        (
            "| `/start`, `/stop`, `/status` | `capture_start`, `capture_stop`, "
            "`capture_status` | `shaft-cli session` or `shaft-cli setup` |"
        ),
        "",
    ])


def extract_stateless_tools(root: Path = REPO_ROOT) -> frozenset[str]:
    """Parse SUPPORTED_TOOLS directly from InProcessStatelessEngine.java."""
    engine_path = root / IN_PROCESS_STATELESS_ENGINE_REL
    if not engine_path.is_file():
        engine_path = REPO_ROOT / IN_PROCESS_STATELESS_ENGINE_REL
    if not engine_path.is_file():
        raise CacheError(f"missing {IN_PROCESS_STATELESS_ENGINE_REL}")
    text = engine_path.read_text(encoding="utf-8")
    match = _SUPPORTED_TOOLS_BLOCK_RE.search(text)
    if not match:
        raise CacheError(f"cannot parse SUPPORTED_TOOLS from {engine_path}")
    tools = frozenset(_QUOTED_STRING_RE.findall(match.group(1)))
    if not tools:
        raise CacheError(f"SUPPORTED_TOOLS in {engine_path} is empty")
    return tools


def _index_command_classes(
    cmd_dir: Path,
) -> tuple[dict[str, str], dict[str, str], dict[str, str], dict[str, list[str]]]:
    top_class_to_name: dict[str, str] = {}
    all_class_to_name: dict[str, str] = {}
    class_texts: dict[str, str] = {}
    class_subclasses: dict[str, list[str]] = {}
    for java_file in sorted(cmd_dir.glob("*Command.java")):
        raw = java_file.read_text(encoding="utf-8")
        file_stem = java_file.stem
        for ann_body, _pub_kw, cls_name in _COMMAND_ANNOTATION_RE.findall(raw):
            name_m = _COMMAND_NAME_ATTR_RE.search(ann_body)
            if not name_m:
                continue
            all_class_to_name[f"{file_stem}.{cls_name}"] = name_m.group(1)
            if cls_name == file_stem:
                top_class_to_name[cls_name] = name_m.group(1)
                class_texts[cls_name] = raw
                subs_m = _COMMAND_SUBS_ATTR_RE.search(ann_body)
                if subs_m:
                    sub_classes = [
                        tok.strip().removesuffix(".class").split(".")[-1]
                        for tok in subs_m.group(1).split(",")
                        if tok.strip()
                    ]
                    class_subclasses[cls_name] = [
                        f"{file_stem}.{c}" for c in sub_classes if c and c != "HelpCommand"
                    ]
    return top_class_to_name, all_class_to_name, class_texts, class_subclasses


def _extract_actions_from_command_text(
    text: str, sub_cls_names: list[str], class_to_name: dict[str, str]
) -> tuple[list[str], set[str]]:
    subs: list[str] = []
    mapped_tools: set[str] = set(_TOOL_INVOKER_LITERAL_RE.findall(text))
    actions_m = _ACTIONS_MAP_RE.search(text)
    if actions_m:
        kind, body = actions_m.group(1), actions_m.group(2)
        if kind == "ofEntries":
            for act_key, tool_name in _MAP_ENTRY_RE.findall(body):
                subs.append(act_key)
                mapped_tools.add(tool_name)
        else:
            lits = _QUOTED_STRING_RE.findall(body)
            subs.extend(lits[0::2])
            mapped_tools.update(lits[1::2])
    for c in sub_cls_names:
        bare = c.split(".", 1)[-1]
        resolved = class_to_name.get(c) or class_to_name.get(f"{bare}.{bare}")
        if resolved:
            subs.append(resolved)
    subs.extend(_LOCAL_ACTION_EQ_RE.findall(text))
    if actions_m or "switch (normalized)" in text or "switch (target)" in text:
        for case_m in re.finditer(r'case\s+((?:"[a-z][a-z0-9_-]*"(?:\s*,\s*"[a-z][a-z0-9_-]*")*))\s*(?:->|:)', text):
            subs.extend(_QUOTED_STRING_RE.findall(case_m.group(1)))
    return subs, mapped_tools


def _parse_java_cli_commands(root: Path) -> tuple[dict[str, list[str]], dict[str, set[str]], set[str]]:
    """Inspect *Command.java classes and return (subcommands_by_cmd, mapped_tools_by_cmd, local_exec_cmds)."""
    cmd_dir = root / CLI_COMMAND_DIR_REL
    if not cmd_dir.is_dir():
        cmd_dir = REPO_ROOT / CLI_COMMAND_DIR_REL
    if not cmd_dir.is_dir():
        return {}, {}, set()
    top_class_to_name, all_class_to_name, class_texts, class_subclasses = _index_command_classes(cmd_dir)
    subs_by_cmd: dict[str, list[str]] = {}
    tools_by_cmd: dict[str, set[str]] = {}
    local_cmds: set[str] = set()
    for cls_name, cmd_name in top_class_to_name.items():
        text = class_texts[cls_name]
        subs, mapped_tools = _extract_actions_from_command_text(
            text, class_subclasses.get(cls_name, []), all_class_to_name
        )
        if "McpConnector" not in text or "RetroStore.open" in text or "ToolCatalog.readCached" in text:
            local_cmds.add(cmd_name)
        subs_by_cmd[cmd_name] = list(dict.fromkeys(s for s in subs if s and s != cmd_name))
        tools_by_cmd[cmd_name] = mapped_tools
    return subs_by_cmd, tools_by_cmd, local_cmds


def extract_stateless_cli_commands(
    root: Path = REPO_ROOT,
    stateless_tools: frozenset[str] | None = None,
) -> frozenset[str]:
    """Derive CLI commands supporting stateless execution from InProcessStatelessEngine + Command sources."""
    tools = stateless_tools if stateless_tools is not None else extract_stateless_tools(root)
    _, tools_by_cmd, local_cmds = _parse_java_cli_commands(root)
    derived = set(NON_DAEMON_STATELESS_COMMANDS) | local_cmds
    for cmd_name, mapped_tools in tools_by_cmd.items():
        if mapped_tools & tools:
            derived.add(cmd_name)
    return frozenset(derived)


def _sha256_bytes(payload: bytes) -> str:
    return hashlib.sha256(payload).hexdigest()


def _canonical_json(value: Any) -> str:
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False) + "\n"


def _load_json(path: Path) -> dict[str, Any]:
    return json.loads(path.read_text(encoding="utf-8"))


def _format_tool_sig(params: list[dict[str, Any]]) -> str:
    reqs = [f"{p['name']}*" for p in params if p.get("name") and p.get("required")]
    opts = [f"{p['name']}?" for p in params if p.get("name") and not p.get("required")]
    if len(opts) > 2:
        opts = opts[:1] + [f"+{len(opts) - 1}?"]
    return "(" + ",".join(reqs + opts) + ")"


def _render_mcp_json(payload: dict[str, Any]) -> str:
    for candidate in (
        _canonical_json(payload),
        json.dumps(payload, indent=1, sort_keys=True, ensure_ascii=False) + chr(10),
        json.dumps(payload, separators=(chr(44), chr(58)), sort_keys=True, ensure_ascii=False) + chr(10),
    ):
        if len(candidate.encode("utf-8")) <= 14336:
            return candidate
    raise CacheError("mcp-tool-schemas.digest.json exceeded 14 KB ceiling")


def build_mcp_digest(
    tool_index: dict[str, Any],
    schema_bytes: bytes | None = None,
    stateless_tools: frozenset[str] | None = None,
) -> dict[str, Any]:
    """Build compact <= 14 KB content-addressed Tier-2 MCP schema signature digest."""
    resolved_stateless = stateless_tools if stateless_tools is not None else extract_stateless_tools(REPO_ROOT)
    tools = sorted(tool_index.get("tools") or [], key=lambda item: str(item.get("name") or ""))
    schema_hash = _sha256_bytes(
        schema_bytes if schema_bytes is not None else _canonical_json(tool_index).encode("utf-8")
    )
    by_service: dict[str, str] = {}
    signature_map: dict[str, str] = {}
    stateless_list: list[str] = []
    for entry in tools:
        name = str(entry.get("name") or "")
        service = str(entry.get("service") or "")
        by_service.setdefault(service, SERVICE_TOOLSETS.get(service, service.lower()))
        signature_map[name] = _format_tool_sig(entry.get("params") or [])
        if name in resolved_stateless:
            stateless_list.append(name)

    payload: dict[str, Any] = {
        "schemaVersion": "3.0",
        "sourceSchemaSha256": schema_hash,
        "toolCount": len(signature_map),
        "serviceCount": len(by_service),
        "presets": {key: list(value) for key, value in sorted(TOOLSET_PRESETS.items())},
        "services": {service: by_service[service] for service in sorted(by_service)},
        "statelessCount": len(stateless_list),
        "tools": signature_map,
        "tier3DeltaProtocol": {
            "elementRefPrefix": "@e",
            "etagHeader": "x-shaft-snapshot-etag",
            "unchangedField": "unchanged",
        },
    }
    compact_text = json.dumps(payload, separators=(",", ":"), sort_keys=True, ensure_ascii=False)
    payload["digestSha256"] = _sha256_bytes(compact_text.encode("utf-8"))
    _render_mcp_json(payload)
    return payload


def _fallback_desc_subcommands(desc: str) -> list[str]:
    candidate = ""
    if ":" in desc:
        candidate = desc.split(":", 1)[1].split(".", 1)[0]
    else:
        paren_m = re.search(r"\(([^()]*\|[^()]*)\)", desc)
        if paren_m:
            candidate = paren_m.group(1)
    if not candidate:
        return []
    sep = "|" if "|" in candidate else ("," if "," in candidate else "")
    if not sep:
        return []
    tokens = [tok.strip().rstrip(".") for tok in candidate.split(sep)]
    return [tok for tok in tokens if re.fullmatch(r"[a-z][a-z0-9_-]*", tok)]


def build_cli_digest(
    command_index: dict[str, Any],
    tool_index: dict[str, Any],
    root: Path = REPO_ROOT,
) -> dict[str, Any]:
    """Build deterministic content-addressed Tier-2 CLI command digest from Java Command classes."""
    resolved_stateless = extract_stateless_tools(root)
    stateless_commands = extract_stateless_cli_commands(root, resolved_stateless)
    java_subs, _, _ = _parse_java_cli_commands(root)
    commands = sorted(command_index.get("commands") or [], key=lambda item: str(item.get("name") or ""))
    compact_commands: list[dict[str, Any]] = []
    for cmd in commands:
        name = str(cmd.get("name") or "")
        desc = str(cmd.get("description") or "")
        subs = java_subs.get(name) or _fallback_desc_subcommands(desc)
        cmd_entry: dict[str, Any] = {
            "description": desc,
            "name": name,
            "supportsSession": name in SESSION_COMMANDS,
            "supportsStateless": name in stateless_commands,
        }
        if subs:
            cmd_entry["subcommands"] = subs
        compact_commands.append(cmd_entry)

    stateless_tools = sorted(
        str(entry.get("name") or "")
        for entry in (tool_index.get("tools") or [])
        if str(entry.get("name") or "") in resolved_stateless
    )
    payload: dict[str, Any] = {
        "schemaVersion": "3.0",
        "sourceCommandIndexSha256": _sha256_bytes(_canonical_json(command_index).encode("utf-8")),
        "commandCount": len(compact_commands),
        "commands": compact_commands,
        "inProcessStatelessTools": stateless_tools,
        "displayModes": ["headless", "headed"],
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    return payload


def _split_top_level_commas(params: str) -> list[str]:
    parts: list[str] = []
    current: list[str] = []
    angle_depth = 0
    paren_depth = 0
    for ch in params:
        if ch == "<":
            angle_depth += 1
        elif ch == ">" and angle_depth > 0:
            angle_depth -= 1
        elif ch == "(":
            paren_depth += 1
        elif ch == ")" and paren_depth > 0:
            paren_depth -= 1
        elif ch == "," and angle_depth == 0 and paren_depth == 0:
            part = "".join(current).strip()
            if part:
                parts.append(part)
            current = []
            continue
        current.append(ch)
    tail = "".join(current).strip()
    if tail:
        parts.append(tail)
    return parts


def _strip_balanced_angles(text: str) -> str:
    out: list[str] = []
    depth = 0
    for ch in text:
        if ch == "<":
            depth += 1
        elif ch == ">" and depth > 0:
            depth -= 1
        elif depth == 0:
            out.append(ch)
    return "".join(out)


def _extract_class_block(source_text: str, marker: str) -> str:
    idx = source_text.find(marker)
    if idx < 0:
        return ""
    brace_start = source_text.find("{", idx)
    if brace_start < 0:
        return source_text[idx:]
    depth = 0
    for pos in range(brace_start, len(source_text)):
        ch = source_text[pos]
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
            if depth == 0:
                return source_text[brace_start : pos + 1]
    return source_text[brace_start:]


def _parse_param_type(part: str, annotation_re: re.Pattern[str]) -> str | None:
    part_no_ann = annotation_re.sub("", part).strip()
    part_no_gen = _strip_balanced_angles(part_no_ann)
    part_no_gen = re.sub(r"\bfinal\s+", "", part_no_gen)
    part_no_gen = re.sub(r"\s*\[\s*\]", "[]", part_no_gen).strip()
    tokens = part_no_gen.split()
    return tokens[-2].split(".")[-1] if len(tokens) >= 2 else None


def _extract_public_methods(
    source_text: str,
    *,
    forbidden_names: frozenset[str] = frozenset(),
    limit: int | None = None,
) -> list[str]:
    cleaned_src = _LINE_COMMENT_RE.sub("", _BLOCK_COMMENT_RE.sub("", source_text))
    decl_re = re.compile(
        r"(?:^|[;{}])\s*public\s+(?:static\s+|final\s+|default\s+)*"
        r"(?:<[^;{}()]*>\s*)?"
        r"(?:@[A-Za-z_][\w.]*(?:\([^)]*\))?\s*)*"
        r"([\w.$<>?\[\], ]+?)\s+([a-z][A-Za-z0-9_]*)\s*\(([^;{}]*)\)\s*(?:throws\s+[\w.,\s]+)?\{",
        re.MULTILINE,
    )
    annotation_re = re.compile(r"@[A-Za-z_][\w.]*(?:\([^)]*\))?\s*")
    seen: list[str] = []
    seen_set: set[str] = set()
    for match in decl_re.finditer(cleaned_src):
        ret_raw, name, params_raw = match.group(1), match.group(2), match.group(3)
        if name in forbidden_names or any(kw in ret_raw.split() for kw in ("class", "interface", "enum", "record")):
            continue
        params = re.sub(r"\s+", " ", params_raw.strip())
        param_types = [
            ptype
            for part in (_split_top_level_commas(params) if params else [])
            if (ptype := _parse_param_type(part, annotation_re)) is not None
        ]
        sig = f"{name}({', '.join(param_types)})"
        if sig not in seen_set:
            seen_set.add(sig)
            seen.append(sig)
            if limit is not None and len(seen) >= limit:
                break
    return seen


def _prioritize_signatures(signatures: list[str], cap: int) -> list[str]:
    preferred = [s for s in signatures if s.split("(", 1)[0] in CORE_FLUENT_VERBS]
    rest = [s for s in signatures if s.split("(", 1)[0] not in CORE_FLUENT_VERBS]
    return (preferred + rest)[:cap]


def _read_spec_methods(root: Path, spec: str, forbidden: frozenset[str]) -> list[str]:
    rel_path, _, block_name = spec.partition("#")
    file_path = root / rel_path
    text = file_path.read_text(encoding="utf-8", errors="replace") if file_path.is_file() else ""
    if block_name and text:
        text = _extract_class_block(text, f"class {block_name}")
    return _extract_public_methods(text, forbidden_names=forbidden, limit=None) if text else []


def build_fluent_api_digest(root: Path = REPO_ROOT) -> dict[str, Any]:
    """Build <= 14 KB content-addressed fluent SHAFT Java API signature digest."""
    hasher = hashlib.sha256()
    surfaces: dict[str, list[str]] = {}
    for label, specs, cap in FLUENT_API_SURFACE_SOURCES:
        combined_sigs: list[str] = []
        forbidden = FORBIDDEN_LOCATOR_METHODS if label == "SHAFT.GUI.Locator" else frozenset()
        for spec in specs:
            sigs = _read_spec_methods(root, spec, forbidden)
            joined_sigs = "\n".join(sigs)
            hasher.update(f"{label}\0{spec}\0{joined_sigs}\n".encode("utf-8"))
            combined_sigs.extend(sigs)
        deduped = list(dict.fromkeys(combined_sigs))
        surfaces[label] = _prioritize_signatures(deduped, cap)

    payload: dict[str, Any] = {
        "schemaVersion": "2.0",
        "sourceSha256": hasher.hexdigest(),
        "surfaces": surfaces,
    }
    payload["digestSha256"] = _sha256_bytes(_canonical_json(payload).encode("utf-8"))
    if len(_canonical_json(payload).encode("utf-8")) > 14336:
        raise CacheError("fluent-api.digest.json exceeded 14 KB ceiling")
    return payload


def build_properties_digest(root: Path = REPO_ROOT) -> dict[str, Any]:
    """Build <= 18 KB content-addressed digest of all ~470 property-catalog.json keys with defaults."""
    cat_path = root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
    raw = cat_path.read_bytes() if cat_path.is_file() else b"{}"
    catalog = json.loads(raw.decode("utf-8"))
    entries = catalog.get("properties") or []
    by_category: dict[str, list[str]] = {}
    for entry in entries:
        cat = str(entry.get("category") or entry.get("ownerInterface") or "general")
        key = str(entry.get("key") or "").strip()
        if not key:
            continue
        is_secret = bool(entry.get("secret"))
        raw_default = "" if is_secret or entry.get("defaultValue") is None else str(entry.get("defaultValue"))
        by_category.setdefault(cat, []).append(f"{key}={raw_default}")
    categories_out = {
        k: sorted(dict.fromkeys(by_category[k]), key=str.casefold)
        for k in sorted(by_category, key=str.casefold)
    }
    payload: dict[str, Any] = {
        "schemaVersion": "2.0",
        "sourceCatalogSha256": _sha256_bytes(raw),
        "propertyCount": len(entries),
        "categories": categories_out,
    }
    compact_text = json.dumps(payload, separators=(",", ":"), sort_keys=True, ensure_ascii=False)
    payload["digestSha256"] = _sha256_bytes(compact_text.encode("utf-8"))
    _render_properties_json(payload)
    return payload


def _render_properties_json(payload: dict[str, Any]) -> str:
    for candidate in (
        _canonical_json(payload),
        json.dumps(payload, indent=1, sort_keys=True, ensure_ascii=False) + "\n",
        json.dumps(payload, separators=(",", ":"), sort_keys=True, ensure_ascii=False) + "\n",
    ):
        if len(candidate.encode("utf-8")) <= 18432:
            return candidate
    raise CacheError("properties.digest.json exceeded 18 KB ceiling")


def _extract_markdown_keywords(md_path: Path, text: str) -> list[str]:
    tokens: list[str] = []
    tokens.extend(re.findall(r"[a-z0-9]{2,}", md_path.stem.lower()))
    if text.startswith("---\n"):
        end_idx = text.find("\n---\n", 4)
        if end_idx > 4:
            tokens.extend(re.findall(r"[a-z0-9]{3,}", text[4:end_idx].lower()))
    for heading in re.findall(r"(?m)^##\s+(.+)$", text):
        tokens.extend(re.findall(r"[a-z0-9]{3,}", heading.lower()))
    filtered = [tok for tok in dict.fromkeys(tokens) if tok not in SKILL_STOP_WORDS and not tok.isdigit()]
    return filtered[:7]


def _collect_digest_skill_entries(
    cache_root: Path, override_map: dict[Path, bytes]
) -> list[dict[str, Any]]:
    digest_paths: set[Path] = set(cache_root.glob("*.digest.json")) if cache_root.is_dir() else set()
    resolved_cache = cache_root.resolve()
    for ov_path in override_map:
        if ov_path.parent == resolved_cache and ov_path.name.endswith(".digest.json"):
            digest_paths.add(ov_path)
    out: list[dict[str, Any]] = []
    for digest_path in sorted(digest_paths, key=lambda p: p.name):
        raw = override_map.get(digest_path.resolve(), digest_path.read_bytes() if digest_path.is_file() else b"")
        if not raw:
            continue
        stem = digest_path.name.removesuffix(".digest.json").lower()
        stem_words = [w for w in re.findall(r"[a-z0-9]{2,}", stem) if w not in SKILL_STOP_WORDS]
        out.append(
            {
                "bytes": len(raw),
                "hopDistance": 1,
                "keywords": (stem_words + ["cache", "digest"])[:7],
                "path": f"cache/{digest_path.name}",
                "sha256": _sha256_bytes(raw),
                "tier": "L2",
            }
        )
    return out


def build_skill_index(
    root: Path = REPO_ROOT, overrides: dict[Path, bytes] | None = None
) -> dict[str, Any]:
    """Build casefold-sorted L1/L2 shaft-skills/skill-index.json with frontmatter/heading keywords and cache digests."""
    skills_root = root / "shaft-skills"
    dev_root = skills_root / "shaft-developer"
    entries: list[dict[str, Any]] = []
    override_map = {p.resolve(): b for p, b in (overrides or {}).items()}
    if dev_root.is_dir():
        for md_path in sorted(dev_root.rglob("*.md")):
            rel_dev = md_path.relative_to(dev_root).as_posix()
            rel = md_path.relative_to(skills_root).as_posix()
            raw = override_map.get(md_path.resolve(), md_path.read_bytes())
            tier = "L1" if rel_dev == "SKILL.md" else "L2"
            hop = 0 if rel_dev == "SKILL.md" else (1 if rel_dev.count("/") <= 1 else 2)
            keywords = _extract_markdown_keywords(md_path, raw.decode("utf-8", errors="replace"))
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
    entries.extend(_collect_digest_skill_entries(root / "shaft-skills/cache", override_map))
    entries.sort(key=lambda item: item["path"].casefold())
    return {
        "schemaVersion": "2.0",
        "entryCount": len(entries),
        "entries": entries,
    }


def expected_outputs(root: Path = REPO_ROOT) -> dict[Path, str]:
    """Compute exact expected contents for Tier-1, Tier-2 caches, and skill-index.json."""
    tool_index = _load_json(root / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json")
    command_index = _load_json(root / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json")
    schema_contract = root / "shaft-mcp/src/test/resources/contracts/mcp-tool-schemas.json"
    schema_bytes = schema_contract.read_bytes() if schema_contract.is_file() else None
    stateless_tools = extract_stateless_tools(root)

    mcp_md = render_mcp(tool_index)
    cli_md = render_cli(tool_index)
    mcp_digest = _render_mcp_json(build_mcp_digest(tool_index, schema_bytes, stateless_tools=stateless_tools))
    cli_digest = _canonical_json(build_cli_digest(command_index, tool_index, root=root))

    outputs: dict[Path, str] = {
        root / MCP_CACHE_REL: mcp_md,
        root / CLI_CACHE_REL: cli_md,
        root / "shaft-skills/cache/mcp-tool-schemas.digest.json": mcp_digest,
        root / "shaft-skills/cache/cli-commands.digest.json": cli_digest,
    }
    if (root / "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java").is_file():
        outputs[root / "shaft-skills/cache/fluent-api.digest.json"] = _canonical_json(build_fluent_api_digest(root))
    if (root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json").is_file():
        outputs[root / "shaft-skills/cache/properties.digest.json"] = _render_properties_json(
            build_properties_digest(root)
        )
    if (root / "shaft-skills/shaft-developer/SKILL.md").is_file():
        cache_overrides = {path: text.encode("utf-8") for path, text in outputs.items()}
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


def main_tier1(argv: list[str] | None = None) -> int:
    """CLI entrypoint preserving Tier-1-only mcp/cli markdown cache generation."""
    parser = argparse.ArgumentParser(description="Write or check Tier-1 MCP and CLI markdown caches.")
    parser.add_argument("--check", "--verify", dest="check", action="store_true")
    parser.add_argument("--write", action="store_true")
    parser.add_argument("--tool-index", type=Path, default=None)
    parser.add_argument("--root", type=Path, default=REPO_ROOT)
    args = parser.parse_args(argv)
    root = args.root.resolve()
    tool_index_path = args.tool_index if args.tool_index is not None else (
        root / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json"
    )
    try:
        index = _load_json(tool_index_path)
        expected = {root / MCP_CACHE_REL: render_mcp(index), root / CLI_CACHE_REL: render_cli(index)}
    except (OSError, json.JSONDecodeError, CacheError) as exc:
        print(f"shaft skill tool cache: {exc}", file=sys.stderr)
        return 1
    if args.check and not args.write:
        stale = [
            path.relative_to(root).as_posix()
            for path, content in expected.items()
            if not path.is_file() or path.read_text(encoding="utf-8") != content
        ]
        if stale:
            print("stale shaft skill tool cache: " + ", ".join(stale), file=sys.stderr)
            return 1
        print("shaft skill tool caches are up to date.")
        return 0
    for path, content in expected.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8", newline="\n")
        print(path.relative_to(root).as_posix())
    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--verify", "--check", dest="verify", action="store_true", help="verify zero cache drift without writing")
    parser.add_argument("--write", action="store_true", help="write all Tier-1 and Tier-2 cache artifacts")
    parser.add_argument("--tier1-only", action="store_true", help="only write/verify Tier-1 mcp-cache.md and cli-cache.md")
    parser.add_argument("--tool-index", type=Path, default=None, help="tool-index.json path (used with --tier1-only)")
    parser.add_argument("--root", type=Path, default=REPO_ROOT, help="Repository root")
    args, remaining = parser.parse_known_args(argv)
    if args.tier1_only:
        tier1_argv: list[str] = ["--root", str(args.root)]
        if args.verify and not args.write:
            tier1_argv.append("--check")
        if args.tool_index is not None:
            tier1_argv.extend(["--tool-index", str(args.tool_index)])
        tier1_argv.extend(remaining)
        return main_tier1(tier1_argv)
    if remaining:
        parser.parse_args(argv)
    root = args.root.resolve()
    try:
        if args.verify and not args.write:
            stale = verify_caches(root)
            if stale:
                print("stale shaft 3-tier caches: " + ", ".join(stale), file=sys.stderr)
                return 1
            print("SHAFT 3-tier skill, MCP schema, and CLI command caches are up to date.")
            return 0
        for rel in write_caches(root):
            print(rel)
        return 0
    except (OSError, json.JSONDecodeError, CacheError) as exc:
        print(f"generate_shaft_skill_tool_caches: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
