#!/usr/bin/env python3
"""Extract SHAFT @Key property definitions from com.shaft.properties.internal.* into property-catalog.json."""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[2]
PROPERTIES_DIR = REPO_ROOT / "shaft-engine/src/main/java/com/shaft/properties/internal"
CATALOG_PATH = REPO_ROOT / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"

ENTRY_RE = re.compile(
    r"(?:/\*\*(?P<javadoc>(?:(?!\*/)[\s\S])*?)\*/\s*)?"
    r"(?:@\w+(?:\([^)]*\))?\s*)*"
    r"@Key\(\"(?P<key>[^\"]+)\"\)\s*"
    r"(?:@DefaultValue\(\"(?P<default>(?:[^\"\\]|\\.)*)\"\)\s*)?"
    r"(?:@\w+(?:\([^)]*\))?\s*)*"
    r"(?P<type>[\w.<>\[\]]+)\s+(?P<method>\w+)\(\)"
)
POSSIBLE_VALUES_RE = re.compile(r"Possible values:\s*([^\n.<]+)", re.IGNORECASE)
SECRET_KEY_RE = re.compile(
    r"(?i).*(password|passwd|secret|token|access[._-]?key|api[._-]?key|private[._-]?key).*"
)


def _clean_javadoc(raw: str) -> str:
    if not raw:
        return ""
    lines = [line.strip().lstrip("*").strip() for line in raw.splitlines()]
    kept: list[str] = []
    for line in lines:
        if line.startswith("@"):
            break
        kept.append(line)
    text = " ".join(kept)
    text = re.sub(r"\{@\w+\s+([^}]*)}", r"\1", text)
    text = re.sub(r"<[^>]+>", " ", text)
    return re.sub(r"\s+", " ", text).strip()


def _parse_enum_values(summary: str, value_type: str) -> list[str]:
    if value_type.lower() == "boolean":
        return ["true", "false"]
    match = POSSIBLE_VALUES_RE.search(summary)
    if not match:
        return []
    raw_items = re.split(r"[,/|]|\bor\b", match.group(1))
    values: list[str] = []
    for item in raw_items:
        cleaned = item.strip().strip("`'\".").strip()
        if cleaned and " " not in cleaned and cleaned not in values:
            values.append(cleaned)
    return values


def _unescape_java_string(value: str) -> str:
    return value.replace('\\"', '"').replace("\\\\", "\\")


def collect_catalog(properties_dir: Path = PROPERTIES_DIR) -> dict[str, Any]:
    """Scan property interfaces and return deterministic sorted property catalog JSON."""
    entries: dict[str, dict[str, Any]] = {}
    for java_file in sorted(properties_dir.glob("*.java")):
        text = java_file.read_text(encoding="utf-8")
        owner = java_file.stem
        for match in ENTRY_RE.finditer(text):
            key = match.group("key").strip()
            if key in entries:
                continue
            value_type = match.group("type").strip()
            default_raw = match.group("default") or ""
            default_value = _unescape_java_string(default_raw)
            summary = _clean_javadoc(match.group("javadoc") or "")
            entries[key] = {
                "key": key,
                "ownerInterface": owner,
                "category": owner.lower(),
                "type": value_type,
                "defaultValue": default_value,
                "enumValues": _parse_enum_values(summary, value_type),
                "secret": bool(SECRET_KEY_RE.match(key)),
                "description": summary,
            }
    sorted_entries = [entries[key] for key in sorted(entries, key=str.casefold)]
    return {
        "schemaVersion": "1.0",
        "propertyCount": len(sorted_entries),
        "properties": sorted_entries,
    }


def _canonical(payload: dict[str, Any]) -> str:
    return json.dumps(payload, indent=2, sort_keys=True, ensure_ascii=False) + "\n"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Generate or verify SHAFT property-catalog.json.")
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--write", action="store_true", help="Write catalog JSON (default when omitted).")
    group.add_argument("--verify", "--check", dest="verify", action="store_true", help="Fail if on-disk JSON drifts.")
    args = parser.parse_args(argv)

    catalog = collect_catalog()
    rendered = _canonical(catalog)
    if args.verify:
        if not CATALOG_PATH.is_file() or CATALOG_PATH.read_text(encoding="utf-8") != rendered:
            print("property-catalog.json is stale; run: python3 scripts/ci/generate_property_catalog.py --write", file=sys.stderr)
            return 1
        print(f"property-catalog.json verified ({catalog['propertyCount']} properties).")
        return 0

    CATALOG_PATH.parent.mkdir(parents=True, exist_ok=True)
    CATALOG_PATH.write_text(rendered, encoding="utf-8")
    print(f"Wrote {CATALOG_PATH.relative_to(REPO_ROOT)} ({catalog['propertyCount']} properties).")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
