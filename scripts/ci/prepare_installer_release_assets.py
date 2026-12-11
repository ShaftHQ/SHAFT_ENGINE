#!/usr/bin/env python3
"""Stage SHAFT Agentic Tools installer assets and SHA256SUMS for a GitHub Release."""

from __future__ import annotations

import argparse
import hashlib
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
INSTALLER_FILES = (
    "install.sh",
    "install.ps1",
    "install-shaft-agentic-tools.sh",
    "install-shaft-agentic-tools.ps1",
    "install_shaft_agentic_tools.py",
)

STAMP_PATTERNS: tuple[tuple[str, re.Pattern[str], str], ...] = (
    (
        "install.sh",
        re.compile(r'^DEFAULT_RELEASE_TAG=""$', re.MULTILINE),
        'DEFAULT_RELEASE_TAG="{version}"',
    ),
    (
        "install.ps1",
        re.compile(r'^\$defaultReleaseTag = ""$', re.MULTILINE),
        '$defaultReleaseTag = "{version}"',
    ),
    (
        "install-shaft-agentic-tools.sh",
        re.compile(r'^DEFAULT_RELEASE_TAG=""$', re.MULTILINE),
        'DEFAULT_RELEASE_TAG="{version}"',
    ),
    (
        "install-shaft-agentic-tools.ps1",
        re.compile(r'^([ \t]*)\$defaultReleaseTag = ""$', re.MULTILINE),
        r'\g<1>$defaultReleaseTag = "{version}"',
    ),
    (
        "install_shaft_agentic_tools.py",
        re.compile(r'^DEFAULT_INSTALLER_REF = ""$', re.MULTILINE),
        'DEFAULT_INSTALLER_REF = "{version}"',
    ),
)


def _stamp_content(name: str, text: str, version: str) -> str:
    for target_name, pattern, template in STAMP_PATTERNS:
        if target_name != name:
            continue
        if not pattern.search(text):
            raise ValueError(f"Expected stamp placeholder missing in {name}")
        return pattern.sub(lambda match: match.expand(template.format(version=version)), text, count=1)
    return text


def stage_installer_assets(version: str, output_dir: Path, source_dir: Path | None = None) -> Path:
    """Write version-pinned installer files and SHA256SUMS into ``output_dir``."""
    clean_version = version.strip()
    if not clean_version or any(ch.isspace() for ch in clean_version):
        raise ValueError(f"Invalid release version: {version!r}")
    src = source_dir or (ROOT / "scripts" / "mcp")
    output_dir.mkdir(parents=True, exist_ok=True)
    checksum_lines: list[str] = []
    for name in INSTALLER_FILES:
        source_file = src / name
        raw = source_file.read_text(encoding="utf-8")
        stamped = _stamp_content(name, raw, clean_version)
        payload = stamped.encode("utf-8")
        destination = output_dir / name
        destination.write_bytes(payload)
        digest = hashlib.sha256(payload).hexdigest()
        checksum_lines.append(f"{digest}  {name}")
    sums_path = output_dir / "SHA256SUMS"
    sums_path.write_text("\n".join(checksum_lines) + "\n", encoding="utf-8")
    return sums_path


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Prepare SHAFT installer release assets and SHA256SUMS.")
    parser.add_argument("--version", required=True, help="Release tag version (e.g. 10.4.20261211).")
    parser.add_argument("--output", required=True, type=Path, help="Output directory for staged release assets.")
    args = parser.parse_args(argv)
    stage_installer_assets(args.version, args.output)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
