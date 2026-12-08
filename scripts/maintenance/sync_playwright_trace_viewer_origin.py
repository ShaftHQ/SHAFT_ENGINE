#!/usr/bin/env python3
"""Synchronize Playwright trace-viewer provenance manifest and licenses with pom.xml."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess  # nosec B404 - fixed argv calls for git/mvn, no shell.
import sys
import urllib.request
import xml.etree.ElementTree as ET
import zipfile

ROOT = Path(__file__).resolve().parents[2]
POM_PATH = ROOT / "pom.xml"
ORIGIN_PATH = ROOT / "shaft-engine/src/main/resources/META-INF/shaft/playwright-trace-viewer-origin.json"
LICENSES_DIR = ROOT / "shaft-engine/src/main/resources/META-INF/shaft/licenses"
REPO_URL = "https://github.com/microsoft/playwright"
REQUIRED_ASSET_PATHS = (
    "driver/package/lib/vite/traceViewer/index.html",
    "driver/package/lib/vite/traceViewer/snapshot.html",
    "driver/package/lib/vite/traceViewer/sw.bundle.js",
)


def read_playwright_version(pom_path: Path = POM_PATH) -> str:
    """Read <playwright.version> from root pom.xml."""
    root = ET.fromstring(pom_path.read_text(encoding="utf-8"))  # nosec B314 - local repo pom.xml
    for elem in root.iter():
        if elem.tag.endswith("playwright.version") and elem.text and elem.text.strip():
            return elem.text.strip()
    raise RuntimeError(f"<playwright.version> not found in {pom_path}")


def resolve_driver_jar(version: str, m2_repo: Path | None = None, *, allow_download: bool = True) -> Path:
    """Locate com.microsoft.playwright:driver:<version> in local .m2, downloading if requested."""
    repo = m2_repo or Path(os.environ.get("MAVEN_LOCAL_REPO") or Path.home() / ".m2" / "repository")
    jar = repo / "com" / "microsoft" / "playwright" / "driver" / version / f"driver-{version}.jar"
    if jar.is_file():
        return jar
    if not allow_download:
        raise FileNotFoundError(f"Playwright driver JAR not found at {jar}")
    mvn = shutil.which("mvn")
    if not mvn:
        raise RuntimeError("mvn executable not found to resolve com.microsoft.playwright:driver")
    subprocess.run(  # nosec B603 - fixed Maven dependency:get coordinates.
        [
            mvn,
            "-B",
            "-q",
            "org.apache.maven.plugins:maven-dependency-plugin:3.8.1:get",
            f"-Dartifact=com.microsoft.playwright:driver:{version}:jar",
            "-Dtransitive=false",
        ],
        cwd=ROOT,
        check=True,
    )
    if not jar.is_file():
        raise FileNotFoundError(f"Playwright driver JAR still missing after mvn resolve: {jar}")
    return jar


def read_driver_assets(jar_path: Path) -> tuple[str | None, list[dict[str, object]]]:
    """Extract driver version metadata and compute size + sha256 for required assets."""
    driver_ver: str | None = None
    assets: list[dict[str, object]] = []
    with zipfile.ZipFile(jar_path, "r") as zf:
        pom_props = "META-INF/maven/com.microsoft.playwright/driver/pom.properties"
        if pom_props in zf.namelist():
            for line in zf.read(pom_props).decode("utf-8", errors="replace").splitlines():
                if line.startswith("version="):
                    driver_ver = line.split("=", 1)[1].strip()
                    break
        for rel in REQUIRED_ASSET_PATHS:
            if rel not in zf.namelist():
                raise KeyError(f"Missing required trace-viewer asset inside driver JAR: {rel}")
            data = zf.read(rel)
            assets.append(
                {
                    "path": rel,
                    "size": len(data),
                    "sha256": hashlib.sha256(data).hexdigest(),
                }
            )
    return driver_ver, assets


def resolve_tag_commit(version: str) -> str:
    """Resolve the upstream 40-hex commit SHA for refs/tags/v<version>."""
    git = shutil.which("git")
    if not git:
        raise RuntimeError("git executable not found")
    tag = f"v{version}"
    completed = subprocess.run(  # nosec B603 - fixed git ls-remote ref lookup.
        [git, "ls-remote", "--tags", f"{REPO_URL}.git", f"refs/tags/{tag}^{{}}", f"refs/tags/{tag}"],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=True,
    )
    candidates: dict[str, str] = {}
    for line in completed.stdout.splitlines():
        parts = line.strip().split()
        if len(parts) == 2 and re.fullmatch(r"[0-9a-fA-F]{40}", parts[0]):
            candidates[parts[1]] = parts[0].lower()
    peeled = candidates.get(f"refs/tags/{tag}^{{}}")
    direct = candidates.get(f"refs/tags/{tag}")
    sha = peeled or direct
    if not sha:
        raise RuntimeError(f"Could not resolve upstream Playwright tag commit for {tag}")
    return sha


def _fetch_raw_text(commit: str, name: str) -> str:
    url = f"https://raw.githubusercontent.com/microsoft/playwright/{commit}/{name}"
    with urllib.request.urlopen(url, timeout=30) as resp:  # nosec B310 - fixed HTTPS raw.githubusercontent URL
        return resp.read().decode("utf-8")


def build_origin_manifest(version: str, commit: str, assets: list[dict[str, object]]) -> dict[str, object]:
    """Construct the canonical playwright-trace-viewer-origin.json dictionary."""
    tag = f"v{version}"
    return {
        "schemaVersion": "1.0",
        "name": "Microsoft Playwright Trace Viewer",
        "version": version,
        "tag": tag,
        "commit": commit.lower(),
        "repository": REPO_URL,
        "sourcePath": "packages/trace-viewer",
        "license": "Apache-2.0",
        "licenseUrl": f"{REPO_URL}/blob/{tag}/LICENSE",
        "licenseResource": f"META-INF/shaft/licenses/playwright-{version}-LICENSE.txt",
        "noticeResource": f"META-INF/shaft/licenses/playwright-{version}-NOTICE.txt",
        "intendedIntegrationBoundary": [
            "packages/trace-viewer",
            "packages/isomorphic/trace",
        ],
        "bundledUpstreamMaterial": [],
        "requiredDriverAssets": assets,
    }


def sync_origin(
    *,
    version: str | None = None,
    pom_path: Path = POM_PATH,
    origin_path: Path = ORIGIN_PATH,
    licenses_dir: Path = LICENSES_DIR,
    driver_jar: Path | None = None,
    commit: str | None = None,
    license_text: str | None = None,
    notice_text: str | None = None,
    check_only: bool = False,
) -> bool:
    """Sync or verify playwright-trace-viewer-origin.json and Playwright licenses.

    Returns True when on-disk files already match the computed provenance in check mode,
    or after writing updated files cleanly.
    """
    target_version = version or read_playwright_version(pom_path)
    jar_path = driver_jar or resolve_driver_jar(target_version)
    driver_ver, assets = read_driver_assets(jar_path)
    if driver_ver and driver_ver != target_version:
        raise ValueError(f"Driver JAR version {driver_ver} does not match expected {target_version}")
    resolved_commit = commit or resolve_tag_commit(target_version)
    if not re.fullmatch(r"[0-9a-fA-F]{40}", resolved_commit):
        raise ValueError(f"Commit must be 40 hex characters: {resolved_commit}")
    manifest = build_origin_manifest(target_version, resolved_commit, assets)
    rendered_manifest = json.dumps(manifest, indent=2) + "\n"

    lic_name = f"playwright-{target_version}-LICENSE.txt"
    not_name = f"playwright-{target_version}-NOTICE.txt"
    if check_only:
        if not origin_path.is_file():
            return False
        if origin_path.read_text(encoding="utf-8") != rendered_manifest:
            return False
        if not (licenses_dir / lic_name).is_file() or not (licenses_dir / not_name).is_file():
            return False
        return True

    lic_body = license_text if license_text is not None else _fetch_raw_text(resolved_commit, "LICENSE")
    not_body = notice_text if notice_text is not None else _fetch_raw_text(resolved_commit, "NOTICE")

    licenses_dir.mkdir(parents=True, exist_ok=True)
    for existing in list(licenses_dir.glob("playwright-*-LICENSE.txt")) + list(licenses_dir.glob("playwright-*-NOTICE.txt")):
        if existing.name not in {lic_name, not_name}:
            existing.unlink()
    (licenses_dir / lic_name).write_text(lic_body, encoding="utf-8", newline="\n")
    (licenses_dir / not_name).write_text(not_body, encoding="utf-8", newline="\n")
    origin_path.parent.mkdir(parents=True, exist_ok=True)
    origin_path.write_text(rendered_manifest, encoding="utf-8", newline="\n")
    return True


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--version", help="Override playwright.version instead of reading pom.xml.")
    parser.add_argument("--driver-jar", type=Path, help="Explicit com.microsoft.playwright:driver JAR path.")
    parser.add_argument("--commit", help="Override 40-hex upstream commit SHA.")
    parser.add_argument("--check", action="store_true", help="Exit 0 iff manifest and licenses match.")
    args = parser.parse_args(argv)
    ok = sync_origin(
        version=args.version,
        driver_jar=args.driver_jar,
        commit=args.commit,
        check_only=args.check,
    )
    if args.check and not ok:
        print(
            "Playwright trace-viewer provenance manifest or licenses are out of date. "
            "Run: python3 scripts/maintenance/sync_playwright_trace_viewer_origin.py",
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
