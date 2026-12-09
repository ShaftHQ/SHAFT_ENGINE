#!/usr/bin/env python3
"""Reject SHAFT reactor modules, BOM entries, or allure-cli pins that diverge."""

from __future__ import annotations

import json
import re
import sys
import xml.etree.ElementTree as ET  # nosec B405 - trusted local repo POMs only
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NAMESPACE = {"m": "http://maven.apache.org/POM/4.0.0"}
SHAFT_GROUP = "io.github.shafthq"

_INTERNAL_ALLURE_RE = re.compile(
    r'@Key\("allure3Version"\)\s*@DefaultValue\("([^"]+)"\)'
)
_PLANNER_ALLURE_RE = re.compile(
    r'\bALLURE_VERSION\s*=\s*"([^"]+)"'
)


def text(element: ET.Element, path: str) -> str | None:
    value = element.findtext(path, namespaces=NAMESPACE)
    return value.strip() if value else None


def validate_allure_cli_versions(base: Path) -> list[str]:
    """Verify the 5-way lockstep for Allure 3 CLI across Maven, Java, and npm pins."""
    root_pom = base / "pom.xml"
    allure_pom = base / "allure-cli" / "pom.xml"
    internal_java = base / "shaft-engine/src/main/java/com/shaft/properties/internal/Internal.java"
    planner_java = base / "shaft-infrastructure/src/main/java/com/shaft/infrastructure/ReportingSetupPlanner.java"
    present = [p for p in (allure_pom, internal_java, planner_java) if p.is_file()]
    if not present or not root_pom.is_file():
        return []

    versions: dict[str, str | None] = {}
    root_xml = ET.parse(root_pom).getroot()  # nosec B314 - trusted local repo POM
    versions["pom.xml <allure.cli.version>"] = text(root_xml, "m:properties/m:allure.cli.version")

    if allure_pom.is_file():
        versions["allure-cli/pom.xml <version>"] = text(ET.parse(allure_pom).getroot(), "m:version")  # nosec B314 - trusted local repo POM
    if internal_java.is_file():
        m = _INTERNAL_ALLURE_RE.search(internal_java.read_text(encoding="utf-8"))
        versions["Internal.allure3Version()"] = m.group(1) if m else None
    if planner_java.is_file():
        m = _PLANNER_ALLURE_RE.search(planner_java.read_text(encoding="utf-8"))
        versions["ReportingSetupPlanner.ALLURE_VERSION"] = m.group(1) if m else None

    expected = versions.get("Internal.allure3Version()") or versions.get("pom.xml <allure.cli.version>")
    npm_pin = base / f"scripts/ci/npm-pins/allure-{expected}/package.json" if expected else None
    if npm_pin is not None and npm_pin.is_file():
        data = json.loads(npm_pin.read_text(encoding="utf-8"))
        versions[f"scripts/ci/npm-pins/allure-{expected}/package.json"] = (
            data.get("dependencies") or {}
        ).get("allure")
    elif expected:
        versions[f"scripts/ci/npm-pins/allure-{expected}/package.json"] = None

    errors: list[str] = []
    distinct = {v for v in versions.values() if v}
    if any(v is None for v in versions.values()) or len(distinct) != 1:
        summary = ", ".join(f"{k}={v!r}" for k, v in versions.items())
        errors.append(f"allure-cli 5-way version lockstep failed: {summary}")
    return errors


def validate_reactor_versions(root_pom: Path = ROOT / "pom.xml") -> list[str]:
    root = ET.parse(root_pom).getroot()
    root_version = text(root, "m:version")
    if not root_version:
        return [f"root project version is missing from {root_pom}"]

    errors: list[str] = []
    base = root_pom.parent
    for module_name in root.findall("m:modules/m:module", NAMESPACE):
        module_pom = base / (module_name.text or "").strip() / "pom.xml"
        module = ET.parse(module_pom).getroot()
        parent_group = text(module, "m:parent/m:groupId")
        parent_version = text(module, "m:parent/m:version")
        if parent_group != SHAFT_GROUP or parent_version != root_version:
            errors.append(
                f"{module_pom}: parent version {parent_version!r} does not match {root_version!r}"
            )

        shaft_dependencies = [
            *module.findall("m:dependencies/m:dependency", NAMESPACE),
            *module.findall("m:dependencyManagement/m:dependencies/m:dependency", NAMESPACE),
        ]
        for dependency in shaft_dependencies:
            if text(dependency, "m:groupId") not in {SHAFT_GROUP, "${project.groupId}"}:
                continue
            dependency_version = text(dependency, "m:version")
            if dependency_version not in {root_version, "${project.version}"}:
                artifact_id = text(dependency, "m:artifactId")
                errors.append(
                    f"{module_pom}: {SHAFT_GROUP}:{artifact_id} version "
                    f"{dependency_version!r} diverges from {root_version!r}"
                )
    errors.extend(validate_allure_cli_versions(base))
    return errors


def main() -> int:
    errors = validate_reactor_versions()
    if errors:
        print("\n".join(errors), file=sys.stderr)
        return 1
    print("All SHAFT reactor modules, inter-module dependencies, and allure-cli pins are aligned.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
