#!/usr/bin/env python3
"""Validate shaft-mcp reactor, transport, metadata, and workflow integration."""

from __future__ import annotations

import re
import sys
import xml.etree.ElementTree as ET
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NS = {"m": "http://maven.apache.org/POM/4.0.0"}


def text(element: ET.Element, path: str) -> str | None:
    value = element.findtext(path, namespaces=NS)
    return value.strip() if value else None


def property_map(path: Path) -> dict[str, str]:
    properties: dict[str, str] = {}
    for raw_line in path.read_text(encoding="utf-8").splitlines():
        line = raw_line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, value = line.split("=", 1)
        properties[key.strip()] = value.strip()
    return properties


def validate_mcp_test_selector(workflow_text: str) -> list[str]:
    """Bound the MCP_RELATED_TESTS selector, counting Class#method entries only.

    Only '#' characters on the selector's own line count as selected test
    methods; '#' elsewhere in the workflow (YAML comments) must not trip the
    bound (see #3466 for the substring-inference failure class).
    """
    selector_lines = [
        line for line in workflow_text.splitlines() if "MCP_RELATED_TESTS:" in line
    ]
    if not selector_lines:
        return ["shaft-mcp workflow must define a single-line MCP_RELATED_TESTS selector"]
    if len(selector_lines) > 1:
        return ["shaft-mcp workflow must define exactly one MCP_RELATED_TESTS selector"]
    selected_methods = selector_lines[0].count("#")
    if selected_methods == 0:
        return ["shaft-mcp workflow MCP test selector must select explicit Class#method entries"]
    if selected_methods > 10:
        return ["shaft-mcp workflow MCP test selector must stay bounded to at most 10 selected test methods"]
    return []


def validate_tool_manifest(manifest: dict[str, object]) -> list[str]:
    errors: list[str] = []
    if manifest.get("schemaVersion") != "1.0":
        errors.append("MCP tool manifest schemaVersion must remain 1.0")
    seen_tools: set[str] = set()
    tools = manifest.get("tools", [])
    if not isinstance(tools, list):
        return errors + ["MCP tool manifest tools must be a list"]
    for tool in tools:
        if not isinstance(tool, dict):
            errors.append("MCP tool manifest contains a non-object tool entry")
            continue
        name = tool.get("name")
        if not isinstance(name, str) or not name:
            errors.append("MCP tool manifest contains a tool without a name")
            continue
        if name in seen_tools:
            errors.append(f"MCP tool manifest contains duplicate tool: {name}")
        seen_tools.add(name)
        for key in ("mutation", "sensitive", "deprecated"):
            if not isinstance(tool.get(key), bool):
                errors.append(f"MCP tool manifest tool {name} must define boolean {key}")
    return errors


def validate(root: Path = ROOT) -> list[str]:
    """Validate shaft-mcp reactor, runtime configs, manifest, workflows, installers, and Dockerfiles."""
    errors: list[str] = []
    errors.extend(_validate_maven_wiring(root))
    errors.extend(_validate_runtime_configs(root))
    errors.extend(_validate_manifest_contract(root))
    errors.extend(_validate_workflow_wiring(root))
    errors.extend(_validate_installer_scripts(root))
    errors.extend(_validate_dockerfiles(root))
    return errors


def _validate_maven_wiring(root: Path) -> list[str]:
    errors: list[str] = []
    parent = ET.parse(root / "pom.xml").getroot()
    modules = {
        (module.text or "").strip()
        for module in parent.findall("m:modules/m:module", NS)
    }
    if "shaft-mcp" not in modules:
        errors.append("root reactor must include shaft-mcp")

    mcp = ET.parse(root / "shaft-mcp" / "pom.xml").getroot()
    if text(mcp, "m:artifactId") != "shaft-mcp":
        errors.append("shaft-mcp must use the shaft-mcp artifactId")
    dependencies = {
        (text(dependency, "m:artifactId"), text(dependency, "m:version"))
        for dependency in mcp.findall("m:dependencies/m:dependency", NS)
    }
    for artifact, message in (
        ("shaft-engine", "shaft-mcp must use the canonical in-reactor shaft-engine dependency"),
        ("shaft-doctor", "shaft-mcp must use the in-reactor shaft-doctor dependency"),
        ("shaft-ai", "shaft-mcp must package the in-reactor direct provider adapters"),
    ):
        if (artifact, "${project.version}") not in dependencies:
            errors.append(message)
    errors.extend(_validate_mcp_pom_text(root))

    engine_pom = (root / "shaft-engine" / "pom.xml").read_text(encoding="utf-8")
    if "<artifactId>shaft-mcp</artifactId>" in engine_pom:
        errors.append("shaft-engine must not depend on shaft-mcp")

    bom = ET.parse(root / "shaft-bom" / "pom.xml").getroot()
    bom_artifacts = {
        text(dependency, "m:artifactId")
        for dependency in bom.findall("m:dependencyManagement/m:dependencies/m:dependency", NS)
    }
    if "shaft-mcp" not in bom_artifacts:
        errors.append("shaft-bom must manage shaft-mcp without adding it as a dependency")
    return errors


def _validate_mcp_pom_text(root: Path) -> list[str]:
    errors: list[str] = []
    mcp_pom_text = (root / "shaft-mcp" / "pom.xml").read_text(encoding="utf-8")
    if "shaft_engine.version" in mcp_pom_text:
        errors.append("shaft-mcp must not define an independent SHAFT engine version")
    if "<Implementation-Version>${project.version}</Implementation-Version>" not in mcp_pom_text:
        errors.append("shaft-mcp executable manifest must expose the reactor Implementation-Version")
    if "spring-boot-maven-plugin" in mcp_pom_text or "<goal>repackage</goal>" in mcp_pom_text:
        errors.append("shaft-mcp must publish a thin JAR without Spring Boot repackaging")
    if "META-INF/shaft-mcp/runtime-dependencies.txt" not in mcp_pom_text:
        errors.append("shaft-mcp must package its resolved runtime dependency manifest")
    if "<parameters>true</parameters>" not in mcp_pom_text:
        errors.append("shaft-mcp compiler must retain Java parameter names for MCP tool schemas")

    application_source = (
        root / "shaft-mcp/src/main/java/com/shaft/mcp/ShaftMcpApplication.java"
    ).read_text(encoding="utf-8")
    if '"install".equalsIgnoreCase(args[0])' in application_source or "ShaftMcpInstaller" in application_source:
        errors.append("shaft-mcp installation must be owned by scripts, not the packaged JAR")
    installer_sources = list((root / "shaft-mcp/src/main/java/com/shaft/mcp/install").glob("*.java"))
    installer_tests = list((root / "shaft-mcp/src/test/java/com/shaft/mcp/install").glob("*.java"))
    if installer_sources or installer_tests:
        errors.append("shaft-mcp Java installer sources and tests must be removed")
    return errors


def _validate_runtime_configs(root: Path) -> list[str]:
    errors: list[str] = []
    stdio = property_map(root / "shaft-mcp" / "src/main/resources/application.properties")
    expected_stdio = {
        "spring.main.web-application-type": "none",
        "spring.ai.mcp.server.stdio": "true",
        "spring.ai.mcp.server.version": "@project.version@",
        "spring.main.banner-mode": "off",
    }
    for key, expected in expected_stdio.items():
        if stdio.get(key) != expected:
            errors.append(f"stdio configuration must set {key}={expected}")

    http = property_map(root / "shaft-mcp" / "src/main/resources/application-http.properties")
    expected_http = {
        "spring.main.web-application-type": "servlet",
        "spring.ai.mcp.server.stdio": "false",
        "spring.ai.mcp.server.protocol": "STREAMABLE",
        "spring.ai.mcp.server.streamable-http.mcp-endpoint": "/mcp",
        "spring.ai.mcp.server.version": "@project.version@",
    }
    for key, expected in expected_http.items():
        if http.get(key) != expected:
            errors.append(f"HTTP configuration must set {key}={expected}")

    logback = (root / "shaft-mcp/src/main/resources/logback-spring.xml").read_text(encoding="utf-8")
    if "<target>System.err</target>" not in logback:
        errors.append("shaft-mcp logging must target stderr")

    server_json = (root / "shaft-mcp/server.json").read_text(encoding="utf-8")
    if server_json.count("@project.version@") < 2:
        errors.append("MCP registry metadata must derive its version from the reactor")
    return errors


def _validate_manifest_contract(root: Path) -> list[str]:
    manifest_path = root / "shaft-mcp/src/test/resources/fixtures/mcp-tool-manifest.json"
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    errors = validate_tool_manifest(manifest)
    tools = {tool["name"] for tool in manifest.get("tools", [])}
    required_tools = {
        "doctor_analyze_failed_allure",
        "doctor_suggest_fix",
        "capture_checkpoint",
        "capture_generate_replay",
        "capture_code_blocks",
        "browser_get_page_dom",
        "browser_take_screenshot",
        "browser_navigate",
        "capture_start",
        "capture_record_at_target_code_blocks",
        "mobile_get_contexts",
        "mobile_get_accessibility_tree",
        "element_click",
        "element_type",
    }
    missing_tools = required_tools - tools
    if missing_tools:
        errors.append(f"MCP tool manifest is missing lean remediation tools: {sorted(missing_tools)}")
    removed_tools = {
        "doctor_publish_draft_pr",
        "browser_get_page_source",
        "browser_get_cookie",
        "browser_get_all_cookies",
        "element_click_semantic",
        "element_type_semantic",
        "element_click_ai",
        "element_type_ai",
    }
    present_removed_tools = removed_tools & tools
    if present_removed_tools:
        errors.append(f"MCP tool manifest still exposes removed/sensitive tools: {sorted(present_removed_tools)}")
    return errors


def _validate_workflow_wiring(root: Path) -> list[str]:
    errors: list[str] = []
    if list((root / "shaft-mcp/.github/workflows").glob("*.yml")):
        errors.append("shaft-mcp workflows must live under the root .github/workflows directory")
    for workflow in ("shaft-mcp.yml", "publish-shaft-mcp.yml", "deploy-shaft-mcp.yml"):
        if not (root / ".github/workflows" / workflow).is_file():
            errors.append(f"missing root MCP workflow: {workflow}")
    mcp_workflow = (root / ".github/workflows/shaft-mcp.yml").read_text(encoding="utf-8")
    if "workflow_dispatch:" not in mcp_workflow or "cron: '00 1 * * *'" not in mcp_workflow:
        errors.append("shaft-mcp workflow must run manually and once daily with local E2E workflows")
    if "pull_request:" in mcp_workflow or "\n  push:" in mcp_workflow:
        errors.append("shaft-mcp workflow must not run on pull_request or push")
    for runner in ("ubuntu-22.04", "macos-15", "windows-2025"):
        if runner not in mcp_workflow:
            errors.append(f"shaft-mcp installer script verification must run on {runner}")
    for required_mcp_test_token in ("MCP_RELATED_TESTS", '-Dtest="${MCP_RELATED_TESTS}"', "-DheadlessExecution=true"):
        if required_mcp_test_token not in mcp_workflow:
            errors.append(f"shaft-mcp workflow must run a bounded headless MCP test selector containing {required_mcp_test_token}")
    errors.extend(validate_mcp_test_selector(mcp_workflow))
    errors.extend(_validate_release_dependency_actions(root, mcp_workflow))
    return errors


def _validate_release_dependency_actions(root: Path, mcp_workflow: str) -> list[str]:
    errors: list[str] = []
    central_workflow = (root / ".github/workflows/mavenCentral_cd.yml").read_text(encoding="utf-8")
    pilot_release_workflow = (root / ".github/workflows/shaft-pilot-release.yml").read_text(encoding="utf-8")
    if "verify_shaft_mcp_installer_release.py" not in central_workflow:
        errors.append("Maven Central delivery must verify the public shaft-mcp LATEST installer")
    if "needs: [build_release_and_deliver, verify_public_shaft_mcp_installer]" not in central_workflow:
        errors.append("release announcements must wait for the public shaft-mcp installer matrix")
    dependency_output = "-DoutputDirectory=${maven.multiModuleProjectDirectory}/shaft-mcp/target/dependency"
    mcp_jar_build_action_path = root / ".github/actions/mcp-jar-build/action.yml"
    if not mcp_jar_build_action_path.is_file():
        errors.append("mcp-jar-build composite action must copy shaft-mcp runtime dependencies to the root target/dependency path")
    else:
        mcp_jar_build_action = mcp_jar_build_action_path.read_text(encoding="utf-8")
        if "dependency:copy-dependencies" not in mcp_jar_build_action or dependency_output not in mcp_jar_build_action:
            errors.append("mcp-jar-build composite action must copy shaft-mcp runtime dependencies to the root target/dependency path")
    for workflow_name, workflow_text in (
        ("shaft-mcp.yml", mcp_workflow),
        ("mavenCentral_cd.yml", central_workflow),
    ):
        if "./.github/actions/mcp-jar-build" not in workflow_text:
            errors.append(f"{workflow_name} must copy shaft-mcp runtime dependencies via the mcp-jar-build composite action")
    if "dependency:copy-dependencies" not in pilot_release_workflow or dependency_output not in pilot_release_workflow:
        errors.append("shaft-pilot-release.yml must copy shaft-mcp runtime dependencies to the root target/dependency path")
    if "-pl shaft-mcp -am install" not in mcp_workflow:
        errors.append("shaft-mcp workflow must install reactor artifacts before copying thin runtime dependencies")
    return errors


def _validate_installer_scripts(root: Path) -> list[str]:
    errors: list[str] = []
    installer_implementation = root / "scripts/mcp/install_shaft_agentic_tools.py"
    if not installer_implementation.is_file():
        errors.append("missing shared Python MCP installer implementation: scripts/mcp/install_shaft_agentic_tools.py")
    else:
        errors.extend(_validate_installer_impl_text(installer_implementation.read_text(encoding="utf-8")))
    for installer in (
        "scripts/mcp/install-shaft-agentic-tools.ps1",
        "scripts/mcp/install-shaft-agentic-tools.sh",
    ):
        errors.extend(_validate_bootstrap_installer(root, installer))
    errors.extend(_validate_public_installer_script(root))
    return errors


def _validate_installer_impl_text(installer_implementation_text: str) -> list[str]:
    errors: list[str] = []
    for required in ("maven-metadata.xml", ".sha256", "runtime-dependencies.txt", "shaft-mcp.args",
                     "shaft.mcp.fallbackWorkspaceRoot", "ThreadPoolExecutor", "USER_GUIDE_URL",
                     "copilot-intellij", "claude-desktop", "--json", "probe_stdio"):
        if required not in installer_implementation_text:
            errors.append(f"shared Python MCP installer must contain standalone support for {required}")
    for forbidden_argfile_pin in ('f"-Duser.dir=', 'f"-D{WORKSPACE_SYSTEM_PROPERTY}='):
        if forbidden_argfile_pin in installer_implementation_text:
            errors.append("shared Python MCP installer must not pin per-project argfile entries "
                          f"(found {forbidden_argfile_pin}); the launch directory must stay the workspace")
    if '"-jar", str(jar)' in installer_implementation_text or '"-jar", str(args_file)' in installer_implementation_text:
        errors.append("shared Python MCP installer must configure the thin classpath argfile, not java -jar")
    for legacy_client in ("codex-app",):
        if legacy_client in installer_implementation_text:
            errors.append(f"shared Python MCP installer must not contain removed client target: {legacy_client}")
    return errors


def _validate_bootstrap_installer(root: Path, installer: str) -> list[str]:
    if not (root / installer).is_file():
        return [f"missing standalone MCP installer bootstrap: {installer}"]
    errors: list[str] = []
    installer_text = (root / installer).read_text(encoding="utf-8")
    forbidden = (
        "maven-metadata.xml",
        ".sha256",
        "maven-dependency-plugin",
        "exec-maven-plugin",
        "Download-Maven",
        "Get-Maven",
        "SHAFT_MCP_FORCE_BOOTSTRAP_MAVEN",
        "java -jar $jar install",
        "-jar $jar install",
        "-jar $Jar install",
        "codex-app",
    )
    for token in forbidden:
        if token in installer_text:
            errors.append(f"{installer} must not contain implementation or legacy installer token: {token}")
    for required in ("install_shaft_agentic_tools.py", "python-build-standalone"):
        if required not in installer_text:
            errors.append(f"{installer} must be a thin Python bootstrapper containing {required}")
    if "progress" not in installer_text:
        errors.append(f"{installer} must show download progress during bootstrap downloads")
    return errors


def _validate_public_installer_script(root: Path) -> list[str]:
    errors: list[str] = []
    public_installer = (root / "scripts/ci/verify_shaft_mcp_installer_release.py").read_text(encoding="utf-8")
    if "exec-maven-plugin" in public_installer:
        errors.append("public shaft-mcp installer verification must not depend on the Maven exec plugin")
    if "SHAFT_MCP_FORCE_BOOTSTRAP_MAVEN" in public_installer:
        errors.append("public shaft-mcp installer verification must not exercise Maven bootstrapping")
    for required_client in ("claude-desktop", "copilot-intellij"):
        if required_client not in public_installer:
            errors.append(f"public shaft-mcp installer verification must cover {required_client}")
    for required_token in ("shaft.mcp.fallbackWorkspaceRoot", "must not pin per-project entries"):
        if required_token not in public_installer:
            errors.append(f"public shaft-mcp installer verification must assert argfile entry: {required_token}")
    return errors


def _validate_dockerfiles(root: Path) -> list[str]:
    errors: list[str] = []
    for dockerfile in (root / "shaft-mcp").glob("Dockerfile*"):
        content = dockerfile.read_text(encoding="utf-8")
        if "repo1.maven.org" in content or "shaft-mcp/10." in content:
            errors.append(f"{dockerfile.name} must build from the reactor without a hardcoded release")
        if not re.search(r"^FROM ghcr\.io/shafthq/shaft-engine-mcp[:@]", content, re.MULTILINE):
            if "-pl shaft-mcp -am" not in content:
                errors.append(f"{dockerfile.name} must build shaft-mcp from the root reactor")
            if "-pl shaft-mcp -am install" not in content:
                errors.append(f"{dockerfile.name} must install reactor artifacts before copying thin runtime dependencies")
            if "dependency:copy-dependencies" not in content or "-DoutputDirectory=/build/shaft-mcp-lib" not in content:
                errors.append(f"{dockerfile.name} must copy shaft-mcp runtime dependencies into /build/shaft-mcp-lib")
            if "google-chrome-stable" not in content:
                errors.append(f"{dockerfile.name} must install Chrome and its runtime dependencies")
        if '"-DheadlessExecution=true"' not in content:
            errors.append(f"{dockerfile.name} must launch Chrome headlessly in its container")
        if '"-jar"' in content or "BOOT-INF/lib" in content:
            errors.append(f"{dockerfile.name} must launch the thin shaft-mcp classpath, not java -jar")
        if '"/app/shaft-mcp.jar:/app/lib/*"' not in content:
            errors.append(f"{dockerfile.name} must include copied runtime dependencies on the classpath")
    return errors


# Read before LoggerContext exists. The XML listener is installed too late for
# the version-status line StatusPrinter writes to stdout.
STATUS_LISTENER_PROPERTY = "-Dlogback.statusListenerClass=ch.qos.logback.core.status.NopStatusListener"
LAUNCH_SITES = (
    "scripts/ci/validate_shaft_mcp_transports.py",
    "scripts/mcp/install_shaft_agentic_tools.py",
    ".github/actions/build-shaft-mcp-live-jar/action.yml",
)


def validate_logback_stdio_contract(root: Path = ROOT) -> list[str]:
    """Keep MCP JSON-RPC stdout clean: logs on stderr, no Logback StatusPrinter.

    Split from validate() so touching this contract does not trip the pre-push
    complexity gate on the grandfathered validate() body (#7541/#7542).
    """
    errors: list[str] = []
    logback = (root / "shaft-mcp/src/main/resources/logback-spring.xml").read_text(encoding="utf-8")
    if "<target>System.err</target>" not in logback:
        errors.append("shaft-mcp logging must target stderr")
    if "ch.qos.logback.core.status.NopStatusListener" not in logback:
        errors.append(
            "shaft-mcp logging must register NopStatusListener so Logback status "
            "never writes to stdout (MCP JSON-RPC)"
        )
    for dockerfile in sorted((root / "shaft-mcp").glob("Dockerfile*")):
        if STATUS_LISTENER_PROPERTY not in dockerfile.read_text(encoding="utf-8"):
            errors.append(
                f"{dockerfile.name} must set {STATUS_LISTENER_PROPERTY} "
                "before Logback creates a LoggerContext"
            )
    for relative in LAUNCH_SITES:
        path = root / relative
        if path.is_file() and STATUS_LISTENER_PROPERTY not in path.read_text(encoding="utf-8"):
            errors.append(f"{relative} must pass {STATUS_LISTENER_PROPERTY} on the JVM command line")
    return errors



def main() -> int:
    errors = validate()
    errors.extend(validate_logback_stdio_contract())
    if errors:
        print("\n".join(errors), file=sys.stderr)
        return 1
    print("shaft-mcp reactor, transport, metadata, container, and workflow configuration is valid.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
