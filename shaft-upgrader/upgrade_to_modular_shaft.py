#!/usr/bin/env python3
"""Upgrade Maven test projects to the latest modular SHAFT dependencies.

The upgrader supports:

* legacy ``io.github.shafthq:SHAFT_ENGINE`` projects;
* existing modular SHAFT projects;
* native Selenium, Appium, or REST Assured projects using TestNG or JUnit.

It preserves native test source, imports ``shaft-bom``, adds ``shaft-engine``,
infers optional SHAFT modules for legacy projects, compiles before and after
the migration, and restores every touched file if validation fails.

Project detection also covers Allure adapters (``io.qameta.allure``). Basic mode
keeps existing tests compiling: when adapters are on a different major than
SHAFT's Allure line, the upgrader either aligns them to that line (and says so
in the plan) or keeps the project's Allure line for its adapters—pinning
``allure-java-commons``—and warns about API differences. A failed compile after
Allure handling rolls back with an Allure version-conflict message.

When ``OPENAI_API_KEY`` is available, an upgrade-induced compilation failure
can trigger up to three constrained repair attempts through the OpenAI
Responses API. Only redacted diagnostics and relevant, secret-free POM/Java
files are sent. The API key is never written to disk or printed.

Without an OpenAI key, the same constrained repair runs through a detected
local agent CLI (``claude`` or ``codex``) in non-interactive print mode; the
agent returns a JSON repair proposal that is validated and applied through
the same transaction. Select or disable with ``--agent-cli``.
"""

from __future__ import annotations

import argparse
import copy
import dataclasses
import difflib
import getpass
import hashlib
import json
import os
import re
import shlex
import shutil
import stat
import subprocess  # nosec B404 - runs Maven builds and agent CLIs with controlled arguments.
import sys
import tempfile
import time
import urllib.error
import urllib.request
import xml.etree.ElementTree as ET
from pathlib import Path, PurePosixPath
from typing import Any, Callable, Iterable, Mapping, Sequence


SHAFT_GROUP = "io.github.shafthq"
LEGACY_ARTIFACT = "SHAFT_ENGINE"
ENGINE_ARTIFACT = "shaft-engine"
BOM_ARTIFACT = "shaft-bom"
OPTIONAL_MODULES = ("shaft-browserstack", "shaft-video", "shaft-visual")
SHAFT_ARTIFACTS = {LEGACY_ARTIFACT, ENGINE_ARTIFACT, BOM_ARTIFACT, *OPTIONAL_MODULES}
ASPECTJ_GROUP = "org.aspectj"
ASPECTJ_ARTIFACT = "aspectjweaver"
SUREFIRE_GROUP = "org.apache.maven.surefire"
SUREFIRE_TESTNG_ARTIFACT = "surefire-testng"
MAVEN_PLUGINS_GROUP = "org.apache.maven.plugins"
MAVEN_SUREFIRE_PLUGIN = "maven-surefire-plugin"
JSONASSERT_GROUP = "org.skyscreamer"
JSONASSERT_ARTIFACT = "jsonassert"
ANDROID_JSON_GROUP = "com.vaadin.external.google"
ANDROID_JSON_ARTIFACT = "android-json"
ALLURE_GROUP = "io.qameta.allure"
ALLURE_COMMONS_ARTIFACT = "allure-java-commons"
# Keep in sync with root pom.xml property allure.bom.version.
SHAFT_ALLURE_BOM_VERSION = "3.2.0"
ALLURE_ADAPTER_ARTIFACTS = frozenset(
    {
        "allure-testng",
        "allure-junit4",
        "allure-junit5",
        "allure-jupiter",
        "allure-cucumber7-jvm",
        "allure-cucumber6-jvm",
        "allure-cucumber5-jvm",
        "allure-rest-assured",
        "allure-okhttp3",
        "allure-okhttp",
        "allure-spock2",
        "allure-attachments",
        "allure-java-commons",
    }
)
ALLURE2_RUNTIME_API_MARKERS = (
    "Allure.addAttachment(",
    "Allure.addDescription(",
    "Allure.addDescriptionHtml(",
    "Allure.addLabels(",
    "Allure.addLinks(",
    "Allure.addByteAttachmentAsync(",
    "Allure.addStreamAttachmentAsync(",
    "getLifecycle().updateTestCase(",
)
GENERATOR_ASPECTJ_VERSION = "1.9.25.1"
GENERATOR_SUREFIRE_PLUGIN_VERSION = "3.5.6"
GENERATOR_SUREFIRE_TESTNG_VERSION = "3.5.6"
DEFAULT_SUREFIRE_ARG_LINE = (
    "-XX:+IgnoreUnrecognizedVMOptions --enable-native-access=ALL-UNNAMED "
    "--sun-misc-unsafe-memory-access=allow -Xshare:off -Dfile.encoding=UTF-8 "
    "-Dsun.jnu.encoding=UTF-8 -Dstdout.encoding=UTF-8 -Dstderr.encoding=UTF-8"
)
MAVEN_CENTRAL = "https://repo.maven.apache.org/maven2"
DEFAULT_OPENAI_MODEL = "gpt-5.5"
DEFAULT_OPENAI_KEY_ENV = "OPENAI_API_KEY"
MAX_AI_REPAIR_ATTEMPTS = 3
# Non-interactive print-mode contracts verified against the real binaries: `claude -p` and
# `codex exec -` both read the prompt from stdin and print the final message to stdout.
# GitHub Copilot CLI is not listed because its non-interactive contract is unverified.
AGENT_CLI_COMMANDS = ("claude", "codex")
AGENT_CLI_CHOICES = ("auto", *AGENT_CLI_COMMANDS, "none")
AGENT_CLI_TIMEOUT_SECONDS = 600
MAX_AI_CONTEXT_CHARS = 140_000
MAX_AI_FILE_CHARS = 80_000
MAX_AI_CHANGE_CHARS = 500_000
MAVEN_NAMESPACE = "http://maven.apache.org/POM/4.0.0"
XSI_NAMESPACE = "http://www.w3.org/2001/XMLSchema-instance"
UPGRADE_TYPES = ("basic", "session", "full")
# Lifecycle surface (#6645): match ChaosEngine installer commands with SHAFT Engine branding.
LIFECYCLE_COMMANDS = ("upgrade", "status", "doctor", "rollback")
RECEIPT_DIR_NAME = ".shaft-upgrader"
RECEIPT_NAME = "upgrade-receipt.json"
PREVIOUS_RECEIPT_NAME = "upgrade-receipt.previous.json"
SNAPSHOT_DIR_NAME = "snapshot"
RECEIPT_SCHEMA_VERSION = 1
BRAND_NAME = "SHAFT Engine"
GUIDE_URL = "https://shafthq.github.io/"
NETWORK_ATTEMPTS = 5
SOURCE_UPGRADE_TYPES = {"session", "full"}
SOURCE_UPGRADE_STACKS = {"selenium", "appium"}
SHAFT_PROVIDED_DEPENDENCIES = {
    ("org.seleniumhq.selenium", "selenium-java"),
    ("io.appium", "java-client"),
    ("io.rest-assured", "rest-assured"),
    ("org.testng", "testng"),
    ("org.junit.jupiter", "junit-jupiter"),
    ("io.cucumber", "cucumber-java"),
    ("io.cucumber", "cucumber-testng"),
    ("io.cucumber", "cucumber-picocontainer"),
}
SELENIUM_APPIUM_DRIVER_TYPES = (
    "ChromeDriver",
    "FirefoxDriver",
    "EdgeDriver",
    "SafariDriver",
    "RemoteWebDriver",
    "AndroidDriver",
    "IOSDriver",
    "AppiumDriver",
)
DRIVER_TYPE_PATTERN = "|".join(re.escape(driver_type) for driver_type in SELENIUM_APPIUM_DRIVER_TYPES)
DRIVER_CONSTRUCTOR_PATTERN = re.compile(
    rf"new\s+(?P<driver>{DRIVER_TYPE_PATTERN})\s*\((?P<args>[^;\n]*)\)"
)
WEBDRIVER_DECLARATION_PATTERNS = (
    re.compile(r"(?<![\w.])WebDriver(?=\s+[A-Za-z_$][\w$]*\s*(?:[=;,\)]|\())"),
    re.compile(r"(?<![\w.])WebDriver(?=\s*[>,])"),
    re.compile(r"\borg\.openqa\.selenium\.WebDriver\b"),
)
SHAFT_DRIVER_VARIABLE_PATTERN = re.compile(r"\bSHAFT\.GUI\.WebDriver\s+([A-Za-z_$][\w$]*)")
UNSUPPORTED_FULL_UPGRADE_PATTERNS = (
    ("WebElement variables need manual element/action migration", re.compile(r"\bWebElement\s+")),
    ("findElements collection handling needs manual migration", re.compile(r"\.findElements\s*\(")),
    ("JavascriptExecutor calls need manual migration", re.compile(r"\bJavascriptExecutor\b|\.executeScript\s*\(")),
    ("Selenium Actions chains need manual migration", re.compile(r"\bnew\s+Actions\s*\(")),
    ("explicit Selenium waits need manual migration", re.compile(r"\bWebDriverWait\b|ExpectedConditions\s*\.")),
)

IGNORED_DIRECTORIES = {
    ".git",
    ".gradle",
    ".idea",
    ".mvn-repository",
    ".shaft-upgrade",
    "allure-report",
    "allure-results",
    "build",
    "node_modules",
    "out",
    "target",
}

TEXT_SCAN_SUFFIXES = {
    ".java",
    ".json",
    ".properties",
    ".xml",
    ".yaml",
    ".yml",
}

SUPPORTED_STACK_MARKERS = {
    "cucumber": (
        "io.cucumber:",
        "io.cucumber.",
    ),
    "selenium": (
        "org.seleniumhq.selenium:",
        "org.openqa.selenium.",
    ),
    "appium": (
        "io.appium:java-client",
        "io.appium.java_client.",
    ),
    "rest-assured": (
        "io.rest-assured:",
        "io.restassured.",
    ),
}

SUPPORTED_RUNNER_MARKERS = {
    "cucumber": (
        "io.cucumber:",
        "io.cucumber.",
    ),
    "testng": (
        "org.testng:testng",
        "org.testng.",
    ),
    "junit": (
        "org.junit.jupiter:",
        "org.junit.platform:",
        "org.junit:",
        "junit:junit",
        "org.junit.jupiter.",
        "org.junit.platform.",
        "org.junit.",
    ),
}

OPTIONAL_PATTERNS: dict[str, tuple[tuple[str, re.Pattern[str]], ...]] = {
    "shaft-visual": (
        ("reference-image assertion", re.compile(r"\b(?:matches|doesNotMatch)ReferenceImage\s*\(")),
        ("visual validation engine", re.compile(r"\bVisualValidationEngine\b")),
        (
            "visual image-processing API",
            re.compile(
                r"\bImageProcessingActions\s*\.\s*"
                r"(?:findImageWithinCurrentPage|compareAgainstBaseline|loadOpenCV)\s*\("
            ),
        ),
        (
            "image-path touch API",
            re.compile(
                r"\b(?:tap|waitUntilElementIsVisible|swipeElementIntoView)\s*\(\s*"
                r"(?:\"|'|[A-Za-z_$][\w$]*\s*(?:,|\)))"
            ),
        ),
        (
            "explicit visual dependency",
            re.compile(
                r"(?:org\.openpnp:opencv|com\.applitools:eyes-|"
                r"com\.assertthat:selenium-shutterbug|<artifactId>shaft-visual</artifactId>)"
            ),
        ),
    ),
    "shaft-video": (
        (
            "desktop recording enabled",
            re.compile(
                r"(?:videoParamsRecordVideo|videoParams[._]recordVideo)\s*(?:[=:]|\()\s*true",
                re.IGNORECASE,
            ),
        ),
        (
            "desktop recording API",
            re.compile(r"\b(?:RecordManager\s*\.\s*)?startVideoRecording\s*\(\s*\)"),
        ),
        (
            "explicit desktop-video dependency",
            re.compile(
                r"(?:com\.automation-remarks:video-recorder-|ws\.schild:jave-|"
                r"<artifactId>shaft-video</artifactId>)"
            ),
        ),
    ),
    "shaft-browserstack": (
        (
            "BrowserStack SDK property",
            re.compile(
                r"(?:(?:SHAFT\.Properties\.browserStack(?:\.set\(\))?\s*\.\s*|browserStack\.)?"
                r"(?:platformsList|parallelsPerPlatform|browserstackAutomation|customBrowserStackYmlPath))"
            ),
        ),
        (
            "BrowserStack SDK dependency",
            re.compile(
                r"(?:com\.browserstack:browserstack-java-sdk|"
                r"<artifactId>shaft-browserstack</artifactId>)"
            ),
        ),
        (
            "BrowserStack SDK YAML",
            re.compile(r"(?m)^\s*(?:platforms|parallelsPerPlatform)\s*:"),
        ),
    ),
}

SECRET_PATTERNS: tuple[tuple[re.Pattern[str], str], ...] = (
    (
        re.compile(
            r"(?im)\b([A-Z0-9_.-]*(?:TOKEN|KEY|SECRET|PASSWORD|CREDENTIAL)"
            r"[A-Z0-9_.-]*)\s*([=:])\s*([^\s<]+)"
        ),
        r"\1\2<redacted>",
    ),
    (re.compile(r"(?im)(Authorization\s*:\s*Bearer\s+)([^\s]+)"), r"\1<redacted>"),
    (
        re.compile(
            r"(?is)-----BEGIN [A-Z ]*PRIVATE KEY-----.*?-----END [A-Z ]*PRIVATE KEY-----"
        ),
        "<redacted private key>",
    ),
    (re.compile(r"\b(?:sk-[A-Za-z0-9_-]{12,}|gh[pousr]_[A-Za-z0-9_]{12,})\b"), "<redacted>"),
)


class UpgradeError(RuntimeError):
    """Raised for user-actionable upgrade failures."""


@dataclasses.dataclass(frozen=True)
class CommandResult:
    """Captured process result."""

    command: tuple[str, ...]
    returncode: int
    stdout: str
    stderr: str

    @property
    def combined_output(self) -> str:
        """Return stdout and stderr as one diagnostic string."""
        return "\n".join(part for part in (self.stdout, self.stderr) if part)


@dataclasses.dataclass(frozen=True)
class AllurePlan:
    """Allure adapter detection and basic-mode alignment/keep decision."""

    adapters: tuple[tuple[str, str], ...] = ()
    action: str = "none"
    target_version: str = ""
    notes: tuple[str, ...] = ()

    @property
    def detected(self) -> bool:
        """Return whether any direct Allure adapters were declared."""
        return bool(self.adapters)


@dataclasses.dataclass(frozen=True)
class ProjectAnalysis:
    """Detected Maven project shape and requested SHAFT migration."""

    project_root: Path
    all_poms: tuple[Path, ...]
    candidate_poms: tuple[Path, ...]
    legacy_project: bool
    existing_modular_project: bool
    stacks: tuple[str, ...]
    runners: tuple[str, ...]
    optional_evidence: Mapping[str, tuple[str, ...]]
    allure_plan: AllurePlan = dataclasses.field(default_factory=AllurePlan)

    @property
    def optional_modules(self) -> tuple[str, ...]:
        """Return optional modules supported by scan evidence."""
        return tuple(module for module in OPTIONAL_MODULES if self.optional_evidence.get(module))


@dataclasses.dataclass(frozen=True)
class SourceMigration:
    """Source-file rewrites prepared for session or full upgrades."""

    transformed_files: Mapping[Path, str] = dataclasses.field(default_factory=dict)
    changes_by_file: Mapping[Path, tuple[str, ...]] = dataclasses.field(default_factory=dict)
    unsupported_by_file: Mapping[Path, tuple[str, ...]] = dataclasses.field(default_factory=dict)

    @property
    def changed_files(self) -> tuple[Path, ...]:
        """Return source files whose contents should be replaced."""
        return tuple(self.transformed_files)


@dataclasses.dataclass(frozen=True)
class UpgradeExecution:
    """Final transaction outcome."""

    succeeded: bool
    rolled_back: bool
    compile_attempts: int
    ai_attempts: int
    final_result: CommandResult
    upgrade_type: str = "basic"
    source_migration: SourceMigration = dataclasses.field(default_factory=SourceMigration)


@dataclasses.dataclass
class OriginalFile:
    """Original state for one transaction-managed file."""

    content: bytes | None
    mode: int | None


class FileTransaction:
    """Track file writes and restore their original bytes on failure."""

    def __init__(self) -> None:
        self._originals: dict[Path, OriginalFile] = {}
        self._committed = False

    def _remember(self, path: Path) -> None:
        path = path.resolve()
        if path in self._originals:
            return
        if path.exists():
            self._originals[path] = OriginalFile(
                content=path.read_bytes(),
                mode=stat.S_IMODE(path.stat().st_mode),
            )
        else:
            self._originals[path] = OriginalFile(content=None, mode=None)

    def write_bytes(self, path: Path, content: bytes) -> None:
        """Atomically write bytes after recording the original file state."""
        path = path.resolve()
        self._remember(path)
        atomic_write(path, content)
        original = self._originals[path]
        if original.mode is not None:
            path.chmod(original.mode)

    def write_text(self, path: Path, content: str) -> None:
        """Atomically write UTF-8 text after recording the original state."""
        self.write_bytes(path, content.encode("utf-8"))

    def tracked_originals(self) -> dict[Path, OriginalFile]:
        """Return a shallow copy of remembered originals (used before commit)."""
        return dict(self._originals)

    def rollback(self) -> None:
        """Restore all tracked paths byte-for-byte."""
        if self._committed:
            return
        for path, original in reversed(tuple(self._originals.items())):
            if original.content is None:
                if path.exists():
                    path.unlink()
                continue
            atomic_write(path, original.content)
            if original.mode is not None:
                path.chmod(original.mode)

    def commit(self) -> None:
        """Mark the transaction successful so rollback becomes a no-op."""
        self._committed = True
        self._originals.clear()


def build_repair_prompt(
    compile_output: str,
    files: Mapping[str, str],
    shaft_version: str,
    modules: Sequence[str],
) -> str:
    """Shared constrained compile-repair prompt for every AI repair client."""
    file_context = "\n\n".join(
        f"<<<FILE path={path}\n{content}\nFILE>>>" for path, content in files.items()
    )
    return f"""A Maven Java project was migrated to modular SHAFT {shaft_version}.
The selected dependencies are: {", ".join(modules)}.
Compilation still fails. Make the smallest source or POM correction that restores
compilation while preserving behavior and the modular SHAFT BOM/dependencies.

Rules:
- Change only files included below.
- Return complete replacement content for every changed file.
- Do not disable tests, delete assertions, suppress compiler errors, downgrade SHAFT,
  remove the shaft-bom import, or replace modular artifacts with SHAFT_ENGINE.
- Do not add credentials, repositories, plugins, or unrelated dependencies.
- If no safe fix is possible from this context, return an empty changes array.

Compiler diagnostics:
<<<DIAGNOSTICS
{redact_secrets(compile_output)[-50_000:]}
DIAGNOSTICS>>>

Editable files:
{file_context}
"""


class OpenAIRepairClient:
    """Minimal standard-library client for constrained compile repair."""

    def __init__(self, api_key: str, model: str = DEFAULT_OPENAI_MODEL) -> None:
        if not api_key:
            raise ValueError("An OpenAI API key is required.")
        self._api_key = api_key
        self._model = model

    def request_repair(
        self,
        compile_output: str,
        files: Mapping[str, str],
        shaft_version: str,
        modules: Sequence[str],
    ) -> dict[str, object]:
        """Ask the Responses API for structured full-file replacements."""
        prompt = build_repair_prompt(compile_output, files, shaft_version, modules)
        payload = {
            "model": self._model,
            "store": False,
            "reasoning": {"effort": "low"},
            "instructions": (
                "You repair Java/Maven compilation failures conservatively. "
                "Follow the JSON schema exactly."
            ),
            "input": prompt,
            "text": {
                "format": {
                    "type": "json_schema",
                    "name": "shaft_upgrade_repair",
                    "strict": True,
                    "schema": {
                        "type": "object",
                        "properties": {
                            "summary": {"type": "string"},
                            "changes": {
                                "type": "array",
                                "items": {
                                    "type": "object",
                                    "properties": {
                                        "path": {"type": "string"},
                                        "content": {"type": "string"},
                                        "reason": {"type": "string"},
                                    },
                                    "required": ["path", "content", "reason"],
                                    "additionalProperties": False,
                                },
                            },
                        },
                        "required": ["summary", "changes"],
                        "additionalProperties": False,
                    },
                }
            },
        }
        request = urllib.request.Request(
            "https://api.openai.com/v1/responses",
            data=json.dumps(payload).encode("utf-8"),
            headers={
                "Authorization": f"Bearer {self._api_key}",
                "Content-Type": "application/json",
                "User-Agent": "shaft-modular-upgrader/1",
            },
            method="POST",
        )
        try:
            with urllib.request.urlopen(request, timeout=180) as response:
                response_data = json.loads(response.read().decode("utf-8"))
        except urllib.error.HTTPError as exc:
            details = exc.read().decode("utf-8", errors="replace")
            raise UpgradeError(
                f"OpenAI API request failed with HTTP {exc.code}: "
                f"{redact_secrets(details)[:1_000]}"
            ) from exc
        except (OSError, ValueError) as exc:
            raise UpgradeError(f"OpenAI API request failed: {redact_secrets(str(exc))}") from exc

        output_text = extract_response_output_text(response_data)
        try:
            parsed = json.loads(output_text)
        except json.JSONDecodeError as exc:
            raise UpgradeError("OpenAI returned an invalid structured repair response.") from exc
        validate_repair_response(parsed)
        return parsed


AGENT_REPAIR_JSON_INSTRUCTIONS = """
Respond with ONLY one JSON object, no prose and no markdown fences, matching:
{"summary": "<one line>", "changes": [{"path": "<relative path>", "content": "<complete replacement file content>", "reason": "<one line>"}]}
Do not edit, create, or run anything yourself; the JSON response is the only output.
"""


def extract_repair_json(text: str) -> dict[str, object] | None:
    """Returns the last repair-shaped JSON object found in text, or None.

    Agent CLIs surround the final message with progress noise on stdout (codex on Windows
    even interleaves process-cleanup lines), so this scans every candidate object instead
    of expecting the whole output to be JSON.
    """
    decoder = json.JSONDecoder()
    candidate: dict[str, object] | None = None
    index = text.find("{")
    while index != -1:
        try:
            parsed, end = decoder.raw_decode(text, index)
        except ValueError:
            index = text.find("{", index + 1)
            continue
        if isinstance(parsed, dict) and "summary" in parsed and "changes" in parsed:
            candidate = parsed
            index = text.find("{", end)
        else:
            index = text.find("{", index + 1)
    return candidate


def detect_agent_cli(selection: str) -> tuple[str, str] | None:
    """Returns (cli name, executable path) for the selected or first detected agent CLI."""
    if selection == "none":
        return None
    names = AGENT_CLI_COMMANDS if selection == "auto" else (selection,)
    for name in names:
        executable = shutil.which(name)
        if executable:
            return name, executable
    return None


class AgentCliRepairClient:
    """Compile-repair client that shells out to a local agent CLI in print mode.

    Speaks the same request_repair contract as OpenAIRepairClient; the prompt goes to the
    agent's stdin and the JSON proposal is recovered from stdout, so a misbehaving CLI can
    only ever skip a repair attempt, never corrupt the transaction.
    """

    def __init__(
        self,
        cli_name: str,
        executable: str,
        timeout_seconds: int = AGENT_CLI_TIMEOUT_SECONDS,
    ) -> None:
        if cli_name not in AGENT_CLI_COMMANDS:
            raise ValueError(f"Unsupported agent CLI: {cli_name}")
        self._cli_name = cli_name
        self._executable = executable
        self._timeout_seconds = timeout_seconds

    def _command(self) -> list[str]:
        if self._cli_name == "claude":
            return [self._executable, "-p"]
        return [self._executable, "exec", "-"]

    def request_repair(
        self,
        compile_output: str,
        files: Mapping[str, str],
        shaft_version: str,
        modules: Sequence[str],
    ) -> dict[str, object]:
        """Ask the agent CLI for structured full-file replacements."""
        prompt = (
            build_repair_prompt(compile_output, files, shaft_version, modules)
            + AGENT_REPAIR_JSON_INSTRUCTIONS
        )
        try:
            completed = subprocess.run(
                self._command(),
                input=prompt,
                capture_output=True,
                text=True,
                encoding="utf-8",
                errors="replace",
                timeout=self._timeout_seconds,
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise UpgradeError(
                f"{self._cli_name} CLI invocation failed: {redact_secrets(str(exc))}"
            ) from exc
        if completed.returncode != 0:
            raise UpgradeError(
                f"{self._cli_name} CLI exited with {completed.returncode}: "
                f"{redact_secrets(completed.stderr or completed.stdout)[:1_000]}"
            )
        parsed = extract_repair_json(completed.stdout)
        if parsed is None:
            raise UpgradeError(
                f"{self._cli_name} CLI output did not contain a repair JSON object."
            )
        validate_repair_response(parsed)
        return parsed


def log(message: str) -> None:
    """Print a secret-redacted progress message."""
    print(redact_secrets(message), flush=True)


def redact_secrets(text: str) -> str:
    """Redact common credentials without exposing their values."""
    redacted = text or ""
    for pattern, replacement in SECRET_PATTERNS:
        redacted = pattern.sub(replacement, redacted)
    return redacted


def atomic_write(path: Path, content: bytes) -> None:
    """Write bytes through a temporary sibling and atomic replace."""
    path.parent.mkdir(parents=True, exist_ok=True)
    handle, temporary_name = tempfile.mkstemp(prefix=f".{path.name}.", dir=path.parent)
    temporary_path = Path(temporary_name)
    try:
        with os.fdopen(handle, "wb") as stream:
            stream.write(content)
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary_path, path)
    finally:
        if temporary_path.exists():
            temporary_path.unlink()


def is_ignored(path: Path, root: Path) -> bool:
    """Return whether a path lives under a generated or private directory."""
    try:
        relative = path.resolve().relative_to(root.resolve())
    except ValueError:
        return True
    return any(part in IGNORED_DIRECTORIES for part in relative.parts)


def discover_poms(project_root: Path) -> tuple[Path, ...]:
    """Find Maven POMs while excluding generated directories."""
    return tuple(
        sorted(
            (
                path.resolve()
                for path in project_root.rglob("pom.xml")
                if not is_ignored(path, project_root)
            ),
            key=lambda path: (len(path.relative_to(project_root.resolve()).parts), str(path)),
        )
    )


def iter_scan_files(project_root: Path) -> Iterable[Path]:
    """Yield supported text files without entering generated directories."""
    for path in project_root.rglob("*"):
        if not path.is_file() or is_ignored(path, project_root):
            continue
        if path.name.startswith(".env") or path.suffix.lower() not in TEXT_SCAN_SUFFIXES:
            continue
        yield path


def read_text(path: Path, max_chars: int = 1_000_000) -> str:
    """Read a bounded UTF-8-compatible text file."""
    data = path.read_bytes()
    if len(data) > max_chars * 4:
        return ""
    return data.decode("utf-8", errors="replace")[:max_chars]


def dependency_coordinates(pom: Path) -> set[str]:
    """Return dependency coordinates declared anywhere in one POM."""
    try:
        root = parse_xml(pom.read_bytes())
    except ET.ParseError as exc:
        raise UpgradeError(f"Cannot parse Maven POM {pom}: {exc}") from exc
    coordinates: set[str] = set()
    for dependency in elements_named(root, "dependency"):
        group = child_text(dependency, "groupId")
        artifact = child_text(dependency, "artifactId")
        if group and artifact:
            coordinates.add(f"{group}:{artifact}")
    return coordinates


def coordinates_have_supported_stack(coordinates: set[str]) -> bool:
    """Return whether dependency coordinates contain a supported automation stack."""
    return (
        any(coordinate.startswith("io.cucumber:") for coordinate in coordinates)
        or any(coordinate.startswith("org.seleniumhq.selenium:") for coordinate in coordinates)
        or "io.appium:java-client" in coordinates
        or any(coordinate.startswith("io.rest-assured:") for coordinate in coordinates)
    )


def coordinates_have_supported_runner(coordinates: set[str]) -> bool:
    """Return whether dependency coordinates contain a supported test runner."""
    return any(
        coordinate.startswith("io.cucumber:")
        or coordinate == "org.testng:testng"
        or coordinate.startswith("org.junit:")
        or coordinate.startswith("org.junit.jupiter:")
        or coordinate.startswith("org.junit.platform:")
        or coordinate == "junit:junit"
        for coordinate in coordinates
    )


def detect_markers(project_root: Path, poms: Sequence[Path]) -> tuple[set[str], set[str], str]:
    """Detect supported native stacks and test runners from POMs and Java imports."""
    pom_text = "\n".join(read_text(pom) for pom in poms)
    coordinate_text = "\n".join(
        coordinate
        for pom in poms
        for coordinate in sorted(dependency_coordinates(pom))
    )
    java_text = "\n".join(
        read_text(path, max_chars=250_000)
        for path in iter_scan_files(project_root)
        if path.suffix.lower() == ".java"
    )
    searchable = f"{pom_text}\n{coordinate_text}\n{java_text}"
    stacks = {
        name
        for name, markers in SUPPORTED_STACK_MARKERS.items()
        if any(marker in searchable for marker in markers)
    }
    runners = {
        name
        for name, markers in SUPPORTED_RUNNER_MARKERS.items()
        if any(marker in searchable for marker in markers)
    }
    return stacks, runners, searchable


def scan_optional_modules(project_root: Path) -> dict[str, tuple[str, ...]]:
    """Infer optional modular SHAFT dependencies and retain auditable evidence."""
    evidence: dict[str, list[str]] = {module: [] for module in OPTIONAL_MODULES}
    for path in iter_scan_files(project_root):
        text = read_text(path)
        if not text:
            continue
        if path.name == "pom.xml":
            text = f"{text}\n" + "\n".join(sorted(dependency_coordinates(path)))
        relative = path.relative_to(project_root).as_posix()
        for module, patterns in OPTIONAL_PATTERNS.items():
            for reason, pattern in patterns:
                if pattern.search(text):
                    item = f"{relative}: {reason}"
                    if item not in evidence[module]:
                        evidence[module].append(item)
    return {module: tuple(items) for module, items in evidence.items()}


def allure_major(version: str) -> str:
    """Return the leading numeric major segment of a Maven version."""
    match = re.match(r"(\d+)", (version or "").strip())
    return match.group(1) if match else ""


def collect_allure_adapters_from_root(root: ET.Element) -> tuple[tuple[str, str], ...]:
    """Return direct io.qameta.allure adapter declarations as (artifact, version)."""
    dependencies = direct_child(root, "dependencies")
    if dependencies is None:
        return ()
    found: list[tuple[str, str]] = []
    for dependency in dependencies:
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group != ALLURE_GROUP or artifact not in ALLURE_ADAPTER_ARTIFACTS:
            continue
        found.append((artifact, child_text(dependency, "version")))
    return tuple(found)


def collect_allure_adapters(poms: Sequence[Path]) -> tuple[tuple[str, str], ...]:
    """Scan candidate POMs for direct Allure adapter dependencies."""
    adapters: list[tuple[str, str]] = []
    seen: set[tuple[str, str]] = set()
    for pom in poms:
        try:
            root = parse_xml(pom.read_bytes())
        except ET.ParseError:
            continue
        for item in collect_allure_adapters_from_root(root):
            if item not in seen:
                seen.add(item)
                adapters.append(item)
    return tuple(adapters)


def project_uses_allure2_runtime_api(project_root: Path) -> bool:
    """Return whether Java sources call Allure 2 runtime APIs removed in 3.x."""
    for path in iter_scan_files(project_root):
        if path.suffix.lower() != ".java":
            continue
        text = read_text(path, max_chars=250_000)
        if any(marker in text for marker in ALLURE2_RUNTIME_API_MARKERS):
            return True
    return False


def build_allure_plan(
    project_root: Path,
    poms: Sequence[Path],
) -> AllurePlan:
    """Decide Allure align-vs-keep for basic mode and produce plan notes."""
    adapters = collect_allure_adapters(poms)
    if not adapters:
        return AllurePlan((), "none", "", ())

    versions = [version for _, version in adapters if version]
    labels = ", ".join(
        f"{artifact}:{version}" if version else artifact for artifact, version in adapters
    )
    if not versions:
        note = (
            f"Allure adapters found ({labels}) without pinned versions; "
            f"SHAFT Engine manages Allure {SHAFT_ALLURE_BOM_VERSION}."
        )
        return AllurePlan(adapters, "none", SHAFT_ALLURE_BOM_VERSION, (note,))

    project_version = versions[0]
    project_major = allure_major(project_version)
    shaft_major = allure_major(SHAFT_ALLURE_BOM_VERSION)
    if project_major == shaft_major:
        note = (
            f"Allure adapters found ({labels}); already on SHAFT Allure "
            f"{SHAFT_ALLURE_BOM_VERSION} line — no adapter rewrite."
        )
        return AllurePlan(adapters, "none", SHAFT_ALLURE_BOM_VERSION, (note,))

    uses_v2_api = project_uses_allure2_runtime_api(project_root)
    if uses_v2_api:
        note = (
            f"Allure adapters found ({labels}); keeping project Allure line "
            f"{project_version} and pinning {ALLURE_COMMONS_ARTIFACT} so SHAFT's "
            f"Allure {SHAFT_ALLURE_BOM_VERSION} transitive does not mix majors. "
            f"Allure 2/3 API differences may still apply at runtime."
        )
        return AllurePlan(adapters, "keep", project_version, (note,))

    note = (
        f"Allure adapters found ({labels}); aligning adapters to SHAFT Allure "
        f"{SHAFT_ALLURE_BOM_VERSION} line."
    )
    return AllurePlan(adapters, "align", SHAFT_ALLURE_BOM_VERSION, (note,))


def set_dependency_version(dependency: ET.Element, namespace: str, version: str) -> None:
    """Set or replace the <version> child on a dependency element."""
    existing = direct_child(dependency, "version")
    if existing is None:
        add_text_child(dependency, namespace, "version", version)
    else:
        existing.text = version


def ensure_direct_dependency(
    container: ET.Element,
    namespace: str,
    group_id: str,
    artifact_id: str,
    version: str,
    scope: str | None = None,
) -> None:
    """Ensure a direct dependency exists with the requested version."""
    for dependency in container:
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group == group_id and artifact == artifact_id:
            set_dependency_version(dependency, namespace, version)
            return
    dependency = ET.SubElement(container, qualified(namespace, "dependency"))
    add_text_child(dependency, namespace, "groupId", group_id)
    add_text_child(dependency, namespace, "artifactId", artifact_id)
    add_text_child(dependency, namespace, "version", version)
    if scope:
        add_text_child(dependency, namespace, "scope", scope)


def apply_allure_plan_to_pom(
    root: ET.Element,
    namespace: str,
    allure_plan: AllurePlan,
) -> None:
    """Rewrite Allure adapter/commons declarations per the Allure plan."""
    if allure_plan.action not in {"align", "keep"}:
        return
    dependencies = ensure_project_child(root, namespace, "dependencies")
    if allure_plan.action == "align":
        for dependency in dependencies:
            if local_name(dependency.tag) != "dependency":
                continue
            group, artifact = dependency_coordinate(dependency)
            if group == ALLURE_GROUP and artifact in ALLURE_ADAPTER_ARTIFACTS:
                set_dependency_version(dependency, namespace, allure_plan.target_version)
        return

    # keep: retain adapter versions and pin commons to the project Allure line
    template_scope = None
    for dependency in dependencies:
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group == ALLURE_GROUP and artifact in ALLURE_ADAPTER_ARTIFACTS:
            scope = child_text(dependency, "scope")
            if scope:
                template_scope = scope
            version = child_text(dependency, "version")
            if not version:
                set_dependency_version(dependency, namespace, allure_plan.target_version)
    ensure_direct_dependency(
        dependencies,
        namespace,
        ALLURE_GROUP,
        ALLURE_COMMONS_ARTIFACT,
        allure_plan.target_version,
        scope=template_scope or "test",
    )


def analyze_project(project_root: Path) -> ProjectAnalysis:
    """Analyze a Maven project and choose POMs that should receive SHAFT."""
    project_root = project_root.resolve()
    if not project_root.exists() or not project_root.is_dir():
        raise UpgradeError(f"Project directory does not exist: {project_root}")
    all_poms = discover_poms(project_root)
    if not all_poms:
        raise UpgradeError(f"No pom.xml was found under {project_root}.")

    pom_coordinates = {pom: dependency_coordinates(pom) for pom in all_poms}
    legacy_project = any(
        f"{SHAFT_GROUP}:{LEGACY_ARTIFACT}" in coordinates
        for coordinates in pom_coordinates.values()
    )
    existing_modular_project = any(
        any(f"{SHAFT_GROUP}:{artifact}" in coordinates for artifact in {ENGINE_ARTIFACT, BOM_ARTIFACT, *OPTIONAL_MODULES})
        for coordinates in pom_coordinates.values()
    )
    stacks, runners, _ = detect_markers(project_root, all_poms)

    candidate_poms = [
        pom
        for pom, coordinates in pom_coordinates.items()
        if any(
            f"{SHAFT_GROUP}:{artifact}" in coordinates
            for artifact in SHAFT_ARTIFACTS
        )
        or (
            coordinates_have_supported_stack(coordinates)
            and (coordinates_have_supported_runner(coordinates) or runners)
        )
    ]

    if not candidate_poms and (legacy_project or existing_modular_project):
        candidate_poms = [all_poms[0]]
    if not candidate_poms and stacks and runners:
        root_pom = project_root / "pom.xml"
        candidate_poms = [root_pom.resolve() if root_pom.exists() else all_poms[0]]
    if not candidate_poms:
        raise UpgradeError(
            "This project is not a supported legacy/modular SHAFT project and no "
            "Cucumber, Selenium, Appium, or REST Assured project using "
            "TestNG/JUnit/Cucumber was detected."
        )

    optional_evidence = (
        scan_optional_modules(project_root)
        if legacy_project or existing_modular_project
        else {module: () for module in OPTIONAL_MODULES}
    )
    if existing_modular_project and not legacy_project:
        for pom, coordinates in pom_coordinates.items():
            for module in OPTIONAL_MODULES:
                if f"{SHAFT_GROUP}:{module}" in coordinates:
                    existing = list(optional_evidence[module])
                    evidence = f"{pom.relative_to(project_root).as_posix()}: existing module declaration"
                    if evidence not in existing:
                        existing.append(evidence)
                    optional_evidence[module] = tuple(existing)

    candidate = tuple(dict.fromkeys(candidate_poms))
    allure_plan = build_allure_plan(project_root, candidate or all_poms)
    return ProjectAnalysis(
        project_root=project_root,
        all_poms=all_poms,
        candidate_poms=candidate,
        legacy_project=legacy_project,
        existing_modular_project=existing_modular_project,
        stacks=tuple(sorted(stacks)),
        runners=tuple(sorted(runners)),
        optional_evidence=optional_evidence,
        allure_plan=allure_plan,
    )


def parse_xml(content: bytes) -> ET.Element:
    """Parse XML while preserving comments."""
    parser = ET.XMLParser(target=ET.TreeBuilder(insert_comments=True))
    return ET.fromstring(content, parser=parser)


def local_name(tag: object) -> str:
    """Return an XML local name, including safe handling for comments."""
    if not isinstance(tag, str):
        return ""
    return tag.rsplit("}", 1)[-1]


def namespace_uri(root: ET.Element) -> str:
    """Return the namespace URI used by an XML root."""
    if isinstance(root.tag, str) and root.tag.startswith("{"):
        return root.tag[1:].split("}", 1)[0]
    return ""


def qualified(namespace: str, name: str) -> str:
    """Build a qualified XML name."""
    return f"{{{namespace}}}{name}" if namespace else name


def direct_child(parent: ET.Element, name: str) -> ET.Element | None:
    """Return a direct child by local name."""
    return next((child for child in parent if local_name(child.tag) == name), None)


def child_text(parent: ET.Element, name: str) -> str:
    """Return stripped text for a direct child."""
    child = direct_child(parent, name)
    return (child.text or "").strip() if child is not None else ""


def set_text_child(parent: ET.Element, namespace: str, name: str, value: str) -> ET.Element:
    """Create or replace one direct text child."""
    child = direct_child(parent, name)
    if child is None:
        child = ET.SubElement(parent, qualified(namespace, name))
    child.text = value
    return child


def elements_named(root: ET.Element, name: str) -> Iterable[ET.Element]:
    """Yield descendants by local name."""
    return (element for element in root.iter() if local_name(element.tag) == name)


def project_insert_index(root: ET.Element, name: str) -> int:
    """Choose a conventional insertion point for a top-level Maven element."""
    order = [
        "modelVersion",
        "parent",
        "groupId",
        "artifactId",
        "version",
        "packaging",
        "name",
        "description",
        "url",
        "properties",
        "dependencyManagement",
        "dependencies",
        "build",
        "profiles",
    ]
    target_order = order.index(name) if name in order else len(order)
    for index, child in enumerate(root):
        child_name = local_name(child.tag)
        child_order = order.index(child_name) if child_name in order else len(order)
        if child_order > target_order:
            return index
    return len(root)


def ensure_project_child(root: ET.Element, namespace: str, name: str) -> ET.Element:
    """Return or create a conventional top-level Maven element."""
    existing = direct_child(root, name)
    if existing is not None:
        return existing
    element = ET.Element(qualified(namespace, name))
    root.insert(project_insert_index(root, name), element)
    return element


def add_text_child(parent: ET.Element, namespace: str, name: str, value: str) -> ET.Element:
    """Append one text child."""
    child = ET.SubElement(parent, qualified(namespace, name))
    child.text = value
    return child


def dependency_coordinate(dependency: ET.Element) -> tuple[str, str]:
    """Return group/artifact for a dependency element."""
    return child_text(dependency, "groupId"), child_text(dependency, "artifactId")


def dependency_template(root: ET.Element) -> ET.Element | None:
    """Find an existing SHAFT dependency whose scope/exclusions should be retained."""
    dependencies = direct_child(root, "dependencies")
    if dependencies is None:
        return None
    for dependency in dependencies:
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group == SHAFT_GROUP and artifact in SHAFT_ARTIFACTS and artifact != BOM_ARTIFACT:
            return dependency
    return None


def remove_shaft_dependencies(container: ET.Element | None) -> None:
    """Remove SHAFT runtime dependencies from a dependency container."""
    if container is None:
        return
    for dependency in list(container):
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group == SHAFT_GROUP and artifact in SHAFT_ARTIFACTS:
            container.remove(dependency)


def ensure_android_json_exclusion(dependency: ET.Element, namespace: str) -> None:
    """Exclude the legacy Android JSON artifact from a dependency."""
    exclusions = direct_child(dependency, "exclusions")
    if exclusions is not None:
        for exclusion in exclusions:
            if local_name(exclusion.tag) != "exclusion":
                continue
            group, artifact = dependency_coordinate(exclusion)
            if group == ANDROID_JSON_GROUP and artifact == ANDROID_JSON_ARTIFACT:
                return
    else:
        exclusions = ET.SubElement(dependency, qualified(namespace, "exclusions"))

    exclusion = ET.SubElement(exclusions, qualified(namespace, "exclusion"))
    add_text_child(exclusion, namespace, "groupId", ANDROID_JSON_GROUP)
    add_text_child(exclusion, namespace, "artifactId", ANDROID_JSON_ARTIFACT)


def remove_json_runtime_conflicts(container: ET.Element | None, namespace: str) -> None:
    """Remove org.json shadowing dependencies from a dependency container."""
    if container is None:
        return
    for dependency in list(container):
        if local_name(dependency.tag) != "dependency":
            continue
        group, artifact = dependency_coordinate(dependency)
        if group == ANDROID_JSON_GROUP and artifact == ANDROID_JSON_ARTIFACT:
            container.remove(dependency)
        elif group == JSONASSERT_GROUP and artifact == JSONASSERT_ARTIFACT:
            ensure_android_json_exclusion(dependency, namespace)


def remove_shaft_provided_dependencies(container: ET.Element | None) -> None:
    """Remove direct dependencies already supplied by shaft-engine."""
    if container is None:
        return
    for dependency in list(container):
        if local_name(dependency.tag) != "dependency":
            continue
        if dependency_coordinate(dependency) in SHAFT_PROVIDED_DEPENDENCIES:
            container.remove(dependency)


def copy_dependency_metadata(
    destination: ET.Element,
    template: ET.Element | None,
    namespace: str,
) -> None:
    """Copy scope/optional/exclusions metadata without carrying an old version."""
    if template is None:
        return
    allowed = {"type", "classifier", "scope", "optional", "exclusions"}
    for child in template:
        if local_name(child.tag) in allowed:
            destination.append(copy.deepcopy(child))


def create_dependency(
    namespace: str,
    artifact: str,
    template: ET.Element | None = None,
    version: str | None = None,
    dependency_type: str | None = None,
    scope: str | None = None,
) -> ET.Element:
    """Create one SHAFT dependency."""
    dependency = ET.Element(qualified(namespace, "dependency"))
    add_text_child(dependency, namespace, "groupId", SHAFT_GROUP)
    add_text_child(dependency, namespace, "artifactId", artifact)
    if version:
        add_text_child(dependency, namespace, "version", version)
    if dependency_type:
        add_text_child(dependency, namespace, "type", dependency_type)
    if scope:
        add_text_child(dependency, namespace, "scope", scope)
    if not any((dependency_type, scope)):
        copy_dependency_metadata(dependency, template, namespace)
    return dependency


def create_external_dependency(
    namespace: str,
    group: str,
    artifact: str,
    version: str | None = None,
) -> ET.Element:
    """Create one non-SHAFT dependency."""
    dependency = ET.Element(qualified(namespace, "dependency"))
    add_text_child(dependency, namespace, "groupId", group)
    add_text_child(dependency, namespace, "artifactId", artifact)
    if version:
        add_text_child(dependency, namespace, "version", version)
    return dependency


def ensure_dependency(
    dependencies: ET.Element,
    namespace: str,
    group: str,
    artifact: str,
    version: str | None = None,
) -> ET.Element:
    """Ensure a dependency coordinate exists, updating its version when supplied."""
    for dependency in dependencies:
        if local_name(dependency.tag) != "dependency":
            continue
        if dependency_coordinate(dependency) == (group, artifact):
            if version:
                set_text_child(dependency, namespace, "version", version)
            return dependency
    dependency = create_external_dependency(namespace, group, artifact, version)
    dependencies.append(dependency)
    return dependency


def set_shaft_version_property(root: ET.Element, namespace: str, version: str) -> None:
    """Create or update the canonical SHAFT version property."""
    properties = ensure_project_child(root, namespace, "properties")
    legacy_property = direct_child(properties, "shaft_engine.version")
    if legacy_property is not None:
        properties.remove(legacy_property)
    set_text_child(properties, namespace, "shaft.version", version)


def numeric_version_key(version: str) -> tuple[int, ...] | None:
    """Return the leading numeric components of a version, or None when it has none."""
    match = re.match(r"\d+(?:\.\d+)*", version.strip())
    if match is None:
        return None
    return tuple(int(part) for part in match.group(0).split("."))


def is_at_least_version(actual: str, minimum: str) -> bool:
    """Return whether a numeric version is the same as or newer than the minimum."""
    actual_key = numeric_version_key(actual)
    minimum_key = numeric_version_key(minimum)
    if actual_key is None or minimum_key is None:
        return actual.strip() == minimum.strip()
    width = max(len(actual_key), len(minimum_key))
    return actual_key + (0,) * (width - len(actual_key)) >= minimum_key + (0,) * (width - len(minimum_key))


def ensure_min_version_property(properties: ET.Element, namespace: str, name: str, minimum: str) -> None:
    """Set a version property unless the project already pins the same or a newer version."""
    if is_at_least_version(child_text(properties, name), minimum):
        return
    set_text_child(properties, namespace, name, minimum)


def set_generator_properties(root: ET.Element, namespace: str, version: str, runner: str) -> None:
    """Add generated-project execution properties required for Allure AspectJ steps."""
    set_shaft_version_property(root, namespace, version)
    properties = ensure_project_child(root, namespace, "properties")
    ensure_min_version_property(properties, namespace, "aspectjweaver.version", GENERATOR_ASPECTJ_VERSION)
    if runner == "testng":
        ensure_min_version_property(
            properties, namespace, "surefire-testng.version", GENERATOR_SUREFIRE_TESTNG_VERSION
        )
    ensure_min_version_property(
        properties, namespace, "maven-surefire-plugin.version", GENERATOR_SUREFIRE_PLUGIN_VERSION
    )
    set_text_child(properties, namespace, "surefireArgLine", DEFAULT_SUREFIRE_ARG_LINE)


def infer_runner_from_pom(root: ET.Element) -> str:
    """Infer the generated-project runner profile from POM dependencies."""
    coordinates = {
        dependency_coordinate(dependency)
        for dependency in elements_named(root, "dependency")
    }
    if ("org.testng", "testng") in coordinates or ("io.cucumber", "cucumber-testng") in coordinates:
        return "testng"
    if any(group == "org.junit.jupiter" or group == "org.junit.platform" or group == "junit" for group, _ in coordinates):
        return "junit"
    if any(group == "io.cucumber" for group, _ in coordinates):
        return "testng"
    return "testng"


def preferred_runner(runners: Sequence[str]) -> str:
    """Choose the generated-project execution profile for detected runners."""
    if "testng" in runners or "cucumber" in runners:
        return "testng"
    if "junit" in runners:
        return "junit"
    return "testng"


def ensure_generator_dependency_set(dependencies: ET.Element, namespace: str, runner: str) -> None:
    """Add generated-project runtime dependencies while preserving user extras."""
    ensure_dependency(dependencies, namespace, ASPECTJ_GROUP, ASPECTJ_ARTIFACT, "${aspectjweaver.version}")
    if runner == "testng":
        ensure_dependency(dependencies, namespace, SUREFIRE_GROUP, SUREFIRE_TESTNG_ARTIFACT, "${surefire-testng.version}")


def create_plugin(namespace: str, artifact: str, version_property: str) -> ET.Element:
    """Create a Maven plugin shell."""
    plugin = ET.Element(qualified(namespace, "plugin"))
    add_text_child(plugin, namespace, "groupId", MAVEN_PLUGINS_GROUP)
    add_text_child(plugin, namespace, "artifactId", artifact)
    add_text_child(plugin, namespace, "version", version_property)
    return plugin


def append_plugin_dependency(
    dependencies: ET.Element,
    namespace: str,
    group: str,
    artifact: str,
    version: str,
) -> None:
    """Append one plugin dependency."""
    dependency = ET.SubElement(dependencies, qualified(namespace, "dependency"))
    add_text_child(dependency, namespace, "groupId", group)
    add_text_child(dependency, namespace, "artifactId", artifact)
    add_text_child(dependency, namespace, "version", version)


def create_property(namespace: str, name: str, value: str) -> ET.Element:
    """Create one Surefire property element."""
    prop = ET.Element(qualified(namespace, "property"))
    add_text_child(prop, namespace, "name", name)
    add_text_child(prop, namespace, "value", value)
    return prop


def create_surefire_profile(namespace: str, runner: str) -> ET.Element:
    """Create the generated-project Surefire profile with AspectJ weaving."""
    profile = ET.Element(qualified(namespace, "profile"))
    add_text_child(profile, namespace, "id", runner)
    activation = ET.SubElement(profile, qualified(namespace, "activation"))
    add_text_child(activation, namespace, "activeByDefault", "true")

    build = ET.SubElement(profile, qualified(namespace, "build"))
    plugins = ET.SubElement(build, qualified(namespace, "plugins"))
    surefire = create_plugin(namespace, MAVEN_SUREFIRE_PLUGIN, "${maven-surefire-plugin.version}")
    dependencies = ET.SubElement(surefire, qualified(namespace, "dependencies"))
    append_plugin_dependency(dependencies, namespace, ASPECTJ_GROUP, ASPECTJ_ARTIFACT, "${aspectjweaver.version}")
    if runner == "testng":
        append_plugin_dependency(dependencies, namespace, SUREFIRE_GROUP, SUREFIRE_TESTNG_ARTIFACT, "${surefire-testng.version}")

    configuration = ET.SubElement(surefire, qualified(namespace, "configuration"))
    add_text_child(configuration, namespace, "encoding", "UTF-8")
    add_text_child(configuration, namespace, "useManifestOnlyJar", "true")
    system_properties = ET.SubElement(configuration, qualified(namespace, "systemPropertyVariables"))
    if runner == "testng":
        add_text_child(system_properties, namespace, "testng.dtd.http", "true")
    add_text_child(system_properties, namespace, "jacoco-agent.destfile", "target/jacoco.exec")
    add_text_child(configuration, namespace, "testFailureIgnore", "true")
    add_text_child(configuration, namespace, "failIfNoSpecifiedTests", "false")
    add_text_child(configuration, namespace, "failIfNoTests", "false")
    add_text_child(configuration, namespace, "trimStackTrace", "false")
    add_text_child(configuration, namespace, "useFile", "false")
    arg_line = ET.SubElement(configuration, qualified(namespace, "argLine"))
    arg_line.text = (
        '\n                                ${surefireArgLine}\n'
        '                                -javaagent:"${settings.localRepository}/org/aspectj/aspectjweaver/'
        '${aspectjweaver.version}/aspectjweaver-${aspectjweaver.version}.jar"\n'
        '                            '
    )
    properties = ET.SubElement(configuration, qualified(namespace, "properties"))
    if runner == "testng":
        properties.append(create_property(namespace, "configfailurepolicy", "continue"))
    listener = "com.shaft.listeners.TestNGListener" if runner == "testng" else "com.shaft.listeners.JunitListener"
    properties.append(create_property(namespace, "listener", listener))
    if runner == "testng":
        properties.append(
            create_property(
                namespace,
                "reporter",
                "org.testng.reporters.XMLReporter:generateTestResultAttributes=true,generateGroupsAttribute=true",
            )
        )
    plugins.append(surefire)
    return profile


def ensure_generator_profile(root: ET.Element, namespace: str, runner: str) -> None:
    """Add the generated-project Surefire profile, preserving user activation and sibling plugins."""
    profiles = ensure_project_child(root, namespace, "profiles")
    existing = None
    for profile in list(profiles):
        if local_name(profile.tag) != "profile" or child_text(profile, "id") not in {"testng", "junit"}:
            continue
        if existing is None and child_text(profile, "id") == runner:
            existing = profile
        else:
            profiles.remove(profile)
    generated = create_surefire_profile(namespace, runner)
    if existing is None:
        profiles.append(generated)
        return
    if direct_child(existing, "activation") is None:
        id_elem = direct_child(existing, "id")
        insert_at = list(existing).index(id_elem) + 1 if id_elem is not None else 0
        activation = direct_child(generated, "activation")
        if activation is not None:
            existing.insert(insert_at, activation)
    build = direct_child(existing, "build")
    if build is None:
        build = ET.SubElement(existing, qualified(namespace, "build"))
    plugins = direct_child(build, "plugins")
    if plugins is None:
        plugins = ET.SubElement(build, qualified(namespace, "plugins"))
    generated_surefire = direct_child(direct_child(direct_child(generated, "build"), "plugins"), "plugin")
    for index, plugin in enumerate(list(plugins)):
        if local_name(plugin.tag) == "plugin" and child_text(plugin, "artifactId") == MAVEN_SUREFIRE_PLUGIN:
            plugins.remove(plugin)
            plugins.insert(index, generated_surefire)
            return
    plugins.append(generated_surefire)



def transform_pom_bytes(
    original: bytes,
    version: str,
    optional_modules: Sequence[str],
    runner: str | None = None,
    allure_plan: AllurePlan | None = None,
) -> bytes:
    """Return a POM with the modular SHAFT BOM and selected dependencies."""
    try:
        root = parse_xml(original)
    except ET.ParseError as exc:
        raise UpgradeError(f"Cannot parse pom.xml: {exc}") from exc
    namespace = namespace_uri(root)
    if namespace:
        ET.register_namespace("", namespace)
        ET.register_namespace("xsi", XSI_NAMESPACE)

    template = dependency_template(root)
    runner = runner or infer_runner_from_pom(root)
    set_generator_properties(root, namespace, version, runner)

    dependency_management = ensure_project_child(root, namespace, "dependencyManagement")
    managed_dependencies = direct_child(dependency_management, "dependencies")
    if managed_dependencies is None:
        managed_dependencies = ET.SubElement(
            dependency_management,
            qualified(namespace, "dependencies"),
        )
    remove_shaft_dependencies(managed_dependencies)
    remove_json_runtime_conflicts(managed_dependencies, namespace)
    managed_dependencies.append(
        create_dependency(
            namespace,
            BOM_ARTIFACT,
            version="${shaft.version}",
            dependency_type="pom",
            scope="import",
        )
    )

    dependencies = ensure_project_child(root, namespace, "dependencies")
    remove_shaft_dependencies(dependencies)
    remove_json_runtime_conflicts(dependencies, namespace)
    remove_shaft_provided_dependencies(dependencies)
    dependencies.append(create_dependency(namespace, ENGINE_ARTIFACT, template=template))
    for module in OPTIONAL_MODULES:
        if module in optional_modules:
            dependencies.append(create_dependency(namespace, module, template=template))
    ensure_generator_dependency_set(dependencies, namespace, runner)
    ensure_generator_profile(root, namespace, runner)
    if allure_plan is not None:
        apply_allure_plan_to_pom(root, namespace, allure_plan)

    ET.indent(root, space="    ")
    xml_declaration = original.lstrip().startswith(b"<?xml")
    rendered = ET.tostring(
        root,
        encoding="utf-8",
        xml_declaration=xml_declaration,
        short_empty_elements=True,
    )
    return rendered.rstrip() + b"\n"


def shaft_dependency_state(pom: Path) -> tuple[str, set[str], str]:
    """Return version property, direct SHAFT dependencies, and managed BOM version."""
    root = parse_xml(pom.read_bytes())
    properties = direct_child(root, "properties")
    version = child_text(properties, "shaft.version") if properties is not None else ""
    dependencies = direct_child(root, "dependencies")
    direct_artifacts: set[str] = set()
    if dependencies is not None:
        for dependency in dependencies:
            group, artifact = dependency_coordinate(dependency)
            if group == SHAFT_GROUP:
                direct_artifacts.add(artifact)
    managed_version = ""
    dependency_management = direct_child(root, "dependencyManagement")
    managed = direct_child(dependency_management, "dependencies") if dependency_management is not None else None
    if managed is not None:
        for dependency in managed:
            group, artifact = dependency_coordinate(dependency)
            if group == SHAFT_GROUP and artifact == BOM_ARTIFACT:
                managed_version = child_text(dependency, "version")
                break
    return version, direct_artifacts, managed_version


def has_generator_execution_profile(root: ET.Element) -> bool:
    """Return whether the POM contains the generated AspectJ Surefire profile."""
    properties = direct_child(root, "properties")
    if properties is None:
        return False
    if not is_at_least_version(child_text(properties, "aspectjweaver.version"), GENERATOR_ASPECTJ_VERSION):
        return False
    if not is_at_least_version(
        child_text(properties, "maven-surefire-plugin.version"), GENERATOR_SUREFIRE_PLUGIN_VERSION
    ):
        return False
    if direct_child(properties, "surefireArgLine") is None:
        return False

    dependencies = direct_child(root, "dependencies")
    dependency_coordinates = {
        dependency_coordinate(dependency)
        for dependency in dependencies
        if local_name(dependency.tag) == "dependency"
    } if dependencies is not None else set()
    if (ASPECTJ_GROUP, ASPECTJ_ARTIFACT) not in dependency_coordinates:
        return False

    profiles = direct_child(root, "profiles")
    if profiles is None:
        return False
    for profile in profiles:
        if local_name(profile.tag) != "profile" or child_text(profile, "id") not in {"testng", "junit"}:
            continue
        for plugin in elements_named(profile, "plugin"):
            if child_text(plugin, "artifactId") != MAVEN_SUREFIRE_PLUGIN:
                continue
            configuration = direct_child(plugin, "configuration")
            if configuration is None:
                continue
            arg_line = child_text(configuration, "argLine")
            if "${surefireArgLine}" in arg_line and "aspectjweaver" in arg_line and "-javaagent:" in arg_line:
                return True
    return False


def validate_upgraded_poms(
    poms: Sequence[Path],
    version: str,
    optional_modules: Sequence[str],
) -> None:
    """Enforce the modular SHAFT dependency contract after every repair."""
    expected = {ENGINE_ARTIFACT, *optional_modules}
    for pom in poms:
        actual_version, artifacts, managed_version = shaft_dependency_state(pom)
        if actual_version != version:
            raise UpgradeError(f"{pom}: <shaft.version> must remain {version}.")
        if LEGACY_ARTIFACT in artifacts or not expected.issubset(artifacts):
            raise UpgradeError(
                f"{pom}: modular SHAFT dependencies were removed or the legacy coordinate returned."
            )
        if managed_version != "${shaft.version}":
            raise UpgradeError(f"{pom}: shaft-bom import must use ${{shaft.version}}.")
        root = parse_xml(pom.read_bytes())
        if not has_generator_execution_profile(root):
            raise UpgradeError(f"{pom}: generated SHAFT AspectJ/Surefire execution profile is missing.")


def is_stable_release(version: str) -> bool:
    """Return whether a Maven version is a stable release, not preview metadata."""
    return bool(version) and not re.search(r"(?i)(?:[-.](?:alpha|beta|rc|m)\d*|snapshot)$", version)


def metadata_release(xml_text: str) -> str:
    """Extract the latest release from Maven metadata."""
    try:
        root = ET.fromstring(xml_text)
    except ET.ParseError as exc:
        raise UpgradeError("Maven Central returned invalid metadata.") from exc
    versioning = direct_child(root, "versioning")
    if versioning is None:
        raise UpgradeError("Maven metadata has no <versioning> section.")
    versions = direct_child(versioning, "versions")
    available = [
        (child.text or "").strip()
        for child in (list(versions) if versions is not None else [])
        if local_name(child.tag) == "version" and (child.text or "").strip()
    ]
    for release in (
        child_text(versioning, "release"),
        child_text(versioning, "latest"),
        *reversed(available),
    ):
        if is_stable_release(release):
            return release
    raise UpgradeError("No stable modular SHAFT release was found in Maven metadata.")



def receipt_dir(project_root: Path) -> Path:
    """Project-local receipt directory for the SHAFT upgrader."""
    return project_root.resolve() / RECEIPT_DIR_NAME


def receipt_path(project_root: Path) -> Path:
    return receipt_dir(project_root) / RECEIPT_NAME


def previous_receipt_path(project_root: Path) -> Path:
    return receipt_dir(project_root) / PREVIOUS_RECEIPT_NAME


def snapshot_dir(project_root: Path) -> Path:
    return receipt_dir(project_root) / SNAPSHOT_DIR_NAME


def file_sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def read_receipt(project_root: Path) -> dict[str, Any] | None:
    path = receipt_path(project_root)
    if not path.is_file():
        return None
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return None
    return data if isinstance(data, dict) else None


def write_receipt(project_root: Path, receipt: dict[str, Any], *, dry_run: bool = False) -> Path:
    path = receipt_path(project_root)
    if dry_run:
        log(f"[dry-run] would write receipt {path}")
        return path
    root = receipt_dir(project_root)
    root.mkdir(parents=True, exist_ok=True)
    current = read_receipt(project_root)
    if current is not None:
        previous = previous_receipt_path(project_root)
        atomic_write(previous, (json.dumps(current, indent=2) + "\n").encode("utf-8"))
    payload = dict(receipt)
    payload.setdefault("schemaVersion", RECEIPT_SCHEMA_VERSION)
    atomic_write(path, (json.dumps(payload, indent=2) + "\n").encode("utf-8"))
    return path


def clear_snapshot(project_root: Path) -> None:
    target = snapshot_dir(project_root)
    if target.exists():
        shutil.rmtree(target)


def write_pre_upgrade_snapshot(
    project_root: Path,
    originals: Mapping[Path, OriginalFile],
) -> list[dict[str, Any]]:
    """Persist pre-upgrade bytes so `rollback` can restore them."""
    clear_snapshot(project_root)
    snap = snapshot_dir(project_root)
    snap.mkdir(parents=True, exist_ok=True)
    owned: list[dict[str, Any]] = []
    root = project_root.resolve()
    for path, original in originals.items():
        relative = path.resolve().relative_to(root).as_posix()
        marker = snap / (relative + ".meta.json")
        marker.parent.mkdir(parents=True, exist_ok=True)
        if original.content is None:
            meta = {"path": relative, "existed": False}
            marker.write_text(json.dumps(meta) + "\n", encoding="utf-8")
            continue
        blob = snap / (relative + ".bytes")
        blob.parent.mkdir(parents=True, exist_ok=True)
        blob.write_bytes(original.content)
        meta = {
            "path": relative,
            "existed": True,
            "mode": original.mode,
            "sha256": hashlib.sha256(original.content).hexdigest(),
        }
        marker.write_text(json.dumps(meta) + "\n", encoding="utf-8")
        owned.append({"path": relative, "role": "upgraded"})
    return owned


def build_upgrade_receipt(
    analysis: ProjectAnalysis,
    version: str,
    execution: UpgradeExecution,
    originals: Mapping[Path, OriginalFile],
) -> dict[str, Any]:
    """Build a receipt that drives status/doctor/rollback after a successful upgrade."""
    root = analysis.project_root.resolve()
    owned_meta = write_pre_upgrade_snapshot(root, originals)
    owned_files: list[dict[str, Any]] = []
    for path in list(analysis.candidate_poms) + list(execution.source_migration.changed_files):
        resolved = path.resolve()
        if not resolved.is_file():
            continue
        relative = resolved.relative_to(root).as_posix()
        owned_files.append(
            {
                "path": relative,
                "sha256": file_sha256(resolved),
                "role": "pom" if resolved.name == "pom.xml" or resolved.suffix == ".xml" else "source",
            }
        )
    # Ensure snapshot-tracked paths appear even if empty list from above.
    seen = {item["path"] for item in owned_files}
    for item in owned_meta:
        if item["path"] not in seen:
            target = root / item["path"]
            if target.is_file():
                owned_files.append(
                    {
                        "path": item["path"],
                        "sha256": file_sha256(target),
                        "role": "upgraded",
                    }
                )
    components = {
        "poms": {
            "status": "healthy",
            "count": len(analysis.candidate_poms),
            "paths": [p.relative_to(root).as_posix() for p in analysis.candidate_poms],
        },
        "sources": {
            "status": "healthy",
            "count": len(execution.source_migration.changed_files),
        },
        "shaft-version": {
            "status": "healthy",
            "version": version,
        },
        "snapshot": {
            "status": "healthy",
            "path": str(snapshot_dir(root)),
        },
    }
    return {
        "schemaVersion": RECEIPT_SCHEMA_VERSION,
        "brand": BRAND_NAME,
        "version": version,
        "upgradeType": execution.upgrade_type,
        "project": str(root),
        "guide": GUIDE_URL,
        "ownedFiles": owned_files,
        "components": components,
        "compileAttempts": execution.compile_attempts,
        "aiAttempts": execution.ai_attempts,
    }


def print_component_table(components: Mapping[str, Any]) -> None:
    print("Components")
    for name, record in components.items():
        if not isinstance(record, dict):
            print(f"  {name:16} unknown")
            continue
        status = record.get("status", "unknown")
        detail = record.get("version") or record.get("path") or record.get("count")
        suffix = f" ({detail})" if detail is not None else ""
        print(f"  {name:16} {status}{suffix}")


def probe_owned_files(project_root: Path, receipt: dict[str, Any]) -> tuple[str, str | None]:
    root = project_root.resolve()
    owned = receipt.get("ownedFiles") or []
    if not isinstance(owned, list) or not owned:
        return "recovery-required", "receipt has no owned files"
    for item in owned:
        if not isinstance(item, dict):
            continue
        relative = item.get("path")
        expected = item.get("sha256")
        if not isinstance(relative, str) or not isinstance(expected, str):
            continue
        target = root / relative
        if not target.is_file():
            return "recovery-required", f"missing owned file {relative}"
        actual = file_sha256(target)
        if actual != expected:
            return "recovery-required", f"hash drift in {relative}"
    return "healthy", None


HEAL_HANDOFF_NAME = "heal-handoff.md"


def heal_handoff_path(project_root: Path) -> Path:
    return receipt_dir(project_root) / HEAL_HANDOFF_NAME


def write_heal_handoff(project_root: Path, command: str, argv: Sequence[str], error: BaseException) -> Path | None:
    """CE-standard failure handoff: exact error, exact retry command, and an agent prompt."""
    retry = "python3 shaft-upgrader/upgrade_to_modular_shaft.py " + " ".join(shlex.quote(item) for item in argv)
    text = (
        f"# {BRAND_NAME} project upgrade heal handoff\n\n"
        f"- project: `{project_root}`\n"
        f"- command: `{command}`\n"
        f"- error: {redact_secrets(str(error))}\n"
        f"- retry after fixing the cause: `{retry.strip()}`\n"
        f"- verify: `python3 shaft-upgrader/upgrade_to_modular_shaft.py doctor --project {shlex.quote(str(project_root))}`\n\n"
        "## Agent prompt\n\n"
        f"The {BRAND_NAME} project {command} failed with the error above. The upgrader restores the project's "
        "POMs when a transaction fails, so start from the current files. Fix the cause the error names "
        "(for example a malformed pom.xml, an unreachable Maven repository, or a compile error in test code), "
        "then run the retry command and doctor. Keep the modular SHAFT dependency contract; do not hand-edit "
        "SHAFT dependency versions around the upgrader.\n"
        f"\nGuide: {GUIDE_URL}\n"
    )
    path = heal_handoff_path(project_root)
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        atomic_write(path, text.encode("utf-8"))
    except OSError:
        return None
    return path


def clear_heal_handoff(project_root: Path) -> None:
    try:
        heal_handoff_path(project_root).unlink(missing_ok=True)
    except OSError:
        # Best-effort cleanup; a stuck handoff file must not fail upgrade success.
        pass


def doctor_report(project_root: Path, *, agent_summary: bool = False) -> dict[str, Any]:
    report = _doctor_report(project_root, agent_summary=agent_summary)
    handoff = heal_handoff_path(project_root)
    if handoff.is_file() and not handoff.is_symlink():
        report["status"] = "fail"
        report["healHandoff"] = str(handoff)
        report["fixNext"] = f"Complete the agent heal using {handoff}, then rerun doctor."
    return report


def _doctor_report(project_root: Path, *, agent_summary: bool = False) -> dict[str, Any]:
    receipt = read_receipt(project_root)
    if receipt is None:
        report = {
            "brand": BRAND_NAME,
            "status": "fail",
            "receipt": None,
            "version": None,
            "drift": "no upgrade receipt",
            "components": {
                "receipt": {"status": "absent", "detail": "no upgrade receipt; run upgrade"},
            },
            "fixNext": f"python3 shaft-upgrader/upgrade_to_modular_shaft.py upgrade --project {project_root} --yes",
        }
        if agent_summary:
            print("doctor: fail")
            print("component: receipt absent")
            print("hash: none")
            print("drift: no upgrade receipt")
        return report
    pom_status, pom_detail = probe_owned_files(project_root, receipt)
    snap = snapshot_dir(project_root)
    snap_status = "healthy" if snap.is_dir() else "recovery-required"
    components = {
        "poms": {"status": pom_status, "detail": pom_detail},
        "shaft-version": {
            "status": "healthy" if receipt.get("version") else "recovery-required",
            "version": receipt.get("version"),
        },
        "snapshot": {
            "status": snap_status,
            "detail": None if snap_status == "healthy" else "pre-upgrade snapshot missing",
            "path": str(snap),
        },
    }
    unhealthy = [name for name, record in components.items() if record.get("status") != "healthy"]
    status = "pass" if not unhealthy else "fail"
    drift = "none" if status == "pass" else ",".join(unhealthy)
    report = {
        "brand": BRAND_NAME,
        "status": status,
        "receipt": str(receipt_path(project_root)),
        "version": receipt.get("version"),
        "drift": drift,
        "components": components,
        "fixNext": (
            None
            if status == "pass"
            else f"python3 shaft-upgrader/upgrade_to_modular_shaft.py rollback --project {project_root}"
        ),
        "guide": GUIDE_URL,
    }
    if agent_summary:
        print(f"doctor: {status}")
        print(f"component: {'all healthy' if status == 'pass' else unhealthy[0]}")
        print(f"hash: {receipt.get('version') or 'none'}")
        print(f"drift: {drift}")
    return report


def cmd_status(args: argparse.Namespace) -> int:
    project = Path(args.project).resolve()
    receipt = read_receipt(project)
    report = {
        "brand": BRAND_NAME,
        "status": "installed" if receipt else "absent",
        "version": (receipt or {}).get("version"),
        "receipt": str(receipt_path(project)) if receipt else None,
        "guide": GUIDE_URL,
        "components": (receipt or {}).get("components") or {},
    }
    if getattr(args, "json", False):
        print(json.dumps(report, separators=(",", ":")))
        return 0
    print(f"{BRAND_NAME} upgrader status")
    print(f"Status     {report['status']}")
    print(f"Version    {report['version'] or 'none'}")
    if report["receipt"]:
        print(f"Receipt    {report['receipt']}")
    print_component_table(report["components"])
    print(f"Guide      {GUIDE_URL}")
    return 0


def cmd_doctor(args: argparse.Namespace) -> int:
    project = Path(args.project).resolve()
    report = doctor_report(project, agent_summary=bool(getattr(args, "agent_summary", False)))
    if getattr(args, "json", False):
        print(json.dumps(report, separators=(",", ":")))
    elif not getattr(args, "agent_summary", False):
        print(f"{BRAND_NAME} upgrader doctor: {report['status']}")
        print_component_table(report.get("components") or {})
        if report.get("receipt"):
            print(f"Receipt    {report['receipt']}")
        if report.get("fixNext"):
            print(f"Fix-next   {report['fixNext']}")
        print(f"Guide      {GUIDE_URL}")
    return 0 if report.get("status") == "pass" else 1


def cmd_rollback(args: argparse.Namespace) -> int:
    project = Path(args.project).resolve()
    receipt = read_receipt(project)
    if receipt is None:
        raise UpgradeError("No upgrade receipt; nothing to roll back.")
    snap = snapshot_dir(project)
    if not snap.is_dir():
        raise UpgradeError("Pre-upgrade snapshot is missing; cannot roll back.")
    dry_run = bool(getattr(args, "dry_run", False))
    restored: list[str] = []
    for meta_path in sorted(snap.rglob("*.meta.json")):
        meta = json.loads(meta_path.read_text(encoding="utf-8"))
        relative = meta["path"]
        target = project / relative
        if dry_run:
            restored.append(relative)
            continue
        if not meta.get("existed"):
            if target.exists():
                target.unlink()
            restored.append(relative)
            continue
        blob = Path(str(meta_path)[: -len(".meta.json")] + ".bytes")
        if not blob.is_file():
            raise UpgradeError(f"Snapshot bytes missing for {relative}")
        target.parent.mkdir(parents=True, exist_ok=True)
        atomic_write(target, blob.read_bytes())
        mode = meta.get("mode")
        if isinstance(mode, int):
            target.chmod(mode)
        restored.append(relative)
    if dry_run:
        result = {"status": "dry-run", "wouldRestore": restored, "brand": BRAND_NAME}
    else:
        current = receipt_path(project)
        previous = previous_receipt_path(project)
        if current.is_file():
            current.unlink()
        if previous.is_file():
            # Keep previous as the active history tip if present.
            previous.rename(current)
        clear_snapshot(project)
        result = {
            "status": "rolled-back",
            "restored": restored,
            "brand": BRAND_NAME,
            "receipt": str(receipt_path(project)) if receipt_path(project).is_file() else None,
        }
    if getattr(args, "json", False):
        print(json.dumps(result, separators=(",", ":")))
    else:
        print(f"{BRAND_NAME}: rolled back {len(restored)} path(s).")
        print(f"Guide      {GUIDE_URL}")
    return 0


def resolve_latest_shaft_version(
    opener: Callable[..., object] = urllib.request.urlopen,
    attempts: int = NETWORK_ATTEMPTS,
) -> str:
    """
    Resolve the latest published modular SHAFT version from Maven Central.

    Network lookups use bounded retries (ChaosEngine installer standard).
    """
    path = f"{SHAFT_GROUP.replace('.', '/')}/{ENGINE_ARTIFACT}/maven-metadata.xml"
    request = urllib.request.Request(
        f"{MAVEN_CENTRAL}/{path}",
        headers={"User-Agent": "shaft-modular-upgrader/1"},
    )
    last_error: BaseException | None = None
    for attempt in range(1, max(1, attempts) + 1):
        try:
            with opener(request, timeout=30) as response:
                metadata = response.read().decode("utf-8")
            return metadata_release(metadata)
        except urllib.error.HTTPError as exc:
            if exc.code == 404:
                raise UpgradeError(
                    "No modular shaft-engine release is published on Maven Central yet. "
                    "Retry after publication or pass --shaft-version for a controlled local repository."
                ) from exc
            last_error = exc
            if attempt == attempts or exc.code < 500:
                raise UpgradeError(f"Maven Central returned HTTP {exc.code}.") from exc
        except OSError as exc:
            last_error = exc
            if attempt == attempts:
                raise UpgradeError(f"Cannot reach Maven Central: {exc}") from exc
        time.sleep(min(attempt * 2, 10))
    raise UpgradeError(f"Cannot reach Maven Central: {last_error}")


def default_compile_command(project_root: Path) -> list[str]:
    """Choose a Maven wrapper when present, then fall back to Maven on PATH.

    Always starts with ``clean`` so validation is non-incremental: stale
    ``target/`` classes from a baseline compile cannot mask a broken upgrade.
    """
    goals = ("clean", "dependency:go-offline", "test-compile", "-DskipTests", "-Dgpg.skip")
    candidates = (project_root / "mvnw.cmd",) if os.name == "nt" else (project_root / "mvnw",)
    for candidate in candidates:
        if candidate.is_file():
            return [str(candidate.resolve()), *goals]
    executable = shutil.which("mvn.cmd" if os.name == "nt" else "mvn") or shutil.which("mvn")
    if not executable:
        raise UpgradeError("Maven or a Maven wrapper was not found.")
    return [executable, *goals]


def parse_compile_command(value: str | None, project_root: Path) -> list[str]:
    """Parse a custom command or return the default Maven command."""
    if not value:
        return default_compile_command(project_root)
    command = shlex.split(value, posix=os.name != "nt")
    if os.name == "nt":
        command = [
            argument[1:-1]
            if len(argument) >= 2 and argument[0] == argument[-1] and argument[0] in {'"', "'"}
            else argument
            for argument in command
        ]
    if not command:
        raise UpgradeError("--compile-command cannot be empty.")
    return command


def run_command(command: Sequence[str], cwd: Path, timeout_seconds: int) -> CommandResult:
    """Run a process without a shell and capture diagnostics."""
    try:
        completed = subprocess.run(
            list(command),
            cwd=cwd,
            text=True,
            capture_output=True,
            check=False,
            timeout=timeout_seconds,
        )
    except subprocess.TimeoutExpired as exc:
        return CommandResult(
            command=tuple(command),
            returncode=124,
            stdout=exc.stdout or "",
            stderr=(exc.stderr or "") + f"\nCompilation timed out after {timeout_seconds} seconds.",
        )
    except OSError as exc:
        raise UpgradeError(f"Cannot execute compile command: {exc}") from exc
    return CommandResult(
        command=tuple(command),
        returncode=completed.returncode,
        stdout=completed.stdout,
        stderr=completed.stderr,
    )


def extract_response_output_text(response: Mapping[str, object]) -> str:
    """Extract the assistant output text from a Responses API payload."""
    output_text = response.get("output_text")
    if isinstance(output_text, str):
        return output_text
    for item in response.get("output", []):
        if not isinstance(item, Mapping) or item.get("type") != "message":
            continue
        for content in item.get("content", []):
            if isinstance(content, Mapping) and content.get("type") == "output_text":
                text = content.get("text")
                if isinstance(text, str):
                    return text
    raise UpgradeError("OpenAI response did not contain output_text.")


def validate_repair_response(response: object) -> None:
    """Validate the constrained repair object before applying it."""
    if not isinstance(response, dict):
        raise UpgradeError("OpenAI repair response must be an object.")
    if set(response) != {"summary", "changes"}:
        raise UpgradeError("OpenAI repair response contains unexpected fields.")
    if not isinstance(response["summary"], str) or not isinstance(response["changes"], list):
        raise UpgradeError("OpenAI repair response has invalid field types.")
    for change in response["changes"]:
        if not isinstance(change, dict) or set(change) != {"path", "content", "reason"}:
            raise UpgradeError("OpenAI repair change has an invalid shape.")
        if not all(isinstance(change[key], str) for key in ("path", "content", "reason")):
            raise UpgradeError("OpenAI repair change fields must be strings.")
        if len(change["content"]) > MAX_AI_CHANGE_CHARS:
            raise UpgradeError("OpenAI repair change exceeds the size limit.")


def collect_ai_context(
    project_root: Path,
    poms: Sequence[Path],
    compile_output: str,
) -> dict[str, str]:
    """Collect secret-free POMs and compiler-referenced Java files."""
    candidates: list[Path] = list(poms)
    java_files = [
        path for path in iter_scan_files(project_root) if path.suffix.lower() == ".java"
    ]
    normalized_output = compile_output.replace("\\", "/")
    referenced = [
        path
        for path in java_files
        if path.relative_to(project_root).as_posix() in normalized_output
        or path.name in compile_output
    ]
    if not referenced:
        referenced = [
            path
            for path in java_files
            if "com.shaft" in read_text(path, max_chars=MAX_AI_FILE_CHARS)
        ][:8]
    candidates.extend(referenced[:16])

    context: dict[str, str] = {}
    total = 0
    for path in dict.fromkeys(candidates):
        if not path.exists() or path.is_symlink():
            continue
        content = read_text(path, max_chars=MAX_AI_FILE_CHARS)
        if not content or redact_secrets(content) != content:
            continue
        relative = path.resolve().relative_to(project_root.resolve()).as_posix()
        addition = len(relative) + len(content)
        if total + addition > MAX_AI_CONTEXT_CHARS:
            continue
        context[relative] = content
        total += addition
    return context


def resolve_edit_path(project_root: Path, relative_path: str, allowed_paths: set[str]) -> Path:
    """Resolve and validate an AI-proposed editable path."""
    normalized = PurePosixPath(relative_path.replace("\\", "/"))
    if normalized.is_absolute() or ".." in normalized.parts:
        raise UpgradeError(f"OpenAI proposed an unsafe path: {relative_path}")
    canonical = normalized.as_posix()
    if canonical not in allowed_paths:
        raise UpgradeError(f"OpenAI proposed a file outside the supplied context: {relative_path}")
    target = (project_root / Path(*normalized.parts)).resolve()
    try:
        target.relative_to(project_root.resolve())
    except ValueError as exc:
        raise UpgradeError(f"OpenAI proposed a path outside the project: {relative_path}") from exc
    if target.is_symlink() or not target.is_file():
        raise UpgradeError(f"OpenAI can edit only existing non-symlink files: {relative_path}")
    if target.name != "pom.xml" and target.suffix.lower() != ".java":
        raise UpgradeError(f"OpenAI can edit only pom.xml and Java source: {relative_path}")
    return target


def apply_ai_changes(
    transaction: FileTransaction,
    project_root: Path,
    response: Mapping[str, object],
    allowed_paths: set[str],
) -> int:
    """Apply validated full-file replacements through the main transaction."""
    changes = response["changes"]
    assert isinstance(changes, list)
    validated_changes: list[tuple[Path, str]] = []
    for change in changes:
        assert isinstance(change, dict)
        path = resolve_edit_path(project_root, str(change["path"]), allowed_paths)
        content = str(change["content"])
        if path.name == "pom.xml":
            try:
                parse_xml(content.encode("utf-8"))
            except ET.ParseError as exc:
                raise UpgradeError(f"OpenAI produced invalid XML for {path}: {exc}") from exc
        validated_changes.append((path, content))

    for path, content in validated_changes:
        transaction.write_text(path, content)
    return len(validated_changes)


def format_diff(path: Path, before: bytes, after: bytes, project_root: Path) -> str:
    """Return a unified UTF-8 diff for dry-run output."""
    relative = path.relative_to(project_root).as_posix()
    return "".join(
        difflib.unified_diff(
            before.decode("utf-8", errors="replace").splitlines(keepends=True),
            after.decode("utf-8", errors="replace").splitlines(keepends=True),
            fromfile=f"{relative} (before)",
            tofile=f"{relative} (after)",
        )
    )


def source_upgrade_supported(analysis: ProjectAnalysis) -> bool:
    """Return whether source rewrites are eligible for this project."""
    return bool(SOURCE_UPGRADE_STACKS.intersection(analysis.stacks))


def validate_upgrade_type(analysis: ProjectAnalysis, upgrade_type: str) -> None:
    """Validate the requested upgrade type against the detected project shape."""
    if upgrade_type not in UPGRADE_TYPES:
        raise UpgradeError(f"Unsupported upgrade type: {upgrade_type}.")
    if upgrade_type in SOURCE_UPGRADE_TYPES and not source_upgrade_supported(analysis):
        detected = ", ".join(analysis.stacks) if analysis.stacks else "none"
        raise UpgradeError(
            f"{upgrade_type.capitalize()} upgrade requires a Selenium/Appium project. "
            f"Detected stacks: {detected}."
        )


def agent_upgrade_plan(
    analysis: ProjectAnalysis,
    version: str,
    script_path: str = "shaft-upgrader/upgrade_to_modular_shaft.py",
) -> dict[str, object]:
    """Return a machine-readable upgrade menu for AI agents."""
    source_eligible = source_upgrade_supported(analysis)
    source_reason = (
        "Selenium/Appium project detected."
        if source_eligible
        else "Requires a Selenium/Appium project; detected stacks: "
        + (", ".join(analysis.stacks) if analysis.stacks else "none")
        + "."
    )

    def command(upgrade_type: str) -> str:
        return (
            f"python {shlex.quote(script_path)} --project "
            f"{shlex.quote(str(analysis.project_root))} --upgrade-type {upgrade_type} --yes"
        )

    return {
        "schemaVersion": 1,
        "project": str(analysis.project_root),
        "shaftVersion": version,
        "detected": {
            "stacks": list(analysis.stacks),
            "runners": list(analysis.runners),
            "candidatePoms": [
                str(path.relative_to(analysis.project_root)) for path in analysis.candidate_poms
            ],
            "optionalModules": list(analysis.optional_modules),
            "allure": {
                "adapters": [
                    {"artifactId": artifact, "version": version}
                    for artifact, version in analysis.allure_plan.adapters
                ],
                "action": analysis.allure_plan.action,
                "targetVersion": analysis.allure_plan.target_version,
                "notes": list(analysis.allure_plan.notes),
            },
        },
        "upgradeTypes": [
            {
                "id": "basic",
                "risk": "low",
                "eligible": True,
                "reason": (
                    analysis.allure_plan.notes[0]
                    if analysis.allure_plan.notes
                    else "Supported Maven automation project detected."
                ),
                "description": (
                    "Upgrade the POM to modular SHAFT, enable SHAFT for new tests, "
                    "and preserve existing test source."
                    + (
                        " Includes Allure adapter alignment when adapters are declared."
                        if analysis.allure_plan.detected
                        else ""
                    )
                ),
                "recommendedCommand": command("basic"),
            },
            {
                "id": "session",
                "risk": "medium",
                "eligible": source_eligible,
                "reason": source_reason,
                "description": (
                    "Run the basic upgrade, then wrap Selenium/Appium driver session "
                    "creation with SHAFT.GUI.WebDriver."
                ),
                "recommendedCommand": command("session"),
            },
            {
                "id": "full",
                "risk": "high",
                "eligible": source_eligible,
                "reason": source_reason,
                "description": (
                    "Run the session upgrade, then replace simple Selenium browser "
                    "and element actions with SHAFT engine calls."
                ),
                "manualFollowUp": "Element and browser assertions remain manual.",
                "recommendedCommand": command("full"),
            },
        ],
    }


def ensure_shaft_import(text: str) -> str:
    """Add the SHAFT import required by rewritten Java source."""
    if "import com.shaft.driver.SHAFT;" in text:
        return text
    newline = "\r\n" if "\r\n" in text else "\n"
    import_line = f"import com.shaft.driver.SHAFT;{newline}"
    lines = text.splitlines(keepends=True)

    last_import_index = -1
    for index, line in enumerate(lines):
        if line.strip().startswith("import "):
            last_import_index = index
    if last_import_index >= 0:
        lines.insert(last_import_index + 1, import_line)
        return "".join(lines)

    for index, line in enumerate(lines):
        if line.strip().startswith("package ") and line.strip().endswith(";"):
            lines.insert(index + 1, import_line)
            return "".join(lines)

    return import_line + text


def migrate_session_source(text: str) -> tuple[str, tuple[str, ...]]:
    """Wrap basic Selenium/Appium driver construction with SHAFT's driver session."""
    changes: list[str] = []
    lines = text.splitlines(keepends=True)
    migrated_lines: list[str] = []
    declaration_count = 0
    constructor_count = 0

    for line in lines:
        migrated = line
        stripped = line.strip()
        if not stripped.startswith("import "):
            for pattern in WEBDRIVER_DECLARATION_PATTERNS:
                migrated, count = pattern.subn("SHAFT.GUI.WebDriver", migrated)
                declaration_count += count
        if "new SHAFT.GUI.WebDriver(" not in migrated:
            migrated, count = DRIVER_CONSTRUCTOR_PATTERN.subn(
                lambda match: (
                    f"new SHAFT.GUI.WebDriver(new {match.group('driver')}"
                    f"({match.group('args')}))"
                ),
                migrated,
            )
            constructor_count += count
        migrated_lines.append(migrated)

    migrated_text = "".join(migrated_lines)
    if declaration_count or constructor_count:
        migrated_text = ensure_shaft_import(migrated_text)
        changes.append("driver session")
        close_count = 0
        for variable in shaft_driver_variables(migrated_text):
            migrated_text, count = re.subn(
                rf"\b{re.escape(variable)}\.close\(\)",
                f"{variable}.quit()",
                migrated_text,
            )
            close_count += count
        if close_count:
            changes.append("driver termination")
    return migrated_text, tuple(changes)


def shaft_driver_variables(text: str) -> tuple[str, ...]:
    """Return SHAFT driver variable names from rewritten Java source."""
    return tuple(dict.fromkeys(SHAFT_DRIVER_VARIABLE_PATTERN.findall(text)))


def migrate_full_source(text: str) -> tuple[str, tuple[str, ...], tuple[str, ...]]:
    """Replace simple Selenium actions with SHAFT engine action calls."""
    changes: list[str] = []
    migrated = text
    driver_variables = shaft_driver_variables(migrated)

    for variable in driver_variables:
        variable_pattern = re.escape(variable)
        replacements: tuple[tuple[str, re.Pattern[str], str], ...] = (
            (
                "browser navigation",
                re.compile(rf"\b{variable_pattern}\.navigate\(\)\.to\((?P<url>[^;\n]+)\)"),
                rf"{variable}.browser().navigateToURL(\g<url>)",
            ),
            (
                "browser navigation",
                re.compile(rf"\b{variable_pattern}\.get\((?P<url>[^;\n]+)\)"),
                rf"{variable}.browser().navigateToURL(\g<url>)",
            ),
            (
                "element type",
                re.compile(
                    rf"\b{variable_pattern}\.findElement\((?P<locator>[^;\n]+)\)"
                    rf"\.sendKeys\((?P<text>[^;\n]*)\)"
                ),
                rf"{variable}.element().type(\g<locator>, \g<text>)",
            ),
            (
                "element click",
                re.compile(
                    rf"\b{variable_pattern}\.findElement\((?P<locator>[^;\n]+)\)\.click\(\)"
                ),
                rf"{variable}.element().click(\g<locator>)",
            ),
            (
                "element text",
                re.compile(
                    rf"\b{variable_pattern}\.findElement\((?P<locator>[^;\n]+)\)\.getText\(\)"
                ),
                rf"{variable}.element().get().text(\g<locator>)",
            ),
            (
                "element visibility",
                re.compile(
                    rf"\b{variable_pattern}\.findElement\((?P<locator>[^;\n]+)\)"
                    rf"\.isDisplayed\(\)"
                ),
                rf"{variable}.element().get().isDisplayed(\g<locator>)",
            ),
            (
                "element attribute",
                re.compile(
                    rf"\b{variable_pattern}\.findElement\((?P<locator>[^;\n]+)\)"
                    rf"\.getAttribute\((?P<name>[^;\n]+)\)"
                ),
                rf"{variable}.element().get().attribute(\g<locator>, \g<name>)",
            ),
        )
        for label, pattern, replacement in replacements:
            migrated, count = pattern.subn(replacement, migrated)
            if count and label not in changes:
                changes.append(label)

    unsupported = tuple(
        reason for reason, pattern in UNSUPPORTED_FULL_UPGRADE_PATTERNS if pattern.search(migrated)
    )
    return migrated, tuple(changes), unsupported


def collect_source_migration(analysis: ProjectAnalysis, upgrade_type: str) -> SourceMigration:
    """Prepare Java source changes for the requested upgrade type."""
    validate_upgrade_type(analysis, upgrade_type)
    if upgrade_type == "basic":
        return SourceMigration()

    transformed_files: dict[Path, str] = {}
    changes_by_file: dict[Path, tuple[str, ...]] = {}
    unsupported_by_file: dict[Path, tuple[str, ...]] = {}
    for path in sorted(iter_scan_files(analysis.project_root), key=str):
        if path.suffix.lower() != ".java":
            continue
        original = path.read_text(encoding="utf-8", errors="replace")
        migrated, session_changes = migrate_session_source(original)
        changes = list(session_changes)
        unsupported: tuple[str, ...] = ()
        if upgrade_type == "full":
            migrated, full_changes, unsupported = migrate_full_source(migrated)
            changes.extend(label for label in full_changes if label not in changes)
        if migrated != original:
            transformed_files[path] = migrated
            changes_by_file[path] = tuple(changes)
        if unsupported:
            unsupported_by_file[path] = unsupported

    return SourceMigration(transformed_files, changes_by_file, unsupported_by_file)


def execute_upgrade_transaction(
    analysis: ProjectAnalysis,
    version: str,
    compile_command: Sequence[str],
    timeout_seconds: int,
    compile_runner: Callable[[Sequence[str], Path, int], CommandResult] = run_command,
    repair_client: OpenAIRepairClient | AgentCliRepairClient | None = None,
    skip_baseline_compile: bool = False,
    upgrade_type: str = "basic",
) -> UpgradeExecution:
    """Apply, compile, optionally repair, and commit or rollback the migration."""
    source_migration = collect_source_migration(analysis, upgrade_type)
    compile_attempts = 0
    ai_attempts = 0

    if not skip_baseline_compile:
        log("Compiling the unchanged project to establish a valid baseline...")
        baseline = compile_runner(compile_command, analysis.project_root, timeout_seconds)
        compile_attempts += 1
        if baseline.returncode != 0:
            raise UpgradeError(
                "The project does not compile before migration. No files were changed.\n"
                + redact_secrets(baseline.combined_output)[-4_000:]
            )

    transaction = FileTransaction()
    runner = preferred_runner(analysis.runners)
    transformed: dict[Path, bytes] = {
        pom: transform_pom_bytes(
            pom.read_bytes(),
            version,
            analysis.optional_modules,
            runner,
            analysis.allure_plan,
        )
        for pom in analysis.candidate_poms
    }
    try:
        for pom, content in transformed.items():
            transaction.write_bytes(pom, content)
        for source_file, content in source_migration.transformed_files.items():
            transaction.write_text(source_file, content)
        validate_upgraded_poms(analysis.candidate_poms, version, analysis.optional_modules)

        log("Compiling the upgraded project...")
        result = compile_runner(compile_command, analysis.project_root, timeout_seconds)
        compile_attempts += 1
        if result.returncode == 0:
            execution = UpgradeExecution(
                True,
                False,
                compile_attempts,
                ai_attempts,
                result,
                upgrade_type,
                source_migration,
            )
            write_receipt(
                analysis.project_root,
                build_upgrade_receipt(
                    analysis, version, execution, transaction.tracked_originals()
                ),
            )
            transaction.commit()
            return execution

        if repair_client is None:
            transaction.rollback()
            return UpgradeExecution(
                False,
                True,
                compile_attempts,
                ai_attempts,
                result,
                upgrade_type,
                source_migration,
            )

        for attempt in range(1, MAX_AI_REPAIR_ATTEMPTS + 1):
            ai_attempts += 1
            log(f"AI repair attempt {attempt}/{MAX_AI_REPAIR_ATTEMPTS}...")
            context = collect_ai_context(
                analysis.project_root,
                analysis.candidate_poms,
                result.combined_output,
            )
            if not context:
                log("No secret-free POM/Java context is available for AI repair.")
            else:
                attempt_snapshot = {
                    (analysis.project_root / Path(*PurePosixPath(relative).parts)).resolve(): content
                    for relative, content in context.items()
                }
                try:
                    response = repair_client.request_repair(
                        result.combined_output,
                        context,
                        version,
                        (ENGINE_ARTIFACT, *analysis.optional_modules),
                    )
                    applied = apply_ai_changes(
                        transaction,
                        analysis.project_root,
                        response,
                        set(context),
                    )
                    log(f"AI repair proposed {applied} file replacement(s).")
                    validate_upgraded_poms(
                        analysis.candidate_poms,
                        version,
                        analysis.optional_modules,
                    )
                except UpgradeError as exc:
                    for path, content in attempt_snapshot.items():
                        transaction.write_text(path, content)
                    log(f"Repair response was not applied: {exc}")

            log(f"Recompiling after AI repair attempt {attempt}...")
            result = compile_runner(compile_command, analysis.project_root, timeout_seconds)
            compile_attempts += 1
            if result.returncode == 0:
                validate_upgraded_poms(
                    analysis.candidate_poms,
                    version,
                    analysis.optional_modules,
                )
                execution = UpgradeExecution(
                    True,
                    False,
                    compile_attempts,
                    ai_attempts,
                    result,
                    upgrade_type,
                    source_migration,
                )
                write_receipt(
                    analysis.project_root,
                    build_upgrade_receipt(
                        analysis, version, execution, transaction.tracked_originals()
                    ),
                )
                transaction.commit()
                return execution

        transaction.rollback()
        return UpgradeExecution(
            False,
            True,
            compile_attempts,
            ai_attempts,
            result,
            upgrade_type,
            source_migration,
        )
    except BaseException:
        transaction.rollback()
        raise


def print_analysis(analysis: ProjectAnalysis, version: str) -> None:
    """Print the migration decision before any writes."""
    project_type = (
        "legacy SHAFT"
        if analysis.legacy_project
        else "modular SHAFT"
        if analysis.existing_modular_project
        else "native Java test automation"
    )
    log(f"Project type: {project_type}")
    log(f"Target SHAFT version: {version}")
    if analysis.stacks:
        log(f"Detected stacks: {', '.join(analysis.stacks)}")
    if analysis.runners:
        log(f"Detected test runners: {', '.join(analysis.runners)}")
    log("POMs to update:")
    for pom in analysis.candidate_poms:
        log(f"  - {pom.relative_to(analysis.project_root)}")
    log("Optional module decision:")
    for module in OPTIONAL_MODULES:
        items = analysis.optional_evidence.get(module, ())
        if items:
            log(f"  - {module}: add")
            for item in items:
                log(f"      {item}")
        else:
            log(f"  - {module}: not detected")
    if analysis.allure_plan.notes:
        log("Allure alignment:")
        for note in analysis.allure_plan.notes:
            log(f"  - {note}")


def write_report(
    report_path: Path,
    analysis: ProjectAnalysis,
    version: str,
    execution: UpgradeExecution,
) -> None:
    """Write an optional machine-readable migration report."""
    def relative(path: Path) -> str:
        return path.relative_to(analysis.project_root).as_posix()

    payload = {
        "schemaVersion": 1,
        "project": str(analysis.project_root),
        "shaftVersion": version,
        "upgradeType": execution.upgrade_type,
        "legacyProject": analysis.legacy_project,
        "existingModularProject": analysis.existing_modular_project,
        "stacks": list(analysis.stacks),
        "runners": list(analysis.runners),
        "candidatePoms": [
            str(path.relative_to(analysis.project_root)) for path in analysis.candidate_poms
        ],
        "optionalModules": list(analysis.optional_modules),
        "optionalEvidence": {
            module: list(items) for module, items in analysis.optional_evidence.items()
        },
        "succeeded": execution.succeeded,
        "rolledBack": execution.rolled_back,
        "compileAttempts": execution.compile_attempts,
        "aiAttempts": execution.ai_attempts,
        "sourceMigration": {
            "changedFiles": [relative(path) for path in execution.source_migration.changed_files],
            "changesByFile": {
                relative(path): list(items)
                for path, items in execution.source_migration.changes_by_file.items()
            },
            "unsupportedByFile": {
                relative(path): list(items)
                for path, items in execution.source_migration.unsupported_by_file.items()
            },
        },
    }
    atomic_write(report_path.resolve(), (json.dumps(payload, indent=2) + "\n").encode("utf-8"))


def confirm_upgrade() -> bool:
    """Ask for confirmation before modifying files."""
    if not sys.stdin.isatty():
        raise UpgradeError("Non-interactive execution requires --yes.")
    answer = input("Apply this migration and compile the project? [y/N] ").strip().lower()
    return answer in {"y", "yes"}


def build_upgrade_parser() -> argparse.ArgumentParser:
    """Build the upgrade (and legacy flag-form) parser."""
    parser = argparse.ArgumentParser(
        description=(
            f"{BRAND_NAME}: upgrade a Maven Selenium/Appium/REST Assured or legacy SHAFT "
            "project to modular SHAFT with compile validation and automatic rollback."
        ),
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""Examples:
  python shaft-upgrader/upgrade_to_modular_shaft.py upgrade --project . --yes
  python shaft-upgrader/upgrade_to_modular_shaft.py --project . --dry-run
  python shaft-upgrader/upgrade_to_modular_shaft.py status --project .
  python shaft-upgrader/upgrade_to_modular_shaft.py doctor --project . --agent-summary
  python shaft-upgrader/upgrade_to_modular_shaft.py rollback --project .

Optional AI repair:
  Set OPENAI_API_KEY in the environment, then run the normal command.
  Use --prompt-for-openai-key to enter it without shell history.
  Without an OpenAI key, a detected local agent CLI (claude, codex) is used
  instead; select one explicitly or opt out with --agent-cli.
  Use --no-ai to disable AI repair entirely.
""",
    )
    parser.add_argument(
        "--project",
        type=Path,
        default=Path.cwd(),
        help="Maven project directory. Defaults to the current directory.",
    )
    parser.add_argument(
        "--shaft-version",
        help="Explicit modular SHAFT version. Defaults to the latest Maven Central release.",
    )
    parser.add_argument(
        "--compile-command",
        help=(
            "Custom compile command. Defaults to './mvnw clean dependency:go-offline "
            "test-compile -DskipTests -Dgpg.skip' (or Maven on PATH) so validation "
            "rebuilds from a clean target/."
        ),
    )
    parser.add_argument(
        "--compile-timeout",
        type=int,
        default=900,
        help="Compilation timeout in seconds. Default: 900.",
    )
    parser.add_argument(
        "--upgrade-type",
        choices=UPGRADE_TYPES,
        default="basic",
        help=(
            "Upgrade depth: basic updates POMs only; session also wraps Selenium/Appium "
            "driver sessions; full also rewrites simple Selenium actions. Default: basic."
        ),
    )
    parser.add_argument(
        "--agent-plan",
        action="store_true",
        help="Print JSON describing the basic/session/full options for AI agents, then exit.",
    )
    parser.add_argument(
        "--skip-baseline-compile",
        action="store_true",
        help="Skip compilation before editing. Not recommended.",
    )
    parser.add_argument("--dry-run", action="store_true", help="Print diffs without writing or compiling.")
    parser.add_argument("--yes", action="store_true", help="Apply without interactive confirmation.")
    parser.add_argument("--json", action="store_true", help="Print machine-readable upgrade details to stdout.")
    parser.add_argument(
        "--report",
        type=Path,
        help="Optional JSON report path written after success or rollback.",
    )
    parser.add_argument(
        "--openai-key-env",
        default=DEFAULT_OPENAI_KEY_ENV,
        help=f"Environment variable containing the API key. Default: {DEFAULT_OPENAI_KEY_ENV}.",
    )
    parser.add_argument(
        "--openai-model",
        default=DEFAULT_OPENAI_MODEL,
        help=f"Responses API model for compile repair. Default: {DEFAULT_OPENAI_MODEL}.",
    )
    parser.add_argument(
        "--prompt-for-openai-key",
        action="store_true",
        help="Securely prompt for an optional OpenAI API key.",
    )
    parser.add_argument(
        "--agent-cli",
        choices=AGENT_CLI_CHOICES,
        default="auto",
        help=(
            "Local agent CLI used for compile repair when no OpenAI key is set: "
            "auto picks the first of claude/codex found on PATH; none disables "
            "agent-CLI repair. Default: auto."
        ),
    )
    parser.add_argument(
        "--no-ai",
        action="store_true",
        help="Disable AI repair (OpenAI and agent CLI) even when available.",
    )
    return parser


def build_parser() -> argparse.ArgumentParser:
    """Return the upgrade ArgumentParser for legacy callers and tests."""
    return build_upgrade_parser()


def parse_args(argv: Sequence[str] | None = None) -> argparse.Namespace:
    """Parse CLI args for upgrade, status, doctor, or rollback.

    Lifecycle commands (#6645): upgrade|status|doctor|rollback.
    Legacy flag form (no subcommand) remains an implicit upgrade so existing
    docs and IntelliJ invocations keep working.
    """
    args_list = list(sys.argv[1:] if argv is None else argv)
    if args_list and args_list[0] in LIFECYCLE_COMMANDS:
        command = args_list[0]
        rest = args_list[1:]
        if command == "upgrade":
            args = build_upgrade_parser().parse_args(rest)
            args.command = "upgrade"
            return args
        parser = argparse.ArgumentParser(prog=f"upgrade_to_modular_shaft.py {command}")
        parser.add_argument("--project", type=Path, default=Path.cwd())
        if command in {"status", "doctor"}:
            parser.add_argument("--json", action="store_true")
            parser.add_argument(
                "--agent-summary",
                action="store_true",
                help="Print at most four lines: pass/fail, component, hash, drift.",
            )
        elif command == "rollback":
            parser.add_argument("--json", action="store_true")
            parser.add_argument("--dry-run", action="store_true")
        args = parser.parse_args(rest)
        args.command = command
        return args
    args = build_upgrade_parser().parse_args(args_list)
    args.command = "upgrade"
    return args


def _print_upgrade_dry_run(
    analysis: ProjectAnalysis,
    version: str,
    transformed: Mapping[Path, bytes],
    source_migration: SourceMigration,
) -> int:
    """Print POM/source diffs for a dry-run upgrade and exit without writing."""
    for pom, after in transformed.items():
        print(format_diff(pom, pom.read_bytes(), after, analysis.project_root))
    for source_file, after in source_migration.transformed_files.items():
        print(
            format_diff(
                source_file,
                source_file.read_bytes(),
                after.encode("utf-8"),
                analysis.project_root,
            )
        )
    log("[dry-run] no files or receipt will be written")
    print(f"Guide      {GUIDE_URL}")
    return 0


def _configure_upgrade_repair_client(
    args: argparse.Namespace,
) -> OpenAIRepairClient | AgentCliRepairClient | None:
    """Resolve OpenAI or agent-CLI repair client for an upgrade run."""
    api_key = ""
    if not args.no_ai:
        api_key = os.environ.get(args.openai_key_env, "")
        if args.prompt_for_openai_key and not api_key:
            api_key = getpass.getpass("Optional OpenAI API key (leave empty to disable AI repair): ")
    repair_client: OpenAIRepairClient | AgentCliRepairClient | None = (
        OpenAIRepairClient(api_key, args.openai_model) if api_key else None
    )
    if repair_client:
        log(
            f"OpenAI repair is enabled with model {args.openai_model}; "
            f"maximum attempts: {MAX_AI_REPAIR_ATTEMPTS}."
        )
        return repair_client
    if args.no_ai:
        log("AI repair is disabled; a failed upgraded compile will roll back immediately.")
        return None
    detected = detect_agent_cli(args.agent_cli)
    if detected:
        cli_name, executable = detected
        repair_client = AgentCliRepairClient(cli_name, executable)
        log(
            f"Agent CLI repair is enabled via {cli_name} ({executable}); "
            f"maximum attempts: {MAX_AI_REPAIR_ATTEMPTS}."
        )
        return repair_client
    log("AI repair is disabled; a failed upgraded compile will roll back immediately.")
    return None


def _report_upgrade_success(
    args: argparse.Namespace,
    analysis: ProjectAnalysis,
    version: str,
    execution: UpgradeExecution,
) -> int:
    """Log and print the success receipt for a completed upgrade."""
    receipt = receipt_path(analysis.project_root)
    log(
        f"Upgrade completed. Compilation passed after "
        f"{execution.compile_attempts} compile invocation(s)."
    )
    if getattr(args, "json", False):
        print(
            json.dumps(
                {
                    "brand": BRAND_NAME,
                    "status": "upgraded",
                    "version": version,
                    "receipt": str(receipt),
                    "guide": GUIDE_URL,
                },
                separators=(",", ":"),
            )
        )
    else:
        print(f"Receipt    {receipt}")
        print(f"Guide      {GUIDE_URL}")
    return 0


def render_shaft_upgrader_banner(*, stream: Any = None) -> None:
    """Render the unified 9x22 half-block SHAFT mark for interactive upgrader runs."""
    target = sys.stderr if stream is None else stream
    if os.environ.get("NO_COLOR") or (os.environ.get("TERM") or "").lower() == "dumb":
        print(f"{BRAND_NAME} project upgrade", file=target)
        return
    try:
        "█▀▄".encode(getattr(target, "encoding", None) or "utf-8")
    except (LookupError, UnicodeEncodeError):
        print(f"{BRAND_NAME} project upgrade", file=target)
        return
    subpixels = (
        "......vvvvvvvvvv......",
        "....vvvvvvvvvvvvvv....",
        "...vvvvvvvv..vvvvvv...",
        "..vvvvvv.....vvvvvvv..",
        ".vvvvv...sssss...vvvv.",
        ".vvvv..sssssssss..vvv.",
        "vvvv..ssss...ssss..vvv",
        "vvvv..ssss..........vv",
        "vvvv...sssssssss....vv",
        "vv....ssssssssss..vvvv",
        "vv..........ssss..vvvv",
        "vvv..ssss...ssss..vvvv",
        ".vvv..sssssssss..vvvv.",
        ".vvvv...sssss...vvvvv.",
        "..vvvvvvv.....vvvvvv..",
        "...vvvvvv..vvvvvvvv...",
        "....vvvvvvvvvvvvvv....",
        "......vvvvvvvvvv......",
    )
    use_color = bool(getattr(target, "isatty", lambda: False)())
    v_col = "\x1b[38;2;76;194;255m" if use_color else ""
    s_col = "\x1b[38;2;245;253;255m" if use_color else ""
    rst = "\x1b[0m" if use_color else ""
    meta = [f"{BRAND_NAME} · Project Upgrader", f"Guide  {GUIDE_URL}"]
    for idx, r in enumerate(range(0, len(subpixels), 2)):
        cells = []
        for t, b in zip(subpixels[r], subpixels[r + 1]):
            if t == "." and b == ".":
                cells.append(" ")
            elif t != "." and b == ".":
                cells.append(f"{v_col if t == 'v' else s_col}▀{rst}")
            elif t == "." and b != ".":
                cells.append(f"{v_col if b == 'v' else s_col}▄{rst}")
            elif t == b:
                cells.append(f"{v_col if t == 'v' else s_col}█{rst}")
            else:
                cells.append(f"{v_col if t == 'v' else s_col}▀{rst}")
        suffix = f"  {meta[idx - 3]}" if 3 <= idx < 3 + len(meta) else ""
        print("".join(cells) + suffix, file=target)


def run_upgrade(args: argparse.Namespace) -> int:
    """Execute the upgrade command (shared by `upgrade` and legacy flag form)."""
    analysis = analyze_project(args.project)
    version = args.shaft_version or resolve_latest_shaft_version()
    if args.agent_plan:
        print(
            json.dumps(
                agent_upgrade_plan(
                    analysis,
                    version,
                    "shaft-upgrader/upgrade_to_modular_shaft.py",
                ),
                indent=2,
            )
        )
        return 0

    validate_upgrade_type(analysis, args.upgrade_type)
    if getattr(args, "dry_run", False) or getattr(sys.stderr, "isatty", lambda: False)():
        render_shaft_upgrader_banner(stream=sys.stderr)
    print(f"{BRAND_NAME} project upgrade")
    print_analysis(analysis, version)
    log(f"Upgrade type: {args.upgrade_type}")
    runner = preferred_runner(analysis.runners)

    transformed = {
        pom: transform_pom_bytes(
            pom.read_bytes(),
            version,
            analysis.optional_modules,
            runner,
            analysis.allure_plan,
        )
        for pom in analysis.candidate_poms
    }
    source_migration = collect_source_migration(analysis, args.upgrade_type)
    if args.dry_run:
        return _print_upgrade_dry_run(analysis, version, transformed, source_migration)

    if not args.yes and not confirm_upgrade():
        log("Upgrade cancelled. No files were changed.")
        return 0

    compile_command = parse_compile_command(args.compile_command, analysis.project_root)
    log(f"Compile command: {' '.join(compile_command)}")
    repair_client = _configure_upgrade_repair_client(args)

    execution = execute_upgrade_transaction(
        analysis,
        version,
        compile_command,
        args.compile_timeout,
        repair_client=repair_client,
        skip_baseline_compile=args.skip_baseline_compile,
        upgrade_type=args.upgrade_type,
    )
    if args.report:
        write_report(args.report, analysis, version, execution)

    if execution.succeeded:
        return _report_upgrade_success(args, analysis, version, execution)

    if analysis.allure_plan.detected:
        adapter_summary = ", ".join(
            f"{artifact}:{version}" if version else artifact
            for artifact, version in analysis.allure_plan.adapters
        )
        log(
            "Compilation did not pass. All upgrade and AI repair changes were rolled back. "
            f"Allure version conflict: project adapters [{adapter_summary}] vs SHAFT Allure "
            f"{SHAFT_ALLURE_BOM_VERSION} (action={analysis.allure_plan.action})."
        )
    else:
        log("Compilation did not pass. All upgrade and AI repair changes were rolled back.")
    diagnostics = redact_secrets(execution.final_result.combined_output)
    if diagnostics:
        log(diagnostics[-4_000:])
    return 1


def main(argv: Sequence[str] | None = None) -> int:
    """CLI entry point."""
    raw = list(sys.argv[1:] if argv is None else argv)
    args = None
    try:
        args = parse_args(raw)
        command = getattr(args, "command", "upgrade")
        if command == "upgrade":
            code = run_upgrade(args)
            if code == 0 and not getattr(args, "dry_run", False):
                clear_heal_handoff(args.project)
            return code
        if command == "status":
            return cmd_status(args)
        if command == "doctor":
            return cmd_doctor(args)
        if command == "rollback":
            return cmd_rollback(args)
        raise UpgradeError(f"Unknown command: {command}")
    except KeyboardInterrupt:
        log("Upgrade interrupted.")
        return 130
    except Exception as exc:  # UpgradeError and unexpected failures share the CE heal handoff path
        log(f"Error: {exc}")
        command = getattr(args, "command", "upgrade") if args is not None else "upgrade"
        project = getattr(args, "project", None) if args is not None else None
        if command in {"upgrade", "rollback"} and project is not None and not getattr(args, "dry_run", False):
            handoff = write_heal_handoff(Path(project), command, raw, exc)
            if handoff is not None:
                log(f"Heal handoff written to {handoff}")
        return 1


if __name__ == "__main__":
    sys.exit(main())
