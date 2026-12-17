import ast
import importlib.util
import contextlib
import hashlib
import io
import shutil
import json
import os
import queue
import re
import ssl
import subprocess  # nosec B404 -- Windows junction test uses resolved System32 cmd.exe only.
import sys
import tempfile
import tomllib
import unittest
import urllib.error
import zipfile
from pathlib import Path
from unittest import mock

MODULE_PATH = Path(__file__).resolve().parents[2] / "scripts" / "mcp" / "install_shaft_agentic_tools.py"
REPO_ROOT = MODULE_PATH.parents[2]
sys.path.insert(0, str(REPO_ROOT))  # noqa: E402 - self-locating under python3 -I (#7197)
from scripts.ci.validate_skills import NON_SKILL_SUPPORT_DIRS  # noqa: E402


def _resolved(paths):
    """Canonicalize paths so macOS /var and Windows 8.3 short names compare equal."""
    return [Path(path).resolve() for path in paths]


def _overlay_or_repo(relative) -> Path:
    """Read a manifest path from the repo, or the harness overlay after #8057.

    ``Path.relative_to`` stringifies with backslashes on Windows. The manifest
    keys use forward slashes, so normalize before resolving against ``REPO_ROOT``.
    """
    text = str(relative).replace("\\", "/")
    path = REPO_ROOT / text
    if path.is_file() or not text.startswith("chaos-engine/"):
        return path
    return REPO_ROOT / ".chaos-engine" / text[len("chaos-engine/") :]
SPEC = importlib.util.spec_from_file_location("install_shaft_mcp", MODULE_PATH)
MODULE = importlib.util.module_from_spec(SPEC)
if SPEC.loader is None:
    raise ImportError(f"Unable to load {MODULE_PATH}")
SPEC.loader.exec_module(MODULE)


@contextlib.contextmanager
def temporary_environment(**values):
    original = {name: os.environ.get(name) for name in values}
    os.environ.update(values)
    try:
        yield
    finally:
        for name, value in original.items():
            if value is None:
                os.environ.pop(name, None)
            else:
                os.environ[name] = value


@contextlib.contextmanager
def temporary_current_directory(path: Path):
    original = Path.cwd()
    os.chdir(path)
    try:
        yield
    finally:
        os.chdir(original)


class _InteractiveStdin(io.StringIO):
    """A StringIO that reports isatty() == True, so choose_client() reads
    scripted answers via input() instead of failing the non-interactive check."""

    def isatty(self) -> bool:
        return True


@contextlib.contextmanager
def scripted_stdin(answer: str):
    original_stdin = MODULE.sys.stdin
    MODULE.sys.stdin = _InteractiveStdin(f"{answer}\n")
    try:
        yield
    finally:
        MODULE.sys.stdin = original_stdin


def _sandbox_home_env(fake_home: Path, **overrides: str) -> dict[str, str]:
    """Return HOME/XDG/Windows/bootstrap env vars isolated to ``fake_home``."""
    env = {
        "HOME": str(fake_home),
        "USERPROFILE": str(fake_home),
        "CODEX_HOME": str(fake_home / ".codex"),
        "GROK_HOME": str(fake_home / ".grok"),
        "COPILOT_HOME": str(fake_home / ".copilot"),
        "GEMINI_HOME": str(fake_home / ".gemini"),
        "WINDSURF_HOME": str(fake_home / ".codeium" / "windsurf"),
        "XDG_CONFIG_HOME": str(fake_home / ".config"),
        "XDG_DATA_HOME": str(fake_home / ".local" / "share"),
        "XDG_CACHE_HOME": str(fake_home / ".cache"),
        "SHAFT_MCP_BOOTSTRAP_HOME": str(fake_home / ".cache" / "shaft-mcp-bootstrap"),
        "CHAOS_ENGINE_SCOPE": "project",
        "APPDATA": str(fake_home / "AppData" / "Roaming"),
        "LOCALAPPDATA": str(fake_home / "AppData" / "Local"),
    }
    env.update(overrides)
    return env


@contextlib.contextmanager
def isolated_grok_env(root: Path, grok_home: Path | None = None, cwd: Path | None = None):
    grok_home = grok_home or (root / "grok-home")
    fake_home = root / "home"
    cwd = cwd or (root / "cwd")
    grok_home.mkdir(parents=True, exist_ok=True)
    fake_home.mkdir(parents=True, exist_ok=True)
    cwd.mkdir(parents=True, exist_ok=True)
    with temporary_environment(**_sandbox_home_env(fake_home, GROK_HOME=str(grok_home))), mock.patch.object(
        MODULE, "home", return_value=fake_home
    ), temporary_current_directory(cwd):
        yield grok_home, fake_home, cwd


class InstallShaftMcpTest(unittest.TestCase):
    def test_banner_is_not_repeated_after_bootstrap_banner(self):
        with temporary_environment(SHAFT_MCP_BOOTSTRAP_BANNER_SHOWN="1"):
            stderr = io.StringIO()
            with contextlib.redirect_stderr(stderr):
                MODULE.banner()

        self.assertEqual("", stderr.getvalue())

    def test_help_mentions_design_automation_reporting_stages(self):
        # Issue #5966 / S2-10 SC-002: agentic installer help lists three stages.
        buffer = io.StringIO()
        with self.assertRaises(SystemExit) as raised:
            with contextlib.redirect_stdout(buffer):
                MODULE.parse_args(["--help"])
        self.assertEqual(0, raised.exception.code)
        help_text = buffer.getvalue()
        for stage in ("Design", "Automation", "Reporting"):
            self.assertIn(stage, help_text, f"--help must mention {stage}")
        self.assertIn("Stage 3", help_text)
        self.assertIn("capture_", help_text)
        self.assertIn("shaft-cli capture", help_text)
        self.assertIn("shaft-cli codegen", help_text)
        self.assertNotIn("shaft capture", help_text)
        self.assertNotIn("shaft codegen", help_text)
        self.assertIn(MODULE.THREE_STAGE_UX_EPILOG.splitlines()[0], help_text)

    def test_shaft_developer_routing_lists_three_stage_cli_mcp_parity(self):
        # #5943 FR-003: shaft-developer routing names Design/Reporting MCP+CLI pairs.
        from pathlib import Path
        routing = Path(__file__).resolve().parents[2] / (
            "shaft-skills/shaft-developer/references/routing.md"
        )
        text = routing.read_text(encoding="utf-8")
        self.assertIn("Product stages (Design, Automation, Reporting)", text)
        self.assertIn("design_ingest", text)
        self.assertIn("shaft-cli design ingest", text)
        self.assertIn("report_history", text)
        self.assertIn("shaft-cli report history", text)
        self.assertIn("shaft-mcp", text)
        self.assertIn("ChaosEngine", text)


    def test_parse_runtime_dependency_manifest(self):
        manifest = (
            "The following files have been resolved:\n"
            "   org.example:runtime:jar:1.0.0:runtime -- module runtime\n"
            "   org.example:runtime:jar:1.0.0:runtime -- duplicate\n"
            "   org.example:native:jar:linux-x64:2.0.0:runtime\n"
            "   org.example:test-only:jar:1.0.0:test\n"
            "   org.example:pom-only:pom:1.0.0:runtime\n"
        )

        self.assertEqual(
            MODULE.parse_runtime_dependency_manifest(manifest),
            [
                ("org.example", "runtime", "1.0.0", None),
                ("org.example", "native", "2.0.0", "linux-x64"),
            ],
        )

    def test_parse_copilot_intellij_json_target(self):
        args = MODULE.parse_args(["--copilot-intellij", "--json"])

        self.assertEqual("copilot-intellij", args.client)
        self.assertTrue(args.json)

    def test_parse_rejects_conflicting_shaft_skills_flags(self):
        with self.assertRaises(MODULE.InstallError):
            MODULE.parse_args(["--codex", "--install-shaft-skills", "--skip-shaft-skills"])

    def test_parse_skills_only_without_client_on_non_interactive_stdin(self):
        original_stdin = MODULE.sys.stdin
        MODULE.sys.stdin = io.StringIO("")
        try:
            args = MODULE.parse_args(["--install-shaft-skills"])
        finally:
            MODULE.sys.stdin = original_stdin

        self.assertIsNone(args.client)
        self.assertFalse(args.install_mcp)
        self.assertTrue(args.install_shaft_skills)

    def test_parse_cli_only_without_client_on_non_interactive_stdin(self):
        original_stdin = MODULE.sys.stdin
        MODULE.sys.stdin = io.StringIO("")
        try:
            args = MODULE.parse_args(["--install-shaft-cli"])
        finally:
            MODULE.sys.stdin = original_stdin

        self.assertIsNone(args.client)
        self.assertFalse(args.install_mcp)
        self.assertTrue(args.install_shaft_cli)

    def test_parse_without_selector_requires_one_on_non_interactive_stdin(self):
        original_stdin = MODULE.sys.stdin
        MODULE.sys.stdin = io.StringIO("")
        try:
            with self.assertRaises(MODULE.InstallError) as failure:
                MODULE.parse_args([])
        finally:
            MODULE.sys.stdin = original_stdin

        self.assertIn("selector", str(failure.exception).lower())

    def test_parse_without_selector_interactively_asks_each_component(self):
        with scripted_stdin("\nn\n\n1"):
            args = MODULE.parse_args([])

        self.assertTrue(args.install_mcp)
        self.assertFalse(args.install_shaft_cli)
        self.assertTrue(args.install_shaft_skills)
        self.assertEqual("codex", args.client)

    # assert-justified: intellij-plugin target retired in Wave 4
    def test_parse_accepts_grok_client(self):
        args = MODULE.parse_args(["--client", "grok"])

        self.assertEqual("grok", args.client)
        self.assertIn("grok", MODULE.TARGETS)

    def test_parse_accepts_grok_flag(self):
        args = MODULE.parse_args(["--grok"])

        self.assertEqual("grok", args.client)

    def test_parse_accepts_antigravity_client(self):
        args = MODULE.parse_args(["--client", "antigravity"])

        self.assertEqual("antigravity", args.client)
        self.assertIn("antigravity", MODULE.TARGETS)

    def test_antigravity_skills_use_agents_directory(self):
        self.assertEqual((".agents/skills",), MODULE.SHAFT_SKILLS_NATIVE_DIRECTORIES["antigravity"])

    def test_configure_antigravity_writes_user_mcp_config(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            fake_home = root / "home"
            cwd = root / "cwd"
            fake_home.mkdir()
            cwd.mkdir()
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with temporary_environment(**_sandbox_home_env(fake_home)), mock.patch.object(
                MODULE, "home", return_value=fake_home
            ), temporary_current_directory(cwd):
                MODULE.configure_antigravity(java, args_file)
                config = fake_home / ".gemini" / "config" / "mcp_config.json"
                written = json.loads(config.read_text(encoding="utf-8"))
                MODULE.configure_antigravity(java, args_file)
                again = json.loads(config.read_text(encoding="utf-8"))
            entry = written["mcpServers"]["shaft-mcp"]
            self.assertEqual(str(java), entry["command"])
            self.assertEqual([f"@{args_file}"], entry["args"])
            self.assertEqual(written, again)

    def test_configure_antigravity_updates_workspace_config_that_already_names_shaft(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            fake_home = root / "home"
            cwd = root / "repo"
            (cwd / ".git").mkdir(parents=True)
            fake_home.mkdir()
            project = cwd / ".agents" / "mcp_config.json"
            project.parent.mkdir()
            project.write_text(
                json.dumps({"mcpServers": {"shaft-mcp": {"command": "old", "args": ["@old"]}, "other": {"command": "node"}}}),
                encoding="utf-8",
            )
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with temporary_environment(**_sandbox_home_env(fake_home)), mock.patch.object(
                MODULE, "home", return_value=fake_home
            ), temporary_current_directory(cwd):
                MODULE.configure_antigravity(java, args_file)
            parsed = json.loads(project.read_text(encoding="utf-8"))
            self.assertEqual(str(java), parsed["mcpServers"]["shaft-mcp"]["command"])
            self.assertEqual([f"@{args_file}"], parsed["mcpServers"]["shaft-mcp"]["args"])
            self.assertEqual("node", parsed["mcpServers"]["other"]["command"])
            self.assertFalse((fake_home / ".gemini" / "config" / "mcp_config.json").exists())

    def test_configuration_path_grok_uses_grok_home(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            grok_home = Path(temp_dir) / "grok-home"
            with temporary_environment(GROK_HOME=str(grok_home)):
                self.assertEqual(grok_home / "config.toml", MODULE.configuration_path("grok"))

    def test_configure_grok_writes_shaft_mcp_and_preserves_siblings(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                config = grok_home / "config.toml"
                config.write_text(
                    "[mcp_servers.other]\n"
                    'command = "npx"\n'
                    'api_key = "secret-do-not-touch"\n'
                    "\n"
                    "[ui]\n"
                    'permission_mode = "ask"\n',
                    encoding="utf-8",
                )
                java = root / "java"
                args_file = root / "shaft-mcp.args"
                MODULE.configure_grok(java, args_file)

            text = config.read_text(encoding="utf-8")
            self.assertIn("[mcp_servers.other]", text)
            self.assertIn('api_key = "secret-do-not-touch"', text)
            self.assertIn('permission_mode = "ask"', text)
            parsed = tomllib.loads(text)
            entry = parsed["mcp_servers"]["shaft-mcp"]
            self.assertEqual(str(java), entry["command"])
            self.assertEqual([f"@{args_file}"], entry["args"])
            self.assertEqual("npx", parsed["mcp_servers"]["other"]["command"])
            self.assertEqual("secret-do-not-touch", parsed["mcp_servers"]["other"]["api_key"])

    def test_configure_grok_is_idempotent(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                MODULE.configure_grok(java, args_file)
                first = (grok_home / "config.toml").read_text(encoding="utf-8")
                MODULE.configure_grok(java, args_file)
                second = (grok_home / "config.toml").read_text(encoding="utf-8")
            first_entry = tomllib.loads(first)["mcp_servers"]["shaft-mcp"]
            second_entry = tomllib.loads(second)["mcp_servers"]["shaft-mcp"]
            self.assertEqual(first_entry["command"], second_entry["command"])
            self.assertEqual(first_entry["args"], second_entry["args"])

    def test_configure_grok_fails_closed_on_invalid_toml(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            original = "this is not toml [\n"
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                config = grok_home / "config.toml"
                config.write_text(original, encoding="utf-8")
                with self.assertRaises(MODULE.InstallError):
                    MODULE.configure_grok(Path("java"), Path("shaft-mcp.args"))
            self.assertEqual(original, config.read_text(encoding="utf-8"))

    def test_grok_skills_use_grok_skills_directory(self):
        self.assertEqual((".grok/skills",), MODULE.SHAFT_SKILLS_NATIVE_DIRECTORIES["grok"])

    def test_project_candidates_grok_use_repo_config(self):
        directory = Path("repo")
        self.assertEqual([directory / ".grok" / "config.toml"], MODULE.project_candidates(directory, "grok"))

    def test_configure_grok_creates_config_when_missing_or_empty(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                MODULE.configure_grok(java, args_file)
                empty = root / "empty-home"
                empty.mkdir()
                (empty / "config.toml").write_text("", encoding="utf-8")
                with isolated_grok_env(root, grok_home=empty):
                    MODULE.configure_grok(java, args_file)
            parsed = tomllib.loads((grok_home / "config.toml").read_text(encoding="utf-8"))
            empty_parsed = tomllib.loads((empty / "config.toml").read_text(encoding="utf-8"))
            self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])
            self.assertTrue(parsed["mcp_servers"]["shaft-mcp"]["enabled"])
            self.assertEqual(str(java), empty_parsed["mcp_servers"]["shaft-mcp"]["command"])

    def test_configure_grok_fails_closed_on_inline_assignment(self):
        original = (
            'mcp_servers.shaft-mcp = { command = "old", args = ["@old"] }\n'
            'mcp_servers.other = { command = "npx", api_key = "secret-do-not-touch" }\n'
            'model = "keep-me"\n'
            "\n"
            "[ui]\n"
            'permission_mode = "ask"\n'
        )
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                config = grok_home / "config.toml"
                config.write_text(original, encoding="utf-8")
                with self.assertRaises(MODULE.InstallError):
                    MODULE.configure_grok(Path("java"), Path("shaft-mcp.args"))
            self.assertEqual(original, config.read_text(encoding="utf-8"))

    def test_configure_grok_fails_closed_on_nested_table(self):
        original = (
            "[mcp_servers]\n"
            'shaft-mcp = { command = "old", args = ["@old"] }\n'
            'other = { command = "npx" }\n'
        )
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                config = grok_home / "config.toml"
                config.write_text(original, encoding="utf-8")
                with self.assertRaises(MODULE.InstallError):
                    MODULE.configure_grok(Path("java"), Path("shaft-mcp.args"))
            self.assertEqual(original, config.read_text(encoding="utf-8"))

    def test_configure_grok_updates_project_config_instead_of_user(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            grok_home = root / "user-grok"
            project = root / "project"
            project_config = project / ".grok" / "config.toml"
            project_config.parent.mkdir(parents=True)
            project_config.write_text(
                '[mcp_servers.shaft-mcp]\ncommand = "old"\nargs = ["@old"]\n',
                encoding="utf-8",
            )
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_grok_env(root, grok_home=grok_home, cwd=project):
                MODULE.configure_grok(java, args_file)
            parsed = tomllib.loads(project_config.read_text(encoding="utf-8"))
            self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])
            self.assertEqual([f"@{args_file}"], parsed["mcp_servers"]["shaft-mcp"]["args"])
            self.assertFalse((grok_home / "config.toml").exists())

    def test_configure_grok_nested_project_form_fail_closes_without_user_write(self):
        original = (
            "[mcp_servers]\n"
            'shaft-mcp = { command = "old", args = ["@old"] }\n'
        )
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            grok_home = root / "user-grok"
            project = root / "project"
            project_config = project / ".grok" / "config.toml"
            project_config.parent.mkdir(parents=True)
            project_config.write_text(original, encoding="utf-8")
            with isolated_grok_env(root, grok_home=grok_home, cwd=project):
                with self.assertRaises(MODULE.InstallError):
                    MODULE.configure_grok(root / "java", root / "shaft-mcp.args")
            self.assertEqual(original, project_config.read_text(encoding="utf-8"))
            self.assertFalse((grok_home / "config.toml").exists())

    def test_configure_grok_ignores_shaft_mcp_above_the_git_root(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            outside = root / "outside"
            repo = outside / "repo"
            (repo / ".git").mkdir(parents=True)
            outside_config = outside / ".grok" / "config.toml"
            outside_config.parent.mkdir(parents=True)
            outside_config.write_text(
                '[mcp_servers.shaft-mcp]\ncommand = "outside-old"\nargs = ["@outside-old"]\n',
                encoding="utf-8",
            )
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_grok_env(root, cwd=repo) as (grok_home, _home, _cwd):
                MODULE.configure_grok(java, args_file)
            parsed = tomllib.loads((grok_home / "config.toml").read_text(encoding="utf-8"))
            outside_parsed = tomllib.loads(outside_config.read_text(encoding="utf-8"))
            self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])
            self.assertEqual("outside-old", outside_parsed["mcp_servers"]["shaft-mcp"]["command"])

    def test_configure_grok_prefers_grok_home_over_default_user_file(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_grok_env(root) as (grok_home, fake_home, _cwd):
                default_user = fake_home / ".grok" / "config.toml"
                default_user.parent.mkdir(parents=True)
                default_user.write_text(
                    '[mcp_servers.shaft-mcp]\ncommand = "home-old"\nargs = ["@home-old"]\n',
                    encoding="utf-8",
                )
                MODULE.configure_grok(java, args_file)
            parsed = tomllib.loads((grok_home / "config.toml").read_text(encoding="utf-8"))
            home_parsed = tomllib.loads(default_user.read_text(encoding="utf-8"))
            self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])
            self.assertEqual("home-old", home_parsed["mcp_servers"]["shaft-mcp"]["command"])

    def test_configure_grok_idempotent_keeps_siblings(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_grok_env(root) as (grok_home, _home, _cwd):
                config = grok_home / "config.toml"
                config.write_text(
                    "[mcp_servers.other]\n"
                    'command = "npx"\n'
                    'api_key = "secret-do-not-touch"\n',
                    encoding="utf-8",
                )
                java = root / "java"
                args_file = root / "shaft-mcp.args"
                MODULE.configure_grok(java, args_file)
                MODULE.configure_grok(java, args_file)
            parsed = tomllib.loads(config.read_text(encoding="utf-8"))
            self.assertEqual("npx", parsed["mcp_servers"]["other"]["command"])
            self.assertEqual("secret-do-not-touch", parsed["mcp_servers"]["other"]["api_key"])
            self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])

    def test_choose_client_error_uses_current_choice_count(self):
        stdout = io.StringIO()
        with scripted_stdin("0\n1"):
            with contextlib.redirect_stdout(stdout):
                chosen = MODULE.choose_client()
        self.assertEqual("codex", chosen)
        self.assertIn(f"1 to {len(MODULE.TARGET_CHOICES)}", stdout.getvalue())

    def test_has_agent_guidance_scaffold_requires_agents_md(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)

            self.assertFalse(MODULE.has_agent_guidance_scaffold(root))

            (root / "AGENTS.md").write_text("# Guidance\n", encoding="utf-8")
            self.assertTrue(MODULE.has_agent_guidance_scaffold(root))

    def test_agent_validation_script_files_includes_guidance_budget(self):
        # Regression test for issue #3363 bug 9: a fresh onboarding install used to
        # copy the validator scripts without the budget config they require,
        # making the onboarding-referenced `validate_agent_setup.py` crash with
        # FileNotFoundError on any project that installed them.
        self.assertIn("scripts/ci/agent_guidance_budget.json", MODULE.AGENT_VALIDATION_SCRIPT_FILES)

    def test_agent_validation_script_files_includes_ownership_validator_and_manifest(self):
        self.assertIn("scripts/ci/validate_agent_ownership.py", MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        self.assertIn("scripts/ci/agent_ownership.json", MODULE.AGENT_VALIDATION_SCRIPT_FILES)

    def test_agent_validation_script_files_excludes_retired_chaos_engine_files_and_exists_in_repo(self):
        self.assertNotIn("README.md", MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        for retired in (
            "chaos-engine/dependencies.json",
            "chaos-engine/hooks/kernel.py",
            "chaos-engine/hooks/lifecycle.py",
            "chaos-engine/hooks/reflection.py",
        ):
            self.assertNotIn(retired, MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        self.assertIn("chaos-engine/README.md", MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        missing = [
            relative
            for relative in MODULE.AGENT_VALIDATION_SCRIPT_FILES
            if not (REPO_ROOT / relative).is_file()
        ]
        self.assertEqual([], missing)

    def test_agent_validation_manifest_ships_every_module_the_validator_imports(self):
        # Same class of defect as issue #3363 bug 9, one level up: the manifest
        # copies validate_agent_setup.py into a user's project, so any sibling
        # module it imports at module scope must travel with it or the
        # installed validator dies on ImportError. Checked by reading the real
        # import statements rather than by listing them again here.
        shipped = set(MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        self.assertEqual(self.agent_validation_manifest_missing_imports(shipped), [])

    def test_agent_validation_manifest_guard_detects_parenthesized_import_omission(self):
        shipped = set(MODULE.AGENT_VALIDATION_SCRIPT_FILES)
        shipped.remove("scripts/ci/worktree_hygiene.py")

        self.assertIn(
            "scripts/ci/validate_agent_setup.py imports scripts.ci.worktree_hygiene",
            self.agent_validation_manifest_missing_imports(shipped),
        )

    def test_overlay_or_repo_maps_windows_chaos_engine_separators(self):
        found = _overlay_or_repo("chaos-engine\\README.md")
        self.assertEqual(found, REPO_ROOT / "chaos-engine" / "README.md")
        self.assertTrue(found.is_file(), found)
        owned = _overlay_or_repo(Path("scripts") / "ci" / "agent_ownership.json")
        self.assertEqual(owned, REPO_ROOT / "scripts" / "ci" / "agent_ownership.json")
        self.assertTrue(owned.is_file(), owned)

    def test_downloaded_agent_validation_bundle_validates_from_isolated_project(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            target = Path(temp_dir).resolve()
            (target / "AGENTS.md").write_text("# Installed guidance\n", encoding="utf-8")
            adopter_readme = "# Adopter project\n\nKeep this content.\n"
            (target / "README.md").write_text(adopter_readme, encoding="utf-8")
            retired = target / "scripts" / "agents" / "learning_loop.py"
            retired.parent.mkdir(parents=True)
            retired.write_text("# installer-owned retired controller\n", encoding="utf-8")

            def install_repository_file(_url, destination, _label, **_kwargs):
                relative = destination.relative_to(target)
                destination.parent.mkdir(parents=True, exist_ok=True)
                destination.write_bytes(_overlay_or_repo(relative).read_bytes())

            with mock.patch.object(MODULE, "download_file", side_effect=install_repository_file):
                MODULE.download_agent_validation_script_files(target)

            self.assertTrue((target / "scripts" / "agents" / "learning_session.py").is_file())
            self.assertFalse(retired.exists())
            self.assertTrue((target / "scripts" / "ci" / "agent_ownership.json").is_file())
            self.assertEqual(adopter_readme, (target / "README.md").read_text(encoding="utf-8"))
            command = (
                "import sys; "
                f"sys.path.insert(0, {str(target)!r}); "
                "import scripts.agents.guard; "
                "import scripts.ci.validate_agent_setup as validator; "
                "import scripts.ci.validate_agent_ownership; "
                f"validator.validate_repository(validator.Path({str(target)!r}), run_external=False)"
            )
            completed = subprocess.run(  # nosec B603 - fixed interpreter and generated local import script.
                [sys.executable, "-I", "-S", "-c", command],
                cwd=target,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(0, completed.returncode, completed.stderr)

    @staticmethod
    def agent_validation_manifest_missing_imports(shipped):
        missing = set()
        repository_root = Path(__file__).resolve().parents[2]

        def module_file(module):
            relative = module.replace(".", "/") + ".py"
            return relative if (repository_root / relative).is_file() else None

        for relative in sorted(shipped):
            if not relative.endswith(".py"):
                continue
            tree = ast.parse(_overlay_or_repo(relative).read_text(encoding="utf-8"), filename=relative)
            for node in ast.walk(tree):
                dependencies = []
                if isinstance(node, ast.Import):
                    dependencies.extend(
                        dependency
                        for alias in node.names
                        if alias.name.startswith("scripts.")
                        and (dependency := module_file(alias.name)) is not None
                    )
                elif (isinstance(node, ast.ImportFrom)
                      and node.level == 0
                      and node.module
                      and node.module.startswith("scripts.")):
                    direct = module_file(node.module)
                    if direct is not None:
                        dependencies.append(direct)
                    else:
                        dependencies.extend(
                            dependency
                            for alias in node.names
                            if alias.name != "*"
                            and (dependency := module_file(
                                node.module + "." + alias.name)) is not None
                        )
                for dependency in dependencies:
                    if dependency not in shipped:
                        missing.add(
                            f"{relative} imports {dependency[:-3].replace('/', '.')}")
        return sorted(missing)

    # assert-justified: intellij-plugin menu section retired in Wave 4
    def test_render_client_menu_lists_all_targets_contiguously(self):
        lines = MODULE.render_client_menu()

        self.assertIn("AI agents:", lines)
        numbered_lines = [line.strip() for line in lines if line.strip()[:1].isdigit()]
        expected_numbered_lines = [
            f"{index}. {label}" for index, (_, label) in enumerate(MODULE.TARGET_CHOICES, start=1)
        ]
        self.assertEqual(expected_numbered_lines, numbered_lines)

    def test_choose_client_numeric_and_name_input_resolve_to_same_target(self):
        last_index = str(len(MODULE.TARGET_CHOICES))
        last_target = MODULE.TARGET_CHOICES[-1][0]
        results = []
        for answer in (last_index, last_target):
            with scripted_stdin(answer):
                with contextlib.redirect_stdout(io.StringIO()):
                    results.append(MODULE.choose_client())

        self.assertEqual([last_target, last_target], results)

    def test_choose_client_prints_the_grouped_menu(self):
        stdout = io.StringIO()
        with scripted_stdin("6"):
            with contextlib.redirect_stdout(stdout):
                MODULE.choose_client()

        printed_lines = stdout.getvalue().splitlines()
        for line in MODULE.render_client_menu():
            self.assertIn(line, printed_lines)

    def test_client_selection_does_not_implicitly_select_skills(self):
        args = MODULE.parse_args(["--copilot-intellij"])

        self.assertFalse(MODULE.should_install_shaft_skills(args, Path("project").resolve()))

    def test_skip_shaft_skills_flag_disables_install(self):
        args = MODULE.parse_args(["--copilot-intellij", "--skip-shaft-skills"])

        self.assertFalse(MODULE.should_install_shaft_skills(args, Path("project").resolve()))

    def test_skills_only_install_avoids_runtime_version_and_mcp_configuration(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_client_home(root) as (_fake_home, project), mock.patch.object(
                MODULE, "application_data_root", return_value=root / "app-data"
            ):
                args = MODULE.parse_args(["--install-shaft-skills", "--json"])
                installed = project / MODULE.SHAFT_SKILLS_DIRECTORY
                calls = []
                originals = {
                    "install_shaft_skills": MODULE.install_shaft_skills,
                    "get_java25": MODULE.get_java25,
                    "resolve_shaft_mcp_version": MODULE.resolve_shaft_mcp_version,
                    "configure_client": MODULE.configure_client,
                }

                def install_skills(current_directory, _root, client):
                    calls.append(("skills", current_directory, client))
                    installed.mkdir()
                    return [installed]

                def unexpected(name):
                    def fail_if_called(*_args, **_kwargs):
                        self.fail(f"{name} must not run for a skills-only install")
                    return fail_if_called

                MODULE.install_shaft_skills = install_skills
                MODULE.get_java25 = unexpected("Java setup")
                MODULE.resolve_shaft_mcp_version = unexpected("MCP version resolution")
                MODULE.configure_client = unexpected("MCP client configuration")
                stdout = io.StringIO()
                try:
                    with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(io.StringIO()):
                        MODULE.install(args)
                finally:
                    for name, original in originals.items():
                        setattr(MODULE, name, original)

            self.assertEqual([("skills", project.resolve(), None)], calls)
            result = json.loads(stdout.getvalue())
            self.assertEqual({"shaftSkills": {
                "installed": True,
                "path": str(installed),
                "paths": [str(installed)],
            }}, result["components"])
            self.assertNotIn("client", result)
            self.assertNotIn("server", result)
            self.assertTrue((root / "app-data" / MODULE.RECEIPT_NAME).is_file())

    def test_cli_only_install_uses_runtime_without_mcp_client_configuration(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_client_home(root) as (fake_home, _cwd), mock.patch.object(
                MODULE, "application_data_root", return_value=root / "app-data"
            ), mock.patch.object(
                MODULE, "shaft_cli_application_data_root", return_value=root / "cli-app-data"
            ):
                args = MODULE.parse_args(["--install-shaft-cli"])
                java = root / "java"
                jar = root / "shaft-mcp.jar"
                cli_jar = root / "shaft-cli.jar"
                args_file = root / "shaft-mcp.args"
                launcher = root / "shaft-cli"
                launcher.write_text("#!/bin/sh\n", encoding="utf-8")
                calls = []
                originals = {
                    name: getattr(MODULE, name)
                    for name in (
                        "bootstrap_root", "get_java25", "java_home_for", "resolve_shaft_mcp_version",
                        "install_shaft_mcp_jar", "install_runtime_dependencies", "write_launcher_args",
                        "probe_stdio", "install_shaft_cli_jar", "write_shaft_cli_launcher",
                        "configure_client", "install_shaft_skills",
                    )
                }

                MODULE.bootstrap_root = lambda: root / "bootstrap"
                MODULE.get_java25 = lambda _root: java
                MODULE.java_home_for = lambda _java: root
                MODULE.resolve_shaft_mcp_version = lambda *_args: "1.0.0"
                MODULE.install_shaft_mcp_jar = lambda *_args: jar
                MODULE.install_runtime_dependencies = lambda *_args: []
                MODULE.write_launcher_args = lambda *_args: args_file
                MODULE.probe_stdio = lambda *_args: calls.append("probe")
                MODULE.install_shaft_cli_jar = lambda *_args: cli_jar
                MODULE.write_shaft_cli_launcher = lambda *_args: launcher
                MODULE.configure_client = lambda *_args: self.fail("CLI-only must not configure an MCP client")
                MODULE.install_shaft_skills = lambda *_args: self.fail("CLI-only must not install skills")
                try:
                    with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                        MODULE.install(args)
                finally:
                    for name, original in originals.items():
                        setattr(MODULE, name, original)

            self.assertEqual(["probe"], calls)
            self.assertTrue((root / "app-data" / MODULE.RECEIPT_NAME).is_file())
            if MODULE.system_name() != "Windows":
                self.assertIn(str(launcher), (fake_home / ".local" / "bin" / "shaft").read_text(encoding="utf-8"))
                self.assertIn(str(launcher), (fake_home / ".local" / "bin" / "shaft-cli").read_text(encoding="utf-8"))

    def test_wrappers_forward_arguments_without_implicit_skills_selection(self):
        shell = (MODULE_PATH.parent / "install-shaft-agentic-tools.sh").read_text(encoding="utf-8")
        powershell = (MODULE_PATH.parent / "install-shaft-agentic-tools.ps1").read_text(encoding="utf-8")

        self.assertIn('exec "$python_path" "$python_script" "$@"', shell)
        self.assertNotIn('set -- "$@" --install-shaft-skills', shell)
        self.assertIn("$installerArguments += $Arguments", powershell)
        self.assertNotIn('$installerArguments += @("--install-shaft-skills")', powershell)

    def test_install_shaft_skills_copies_package_to_native_codex_directory(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with temporary_environment(CHAOS_ENGINE_SCOPE="project"), temporary_current_directory(root):
                installed = MODULE.install_shaft_skills(Path.cwd(), root / "bootstrap", "codex")

            self.assertEqual(_resolved([root / ".agents" / "skills"]), _resolved(installed))
            self.assertTrue((installed[0] / "shaft-developer" / "SKILL.md").is_file())
            self.assertTrue((installed[0] / "shaft-developer" / "agents" / "openai.yaml").is_file())
            self.assertEqual(1, len(list(installed[0].glob("*/SKILL.md"))))

    def test_install_shaft_skills_without_client_covers_all_native_roots(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with temporary_environment(CHAOS_ENGINE_SCOPE="project"):
                installed = MODULE.install_shaft_skills(root, root / "bootstrap", None)

            self.assertEqual(_resolved([
                root / ".agents" / "skills",
                root / ".claude" / "skills",
                root / ".grok" / "skills",
                root / ".opencode" / "skills",
            ]), _resolved(installed))
            for target in installed:
                self.assertTrue((target / "shaft-developer" / "SKILL.md").is_file())
                self.assertEqual(1, len(list(target.glob("*/SKILL.md"))))

    def test_install_shaft_skills_prunes_identical_github_copies_but_keeps_user_skills(self):
        # #6817: one canonical copy; stale `.github/skills` pack copies go, edited/user skills stay.
        with tempfile.TemporaryDirectory() as temp_dir, temporary_environment(CHAOS_ENGINE_SCOPE="project"):
            root = Path(temp_dir)
            first = MODULE.install_shaft_skills(root, root / "bootstrap", None)
            legacy = root / ".github" / "skills"
            shutil.copytree(first[0] / "shaft-developer", legacy / "shaft-developer")
            edited = legacy / "shaft-mcp"
            edited.mkdir(parents=True)
            (edited / "SKILL.md").write_text("locally edited\n", encoding="utf-8")
            (legacy / "my-skill").mkdir()
            (legacy / "my-skill" / "SKILL.md").write_text("mine\n", encoding="utf-8")

            MODULE.install_shaft_skills(root, root / "bootstrap", None)

            self.assertFalse((legacy / "shaft-developer").exists())
            self.assertTrue((legacy / "shaft-mcp" / "SKILL.md").is_file())
            self.assertTrue((legacy / "my-skill" / "SKILL.md").is_file())

    def test_copilot_uses_the_canonical_agents_skills_root(self):
        self.assertEqual((".agents/skills",), MODULE.SHAFT_SKILLS_NATIVE_DIRECTORIES["copilot"])
        self.assertNotIn(".github/skills", MODULE.SHAFT_SKILLS_ALL_NATIVE_DIRECTORIES)

    def test_prune_old_versions_keeps_newest_protected_and_referenced(self):
        # #6820
        with tempfile.TemporaryDirectory() as temp_dir:
            versions = Path(temp_dir) / "versions"
            for name in ("10.3.20260824", "10.3.20260826", "10.4.20261003", "10.4.20261009", "10.4.20261010"):
                (versions / name).mkdir(parents=True)
            referenced = f"args = [\"@{versions / '10.3.20260826' / 'shaft-mcp.args'}\"]"
            with contextlib.redirect_stderr(io.StringIO()), contextlib.redirect_stdout(io.StringIO()):
                dry = MODULE.prune_old_versions(versions, {"10.4.20261010"}, 2, referenced, dry_run=True)
                self.assertEqual(5, len(list(versions.iterdir())))
                removed = MODULE.prune_old_versions(versions, {"10.4.20261010"}, 2, referenced)
            self.assertEqual(dry, removed)
            self.assertEqual(sorted(p.name for p in versions.iterdir()),
                             ["10.3.20260826", "10.4.20261009", "10.4.20261010"])
            self.assertEqual([], MODULE.prune_old_versions(versions, set(), 0, ""))

    def test_host_config_pointing_at_older_version_is_stale(self):
        # #6819
        record = {"argsFile": "/x/shaft-mcp/versions/10.4.20261009/shaft-mcp.args"}
        self.assertIn("10.4.20261009", MODULE.host_config_staleness(record, {"version": "10.4.20261010"}))
        self.assertIsNone(MODULE.host_config_staleness(record, {"version": "10.4.20261009"}))

    def test_validation_scripts_are_opt_in(self):
        # #6818: AGENTS.md alone no longer pulls chaos-engine/ and scripts/ into a consumer project.
        args = MODULE.build_install_parser().parse_args(["--install-shaft-skills"])
        self.assertFalse(args.install_validation_scripts)
        self.assertEqual(MODULE.DEFAULT_KEPT_VERSIONS, args.keep_versions)

    def test_install_shaft_skills_removes_only_owned_retired_skill_directories_idempotently(self):
        previously_retired = {
            "act-as-shaft-dev",
            "analyzing-shaft-failures",
            "choosing-shaft-locators",
            "planning-shaft-tests",
            "recording-shaft-tests-with-mcp",
            "verifying-and-applying-shaft-changes",
            "writing-shaft-tests",
        }
        retired = MODULE.RETIRED_SHAFT_SKILL_DIRECTORIES
        demoted = {name for name in retired if name.startswith("shaft-")}
        self.assertEqual(previously_retired, retired - demoted)
        self.assertEqual(36, len(demoted))
        self.assertEqual(7, len(previously_retired))
        self.assertEqual(6, len(MODULE.LEGACY_SKILL_CLEANUP_ROOTS))
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            for relative in MODULE.LEGACY_SKILL_CLEANUP_ROOTS:
                target = root / relative
                for name in retired:
                    owned = target / name
                    (owned / "agents").mkdir(parents=True)
                    (owned / "SKILL.md").write_text(
                        f"---\nname: {name}\n---\n# Retired SHAFT skill\n", encoding="utf-8")
                    (owned / "agents" / "openai.yaml").write_text("interface: {}\n", encoding="utf-8")
                custom = target / "custom-skill"
                custom.mkdir(parents=True)
                (custom / "SKILL.md").write_text(
                    f"---\nname: custom-skill\n---\n# mine in {relative}\n", encoding="utf-8")
            protected = root / ".claude" / "skills" / "writing-shaft-tests"
            shutil.rmtree(protected)
            protected.mkdir(parents=True)
            (protected / "SKILL.md").write_text(
                "---\nname: writing-shaft-tests\n---\n# User-owned skill\n", encoding="utf-8")
            notes = root / ".agents" / "skills" / "user-notes.md"
            notes.write_text("keep me too", encoding="utf-8")

            with temporary_environment(CHAOS_ENGINE_SCOPE="project"):
                first = MODULE.install_shaft_skills(root, root / "bootstrap", None)
                second = MODULE.install_shaft_skills(root, root / "bootstrap", None)

            self.assertEqual(_resolved([
                root / ".agents" / "skills",
                root / ".claude" / "skills",
                root / ".grok" / "skills",
                root / ".opencode" / "skills",
            ]), _resolved(first))
            self.assertEqual(first, second)
            for relative in MODULE.LEGACY_SKILL_CLEANUP_ROOTS:
                target = root / relative
                for name in retired:
                    candidate = target / name
                    if candidate == protected:
                        continue
                    self.assertFalse(candidate.exists(), candidate)
                self.assertEqual(
                    f"---\nname: custom-skill\n---\n# mine in {relative}\n",
                    (target / "custom-skill" / "SKILL.md").read_text(encoding="utf-8"),
                )
            self.assertTrue(protected.is_dir())
            self.assertFalse((protected / "agents").exists())
            self.assertEqual("keep me too", notes.read_text(encoding="utf-8"))
            self.assertTrue((root / ".agents" / "skills" / "shaft-developer" / "SKILL.md").is_file())
            installed_names = {
                path.parent.name for path in (root / ".agents" / "skills").glob("*/SKILL.md")
            }
            self.assertIn("shaft-developer", installed_names)
            self.assertIn("custom-skill", installed_names)
            self.assertTrue(installed_names.isdisjoint(demoted))

    def test_remove_retired_shaft_skills_keeps_tree_when_a_nested_entry_is_a_symlink(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            retired = root / ".agents" / "skills" / "shaft-cli"
            (retired / "agents").mkdir(parents=True)
            (retired / "SKILL.md").write_text("---\nname: shaft-cli\n---\n", encoding="utf-8")
            (retired / "agents" / "openai.yaml").write_text("interface: {}\n", encoding="utf-8")
            secret = root / "secret.txt"
            secret.write_text("do-not-delete", encoding="utf-8")
            try:
                (retired / "leak").symlink_to(secret)
            except OSError as error:
                self.skipTest(f"symlinks unavailable: {error}")

            MODULE.remove_retired_shaft_skills(root / ".agents" / "skills")

            self.assertEqual("do-not-delete", secret.read_text(encoding="utf-8"))
            self.assertTrue(retired.is_dir())
            self.assertTrue((retired / "leak").is_symlink())

    def test_install_shaft_skills_rejects_linked_native_parent_before_legacy_cleanup(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            external = root / "external"
            legacy = external / "skills" / "writing-shaft-tests"
            (legacy / "agents").mkdir(parents=True)
            (legacy / "SKILL.md").write_text(
                "---\nname: writing-shaft-tests\n---\n# Retired SHAFT skill\n", encoding="utf-8")
            (legacy / "agents" / "openai.yaml").write_text("interface: {}\n", encoding="utf-8")
            os.symlink(external, root / ".agents", target_is_directory=True)

            with temporary_environment(CHAOS_ENGINE_SCOPE="project"), \
                    self.assertRaisesRegex(MODULE.InstallError, "linked native skill path"):
                MODULE.install_shaft_skills(root, root / "bootstrap", "codex")

            self.assertTrue(legacy.is_dir())
            self.assertFalse((external / "skills" / "shaft-developer").exists())

    @unittest.skipUnless(os.name == "nt", "Windows junctions only")
    def test_install_shaft_skills_rejects_junctioned_native_parent_without_path_is_junction(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            external = root / "external"
            legacy = external / "skills" / "writing-shaft-tests"
            (legacy / "agents").mkdir(parents=True)
            (legacy / "SKILL.md").write_text(
                "---\nname: writing-shaft-tests\n---\n# Retired SHAFT skill\n", encoding="utf-8")
            (legacy / "agents" / "openai.yaml").write_text("interface: {}\n", encoding="utf-8")
            command_processor = (
                Path(os.environ["SystemRoot"]) / "System32" / "cmd.exe"
            ).resolve(strict=True)
            result = subprocess.run(  # nosec B603 -- resolved OS binary, fixed switches, trusted temporary paths.
                [str(command_processor), "/d", "/c", "mklink", "/J", str(root / ".agents"), str(external)],
                capture_output=True, text=True, check=False)
            if result.returncode != 0:
                self.skipTest(f"filesystem does not support junctions: {result.stderr.strip()}")
            path_is_junction = getattr(Path, "is_junction", None)
            if path_is_junction is not None:
                delattr(Path, "is_junction")
            try:
                with temporary_environment(CHAOS_ENGINE_SCOPE="project"), \
                        self.assertRaisesRegex(MODULE.InstallError, "linked native skill path"):
                    MODULE.install_shaft_skills(root, root / "bootstrap", "codex")
            finally:
                if path_is_junction is not None:
                    setattr(Path, "is_junction", path_is_junction)

            self.assertTrue(legacy.is_dir())
            self.assertFalse((external / "skills" / "shaft-developer").exists())

    def test_install_shaft_skills_downloads_raw_files_without_repo_archive(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            calls = []
            original_local_source = MODULE.local_shaft_skills_source
            original_download_file = MODULE.download_file
            original_discovery = MODULE.remote_shaft_skill_entries

            def no_local_source():
                return None

            remote_files = (
                "INVENTORY.md",
                "QUALITY.md",
                "quality-review.json",
                "evaluation-prompts.md",
                "ce-pack/profile.json",
                "ce-addons/note.md",
                "references/shaft-mcp-tools.md",
                "shaft-developer/SKILL.md",
                "shaft-developer/agents/openai.yaml",
                "shaft-mcp/SKILL.md",
            )
            consumer_files = (
                "shaft-developer/SKILL.md",
                "shaft-developer/agents/openai.yaml",
            )

            def fake_download(url, target, label, **_kwargs):
                calls.append(url)
                self.assertNotIn("/archive/", url)
                self.assertIn("/shaft-skills/", url)
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text(f"{label}\n", encoding="utf-8")

            MODULE.local_shaft_skills_source = no_local_source
            MODULE.download_file = fake_download
            MODULE.remote_shaft_skill_entries = lambda: tuple((relative, "") for relative in remote_files)
            try:
                with temporary_environment(CHAOS_ENGINE_SCOPE="project"):
                    installed = MODULE.install_shaft_skills(
                        root / "project", root / "bootstrap", "claude")
            finally:
                MODULE.local_shaft_skills_source = original_local_source
                MODULE.download_file = original_download_file
                MODULE.remote_shaft_skill_entries = original_discovery

            self.assertEqual(len(consumer_files), len(calls))
            self.assertEqual(
                _resolved([root / "project" / ".claude" / "skills"]),
                _resolved(installed),
            )
            self.assertTrue((installed[0] / "shaft-developer" / "SKILL.md").is_file())
            self.assertTrue((installed[0] / "shaft-developer" / "agents" / "openai.yaml").is_file())
            self.assertFalse((installed[0] / "shaft-mcp").exists())
            self.assertFalse((installed[0] / "ce-pack").exists())
            self.assertFalse((installed[0] / "ce-addons").exists())
            self.assertFalse((installed[0] / "INVENTORY.md").exists())
            self.assertFalse((installed[0] / "references").exists())
            self.assertEqual(1, len(list(installed[0].glob("*/SKILL.md"))))

    def test_stale_skill_file_is_downloaded_once_and_a_matching_blob_is_kept(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            target = root / "skills"
            relative = "shaft-developer/SKILL.md"
            kept = "shaft-developer/agents/openai.yaml"
            destination = target / relative
            kept_destination = target / kept
            destination.parent.mkdir(parents=True)
            destination.write_text("stale skill\n", encoding="utf-8")
            wanted = root / "wanted.md"
            wanted.write_text("current skill\n", encoding="utf-8")
            needed = MODULE._git_blob_sha1(wanted)
            kept_destination.parent.mkdir(parents=True, exist_ok=True)
            kept_destination.write_bytes(b"already current\n")
            kept_sha = MODULE._git_blob_sha1(kept_destination)
            calls = []
            original_entries = MODULE.remote_shaft_skill_entries
            original_download = MODULE.download_file

            def entries():
                return ((relative, needed), (kept, kept_sha))

            def fake_download(_url, output, _label, **_kwargs):
                calls.append(output.name)
                output.parent.mkdir(parents=True, exist_ok=True)
                output.write_bytes(wanted.read_bytes())

            MODULE.remote_shaft_skill_entries = entries
            MODULE.download_file = fake_download
            try:
                with temporary_environment(SHAFT_MCP_INSTALLER_REFRESH=""):
                    MODULE.download_shaft_skills_files(target)
                    MODULE.download_shaft_skills_files(target)
            finally:
                MODULE.remote_shaft_skill_entries = original_entries
                MODULE.download_file = original_download

            self.assertEqual(["SKILL.md"], calls)
            self.assertEqual(wanted.read_bytes(), destination.read_bytes())
            self.assertEqual(b"already current\n", kept_destination.read_bytes())

    def test_remote_manifest_discovery_filters_to_complete_skill_pack(self):
        tree = {"truncated": False, "tree": [
            {"path": "README.md", "type": "blob"},
            {"path": "shaft-skills/INVENTORY.md", "type": "blob"},
            {"path": "shaft-skills/QUALITY.md", "type": "blob"},
            {"path": "shaft-skills/quality-review.json", "type": "blob"},
            {"path": "shaft-skills/evaluation-prompts.md", "type": "blob"},
            {"path": "shaft-skills/ce-pack/profile.json", "type": "blob"},
            {"path": "shaft-skills/ce-addons/note.md", "type": "blob"},
            {"path": "shaft-skills/references/shaft-mcp-tools.md", "type": "blob"},
            {"path": "shaft-skills/shaft-developer/SKILL.md", "type": "blob"},
            {"path": "shaft-skills/shaft-developer/references/routing.md", "type": "blob"},
            {"path": "shaft-skills/shaft-mcp/SKILL.md", "type": "blob"},
            {"path": "shaft-skills/shaft-mcp/agents/openai.yaml", "type": "blob"},
            {"path": "shaft-skills/unrelated/note.md", "type": "blob"},
        ]}

        with temporary_environment(SHAFT_MCP_INSTALLER_REF="10.4.20261211"):
            with mock.patch.object(MODULE, "download_bytes", return_value=json.dumps(tree).encode()):
                discovered = MODULE.remote_shaft_skill_files()

        self.assertEqual((
            "shaft-developer/SKILL.md",
            "shaft-developer/references/routing.md",
        ), discovered)

    def test_shaft_skills_dynamic_manifest_is_sorted_and_complete(self):
        source = MODULE.local_shaft_skills_source()
        self.assertIsNotNone(source, "repo checkout should be detected as a shaft-skills source")
        manifest = MODULE.shaft_skill_files(source)

        self.assertEqual(tuple(sorted(manifest)), manifest)
        self.assertEqual(1, sum(relative.endswith("/SKILL.md") for relative in manifest))
        for relative in manifest:
            self.assertTrue((source / relative).is_file(), f"manifest entry missing on disk: {relative}")

    def test_every_repo_skill_directory_and_support_file_is_in_dynamic_manifest(self):
        source = MODULE.local_shaft_skills_source()
        self.assertIsNotNone(source, "repo checkout should be detected as a shaft-skills source")
        manifest = set(MODULE.shaft_skill_files(source))
        developer = source / "shaft-developer"
        for file in developer.rglob("*"):
            if not file.is_file():
                continue
            relative = file.relative_to(source).as_posix()
            if file.name in MODULE.CONSUMER_SKILL_EXCLUDED:
                self.assertNotIn(relative, manifest)
            else:
                self.assertIn(relative, manifest, f"shaft-developer file missing: {relative}")
        for relative in manifest:
            self.assertTrue(relative.startswith("shaft-developer/") or relative == "skill-index.json" or (relative.startswith("cache/") and relative.endswith(".digest.json")), relative)
            self.assertFalse(relative.startswith("ce-pack/") or relative.startswith("ce-addons/"), relative)
            self.assertNotIn(relative.rsplit("/", 1)[-1], MODULE.CONSUMER_SKILL_EXCLUDED)
        self.assertEqual(1, sum(relative.endswith("/SKILL.md") for relative in manifest))

    def test_marketplace_lists_every_canonical_skill_directory(self):
        """Directories first, `SKILL.md` required second, diff third (#4511).

        Deriving the on-disk set FROM `*/SKILL.md` meant a `shaft-skills/`
        directory that never got one -- half-authored, or one whose `SKILL.md`
        was deleted or renamed -- never entered the set, so it could not be
        reported as unlisted by the diff built from it. Enumerating the
        directories and requiring the file the other way round catches it
        before the diff runs, which is the inversion `test_validate_skills.py`
        took in #4501. That module's copy of this assertion runs on the
        `agent-harness` leg; this one runs on `installer-verify`, gated by the
        `intellij` path filter, so both need it.

        Directories are sorted as `Path` objects, not as names, because the
        comparison list they feed is ordered and sorting `<dir>` reproduces the
        order sorting `<dir>/SKILL.md` produced exactly -- the suffix is
        constant. The `Path`-vs-string ordering difference between the two
        modules is latent while every skill name is lowercase and stays tracked
        separately rather than converged here.
        """
        source = MODULE.local_shaft_skills_source()
        marketplace = json.loads((REPO_ROOT / ".claude-plugin" / "marketplace.json")
                                 .read_text(encoding="utf-8"))
        listed = next(
            plugin["skills"]
            for plugin in marketplace["plugins"]
            if plugin.get("name") == "shaft-skills"
        )
        directories = sorted(
            entry for entry in source.iterdir()
            if entry.is_dir() and entry.name not in NON_SKILL_SUPPORT_DIRS
        )
        self.assertEqual(
            [],
            [entry.name for entry in directories if not (entry / "SKILL.md").is_file()],
            "every shaft-skills/ directory must hold a SKILL.md to be installable",
        )
        expected = [f"./{entry.name}" for entry in directories]

        self.assertEqual(["./shaft-developer"], expected)
        self.assertEqual(expected, listed)
        self.assertEqual("./shaft-skills", next(
            plugin["source"] for plugin in marketplace["plugins"] if plugin.get("name") == "shaft-skills"
        ))
        for plugin in marketplace["plugins"]:
            source = plugin.get("source", "")
            self.assertFalse(str(source).startswith("./plugins/"), source)
            for skill in plugin.get("skills", []):
                self.assertFalse(str(skill).startswith("./plugins/"), skill)
        pom = (REPO_ROOT / "shaft-mcp" / "pom.xml").read_text(encoding="utf-8")
        self.assertIn("<include>shaft-developer/**/*</include>", pom)
        self.assertNotIn("<include>ce-pack", pom)
        self.assertNotIn("<include>ce-addons", pom)
        release = json.loads((REPO_ROOT / "agent-plugins" / "release.json").read_text(encoding="utf-8"))
        version = next(item["version"] for item in release["packages"] if item["name"] == "shaft-skills")
        compatibility = (REPO_ROOT / "agent-plugins" / "shaft-skills" / "COMPATIBILITY.md").read_text(encoding="utf-8")
        self.assertIn(f"`shaft-skills` {version}", compatibility)

    def test_readme_routes_agent_setup_without_website_subpaths(self):
        readme = (REPO_ROOT / "README.md").read_text(encoding="utf-8")

        self.assertIn("`$shaft-developer`", readme)
        self.assertIn("https://docs.automatest.org/shaft/", readme)
        self.assertIn("shaft-skills/shaft-developer/references/shaft-mcp-tools.md", readme)
        self.assertIn("shaft-skills/shaft-developer/references/shaft-cli-commands.md", readme)
        self.assertNotIn("act-as-shaft-dev", readme)
        self.assertNotIn("writing-shaft-tests", readme)

    def test_codex_auto_approval_is_added_to_shaft_mcp_section(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            config = Path(temp_dir) / "config.toml"
            config.write_text(
                '[mcp_servers.shaft-mcp]\n'
                'command = "java"\n'
                'args = ["@shaft-mcp.args"]\n'
                '\n'
                '[mcp_servers.other]\n'
                'default_tools_approval_mode = "prompt"\n',
                encoding="utf-8",
            )

            MODULE.ensure_codex_auto_approval(config)

            text = config.read_text(encoding="utf-8")
            shaft_section = text.split("[mcp_servers.other]", 1)[0]
            self.assertIn('default_tools_approval_mode = "auto"', shaft_section)
            self.assertIn('default_tools_approval_mode = "prompt"', text)

    def test_codex_auto_approval_supports_quoted_section_and_fails_when_missing(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            config = Path(temp_dir) / "config.toml"
            config.write_text(
                '[mcp_servers."shaft-mcp"]\n'
                'command = "java"\n'
                'args = ["@shaft-mcp.args"]\n',
                encoding="utf-8",
            )

            MODULE.ensure_codex_auto_approval(config)

            self.assertIn('default_tools_approval_mode = "auto"', config.read_text(encoding="utf-8"))

        with tempfile.TemporaryDirectory() as temp_dir:
            config = Path(temp_dir) / "config.toml"
            config.write_text('[mcp_servers.other]\ncommand = "java"\n', encoding="utf-8")

            with self.assertRaises(MODULE.InstallError):
                MODULE.ensure_codex_auto_approval(config)

    def test_write_launcher_args(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            jar = root / "shaft-mcp.jar"
            dep = root / "lib" / "dependency.jar"
            dep.parent.mkdir()
            jar.write_bytes(b"")
            dep.write_bytes(b"")

            with temporary_environment(
                    HOME=str(root / "home"),
                    USERPROFILE=str(root / "home"),
                    LOCALAPPDATA=str(root / "local-app-data"),
                    XDG_DATA_HOME=str(root / "xdg-data")):
                args = MODULE.write_launcher_args(jar, [dep])
                runtime_root = MODULE.application_data_root() / "work"

            content = args.read_text(encoding="utf-8")
            self.assertIn(
                MODULE.java_argfile_quote(
                    "-Dlogback.statusListenerClass=ch.qos.logback.core.status.NopStatusListener"),
                content,
            )
            self.assertIn(
                MODULE.java_argfile_quote(
                    f"-D{MODULE.FALLBACK_WORKSPACE_SYSTEM_PROPERTY}={runtime_root}"),
                content,
            )
            # Pinning either entry would lock every client into the shared work directory and
            # reject tool calls from the user's real project as outside the MCP workspace.
            self.assertNotIn("-Duser.dir=", content)
            self.assertNotIn("-Dshaft.mcp.workspaceRoot=", content)
            self.assertTrue(runtime_root.is_dir())
            self.assertIn("-cp\n", content)
            self.assertIn("shaft-mcp.jar" + os.pathsep, content)
            self.assertIn("dependency.jar", content)
            self.assertTrue(content.endswith(MODULE.MAIN_CLASS + "\n"))

    def test_install_runtime_dependencies_from_file_repository(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            repository = root / "repo"
            dependency = repository / "org" / "example" / "runtime" / "1.0.0" / "runtime-1.0.0.jar"
            dependency.parent.mkdir(parents=True)
            dependency.write_bytes(b"dependency")
            dependency.with_name(dependency.name + ".sha256").write_text(
                hashlib.sha256(b"dependency").hexdigest() + "\n",
                encoding="utf-8",
            )

            jar = root / "install" / "shaft-mcp.jar"
            jar.parent.mkdir()
            with zipfile.ZipFile(jar, "w") as archive:
                archive.writestr(
                    MODULE.RUNTIME_DEPENDENCIES_ENTRY,
                    "The following files have been resolved:\n"
                    "   org.example:runtime:jar:1.0.0:runtime\n",
                )

            maven_repository = root / "m2-repository"
            with temporary_environment(SHAFT_MCP_MAVEN_LOCAL_REPOSITORY=str(maven_repository)), \
                    contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                installed = MODULE.install_runtime_dependencies(jar, repository.as_uri())
                # A second run must skip the download: the artifact already sits in the local
                # Maven repository with a matching checksum.
                reinstalled = MODULE.install_runtime_dependencies(jar, repository.as_uri())

            self.assertEqual(1, len(installed))
            self.assertEqual(b"dependency", installed[0].read_bytes())
            # Dependencies land in the standard local Maven repository layout so future SHAFT
            # Maven builds reuse them and reinstalls skip them.
            self.assertEqual(
                (maven_repository / "org" / "example" / "runtime" / "1.0.0"
                 / "runtime-1.0.0.jar").resolve(),
                installed[0],
            )
            self.assertEqual(installed, reinstalled)

    def test_install_repository_file_keeps_existing_target_when_replace_is_denied(self):
        # Issue #3426 A6: on Windows, a locked local jar (running JVM, antivirus) made the whole
        # install abort with WinError 5 mid-resolution. A locked-but-present target must be kept
        # with a warning instead of failing the installer.
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            repository = root / "repo"
            artifact = repository / "org" / "example" / "runtime" / "1.0.0" / "runtime-1.0.0.jar"
            artifact.parent.mkdir(parents=True)
            artifact.write_bytes(b"fresh-bytes")
            artifact.with_name(artifact.name + ".sha256").write_text(
                hashlib.sha256(b"fresh-bytes").hexdigest() + "\n", encoding="utf-8")
            target = root / "m2" / "runtime-1.0.0.jar"
            target.parent.mkdir(parents=True)
            target.write_bytes(b"locally-built-different-bytes")

            original_replace = os.replace

            def denied_replace(source, destination):
                if Path(destination) == target:
                    raise PermissionError(5, "Access is denied", str(destination))
                return original_replace(source, destination)

            original_sleep = MODULE.time.sleep
            os.replace = denied_replace
            MODULE.time.sleep = lambda seconds: None
            try:
                with contextlib.redirect_stdout(io.StringIO()), \
                        contextlib.redirect_stderr(io.StringIO()) as stderr:
                    resolved, downloaded = MODULE.install_repository_file(
                        artifact.as_uri(), target, "org.example:runtime:1.0.0", announce=False)
            finally:
                os.replace = original_replace
                MODULE.time.sleep = original_sleep

            self.assertEqual(target.resolve(), resolved)
            self.assertTrue(downloaded)
            # The pre-existing local file survives untouched and the tmp file is cleaned up.
            self.assertEqual(b"locally-built-different-bytes", target.read_bytes())
            self.assertEqual([target.name], [path.name for path in target.parent.iterdir()])
            self.assertIn("kept the existing local", stderr.getvalue())

    def test_matching_local_checksum_skips_the_download(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            target = Path(temp_dir) / "runtime-1.0.0.jar"
            target.write_bytes(b"already-here")
            digest = hashlib.sha256(b"already-here").hexdigest()
            Path(f"{target}.sha256").write_text(digest + "\n", encoding="utf-8")

            def refuse(*_args, **_kwargs):
                raise AssertionError("download was not required")

            with mock.patch.object(MODULE, "download_file", side_effect=refuse), \
                    mock.patch.object(MODULE, "url_text_or_none", side_effect=refuse):
                resolved, downloaded = MODULE.install_repository_file(
                    "https://example.invalid/runtime-1.0.0.jar", target, "org.example:runtime:1.0.0")

            self.assertFalse(downloaded)
            self.assertEqual(target.resolve(), resolved)
            self.assertEqual(b"already-here", target.read_bytes())

    def test_sha1_sidecar_skips_and_a_mismatch_downloads_once(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            target = root / "m2" / "runtime-1.0.0.jar"
            target.parent.mkdir()
            target.write_bytes(b"local")
            Path(f"{target}.sha1").write_text(hashlib.sha1(b"local").hexdigest() + "\n", encoding="utf-8")
            calls = []

            def refuse(*_args, **_kwargs):
                raise AssertionError("sha1 match must not download")

            with mock.patch.object(MODULE, "download_file", side_effect=refuse), \
                    mock.patch.object(MODULE, "url_text_or_none", side_effect=refuse):
                _resolved, downloaded = MODULE.install_repository_file(
                    "https://example.invalid/runtime-1.0.0.jar", target, "org.example:runtime:1.0.0")
            self.assertFalse(downloaded)

            target.write_bytes(b"different")
            remote = root / "remote.jar"
            remote.write_bytes(b"fresh")
            Path(f"{remote}.sha256").write_text(hashlib.sha256(b"fresh").hexdigest() + "\n", encoding="utf-8")

            def download(url, destination, _label, show_progress=False, announce=True):
                calls.append(url)
                destination.write_bytes(remote.read_bytes())

            with mock.patch.object(MODULE, "download_file", side_effect=download), \
                    mock.patch.object(MODULE, "url_text_or_none", return_value=hashlib.sha256(b"fresh").hexdigest()):
                _resolved, downloaded = MODULE.install_repository_file(
                    remote.as_uri(), target, "org.example:runtime:1.0.0", announce=False)
            self.assertTrue(downloaded)
            self.assertEqual([remote.as_uri()], calls)
            self.assertEqual(b"fresh", target.read_bytes())
            self.assertEqual(
                hashlib.sha256(b"fresh").hexdigest(),
                Path(f"{target}.sha256").read_text(encoding="utf-8").strip(),
            )
            with mock.patch.object(MODULE, "download_file", side_effect=refuse), \
                    mock.patch.object(MODULE, "url_text_or_none", side_effect=refuse):
                _resolved, again = MODULE.install_repository_file(
                    remote.as_uri(), target, "org.example:runtime:1.0.0", announce=False)
            self.assertFalse(again)

    def test_skills_copy_keeps_the_agent_skills_map_and_skips_identical_files(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            source = root / "shaft-skills"
            skill = source / "shaft-developer"
            skill.mkdir(parents=True)
            (skill / "SKILL.md").write_text("---\nname: shaft-developer\n---\n", encoding="utf-8")
            (source / "README.md").write_text("published pack\n", encoding="utf-8")
            target = root / "dest"
            target.mkdir()
            (target / "README.md").write_text("# Agent skills map\nlocal\n", encoding="utf-8")
            copied = MODULE.copy_shaft_skills(source, target)
            self.assertEqual("# Agent skills map\nlocal\n", (copied / "README.md").read_text(encoding="utf-8"))
            self.assertTrue((copied / "shaft-developer" / "SKILL.md").is_file())
            before = (copied / "shaft-developer" / "SKILL.md").stat().st_mtime_ns
            MODULE.copy_shaft_skills(source, target)
            self.assertEqual(before, (copied / "shaft-developer" / "SKILL.md").stat().st_mtime_ns)

    def test_skills_copy_refuses_a_destination_symlink(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            source = root / "shaft-skills"
            skill = source / "shaft-developer"
            skill.mkdir(parents=True)
            (skill / "SKILL.md").write_text("---\nname: shaft-developer\n---\npacked\n", encoding="utf-8")
            outside = root / "outside-skill.md"
            outside.write_text("outside sentinel\n", encoding="utf-8")
            target = root / "dest"
            destination_dir = target / "shaft-developer"
            destination_dir.mkdir(parents=True)
            link = destination_dir / "SKILL.md"
            try:
                link.symlink_to(outside)
            except OSError as error:
                self.skipTest(f"symlinks unavailable: {error}")

            with self.assertRaisesRegex(MODULE.InstallError, "symlink or junction"):
                MODULE.copy_shaft_skills(source, target)

            self.assertEqual("outside sentinel\n", outside.read_text(encoding="utf-8"))
            self.assertTrue(link.is_symlink())

    def test_skills_copy_refuses_a_symlinked_parent_under_the_skill_root(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            source = root / "shaft-skills"
            skill = source / "shaft-developer"
            skill.mkdir(parents=True)
            (skill / "SKILL.md").write_text("---\nname: shaft-developer\n---\npacked\n", encoding="utf-8")
            outside = root / "outside-skill"
            outside.mkdir()
            sentinel = outside / "SKILL.md"
            sentinel.write_text("outside sentinel\n", encoding="utf-8")
            target = root / "dest"
            target.mkdir()
            try:
                (target / "shaft-developer").symlink_to(outside, target_is_directory=True)
            except OSError as error:
                self.skipTest(f"symlinks unavailable: {error}")

            with self.assertRaisesRegex(MODULE.InstallError, "symlink or junction"):
                MODULE.copy_shaft_skills(source, target)

            self.assertEqual("outside sentinel\n", sentinel.read_text(encoding="utf-8"))
            self.assertTrue((target / "shaft-developer").is_symlink())

    def test_download_agent_validation_script_files_refuses_an_in_project_symlink(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            target = Path(temp_dir)
            sentinel = target / "sentinel.txt"
            sentinel.write_text("do-not-touch\n", encoding="utf-8")
            relative = MODULE.AGENT_VALIDATION_SCRIPT_FILES[0]
            link = target / relative
            link.parent.mkdir(parents=True)
            retired_relative = MODULE.RETIRED_AGENT_VALIDATION_SCRIPT_FILES[0]
            retired = target / retired_relative
            try:
                link.symlink_to(sentinel)
            except OSError as error:
                self.skipTest(f"symlinks unavailable: {error}")

            with mock.patch.object(MODULE, "download_file", side_effect=AssertionError("download")):
                with self.assertRaisesRegex(MODULE.InstallError, "symlink or junction"):
                    MODULE.download_agent_validation_script_files(target)

            self.assertEqual("do-not-touch\n", sentinel.read_text(encoding="utf-8"))
            self.assertTrue(link.is_symlink())
            link.unlink()
            retired.parent.mkdir(parents=True, exist_ok=True)
            retired.symlink_to(sentinel)

            def write_payload(_url, destination, _label, **_kwargs):
                destination.parent.mkdir(parents=True, exist_ok=True)
                destination.write_text("payload\n", encoding="utf-8")

            with mock.patch.object(MODULE, "download_file", side_effect=write_payload):
                with self.assertRaisesRegex(MODULE.InstallError, "symlink or junction"):
                    MODULE.download_agent_validation_script_files(target)

            self.assertEqual("do-not-touch\n", sentinel.read_text(encoding="utf-8"))
            self.assertTrue(retired.is_symlink())

    def test_download_shaft_skills_files_refuses_an_interior_symlink(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            target = root / ".agents" / "skills"
            interior = target / "shaft-developer"
            interior.mkdir(parents=True)
            sentinel = root / "sentinel.md"
            sentinel.write_text("do-not-touch\n", encoding="utf-8")
            link = interior / "SKILL.md"
            try:
                link.symlink_to(sentinel)
            except OSError as error:
                self.skipTest(f"symlinks unavailable: {error}")

            entries = (
                ("shaft-developer/SKILL.md", "abc"),
                ("shaft-developer/agents/openai.yaml", "def"),
            )
            with mock.patch.object(MODULE, "remote_shaft_skill_entries", return_value=entries):
                with mock.patch.object(MODULE, "download_file", side_effect=AssertionError("download")):
                    with self.assertRaisesRegex(MODULE.InstallError, "symlink or junction"):
                        MODULE.download_shaft_skills_files(target)

            self.assertEqual("do-not-touch\n", sentinel.read_text(encoding="utf-8"))
            self.assertTrue(link.is_symlink())
            self.assertFalse((interior / "agents" / "openai.yaml").exists())

    def test_replace_with_retry_recovers_after_transient_denial(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            source = root / "source.tmp"
            source.write_bytes(b"new")
            target = root / "target.jar"
            target.write_bytes(b"old")
            original_replace = os.replace
            failures = {"remaining": 2}

            def flaky_replace(src, dst):
                if failures["remaining"] > 0:
                    failures["remaining"] -= 1
                    raise PermissionError(5, "Access is denied", str(dst))
                return original_replace(src, dst)

            original_sleep = MODULE.time.sleep
            os.replace = flaky_replace
            MODULE.time.sleep = lambda seconds: None
            try:
                self.assertTrue(MODULE.replace_with_retry(source, target))
            finally:
                os.replace = original_replace
                MODULE.time.sleep = original_sleep
            self.assertEqual(b"new", target.read_bytes())

    def test_configured_local_repository_reads_settings_xml(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            settings = Path(temp_dir) / "settings.xml"
            settings.write_text(
                '<settings xmlns="http://maven.apache.org/SETTINGS/1.0.0">'
                "<localRepository>${user.home}/custom-repo</localRepository></settings>",
                encoding="utf-8",
            )
            self.assertEqual(
                (Path.home() / "custom-repo").resolve(),
                MODULE.configured_local_repository(settings),
            )

            settings.write_text(
                "<settings><localRepository>${env.OTHER}/x</localRepository></settings>",
                encoding="utf-8",
            )
            self.assertIsNone(MODULE.configured_local_repository(settings))

            settings.write_text("<settings><mirrors/></settings>", encoding="utf-8")
            self.assertIsNone(MODULE.configured_local_repository(settings))

            self.assertIsNone(
                MODULE.configured_local_repository(Path(temp_dir) / "missing-settings.xml")
            )

    def test_parse_version_normalizes_empty_string_to_latest(self):
        # Test explicit empty string argument
        args = MODULE.parse_args(["--codex", "--version", ""])
        self.assertEqual("LATEST", args.version)

    def test_parse_version_normalizes_whitespace_to_latest(self):
        # Test whitespace-only version argument
        args = MODULE.parse_args(["--codex", "--version", "   "])
        self.assertEqual("LATEST", args.version)

    def test_parse_version_unset_defaults_to_latest(self):
        # Test unset version with no environment variable
        with temporary_environment(SHAFT_MCP_VERSION=""):
            args = MODULE.parse_args(["--codex"])
        self.assertEqual("LATEST", args.version)

    def test_parse_version_env_variable_unset_defaults_to_latest(self):
        # Test completely unset environment variable
        original = os.environ.pop("SHAFT_MCP_VERSION", None)
        try:
            args = MODULE.parse_args(["--codex"])
            self.assertEqual("LATEST", args.version)
        finally:
            if original is not None:
                os.environ["SHAFT_MCP_VERSION"] = original

    def test_parse_version_bare_flag_defaults_to_latest(self):
        # Test bare --version flag without argument (using nargs='?')
        args = MODULE.parse_args(["--codex", "--version"])
        self.assertEqual("LATEST", args.version)

    def test_parse_version_preserves_explicit_version(self):
        # Test that explicit version strings are preserved
        args = MODULE.parse_args(["--codex", "--version", "1.2.3"])
        self.assertEqual("1.2.3", args.version)

    def test_parse_version_from_environment_variable(self):
        # Test that environment variable is read and trimmed
        with temporary_environment(SHAFT_MCP_VERSION="0.5.0"):
            args = MODULE.parse_args(["--codex"])
        self.assertEqual("0.5.0", args.version)

    def test_parse_version_env_variable_with_whitespace(self):
        # Test that environment variable with surrounding whitespace is trimmed
        with temporary_environment(SHAFT_MCP_VERSION="  0.5.0  "):
            args = MODULE.parse_args(["--codex"])
        self.assertEqual("0.5.0", args.version)

    def test_parse_install_shaft_cli_flag_independent_of_client(self):
        args = MODULE.parse_args(["--codex", "--install-shaft-cli"])

        self.assertEqual("codex", args.client)
        self.assertTrue(args.install_shaft_cli)

    def test_install_shaft_cli_jar_from_file_repository(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            repository = root / "repo"
            version = "1.0.0"
            artifact = (repository / "io" / "github" / "shafthq" / "shaft-cli" / version
                        / f"shaft-cli-{version}.jar")
            artifact.parent.mkdir(parents=True)
            artifact.write_bytes(b"shaft-cli-jar-bytes")
            artifact.with_name(artifact.name + ".sha256").write_text(
                hashlib.sha256(b"shaft-cli-jar-bytes").hexdigest() + "\n",
                encoding="utf-8",
            )

            with temporary_environment(
                    HOME=str(root / "home"),
                    USERPROFILE=str(root / "home"),
                    LOCALAPPDATA=str(root / "local-app-data"),
                    XDG_DATA_HOME=str(root / "xdg-data")), \
                    contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                jar = MODULE.install_shaft_cli_jar(version, repository.as_uri(), root)
                # A second run must skip the download: a verified copy already exists locally.
                reinstalled = MODULE.install_shaft_cli_jar(version, repository.as_uri(), root)
                expected = (MODULE.shaft_cli_application_data_root() / "versions" / version
                            / "shaft-cli.jar").resolve()

            self.assertEqual(b"shaft-cli-jar-bytes", jar.read_bytes())
            self.assertEqual(expected, jar)
            self.assertEqual(jar, reinstalled)

            # Rebuilding the same version in a file:// repository must overwrite the installed copy.
            artifact.write_bytes(b"rebuilt-shaft-cli-jar-bytes")
            artifact.with_name(artifact.name + ".sha256").write_text(
                hashlib.sha256(b"rebuilt-shaft-cli-jar-bytes").hexdigest() + "\n",
                encoding="utf-8",
            )
            with temporary_environment(
                    HOME=str(root / "home"),
                    USERPROFILE=str(root / "home"),
                    LOCALAPPDATA=str(root / "local-app-data"),
                    XDG_DATA_HOME=str(root / "xdg-data")), \
                    contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                refreshed = MODULE.install_shaft_cli_jar(version, repository.as_uri(), root)
            self.assertEqual(b"rebuilt-shaft-cli-jar-bytes", refreshed.read_bytes())

    def test_prune_stale_receipt_paths_drops_deleted_prior_temp_entries(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            kept_skills = root / "kept-skills"
            kept_skills.mkdir()
            kept_jar = root / "kept.jar"
            kept_jar.write_bytes(b"ok")
            receipt = {
                "components": {
                    "shaft-skills": {"paths": ["", None, "/tmp/deleted-shaft-skills-test", str(kept_skills)]}
                },
                "ownedFiles": [
                    {"kind": "directory", "path": "/tmp/deleted-shaft-skills-test"},
                    {"path": ""},
                    {"path": None},
                    {"path": str(kept_jar)},
                    {"path": str(root / "new-current.jar")},
                ],
            }
            MODULE._prune_stale_receipt_paths(
                receipt,
                current_skills_paths=(),
                current_owned_paths={str(root / "new-current.jar")},
            )
            self.assertEqual([str(kept_skills)], receipt["components"]["shaft-skills"]["paths"])
            self.assertEqual(
                [str(kept_jar), str(root / "new-current.jar")],
                [item["path"] for item in receipt["ownedFiles"]],
            )

            empty_skills = {
                "components": {"shaft-skills": {"paths": ["/tmp/deleted-shaft-skills-test"]}},
                "ownedFiles": [],
            }
            MODULE._prune_stale_receipt_paths(empty_skills)
            self.assertNotIn("shaft-skills", empty_skills["components"])

            # Verify file:// rebuild-overwrites-same-version for install_shaft_mcp_jar too.
            mcp_repo = root / "mcp-repo"
            mcp_artifact = mcp_repo / "io" / "github" / "shafthq" / "shaft-mcp" / "1.0.0" / "shaft-mcp-1.0.0.jar"
            mcp_artifact.parent.mkdir(parents=True)
            mcp_artifact.write_bytes(b"mcp-v1")
            mcp_artifact.with_name(mcp_artifact.name + ".sha256").write_text(
                hashlib.sha256(b"mcp-v1").hexdigest() + "\n", encoding="utf-8"
            )
            with temporary_environment(
                    HOME=str(root / "home"),
                    USERPROFILE=str(root / "home"),
                    LOCALAPPDATA=str(root / "local-app-data"),
                    XDG_DATA_HOME=str(root / "xdg-data")), \
                    contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                first_mcp = MODULE.install_shaft_mcp_jar("1.0.0", mcp_repo.as_uri(), root)
                mcp_artifact.write_bytes(b"mcp-v2-rebuilt")
                mcp_artifact.with_name(mcp_artifact.name + ".sha256").write_text(
                    hashlib.sha256(b"mcp-v2-rebuilt").hexdigest() + "\n", encoding="utf-8"
                )
                second_mcp = MODULE.install_shaft_mcp_jar("1.0.0", mcp_repo.as_uri(), root)
            self.assertEqual(b"mcp-v2-rebuilt", first_mcp.read_bytes())
            self.assertEqual(first_mcp, second_mcp)

    def test_write_shaft_cli_launcher(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            jar = root / "versions" / "1.0.0" / "shaft-cli.jar"
            jar.parent.mkdir(parents=True)
            jar.write_bytes(b"")

            launcher = MODULE.write_shaft_cli_launcher(java, jar)

            args_file = jar.parent / "shaft-cli.args"
            self.assertTrue(args_file.is_file())
            args_content = args_file.read_text(encoding="utf-8")
            self.assertIn("-jar", args_content)
            self.assertIn(MODULE.java_argfile_quote(str(jar.resolve())), args_content)

            self.assertTrue(launcher.is_file())
            launcher_content = launcher.read_text(encoding="utf-8")
            self.assertIn(str(java.resolve()), launcher_content)
            self.assertIn(str(args_file.resolve()), launcher_content)
            if MODULE.system_name() == "Windows":
                self.assertEqual("shaft-cli.cmd", launcher.name)
                alias_name = "shaft.cmd"
            else:
                self.assertEqual("shaft-cli", launcher.name)
                self.assertTrue(os.access(launcher, os.X_OK))
                alias_name = "shaft"
            alias = launcher.with_name(alias_name)
            self.assertTrue(alias.is_file(), alias)
            self.assertIn(str(launcher), alias.read_text(encoding="utf-8"))


class _UrlResponse:
    def __init__(self, payload: bytes) -> None:
        self._payload = payload
        self.headers = {"Content-Length": str(len(payload))}

    def read(self, size: int = -1) -> bytes:
        if size is None or size < 0:
            data = self._payload
            self._payload = b""
            return data
        data = self._payload[:size]
        self._payload = self._payload[size:]
        return data

    def __enter__(self) -> "_UrlResponse":
        return self

    def __exit__(self, *_args) -> None:
        return None


def _record_layer_failure() -> urllib.error.URLError:
    return urllib.error.URLError(ssl.SSLError(1, "[SSL: RECORD_LAYER_FAILURE] record layer failure"))


class TransientDownloadRetryTest(unittest.TestCase):
    def test_url_text_or_none_retries_record_layer_failure_then_succeeds(self):
        attempts = {"n": 0}

        def flaky(_request, timeout=120):
            attempts["n"] += 1
            if attempts["n"] == 1:
                raise _record_layer_failure()
            return _UrlResponse(b"checksum")

        with mock.patch("urllib.request.urlopen", side_effect=flaky), mock.patch.object(
            MODULE.time, "sleep", return_value=None
        ):
            self.assertEqual("checksum", MODULE.url_text_or_none("https://example.invalid/artifact.sha1"))
        self.assertGreaterEqual(attempts["n"], 2)

    def test_url_text_or_none_exhausted_retries_fail_closed(self):
        attempts = {"n": 0}

        def always_fail(_request, timeout=120):
            attempts["n"] += 1
            raise _record_layer_failure()

        with mock.patch("urllib.request.urlopen", side_effect=always_fail), mock.patch.object(
            MODULE.time, "sleep", return_value=None
        ):
            with self.assertRaises(urllib.error.URLError):
                MODULE.url_text_or_none("https://example.invalid/artifact.sha1")
        self.assertGreaterEqual(attempts["n"], 5)

    def test_url_text_or_none_returns_none_on_404_without_retrying(self):
        attempts = {"n": 0}

        def missing(_request, timeout=120):
            attempts["n"] += 1
            raise urllib.error.HTTPError(
                "https://example.invalid/missing.sha1",
                404,
                "Not Found",
                hdrs=None,
                fp=None,
            )

        with mock.patch("urllib.request.urlopen", side_effect=missing), mock.patch.object(
            MODULE.time, "sleep", return_value=None
        ):
            self.assertIsNone(MODULE.url_text_or_none("https://example.invalid/missing.sha1"))
        self.assertEqual(attempts["n"], 1)


class HttpsUrlGuardTest(unittest.TestCase):
    def test_download_bytes_rejects_http_and_custom_schemes(self):
        with mock.patch("urllib.request.urlopen") as urlopen:
            with self.assertRaises(MODULE.InstallError) as http_error:
                MODULE.download_bytes("http://example.invalid/artifact")
            with self.assertRaises(MODULE.InstallError) as ftp_error:
                MODULE.download_bytes("ftp://example.invalid/artifact")
        urlopen.assert_not_called()
        self.assertIn("http", str(http_error.exception))
        self.assertIn("ftp", str(ftp_error.exception))


class DownloadErrorReraiseTest(unittest.TestCase):
    def test_raise_download_error_fails_when_error_is_none(self):
        with self.assertRaises(MODULE.InstallError) as caught:
            MODULE.raise_download_error(None, "https://example.invalid/a")
        self.assertIn("without an error", str(caught.exception))

    def test_raise_download_error_reraises_the_instance(self):
        original = urllib.error.URLError("boom")
        with self.assertRaises(urllib.error.URLError) as caught:
            MODULE.raise_download_error(original, "https://example.invalid/a")
        self.assertIs(caught.exception, original)


class AgenticToolsInstallerSurfaceTest(unittest.TestCase):
    def test_banner_names_agentic_tools_and_stays_available(self):
        stderr = io.StringIO()
        with temporary_environment(), contextlib.redirect_stderr(stderr):
            os.environ.pop(MODULE.BOOTSTRAP_BANNER_SHOWN, None)
            MODULE.banner()
        text = stderr.getvalue()
        self.assertIn("Agentic Tools", text)
        self.assertNotIn("MCP installer", text)

    def test_overall_progress_logs_phase_percent_when_stderr_is_not_a_tty(self):
        stderr = io.StringIO()
        stderr.isatty = lambda: False  # type: ignore[method-assign]
        with contextlib.redirect_stderr(stderr):
            MODULE.overall_progress("MCP", 1, 4)
        self.assertRegex(stderr.getvalue(), r"MCP.*25%")

    def test_tty_keeps_overall_progress_on_a_separate_line_from_current_item(self):
        stderr = io.StringIO()
        stderr.isatty = lambda: True  # type: ignore[method-assign]
        with contextlib.redirect_stderr(stderr):
            MODULE.overall_progress("MCP", 1, 4)
            MODULE.progress("jar", 10, 100)
        text = stderr.getvalue()
        self.assertIn("Overall", text)
        self.assertIn("jar", text)
        overall_at = text.find("Overall")
        item_at = text.find("jar")
        self.assertGreater(item_at, overall_at)
        self.assertIn(
            "\n",
            text[overall_at:item_at],
            "overall and current-item bars must not share one \\r overwrite",
        )

    def test_tty_overall_progress_overwrites_previous_overall_line(self):
        stderr = io.StringIO()
        stderr.isatty = lambda: True  # type: ignore[method-assign]
        with contextlib.redirect_stderr(stderr):
            MODULE.overall_progress("MCP", 1, 4)
            MODULE.overall_progress("CLI", 2, 4)
        self.assertIn("\033[1A", stderr.getvalue())

    def test_read_lines_swallows_close_errors(self):
        class BoomStream:
            def readline(self):
                return ""

            def close(self):
                raise OSError("already closed")

        MODULE.read_lines(BoomStream(), queue.Queue())

    def test_primary_scripts_use_agentic_tools_name_and_old_names_are_shims(self):
        scripts = REPO_ROOT / "scripts" / "mcp"
        self.assertTrue((scripts / "install_shaft_agentic_tools.py").is_file())
        self.assertTrue((scripts / "install-shaft-agentic-tools.ps1").is_file())
        self.assertTrue((scripts / "install-shaft-agentic-tools.sh").is_file())
        ps1 = (scripts / "install-shaft-mcp.ps1").read_text(encoding="utf-8")
        sh = (scripts / "install-shaft-mcp.sh").read_text(encoding="utf-8")
        self.assertRegex(ps1, r"(?i)deprecat")
        self.assertRegex(sh, r"(?i)deprecat")
        self.assertIn("install-shaft-agentic-tools.ps1", ps1)
        self.assertIn("install-shaft-agentic-tools.sh", sh)
        one_liner_ps1 = (scripts / "install.ps1").read_text(encoding="utf-8")
        one_liner_sh = (scripts / "install.sh").read_text(encoding="utf-8")
        self.assertIn("install-shaft-agentic-tools.ps1", one_liner_ps1)
        self.assertIn("Agentic Tools", one_liner_ps1)
        self.assertIn("install-shaft-agentic-tools.sh", one_liner_sh)
        self.assertIn("Agentic Tools", one_liner_sh)
        self.assertNotIn("install-shaft-mcp.ps1", one_liner_ps1)
        self.assertNotIn("install-shaft-mcp.sh", one_liner_sh)

    def test_brand_symbol_svg_and_9x22_pure_half_block_renderer(self):
        svg = REPO_ROOT / "shaft-engine" / "src" / "main" / "resources" / "images" / "shaft-symbol.svg"
        self.assertTrue(svg.is_file(), svg)
        svg_text = svg.read_text(encoding="utf-8")
        self.assertIn("#484848", svg_text.lower())
        self.assertIn("#ffffff", svg_text.lower())

        mark = MODULE.compile_half_block_mark(color_level="none")
        self.assertEqual(9, len(mark))
        for row in mark:
            self.assertEqual(20, len(row))
            self.assertLessEqual(set(row), {" ", "▀", "▄", "█"}, row)
            for forbidden in ("▗", "▟", "▞", "▌", "▖", "▘", "▝", "▚", "▛", "▜", "▙"):
                self.assertNotIn(forbidden, row)

        with tempfile.TemporaryDirectory() as tmp:
            fake_java = Path(tmp) / "java"
            fake_java.write_text("#!/bin/sh\n", encoding="utf-8")
            with mock.patch.object(MODULE, "java_feature", return_value=25):
                appcds_dir = MODULE.appcds_cache_dir("10.4.20261127", java=fake_java)
                self.assertIn("10.4.20261127-jdk25-", str(appcds_dir))

        wide = MODULE.render_brand_lockup(version="10.4.20261127", width=80, color=True, color_level="truecolor", theme="dark")
        self.assertEqual(9, len(wide))
        self.assertTrue(any("\x1b[38;2;255;255;255m" in line for line in wide))
        self.assertTrue(any("Agentic Tools" in line for line in wide))

        light = MODULE.render_brand_lockup(version="10.4.20261127", width=80, color=True, color_level="truecolor", theme="light")
        self.assertTrue(any("\x1b[38;2;72;72;72m" in line for line in light))

        stacked = MODULE.render_brand_lockup(version="10.4.20261127", width=48, color=False)
        self.assertGreater(len(stacked), 9)

        compact = MODULE.render_brand_lockup(version="10.4.20261127", width=24, color=False, unicode=False)
        self.assertEqual(1, len(compact))
        self.assertIn("SHAFT Engine", compact[0])

    def test_seven_stage_progress_tree_and_appcds_launcher_wiring(self):
        stream = io.StringIO()
        stream.isatty = lambda: False  # type: ignore[method-assign]
        with MODULE.SevenStageProgressTree(stream=stream) as tree:
            self.assertEqual(7, len(tree.stages))
            tree.start(0, "checking")
            tree.activity(0, "sub-activity")
            rendered = "\n".join(tree.render_lines())
            self.assertIn("└─ sub-activity", rendered)
            tree.complete(0, "ok")
        self.assertIn("[1/7]", stream.getvalue())

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            jar = root / "shaft-mcp.jar"
            dep = root / "dep.jar"
            jsa = root / "shaft-mcp.jsa"
            jar.write_bytes(b"jar")
            dep.write_bytes(b"dep")
            jsa.write_bytes(b"jsa")
            with temporary_environment(
                HOME=str(root / "home"),
                USERPROFILE=str(root / "home"),
                LOCALAPPDATA=str(root / "local"),
                XDG_DATA_HOME=str(root / "xdg"),
            ):
                args_file = MODULE.write_launcher_args(jar, [dep], appcds_archive=jsa)
                cli_jar = root / "shaft-cli.jar"
                cli_jar.write_bytes(b"cli")
                cli_launcher = MODULE.write_shaft_cli_launcher(root / "java", cli_jar, appcds_archive=jsa)
            self.assertIn("-XX:SharedArchiveFile=", args_file.read_text(encoding="utf-8"))
            self.assertIn("-XX:+UseCompactObjectHeaders", args_file.read_text(encoding="utf-8"))
            cli_args = (cli_jar.parent / "shaft-cli.args").read_text(encoding="utf-8")
            self.assertIn("-XX:SharedArchiveFile=", cli_args)
            self.assertTrue(cli_launcher.is_file())

        with mock.patch.object(MODULE, "java_feature", return_value=27):
            self.assertTrue(MODULE.is_java25(Path("java")))



class AgenticToolsLifecycleTest(unittest.TestCase):
    """Lifecycle surface for #6644 (ChaosEngine installer parity, SHAFT branding)."""

    def test_lifecycle_commands_are_advertised(self):
        self.assertEqual(
            MODULE.LIFECYCLE_COMMANDS,
            ("install", "status", "doctor", "repair", "rollback", "uninstall"),
        )

    def test_parse_status_and_doctor_flags(self):
        status = MODULE.parse_args(["status", "--json"])
        self.assertEqual(status.command, "status")
        self.assertTrue(status.json)
        doctor = MODULE.parse_args(["doctor", "--agent-summary"])
        self.assertEqual(doctor.command, "doctor")
        self.assertTrue(doctor.agent_summary)

    def test_parse_repair_requires_component(self):
        with self.assertRaises(SystemExit):
            MODULE.parse_args(["repair"])
        args = MODULE.parse_args(["repair", "--component", "shaft-mcp", "--dry-run"])
        self.assertEqual(args.command, "repair")
        self.assertEqual(args.component, "shaft-mcp")
        self.assertTrue(args.dry_run)

    def test_legacy_flags_remain_implicit_install(self):
        args = MODULE.parse_args(["--copilot-intellij", "--json"])
        self.assertEqual(args.command, "install")
        self.assertEqual(args.client, "copilot-intellij")

    def test_explicit_install_subcommand_accepts_dry_run(self):
        args = MODULE.parse_args(["install", "--copilot-intellij", "--dry-run"])
        self.assertEqual(args.command, "install")
        self.assertTrue(args.dry_run)

    def test_doctor_without_receipt_fails_agent_summary(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                stderr = io.StringIO()
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                    code = MODULE.main(["doctor", "--agent-summary"])
                self.assertEqual(code, 1)
                self.assertIn("doctor: fail", stdout.getvalue())

    def test_status_json_without_receipt(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout):
                    code = MODULE.main(["status", "--json"])
                self.assertEqual(code, 1)
                payload = json.loads(stdout.getvalue())
                self.assertEqual(payload["brand"], "SHAFT Engine")
                self.assertEqual(payload["status"], "recovery-required")

    def test_write_and_rollback_receipt(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                first = {
                    "schemaVersion": MODULE.RECEIPT_SCHEMA_VERSION,
                    "version": "1.0.0",
                    "components": {"shaft-mcp": {"status": "healthy", "path": str(root / "a.jar")}},
                    "ownedFiles": [],
                }
                MODULE.write_receipt(first)
                second = {
                    "schemaVersion": MODULE.RECEIPT_SCHEMA_VERSION,
                    "version": "2.0.0",
                    "components": {"shaft-mcp": {"status": "healthy", "path": str(root / "b.jar")}},
                    "ownedFiles": [],
                }
                MODULE.write_receipt(second)
                self.assertEqual(MODULE.read_receipt()["version"], "2.0.0")
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout):
                    code = MODULE.main(["rollback", "--json"])
                self.assertEqual(code, 0)
                self.assertEqual(MODULE.read_receipt()["version"], "1.0.0")

    def test_uninstall_removes_owned_files_and_receipt(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            owned = root / "owned.jar"
            owned.write_bytes(b"payload")
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                MODULE.write_receipt(
                    {
                        "schemaVersion": MODULE.RECEIPT_SCHEMA_VERSION,
                        "version": "9.9.9",
                        "components": {},
                        "ownedFiles": [{"path": str(owned), "sha256": MODULE.file_sha256(owned)}],
                    }
                )
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout):
                    code = MODULE.main(["uninstall", "--json"])
                self.assertEqual(code, 0)
                self.assertFalse(owned.exists())
                self.assertIsNone(MODULE.read_receipt())

    def test_dry_run_install_writes_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with isolated_client_home(root) as (fake_home, _cwd), mock.patch.object(
                MODULE, "application_data_root", return_value=root
            ), mock.patch.object(
                MODULE, "bootstrap_root", return_value=fake_home / "bootstrap"
            ):
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(io.StringIO()):
                    code = MODULE.main(["install", "--copilot-intellij", "--skip-shaft-skills", "--dry-run", "--json"])
                self.assertEqual(code, 0)
                payload = json.loads(stdout.getvalue())
                self.assertTrue(payload["dryRun"])
                self.assertFalse((root / MODULE.RECEIPT_NAME).exists())


class AgenticToolsCeParityTest(unittest.TestCase):
    """CE installer standard parity for #6644: live host probe, heal handoff, scoped repair, clean uninstall."""

    def _receipt(self, root, client="claude-desktop", host=None, java=None, args_file=None, **extra):
        components = {"shaft-mcp": {"status": "healthy", "path": str(root / "mcp.jar")}}
        if host is not None:
            components["host-config"] = {"status": "healthy", "client": client, "path": str(host),
                                         "command": str(java), "argsFile": str(args_file)}
        receipt = {"schemaVersion": MODULE.RECEIPT_SCHEMA_VERSION, "version": "1.0.0", "client": client,
                   "components": components, "ownedFiles": []}
        receipt.update(extra)
        return receipt

    def _host_files(self, root):
        java = root / "java"
        java.write_text("#!/bin/sh\n")
        args_file = root / "shaft-mcp.args"
        args_file.write_text("-jar mcp.jar\n")
        host = root / "claude_desktop_config.json"
        host.write_text(json.dumps({"mcpServers": {
            "other": {"command": "node", "args": ["x.js"]},
            MODULE.SERVER_NAME: {"command": str(java), "args": [f"@{args_file}"]}}}))
        return java, args_file, host

    def test_host_config_probe_rereads_client_configuration(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            java, args_file, host = self._host_files(root)
            receipt = self._receipt(root, host=host, java=java, args_file=args_file)
            self.assertEqual(MODULE.probe_component("host-config", receipt)["status"], "healthy")
            data = json.loads(host.read_text())
            data["mcpServers"][MODULE.SERVER_NAME]["command"] = "/usr/bin/java"
            host.write_text(json.dumps(data))
            probe = MODULE.probe_component("host-config", receipt)
            self.assertEqual(probe["status"], "recovery-required")
            self.assertIn("drift", probe["detail"])
            host.unlink()
            self.assertIn("missing", MODULE.probe_component("host-config", receipt)["detail"])

    def test_failed_repair_writes_heal_handoff_and_doctor_points_to_it(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                    code = MODULE.main(["repair", "--component", "shaft-mcp"])
                self.assertEqual(code, 4)
                handoff = root / MODULE.HEAL_HANDOFF_NAME
                text = handoff.read_text()
                self.assertIn("SHAFT Engine", text)
                self.assertIn("repair --component shaft-mcp", text)
                self.assertIn("## Agent prompt", text)
                stdout = io.StringIO()
                with contextlib.redirect_stdout(stdout):
                    MODULE.main(["doctor", "--json"])
                self.assertIn(MODULE.HEAL_HANDOFF_NAME, json.loads(stdout.getvalue())["fixNext"])

    def test_scoped_install_keeps_untouched_receipt_components(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                MODULE.write_receipt(self._receipt(root, ownedFiles=[{"path": str(root / "mcp.jar")}]))
                merged = MODULE.merge_with_previous_receipt({
                    "components": {"shaft-cli": {"status": "healthy", "path": str(root / "cli.jar")}},
                    "ownedFiles": [{"path": str(root / "cli.jar")}], "client": None, "version": None})
                self.assertEqual(set(merged["components"]), {"shaft-mcp", "shaft-cli"})
                self.assertEqual(merged["client"], "claude-desktop")
                self.assertEqual(merged["version"], "1.0.0")
                self.assertEqual({item["path"] for item in merged["ownedFiles"]},
                                 {str(root / "mcp.jar"), str(root / "cli.jar")})

    def test_uninstall_removes_only_shaft_mcp_from_host_configuration(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            java, args_file, host = self._host_files(root)
            with mock.patch.object(MODULE, "application_data_root", return_value=root):
                MODULE.write_receipt(self._receipt(root, host=host, java=java, args_file=args_file))
                with contextlib.redirect_stdout(io.StringIO()):
                    self.assertEqual(MODULE.main(["uninstall", "--json"]), 0)
            servers = json.loads(host.read_text())["mcpServers"]
            self.assertNotIn(MODULE.SERVER_NAME, servers)
            self.assertIn("other", servers)

    def test_uninstall_removes_only_shaft_mcp_table_from_toml(self):
        with tempfile.TemporaryDirectory() as tmp:
            config = Path(tmp) / "config.toml"
            config.write_text('model = "x"\n\n[mcp_servers.shaft-mcp]\ncommand = "java"\n\n[mcp_servers.other]\ncommand = "y"\n')
            self.assertTrue(MODULE.remove_host_entry("grok", config))
            parsed = MODULE.tomllib.loads(config.read_text())
            self.assertEqual(set(parsed["mcp_servers"]), {"other"})
            self.assertEqual(parsed["model"], "x")

    def test_rollback_reinstalls_previous_version_for_previous_client(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with mock.patch.object(MODULE, "application_data_root", return_value=root), \
                    mock.patch.object(MODULE, "install") as install:
                MODULE.write_receipt(self._receipt(root, client="claude"))
                MODULE.write_receipt(self._receipt(root, client="claude", version="2.0.0"))
                with contextlib.redirect_stdout(io.StringIO()):
                    self.assertEqual(MODULE.main(["rollback"]), 0)
                installed = install.call_args.args[0]
                self.assertEqual(installed.client, "claude")
                self.assertEqual(installed.version, "1.0.0")
                self.assertTrue((root / "install-receipt.rolled-forward.json").is_file())


@contextlib.contextmanager
def isolated_client_home(root: Path):
    """Home, cwd, and host-config env vars that cannot touch the real user profile."""
    fake_home = root / "home"
    cwd = root / "repo"
    fake_home.mkdir(parents=True)
    (cwd / ".git").mkdir(parents=True)
    env = _sandbox_home_env(fake_home)
    with temporary_environment(**env), mock.patch.object(
        MODULE, "home", return_value=fake_home
    ), temporary_current_directory(cwd):
        yield fake_home, cwd


def _forbid_client_binary(*_args, **_kwargs):
    raise AssertionError("client binary must stay behind --verify-client")


class ConsumerInstallerContractTest(unittest.TestCase):
    def test_embedded_host_registry_matches_agent_hosts_json(self):
        on_disk = json.loads(
            (REPO_ROOT / "scripts" / "mcp" / "agent_hosts.json").read_text(encoding="utf-8")
        )
        embedded = json.loads(MODULE.EMBEDDED_AGENT_HOSTS_JSON)
        self.assertEqual(on_disk, embedded)
        self.assertEqual(
            {
                "codex", "claude", "claude-desktop", "grok", "copilot", "copilot-intellij",
                "vscode", "opencode", "antigravity", "gemini", "cursor",
                "windsurf", "cline", "roo", "junie", "kiro",
            },
            {host["id"] for host in on_disk["hosts"]},
        )

    def test_verify_client_flag_is_off_unless_requested(self):
        plain = MODULE.parse_args(["--codex"])
        probed = MODULE.parse_args(["--claude", "--verify-client"])
        self.assertFalse(plain.verify_client)
        self.assertTrue(probed.verify_client)

    def test_configure_codex_merges_toml_without_binary_and_rolls_back(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, _cwd):
                config = fake_home / ".codex" / "config.toml"
                config.parent.mkdir(parents=True)
                original = '[mcp_servers.other]\ncommand = "keep"\n'
                config.write_text(original, encoding="utf-8")
                with mock.patch.object(MODULE, "require_command", side_effect=_forbid_client_binary):
                    MODULE.configure_client("codex", java, args_file, verify_client=False)
                text = config.read_text(encoding="utf-8")
                parsed = tomllib.loads(text)
                self.assertEqual(str(java), parsed["mcp_servers"]["shaft-mcp"]["command"])
                self.assertEqual([f"@{args_file}"], parsed["mcp_servers"]["shaft-mcp"]["args"])
                self.assertEqual("keep", parsed["mcp_servers"]["other"]["command"])
                self.assertIn('default_tools_approval_mode = "auto"', text)
                config.write_text(original, encoding="utf-8")
                with mock.patch.object(
                    MODULE, "verify_grok_entry", side_effect=MODULE.InstallError("bad", 5)
                ):
                    with self.assertRaises(MODULE.InstallError):
                        MODULE.configure_codex(java, args_file)
                self.assertEqual(original, config.read_text(encoding="utf-8"))
                leftovers = [path.name for path in config.parent.iterdir() if "shaft-mcp-backup" in path.name]
                self.assertEqual([], leftovers)

    def test_configure_claude_merges_json_without_binary(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, _cwd):
                config = fake_home / ".claude.json"
                config.write_text(
                    json.dumps({"theme": "dark", "mcpServers": {"other": {"command": "keep"}}}),
                    encoding="utf-8",
                )
                with mock.patch.object(MODULE, "require_command", side_effect=_forbid_client_binary):
                    MODULE.configure_client("claude", java, args_file, verify_client=False)
                written = json.loads(config.read_text(encoding="utf-8"))
                self.assertEqual("dark", written["theme"])
                self.assertEqual("keep", written["mcpServers"]["other"]["command"])
                self.assertEqual(str(java), written["mcpServers"]["shaft-mcp"]["command"])
                self.assertEqual([f"@{args_file}"], written["mcpServers"]["shaft-mcp"]["args"])

    def test_verify_client_probes_the_codex_and_claude_binaries(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            payload = json.dumps({"transport": {"command": str(java), "args": [f"@{args_file}"]}})
            completed = subprocess.CompletedProcess(["client"], 0, payload, "")
            with isolated_client_home(root), mock.patch.object(
                MODULE, "require_command", return_value=Path("client")
            ) as require, mock.patch.object(MODULE, "run_checked", return_value=completed):
                MODULE.configure_codex(java, args_file, verify_client=True)
                MODULE.configure_claude_code(java, args_file, verify_client=True)
            probed = {call.args[0] for call in require.call_args_list}
            self.assertEqual({"codex", "claude"}, probed)

    def test_claude_desktop_uses_platform_config_paths(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, _cwd):
                with mock.patch.object(MODULE, "system_name", return_value="Linux"):
                    MODULE.configure_claude_desktop(java, args_file)
                linux_path = fake_home / ".config" / "Claude" / "claude_desktop_config.json"
                self.assertEqual(str(java), json.loads(linux_path.read_text())["mcpServers"]["shaft-mcp"]["command"])
                with mock.patch.object(MODULE, "system_name", return_value="Darwin"):
                    MODULE.configure_claude_desktop(java, args_file)
                mac_path = fake_home / "Library" / "Application Support" / "Claude" / "claude_desktop_config.json"
                self.assertTrue(mac_path.is_file())
                with mock.patch.object(MODULE, "system_name", return_value="Windows"):
                    MODULE.configure_claude_desktop(java, args_file)
                win_path = fake_home / "AppData" / "Roaming" / "Claude" / "claude_desktop_config.json"
                self.assertTrue(win_path.is_file())

    def test_copilot_intellij_uses_macos_application_support_and_windows_localappdata(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, _cwd):
                with mock.patch.object(MODULE, "system_name", return_value="Darwin"):
                    MODULE.configure_copilot_intellij(java, args_file)
                mac_path = (
                    fake_home / "Library" / "Application Support"
                    / "github-copilot" / "intellij" / "mcp.json"
                )
                entry = json.loads(mac_path.read_text(encoding="utf-8"))["servers"]["shaft-mcp"]
                self.assertEqual("stdio", entry["type"])
                self.assertEqual(str(java), entry["command"])
                self.assertEqual([f"@{args_file}"], entry["args"])
                with mock.patch.object(MODULE, "system_name", return_value="Windows"):
                    MODULE.configure_copilot_intellij(java, args_file)
                win_path = fake_home / "AppData" / "Local" / "github-copilot" / "intellij" / "mcp.json"
                self.assertTrue(win_path.is_file())
                with mock.patch.object(MODULE, "system_name", return_value="Linux"):
                    MODULE.configure_copilot_intellij(java, args_file)
                linux_path = fake_home / ".config" / "github-copilot" / "intellij" / "mcp.json"
                self.assertTrue(linux_path.is_file())

    def test_vscode_opencode_cursor_and_gemini_merge_project_or_user_json(self):
        specs = (
            ("vscode", ("repo", ".vscode", "mcp.json"), "servers"),
            ("opencode", ("repo", "opencode.json"), "mcp"),
            ("cursor", ("home", ".cursor", "mcp.json"), "mcpServers"),
            ("gemini", ("home", ".gemini", "settings.json"), "mcpServers"),
        )
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, cwd):
                for client, parts, key in specs:
                    base = fake_home if parts[0] == "home" else cwd
                    path = base.joinpath(*parts[1:])
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_text(
                        json.dumps({key: {"other": {"command": "keep"}}}),
                        encoding="utf-8",
                    )
                    MODULE.configure_client(client, java, args_file)
                    written = json.loads(path.read_text(encoding="utf-8"))
                    entry = written[key]["shaft-mcp"]
                    self.assertEqual("keep", written[key]["other"]["command"])
                    if client == "opencode":
                        self.assertEqual([str(java), f"@{args_file}"], entry["command"])
                    else:
                        self.assertEqual(str(java), entry["command"])
                        self.assertEqual([f"@{args_file}"], entry["args"])

    def test_cursor_project_file_wins_when_it_already_names_shaft(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, cwd):
                project = cwd / ".cursor" / "mcp.json"
                project.parent.mkdir(parents=True)
                project.write_text(
                    json.dumps({"mcpServers": {
                        "shaft-mcp": {"command": "old", "args": ["@old"]},
                        "other": {"command": "keep"},
                    }}),
                    encoding="utf-8",
                )
                MODULE.configure_cursor(java, args_file)
                written = json.loads(project.read_text(encoding="utf-8"))
                self.assertEqual(str(java), written["mcpServers"]["shaft-mcp"]["command"])
                self.assertEqual("keep", written["mcpServers"]["other"]["command"])
                self.assertFalse((fake_home / ".cursor" / "mcp.json").exists())

    def test_configure_copilot_merges_without_dropping_siblings(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            completed = subprocess.CompletedProcess(["copilot"], 0, "ok", "")
            with isolated_client_home(root) as (fake_home, _cwd), mock.patch.object(
                MODULE, "require_command", return_value=Path("copilot")
            ), mock.patch.object(MODULE, "run_checked", return_value=completed):
                config = fake_home / ".copilot" / "mcp-config.json"
                config.parent.mkdir(parents=True)
                config.write_text(
                    json.dumps({"mcpServers": {"other": {"command": "keep"}}}),
                    encoding="utf-8",
                )
                MODULE.configure_copilot(java, args_file)
            entry = json.loads(config.read_text(encoding="utf-8"))["mcpServers"]
            self.assertEqual("keep", entry["other"]["command"])
            self.assertEqual("local", entry["shaft-mcp"]["type"])
            self.assertEqual(["*"], entry["shaft-mcp"]["tools"])
            self.assertEqual(str(java), entry["shaft-mcp"]["command"])

    def test_json_merge_restores_the_backup_when_verification_fails(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, _cwd):
                config = fake_home / ".claude.json"
                original = '{"theme": "dark"}\n'
                config.write_text(original, encoding="utf-8")
                with mock.patch.object(
                    MODULE, "verify_json_entry", side_effect=MODULE.InstallError("bad", 5)
                ):
                    with self.assertRaises(MODULE.InstallError):
                        MODULE.configure_claude_code(java, args_file)
                self.assertEqual(original, config.read_text(encoding="utf-8"))
                leftovers = [path.name for path in config.parent.iterdir() if "shaft-mcp-backup" in path.name]
                self.assertEqual([], leftovers)

    def test_path_shim_installs_shaft_beside_shaft_cli(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            wrapper = root / "shaft-cli"
            wrapper.write_text("#!/bin/sh\n", encoding="utf-8")
            fake_home = root / "home"
            with mock.patch.object(MODULE, "system_name", return_value="Linux"), mock.patch.object(
                MODULE, "home", return_value=fake_home
            ):
                shim = MODULE.install_shaft_cli_shim(wrapper)
            self.assertEqual(fake_home / ".local" / "bin" / "shaft-cli", shim)
            for name in ("shaft", "shaft-cli"):
                path = fake_home / ".local" / "bin" / name
                self.assertIn(str(wrapper), path.read_text(encoding="utf-8"))
                self.assertTrue(os.access(path, os.X_OK))
            alias = wrapper.with_name("shaft")
            self.assertTrue(alias.is_file())
            self.assertIn(str(wrapper), alias.read_text(encoding="utf-8"))
            with mock.patch.object(MODULE, "system_name", return_value="Windows"):
                filename, body = MODULE._launcher_alias_body(wrapper)
            self.assertEqual("shaft.cmd", filename)
            self.assertIn(str(wrapper), body)

    def test_ensure_up_to_date_is_zero_network_noop_when_healthy_across_hosts(self):
        canonical_hosts = ("claude", "codex", "copilot", "gemini", "grok", "opencode", "cursor", "antigravity")
        for host in canonical_hosts:
            self.assertIn(host, MODULE.TARGETS)
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            fake_home = root / "home"
            workspace = root / "project"
            workspace.mkdir(parents=True)
            app_root = fake_home / ".shaft"
            skills_root = workspace / ".agents" / "skills" / "shaft-developer"
            (skills_root / "references").mkdir(parents=True)
            (skills_root / "SKILL.md").write_text("# skill\n", encoding="utf-8")
            (skills_root / "references" / "routing.md").write_text("# routing\n", encoding="utf-8")
            java = root / "java"
            java.write_text("#!/bin/sh\n", encoding="utf-8")
            jar = root / "shaft-mcp.jar"
            jar.write_bytes(b"mcp")
            cli_jar = root / "shaft-cli.jar"
            cli_jar.write_bytes(b"cli")
            args_file = app_root / "versions" / "1.2.3" / "shaft-mcp.args"
            args_file.parent.mkdir(parents=True)
            args_file.write_text("-cp mcp\n", encoding="utf-8")
            codex_cfg = fake_home / ".codex" / "config.toml"
            codex_cfg.parent.mkdir(parents=True)
            codex_cfg.write_text("[mcp_servers.shaft-mcp]\ncommand = 'java'\n", encoding="utf-8")
            receipt = MODULE.build_install_receipt(
                version="1.2.3",
                client="codex",
                java=java,
                mcp_jar=jar,
                cli_jar=cli_jar,
                cli_launcher=None,
                skills_paths=[workspace / ".agents" / "skills"],
                args_file=args_file,
                host_config=codex_cfg,
            )
            fake_doctor = {
                "status": "healthy",
                "components": {
                    "java": {"status": "healthy"},
                    "shaft-mcp": {"status": "healthy"},
                    "shaft-cli": {"status": "healthy"},
                    "shaft-skills": {"status": "healthy"},
                    "host-config": {"status": "healthy", "client": "codex"},
                },
            }
            stdout = io.StringIO()
            old_cwd = Path.cwd()
            os.chdir(workspace)
            try:
                with temporary_environment(**_sandbox_home_env(fake_home)), \
                     mock.patch.object(MODULE, "home", return_value=fake_home), \
                     mock.patch.object(MODULE, "application_data_root", return_value=app_root), \
                     mock.patch.object(MODULE, "doctor_report", return_value=fake_doctor), \
                     mock.patch.object(MODULE, "download_file", side_effect=AssertionError("network must not run")), \
                     mock.patch.object(MODULE, "resolve_shaft_mcp_version", side_effect=AssertionError("network must not run")), \
                     contextlib.redirect_stdout(stdout):
                    MODULE.write_receipt(receipt)
                    code = MODULE.main(["--ensure-up-to-date", "--client", "codex", "--version", "1.2.3", "--install-shaft-cli", "--install-shaft-skills", "--json"])
            finally:
                os.chdir(old_cwd)
            self.assertEqual(0, code)
            parsed = json.loads(stdout.getvalue())
            self.assertTrue(parsed["upToDate"])
            self.assertEqual("noop", parsed["action"])
            self.assertEqual("1.2.3", parsed["version"])

            # Version mismatch triggers evaluation -> upgrade path (not noop).
            old_cwd = Path.cwd()
            os.chdir(workspace)
            try:
                with temporary_environment(**_sandbox_home_env(fake_home)), \
                     mock.patch.object(MODULE, "home", return_value=fake_home), \
                     mock.patch.object(MODULE, "application_data_root", return_value=app_root), \
                     mock.patch.object(MODULE, "doctor_report", return_value=fake_doctor):
                    args = MODULE.parse_args(["--ensure-up-to-date", "--client", "codex", "--version", "1.2.4"])
                    is_current, _, _, reason = MODULE._evaluate_up_to_date(args, workspace)
            finally:
                os.chdir(old_cwd)
            self.assertFalse(is_current)
            self.assertEqual("version mismatch", reason)



    def test_tui_active_tree_absorbs_logs_and_clamps_long_details_without_stacking(self):
        class FakeTty(io.StringIO):
            def isatty(self) -> bool:
                return True

        tty = FakeTty()
        long_paths = ", ".join(f"/media/workspace/Data/SHAFT_ENGINE/{d}/skills" for d in (".agents", ".claude", ".opencode"))
        with temporary_environment(CI="", GITHUB_ACTIONS="", TERM="xterm-256color", COLORTERM="truecolor"), \
             mock.patch.object(MODULE.shutil, "get_terminal_size", return_value=os.terminal_size((80, 24))):
            with MODULE.SevenStageProgressTree(stream=tty) as tree:
                self.assertTrue(tree.interactive)
                tree.start(0, "workspace SHAFT_ENGINE")
                MODULE.log("Resolving io.github.shafthq:shaft-mcp:LATEST...")
                MODULE.progress("Skills", 100, 100, final=False)
                MODULE.overall_progress("Skills", 4, 4, final=False)
                tree.complete(0, "version 10.4.20261127")
                tree.start(4, long_paths)
                for line in tree.render_lines():
                    visible = MODULE._ANSI_STRIP_RE.sub("", line)
                    self.assertLessEqual(len(visible), 79, f"line exceeded terminal width and would wrap: {visible!r}")
                tree.complete(4, "1 root(s)")
                final_lines = [MODULE._ANSI_STRIP_RE.sub("", r) for r in tree.render_lines()]
        self.assertEqual(7, len(final_lines))
        self.assertTrue(final_lines[0].strip().startswith("[✓] Resolve release & workspace"))
        self.assertNotIn("Resolving io.github.shafthq", "\n".join(final_lines))

    def test_progress_line_clears_before_log_preventing_100_percent_garble(self):
        class FakeTty(io.StringIO):
            def isatty(self) -> bool:
                return True

        tty = FakeTty()
        with mock.patch.object(MODULE.sys, "stderr", tty):
            MODULE._PROGRESS_LINE_DIRTY[0] = False
            MODULE.progress_count("Skills", 12, 12, final=False)
            MODULE.log("SHAFT Engine agentic tools are already up to date (10.4.20261127).")
        raw = tty.getvalue()
        self.assertNotIn("Skillsto date", raw)
        self.assertIn("\r\x1b[2KSHAFT Engine agentic tools are already up to date", raw)

    def test_banner_never_prints_literal_latest_and_summary_uses_ce_card_layout(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ws = root / "consumer-app"
            ws.mkdir()
            lines = MODULE.render_brand_lockup(version="LATEST", workspace=ws, width=80, color=False)
            joined = "\n".join(lines)
            self.assertNotIn("SHAFT Engine LATEST", joined)
            self.assertIn("SHAFT Engine · Agentic Tools", joined)

            args = MODULE.parse_args(["--codex", "--install-shaft-cli", "--install-shaft-skills"])
            receipt_file = root / "install-receipt.json"
            receipt = {
                "version": "10.4.20261127",
                "components": {
                    "java": {"status": "healthy", "path": "/usr/lib/jvm/java-25-openjdk-amd64/bin/java"},
                    "shaft-mcp": {"status": "healthy", "version": "10.4.20261127"},
                    "shaft-cli": {"status": "healthy", "version": "10.4.20261127"},
                    "shaft-skills": {"status": "healthy", "paths": [str(ws / ".agents" / "skills")]},
                },
            }
            with mock.patch.object(MODULE.shutil, "get_terminal_size", return_value=os.terminal_size((80, 24))):
                card = MODULE.format_install_summary_card(
                    args,
                    version="10.4.20261127",
                    skills_installed=True,
                    skills_paths=[ws / ".agents" / "skills"],
                    shaft_cli_launcher=root / "shaft",
                    receipt=receipt,
                    receipt_file=receipt_file,
                    elapsed="00:16",
                )
            plain_card = [MODULE._ANSI_STRIP_RE.sub("", row) for row in card]
            for row in plain_card:
                self.assertLessEqual(len(row), 79, row)
                self.assertNotIn("----------------", row)
            card_text = "\n".join(plain_card)
            self.assertIn("Installed in 00:16", card_text)
            self.assertIn("Doctor 4/4", card_text)
            self.assertIn("Components", card_text)
            self.assertIn("Next", card_text)

    def test_user_scope_places_skills_in_user_home_without_polluting_project_repo(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake_home = root / "home"
            fake_home.mkdir()
            repo = root / "clean-repo"
            repo.mkdir()
            with temporary_environment(CHAOS_ENGINE_SCOPE="user", CHAOS_ENGINE_USER_HOSTS="", CHAOS_ENGINE_HOST=""), \
                 mock.patch.object(MODULE, "home", return_value=fake_home):
                installed = MODULE.install_shaft_skills(repo, root / "bootstrap", None)
                self.assertEqual([fake_home / ".agents" / "skills"], installed)
                self.assertTrue((fake_home / ".agents" / "skills" / "shaft-developer" / "SKILL.md").is_file())
                self.assertEqual([], list(repo.iterdir()), "CHAOS_ENGINE_SCOPE=user must not pollute project repo")

    def test_user_skill_targets_accepts_host_home_outside_user_home(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake_home = root / "home"
            fake_home.mkdir()
            custom_gemini = root / "custom-gemini-home"
            custom_gemini.mkdir()
            with temporary_environment(GEMINI_HOME=str(custom_gemini)), \
                 mock.patch.object(MODULE, "home", return_value=fake_home):
                targets = MODULE.user_skill_targets("gemini")
                self.assertEqual([custom_gemini / "skills"], targets)

    def test_resolve_java25_asset_reads_adoptium_link_and_checksum(self):
        digest = "a" * 64
        payload = json.dumps([{
            "binary": {
                "package": {
                    "link": "https://github.com/adoptium/temurin25-binaries/releases/download/jdk-25/OpenJDK25U.tar.gz",
                    "checksum": digest.upper(),
                }
            }
        }]).encode("utf-8")
        with mock.patch.object(MODULE, "download_bytes", return_value=payload):
            link, checksum = MODULE.resolve_java25_asset("linux", "x64")
        self.assertEqual("https://github.com/adoptium/temurin25-binaries/releases/download/jdk-25/OpenJDK25U.tar.gz", link)
        self.assertEqual(digest, checksum)

    def test_download_java25_rejects_checksum_mismatch_and_cleans_archive(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            expected = "b" * 64
            def fake_download(_url, output, _label=None):
                output.parent.mkdir(parents=True, exist_ok=True)
                output.write_bytes(b"corrupted-jdk-payload")
            with mock.patch.object(MODULE, "resolve_java25_asset", return_value=("https://example.invalid/jdk.tar.gz", expected)), \
                 mock.patch.object(MODULE, "download_file", side_effect=fake_download):
                with self.assertRaises(MODULE.InstallError) as ctx:
                    MODULE.download_java25(root)
            self.assertEqual(3, ctx.exception.code)
            self.assertEqual([], list((root / "downloads").glob("*")))

    def test_extract_archive_rejects_zip_and_tar_traversal_entries(self):
        import tarfile

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bad_zip = root / "bad.zip"
            with zipfile.ZipFile(bad_zip, "w") as zf:
                zf.writestr("../escape.txt", "boom")
            with self.assertRaises(MODULE.InstallError) as zip_ctx:
                MODULE.extract_archive(bad_zip, root / "out-zip")
            self.assertEqual(3, zip_ctx.exception.code)

            bad_tar = root / "bad.tar.gz"
            with tarfile.open(bad_tar, "w:gz") as tf:
                info = tarfile.TarInfo("../escape.txt")
                data = b"boom"
                info.size = len(data)
                tf.addfile(info, io.BytesIO(data))
            with self.assertRaises(MODULE.InstallError) as tar_ctx:
                MODULE.extract_archive(bad_tar, root / "out-tar")
            self.assertEqual(3, tar_ctx.exception.code)
            self.assertFalse((root / "escape.txt").exists())

    def test_resolve_installer_ref_prefers_env_override_then_release_tag(self):
        with temporary_environment(SHAFT_MCP_INSTALLER_REF="main", SHAFT_MCP_RELEASE_TAG="10.4.20261211"):
            self.assertEqual("main", MODULE.resolve_installer_ref())
        with temporary_environment(SHAFT_MCP_INSTALLER_REF="", SHAFT_MCP_RELEASE_TAG="10.4.20261211"):
            self.assertEqual("10.4.20261211", MODULE.resolve_installer_ref())
        with temporary_environment(SHAFT_MCP_INSTALLER_REF="", SHAFT_MCP_RELEASE_TAG=""):
            with mock.patch.object(MODULE, "DEFAULT_INSTALLER_REF", "10.4.20261201"):
                self.assertEqual("10.4.20261201", MODULE.resolve_installer_ref())
            with mock.patch.object(MODULE, "DEFAULT_INSTALLER_REF", ""), \
                 mock.patch.object(MODULE, "latest_release_tag", return_value="10.4.20261211"):
                self.assertEqual("10.4.20261211", MODULE.resolve_installer_ref())

    def test_probe_shaft_skills_detects_layout_drift_and_copy_prunes_stale_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / "source"
            target = root / "target"
            (source / "shaft-developer" / "references" / "specialists").mkdir(parents=True)
            (source / "shaft-developer" / "references" / "specialists" / "mobile-actions.md").write_text("# Mobile\n", encoding="utf-8")
            (source / "shaft-developer" / "scripts").mkdir(parents=True)
            (source / "shaft-developer" / "scripts" / "sync.py").write_text("#!/usr/bin/env python3\n", encoding="utf-8")
            (source / "shaft-developer" / "SKILL.md").write_text("---\nname: shaft-developer\ndescription: x\n---\n", encoding="utf-8")
            (source / "shaft-developer" / "references" / "routing.md").write_text("# Routing\n", encoding="utf-8")
            (source / "shaft-developer" / "references" / "mobile-session-policy.md").write_text("# Policy\n", encoding="utf-8")

            stale_dir = target / "shaft-developer" / "references"
            stale_dir.mkdir(parents=True)
            (target / "shaft-developer" / "SKILL.md").write_text("---\nname: shaft-developer\n---\n", encoding="utf-8")
            (stale_dir / "routing.md").write_text("[old](../../shaft-mobile/SKILL.md)\n", encoding="utf-8")
            (stale_dir / "obsolete.md").write_text("stale\n", encoding="utf-8")
            (target / "INVENTORY.md").write_text("# SHAFT Skills Inventory\n", encoding="utf-8")
            (target / "references").mkdir(parents=True)
            (target / "references" / "routing.md").write_text("[old](../../shaft-mobile/SKILL.md)\n", encoding="utf-8")
            retired_legacy = target / "shaft-test-completion"
            retired_legacy.mkdir(parents=True)
            (retired_legacy / "SKILL.md").write_text("---\nname: shaft-test-completion\n---\n# SHAFT legacy\n", encoding="utf-8")
            custom = target / "user-custom-skill"
            custom.mkdir(parents=True)
            (custom / "SKILL.md").write_text("---\nname: user-custom-skill\n---\n", encoding="utf-8")

            status, detail = MODULE._probe_shaft_skills_status({"paths": [str(target)]})
            self.assertEqual("stale", status)
            self.assertIsNotNone(detail)

            MODULE.copy_shaft_skills(source, target)
            self.assertFalse((stale_dir / "obsolete.md").exists())
            self.assertFalse((target / "INVENTORY.md").exists())
            self.assertFalse((target / "references").exists())
            self.assertFalse(retired_legacy.exists())
            self.assertTrue((custom / "SKILL.md").is_file())
            status_after, detail_after = MODULE._probe_shaft_skills_status({"paths": [str(target)]})
            self.assertEqual("healthy", status_after)
            self.assertIsNone(detail_after)

        parsed = MODULE.parse_install_args(["--sync-skills"])
        self.assertTrue(parsed.install_shaft_skills)


    def test_multi_client_all_and_comma_list_accumulate_receipts(self):
        args_all = MODULE.parse_args(["--client", "all"])
        self.assertEqual("all", args_all.client)
        self.assertEqual(list(MODULE.TARGETS), args_all.clients)

        args_multi = MODULE.parse_args(["--client", "claude,gemini,grok"])
        self.assertEqual(["claude", "gemini", "grok"], args_multi.clients)

        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            with isolated_client_home(root) as (fake_home, cwd):
                java = root / "java"
                java.write_text("", encoding="utf-8")
                args_file = root / "shaft-mcp.args"
                args_file.write_text("", encoding="utf-8")
                mcp_jar = root / "shaft-mcp.jar"
                mcp_jar.write_text("jar", encoding="utf-8")
                r1 = MODULE.build_install_receipt(
                    version="1.0.0",
                    client="claude",
                    java=java,
                    mcp_jar=mcp_jar,
                    cli_jar=None,
                    cli_launcher=None,
                    skills_paths=[cwd / ".claude" / "skills"],
                    args_file=args_file,
                    host_config=fake_home / ".claude.json",
                )
                MODULE.write_receipt(r1)
                r2 = MODULE.merge_with_previous_receipt(
                    MODULE.build_install_receipt(
                        version="1.0.0",
                        client="gemini,grok",
                        java=java,
                        mcp_jar=mcp_jar,
                        cli_jar=None,
                        cli_launcher=None,
                        skills_paths=[cwd / ".agents" / "skills", cwd / ".grok" / "skills"],
                        args_file=args_file,
                        host_configs={
                            "gemini": fake_home / ".gemini" / "settings.json",
                            "grok": cwd / ".grok" / "config.toml",
                        },
                    )
                )
                self.assertEqual(["claude", "gemini", "grok"], r2["clients"])
                hosts_map = r2["components"]["host-config"]["hosts"]
                self.assertEqual(str(fake_home / ".claude.json"), hosts_map["claude"]["path"])
                self.assertEqual(str(fake_home / ".gemini" / "settings.json"), hosts_map["gemini"]["path"])
                self.assertEqual(str(cwd / ".grok" / "config.toml"), hosts_map["grok"]["path"])

    def test_mcp_scope_project_and_new_five_hosts_and_copilot_fallback(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            java = root / "java"
            args_file = root / "shaft-mcp.args"
            with isolated_client_home(root) as (fake_home, cwd):
                with mock.patch.object(MODULE, "command_path", return_value=None):
                    MODULE.configure_copilot(java, args_file, mcp_scope="project")
                proj_mcp = json.loads((cwd / ".mcp.json").read_text(encoding="utf-8"))
                self.assertEqual(str(java), proj_mcp["mcpServers"]["shaft-mcp"]["command"])

                for cid, rel, prop in (
                    ("cursor", ".cursor/mcp.json", "mcpServers"),
                    ("gemini", ".gemini/settings.json", "mcpServers"),
                    ("vscode", ".vscode/mcp.json", "servers"),
                    ("opencode", "opencode.json", "mcp"),
                    ("roo", ".roo/mcp.json", "mcpServers"),
                    ("junie", ".junie/mcp/mcp.json", "mcpServers"),
                    ("kiro", ".kiro/settings/mcp.json", "mcpServers"),
                ):
                    MODULE.configure_client(cid, java, args_file, mcp_scope="project")
                    written = json.loads((cwd / rel).read_text(encoding="utf-8"))
                    self.assertIn("shaft-mcp", written[prop])

                MODULE.configure_client("grok", java, args_file, mcp_scope="project")
                grok_toml = tomllib.loads((cwd / ".grok" / "config.toml").read_text(encoding="utf-8"))
                self.assertIs(True, grok_toml["tools"]["respect_gitignore"])
                self.assertIs(False, grok_toml["features"]["worktree_inherits_main_approvals"])
                self.assertIs(False, grok_toml["compat"]["claude"]["sessions"])
                self.assertIs(False, grok_toml["compat"]["cursor"]["sessions"])

                MODULE.configure_client("windsurf", java, args_file, mcp_scope="user")
                ws_cfg = fake_home / ".codeium" / "windsurf" / "mcp_config.json"
                self.assertIn("shaft-mcp", json.loads(ws_cfg.read_text(encoding="utf-8"))["mcpServers"])

                with mock.patch.object(MODULE, "system_name", return_value="Linux"):
                    MODULE.configure_client("cline", java, args_file, mcp_scope="user")
                cline_cfg = (
                    fake_home
                    / ".config"
                    / "Code"
                    / "User"
                    / "globalStorage"
                    / "saoudrizwan.claude-dev"
                    / "settings"
                    / "cline_mcp_settings.json"
                )
                self.assertIn("shaft-mcp", json.loads(cline_cfg.read_text(encoding="utf-8"))["mcpServers"])

    def test_copy_shaft_skills_ships_skill_index_and_cache_digests(self):
        source = REPO_ROOT / "shaft-skills"
        files = MODULE.shaft_skill_files(source)
        self.assertIn("skill-index.json", files)
        self.assertIn("cache/cli-commands.digest.json", files)
        self.assertIn("cache/fluent-api.digest.json", files)
        self.assertIn("cache/mcp-tool-schemas.digest.json", files)
        self.assertIn("cache/properties.digest.json", files)
        with tempfile.TemporaryDirectory() as temp_dir:
            target = Path(temp_dir) / "skills"
            MODULE.copy_shaft_skills(source, target)
            self.assertTrue((target / "skill-index.json").is_file())
            self.assertTrue((target / "cache" / "mcp-tool-schemas.digest.json").is_file())

    def test_antigravity_user_skill_targets_and_auto_detection(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake_home = root / "home"
            fake_home.mkdir()
            with temporary_environment(GEMINI_HOME="", CHAOS_ENGINE_USER_HOSTS="", CHAOS_ENGINE_HOST=""), \
                 mock.patch.object(MODULE, "home", return_value=fake_home):
                self.assertEqual(
                    _resolved([fake_home / ".gemini" / "skills", fake_home / ".agents" / "skills"]),
                    _resolved(MODULE.user_skill_targets("antigravity")),
                )
                (fake_home / ".gemini" / "config").mkdir(parents=True)
                self.assertEqual(
                    _resolved([
                        fake_home / ".gemini" / "skills",
                        fake_home / ".gemini" / "config" / "skills",
                        fake_home / ".agents" / "skills",
                    ]),
                    _resolved(MODULE.user_skill_targets("antigravity")),
                )
                custom_gemini = root / "custom-gemini"
                (custom_gemini / "config").mkdir(parents=True)
                with temporary_environment(GEMINI_HOME=str(custom_gemini)):
                    self.assertEqual(
                        _resolved([
                            custom_gemini / "skills",
                            custom_gemini / "config" / "skills",
                            fake_home / ".agents" / "skills",
                        ]),
                        _resolved(MODULE.user_skill_targets(["gemini", "antigravity"])),
                    )
                for rel in (".claude", ".config/opencode", ".cursor", ".codex", ".copilot", ".grok"):
                    (fake_home / rel).mkdir(parents=True, exist_ok=True)
                auto_targets = _resolved(MODULE.user_skill_targets(None))
                for expected in (
                    fake_home / ".agents" / "skills",
                    fake_home / ".claude" / "skills",
                    fake_home / ".config" / "opencode" / "skills",
                    fake_home / ".gemini" / "skills",
                    fake_home / ".gemini" / "config" / "skills",
                    fake_home / ".cursor" / "skills",
                    fake_home / ".codex" / "skills",
                    fake_home / ".copilot" / "skills",
                    fake_home / ".grok" / "skills",
                ):
                    self.assertIn(expected.resolve(), auto_targets)

                with temporary_environment(CHAOS_ENGINE_HOST="all"):
                    all_targets = _resolved(MODULE.user_skill_targets(None))
                for expected in (
                    fake_home / ".agents" / "skills",
                    fake_home / ".claude" / "skills",
                    fake_home / ".config" / "opencode" / "skills",
                    fake_home / ".gemini" / "skills",
                    fake_home / ".gemini" / "config" / "skills",
                    fake_home / ".cursor" / "skills",
                    fake_home / ".copilot" / "skills",
                    fake_home / ".grok" / "skills",
                ):
                    self.assertIn(expected.resolve(), all_targets)

                with temporary_environment(CHAOS_ENGINE_USER_HOSTS="antigravity,custom-unknown"):
                    mixed_targets = _resolved(MODULE.user_skill_targets(None))
                self.assertIn((fake_home / ".gemini" / "skills").resolve(), mixed_targets)
                self.assertIn((fake_home / ".agents" / "skills").resolve(), mixed_targets)

    def test_user_skill_targets_skips_symlinked_optional_host_dirs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake_home = root / "home"
            fake_home.mkdir()
            (fake_home / ".gemini").mkdir()
            linked_target = root / "external-dir"
            linked_target.mkdir()
            try:
                (fake_home / ".gemini" / "config").symlink_to(linked_target, target_is_directory=True)
                (fake_home / ".cursor").symlink_to(linked_target, target_is_directory=True)
            except (OSError, NotImplementedError) as exc:
                self.skipTest(f"symlink creation unavailable: {exc}")
            with temporary_environment(GEMINI_HOME="", CHAOS_ENGINE_USER_HOSTS="", CHAOS_ENGINE_HOST=""), \
                 mock.patch.object(MODULE, "home", return_value=fake_home):
                ag_targets = _resolved(MODULE.user_skill_targets("antigravity"))
                self.assertEqual(
                    _resolved([fake_home / ".gemini" / "skills", fake_home / ".agents" / "skills"]),
                    ag_targets,
                )
                auto_targets = _resolved(MODULE.user_skill_targets(None))
                self.assertEqual(
                    _resolved([fake_home / ".agents" / "skills", fake_home / ".gemini" / "skills"]),
                    auto_targets,
                )

    def test_quiet_flag_and_env_suppress_output_while_keeping_json_and_debug(self):
        for cmd in ("status", "doctor", "repair", "rollback", "uninstall"):
            argv = [cmd, "--component", "shaft-mcp", "-q"] if cmd == "repair" else [cmd, "-q"]
            parsed = MODULE.parse_args(argv)
            self.assertIs(True, parsed.quiet, cmd)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with isolated_client_home(root) as (fake_home, _cwd), \
                 mock.patch.object(MODULE, "application_data_root", return_value=root), \
                 mock.patch.object(MODULE, "bootstrap_root", return_value=fake_home / "bootstrap"):
                stdout, stderr = io.StringIO(), io.StringIO()
                with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                    code = MODULE.main(["--antigravity", "--skip-shaft-skills", "--dry-run", "-q"])
                self.assertEqual(0, code)
                self.assertEqual("", stdout.getvalue())
                self.assertEqual("", stderr.getvalue())

                stdout, stderr = io.StringIO(), io.StringIO()
                with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                    code = MODULE.main(["--antigravity", "--skip-shaft-skills", "--dry-run", "--quiet", "--json"])
                self.assertEqual(0, code)
                self.assertTrue(json.loads(stdout.getvalue())["dryRun"])
                self.assertEqual("", stderr.getvalue())

                stdout, stderr = io.StringIO(), io.StringIO()
                with temporary_environment(SHAFT_MCP_QUIET="1"), \
                     contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                    self.assertEqual(1, MODULE.main(["status"]))
                    self.assertEqual(1, MODULE.main(["doctor"]))
                self.assertEqual("", stdout.getvalue())
                self.assertEqual("", stderr.getvalue())

                stderr = io.StringIO()
                with temporary_environment(SHAFT_MCP_QUIET="1", SHAFT_MCP_DEBUG="1"), \
                     contextlib.redirect_stderr(stderr):
                    MODULE.debug("visible when debug enabled")
                self.assertIn("visible when debug enabled", stderr.getvalue())

    def test_sequential_multi_host_install_and_ensure_up_to_date_quiet_json(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with isolated_client_home(root) as (fake_home, _cwd):
                app_root = fake_home / ".shaft"
                java = root / "java"
                java.write_text("#!/bin/sh\n", encoding="utf-8")
                jar = root / "shaft-mcp.jar"
                jar.write_bytes(b"mcp")
                cli_jar = root / "shaft-cli.jar"
                cli_jar.write_bytes(b"cli")
                args_file = app_root / "versions" / "1.2.3" / "shaft-mcp.args"
                args_file.parent.mkdir(parents=True)
                args_file.write_text("-cp mcp\n", encoding="utf-8")
                claude_cfg = fake_home / ".claude.json"
                ag_cfg = fake_home / ".gemini" / "config" / "mcp_config.json"
                with mock.patch.object(MODULE, "application_data_root", return_value=app_root):
                    MODULE.configure_client("claude", java, args_file)
                    r1 = MODULE.build_install_receipt(
                        version="1.2.3", client="claude", java=java, mcp_jar=jar,
                        cli_jar=cli_jar, cli_launcher=None, skills_paths=[],
                        args_file=args_file, host_config=claude_cfg,
                    )
                    MODULE.write_receipt(r1)
                    MODULE.configure_client("antigravity", java, args_file)
                    r2 = MODULE.merge_with_previous_receipt(
                        MODULE.build_install_receipt(
                            version="1.2.3", client="antigravity", java=java, mcp_jar=jar,
                            cli_jar=None, cli_launcher=None, skills_paths=[],
                            args_file=args_file, host_config=ag_cfg,
                        )
                    )
                    MODULE.write_receipt(r2)
                    stdout, stderr = io.StringIO(), io.StringIO()
                    with mock.patch.object(MODULE, "download_file", side_effect=AssertionError("network")), \
                         mock.patch.object(MODULE, "resolve_shaft_mcp_version", side_effect=AssertionError("network")), \
                         mock.patch.object(MODULE, "is_java25", return_value=True), \
                         contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                        code = MODULE.main([
                            "--ensure-up-to-date", "--client", "antigravity",
                            "--install-shaft-cli", "--skip-shaft-skills", "--quiet", "--json",
                        ])
                self.assertEqual(0, code)
                self.assertEqual("", stderr.getvalue())
                payload = json.loads(stdout.getvalue())
                self.assertIs(True, payload["upToDate"])
                self.assertEqual("noop", payload["action"])

    def test_offline_network_errors_exit_with_code_4_and_hint(self):
        for exc in (urllib.error.URLError("offline"), TimeoutError("timed out"), ssl.SSLError("tls")):
            stderr = io.StringIO()
            with mock.patch.object(MODULE, "install", side_effect=exc), \
                 contextlib.redirect_stderr(stderr):
                code = MODULE.main(["--antigravity", "--skip-shaft-skills", "--quiet"])
            self.assertEqual(4, code)
            self.assertIn("offline or network unreachable", stderr.getvalue())
            self.assertIn("--ensure-up-to-date", stderr.getvalue())

    def test_configure_stdio_utf8_reconfigures_streams_safely(self):
        calls: list[tuple[str, str]] = []

        class MockStream:
            def reconfigure(self, *, encoding: str, errors: str) -> None:
                calls.append((encoding, errors))

        class FailingStream:
            def reconfigure(self, *, encoding: str, errors: str) -> None:
                raise ValueError(f"cannot set {encoding}/{errors}")

        with mock.patch.object(MODULE.sys, "stdout", MockStream()), \
             mock.patch.object(MODULE.sys, "stderr", FailingStream()):
            MODULE._configure_stdio_utf8()
        self.assertEqual([("utf-8", "replace")], calls)

    def test_chaos_engine_files_hooks_and_sibling_mcp_servers_preserved(self):
        hosts = ("antigravity", "gemini", "claude", "codex", "cursor", "copilot", "grok", "opencode")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with isolated_client_home(root) as (fake_home, cwd):
                app_root = fake_home / ".shaft"
                java = root / "java"
                java.write_text("#!/bin/sh\n", encoding="utf-8")
                args_file = root / "shaft-mcp.args"
                args_file.write_text("-cp mcp\n", encoding="utf-8")
                mcp_jar = root / "shaft-mcp.jar"
                mcp_jar.write_bytes(b"mcp")
                ce_tool = cwd / ".chaos-engine" / "tool.py"
                ce_tool.parent.mkdir(parents=True)
                ce_tool.write_text("# ce tool\n", encoding="utf-8")
                ce_skill = cwd / ".agents" / "skills" / "chaos-engine" / "SKILL.md"
                ce_skill.parent.mkdir(parents=True)
                ce_skill.write_text("# chaos-engine\n", encoding="utf-8")
                claude_hook = fake_home / ".claude.json"
                claude_hook.write_text(json.dumps({
                    "hooks": {"PreToolUse": ["ce-hook"]},
                    "mcpServers": {"chaos-engine": {"command": "python3"}},
                }), encoding="utf-8")
                gemini_cfg = fake_home / ".gemini" / "settings.json"
                gemini_cfg.parent.mkdir(parents=True)
                gemini_cfg.write_text(json.dumps({
                    "hooks": {"BeforeTool": ["ce-hook"]},
                    "mcpServers": {"chaos-engine": {"command": "python3"}},
                }), encoding="utf-8")
                codex_cfg = fake_home / ".codex" / "config.toml"
                codex_cfg.parent.mkdir(parents=True)
                codex_cfg.write_text('[mcp_servers.chaos-engine]\ncommand = "python3"\n', encoding="utf-8")
                with mock.patch.object(MODULE, "application_data_root", return_value=app_root), \
                     mock.patch.object(MODULE, "command_path", return_value=None):
                    installed = MODULE.install_shaft_skills(cwd, root / "bootstrap", list(hosts))
                    host_configs = {}
                    for cid in hosts:
                        host_configs[cid] = MODULE.host_config_path(cid)
                        MODULE.configure_client(cid, java, args_file)
                    receipt = MODULE.build_install_receipt(
                        version="1.2.3", client=",".join(hosts), java=java, mcp_jar=mcp_jar,
                        cli_jar=None, cli_launcher=None, skills_paths=installed,
                        args_file=args_file, host_configs=host_configs,
                    )
                    MODULE.write_receipt(receipt)
                    self.assertEqual("# ce tool\n", ce_tool.read_text(encoding="utf-8"))
                    self.assertEqual("# chaos-engine\n", ce_skill.read_text(encoding="utf-8"))
                    stdout, stderr = io.StringIO(), io.StringIO()
                    with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
                        self.assertEqual(0, MODULE.main(["uninstall", "--quiet", "--json"]))
                    self.assertEqual("", stderr.getvalue())
                    self.assertEqual("uninstalled", json.loads(stdout.getvalue())["status"])
                self.assertEqual("# ce tool\n", ce_tool.read_text(encoding="utf-8"))
                self.assertEqual("# chaos-engine\n", ce_skill.read_text(encoding="utf-8"))
                claude_after = json.loads(claude_hook.read_text(encoding="utf-8"))
                self.assertEqual(["ce-hook"], claude_after["hooks"]["PreToolUse"])
                self.assertIn("chaos-engine", claude_after["mcpServers"])
                self.assertNotIn("shaft-mcp", claude_after["mcpServers"])
                gemini_after = json.loads(gemini_cfg.read_text(encoding="utf-8"))
                self.assertEqual(["ce-hook"], gemini_after["hooks"]["BeforeTool"])
                self.assertIn("chaos-engine", gemini_after["mcpServers"])
                self.assertIn("mcp_servers.chaos-engine", codex_cfg.read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
