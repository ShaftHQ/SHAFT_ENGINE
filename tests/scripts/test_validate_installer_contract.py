import importlib.util
import json
import tempfile
import unittest
from pathlib import Path


MODULE_PATH = Path(__file__).resolve().parents[2] / "scripts" / "ci" / "validate_installer_contract.py"
SPEC = importlib.util.spec_from_file_location("validate_installer_contract", MODULE_PATH)
MODULE = importlib.util.module_from_spec(SPEC)
if SPEC.loader is None:
    raise ImportError(f"Unable to load {MODULE_PATH}")
SPEC.loader.exec_module(MODULE)


class ValidateInstallerContractTest(unittest.TestCase):
    def test_valid_contract_passes(self):
        """In-sync targets and installer scripts should pass."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "scripts" / "mcp").mkdir(parents=True, exist_ok=True)

            # Write matching Python TARGETS
            py_installer = root / "scripts/mcp/install_shaft_mcp.py"
            py_installer.write_text(
                'TARGETS = ("codex", "claude", "claude-desktop", "copilot", "copilot-intellij")\n',
                encoding="utf-8"
            )

            (root / "scripts/mcp/install-shaft-agentic-tools.ps1").write_text("# PowerShell installer", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-agentic-tools.sh").write_text("#!/bin/bash\n# Shell installer", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-mcp.ps1").write_text("# deprecated shim", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-mcp.sh").write_text("#!/bin/bash\n# deprecated shim", encoding="utf-8")

            errors = MODULE.validate(root)
            self.assertEqual([], errors, f"Unexpected errors: {errors}")

    def test_empty_targets_fails(self):
        """Empty TARGETS in the Python installer should fail."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "scripts" / "mcp").mkdir(parents=True, exist_ok=True)
            py_installer = root / "scripts/mcp/install_shaft_mcp.py"
            py_installer.write_text('TARGETS = ()\n', encoding="utf-8")
            (root / "scripts/mcp/install-shaft-agentic-tools.ps1").write_text("# PowerShell", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-agentic-tools.sh").write_text("#!/bin/bash", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-mcp.ps1").write_text("# deprecated shim", encoding="utf-8")
            (root / "scripts/mcp/install-shaft-mcp.sh").write_text("#!/bin/bash\n# deprecated shim", encoding="utf-8")

            errors = MODULE.validate(root)
            self.assertTrue(any("unable to parse TARGETS" in e for e in errors), errors)

    def test_missing_installer_script_fails(self):
        """Missing .ps1 or .sh installer script should fail."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "scripts" / "mcp").mkdir(parents=True, exist_ok=True)

            # Write valid matching Python TARGETS
            py_installer = root / "scripts/mcp/install_shaft_mcp.py"
            py_installer.write_text(
                'TARGETS = ("codex", "claude")\n',
                encoding="utf-8"
            )

            (root / "scripts/mcp/install-shaft-agentic-tools.ps1").write_text("# PowerShell", encoding="utf-8")

            errors = MODULE.validate(root)
            self.assertTrue(
                any("install-shaft-agentic-tools.sh" in e and "missing" in e.lower() for e in errors),
                f"Expected error about missing .sh script, got: {errors}",
            )

    def test_parse_targets_extracts_all_targets(self):
        """Parsing TARGETS should extract all quoted strings from tuple."""
        with tempfile.TemporaryDirectory() as tmp:
            py_file = Path(tmp) / "install.py"
            py_file.write_text(
                'TARGETS = ("target1", "target2", "target3")\n',
                encoding="utf-8"
            )

            targets = MODULE.parse_targets_from_python(py_file)
            self.assertEqual({"target1", "target2", "target3"}, targets)

    def test_parse_installer_targets_handles_default_arm(self):
        """Parsing Java should handle default -> "codex" arm without literal CODEX case."""
        with tempfile.TemporaryDirectory() as tmp:
            java_file = Path(tmp) / "Setup.java"
            java_file.write_text(
                '''
                private static final String[] INSTALLER_TARGETS = {
                    "CODEX",
                    "CLAUDE_CODE"
                };

                private static String installerArgumentFor(String target) {
                    return switch (normalize(target, "CODEX")) {
                        case "CLAUDE_CODE" -> "claude";
                        default -> "codex";
                    };
                }
                ''',
                encoding="utf-8"
            )

            mapping = MODULE.parse_installer_targets_from_java(java_file)
            # CODEX should be mapped to "codex" via the default arm
            self.assertEqual("codex", mapping.get("CODEX"))
            self.assertEqual("claude", mapping.get("CLAUDE_CODE"))

    def test_dynamic_targets_follow_the_sibling_host_registry(self):
        """TARGETS = tuple(...) is the registry's installerTarget host ids."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry = {
                "hosts": [
                    {"id": "codex", "installerTarget": True},
                    {"id": "claude-desktop", "installerTarget": False},
                    {"id": "cursor", "installerTarget": True},
                ]
            }
            (root / "agent_hosts.json").write_text(json.dumps(registry), encoding="utf-8")
            installer = root / "install_shaft_agentic_tools.py"
            installer.write_text(
                'TARGETS = tuple(host["id"] for host in AGENT_HOSTS if host.get("installerTarget"))\n',
                encoding="utf-8",
            )
            self.assertEqual({"codex", "cursor"}, MODULE.parse_targets_from_python(installer))

    def test_repository_contract_matches_the_canonical_host_registry(self):
        errors = MODULE.validate(MODULE.ROOT)
        self.assertEqual([], errors, f"Unexpected errors: {errors}")


    def test_digest_packaging_contract_passes_on_repo(self):
        self.assertEqual([], MODULE.digest_packaging_errors(Path(__file__).resolve().parents[2], Path(__file__).resolve().parents[2] / "scripts/mcp/install_shaft_agentic_tools.py"))


if __name__ == "__main__":
    unittest.main()
