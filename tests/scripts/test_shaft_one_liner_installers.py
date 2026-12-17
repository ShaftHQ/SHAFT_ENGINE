"""Public SHAFT MCP/CLI/skills one-liners match the ChaosEngine install shape (#5093)."""

import hashlib
import shutil
import subprocess  # nosec B404 - optional PowerShell parser/checksum smoke test on fixed repo scripts.
import tempfile
from pathlib import Path
from unittest import TestCase, main


ROOT = Path(__file__).resolve().parents[2]
WINDOWS = (
    'irm "https://github.com/AutomatestHQ/shaft/releases/latest/download/install.ps1" | iex'
)
POSIX = (
    'curl -fsSL "https://github.com/AutomatestHQ/shaft/releases/latest/download/install.sh" | bash'
)


class ShaftOneLinerInstallerTest(TestCase):
    def test_documented_one_liners_install_into_the_current_directory(self):
        path = ROOT / "CONTRIBUTING.md"
        self.assertTrue(path.is_file(), path)
        document = path.read_text(encoding="utf-8")
        self.assertIn(WINDOWS, document)
        self.assertIn(POSIX, document)
        self.assertRegex(document, r"Change into the target project|cd into the target project")

    def test_public_scripts_fetch_the_current_installer_without_a_second_copy(self):
        powershell_path = ROOT / "scripts/mcp/install.ps1"
        shell_path = ROOT / "scripts/mcp/install.sh"
        self.assertTrue(powershell_path.is_file(), powershell_path)
        self.assertTrue(shell_path.is_file(), shell_path)
        powershell = powershell_path.read_text(encoding="utf-8")
        shell = shell_path.read_text(encoding="utf-8")
        self.assertIn("install-shaft-agentic-tools.ps1", powershell)
        self.assertIn("install-shaft-agentic-tools.sh", shell)
        self.assertIn("SHA256SUMS", powershell)
        self.assertIn("SHA256SUMS", shell)
        self.assertIn("Invoke-WebRequest", powershell)
        self.assertIn("curl -fsSL", shell)
        for body in (powershell, shell):
            self.assertNotIn("python-build-standalone", body)
            self.assertNotIn("cpython-3.13", body)
            self.assertIn("install-shaft-agentic-tools", body)
            self.assertNotIn("install-shaft-mcp.ps1", body)
            self.assertNotIn("install-shaft-mcp.sh", body)

    def test_shell_installers_default_repository_to_automatest_org(self):
        for rel in (
            "scripts/mcp/install.sh",
            "scripts/mcp/install-shaft-mcp.sh",
            "scripts/mcp/install-shaft-agentic-tools.sh",
        ):
            body = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn("AutomatestHQ/shaft", body, rel)
            self.assertNotIn(":-ShaftHQ/shaft", body, rel)

    def test_powershell_installers_harden_tls12_psmodulepath_hashing_and_execution(self):
        install_ps1 = (ROOT / "scripts/mcp/install.ps1").read_text(encoding="utf-8")
        shim_ps1 = (ROOT / "scripts/mcp/install-shaft-mcp.ps1").read_text(encoding="utf-8")
        agentic_ps1 = (ROOT / "scripts/mcp/install-shaft-agentic-tools.ps1").read_text(encoding="utf-8")
        tasks_ps1 = (ROOT / "tools/agent-infra/install-agent-tasks.ps1").read_text(encoding="utf-8")

        for body in (install_ps1, shim_ps1, agentic_ps1):
            self.assertIn("SecurityProtocolType]::Tls12", body)
        for body in (install_ps1, shim_ps1):
            self.assertIn("PSModulePath", body)
            self.assertIn("Unblock-File", body)
            self.assertIn("Set-ExecutionPolicy -Scope Process -ExecutionPolicy Bypass", body)
        self.assertIn("Get-ShaftFileSha256", install_ps1)
        self.assertIn("SHA256]::Create()", install_ps1)
        self.assertIn('$defaultReleaseTag = ""', install_ps1)
        self.assertIn('$defaultReleaseTag = ""', agentic_ps1)
        self.assertIn("ValueFromRemainingArguments = $true", install_ps1)
        self.assertIn("$RemainingArguments", install_ps1)
        self.assertIn("& $script @RemainingArguments", install_ps1)
        self.assertIn("[Console]::OutputEncoding", agentic_ps1)
        self.assertIn("System.Text.UTF8Encoding", agentic_ps1)
        self.assertIn('$env:PYTHONUTF8 = "1"', agentic_ps1)
        self.assertIn('$env:PYTHONIOENCODING = "utf-8"', agentic_ps1)
        self.assertIn("PSModulePath", agentic_ps1)
        self.assertIn("$PSVersionTable.PSVersion.Major -lt 6", agentic_ps1)
        self.assertIn("sys.version_info >= (3, 9)", agentic_ps1)
        self.assertIn("$installerArguments += $Arguments", agentic_ps1)
        self.assertIn("Get-FileSha256Hex", tasks_ps1)
        self.assertNotIn("Get-FileHash", tasks_ps1)

    def test_powershell_scripts_parse_cleanly_when_shell_available(self):
        shell = shutil.which("pwsh") or shutil.which("powershell.exe") or shutil.which("powershell")
        if shell is None:
            self.skipTest("PowerShell is not installed on this runner")
        targets = (
            ROOT / "scripts/mcp/install.ps1",
            ROOT / "scripts/mcp/install-shaft-mcp.ps1",
            ROOT / "scripts/mcp/install-shaft-agentic-tools.ps1",
            ROOT / "scripts/ci/install_winappdriver.ps1",
            ROOT / "tools/agent-infra/install-agent-tasks.ps1",
        )
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = Path(tmp)
            parser_script = tmp_dir / "parse_check.ps1"
            parser_script.write_text(
                "param([string]$Target)\n"
                "$errors = $null\n"
                "[void][System.Management.Automation.Language.Parser]::ParseFile($Target, [ref]$null, [ref]$errors)\n"
                "if ($errors.Count -gt 0) { $errors | ForEach-Object { Write-Error $_.Message }; exit 1 }\n",
                encoding="utf-8",
            )
            for script_path in targets:
                with self.subTest(script=script_path.name):
                    cmd = [
                        shell,
                        "-NoProfile",
                        "-NonInteractive",
                        "-File",
                        str(parser_script),
                        str(script_path),
                    ]
                    completed = subprocess.run(cmd, capture_output=True, text=True, check=False)  # nosec B603 - resolved PowerShell binary and repo script.
                    self.assertEqual(0, completed.returncode, completed.stderr)

            # Verify Get-ShaftFileSha256 helper extracted from install.ps1 produces exact SHA-256.
            install_text = (ROOT / "scripts/mcp/install.ps1").read_text(encoding="utf-8")
            helper = install_text.split("function Get-ShaftFileSha256", 1)[1].split("function Verify-ReleaseChecksum", 1)[0]
            hash_script = tmp_dir / "hash_check.ps1"
            sample = tmp_dir / "sample.bin"
            sample.write_bytes(b"shaft-installer-hardening")
            hash_script.write_text(
                "param([string]$SamplePath)\n"
                f"function Get-ShaftFileSha256{helper}\n"
                "Get-ShaftFileSha256 $SamplePath\n",
                encoding="utf-8",
            )
            expected = hashlib.sha256(b"shaft-installer-hardening").hexdigest()
            completed = subprocess.run(  # nosec B603 - resolved PowerShell binary and temp fixture.
                [shell, "-NoProfile", "-NonInteractive", "-File", str(hash_script), str(sample)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(0, completed.returncode, completed.stderr)
            self.assertEqual(expected, completed.stdout.strip())


if __name__ == "__main__":
    main()
