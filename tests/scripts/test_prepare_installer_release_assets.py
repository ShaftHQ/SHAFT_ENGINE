"""Contract tests for scripts/ci/prepare_installer_release_assets.py and release checksums (#8329)."""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess  # nosec B404 - fixed sh/python verification over local HTTP fixture server.
import sys
import tempfile
import threading
import unittest
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))  # noqa: E402 - self-locating under python3 -I (#7197)

from scripts.ci.prepare_installer_release_assets import INSTALLER_FILES, stage_installer_assets  # noqa: E402


class _QuietHandler(SimpleHTTPRequestHandler):
    def log_request(self, code: int | str = "-", size: int | str = "-") -> None:
        del code, size


class PrepareInstallerReleaseAssetsTest(unittest.TestCase):
    def test_stage_installer_assets_stamps_version_and_writes_sha256sums(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "assets"
            sums = stage_installer_assets("10.4.20261211", out)
            self.assertTrue(sums.is_file())
            lines = [line for line in sums.read_text(encoding="utf-8").splitlines() if line]
            self.assertEqual(len(INSTALLER_FILES), len(lines))
            parsed = {}
            for line in lines:
                digest, name = line.split(None, 1)
                parsed[name] = digest
                asset = out / name
                self.assertTrue(asset.is_file(), asset)
                self.assertEqual(hashlib.sha256(asset.read_bytes()).hexdigest(), digest)
            self.assertEqual(set(INSTALLER_FILES), set(parsed))
            self.assertIn('DEFAULT_RELEASE_TAG="10.4.20261211"', (out / "install.sh").read_text(encoding="utf-8"))
            self.assertIn('DEFAULT_INSTALLER_REF = "10.4.20261211"', (out / "install_shaft_agentic_tools.py").read_text(encoding="utf-8"))

    def test_install_sh_verifies_sha256sums_and_fails_closed_on_tamper(self) -> None:
        sh_bin = shutil.which("sh")
        curl_bin = shutil.which("curl")
        if not sh_bin or not curl_bin:
            self.skipTest("sh and curl are required to exercise install.sh")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            assets = root / "release-assets"
            stage_installer_assets("10.4.20261211", assets)
            # Replace stage-2 shell script? NO: first verify real script fails when tampered.
            stub_stage2 = "#!/usr/bin/env sh\necho STAGE2_RAN\n"
            (assets / "install-shaft-agentic-tools.sh").write_text(stub_stage2, encoding="utf-8")
            server = ThreadingHTTPServer(("127.0.0.1", 0), partial(_QuietHandler, directory=str(assets)))
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                base_url = f"http://127.0.0.1:{server.server_port}"
                env = dict(os.environ, SHAFT_MCP_INSTALLER_BASE_URL=base_url)
                env.pop("SHAFT_MCP_INSTALLER_REF", None)
                tampered = subprocess.run(  # nosec B603 - fixed local sh fixture execution.
                    [sh_bin, str(assets / "install.sh")],
                    cwd=tmp,
                    env=env,
                    capture_output=True,
                    text=True,
                    check=False,
                    timeout=15,
                )
                self.assertNotEqual(0, tampered.returncode)
                self.assertIn("Checksum verification failed", tampered.stderr)
                self.assertNotIn("STAGE2_RAN", tampered.stdout)

                # Update SHA256SUMS to match stub_stage2; install.sh must pass checksum and execute stage 2.
                sums_lines = []
                for line in (assets / "SHA256SUMS").read_text(encoding="utf-8").splitlines():
                    digest, name = line.split(None, 1)
                    if name == "install-shaft-agentic-tools.sh":
                        digest = hashlib.sha256(stub_stage2.encode("utf-8")).hexdigest()
                    sums_lines.append(f"{digest}  {name}")
                (assets / "SHA256SUMS").write_text("\n".join(sums_lines) + "\n", encoding="utf-8")
                verified = subprocess.run(  # nosec B603 - fixed local sh fixture execution.
                    [sh_bin, str(assets / "install.sh")],
                    cwd=tmp,
                    env=env,
                    capture_output=True,
                    text=True,
                    check=False,
                    timeout=15,
                )
                self.assertEqual(0, verified.returncode, verified.stderr)
                self.assertIn("STAGE2_RAN", verified.stdout)
            finally:
                server.shutdown()
                server.server_close()


if __name__ == "__main__":
    unittest.main()
