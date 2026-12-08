"""Tests for scripts/maintenance/sync_playwright_trace_viewer_origin.py."""

from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path
import zipfile

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))  # noqa: E402 - self-locating under python3 -I

from scripts.maintenance import sync_playwright_trace_viewer_origin as mod  # noqa: E402


def _make_driver_jar(jar_path: Path, version: str, assets: dict[str, bytes]) -> None:
    with zipfile.ZipFile(jar_path, "w") as zf:
        zf.writestr("META-INF/maven/com.microsoft.playwright/driver/pom.properties", f"version={version}\n")
        for rel, data in assets.items():
            zf.writestr(rel, data)


class SyncPlaywrightTraceViewerOriginTest(unittest.TestCase):
    def test_sync_and_check_with_synthetic_driver_jar(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            pom = root / "pom.xml"
            pom.write_text(
                "\n".join(
                    [
                        "<project>",
                        "  <properties>",
                        "    <playwright.version>1.65.2</playwright.version>",
                        "  </properties>",
                        "</project>",
                    ]
                ),
                encoding="utf-8",
            )
            origin = root / "playwright-trace-viewer-origin.json"
            lic_dir = root / "licenses"
            lic_dir.mkdir()
            (lic_dir / "playwright-1.65.1-LICENSE.txt").write_text("old", encoding="utf-8")
            (lic_dir / "playwright-1.65.1-NOTICE.txt").write_text("old", encoding="utf-8")

            assets = {
                "driver/package/lib/vite/traceViewer/index.html": b"<!doctype html><body>v2</body>",
                "driver/package/lib/vite/traceViewer/snapshot.html": b"<!doctype html><body>snap</body>",
                "driver/package/lib/vite/traceViewer/sw.bundle.js": b"console.log(1);",
            }
            jar = root / "driver-1.65.2.jar"
            _make_driver_jar(jar, "1.65.2", assets)
            commit = "be480cb5adbb37990e8c7042025ae2dedfdc330a"

            self.assertFalse(
                mod.sync_origin(
                    pom_path=pom,
                    origin_path=origin,
                    licenses_dir=lic_dir,
                    driver_jar=jar,
                    commit=commit,
                    license_text="Apache License\n",
                    notice_text="Copyright (c) Microsoft Corporation\nderived from the Puppeteer project\n",
                    check_only=True,
                )
            )

            self.assertTrue(
                mod.sync_origin(
                    pom_path=pom,
                    origin_path=origin,
                    licenses_dir=lic_dir,
                    driver_jar=jar,
                    commit=commit,
                    license_text="Apache License\n",
                    notice_text="Copyright (c) Microsoft Corporation\nderived from the Puppeteer project\n",
                    check_only=False,
                )
            )

            self.assertFalse((lic_dir / "playwright-1.65.1-LICENSE.txt").exists())
            self.assertTrue((lic_dir / "playwright-1.65.2-LICENSE.txt").is_file())
            self.assertTrue((lic_dir / "playwright-1.65.2-NOTICE.txt").is_file())

            manifest = json.loads(origin.read_text(encoding="utf-8"))
            self.assertEqual("1.65.2", manifest["version"])
            self.assertEqual("v1.65.2", manifest["tag"])
            self.assertEqual(commit, manifest["commit"])
            self.assertEqual(
                hashlib.sha256(assets["driver/package/lib/vite/traceViewer/index.html"]).hexdigest(),
                manifest["requiredDriverAssets"][0]["sha256"],
            )
            self.assertTrue(
                mod.sync_origin(
                    pom_path=pom,
                    origin_path=origin,
                    licenses_dir=lic_dir,
                    driver_jar=jar,
                    commit=commit,
                    check_only=True,
                )
            )


if __name__ == "__main__":
    unittest.main()
