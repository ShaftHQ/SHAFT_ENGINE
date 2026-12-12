"""Unit tests for scripts/agents/shaft_retro.py (<15ms zero-JVM retrospective helper)."""

from __future__ import annotations

import io
import json
import sys
import tempfile
import time
import unittest
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from scripts.agents import shaft_retro  # noqa: E402


class ShaftRetroPythonCliTest(unittest.TestCase):
    def test_clean_brief_is_zero_bytes_and_fast(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ws = Path(tmp)
            buf = io.StringIO()
            t0 = time.perf_counter()
            with redirect_stdout(buf):
                rc = shaft_retro.main(["brief", "--workspace", str(ws), "--surface", "web", "--files", "LoginTest.java"])
            elapsed_ms = (time.perf_counter() - t0) * 1000.0
            self.assertEqual(0, rc)
            self.assertEqual("", buf.getvalue())
            self.assertLess(elapsed_ms, 50.0)

    def test_two_strike_promotion_redaction_brief_budget_and_resolve(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ws = Path(tmp)
            r1 = shaft_retro.record_item(
                ws,
                title="Pay locator timed out Authorization: Bearer raw-jwt-secret",
                signature="TimeoutException #pay token=my-secret-value",
                surface="web",
                cause="TIMING",
                severity="high",
                run_id="run-1",
                detail="Failed in /home/alice/repo/src/test/java/PayTest.java",
                test_id="PayTest#checkout",
                files=[str(ws / "src/test/java/PayTest.java")],
            )
            self.assertFalse(r1["item"]["persistent"])
            self.assertEqual("", shaft_retro.render_brief(ws, surface="web", files=["PayTest.java"]))

            r2 = shaft_retro.record_item(
                ws,
                title="Pay locator timed out Authorization: Bearer another-secret",
                signature="TimeoutException #pay token=another-secret",
                surface="web",
                cause="TIMING",
                severity="high",
                run_id="run-2",
                test_id="PayTest#checkout",
                files=["src/test/java/PayTest.java"],
            )
            self.assertTrue(r2["promotedThisCall"])
            self.assertTrue(r2["item"]["persistent"])
            retro_id = r2["item"]["id"]
            item_file = ws / ".shaft/retrospectives/items" / f"{retro_id}.json"
            digest_file = ws / ".shaft/retrospectives/index.digest.json"
            patterns_file = ws / ".shaft/patterns/shaft-patterns.json"
            self.assertTrue(item_file.is_file())
            self.assertTrue(digest_file.is_file())
            self.assertTrue(patterns_file.is_file())
            self.assertLessEqual(digest_file.stat().st_size, 4096)

            raw_disk = item_file.read_text(encoding="utf-8")
            self.assertNotIn("raw-jwt-secret", raw_disk)
            self.assertNotIn("my-secret-value", raw_disk)
            self.assertNotIn("/home/alice", raw_disk)

            brief = shaft_retro.render_brief(ws, surface="web", files=["PayTest.java"], top=3)
            self.assertIn(retro_id, brief)
            self.assertLessEqual(len(brief.encode("utf-8")), 600)
            self.assertEqual("", shaft_retro.render_brief(ws, surface="mobile", files=["Other.java"], top=3))

            resolved = shaft_retro.update_item(ws, retro_id, action="resolve", note="Added readiness wait")
            self.assertEqual("resolved", resolved["item"]["status"])
            self.assertEqual("", shaft_retro.render_brief(ws, surface="web", files=["PayTest.java"], top=3))

            out_buf = io.StringIO()
            with redirect_stdout(out_buf):
                rc = shaft_retro.main(["list", "--workspace", str(ws), "--status", "resolved", "--json"])
            self.assertEqual(0, rc)
            listed = json.loads(out_buf.getvalue())
            self.assertEqual(1, listed["matchCount"])


if __name__ == "__main__":
    unittest.main()
