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

            # Verify 1-to-1 Java RetroModels / ProjectPatternRuleLoader schema parity
            eph_doc = json.loads((ws / ".shaft/state/retro/ephemeral.json").read_text(encoding="utf-8"))
            self.assertEqual("shaft-retro-item-1.0", eph_doc["schemaVersion"])
            persisted_item = json.loads(raw_disk)
            self.assertEqual(["run-1", "run-2"], persisted_item["recentRunIds"])
            self.assertNotIn("observedRunIds", persisted_item)
            self.assertIn("observedAt", persisted_item["evidence"][0])
            self.assertNotIn("recordedAt", persisted_item["evidence"][0])
            self.assertIn("resolution", persisted_item)
            self.assertNotIn("resolutionNote", persisted_item)

            digest_doc = json.loads(digest_file.read_text(encoding="utf-8"))
            self.assertEqual(
                {"id", "status", "severity", "surface", "causeCategory", "strikeCount", "recurrenceCount", "title", "files", "tests"},
                set(digest_doc["items"][0].keys()),
            )
            patterns_doc = json.loads(patterns_file.read_text(encoding="utf-8"))
            self.assertIn("patterns", patterns_doc)
            self.assertNotIn("rules", patterns_doc)
            self.assertEqual(
                {"name", "retroId", "causeCategory", "messageRegex"},
                set(patterns_doc["patterns"][0].keys()),
            )
            self.assertEqual("TIMING_SYNCHRONIZATION", patterns_doc["patterns"][0]["causeCategory"])
            for raw_cat, expected_cat in (
                ("INFRASTRUCTURE", "INFRASTRUCTURE"),
                ("DATA", "DATA"),
                ("CONFIGURATION", "ENVIRONMENT_CONFIGURATION"),
                ("SYNCHRONIZATION", "TIMING_SYNCHRONIZATION"),
            ):
                self.assertEqual(expected_cat, shaft_retro._map_doctor_cause(raw_cat))

            # Corrupt ephemeral.json fails closed cleanly instead of crashing
            (ws / ".shaft/state/retro/ephemeral.json").write_text("{corrupt", encoding="utf-8")
            self.assertEqual({}, shaft_retro._load_ephemeral_map(ws))

            resolved = shaft_retro.update_item(ws, retro_id, action="resolve", note="Added readiness wait")
            self.assertEqual("resolved", resolved["item"]["status"])
            self.assertEqual("Added readiness wait", resolved["item"]["resolution"])
            self.assertEqual("", shaft_retro.render_brief(ws, surface="web", files=["PayTest.java"], top=3))

            out_buf = io.StringIO()
            with redirect_stdout(out_buf):
                rc = shaft_retro.main(["list", "--workspace", str(ws), "--status", "resolved", "--json"])
            self.assertEqual(0, rc)
            listed = json.loads(out_buf.getvalue())
            self.assertEqual(1, listed["matchCount"])


if __name__ == "__main__":
    unittest.main()
