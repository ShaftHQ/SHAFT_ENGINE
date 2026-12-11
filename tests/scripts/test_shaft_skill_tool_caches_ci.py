"""Tests for scripts/ci/generate_shaft_skill_tool_caches.py (3-tier skill & schema caches)."""

from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

from scripts.ci import generate_shaft_skill_tool_caches as cache_gen  # noqa: E402


class ShaftSkillToolCachesCiTest(unittest.TestCase):
    def test_checked_in_caches_pass_verify(self):
        self.assertEqual([], cache_gen.verify_caches(ROOT))

    def test_mcp_digest_covers_all_tools_and_presets(self):
        mcp_digest = json.loads(
            (ROOT / "shaft-skills/cache/mcp-tool-schemas.digest.json").read_text(encoding="utf-8")
        )
        tool_index = json.loads(
            (ROOT / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertEqual(len(tool_index["tools"]), mcp_digest["toolCount"])
        self.assertEqual(23, mcp_digest["serviceCount"])
        for preset in ("web", "mobile", "api-db", "desktop", "cli-file", "triage", "authoring", "config"):
            self.assertIn(preset, mcp_digest["presets"])
        self.assertEqual("@e", mcp_digest["tier3DeltaProtocol"]["elementRefPrefix"])
        self.assertEqual(64, len(mcp_digest["digestSha256"]))
        fluent = ROOT / "shaft-skills/cache/fluent-api.digest.json"
        props = ROOT / "shaft-skills/cache/properties.digest.json"
        skill_index = ROOT / "shaft-skills/skill-index.json"
        self.assertTrue(fluent.is_file() and fluent.stat().st_size <= 14336)
        self.assertTrue(props.is_file() and props.stat().st_size <= 8192)
        self.assertTrue(skill_index.is_file())

    def test_cli_digest_covers_all_commands_and_modes(self):
        cli_digest = json.loads(
            (ROOT / "shaft-skills/cache/cli-commands.digest.json").read_text(encoding="utf-8")
        )
        command_index = json.loads(
            (ROOT / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertEqual(len(command_index["commands"]), cli_digest["commandCount"])
        self.assertEqual(["headless", "headed"], cli_digest["displayModes"])
        self.assertIn("api_request", cli_digest["inProcessStatelessTools"])
        self.assertIn("db_query", cli_digest["inProcessStatelessTools"])


if __name__ == "__main__":
    unittest.main()
