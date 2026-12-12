"""Tests for scripts/ci/generate_shaft_skill_tool_caches.py (3-tier skill & schema caches)."""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

from scripts.ci import generate_property_catalog as prop_gen  # noqa: E402
from scripts.ci import generate_shaft_skill_tool_caches as cache_gen  # noqa: E402
from scripts.mcp import generate_shaft_skill_tool_caches as tier1_cache  # noqa: E402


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

    def test_build_cli_digest_marks_wave2_stateless_commands(self):
        command_index = {
            "commands": [
                {"name": "properties", "description": "Inspect properties: list | validate."},
                {"name": "visual", "description": "Visual baselines: list | resolve."},
                {"name": "trace", "description": "Trace report: inspect."},
                {"name": "test", "description": "Run tests: run."},
                {"name": "browser", "description": "Browser session: navigate | dom."},
            ]
        }
        tool_index = {"tools": [{"name": "properties_list"}, {"name": "visual_baselines_list"}]}
        digest = cache_gen.build_cli_digest(command_index, tool_index)
        by_name = {entry["name"]: entry for entry in digest["commands"]}
        for cmd in ("properties", "visual", "trace", "test"):
            self.assertTrue(by_name[cmd]["supportsStateless"], f"{cmd} must support stateless")
        self.assertFalse(by_name["browser"]["supportsStateless"])
        self.assertTrue(by_name["browser"]["supportsSession"])
        self.assertEqual(["properties_list", "visual_baselines_list"], digest["inProcessStatelessTools"])

    def test_build_fluent_api_properties_and_skill_index_builders(self):
        fluent = cache_gen.build_fluent_api_digest(ROOT)
        self.assertIn("SHAFT.API", fluent["surfaces"])
        self.assertIn("SHAFT.Validations", fluent["surfaces"])
        self.assertLessEqual(len(json.dumps(fluent, indent=2, sort_keys=True).encode("utf-8")), 14336)

        skill_index = cache_gen.build_skill_index(ROOT)
        self.assertGreater(skill_index["entryCount"], 0)
        by_path = {entry["path"]: entry for entry in skill_index["entries"]}
        self.assertEqual("L1", by_path["SKILL.md"]["tier"])
        self.assertEqual(0, by_path["SKILL.md"]["hopDistance"])
        self.assertLessEqual(len(by_path["references/routing.md"]["keywords"]), 7)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            cat_path = root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
            cat_path.parent.mkdir(parents=True)
            cat_path.write_text(
                json.dumps({"properties": [{"key": "targetBrowserName", "category": "web"}]}),
                encoding="utf-8",
            )
            props = cache_gen.build_properties_digest(root)
            self.assertEqual(1, props["propertyCount"])
            self.assertEqual(["targetBrowserName"], props["categories"]["web"]["keys"])

    def test_property_catalog_is_fresh_and_verify_fails_on_drift(self):
        self.assertEqual(0, prop_gen.main(["--verify"]))
        with tempfile.TemporaryDirectory() as tmp:
            stale = Path(tmp) / "property-catalog.json"
            stale.write_text('{"properties": []}\n', encoding="utf-8")
            original = prop_gen.CATALOG_PATH
            try:
                prop_gen.CATALOG_PATH = stale
                self.assertEqual(1, prop_gen.main(["--verify"]))
            finally:
                prop_gen.CATALOG_PATH = original

    def test_fluent_digest_ignores_private_helpers_and_annotations_but_tracks_public_signatures(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            java_rel = "shaft-engine/src/main/java/com/shaft/cli/FileActions.java"
            target = root / java_rel
            target.parent.mkdir(parents=True, exist_ok=True)
            base_java = (
                "package com.shaft.cli;\n"
                "public class FileActions {\n"
                "    public static FileActions getInstance() { return new FileActions(); }\n"
                "    public void copyFile(String src, String dst) {}\n"
                "}\n"
            )
            target.write_text(base_java, encoding="utf-8")
            baseline = cache_gen.build_fluent_api_digest(root)["sourceSha256"]

            private_refactor = (
                "package com.shaft.cli;\n"
                "import org.jspecify.annotations.Nullable;\n"
                "public class FileActions {\n"
                "    public static @Nullable FileActions getInstance() { return new FileActions(); }\n"
                "    public void copyFile(@Nullable String src, String dst) { helper(); }\n"
                "    private void helper() {}\n"
                "}\n"
            )
            target.write_text(private_refactor, encoding="utf-8")
            self.assertEqual(baseline, cache_gen.build_fluent_api_digest(root)["sourceSha256"])

            public_change = (
                "package com.shaft.cli;\n"
                "public class FileActions {\n"
                "    public static FileActions getInstance() { return new FileActions(); }\n"
                "    public void copyFile(String src, String dst) {}\n"
                "    public boolean exists(String path) { return true; }\n"
                "}\n"
            )
            target.write_text(public_change, encoding="utf-8")
            self.assertNotEqual(baseline, cache_gen.build_fluent_api_digest(root)["sourceSha256"])

            shaft_rel = "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java"
            shaft_file = root / shaft_rel
            shaft_file.parent.mkdir(parents=True, exist_ok=True)
            shaft_file.write_text(
                "public class SHAFT {\n"
                "    public static class Validations {\n"
                "        public static Object assertThat() { return null; }\n"
                "    }\n"
                "    public static class TestData {\n"
                "        public static Object catalog() { return null; }\n"
                "    }\n"
                "}\n",
                encoding="utf-8",
            )
            validations_sigs = cache_gen.build_fluent_api_digest(root)["surfaces"]["SHAFT.Validations"]
            self.assertEqual(["assertThat()"], validations_sigs)

    def test_stateless_tools_and_cli_commands_sync_with_in_process_engine(self):
        tools = cache_gen.extract_stateless_tools(ROOT)
        self.assertIn("properties_list", tools)
        self.assertIn("visual_baselines_resolve", tools)
        cmds = cache_gen.extract_stateless_cli_commands(ROOT, tools)
        for expected_cmd in ("api", "db", "file", "terminal", "properties", "visual", "tools"):
            self.assertIn(expected_cmd, cmds)
        self.assertIs(tier1_cache.render_mcp, cache_gen.render_mcp)
        self.assertIs(tier1_cache.render_cli, cache_gen.render_cli)
        self.assertEqual(0, tier1_cache.main(["--check"]))


if __name__ == "__main__":
    unittest.main()
