"""Tests for scripts/ci/generate_shaft_skill_tool_caches.py (3-tier skill & schema caches)."""

from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

from scripts.ci import generate_property_catalog as prop_gen  # noqa: E402
from scripts.ci import generate_shaft_skill_tool_caches as cache_gen  # noqa: E402
from scripts.mcp import generate_shaft_skill_tool_caches as tier1_cache  # noqa: E402


def _make_linked_workspace(tmp_dir: str) -> Path:
    ws = Path(tmp_dir)
    for rel_dir in ("shaft-mcp", "shaft-cli", "shaft-engine"):
        os.symlink(ROOT / rel_dir, ws / rel_dir)
    (ws / "shaft-skills").mkdir(parents=True)
    for child in (ROOT / "shaft-skills/shaft-developer").iterdir():
        if child.name == "references":
            (ws / "shaft-skills/shaft-developer/references").mkdir(parents=True)
            for ref in child.iterdir():
                target = ws / "shaft-skills/shaft-developer/references" / ref.name
                if ref.name in ("mcp-cache.md", "cli-cache.md"):
                    target.write_bytes(ref.read_bytes())
                else:
                    os.symlink(ref, target)
        else:
            dest = ws / "shaft-skills/shaft-developer" / child.name
            dest.parent.mkdir(parents=True, exist_ok=True)
            os.symlink(child, dest)
    return ws


class ShaftSkillToolCachesCiTest(unittest.TestCase):
    def test_checked_in_or_roundtrip_caches_pass_verify(self):
        with tempfile.TemporaryDirectory() as tmp:
            ws = _make_linked_workspace(tmp)
            self.assertEqual(0, cache_gen.main(["--write", "--root", str(ws)]))
            self.assertEqual([], cache_gen.verify_caches(ws))
        checked_in_mcp = json.loads(
            (ROOT / "shaft-skills/cache/mcp-tool-schemas.digest.json").read_text(encoding="utf-8")
        )
        if checked_in_mcp.get("schemaVersion") == "3.0":
            self.assertEqual([], cache_gen.verify_caches(ROOT))

    def test_mcp_digest_compacts_under_14kb_and_covers_all_tools_and_presets(self):
        tool_index = json.loads(
            (ROOT / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json").read_text(
                encoding="utf-8"
            )
        )
        mcp_digest = cache_gen.build_mcp_digest(tool_index)
        mcp_bytes = len(cache_gen._render_mcp_json(mcp_digest).encode("utf-8"))
        self.assertLessEqual(mcp_bytes, 14336)
        self.assertEqual(len(tool_index["tools"]), mcp_digest["toolCount"])
        self.assertEqual(23, mcp_digest["serviceCount"])
        self.assertIn("browser_navigate", mcp_digest["tools"])
        self.assertIn("targetUrl*", mcp_digest["tools"]["browser_navigate"])
        for preset in ("web", "mobile", "api-db", "desktop", "cli-file", "triage", "authoring", "config"):
            self.assertIn(preset, mcp_digest["presets"])
        self.assertEqual("@e", mcp_digest["tier3DeltaProtocol"]["elementRefPrefix"])
        self.assertEqual(64, len(mcp_digest["digestSha256"]))

    def test_cli_digest_extracts_subcommands_from_java_commands(self):
        command_index = json.loads(
            (ROOT / "shaft-cli/src/main/resources/META-INF/shaft-cli/command-index.json").read_text(
                encoding="utf-8"
            )
        )
        tool_index = json.loads(
            (ROOT / "shaft-mcp/src/main/resources/META-INF/shaft-mcp/tool-index.json").read_text(
                encoding="utf-8"
            )
        )
        cli_digest = cache_gen.build_cli_digest(command_index, tool_index, ROOT)
        self.assertEqual(len(command_index["commands"]), cli_digest["commandCount"])
        self.assertEqual(["headless", "headed"], cli_digest["displayModes"])
        by_name = {c["name"]: c for c in cli_digest["commands"]}
        self.assertIn("describe", by_name["tools"]["subcommands"])
        self.assertIn("generate", by_name["report"]["subcommands"])
        self.assertIn("flake", by_name["report"]["subcommands"])
        self.assertIn("analyze", by_name["doctor"]["subcommands"])
        self.assertIn("start", by_name["session"]["subcommands"])
        self.assertIn("catalog", by_name["setup"]["subcommands"])
        self.assertIn("bash", by_name["completion"]["subcommands"])
        for leaf in ("call", "codegen", "help", "triage"):
            self.assertNotIn("subcommands", by_name[leaf], f"{leaf} must omit empty subcommands")
        for entry in cli_digest["commands"]:
            if "subcommands" in entry:
                self.assertTrue(entry["subcommands"], f"{entry['name']} must not have empty subcommands=[]")
        self.assertIn("api_request", cli_digest["inProcessStatelessTools"])
        self.assertIn("db_query", cli_digest["inProcessStatelessTools"])

    def test_build_cli_digest_marks_wave2_and_retro_stateless_commands(self):
        command_index = {
            "commands": [
                {"name": "properties", "description": "Inspect properties: list | validate."},
                {"name": "visual", "description": "Visual baselines: list | resolve."},
                {"name": "retro", "description": "Retrospectives: brief, list, record, resolve, promote."},
                {"name": "trace", "description": "Trace report: inspect."},
                {"name": "test", "description": "Run tests: run."},
                {"name": "browser", "description": "Browser session: navigate | dom."},
            ]
        }
        tool_index = {"tools": [{"name": "properties_list"}, {"name": "visual_baselines_list"}]}
        digest = cache_gen.build_cli_digest(command_index, tool_index, ROOT)
        by_name = {entry["name"]: entry for entry in digest["commands"]}
        for cmd in ("properties", "visual", "retro", "trace", "test"):
            self.assertTrue(by_name[cmd]["supportsStateless"], f"{cmd} must support stateless")
        self.assertEqual(["brief", "list", "record", "resolve", "promote"], by_name["retro"]["subcommands"])
        self.assertFalse(by_name["browser"]["supportsStateless"])
        self.assertTrue(by_name["browser"]["supportsSession"])

    def test_build_fluent_api_properties_and_skill_index_builders(self):
        fluent = cache_gen.build_fluent_api_digest(ROOT)
        fluent_raw = json.dumps(fluent, indent=2, sort_keys=True)
        self.assertLessEqual(len(fluent_raw.encode("utf-8")), 14336)
        self.assertNotIn("Object>", fluent_raw)
        self.assertNotIn("String>", fluent_raw)
        self.assertIn("SHAFT.GUI.WebDriver.touch", fluent["surfaces"])
        self.assertIn("SHAFT.GUI.Playwright", fluent["surfaces"])
        self.assertIn("SHAFT.Validations", fluent["surfaces"])
        browser_verbs = {s.split("(", 1)[0] for s in fluent["surfaces"]["SHAFT.GUI.WebDriver.browser"]}
        elem_verbs = {s.split("(", 1)[0] for s in fluent["surfaces"]["SHAFT.GUI.WebDriver.element"]}
        loc_verbs = {s.split("(", 1)[0] for s in fluent["surfaces"]["SHAFT.GUI.Locator"]}
        req_verbs = {s.split("(", 1)[0] for s in fluent["surfaces"]["SHAFT.API.RequestBuilder"]}
        self.assertIn("navigateToURL", browser_verbs)
        for verb in ("click", "type", "select", "hover", "getText"):
            self.assertIn(verb, elem_verbs)
        self.assertIn("performRequest", req_verbs)
        for loc_verb in ("hasId", "hasRole", "hasNormalizedText"):
            self.assertIn(loc_verb, loc_verbs)
        self.assertNotIn("xpath", loc_verbs)

        props_full = cache_gen.build_properties_digest(ROOT)
        self.assertGreaterEqual(props_full["propertyCount"], 450)
        total_keys = sum(len(v) for v in props_full["categories"].values())
        self.assertEqual(props_full["propertyCount"], total_keys)
        self.assertLessEqual(len(cache_gen._render_properties_json(props_full).encode("utf-8")), 18432)

        skill_index = cache_gen.build_skill_index(ROOT)
        self.assertGreater(skill_index["entryCount"], 0)
        by_path = {entry["path"]: entry for entry in skill_index["entries"]}
        self.assertEqual("L1", by_path["shaft-developer/SKILL.md"]["tier"])
        self.assertEqual(0, by_path["shaft-developer/SKILL.md"]["hopDistance"])
        self.assertIn("cache/mcp-tool-schemas.digest.json", by_path)
        self.assertLessEqual(len(by_path["shaft-developer/references/routing.md"]["keywords"]), 7)
        for p in by_path:
            self.assertTrue((ROOT / "shaft-skills" / p).is_file(), f"Unresolved skill-index path: {p}")

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            cat_path = root / "shaft-engine/src/main/resources/META-INF/shaft-engine/property-catalog.json"
            cat_path.parent.mkdir(parents=True)
            cat_path.write_text(
                json.dumps({"properties": [{"key": "targetBrowserName", "category": "web", "defaultValue": "chrome"}]}),
                encoding="utf-8",
            )
            props = cache_gen.build_properties_digest(root)
            self.assertEqual(1, props["propertyCount"])
            self.assertEqual(["targetBrowserName=chrome"], props["categories"]["web"])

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
                "    public <T extends Comparable<T>> List<T> multiLine(\n"
                "            Map<String, List<Object>> payload,\n"
                "            int limit) { return List.of(); }\n"
                "}\n"
            )
            target.write_text(base_java, encoding="utf-8")
            digest_one = cache_gen.build_fluent_api_digest(root)
            baseline = digest_one["sourceSha256"]
            self.assertIn("multiLine(Map, int)", digest_one["surfaces"]["SHAFT.CLI.file"])

            private_refactor = (
                "package com.shaft.cli;\n"
                "import org.jspecify.annotations.Nullable;\n"
                "public class FileActions {\n"
                "    public static @Nullable FileActions getInstance() { return new FileActions(); }\n"
                "    public void copyFile(@Nullable String src, String dst) { helper(); }\n"
                "    public <T extends Comparable<T>> List<T> multiLine(\n"
                "            @Nullable Map<String, List<Object>> payload,\n"
                "            int limit) { return List.of(); }\n"
                "    private void helper() {}\n"
                "}\n"
            )
            target.write_text(private_refactor, encoding="utf-8")
            self.assertEqual(baseline, cache_gen.build_fluent_api_digest(root)["sourceSha256"])

            public_change = base_java.replace("}\n", "    public boolean exists(String path) { return true; }\n}\n")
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
        for expected_cmd in ("api", "db", "file", "terminal", "properties", "visual", "tools", "retro"):
            self.assertIn(expected_cmd, cmds)
        self.assertIs(tier1_cache.render_mcp, cache_gen.render_mcp)
        self.assertIs(tier1_cache.render_cli, cache_gen.render_cli)


if __name__ == "__main__":
    unittest.main()
