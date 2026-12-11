"""
Tests for scripts/mcp/validate_tool_index_examples.py -- the offline "example-schema staleness"
gate from the tool architecture sweep design doc, amendment A6: every `## Example calls` request
JSON block committed to shaft-skills/*/SKILL.md is cross-checked against the actual tool's
params in tool-index.json, so a renamed/removed param or a tool that no longer exists fails CI
without needing a live MCP run.
"""

import importlib.util
import json
import os
import shutil
import subprocess  # nosec B404 -- CLI integration test uses only resolved, trusted executables.
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
MODULE_PATH = REPO_ROOT / "scripts" / "mcp" / "validate_tool_index_examples.py"
SPEC = importlib.util.spec_from_file_location("validate_tool_index_examples", MODULE_PATH)
MODULE = importlib.util.module_from_spec(SPEC)
if SPEC.loader is None:
    raise ImportError(f"Unable to load {MODULE_PATH}")
sys.modules[SPEC.name] = MODULE
SPEC.loader.exec_module(MODULE)


class ExtractExamplesTest(unittest.TestCase):
    """Unit tests for the markdown example-block parser against small synthetic fixtures."""

    def test_extracts_a_fenced_json_request_after_a_wrapped_marker_line(self):
        text = (
            "## Example calls\n\n"
            "`doctor_analyze_failed_allure` — request (empty `allureResultPaths` analyzes\n"
            "the newest evidence found in the workspace):\n\n"
            "```json\n"
            '{"allureResultPaths": [], "minimumAllureResults": 1}\n'
            "```\n\n"
            "response (`McpAnalysisReport`, truncated):\n\n"
            "```json\n"
            '{"schemaVersion": "1.0"}\n'
            "```\n"
        )
        examples = MODULE.extract_examples(text)

        self.assertEqual(1, len(examples))
        self.assertEqual("doctor_analyze_failed_allure", examples[0].tool_name)
        self.assertEqual({"allureResultPaths": [], "minimumAllureResults": 1}, examples[0].request)

    def test_extracts_an_inline_backtick_request_with_no_fenced_block(self):
        text = (
            "## Example calls\n\n"
            "`capture_status` — request: `{}` (no params). Response has the same\n"
            "`McpCaptureUnionStatus` shape as above.\n"
        )
        examples = MODULE.extract_examples(text)

        self.assertEqual(1, len(examples))
        self.assertEqual("capture_status", examples[0].tool_name)
        self.assertEqual({}, examples[0].request)

    def test_extracts_multiple_examples_in_one_document_without_bleeding_into_each_other(self):
        text = (
            "## Example calls\n\n"
            "`shaft_guide_search` — request:\n\n"
            "```json\n"
            '{"query": "x", "maxResults": 2}\n'
            "```\n\n"
            "response (`McpGuideSearchResult`, truncated):\n\n"
            "```json\n"
            '{"schemaVersion": "1.0"}\n'
            "```\n\n"
            "`shaft_coding_partner_plan` — request:\n\n"
            "```json\n"
            '{"intent": "add a test"}\n'
            "```\n"
        )
        examples = MODULE.extract_examples(text)

        self.assertEqual(2, len(examples))
        self.assertEqual("shaft_guide_search", examples[0].tool_name)
        self.assertEqual({"query": "x", "maxResults": 2}, examples[0].request)
        self.assertEqual("shaft_coding_partner_plan", examples[1].tool_name)
        self.assertEqual({"intent": "add a test"}, examples[1].request)


class CheckExampleAgainstToolIndexTest(unittest.TestCase):
    """Unit tests for cross-checking one extracted example against tool-index.json params."""

    def _tool_index(self):
        return {
            "tools": [
                {"name": "element_click", "params": [
                    {"name": "locatorStrategy"}, {"name": "locatorValue"}, {"name": "mode"},
                ]},
            ]
        }

    def test_no_problem_when_every_request_key_is_a_real_param(self):
        example = MODULE.Example(tool_name="element_click", request={"locatorStrategy": "ID", "locatorValue": "x"},
                                  source="SKILL.md:1")
        problems = MODULE.check_example(example, self._tool_index())
        self.assertEqual([], problems)

    def test_flags_an_unknown_tool_name(self):
        example = MODULE.Example(tool_name="element_click_renamed", request={}, source="SKILL.md:1")
        problems = MODULE.check_example(example, self._tool_index())
        self.assertEqual(1, len(problems))
        self.assertIn("element_click_renamed", problems[0])

    def test_flags_a_request_key_that_is_not_a_real_param(self):
        example = MODULE.Example(tool_name="element_click", request={"locator": "ID"}, source="SKILL.md:1")
        problems = MODULE.check_example(example, self._tool_index())
        self.assertEqual(1, len(problems))
        self.assertIn("locator", problems[0])


class MainIntegrationTest(unittest.TestCase):
    """--check over the real checked-in shaft-skills/*/SKILL.md files and the real tool-index.json."""

    def test_real_skill_examples_match_the_real_tool_index(self):
        tool_index = json.loads(MODULE.DEFAULT_TOOL_INDEX_PATH.read_text(encoding="utf-8"))
        self.assertEqual([], MODULE.validate_examples(MODULE.DEFAULT_SKILLS_ROOT, tool_index))

    def test_real_delivered_skill_family_has_thirty_valid_routed_skills(self):
        tool_index = json.loads(MODULE.DEFAULT_TOOL_INDEX_PATH.read_text(encoding="utf-8"))
        skill_directories = [
            path
            for path in MODULE.DEFAULT_SKILLS_ROOT.iterdir()
            if path.is_dir() and path.name != "references"
        ]
        if len(skill_directories) != 30:
            self.skipTest("full thirty-skill lifecycle pack lands separately")

        self.assertEqual(30, len(skill_directories))
        self.assertEqual([], MODULE.validate_delivery(MODULE.DEFAULT_SKILLS_ROOT, tool_index))

    def test_cli_accepts_a_relative_skills_root(self):
        python_executable = Path(sys.executable).resolve(strict=True)
        validator_script = MODULE_PATH.resolve(strict=True)
        result = subprocess.run(  # nosec B603 -- executable and script are resolved above; arguments are fixed.
            [str(python_executable), str(validator_script), "--skills-root", "shaft-skills"],
            cwd=REPO_ROOT.resolve(strict=True),
            capture_output=True,
            text=True,
            check=False,
        )

        self.assertEqual(0, result.returncode, result.stderr)

    def test_fails_when_a_skill_file_references_a_stale_param_name(self):
        with tempfile.TemporaryDirectory() as tmp:
            skills_dir = Path(tmp) / "shaft-skills" / "fake-skill"
            skills_dir.mkdir(parents=True)
            (skills_dir / "SKILL.md").write_text(
                "## Example calls\n\n"
                "`element_click` — request:\n\n"
                "```json\n"
                '{"locatorStrategyThatWasRenamed": "ID", "locatorValue": "x"}\n'
                "```\n",
                encoding="utf-8",
            )
            index_path = Path(tmp) / "tool-index.json"
            index_path.write_text(json.dumps(self._tool_index()), encoding="utf-8")

            problems = MODULE.validate_examples(Path(tmp) / "shaft-skills", self._tool_index())
            self.assertTrue(any("locatorStrategyThatWasRenamed" in problem for problem in problems))

    def _tool_index(self):
        return {
            "tools": [
                {"name": "element_click", "params": [
                    {"name": "locatorStrategy"}, {"name": "locatorValue"}, {"name": "mode"},
                ]},
            ]
        }


class DeliveredSkillContractTest(unittest.TestCase):
    def setUp(self):
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.skills_root = Path(self.temporary_directory.name) / "shaft-skills"
        self.tool_index = {
            "schemaVersion": "1.0",
            "tools": [
                {
                    "name": "shaft_guide_search",
                    "params": [{"name": "query"}],
                }
            ],
        }
        self._write(
            "shaft-developer/references/shaft-mcp-tools.md",
            "# SHAFT MCP Tool Catalog\n\n"
            "| Tool | When | Key args |\n"
            "| --- | --- | --- |\n"
            "| `shaft_guide_search` | Searches the guide. | query |\n",
        )
        self._write(
            "shaft-developer/references/shaft-cli-commands.md",
            "# SHAFT CLI Commands\n\nUse `shaft-cli call <TOOL>`.\n",
        )
        self._write(
            "shaft-developer/references/routing.md",
            "# Routing\n\n- [Write tests](../../shaft-write-tests/SKILL.md)\n"
            "- [Write tests specialist](specialists/write-tests.md)\n",
        )
        self._write(
            "shaft-developer/references/specialists/write-tests.md",
            "# Write tests\n\n## Ten practices\n\n"
            "1. Keep one assertion intent.\n"
            "2. Use the current guide.\n\n"
            "## Valid examples\n\n"
            "- Write a focused browser test from acceptance criteria.\n"
            "- Repair a test while preserving its assertion intent.\n\n"
            "## Boundary\n\n"
            "- Do not invent a product skill outside shaft-developer.\n",
        )
        self._write_skill(
            "shaft-developer",
            "Use when starting any SHAFT testing task; route to one specialist skill.",
            "# SHAFT Developer\n\n"
            "Read [the routing map](references/routing.md).\n",
        )
        self._write_skill(
            "shaft-write-tests",
            "Create or repair SHAFT tests from current evidence and repository patterns.",
            "# Write SHAFT Tests\n\n"
            "Load [SHAFT Developer](../shaft-developer/SKILL.md) first. Read the "
            "[playbook](references/playbook.md).\n\n"
            "Call `shaft-mcp:shaft_guide_search` before unfamiliar syntax.\n",
        )
        self._write(
            "shaft-write-tests/references/playbook.md",
            "# Playbook\n\n## Valid examples\n\n"
            "- Write a focused browser test from acceptance criteria.\n"
            "- Repair a test while preserving its assertion intent.\n",
        )

    def tearDown(self):
        self.temporary_directory.cleanup()

    def _write(self, relative_path: str, content: str) -> None:
        path = self.skills_root / relative_path
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")

    def _write_skill(self, name: str, description: str, body: str) -> None:
        self._write(
            f"{name}/SKILL.md",
            f"---\nname: {name}\ndescription: {description}\n---\n\n{body}",
        )

    def problems(self):
        return MODULE.validate_delivery(self.skills_root, self.tool_index)

    def test_valid_hub_and_specialist_contract_passes(self):
        self.assertEqual([], self.problems())

    def test_accepts_a_symlinked_skills_root(self):
        alias_root = self.skills_root.parent / "shaft-skills-alias"
        try:
            os.symlink(self.skills_root, alias_root, target_is_directory=True)
        except (NotImplementedError, OSError) as error:
            self.skipTest(f"directory symlinks are unavailable: {error}")

        self.assertEqual([], MODULE.validate_delivery(alias_root, self.tool_index))

    def test_accepts_meaningful_description_without_literal_when_to_use_phrase(self):
        problems = self.problems()

        self.assertFalse(any("meaningful trigger description" in problem for problem in problems), problems)

    def test_rejects_non_shaft_identifier_and_extra_frontmatter(self):
        path = self.skills_root / "shaft-write-tests" / "SKILL.md"
        content = path.read_text(encoding="utf-8").replace(
            "name: shaft-write-tests\n",
            "name: write-tests\ndistribution: full\n",
        )
        path.write_text(content, encoding="utf-8")

        problems = self.problems()

        self.assertTrue(any("frontmatter name" in problem for problem in problems), problems)
        self.assertTrue(any("unsupported frontmatter" in problem for problem in problems), problems)

    def test_rejects_skill_folder_outside_shaft_family(self):
        self._write_skill(
            "write-tests",
            "Use when testing invalid delivered skill identifiers.",
            "# Invalid identifier\n\n"
            "Load [SHAFT Developer](../shaft-developer/SKILL.md).\n\n"
            "## Examples\n\n- First example.\n- Second example.\n",
        )

        self.assertTrue(
            any("skill identifier must use shaft-*" in problem for problem in self.problems())
        )

    def test_rejects_specialist_missing_from_hub_routing(self):
        routing = self.skills_root / "shaft-developer" / "references" / "routing.md"
        content = routing.read_text(encoding="utf-8").replace(
            "- [Write tests](../../shaft-write-tests/SKILL.md)\n",
            "",
        )
        routing.write_text(content, encoding="utf-8")

        self.assertTrue(
            any("missing route for specialist 'shaft-write-tests'" in problem for problem in self.problems())
        )

    def test_rejects_missing_or_duplicate_hub_routes(self):
        routing = self.skills_root / "shaft-developer" / "references" / "routing.md"
        content = routing.read_text(encoding="utf-8").replace(
            "- [Write tests](../../shaft-write-tests/SKILL.md)\n",
            "- [Write tests](../../shaft-write-tests/SKILL.md)\n"
            "- [Write tests again](../../shaft-write-tests/SKILL.md)\n"
            "- [Ghost](../../shaft-ghost/SKILL.md)\n",
        )
        routing.write_text(content, encoding="utf-8")

        problems = self.problems()

        self.assertTrue(any("duplicate route" in problem for problem in problems), problems)
        self.assertTrue(any("orphan route" in problem for problem in problems), problems)

    def test_rejects_missing_direct_playbook_and_fewer_than_two_playbook_examples(self):
        path = self.skills_root / "shaft-write-tests" / "SKILL.md"
        content = path.read_text(encoding="utf-8").replace(
            "[playbook](references/playbook.md)",
            "[playbook](references/missing.md)",
        )
        path.write_text(content, encoding="utf-8")
        playbook = self.skills_root / "shaft-write-tests" / "references" / "playbook.md"
        playbook.write_text(
            playbook.read_text(encoding="utf-8").replace(
                "- Repair a test while preserving its assertion intent.\n",
                "",
            ),
            encoding="utf-8",
        )

        problems = self.problems()

        self.assertTrue(any("missing local reference" in problem for problem in problems), problems)
        self.assertTrue(any("direct playbook" in problem for problem in problems), problems)

    def test_rejects_missing_direct_hub_link(self):
        path = self.skills_root / "shaft-write-tests" / "SKILL.md"
        path.write_text(
            path.read_text(encoding="utf-8").replace(
                "Load [SHAFT Developer](../shaft-developer/SKILL.md) first. ",
                "",
            ),
            encoding="utf-8",
        )

        self.assertTrue(any("direct hub link" in problem for problem in self.problems()))

    def test_mutating_current_tool_literal_to_retired_name_fails(self):
        self.assertEqual([], self.problems())
        path = self.skills_root / "shaft-write-tests" / "SKILL.md"
        content = path.read_text(encoding="utf-8").replace(
            "shaft-mcp:shaft_guide_search",
            "shaft-mcp:natural_act",
        )
        path.write_text(content, encoding="utf-8")

        problems = self.problems()

        self.assertTrue(
            any("natural_act" in problem and "canonical tool-index.json" in problem for problem in problems),
            problems,
        )

    def test_example_request_in_linked_playbook_is_schema_checked(self):
        playbook = self.skills_root / "shaft-write-tests" / "references" / "playbook.md"
        playbook.write_text(
            playbook.read_text(encoding="utf-8")
            + "\n## Example calls\n\n"
            "`shaft_guide_search` — request:\n\n"
            "```json\n{\"retiredParam\": true}\n```\n",
            encoding="utf-8",
        )

        problems = MODULE.validate_all(self.skills_root, self.tool_index)

        self.assertTrue(any("retiredParam" in problem for problem in problems), problems)

    def test_missing_hub_reports_clear_integration_diagnostic(self):
        shutil.rmtree(self.skills_root / "shaft-developer")

        self.assertTrue(
            any("shaft-developer/SKILL.md is required" in problem for problem in self.problems())
        )

    def test_missing_specialists_directory_fails_closed(self):
        shutil.rmtree(self.skills_root / "shaft-developer" / "references" / "specialists")

        self.assertTrue(
            any("shaft-developer/references/specialists is required" in problem for problem in self.problems())
        )

    def test_specialist_missing_from_routing_fails_closed(self):
        routing = self.skills_root / "shaft-developer" / "references" / "routing.md"
        routing.write_text(
            routing.read_text(encoding="utf-8").replace(
                "- [Write tests specialist](specialists/write-tests.md)\n",
                "",
            ),
            encoding="utf-8",
        )

        self.assertTrue(
            any("missing specialist link write-tests.md" in problem for problem in self.problems())
        )

    def test_duplicate_specialist_table_links_fail_closed(self):
        routing = self.skills_root / "shaft-developer" / "references" / "routing.md"
        routing.write_text(
            routing.read_text(encoding="utf-8")
            + "\n| One | [Write tests](specialists/write-tests.md) |\n"
            + "| Two | [Write tests again](specialists/write-tests.md) |\n",
            encoding="utf-8",
        )

        self.assertTrue(
            any("duplicate specialist link specialists/write-tests.md" in problem for problem in self.problems())
        )

    def test_prose_repeat_and_distinct_anchors_are_not_duplicate_specialist_links(self):
        routing = self.skills_root / "shaft-developer" / "references" / "routing.md"
        routing.write_text(
            routing.read_text(encoding="utf-8")
            + "\nSee [write tests](specialists/write-tests.md) again.\n"
            + "| Chain | [Fluent](specialists/write-tests.md#fluent) |\n"
            + "| Guide | [Guide](specialists/write-tests.md#guide) |\n",
            encoding="utf-8",
        )

        self.assertFalse(
            any("duplicate specialist link" in problem for problem in self.problems())
        )

    def test_specialist_missing_examples_or_boundary_fails_closed(self):
        self._write(
            "shaft-developer/references/specialists/write-tests.md",
            "# Write tests\n\n## Valid examples\n\n- Only one example.\n",
        )

        problems = self.problems()

        self.assertTrue(any("missing required section Boundary" in problem for problem in problems), problems)
        self.assertTrue(any("missing required examples" in problem for problem in problems), problems)

    def test_sharded_tool_catalog_validates_bytes_and_combined_tools(self):
        refs = self.skills_root / "shaft-developer" / "references"
        self._write("shaft-developer/references/shaft-mcp-tools.md", "# Hub\n\n- [Shard](tools/shard.md)\n")
        self._write(
            "shaft-developer/references/tools/shard.md",
            "# Shard\n\n| Tool | When | Key args |\n| --- | --- | --- |\n"
            "| `shaft_guide_search` | search | query |\n",
        )
        self.assertEqual([], MODULE._validate_tool_catalog(self.skills_root, {"shaft_guide_search"}))

        oversized = "# Shard\n\n| `shaft_guide_search` | " + ("x" * 16400) + " | query |\n"
        self._write("shaft-developer/references/tools/shard.md", oversized)
        problems = MODULE._validate_tool_catalog(self.skills_root, {"shaft_guide_search"})
        self.assertTrue(any("exceeds 16,384 B limit" in p for p in problems), problems)
        self.assertEqual(1, (refs / "tools" / "shard.md").exists())


if __name__ == "__main__":
    unittest.main()
