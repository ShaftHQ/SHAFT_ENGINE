"""Unit tests for shift-left JaCoCo diff-coverage checker (#8434)."""

from __future__ import annotations

import contextlib
import io
import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))  # noqa: E402 - self-locating under python3 -I (#7197)

from scripts.ci import jacoco_diff_coverage as jdc

ROOT = Path(__file__).resolve().parents[2]


def _write_jacoco_xml(path: Path, body: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(f'<?xml version="1.0" encoding="UTF-8"?>\n<report name="test">\n{body}\n</report>\n', encoding="utf-8")


def _write_pom(root: Path, *modules: str) -> None:
    mods = "\n".join(f"    <module>{m}</module>" for m in modules)
    (root / "pom.xml").write_text(f"<project><modules>\n{mods}\n</modules></project>\n", encoding="utf-8")


class ParseDiffLinesTest(unittest.TestCase):
    def test_scopes_main_java_and_skips_test_metadata_and_deletions(self) -> None:
        diff = "\n".join(
            [
                "+++ b/shaft-engine/src/main/java/com/shaft/Foo.java",
                "@@ -10,0 +11,3 @@",
                "+++ b/shaft-engine/src/main/java/com/shaft/package-info.java",
                "@@ -1,0 +1,2 @@",
                "+++ b/shaft-engine/src/main/java/com/shaft/module-info.java",
                "@@ -1,0 +1,2 @@",
                "+++ b/shaft-engine/src/test/java/com/shaft/FooTest.java",
                "@@ -1,0 +5,4 @@",
                "+++ b/benchmarks/src/main/java/com/shaft/Bench.java",
                "@@ -1,0 +1,2 @@",
                "+++ /dev/null",
                "@@ -1,5 +0,0 @@",
                "+++ b/shaft-mcp/src/main/java/com/shaft/mcp/Server.java",
                "@@ -20,2 +20,0 @@",
                "@@ -30 +31 @@",
            ]
        )
        parsed = jdc.parse_diff_lines(diff, reactor={"shaft-engine", "shaft-mcp"})
        self.assertEqual(
            {
                "shaft-engine": {"shaft-engine/src/main/java/com/shaft/Foo.java": {11, 12, 13}},
                "shaft-mcp": {"shaft-mcp/src/main/java/com/shaft/mcp/Server.java": {31}},
            },
            parsed,
        )


class EvaluateDiffCoverageTest(unittest.TestCase):
    def test_codecov_yml_patch_target_is_80(self) -> None:
        self.assertEqual(80.0, jdc.patch_threshold_from_codecov(ROOT))

    def test_line_and_branch_coverage_and_uncovered_reporting(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_jacoco_xml(
                root / "shaft-engine" / "target" / "jacoco" / "jacoco.xml",
                """
                <package name="com/shaft/core">
                  <sourcefile name="Runner.java">
                    <line nr="10" mi="0" ci="4" mb="0" cb="2"/>
                    <line nr="11" mi="0" ci="3" mb="1" cb="1"/>
                    <line nr="12" mi="5" ci="0" mb="2" cb="0"/>
                  </sourcefile>
                </package>
                """,
            )
            changed = {
                "shaft-engine": {
                    "shaft-engine/src/main/java/com/shaft/core/Runner.java": {10, 11, 12}
                }
            }
            report = jdc.evaluate_diff_coverage(root, threshold=80.0, changed=changed)
            stats = report.boundaries["default"]
            # Lines: 2 covered (10,11), 1 missed (12). Branches: 3 covered (2+1), 3 missed (1+2).
            self.assertEqual(2, stats.lines_covered)
            self.assertEqual(1, stats.lines_missed)
            self.assertEqual(3, stats.branches_covered)
            self.assertEqual(3, stats.branches_missed)
            self.assertAlmostEqual(55.555, stats.coverage_pct, places=2)
            self.assertFalse(report.passed)
            self.assertEqual(["default"], report.below_threshold_boundaries)
            rendered = jdc.format_human(report)
            self.assertIn("shaft-engine/src/main/java/com/shaft/core/Runner.java:11", rendered)
            self.assertIn("branches=1/2", rendered)
            self.assertIn("shaft-engine/src/main/java/com/shaft/core/Runner.java:12", rendered)
            self.assertIn("line=missed", rendered)

    def test_shaft_mcp_and_default_boundaries_are_evaluated_separately(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_jacoco_xml(
                root / "shaft-engine" / "target" / "jacoco" / "jacoco.xml",
                """
                <package name="com/shaft/core">
                  <sourcefile name="A.java">
                    <line nr="1" mi="0" ci="2" mb="0" cb="0"/>
                    <line nr="2" mi="0" ci="2" mb="0" cb="0"/>
                    <line nr="3" mi="0" ci="2" mb="0" cb="0"/>
                    <line nr="4" mi="0" ci="2" mb="0" cb="0"/>
                  </sourcefile>
                </package>
                """,
            )
            _write_jacoco_xml(
                root / "shaft-mcp" / "target" / "jacoco" / "jacoco.xml",
                """
                <package name="com/shaft/mcp">
                  <sourcefile name="Mcp.java">
                    <line nr="5" mi="4" ci="0" mb="0" cb="0"/>
                    <line nr="6" mi="0" ci="2" mb="0" cb="0"/>
                  </sourcefile>
                </package>
                """,
            )
            changed = {
                "shaft-engine": {"shaft-engine/src/main/java/com/shaft/core/A.java": {1, 2, 3, 4}},
                "shaft-mcp": {"shaft-mcp/src/main/java/com/shaft/mcp/Mcp.java": {5, 6}},
            }
            report = jdc.evaluate_diff_coverage(root, threshold=80.0, changed=changed)
            self.assertEqual(100.0, report.boundaries["default"].coverage_pct)
            self.assertEqual(50.0, report.boundaries["shaft-mcp"].coverage_pct)
            self.assertEqual(["shaft-mcp"], report.below_threshold_boundaries)
            self.assertFalse(report.passed)

    def test_falls_back_to_aggregate_report_with_module_groups(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_jacoco_xml(
                root / "report-aggregate" / "target" / "site" / "jacoco-aggregate" / "jacoco.xml",
                """
                <group name="io.github.shafthq:shaft-engine">
                  <package name="com/shaft/core">
                    <sourcefile name="Agg.java">
                      <line nr="7" mi="0" ci="5" mb="0" cb="0"/>
                    </sourcefile>
                  </package>
                </group>
                <group name="io.github.shafthq:shaft-cli">
                  <package name="com/shaft/core">
                    <sourcefile name="Agg.java">
                      <line nr="7" mi="5" ci="0" mb="0" cb="0"/>
                    </sourcefile>
                  </package>
                </group>
                """,
            )
            changed = {"shaft-engine": {"shaft-engine/src/main/java/com/shaft/core/Agg.java": {7}}}
            report = jdc.evaluate_diff_coverage(root, threshold=80.0, changed=changed)
            self.assertTrue(report.passed)
            self.assertEqual(100.0, report.boundaries["default"].coverage_pct)

    def test_unmatched_aggregate_group_returns_empty_without_leaking_siblings(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_jacoco_xml(
                root / "report-aggregate" / "target" / "site" / "jacoco-aggregate" / "jacoco.xml",
                """
                <group name="io.github.shafthq:shaft-cli">
                  <package name="com/shaft/core">
                    <sourcefile name="Shared.java">
                      <line nr="7" mi="5" ci="0" mb="0" cb="0"/>
                    </sourcefile>
                  </package>
                </group>
                """,
            )
            changed = {"shaft-engine": {"shaft-engine/src/main/java/com/shaft/core/Shared.java": {7}}}
            report = jdc.evaluate_diff_coverage(root, threshold=80.0, changed=changed)
            self.assertEqual(0, report.boundaries["default"].total)
            self.assertEqual([], report.uncovered_lines)

    def test_codecov_fallback_parser_handles_sibling_keys_before_target(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "codecov.yml").write_text(
                "coverage:\n"
                "  status:\n"
                "    patch:\n"
                "      default:\n"
                "        informational: false\n"
                "        enabled: true\n"
                "        target: 87.5%\n",
                encoding="utf-8",
            )
            with mock.patch.dict(sys.modules, {"yaml": None}):
                self.assertEqual(87.5, jdc.patch_threshold_from_codecov(root))


class CliExitBehaviorTest(unittest.TestCase):
    def test_invalid_base_ref_fails_clearly_with_exit_code_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_pom(root, "shaft-engine")
            err = io.StringIO()
            with mock.patch.object(jdc, "_git", return_value=None), contextlib.redirect_stderr(err):
                code = jdc.main(["--root", str(root), "--base", "refs/heads/does-not-exist"])
            self.assertEqual(2, code)
            self.assertIn("Unable to compute git diff", err.getvalue())

    def test_advisory_and_strict_exit_codes_for_missing_and_low_coverage(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _write_pom(root, "shaft-engine")
            changed = {"shaft-engine": {"shaft-engine/src/main/java/com/shaft/A.java": {1}}}
            with mock.patch.object(jdc, "collect_changed_java_lines", return_value=changed):
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    missing_strict = jdc.main(["--root", str(root)])
                self.assertEqual(2, missing_strict)
                self.assertIn("missing report for `shaft-engine`", err.getvalue())

                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    missing_advisory = jdc.main(["--root", str(root), "--advisory"])
                self.assertEqual(0, missing_advisory)
                self.assertIn("advisory skip", out.getvalue())

                _write_jacoco_xml(
                    root / "shaft-engine" / "target" / "jacoco" / "jacoco.xml",
                    '<package name="com/shaft"><sourcefile name="A.java"><line nr="1" mi="3" ci="0" mb="0" cb="0"/></sourcefile></package>',
                )
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    low_strict = jdc.main(["--root", str(root)])
                self.assertEqual(1, low_strict)
                self.assertIn("shaft-engine/src/main/java/com/shaft/A.java:1", err.getvalue())

                json_out = io.StringIO()
                with contextlib.redirect_stdout(json_out):
                    low_advisory = jdc.main(["--root", str(root), "--advisory", "--json"])
                self.assertEqual(0, low_advisory)
                payload = json.loads(json_out.getvalue())
                self.assertTrue(payload["passed"])
                self.assertEqual(1, len(payload["uncoveredLines"]))
                self.assertEqual(["default"], payload["belowThresholdBoundaries"])


if __name__ == "__main__":
    unittest.main()
