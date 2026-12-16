"""Tests for scripts/ci/archify_ratchet.py (#8358)."""

from __future__ import annotations

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path
from typing import Any

import yaml

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("archify_ratchet", ROOT / "scripts/ci/archify_ratchet.py")
ratchet = importlib.util.module_from_spec(SPEC)
assert SPEC.loader is not None
SPEC.loader.exec_module(ratchet)


def _sample_out_dir(
    root: Path,
    *,
    analyzed: int = 1123,
    cycle_sizes: tuple[int, ...] = (214, 4, 2),
    max_complexity: int = 119,
    extra_warnings: int = 0,
) -> Path:
    out = root / "archify-report"
    out.mkdir(parents=True, exist_ok=True)
    diagnostics: list[dict[str, Any]] = [
        {
            "code": "complexity/function",
            "severity": "warning",
            "subject": {
                "file": "shaft-engine/src/main/java/com/shaft/gui/element/internal/Actions.java",
                "function": "Actions.performAction(ActionType,By,Object)",
                "line": 481,
                "endLine": 1027,
            },
            "evidence": {"complexity": max_complexity, "nesting": 5},
        },
        {
            "code": "complexity/function",
            "severity": "info",
            "subject": {
                "file": "shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                "function": "Helper.smallOverInfo()",
                "line": 10,
                "endLine": 40,
            },
            "evidence": {"complexity": 16, "nesting": 3},
        },
        {
            "code": "complexity/function",
            "severity": "info",
            "subject": {
                "file": "shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                "function": "Helper.atLimit()",
                "line": 50,
                "endLine": 70,
            },
            "evidence": {"complexity": 15, "nesting": 2},
        },
        {
            "code": "coupling/concentration",
            "severity": "warning",
            "subject": {"file": "shaft-engine/src/main/java/com/shaft/driver/SHAFT.java"},
        },
        {
            "code": "coupling/concentration",
            "severity": "warning",
            "subject": {"module": "shaft-engine"},
        },
        {
            "code": "coupling/concentration",
            "severity": "info",
            "subject": {"module": "shaft-infrastructure"},
        },
    ]
    for idx in range(extra_warnings):
        diagnostics.append(
            {
                "code": "complexity/function",
                "severity": "warning",
                "subject": {
                    "file": f"shaft-ai/src/main/java/com/shaft/ai/local/Extra{idx}.java",
                    "function": f"Extra{idx}.run()",
                    "line": 1,
                    "endLine": 30,
                },
                "evidence": {"complexity": 26, "nesting": 4},
            }
        )
    for idx, size in enumerate(cycle_sizes):
        prefix = "shaft-mcp" if size == 4 else "shaft-engine"
        diagnostics.append(
            {
                "code": "coupling/import-cycle",
                "severity": "warning",
                "subject": {"files": [f"{prefix}/src/main/java/C{idx}_{n}.java" for n in range(size)]},
            }
        )

    (out / "overview.json").write_text(
        json.dumps({"coverage": {"files": {"analyzed": analyzed}}}),
        encoding="utf-8",
    )
    (out / "module-graph.json").write_text(
        json.dumps(
            {
                "modules": [
                    {"id": "shaft-engine", "path": "shaft-engine"},
                    {"id": "shaft-ai", "path": "shaft-ai"},
                    {"id": "shaft-mcp", "path": "shaft-mcp"},
                    {"id": "shaft-infrastructure", "path": "shaft-infrastructure"},
                ],
                "edges": [],
            }
        ),
        encoding="utf-8",
    )
    (out / "findings.json").write_text(json.dumps({"diagnostics": diagnostics}), encoding="utf-8")
    return out


class ArchifyRatchetTest(unittest.TestCase):
    def test_equal_baseline_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out = _sample_out_dir(tmp_path)
            baseline = tmp_path / "baseline.json"
            self.assertEqual(0, ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--write"]))
            self.assertEqual(0, ratchet.main(["--out-dir", str(out), "--baseline", str(baseline)]))

    def test_count_up_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base_out = _sample_out_dir(tmp_path / "base")
            baseline = tmp_path / "baseline.json"
            ratchet.main(["--out-dir", str(base_out), "--baseline", str(baseline), "--write"])

            worse_out = _sample_out_dir(tmp_path / "worse", extra_warnings=1)
            self.assertEqual(1, ratchet.main(["--out-dir", str(worse_out), "--baseline", str(baseline)]))

            bigger_cycle = _sample_out_dir(tmp_path / "cycle", cycle_sizes=(215, 4, 2))
            self.assertEqual(1, ratchet.main(["--out-dir", str(bigger_cycle), "--baseline", str(baseline)]))

            higher_comp = _sample_out_dir(tmp_path / "comp", max_complexity=120)
            self.assertEqual(1, ratchet.main(["--out-dir", str(higher_comp), "--baseline", str(baseline)]))

    def test_count_down_without_baseline_update_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base_out = _sample_out_dir(tmp_path / "base", extra_warnings=1)
            baseline = tmp_path / "baseline.json"
            ratchet.main(["--out-dir", str(base_out), "--baseline", str(baseline), "--write"])

            improved_out = _sample_out_dir(tmp_path / "improved", extra_warnings=0)
            self.assertEqual(1, ratchet.main(["--out-dir", str(improved_out), "--baseline", str(baseline)]))
            self.assertEqual(0, ratchet.main(["--out-dir", str(improved_out), "--baseline", str(baseline), "--write"]))
            self.assertEqual(0, ratchet.main(["--out-dir", str(improved_out), "--baseline", str(baseline)]))

    def test_write_preserves_custom_notes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out = _sample_out_dir(tmp_path)
            baseline = tmp_path / "baseline.json"
            baseline.write_text(json.dumps({"notes": {"spike_ticket_3": "kept"}}), encoding="utf-8")
            ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--write"])
            saved = json.loads(baseline.read_text(encoding="utf-8"))
            self.assertEqual({"spike_ticket_3": "kept"}, saved["notes"])

    def test_new_or_changed_method_over_15_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out = _sample_out_dir(tmp_path)
            baseline = tmp_path / "baseline.json"
            ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--write"])
            diff_file = tmp_path / "change.diff"
            diff_file.write_text(
                "\n".join(
                    [
                        "diff --git a/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java b/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "--- a/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "+++ b/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "@@ -15,0 +16,2 @@",
                        "+        if (cond) {",
                        "+        }",
                    ]
                )
                + "\n",
                encoding="utf-8",
            )
            self.assertEqual(
                1,
                ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--diff-file", str(diff_file)]),
            )

    def test_unchanged_old_method_over_15_and_limit_15_pass(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out = _sample_out_dir(tmp_path)
            baseline = tmp_path / "baseline.json"
            ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--write"])
            diff_file = tmp_path / "safe.diff"
            diff_file.write_text(
                "\n".join(
                    [
                        "diff --git a/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java b/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "--- a/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "+++ b/shaft-ai/src/main/java/com/shaft/ai/local/Helper.java",
                        "@@ -55,0 +56,2 @@",
                        "+        return true;",
                        "+",
                    ]
                )
                + "\n",
                encoding="utf-8",
            )
            self.assertEqual(
                0,
                ratchet.main(["--out-dir", str(out), "--baseline", str(baseline), "--diff-file", str(diff_file)]),
            )

    def test_untracked_new_file_with_method_over_15_fails(self) -> None:
        findings = {
            "diagnostics": [
                {
                    "code": "complexity/function",
                    "severity": "info",
                    "subject": {
                        "file": "shaft-engine/src/main/java/com/shaft/NewClass.java",
                        "function": "NewClass.branchy()",
                        "line": 5,
                        "endLine": 50,
                    },
                    "evidence": {"complexity": 30},
                }
            ]
        }
        changed = ratchet.parse_diff_lines("", untracked_paths=["shaft-engine/src/main/java/com/shaft/NewClass.java"])
        violations = ratchet.find_complex_changed_methods(findings, changed, max_complexity=15)
        self.assertEqual(1, len(violations))
        self.assertIn("NewClass.branchy()", violations[0])

    def test_config_baseline_and_workflow_wiring(self) -> None:
        config = json.loads((ROOT / ".github/archify-config.json").read_text(encoding="utf-8"))
        self.assertNotIn("**/coverage/**", config["exclude"])
        self.assertEqual(15, config["rules"]["complexity"]["function"]["info"]["complexity"])
        self.assertEqual(25, config["rules"]["complexity"]["function"]["warning"]["complexity"])
        self.assertEqual(1500, config["rules"]["coupling"]["concentration"]["fileLines"])

        baseline = json.loads((ROOT / ".github/archify-baseline.json").read_text(encoding="utf-8"))
        self.assertGreaterEqual(baseline["analyzed_files"], 1123)
        self.assertEqual(1, baseline["rule_counts"]["coupling/concentration::file"])
        self.assertEqual(1, len(baseline["oversized_files"]))

        workflow_text = (ROOT / ".github/workflows/archify-advisory.yml").read_text(encoding="utf-8")
        workflow = yaml.safe_load(workflow_text)
        steps = workflow["jobs"]["archify"]["steps"]
        steps_text = str(steps)
        by_id = {step.get("id"): step for step in steps if step.get("id")}
        for step_id in ("archify", "check", "ratchet"):
            self.assertFalse(by_id[step_id].get("continue-on-error", False))
        self.assertIn("--fail-on never", by_id["check"]["run"])
        self.assertIn("--config .github/archify-config.json", steps_text)
        self.assertIn("archify_ratchet.py", steps_text)
        self.assertIn("Files over 1,500 lines", workflow_text)
        self.assertIn("Module concentration findings", workflow_text)

        pr_gate = yaml.safe_load((ROOT / ".github/workflows/pr-gate.yml").read_text(encoding="utf-8"))
        self.assertIn("tests.scripts.test_archify_ratchet", str(pr_gate["jobs"]["workflow-timeouts"]["steps"]))


if __name__ == "__main__":
    unittest.main()
