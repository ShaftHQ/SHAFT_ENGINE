import json
import os
import subprocess  # nosec B404 - integration fixture invokes fixed bash with repository-owned action text.
import tempfile
import unittest
from pathlib import Path

import yaml


ROOT = Path(__file__).resolve().parents[2]
ACTION = ROOT / ".github/actions/post-test-report/action.yml"


class PostTestReportActionTest(unittest.TestCase):
    def run_summary(self, *, total, passed, failed, broken, skipped, unknown=None,
                    schema="allure2", duration=None, document_updates=None):
        action = yaml.safe_load(ACTION.read_text(encoding="utf-8"))
        step = next(step for step in action["runs"]["steps"]
                    if step.get("id") == "collect_results")

        with tempfile.TemporaryDirectory() as temporary_directory:
            module = Path(temporary_directory) / "shaft-engine"
            results = module / "allure-results"
            report = module / "allure-report"
            results.mkdir(parents=True)
            report.mkdir()
            (results / "test-result.json").write_text("{}", encoding="utf-8")
            statistic = {
                "total": total,
                "passed": passed,
                "failed": failed,
                "broken": broken,
                "skipped": skipped,
            }
            if unknown is not None:
                statistic["unknown"] = unknown
            if schema == "allure3":
                statistic.update({"new": 2, "retries": 3})
                document = {
                    "stats": statistic,
                    "reportName": "SHAFT",
                    "metadata": {"generatedBy": "allure3"},
                }
                if duration is not None:
                    document["duration"] = duration
            else:
                document = {"statistic": statistic}
                if duration is not None:
                    document["time"] = {"duration": duration}
            if document_updates:
                document.update(document_updates)
            (report / "summary.json").write_text(
                json.dumps(document), encoding="utf-8"
            )
            script = step["run"].replace("${{ inputs.module-directory }}", str(module))
            script = script.replace("${{ inputs.job-name }}", "Safari shard 1")
            environment = os.environ.copy()
            environment.update({
                "GITHUB_STEP_SUMMARY": str(Path(temporary_directory) / "summary.md"),
                "GITHUB_OUTPUT": str(Path(temporary_directory) / "outputs.txt"),
                "SHAFT_JOB_STARTED_S": "",
            })

            completed = subprocess.run(  # nosec B603 B607 - fixed bash executes trusted action fixture text.
                ["bash", "-c", script], capture_output=True, text=True, env=environment, check=False
            )
        return completed

    def test_rejects_all_unknown_summary_without_known_status_verdicts(self):
        completed = self.run_summary(total=14, passed=0, failed=0, broken=0, skipped=0, unknown=14)

        self.assertNotEqual(0, completed.returncode)
        self.assertIn("0 known status verdicts", completed.stdout)

    def test_accepts_unknown_entries_alongside_accounted_known_verdicts(self):
        completed = self.run_summary(
            total=1434, passed=1408, failed=0, broken=0, skipped=12, unknown=14
        )

        self.assertEqual(0, completed.returncode, completed.stdout)

    def test_accepts_real_allure3_summary_with_unknown_entries_and_metadata(self):
        completed = self.run_summary(
            total=1434, passed=1408, failed=0, broken=0, skipped=12, unknown=14,
            schema="allure3", duration=123456
        )

        self.assertEqual(0, completed.returncode, completed.stdout)

    def test_rejects_fewer_status_verdicts_than_total(self):
        completed = self.run_summary(total=14, passed=13, failed=0, broken=0, skipped=0)

        self.assertNotEqual(0, completed.returncode)
        self.assertIn("14 total tests but 13 status verdicts", completed.stdout)

    def test_rejects_more_status_verdicts_than_total(self):
        completed = self.run_summary(total=14, passed=14, failed=0, broken=0, skipped=0, unknown=1)

        self.assertNotEqual(0, completed.returncode)
        self.assertIn("14 total tests but 15 status verdicts", completed.stdout)

    def test_accepts_summary_when_total_matches_status_verdicts(self):
        completed = self.run_summary(total=14, passed=13, failed=0, broken=0, skipped=1)

        self.assertEqual(0, completed.returncode, completed.stdout)

    def test_rejects_both_allure_statistics_containers(self):
        completed = self.run_summary(
            total=1, passed=1, failed=0, broken=0, skipped=0, schema="allure3",
            document_updates={
                "statistic": {"total": 1, "passed": 0, "failed": 1, "broken": 0, "skipped": 0}
            },
        )

        self.assertNotEqual(0, completed.returncode)
        self.assertIn("ambiguous mixed schemas", completed.stderr)

    def test_rejects_dual_timing_containers(self):
        completed = self.run_summary(
            total=1, passed=1, failed=0, broken=0, skipped=0, duration=10,
            document_updates={"duration": 10},
        )

        self.assertNotEqual(0, completed.returncode)
        self.assertIn("ambiguous mixed schemas", completed.stderr)

    def test_rejects_cross_schema_timing(self):
        cases = (
            ("allure2-statistics-allure3-duration", "allure2", {"duration": 10}),
            ("allure3-statistics-allure2-time", "allure3", {"time": {"duration": 10}}),
        )
        for name, schema, document_updates in cases:
            with self.subTest(name=name):
                completed = self.run_summary(
                    total=1, passed=1, failed=0, broken=0, skipped=0,
                    schema=schema, document_updates=document_updates,
                )

                self.assertNotEqual(0, completed.returncode)
                self.assertIn("timing schema does not match statistics", completed.stderr)

    def test_rejects_malformed_present_statistics(self):
        cases = (
            ("negative", {"passed": -1, "skipped": 1}),
            ("fractional", {"passed": 0.5, "skipped": 1}),
            ("string", {"passed": "1", "skipped": 1}),
            ("boolean", {"passed": 1, "unknown": True}),
        )
        for schema in ("allure2", "allure3"):
            for name, overrides in cases:
                values = {"total": 1, "passed": 0, "failed": 0, "broken": 0, "skipped": 0}
                values.update(overrides)
                with self.subTest(schema=schema, name=name):
                    completed = self.run_summary(**values, schema=schema)

                    self.assertNotEqual(0, completed.returncode)
                    self.assertIn("expected a non-negative integer", completed.stderr)

    def test_rejects_root_verdicts_beside_statistics_container(self):
        for schema in ("allure2", "allure3"):
            with self.subTest(schema=schema):
                completed = self.run_summary(
                    total=1, passed=1, failed=0, broken=0, skipped=0,
                    schema=schema, document_updates={"passed": 1},
                )

                self.assertNotEqual(0, completed.returncode)
                self.assertIn("root verdicts beside statistics container", completed.stderr)

    def test_preserves_failed_and_broken_verdict_failures(self):
        for failed, broken in ((1, 0), (0, 1)):
            with self.subTest(failed=failed, broken=broken):
                completed = self.run_summary(
                    total=14, passed=13, failed=failed, broken=broken, skipped=0
                )

                self.assertNotEqual(0, completed.returncode)
                self.assertIn(
                    f"Allure report shows {failed} failed and {broken} broken test(s)",
                    completed.stdout,
                )


    def test_fallback_and_rename_handle_cached_cli_theme_and_multiple_reports(self):
        import re
        steps = {s.get("name"): s["run"] for s in yaml.safe_load(ACTION.read_text(encoding="utf-8"))["runs"]["steps"] if "run" in s}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            mod = root / "shaft-engine"
            (mod / "allure-results").mkdir(parents=True)
            (mod / "allure-results/r.json").write_text('{"uuid":"1","status":"passed"}', encoding="utf-8")
            ver = re.search(r'@Key\("allure3Version"\)[\s\S]{0,300}?@DefaultValue\("([^"]+)"\)', (ROOT / "shaft-engine/src/main/java/com/shaft/properties/internal/Internal.java").read_text()).group(1)
            cli = root / f".m2/repository/allure/allure-cli/{ver}/node_modules/allure/cli.js"
            cli.parent.mkdir(parents=True)
            cli.write_text("const fs=require('fs'),p=require('path'),d=process.argv[process.argv.indexOf('-o')+1];fs.mkdirSync(d,{recursive:true});fs.writeFileSync(p.join(d,'index.html'),'<html><body>$&</body></html>');", encoding="utf-8")
            env = {**os.environ, "HOME": str(root), "GITHUB_WORKSPACE": str(ROOT), "RUNNER_TEMP": str(root)}
            r1 = subprocess.run(["bash", "-c", steps["Generate Allure Report Fallback"].replace("${{ inputs.module-directory }}", str(mod))], cwd=str(ROOT), capture_output=True, text=True, env=env, check=False)  # nosec B603 B607
            self.assertEqual(0, r1.returncode, r1.stderr)
            rep = mod / "allure-report"
            html = (rep / "AllureReport.html").read_text(encoding="utf-8")
            self.assertTrue('id="shaft-allure-theme-colors"' in html and "$&" in html)
            old = rep / "2026-01-01_AllureReport.html"
            old.write_text("old", encoding="utf-8")
            os.utime(old, (1000, 1000))
            os.utime(rep / "AllureReport.html", (2000, 2000))
            r2 = subprocess.run(["bash", "-c", steps["Rename Allure Report for Upload"].replace("${{ inputs.module-directory }}", str(mod)).replace("${{ inputs.job-name }}", "Grid")], capture_output=True, text=True, check=False)  # nosec B603 B607
            self.assertEqual(0, r2.returncode, r2.stderr)
            self.assertIn("$&", (rep / "Grid_Allure.html").read_text(encoding="utf-8"))
            self.assertEqual([], list(rep.glob("*AllureReport.html")))


if __name__ == "__main__":
    unittest.main()
