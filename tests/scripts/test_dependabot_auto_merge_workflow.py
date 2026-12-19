"""Dependabot schedule stays read-only. Event enqueue uses BOT_TOKEN."""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
WORKFLOW = ROOT / ".github" / "workflows" / "dependabot-auto-merge.yml"


def _real_gh_lines(text: str) -> list[str]:
    """Return shell lines that invoke gh (not comment / warning echo text)."""
    lines: list[str] = []
    for raw in text.splitlines():
        stripped = raw.strip()
        if not stripped or stripped.startswith("#"):
            continue
        if stripped.startswith("echo ") or stripped.startswith("::"):
            continue
        if re.search(r"\bgh\s+", stripped):
            lines.append(stripped)
    return lines


class DependabotAutoMergeWorkflowTest(unittest.TestCase):
    def test_schedule_and_dispatch_are_read_only(self) -> None:
        text = WORKFLOW.read_text(encoding="utf-8")
        diagnose, enqueue = text.split("  enqueue:", 1)
        self.assertIn("schedule:", text)
        self.assertIn("workflow_dispatch:", text)
        self.assertIn("workflow_run:", text)
        self.assertIn('workflows: ["PR Gate"]', text)
        self.assertIn("github.event.workflow_run.event == 'pull_request'", text)
        self.assertIn("github.event.workflow_run.conclusion == 'success'", text)
        self.assertIn("github.event.workflow_run.head_repository.full_name == github.repository", text)
        self.assertIn("startsWith(github.event.workflow_run.head_branch, 'dependabot/')", text)
        self.assertIn("headRefOid", enqueue)
        self.assertNotIn("pull_request_target:", text)
        self.assertNotIn("gh pr merge", diagnose)
        self.assertNotIn("secrets.BOT_TOKEN", diagnose)
        self.assertNotIn("dequeuePullRequest", text)
        self.assertNotIn("enqueuePullRequest", text)
        self.assertNotIn("may_enqueue", text)
        self.assertNotIn("exit 0", text)
        self.assertIn("contents: read", text)
        self.assertNotIn("contents: write", text)
        self.assertNotIn("pull-requests: write", text)
        self.assertIn("secrets.GITHUB_TOKEN", diagnose)
        self.assertNotIn("secrets.GITHUB_TOKEN", enqueue)
        self.assertIn("secrets.BOT_TOKEN", enqueue)
        self.assertIn("gh pr merge", enqueue)
        self.assertIn("--auto", enqueue)
        self.assertIn("enqueue-decision", enqueue)
        self.assertNotIn("DEPENDABOT_TOKEN", text)
        self.assertIn("persist-credentials: false", text)
        self.assertIn("Checkout default branch for the diagnostic script", diagnose)
        self.assertIn("Checkout default branch for the enqueue decision", enqueue)
        self.assertNotIn("github.event.pull_request.head.sha", text)
        self.assertNotIn("github.event.pull_request.head.ref", text)
        self.assertIn("checks: read", text)
        for line in text.splitlines():
            if "--json" in line:
                self.assertNotIn(
                    "mergeQueueEntry",
                    line,
                    "gh pr view --json has no mergeQueueEntry field",
                )
        self.assertIn("mergeQueueEntry{state}", enqueue)
        self.assertIn('document["mergeQueueEntry"]', enqueue)
        self.assertIn('>"$queue"', enqueue)
        self.assertNotIn("pullRequest.mergeQueueEntry')", enqueue)
        self.assertIn("--match-head-commit \"$head_sha\"", enqueue)
        self.assertIn("WORKFLOW_RUN_PRS_JSON", enqueue)
        self.assertIn("DEFAULT_BRANCH", enqueue)
        self.assertIn("--base \"$default_branch\"", enqueue)
        self.assertIn("author,state,baseRefName,headRefName", enqueue)
        self.assertIn("autoMergeRequest{enabledAt} mergeQueueEntry{state}", enqueue)
        self.assertNotIn("actions: read", text)

    def test_inventory_uses_the_synthetic_queue_sha_and_both_checks(self) -> None:
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("headCommit", text)
        self.assertIn("PR Gate Summary", text)
        self.assertIn("Release-note governance", text)
        self.assertIn("repos/${repo}/commits/${queue_sha}/check-runs", text)
        self.assertIn("merge_queue_awaiting_checks_heal.py diagnose", text)
        self.assertIn("merge_queue_awaiting_checks_heal.py shas", text)
        diagnose = text.split("  enqueue:", 1)[0]
        after_checks = diagnose.split("check-runs", 1)[1]
        self.assertNotIn("headRefOid", after_checks)
        self.assertIn('gh pr list -R "$repo"', text)
        self.assertIn('GH_REPO="$repo"', text)
        self.assertIn('repo="${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is required}"', text)

    def test_every_real_gh_invocation_names_the_repository(self) -> None:
        text = WORKFLOW.read_text(encoding="utf-8")
        gh_lines = _real_gh_lines(text)
        self.assertGreaterEqual(len(gh_lines), 3, gh_lines)
        for line in gh_lines:
            self.assertTrue(
                '-R "$repo"' in line or 'GH_REPO="$repo"' in line,
                msg=f"gh call missing repo scope: {line}",
            )

    def test_zero_check_heal_job_is_throttled_and_keeps_schedule_diagnose_readonly(self) -> None:
        text = WORKFLOW.read_text(encoding="utf-8")
        diagnose, rest = text.split("  enqueue:", 1)
        self.assertNotIn("secrets.BOT_TOKEN", diagnose)
        self.assertIn("heal-zero-checks:", rest)
        self.assertIn("select-zero-checks", rest)
        self.assertIn("--max 2", rest)
        self.assertIn("gh pr close", rest)
        self.assertIn("gh pr reopen", rest)

    def test_no_expression_interpolation_in_run_blocks(self) -> None:
        data = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        for job_name, job in data["jobs"].items():
            for step in job.get("steps", []):
                run = step.get("run", "")
                self.assertNotIn("${{", run, f"{job_name}/{step.get('name')} interpolates expression in run:")

    def test_concurrency_and_permissions_are_job_scoped(self) -> None:
        data = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        self.assertNotIn("concurrency", data)
        self.assertEqual({"contents": "read"}, data["permissions"])
        diagnose = data["jobs"]["diagnose"]
        enqueue = data["jobs"]["enqueue"]
        heal = data["jobs"]["heal-zero-checks"]
        self.assertEqual(
            {"checks": "read", "contents": "read", "pull-requests": "read"},
            diagnose["permissions"],
        )
        self.assertNotIn("permissions", enqueue)
        self.assertNotIn("permissions", heal)
        self.assertEqual(
            {"group": "dependabot-queue-diagnostic", "cancel-in-progress": False},
            diagnose["concurrency"],
        )
        self.assertEqual(
            {"group": "dependabot-queue-heal-zero-checks", "cancel-in-progress": False},
            heal["concurrency"],
        )
        self.assertEqual(
            {
                "group": "dependabot-enqueue-${{ github.event.workflow_run.head_sha }}",
                "cancel-in-progress": False,
            },
            enqueue["concurrency"],
        )

    def test_diagnose_paginates_and_slurps_check_runs(self) -> None:
        data = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        run_script = data["jobs"]["diagnose"]["steps"][1]["run"]
        slurp_match = re.search(r"gh api[^\n]*--slurp[^\n]*", run_script)
        self.assertIsNotNone(slurp_match)
        slurp_cmd = slurp_match.group(0)
        self.assertIn("--paginate", slurp_cmd)
        for forbidden in ("--jq", " -q ", "--template", " -t "):
            self.assertNotIn(forbidden, slurp_cmd, f"gh api --slurp cannot be combined with {forbidden.strip()}")
        jq_match = re.search(r"jq --arg sha \"\$\{queue_sha\}\" '([^']+)'", run_script)
        self.assertIsNotNone(jq_match, "slurped check-runs must be piped to standalone jq")
        jq_filter = jq_match.group(1)
        self.assertIn(".[].check_runs[]?", jq_filter)
        jq_bin = shutil.which("jq")
        if jq_bin is not None:
            sha = "b" * 40
            pages = json.dumps([
                {"total_count": 2, "check_runs": [{"name": "PR Gate Summary", "conclusion": "success"}]},
                {"total_count": 2, "check_runs": [{"name": "Release-note governance", "conclusion": "success"}]},
            ])
            ran = subprocess.run(  # nosec B603 - executing repository workflow jq filter
                [jq_bin, "--arg", "sha", sha, jq_filter],
                input=pages,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(0, ran.returncode, ran.stderr)
            parsed = json.loads(ran.stdout)
            self.assertEqual(
                {
                    "sha": sha,
                    "runs": [
                        {"name": "PR Gate Summary", "sha": sha, "conclusion": "success"},
                        {"name": "Release-note governance", "sha": sha, "conclusion": "success"},
                    ],
                },
                parsed,
            )

    def test_enqueue_embedded_python_guards_enforce_pr_and_post_merge_invariants(self) -> None:
        data = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
        run_script = data["jobs"]["enqueue"]["steps"][1]["run"]
        blocks = [
            textwrap.dedent(match.group(1))
            for match in re.finditer(r"<<'PY'\n(.*?)\nPY\b", run_script, re.DOTALL)
        ]
        self.assertEqual(4, len(blocks))
        select_pr_py, list_filter_py, verify_view_py, verify_after_py = blocks

        def run_py(code: str, args: list[str] | None = None, env_extra: dict[str, str] | None = None):
            env = dict(os.environ)
            if env_extra:
                env.update(env_extra)
            return subprocess.run(  # nosec B603 - executing repository workflow snippet
                [sys.executable, "-", *(args or [])],
                input=code,
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )

        # 1. workflow_run.pull_requests length checks
        self.assertEqual("", run_py(select_pr_py, env_extra={"WORKFLOW_RUN_PRS_JSON": "[]"}).stdout.strip())
        self.assertEqual("42", run_py(select_pr_py, env_extra={"WORKFLOW_RUN_PRS_JSON": '[{"number": 42}]'}).stdout.strip())
        self.assertEqual(
            "ambiguous",
            run_py(select_pr_py, env_extra={"WORKFLOW_RUN_PRS_JSON": '[{"number": 42}, {"number": 43}]'}).stdout.strip(),
        )
        self.assertEqual(
            "invalid",
            run_py(select_pr_py, env_extra={"WORKFLOW_RUN_PRS_JSON": '[{"number": true}]'}).stdout.strip(),
        )
        self.assertEqual(
            "invalid",
            run_py(select_pr_py, env_extra={"WORKFLOW_RUN_PRS_JSON": "null"}).stdout.strip(),
        )

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            prs_json = tmp_path / "prs.json"
            view_json = tmp_path / "view.json"
            queue_json = tmp_path / "queue.json"
            after_json = tmp_path / "after.json"

            # 2. Fallback gh pr list filtering
            base_pr = {
                "number": 99,
                "state": "OPEN",
                "baseRefName": "main",
                "headRefName": "dependabot/maven/a",
                "headRefOid": "a" * 40,
            }
            prs_json.write_text(json.dumps([
                base_pr,
                {**base_pr, "number": 100, "state": "CLOSED"},
                {**base_pr, "number": 101, "baseRefName": "release"},
                {**base_pr, "number": 102, "headRefName": "dependabot/maven/other"},
            ]), encoding="utf-8")
            listed = run_py(list_filter_py, [str(prs_json), "a" * 40, "main", "dependabot/maven/a"])
            self.assertEqual(0, listed.returncode, listed.stderr)
            self.assertEqual("99", listed.stdout.strip())

            prs_json.write_text(json.dumps([base_pr, {**base_pr, "number": 103}]), encoding="utf-8")
            ambiguous = run_py(list_filter_py, [str(prs_json), "a" * 40, "main", "dependabot/maven/a"])
            self.assertEqual("", ambiguous.stdout.strip())

            # 3. Pre-merge view + queue verification
            queue_json.write_text(json.dumps({"data": {"repository": {"pullRequest": {"mergeQueueEntry": None}}}}), encoding="utf-8")
            for overrides, expected in [
                ({}, "fresh"),
                ({"state": "CLOSED"}, "skip:not-open"),
                ({"baseRefName": "release"}, "skip:wrong-base"),
                ({"headRefName": "dependabot/maven/other"}, "skip:wrong-head"),
                ({"headRefOid": "b" * 40}, "skip:stale"),
            ]:
                view_json.write_text(json.dumps({**base_pr, **overrides}), encoding="utf-8")
                checked = run_py(
                    verify_view_py,
                    [str(view_json), str(queue_json), "a" * 40, "main", "dependabot/maven/a"],
                )
                self.assertEqual(0, checked.returncode, checked.stderr)
                self.assertEqual(expected, checked.stdout.strip())

            # 4. Post-merge GraphQL status check accepts autoMergeRequest, mergeQueueEntry, or non-OPEN state
            for pull_doc, should_pass in [
                ({"state": "OPEN", "autoMergeRequest": {"enabledAt": "2026-12-19T00:00:00Z"}, "mergeQueueEntry": None}, True),
                ({"state": "OPEN", "autoMergeRequest": None, "mergeQueueEntry": {"state": "AWAITING_CHECKS"}}, True),
                ({"state": "MERGED", "autoMergeRequest": None, "mergeQueueEntry": None}, True),
                ({"state": "OPEN", "autoMergeRequest": None, "mergeQueueEntry": None}, False),
                ({"state": None, "autoMergeRequest": None, "mergeQueueEntry": None}, False),
                ({"state": "OPEN", "autoMergeRequest": None}, False),
            ]:
                after_json.write_text(json.dumps({"data": {"repository": {"pullRequest": pull_doc}}}), encoding="utf-8")
                res = run_py(verify_after_py, [str(after_json)])
                if should_pass:
                    self.assertEqual(0, res.returncode, res.stderr)
                    self.assertEqual("armed", res.stdout.strip())
                else:
                    self.assertNotEqual(0, res.returncode, pull_doc)

    def test_e2e_local_sikulix_binds_test_selector_via_env(self) -> None:
        workflow = ROOT / ".github" / "workflows" / "e2eLocalTests.yml"
        data = yaml.safe_load(workflow.read_text(encoding="utf-8"))
        step = next(
            s for s in data["jobs"]["Windows_SikuliX_Local"]["steps"]
            if s.get("name") == "Run SikuliX Windows desktop flow"
        )
        self.assertIn("SHAFT_TEST_SELECTOR", step.get("env", {}))
        self.assertNotIn("${{", step["run"])
        self.assertIn('"-Dtest=$SHAFT_TEST_SELECTOR"', step["run"])


if __name__ == "__main__":
    unittest.main()
