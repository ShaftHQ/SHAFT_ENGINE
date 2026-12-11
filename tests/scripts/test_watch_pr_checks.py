"""Repository-aware PR watcher contract tests (#4726)."""

import io
import json
import re
import subprocess  # nosec B404 - fixed test doubles only.
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.agents import nightly_triage_receipt, watch_pr_checks


class WatchPrChecksRepositoryContextTest(unittest.TestCase):
    def test_root_defaults_to_the_callers_current_working_directory(self):
        caller = Path("unrelated-consumer-repository")

        with unittest.mock.patch.object(watch_pr_checks.Path, "cwd", return_value=caller):
            arguments = watch_pr_checks.build_parser().parse_args([])

        self.assertEqual(caller, arguments.root)

    def test_numeric_pr_warns_reports_inferred_repo_and_uses_foreign_cwd(self):
        temporary_directory = tempfile.TemporaryDirectory()
        self.addCleanup(temporary_directory.cleanup)
        caller = Path(temporary_directory.name).resolve()
        calls: list[tuple[list[str], Path]] = []

        def run_gh(_executable: str, arguments: list[str], root: Path):
            calls.append((arguments, root))
            if arguments[:3] == ["repo", "view", "--json"]:
                return subprocess.CompletedProcess(
                    arguments, 0, stdout=json.dumps({"nameWithOwner": "consumer/project"}), stderr=""
                )
            return subprocess.CompletedProcess(
                arguments,
                0,
                stdout=json.dumps([{"name": "gate", "state": "FAILURE", "link": "https://checks/1"}]),
                stderr="",
            )

        stdout = io.StringIO()
        stderr = io.StringIO()
        with (
            unittest.mock.patch.object(sys, "argv", ["watch_pr_checks.py", "--pr", "42", "--poll-once"]),
            unittest.mock.patch.object(watch_pr_checks.Path, "cwd", return_value=caller),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(watch_pr_checks, "run_gh", side_effect=run_gh),
            unittest.mock.patch(
                "scripts.agents.repository_context.infer_repository",
                return_value="consumer/project",
            ),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", stderr),
        ):
            exit_code = watch_pr_checks.main()

        self.assertEqual(1, exit_code)
        self.assertIn("numeric --pr 42", stderr.getvalue())
        self.assertIn("consumer/project", stderr.getvalue())
        self.assertEqual(
            {"failingJobs": [{"name": "gate", "runUrl": "https://checks/1"}]},
            json.loads(stdout.getvalue()),
        )
        self.assertTrue(all(root == caller for _, root in calls))
        self.assertIn(
            ["pr", "checks", "42", "--repo", "consumer/project", "--json", "name,state,link"],
            [arguments for arguments, _ in calls],
        )

    def test_exit_contract_stays_green_red_pending_environment_error(self):
        self.assertEqual(("GREEN", []), watch_pr_checks.classify_checks([
            {"name": "gate", "state": "SUCCESS", "link": "https://checks/green"}
        ]))
        bucket, failing = watch_pr_checks.classify_checks([
            {"name": "gate", "state": "FAILURE", "link": "https://checks/red"}
        ])
        self.assertEqual("RED", bucket)
        self.assertEqual("gate", failing[0]["name"])
        self.assertEqual(("PENDING", []), watch_pr_checks.classify_checks([]))

        error_stdout = io.StringIO()
        error_stderr = io.StringIO()
        with (
            unittest.mock.patch.object(sys, "argv", ["watch_pr_checks.py", "--poll-once"]),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", side_effect=watch_pr_checks.CheckWatchError("missing")),
            unittest.mock.patch("sys.stdout", error_stdout),
            unittest.mock.patch("sys.stderr", error_stderr),
        ):
            self.assertEqual(3, watch_pr_checks.main())
        self.assertEqual("", error_stdout.getvalue())
        self.assertIn("missing", error_stderr.getvalue())

        pending_stdout = io.StringIO()
        pending_stderr = io.StringIO()
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                ["watch_pr_checks.py", "--pr", "https://github.com/owner/project/pull/9", "--poll-once"],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(
                watch_pr_checks,
                "run_gh",
                return_value=subprocess.CompletedProcess([], 0, stdout="[]", stderr=""),
            ),
            unittest.mock.patch("sys.stdout", pending_stdout),
            unittest.mock.patch("sys.stderr", pending_stderr),
        ):
            self.assertEqual(2, watch_pr_checks.main())
        self.assertEqual("", pending_stdout.getvalue())
        self.assertIn("timed out waiting", pending_stderr.getvalue())

    def test_ci_entrypoint_is_only_a_relative_canonical_adapter(self):
        adapter = Path(__file__).resolve().parents[2] / "scripts/ci/watch_pr_checks.py"
        source = adapter.read_text(encoding="utf-8")

        self.assertIn("from scripts.agents.watch_pr_checks import main", source)
        self.assertNotIn("def poll_once", source)
        self.assertNotIn("def resolve_repo", source)

    def test_invalid_root_is_exit_three_without_a_traceback(self):
        missing = Path("missing-consumer-repository").resolve()
        self.assertFalse(missing.exists())
        stdout = io.StringIO()
        stderr = io.StringIO()
        caught = None
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                ["watch_pr_checks.py", "--root", str(missing), "--repo", "owner/project", "--poll-once"],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", stderr),
        ):
            try:
                exit_code = watch_pr_checks.main()
            except Exception as error:  # The RED observation converts an escaping traceback to an assertion.
                caught = error
                exit_code = None

        self.assertIsNone(caught, f"repository context error escaped main: {caught}")
        self.assertEqual(3, exit_code)
        self.assertEqual("", stdout.getvalue())
        self.assertNotIn("Traceback", stderr.getvalue())

    def test_malformed_or_unknown_check_payloads_are_exit_three_without_traceback(self):
        payloads = ({"state": "SUCCESS"}, ["SUCCESS"], [1], [{"name": "gate", "state": "BOGUS", "link": ""}])
        for payload in payloads:
            with self.subTest(payload=payload):
                stdout = io.StringIO()
                stderr = io.StringIO()
                caught = None
                with (
                    unittest.mock.patch.object(
                        sys,
                        "argv",
                        ["watch_pr_checks.py", "--pr", "https://github.com/owner/project/pull/9", "--poll-once"],
                    ),
                    unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
                    unittest.mock.patch.object(
                        watch_pr_checks,
                        "run_gh",
                        return_value=subprocess.CompletedProcess(
                            [], 0, stdout=json.dumps(payload), stderr=""
                        ),
                    ),
                    unittest.mock.patch("sys.stdout", stdout),
                    unittest.mock.patch("sys.stderr", stderr),
                ):
                    try:
                        exit_code = watch_pr_checks.main()
                    except Exception as error:
                        caught = error
                        exit_code = None
                self.assertIsNone(caught, f"malformed check payload escaped main: {caught}")
                self.assertEqual(3, exit_code)
                self.assertEqual("", stdout.getvalue())
                self.assertNotIn("Traceback", stderr.getvalue())

    def test_transient_github_http_errors_retry_until_green(self):
        green = [{"name": "gate", "state": "SUCCESS", "link": "https://checks/green"}]
        for status in ("503", "429"):
            with self.subTest(status=status):
                polls = iter(
                    (
                        watch_pr_checks.CheckWatchError(
                            f"gh pr checks failed: HTTP {status}"
                        ),
                        green,
                    )
                )

                def poll_once(*_args, **_kwargs):
                    item = next(polls)
                    if isinstance(item, Exception):
                        raise item
                    return item

                stdout = io.StringIO()
                stderr = io.StringIO()
                slept: list[int] = []
                with (
                    unittest.mock.patch.object(
                        sys,
                        "argv",
                        [
                            "watch_pr_checks.py",
                            "--pr",
                            "https://github.com/owner/project/pull/9",
                            "--max-polls",
                            "3",
                            "--interval",
                            "10",
                        ],
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks, "resolve_gh", return_value="gh"
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks, "poll_once", side_effect=poll_once
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks.time, "sleep", side_effect=slept.append
                    ),
                    unittest.mock.patch("sys.stdout", stdout),
                    unittest.mock.patch("sys.stderr", stderr),
                ):
                    exit_code = watch_pr_checks.main()

                self.assertNotEqual(3, exit_code)
                self.assertEqual(0, exit_code)
                self.assertEqual([10], slept)
                self.assertIn("all checks green", stdout.getvalue())

    def test_exhausted_transient_github_http_errors_still_exit_three(self):
        for status in ("503", "429"):
            with self.subTest(status=status):
                stdout = io.StringIO()
                stderr = io.StringIO()
                slept: list[int] = []
                with (
                    unittest.mock.patch.object(
                        sys,
                        "argv",
                        [
                            "watch_pr_checks.py",
                            "--pr",
                            "https://github.com/owner/project/pull/9",
                            "--max-polls",
                            "2",
                            "--interval",
                            "10",
                        ],
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks, "resolve_gh", return_value="gh"
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks,
                        "poll_once",
                        side_effect=watch_pr_checks.CheckWatchError(
                            f"gh pr checks failed: HTTP {status}"
                        ),
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks.time, "sleep", side_effect=slept.append
                    ),
                    unittest.mock.patch("sys.stdout", stdout),
                    unittest.mock.patch("sys.stderr", stderr),
                ):
                    exit_code = watch_pr_checks.main()

                self.assertEqual(3, exit_code)
                self.assertEqual([10], slept)
                self.assertEqual("", stdout.getvalue())
                self.assertIn(status, stderr.getvalue())

    def test_malformed_json_with_char_or_line_429_does_not_retry(self):
        cases = (
            (
                "char 429",
                "gh pr checks returned unparseable JSON: Expecting value: line 1 column 430 (char 429)",
            ),
            (
                "line 429",
                "gh pr checks returned unparseable JSON: Expecting value: line 429 column 1 (char 0)",
            ),
        )
        for label, message in cases:
            with self.subTest(label=label):
                stdout = io.StringIO()
                stderr = io.StringIO()
                slept: list[int] = []
                with (
                    unittest.mock.patch.object(
                        sys,
                        "argv",
                        [
                            "watch_pr_checks.py",
                            "--pr",
                            "https://github.com/owner/project/pull/9",
                            "--max-polls",
                            "3",
                            "--interval",
                            "10",
                        ],
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks, "resolve_gh", return_value="gh"
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks,
                        "poll_once",
                        side_effect=watch_pr_checks.CheckWatchError(message),
                    ),
                    unittest.mock.patch.object(
                        watch_pr_checks.time, "sleep", side_effect=slept.append
                    ),
                    unittest.mock.patch("sys.stdout", stdout),
                    unittest.mock.patch("sys.stderr", stderr),
                ):
                    exit_code = watch_pr_checks.main()

                self.assertEqual(3, exit_code)
                self.assertEqual([], slept)
                self.assertEqual("", stdout.getvalue())
                self.assertIn("unparseable JSON", stderr.getvalue())

    def test_scheduled_acceptance_runs_every_repository_runtime_test(self):
        workflow = (
            Path(__file__).resolve().parents[2]
            / ".github/workflows/agent-plugin-acceptance.yml"
        ).read_text(encoding="utf-8")
        for module in (
            "tests.scripts.test_repository_context",
            "tests.scripts.test_watch_pr_checks",
        ):
            self.assertIn(module, workflow)




class WatchPrChecksSupersededCancelledTest(unittest.TestCase):
    """#5753: cancelled PR Gate summaries must not false-stop delivery."""

    def test_superseded_cancelled_same_name_is_not_red(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "PR Gate Summary", "state": "CANCELLED", "link": "https://checks/old"},
                {"name": "PR Gate Summary", "state": "IN_PROGRESS", "link": "https://checks/new"},
            ]
        )
        self.assertEqual("PENDING", bucket)
        self.assertEqual([], failing)

        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "PR Gate Summary", "state": "CANCELLED", "link": "https://checks/old"},
                {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/new"},
                {"name": "Unit Tests", "state": "SUCCESS", "link": "https://checks/u"},
            ]
        )
        self.assertEqual("GREEN", bucket)
        self.assertEqual([], failing)

    def test_lone_cancelled_without_successor_stays_red(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [{"name": "PR Gate Summary", "state": "CANCELLED", "link": "https://checks/only"}]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("PR Gate Summary", failing[0]["name"])

    def test_collapse_prefers_pending_over_success_and_red(self):
        effective = watch_pr_checks.collapse_checks_by_name(
            [
                {"name": "gate", "state": "FAILURE", "link": "https://a"},
                {"name": "gate", "state": "SUCCESS", "link": "https://b"},
                {"name": "gate", "state": "QUEUED", "link": "https://c"},
            ]
        )
        self.assertEqual(1, len(effective))
        self.assertEqual("QUEUED", effective[0]["state"])


class QuietUnattendedWatchTest(unittest.TestCase):
    """#6149: one blocking watch, one line, no second status table."""

    def test_superseded_summary_stays_pending_while_another_check_runs(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "PR Gate Summary", "state": "FAILURE", "link": "https://checks/old"},
                {
                    "name": "ChaosEngine fresh installer (${{ matrix.os }})",
                    "state": "CANCELLED",
                    "link": "https://checks/matrix",
                },
                {"name": "Agent Guidance Gate", "state": "IN_PROGRESS", "link": "https://checks/live"},
            ]
        )
        self.assertEqual("PENDING", bucket)
        self.assertEqual([], failing)

    def test_actions_action_required_omitted_from_gh_pr_checks_is_blocked(self):
        """#7444: workflow runs left action_required must fail the watch."""
        checks = [{"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"}]
        blocked = [
            {
                "name": "CI",
                "state": "ACTION_REQUIRED",
                "link": "https://github.com/org/repo/actions/runs/1",
            }
        ]
        merged = watch_pr_checks.merge_action_required_runs(checks, blocked)
        bucket, failing = watch_pr_checks.classify_checks(merged)
        self.assertEqual("RED", bucket)
        self.assertEqual("CI", failing[0]["name"])
        self.assertEqual("ACTION_REQUIRED", failing[0]["state"])

    def test_poll_once_enriches_green_checks_with_action_required_runs(self):
        """#7444 fixture: gh pr checks omits action_required; enrich makes RED."""
        calls: list[list[str]] = []

        def run_gh(_executable, arguments, root):
            calls.append(list(arguments))
            if arguments[:2] == ["pr", "checks"]:
                return subprocess.CompletedProcess(
                    arguments,
                    0,
                    stdout=json.dumps(
                        [{"name": "lint", "state": "SUCCESS", "link": "https://checks/lint"}]
                    ),
                    stderr="",
                )
            if arguments[:2] == ["pr", "view"]:
                return subprocess.CompletedProcess(
                    arguments,
                    0,
                    stdout=json.dumps({"headRefOid": "abc123"}),
                    stderr="",
                )
            if arguments[:2] == ["api", "repos/org/repo/actions/runs"]:
                return subprocess.CompletedProcess(
                    arguments,
                    0,
                    stdout=json.dumps(
                        {
                            "workflow_runs": [
                                {
                                    "name": "Fork CI",
                                    "status": "action_required",
                                    "conclusion": None,
                                    "html_url": "https://github.com/org/repo/actions/runs/9",
                                }
                            ]
                        }
                    ),
                    stderr="",
                )
            return subprocess.CompletedProcess(arguments, 1, stdout="", stderr="unexpected")

        with unittest.mock.patch.object(watch_pr_checks, "run_gh", side_effect=run_gh):
            checks = watch_pr_checks.poll_once("gh", Path("."), "org/repo", 42)
        bucket, failing = watch_pr_checks.classify_checks(checks)
        self.assertEqual("RED", bucket)
        self.assertTrue(any(item.get("state") == "ACTION_REQUIRED" for item in failing))
        self.assertTrue(
            any(args[:2] == ["api", "repos/org/repo/actions/runs"] for args in calls),
            calls,
        )

    def test_codacy_action_required_stays_pending_while_another_check_runs(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {
                    "name": "Codacy Static Code Analysis",
                    "state": "ACTION_REQUIRED",
                    "link": "https://app.codacy.com/early",
                },
                {"name": "PR Gate Summary", "state": "IN_PROGRESS", "link": "https://checks/gate"},
            ]
        )
        self.assertEqual("PENDING", bucket)
        self.assertEqual([], failing)

    def test_codacy_action_required_is_red_after_other_checks_complete(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {
                    "name": "Codacy Static Code Analysis",
                    "state": "ACTION_REQUIRED",
                    "link": "https://app.codacy.com/done",
                },
                {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"},
                {"name": "Release-note governance", "state": "SUCCESS", "link": "https://checks/notes"},
            ]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("Codacy Static Code Analysis", failing[0]["name"])

    def test_nonrequired_codacy_action_required_is_green_and_not_blocking(self):
        checks = [
            {
                "name": "Codacy Static Code Analysis",
                "state": "ACTION_REQUIRED",
                "link": "https://app.codacy.com/done",
            },
            {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"},
        ]
        bucket, failing = watch_pr_checks.classify_checks(
            checks, required_status_names=["PR Gate Summary"]
        )
        self.assertEqual("GREEN", bucket)
        self.assertEqual([], failing)
        digest = watch_pr_checks.build_digest("a" * 40, bucket, checks, failing)
        self.assertNotIn("(blocking)", watch_pr_checks.format_digest_line(digest))
        self.assertIn("(advisory)", watch_pr_checks.format_digest_line(digest))
        self.assertEqual(1, len(digest["static_analysis_action_required"]))

    def test_required_codacy_action_required_stays_red_and_blocking(self):
        checks = [
            {
                "name": "Codacy Static Code Analysis",
                "state": "ACTION_REQUIRED",
                "link": "https://app.codacy.com/req",
            },
            {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"},
        ]
        bucket, failing = watch_pr_checks.classify_checks(
            checks, required_status_names=["PR Gate Summary", "Codacy Static Code Analysis"]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("Codacy Static Code Analysis", failing[0]["name"])
        digest = watch_pr_checks.build_digest("b" * 40, bucket, checks, failing)
        self.assertIn("(blocking)", watch_pr_checks.format_digest_line(digest))

    def test_failed_pr_gate_summary_stays_red_beside_codacy(self):
        checks = [
            {"name": "PR Gate Summary", "state": "FAILURE", "link": "https://checks/gate"},
            {
                "name": "Codacy Static Code Analysis",
                "state": "ACTION_REQUIRED",
                "link": "https://app.codacy.com/x",
            },
        ]
        bucket, failing = watch_pr_checks.classify_checks(
            checks, required_status_names=["PR Gate Summary"]
        )
        self.assertEqual("RED", bucket)
        self.assertTrue(any(item["name"] == "PR Gate Summary" for item in failing))

    def test_codacy_failure_stays_red_when_the_ruleset_does_not_require_it(self):
        checks = [
            {
                "name": "Codacy Static Code Analysis",
                "state": "FAILURE",
                "link": "https://app.codacy.com/fail",
            },
            {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"},
        ]
        bucket, _failing = watch_pr_checks.classify_checks(
            checks, required_status_names=["PR Gate Summary"]
        )
        self.assertEqual("RED", bucket)

    def test_check_payload_is_not_parsed_as_a_ruleset(self):
        self.assertIsNone(
            watch_pr_checks.parse_required_status_names(
                [{"name": "Codacy Static Code Analysis", "state": "ACTION_REQUIRED"}]
            )
        )
        self.assertEqual(
            ["PR Gate Summary"],
            watch_pr_checks.parse_required_status_names(
                [
                    {
                        "type": "required_status_checks",
                        "parameters": {
                            "required_status_checks": [{"context": "PR Gate Summary"}]
                        },
                    }
                ]
            ),
        )

    def test_completed_codacy_failure_stays_red_while_another_check_runs(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {
                    "name": "Codacy Static Code Analysis",
                    "state": "FAILURE",
                    "link": "https://app.codacy.com/fail",
                },
                {"name": "PR Gate Summary", "state": "IN_PROGRESS", "link": "https://checks/gate"},
            ]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("Codacy Static Code Analysis", failing[0]["name"])

    def test_codecov_patch_failure_stays_pending_while_another_check_runs(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "codecov/patch", "state": "FAILURE", "link": "https://app.codecov.io/early"},
                {"name": "Unit Tests (shaft-engine-shard-2)", "state": "IN_PROGRESS", "link": "https://checks/shard"},
            ]
        )
        self.assertEqual("PENDING", bucket)
        self.assertEqual([], failing)

    def test_codecov_patch_failure_is_red_after_other_checks_complete(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "codecov/patch", "state": "FAILURE", "link": "https://app.codecov.io/done"},
                {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/gate"},
                {"name": "Release-note governance", "state": "SUCCESS", "link": "https://checks/notes"},
            ]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("codecov/patch", failing[0]["name"])

    def test_codecov_patch_waits_for_unit_shards_and_keeps_the_eighty_percent_target(self):
        early, early_failing = watch_pr_checks.classify_checks(
            [
                {"name": "codecov/patch", "state": "FAILURE", "link": "https://app.codecov.io/early"},
                {"name": "Unit Tests (shaft-engine-shard-1)", "state": "IN_PROGRESS", "link": "https://checks/shard-1"},
                {"name": "Unit Tests (shaft-engine-shard-3)", "state": "IN_PROGRESS", "link": "https://checks/shard-3"},
            ]
        )
        self.assertEqual("PENDING", early)
        self.assertEqual([], early_failing)
        while_job, job_failing = watch_pr_checks.classify_checks(
            [
                {"name": "codecov/patch", "state": "FAILURE", "link": "https://app.codecov.io/early"},
                {"name": "Unit Tests (shaft-engine-shard-1)", "state": "SUCCESS", "link": "https://checks/shard-1"},
                {"name": "Unit Tests (shaft-engine-shard-3)", "state": "SUCCESS", "link": "https://checks/shard-3"},
                {"name": "Codecov patch/project", "state": "IN_PROGRESS", "link": "https://checks/codecov-job"},
            ]
        )
        self.assertEqual("PENDING", while_job)
        self.assertEqual([], job_failing)
        done, done_failing = watch_pr_checks.classify_checks(
            [
                {"name": "codecov/patch", "state": "FAILURE", "link": "https://app.codecov.io/done"},
                {"name": "Unit Tests (shaft-engine-shard-1)", "state": "SUCCESS", "link": "https://checks/shard-1"},
                {"name": "Unit Tests (shaft-engine-shard-3)", "state": "SUCCESS", "link": "https://checks/shard-3"},
                {"name": "Codecov patch/project", "state": "SUCCESS", "link": "https://checks/codecov-job"},
            ]
        )
        self.assertEqual("RED", done)
        self.assertEqual("codecov/patch", done_failing[0]["name"])
        config = (Path(__file__).resolve().parents[2] / "codecov.yml").read_text(encoding="utf-8")
        self.assertIn("target: 80%", config)
        self.assertNotIn("target: 90%", config)
        self.assertNotIn("target: 100%", config)

    def test_fresh_nightly_receipt_skips_and_a_new_run_id_triages(self):
        runs = {"live": 1, "local": 2, "e2e": 3}
        receipt = {"run_ids": runs, "decision": "NO_PRODUCT_FIX", "next_cron": "2026-10-19T01:00:00Z"}
        self.assertEqual("SKIP", nightly_triage_receipt.freshness(receipt, runs, "2026-10-18T18:08:10Z"))
        self.assertEqual("TRIAGE", nightly_triage_receipt.freshness(receipt, {"live": 9, "local": 2, "e2e": 3}, "2026-10-18T18:08:10Z"))
        self.assertEqual("TRIAGE", nightly_triage_receipt.freshness(receipt, runs, "2026-10-19T01:00:00Z"))
        self.assertEqual("TRIAGE", nightly_triage_receipt.freshness(None, runs, "2026-10-18T18:08:10Z"))

    def test_session_countermeasures_are_written(self):
        root = Path(__file__).resolve().parents[2] / ".chaos-engine/references"
        if not (root / "eliminate-waste.md").is_file() or not (root / "ci-status-economy.md").is_file():
            self.skipTest(".chaos-engine reference docs not present in this overlay")
        waste = (root / "eliminate-waste.md").read_text(encoding="utf-8")
        economy = (root / "ci-status-economy.md").read_text(encoding="utf-8")
        self.assertIn("nightly_triage_receipt.py", waste)
        self.assertIn("repo-only", waste)
        self.assertIn("fresh triage receipt", waste)
        self.assertIn("codecov/patch", economy)
        self.assertIn("end the turn", waste)
        self.assertIn("400 lines", waste)
        self.assertNotIn("origin/main", waste)

    def test_a_real_failure_stays_red_while_another_check_runs(self):
        bucket, failing = watch_pr_checks.classify_checks(
            [
                {"name": "Agent Guidance Gate", "state": "FAILURE", "link": "https://checks/red"},
                {"name": "CodeQL", "state": "IN_PROGRESS", "link": "https://checks/live"},
            ]
        )
        self.assertEqual("RED", bucket)
        self.assertEqual("Agent Guidance Gate", failing[0]["name"])

    def test_in_progress_with_auto_merge_armed_stays_pending(self):
        checks = [
            {"name": "Agent Guidance Gate", "state": "IN_PROGRESS", "link": "https://checks/1"}
        ]
        pull = {"state": "OPEN", "mergedAt": None, "autoMergeRequest": {"enabledAt": "t"}}
        bucket, failing = watch_pr_checks.classify_unattended(checks, pull)
        self.assertEqual("PENDING", bucket)
        self.assertEqual([], failing)

    def test_green_but_blocked_by_unresolved_review_threads_is_red(self):
        checks = [{"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://checks/1"}]
        pull = {"state": "OPEN", "mergeStateStatus": "BLOCKED", "autoMergeRequest": {"enabledAt": "t"},
                "unresolvedReviewThreads": 3}
        bucket, failing = watch_pr_checks.classify_unattended(checks, pull)
        self.assertEqual("RED", bucket)
        self.assertEqual([{"name": "unresolved-review-threads", "link": "3"}], failing)
        pull["unresolvedReviewThreads"] = 0
        blocked, blocked_rows = watch_pr_checks.classify_unattended(checks, pull)
        self.assertEqual("RED", blocked)
        self.assertEqual("blocked-merge-state", blocked_rows[0]["name"])

    def test_unattended_command_is_one_blocking_watch(self):
        command = watch_pr_checks.unattended_watch_command(9, repo="ShaftHQ/SHAFT_ENGINE")
        self.assertIn("scripts/agents/watch_pr_checks.py", command)
        self.assertIn("--until-merged", command)
        self.assertNotIn("--poll-once", command)
        self.assertNotIn("--admin", command)
        self.assertNotIn("gh pr view", command)
        self.assertNotIn("gh pr checks", command)
        playbook_path = Path(__file__).resolve().parents[2] / ".chaos-engine/references/work-github-playbook.md"
        if playbook_path.is_file():
            playbook = re.sub(r"\s+", " ", playbook_path.read_text(encoding="utf-8"))
            self.assertIn("gh run view", playbook)
            self.assertIn("second watch while one task is pending", playbook)
            self.assertNotIn("gh pr checks <n> --watch --fail-fast", playbook)

    def test_pending_polls_print_one_green_line_and_no_table(self):
        polls = iter(
            (
                [{"name": "gate", "state": "IN_PROGRESS", "link": "https://checks/1"}],
                [{"name": "gate", "state": "IN_PROGRESS", "link": "https://checks/1"}],
                [{"name": "gate", "state": "SUCCESS", "link": "https://checks/1"}],
            )
        )
        stdout = io.StringIO()
        stderr = io.StringIO()
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                [
                    "watch_pr_checks.py",
                    "--pr",
                    "https://github.com/owner/project/pull/9",
                    "--max-polls",
                    "3",
                    "--interval",
                    "10",
                ],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(
                watch_pr_checks, "poll_once", side_effect=lambda *_a, **_k: next(polls)
            ),
            unittest.mock.patch.object(watch_pr_checks.time, "sleep"),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", stderr),
        ):
            exit_code = watch_pr_checks.main()
        self.assertEqual(0, exit_code)
        self.assertEqual("all checks green\n", stdout.getvalue())
        self.assertEqual("", stderr.getvalue())
        self.assertEqual(0, len(watch_pr_checks._STATUS_TABLE.findall(stdout.getvalue())))

    def test_second_status_table_in_one_watch_fails(self):
        table = "| job | state |\n| --- | --- |\n| gate | pending |\n"
        with self.assertRaises(watch_pr_checks.CheckWatchError):
            watch_pr_checks.reject_repeated_status_table(table + table)

    def test_until_merged_keeps_green_checks_pending_and_prints_merged_once(self):
        states = iter(
            (
                {
                    "state": "OPEN",
                    "mergedAt": None,
                    "autoMergeRequest": {"enabledAt": "t"},
                    "mergeStateStatus": "CLEAN",
                },
                {
                    "state": "MERGED",
                    "mergedAt": "2026-09-23T00:00:00Z",
                    "mergeStateStatus": "CLEAN",
                },
            )
        )
        green = [{"name": "gate", "state": "SUCCESS", "link": "https://checks/1"}]
        stdout = io.StringIO()
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                [
                    "watch_pr_checks.py",
                    "--pr",
                    "https://github.com/owner/project/pull/9",
                    "--until-merged",
                    "--max-polls",
                    "2",
                    "--interval",
                    "10",
                ],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(watch_pr_checks, "poll_once", return_value=green),
            unittest.mock.patch.object(
                watch_pr_checks, "fetch_pull", side_effect=lambda *_a, **_k: next(states)
            ),
            unittest.mock.patch.object(watch_pr_checks.time, "sleep"),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", io.StringIO()),
        ):
            exit_code = watch_pr_checks.main()
        self.assertEqual(0, exit_code)
        self.assertEqual("MERGED\n", stdout.getvalue())

    def test_red_line_is_job_name_and_log_url_only(self):
        stdout = io.StringIO()
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                ["watch_pr_checks.py", "--pr", "https://github.com/owner/project/pull/9", "--poll-once"],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(
                watch_pr_checks,
                "poll_once",
                return_value=[{"name": "gate", "state": "FAILURE", "link": "https://checks/red"}],
            ),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", io.StringIO()),
        ):
            self.assertEqual(1, watch_pr_checks.main())
        payload = json.loads(stdout.getvalue())
        self.assertEqual([{"name": "gate", "runUrl": "https://checks/red"}], payload["failingJobs"])
        self.assertEqual(set(payload), {"failingJobs"})

    def test_first_failed_required_check_does_not_poll_again(self):
        stdout = io.StringIO()
        poll = unittest.mock.Mock(
            return_value=[{"name": "gate", "state": "FAILURE", "link": "https://checks/red"}]
        )
        sleep = unittest.mock.Mock()
        with (
            unittest.mock.patch.object(
                sys,
                "argv",
                [
                    "watch_pr_checks.py",
                    "--pr",
                    "https://github.com/owner/project/pull/9",
                    "--max-polls",
                    "4",
                    "--interval",
                    "30",
                ],
            ),
            unittest.mock.patch.object(watch_pr_checks, "resolve_gh", return_value="gh"),
            unittest.mock.patch.object(watch_pr_checks, "poll_once", poll),
            unittest.mock.patch.object(watch_pr_checks.time, "sleep", sleep),
            unittest.mock.patch("sys.stdout", stdout),
            unittest.mock.patch("sys.stderr", io.StringIO()),
        ):
            self.assertEqual(1, watch_pr_checks.main())
        self.assertEqual(1, poll.call_count)
        sleep.assert_not_called()
        payload = json.loads(stdout.getvalue())
        self.assertEqual([{"name": "gate", "runUrl": "https://checks/red"}], payload["failingJobs"])

    def test_scripts_do_not_force_merge(self):
        root = Path(__file__).resolve().parents[2]
        offenders: list[str] = []
        ce_tests = root / ".chaos-engine" / "tests"
        for base in (root / "scripts", root / ".chaos-engine", root / "tests" / "scripts"):
            for path in base.rglob("*"):
                if path.suffix not in {".py", ".md"} or not path.is_file() or path.is_relative_to(ce_tests):
                    continue
                merge = "gh pr " + "merge"
                admin = "--" + "admin"
                for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), start=1):
                    if merge in line and admin in line:
                        offenders.append(f"{path.relative_to(root)}:{number}")
        self.assertEqual([], offenders)
        watcher = (root / "scripts/agents/watch_pr_checks.py").read_text(encoding="utf-8")
        self.assertNotIn("pr merge", watcher)

    def test_resolve_merge_commit_sha_passes_json_and_rejects_empty_or_non_hex(self):
        sha = "a" * 40
        calls = []

        def fake_run(gh_exe, argv, root):
            calls.append(argv)
            return subprocess.CompletedProcess(argv, 0, stdout=sha + "\n", stderr="")

        with unittest.mock.patch.object(watch_pr_checks, "run_gh", side_effect=fake_run):
            resolved = watch_pr_checks.resolve_merge_commit_sha("gh", Path("."), "ShaftHQ/SHAFT_ENGINE", 123)
        self.assertEqual(sha, resolved)
        self.assertIn("--json", calls[0])
        self.assertIn("mergeCommit", calls[0])

        for bad in ("", "null", "abc123", "z" * 40):
            with unittest.mock.patch.object(
                watch_pr_checks,
                "run_gh",
                return_value=subprocess.CompletedProcess(["gh"], 0, stdout=bad, stderr=""),
            ):
                with self.assertRaises(watch_pr_checks.CheckWatchError):
                    watch_pr_checks.resolve_merge_commit_sha("gh", Path("."), "ShaftHQ/SHAFT_ENGINE", 123)




class CodacyRegistrationGraceAndDigestTest(unittest.TestCase):
    def test_build_digest_preserves_codacy_action_required_when_bucket_is_green(self) -> None:
        checks = [
            {"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://example.test/1"},
            {"name": "Codacy Static Code Analysis", "state": "ACTION_REQUIRED", "link": "https://example.test/2"},
        ]
        bucket, failing = watch_pr_checks.classify_checks(
            checks, registration_grace=False, required_status_names=["PR Gate Summary"]
        )
        self.assertEqual("GREEN", bucket)
        digest = watch_pr_checks.build_digest("a" * 40, bucket, checks, failing, now=1700000000.0)
        self.assertEqual("green", digest["state"])
        self.assertEqual(["Codacy Static Code Analysis"], digest["static_analysis_action_required"])

    def test_registration_grace_waits_for_unregistered_codacy_check(self) -> None:
        checks = [{"name": "PR Gate Summary", "state": "SUCCESS", "link": "https://example.test/1"}]
        bucket_grace, _ = watch_pr_checks.classify_checks(
            checks, registration_grace=True, required_status_names=["PR Gate Summary"]
        )
        bucket_after, _ = watch_pr_checks.classify_checks(
            checks, registration_grace=False, required_status_names=["PR Gate Summary"]
        )
        self.assertEqual("PENDING", bucket_grace)
        self.assertEqual("GREEN", bucket_after)


if __name__ == "__main__":
    unittest.main()
