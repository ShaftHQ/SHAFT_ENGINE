import hashlib
import json
import subprocess  # nosec B404 - tests drive the local git binary on fixtures.
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci import validate_agent_setup
from scripts.ci.validate_agent_setup import (
    GENERATED_MEMORY_PATHS,
    KNOWN_SECRET_SCANNER_LANDMINE_FILES,
    PRIVATE_MEMORY_PATHS,
    collect_metrics,
    collect_worktree_metrics,
    format_banner,
    memory_content_hash,
    memory_update_timestamps,
    reduction_percent,
    run_memory_check,
    validate_host_parity,
    validate_memory_integrity,
    validate_memory_setup,
    validate_repository,
)

REPO = Path(__file__).resolve().parents[2]


class ValidateAgentSetupTest(unittest.TestCase):
    def setUp(self):
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary_directory.name)
        self.write(
            ".memory/config.json",
            json.dumps(
                {
                    "version": 5,
                    "project": {"id": "project.shaft-engine", "name": "Shaft Engine"},
                    "memory": {
                        "autoIndex": True,
                        "defaultTokenBudget": 600,
                    },
                }
            ),
        )
        self.write(".memory/events.jsonl", "")
        for name in ("config", "event", "object", "patch", "relation"):
            self.write(f".memory/schema/{name}.schema.json", "{}")
        self.write(".memory/memory/project.md", "# SHAFT Engine\n")
        self.write(".memory/memory/project.json", "{}")
        self.write(".memory/memory/architecture.md", "# Architecture\n")
        self.write(".memory/memory/architecture.json", "{}")
        self.write(
            ".gitignore",
            "\n".join(sorted(GENERATED_MEMORY_PATHS | PRIVATE_MEMORY_PATHS)) + "\n",
        )
        self.write(
            ".codex/config.toml",
            f"""[mcp_servers.shaft-memory]
command = "npx"
args = ["--yes", "--package", "{validate_agent_setup.MEMORY_PACKAGE}", "--", "memory-mcp"]
cwd = ".."
enabled_tools = ["load_memory", "search_memory", "inspect_memory", "remember_memory"]
default_tools_approval_mode = "auto"
startup_timeout_sec = 30
tool_timeout_sec = 60
required = false

[mcp_servers.shaft-memory.tools.remember_memory]
approval_mode = "prompt"
""",
        )

    def tearDown(self):
        self.temporary_directory.cleanup()

    def write(self, relative_path, content):
        path = self.root / relative_path
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")

    def codes(self):
        return {error["code"] for error in validate_memory_setup(self.root)}

    def test_valid_memory_setup_passes(self):
        self.assertEqual(validate_memory_setup(self.root), [])

    def test_rejects_duplicate_or_checkout_bound_mempalace_servers(self):
        self.write(
            ".mcp.json",
            json.dumps({"mcpServers": {
                "chaosengine-mempalace": {
                    "command": "python3",
                    "args": [
                        ".chaos-engine/tool.py", "mempalace-mcp", "--palace",
                        ".chaos-engine-state/mempalace",
                    ],
                },
                "mempalace": {"command": "mempalace-mcp", "args": []},
            }}),
        )
        self.assertIn("mempalace-mcp", self.codes())

    def test_rejects_legacy_codex_mempalace_section(self):
        self.write(
            ".codex/config.toml",
            (self.root / ".codex/config.toml").read_text(encoding="utf-8")
            + '\n[mcp_servers.mempalace]\ncommand = "mempalace-mcp"\nargs = []\n',
        )
        self.assertIn("mempalace-mcp", self.codes())

    def test_rejects_large_default_memory_budget(self):
        config = json.loads((self.root / ".memory/config.json").read_text(encoding="utf-8"))
        config["memory"]["defaultTokenBudget"] = 6000
        self.write(".memory/config.json", json.dumps(config))
        self.assertIn("memory-config", self.codes())

    def test_rejects_broader_mcp_tool_surface(self):
        path = self.root / ".codex/config.toml"
        content = path.read_text(encoding="utf-8").replace(
            '"remember_memory"]', '"remember_memory", "save_memory_patch"]'
        )
        self.write(".codex/config.toml", content)
        self.assertIn("memory-mcp", self.codes())

    def test_current_repository_setup_is_valid_without_external_calls(self):
        repository_root = Path(__file__).resolve().parents[2]
        errors, _ = validate_repository(repository_root, run_external=False)
        self.assertEqual(errors, [])

    def test_current_host_parity_matrix_is_complete(self):
        repository_root = Path(__file__).resolve().parents[2]
        self.assertEqual(validate_host_parity(repository_root), [])

    def test_host_parity_rejects_missing_evidence_and_named_check(self):
        self.write(
            "scripts/ci/agent_harness_parity.json",
            json.dumps(
                {
                    "version": 1,
                    "hosts": ["claude", "codex"],
                    "capabilities": [
                        {
                            "id": "entrypoint",
                            "owner": "missing-owner.md",
                            "claude": ["missing-claude.md"],
                            "codex": ["missing-codex.md"],
                            "check": "tests/scripts/test_validate_agent_setup.py::test_not_real",
                            "mode": "shared",
                        }
                    ],
                }
            ),
        )

        errors = validate_host_parity(self.root)

        self.assertIn("host-parity-path", {error["code"] for error in errors})

    def test_host_parity_reports_malformed_rows_without_crashing(self):
        self.write(
            "scripts/ci/agent_harness_parity.json",
            json.dumps({"version": 1, "hosts": ["claude", "codex"], "capabilities": [{"id": []}, 7]}),
        )

        errors = validate_host_parity(self.root)

        self.assertIn("host-parity-schema", {error["code"] for error in errors})

    def test_host_parity_reports_non_object_document_without_crashing(self):
        self.write("scripts/ci/agent_harness_parity.json", "[]")

        errors = validate_host_parity(self.root)

        self.assertEqual(errors[0]["code"], "host-parity-schema")

    def test_host_parity_requires_named_check_to_run_in_ci(self):
        self.write("owner.md", "owner")
        self.write("host.md", "host")
        self.write("tests/test_parity.py", "class TestParity:\n    def test_real(self):\n        pass\n")
        self.write(".github/workflows/pr-gate.yml", "run: python -m unittest tests.test_other\n")
        self.write(
            "scripts/ci/agent_harness_parity.json",
            json.dumps(
                {
                    "version": 1,
                    "hosts": ["claude", "codex"],
                    "capabilities": [
                        {
                            "id": "entrypoint",
                            "owner": "owner.md",
                            "claude": ["host.md"],
                            "codex": ["host.md"],
                            "check": "tests/test_parity.py::test_real",
                            "mode": "shared",
                        }
                    ],
                }
            ),
        )

        errors = validate_host_parity(self.root)

        self.assertIn("host-parity-ci", {error["code"] for error in errors})

    def test_missing_memory_binary_reports_actionable_error(self):
        with patch("scripts.ci.validate_agent_setup.shutil.which", return_value=None):
            errors = run_memory_check(self.root)
        self.assertEqual(len(errors), 1)
        error = errors[0]
        self.assertEqual(error["code"], "memory-check")
        self.assertEqual(error["path"], "memory")
        self.assertIn("PATH", error["message"])
        self.assertIn("install", error["message"].lower())
        self.assertNotIn("Traceback", error["message"])

    def test_overlong_relation_filename_hints_at_explicit_short_id(self):
        # A real `create_relation` patch left to auto-derive its id from two
        # ~90+ char endpoint ids produces a 222-char basename (issue #4110,
        # reproduced live against the real Memory CLI). The relation's own
        # `id`/`from`/`to` fields carry no length cap (relation.schema.json),
        # and `create_relation` already accepts an explicit custom `id` --
        # so the actionable fix is a short custom id, not a longer/relaxed
        # basename cap (which would reopen the Windows MAX_PATH risk this
        # check exists to catch).
        overlong_name = "gotcha-" + "a" * 160 + "-related-to-fact-" + "b" * 30
        self.write(
            f".memory/relations/{overlong_name}.json",
            json.dumps(
                {
                    "id": f"rel.{overlong_name}",
                    "from": "gotcha." + "a" * 160,
                    "predicate": "related_to",
                    "to": "fact." + "b" * 30,
                    "status": "active",
                    "created_at": "2026-01-01T00:00:00Z",
                    "updated_at": "2026-01-01T00:00:00Z",
                }
            ),
        )
        errors = [
            error
            for error in validate_memory_setup(self.root)
            if error["code"] == "memory-filename-length"
        ]
        self.assertEqual(len(errors), 1)
        self.assertIn("create_relation", errors[0]["message"])
        self.assertIn("explicit", errors[0]["message"])

    def test_rejects_new_memory_file_matching_secret_scanner_landmine(self):
        # The unpatched Aictx Memory CLI's `openai_api_key` rule is
        # `/sk-[A-Za-z0-9_-]{20,}/` with no `\b` anchor before `sk-`, so it
        # matches mid-word inside ordinary hyphenated slugs -- confirmed live
        # (issue #4005) via a from-scratch `npm install @aictx/memory@0.1.55`:
        # `memory check` hard-fails (exit 1) on any canonical file whose text
        # contains a word like "desk-" followed by 20+ word/hyphen characters.
        self.write(
            ".memory/memory/gotchas/new-thing-desk-abcdefghijklmnopqrstuvwxyz.md",
            "desk-abcdefghijklmnopqrstuvwxyz\n",
        )
        self.assertIn("memory-secret-landmine", self.codes())

    def test_known_preexisting_landmine_file_is_grandfathered(self):
        # The two files already committed before this check existed (#4005)
        # must not start failing every build; only NEW occurrences should.
        allowlisted_path = sorted(KNOWN_SECRET_SCANNER_LANDMINE_FILES)[0]
        self.write(allowlisted_path, "desk-abcdefghijklmnopqrstuvwxyz\n")
        self.assertNotIn("memory-secret-landmine", self.codes())

    def git(self, *arguments):
        return subprocess.run(  # nosec B603 B607 - fixed git commands on a temp fixture.
            ["git", "-c", "core.longpaths=true", *arguments],
            cwd=self.root,
            capture_output=True,
            text=True,
            check=False,
        )

    def test_worktree_metrics_report_uncommitted_work(self):
        # Issue #4437: uncommitted work rotted in worktrees because nothing an
        # agent runs ever mentioned it.
        self.git("init", "-q", "-b", "main", ".")
        self.git("config", "user.email", "harness@example.invalid")
        self.git("config", "user.name", "Harness")
        self.write("notes.md", "committed\n")
        self.git("add", "notes.md")
        self.git("commit", "-qm", "initial")
        self.write("notes.md", "uncommitted edit\n")

        metrics = collect_worktree_metrics(self.root, run_external=False)

        advisories = metrics["worktree_advisories"]
        self.assertEqual(len(advisories), 1)
        self.assertIn("uncommitted", advisories[0])
        self.assertIn(
            "py -3 scripts/ci/worktree_hygiene.py --check-pull-requests",
            advisories[0],
        )
        self.assertEqual(metrics["worktrees"][0]["state"], "uncommitted")

    def test_setup_advisories_skip_unrelated_remote_orphans(self):
        report = [
            {
                "path": str(self.root),
                "branch": "topic",
                "state": "uncommitted",
                "is_remote_only": False,
                "uncommitted_files": 1,
                "open_pull_requests": None,
                "scan_truncated": False,
            },
            {
                "path": "origin/old-topic",
                "branch": "old-topic",
                "state": "orphaned",
                "is_remote_only": True,
                "age_days": 9,
                "open_pull_requests": None,
                "upstream": "origin/main",
                "scan_truncated": False,
            },
        ]
        with patch(
            "scripts.ci.validate_agent_setup.collect_worktree_report",
            return_value=report,
        ):
            metrics = collect_worktree_metrics(self.root, run_external=False)
        advisories = metrics["worktree_advisories"]
        self.assertEqual(1, len(advisories))
        self.assertIn("uncommitted", advisories[0])
        self.assertNotIn("branch-orphaned", "\n".join(advisories))

    def test_worktree_metrics_are_empty_outside_a_repository(self):
        metrics = collect_worktree_metrics(self.root, run_external=False)
        self.assertEqual(metrics["worktrees"], [])
        self.assertEqual(metrics["worktree_advisories"], [])

    def test_validator_carries_the_worktree_report_without_gating_on_it(self):
        # The report must ride along with --skip-external, the invocation
        # AGENTS.md prescribes -- and must never fail it, because concurrent
        # sessions legitimately hold dirty worktrees of their own.
        repository_root = Path(__file__).resolve().parents[2]
        errors, metrics = validate_repository(repository_root, run_external=False)
        self.assertIn("worktrees", metrics)
        self.assertIn("worktree_advisories", metrics)
        self.assertNotIn("worktree", {error["code"] for error in errors})

    def metrics_for_budget(self, **budget_overrides):
        """Collect metrics against a fixture budget instead of the real one.

        Both reduction cases used to be asserted against the repository's own
        budget, guarded by `assertNotIn("reduction_baseline_bytes", budget)` --
        which made a reversible configuration choice fail a test named for
        something else (#4466). Whether a baseline is configured is #4458's
        call and may be revisited; how the metric reports each case is this
        test's subject, and a fixture budget covers both branches without an
        opinion on which one the repository picks.
        """
        budget = {
            "total_guidance_globs": ["AGENTS.md"],
            "host_contexts": {},
            "host_skill_metadata_globs": {},
        }
        budget.update(budget_overrides)
        self.write("scripts/ci/agent_guidance_budget.json", json.dumps(budget))
        self.write("AGENTS.md", "x" * 1_000)
        return collect_metrics(self.root)

    def test_metrics_keep_legacy_body_character_semantics(self):
        self.metrics_for_budget(host_contexts={"codex": ["AGENTS.md"]})
        self.write("AGENTS.md", "é")
        metrics = collect_metrics(self.root)
        self.assertEqual(metrics["always_loaded_body_chars"]["codex"], 1)
        self.assertEqual(metrics["always_loaded_body_bytes"]["codex"], 2)

    def test_unconfigured_reduction_is_reported_as_absent_not_as_zero_percent(self):
        # #3745 retired the global reduction floor on purpose, so the
        # percentage branch never runs while no baseline is configured.
        # Emitting the literal 0 anyway published a non-measurement in the
        # units of a measurement: the banner read "0% reduction", which an
        # agent cannot distinguish from "measured, and nothing was reduced" --
        # the worse of the two readings.
        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["guidance_bytes"], 1_000)
        self.assertIsNone(metrics["guidance_reduction_percent"])

    def test_configured_baseline_reports_a_real_reduction_end_to_end(self):
        # The absent case must not be bought by breaking the measured one, and
        # the measured one was only ever covered by direct calls to
        # reduction_percent. Configure a baseline on the fixture and the whole
        # collection path reports a real figure.
        metrics = self.metrics_for_budget(reduction_baseline_bytes=2_000)
        self.assertEqual(metrics["guidance_reduction_percent"], 50.0)

    def test_configured_baseline_still_reports_a_real_reduction(self):
        # The absent case must not be bought by breaking the measured one: with
        # a baseline configured the percentage is computed exactly as before.
        self.assertEqual(reduction_percent(75_000, 150_000), 50.0)
        self.assertEqual(reduction_percent(150_000, 150_000), 0.0)
        self.assertIsNone(reduction_percent(129_090, 0))
        self.assertIsNone(reduction_percent(129_090, None))

    def test_banner_omits_the_reduction_clause_when_nothing_measured_it(self):
        banner = format_banner(
            {
                "guidance_bytes": 129_090,
                "guidance_bytes_untracked": 0,
                "guidance_reduction_percent": None,
                "memory_objects": 336,
                "memory_objects_untracked": 0,
            }
        )
        self.assertEqual(banner, "Agent setup is valid: 129090 guidance bytes, 336 memory objects.")
        measured = format_banner(
            {
                "guidance_bytes": 75_000,
                "guidance_bytes_untracked": 0,
                "guidance_reduction_percent": 50.0,
                "memory_objects": 336,
                "memory_objects_untracked": 0,
            }
        )
        self.assertIn("50.0% reduction", measured)

    def init_repository(self):
        """Make the fixture a real repository so the count can consult git."""
        self.git("init", "-q", "-b", "main", ".")
        self.git("config", "user.email", "harness@example.invalid")
        self.git("config", "user.name", "Harness")

    GUIDANCE_FIXTURE_GLOBS = ["AGENTS.md", "docs/*.md"]

    def committed_guidance_fixture(self) -> dict:
        """Commit the fixture and return its metrics, so later deltas are real."""
        self.init_repository()
        self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        return self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)

    def test_an_untracked_guidance_file_does_not_move_the_reported_byte_count(self):
        # #4509: `guidance_bytes` summed `expand_globs`, a filesystem walk with
        # no git view, so a guidance file that was never `git add`ed weighed
        # exactly as much as a committed one -- the same defect #4495 reported
        # for the object count beside it in the same banner line, and the one
        # #4507 fixed there.
        #
        # Not theoretical, and arguably the commonest sequence there is:
        # `active_guidance_globs` includes `.agents/skills/*/SKILL.md` and
        # `.claude/agents/*.md`, so authoring a new skill or role adapter and
        # running the validator to see whether it fits the budget happens
        # before the `git add`, every time.
        baseline = self.committed_guidance_fixture()
        self.assertEqual(baseline["guidance_bytes"], 1_000)

        self.write("docs/never-added.md", "z" * 291)

        metrics = self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.assertEqual(metrics["guidance_bytes"], 1_000)
        self.assertEqual(metrics["guidance_bytes_untracked"], 291)
        # The bytes are disclosed, not discarded. Dropping them silently would
        # answer the honesty complaint by hiding the one figure an author
        # authoring a new skill is running this command to see.
        self.assertIn("(+291 untracked)", format_banner(metrics))

    def test_a_committed_guidance_file_does_move_the_reported_byte_count(self):
        # The negative half: fixing the untracked case must not be bought by
        # making the figure blind to real work.
        baseline = self.committed_guidance_fixture()

        self.write("docs/added.md", "z" * 291)
        self.git("add", ".")
        self.git("commit", "-qm", "add guidance")

        metrics = self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.assertEqual(metrics["guidance_bytes"], baseline["guidance_bytes"] + 291)
        self.assertEqual(metrics["guidance_bytes_untracked"], 0)
        self.assertNotIn("untracked", format_banner(metrics))

    def test_a_staged_guidance_file_is_not_yet_landed(self):
        # "Has this landed" is a question about HEAD and nothing else, which is
        # the distinction `memory_object_counts` already draws. Staging is not
        # landing, and a figure that counted the index would be quotable as a
        # claim about `main` while describing something no one else can see.
        baseline = self.committed_guidance_fixture()

        self.write("docs/staged.md", "z" * 291)
        self.git("add", "docs/staged.md")

        metrics = self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.assertEqual(metrics["guidance_bytes"], baseline["guidance_bytes"])
        self.assertEqual(metrics["guidance_bytes_untracked"], 291)

    def test_an_ignored_guidance_file_weighs_nothing_either_way(self):
        # `--exclude-standard` is what makes the untracked figure mean
        # "present and nobody is hiding it". An ignored file is not part of the
        # surface at all, so it belongs in neither half -- reporting it as
        # untracked would ask an author to commit a file the repository has
        # already decided not to keep.
        baseline = self.committed_guidance_fixture()

        self.write(".gitignore", (self.root / ".gitignore").read_text(encoding="utf-8")
                   + "docs/ignored.md\n")
        self.write("docs/ignored.md", "z" * 291)

        metrics = self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.assertEqual(metrics["guidance_bytes"], baseline["guidance_bytes"])
        self.assertEqual(metrics["guidance_bytes_untracked"], 0)

    def test_when_git_cannot_answer_the_byte_figure_is_labelled_not_quoted_silently(self):
        # Same three states the object count has, for the same reason: a figure
        # git could not verify must not print in the wording reserved for one
        # it could. The fallback is the pre-fix filesystem sum, and the label is
        # what stops it being quoted as a measurement of `main`.
        self.init_repository()  # no commit: HEAD is unborn, `ls-tree HEAD` fails
        self.write("docs/never-committed.md", "z" * 291)

        metrics = self.metrics_for_budget(total_guidance_globs=self.GUIDANCE_FIXTURE_GLOBS)
        self.assertIsNone(metrics["guidance_bytes_untracked"])
        banner = format_banner(metrics)
        self.assertIn("unverified", banner)
        self.assertNotRegex(banner, r"^Agent setup is valid: \d+ guidance bytes,")
        # And the fallback's arithmetic stays bound. Asserting only the label
        # would leave `return 0, None` green, which is how the same test for
        # the object count was killed during #4507's review.
        self.assertEqual(metrics["guidance_bytes"], 1_291)

    def test_an_untracked_memory_object_does_not_move_the_reported_count(self):
        # #4495: the count was `memory_root.rglob("*.json")` -- a filesystem
        # walk that never consults git, so an object present but never `git
        # add`ed was counted exactly like a committed one. This banner is what
        # agents are told to quote as proof of their change, so the one
        # artefact the harness treats as proof-of-work was satisfiable by work
        # that was never committed. It landed for real the day it was filed,
        # when a delegate's `memory remember` wrote into the wrong tree
        # (#4505) and the higher number was then reasoned about as `main`.
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        tracked = self.metrics_for_budget()["memory_objects"]

        self.write(".memory/memory/gotchas/never-added.json", "{}")
        self.write(".memory/memory/gotchas/never-added.md", "body\n")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], tracked)
        self.assertEqual(metrics["memory_objects_untracked"], 1)

    def test_untracked_non_private_memory_objects_fail_validation(self):
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        self.assertEqual(validate_memory_setup(self.root), [])

        self.write(".memory/memory/gotchas/never-added.json", "{}")
        self.assertIn("memory-untracked", self.codes())

    def test_private_memory_is_ignored_and_does_not_fail_validation(self):
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        self.write(".memory/private/local-note.json", '{"note":"machine local"}')
        self.assertEqual(validate_memory_setup(self.root), [])
        self.assertEqual(self.metrics_for_budget()["memory_objects_untracked"], 0)

    def test_a_committed_memory_object_does_move_the_reported_count(self):
        # The negative half: fixing the untracked case must not be bought by
        # making the count blind to real work.
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        tracked = self.metrics_for_budget()["memory_objects"]

        self.write(".memory/memory/gotchas/really-added.json", "{}")
        self.git("add", ".memory/memory/gotchas/really-added.json")
        self.git("commit", "-qm", "add object")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], tracked + 1)
        self.assertEqual(metrics["memory_objects_untracked"], 0)

    def test_the_count_is_json_objects_and_not_every_file_in_the_store(self):
        # Every other assertion here is RELATIVE -- `tracked`, `tracked + 1` --
        # computed by the same code on both sides, so a change to what a
        # "memory object" IS cancels out. Dropping the `.json` filter made the
        # live banner read `678 memory objects` instead of 339, because the
        # store holds one `.md` beside every `.json`, and the whole suite
        # stayed green. The one number #4495 exists to make trustworthy could
        # double silently. This pins the units absolutely.
        self.init_repository()
        self.write(".memory/memory/gotchas/one.json", "{}")
        self.write(".memory/memory/gotchas/one.md", "body\n")
        self.write(".memory/memory/gotchas/two.json", "{}")
        self.write(".memory/memory/gotchas/two.md", "body\n")
        self.git("add", ".")
        self.git("commit", "-qm", "initial")

        memory_root = self.root / ".memory/memory"
        json_files = len(list(memory_root.rglob("*.json")))
        every_file = len([path for path in memory_root.rglob("*") if path.is_file()])
        self.assertGreater(every_file, json_files)  # the fixture can tell them apart

        self.assertEqual(self.metrics_for_budget()["memory_objects"], json_files)

    def test_a_non_ascii_object_is_still_counted(self):
        # `core.quotepath` is on by default, so git renders a non-ASCII path as
        # a quoted C-style string: ".memory/.../caf\303\251.json" -- trailing
        # quote and all. Matching on `.endswith(".json")` therefore dropped it
        # from BOTH the landed and the present sets, so a committed object
        # vanished from the count and an uncommitted one was reported as
        # neither landed nor untracked. That is strictly worse than the
        # filesystem walk this replaced, which counted it correctly.
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        tracked = self.metrics_for_budget()["memory_objects"]

        self.write(".memory/memory/gotchas/café-naïve.json", "{}")
        self.git("add", "--", ".memory/memory/gotchas/café-naïve.json")
        self.git("commit", "-qm", "non-ascii object")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], tracked + 1)
        self.assertEqual(metrics["memory_objects_untracked"], 0)

    def test_a_non_ascii_object_left_uncommitted_is_reported_as_untracked(self):
        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        tracked = self.metrics_for_budget()["memory_objects"]

        self.write(".memory/memory/gotchas/café-naïve.json", "{}")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], tracked)
        self.assertEqual(metrics["memory_objects_untracked"], 1)

    def test_when_git_cannot_answer_the_count_is_labelled_not_quoted_silently(self):
        # The fallback returned the pre-fix `rglob` walk, and because the
        # untracked figure was None the banner printed no label at all -- a
        # count indistinguishable from a git-verified one, which is exactly the
        # hole #4495 reports. It fires on an unborn HEAD (a repository with no
        # commits yet), with no git on PATH, and on an exported archive with no
        # `.git` at all.
        self.init_repository()  # no commit: HEAD is unborn, `ls-tree HEAD` fails
        self.write(".memory/memory/gotchas/never-committed.json", "{}")

        metrics = self.metrics_for_budget()
        self.assertIsNone(metrics["memory_objects_untracked"])
        banner = format_banner(metrics)
        self.assertIn("unverified", banner)
        self.assertNotRegex(banner, r"\d+ memory objects\.")
        # The count itself must still be the honest worktree figure. Asserting
        # only the label would leave the fallback's arithmetic unbound -- the
        # review of #4507 killed an earlier version of this test by replacing
        # the whole fallback with `return 0, None` and watching it stay green.
        on_disk = len(list((self.root / ".memory/memory").rglob("*.json")))
        self.assertEqual(metrics["memory_objects"], on_disk)
        self.assertGreater(on_disk, 0)

    def test_a_store_missing_from_the_worktree_still_reports_what_git_holds(self):
        # Two earlier attempts at this case each put a false statement in the
        # banner. `(0, None)` said "unverified: git could not answer" when git
        # was never asked. `(0, 0)` said "zero, verified" for a tree where git
        # could still see committed objects -- the bare, quotable wording, for
        # the exact discrepancy #4495 exists to expose. Both returned BEFORE
        # either query, which is what made them wrong.
        #
        # The earlier test could not catch it: its fixture never called
        # `init_repository`, so nothing was in HEAD there either. It pinned the
        # empty-repository case and passed while the real one was broken. The
        # committed objects here are the whole point.
        #
        # Not hypothetical: R9 in the guard exists because plain `git worktree
        # add` aborts part-way through checking out over-long `.memory/**`
        # paths (#4126), leaving precisely this state.
        import shutil as _shutil

        self.init_repository()
        self.write(".memory/memory/gotchas/committed.json", "{}")
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        landed = self.metrics_for_budget()["memory_objects"]
        self.assertGreater(landed, 0)

        _shutil.rmtree(self.root / ".memory/memory")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], landed)
        self.assertEqual(metrics["memory_objects_untracked"], 0)

    def test_an_empty_repository_with_no_store_reports_a_plain_zero(self):
        # The case the previous test used to cover, kept because it is the one
        # where zero really is the whole truth.
        import shutil as _shutil

        self.init_repository()
        self.git("add", ".")
        self.git("commit", "-qm", "initial")
        _shutil.rmtree(self.root / ".memory/memory")
        self.git("add", "-A")
        self.git("commit", "-qm", "drop the store")

        metrics = self.metrics_for_budget()
        self.assertEqual(metrics["memory_objects"], 0)
        self.assertEqual(metrics["memory_objects_untracked"], 0)
        self.assertNotIn("unverified", format_banner(metrics))

    def test_the_banner_refuses_to_render_without_the_untracked_figure(self):
        # Keyed on presence, a caller that simply omitted the field got the
        # bare, quotable wording by default -- the one outcome the labelling
        # exists to prevent. Omission must be loud rather than silently
        # optimistic.
        #
        # One case per field. A single dict missing both is satisfied by
        # whichever the code happens to read first, which would have left the
        # object count's guard unpinned the moment the byte figure gained one.
        complete = {
            "guidance_bytes": 129_090,
            "guidance_bytes_untracked": 0,
            "guidance_reduction_percent": None,
            "memory_objects": 338,
            "memory_objects_untracked": 0,
        }
        for omitted in ("guidance_bytes_untracked", "memory_objects_untracked"):
            with self.subTest(omitted=omitted):
                partial = {k: v for k, v in complete.items() if k != omitted}
                with self.assertRaises(KeyError):
                    format_banner(partial)

    def test_banner_labels_untracked_objects_so_the_figure_cannot_be_misquoted(self):
        # `339 memory objects` is quotable as a claim about main. `338 memory
        # objects (1 untracked)` is not, which is the whole point of #4495.
        self.assertEqual(
            format_banner(
                {
                    "guidance_bytes": 129_090,
                    "guidance_bytes_untracked": 0,
                    "guidance_reduction_percent": None,
                    "memory_objects": 338,
                    "memory_objects_untracked": 1,
                }
            ),
            "Agent setup is valid: 129090 guidance bytes, 338 memory objects (1 untracked).",
        )
        self.assertEqual(
            format_banner(
                {
                    "guidance_bytes": 129_090,
                    "guidance_bytes_untracked": 0,
                    "guidance_reduction_percent": None,
                    "memory_objects": 338,
                    "memory_objects_untracked": 0,
                }
            ),
            "Agent setup is valid: 129090 guidance bytes, 338 memory objects.",
        )
        # The byte figure's three states, rendered the same way as the count's.
        self.assertEqual(
            format_banner(
                {
                    "guidance_bytes": 129_090,
                    "guidance_bytes_untracked": 291,
                    "guidance_reduction_percent": None,
                    "memory_objects": 338,
                    "memory_objects_untracked": 0,
                }
            ),
            "Agent setup is valid: 129090 guidance bytes (+291 untracked), 338 memory objects.",
        )
        self.assertEqual(
            format_banner(
                {
                    "guidance_bytes": 129_090,
                    "guidance_bytes_untracked": None,
                    "guidance_reduction_percent": None,
                    "memory_objects": 338,
                    "memory_objects_untracked": 0,
                }
            ),
            "Agent setup is valid: 129090 guidance bytes"
            " (unverified: git could not answer), 338 memory objects.",
        )

    def test_overlong_non_relation_filename_still_caught_without_relation_hint(self):
        # Negative test: relaxing the relation-file message must not open a
        # hole for genuinely over-long non-relation memory objects, which
        # have no analogous explicit-id override and must still be shortened.
        overlong_name = "gotcha-" + "c" * 170
        self.write(f".memory/memory/gotchas/{overlong_name}.md", "body")
        errors = [
            error
            for error in validate_memory_setup(self.root)
            if error["code"] == "memory-filename-length"
        ]
        self.assertEqual(len(errors), 1)
        self.assertNotIn("create_relation", errors[0]["message"])
        self.assertIn("shorten the object", errors[0]["message"])

    def _commit_lean_sentence_repo(self, *, delete_only_copy: bool) -> str:
        """Lean implement paths at origin/main. Optionally delete the only copy at HEAD."""
        sentence = "Zed unique sentence loss fixture marker 7886."
        only = ".github/copilot-instructions.md"
        self.git("init", "-q", "-b", "main", ".")
        self.git("config", "user.email", "harness@example.invalid")
        self.git("config", "user.name", "Harness")
        budget = {
            "lean_chain": {
                "implement_max_bytes": 16384,
                "common": ["AGENTS.md"],
                "profile": "shaft-skills/ce-pack/entrypoint.md",
                "orchestrate": ["chaos-engine/skills/kanban/SKILL.md"],
                "on_trigger": ["chaos-engine/skills/self-improve/SKILL.md"],
                "hosts": {
                    "copilot": ["AGENTS.md", only],
                },
            }
        }
        self.write("scripts/ci/agent_guidance_budget.json", json.dumps(budget))
        self.write("README.md", "landing\n")
        filler = "Shared filler stays.\n"
        self.write("AGENTS.md", filler)
        self.write("shaft-skills/ce-pack/entrypoint.md", filler)
        self.write(only, f"{filler}\n{sentence}\n")
        added = self.git("add", "-A")
        self.assertEqual(0, added.returncode, added.stderr)
        committed = self.git("commit", "-qm", "base")
        self.assertEqual(0, committed.returncode, committed.stderr)
        pinned = self.git("update-ref", "refs/remotes/origin/main", "HEAD")
        self.assertEqual(0, pinned.returncode, pinned.stderr)
        if delete_only_copy:
            self.write(only, filler)
            restaged = self.git("add", "-A")
            self.assertEqual(0, restaged.returncode, restaged.stderr)
            dropped = self.git("commit", "-qm", "drop unique sentence")
            self.assertEqual(0, dropped.returncode, dropped.stderr)
        return only

    def test_validate_repository_quotes_a_unique_sentence_loss(self):
        sentence = "Zed unique sentence loss fixture marker 7886."
        only = self._commit_lean_sentence_repo(delete_only_copy=True)
        errors, _metrics = validate_repository(self.root, run_external=False)
        matches = [
            error
            for error in errors
            if error["path"] == only
            and "unique sentence lost from the lean implement path:" in error["message"]
            and sentence in error["message"]
        ]
        self.assertTrue(matches, errors)
        self.assertFalse(
            any(error["path"] == "not-a-real-path" and sentence in error["message"] for error in errors)
        )

    def test_validate_repository_no_unique_sentence_loss_when_before_equals_after(self):
        self._commit_lean_sentence_repo(delete_only_copy=False)
        errors, _metrics = validate_repository(self.root, run_external=False)
        self.assertFalse(
            any(
                "unique sentence lost from the lean implement path:" in error["message"]
                for error in errors
            ),
            errors,
        )

    def test_unique_sentence_loss_exempts_retired_reflection_checkpoints_sentence(self):
        retired = "Reflection (`.chaos-engine/references/reflection-checkpoints.md`) applies unchanged."
        before = {"shaft-skills/ce-pack/entrypoint.md": f"First sentence.\n{retired}\n"}
        after = {
            "shaft-skills/ce-pack/entrypoint.md": (
                "First sentence.\n"
                "Reflection (`.chaos-engine/references/harness-learn.md#reflection-checkpoints`) applies unchanged.\n"
            )
        }
        self.assertEqual(validate_agent_setup.unique_sentence_loss(before, after), [])


class MemoryIntegrityTest(unittest.TestCase):
    """Pin the two store signals that were recorded but never enforced.

    #4460: a hand-edited body leaves `content_hash` stale, and `memory check`
    reports that as a *warning* with exit code 0, so `run_memory_check` sees
    success and nothing fails. #4465: correcting an object bumps `updated_at`
    with no `memory.updated` event, so the audit trail says "created, never
    touched" while the sidecar claims an update.

    Both are checked in-process rather than by escalating the CLI's warning
    text: these must run under `--skip-external`, which is the command
    AGENTS.md prescribes for memory work and the one CI runs without the
    pinned CLI on PATH.
    """

    def setUp(self):
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary_directory.name)
        self.events = []

    def tearDown(self):
        self.temporary_directory.cleanup()

    def expected_hash(self, sidecar, body):
        """Independently recompute the recipe, as an oracle for production's.

        Deliberately not the shipped helper: two implementations that must
        agree catch a change to either, where a shared one would hide it.
        """
        payload = {k: v for k, v in sidecar.items() if k != "content_hash"}
        canonical = json.dumps(
            payload, sort_keys=True, separators=(",", ":"), ensure_ascii=False
        )
        blob = canonical + "\n" + body.replace("\r\n", "\n")
        return "sha256:" + hashlib.sha256(blob.encode("utf-8")).hexdigest()

    def write_object(
        self, name, body, *, created, updated=None, hash_body=None, scope=None, evidence=None
    ):
        """Write one hash-correct object; `hash_body` fakes a pre-edit body."""
        relative_body = f"memory/gotchas/{name}.md"
        sidecar = {
            "body_path": relative_body,
            "created_at": created,
            "id": f"gotcha.{name}",
            "scope": scope
            if scope is not None
            else {"kind": "project", "project": "project.shaft-engine"},
            "status": "active",
            "title": name,
            "type": "gotcha",
            "updated_at": updated or created,
        }
        if evidence is not None:
            sidecar["evidence"] = evidence
        sidecar["content_hash"] = self.expected_hash(
            sidecar, hash_body if hash_body is not None else body
        )
        directory = self.root / ".memory/memory/gotchas"
        directory.mkdir(parents=True, exist_ok=True)
        # Exact bytes: write_text would translate "\n" to "\r\n" on Windows
        # and the CRLF case would stop testing what it says it tests.
        (directory / f"{name}.md").write_bytes(body.encode("utf-8"))
        (directory / f"{name}.json").write_text(
            json.dumps(sidecar, indent=2), encoding="utf-8"
        )
        return sidecar

    def test_blank_events_jsonl_lines_are_skipped(self):
        events_path = self.root / ".memory/events.jsonl"
        events_path.parent.mkdir(parents=True, exist_ok=True)
        events_path.write_text(
            '{"actor":"agent","event":"memory.updated","id":"gotcha.sample","timestamp":"t1"}\n'
            "\n"
            '{"actor":"agent","event":"memory.updated","id":"gotcha.sample","timestamp":"t2"}\n',
            encoding="utf-8",
        )
        stamps = memory_update_timestamps(self.root)
        self.assertEqual({"gotcha.sample": {"t1", "t2"}}, stamps)

    def test_tracked_events_jsonl_has_no_blank_lines(self):
        events = (REPO / ".memory/events.jsonl").read_text(encoding="utf-8")
        blanks = [index for index, line in enumerate(events.splitlines(), 1) if not line.strip()]
        self.assertEqual([], blanks, f"blank events.jsonl lines: {blanks}")

    def write_events(self, *events):
        path = self.root / ".memory/events.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(
            "".join(json.dumps(event) + "\n" for event in events), encoding="utf-8"
        )

    def codes(self):
        if not (self.root / ".memory/events.jsonl").is_file():
            self.write_events()
        return [error["code"] for error in validate_memory_integrity(self.root)]

    def test_project_scoped_object_with_task_set_fails_the_gate(self):
        # #5156: restoring scope.task on a project-scoped object used to pass
        # --skip-external while search_memory fail-closed with ObjectScopeInvalid.
        self.write_object(
            "taskset",
            "A project-scoped body that should not carry a task.",
            created="2026-08-01T10:00:00+03:00",
            scope={
                "kind": "project",
                "project": "project.shaft-engine",
                "branch": None,
                "task": "5090",
            },
        )
        self.assertEqual(self.codes(), ["memory-project-scope"])

    def test_project_scoped_object_with_branch_set_fails_the_gate(self):
        self.write_object(
            "branchset",
            "A project-scoped body that should not carry a branch.",
            created="2026-08-01T10:00:00+03:00",
            scope={
                "kind": "project",
                "project": "project.shaft-engine",
                "branch": "ChaosEngine/memory-project-scope-task-guard-5156",
                "task": None,
            },
        )
        self.assertEqual(self.codes(), ["memory-project-scope"])

    def test_a_body_edited_without_its_hash_fails_the_gate(self):
        # The #4460 flow: the body on disk is the corrected text, the hash
        # still describes the text it replaced.
        self.write_object(
            "drifted",
            "Corrected body after a hand edit.",
            created="2026-08-01T10:00:00+03:00",
            hash_body="The original body.",
        )
        self.assertEqual(self.codes(), ["memory-content-hash"])

    def test_an_object_whose_body_matches_its_hash_passes(self):
        self.write_object(
            "clean", "A body nobody edited.", created="2026-08-01T10:00:00+03:00"
        )
        self.assertEqual(self.codes(), [])

    def test_a_crlf_checkout_does_not_redden_the_gate(self):
        # End-to-end: `core.autocrlf=true` gives every .md file CRLF endings
        # in the working tree, so getting this wrong would flag all 337
        # objects on every Windows clone.
        self.write_object(
            "crlf",
            "First line.\r\nSecond line.\r\n",
            created="2026-08-01T10:00:00+03:00",
            hash_body="First line.\nSecond line.\n",
        )
        self.assertEqual(self.codes(), [])

    def test_the_hash_recipe_normalizes_line_endings_itself(self):
        # The test above passes even with the normalization deleted, because
        # read_text applies universal newlines first -- so it pins the
        # outcome, not the recipe. This pins the recipe, keeping the
        # normalization honest for any caller that does not read through
        # text mode.
        sidecar = {
            "content_hash": "sha256:" + "0" * 64,
            "id": "gotcha.endings",
            "title": "endings",
        }
        self.assertEqual(
            memory_content_hash(sidecar, "First line.\r\nSecond line.\r\n"),
            memory_content_hash(sidecar, "First line.\nSecond line.\n"),
        )

    def test_updated_at_bumped_without_an_event_fails_the_gate(self):
        # The #4465 flow: PR #4461 bumped four objects to a synthetic
        # timestamp and appended nothing to the log.
        self.write_object(
            "bumped",
            "A reconciled body.",
            created="2026-07-17T13:14:04+03:00",
            updated="2026-08-04T10:00:00+03:00",
        )
        self.assertEqual(self.codes(), ["memory-update-event"])

    def test_updated_at_bumped_with_a_matching_event_passes(self):
        self.write_object(
            "recorded",
            "A reconciled body.",
            created="2026-07-17T13:14:04+03:00",
            updated="2026-08-04T10:00:00+03:00",
        )
        self.write_events(
            {
                "actor": "agent",
                "event": "memory.updated",
                "id": "gotcha.recorded",
                "timestamp": "2026-08-04T10:00:00+03:00",
            }
        )
        self.assertEqual(self.codes(), [])

    def test_marked_stale_and_superseded_also_satisfy_the_requirement(self):
        # The store's vocabulary carries 5 marked_stale and 2 superseded
        # events; those record an update just as memory.updated does, so
        # requiring the one spelling would flag seven honest objects.
        for name, event in (
            ("stale", "memory.marked_stale"),
            ("replaced", "memory.superseded"),
        ):
            self.write_object(
                name,
                "body",
                created="2026-07-17T13:14:04+03:00",
                updated="2026-08-04T10:00:00+03:00",
            )
        self.write_events(
            {
                "actor": "agent",
                "event": "memory.marked_stale",
                "id": "gotcha.stale",
                "timestamp": "2026-08-04T10:00:00+03:00",
            },
            {
                "actor": "agent",
                "event": "memory.superseded",
                "id": "gotcha.replaced",
                "timestamp": "2026-08-04T10:00:00+03:00",
            },
        )
        self.assertEqual(self.codes(), [])

    def test_an_event_predating_the_bump_does_not_satisfy_the_requirement(self):
        # An earlier edit's event must not launder a later silent one. All
        # 245 evented objects in the live store match their `updated_at`
        # exactly, so requiring the exact stamp costs nothing and closes
        # this hole.
        self.write_object(
            "restamped",
            "body",
            created="2026-07-17T13:14:04+03:00",
            updated="2026-08-04T10:00:00+03:00",
        )
        self.write_events(
            {
                "actor": "agent",
                "event": "memory.updated",
                "id": "gotcha.restamped",
                "timestamp": "2026-07-20T09:00:00+03:00",
            }
        )
        self.assertEqual(self.codes(), ["memory-update-event"])

    def test_a_created_event_does_not_count_as_an_update(self):
        self.write_object(
            "onlycreated",
            "body",
            created="2026-07-17T13:14:04+03:00",
            updated="2026-08-04T10:00:00+03:00",
        )
        self.write_events(
            {
                "actor": "agent",
                "event": "memory.created",
                "id": "gotcha.onlycreated",
                "timestamp": "2026-08-04T10:00:00+03:00",
            }
        )
        self.assertEqual(self.codes(), ["memory-update-event"])

    def test_a_sidecar_pointing_at_a_missing_body_is_reported(self):
        sidecar = self.write_object(
            "orphan", "body", created="2026-08-01T10:00:00+03:00"
        )
        (self.root / ".memory" / sidecar["body_path"]).unlink()
        self.assertEqual(self.codes(), ["memory-body-missing"])

    def test_evidence_kind_outside_the_memory_schema_fails_the_gate(self):
        # #6234: `kind: "issue"` passed --skip-external while `memory status` failed
        # with MemorySchemaValidationFailed on the same object.
        self.write_object(
            "issuekind",
            "An object citing an issue with a kind the CLI rejects.",
            created="2026-08-01T10:00:00+03:00",
            evidence=[{"id": "6133", "kind": "issue"}],
        )
        self.assertEqual(self.codes(), ["memory-evidence-kind"])

    def test_evidence_kinds_the_memory_schema_allows_pass(self):
        self.write_object(
            "taskkind",
            "An object citing an issue URL as a task.",
            created="2026-08-01T10:00:00+03:00",
            evidence=[{"id": "https://github.com/o/n/issues/1", "kind": "task"}],
        )
        self.assertEqual(self.codes(), [])

    def test_the_live_store_satisfies_both_invariants(self):
        # The recipe's real proof: every stored hash was written by the
        # TypeScript CLI, so agreeing with all of them is an independent
        # cross-check that no synthetic fixture can provide.
        repository_root = Path(__file__).resolve().parents[2]
        self.assertEqual(validate_memory_integrity(repository_root), [])

    def test_validate_repository_actually_runs_the_integrity_checks(self):
        # Guards the wiring, not the logic: a check nobody calls is not a gate.
        repository_root = Path(__file__).resolve().parents[2]
        sentinel = [{"code": "sentinel", "path": "p", "message": "m"}]
        with patch(
            "scripts.ci.validate_agent_setup.validate_memory_integrity",
            return_value=sentinel,
        ):
            errors, _ = validate_repository(repository_root, run_external=False)
        self.assertIn("sentinel", {error["code"] for error in errors})


if __name__ == "__main__":
    unittest.main()


class HarnessReachabilityGateTest(unittest.TestCase):
    """#4531 gap 2: the local command must fail on an orphaned harness.

    The walk existed and CI ran it; `validate_agent_setup.py` did not, so the
    check `AGENTS.md` tells agents to run exited 0 while the harness was
    unreachable. That is the verification-gap shape -- a check whose pass is
    independent of the thing it verifies -- and it matters more here than
    usual because the requirement is any agent on any machine.

    Asserted against a synthetic tree rather than the live repository, which
    is green and would prove nothing either way.
    """

    def build(self, root: Path, *, linked: bool) -> None:
        skills = root / ".agents/skills/act-as-mohab/references"
        skills.mkdir(parents=True)
        link = "[roles](references/roles.md)\n" if linked else ""
        (root / ".agents/skills/act-as-mohab/SKILL.md").write_text(
            f"# Entry\n\n{link}", encoding="utf-8"
        )
        (skills / "roles.md").write_text("# Roles\n", encoding="utf-8")
        (root / "scripts/ci").mkdir(parents=True)
        (root / "scripts/ci/agent_guidance_budget.json").write_text(
            json.dumps(
                {
                    "harness_reachability": {
                        "entrypoint": ".agents/skills/act-as-mohab/SKILL.md",
                        "deployable_root": ".agents/skills",
                        "element_globs": [".agents/skills/**"],
                        "exemptions": [],
                    }
                }
            ),
            encoding="utf-8",
        )
        for command in (["git", "init", "-q"], ["git", "add", "-A"]):
            subprocess.run(  # nosec B603 B607 - fixed local git commands.
                command, cwd=root, capture_output=True, text=True, check=True
            )

    def test_the_local_gate_reports_an_orphaned_element(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.build(root, linked=False)
            reported = validate_agent_setup.validate_harness_reachability(root)
        self.assertEqual(len(reported), 1, reported)
        self.assertIn("roles.md", reported[0]["message"])

    def test_the_local_gate_stays_quiet_on_a_reachable_harness(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.build(root, linked=True)
            self.assertEqual(validate_agent_setup.validate_harness_reachability(root), [])
