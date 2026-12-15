"""shaft-engine unit-test shards cover exactly the PR Gate selector (#6188)."""

from __future__ import annotations

import re
import unittest
from pathlib import Path

import yaml

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci.shard_test_selector import entries, shard_entries
from scripts.ci.unit_test_discovery import iter_shardable_unit_test_sources
from scripts.ci.validate_quality_configuration import _pr_gate_unit_selectors

ROOT = Path(__file__).resolve().parents[2]
PR_GATE = ROOT / ".github/workflows/pr-gate.yml"


def workflow_selector() -> str:
    step = next(
        step
        for step in yaml.safe_load(PR_GATE.read_text(encoding="utf-8"))["jobs"]["unit-tests"]["steps"]
        if step.get("name") == "Run shaft-engine unit tests"
    )
    match = re.search(r"'(-Dtest=[^']*)'", step["run"])
    if match is None:
        raise AssertionError("shaft-engine unit-test step lost its -Dtest selector")
    return match.group(1)


UNIT_TEST_ROOT = ROOT / "shaft-engine/src/test/java"


def unselected_unit_test_classes(selector: str, test_root: Path = UNIT_TEST_ROOT) -> list[str]:
    """Return unit-test classes no PR Gate shard runs (#7310, #8309).

    Classes under ``com/shaft/test/unittests`` ride the shard-1 glob; any other
    ``*UnitTest`` or non-allowlisted ``*Test`` class runs only when the selector
    names it. Discovery keeps a case-sensitive ``Test.java`` suffix so Windows
    ``rglob`` cannot misclassify non-matching suffixes (#7627).
    """
    named = {entry.strip().rsplit(".", 1)[-1] for entry in selector.removeprefix("-Dtest=").split(",")}
    missing = []
    for path in iter_shardable_unit_test_sources(test_root):
        relative = path.relative_to(test_root).as_posix()
        if relative.startswith("com/shaft/test/unittests/") or path.stem in named:
            continue
        missing.append(relative)
    return missing


class ShardSelectorTest(unittest.TestCase):
    def test_every_unit_test_class_is_in_a_shard_selector(self) -> None:
        missing = unselected_unit_test_classes(workflow_selector())
        self.assertEqual(
            missing,
            [],
            "These *UnitTest classes run in no PR Gate shard, so codecov never counts them. "
            "Add each class name to the -Dtest selector of 'Run shaft-engine unit tests' in "
            ".github/workflows/pr-gate.yml and a matching !%regex[.*Name.*] exclusion to "
            "e2eTests.yml and e2eLocalTests.yml.",
        )

    def test_unselected_unit_test_detection(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for relative in (
                "com/shaft/test/unittests/GlobbedUnitTest.java",
                "com/x/NamedUnitTest.java",
                "com/x/ForgottenUnitTest.java",
                "com/x/MobileCrashDetectorTest.java",
                "com/x/BrowserE2eTest.java",
                "com/x/BrowserCaptureAcceptanceTest.java",
                "junitTestPackage/JunitTest.java",
                "testPackage/ManagedAndroidE2ETest.java",
                "com/shaft/api/ApiPerformanceReportTest.java",
            ):
                (root / relative).parent.mkdir(parents=True, exist_ok=True)
                (root / relative).write_text("class X {}", encoding="utf-8")
            self.assertEqual(
                unselected_unit_test_classes("-Dtest=com/shaft/test/unittests/*, NamedUnitTest", root),
                ["com/x/ForgottenUnitTest.java", "com/x/MobileCrashDetectorTest.java"],
            )
            # Case-sensitive suffix and allowlist: non-unit/allowlisted suites stay off shard requirement (#7627, #8309).
            selected = unselected_unit_test_classes("-Dtest=com/shaft/test/unittests/*", root)
            self.assertNotIn("junitTestPackage/JunitTest.java", selected)
            self.assertNotIn("com/shaft/api/ApiPerformanceReportTest.java", selected)
            self.assertIn("com/x/MobileCrashDetectorTest.java", selected)

    def test_union_of_shards_is_exactly_the_selector(self) -> None:
        selector = workflow_selector()
        original = entries(selector)
        positives = [entry for entry in original if not entry.startswith("!")]
        exclusions = [entry for entry in original if entry.startswith("!")]
        total = 5
        shards = [shard_entries(selector, index, total) for index in range(1, total + 1)]
        chosen = [entry for shard in shards for entry in shard if not entry.startswith("!")]
        self.assertCountEqual(positives, chosen, "a class was dropped, added, or duplicated")
        for shard in shards:
            with self.subTest(shard=shard[:2]):
                self.assertTrue([entry for entry in shard if not entry.startswith("!")])
                self.assertEqual(exclusions, [entry for entry in shard if entry.startswith("!")])
        self.assertIn("!RestValidationsBuilderUnitTest", exclusions)

    def test_validator_still_reads_the_full_selector(self) -> None:
        selectors = _pr_gate_unit_selectors(PR_GATE.read_text(encoding="utf-8"))
        self.assertIn("com/shaft/test/unittests/*", selectors)
        self.assertIn("LazyLoadingFixtureLiveTest", selectors)

    def test_round_robin_for_more_shards_is_deterministic_and_complete(self) -> None:
        selector = "-Dtest=pkg/*, A, B, C, D, E, !X"
        shards = [shard_entries(selector, index, 3) for index in (1, 2, 3)]
        self.assertEqual([["pkg/*", "!X"], ["A", "C", "E", "!X"], ["B", "D", "!X"]], shards)
        self.assertEqual(["pkg/*", "A", "B", "!X"], shard_entries("pkg/*, A, B, !X", 1, 1))
        with self.assertRaises(ValueError):
            shard_entries(selector, 3, 2)

    def test_matrix_runs_two_shards_with_per_shard_verification_and_coverage(self) -> None:
        job = yaml.safe_load(PR_GATE.read_text(encoding="utf-8"))["jobs"]["unit-tests"]
        include = job["strategy"]["matrix"]["include"]
        self.assertEqual(
            [
                ("shaft-engine", 1, "shaft-engine-shard-1"),
                ("shaft-engine", 2, "shaft-engine-shard-2"),
                ("shaft-engine", 3, "shaft-engine-shard-3"),
                ("shaft-engine", 4, "shaft-engine-shard-4"),
                ("shaft-engine", 5, "shaft-engine-shard-5"),
            ],
            [(item["module"], item["shard"], item["leg"]) for item in include],
        )
        self.assertNotIn("shaft-engine", job["strategy"]["matrix"]["module"])
        self.assertIn("matrix.leg || matrix.module", job["name"])
        steps = {step.get("name"): step for step in job["steps"]}
        self.assertIn("--total 5", steps["Run shaft-engine unit tests"]["run"])
        self.assertIn("failed or total == 0", steps["Verify shaft-engine unit test results"]["run"])
        upload = steps["Upload module coverage to Codecov"]
        self.assertEqual("always()", upload["if"])
        self.assertIn("matrix.leg || matrix.module", upload["with"]["source-id"])

    def test_an_added_unit_test_left_off_the_shard_selector_fails_the_pre_push_check(self) -> None:
        # #8106: WebScrollTest is a unit test and does not end in UnitTest, so the
        # *UnitTest scan did not fail the commit that left it off -Dtest.
        import tempfile

        from scripts.ci.overlay_pre_push import unselected_unit_test_failures

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            gate = root / ".github/workflows/pr-gate.yml"
            gate.parent.mkdir(parents=True)
            java = root / "shaft-engine/src/test/java"
            java.mkdir(parents=True)
            added = java / "com/shaft/gui/element/internal/WebScrollTest.java"
            added.parent.mkdir(parents=True)
            added.write_text("class WebScrollTest {}", encoding="utf-8")
            e2e = java / "testPackage/ManagedAndroidE2ETest.java"
            e2e.parent.mkdir(parents=True)
            e2e.write_text("class ManagedAndroidE2ETest {}", encoding="utf-8")
            acceptance = java / "com/shaft/gui/browser/internal/BrowserNetworkUploadAcceptanceTest.java"
            acceptance.parent.mkdir(parents=True)
            acceptance.write_text("class BrowserNetworkUploadAcceptanceTest {}", encoding="utf-8")
            relative = "shaft-engine/src/test/java/com/shaft/gui/element/internal/WebScrollTest.java"
            gate.write_text(
                "run: bash scripts/ci/build_retry.sh 2 60 mvn -DskipTests\n"
                "'-Dtest=com/shaft/test/unittests/*, ActionsCoverageUnitTest'\n",
                encoding="utf-8",
            )
            failures = unselected_unit_test_failures(root, [relative])
            self.assertEqual(1, len(failures), failures)
            self.assertIn("WebScrollTest", failures[0])
            self.assertIn("#8106", failures[0])

            gate.write_text(
                "'-Dtest=com/shaft/test/unittests/*, ActionsCoverageUnitTest, WebScrollTest'\n",
                encoding="utf-8",
            )
            self.assertEqual([], unselected_unit_test_failures(root, [relative]))
            self.assertEqual(
                [],
                unselected_unit_test_failures(
                    root,
                    [
                        "shaft-engine/src/test/java/testPackage/ManagedAndroidE2ETest.java",
                        "shaft-engine/src/test/java/com/shaft/gui/browser/internal/BrowserNetworkUploadAcceptanceTest.java",
                        "junitTestPackage/JunitTest.java",
                    ],
                ),
            )

    def test_lpt_balancing_reduces_makespan_and_preserves_exact_union(self) -> None:
        from scripts.ci.shard_test_selector import load_timings

        selector = "-Dtest=pkg/*, HeavyA, HeavyB, MedC, LightD, LightE, LightF, !Excluded"
        timings = {"__glob__": 25.0, "HeavyA": 40.0, "HeavyB": 38.0, "MedC": 20.0}
        shards = [shard_entries(selector, idx, 3, timings=timings) for idx in (1, 2, 3)]
        chosen = [entry for shard in shards for entry in shard if not entry.startswith("!")]
        self.assertCountEqual(["pkg/*", "HeavyA", "HeavyB", "MedC", "LightD", "LightE", "LightF"], chosen)
        self.assertIn("pkg/*", shards[0])
        for shard in shards:
            self.assertEqual(["!Excluded"], [entry for entry in shard if entry.startswith("!")])
            self.assertTrue([entry for entry in shard if not entry.startswith("!")])
        loads = [sum(timings.get(c, timings["__glob__"] if "*" in c else 5.0) for c in shard if not c.startswith("!")) for shard in shards]
        self.assertLessEqual(max(loads) - min(loads), 15.0, loads)
        checked_in = load_timings(ROOT / ".github/shard-timings.json")
        self.assertIn("__glob__", checked_in)

    def test_capture_and_template_jobs_use_the_shared_maven_cache(self) -> None:
        jobs = yaml.safe_load(PR_GATE.read_text(encoding="utf-8"))["jobs"]
        for name in ("capture-e2e", "template-coupling"):
            with self.subTest(job=name):
                uses = [step.get("uses", "") for step in jobs[name]["steps"]]
                self.assertIn("./.github/actions/cache-maven-repo", uses)


if __name__ == "__main__":
    unittest.main()
