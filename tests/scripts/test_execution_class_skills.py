"""The execution-class lessons are in every skill the issues name."""

from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[2]
SKILLS = ROOT / "shaft-skills"


def text(relative: str) -> str:
    return (SKILLS / relative).read_text(encoding="utf-8")


class ExecutionClassSkillTest(unittest.TestCase):
    def test_named_skills_state_each_rule(self):
        required = {
            "shaft-developer/references/mobile-session-policy.md": [
                "pressure-or-wedge",
                "-no-snapshot-load",
                "-no-snapshot-save` is not a cold boot",
                "one Appium session and one Maven run",
                "No host qemu time-versus-memory measurement",
                "OkHttp HTTP disk `Cache` and Jetpack DataStore",
            ],
            "shaft-developer/references/specialists/test-execution.md": [
                "default run is the test being fixed",
                "consumer contract",
                "Do not restart a cohort",
                "Surefire or TestNG report",
                "Maven exit 0 is not success",
                "comma-separated class list",
                "Do not add a TestNG XML",
                "One watcher",
                "unclassified skip",
                "mobile-session-policy.md",
                "allure.cleanResultsDirectory",
                "target/allure-results-kept",
                "A retest of an open defect uses `--force`",
                "Exit 6 is not evidence the defect is still valid or closed.",
                "plexus-classworlds",
                "not a second session",
                "waited, not killed",
                "Decode base64 report blobs",
                "must not echo the secret",
                "plaintext grep is not success",
                "browserstack.yml",
                "all-green filter must not",
                "Done",
                "configfailurepolicy",
            ],
            "shaft-developer/references/specialists/test-monitoring.md": [
                "default run is the test being fixed",
                "consumer contract",
                "Do not restart a cohort",
                "Surefire or TestNG report",
                "One watcher",
                "Test selection follows",
            ],
            "shaft-developer/SKILL.md": [
                "exactly one",
                "no skill",
                "shaft-web-actions",
            ],
            "shaft-developer/references/routing.md": [
                "no skill",
                "shaft-web-actions",
                "Load exactly this reference",
            ],
            "shaft-developer/references/specialists/cli.md": [
                "mobile-session-policy.md",
            ],
            "shaft-developer/references/specialists/mobile-runtime.md": [
                "mobile-session-policy.md",
            ],
            "shaft-developer/references/specialists/test-environment.md": [
                "mobile-session-policy.md",
                "versionCode",
                "Do not compile the app",
                "iphonesimulator",
                "immutable uploaded build id",
                "x86_64",
            ],
            "shaft-developer/references/specialists/web-actions.md": [
                "part of the thrown `AssertionError`",
                "accumulated soft-assert",
                "forceFail",
                "does not throw",
            ],
            "shaft-developer/references/specialists/locator-design.md": [
                "not a skip",
                "Content description",
                "not(...)",
                "testTagsAsResourceId = true",
                "preceding-sibling::*[1]",
                "SHAFT.GUI.Locator.mobilePlatform",
            ],
            "shaft-developer/references/specialists/mobile-actions.md": [
                "mobile-session-policy.md",
                "not a skip",
                "not(...)",
                "in-memory count",
                "when save is the scenario",
                "#6940",
                "Do not claim that it did",
                "#6908",
                "visible `text`",
                "content-desc",
                "hideKeyboard",
                "unguarded system Back",
                "screenshot",
                "isPresent(By, Duration)",
                "getElementsCount",
            ],
            "shaft-developer/references/specialists/test-data-design.md": [
                "in-memory count",
                "mobile-actions.md",
            ],
            "shaft-developer/references/specialists/failure-analysis.md": [
                "#6940",
                "Do not claim that it did",
                "#6908",
                "null container",
            ],
            "shaft-developer/references/specialists/assertions.md": [
                "visible `text`",
                "matchesReferenceImageWhenStable",
                "matchesReferenceImage",
                "one resolution",
                "isPresent(By, Duration)",
                "whitespace-only text is not non-empty",
                "before state",
                "stated way to fail",
            ],
            "shaft-developer/references/specialists/execution-reporting.md": [
                "historyId",
                "testCaseId",
                "whole tokens",
                "Decode base64 report blobs",
                "must not echo the secret",
                "suite widgets may be base64",
                "plaintext miss is not an empty report",
                "#3407",
                "allure.cleanResultsDirectory",
                "target/allure-results-kept",
                "lists each test name",
                "does not match the visible names",
            ],
            "shaft-developer/references/specialists/defect-reporting.md": [
                "whole tokens",
                "#6947",
                "Every inventoried id has YYYY-MM-DD on its own catalogue row (still-open, unblocked, or closed).",
                'A parent "blocks these ids" sentence is not a status for the children.',
            ],
            "shaft-developer/references/specialists/test-completion.md": [
                "Every inventoried id has YYYY-MM-DD on its own catalogue row (still-open, unblocked, or closed).",
                'A parent "blocks these ids" sentence is not a status for the children.',
            ],
            "ce-pack/references/shaft-mastery/allure-internals.md": [
                "include suite identity",
                "suite widgets may be base64",
                "plaintext miss is not an empty report",
                "#3407",
                "Do not `Files.readString`",
            ],
            "shaft-developer/references/specialists/stakeholder-reporting.md": [
                "failed with a named id",
                "all-green filter must not",
                "passing run",
                "lists each test name",
                "does not match the visible names",
            ],
            "shaft-developer/references/specialists/journey-coverage-map.md": [
                "delete",
                "cancel as a final action",
                "state-changing API",
                "Done needs a passing run with platform, language, and date.",
            ],
        }
        for relative, phrases in required.items():
            body = text(relative)
            for phrase in phrases:
                self.assertIn(phrase, body, f"{relative} missing {phrase!r}")

    def test_developer_entry_does_not_link_other_specialists(self):
        body = text("shaft-developer/SKILL.md")
        self.assertNotIn("](../shaft-", body)
        self.assertIn("references/routing.md", body)

    def test_no_shipped_skill_tells_the_agent_to_add_a_testng_xml(self):
        for path in SKILLS.rglob("*.md"):
            for line in path.read_text(encoding="utf-8").splitlines():
                lowered = line.lower()
                if "testng" not in lowered or "xml" not in lowered:
                    continue
                instructs_new_file = (
                    "add a testng xml" in lowered
                    or "add a new testng" in lowered
                    or "create a testng xml" in lowered
                    or "create a new testng" in lowered
                    or "new testng xml" in lowered
                )
                negated = "do not" in lowered or "must not" in lowered or "never " in lowered
                self.assertFalse(instructs_new_file and not negated, f"{path.relative_to(ROOT)}: {line}")

    def test_skill_edits_select_this_module(self):
        from scripts.ci.harness_pr_gate import classify_paths

        own_file = "tests/scripts/test_execution_class_skills.py"
        paths = (
            "shaft-skills/shaft-developer/references/specialists/test-execution.md",
            own_file,
        )
        for path in paths:
            modules = classify_paths([path]).test_modules
            self.assertIn("tests.scripts.test_execution_class_skills", modules, path)
        workflow = (ROOT / ".github/workflows/pr-gate.yml").read_text(encoding="utf-8")
        self.assertIn(own_file, workflow)
        scheduled = (ROOT / ".github/workflows/agent-plugin-acceptance.yml").read_text(encoding="utf-8")
        self.assertIn("tests.scripts.test_execution_class_skills", scheduled)


if __name__ == "__main__":
    unittest.main()
