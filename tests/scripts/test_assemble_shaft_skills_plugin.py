"""Portable shaft-skills package assembly tests (#4576)."""

import json
import inspect
import os
import re
import shutil
import subprocess
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

try:
    from scripts.ci.assemble_shaft_skills_plugin import (
        CONSUMER_SKILL_PACKAGE_PATH,
        assemble,
        include_in_consumer_package,
        package_path_for_source,
        tracked_source_files,
    )
except ModuleNotFoundError:
    CONSUMER_SKILL_PACKAGE_PATH = None
    assemble = None
    include_in_consumer_package = None
    package_path_for_source = None
    tracked_source_files = None

import sys as _sys; from pathlib import Path as _Path; _sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))  # noqa: E402,E702 - self-locating under python3 -I (#7197)
from scripts.ci.validate_agent_plugins import validate_package


ROOT = Path(__file__).resolve().parents[2]
CANONICAL_SKILLS = ROOT / "shaft-skills"
CANONICAL_EVALS = ROOT / "agent-plugins/shaft-skills/evals"
MARKDOWN_LINK = re.compile(r"\]\(([^)#?]+)")
ENGINE_VERSION = ET.parse(ROOT / "pom.xml").getroot().findtext(
    "{http://maven.apache.org/POM/4.0.0}version"
)


def write_test_pom(root: Path, version: str) -> None:
    (root / "pom.xml").write_text(
        '<project xmlns="http://maven.apache.org/POM/4.0.0">'
        f'<modelVersion>4.0.0</modelVersion><version>{version}</version></project>',
        encoding="utf-8",
    )


class AssembleShaftSkillsPluginTest(unittest.TestCase):
    def setUp(self):
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.package_root = Path(self.temporary_directory.name) / "shaft-skills"

    def tearDown(self):
        self.temporary_directory.cleanup()

    def test_assembly_creates_a_valid_self_contained_package_from_canonical_sources(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        assemble(ROOT, self.package_root)

        self.assertEqual(validate_package(self.package_root), [])
        self.assertEqual(
            json.loads((self.package_root / "plugin.json").read_text(encoding="utf-8")),
            {
                "$schema": "https://agent-plugins.org/schemas/1.0.0/plugin.schema.json",
                "name": "shaft-skills",
                "version": ENGINE_VERSION,
                "description": "User-facing SHAFT test-automation skills.",
                "author": {"name": "Automatest", "url": "https://www.automatest.org/"},
                "repository": "https://github.com/ShaftHQ/SHAFT_ENGINE",
                "license": "MIT",
            },
        )
        packaged_skills = []
        for source in tracked_source_files(ROOT):
            relative = source.relative_to(CANONICAL_SKILLS).as_posix()
            target = self.package_root / package_path_for_source(CANONICAL_SKILLS, source)
            if include_in_consumer_package(relative):
                self.assertEqual(target.read_bytes(), source.read_bytes(), target)
                packaged_skills.append("skills/" + relative)
            else:
                self.assertFalse(target.exists(), relative)
        skill_files = sorted(
            path.relative_to(self.package_root).as_posix()
            for path in self.package_root.rglob("*")
            if path.is_file() and "skills/" in path.relative_to(self.package_root).as_posix()
        )
        self.assertEqual(sorted(packaged_skills), [path for path in skill_files if path.startswith("skills/")])
        self.assertEqual(
            ["skills/shaft-developer/SKILL.md"],
            [path for path in skill_files if path.endswith("SKILL.md")],
        )
        self.assertEqual(0, sum(path.startswith("skills/ce-pack/") for path in skill_files))
        self.assertEqual(0, sum(path.startswith("skills/ce-addons/") for path in skill_files))
        for banned in (
            "skills/INVENTORY.md",
            "skills/QUALITY.md",
            "skills/quality-review.json",
            "skills/evaluation-prompts.md",
        ):
            self.assertNotIn(banned, skill_files)

    def test_routing_evals_package_as_metadata_not_as_a_fake_skill(self):
        assemble(ROOT, self.package_root)

        canonical_evals = ROOT / "agent-plugins/shaft-skills/evals"
        for source in tracked_source_files(
            ROOT, "agent-plugins/shaft-skills/evals"
        ):
            target = self.package_root / "evals" / source.relative_to(canonical_evals)
            self.assertEqual(target.read_bytes(), source.read_bytes(), target)
        self.assertFalse((self.package_root / "skills/evals").exists())

    def test_assembly_includes_native_discovery_adapters(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        assemble(ROOT, self.package_root)

        claude = json.loads((self.package_root / ".claude-plugin/plugin.json").read_text(encoding="utf-8"))
        claude_marketplace = json.loads(
            (self.package_root / ".claude-plugin/marketplace.json").read_text(encoding="utf-8")
        )
        codex = json.loads((self.package_root / ".codex-plugin/plugin.json").read_text(encoding="utf-8"))
        marketplace = json.loads((self.package_root / ".agents/plugins/marketplace.json").read_text(encoding="utf-8"))

        self.assertEqual(claude["name"], "shaft-skills")
        self.assertEqual(claude["skills"], CONSUMER_SKILL_PACKAGE_PATH)
        self.assertEqual(claude_marketplace["name"], "shaft-skills")
        self.assertEqual(claude_marketplace["owner"], {"name": "Automatest", "url": "https://www.automatest.org/"})
        self.assertEqual(claude_marketplace["description"], "Official SHAFT test-automation skills.")
        self.assertEqual(
            claude_marketplace["plugins"],
            [
                {
                    "name": "shaft-skills",
                    "source": "./",
                    "skills": CONSUMER_SKILL_PACKAGE_PATH,
                    "description": "User-facing SHAFT test-automation skills.",
                    "version": ENGINE_VERSION,
                }
            ],
        )
        self.assertEqual(
            codex,
            {"name": "shaft-skills", "version": ENGINE_VERSION, "skills": CONSUMER_SKILL_PACKAGE_PATH},
        )
        self.assertEqual(
            marketplace["plugins"],
            [{
                "name": "shaft-skills",
                "source": {"source": "local", "path": "./"},
                "skills": CONSUMER_SKILL_PACKAGE_PATH,
            }],
        )
        self.assertEqual("./skills/shaft-developer", CONSUMER_SKILL_PACKAGE_PATH)

    def test_assembly_uses_the_declared_release_version_and_release_files(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        self.assertIn("version", inspect.signature(assemble).parameters)
        source_root = self.package_root.parent / "source"
        skill = source_root / "shaft-skills/example/SKILL.md"
        skill.parent.mkdir(parents=True)
        skill.write_text("---\nname: example\ndescription: Example.\n---\n", encoding="utf-8")
        (source_root / "LICENSE").write_text("test license\n", encoding="utf-8")
        changelog = source_root / "agent-plugins/shaft-skills/CHANGELOG.md"
        changelog.parent.mkdir(parents=True)
        changelog.write_text("# Test changelog\n", encoding="utf-8")
        compatibility = source_root / "agent-plugins/shaft-skills/COMPATIBILITY.md"
        compatibility.write_text("# Test compatibility\n", encoding="utf-8")
        manifest = source_root / "agent-plugins/release.json"
        manifest.write_text(
            '{"packages":[{"name":"shaft-skills","version":"1.2.3"}]}\n',
            encoding="utf-8",
        )
        write_test_pom(source_root, "1.2.3")
        git = shutil.which("git")
        self.assertIsNotNone(git)
        subprocess.run([git, "init", "--quiet"], cwd=source_root, check=True)  # nosec B603
        subprocess.run([git, "add", "."], cwd=source_root, check=True)  # nosec B603
        assemble(source_root, self.package_root)

        for relative in ("plugin.json", ".claude-plugin/plugin.json", ".codex-plugin/plugin.json"):
            manifest = json.loads((self.package_root / relative).read_text(encoding="utf-8"))
            self.assertEqual(manifest["version"], "1.2.3")
        self.assertEqual((self.package_root / "LICENSE").read_text(encoding="utf-8"), (source_root / "LICENSE").read_text(encoding="utf-8"))
        self.assertEqual(
            (self.package_root / "CHANGELOG.md").read_text(encoding="utf-8"),
            (source_root / "agent-plugins/shaft-skills/CHANGELOG.md").read_text(encoding="utf-8"),
        )
        self.assertEqual(
            (self.package_root / "COMPATIBILITY.md").read_text(encoding="utf-8"),
            (source_root / "agent-plugins/shaft-skills/COMPATIBILITY.md").read_text(encoding="utf-8"),
        )

    def test_assembly_is_deterministic_and_ignores_untracked_sources(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        second_root = self.package_root.parent / "second"

        assemble(ROOT, self.package_root)
        assemble(ROOT, second_root)

        first = sorted(path.relative_to(self.package_root) for path in self.package_root.rglob("*") if path.is_file())
        second = sorted(path.relative_to(second_root) for path in second_root.rglob("*") if path.is_file())
        self.assertEqual(first, second)
        for path in first:
            self.assertEqual((self.package_root / path).read_bytes(), (second_root / path).read_bytes(), path)
        self._assert_untracked_skill_note_stays_out_of_an_isolated_package()

    def _assert_untracked_skill_note_stays_out_of_an_isolated_package(self):
        """Assemble a committed temp repo and ignore an untracked session note."""
        git = shutil.which("git")
        self.assertIsNotNone(git, "Git is required for portable assembly")
        source_root = self.package_root.parent / "untracked-source"
        skill = source_root / "shaft-skills/shaft-developer/SKILL.md"
        skill.parent.mkdir(parents=True)
        skill.write_text("---\nname: shaft-developer\ndescription: Example.\n---\n", encoding="utf-8")
        (source_root / "LICENSE").write_text("test license\n", encoding="utf-8")
        changelog = source_root / "agent-plugins/shaft-skills/CHANGELOG.md"
        changelog.parent.mkdir(parents=True)
        changelog.write_text("# Test changelog\n", encoding="utf-8")
        compatibility = source_root / "agent-plugins/shaft-skills/COMPATIBILITY.md"
        compatibility.write_text("# Test compatibility\n", encoding="utf-8")
        manifest = source_root / "agent-plugins/release.json"
        manifest.write_text(
            '{"packages":[{"name":"shaft-skills","version":"1.2.3"}]}\n',
            encoding="utf-8",
        )
        write_test_pom(source_root, "1.2.3")
        git_env = os.environ.copy()
        for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR"):
            git_env.pop(name, None)
        subprocess.run([git, "init", "--quiet"], cwd=source_root, env=git_env, check=True)  # nosec B603
        subprocess.run([git, "add", "."], cwd=source_root, env=git_env, check=True)  # nosec B603
        subprocess.run(  # nosec B603
            [git, "-c", "user.email=test@example.com", "-c", "user.name=Test",
             "-c", "commit.gpgsign=false", "commit", "--quiet", "-m", "seed shaft-developer"],
            cwd=source_root,
            env=git_env,
            check=True,
        )
        untracked = source_root / "shaft-skills/session-notes.md"
        untracked.write_text("host state", encoding="utf-8")
        nested_untracked = source_root / "shaft-skills/shaft-developer/references/session-notes.md"
        nested_untracked.parent.mkdir(parents=True, exist_ok=True)
        nested_untracked.write_text("host state inside the consumer tree", encoding="utf-8")
        isolated_package = self.package_root.parent / "untracked-package"

        assemble(source_root, isolated_package)

        self.assertFalse((isolated_package / "skills/session-notes.md").exists())
        self.assertFalse((isolated_package / "skills/shaft-developer/references/session-notes.md").exists())
        self.assertEqual(
            skill.read_text(encoding="utf-8"),
            (isolated_package / "skills/shaft-developer/SKILL.md").read_text(encoding="utf-8"),
        )

    def test_assembly_keeps_every_relative_markdown_link_inside_the_package(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        assemble(ROOT, self.package_root)

        for document in (self.package_root / "skills").rglob("*.md"):
            for target in MARKDOWN_LINK.findall(document.read_text(encoding="utf-8")):
                if "://" in target or target.startswith("mailto:"):
                    continue
                resolved = (document.parent / target).resolve()
                self.assertTrue(resolved.is_relative_to(self.package_root.resolve()), (document, target))
                self.assertTrue(resolved.exists(), (document, target))

    def test_assembly_rejects_output_inside_canonical_sources(self):
        self.assertTrue(callable(assemble), "assemble must be available")
        output = CANONICAL_SKILLS / "assembled-output"

        with self.assertRaises(ValueError):
            assemble(ROOT, output)

        self.assertFalse(output.exists())

    def test_assembly_rejects_output_inside_canonical_eval_sources(self):
        output = CANONICAL_EVALS / "assembled-output"

        with self.assertRaises(ValueError):
            assemble(ROOT, output)

        self.assertFalse(output.exists())

    def test_assembly_rejects_an_untracked_release_file(self):
        git = shutil.which("git")
        self.assertIsNotNone(git, "Git is required for portable assembly")
        source_root = self.package_root.parent / "source"
        skill = source_root / "shaft-skills/example/SKILL.md"
        skill.parent.mkdir(parents=True)
        skill.write_text("---\nname: example\ndescription: Example.\n---\n", encoding="utf-8")
        (source_root / "LICENSE").write_text("test license\n", encoding="utf-8")
        changelog = source_root / "agent-plugins/shaft-skills/CHANGELOG.md"
        changelog.parent.mkdir(parents=True)
        changelog.write_text("# Untracked\n", encoding="utf-8")
        subprocess.run([git, "init", "--quiet"], cwd=source_root, check=True)  # nosec B603
        manifest = source_root / "agent-plugins/release.json"
        manifest.write_text(
            '{"packages":[{"name":"shaft-skills","version":"1.0.0"}]}\n',
            encoding="utf-8",
        )
        write_test_pom(source_root, "1.0.0")
        subprocess.run([git, "add", "shaft-skills", "LICENSE", "agent-plugins/release.json"], cwd=source_root, check=True)  # nosec B603

        with self.assertRaisesRegex(ValueError, "tracked"):
            assemble(source_root, self.package_root)

    def test_assembly_rejects_a_symlinked_release_file(self):
        git = shutil.which("git")
        self.assertIsNotNone(git, "Git is required for portable assembly")
        source_root = self.package_root.parent / "source"
        skill = source_root / "shaft-skills/example/SKILL.md"
        skill.parent.mkdir(parents=True)
        skill.write_text("---\nname: example\ndescription: Example.\n---\n", encoding="utf-8")
        (source_root / "LICENSE").write_text("test license\n", encoding="utf-8")
        changelog = source_root / "agent-plugins/shaft-skills/CHANGELOG.md"
        changelog.parent.mkdir(parents=True)
        private = source_root / "private-changelog.md"
        private.write_text("private release note\n", encoding="utf-8")
        try:
            changelog.symlink_to(private)
        except OSError as error:
            self.skipTest(f"symlinks unavailable: {error}")
        manifest = source_root / "agent-plugins/release.json"
        manifest.write_text(
            '{"packages":[{"name":"shaft-skills","version":"1.0.0"}]}\n',
            encoding="utf-8",
        )
        write_test_pom(source_root, "1.0.0")
        subprocess.run([git, "init", "--quiet"], cwd=source_root, check=True)  # nosec B603
        subprocess.run([git, "add", "shaft-skills", "LICENSE", "agent-plugins"], cwd=source_root, check=True)  # nosec B603

        with self.assertRaisesRegex(ValueError, "symlink"):
            assemble(source_root, self.package_root)


    def test_consumer_package_includes_skill_index_and_digests(self):
        from scripts.ci.assemble_shaft_skills_plugin import include_in_consumer_package
        self.assertTrue(include_in_consumer_package("skill-index.json"))
        self.assertTrue(include_in_consumer_package("cache/cli-commands.digest.json"))
        self.assertTrue(include_in_consumer_package("cache/mcp-tool-schemas.digest.json"))
        self.assertFalse(include_in_consumer_package("cache/nested/other.digest.json"))


if __name__ == "__main__":
    unittest.main()
