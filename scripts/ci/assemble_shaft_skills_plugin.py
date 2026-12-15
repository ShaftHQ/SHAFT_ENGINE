"""Assemble the portable shaft-skills Agent Plugin from canonical sources."""

import argparse
import shutil
import subprocess
from pathlib import Path

try:
    from scripts.ci.agent_plugin_release import release_version
except ModuleNotFoundError:
    from agent_plugin_release import release_version


SCHEMA_URL = "https://agent-plugins.org/schemas/1.0.0/plugin.schema.json"
CANONICAL_SKILLS_DIRECTORY = "shaft-skills"
CANONICAL_EVALS_DIRECTORY = "agent-plugins/shaft-skills/evals"
PACKAGED_SKILLS_DIRECTORY = "skills"
CONSUMER_SKILL_PREFIX = "shaft-developer/"
CONSUMER_SKILL_INDEX = "skill-index.json"
CONSUMER_CACHE_PREFIX = "cache/"
CONSUMER_DIGEST_SUFFIX = ".digest.json"
CONSUMER_SKILL_PACKAGE_PATH = "./skills/shaft-developer"
CONSUMER_EXCLUDED_PREFIXES = ("ce-pack/", "ce-addons/")
CONSUMER_EXCLUDED_NAMES = frozenset({
    "INVENTORY.md",
    "QUALITY.md",
    "quality-review.json",
    "evaluation-prompts.md",
    "README.md",
})


def _is_packaged_digest(posix: str) -> bool:
    """True for L0/L1/L2 skill-index.json and top-level cache/*.digest.json artifacts."""
    if posix == CONSUMER_SKILL_INDEX:
        return True
    return (
        posix.startswith(CONSUMER_CACHE_PREFIX)
        and posix.endswith(CONSUMER_DIGEST_SUFFIX)
        and posix.count("/") == 1
    )


def include_in_consumer_package(relative: str) -> bool:
    """True only for the shaft-developer consumer tree and L0/L1/L2 digests."""
    posix = relative.replace("\\", "/")
    if posix.startswith(CONSUMER_EXCLUDED_PREFIXES):
        return False
    if _is_packaged_digest(posix):
        return True
    if not posix.startswith(CONSUMER_SKILL_PREFIX):
        return False
    name = posix.rsplit("/", 1)[-1]
    return name not in CONSUMER_EXCLUDED_NAMES


def package_path_for_source(canonical_skills: Path, source: Path) -> Path:
    """Map a canonical source to its authoritative portable package path."""
    relative = source.relative_to(canonical_skills)
    return Path(PACKAGED_SKILLS_DIRECTORY) / relative


RELEASE_FILES = (
    (Path("LICENSE"), Path("LICENSE")),
    (Path("agent-plugins/shaft-skills/CHANGELOG.md"), Path("CHANGELOG.md")),
    (Path("agent-plugins/shaft-skills/COMPATIBILITY.md"), Path("COMPATIBILITY.md")),
)


def git_executable() -> str:
    """Find Git before executing the fixed repository inventory command."""
    executable = shutil.which("git")
    if executable is None:
        raise RuntimeError("Git is required to assemble the portable plugin")
    return executable


def require_contained(root: Path, candidate: Path, label: str) -> Path:
    """Resolve a source path and reject a link that leaves its canonical root."""
    try:
        resolved = candidate.resolve(strict=True)
        resolved.relative_to(root.resolve())
    except (FileNotFoundError, ValueError) as error:
        raise ValueError(f"{label} must stay inside canonical skill sources: {candidate}") from error
    return resolved


def tracked_source_files(
    repository_root: Path,
    source_directory: str = CANONICAL_SKILLS_DIRECTORY,
) -> set[Path]:
    """Return the reviewed canonical files permitted to enter the package."""
    result = subprocess.run(
        [git_executable(), "ls-files", "-z", "--", source_directory],
        cwd=repository_root,
        check=True,
        capture_output=True,  # nosec B603: fixed Git command and arguments; shell is disabled.
    )
    return {
        repository_root / Path(path.decode("utf-8"))
        for path in result.stdout.split(b"\0")
        if path
    }


def tracked_release_file(repository_root: Path, relative: Path) -> Path:
    """Return a tracked public release file that remains inside the repository."""
    candidate = repository_root / relative
    current = candidate
    while current != repository_root:
        if current.is_symlink():
            raise ValueError(f"release file must not be a symlink: {relative}")
        current = current.parent
    try:
        source = candidate.resolve(strict=True)
        source.relative_to(repository_root)
    except (FileNotFoundError, ValueError) as error:
        raise ValueError(f"release file must stay inside repository root: {relative}") from error
    tracked = subprocess.run(
        [git_executable(), "ls-files", "--error-unmatch", "--", relative.as_posix()],
        cwd=repository_root,
        capture_output=True,  # nosec B603: fixed Git command and arguments; shell is disabled.
    )
    if tracked.returncode:
        raise ValueError(f"release file must be tracked: {relative}")
    return source


def write_adapters(package_root: Path, version: str) -> None:
    """Write small native discovery adapters around the portable core package."""
    claude_adapter = package_root / ".claude-plugin"
    claude_adapter.mkdir()
    (claude_adapter / "plugin.json").write_text(
        f'{{"name":"shaft-skills","version":"{version}",'
        '"description":"User-facing SHAFT test-automation skills.",'
        f'"skills":"{CONSUMER_SKILL_PACKAGE_PATH}",'
        '"author":{"name":"Automatest","url":"https://www.automatest.org/"}}\n',
        encoding="utf-8",
    )
    (claude_adapter / "marketplace.json").write_text(
        f'{{"name":"shaft-skills","owner":{{"name":"Automatest","url":"https://www.automatest.org/"}},'
        f'"description":"Official SHAFT test-automation skills.","plugins":['
        f'{{"name":"shaft-skills","source":"./",'
        f'"skills":"{CONSUMER_SKILL_PACKAGE_PATH}",'
        f'"description":"User-facing SHAFT test-automation skills.","version":"{version}"}}]}}\n',
        encoding="utf-8",
    )
    codex_adapter = package_root / ".codex-plugin"
    codex_adapter.mkdir()
    (codex_adapter / "plugin.json").write_text(
        f'{{"name":"shaft-skills","version":"{version}","skills":"{CONSUMER_SKILL_PACKAGE_PATH}"}}\n',
        encoding="utf-8",
    )
    marketplace = package_root / ".agents/plugins"
    marketplace.mkdir(parents=True)
    (marketplace / "marketplace.json").write_text(
        '{"name":"shaft-skills","plugins":['
        '{"name":"shaft-skills","source":{"source":"local","path":"./"},'
        f'"skills":"{CONSUMER_SKILL_PACKAGE_PATH}"}}]}}\n',
        encoding="utf-8",
    )
    (package_root / "HOSTS.md").write_text(
        "# SHAFT skills host notes\n\n"
        "The consumer package ships one entrypoint, `skills/shaft-developer/`, alongside "
        "`skills/skill-index.json` and `skills/cache/*.digest.json`.\n\n"
        "| Host | Skill root | Instruction file |\n"
        "| --- | --- | --- |\n"
        "| Claude Code, Claude Desktop | `.claude/skills` | `CLAUDE.md` for Claude Code |\n"
        "| Codex, Cursor, Antigravity | `.agents/skills` | `AGENTS.md` |\n"
        "| Grok CLI | `.grok/skills` | `AGENTS.md` |\n"
        "| Gemini CLI | `.agents/skills` | `GEMINI.md` (`@AGENTS.md`) |\n"
        "| VS Code, GitHub Copilot CLI | `.agents/skills` | `.github/copilot-instructions.md` |\n"
        "| GitHub Copilot for IntelliJ IDEA | `.agents/skills` | Skills only (`SKILL.md` in `.agents/skills`) |\n"
        "| OpenCode | `.opencode/skills` | `AGENTS.md` |\n"
        "| Windsurf | `.agents/skills` | `.windsurf/rules/shaft.md` |\n"
        "| Cline | `.agents/skills` | `.clinerules/shaft.md` |\n"
        "| Roo Code | `.agents/skills` | `.roo/rules/shaft.md` |\n"
        "| JetBrains Junie | `.agents/skills` | `.junie/guidelines.md` |\n"
        "| Kiro | `.agents/skills` | `.kiro/steering/shaft.md` |\n\n"
        "VS Code and GitHub Copilot CLI instructions live in `.github/copilot-instructions.md` "
        "(Copilot CLI also reads `AGENTS.md`). Gemini CLI reads `GEMINI.md` (`@AGENTS.md`). "
        "Grok CLI scans `.grok/skills`. Windsurf, Cline, Roo Code, JetBrains Junie, and Kiro "
        "use their native rule/steering adapters pointing at `.agents/skills/shaft-developer/SKILL.md`.\n"
        "Contributor packs (`ce-pack`, `ce-addons`) and CI scorecards are not part of this package.\n",
        encoding="utf-8",
    )


def assemble(repository_root: Path, package_root: Path, version: str | None = None) -> None:
    """Create a new portable package from the canonical user-skill sources."""
    repository_root = Path(repository_root).resolve()
    version = release_version(repository_root, "shaft-skills", version)
    canonical_skills = repository_root / CANONICAL_SKILLS_DIRECTORY
    canonical_evals = repository_root / CANONICAL_EVALS_DIRECTORY
    package_root = Path(package_root)
    for canonical_source in (canonical_skills, canonical_evals):
        try:
            package_root.resolve(strict=False).relative_to(canonical_source.resolve())
        except ValueError:
            continue
        raise ValueError("package output must not overlap canonical package sources")
    if package_root.exists():
        raise FileExistsError(f"refusing to overwrite package output: {package_root}")

    package_root.mkdir(parents=True)
    (package_root / "plugin.json").write_text(
        f'{{"$schema":"{SCHEMA_URL}","name":"shaft-skills","version":"{version}",'
        '"description":"User-facing SHAFT test-automation skills.",'
        '"author":{"name":"Automatest","url":"https://www.automatest.org/"},'
        '"repository":"https://github.com/ShaftHQ/SHAFT_ENGINE","license":"MIT"}\n',
        encoding="utf-8",
    )
    write_adapters(package_root, version)
    for source in sorted(tracked_source_files(repository_root)):
        source = require_contained(canonical_skills, source, "canonical skill source")
        relative = source.relative_to(canonical_skills).as_posix()
        if not include_in_consumer_package(relative):
            continue
        target = package_root / package_path_for_source(canonical_skills, source)
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, target)
    for source in sorted(
        tracked_source_files(repository_root, CANONICAL_EVALS_DIRECTORY)
    ):
        source = require_contained(canonical_evals, source, "canonical eval source")
        target = package_root / "evals" / source.relative_to(canonical_evals)
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, target)
    for relative, target in RELEASE_FILES:
        source = tracked_release_file(repository_root, relative)
        shutil.copyfile(source, package_root / target)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="new package output directory")
    parser.add_argument("--repository-root", type=Path, default=Path(__file__).resolve().parents[2])
    parser.add_argument("--version")
    arguments = parser.parse_args()
    assemble(arguments.repository_root, arguments.output, arguments.version)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
