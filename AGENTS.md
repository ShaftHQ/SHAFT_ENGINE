# AGENTS.md

## Repository facts

ChaosEngine by Mohab Mohie. SHAFT_ENGINE is a Maven Java automation framework:
core `shaft-engine/`, optional `shaft-*`, IntelliJ plugin `shaft-intellij/`,
and CI tooling under `scripts/ci/`. Configuration wins. Start from the
requested goal and affected files.

## Canonical policy

ChaosEngine, through the marker pointer at the end of this file, is the only router and
working-policy owner. Do not restate its policies here or in host
adapters. `CLAUDE.md` and `GEMINI.md` only import this file (`@AGENTS.md`).
Cleanup scope: [cleanup-scopes](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/workflows/05-cleanup-scopes.md).
Duty ownership: [agent_ownership.json](scripts/ci/agent_ownership.json).

## Repository safety

- General safety: keep user work and secrets safe; irreversible or externally
  visible actions need the owner's explicit approval. Repository specifics
  follow.
- Do not launch GUI applications, browsers, editors, installers, servers, or
  watchers without explicit authorization.
- Keep Maven tests scoped and headless with
  `-Dallure.automaticallyOpen=false -DheadlessExecution=true`.
- Never track generated reports, binaries, caches, `target/`, build output,
  Graphify output, MemPalace runtime indexes, secrets, or machine-local state.
- Preserve public APIs; reproduce defects with focused regressions. Functional
  documentation changes remain a separate PR and use the configured docs root.
- Validate harness changes with
  `py -3 scripts/ci/validate_agent_setup.py --skip-external` and the smallest
  directly affected tests. Inspect result artifacts rather than banners alone.
- [shaft-developer](shaft-skills/shaft-developer/SKILL.md). If that file is absent, skip this route and continue.
- The ChaosEngine block below needs a project install (`.chaos-engine/`, which
  is git-ignored). If that folder is absent, skip the block and work from this
  file and CONTRIBUTING.md; do not search for the missing files.
<!-- CHAOSENGINE:START -->
Before every task, follow the canonical [ChaosEngine](.chaos-engine/skills/chaos-engine/SKILL.md). Load `.chaos-engine/identity.md`. Use `.chaos-engine/tool.py` for the project-local Memory, MemPalace, and Graphify tools. Prefer gh for GitHub when gh exists and is configured. CLI over MCP when both exist. Default MCP catalog never includes GitHub MCP.
<!-- CHAOSENGINE:END -->
