# AGENTS.md

## Repository facts

SHAFT & ChaosEngine by Automatest. `SHAFT_ENGINE` (`shaft-engine/`, `shaft-*`, `scripts/ci/`) is a Maven Java automation framework. Configuration wins; start from the goal and affected files.

## Canonical policy

ChaosEngine (`.chaos-engine/skills/chaos-engine/SKILL.md` if installed) and [entrypoint.md](shaft-skills/ce-pack/entrypoint.md) own policy; map: [.agents/skills/README.md](.agents/skills/README.md). Do not restate policy here or in `CLAUDE.md`/`GEMINI.md` (`@AGENTS.md`). Owners: [agent_ownership.json](scripts/ci/agent_ownership.json).

## Repository safety

- Keep user work/secrets safe; external/irreversible actions need approval.
- No unapproved GUIs, browsers, installers, servers; run Maven headless (`-Dallure.automaticallyOpen=false -DheadlessExecution=true`).
- Never track reports, binaries, caches, `target/`, Graphify/MemPalace outputs, or secrets.
- Preserve APIs, add regressions; run `py -3 scripts/ci/validate_agent_setup.py --skip-external` on harness edits.
- Product skills: [shaft-developer](shaft-skills/shaft-developer/SKILL.md).

<!-- CHAOSENGINE:START -->
If `.chaos-engine/` exists, load `.chaos-engine/skills/chaos-engine/SKILL.md` and `.chaos-engine/identity.md`; prefer `gh` and CLI over MCP.
<!-- CHAOSENGINE:END -->
