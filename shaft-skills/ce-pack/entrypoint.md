# SHAFT project profile

Follow `.chaos-engine/skills/chaos-engine/SKILL.md`; [profile.json](profile.json). Stores: `scripts/agents/knowledge_stores.py`, `tools/repository-map/resolve_mempalace.py`, [graphify](references/graphify.md). Watch: `scripts/ci/watch_pr_checks.py`; reflect: `.chaos-engine/references/harness-learn.md#reflection-checkpoints`.

- `ShaftHQ/SHAFT_ENGINE` (`main`); Task branches use `ChaosEngine/*` off fetched `origin/main`; done = merged.
- Keys, owner email attribution, sharing: `~/.config/chaos-engine/authorizations.md`; else ask before signing as, attributing to, or sharing for the owner.
- Never trigger `E2E Tests`/`Local E2E Tests`; user-facing edits open a PR on `ShaftHQ/shafthq.github.io` (`master`).
- Routes: [references](references/routing.md); local: [workstation local coding agent](references/playbooks/workstation-local-coding-agent.md).

## Multi-ticket assignment orchestration

two or more SHAFT issues in one owner request **are** orchestration. Do not wait for the owner to say "orchestrate".

- Load every assigned ticket (and linked/deferred children) before grouping or dispatching.
- Use fewest PRs that still keep one problem per issue (`Closes #N` per completed subtask).
- Main session orchestrates: status, owner commands, review, merge. It does not implement product or guidance chunks.
- Remaining chunks run one at a time, ordered by dependency then priority.
- Post-merge, destroy that writer and start the next from a fresh `ChaosEngine/*` branch off fetched `origin/main`.
