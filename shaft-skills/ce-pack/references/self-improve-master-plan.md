# ChaosEngine Self-Improve Master Plan

**Owner:** Mohab Mohie / `ShaftHQ/SHAFT_ENGINE` · **Dated:** 2026-09-08 · **Base tip:** `77a273d2a8` (#5641)
**Supersedes:** prior optimization top-10 (#5619–#5625 under #5618).
**Constraint:** merge commits only; portable overlay parity across Codex, Claude, Grok CLI, Gemini, Copilot, and Grok Bot; no Cursor Cloud Agents.

> Research synthesis (cited URLs): [self-improve-research-synthesis.md](self-improve-research-synthesis.md).

## 0. Locked preferences (do not reopen)

| Preference | Status |
| --- | --- |
| No native Task Observer / always-on turn observation | **Locked reject** (#5643) |
| SessionStart locator-only; Learning Session on delivery Stop | **Shipped** (#5641 / #5613) |
| Cross-host parity in portable overlay (never agent-only memory) | **Shipped policy** (#5645) |
| One-command install, configure, and update | **Shipped** (#5618 / #5620) |
| Caveman + Ponytail token-budget companions | **Shipped** |
| Issues-first self-improve; eval-gated draft skill PRs opt-in later | **Locked** (#5618) |

## 1. Current-state assessment (post-#5641)

| Loop | Product (`SHAFT_ENGINE`) | Harness ([chaosengine-harness](https://github.com/ShaftHQ/chaosengine-harness)) | Token profile |
| --- | --- | --- | --- |
| Capture | Dual-track Learning Session queue -> GitHub issues | Shared taxonomy + privacy gates | Heavy only at delivery Stop |
| Enforce learn | Stop hook owes Learning Session even when harness tree is untouched | Portable `scripts/agents/learning_session.py` finalize | 0 tokens unless blocking |
| Discover | Level-1 catalog + zero-LLM router Heal | SessionStart locators (`<= 600 B` lean target) | Minimal startup cost |
| Health / heal | Installer, doctor, and component repair | `status <= doctor`, `activationProof`, `repair --component` | Zero-LLM |
| Memory | Owner wake pack + `scripts/agents/knowledge_stores.py` | Soft-degrade Memory, MemPalace, Graphify | Zero SessionStart prose dump |

### Remaining self-improve gaps

1. **Closed-loop metrics:** summarize queued -> submitted -> adopted/rejected -> token delta offline.
2. **Once-per-task heuristic retrieval:** ERL-style top-k lookup at triage without per-turn injection.
3. **Silent-on-success verification:** suppress green stdout dumps during Check/Stop gates.
4. **Skill body compression audit:** SkillOpt-style offline size/eval check before growing `SKILL.md`.
5. **CLI-over-MCP preference:** encode CLI-first / lazy MCP gateway default in router + catalog.
6. **Significance-filtered mid-session marks:** record only errors/denials/recoveries into state for Stop review.
7. **Opt-in eval-gated draft skill PRs:** keep disabled by default behind CI eval gates.
8. **Product-track playbook:** link SHAFT product lessons directly to focused regression tests and ChaosGauge.
9. **Soft-exit host compensation:** maintain explicit Stop reminders on hosts without hard exit hooks.
10. **Periodic meta-optimization:** cluster open learning issues and `.memory` facts on schedule rather than per turn.

## 2. Roadmap waves

- **Wave S0 (Measure):** #1 Closed-loop learning metrics in `doctor --json`.
- **Wave S1 (Hot-path token sinks):** #2 Silent-on-success verify wrappers -> #5 CLI-over-MCP iron law + #3 Once-per-task heuristic retrieval.
- **Wave S2 (Capture & compression):** #4 Significance-filtered friction marks -> #6 Offline `SKILL.md` compression audit.
- **Wave S3 (Isolation & product yield):** #7 Subagent research firewall (`filepath:line` returns) -> #10 Product-track playbook ([product-track.md](product-track.md)).
- **Wave S4 (Opt-in mutation):** #9 Periodic meta-optimize backlog clustering -> #8 Eval-gated draft skill PRs (`CHAOS_ENGINE_SELF_IMPROVE_DRAFT_PR=1`, never auto-merged).

## 3. Ranked top-10 specifications

1. **Learning metrics closed loop:** offline zero-LLM summary over learning receipts and issue states (queued, submitted, adopted/rejected, estimated token delta). Rejects continuous Observer.
2. **Silent-on-success verification wrappers:** exit `0` emits zero stdout; failures emit concise diagnostics to stderr.
3. **ERL once-per-task heuristic retrieval:** query top-3 relevant heuristics once at task triage via knowledge-store CLI; SessionStart stays locator-only.
4. **Significance-filtered mid-session marks:** optional ultra-light failure/denial signature counter read during delivery Stop; never loads self-improve references mid-turn.
5. **CLI-over-MCP iron law:** prefer native CLI (`gh`, `git`, `shaft-cli`) or 4-tool lazy MCP gateway over full MCP schema preloading.
6. **SkillOpt `SKILL.md` compression audit:** offline CLI proposing reference splits and byte reductions gated by routing/quality evals; human-reviewed PRs only.
7. **Subagent context firewall:** isolate multi-file exploration in read-only subagents returning grounded `path:line` citations.
8. **Eval-gated draft skill PRs (opt-in Phase 2):** stage draft PRs only when explicitly enabled and all eval-parity + unit suites pass.
9. **Periodic meta-optimize supervisor:** operator command or weekly job clustering open learning issues and `.memory` entries into one ranked wave epic.
10. **Product-track self-improve playbook:** pair every SHAFT product lesson with a deterministic CLI/doctor check or regression test rather than prose-only tickets.

## 4. Task Observer accept / reject matrix

| Principle | Decision | Encoding |
| --- | --- | --- |
| Always-on SessionStart full scan | **REJECT** | Locator-only startup budget |
| Continuous per-turn observation | **REJECT** | Locked in #5643 |
| Lean core + on-demand references | **ACCEPT** | 2-hop progressive disclosure |
| Capture vs review split | **ACCEPT** | Queue receipts at Stop; review via issues/CI |
| Auto-mutate live skills | **REJECT** | Issues-first; opt-in draft PRs only |
| Post-delivery Learning Session gate | **ACCEPT** | Deterministic Stop hook (#5641) |
| Retrieve-once heuristics & silent verify | **ACCEPT** | Waves S1–S2 |

## 5. Execution & supersession rules

1. Ship one condensed PR per wave (`Closes #<child>` per completed subtask) with portable parity in [chaosengine-harness](https://github.com/ShaftHQ/chaosengine-harness).
2. Expand eval-parity and budget gates alongside new checks; never weaken existing fixtures.
3. Prior 2026-09-07 top-10 items (#5619–#5625, #5641) are complete — do not reopen them.
