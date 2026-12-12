# Agent skills map

**Humans:** repository map of coding-agent skills, playbooks, hooks, and validation gates.

**Agents:** do not work from this file. It is a map, not the territory. Load [AGENTS.md](../../AGENTS.md) and follow the canonical [ChaosEngine `chaos-engine/SKILL.md`](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/skills/chaos-engine/SKILL.md) plus [entrypoint.md](../../shaft-skills/ce-pack/entrypoint.md).

## Architecture & workflow owners

One always-loaded entrypoint (`AGENTS.md`, imported by `CLAUDE.md` and `GEMINI.md`, plus `.github/copilot-instructions.md`) routes work on demand so small tasks stay cheap:

- Router & conduct: [ChaosEngine](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/skills/chaos-engine/SKILL.md), [router contract](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/router-contract.md), [ethical conduct](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/ethical-conduct.md), [bot entry](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/bot-entry.md).
- Workflows & delivery: [execution workflows](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/execution-workflows.md), [delivery cycle](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/delivery-cycle.md), [research receipt](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/research-receipt.md), [retrieve-first](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/retrieve-first.md), [mobile-retro-harness.md](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/mobile-retro-harness.md).
- Optional local runtimes: [local-runtimes](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/skills/local-runtimes/SKILL.md), [local-agency](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/skills/local-agency/SKILL.md), [work-item](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/skills/work-item/SKILL.md).

## SHAFT contributor profile (`shaft-skills/ce-pack/`)

- [selected shaft profile](../../shaft-skills/ce-pack/entrypoint.md) · [shaft profile.json](../../shaft-skills/ce-pack/profile.json) · `shaft-skills/ce-pack/addon.json`
- [routing](../../shaft-skills/ce-pack/references/routing.md)
- [repository Graphify procedure](../../shaft-skills/ce-pack/references/graphify.md)
- [shaft profile: product track](../../shaft-skills/ce-pack/references/product-track.md)
- [shaft profile: self improve master plan](../../shaft-skills/ce-pack/references/self-improve-master-plan.md)
- [shaft profile: self improve research synthesis](../../shaft-skills/ce-pack/references/self-improve-research-synthesis.md)

### Repository playbooks

- [agent guidance](../../shaft-skills/ce-pack/references/playbooks/agent-guidance-boundary-guard.md)
- [PDCA](../../shaft-skills/ce-pack/references/playbooks/agentic-pdca-loop.md)
- [framework source](../../shaft-skills/ce-pack/references/playbooks/framework-source.md)
- [Java tests](../../shaft-skills/ce-pack/references/playbooks/java-tests.md)
- [CI failures](../../shaft-skills/ce-pack/references/playbooks/ci-failure-investigator.md)
- [flaky tests](../../shaft-skills/ce-pack/references/playbooks/flaky-test-stabilizer.md)
- [release and dependencies](../../shaft-skills/ce-pack/references/playbooks/release-dependency-guard.md)
- [MCP transport](../../shaft-skills/ce-pack/references/playbooks/mcp-transport-contract-auditor.md)
- [module boundaries](../../shaft-skills/ce-pack/references/playbooks/modular-boundary-auditor.md)
- [reports](../../shaft-skills/ce-pack/references/playbooks/allure-extent-report-operator.md)
- [public docs](../../shaft-skills/ce-pack/references/playbooks/public-behavior-docs-synchronizer.md)
- [UI design](../../shaft-skills/ce-pack/references/playbooks/shaft-ui-design.md)
- [marketing](../../shaft-skills/ce-pack/references/playbooks/shaft-marketing-ad-producer.md)
- [workstation local coding](../../shaft-skills/ce-pack/references/playbooks/workstation-local-coding-agent.md)

### SHAFT mastery chapters

- [Selenium BiDi](../../shaft-skills/ce-pack/references/shaft-mastery/selenium-bidi.md)
- [Allure internals](../../shaft-skills/ce-pack/references/shaft-mastery/allure-internals.md)
- [Appium mobile](../../shaft-skills/ce-pack/references/shaft-mastery/appium-mobile.md)
- [Maven release](../../shaft-skills/ce-pack/references/shaft-mastery/maven-release.md)
- [TestNG lifecycle](../../shaft-skills/ce-pack/references/shaft-mastery/testng-lifecycle.md)
- [MCP protocol](../../shaft-skills/ce-pack/references/shaft-mastery/mcp-protocol.md)
- [CI forensics](../../shaft-skills/ce-pack/references/shaft-mastery/ci-forensics.md)
- [Wait strategies](../../shaft-skills/ce-pack/references/shaft-mastery/wait-strategies.md)
- [Locator healing](../../shaft-skills/ce-pack/references/shaft-mastery/locator-healing.md)

## Product skill pack (`shaft-skills/`)

Published consumer pack with one discoverable entrypoint [`shaft-developer`](../../shaft-skills/shaft-developer/SKILL.md) and generated inventory [`shaft-skills/INVENTORY.md`](../../shaft-skills/INVENTORY.md). Specialist anchors: [shaft-mobile-env](../../shaft-skills/shaft-developer/references/specialists/mobile-runtime.md#local-environment), [shaft-browserstack-native](../../shaft-skills/shaft-developer/references/specialists/mobile-runtime.md#browserstack-app-automate), [shaft-ios-ipa-acceptance](../../shaft-skills/shaft-developer/references/specialists/mobile-runtime.md#ios-ipa-acceptance), [shaft-android-apk-select](../../shaft-skills/shaft-developer/references/specialists/mobile-runtime.md#android-apk-selection), [shaft-docs-hygiene](../../shaft-skills/shaft-developer/references/specialists/shaft-docs-hygiene.md), [shaft-mobile-retest-hygiene](../../shaft-skills/shaft-developer/references/specialists/mobile-retest-hygiene.md).

## Host entrypoints & user-harness deployment

Origin-tracked host files: `AGENTS.md`, `CLAUDE.md`, `GEMINI.md`, `.github/copilot-instructions.md`, `.github/instructions/framework-source.instructions.md`, and `.github/instructions/java-tests.instructions.md` ([install guide](https://github.com/ShaftHQ/chaosengine-harness/blob/main/docs/install.md)).

Deploy user-level host templates ([user-harness](../../scripts/agents/user-harness/README.md): `scripts/agents/user-harness/CLAUDE.md`, `scripts/agents/user-harness/settings.json`) via:

```bash
py -3 scripts/agents/sync_user_harness.py --check
```

## Supplemental agnix conformance

Weekly acceptance runs pinned agnix conformance via `scripts/ci/agnix_conformance.py` and `scripts/ci/agnix_conformance.json`, covered by `tests/scripts/test_agnix_conformance.py`.

## Runtime components & operational scripts

- Lifecycle & session guards: `scripts/agents/guard.py`, `scripts/agents/session_worktree.py`, `scripts/agents/learning_session.py`, `scripts/agents/reflection.py`, `scripts/agents/nightly_triage_receipt.py`, `scripts/agents/status_lease.py`, `scripts/agents/unattended_delivery.py`.
- Repository & PR operations: `scripts/agents/repository_context.py`, `scripts/agents/watch_pr_checks.py`, `scripts/agents/github_client.py`, `scripts/agents/pr_audit.py`, `scripts/agents/delivery_status.py`, `scripts/agents/issue_filing.py`, `scripts/agents/planning_contract.py`, `scripts/agents/chaos_engine_cli.py`, `scripts/agents/knowledge_stores.py`.
- Configs & manifests: `.mcp.json`, `mempalace.yaml`, `.claude-plugin/marketplace.json`, `.memory/config.json`, `.memory/schema/config.schema.json`, `.memory/schema/event.schema.json`, `.memory/schema/object.schema.json`, `.memory/schema/patch.schema.json`, `.memory/schema/relation.schema.json`.
- Mobile & CI helpers: [android_apk_select.py](../../scripts/mobile/android_apk_select.py), [ios_ipa_acceptance.py](../../scripts/mobile/ios_ipa_acceptance.py), `scripts/mobile/__init__.py`, `scripts/ci/merge_queue_awaiting_checks_heal.py`, `scripts/ci/ce_version.py`, `scripts/ci/flutter_emulator_preflight.sh`, `scripts/ci/run_ubuntu_flutter_emulator_e2e.sh`, `tools/repository-map/resolve_graph_out.py`, `tools/repository-map/resolve_mempalace.py`.

## Validation gates & contract test suites

Every harness element is reachable from the entrypoint, and the contract assertions themselves are unit tests.

```bash
py -3 scripts/ci/validate_agent_setup.py --skip-external
```

Validators and budgets: `.github/workflows/pr-gate.yml`, `scripts/ci/local_gate.py`, `scripts/ci/validate_agent_guidance.py`, `scripts/ci/always-loaded-budget.json`, `scripts/ci/agent_guidance_budget.json`, `scripts/ci/agent_harness_parity.json`, `scripts/ci/agent_ownership.json`, `scripts/ci/validate_agent_ownership.py`, `scripts/ci/validate_skills.py`, `scripts/ci/validate_agent_plugins.py`, `scripts/ci/assemble_shaft_skills_plugin.py`, `scripts/ci/harness_reachability.py`, `scripts/ci/watch_pr_checks.py`, `scripts/ci/worktree_hygiene.py`.

Contract test suites:
- Router & reachability: `tests/scripts/test_agent_router_contract.py`, `tests/scripts/test_agent_harness_portability.py`, `tests/scripts/test_agent_harness_adherence.py`, `tests/scripts/test_agent_harness_reachability.py`, `tests/scripts/test_agent_entry_reachability.py`, `tests/scripts/test_copilot_cli_hook.py`.
- Validators & budgets: `tests/scripts/test_validate_agent_guidance.py`, `tests/scripts/test_validate_agent_ownership.py`, `tests/scripts/test_validate_agent_plugins.py`, `tests/scripts/test_validate_agent_setup.py`, `tests/scripts/test_validate_skills.py`, `tests/scripts/test_assemble_shaft_skills_plugin.py`.
- Guards & worktrees: `tests/scripts/test_guard_lifecycle.py`, `tests/scripts/test_guard_nul_corruption.py`, `tests/scripts/test_guard_memory_worktree.py`, `tests/scripts/test_guard_documented_installer.py`, `tests/scripts/test_guard_external_corpus.py`, `tests/scripts/test_guard_pr_body_preflight.py`, `tests/scripts/test_guard_split.py`, `tests/scripts/test_session_worktree.py`, `tests/scripts/test_sync_user_harness.py`, `tests/scripts/test_worktree_hygiene.py`.
- Operations & product skills: `tests/scripts/test_repository_context.py`, `tests/scripts/test_watch_pr_checks.py`, `tests/scripts/test_github_client.py`, `tests/scripts/test_pr_audit.py`, `tests/scripts/test_delivery_status.py`, `tests/scripts/test_issue_filing.py`, `tests/scripts/test_planning_contract.py`, `tests/scripts/test_knowledge_stores.py`, `tests/scripts/test_resolve_graph_out.py`, `tests/scripts/test_resolve_mempalace.py`, `tests/scripts/test_shaft_skills_content.py`, `tests/scripts/test_shaft_skill_cli_examples.py`, `tests/scripts/test_shaft_skill_tool_caches_ci.py`, `tests/scripts/test_shaft_skill_quality.py`, `tests/scripts/test_shaft_skill_routing_eval.py`.
