# SHAFT skill routing

Choose one row from the user's immediate requested output. Load no adjacent
skill preemptively. For a multi-stage request, finish and verify one output,
then return here and choose the next row. If no row fits, the result is no skill. Do not load the nearest skill.

Use `shaft-execution-modes` below when deciding between MCP vs `shaft-cli --stateless` vs `shaft-cli --session` or `headed` vs `headless` before starting work.

## Product stages (Design, Automation, Reporting)

SHAFT's CLI, MCP, and agentic installer share three product stages (#5943): Design (`design_*` / `shaft-cli design`), Automation (`capture_*` / `shaft-cli capture` / `shaft-cli codegen` — never invent a client-only recording protocol), and Reporting (`report_*` / `shaft-cli report` + `shaft-cli doctor`, keeping Healer and Doctor flake analytics in Stage 3). Prefer `shaft-cli` (`0 B` MCP overhead) or `--client` gateway mode (`SHAFT_MCP_TOOLSETS=gateway`, including ChaosEngine sessions) over unscoped MCP configs.

## Lifecycle specialists

| Immediate output | Load exactly this reference |
| --- | --- |
| Testable requirements, acceptance criteria, gaps, or traceability | [shaft-requirements-analysis](specialists/requirements-analysis.md) |
| Map requirements, scenarios, and automation coverage status | [journey-coverage-map](specialists/journey-coverage-map.md) |
| Test strategy, scope, risk, estimates, schedule, entry, or exit criteria | [shaft-test-planning](specialists/test-planning.md) |
| Manual or automatable test cases, scenarios, steps, or expected results | [shaft-test-case-design](specialists/test-case-design.md) |
| Test datasets, factories, privacy, reset, or cleanup rules | [shaft-test-data-design](specialists/test-data-design.md) |
| Browser, device, service, dependency, configuration, or environment readiness | [shaft-test-environment](specialists/test-environment.md) |
| Run approved tests and capture trustworthy execution evidence | [shaft-test-execution](specialists/test-execution.md) |
| Monitor progress, gates, coverage, duration, retries, or execution health | [shaft-test-monitoring](specialists/test-monitoring.md) |
| Close a cycle: exit criteria, residual risk, archive, testware retirement, handover, or lessons | [shaft-test-completion](specialists/test-completion.md) |
| Allure failure analysis of one consistent failed or broken result and its root cause | [`shaft-failure-analysis`](specialists/failure-analysis.md) |
| Diagnose inconsistent pass/fail outcomes under equivalent conditions | [shaft-flaky-test-analysis](specialists/flaky-test-analysis.md) |
| File or improve a reproducible product defect report | [shaft-defect-reporting](specialists/defect-reporting.md) |
| Produce an engineering-facing execution or failure report | [shaft-execution-reporting](specialists/execution-reporting.md) |
| Produce a business-facing quality, risk, or release decision report | [shaft-stakeholder-reporting](specialists/stakeholder-reporting.md) |
| Design or assess WCAG, keyboard, assistive-technology, or mobile accessibility tests | [shaft-accessibility-testing](specialists/accessibility-testing.md) |
| Design performance, security, reliability, compatibility, recovery, or other quality tests | [shaft-nonfunctional-test-design](specialists/nonfunctional-test-design.md) |

## Implementation specialists

These skills own implementation detail; lifecycle skills must hand off instead
of duplicating their guidance.

| Immediate output | Load exactly this reference |
| --- | --- |
| Implement or repair automated SHAFT test code | [shaft-automated-test-authoring](specialists/automated-test-authoring.md) |
| Design or refactor page/component objects | [shaft-page-objects](specialists/page-objects.md) |
| Compose or correct SHAFT fluent chains | [shaft-fluent-api](specialists/web-actions.md#fluent-chains) |
| Identify, rank, verify, or repair element locators | [shaft-locator-design](specialists/locator-design.md) |
| Use SHAFT browser or element actions | [shaft-web-actions](specialists/web-actions.md) |
| Automate native Windows, macOS, or Linux desktop windows, OCR, or image matching | [shaft-desktop-automation](specialists/desktop-automation.md) |
| Test a CLI product under test, SSH command, or workspace file (PDF/CSV/Excel) | [shaft-terminal-and-file-testing](specialists/terminal-and-file-testing.md) |
| Use SHAFT mobile or touch actions | [shaft-mobile-actions](specialists/mobile-actions.md) |
| Set up or repair local mobile JDK/Appium/SDK/emulator | [shaft-mobile-env](specialists/mobile-runtime.md#local-environment) |
| Configure BrowserStack App Automate native runs | [shaft-browserstack-native](specialists/mobile-runtime.md#browserstack-app-automate) |
| Gate an iOS IPA before cloud upload | [shaft-ios-ipa-acceptance](specialists/mobile-runtime.md#ios-ipa-acceptance) |
| Choose universal vs ABI-split Android APK | [shaft-android-apk-select](specialists/mobile-runtime.md#android-apk-selection) |
| Keep plan/journey/issue docs vocabulary and hours consistent | [shaft-docs-hygiene](specialists/shaft-docs-hygiene.md) |
| Triage mobile retest map/picker/bytecode/journal failures | [shaft-mobile-retest-hygiene](specialists/mobile-retest-hygiene.md) |
| Implement SHAFT API tests | [shaft-api-testing](specialists/api-testing.md) |
| Implement SHAFT database tests | [shaft-database-testing](specialists/database-testing.md) |
| Inspect, validate, or resolve SHAFT properties, profiles, or secret hygiene | [shaft-properties-and-profiles](specialists/properties-and-profiles.md) |
| Implement element, browser, API, or other SHAFT assertions | [shaft-assertions](specialists/assertions.md) |
| Search and ground syntax in the current official SHAFT guide | [shaft-guide-search](specialists/cli.md#guide-search) ([command forms](shaft-cli-commands.md)) |
| Record and playback of a live web or mobile flow | [`shaft-test-recording`](specialists/test-recording.md) |
| Code generation from a persisted recording | [`shaft-recording-codegen`](specialists/recording-codegen.md) |
| Preview, guardrail-check, apply, or verify a generated change | [shaft-change-verification](specialists/change-verification.md) |

## Tool specialists

| Immediate output | Load exactly this reference |
| --- | --- |
| Select or call an interactive, stateful, exploratory SHAFT MCP capability | [shaft-mcp](specialists/mcp.md) |
| Select or run a deterministic one-shot SHAFT CLI command | [shaft-cli](specialists/cli.md) |
| Choose MCP vs CLI, `--stateless` vs `--session`, or `headed` vs `headless` display mode | [shaft-execution-modes](specialists/execution-modes.md) |

When the requested output is generated test code from a natural-language web,
mobile, or API scenario and no persisted recording exists, load
[shaft-test-recording](specialists/test-recording.md) first. After the recording is persisted and replay-proven,
return here and load [shaft-recording-codegen](specialists/recording-codegen.md). Do not send that request to
`shaft-automated-test-authoring`.

Do not infer exact MCP names, parameters, or CLI flags from this map. Resolve
them from [shaft-mcp-tools.md](shaft-mcp-tools.md) ([tools-web-desktop.md](tools/tools-web-desktop.md),
[tools-mobile.md](tools/tools-mobile.md), [tools-api-db-cli.md](tools/tools-api-db-cli.md),
[tools-design-capture-report.md](tools/tools-design-capture-report.md)), [mcp-cache.md](mcp-cache.md),
[cli-cache.md](cli-cache.md), [shaft-cli-commands.md](shaft-cli-commands.md),
[mobile-session-policy.md](mobile-session-policy.md), and [sources.md](sources.md).
`shaft` is an accepted alias of the `shaft-cli` launcher.

## Design stage tools (#5943)

Curated MCP `design_*` tools share CLI `shaft-cli design` aliases:

- `design_ingest` / `shaft-cli design ingest` — story and AC ingest
- `design_analyze` / `shaft-cli design analyze` — testability analysis
- `design_gherkin_draft` / `shaft-cli design gherkin` — declarative Gherkin draft
- `design_examples` / `shaft-cli design examples` — Scenario Outline examples
- `design_lexicon` / `shaft-cli design lexicon` — ubiquitous-language catalog
- `design_coverage` / `shaft-cli design coverage` — requirement-to-scenario coverage
- `design_lint` / `shaft-cli design lint` — Gherkin quality lint
- `design_gap_map` / `shaft-cli design gap-map` — fluent API gap map
- `design_readiness` / `shaft-cli design readiness` — Ready / Needs questions gate
- `design_handoff` / `shaft-cli design handoff` — approved pack into Automation

Missing MCP for live design analyze fails with standard CLI recovery. Gherkin is a review artifact; Java remains SoT.

## Reporting history (S3-01)

Use MCP `report_history` / CLI `shaft-cli report history` for cross-run Allure history in Reporting (distinct from HealingHistoryStore, #3315). Honor `allure.accumulateHistory`; never replace the allure-results root.

Use MCP `report_flake` / CLI `shaft-cli report flake` for dual flake definitions (retry-hidden vs transitions; never collapsed, #5968).
Use MCP `report_clusters` / CLI `shaft-cli report clusters` for unique-error clustering by Doctor signature keys (no cloud ML, #5969).
Use MCP `report_heal` / CLI `shaft-cli report heal` for HealingDecision counts with persist-on-pass review gate (reuse `healer_run_failed_test`, #5972).
Use MCP `doctor_cause_label` / CLI `shaft-cli doctor cause-label` to manage local gitignored Doctor defect labels (PRODUCT/TEST/ENVIRONMENT/LOCATOR/TIMING, #5971).

## Reporting stage views (S3-10)

- `report_open` / `report_summary` — unified Reporting stage open and summary views.
- `report_smart_tags` / `shaft-cli report tags` — New / Always-failing / Flaky / Regressed / Fixed (#5975).
- `report_mute` / `shaft-cli report mute|unmute|mutes` — local flake mute with recover lifecycle (#5974).
- CI shard merge uses `shaft-cli call report_merge_shards`.

## Token use and completeness (#6909)

- Load one specialist reference; do not open a second skill in the same turn.
- Do not paste MCP JSON schemas into the prompt; call tools by exact name.
- Return bounded summaries, not raw page source, accessibility XML, or screenshot bytes.
- Load `ce-pack` mastery chapters only when named by the selected playbook, and stop reading once the matching practice is found.
- Keep descriptions inside the context budget; do not duplicate playbooks in `SKILL.md` or load every playbook for completeness.
- Completed actions name the SHAFT API, proving evidence, and failure condition; assertions name element and expected state.
- Never copy session auth tokens into logs, commits, or skills.
- Stop at the first unique locator tier; never add a coordinate fallback.
