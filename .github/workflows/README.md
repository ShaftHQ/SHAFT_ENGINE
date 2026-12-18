# GitHub Actions workflow map

**Humans:** repository-local inventory of `.github/workflows/` triggers. Public release architecture lives in the [maintainer guide](https://docs.automatest.org/docs/maintainers/overview).

**Agents:** load [AGENTS.md](../../AGENTS.md) before changing workflows. This page is an inventory, not policy; skip it unless the task touches `.github/workflows/`.

## Delivery relationships

- Pull requests trigger `pr-gate.yml`, `release-note-governance.yml`, `security.yml` (Java/POM paths), and `shaft-pilot-release.yml` (release paths).
- Pushes to `main` trigger `pr-gate.yml` and `mavenCentral_cd.yml`, which fans out to `publishJavaDocs.yml`, User Guide dispatch, and a `BOT_TOKEN` GitHub Release (`GITHUB_TOKEN` releases do not trigger downstream workflows) consumed by `publish-shaft-mcp.yml` -> `deploy-shaft-mcp.yml`.
- `workflow_run` listeners bind to upstream workflow `name` strings (**Maven Central Continuous Delivery**, **Publish shaft-mcp Distributions**, **Setup Lock Pins**, and coverage producers); update listeners in the same commit when renaming.

## Active inventory

| File | Trigger | Responsibility |
|---|---|---|
| `pr-gate.yml` | PR (non-label), push to `main`, `merge_group` | Required path-aware gate: docs boundaries, agent guidance, unit shards, plugin/CLI checks, Capture E2E, dependency review, template coupling. |
| `setup-lock-pins.yml` | PR touching setup locks/planners | Verifies `*SetupPlanner.java` SHA-256 pins match Appium `package-lock.json`; uploads advisory/pin patch artifact on same-repo Dependabot PRs. |
| `setup-lock-pins-push.yml` | `workflow_run` of Setup Lock Pins | Applies verified `*SetupPlanner.java` and Appium `package-lock.json` patch as data (no PR code execution) and pushes with `BOT_TOKEN`. |
| `dependabot-auto-merge.yml` | 20m `schedule`, manual, `PR Gate` `workflow_run` | Read-only merge-queue audit + throttled zero-check retrigger on schedule/dispatch; enables Dependabot auto-merge via `BOT_TOKEN` after `PR Gate` succeeds unless `dependabot-hold` is set (#8471). |
| `installer-macos-rerun.yml` | PR `labeled` | Re-runs newest head PR Gate when `ci:full`, `ci:capture-e2e`, or `ci:cli-windows` is added. |
| `release-note-governance.yml` | PR (incl. label/body), push to `main`, `merge_group` | Required `Release-note governance` check: single classification label, template hygiene, and renderer tests. |
| `copilot-setup-steps.yml` | manual; push/PR touching itself | Copilot cloud setup job opening the pending ChaosEngine research receipt before first agent read. |
| `chaos-gauge-public-canary.yml` | manual | Runs one excluded two-arm ChaosGauge canary with private draft evidence retention. |
| `security.yml` | Java/POM PR, push to `main`, weekly, manual | CodeQL Java static security analysis. |
| `shaft-pilot-release.yml` | release PR, nightly, manual | Rehearses release contract, consumer fixtures, Capture, MCP transports, container, and dry-run prep. |
| `mavenCentral_cd.yml` | release push to `main`, manual | Signs, publishes, attaches SBOM + SLSA provenance (verify via `gh attestation verify <jar> --repo AutomatestHQ/shaft`), releases, and dispatches docs. |
| `maven-central-reconcile.yml` | manual only | Completes a partially published immutable Maven Central version (dry-run default). |
| `prepare-release-pr.yml` | manual only | Updates dated reactor/tool versions and opens the release PR. |
| `publishJavaDocs.yml` | successful Maven Central CD, manual | Publishes aggregate JavaDocs to the `javadoc` branch. |
| `publish-shaft-mcp.yml` | published GitHub release, manual | Publishes `shaft-mcp` container images and registry metadata. |
| `deploy-shaft-mcp.yml` | successful MCP distribution workflow, manual | Deploys configured `shaft-mcp` endpoints and records provider handoffs. |
| `codecoverage-failure-notifier.yml` | completed coverage workflow on `main` | Consolidates coverage upload failures into one tracking issue. |
| `epic-autoclose.yml` | issue closed, manual | Closes eligible `ce-program-epic` epics once all GitHub sub-issues close. |
| `e2eTests.yml` | nightly (`01:00 UTC`), manual | Hosted database, API, browser, mobile, visual, video, Cucumber, and JUnit E2E suites. |
| `e2eLocalTests.yml` | nightly (`01:00 UTC`), manual | Windows and macOS local browser and desktop E2E suites. |
| `lambdatestTests.yml` | manual | Serial LambdaTest app upload plus native mobile and desktop suites. |
| `shaft-mcp.yml` | nightly (`01:00 UTC`), manual | Public installer matrix, MCP packaging, coverage, and container smoke. |
| `live-tools-nightly.yml` | nightly (`03:30 UTC`), manual | Live `shaft-cli` tool invocations outside PR Gate. |
| `trace-viewer-acceptance.yml` | trace PR, push to `main` | Playwright trace parity across engines and offline Chromium viewer checks. |
| `agent-plugin-acceptance.yml` | weekly, daily (3-OS installer), manual | Native-client routing, external guardrail corpus, agnix conformance, and 3-OS installer acceptance. |
| `update-selenium-grid-versions.yml` | weekly, manual | Updates Selenium Grid image tags and opens a validated PR. |
| `upstream-watch.yml` | weekly, manual | Audits CI/runtime pins against upstream stable releases and files/updates a tracker issue. |
| `pr-time-to-merge.yml` | weekly, manual | Tracks median/p90 last-commit-to-merge minutes (>16m opens `ci-pr-time`), Codacy, and Codecov trends (`ci-quality`). |
| `mutation-weekly.yml` | weekly, manual | Full per-module PIT mutation report (`-Ppitest`); PR Gate runs diff-scoped PIT. |
| `fuzz-weekly.yml` | weekly, manual | Time-boxed Jazzer parser fuzzing (`com.shaft.fuzz.*`); PR Gate replays seeds via `ParserFuzzSeedsUnitTest`. |
| `perf-weekly.yml` | weekly, manual | Standalone `benchmarks/jmh` hot-path benchmarks (>15% regression opens tracker issue). |
| `docs-links.yml` | PR (`**.md`), weekly, manual | Checksum-verified `lychee` internal Markdown link check on PRs and external link sweep weekly. |
| `pr-title-lint.yml` | PR | Advisory conventional `type(scope): subject` title check (never blocks). |
| `archify-advisory.yml` | PR (`**.java`, `**/pom.xml`), manual | Required `archify` static Java analysis ratchet via `scripts/ci/archify_ratchet.py` and `.github/archify-baseline.json` (`#8358`). |
| `spotbugs-nightly.yml` | nightly, manual | Full-reactor SpotBugs + FindSecBugs (`-Pspotbugs`) SARIF scan ratcheted against `.github/spotbugs-baseline.json`. |
| `quarantine-nightly.yml` | nightly, manual | Runs `quarantine`-tagged `shaft-engine` tests excluded from PR Gate. |

`validate_quality_configuration.py` fails if any active `*.yml` workflow is missing from this table.

## Scheduling and trigger contracts

- `pr-gate.yml` has no `workflow_dispatch` (requires a PR/push diff) and cancels superseded PR runs only; `main` pushes run to completion and `Main red reaction` manages rolling `ci-main-red` issues without auto-reverting.
- `Unit Tests (shaft-engine-shard-1..5)` split `-Dtest` selectors via `scripts/ci/shard_test_selector.py` and verify `TEST-*.xml` / `testng-results.xml`.
- Agent Guidance Gate runs concurrently via `harness_pr_gate.py --jobs 6` and `scripts/ci/unittest_shard.py`.
- `merge_group` runs PR-tier checks on `pr-gate.yml` and `release-note-governance.yml` (skipping label checks already verified on the PR).
- Post-merge opt-in labels resolved by `scripts/ci/chaos_installer_tier.py`: `ci:capture-e2e` (Capture Browser E2E), `ci:cli-windows` (`shaft-cli` on `windows-2025`), and `ci:full` (all post-merge legs).
- ChaosEngine installer source moved to `AutomatestHQ/chaos-engine` (#8057); this repo retains forwarding shims `chaos-engine/install.sh` and `chaos-engine/install.ps1`.
- Agent-plugin native evidence has a 900-second execution budget; routing stops after 600 seconds, setup reserves 120 seconds for cleanup, and cleanup keeps 60 seconds for artifact writing.
- The agnix job validates staged plugin copies in a no-network, read-only, nonroot container and fails closed on new errors.
- `mavenCentral_cd.yml` runs `verify_public_shaft_mcp_installer` (`ubuntu-22.04`, `windows-2025`) as a blocking gate before `announce_release`, while `verify_public_shaft_mcp_installer_macos` (`macos-15`, `continue-on-error: true`, `timeout-minutes: 15`) runs in parallel so transient macOS runner queue contention never stalls core releases. `pr-gate.yml` (`installer-verify` -> `summary`, parallel `installer-verify-macos` on `macos-15` with `continue-on-error: true` and `timeout-minutes: 10`) and `shaft-mcp.yml` (`installer-script-tests` -> `package-and-smoke`, parallel `installer-script-tests-macos` on `macos-15` with `continue-on-error: true` and `timeout-minutes: 10`) follow the same non-blocking pattern (#8468). Every `macos-*` job in all workflows must declare an explicit `timeout-minutes` enforced by `scripts/ci/validate_workflow_timeouts.py`.

## Shared coverage actions & safe editing

- `.github/actions/upload-jacoco-coverage`: discovers `jacoco.exec`, renders XML, and uploads reports on `main` (`continue-on-error: true` on required PR Gate legs).
- `.github/actions/post-test-report`: uploads E2E coverage, packages Allure artifacts, and derives test verdicts.
- `.github/actions/notify-codecoverage-failure`: files/updates the consolidated coverage issue.

Before editing workflows: check `workflow_run`/`release` name consumers, keep `pr-gate.yml` path filters aligned with leg inputs, mirror release module lists across `shaft-pilot-release.yml` and `mavenCentral_cd.yml`, and run `py -3 scripts/ci/validate_quality_configuration.py` plus `py -3 scripts/ci/validate_agent_setup.py --skip-external`.
