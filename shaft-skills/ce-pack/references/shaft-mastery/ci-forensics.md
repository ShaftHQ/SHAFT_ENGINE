# GitHub Actions CI Forensics

## Triage method (proven on multi-job red runs)
1. Pull logs with `gh run view <id> --log` / `--log-failed`; never diagnose
   from the UI summary alone.
2. Group failures by EXACT exception signature first — a 10-job red run is
   usually 2-3 signatures plus noise (PR #3408: 4 jobs one signature, 2
   another, 3 unique).
3. Classify each group: code defect / stale-already-fixed (check merge
   timestamps vs run trigger time) / external provider or target-site
   incident (curl the target live; check the same test's pass history).
4. Only then fix — one root cause per commit, workflow-level fixes get extra
   verification (higher blast radius than app code).

## Signals that lie
- `workflow_run` conclusion `success` ≠ delivery: job-level `if:` skips
  count as success.
- Releases created with the default `GITHUB_TOKEN` emit NO release event
  (anti-recursion) — downstream `on: release` workflows silently never run.
- A job can stay green while a post-test teardown step OOMs/crashes
  (post-test bookkeeping isn't test failure) — read to the END of logs of
  "passing" jobs when hunting incidental defects.
- Fail-fast pipelines mask later-stage bugs: after fixing failure N, expect
  a NEW failure at stage N+1 that no run has ever reached before.

## SHAFT-specific gates
PR-blocking: CodeQL + dependency-review, shaft-pilot-release. E2E suites run on their existing nightly schedules; the
guidance validator is manual. So "CI is green" on a PR proves much less than
it suggests — run `scripts/ci/local_gate.py` (changed-module verify) and the
relevant scoped tests yourself.

## Workflow YAML edits
- Parse with PyYAML locally before pushing (syntax + step order).
- Unawaited elevated `Start-Process` in PowerShell steps returns instantly —
  poll for the real readiness condition, never trust step exit.
- Keep diagnostic artifacts alive on failure: `Receive-Job` before
  `Stop-Job`, upload logs in `if: always()` steps.
- Sharded runs: merge via explicit post-step (SHAFT: `report_merge_shards`,
  `assemble_shard_blob.py`) — shard-local reports alone hide cross-shard
  patterns.

## Nightly-only E2E execution
Agents never manually start, rerun, or replace `E2E Tests` or `Local E2E Tests`,
including targeted dispatches. Prove a fix with the smallest directly affected
local headless test or local composite-action replay, then use exact-head PR
checks as the delivery gate. Existing scheduled nightly workflows are the sole
E2E execution owner. Agents may inspect scheduled results and fix failures;
they do not wait for, trigger, or substitute remote E2E proof.

## Local guard replay — prove a composite action's shell logic without dispatch (#4119)
This proves a *workflow-level guard* locally without running any remote job.
A composite action's `run:` step is plain shell once GitHub's
`${{ inputs.* }}` templating is peeled off — extract, parameterize, fixture,
replay.

## Error Prone upgrade & baseline ceiling playbook
- `.github/errorprone-baseline.json` is shrink-only (`scripts/ci/harness_pr_gate.py` `_CEILING_PATHS` blocks raising it).
- On `error_prone_core` / `nullaway` bumps in `pom.xml`, run `mvn --batch-mode -Perrorprone -pl <modules> -am install -DskipTests -Dmaven.javadoc.skip -Dgpg.skip` and `python3 scripts/ci/errorprone_ratchet.py errorprone.log --modules <modules>`.
- Fix real bugs in Java source; for newly introduced broad style checks (e.g. `IfChainToSwitch`, `MixedMutabilityReturnType`), configure `-Xep:<CheckName>:OFF` in `pom.xml` (`errorprone` profile) instead of raising the baseline.

1. Extract the step's shell body verbatim (e.g. `.github/actions/post-test-report/
   action.yml`'s "Write Summary and Check Test Results" step, id
   `collect_results`, action.yml:119-252).
2. Parameterize every `${{ inputs.<name> }}` token as a same-named shell
   variable (`${{ inputs.module-directory }}` -> `$MODULE_DIR`,
   `${{ inputs.job-name }}` -> `$JOB_NAME`) with one `sed` pass — no YAML or
   Actions runtime involved.
3. Default `$GITHUB_STEP_SUMMARY` / `$GITHUB_OUTPUT` to `/dev/null` when unset:
   the script appends to them unconditionally, and GitHub sets them but a
   local shell doesn't.
4. Build a fixture tree from a real run's own evidence, one directory per
   candidate input value: an `allure-results/*-result.json` file per scenario
   and an `allure-report/summary.json` carrying the real totals. Directories
   the guard should find nothing in are simply absent — that absence is the
   condition under test.
5. Run the extracted script once per candidate input value and read the exit
   code and printed summary line. No runner queue or waiting.

Proven this way for #4119: `MacOSX_Safari_Cucumber_BrowserStack`'s 13 Cucumber
scenarios actually land under `shaft-engine/` (its `-Dtest` selector only
matches shaft-engine's `cucumberTestRunner.CucumberTests`, pulled in via
`-am`), never under the job's own `-pl` target `shaft-browserstack/`.
Replaying action.yml's guard (RESULT_COUNT at action.yml:149-155, the
no-summary branch at action.yml:239-243) against a fixture built from that
real 13-passed evidence:
- `MODULE_DIR=shaft-browserstack` (the #4079 override, matching `-pl` rather
  than where output actually lands) — `Allure Report Summary: Total=0,
  Passed=0, Failed=0, Broken=0, Skipped=0` then `::error::No Allure summary
  was generated for shaft-browserstack, and shaft-browserstack/allure-results
  does not exist.`, exit 1: the exact false failure #4119 reported on a fully
  passing run.
- `MODULE_DIR=shaft-engine` (the default at action.yml:33; e2eTests.yml:754-760
  no longer overrides it, fixed by #4135) — `Allure Report Summary: Total=13,
  Passed=13, Failed=0, Broken=0, Skipped=0` then `All tests passed according
  to Allure report.`, exit 0.

Generalizes to any composite-action guard: peel the templating, fixture the
filesystem state the shell actually branches on, and replay. Scheduled
nightly owns any later remote E2E evidence.
