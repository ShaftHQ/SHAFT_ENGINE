# Test execution

Use when executing approved SHAFT tests with controlled scope, preflight checks, deterministic configuration, evidence, status reconciliation, and cleanup.

Emulator cold-boot, memory pressure, and the one-device Appium rule: [mobile session policy](../mobile-session-policy.md).

## Ten practices

1. Confirm the approved scope, build, plan version, configuration, environment, data, and execution authority. [`ISTQB-CTFL`, `ISTQB-TM`]
2. Run readiness checks and record blockers before starting tests, not after ambiguous failures appear. [`GOOGLE-SRE-MONITORING`, `SHAFT-REPORTING`]
3. Preserve prior evidence according to retention policy and keep each launch's artifacts attributable. [`ALLURE-RESULTS`, `ALLURE-STABILITY`]
4. Execute the smallest risk-revealing scope first, then expand only when its entry gate passes. [`ISTQB-TM`, `SELENIUM-PRACTICES`]
5. Use controlled, reproducible, headless execution by default; use headed, device, cloud, or external runs only when scope requires and authority permits. [`SHAFT-GUIDE`, `APPIUM`]
6. Record test, build, commit, environment, data, time, duration, worker, and configuration identity. [`ISTQB-CTFL`, `ALLURE-RESULTS`]
7. Capture sufficient logs, steps, assertions, screenshots, traces, and attachments while redacting sensitive values. [`SHAFT-REPORTING`, `ALLURE-RESULTS`]
8. Preserve passed, failed, broken, skipped, unknown, blocked, and not-run distinctions; never collapse them into pass. [`ALLURE-RESULTS`, `ISTQB-CTFL`]
9. Make retries and manual reruns visible, keep every attempt, and never use a later pass to erase an earlier failure. [`ALLURE-STABILITY`]
10. Reconcile selected, started, completed, and status totals against exit criteria before declaring the run complete. [`ISTQB-TM`, `ALLURE-RESULTS`]

## Examples

- Run one changed login method headlessly, inspect its populated Allure result, then run the affected class.
- Execute negative API contract cases against a versioned build and preserve request/response evidence with secrets masked.
- Run an approved mobile matrix while recording device, OS, orientation, app build, capability, and attempt identity.

## Boundary case

- Refuse destructive production tests, unapproved external suites, or hidden reruns; return the required authority, safety control, or missing precondition.

## Output

BrowserStack: `browserStack.buildName`/`projectName` group sessions; use one
build name per app build or CI run. The generated `browserstack.yml` never holds
credentials (SDK reads `BROWSERSTACK_USERNAME`/`BROWSERSTACK_ACCESS_KEY`); still
check `git status` after a cloud run. Cloud runs use the provider video, not
Appium `videoParams_recordVideo`.

Return the exact command or tool operation, scope, identities, reconciled
status counts, artifacts, retries, blockers, and exit-criterion result.

## Execution class

- The default run is the test being fixed: that method, or that class when a method cannot be selected. A full language and platform matrix runs only when the consumer's written delivery contract names those cohorts. Call that matrix a consumer contract, not the SHAFT default.
- Do not restart a cohort whose code and device are unchanged and whose result is already classified. An unclassified skip or a partial session is not packaged.
- The verdict is the Surefire or TestNG report. Maven exit 0 is not success when `testFailureIgnore` is set.
- Select tests with `-Dtest` (`Class#method`, or a comma-separated class list) or a `suiteXmlFiles` value the project already owns. Do not add a TestNG XML file. Do not separate classes with `+`.
- Rerun failures only; never rerun passed tests to be safe. [`scripts/rerun-failures.sh`](../../scripts/rerun-failures.sh) reruns TestNG's generated `target/surefire-reports/testng-failed.xml` with the suite and test names restored, so Allure merges attempts under one `parentSuite`. It keeps passed and named-blocked results, archives every attempt under `target/attempts/`, and falls back to the whole suite when `testng-failed.xml` is missing. The rerun file is generated under `target/`; it is not a project TestNG XML.
- Do not poll a long suite with short waits. One watcher reports a cohort copy or device loss.
- A non-blank `withCustomReportMessage` is on the thrown `AssertionError`. A raw driver exception still needs the defect id on that throwable.
- A later run deletes `allure-results` when `allure.cleanResultsDirectory` is true (the default). Keep a previous cohort by setting that property false for the next run, or by copying the directory into the project workspace first (for example `target/allure-results-kept`). A copy outside the project is not the supported keep path.
- A retest of an open defect uses `--force` (or an equivalent retest mode). Exit 6 is not evidence the defect is still valid or closed. Change verification may still skip a method whose fingerprint already passed. A status refresh must not treat that skip as a pass or a fail of the defect (#7946).
- Surefire `plexus-classworlds` children of one flock-held Maven (`run-local.sh`, `run-ios.sh`, or `run-one.sh`) are not a second session. Refuse a second flock waiter or a second launcher outside that lock. A foreign `/tmp/SHAFT_ENGINE-wt-*` compile is waited, not killed (#7944).
- Decode base64 report blobs before a secret scan. A hit blocks publish and must not echo the secret. A plaintext grep is not success. Checking `browserstack.yml` is not that scan (#6826 stays: that file must not hold credentials).
- A delivery set is finished when each result passed, failed with a named id, or was blocked with a named id. An all-green filter must not build that report. Scenario status Done in the journey coverage map still means a passing run. That sentence is unchanged. An unclassified skip is not finished.
- Fix loop: verify each fixed test alone (`-Dtest=Class#method`) until it passes alone. No full-suite or whole-suite failure reruns while any failure is unverified; when every failure passes alone, run the suite once for evidence (#7082).
- Before analysing a rerun, confirm it ran the fixed code: the build sha or class compile time in its report matches the commit under test. A result from a stale build says nothing about the fix (#7084, #7087).

## Zero-Test Guard, Repo-Scoped Maven Lock & Mock-Proxy Teardown (#8281, #8290)

- **Never accept `0` executed tests as green (`#8290`):** Always pass `-DfailIfNoTests=true -Dsurefire.failIfNoSpecifiedTests=true` on single-method or slice runs (`-Dtest=Class#method`) and assert `total > 0` in wrapper scripts (`rerun-failures.sh` exits `2` when `total <= 0`).
- **Repo- and device-scoped concurrency (`#8281`):** Never use bare global `pgrep -f plexus-classworlds` across unrelated repositories. Scope busy detection to `$ROOT` (plus shared `~/.m2` `install` writes or `-Dmaven.repo.local=<repo>/.m2`) and acquire an exclusive `flock` per workspace and `$ANDROID_SERIAL`.
- **Bounded mock-proxy port release (`#8281`):** After `kill "$pid"` on local `mitmdump`/mock servers between `@MockScenario` methods, poll `kill -0 "$pid"` for up to 5s before `kill -9` and confirm the port is free before restarting.
- **TestNG `configfailurepolicy=continue` for `@BeforeMethod(alwaysRun = true)` (`#8291`):** Under TestNG's default `configFailurePolicy=skip`, a single `@BeforeMethod(alwaysRun = true)` failure still boots sessions before skipping every remaining `@Test`. Set lowercase `<property><name>configfailurepolicy</name><value>continue</value></property>` in `maven-surefire-plugin` `<properties>` and guard intentional class-level blocks via `if (classSkipReason != null) throw new SkipException(classSkipReason);`.
- **Agentic Maven & Gradle test CLI:** Use `shaft-cli test run [Selector] [--headed|--headless] [--profile <env>] [--build-tool auto|maven|gradle]`, `shaft-cli test rerun-failed`, or `shaft-cli test matrix --browsers chrome,firefox,edge --single-file-report` (merges per-browser shards into `target/shaft-merged-report/allure-results`). Check cloud parallel slot availability first via `shaft-cli setup cloud-status --provider browserstack|lambdatest` or upload apps via `shaft-cli setup cloud-upload --app <path>`.
