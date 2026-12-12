# Terminal and file testing

Use when testing a command-line product under test, SSH remote hosts, shell exit codes, stdout/stderr contracts, or workspace files (PDF, Excel, CSV, JSON, archives) via SHAFT.

Tool index: [tool catalog](../shaft-mcp-tools.md). Command forms: [CLI cache](../cli-cache.md). SHAFT CLI usage lives in [cli](cli.md).

## Ten practices

1. Separate the SHAFT CLI runner (`shaft-cli` / `shaft`) from the CLI binary under test; configure target commands, working directories, and timeouts explicitly. [`ISTQB-CTFL`, `SHAFT-GUIDE`]
2. Use `SHAFT.CLI.terminal()` (or `terminal_exec` / `shaft-cli terminal exec --stateless`) with argument arrays or tightly controlled commands, never unescaped shell interpolation of untrusted inputs. [`OWASP-WSTG`, `SHAFT-GUIDE`]
3. Assert exact process exit codes, stderr absence or expected diagnostics, and bounded stdout structure before parsing file side effects. [`ISTQB-CTFL`, `GOOGLE-SRE-TESTING`]
4. Keep every command bounded by explicit execution timeouts and clean up spawned child processes or temporary working directories on teardown. [`GOOGLE-SRE-TESTING`]
5. Use `SHAFT.CLI.file()` (or `file_read`, `file_write`, `file_assert` / `shaft-cli file read|write|assert`) scoped under an approved test workspace rather than mutating arbitrary host directories. [`SHAFT-GUIDE`, `SHAFT-MCP`]
6. Normalize line endings (`\n`), OS path separators, timestamps, and locale formatting when asserting cross-platform CLI outputs or exported CSV/JSON/PDF/Excel files. [`GOOGLE-SRE-TESTING`, `ISTQB-CTFL`]
7. Enforce read-only SSH or isolated container targets for remote command verification, rotating or masking keys, tokens, and environment variables before logging. [`SHAFT-REPORTING`, `OWASP-WSTG`]
8. Pair CLI side-effect assertions with deterministic cleanup (temp dirs via `@TempDir` or dedicated scratch folders inside target build output) rather than writing to `/tmp` or home directories. [`SHAFT-GUIDE`]
9. Avoid fixed sleeps after launching background daemons or file writers; poll file existence, port readiness, or expected log lines with bounded waits. [`GOOGLE-SRE-TESTING`]
10. Classify environment defects (missing binary on PATH, permission denied, unreachable SSH host) distinctly from product exit-code or output regressions. [`ISTQB-CTFL`, `ALLURE-RESULTS`]

## Valid examples

- Run a stateless CLI probe with `shaft-cli terminal exec --stateless command="mvn --version" --json` and fail on non-zero exit code.
- Write an isolated fixture with `file_write`, execute the product binary with `terminal_exec`, verify and inspect output with `file_assert` and `file_read`, and clean up the fixture directory.
- In Java tests, verify command output with `SHAFT.CLI.terminal().performTerminalCommand("...")` followed by explicit `Validations.assertThat().object(...)` checks.

## Boundary

- Do not confuse invoking SHAFT's own runner (`shaft-cli`) with testing a product CLI; use [cli](cli.md) for running SHAFT's CLI and this specialist for asserting a product CLI or file system behavior.
- Never allow file operations outside the workspace boundary policy or expose captured environment secrets in Allure or stdout logs.
