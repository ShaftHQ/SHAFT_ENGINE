# Execution modes (MCP vs. CLI, Stateful vs. Stateless, Headed vs. Headless)

Use when choosing the optimal SHAFT execution transport (`shaft-cli --stateless`, `shaft-cli --session`, or `shaft-mcp`), toolset slice (`SHAFT_MCP_TOOLSETS`), and display mode (`headed` vs `headless`) before starting a task.

Caches: [MCP cache](../mcp-cache.md), [CLI cache](../cli-cache.md), [mobile session policy](../mobile-session-policy.md).

## Decision matrix

| Scenario | Recommended transport | Session & display mode | Why |
| --- | --- | --- | --- |
| Offline discovery, guardrail check, API, DB, file, CLI, triage, codegen | `shaft-cli <cmd> --stateless --json` | In-process stateless (`< 300ms` AppCDS warm boot) | Zero MCP server spawn or schema load; lowest token cost. |
| Repeatable multi-step browser/mobile/desktop shell flow or script | `shaft-cli session start --name <s>` + `shaft-cli <surface> ... --session <s>` | Persistent named session daemon (`--headless` default in CI; `--headed` for debug) | Preserves live driver, `@eN` refs, cookies, and trace across commands. |
| Interactive agent exploration, `@eN` Set-of-Mark debugging, or IDE MCP host | Direct `shaft-mcp` with `SHAFT_MCP_TOOLSETS=<slice>` | Stateful named `sessionId` (or stateless HTTP when configured) | Structured JSON schemas, server-push progress, compact `@eN` snapshots. |
| Human + agent live co-pilot recording (`explore_copilot_step`, visual debug) | `shaft-mcp` or `shaft-cli session start --headed` | `executionMode: "headed"` (`--headed`) | Visible browser, `-no-window` disabled on Android, GUI Simulator/Desktop active. |
| CI verification, autonomous state-graph crawl, parallel shards | `shaft-cli` or headless MCP | `executionMode: "headless"` (`--headless`) | Deterministic, zero display contention, Linux Xvfb/headless Chrome safe. |

## Ten practices

1. Pick `shaft-cli --stateless` first for API, DB, terminal, file, doctor, triage, or single-shot checks instead of booting a persistent MCP daemon. [`SHAFT-MCP`]
2. Pick `shaft-cli session start --name <id>` (with `--toolsets <groups>` and `--headless` or `--headed`) whenever driver, cookie, `@eN` ref, or capture state spans multiple steps. [`SHAFT-MCP`]
3. Slice `SHAFT_MCP_TOOLSETS` (presets: `web`, `mobile`, `api-db`, `desktop`, `cli-file`, `triage`, `authoring`) instead of loading all 188 schemas; use `tools_search` for lazy lookup. [`SHAFT-MCP`]
4. Keep named sessions isolated by `sessionId` / `--name` and close owned drivers (`driver_quit` or `shaft-cli session stop --name <id>`) so parallel tasks never collide. [`GOOGLE-SRE-TESTING`]
5. Default CI and autonomous agent checks to `headless` (`executionMode: "headless"`); request `headed` only for human co-pilot recording, visual layout triage, or explicit user confirmation. [`SHAFT-GUIDE`, `ISTQB-TM`]
6. Switch mid-session display modes cleanly via `driver_switch_display_mode` when escalating an unclear headless failure to live human visual inspection. [`SHAFT-MCP`]
7. Prefer `--compact` and `@eN` snapshot refs (`--refs-only` or `element_inspect`) over full HTML dumps so Tier-3 delta caching keeps context small. [`SHAFT-REPORTING`]
8. Combine API/DB calls (`api_*`, `db_*`) with browser sessions by reusing extracted tokens/cookies across surfaces instead of clicking through login UI on every test. [`ISTQB-CTFL`, `GOOGLE-SRE-TESTING`]
9. Check `doctor_env_preflight` / `shaft-cli doctor preflight` before switching to `headed` mode on Linux (Xvfb), Android (emulator memory), or iOS (`simctl`). [`SHAFT-GUIDE`]
10. Never start visible headed browsers or launch GUI tools without explicit approval when running automated background tasks. [`SHAFT-MCP`]

## Valid examples

- Stateless one-shot API + DB check: run `shaft-cli api request --stateless method=GET url=https://example.test/health --json` and `shaft-cli db query --stateless sql="SELECT 1"`.
- Headless named browser session with compact `@eN` refs: run `shaft-cli session start --name checkout --headless --toolsets web,element` followed by `shaft-cli browser navigate --session checkout url=https://example.test` and `shaft-cli element inspect --session checkout --compact`.
- Headed human co-pilot takeover: initialize or switch via `driver_switch_display_mode` to `headed` for manual verification before resuming autonomous checks.

## Boundary

- Execution-mode routing governs *how* SHAFT runs a flow; once the transport and display mode are selected, load the surface specialist (for example [web actions](web-actions.md), [desktop automation](desktop-automation.md), or [terminal and file testing](terminal-and-file-testing.md)) for surface assertions.
