---
name: shaft-developer
description: Use when any SHAFT testing task starts, to load exactly one specialist reference before the work.
---

# SHAFT Developer

## Routing

Read [the deterministic routing map](references/routing.md) and load exactly one
specialist reference: the single row for the current deliverable. Select exactly
one lifecycle, implementation, or tool specialist. Do not open a second
specialist in that turn. Return here only when the user asks for a distinct
next deliverable.

A lane with no row in the routing map is no skill. Native desktop automation maps to `shaft-desktop-automation` (never `shaft-web-actions`), product CLI/file verification maps to `shaft-terminal-and-file-testing`, and transport or headed/headless selection maps to `shaft-execution-modes`.
`shaft-cli` is the SHAFT CLI. `shaft` is an accepted alias of that launcher.

Never guess SHAFT syntax, tool names, execution evidence, or product behavior.

Bracketed citation keys (for example `ISTQB-CTFL`) in every specialist reference
resolve in [the shared bibliography](references/sources.md).
