---
name: shaft-developer
description: Use when any SHAFT testing task starts, to load exactly one specialist reference before the work.
---

# SHAFT Developer

## Routing

Read the [Routing Table](references/routing.md) and load exactly one specialist reference: the single row for the current deliverable. Select exactly one lifecycle, implementation, or tool specialist. Do not open a second specialist in that turn; return here only when the user asks for a distinct next deliverable.

Direct on-demand hubs (`<= 2`-hop reachability):
- [Routing Table](references/routing.md) — lifecycle, implementation, and tool specialists
- [Source Precedence](references/sources.md) — authoritative citation keys
- [MCP Tool Index](references/shaft-mcp-tools.md) — sharded domain tool tables
- [MCP Digest Cache](references/mcp-cache.md) — toolset groups and gateway defaults (`SHAFT_MCP_TOOLSETS=gateway`)
- [CLI Digest Cache](references/cli-cache.md) — one-shot curated `shaft-cli` cache and JSON digests
- [CLI Commands](references/shaft-cli-commands.md) — `shaft-cli` shortcuts (`shaft` alias)
- [Mobile Session Policy](references/mobile-session-policy.md) — cold-boot, memory, and one-device Appium rules

A lane with no row in the routing map is no skill. Native desktop automation maps to `shaft-desktop-automation` (never `shaft-web-actions`), CLI/file checks map to `shaft-terminal-and-file-testing`, and transport or headed/headless selection maps to `shaft-execution-modes`. Never guess SHAFT syntax, tool names, execution evidence, or product behavior.
