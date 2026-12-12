# SHAFT MCP

Use when a SHAFT task needs structured tool calls, interactive exploration, or browser, mobile, driver, and capture state that persists across calls. Call `shaft_guide_search` directly when the client already exposes it.

Service groups: [MCP cache](../mcp-cache.md). Names and arguments: [tool catalog](../shaft-mcp-tools.md).

Use direct SHAFT MCP calls when the client must retain live tool state or when
structured schemas and interactive results are more valuable than a shell
transcript. Exact names and essential arguments live in the [tool catalog](../shaft-mcp-tools.md).
The [tool cache](../mcp-cache.md) lists service groups only; do not paste the catalog into the prompt.

## Ten practices

1. Choose MCP for interactive exploration and stateful browser, driver, mobile, element, or capture sequences; keep one connected client for the whole sequence. [`SHAFT-MCP`]
2. Choose `shaft-cli` instead for repeatable stateless automation, offline discovery, persisted-recording codegen, or shell pipelines. [`SHAFT-MCP`]
3. Resolve the exact tool name from the generated catalog or live tool index; never invent, pluralize, or revive a retired name. [`SHAFT-MCP`]
4. Call the named MCP tool directly when the client exposes it; use a generic bridge only when direct tools are unavailable, and pass the same exact name and schema-validated arguments. [`SHAFT-MCP`]
5. Load only the required schemas, batching schema discovery when the client supports it; never copy schemas into skills or prompts. [`SHAFT-MCP`]
6. Initialize the intended engine with `driver_initialize` before engine-dependent work, and close it with `driver_quit` when ownership ends. [`SHAFT-MCP`, `APPIUM`]
7. For mobile recording, initialize `mobile_native` or `mobile_web` before `capture_start`; without an active engine, capture starts a managed desktop web recording. [`SHAFT-MCP`, `APPIUM`]
8. Treat screenshots, DOM, ARIA, accessibility trees, traces, and reports as bounded evidence; redact credentials and avoid returning raw sensitive state. [`SHAFT-REPORTING`, `W3C-ACT`]
9. Read structured warnings, readiness, `isError`, and returned next-tool guidance before the next call; a transport success is not a test verdict. [`SHAFT-MCP`, `ALLURE-RESULTS`]
10. Preserve authorization boundaries: obtain approval before visible browsers, devices, Inspector, replay, or other side effects, and never infer deploy or publish authority. [`SHAFT-MCP`, `ISTQB-TM`]

## Valid examples

- Inspect a checkout page with `browser_open_intent`, act with `element_click`, and confirm state with `browser_get_current_url` on one live MCP connection.
- Initialize `mobile_native`, inspect `mobile_get_accessibility_tree`, use `mobile_swipe`, then end with `driver_quit`.
- Record an approved flow through `capture_start`, `capture_checkpoint`, `capture_status`, and `capture_stop` without losing recorder state.
- Call stateless `shaft_guide_search` directly when the client already exposes its schema and the answer will guide an interactive task.
- Check `mobile_toolchain_status` between long mobile suites. The memory warning and cold-restart decision are in [the mobile session policy](../mobile-session-policy.md).
- Before calling `mobile_emulator_start`, enforce single-emulator (`pgrep '^qemu-system'`), `<= 1080x2340` AVD geometry with `-gpu swiftshader_indirect` / `-cores 4 -memory 2048`, `EXIT` cleanup via `mobile_emulator_stop` (`adb -s emulator-5554 emu kill`), and thermal polling (`sensors` `Tctl`: `SIGSTOP` > `88 C`, kill >= `92 C`, resume < `75 C`); see [Local Emulator Setup & Hardware/Thermal Monitoring](mobile-runtime.md#local-emulator-setup--hardwarethermal-monitoring-8337).

## Boundary

- For CI scripts, repeatable one-shot commands, offline tool discovery, or persisted-recording code generation, route to [CLI](cli.md); MCP is not required merely because CLI delegates to the same tools.

## MCP usage (#6909)

- Use locator tap or `element_click` for mobile controls; do not call `mobile_tap_coordinates` to finish a flow.
- Initialize `mobile_native` before mobile tools on a native session.
- Read `isError` and warnings before the next MCP call.
- Keep one MCP client for the whole stateful sequence.
- Redact tokens from tool output before repeating it.
- Close with `driver_quit` when the task owns the driver.
- `mobile_tap_coordinates` is not a success path.
- Default `SHAFT_MCP_TOOLSETS=gateway` exposes the 4-tool lazy gateway (`shaft_list_toolsets`, `shaft_find_tools`, `shaft_describe_tool`, `shaft_call_tool`), or slice presets (`web`, `mobile`, `api-db`, `desktop`, `cli-file`, `triage`, `authoring`, `config`) and use `tools_search` + compact `@eN` inspector snapshots (`element_inspect`) rather than loading the entire 202-tool catalog. [`SHAFT-MCP`]

## Guide search

When the client already exposes `shaft_guide_search`, call that tool by its exact name. Narrow the query, read a few matches, and cite the official URL. The full search practice and the `shaft-cli guide search` form are in [CLI guide search](cli.md#guide-search). Command forms: [shaft-cli commands](../shaft-cli-commands.md).
