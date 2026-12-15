# MCP cache

Do not paste the full 208-tool catalog into prompts. Use `SHAFT_MCP_TOOLSETS=<groups>` for a focused session.

| Service | Toolset | Tools |
| --- | --- | --- |
| ApiMcpService | api | 6 |
| AutobotService | autobot | 5 |
| BrowserService | browser | 24 |
| CaptureService | capture | 22 |
| CodingPartnerService | coding-partner | 2 |
| DatabaseMcpService | db, database | 6 |
| DesignService | design | 10 |
| DesktopMcpService | desktop | 9 |
| DoctorService | doctor | 10 |
| ElementService | element | 25 |
| EngineService | engine | 6 |
| GatewayMcpService | gateway | 4 |
| GuideService | guide | 1 |
| HealerService | healer, heal | 3 |
| InfrastructureMcpService | infrastructure, setup | 11 |
| MobileService | mobile | 26 |
| PlannerService | planner | 3 |
| PropertiesMcpService | properties | 5 |
| ShaftProjectService | project | 4 |
| TerminalFileMcpService | cli, terminal, file | 4 |
| TestAutomationService | test-automation, report | 3 |
| TraceService | trace | 17 |
| VisualMcpService | visual | 2 |

Names and summaries: [shaft-mcp-tools.md](shaft-mcp-tools.md) (default `SHAFT_MCP_TOOLSETS=gateway`). One schema: `shaft-cli tools describe <tool> [--json]`.
