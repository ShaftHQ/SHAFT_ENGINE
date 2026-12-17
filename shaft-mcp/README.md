# shaft-mcp

**Purpose:** Model Context Protocol server for SHAFT browser automation.

**Use or skip:** Use this module for the MCP server. Skip it for library-only test changes that do not call MCP tools.

## Humans

From the repository root, compile this module without the test suite:

```bash
mvn -pl shaft-mcp -am -DskipTests package
```

Published product usage stays on the user guide: [https://docs.automatest.org/shaft/](https://docs.automatest.org/shaft/).

## Agents

Load [AGENTS.md](../AGENTS.md) and follow ChaosEngine. This README is orientation only. Do not treat it as policy. Open this directory when the task names `shaft-mcp`; otherwise skip it.

## Next

- [Root orientation](../README.md)
- [Reactor parent](../pom.xml)
