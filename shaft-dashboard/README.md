# shaft-dashboard

**Purpose:** Local-first execution dashboard, failure-intelligence studio, and CI/CD hub for SHAFT projects.

**Use or skip:** Use this module for the standalone/CLI web dashboard, provisioning, reporting, and CI exporters. Skip it when changing only core driver/engine runtime behavior.

## Humans

From the repository root, compile this module without the test suite:

```bash
mvn -pl shaft-dashboard -am -DskipTests package
```

Published product usage stays on the user guide: [https://docs.automatest.org/shaft/](https://docs.automatest.org/shaft/).

## Agents

Load [AGENTS.md](../AGENTS.md) and follow ChaosEngine. This README is orientation only. Do not treat it as policy. Open this directory when the task names `shaft-dashboard`; otherwise skip it.

## Next

- [Root orientation](../README.md)
- [Reactor parent](../pom.xml)
