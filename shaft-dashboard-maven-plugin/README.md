# shaft-dashboard-maven-plugin

**Purpose:** Maven plugin exposing `start`, `run-schedule`, and `generate-allure` goals over `shaft-dashboard`.

**Use or skip:** Use this module when editing Maven Mojo bindings for the dashboard. Skip it when working on core dashboard services or engine drivers.

## Humans

From the repository root, compile this module without the test suite:

```bash
mvn -pl shaft-dashboard-maven-plugin -am -DskipTests package
```

Published product usage stays on the user guide: [https://docs.automatest.org/shaft/](https://docs.automatest.org/shaft/).

## Agents

Load [AGENTS.md](../AGENTS.md) and follow ChaosEngine. This README is orientation only. Do not treat it as policy. Open this directory when the task names `shaft-dashboard-maven-plugin`; otherwise skip it.

## Next

- [Root orientation](../README.md)
- [Reactor parent](../pom.xml)
