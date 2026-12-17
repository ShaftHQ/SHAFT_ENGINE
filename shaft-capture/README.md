# shaft-capture

**Purpose:** Deterministic SHAFT Capture recording, privacy, TestNG generation, and replay validation.

**Use or skip:** Use this module for recording, privacy, generated TestNG, and replay. Skip it when capture is not in the change.

## Humans

From the repository root, compile this module without the test suite:

```bash
mvn -pl shaft-capture -am -DskipTests package
```

Published product usage stays on the user guide: [https://docs.automatest.org/shaft/](https://docs.automatest.org/shaft/).

## Agents

Load [AGENTS.md](../AGENTS.md) and follow ChaosEngine. This README is orientation only. Do not treat it as policy. Open this directory when the task names `shaft-capture`; otherwise skip it.

## Next

- [Root orientation](../README.md)
- [Reactor parent](../pom.xml)
