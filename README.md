<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/AutomatestHQ/shaft/main/shaft-engine/src/main/resources/images/shaft_white.png">
  <source media="(prefers-color-scheme: light)" srcset="https://raw.githubusercontent.com/AutomatestHQ/shaft/main/shaft-engine/src/main/resources/images/shaft_standard.png">
  <img src="https://raw.githubusercontent.com/AutomatestHQ/shaft/main/shaft-engine/src/main/resources/images/shaft_standard.png" alt="SHAFT logo" width="240">
</picture>

# Write the test. SHAFT does the rest.

**SHAFT Engine** by **[Automatest](https://www.automatest.org/)** — one Java engine for web, mobile, API, CLI, database, and desktop.<br>
Drivers, waits, and evidence are handled. Every run ends in an Allure report.

[![Read the User Guide](https://img.shields.io/badge/Read_the_User_Guide-%E2%86%92-0969da?style=for-the-badge&labelColor=0969da)](https://docs.automatest.org/shaft/)
&nbsp;
[![JavaDocs](https://img.shields.io/badge/JavaDocs-API_Reference-10141C?style=for-the-badge&labelColor=10141C)](https://automatesthq.github.io/shaft/)
&nbsp;
[![Star SHAFT on GitHub](https://img.shields.io/badge/%E2%AD%90_Star_on_GitHub-9a6700?style=for-the-badge&logo=github&logoColor=white)](https://github.com/AutomatestHQ/shaft)

[![By Automatest](https://img.shields.io/badge/by-Automatest-10141C)](https://www.automatest.org/)
[![Docs Portal](https://img.shields.io/badge/docs-docs.automatest.org-0969da)](https://docs.automatest.org/)
[![Maven Central](https://img.shields.io/maven-central/v/io.github.shafthq/shaft-engine?label=maven%20central&color=0969da)](https://central.sonatype.com/artifact/io.github.shafthq/shaft-engine)
[![Build](https://img.shields.io/github/actions/workflow/status/AutomatestHQ/shaft/pr-gate.yml?branch=main&label=build)](https://github.com/AutomatestHQ/shaft/actions/workflows/pr-gate.yml)
[![Codecov](https://img.shields.io/codecov/c/github/AutomatestHQ/shaft?label=coverage&logo=codecov)](https://app.codecov.io/gh/AutomatestHQ/shaft)

[![GitHub stars](https://img.shields.io/github/stars/AutomatestHQ/shaft?style=flat&label=stars)](https://github.com/AutomatestHQ/shaft)

<sub>**Usage (GA4 Engine property + GitHub API, as of 2026-10-29):** 4,885,097 tests run and 53,062 active users in 30 days (2026-09-29 to 2026-10-28); 154,202 active users in 12 months (2025-10-29 to 2026-10-28); 36 countries (12-month window). The stars badge above is live.</sub>

<a href="https://github.com/AutomatestHQ/shaft/releases/download/shaft-hero-video-20261017/shaft-hero-16x9.mp4">
  <picture>
    <source media="(prefers-reduced-motion: reduce) and (prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/AutomatestHQ/shaft/main/.github/assets/readme/shaft-hero-thumb-dark-1280x720.jpg">
    <source media="(prefers-reduced-motion: reduce)" srcset="https://raw.githubusercontent.com/AutomatestHQ/shaft/main/.github/assets/readme/shaft-hero-thumb-light-1280x720.jpg">
    <img src=".github/assets/readme/shaft-hero-loop.gif" alt="SHAFT in action: a 3-line test, mvn test passing, and the green Allure report it produces." width="820">
  </picture>
</a>

<sub>**Upgrade to SHAFT Engine** · ▶ [Watch the 26-second clip with sound and captions](https://github.com/AutomatestHQ/shaft/releases/download/shaft-hero-video-20261017/shaft-hero-16x9.mp4) · [100-second overview](https://github.com/AutomatestHQ/shaft/releases/download/shaft-feature-video-v2-20261009/SHAFT-business-16x9-v2-1080p.mp4)</sub>

</div>

## Why SHAFT

- **No plumbing.** Managed Selenium BiDi, Playwright, and Appium `11.1.0` drivers, synchronized actions, and smart waits.
- **One fluent API.** Web, mobile, REST/GraphQL/SSE/gRPC, database, CLI/SSH & file, and native desktop in the same test.
- **Built-in Agentic Ecosystem.** `shaft-doctor` root-cause triage, explainable `shaft-heal` diffs, `@eN` compact inspector refs, co-pilot/crawler `explore`, hybrid `capture`/`replay`, and full-stack AST `codegen` across TestNG, JUnit 6, and Cucumber 8.
- **Evidence by default.** Steps, traces, screenshots, and logs land in an Allure `3.34.1` report and `ExecutionSummaryReport` v2 on every run.
- **Scale by configuration.** Local headed/headless (`Xvfb`, `-no-window`, `simctl`), Grid, BrowserStack, or LambdaTest.
- **Open and trusted.** MIT licensed, on Maven Central, with public coverage.

## How it works

Test intent and configuration enter SHAFT's orchestration layer, fan out across the execution surfaces you need, and come back as unified evidence.

```mermaid
flowchart LR
    accTitle: SHAFT execution and evidence workflow
    accDescr: Test intent and configuration enter SHAFT orchestration, run across Web, Mobile, API, and Native execution surfaces, and produce unified evidence.
    I[Test intent] --> S[SHAFT orchestration]
    C[Configuration] --> S
    S --> W[Web]
    S --> M[Mobile]
    S --> A[API]
    S --> N[Native, CLI, and Database]
    W --> E[Unified evidence]
    M --> E
    A --> E
    N --> E
```

## Quickstart

### 1. One-line Agentic Tools Installer (`shaft-mcp` + `shaft-cli` + `shaft-skills`)

Install rootless JDK `25`+, AppCDS-accelerated `shaft-cli` (`--stateless` and persistent `--session` daemon), `shaft-mcp` (188 tools across all 6 surfaces), and `shaft-skills` across Claude Code, Codex, Gemini CLI, Cursor, Windsurf/Antigravity, Copilot (CLI & IntelliJ), Grok, and OpenCode:

```bash
curl -fsSL "https://github.com/AutomatestHQ/shaft/releases/latest/download/install.sh" | bash
```

```powershell
irm "https://github.com/AutomatestHQ/shaft/releases/latest/download/install.ps1" | iex
```

### 2. Java / Maven Project

**[Generate your first project](https://docs.automatest.org/shaft/)** and run `mvn test`. Already on Maven? Add `io.github.shafthq:shaft-engine` (version from the Maven Central badge):

```xml
<dependency>
    <groupId>io.github.shafthq</groupId>
    <artifactId>shaft-engine</artifactId>
    <version>${shaft.version}</version>
</dependency>
```

Then write the test:

```java
SHAFT.GUI.WebDriver driver = new SHAFT.GUI.WebDriver();
driver.browser().navigateToURL("https://docs.automatest.org/shaft/")
      .and().element().assertThat(By.cssSelector("h1")).isVisible();
driver.quit();
```

Run `mvn test`. The Allure report opens with every step, screenshot, and log.

## Automatest Open-Source Ecosystem

**SHAFT Engine** is built and maintained by **[Automatest](https://www.automatest.org/)** ([GitHub @AutomatestHQ](https://github.com/AutomatestHQ) · [Unified Docs Portal](https://docs.automatest.org/)) alongside two open-source sibling projects for AI-assisted engineering and QA:

- **[ChaosEngine](https://github.com/AutomatestHQ/chaos-engine)** ([Docs](https://docs.automatest.org/chaos/)) — End-to-end engineering & QA harness for AI coding agents (structured planning, TDD, adversarial fresh-context code review, `mempalace` episodic recall, and `graphify` architecture indexing), paired natively with SHAFT's 3-tier cached `shaft-skills`, AppCDS `shaft-cli`, and 188-tool `shaft-mcp` across Claude Code, Codex, Gemini CLI, Grok, Copilot, Cursor, Antigravity, and OpenCode.
- **[ChaosTerminal](https://github.com/AutomatestHQ/chaos-terminal)** — Companion mobile & desktop agent terminal by [Automatest](https://www.automatest.org/) for zero-trust mTLS workstation and remote AI coding sessions.

## Where to next

- **Writing tests:** the **[User Guide](https://docs.automatest.org/shaft/)**, **[JavaDocs API Reference](https://automatesthq.github.io/shaft/)**, and **[Unified Docs Portal](https://docs.automatest.org/)** cover setup, the full API, and examples.
- **Archived IntelliJ plugin:** [ShaftHQ/SHAFT_INTELLIJ](https://github.com/ShaftHQ/SHAFT_INTELLIJ) (use [GitHub Copilot for IntelliJ](agent-plugins/shaft-skills/COMPATIBILITY.md) with `shaft-skills` and `shaft-mcp`).
- **Contributing or maintaining:** [CONTRIBUTING.md](CONTRIBUTING.md) is the entry point to the maintainers guide.
- **AI agents:** [AGENTS.md](AGENTS.md). Start with `$shaft-developer`, then the [MCP tools](shaft-skills/shaft-developer/references/shaft-mcp-tools.md) or [CLI commands](shaft-skills/shaft-developer/references/shaft-cli-commands.md).
- **Training:** hands-on courses by **[Automatest](https://www.automatest.org/)**.

<div align="center">

**If SHAFT saves your team time, star the repo.** It helps other testers find it.

[![Star SHAFT on GitHub](https://img.shields.io/badge/%E2%AD%90_Star_on_GitHub-9a6700?style=for-the-badge&logo=github&logoColor=white)](https://github.com/AutomatestHQ/shaft)

</div>

---

[Open an issue](https://github.com/AutomatestHQ/shaft/issues) · [Code of Conduct](CODE_OF_CONDUCT.md) · [Security](SECURITY.md) · [Sponsor](https://github.com/sponsors/MohabMohie)

<sub>BrowserStack, LambdaTest, Applitools, and JetBrains have provided tooling or open-source program support. This is support for the project, not a claim of financial sponsorship, customer status, or endorsement.</sub>
