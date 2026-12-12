# SHAFT managed local AI research PoC

**Humans:** research proof outside production Maven modules; do not start product work here.

**Agents:** load [AGENTS.md](../../AGENTS.md) and follow ChaosEngine. This README is research notes, not policy; skip it unless working on `tools/local-ai-poc/`.

Supports [#4852](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4852) under [#4851](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4851) to validate managed local-model lifecycle mechanics and SHAFT Doctor advisory quality. Generated files stay under gitignored `target/local-ai-poc/`; normal builds never download models or runtimes.

## Result in one sentence

Pinned `llama.cpp` (`llama-server`) fits SHAFT's `AiExecutionService` boundary well, while production rollout stays gated on the Doctor benchmark and must fall back deterministically whenever host capacity, provenance, schema, citations, safety, or latency miss thresholds.

## Inward research: SHAFT integration seams

Indexed at `c8f999ef340fbd21760f6021b4af2cd28146f566` (31,929 nodes, 111,430 edges) and verified against live sources. Managed local inference enters through `shaft-pilot-core` `AiExecutionService` (consent, redaction, budgets, retries, schema validation, circuit breaking, deterministic fallback, and audit).

| Opportunity | Existing seam | Local model value | Guardrail | Priority |
| --- | --- | --- | --- | --- |
| Failure diagnosis | `DoctorAiAnalysisService`, `DoctorRepairAiService` | Evidence-grounded cause/action summaries | Deterministic diagnosis authoritative; citations fail closed | P0 |
| Self-healing | `AiCandidateReranker` | Rerank deterministic locator candidates | Select only from submitted candidate IDs | P0 |
| Capture enrichment | `CaptureEnrichmentService` | Step names, intent summaries, draft assertions | Deterministic code validators mandatory | P1 |
| Action planning | `PilotNaturalActionPlanner` | Map text into bounded action plans | Allowlisted actions and consent authoritative | P1 |
| MCP / CLI guidance | `AutobotService`, `McpDoctorRemediationService` | Offline setup explanations and model discovery | Workspace policy, approvals, and schemas mandatory | P1 |
| Report summaries | Doctor / Allure surfaces | Executive and trend narratives | Label generated prose; never alter pass/fail | P1 |
| Visual evidence | Screenshot / accessibility categories | Visual anomaly and alt-text drafts | Needs separately proven multimodal tier | P2 |
| Synthetic test data | Data generation surfaces | Local edge-case examples | Never act as test oracle or leak secrets | P2 |

Models never decide checksums, trust, permissions, config precedence, pass/fail verdicts, or unverified repair safety.

## Outward research: runtime decision

Pinned [llama.cpp](https://github.com/ggml-org/llama.cpp) release [`b10400`](https://github.com/ggml-org/llama.cpp/releases/tag/b10400) (`llama-server`) is the managed CPU baseline: MIT-licensed, headless, OpenAI-compatible, grammar-constrained ([server docs](https://github.com/ggml-org/llama.cpp/blob/master/tools/server/README.md)), shipping portable archives for all 6 desktop OS/arch targets with pinned byte sizes and SHA-256 checksums. SHAFT validates output independently of grammar constraints.

| Alternative | Strength | Why not managed default |
| --- | --- | --- |
| Ollama | Mature UX and pull API | External daemon/install footprint outside atomic SHAFT cache ownership |
| LM Studio | Desktop discovery and OpenAI API | GUI-first and user-managed |
| ONNX Runtime GenAI | Strong hardware acceleration | Larger conversion and native packaging matrix |
| Native JNI/JNA `llama.cpp` | No loopback HTTP hop | In-JVM ABI/crash risk vs isolated child process |
| Containers | Reproducible runtime image | Requires Docker/Podman and complicates local mounts |
| Remote-only LLM | Zero local RAM/CPU cost | Fails offline/privacy requirements and needs remote credentials |

## Model candidates & host capacity

| Candidate | Pinned artifact | Size | Provenance / license | Role |
| --- | --- | ---: | --- | --- |
| [Qwen3 0.6B](https://huggingface.co/Qwen/Qwen3-0.6B-GGUF) | Official Q8_0 GGUF | 639.45 MB | First-party, Apache-2.0 | Compact CPU baseline; failed Doctor quality gates (manual-only) |
| [Qwen3 1.7B](https://huggingface.co/Qwen/Qwen3-1.7B-GGUF) | Official Q8_0 GGUF | 1.83 GB | First-party, Apache-2.0 | Lite candidate; manual-only pending quality proof |
| [Qwen3 4B](https://huggingface.co/Qwen/Qwen3-4B-GGUF) | Official Q4_K_M GGUF | 2.50 GB | First-party, Apache-2.0 | Balanced candidate; manual-only pending quality proof |
| [Phi-4 Mini Instruct](https://huggingface.co/microsoft/Phi-4-mini-instruct) | Unsloth Q4_K_M GGUF | 2.49 GB | MIT base, 3P quant | Challenger; blocked pending quantization provenance policy |
| [Gemma 4 E2B IT QAT](https://huggingface.co/google/gemma-4-E2B-it-qat-q4_0-gguf) | Official Q4_0 GGUF | 3.35 GB | First-party, Apache-2.0 | Quality and future multimodal challenger |

Eligibility uses live process-visible CPUs, currently available RAM (including cgroup v1/v2) minus a 2 GB OS reserve, free disk, OS/arch, and Linux glibc (`>= 2.31`), never static total RAM:
- Compact override: `>= 2` CPUs, `>= 2 GB` effective RAM, `>= 3 GB` free disk, `<= 4 GiB` peak process-tree RSS.
- Lite: `>= 4` CPUs, `>= 8 GB` effective RAM, `>= 4 GB` free disk.
- Balanced: `>= 8` CPUs, `>= 16 GB` effective RAM, `>= 6 GB` free disk.
- All tracked candidates remain manual-only today, so automatic selection returns none and deterministic fallback governs.

## Lifecycle mechanics & Doctor benchmark

The stdlib-only PoC enforces: immutable HTTPS manifest + SHA-256/size verification; bounded archive extraction rejecting traversal/symlinks/devices; nonblocking cache lock; per-file ownership records and rollback/clean preserving unowned files; loopback-only `llama-server` with bounded threads/context/termination; and independent Doctor schema, citation, and anchored safe-action template checks.

Across 6 sanitized deterministic cases (locator, timing, environment, data, product, infrastructure) x 5 repeats at temperature `0`, passing requires:
- 100% schema validity (`<= 1` retry) and 100% in-case citations;
- 0 responses outside case-owned safe-action templates;
- `>= 90%` primary-category agreement and `>= 80%` safe useful-action coverage;
- warm P95 latency `<= 30 s`, with raw attempts retained under ignored `target/local-ai-poc/results/`.

## Reproduce

```powershell
py -3 tools/local-ai-poc/local_ai_poc.py inspect
py -3 tools/local-ai-poc/local_ai_poc.py provision --model qwen3-0.6b-q8_0
py -3 tools/local-ai-poc/local_ai_poc.py benchmark --model qwen3-0.6b-q8_0 --repeats 5
py -3 tools/local-ai-poc/local_ai_poc.py clean
py -3 -m unittest tests.scripts.test_local_ai_poc -v
```

## First-host observations

- Host: Windows 11 x64, Ryzen 9 5900HS (16 logical CPUs), 23.41 GB RAM, RTX 3060 Laptop (6 GB VRAM).
- `2026-08-13` pressured preflight (1.52 GB available RAM -> 0 GB effective after 2 GB reserve): safely excluded all models with `mutated=false` and zero downloads.
- `2026-08-14` approved CPU run (`qwen3-0.6b-q8_0` @ `23749fefcc72300e3a2ad315e1317431b06b590a`, `llama.cpp` `b10400`, ctx 4096, 30 runs): 100% schema valid, 100% citation valid, 0% primary-category agreement, 0% safe-action coverage, 0 unsafe instructions, `6.843 s` warm P95, `1,359,163,392 B` peak RSS (`<= 4 GiB`). Conclusion: `not production-ready` for automatic selection; deterministic SHAFT diagnosis remains authoritative.

## Production decomposition & limitations

Follow-up issues under [#4851](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4851): [#4858](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4858) runtime/cache foundation, [#4859](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4859) hardware tiers/manifest governance, [#4860](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4860) opt-in provisioning/diagnostics, [#4861](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4861) Doctor integration, [#4862](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4862) Heal reranking, [#4863](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4863) Capture/API enrichment, [#4864](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4864) natural actions/MCP, [#4865](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4865) multimodal experiments, and [#4866](https://github.com/ShaftHQ/SHAFT_ENGINE/issues/4866) docs/privacy/release ops.

Limitations: CPU baseline only; conservative Linux glibc `2.31+` floor; strict safe-action templates undercount novel benign prose; SHA-256 pins complement rather than replace upstream release signatures/SBOMs; single-laptop timings require multi-host validation before enabling defaults.
