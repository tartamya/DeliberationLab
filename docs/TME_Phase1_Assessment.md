# Token Management Engine (TME) -- Phase 1: architecture assessment

Deliberation Lab, branch `invention`, 2026-12-26. Every statement below was
checked against the source unless it is marked **Assumption** or
**To verify** (provider behaviour that must be confirmed against current
official documentation before Phase 2 relies on it).

## 1. The integration point already exists

Every model call in the app goes through one function, `llm_chat()`
(`R/llm_api.R`). Structured calls go through `llm_json()`
(`R/prompt_templates.R`), which calls `llm_chat()`. Debate turns call it
through `run_turn()` (`R/debate_engine.R`); the moderator, Planner, consensus,
claim engine, Problem tab, Root Cause, Invention and Workbench all reach it
through `llm_json()` or `llm_chat()`. Background jobs (`R/bg_jobs.R`) and the
Workbench process load the same modules.

So the TME needs no parallel call path: it can sit inside `llm_chat()` /
`llm_json()` and every workflow, present and future, inherits it. This is the
main design conclusion of Phase 1.

## 2. What exists, mapped to the TME's components

| TME component | What already exists (verified) | Gap |
|---|---|---|
| **D. Provider adapters** | Three handlers: `openai_chat` (OpenAI, Grok, Sarvam, Mistral, DeepSeek, GLM, Perplexity, Celeris, local servers), `anthropic`, `gemini`. One normalised result: `ok, text, error, usage, cut_off, dropped, latency_s`. Parameter fallbacks on provider rejection (max_tokens field, temperature, reasoning_effort, live search). | No OpenAI Responses API adapter. Claude and Gemini get **no** thinking controls: `reasoning_effort` is silently ignored there. No continuation support in any adapter. |
| **Model-capability registry** | `config/providers.json`: api_type, endpoint, default model, models, `max_tokens` (output cap), `context_window` (only some providers), `token_multiple`, `reasoning_effort_levels`, `reasoning_effort_map`, `thinking_models`, `timeout_sec`, `live_search`. `config/pricing.json`: per-model input / cached input / output / per-request fee. | Capabilities are per **provider**, not per **model**. `context_window` is missing for OpenAI, Claude, Gemini, Grok, Sarvam (so the context check never runs for them). No fields for structured-output support, usage-reporting capability, continuation support, or a "verified on" date. Several model ids and limits are **to verify** against current documentation. |
| **B. Estimator** | `llm_count_tokens()`: characters / 4. Nine separate per-module cost estimators (`prob_estimate`, `pst_estimate`, `cae_estimate`, `cae_estimate_live`, `inv_estimate`, `rca_estimate`, `rca_estimate_find`, `method_estimate`, `wb_estimate`), each with its own formula. | No reasoning-token estimate, no safety reserve, no use of history -- although the ledger holds actual consumption per call type, provider and model. Characters/4 **underestimates Devanagari text** (Marathi, Hindi), which tokenises far more densely: **Assumption** to measure from the ledger before fixing a ratio. |
| **C. Budget allocator** | Per-call output caps only: the debate turn's Max Tokens slider, `META_MAX_TOKENS = 6000` for structured calls, 4000 / 6000 for the consensus, clamped by `effective_output_tokens()` to the provider's cap, context window and token multiple. | No global, stage, agent, round or recovery budget; no transfer of unused budget; **no monetary spending limit** in the app (only whatever limit the user set on a provider key). |
| **E. Reasoning controller** | Debate turns send the sidebar's reasoning effort (OpenAI-style levels, mapped per provider). Structured calls send none and choose a provider's first **non-thinking** model (`meta_default_model`), because thinking models spent whole budgets on hidden reasoning (recorded 2026-12-13). | No per-task effort policy, no escalation on a failed quality check, no thinking budget for Claude or Gemini. |
| **F. Exhaustion and recovery** | `safe_api_post()`: timeout, retries 429/5xx with exponential back-off and jitter; out-of-credit replies are **not** retried and switch the provider off (`R/provider_credits.R`). Each adapter detects a cut-off (`finish_reason = length`, `stop_reason = max_tokens`, `finishReason = MAX_TOKENS`) and an empty reply after hidden reasoning. `llm_chat()` then **resends the whole prompt once with a doubled budget** (`grown_output_tokens`, up to 16,384). `llm_json()`: one self-correcting JSON retry, then the fallback providers, with a circuit breaker. Debate seats fail over to another provider. | The cut-off retry is the "blind resend" the brief forbids: it repeats the full prompt, pays twice, and discards the partial text unless the retry fails. Cases 1 (visible text interrupted) and 2 (reasoning spent, little visible text) are detected together but handled the same way. No continuation, no decomposition, no cumulative recovery spending limit. |
| **G. Intermediate result compression** | `claims_digest()` (the Source Auditor's conclusion-free view); `kg_summary_text()`; the moderator's per-round extraction into the knowledge graph; a 12-turn history window in `build_turn_messages()`; the claim engine gives the judge **per-claim dossiers**, not transcripts. | The consensus receives the **full transcript** (`export_txt(rv$history)`) plus the claim ledger: the largest single prompt in a run. No per-agent structured summary; no quality check on any compression. |
| **H. Completeness auditor** | `llm_json(required = ...)`: a parsed reply must have at least one expected field. `resolution_audit()` (`R/resolution_check.R`): a manifest-style check of the consensus against success criteria, required method outputs and category rules, with "said to be covered in an empty section" detection. `cae_synthesis_audit()`: premature-consensus check. Citation integrity per turn. Run Integrity. | No manifest for debate turns or other long outputs; a cut-off turn that is still "ok" is not flagged as incomplete anywhere after the run. |
| **I. Usage analytics** | `R/usage_ledger.R`: one CSV row per request actually made (retries, failovers, failed-but-billed included), with status, `usage_reported`, prompt / cached / completion / reasoning tokens, rates, cost, cost source, latency, attempts; labelled by context, call type, agent and round. Timings tab with plots and PDF. Run Integrity's cost-reliability check. | No columns for reasoning effort, cut-off / completion status, recovery attempts or quality. No reports on exhaustion rate, recovery success, cost per completed debate or quality per token. |
| **Dashboard** | Timings tab; usage summary; billing tab (client fees, separate). | No budget meters, no threshold alerts. |
| **Operating modes** | Claim adjudication has levels; nothing app-wide. | Economy / Standard / Comprehensive do not exist. |
| **Testing** | Network blocked in the suite (`safe_api_post` and `pc_http_get` refused); tests stub `llm_json`, `llm_chat` or `safe_api_post`; 570 tests. | No mock-provider library with scripted cut-offs, reasoning exhaustion, malformed JSON, rate limits and timeouts per adapter. |

## 3. Defects found during the assessment (verified)

1. **Blind resend on cut-off.** `llm_chat()` repeats the whole request with a
   larger budget. A reply cut at 90% is paid for twice and its text thrown away.
2. **NA becomes 0 when usage is combined.** `llm_json()` sums the two calls of
   a JSON retry with `na.rm = TRUE`, so "the provider reported nothing" turns
   into "zero tokens" for that call (the ledger rows themselves keep NA).
3. **Silent no-op reasoning effort.** Claude and Gemini ignore the sidebar's
   reasoning effort without saying so.
4. **No context check for five providers** (no `context_window` set).
5. **No spending limit** anywhere in the app.

## 4. Compatibility constraints for the TME

* `llm_chat()` and `llm_json()` keep their signatures and result fields; about
  40 call sites and the background-job and Workbench processes rely on them.
* The ledger file format is versioned (`_v3`); new columns need a new suffix,
  and `usage_read()` must keep reading old files.
* Background jobs run in separate R processes: a run-level budget must be
  passed to the job and its consumption read back (the ledger already does
  this for usage), not held only in the Shiny session.
* Tests must stay offline; a mock-provider layer replaces `safe_api_post`.
* Hidden chain-of-thought is never requested or stored; the app already
  stores only visible text.
* Base R throughout; the existing dependencies (httr2, jsonlite, digest,
  shiny, bslib, plotly) suffice.

## 5. Recommended structure (instead of 14 parallel files)

The brief's file list would duplicate code that exists. Proposed instead:

| File | Role | Builds on |
|---|---|---|
| `config/tme.json` | Modes, stage budgets, thresholds, spending limits, recovery limits | new |
| `config/providers.json` (extended) | Per-model capabilities: context, output cap, reasoning controls, structured output, usage reporting, continuation, verified-on date | existing |
| `R/tme_registry.R` | Read and check capabilities; flag unverified entries | providers.json, pricing.json |
| `R/tme_estimate.R` | Complexity classifier and token estimator calibrated from the ledger; one API replacing the nine estimators gradually | usage ledger |
| `R/tme_budget.R` | Hierarchical budget (run, stage, agent, round, call, synthesis, recovery reserve), transfers, money cap; serialisable for background jobs | new |
| `R/tme_recovery.R` | Classify the four failure cases; continuation without duplication; decomposition on reasoning exhaustion; attempt and spend caps | replaces the cut-off resend in `llm_chat()` |
| `R/llm_api.R` (extended) | Adapters gain thinking controls (Claude, Gemini) and an OpenAI Responses adapter, after documentation checks | existing handlers |
| `R/tme_compress.R` | Per-agent structured summaries (IRC) with a fidelity check; the consensus and judge get summaries plus on-demand originals | claims digest, KG, claim dossiers |
| `R/tme_quality.R` | Completion manifests for any long output | generalises `resolution_audit()` |
| `R/usage_ledger.R` (extended) | Columns for effort, completion status, recovery, quality; exhaustion and recovery reports | existing ledger |
| `R/tme_dashboard.R` | Shiny module: budget meters, per-agent and per-provider views, alerts | Timings tab |

## 6. Suggested build order

Each step is a separate, tested commit.

1. **T1 -- Registry and telemetry.** Per-model capabilities (verified against
   documentation), NA-correct usage, ledger columns for completion status,
   effort and recovery. Low risk; everything later depends on it.
2. **T2 -- Recovery manager.** Continuation for interrupted visible text,
   decomposition for reasoning exhaustion, attempt and spend caps; replaces
   the blind resend. Directly answers the reported problem.
3. **T3 -- Budgets, spending limit, modes, dashboard and alerts.**
4. **T4 -- Estimator and complexity classifier**, calibrated from the ledger.
5. **T5 -- Reasoning controller and new adapters** (Claude and Gemini thinking
   controls, OpenAI Responses API).
6. **T6 -- Intermediate compression and the completeness auditor.**

## 7. To verify before Phase 2 relies on it

* OpenAI: Responses API request and status fields; how reasoning effort and
  output caps interact; how an incomplete response is reported.
* Anthropic: extended-thinking parameters and their minimum and maximum
  budgets; how `max_tokens` relates to the thinking budget; stop reasons.
* Google Gemini: thinking configuration for current models; how thought
  tokens are reported and billed; finish reasons.
* Current context windows, output caps and prices for every model in
  `providers.json` and `pricing.json`.
