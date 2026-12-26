# Token Management Engine (TME) -- Phase 2: technical specification

Deliberation Lab, branch `invention`, 2026-12-26. Builds on
`docs/TME_Phase1_Assessment.md`. Provider facts are marked **Verified**
(with the official page read on 2026-12-26), **Not stated** (the official page
read did not say) or **To verify** (not yet checked, or the page was too large
to read in full). Nothing here invents a parameter, limit or price.

---

## 1. Goals and boundaries

The TME is the layer every model call passes through. It decides how much a
call may spend, how hard the model should think, how a cut-off or failed call
is recovered, how long intermediate results are shortened, and whether an
answer is complete. It records all of it.

It does **not** change the debate's design: the number of rounds, the panel
and the mode stay the user's and the Planner's. Operating modes change token
policy only (section 12).

Hidden chain-of-thought is never requested or stored. Only visible text,
provider-reported token counts and, where offered, provider-written reasoning
summaries are kept.

## 2. Architecture

```mermaid
flowchart TB
  subgraph Callers["Callers (unchanged signatures)"]
    T[Debate turns<br/>run_turn]
    M[Moderator]
    P[Planner / Problem / Topic finder]
    C[Claim engine / judge]
    S[Consensus]
    O[Root Cause / Invention / Workbench]
  end
  subgraph TME["Token Management Engine"]
    CTX[Run context<br/>tme_run_begin]
    CL[Complexity classifier]
    EST[Estimator]
    BUD[Budget allocator]
    RC[Reasoning controller]
    REC[Recovery manager]
    IRC[Intermediate compression]
    QA[Completeness auditor]
  end
  subgraph Core["Existing core (extended)"]
    LJ[llm_json]
    LC[llm_chat]
    AD[Adapters: openai_chat, openai_responses,<br/>anthropic, gemini]
    HTTP[safe_api_post]
    REG[Capability registry<br/>model_capabilities.json]
  end
  LED[(Usage ledger v4)]
  DASH[Tokens tab<br/>dashboard and alerts]
  Callers --> LJ --> LC
  T --> LC
  LC --> CTX
  CTX --> CL --> EST --> BUD --> RC --> AD
  AD --> HTTP
  AD --> REC
  REC -->|continue / decompose / degrade| AD
  REC --> QA
  S --> IRC
  M --> IRC
  REG --> EST & RC & AD
  LC --> LED
  LED --> EST
  LED --> DASH
  BUD --> DASH
```

### Module dependencies

```mermaid
flowchart LR
  cfg[config_loader.R] --> reg[tme_registry.R]
  reg --> est[tme_estimate.R]
  led[usage_ledger.R] --> est
  est --> bud[tme_budget.R]
  reg --> rea[tme_reasoning.R]
  bud --> ctl[tme_controller.R]
  rea --> ctl
  rec[tme_recovery.R] --> ctl
  qa[tme_quality.R] --> rec
  api[llm_api.R adapters] --> rec
  ctl --> api
  irc[tme_compress.R] --> ctl
  qa --> irc
  led --> ana[tme_analytics.R]
  bud --> dash[tme_dashboard.R]
  ana --> dash
```

`tme_controller.R` is called from inside `llm_chat()`; nothing above it calls
the TME directly except the run context (section 4.1), compression (the
consensus and moderator) and the dashboard.

## 3. Files

| File | Responsibility | New / extended |
|---|---|---|
| `config/tme.json` | Switch, modes, stage weights, limits, thresholds, recovery caps, effort tables, defaults for estimates | new |
| `config/model_capabilities.json` | One record per model (section 5) with source URL and verified-on date | new |
| `R/tme_registry.R` | Load, validate and query capabilities; report unverified or missing entries | new |
| `R/tme_estimate.R` | Complexity classifier; token and cost estimator calibrated from the ledger | new |
| `R/tme_budget.R` | Budget tree, allocation, transfers, money cap, serialisation for background jobs | new |
| `R/tme_reasoning.R` | Purpose-to-effort policy, escalation, mapping to each provider's control | new |
| `R/tme_recovery.R` | Failure classification, continuation, decomposition, degradation, caps | new |
| `R/tme_compress.R` | Per-agent structured summaries with a fidelity check; on-demand originals | new |
| `R/tme_quality.R` | Completion manifests and their validation | new (generalises `resolution_audit`) |
| `R/tme_controller.R` | The per-call pipeline (section 4.2) | new |
| `R/tme_analytics.R` | Reports from the ledger | new |
| `R/tme_dashboard.R` | Shiny module for the Tokens tab | new |
| `R/llm_api.R` | Adapters: thinking controls, Responses API adapter, normalised completion status | extended |
| `R/usage_ledger.R` | Ledger v4 columns | extended |
| `tests/testthat/helper-mock-providers.R` | Scripted provider replies in each wire format | new |

## 4. Control flow

### 4.1 Run context

A run is one deliberation, one Problem-tab analysis, one invention, one
Workbench map: anything with its own budget.

```r
tme_run_begin(cfg, kind, mode = "standard", limits = list(tokens = NA, usd = NA),
              plan = list(stages, agents, rounds)) -> run      # stored in .TME$run
tme_run_end(run) -> summary
tme_scope(stage = NULL, agent = NULL, round = NULL, purpose = NULL, manifest = NULL, expr)
```

`tme_scope()` labels the calls made inside `expr`, as `with_usage_context()`
already does for the ledger. A background job receives the run budget as a
plain list (`tme_budget_export()`) and its spending comes back through the
ledger rows it writes, which the app reads already.

No run context: the call is **unmanaged**: it gets the per-call policy of the
current mode without run, stage or agent limits. This keeps every existing
call site working unchanged.

### 4.2 The per-call pipeline (`tme_controller.R`)

```
llm_chat(cfg, provider, messages, key, model, max_tokens, temperature, reasoning_effort, ...)
  1. scope  <- current tme_scope (purpose, stage, agent, round, manifest)
  2. cap    <- registry(provider, model)
  3. est    <- tme_estimate(messages, scope, cap)           # input, reasoning, visible, reserve
  4. effort <- tme_effort(scope, cap, requested = reasoning_effort)
  5. grant  <- tme_budget_request(run, scope, est, cap)     # tokens and USD, or a denial
  6. req    <- adapter request (output cap = grant$tokens, effort mapped per provider)
  7. res    <- adapter(req)                                  # normalised result, section 6
  8. res    <- tme_recover(res, req, scope, grant)           # section 9; bounded
  9. qa     <- tme_check(res$text, scope$manifest)           # section 10
 10. tme_budget_settle(run, scope, res$usage, res$cost)
 11. ledger row(s) with status, effort, recovery, estimate, quality
  -> the same result list llm_chat returns today, plus $status, $recovery, $quality
```

The caller's `max_tokens` becomes a **request**, not a command: the grant may
be larger (when the estimate shows the request is too small for the purpose)
or smaller (when the budget is short). Both are recorded.

## 5. Capability registry

### 5.1 Record

```json
{
  "provider": "claude", "model": "claude-sonnet-5-6", "api": "anthropic",
  "context_window": 1000000, "max_output": 128000,
  "output_includes_reasoning": true,
  "reasoning": {"control": "effort+adaptive", "levels": ["low","medium","high","xhigh","max"],
                "default": "medium", "can_disable": true},
  "reports_reasoning_tokens": true,
  "structured_output": "json_schema",
  "continuation": "prefill",
  "temperature_with_reasoning": "not_stated",
  "verified_on": "2026-12-26",
  "source": "https://platform.claude.com/docs/en/models/overview"
}
```

`control` is one of: `none`, `effort` (OpenAI, Mistral, Grok, Sarvam),
`effort+toggle` (DeepSeek, GLM: a `thinking` switch plus an effort),
`effort+adaptive` (current Claude), `budget` (older Claude, older Gemini),
`level` (current Gemini). `levels` lists what **that model** accepts: several
providers accept different levels on different models.
`continuation` is one of `prefill` (Claude), `prefix_flag` (Mistral; DeepSeek
through its beta URL), `message`, `none`.
`output_includes_reasoning` really varies: OpenAI, Sarvam and Ollama count
reasoning inside the output cap, **xAI's `max_completion_tokens` does not**
(section 19b), and others do not say.
Pricing gains two optional fields, because two providers price by more than
the model: `tiers` (xAI doubles every rate when the prompt reaches 200,000
tokens) and `off_peak` (DeepSeek halves its rates outside stated UTC hours). Any field may be
`"not_stated"` or `null`; the TME then takes the cautious path (section 9.6).

`providers.json` keeps the provider-level settings it has today (endpoint,
key name, timeouts, live search). A model with no capability record inherits
its provider's present limits and is flagged *unverified* on the dashboard.

### 5.2 Validation (`tme_registry_problems(cfg)`)

Unknown `api` or `control` values; `max_output > context_window`; a default
model with no record; records older than a configurable age (default 90 days)
are listed as *to re-verify*. Shown on the dashboard and in Run Integrity.

## 6. Normalised call result

Every adapter returns today's fields plus:

| Field | Values |
|---|---|
| `status` | `complete`, `truncated_visible`, `reasoning_exhausted`, `failed_before_output`, `refused`, `filtered`, `context_exceeded`, `paused` |
| `finish_raw` | The provider's own value (`stop`, `length`, `max_tokens`, `MAX_TOKENS`, `incomplete:max_output_tokens`...) |
| `usage` | `prompt_tokens`, `cached_prompt_tokens`, `completion_tokens`, `reasoning_tokens`, each **NA when not reported**, never 0 |
| `visible_chars` | Characters of visible text |

### 6.1 Mapping provider signals to `status`

| Provider signal | Status |
|---|---|
| OpenAI Chat `finish_reason = "stop"`; Responses `status = "completed"`; Claude `stop_reason = "end_turn"` or `"stop_sequence"`; Gemini `finishReason = "STOP"` | `complete` |
| Cut-off (`finish_reason = "length"`; Responses `incomplete` with reason `max_output_tokens`; Claude `max_tokens`; Gemini `MAX_TOKENS`) **with** visible text of at least `min_visible_chars` | `truncated_visible` |
| The same cut-off with no or less visible text; or Responses reason `reasoning_deadline_exceeded` | `reasoning_exhausted` |
| HTTP error, timeout, empty body, connection failure | `failed_before_output` |
| Claude `refusal`; OpenAI `refusal` content | `refused` |
| OpenAI `content_filter`; Gemini `SAFETY`, `PROHIBITED_CONTENT`, `BLOCKLIST`, `SPII`, `RECITATION` | `filtered` |
| Claude `model_context_window_exceeded`; the app's own pre-check | `context_exceeded` |
| Claude `pause_turn` | `paused` |
| Claude `schema_enforcement_failed` | `failed_before_output` (discard, per the docs) |

When reasoning tokens are reported, `reasoning_exhausted` also requires that
they make up at least `reasoning_share_min` (default 0.8) of the completion
tokens. When they are not reported (NA), the visible-text test alone decides,
and the record says the cause was **inferred**.

## 7. Estimation (`tme_estimate.R`)

### 7.1 Complexity classifier

Inputs come from the task's structure, not its length:

| Feature | Source |
|---|---|
| Sub-questions | Question marks and enumerations in the topic and problem details |
| Analytical dimensions | Plan dimensions; Problem-tab types and category rules |
| Agents | Seats in the run |
| Rounds | Planned rounds |
| Evidence | Claim adjudication on; a Source Auditor seated; citations requested |
| Comparison | Options in a decision matrix; "compare / versus / or" between named options |
| Expected output | A deliverable requested; required method outputs; success criteria |
| Purpose depth | Fixed per purpose (extraction 0, moderation 1, turn 2, adjudication 3, synthesis 3) |

Score = Σ wᵢ · min(featureᵢ / capᵢ, 1), weights and caps in `tme.json`.
Levels: score < 0.25 low; < 0.5 medium; < 0.75 high; else very high. **Input
length only sizes the input estimate**: a long text with one simple question
stays low or medium.

### 7.2 Token estimate

For a call with purpose *p* on provider/model *m*:

* **Input**: `chars × r(m, script)`. *r* is tokens per character, fitted
  from the ledger (`prompt_tokens / prompt_chars`, a new column) per model and
  per script (Latin, Devanagari, other), falling back to the provider, then to
  0.25 for Latin and a configurable prior for Devanagari. The Devanagari prior
  is an **assumption** until the ledger has 30 or more such calls.
* **Visible output**: the 50th and 90th percentiles of
  `completion_tokens − reasoning_tokens` for (*p*, *m*) in the ledger; with
  fewer than 10 rows, (*p*, provider); then the `tme.json` default for *p*.
* **Reasoning**: the same percentiles of `reasoning_tokens` where reported.
  Where the model reasons but reports nothing, the prior
  `visible × effort_factor[effort]` from `tme.json`, marked *assumed*.
* **Reserve** = max(p90 − p50 of the total, `reserve_pct` × p50).
* **Expected** = input + p50(visible) + p50(reasoning); **grant target** =
  p50(visible) + p50(reasoning) + reserve, capped by `max_output` and
  `context_window − input − 768`.

The estimator keeps its own accuracy record: each ledger row stores the
pre-call estimate, and `tme_estimate_accuracy()` reports the median absolute
percentage error per purpose and model.

The nine module estimators keep working; each is later rewritten as a thin
call to `tme_estimate_plan()`, one at a time, with its tests.

## 8. Budget allocation (`tme_budget.R`)

### 8.1 Tree

```
run (T tokens, M USD)
 ├─ recovery reserve      R = ρ·T   (and ρ·M)
 ├─ synthesis floor       F = φ·T   (protected: never lent)
 └─ stages s = 1..S       A_s = (T − R − F) · w_s / Σw
      └─ agents a         A_{s,a} = A_s / n_s
           └─ rounds r    B_{s,a,r} = (A_{s,a} − spent_{s,a}) / (rounds left)
                └─ call   G = min(B, grant target, model limits)
```

Each node: `allocated_tokens`, `allocated_usd`, `spent_tokens`, `spent_usd`,
`pending` (granted but not settled), `closed`.

### 8.2 Rules

1. **Rollover within a stage.** The round budget is recomputed at each round
   from what is left, so an agent that spends little in round 1 has more in
   round 2.
2. **Transfer between stages.** When a stage closes, its unused amount
   U_s = A_s − spent_s goes back to the pool and is shared among the open
   later stages in proportion to their weights.
3. **Agent cap.** No agent may spend more than `agent_cap_share` (default
   0.25) of T or of M across the run, whatever its stage allocations.
4. **Borrowing.** A call whose grant target exceeds its node's remainder may
   borrow from its stage's unallocated remainder up to `borrow_share` of the
   stage, then from the run pool. Never from the synthesis floor; from the
   recovery reserve only for recovery.
5. **Money.** Before a call, projected cost = input estimate × input rate +
   grant × output rate + request fee. The call is allowed only if it fits the
   node's and the run's remaining USD. After the call, actual cost replaces
   the projection.
6. **Hard limits.** The user's hard limits (tokens, USD) cap everything; a mode
   multiplies the default T and M but can never exceed a hard limit.
7. **NA usage.** A call whose usage is not reported is settled at its
   projection and flagged *estimated*; it is never settled at zero.

### 8.3 When the budget is short

In order, until the call fits:

1. Reduce the grant to the node's remainder, if it still covers p50 of the
   estimate.
2. Lower the reasoning effort one step (section 11) and re-estimate.
3. Compress the input (section 13), when the call has compressible context.
4. For an **optional** call (an extra round, a methodology audit, an export
   rewrite), deny it with a reason the caller shows.
5. A **protected** call (final synthesis, the judge's final pass, anything
   whose loss would lose completed work) draws on the synthesis floor, then on
   the recovery reserve.
6. Otherwise deny, record and tell the user, with the amount needed.

## 9. Recovery (`tme_recovery.R`)

### 9.1 Decision table

| Status | Action | Never |
|---|---|---|
| `complete` | Run the completeness check (section 10); missing parts → 9.5 | -- |
| `truncated_visible` | **Continue** (9.2) | Resend the original prompt |
| `reasoning_exhausted` | **Reduce, then decompose** (9.3) | Resend with the same effort |
| `failed_before_output` | Retry per class (9.4) | Retry an out-of-credit reply |
| `refused`, `filtered` | Record; return; the caller may fail over | Retry the same request |
| `context_exceeded` | Compress the input once (section 13), then retry | Retry unchanged |
| `paused` | Send back as-is, once, as the Claude docs instruct | Loop |

Every action counts against `max_attempts` (default 3 per call), the call's
recovery cap (`recovery_cost_cap` × the first attempt's cost, default 1.5) and
the run's recovery reserve. Whatever stops recovery, **text already received
is kept** and the result is marked incomplete with the reason.

### 9.2 Continuation

```
partial <- res$text
for k in 1..max_continuations:                       # default 2
  msgs <- continuation_messages(original, partial, cap)  # see below
  r    <- adapter(msgs, budget = grant for the remaining sections)
  new  <- dedupe(partial, r$text)
  partial <- paste0(partial, new)
  if r$status == "complete": break
result$text <- partial; result$recovery <- list(kind = "continued", steps = k)
```

**Messages.** With `continuation = "prefill"`: the original messages plus the
partial text as the final assistant message. **Verified**: Claude documents
prefill and also documents a 400 error on models that do not support it, so
it is used only where the record says `prefill`. With `continuation =
"prefix_flag"`: the same, with `"prefix": true` on that assistant message.
**Verified** for Mistral (the returned content starts with the prefix, so the
prefix is removed before stitching) and for DeepSeek (only through its `/beta`
base URL, so the adapter switches URL for continuation calls only). Otherwise (`"message"`): the
original messages, the partial text as an assistant message, then a user
message: *continue exactly where the text stops; do not repeat or summarise
what is written; the next numbered item is N+1; keep the same headings and
format.* OpenAI documents no way to resume an incomplete response
(**Not stated**), so its adapters use `"message"`.

**Deduplication** (`dedupe(partial, cont)`):

1. Normalise both (whitespace, case) for comparison only.
2. Longest suffix of `partial` (last 400 characters) that equals a prefix of
   `cont`, at least 30 characters: drop that prefix.
3. Restart check: if the first 300 characters of `cont` share at least 60% of
   their word trigrams with the start of `partial`, the model restarted. Keep
   whichever version is longer and complete; record `restarted = TRUE`.
4. Numbering: the last list or section number in `partial` is N; the first in
   `cont` must be N or N+1 (N is the interrupted item continued). Anything else
   is flagged for the completeness check.
5. Structured output: a truncated JSON reply is **not** stitched (a cut inside a
   string cannot be repaired safely). It goes to 9.3 with the schema's
   top-level fields as the parts.

### 9.3 Reasoning exhaustion

1. **Reduce.** Lower the effort one step, and give the visible part its own
   share: grant = p90(visible) + reasoning at the lower effort + reserve. One
   attempt.
2. **Decompose** (needs parts: manifest sections, schema fields, or the plan's
   dimensions). Split into k sub-requests, each asking for its parts only, with
   the same context and a fresh grant from the stage pool or the recovery
   reserve. Merge in manifest order; each part keeps its own completeness
   status.
3. **Switch model**: the provider's non-thinking model if it has one (today's
   `meta_default_model` rule), once.
4. **Stop**: return what exists, marked incomplete, with the reason and the
   amount spent.

The objectives are preserved: each sub-request repeats the original task
statement and names which parts the others cover, so the parts do not drift.

### 9.4 Failures before output

| Class | Policy |
|---|---|
| 429 rate limit, 529 overloaded | Existing exponential back-off with jitter (max 3) |
| 5xx | Existing linear back-off (max 3) |
| Timeout on a reasoning model | Not retried as-is: lower the effort, or switch to the non-thinking model, once |
| Timeout otherwise | One retry |
| Out of credits | No retry; the provider is switched off (existing) |
| 400 for a parameter | Existing parameter fallbacks, recorded in `dropped` |
| Malformed body | One retry, then failover |

### 9.5 Complete but incomplete

When a reply ends normally but the completeness check finds missing parts,
one targeted call asks for the missing parts only, given the reply so far.
Merged like a continuation. Never a full regeneration.

### 9.6 Unknown capabilities

`"not_stated"` or missing values take the cautious path: continuation by
message, not prefill; no temperature when reasoning is on; output cap
includes reasoning; reasoning tokens NA.

## 10. Completeness (`tme_quality.R`)

### 10.1 Manifest

```r
manifest(purpose,
         sections = c("Recommendation", "Risks"),     # headings or labels that must appear
         fields = c("consensus", "minority_report"),  # JSON fields that must be non-empty
         questions = c("Q1 text", "Q2 text"),         # each must be addressed
         numbered = TRUE,                             # numbering must be continuous
         min_chars = 400,
         must_end_cleanly = TRUE)
```

### 10.2 Checks, in code

Sections present (heading or label match); fields non-empty; each question
addressed (keywords of the question within the reply, or an explicit answer
item in JSON); numbering continuous; no cut-off tail (ends mid-word, open
bracket, quote or code fence); length within bounds; contradictions limited to
what code can see: the same claim id reported as both supported and
contradicted, or a resolution type contradicted by the claim audit. A reply
can pass the API and fail here; `status` stays `complete` but
`quality$complete` is FALSE and the recovery in 9.5 may run.

The consensus's existing checks (`resolution_audit`, `cae_synthesis_audit`)
become manifest consumers and keep their current behaviour.

An optional LLM audit of argument quality runs only in Comprehensive mode,
at low effort, and is recorded as a separate call.

## 11. Reasoning control (`tme_reasoning.R`)

### 11.1 Policy

The app works with abstract levels `none < low < medium < high < max`.

| Purpose | Economy | Standard | Comprehensive |
|---|---|---|---|
| Extraction, classification, JSON parsing | none / low | low | low |
| Moderator extraction | low | low | medium |
| Agent turn | low | medium | medium; high for adjudicating seats |
| Claim judge | medium | high | high |
| Final synthesis | medium | medium | high |
| Compression | low | low | low |

The sidebar's reasoning effort still applies to debate turns when set; the
table is the default when it is not.

**Escalation**: when a completeness or quality check fails for a reason that
more thought could fix (missing evaluation, unsupported conclusion), one step
up, once per call, only if the budget allows. Escalation is never the answer
to a cut-off.

### 11.2 Mapping to providers

| Control | How a level is sent | Status |
|---|---|---|
| OpenAI Chat Completions | `reasoning_effort` | **Verified**: values documented as none, minimal, low, medium, high, xhigh, max, supported per model; `max_completion_tokens` includes reasoning |
| OpenAI Responses API | `reasoning.effort`; output cap `max_output_tokens` (includes reasoning) | **Verified** from the reasoning guide; the exact create-page schema **to verify** |
| Claude, current models | `thinking: {type: "adaptive"}` plus `output_config.effort` (low, medium, high, xhigh, max; xhigh and max only on some models) | **Verified** |
| Claude, older models | `thinking: {type: "enabled", budget_tokens}` (at least 1,024 and below `max_tokens`) | **Verified** as deprecated; rejected by Claude 4.7 and later. Used only where the registry says `budget` |
| Gemini, current models | `thinkingConfig.thinkingLevel` (generateContent) | **To verify**: the current docs describe `thinking_level` in the newer Interactions API; the generateContent reference lists `thinkingLevel` and `thinkingBudget` without ranges |
| DeepSeek | `thinking: {type: "enabled" \| "disabled"}` plus `reasoning_effort` (none, low, high, max; minimal, medium and xhigh accepted as aliases); thinking is **on by default at high** | **Verified** (section 19b) |
| Mistral | `reasoning_effort`, values **per model** (Large 4: low, medium, high, default high; Small 4 and Medium 3.5: none or high; GLM via Mistral: low, high, max) | **Verified** |
| xAI Grok | `reasoning_effort`, per model (4.7 and 4.6: low, medium, high, xhigh, cannot be disabled; 4.5: low, medium, high; 4.3: none to xhigh); `presence_penalty`, `frequency_penalty` and `stop` rejected for reasoning models | **Verified** |
| Z.ai GLM | `thinking.type` (forced on for 5.4, 5.3, 5.3-flash) plus `reasoning_effort` (low, high, max on those; default max) | **Verified** |
| Sarvam | `reasoning_effort` low, medium, high (default low; null disables) on sarvam-105b; ignored by sarvam-105b-conversations | **Verified** |
| Local (Ollama, GPT4All) | Ollama: `reasoning_effort` with model-defined values; GPT4All: not stated | Partly verified |

`none` disables thinking only where the registry says `can_disable`;
otherwise the lowest level is sent.

## 12. Operating modes (`config/tme.json`)

```json
{
  "enabled": true,
  "default_mode": "standard",
  "hard_limits": {"tokens": null, "usd": null},
  "modes": {
    "economy":       {"budget_multiplier": 0.6, "effort_table": "economy",       "compression": "aggressive",
                      "max_continuations": 1, "escalation": false, "reserve_share": 0.08},
    "standard":      {"budget_multiplier": 1.0, "effort_table": "standard",      "compression": "moderate",
                      "max_continuations": 2, "escalation": true,  "reserve_share": 0.10},
    "comprehensive": {"budget_multiplier": 1.8, "effort_table": "comprehensive", "compression": "light",
                      "max_continuations": 3, "escalation": true,  "reserve_share": 0.15, "llm_quality_audit": true}
  },
  "stage_weights": {"problem": 1, "planning": 1, "independent": 3, "exchange": 3, "rebuttal": 2,
                    "cross_examination": 2, "evidence": 2, "adjudication": 2, "synthesis": 2},
  "synthesis_floor_share": 0.08,
  "agent_cap_share": 0.25,
  "borrow_share": 0.25,
  "recovery": {"max_attempts": 3, "recovery_cost_cap": 1.5, "min_visible_chars": 200,
               "reasoning_share_min": 0.8, "timeout_retry": 1},
  "alerts": {"global": [0.70, 0.85, 0.95], "money": [0.80, 0.95], "agent_over_allocation": true,
             "recovery_failures_in_row": 2}
}
```

Modes change token policy only. "More extensive independent analysis" and
"stronger cross-examination" (as the brief puts it) are offered as **Planner
suggestions** in Comprehensive mode, not imposed, so a mode never changes the
debate the user designed. A mode never raises a hard limit.

`enabled = false` restores today's behaviour, except that the blind resend is
replaced by continuation (that change ships in T2 as a fix).

## 13. Intermediate result compression (`tme_compress.R`)

### 13.1 When

After a debate turn, only when the run's transcript is expected to exceed the
synthesis call's input budget (or always in Economy). Short debates are left
alone.

### 13.2 Summary

One low-effort JSON call on the meta provider (default Mistral, as the app's
meta default):

```json
{"proposition": "", "arguments": [""], "evidence": [{"claim": "", "source": "", "quote": ""}],
 "assumptions": [""], "reasoning_summary": "", "counterarguments": [""],
 "uncertainties": [""], "confidence": "", "unresolved": [""],
 "claim_ids": ["CLM-000001"], "omitted": [{"what": "", "why": ""}]}
```

### 13.3 Fidelity check (code)

Every number, percentage, year, citation marker, URL and claim id in the turn
must appear in the summary or in `omitted` with a reason. Qualifiers (only if,
unless, except, may, might, likely, not, no) must be preserved at a rate of at
least `qualifier_keep` (default 0.8). The summary must be shorter than the turn
by at least `min_saving` (default 0.3), or it is pointless. On failure: one
retry with the list of what was lost; on a second failure the **original turn
is used**. A lossy summary is never used.

### 13.4 Use

The turn record keeps both (`h$text`, `h$summary`, `h$summary_ok`). The
consensus receives: full text for the last round; summaries for older rounds
(all rounds in Economy; older than two in Standard; none in Comprehensive if
the transcript fits); the claim ledger, as today. Disagreements are kept by
construction, since each agent is summarised separately.

**Originals on demand.** The consensus may list up to `k` turn ids in
`need_originals`; a second call then adds those turns verbatim. Charged only
when used. The claim judge already works from per-claim dossiers and keeps
doing so.

## 14. Ledger v4 and analytics

New columns (file suffix `_v4`; `usage_read()` reads v2 to v4):
`purpose`, `stage`, `effort_requested`, `effort_sent`, `grant_tokens`,
`estimate_tokens`, `prompt_chars`, `status`, `finish_raw`, `recovery_of`
(ledger sequence of the call being recovered), `recovery_kind`, `attempt_no`,
`quality_complete`, `quality_missing`, `usage_source` (`provider`,
`estimated`, `none`).

Reports (`tme_analytics.R`, base R `aggregate`):

| Report | Definition |
|---|---|
| Most expensive agents / providers / models | Sum of cost; calls with no price shown separately |
| Exhaustion rate | Calls with status `truncated_visible` or `reasoning_exhausted` ÷ calls, per purpose and model |
| Recovery success | Recovered calls ending `complete` and passing the check ÷ calls recovered |
| Cost per completed run | Sum of a run's cost where its final output passed its check |
| Quality per 1,000 tokens | Share of the run's checks passed ÷ (tokens / 1,000) |
| Estimate accuracy | Median absolute percentage error of `estimate_tokens` vs actual |
| Missing telemetry | Calls whose reasoning or total usage was not reported, counted apart, never as zero |

## 15. Dashboard (`tme_dashboard.R`, a "Tokens" tab)

* **Run**: allocated, spent, remaining (tokens and USD); calls; incomplete
  calls; recovery success; a bar per stage with transfers shown.
* **Agents**: allocation, spent, reasoning and visible tokens (NA shown as
  "not reported"), completion status per turn.
* **Providers and models**: calls, cost, average latency, exhaustion rate,
  unverified capability records.
* **Alerts**: at the configured global shares (70, 85, 95%), money shares, an
  agent over its allocation, repeated recovery failures. Each alert is a
  notification once, plus a persistent list on the tab and a run-log line.

## 16. Error-handling rules

1. A TME failure must never fail a call that would have worked: any error
   inside the controller falls back to the unmanaged path and is logged.
2. Budgets are settled even when a call errors, from the provider's reported
   usage, else the projection.
3. Completed text is never discarded by recovery, compression or quality
   checks.
4. Every stop (denied, capped, failed) reaches the user with the reason and the
   amount, in the run log and, for denials of protected calls, a notification.
5. No secret, key or prompt text goes into the ledger.

## 17. Integration (exact hook points)

| Where | Change | Step |
|---|---|---|
| `llm_chat()` | Pipeline of section 4.2; status mapping; continuation replaces the grown-budget resend | T1, T2 |
| `llm_json()` | Pass the scope; usage combined NA-correctly; truncated JSON goes to decomposition | T1, T2 |
| Adapters | Status and `finish_raw`; Claude adaptive + effort; Gemini level; Responses adapter | T1, T5 |
| App round loop, `run_turn()` | `tme_scope(stage, agent, round, purpose = "turn")`; run begin and end | T3 |
| `moderator_call()`, claim engine, Planner, Problem tab | `tme_scope(purpose = ...)` | T3 |
| `consensus_engine()` | Compression and originals on demand; its manifest | T6 |
| `bg_jobs.R`, Workbench | Run budget exported to the job; spending read back from the ledger | T3 |
| `usage_ledger.R` | v4 columns | T1 |
| Run Integrity | Unverified capabilities; incomplete calls; budget breaches | T3 |

## 18. Testing

### 18.1 Mock providers (`helper-mock-providers.R`)

`mock_provider(script)` replaces `safe_api_post` and answers in the wire
format of the adapter that called it: OpenAI Chat, OpenAI Responses, Anthropic,
Gemini. A script is a list of replies in order, each built from helpers:
`mk_ok(text, usage)`, `mk_cut(text, reasoning = NA)`,
`mk_reasoning_out(reasoning)`, `mk_http(status, body)`, `mk_timeout()`,
`mk_malformed()`, `mk_refusal()`, `mk_filtered()`.

### 18.2 Scenarios (from the brief)

| # | Scenario | Expected |
|---|---|---|
| 1 | Normal reply | `complete`; one ledger row; budget settled |
| 2 | Visible text cut off | Continued; no duplicated text; numbering continuous |
| 3 | Reasoning exhausted | Effort lowered, then decomposed; never resent unchanged |
| 4 | Timeout | Class policy; reasoning model not resent as-is |
| 5 | Rate limit | Back-off; then success |
| 6 | Invalid reply | One retry, then failover |
| 7 | Malformed JSON | Existing JSON retry; truncated JSON decomposed by fields |
| 8 | Several agents over allocation | Agent cap holds; borrowing within limits; alerts |
| 9 | Global budget exhausted | Optional calls denied; synthesis served from the floor |
| 10 | Recovery after partial output | Partial kept when recovery fails |
| 11 | Duplicate content in continuation | Overlap removed; restart detected |
| 12 | Incomplete final synthesis | Targeted completion of the missing parts |
| 13 | Provider switch | Budget follows the agent; ledger shows both |
| 14 | No reasoning telemetry | NA everywhere; settled at projection; marked *estimated* |
| 15 | Shiny session ends mid-run | Ledger rows already written; budget state recoverable from the ledger |

### 18.3 Evaluation against a baseline

A deterministic simulator replays scripted debates (say 5 agents, 4 rounds,
known per-call consumption and cut-off points) through two configurations:
**baseline** (today's code: fixed caps, blind resend, full transcript to the
consensus) and **TME**. Measured: tokens, cost, calls, cut-offs left
unrecovered, completeness checks passed. Estimate accuracy is measured offline
on the user's own ledger history, never in the test suite.

## 19. Provider facts checked (2026-12-26)

| Fact | Status | Source |
|---|---|---|
| Claude: `budget_tokens` thinking deprecated; rejected by 4.7 and later; at least 1,024 and below `max_tokens` where still accepted | Verified | platform.claude.com/docs/en/build-with-claude/extended-thinking |
| Claude: adaptive thinking (`thinking.type = "adaptive"`), `output_config.effort` levels low to max | Verified | .../build-with-claude/thinking/adaptive, .../build-with-claude/effort |
| Claude: thinking tokens reported as `usage.output_tokens_details.thinking_tokens`, within `output_tokens` | Verified (the reference page was read only in part) | .../api/messages |
| Claude: stop reasons incl. `max_tokens`, `pause_turn`, `refusal`, `model_context_window_exceeded`, `schema_enforcement_failed` | Verified in substance (paraphrased from a partial read) | .../api/messages |
| Claude: prefill continues a partial assistant message; 400 on models without prefill | Verified; which models lack it: Not stated | .../api/messages |
| Claude: current models 1M context, 128K output (Opus 4.5 and Haiku 4.5: 200K / 64K) | Verified | .../models/overview |
| Claude: temperature with thinking | Not stated (page not read) | -- |
| OpenAI: output caps include reasoning (Chat `max_completion_tokens`, Responses `max_output_tokens`) | Verified | developers.openai.com/api/docs/guides/reasoning; .../reference/resources/chat |
| OpenAI: Responses `incomplete_details.reason` includes `max_output_tokens`, `content_filter`, `reasoning_deadline_exceeded` | Verified | .../reference/resources/responses |
| OpenAI: reasoning effort values none to max, per model | Verified | .../guides/reasoning |
| OpenAI: guidance to reserve about 25,000 tokens for reasoning and output when starting out | Verified | .../guides/reasoning |
| OpenAI: resuming an incomplete response | Not stated | -- |
| OpenAI: temperature may be rejected with some reasoning settings | Verified | .../guides/reasoning |
| Gemini: thinking tokens billed at the output rate | Verified (pricing labels) | aistudio.google.com/docs/pricing |
| Gemini: `finishReason` values incl. `MAX_TOKENS`, `SAFETY`, `MALFORMED_RESPONSE`, `CONTINUATION` | Verified | aistudio.google.com/api-reference/generate-content |
| Gemini: whether `candidatesTokenCount` includes thought tokens | **Not stated**: the app currently adds them, which may double-count | -- |
| Gemini: thinkingLevel / thinkingBudget ranges for generateContent | To verify | -- |
| Gemini: `gemini-2.0-flash` (the app's default) | Not in the current model list: **to verify** whether retired | aistudio.google.com/docs/models |

### Consequences for the present app, found by these checks

1. **Claude's output cap is 8,192 in `providers.json`**; current Claude models
   allow 128K. Turns and the consensus are capped far below the model's limit.
2. **Claude gets no thinking or effort setting**, so it runs at the model's
   default effort (medium or high, by model), whatever the sidebar says.
3. **Gemini's default model may be retired**, and its usage may be counted
   twice (section 19, Gemini rows).
4. **OpenAI's reasoning levels** in `providers.json` (minimal to high) miss the
   documented none, xhigh and max.

## 19b. The other providers (checked 2026-12-26)

Read from each provider's official documentation. "App" is what
`config/providers.json` says today.

| Provider | Models documented now | Context / max output | Reasoning control | Output cap includes reasoning? | Reasoning tokens reported | Continuation | Finish reasons beyond stop/length |
|---|---|---|---|---|---|---|---|
| **DeepSeek** (api-docs.deepseek.com) | `deepseek-flash`, `deepseek-v4-pro`. **`deepseek-chat` and `deepseek-reasoner` (the app's default) appear on no page read**: to verify via the model list | 1M / 384K (default max_tokens 8K without thinking, 64K with) | `thinking` switch + `reasoning_effort`; **on by default at high**; temperature accepted but has no effect when thinking | Not stated (implied by the defaults) | `completion_tokens_details.reasoning_tokens`; whether inside `completion_tokens`: not stated | Prefix completion, beta URL | `content_filter`, `insufficient_system_resource`, `aborted` |
| **Mistral** (docs.mistral.ai) | `mistral-large-4-0` (alias `mistral-large`), `mistral-small-4-0-26-03` (`mistral-small-latest`), `mistral-medium-3-5-26-04` (deprecated, retires 2027-04-30). **`magistral-medium-latest` and `open-mistral-nemo` retired 2026-07-31**; `mistral-large-latest` not stated. GLM served as `zai-glm-5-3`, `zai-glm-5-4` | Large 4: 1M; Medium 3.5, Small 4: 256K; max output not listed | `reasoning_effort`, per model (Large 4 defaults to **high**) | Not stated | No field | `prefix: true` (Large 4, Small 4, Medium 3.5, GLM) | `model_length`, `error` |
| **xAI Grok** (docs.grok.com) | `grok-4.7`, `grok-4.6`, `grok-4.5`, `grok-4.3`, `grok-4.20-*`. **`grok-3` no longer documented** | 500K (4.7, 4.6, 4.5), 1M (4.3) / not stated | `reasoning_effort` per model; 4.7 and 4.6 cannot turn it off | **No**: `max_completion_tokens` covers visible output only | Yes; the example counts it outside `completion_tokens` (the app already handles this) | Not stated | `end_turn` |
| **Perplexity** (docs.perplexity.ai) | **Sonar Chat Completions ended 2026-09-27.** Requests are being reformulated to the Agent API; `"model": "sonar"` is rejected there | Not stated | Agent API `effort` | Agent API: output includes reasoning | Agent API: `output_tokens_details.reasoning_tokens` | Not stated | Agent API uses a response `status` |
| **Z.ai GLM** (docs.z.ai) | All five of the app's ids exist | 1M / 128K | `thinking` (forced on for 5.4, 5.3, 5.3-flash) + `reasoning_effort` (default **max**) | Not stated | No field | Not stated | `sensitive`, `model_context_window_exceeded`, `network_error` |
| **Sarvam** (docs.sarvam.ai) | `sarvam-105b` (128K), `sarvam-105b-conversations` (32K); `sarvam-30b` not found | Output cap by account tier: **Starter 4,096**, Pro 16,384, Business 128,000 | `reasoning_effort` low/medium/high, default low, null disables; off on the conversations model | **Yes** (stated) | `reasoning_tokens` (always 0 on the conversations model) | Not stated | `content_filter` |
| **Ollama** (docs.ollama.com) | Local | Model-dependent | `reasoning_effort` (model-defined) | **Yes**, both caps count reasoning | Not stated | Not stated | Not stated |
| **GPT4All** (docs.gpt4all.io) | Local | Not stated | Not stated | Not stated | Not stated | Not stated | Not stated |
| **Celeris** | Not checked: no public API documentation was looked up. Treated as unknown (cautious path) | | | | | | |

Prices also checked: DeepSeek (flash and v4-pro, peak and off-peak), Mistral
(Large 4, Small 4, GLM 5.3), xAI (4.7, 4.6, 4.5, 4.3, with the 200K tier),
GLM (all five), Sarvam (in rupees, introductory until the end of 2026). They
go into `pricing.json` in T1 with their source and date; several differ from
today's file.

### Consequences for the present app, found by these checks

1. **Perplexity is probably not working as configured.** Its Chat Completions
   API was shut down three months ago. It is the Source Auditor's third
   fallback. Needs either an Agent API adapter or removal: **a decision for
   the user**.
2. **DeepSeek and GLM think by default** (DeepSeek at high, GLM at max) and the
   app never sends `thinking` or `reasoning_effort` to them. Structured calls
   on these providers therefore reason at length unless a non-thinking model is
   chosen. This fits the empty replies recorded on 2026-12-13, which the app
   worked around by picking non-thinking models.
3. **Mistral Large 4 reasons at high by default**; the app sends no effort to
   Mistral. Mistral is the meta provider, so every Planner, moderator, claim
   and consensus call pays for high reasoning by default.
4. **Model lists are stale.** Retired or undocumented: `magistral-medium-latest`,
   `open-mistral-nemo`, `grok-3`, `sarvam-30b`; to verify: `deepseek-chat`,
   `deepseek-reasoner` (DeepSeek's default in the app), `mistral-large-latest`,
   `gemini-2.0-flash`. The app's own live run today used
   `mistral-medium-3.5`, which worked although the docs spell it
   `mistral-medium-3-5`: aliases can outlive the docs, so T1 checks each id
   with a free model-list call where the provider has one, not just the docs.
5. **Output caps are far below what models allow** for DeepSeek (8,192 vs
   384K), GLM (already 131,072), Grok, Mistral and Claude; but **Sarvam's
   16,384 may exceed the account's tier** (Starter: 4,096).
6. **Grok receives `max_tokens`, which xAI marks deprecated**, and its cap
   excludes reasoning, unlike OpenAI's: the same number means different
   things on the two providers. The registry's `output_includes_reasoning`
   exists for this.
7. **Effort levels in `providers.json` are incomplete or wrong** for Grok
   (lists low and high only), GLM (correct for 5.4 and 5.3), Sarvam (correct),
   and missing for DeepSeek and Mistral.

## 20. Decisions (taken 2026-12-26)

The user accepted these defaults:

| Question | Decision |
|---|---|
| Spending limit | None for now; warnings only (the alert thresholds of section 12) |
| Default mode | Standard |
| Dashboard | A new Tokens tab |
| Compression model | The meta provider (Mistral) |
| Perplexity | Switched off until an Agent API adapter exists |
| Sarvam output cap | The smallest documented tier cap, 4,096 |
| Build order | T1 to T6, T1 first: correct model names, limits and reasoning settings |

The questions as first put:

1. **Default spending limit per run**, if any (for example US$1 per debate),
   and whether it should be a hard stop or a warning.
2. **Default mode**: Standard proposed.
3. **Where the dashboard goes**: a new Tokens tab (proposed), or inside
   Timings.
4. **Compression model**: the meta provider (Mistral) proposed.
5. **Perplexity**: write an Agent API adapter, or remove Perplexity from the
   Source Auditor's fallbacks until then.
6. **Sarvam's account tier**, so its output cap is set correctly (Starter
   4,096; Pro 16,384; Business 128,000).
7. **Build order**: T1 to T6 as in the Phase 1 assessment, each committed
   after its tests and a small live check.

## 21. Build notes

### Step 2: recovery (built 2026-12-26)

`R/tme_recovery.R`; hooked into `llm_chat()` and `llm_json()`. Built as in
sections 6 and 9, with these differences and findings:

* **Status** is computed from each handler's `finish_raw`. Perplexity, Grok and
  the other OpenAI-compatible providers use the OpenAI values.
* **Not yet built**: compression on `context_exceeded` (step 6), resending a
  Claude `pause_turn` (the app uses no Claude server tools, so it does not
  arise), the switch to a non-thinking model in 9.3 (failover already covers
  it), and the targeted completion of 9.5 (it needs the manifests of step 6).
* **Decomposition** needs the caller to name the reply's fields (`parts`). Only
  the consensus does so far (`tme_schema_fields()` reads them from its JSON
  template). The other structured calls keep the earlier JSON retry.
* **Lowering effort never goes to "none"**: on DeepSeek that switches thinking
  off, a different model in effect.
* **The cost cap in practice**: a continuation sends the prompt again plus the
  text so far, so with a long prompt (a debate transcript) the 1.5 cap usually
  allows one continuation, not two. Raise `recovery_cost_cap` in
  `config/tme.json` to allow more.
* **Live check** (2026-12-26, under one cent in all):
  * Mistral's prefix continuation returns the prefix too; it is removed.
  * DeepSeek at a 160-token budget spent it thinking, so it took the reduce
    route (a larger budget; its effort was already at the lowest).
  * GLM and Sarvam continued by message. Two stitching faults were found and
    fixed:
    * Sarvam restated three earlier items before going on. The end of the
      text so far is now looked for anywhere near the start of the
      continuation, and the text resumes after it.
    * A model repeated the last word ("often" + "often caused") or dropped
      the space after "6.". Short overlaps of whole words are now removed,
      and the space is put back.

### Step 3: budgets, warnings, modes, the Tokens tab (built 2026-12-26)

`R/tme_budget.R`, `R/tme_dashboard.R`; the Tokens tab in `app.R`; ledger v4.
Built for the decision "no spending limit; warnings only", so it differs from
sections 8 and 12 as follows:

* **No call is granted, cut or denied by a budget.** The budget tree of
  section 8 is kept as allocations to measure against (stages, agents and a
  recovery reserve), not as grants. 8.3 (what to do when the budget is short)
  does not apply. A user's limit (tokens or US dollars, set on the Tokens tab)
  replaces the estimated budget for the warnings only.
* **The estimate is built for a debate only**, from its plan: agents, rounds,
  token limit, the 12-turn history window, moderation each round, and the
  consensus. A turn's reply size is the ledger's median for that model after 5
  turns, otherwise an assumed share of the limit (0.6, or 0.9 for a model that
  reasons). Claim adjudication is not in the estimate; its calls are counted
  under "Claims" with no allocation. The full estimator of section 7 is step 4.
* **Stage transfers and borrowing (8.2, rules 2 and 4)** are not built: with no
  grants there is nothing to transfer. The agent cap becomes a warning, raised
  at 125% of the agent's allocation.
* **Modes** set the effort table, the continuation limit (1, 2, 3) and the
  budget's multiplier and reserve. The compression levels and the quality
  audit come with step 6. The mode chosen on the tab applies to the session
  and is remembered in `prefs/tme.json`.
* **Ledger v4** adds `purpose`, `effort_sent`, `reply_status`, `finish_raw`,
  `recovery_kind` and `grant_tokens`. The rest of section 14's columns
  (`stage`, `estimate_tokens`, `prompt_chars`, `recovery_of`, `attempt_no`,
  quality fields) come with the estimator and the completeness checks.
  `reply_status` is named so to avoid the existing billing `status` column.
* **Run scopes (4.1)** are not needed for warnings-only budgets: a debate's
  calls are already labelled by the ledger context, and the Tokens tab reads
  them from the debate's meter. Background jobs, the Workbench, the Problem tab
  and inventions have no budget yet; their calls show in the "Today" view.
* **Run Integrity** gains "Reply completeness" and "Model records". Budget
  breaches are not reported there: reports carry no usage (the user's rule).

### Step 4: the estimator and the complexity classifier (built 2026-12-26)

`R/tme_estimate.R`; hooked into `llm_chat()` (recording only) and the debate
budget. Built as section 7, with these differences and findings:

* **Estimates are recorded, not acted on.** Section 4.2 lets the grant exceed or
  undercut the caller's `max_tokens`. With warnings-only budgets that is not
  done: the estimate goes into the ledger and sizes the budget. Raising a
  structured call's limit when the ledger's 90th percentile exceeds it is a
  possible later change; recovery (step 2) already handles the cut-offs.
* **Ledger v5** adds `prompt_chars`, `script`, `est_input_tokens` and
  `est_output_tokens` (v4 had appeared the same day; a new file name keeps
  headers apart). A recovery request records only its own prompt size.
* **Older rows count.** Rows written before the purpose column get a purpose
  from their call type (agent turn, moderator, consensus, judge, else
  structured), so the existing ledger informs reply sizes at once. The input
  ratio needs `prompt_chars`, so it is fitted only from new rows; until then
  the prior applies.
* **Per-message overhead.** The live check (three short prompts) showed the
  prior missing each message's fixed tokens: 16 estimated against 25 to 43
  billed. A prior now adds 8 tokens per message. A fitted ratio already
  includes them.
* **Defaults are for real work.** On a three-sentence question the purpose
  defaults (a turn 900 visible, a structured call 1,200, plus assumed
  reasoning) overstate the reply. The ledger's percentiles replace them after
  10 calls of a purpose and model; the Tokens tab's accuracy table shows how
  close they get.
* **Complexity** scores structure as specified. In use it sets one thing: how
  far the debate budget's reply sizes move from the ledger's median towards
  its 90th percentile (0, 0.25, 0.5, 0.75 by level). The app takes the task's
  features from the topic, the problem details, the plan's dimensions, the
  seats, the rounds, live claim adjudication or a seated Source Auditor, and
  the Problem tab's required outputs, criteria and category rules.
* **The nine module estimators are unchanged.** Rewriting each as a call to
  the estimator remains, one at a time with its tests.
* Reading the ledger for the estimator takes about 0.2 s for 535 rows; it is
  re-read at most every 10 minutes per process.

### Step 5: Gemini thinking level, the Responses adapter, Perplexity's Agent API (built 2026-12-26)

Docs read on 2026-12-26: Google's (`aistudio.google.com/docs/thinking`,
`/api-reference/generate-content`, `/docs/models`, `/docs/deprecations`,
`/docs/pricing`), OpenAI's (`developers.openai.com/api/reference/resources/responses`,
the reasoning and migration guides) and Perplexity's (`docs.perplexity.ai/docs/agent-api`,
its migration guide, API reference, models and pricing pages).

* **One adapter for two providers.** Perplexity documents its Agent API as
  supporting the Responses interface, so `.handler_responses` serves both:
  system messages become `instructions`, the rest `input`; `max_output_tokens`
  (at least 16); `reasoning.effort`; `store: false`. The text comes from
  `output[]` items of type `message` (`output_text`). `status` and
  `incomplete_details.reason` become `finish_raw`. Usage comes from
  `input_tokens`, `output_tokens` (which includes reasoning, inferred from the
  docs' example) and `output_tokens_details.reasoning_tokens`, with
  Perplexity's `usage.cost.total_cost` as the provider's cost.
* **OpenAI routing is per model.** Only models in OpenAI's `ResponsesOnlyModel`
  list that the app offers (two healthcare models) carry
  `"api": "openai_responses"`. Chat Completions "remains supported", so the
  rest stay there. OpenAI documents no way to continue an incomplete
  response, so continuation is by message. **Not checked live**: the account
  has no credits (429 on 2026-12-26).
* **Perplexity**: the app's names are translated by `agent_models` in
  providers.json, following the migration guide. Live check (about 0.6 cents):
  * `sonar-pro` searched, cited 4 sources, and Perplexity reported its cost.
  * `sonar` with the web-search tool merely offered answered from memory. With
    `tool_choice: "required"` it searched (about US$0.004). It is sent so,
    since Sonar always searched.
  * The docs state no date for the old Chat Completions endpoint; it is no
    longer used.
* **Gemini**:
  * Sent as `generationConfig.thinkingConfig.thinkingLevel`, upper case. The
    enum is MINIMAL to XHIGH, "recommended for Gemini 3 or later". Whether the
    request body's `generationConfig` takes it was not verbatim on the page
    read; a 400 naming thinking drops the field and resends.
  * Levels and defaults per model come from the thinking page; `thinkingBudget`
    ranges are not stated, and the app does not use it.
  * `candidatesTokenCount` excludes thoughts (the documented
    `totalTokenCount` formula lists them apart), so adding
    `thoughtsTokenCount` to the output does not double-count.
  * `CONTINUATION` is treated as a cut-off. Its continuation token is not used:
    continuation is by message.
  * **Not checked live**: no Gemini key.
* **A step 1 fault found and fixed**: the capability merge used
  `utils::modifyList`, which merges unnamed lists by name, so a model's own
  list of reasoning levels never replaced its provider's. Only glm-5.2 was
  affected (now none to max, as recorded).

### Step 6: completeness and compression (built 2026-12-26)

`R/tme_quality.R`, `R/tme_compress.R`; hooked into `llm_json()` (manifests),
`consensus_engine()` and the app's consensus button.

* **Completeness** as section 10, used by the consensus:
  * The manifest requires `consensus`, `minority_report`, `recommendations`,
    `final_output` and `resolution_type`. The last is always asked for, so it
    is always required.
  * Missing fields get the targeted completion of 9.5: one call, given the reply
    so far, for those fields alone, merged without replacing anything.
  * The outcome is returned as `quality` and logged.
  * Not built: questions and sections for free-text replies are checked when a
    caller gives them, but no caller does yet. `resolution_audit` and
    `cae_synthesis_audit` are unchanged. The optional LLM audit of argument
    quality in Comprehensive mode is not built.
* **Compression at consensus time, not after each turn.** Section 13.1
  compresses after every turn. Done instead before the consensus, only for the
  turns that need it, so debates that never reach the threshold make no extra
  calls and the debate loop is untouched. Summaries are cached on the turn
  records.
* **Fidelity in practice** (live, Mistral, 2026-12-26; about two cents in all):
  * Two short turns (800 characters) came back longer than the originals and
    were rejected. Turns under 1,200 characters are no longer summarised, and
    the prompt gives a word target (half the turn).
  * Two long turns (2,200 to 2,500 characters) kept every fact, but rephrased
    their conditions ("only if" became "requires"). The prompt now asks for
    qualifier clauses word for word, and the retry quotes the clauses lost.
    Then both passed, one at the first attempt, at 43% and 58% of their
    length.
  * Bare "if" was dropped from the qualifier list: it double-counted
    "only if".
* **The limit**: the check is literal. It keeps facts and conditions, but cannot
  see a point stated more strongly. Seen once in the live check, where the
  verbatim clause was also kept. Originals on demand is the remedy.
