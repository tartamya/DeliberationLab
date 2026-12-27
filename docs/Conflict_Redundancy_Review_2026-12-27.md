# Conflict and redundancy review -- 2026-12-27

Scope: the whole app at commit `513e22c` (912 top-level functions in `R/`,
`app.R`, the config files). Method:

* scripted scans for functions defined twice, never called, or called only by
  tests;
* a config cross-check of `providers.json`, `model_capabilities.json` and
  `pricing.json` per offered model;
* a list of every handler that writes the same debate setting;
* reading the code paths where they meet.

Nothing was changed by this review.

## A. Conflicts -- behaviour that can go wrong (fix recommended)

| # | Conflict | Effect | Fix |
|---|---|---|---|
| A1 | **Two ways to apply the problem's method settings disagree.** The Problem tab's "Apply these settings" sets mode, moderator, objective **and panel**. "Use for the debate" (added 2026-12-26) sets the first three, **not the panel**. | A method that suits the five-role panel leaves the free panel selected, so the Planner plans the wrong kind of panel. | One shared function, used by both, that includes the panel. |
| A2 | **"Use for the debate" can switch off a narrative target.** The target works only in the Narrative Forge mode (`narrative_fragment()`). Changing the mode to the method's makes it silently inactive. | A story-engineering run loses its target, with no message. | Keep Narrative Forge when a target is set, and say why. |
| A3 | **Mistral's default meta model is deprecated and has no price.** `meta_default_model("mistral")` picks `mistral-medium-3.5`: the first model in the list that is marked as not thinking. Mistral lists it as deprecated, and `pricing.json` has no entry. | The default provider for Planner, Moderator and Synthesis bills at the guessed `_default` rate. The token budget leaves money out ("a model has no price"). The model will stop working when Mistral retires it. | Put `mistral-small-latest` (current, priced, does not think) first; keep 3.5 at the end of the list, or remove it. |
| A4 | **Two sources of truth for "does this model think?"** `model_thinks()` reads `providers.json` `thinking_models`. The Token Management Engine reads `thinks_by_default` from the capability file. They disagree for 14 models: every Claude model, all five Gemini 3.x models, Grok 4.5, Magistral. | The model lists' "thinks" markers and the meta-model default use one answer. The effort sent and the estimates use the other. Example: Grok 4.5 is offered as the non-thinking default yet is sent a reasoning effort. | `model_thinks()` reads the capability record when one exists; `thinking_models` becomes the fallback for unrecorded models. |
| A5 | **Token count ignores the script.** `llm_count_tokens()` counts characters / 4 for every language. The estimator (step 4) assumes 0.6 tokens per character for Devanagari. | For Marathi and Hindi prompts the input is under-counted about 2.4 times. That weakens both the "prompt exceeds the context window" check and the output clamp (window - input - 768). It matters for Sarvam's 32K model, where a 400 error can follow. | `llm_count_tokens()` uses the estimator's ratio for the text's script. |
| A6 | **Two turn-size estimates disagree.** The debate budget assumes 60% of the token limit (90% if the model thinks). The per-request estimator uses 900 visible tokens plus assumed reasoning. Both are replaced by the same ledger figures once enough calls exist. | Until then the Tokens tab's budget and the ledger's per-request estimates differ for the same turn. | The budget takes the turn size from the estimator. |

## B. Redundancies -- duplicate logic or data (clean-up)

| # | Redundancy | Detail | Suggestion |
|---|---|---|---|
| B1 | **Output caps in two files.** | `providers.json` `max_tokens` (8,192) is overridden by the capability record for 17 verified models (64K to 393K). The file's comment still says it "clamps every request". | Say in `providers.json` that it is the fallback for models without a record, or drop it for those providers. |
| B2 | **Reasoning levels in two files.** | `providers.json` `reasoning_effort_levels` differ from the capability levels for Grok (low/high vs low to xhigh) and GLM 5.2. They are used only for models without a record. | As B1. |
| B3 | **Identical text helpers.** | `.arg_str` (argument_check.R) and `.res_str` (resolution_check.R) are the same line. `.tme_str`, `.tme_col` and `.cae_str` overlap. | Use `.cae_str` / `.cae_chr` (the shared ones) throughout. |
| B4 | **The cost formula twice.** | `llm_cost()` and `usage_row()` each compute (prompt - cached) x input + cached x cached rate + output x output + fee. | `usage_row()` calls `llm_cost()`. |
| B5 | **Token counting three ways.** | `llm_count_tokens()` (chars / 4), the estimator's fitted ratio, and the compression plan's inline `* 0.25`. | One function (see A5). |
| B6 | **Two "records to table" converters.** | `usage_to_df()` (synthesis_engine.R) and `tme_records_df()` (tme_budget.R) turn the debate meter's records into a data frame with overlapping columns. | One converter. |
| B7 | **Nine module cost estimators beside the engine's.** | Problem, Structure, Invention, Workbench, claims (2), methodology audit, Root Cause (2) each estimate their own cost. | Rewrite each as a call to the estimator, one at a time (step 4's deferred item). |
| B8 | **Unused functions.** | Never called: `role_categories`, `roles_in_category` (config_loader.R), `llm_model_list` (llm_api.R), `list_sessions` (memory.R), `tme_limits` (tme_registry.R). | Remove. |
| B9 | **Built but not wired.** | `tme_registry_problems()` was meant for Run Integrity but only tests call it. Also only in tests: `pst_taxonomy_problems`, `integrity_text`, `arg_summary_text`, `usable_evidence`, `is_builtin_role`, `bg_selftest`; some are diagnostic by design. | Wire `tme_registry_problems()` into Run Integrity; leave the diagnostics. |
| B10 | **Stale prices.** | Priced but offered by no provider: grok-3, grok-2-latest, sarvam-30b, open-mistral-nemo, sonar-reasoning, llama3.1, qwen2.5. sarvam-105b has a price and a capability record but is not in Sarvam's list. | Remove the retired ones; offer sarvam-105b or drop its entries. |
| B11 | **Missing prices.** | Offered but unpriced: gpt-6.2-sol-healthcare, gpt-6.2-astra-healthcare, gpt-5.6-sol, glm-5-latest (on Mistral), mistral-medium-3.5, magistral-medium-latest. | Add from the providers' price pages (a docs check). |
| B12 | **An unreachable check.** | `handle_run_click()` still checks for an empty roster after the step gate, which already requires a built roster. | Remove. |
| B13 | **Overlapping consensus checks.** | The completeness manifest (step 6) requires `resolution_type`; the resolution audit also flags a missing type. One fills the gap, the other judges it, so the overlap is deliberate. | Keep; note it in the code. |

## C. Design notes -- not faults, but worth knowing

* **Six places set the debate mode:**
  * Topic Finder "Use as debate topic";
  * Planner "Apply recommended mode";
  * "Shuffle settings";
  * Problem tab "Apply these settings";
  * "Use for the debate";
  * loading a session.

  The last click wins, and the Planner's recommendation itself now follows the
  problem's method. A1 and A2 make the problem's two paths agree; the rest is
  by design.
* **Three stop mechanisms:** the deliberation's Stop (after the current turn),
  the Workbench's Stop, and Cancel on background jobs. Each fits its own
  engine.
* **Three preference files** (`ui_prefs.json`, `tme.json`, `billing.json`),
  each with its own read and write functions in the same pattern. A shared
  helper would save a little code, but nothing is wrong.

## D. What was done (2026-12-27)

| # | Status |
|---|---|
| A1, A2 | Fixed: `apply_method_settings()` serves both paths and sets the panel. When a narrative target is set it leaves the settings alone and says why. |
| A3 | Fixed: Mistral's list puts `mistral-small-latest` before `mistral-medium-3.5`, which records its retirement date (2027-04-30). |
| A4 | Fixed: `model_thinks()` reads the capability record, else `thinking_models`. The new `model_slow()` keeps the found-slow marker. When every model thinks, the preselection is the provider's default. |
| A5 | Fixed: `llm_count_tokens()` uses the per-script ratio; the compression plan uses it too (B5). |
| A6 | Fixed: the budget's assumed turn size comes from `tme_estimate_call()`; the two share settings were removed. |
| Found during the fixes | Local providers were billed at `_default` (their tags matched no price). Fixed with `pricing.json` `free_providers`, read by `usage_rates()`. |
| B1, B2 | The providers file's comment says its caps, levels and thinking list are the fallback for unrecorded models. |
| B3 | `.cae_join()` replaces the identical `.arg_str` and `.res_str`. |
| B4 | `.cost_at_rates()` is the one formula. `llm_cost()`, `usage_row()` and `model_price()` all go through `usage_rates()`. |
| B6 | Left: `usage_to_df()` feeds the cost table and exports; `tme_records_df()` feeds the Tokens tab. Their columns differ by purpose. |
| B7 | Left for later, as decided. |
| B8 | Removed: `role_categories`, `roles_in_category`, `llm_model_list`, `list_sessions`, `tme_limits`. |
| B9 | `tme_registry_problems()` feeds Run Integrity's "Model records" check. |
| B10, B11 | Stale prices removed. Added from the providers' pages (read 2026-12-27): gpt-6.2-sol-healthcare, gpt-6.2-astra-healthcare, gpt-5.6-sol, magistral-medium-latest; Mistral Small corrected to 0.15 / 0.6. Still unpriced on purpose: mistral-medium-3.5 (no published price) and glm-5-latest on Mistral (not listed by Mistral). |
| B12 | The unreachable roster check was removed. |
| B13 | Comment added at the consensus manifest. |
