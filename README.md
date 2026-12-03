# Multi-LLM Deliberation Laboratory

A configuration-driven Shiny (base R) platform for structured debate between
large language models from different providers. You pose a question; a
**Planner** designs the deliberation; agents argue it over several moderated
rounds; a **Synthesis** step writes the consensus and the dissent; and a
**Run Integrity** report tells you whether the run actually did what you
configured. Nothing in the code is topic-specific — every vocabulary lives in
`config/`.

```
Topic  →  Planner  →  Debate Engine  →  Synthesis Engine  →  Run Integrity
```

## Run it

```powershell
Rscript --vanilla -e ".libPaths('C:/R Projects/renv/library/windows/R-4.4/x86_64-w64-mingw32'); shiny::runApp('C:/R Projects/Debate Simulator', launch.browser = TRUE)"
```

`--vanilla` plus the explicit library path skips renv's autoloader, which
costs about a minute on this machine. Opening `app.R` in RStudio and clicking
**Run App** also works.

### API keys

Each provider's key comes from the **first** of:

1. an environment variable — `OPENAI_API_KEY`, `ANTHROPIC_API_KEY`,
   `GROK_API_KEY`, `SARVAM_API_KEY`, `GEMINI_API_KEY`, `CELERIS_API_KEY`,
   `DEEPSEEK_API_KEY`, `MISTRAL_API_KEY`, `PERPLEXITY_API_KEY`;
2. a key typed on the **Settings** tab (this session only, never saved);
3. `.secrets/keys.txt` — one `provider=key` line per provider, `#` comments
   allowed. The folder is hidden and git-ignored.

`config/secrets.R` is still read as a legacy fallback, but only when
`.secrets/keys.txt` does not exist. Keys are never written into saved sessions
or exports. Local providers (GPT4All, Ollama) need no key.

## Using it

The **sidebar** is always visible: active providers, the provider for the
planner/moderator/synthesis calls, debate mode, moderator, objective, rounds,
max tokens, temperature, reasoning effort, response language, auto-stop,
caching, and **Run Deliberation** / **Stop**. The tabs, in working order:

| Tab | What you do there |
|---|---|
| **Home** | Save, load and delete debates (selecting a saved debate loads it) |
| **Planner** | Topic, problem details, debate title, panel design, critical rules; **Run Planner**, then **Build participants from plan** and **Apply recommended mode/moderator** |
| **Participants** | Edit agents, their providers and per-participant rules; manage the role library |
| **Dimensions** | Review the aspects of the question the debate must weigh |
| **Debate Setup** | Model per provider, run summary, run log |
| **Prompt Preview** | See the exact prompt each agent will receive before spending anything |
| **Live Debate** | Transcript and live cost card |
| **Knowledge Graph** | Claims, evidence and support/contradiction links; GraphML and CSV export |
| **Consensus** | Generate the synthesis; **Run Integrity** and **Debate Quality** cards |
| **Export** | Transcript as PDF / TXT / JSON or a chosen format; save every report to `reports/` |
| **Settings** | Keys, key testing, response cache |

**Build participants from plan assigns providers round-robin.** Check every
seat on the Participants tab afterwards — a Source Auditor on a provider that
cannot browse audits from memory.

### Panel designs

- **Five-role adversarial scrutiny** (default) — four fixed epistemic seats:
  **Source Auditor**, **Proposer**, **Challenger**, **Steelman**. The Planner
  gives each a topic-specific *domain lens*; the consensus step plays the
  Synthesiser. The Source Auditor speaks first each round and, for rounds 1–2,
  sees a conclusion-free claims digest instead of the transcript, so its audit
  is formed independently. The four seats ship with the app
  (`.BUILTIN_ROLES` in `R/agent_factory.R`), so curating your role library can
  never break this panel.
- **Planner's free choice** — the Planner seats experts from your role library.

The five-role panel fixes the mode at *Adversarial Scrutiny* in the plan, and
**Apply recommended mode/moderator** writes that into Debate Setup. To run the
five-role panel under a different mode, change the mode *after* applying the
plan.

### Debate modes (16)

Oxford, Delphi, Courtroom, Scientific Conference, Peer Review, Socratic
Dialogue, Panel Discussion, Round Table, Town Hall, Devil's Advocate,
Fishbowl, Consensus Workshop, Policy Hearing, Six Thinking Hats, Narrative
Forge, Adversarial Scrutiny.

- **Blind first round** (`independent_first_round`): Delphi, Six Thinking Hats
  and Adversarial Scrutiny. In round 1 nobody sees anyone else's opening.
- **Staged modes** (`phase_sequence`): Six Thinking Hats (6 stages) and
  Narrative Forge (8). Rounds are mapped *linearly* onto the stages, so a
  short run skips middle stages rather than truncating the end — 3 rounds of
  Six Thinking Hats run White, Black and Blue only. Use 6 rounds for all six
  hats.

## Can I trust this run?

**Run Integrity** (Consensus tab; not yet included in exports) compares what the run was
configured to do with what it actually did. Eleven checks, each added after
the app once degraded *silently* in exactly that way:

| Check | Catches |
|---|---|
| Seat fidelity | an agent served by a different provider than assigned (failover) |
| Model diversity | two seats collapsing onto the same model |
| Settings honoured | parameters a provider refused (e.g. temperature) |
| Citation integrity | citation markers with nothing behind them; sources from a model that cannot browse |
| Retrieval | a web-capable seat that stopped returning sources |
| Protocol | the run used a different mode from the plan's recommendation |
| Synthesis | a debate saved with no consensus at all |
| Moderator vocabulary | off-schema node types / relations, which downstream counts drop |
| Moderator extraction | rounds where the moderator's extraction failed (heuristic fallback) or came back empty |
| Cost reliability | models with no pricing entry, billed at a placeholder rate |
| Turn completion | turns that failed and stand as `[ERROR]` |

Checks whose data a session doesn't contain report *not recorded* rather than
a false pass.

The **Debate Quality** scorecard rates process (grounding, clash, structure,
reasoning, idea work) — not whether the conclusion is right. Treat it as
coarse: in controlled experiments its critical-engagement dimension scored
Low for almost every debate, however much argument there was
(`Debate_Mode_Comparison.docx`, section 8).

## Layout

```
app.R                   Integration layer: UI (bslib navbar, 11 tabs) + server wiring + round loop
R/
  config_loader.R       Loads config/ into CONFIG; keys.txt reader; accessors
  llm_api.R             Provider abstraction (openai_chat / anthropic / gemini), token clamp, cache
  prompt_templates.R    Persona, turn, planner prompts; robust JSON extraction
  planner.R             Topic -> deliberation design (LLM + heuristic fallback); five-role panel
  agent_factory.R       Agents from roles / plans; built-in five-role seats
  moderator.R           Per-round structured extraction + heuristic fallback
  knowledge_graph.R     Claim/evidence graph (igraph + visNetwork), idea evolution
  debate_engine.R       Phase selection, turns, citation checks, claims digest, quality scorecard
  synthesis_engine.R    Consensus engine + rendering (PDF via headless Chrome, HTML, MD, JSON)
  integrity.R           Run Integrity report
  reports.R             Report bundles under reports/
  memory.R              Agent memory + session save/load (keys never persisted)
  ui_helpers.R          bslib theme + small UI building blocks
config/
  providers.json        11 providers, 50 models, token limits, timeouts, web_search capability
  pricing.json          per-1M-token rates, with sources
  roles.json            your role library (roles.backup-*.json are automatic backups, never loaded)
  debate_modes.json  moderators.json  objectives.json  domains.json (dimensions)
  reasoning_styles.json  evidence_types.json  output_formats.json  narrative_types.json
  critical_rules.txt    rules applied to every agent unless a participant overrides them
  secrets.example.R     blank template
.secrets/keys.txt       your keys (hidden, git-ignored)
tests/testthat/         test suite (see below)
packaging/              portable Windows build (BUILD.md)
sessions/  reports/     saved debates and exported bundles (git-ignored)
```

## Extending — config only, no R changes

| Add a… | Edit only… |
|---|---|
| OpenAI-compatible provider or model | `providers.json` (+ `pricing.json`) |
| Expert role | `roles.json`, or the Participants tab's library |
| Reasoning style / evidence type | `reasoning_styles.json` / `evidence_types.json` |
| Debate mode or staged protocol | `debate_modes.json` (`phase_sequence`, `independent_first_round`) |
| Discussion dimension | `domains.json` |
| Moderator personality | `moderators.json` |
| Output format / objective | `output_formats.json` / `objectives.json` |

A genuinely new API *shape* needs one handler plus an `api_type` in
`R/llm_api.R::API_HANDLERS`; everything else stays config.

## Tests

```powershell
Rscript --vanilla run_tests.R
```

The offline suite (about 580 tests, under a minute) makes no API calls.
`run_tests.R live` adds live provider checks and **spends money**;
`run_tests.R <pattern>` runs matching files only, e.g. `integrity`. The suite
also replays real saved sessions where they exist on the machine, and skips
those tests where they don't.

## Notes

- **Concurrency:** cooperative-sequential. Agents speak in order, and the
  server yields to Shiny between turns via `later::later()`, so the UI stays
  live and **Stop** works mid-run.
- **Token budget:** *Max tokens* (256–8192) covers hidden reasoning **and**
  the visible answer. Thinking-mode models can spend all of it on reasoning
  and return an empty turn; the sidebar warns below 2,600 when a
  thinking-mode provider is active. Every request is
  clamped in one place (`effective_output_tokens`) to the provider's cap and
  its context window. Planner, moderator and synthesis calls use their own
  6,000-token budget (`META_MAX_TOKENS`).
- **Timeouts:** set per provider (`timeout_sec` in `providers.json`): 300 s
  for most cloud providers, 600 s for local ones. Claude and Gemini have none
  set and use the 90 s default. Reasoning models can take two minutes on a
  long round.
- **Retrieval:** only Perplexity (native) and Grok (optional) can browse.
  Seat a Source Auditor on one of them, or its sources are memory, not search.
- **The meta model matters more than the moderator's style.** Planner,
  moderator and synthesis always run on the meta provider's `default_model`
  from `providers.json` — the Debate Setup model selector applies to debaters
  only. A reasoning model there can spend its whole budget on hidden
  reasoning and return nothing: DeepSeek's default, `deepseek-reasoner`, did
  this repeatedly in controlled experiments. Prefer a meta provider whose
  default is not a reasoning model. Moderator *style* had no measurable
  effect in the same experiments.
- **Caching** is in-memory per session; clear it from Settings.
