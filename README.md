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
   `DEEPSEEK_API_KEY`, `MISTRAL_API_KEY`, `ZAI_API_KEY` (GLM), `PERPLEXITY_API_KEY`;
2. a key typed on the **Settings** tab, or loaded there with **Load keys from
   a file...** (the user's own `provider=key` file, as below; the uploaded copy
   is deleted as soon as it is read). These last for the session and are never
   saved on the app's computer. Ticking **Remember these keys on this
   computer** keeps them in the browser's own storage on the user's computer
   (not on the server) and fills them in at the next visit; unticking removes
   them. Meant for a hosted copy of the app, where it cannot read the user's
   own key file;
3. `.secrets/keys.txt` — one `provider=key` line per provider, `#` comments
   allowed. The folder is hidden and git-ignored.

`config/secrets.R` is still read as a legacy fallback, but only when
`.secrets/keys.txt` does not exist. Keys are never written into saved sessions
or exports. Local providers (GPT4All, Ollama) need no key.

## Using it

**The objective** (sidebar → *Objective*) is what the debate is for: Truth
Seeking, Consensus, Brainstorming, Policy Recommendation, Decision Support,
Research Agenda, Teaching, Red Teaming, Strategic Planning, Risk Analysis or
Investment Evaluation. The Planner designs the dimensions and questions to serve
it, every participant's turn is told it, the moderator reports each round's
progress toward it, and the consensus puts first what it calls for -- the most
promising ideas for Brainstorming, the ranked open questions for a Research
Agenda, the ranked risks for Risk Analysis -- while keeping all its sections.
Each objective's wording is in `config/objectives.json` (`prompt_fragment` for
the turns, `synthesis_focus` for the consensus). Claim adjudication and Root
Cause apply the same rules whatever the objective.

The **sidebar** is always visible: active providers, the provider for the
planner/moderator/synthesis calls, debate mode, moderator, objective, rounds,
max tokens, temperature, reasoning effort, response language, auto-stop,
caching, and **Run Deliberation** / **Stop**. The tabs, in working order (find and define, prepare, debate, diagnose and solve, deliver; then the checks and settings):

| Tab | What you do there |
|---|---|
| **Home** | Project status; **Start a new problem**; save, load and delete debates (selecting a saved debate loads it) |
| **Topic Finder** | Upload a PDF, Word (`.docx`) or text file; get up to 5–20 debatable issues ranked by importance, as a list or a **dependency map**; save issues as debate topics, or save the map for the Workbench |
| **Problem** | Define a messy problem precisely (symptoms, scope, criteria, assumptions, approach), then **Use for the debate** |
| **Workbench** | Run a saved dependency map bottom-up: one debate per question, in resolution order, each verdict fed to the debates that depend on it |
| **Planner** | Topic, problem details, debate title, panel design, critical rules; **Run Planner**, then **Build participants from plan** and **Apply recommended mode/moderator**; untick any of the plan's **discussion dimensions** |
| **Participants** | Edit agents, their providers and per-participant rules; manage the role library |
| **Debate Setup** | Model per provider, run summary, run log |
| **Live Debate** | Transcript and live cost card |
| **Knowledge Graph** | The moderator's notes after each round: claims, evidence and links, as a graph or an argument map; GraphML, CSV and map export |
| **Consensus** | Generate the synthesis; the argument map and position matrix; claim adjudication; **Run Integrity** and **Debate Quality** cards |
| **Root Cause** | The debate's effects and their root causes: analyst, challenger and judge, under fixed rules |
| **Hypotheses** | Competing explanations tested against the evidence: a matrix of consistent and inconsistent evidence, statuses set by fixed rules, the most informative next check; diagnosis approval |
| **Invention** | Generate and test ideas for the problem: seats, methods, prior art, votes and a shortlist |
| **Options** | Compare interventions against your criteria: two raters, must-haves, calculated scores, Pareto, sensitivity; approve one |
| **Export** | Transcript as PDF / TXT / JSON or a chosen format; save every report to `reports/` |
| **Prompt Preview** | See the exact prompt each agent will receive before spending anything |
| **Tokens** and **Call timings** | The debate's token budget and warnings; how long each call took |
| **Billing** | Fees per stage, the author and the client, printed on the reports |
| **Settings** | Keys, key testing, response cache, which tabs to show |

**Build participants from plan assigns providers round-robin.** Check every
seat on the Participants tab afterwards — a Source Auditor on a provider that
cannot browse audits from memory.

### Topic Finder

- **Reads** PDF (text PDFs; scanned ones need OCR first), `.docx`, `.txt` and
  `.md`. Legacy `.doc` is refused with a message — save it as `.docx` first.
- **Provider and model are chosen on the tab** (any provider with a usable
  key). They start at the sidebar's Planner/Moderator/Synthesis provider and
  its default model, but are independent of it. Prefer a non-reasoning model
  such as `deepseek-chat` or `gemini-2.0-flash`. Other providers are tried
  only if you tick **If this provider fails, try other providers**, and the
  notification then names the one that actually served.
- **How many issues:** choose 5, 10 (default), 15 or 20. It is a ceiling,
  not a quota — the model is told to return fewer rather than pad the list
  with weak or overlapping issues, and the tab says "7 found (up to 10
  requested)". Above 10 the work is batched (the most important ten, then
  further issues distinct from those), so no reply outgrows its budget.
- **Long documents:** over ~40,000 characters, the default read samples eight
  evenly spaced excerpts (a 188-page report is about 8% read), and the tab
  says how much. Tick **Deep Read** to read all of it: the document is split
  into 40,000-character sections at paragraph breaks, each section yields a
  few candidate issues, and a final call merges near-duplicates and ranks the
  top N for the document as a whole. One call per section plus one (13 + 1
  for a 188-page report: about $0.05 on `deepseek-chat`, $0.60–0.90 on
  Claude or GPT). Each issue records the sections it came from; a failed
  section or merge is reported, never hidden. Map mode then works from the
  issues' own sections. Pages with no extractable text (charts or scans as
  images) are counted and reported, since their content is never read.
- **Ranking:** the model returns a rank and a 0–100 importance score per issue
  (stakes, breadth, centrality, how live the disagreement is, decision
  relevance). Its ranks are used when consistent; otherwise issues are ordered
  by importance.
- **Grounding check:** every issue carries a verbatim passage, which the app
  looks for in the document's extracted text.
  - **Tolerant of PDF damage.** Words hyphenated across lines, ligatures, accents, page breaks,
    two columns and an ellipsis inside a quote are all handled. A passage counts as located
    when it occurs exactly, when 80% of its five-word runs occur, or when 90% of its words
    occur in order within a short stretch.
  - **"Not located" means only that.** Text extraction fails often, so it is never evidence
    that a passage is misquoted. The panel is told so, in the problem details and in its
    rules.
  - **A warning when most passages fail.** If most passages are not located, the tab and the
    report say the extraction is the likely fault.
  - **This came from a real case (28 Dec 2026).** A correct quotation from the Coleman essay was
    reported "not found". The panel then called it "verified as inaccurate", and the error spread
    into the consensus and Root Cause.
- **The document's date:** the extraction also reads the year or date the document
  states. You can correct it in *Document written*. It is saved with each topic, and the
  problem details tell every role that relative time phrases ("the previous 200 years") count
  from that date, not from today.
- **Evidence wording rules** reach every prompt that weighs evidence: the debate turns, the
  claim judge, the consensus and Root Cause.
  - A source that a database shows to exist is *found*, not *verified*.
  - A passage that was not located is not evidence of misquotation.
  - Relative time phrases count from the document's own date.

  Root Cause's evidence pack also carries the debate's background (the source passages and
  the date) as context. The Problem tab's drafter asks about an abbreviation it cannot
  resolve instead of guessing. The consensus's quality card is called *Debate process
  quality*: its headline is capped when reasoning integrity is low or no citation is properly
  sourced, and it says it measures how the debate was run, not whether it is right.
- **Suggested debate structure per issue:** a second call (same provider and
  model) picks a panel design, mode, moderator, objective, rounds and 3–5
  perspectives for each issue, from this app's own configuration — each mode
  is described to the model by its `suited_to` text. The app then validates
  every suggestion: unknown names are replaced, a five-role panel always runs
  Adversarial Scrutiny, and staged modes get one round per stage (Six
  Thinking Hats → 6). Each change is shown as "Adjusted by the app". If the
  call fails, issues get the app default, marked as such; **Suggest
  structures again** retries.
- **PDF report:** **Save PDF report** writes `debate_issues_report.pdf` into
  its own dated folder under `reports/` (with a manifest and a row in
  `reports/index.csv`); **Download PDF report** gives you a copy. It covers the
  overview table, then for each issue the question, why it matters, both
  cases, the source passage and whether it was found, and the suggested
  structure with each mode's and moderator's description and the rationale.
- **Dependency map** (Output: Dependency map): up to 10 top issues, each with
  up to 3 **prerequisite questions** (factual ones included — they are the
  leaves of the map), every node classified as factual, causal, value,
  forecast or design, and the issues that must be settled before others.
  Shown as an interactive map (prerequisites at the bottom) with a
  **resolution order** table; cycles are broken and noted. Prerequisites get
  a lighter structure by kind — factual → Scientific Conference, 2 rounds;
  causal → Adversarial Scrutiny; forecast → Delphi; value → Consensus
  Workshop; design → Round Table. **Save map** keeps it in `topics/maps/` for
  the Workbench. The PDF report then includes the map, the order and the
  prerequisites.
- **Saved topics** live in `topics/topic_bank.json`, kept across sessions,
  structure included. **Use as debate topic** replaces the Planner's topic
  *and* problem details (issue, both sides, source passage, suggested
  perspectives) and applies the structure to the panel design, mode,
  moderator, objective and rounds.

### Workbench

- **What it does:** runs a saved map **bottom-up**. Each question becomes a
  real debate with its own structure and a panel built from its suggested
  perspectives. The per-node debate mirrors the main run loop exactly: blind
  first round, the Source Auditor's audit window, one moderator record per
  round, then synthesis.
- **Verdicts propagate:** after each debate one small call classifies it as
  **settled**, **contested** or **unknown** (strictly: an unrefuted objection
  means contested), with a conclusion, confidence and the strongest remaining
  objection. Every debate that depends on it receives those findings —
  settled ones as its working basis, open ones to be argued conditionally.
- **Seats:** debater providers are dealt round-robin for model diversity; the
  Source Auditor (and the first expert on a factual question) goes on
  Perplexity when you include it. Celeris is left out of the default seats
  because its context window overflows on long debates. Max tokens,
  temperature, reasoning effort and language follow the sidebar. Moderator,
  synthesis and verdicts use the provider and model chosen on the tab.
- **Runs in the background** (a separate R process), so the app stays usable;
  progress updates every few seconds. State is saved after every question in
  `topics/workbench/<run>/`, so **Stop** and **Resume last run** pick up where
  it left off, and failed questions are retried on resume. API keys reach the
  background process as environment variables only — never written to disk.
- **Before:** a rough cost range. **After:** a summary of where the decision
  stands, what it hinges on and what would reduce the uncertainty; the map
  coloured by verdict; and a PDF report (**Save PDF report** →
  `reports/…/workbench_report.pdf`).
- **Caution:** a wrong "settled" verdict propagates to everything built on
  it — check the settled findings your key issues rest on. And model panels
  tend towards the middle position; treat a confident compromise with care.

### Panel designs

- **Five-role adversarial scrutiny** (default) — four fixed epistemic seats:
  **Source Auditor**, **Proposer**, **Challenger**, **Steelman**. The Planner
  gives each a topic-specific *domain lens*; the consensus step plays the
  Synthesiser. The Source Auditor speaks first each round and, for rounds 1–2,
  sees a conclusion-free claims digest instead of the transcript, so its audit
  is formed independently. The four seats ship with the app
  (`.BUILTIN_ROLES` in `R/agent_factory.R`), so curating your role library can
  never break this panel.
  - **Each seat has its own provider order** (the user's choices):

    | Seat | Provider order |
    |---|---|
    | Source Auditor | Grok, Claude, Perplexity |
    | Proposer | GLM, DeepSeek, Claude, OpenAI |
    | Challenger | DeepSeek, OpenAI, Sarvam, Mistral |
    | Steelman | GLM, Claude, OpenAI, DeepSeek |

  - **Seating:** seats are filled in speaking order. Each takes its first
    *ticked* choice that another seat has not taken. It shares only when none of
    its choices is free (so with Claude and OpenAI unticked, the Steelman shares
    GLM with the Proposer).
  - **Failover:** if a seat's provider fails mid-debate, it moves strictly in its
    own order before the general failover order applies. Perplexity is allowed
    only for the Source Auditor, whose order names it.
  - The orders are set by each role's `preferred_providers` field, and a role in
    your library can carry one too.
- **Planner's free choice** — the Planner seats experts from your role library.
- **One expert per dimension** (analytical diversity) — the Planner chooses the
  dimensions the question must be judged on (about the target number, at most 8),
  then seats one expert to **lead** on each: its own domain lens, and a reasoning
  style no other seat has. Fixed rules make this true whatever the model returns:
  every dimension gets exactly one owner (one missing from the reply is filled
  from your role library, guided by the dimension's recommended categories in
  `config/domains.json`), experts follow the dimensions' order, and a repeated
  reasoning style is swapped for a free one; the plan says what was changed.
  - Each participant's instructions name its **lead dimension**: bring its
    evidence and questions and say so when the debate neglects it. Everyone still
    sees the full list of dimensions.
  - **Only ticked dimensions get a seat** when you build participants; unticking
    one after building leaves its expert seated. Dimensions the Problem tab adds
    get an owner too. The Participants table shows a *Leads on* column, and
    editing a participant keeps its lead dimension.
  - The mode and moderator stay free choices. Without the AI planner, the
    keyword heuristic seats one library expert per chosen dimension.

### Dimension coverage (Consensus tab, Run Integrity and the report)

After a debate, a table on the Consensus tab shows how the debate's attention
was shared between the dimensions in play (the ticked ones), for any panel design:

- **Share** -- in every turn the words that mark each dimension are counted (its
  own name counts double; the describing words come from its description and
  questions in `config/domains.json` and the Planner's reason for choosing it).
  The turn's attention is split between the dimensions in proportion, and a
  dimension's share is the average over the turns. A bar against a dashed line
  at an even share (1 / the number of dimensions).
- **Status** -- *covered*; *little attention* (under 40% of an even share);
  *hardly discussed* (under 10%).
- **Main focus** -- the turns in which it was the leading dimension.
- **Who gave it attention** -- the participants who supplied its share.
- **Leads on it** (one expert per dimension) -- the owner, flagged *seldom on it*
  when it gave its own dimension less than an even share of its turns.

Run Integrity adds a *Dimension coverage* check naming the gaps, and the
consensus report (PDF, text, clipboard, session folder) carries the table. It
is a word count, not a judgement: a dimension argued in other words is
undercounted. A yes/no "was it mentioned" test was tried first and dropped --
turns of 800-1,000 words "mentioned" every dimension in nearly every turn. No
AI call; `R/dimension_coverage.R`.

**Judge coverage with AI** (button under the table) -- one call to the meta
provider reads the debate and says, for each dimension in play, whether it was
*argued substantially*, *touched in passing* or *not addressed*, by whom and how
deeply, with a verbatim quote of its best treatment and what a proper treatment
still lacks, plus a line on the balance of the debate. The button shows the
estimated tokens and cost (a live check on an 8-turn debate: about 12k tokens,
$0.0025 on Mistral Small, 15 seconds). The reply is checked: unknown dimensions
and participants are dropped, and a quote must appear in the debate (verbatim,
or with at least 80% of its words in one unbroken run) or it is left out --
models paraphrase, and the report says how many quotes were dropped. When
judged, the AI verdicts replace the word count's in Run Integrity (a lead who
did not argue its own dimension is named). The judgement belongs to the debate
as it was: a later turn or other ticked dimensions mark it stale (*judge
again*). It is saved with the session, cleared by a new run, and appears in the
consensus report.

### Unsourced claims (Run Integrity)

The citation check only sees numbered markers ([1], [2]). A debate can still lean
on prose such as "studies show", "research finds" or "found in legal databases"
with no actual source -- one saved debate cited "access-to-justice studies" for a
60% figure four times and was marked clean. Run Integrity now has an *Unsourced
claims* check, and a list under it shows each such sentence with its round and
speaker (the claim highlighted).

- **Counted:** a sentence that claims a body of evidence (studies, research,
  analyses, data, surveys, models... show / find / suggest...) or points to a
  vague place ("found in legal databases", "well documented").
- **Not counted:** a source named next to the claim (a year, a [n] marker, a link,
  "et al.", an organisation, an acronym such as IMA or WHO, a journal in italics,
  authors); negations ("the studies do not show", "no evidence suggests");
  hypotheticals ("where the evidence shows"); back-references ("the cited
  surveys"); and sentences that say their source is unverified (counted apart as
  honest). A place or a law is not a source: "evidence from Maharashtra projects"
  and "analyses under the IT Act show" are counted.
- **Warning** when an unsourced claim carries a figure (a percentage), or there
  are five or more; a few general claims are listed without a warning. The same
  figure repeated by one participant is named.

It is a word pattern, not a fact check: it shows where to look. On 71 saved
debates it warned on 41, almost all run without a web-search seat.

### Methods and reproducibility (Consensus tab, Methods page, and the report)

A debate is recorded as an experiment. When a run starts, the app records its
**protocol** -- the settings (mode, moderator, objective, rounds, temperature,
output limit, reasoning effort, meta model, adjudication, rules), the shared
material (topic, problem details, critical rules, fingerprinted) and each seat
(role, lens, reasoning style, provider and model, web access, rules, view of the
transcript) -- and each seat's **system prompt is captured as it is sent**, with a
fingerprint per turn, so the record is what ran, not a reconstruction. The app
version (commit), R version and a fingerprint of the configuration files go in too.

The Methods page answers nine questions from the protocol and what the run
produced, each marked *recorded*, *partly* or *not done* -- a gap is stated, never
filled in:

1. the exact models, as each provider reported them, per seat and per call type
   (planner, moderator, synthesis, checks), with failovers and sampling settings;
2. the system prompts and role instructions (fingerprints; the full texts in the
   reproducibility pack);
3. whether the material was identical, with every difference between seats
   (a claims-digest window, own or no rules, extra instructions, web access);
4. web research: which seats could search, and how many of their turns returned
   sources;
5. how references were verified: the automatic checks, claim adjudication, the
   methodology audit, and whether a person checked them;
6. the round structure: mode, rounds run of planned, stages, a blind first round,
   speaking order, moderator summaries;
7. how the consensus and minority position were reached (one synthesis call, no
   vote; the verdict check; the minority report);
8. the replicate runs: what was held the same, and whether the verdict held;
9. human review: recorded on the page (reviewers, independent or involved, what
   they reviewed, date, findings); otherwise every evaluation is said to be by
   AI or a fixed rule.

*Reproducibility pack (.txt)* downloads the record, the settings, the shared
material and every seat's system prompt in full. The record is appended to the
consensus report (PDF, text, clipboard, session folder) and saved with the
session. Debates saved before 1 Jan 2027 have no protocol: their answers come
from the turns and the saved settings, and say so. LLM outputs vary between runs;
the record makes the protocol repeatable, and Replicates measure the variation.
`R/methods_record.R`.

The five-role panel fixes the mode at *Adversarial Scrutiny* in the plan, and
**Apply recommended mode/moderator** writes that into Debate Setup. To run the
five-role panel under a different mode, change the mode *after* applying the
plan. The moderator is not fixed: the plan keeps the one selected (Neutral only
when none is). The plan shows where its mode and moderator came from: your selection,
the Topic Finder's suggested structure, the five-role panel or the planner's own
choice. When the mode is yours, the planner's note on it is labelled *Planner's comment*.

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

## Conflict and redundancy review (2026-12-27)

A review of the whole app (`docs/Conflict_Redundancy_Review_2026-12-27.md`)
found six conflicts and thirteen redundancies; fixed:

* **The problem's method settings** are applied by one function, from "Apply
  these settings" and from "Use for the debate" alike, panel included. A
  narrative target keeps its Narrative Forge mode, and the message says why.
* **Mistral's default model** for the Planner, Moderator and Synthesis is now
  `mistral-small-latest` (current, priced from Mistral's page, does not think),
  not `mistral-medium-3.5` (deprecated since 2026-10-31, retired 2027-04-30, no
  published price).
* **"Does this model think?"** has one answer: the model's capability record,
  else the providers file. The model lists mark models that reason *(thinks)*,
  and those found slow in practice *(thinks: slow)*. When every model of a
  provider thinks, the provider's own default is preselected.
* **Tokens are counted by script** everywhere, so Marathi and Hindi prompts are
  no longer under-counted (by about 2.4 times) in the context-window check and
  the output clamp -- this mattered for Sarvam's 32K model.
* **Local servers are free.** Ollama and GPT4All calls were billed at the
  guessed default rate, because their model names (the installed tags) matched
  no price; `pricing.json` `free_providers` now covers them.
* **One cost formula and one price lookup** for the ledger, the estimates and
  the recovery cap; **the debate budget** takes a turn's size from the same
  estimator as the ledger.
* **Prices** added from the providers' own pages for gpt-6.2-sol-healthcare,
  gpt-6.2-astra-healthcare, gpt-5.6-sol and magistral-medium-latest, Mistral
  Small corrected (0.15 in, not 0.2); prices for retired models removed.
* Unused functions removed, two identical helpers merged, an unreachable check
  removed, and the capability file's own checks now reach Run Integrity.

Left as they were: the nine module cost estimators (to move onto the shared
estimator later) and the two converters from the debate's usage records to a
table, which serve different screens.

## Argument map and position matrix (Consensus tab)

From the design note *Interactive deliberation* (docs/), build step 3: view only, for
automatic debates. Both are drawn from the **claim register** (claim adjudication) and make
no AI call (`R/argument_map.R`); without a register the map comes from the knowledge graph
(below). They are drawn in the design note's look, screens 2, 3 and 5 (`R/amap_cards.R`):
HTML cards, no graph library.

- **Argument map** (Consensus > Argument map): a card tree, left to right. A dark question
  box; white *position* cards (claims that support or contradict no other claim), each with
  the speaker (a coloured dot) and round on top, the wording, and the status (Supported,
  Contested ...); under each, tinted cards for the arguments, "Supports." (blue, solid
  connector) and "Attacks." (orange, dashed connector), the objections (a dashed box while
  "Not answered yet"; the answer once given), and the evidence cited (green, up to 3 per
  claim). Click a card to select it; hover it for the full wording. A legend strip sits below.
- **Copy**: a selected card shows a *Copy* button that puts its full text on the clipboard,
  to paste wherever it is needed (the Problem tab, the Root Cause tab's effects, a note).
  On both maps in the app; not in the downloads or the PDF.
- **Large maps** (past 15 claims): only the positions show, each with "N arguments, M not
  answered"; click one to open its branch (one at a time), its most contested arguments
  first, then "Show N more"; a search box and the filters All / Contested / Not answered.
  This runs in the browser, with no call to the server.
- **Position matrix** (screen 3): claims as rows, participants as columns (a coloured top
  edge each); each cell is the participant's latest stance in the note's words, tinted:
  *Made this claim*, *Agrees* (restated, defended, cited evidence for, found no objection),
  *Disagrees* (challenged, cited evidence against), *Partly agrees* (revised, conceded),
  *Withdrew*; the detailed stance and its history are in the tooltip. **"Not asked" (a
  dashed box) is never agreement.** Automatic debates keep one confidence per turn, so no
  "% sure" per claim (that comes with Interactive mode).
- **Consensus document**: the PDF carries the map exactly as on screen -- the same cards,
  connectors, colours, font and legend -- on landscape pages of its own, with every branch open
  (paper cannot be clicked), the full wording on each card (nor hovered), and a deep tree scaled
  to the page's width; the matrix follows on its own landscape page. The text/copy carries an
  outline and the matrix. Without a claim register neither appears, and the page says how to get one
  (turn on claim adjudication, or adjudicate on the Claims page).

### Two kinds of claims, told apart

The app holds claims from two sources, and each view says which it shows, in its own
colour:

- **Moderator's notes, not checked** (teal): the knowledge graph's claims, which the
  moderator notes after each round. They have no speakers or verdicts. This strip sits at
  the top of the Knowledge Graph tab and gives the count.
- **Adjudicated claims, judged** (navy): the claim register. Claims are extracted from the
  transcript with their speakers, then graded by an independent judge. This strip sits at
  the top of Consensus > Claims.

Consensus > Argument map shows the strip of the source it was drawn from. With the teal
strip, it says the map fell back to the knowledge graph because the debate was not
adjudicated. The map's id chips use the same colours, on screen and in the PDF: K1, K2…
are teal and CLM-… are navy.

### Argument map from the knowledge graph

Debates without a claim register still get an argument map, drawn from the
moderator's knowledge graph (`amap_kg_build` in `R/argument_map.R`):

- **Knowledge Graph tab > Argument map**: the same graph as a tree. Claims, hypotheses and
  ideas go under the claim they support or contradict; counterarguments are amber;
  assumptions, questions and methods sit under the point they serve (grey); evidence
  under what it bears on; other links are dotted cross-links. Nodes with the same wording
  (each round makes new ones) are merged, and points get short ids (K1, K2 ...).
- **Consensus > Argument map** and the **Consensus document** use the claim register when
  there is one, and otherwise this map, saying so.
- The graph records no speakers and no verdicts, so there is **no position matrix** and
  no statuses without claim adjudication.
- **Downloads** (Knowledge Graph tab, Export): *Argument map (PDF)*, the cards on landscape
  pages as on screen, every branch open; *Argument map (HTML)*, a page that opens in any
  browser and works as on screen (open branches, search, filters). Off until the graph has
  claims; no usage or cost in either.

### The debate topic on every tab

A coloured band under the navigation bar shows the current debate topic on every tab
(`output$topic_banner`, styled in `www/custom.css` as `.topic-banner`): it follows the
Planner's topic, including a loaded debate or a topic sent from the Problem, Topic Finder or
Invention tab. Past two lines the full topic is in the tooltip; with no topic, the band says
where to set one.

## Verdict and replicates (Consensus tab)

From the combined study report *What Shapes a Debate?* (31 Dec 2026): across 47 debates the
**substance** of the recommendation held, while the **verdict label** did not -- an identical
rerun changed it in four modes of five. Two features follow (`R/resolution_check.R`, `R/replicates.R`).

- **Verdict.** Every synthesis now answers the question on a fixed scale -- *Yes*, *Yes, with
  conditions*, *Partly / limited*, *Not now*, *No*, or *No single answer* -- with a one-sentence
  reason. It heads the Resolution section (app, PDF, text). A reply without one is asked for it
  alone; one off the scale, or at odds with the resolution type, is flagged. The resolution type
  (how far the question was settled) is kept: the two answer different questions.
- **Replicates** (Consensus > Replicates): run the same debate 1-4 more times and compare. The
  repeats use the app's own loop and synthesis, so each follows exactly the same procedure
  (blind round, digest, checks, compression, failover). The page shows each run's verdict,
  resolution, confidence, dissent and cost; the verdict's agreement in one line; and the
  recommendations found in **every** run (the robust core), in most, in some, and in **one run
  only** (may be chance), plus the dissents. One AI call (the meta provider) groups items that
  say the same thing; which runs each group came from is counted in code from the item ids, never
  taken from the model. If that call fails, items are grouped by shared words, and the page says so.
- **This debate stays as it was.** Run 1 is the debate on screen. Before the repeats its state --
  transcript, graph, consensus, claim adjudication, root causes, hypotheses, options, decisions --
  is put aside, and afterwards put back. The repeats' calls stay on the session's meter (each
  under its own debate id) and in the permanent ledger. Replicates are saved with the debate,
  go into the Consensus PDF and text, and are cleared by a new run of the debate.
- **Guards.** Refused without a consensus, while a deliberation or background job runs, or when
  the topic box or the Rounds setting no longer match the debate (the repeats would not be the
  same debate). Stop ends the current repeat after its turn; finished repeats are still compared.
  The Run button and loading or clearing a debate wait for replicates to end.
- **Cost.** Each repeat costs about what the debate cost; the page shows the estimate first.

Tests: `test-replicates.R` (stubbed models: the whole flow in the server, stopping, guards,
save and reload) and the verdict cases in `test-resolution.R` and `test-tme-quality.R`.

## Project status (Home tab)

The Home tab's **Project status** card shows where the current project stands, one
line per step in the app's order, in the style "Planner .......... done", with a line
of detail under each (`R/project_status.R`). Selecting a saved debate in the table
below loads it as the current project, so the card then shows that project.

- **Steps:** problem definition, topic finding, invention (optional); debate topic,
  Planner, participants, dimensions, debate setup, deliberation, consensus (required);
  claim adjudication, knowledge graph, argument map and position matrix, root cause
  analysis, saved debate, report bundle.
- **States:** done, in progress, not done yet, out of date (done, then changed: a
  problem definition edited after it was sent, or a plan whose topic has changed since
  the Planner ran), not used (an optional step left out), not available.
- **Header:** the project's name, a progress bar, how many required steps are done and
  the next one. Click a step's name to open its tab.
- **Where the topic came from** (problem definition or Topic Finder) is saved with the
  debate; for older saves it is inferred from the problem definition.

## What the problem definition does downstream

**From the Topic Finder to the Problem tab.** "Define this problem" (under the
ranked issues, and under the saved debate topics) sends one issue to the
Problem tab before it is debated: the issue becomes the problem text, and why
it matters, the case for and against and the source passage -- with the
document's name, and a warning if the passage was not found in it -- become the
background, so the analysis starts from the document's evidence. If the Problem
tab already holds another problem, it asks before replacing it. The definition
records where it came from ("From the Topic Finder: issue 3, ... in
water_plan.pdf"), on the tab and in its PDF, as long as the text is not edited
into another problem.

The Problem tab's definition, once sent on (2026-12-26):

* **The debate's settings follow the recommended method.** "Use for the debate"
  sets the sidebar's mode, moderator and objective to those the Structure
  step's primary method suits -- Delphi forecasting gives the Delphi mode,
  Multi-criteria decision analysis the Panel Discussion. The Planner keeps them
  as its recommendation and says why ("Set by the Problem tab's recommended
  method ..."), so "Apply recommended mode" does not undo them. A narrative
  target still fixes the Narrative Forge mode.
* **The problem's categories become dimensions.** When the Planner runs on a
  topic sent from the Problem tab, each category of the problem's types
  (confirmed, or suspected and not disputed) is added to the plan's dimensions,
  with what that kind of problem requires of the answer. Both happen only while
  the structure is up to date.
* **Invention ideas are checked against the definition.** When the Invention
  tab's problem was copied from the Problem tab and has not changed since, a
  run ends with one more call: the judge checks each shortlisted idea against
  the success criteria (meets, partly, does not, unclear), the constraints
  (respected or broken) and what is out of scope. Code keeps only verdicts on
  items that exist and decides each idea's fit: **fits**, **partly**,
  **conflicts** (a broken constraint or out of scope) or **unclear**. The ideas
  table has a "Problem fit" column; the idea's detail and the report give the
  reasons. Nothing is taken off the shortlist: you decide. A combination you
  make is checked too.

## The step order

Each step waits for the one before it, and says so plainly (2026-12-26).

* **The deliberation** starts only after the Planner has run and the
  participants are built: on the Planner tab, Build participants from plan, or
  compose them on the Participants tab (shuffle, add, or seat from the
  library). The starter roster does not count, and a new plan needs its
  participants built again. A click on Run before then shows what is missing
  in large type and reads it aloud (Settings, "Announce completed stages
  aloud"); the same box then stays above the Run buttons for 30 seconds, or
  until both steps are done. Nothing is shown there otherwise.
* **Stop deliberation**, under both Run buttons, ends the run after the turn in
  progress: each turn is now its own step, so Stop no longer waits for the end
  of the round. The turns so far are kept. Stop is enabled only while a
  deliberation runs, and Run is disabled while it runs.
* **Start a new problem** (Home, on the Project status card) gives the next problem a
  clean slate. It clears everything worked out for the current one: the plan and its
  participants, the transcript, the knowledge graph and argument map, the consensus, the
  claim register, the root cause analysis, the problem definition, the invention run, and
  the debate's cost meter (the permanent ledger keeps every call).

  It keeps your settings (providers, models, mode, rounds, critical rules, billing), saved
  debates and problem definitions, the Topic Finder and the Workbench. It asks first, says
  whether the work is saved, and offers *Save it, then start afresh*; nothing is cleared if
  that save fails.

  The same question comes up when Topic Finder's *Use* or the Problem tab's *Use for the
  debate* brings a **different** problem while the tabs hold another one's work: *Start
  afresh* or *Keep the old work*. From the Problem tab, its new definition is kept. Under
  the Planner's topic box, a note says so when you type a new topic over old work.
* **A closed tab stops its work.** This covers a tab that is closed or reloaded, or whose
  connection is lost; none of these can get its session back. Its deliberation stops at the
  next turn, and its background jobs are cancelled straight away: claim adjudication, root
  cause, problem analysis, invention and Topic Finder. Nothing those would produce is saved
  without a button press, so carrying on would only spend money and memory. Each job is an
  R process of about 85 MB. The Workbench is left to finish, because it writes its answers to
  disk and can resume. The reply cache, which holds up to 400 recent AI replies, keeps each
  reply without the provider's raw JSON. That makes each entry about a quarter of its old
  size.
* **Generate Consensus** is enabled only once a deliberation exists and is not
  running; the Consensus tab says why otherwise. A deliberation you stopped
  part-way can still be synthesised.
* **Elsewhere**, every action clicked before its prerequisite shows the same
  large message, read aloud, saying what to do first. That covers:
  * Run Planner with no topic, or during a deliberation;
  * Build participants with no plan, or during a deliberation;
  * claim adjudication, the methodology audit and Root Cause with no debate;
  * Generate, Copy and Save all reports with nothing to work on;
  * Topic Finder's Extract with no document, and its report with no issues;
  * the Workbench with no saved map, and its report with no run;
  * the Invention steps out of order;
  * the Problem tab's structure step before the analysis;
  * any of these while a deliberation is running.
* **Downloads** cannot answer a click with a message, so they stay disabled
  until there is something to download: the debate exports, the consensus PDF,
  the plan PDF, the knowledge-graph files, the invention, claims, Root Cause,
  Topic Finder and Workbench reports. The Export tab says when there is
  nothing to export yet.

## Tokens and reasoning (Token Management Engine)

The design is in `docs/TME_Phase2_Specification.md`; all six steps are built.

* **What each model can do** is recorded in `config/model_capabilities.json`:
  context window, output cap, which reasoning levels it accepts, its documented
  default, and whether its output cap counts reasoning -- from each provider's
  documentation and model list, checked 2026-12-26. A model's record replaces
  its provider's limits; a model without one keeps the old behaviour and counts
  as unverified.
* **Reasoning settings are now sent to every provider that has a control**, in
  its own form: `reasoning_effort` (OpenAI, Mistral, Grok, GLM, Sarvam), DeepSeek's
  thinking switch plus effort, Claude's `output_config.effort`.
  * A **debate turn** sends the sidebar's Reasoning effort, mapped to the nearest
    level the model accepts (a tie goes up). Before, the setting silently did
    nothing on DeepSeek, Mistral and Claude, and at its default (medium) on Grok.
  * **Any other call** (Planner, moderator, claims, consensus, Problem tab...)
    sends the level `config/tme.json` gives its purpose -- structured work low,
    moderation low, synthesis medium, the claim judge high -- only to a model
    that reasons by default, and never above that model's own default. So it
    can only lower what a model would spend: GLM no longer reasons at max,
    DeepSeek and Grok not at high, on extraction work.
  * A provider that rejects a field is asked again without it; the reply says
    what was dropped.
* **Model lists**: `grok-3` and `open-mistral-nemo` were removed (retired by
  their providers); `deepseek-chat` and `deepseek-reasoner` stay, answered now
  as `deepseek-flash`. Sarvam's output cap is 4,096 (its Starter tier).
* Usage a provider does not report stays "not reported" when two calls are
  combined, instead of becoming zero. Claude's thinking tokens are read.

**Step 2: when a reply is cut off or fails** (`R/tme_recovery.R`). Every reply
now has a status -- complete, cut off mid-text, out of budget after thinking,
failed before any output, refused, filtered, too long for the context -- read
from each provider's own finish signal. What happens next depends on it:

* **Cut off mid-text** (at least 200 characters of visible text): the app asks
  the same model for **the rest**, given the text so far, and joins the pieces
  with any repeated part removed. Before, it sent the whole prompt again with a
  larger budget and threw the first reply away. Up to two continuations.
  DeepSeek and Mistral are given the text as a prefix to extend (DeepSeek
  through its `/beta` address); the others are asked in words to go on.
  If the model starts again instead, the longer version is kept.
* **Out of budget after thinking** (little or no visible text): sent once more
  with a larger budget **and the reasoning effort one step lower** -- never at
  "none", which would switch thinking off. **JSON is never joined from pieces**
  (a cut inside a string cannot be mended safely); it takes this route too.
* **Still cut off, for the consensus**: the request is **split by its fields**
  into two or three requests (consensus and minority report in one, the
  recommendations and the rest in another...), each seeing the whole debate and
  told which fields the others cover; the answers are merged. A field whose
  part failed is named as missing. Other structured calls keep the old JSON
  retry until they name their fields.
* **Timeout**: a thinking model is retried once at a lower effort, never as it
  was; another cloud model once; a local server (Ollama, GPT4All) not at all.
  An unreadable reply is retried once. Rate limits, server errors and
  out-of-credit replies are handled as before.
* **Limits**: at most three requests per call, and recovery stops once it has
  cost 1.5 times the first request. Text already received is never discarded.
  Every request is in the usage ledger. The settings are in `config/tme.json`
  ("recovery"); `"enabled": false` there restores the old rule.
* The Run log says what was done, in a line per turn or consensus: "continued
  in 1 more request", "sent again at a lower reasoning effort (low, was high)",
  "produced in 2 parts; missing: final_output".

**Step 3: the Tokens tab -- a budget per debate, warnings, modes**
(`R/tme_budget.R`, `R/tme_dashboard.R`).

* **When a debate starts**, its tokens and cost are estimated: every turn (its
  fixed part, the up to 12 earlier turns it is shown, its reply), the
  moderator's call each round and the consensus. A turn's reply size is the
  ledger's median for that model once it has 5 turns of it; until then an
  assumed share of the token limit (60%, or 90% for a model that reasons --
  marked * on the tab). The **budget** is that estimate plus a recovery reserve,
  times the mode -- or your own limit, if you set one on the tab. The Run log
  gives it at the start.
* **Warnings only -- nothing is ever stopped or shortened.** A notification and
  a Run log line, once each: at 70, 85 and 95% of the token budget and when over
  it; at 80 and 95% of the money budget (only when every model in the debate
  has a price of its own); an agent past 125% of its allocation; two calls in a
  row left incomplete even after recovery. The tab keeps the list.
* **The tab** shows the budget, spent and remaining; calls, incomplete calls and
  recoveries; each stage (turns, moderation, consensus, claims) and each agent
  against its allocation, with reasoning and visible tokens where the provider
  reports them ("not reported" otherwise, never zero); and per provider and
  model, for this debate or today: calls, tokens, cost, average seconds, how
  often a first reply ran out of room, and whether the model has a capability
  record. It is a screen: nothing from it goes into a report.
* **Modes** (Economy, Standard, Comprehensive) set the reasoning background
  work asks for, how many times a cut-off reply is continued (1, 2, 3), and the
  budget (0.6, 1, 1.8 times the estimate, reserve 8, 10, 15%). They never change
  the debate you designed. The choice and any limits are remembered in
  `prefs/tme.json`; the defaults are in `config/tme.json`.
* **The ledger** (`usage/`, now `_v4` files) records for every request what it
  was for, the reasoning effort sent, how the reply ended, the provider's own
  finish signal, the kind of recovery it was (continuation, reduce, retry,
  split, JSON retry) and the output tokens it allowed. Older files are still read.
* **Run Integrity** gains two checks: calls that ended incomplete, and models
  used that have no capability record.

**Step 4: estimates learnt from the ledger, and the task's complexity**
(`R/tme_estimate.R`).

* **Before every request** the app estimates its input and output tokens and
  writes the estimate into the ledger beside what the request actually took
  (`_v5` files: the prompt's characters and script, estimated input and output).
  **The estimate never changes what is sent**; it sizes the budget and its
  warnings.
* **Input** = characters x tokens per character, fitted per model and script
  (Latin, Devanagari, other) from the ledger once it has 30 such calls; until
  then a prior (0.25 per character for Latin; 0.6 for Devanagari, an assumption
  until your own Marathi and Hindi calls replace it) plus each message's fixed
  tokens.
* **Output**: the ledger's median (and 90th percentile) reply for that purpose
  and model once it has 10 of them, then for the provider, otherwise a default
  for the purpose. Reasoning is taken from the provider's own counts where it
  reports them; where it does not, it is assumed from the effort and marked so.
* **Complexity** (low, medium, high, very high) is scored from the task's
  structure -- sub-questions, dimensions, agents, rounds, evidence, options
  compared, outputs and criteria required -- never from its length. A more
  complex debate's turns are budgeted nearer the ledger's 90th percentile than
  its median. The Tokens tab shows the level and what drove it.
* The debate budget (step 3) now uses these figures for its turns, moderator
  and consensus once the ledger has enough of them.
* **"How good the estimates are"** on the Tokens tab: per purpose and model over
  the last 30 days, the typical error and whether estimates ran high or low.
  Settings: `config/tme.json` ("estimate", "complexity").

**Step 5: Perplexity's Agent API, OpenAI's Responses API, Gemini's thinking level**
(`R/llm_api.R`).

* **Perplexity** now goes to its Agent API (`/v1/agent`), which replaced the
  Sonar Chat Completions the app used. The model names in the app stay the same
  and are translated, following Perplexity's migration guide:
  * `sonar`: Perplexity's own Sonar model with web search, required -- left to
    choose, it answered a simple question from memory without searching;
  * `sonar-pro`: the "fast" preset (one step, fast web search);
  * `sonar-reasoning-pro`: the "low" preset (up to five steps, searches and
    page fetches).

  The sources it searched become the turn's "Sources:" list, and the cost it
  reports with each reply is the cost recorded.
* **OpenAI models offered only on the Responses API** (the healthcare models in
  the list) are sent there; the other OpenAI models stay on Chat Completions.
  `store` is sent as false, so OpenAI keeps no copy, as with Chat Completions.
  Not checked live: the OpenAI account has no credits.
* **Gemini**: the retired `gemini-2.0-flash` (shut down 2026-06-01) and the
  unlisted `gemini-1.5-pro` are replaced by the current models (default
  `gemini-3.6-flash`; also 3.8 Flash, 3.1 Flash-Lite, 3.5 Flash-Lite, 3.1 Pro
  preview), with their limits (1M in, 65,536 out) and prices (from 2027-01-01
  for 3.6 and 3.8 Flash, which cost half until then). Their reasoning is set
  with Gemini's thinking level (minimal to high, per model), like the others'
  effort. Not checked live: no Gemini key.
* Both new formats report how a reply ended, so cut-off replies are continued
  or retried as in step 2.

**Step 6: completeness checks, and shorter transcripts for the consensus**
(`R/tme_quality.R`, `R/tme_compress.R`).

* **Completeness.** A reply can end normally and still leave something out. The
  consensus now names what it must not leave empty -- the consensus, minority
  report, recommendations, final output and resolution type -- and code checks
  the reply. If any is empty, ONE more request asks for those fields alone,
  given the reply so far, and they are merged in; nothing already written is
  replaced or regenerated. The Run log says what was missing and what came back.
* **Compression.** When a debate's transcript is longer than the consensus
  should read (about 60,000 tokens; 8,000 in Economy), each earlier turn is
  summarised on its own by the Planner/Moderator/Synthesis provider (Mistral by
  default), so every agent's position and every disagreement survives. The
  latest two rounds stay verbatim (none in Economy).
  * **A summary is used only if code finds nothing lost**: every number,
    percentage, year, citation marker, link and claim id of the turn is in it
    (or listed as omitted with a reason); at least 80% of its qualifiers (only
    if, unless, may, not ...) are kept word for word; and it is at least 30%
    shorter. Otherwise it is tried once more, quoting what was lost; failing
    that, **the original turn is used**.
  * The consensus is told which turns are summaries and may ask for up to three
    of them in full; it is then run once more with those turns verbatim.
  * Summaries stay with the turns (and the saved session), so a second
    consensus does not summarise again. Turns shorter than 1,200 characters are
    never summarised.
  * What code cannot check is meaning: a summary can state a point more
    strongly than the turn did. The exact clauses carrying conditions are kept,
    and the consensus can ask for the original.

## Can I trust this run?

**Run Integrity** (Consensus tab; not yet included in exports) compares what the run was
configured to do with what it actually did. The checks below, each added after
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
| Reasoning flags | a moderator whose reasoning flags often do not check out (speaker or quote not in the round) |
| Resolution | a verdict that does not fit the expected answer, or leaves success criteria or required outputs unchecked |

Checks whose data a session doesn't contain report *not recorded* rather than
a false pass.

The **Debate Quality** scorecard rates process (grounding, clash, structure,
reasoning, idea work) — not whether the conclusion is right. Treat it as
coarse: in controlled experiments its critical-engagement dimension scored
Low for almost every debate, however much argument there was
(`Debate_Mode_Comparison.docx`, section 8).

### Claim adjudication (Consensus → Claims)

A debate's synthesis tells you where the panel ended up; the **Claims** page
tells you which individual claims actually survived. It is the first step of
the Claim Adjudication Engine (specification: CAE v1.0; design and mapping
onto this code: `docs/CAE_Architecture_Mapping.md`). It works on the
**current** debate — one just run, or a saved one loaded from Sessions.

1. **Register** — one AI call per round reads the turns and records every
   material claim with a permanent id (`CLM-000001`…), who made it, its type,
   criticality and scope; the objections raised against it, the proponent's
   answers, and the sources cited. Restatements keep the original id; a claim
   and its negation are never merged.
2. **Judge** — an independent judge (a provider that was **not** on the panel;
   the picker leaves panel providers out) grades each claim's record in
   batches: how strong each objection is (0–4), whether each answer actually
   addresses it, how strong the evidence is on each side, and what observation
   would falsify it. Where nobody challenged a claim, the judge looks for the
   strongest objection itself, or records that it found none.
   **Perplexity is the default judge** when it has a key and is not on the
   panel (then DeepSeek): it can check claims against the live web. It bills
   a search fee per request ($0.005–0.006), which the cost estimate includes.
   If the judge fails, each call falls over to the meta fallbacks (DeepSeek,
   Mistral, Celeris, Claude, OpenAI, GLM; never a panel provider), and once
   it has failed two calls in a row it is skipped for the rest of that job
   (`llm_breaker`), so the remaining batches go straight to the fallback.
3. **Decide** — fixed rules, not the AI, set the status: *Supported* only if
   every acceptance gate is met (scope stated, independent challenge examined,
   proponent answered, evidence traceable, falsification condition defined, no
   decisive objection left standing); *Contradicted* when strong opposing
   evidence or a decisive unanswered logical objection is on record, with or
   without a defence; otherwise *Contested*, *Unresolved*, *Modified* or
   *Withdrawn*. The judge may make a verdict more cautious than the rules allow,
   never less. A claim never independently challenged stays *Not adjudicated*.

**Source checks** (Settings → *Source checks*, on by default). Every source a
debater cites is looked up in open scholarly databases: **Crossref** (no key),
**Semantic Scholar** (works without a key; a free key is faster) and
**OpenAlex** (only with a free key — required since February 2026; put
`openalex=...` and `semantic_scholar=...` in `.secrets/keys.txt`). **arXiv**
(no key; Settings → *Also look up arXiv*, on by default) answers exactly for a
citation that carries an arXiv id, link or arXiv DOI, and supplies the abstract
of a paper Semantic Scholar knows by its arXiv id. arXiv allows one request
every 3 seconds, so its lookups are slower. A **preprint** -- arXiv, bioRxiv,
medRxiv, SSRN and the like -- is marked *preprint, not peer reviewed*: it is
weighed like any source, but it is not enough on its own where a reliable
source is required (the found source a critical claim needs; a Root Cause
reliable fact) unless its published version is known. A source is
*Found* (title, year and any named author agree with a real record), a
*Mismatch* (the DOI or details belong to a different paper), *Check this* (a
likely record the app will not confirm on its own), *Not in databases*, or *Not
checkable* (reports, guidelines and other sources these databases do not
index). For vague citations ("the VITAL trial") the judge may suggest the exact
paper — only a database record can confirm it. For found sources the abstract
is fetched and the judge says whether it supports what the debater attributed
to it, quoting the abstract (the quote is checked). The judge then grades each
source on six dimensions for each claim. Sources not in the databases do not
count as evidence, a contradiction needs an opposing source that exists, and
— switchable in Settings — a critical claim can be *Supported* only if at least
one of its sources was found. During a debate, a debater whose citation cannot
be found is asked in the next turn to give the exact reference or withdraw it.
Lookups are free, cached in `cache/sources/`, limited to three minutes per run,
and no email is sent unless you enter one for Crossref.

**In the consensus.** When claims have been adjudicated, *Generate Consensus*
hands the statuses to the synthesis as binding: it must build on Supported
claims only, report contradicted ones as rejected and contested / unresolved
ones as open, cite claim ids, and say which claims it presents as established.
The app then audits it: a claim presented as established without being
Supported is flagged (*premature consensus*, also a Run Integrity check), and
the share of open claims the narrative discloses is measured. The report —
on screen, PDF, clipboard and export bundle — gains a *Claim adjudication*
section written by the app from the record (not by the model), grouped by
status with sources, reasons, outstanding objections and falsification tests.

**Methodology audit** (Consensus → Claims, below the claim detail). For the
most consequential sources of an adjudicated debate (default 5), an
independent auditor asks whether the research is adequate for the claims it is
cited for: design, sampling and power, measurement, controls and confounding,
statistics, interpretation and reproducibility, then an adversarial pass that
assumes the conclusion may be wrong and names a decisive test. It reads a full
text you attach (e.g. the study under debate; attachments are matched to their
source by title and can be re-assigned), else the open-access full text from
Europe PMC (only papers marked open access; never stored), else the abstract —
and each audit says which. A "demonstrated defect" must quote the text, and the
quote is checked (tolerant of two-column PDFs); a gap in the reporting is
recorded as missing information, never as a defect. Sources with only a
one-line summary are not audited. The auditor does not decide claim
statuses. It should not be a provider that argued in the debate (the page warns
if it is). With "Check cited sources" off in Settings it looks nothing up
online and reads only attached texts and abstracts already on record. On the insulin debate: about $0.02 and two minutes for five sources
on deepseek-chat; the study under debate, read in full, was assessed
*inadequate for the claim*.

**Invention** (tab; phase 1 of the Invention Engine, design in
`docs/Invention_Engine_Design.md`). Choose the kind of invention -- device,
process, material, software, research hypothesis, service, policy, or a custom
kind the AI drafts a profile for (`config/invention_types.json`; a saved custom
kind is added there). Write the problem and/or attach documents; the judge
drafts a brief (needs, trade-offs, failed attempts, limits, with document
quotes checked) that you edit. Then the seats -- analogist, combiner,
constraint-breaker, engineer, user advocate, cost and scale, renamed per kind
and spread over the providers you tick -- each produce ideas alone with
structured methods (trade-off resolution, cross-domain analogy, morphological
matrix, constraint relaxation, combination, subtraction), then build on one
another's. Duplicates are merged: in one judge call when the ideas fit its
context window, otherwise in batches with every pair of batches compared (at
most 15 calls; the ideas are shortened first if more would be needed), and a
reply cut off mid-way still contributes the groups it completed. Each idea is searched for in the literature
(Crossref, Semantic Scholar, OpenAlex with a key; arXiv too for technical kinds
of invention -- `"arxiv": true` in `config/invention_types.json` -- where a
preprint counts in full as prior art) and compared with the closest
records -- "anticipated" only with a verified quote, and a failed search is
reported as such, never as "no match". The seats vote, never for their own
ideas, and the shortlist is built by rule (votes 60%, prior art 40%;
anticipated ideas excluded; you may overrule). Report as Markdown and CSV; the
run is saved with the session (documents are not). Runs in the background.
"No close match" means not found in what was searched -- patents are not yet
searched, and patentability is for an attorney.

**In the background.** Topic Finder (including Deep Read and the dependency
map), *Adjudicate this debate*, *Run the judge* and the judge's final pass at
the end of a live debate run in a separate R process: the app stays usable,
the tab shows what is happening with a *Cancel* button, and the result appears
when it is ready. API keys reach that process only as environment variables,
never on disk. (The claim recording after each live round still runs inside
the debate, with a 40-second allowance for source lookups.)

Every status change is kept in an append-only history; select a claim to see
it, with the challenges, answers, sources, falsification conditions and the
reasons. **Override status** records your name and reason and marks the claim
*manual*. The adjudication is saved with the debate; older sessions load as not
adjudicated.

**During the debate** (sidebar → *Claim adjudication*, off by default). Choose
a level and a judge (again: not a provider on the panel; while this is on, no
seat can fail over onto the judge's provider either). After each round the
claims are recorded (one call), and the next round's turns are given
**assignments**: an independent seat must challenge each in-scope claim
nobody has challenged yet — or say honestly that it finds no credible
objection — and a claim's proponent must answer the open objections to it.
At most two challenges and three answers per seat per round, so the audit
never takes over a turn; a missed assignment is re-issued once. Agents are
also reminded of concessions they have made. The turn header shows each
seat's assignments, the Live Debate tab shows a running "Claim audit" line,
and *Show claim ids in the transcript* adds coloured claim chips. When the
last round ends the judge rules once on every claim (Consensus → Claims). If
you stop a run early, *Run the judge* there finishes it. A real 3-seat,
3-round debate on deepseek-chat with a mistral-small judge cost about
$0.05 in all, of which about $0.016 was the claim engine.

First real run, on the saved insulin debate (16 turns, 4 seats): 32 claims,
10 calls on deepseek-chat, about **$0.05** and **2 minutes**. The general
"insulin secretion is constant" claim came out *Contradicted*; the
diabetic-saturation hypothesis *Unresolved*. Known limits: the register
differs somewhat from run to run (paraphrased restatements are not always
merged); most claims end *Unresolved* in a finished debate, because the
judge's own objections can never be answered after the fact (adjudicating
during the debate avoids this).

### Problem (its own tab, before the debate)

Define a messy problem precisely before anyone debates it. Write the problem in
your own words (and any background), choose a **drafter** and a **challenger**
(by default Mistral and another company's model), and press *Analyse the
problem*: the drafter defines it, the challenger checks the definition, and the
drafter revises it (3 calls, about $0.01-0.03). You get:

1. **Clarify** -- the ambiguous words, each quoted from your statement or
   background (a quote that is not there is dropped), with its possible readings
   and a question for you. Answer what you can and press *Refine* (1 call): your
   answers are authoritative.
   **No one to answer?** Under the questions, *No one can answer? Ask a chatbot*
   copies the problem, its background and the numbered questions as a prompt for
   any chatbot, with a fixed reply form (A1:, A2: ..., UNKNOWN when it cannot tell).
   Paste the reply and press *Fill the answers*: the boxes are filled (answers you
   typed are kept unless you tick *Also replace*). The app makes no AI call here.
   An answer still as filled is the **chatbot's**: *Refine* gives it to the drafter
   apart from yours, as a working assumption to list, not an authoritative answer,
   and the report marks it *suggested by an AI chatbot; not confirmed*. Change an
   answer and it becomes yours. The prompt contains your problem text.
2. **Analysis** -- editable tables of the symptoms, the scope (in, out,
   constraints, who is affected, time horizon, geography), the success criteria
   and the hidden assumptions (in red). A fixed rule marks each criterion
   *measurable* (a metric, a numeric target and a timeframe), *measurable, no
   timeframe*, or *not measurable*.
3. **Structure and framing** -- *Diagnose the structure* (2 calls, by the same
   drafter and challenger) says what kind of problem this is and why it is
   hard, from the taxonomy in `config/problem_taxonomy.json` (100 types in 14
   families: comparability, measurement, time and scale, value conflicts,
   causal, evidence, uncertainty, complex systems, strategic, fairness, framing,
   feasibility, further reasoning traps, and questions that are themselves
   wrong). The drafter picks the types, each with the words that show it, a
   confidence (is it present?) and a severity (how much would ignoring it
   distort a conclusion?); the challenger adds what was missed and disputes
   what was over-claimed. Fixed rules keep only types the taxonomy marks as
   visible in the problem itself -- argument and evidence types (circular
   reasoning, cherry-picking, selection bias...) can only be seen once the
   debate runs -- and only those whose quote is really in the problem,
   background or definition; at most 8, plus 3 from the challenger. Each type
   is a hypothesis: confirm or reject it, or add one that was missed. From the
   types not rejected (a disputed one counts for half until you confirm it),
   the tab suggests a primary method and up to two
   secondary ones (multi-criteria analysis, Pareto trade-offs, scenarios,
   systems thinking, game theory, stakeholder analysis...), and offers two
   reframings beside the original question: a *diagnostic* one, built around
   the underlying problem, and a *solution-neutral* one, naming no solution
   (flagged if it does). *use as the statement* copies one into step 4. The
   structure is kept in the record and the report, and is marked out of date
   when the problem or its underlying problem changes.

   **The approach reaches the debate (phase 2).** The diagnosis also names the
   *kind of task* -- unknown cause, competing explanations, technical
   malfunction, complex organisational problem, strategic decision, resource
   allocation, scientific problem, innovation, forecasting, policy, conceptual
   problem or implementation failure (the Blueprint's method selector) -- and
   it leads: its first method is the primary one, unless you choose the primary
   yourself, and the types decide the secondary methods (a notification says
   what a change did). You can change the kind of task, and choose the primary
   method yourself. Each method
   carries the debate mode and objective it suits (checked against the app's
   own rules: the five-role panel always runs Adversarial Scrutiny) and what
   the final synthesis must state. *Use for the debate* then adds **PROBLEM
   STRUCTURE** and **ANALYTICAL APPROACH** to the Planner's problem details,
   which the Planner, every participant, the claim extraction and the consensus
   read: the confirmed types and the suspected ones nobody disputed, the
   primary and secondary methods, what the synthesis must state, and -- when a
   trade-off, a value disagreement or thin evidence was expected -- a reminder
   not to force a single answer. An out-of-date structure is not sent (the
   notification says so). The Planner tab shows the approach under the topic;
   *Apply these settings* sets the mode, moderator, objective and panel it
   suits -- nothing changes until you press it. A later change to the structure
   marks the Planner's copy out of date, as a change to the definition does.

   **The consensus is checked against it (phase 3).** Every consensus now says
   how far the question was resolved: *resolved*, *resolved with trade-offs*,
   *legitimate value disagreement*, *underdetermined by the evidence*,
   *insufficient evidence* or *question reframed* (phase 3b). The middle three mean there is **no single defensible
   solution** -- a valid, honest finding, reported even when the objective or
   the moderator pushed for agreement. When the debate came from the Problem
   tab (same topic, the definition still in the problem details), the verdict
   also judges each success criterion (expected to meet, partly, not expected
   to meet, cannot tell) and says where it covers each output the approach
   requires. Code then checks the answer -- it cannot check that the
   judgements are right, only that they are complete and coherent: a verdict
   that claims one answer where a disagreement or a trade-off was expected, a
   value disagreement with an empty minority report, thin evidence with nothing
   said about what would settle it, a criterion not assessed, a required output
   missing or said to be in an empty section, or a "resolved" verdict resting
   on critical claims the adjudication did not support. The **Resolution** card
   (Consensus tab and report, after the deliverable) shows the outcome, the
   reason, any warnings, and the criteria and outputs tables; Run Integrity
   repeats the warnings. The checks use what was sent with *Use for the
   debate*, so a later edit on the Problem tab does not change them.

   **What this kind of problem requires (phase 3b).** Each of the 14 categories
   in `config/problem_taxonomy.json` has a resolution rule -- what the final
   synthesis must state when the problem has that category (value conflicts:
   which values were put first and why; distributional: who gains, who loses,
   and any compensation; uncertainty: how the choice holds up across scenarios,
   worst case included...) -- and the outcomes it usually ends in. 48 types
   have a rule of their own where they need more (false dichotomy: the options
   beyond the two offered; correlation vs causation: the evidence of cause;
   sunk cost: that past spending was not a reason...). For the confirmed and
   undisputed types, the type rules come first, then each category's rule
   unless every type found in it has its own; the same words once; at most 10.
   The rules appear on the Problem tab and in its PDF, go to the debate with
   the structure, and the consensus says where it states each; code flags any
   not stated or placed in an empty section. A verdict outside a confirmed
   category's usual outcomes is noted, not failed. The sixth outcome, *question
   reframed*, counts "this was the wrong question; here is the better one" as
   a result (the better question goes in the final output). The Resolution
   card names the kind of task and the types with their categories. Edit the
   rules freely in the taxonomy file.

   **Flaws in the reasoning, during the debate (phase 4).** 26 of the
   taxonomy's types show only once someone argues: false dichotomy, sunk cost,
   circular reasoning, slippery slope, moving goalposts, motte-and-bailey,
   cherry-picking and so on. Each round the moderator looks for these, naming
   the type, the speaker and the exact words. Code keeps a flag only if the
   type is one of the 26, the speaker spoke that round, and the quote is in
   that speaker's turn; the rest are left out and counted. The checked flags
   appear on the Moderator tab and in the transcript reports. Next round the
   flagged speaker is told, and asked to repair the argument, narrow the claim
   or say why the flag is mistaken (*Tell a participant, next round, when the
   moderator flags a flaw in their reasoning*, under the critical rules on the
   Planner tab; on by default -- this changes how the debate runs). With claim
   adjudication on, a flag that matches one of the speaker's claims goes into
   that claim's dossier for the judge, as a flag to weigh, not a ruling. The
   Debate Quality scorecard counts, per round, the free-text fallacies or the
   checked flags, whichever are more. Run Integrity warns when as many flags
   were left out as kept: the moderator may be inventing flaws.
4. **Precise problem statement** -- beside your original; flagged if it is long
   or proposes a solution. *Use for the debate* writes it into the Planner's
   topic, and the scope, assumptions and success criteria into its problem
   details (an earlier definition there is replaced). Nothing changes elsewhere
   until you press it.

The definition is saved with the debate, goes into the report bundle as
`problem_definition.pdf`, and its calls count as preparation for the next
debate.

**Iterative, saved and reopened.** Defining a problem takes several rounds.
Each analysis and refinement is logged as a round -- your answers, the
questions left unanswered, your corrections, hand edits to the tables, and how
the statement changed -- and the report PDF's *Clarifications and revisions*
section lists every round (the report carries no costs; the tab shows them).
Near the top, *Clarifying questions and answers* lists every question from
step 2 with its answer: those used in a refinement, those typed on the tab but
not yet refined (marked so), and those not answered yet. Typed answers are
also kept when the definition or the debate is saved, and fill the boxes again
when it is opened.
*Save this definition as* keeps it in `problems/` (git-ignored, left out of
the installer), apart from saved debates; *Open* brings it back and *Delete*
removes it (after a confirmation). Once named, a definition is saved again
after each round, and analysing the same problem again continues its log.

**One problem record.** The definition is the one source the other modules read:

* **Planner** -- *Use for the debate* (topic and problem details).
* **Invention** -- *Use for an invention brief* on the Problem tab, or *Copy the
  Problem tab's definition here* under the Invention tab's problem; the brief
  drafter then maps it onto that kind of invention's fields.
* **Root Cause** -- *Add the Problem tab's symptoms* adds them as observed
  effects (raised by "Problem tab"; one already listed is not added twice).
* **Workbench** -- *Give every question the Problem tab's definition as
  background* (saved with the run, so *Resume* uses the same text).

The record notes which version each was given: when the definition changes
afterwards, the Problem tab, the Planner and the Invention tab say so.

### Root Cause (its own tab)

After a deliberation, the Root Cause tab lists the debate's **effects** and
analyses the ones you tick for their causes. Load a saved debate first
(Sessions) to use one from before.

**Standalone analysis (no debate needed).** The tab also works on its own. With
no debate loaded -- or after *New standalone analysis* -- the analysis is
**standalone**: it reads its own material, your facts and the Problem tab's
definition, never the loaded debate; the Planner's topic is not used (its topic
box is its own, else the Problem tab's statement); and running a debate, a fresh
slate or loading a debate without an analysis leaves it as it is. A note at the
top says which kind is open.

- **Material (optional):** files (PDF, Word, text) and pasted text, and CSV
  data, which the app summarises itself (rows; per column its range, values or
  months) -- the data is never sent whole. For each effect, the passages sharing
  most words with it (up to 10, cited as D1.3 etc.) and every data summary go
  into its evidence pack. Mark a document **verified** only if you vouch for it:
  its passages then count as reliable evidence; unverified ones are reports, and
  a cause resting only on them stays *possible* (its basis reads *unverified
  documents*). Adding, removing or verifying material marks earlier analyses
  *done (material changed since)*. Material also works in a debate analysis.
- **Find effects** without a debate reads the material and the Problem tab's
  definition (one call). It lists problems, risks and proposal weaknesses (no
  panel, so no disagreements); a normal outcome elsewhere ("the boxes at Shirpur
  arrive cold") is kept as a **contrast**, not an effect, and contrasts are shown
  in the editor for IS / IS NOT. Fixed rules drop an effect that repeats a
  contrast. *Add an effect* and *Add the Problem tab's symptoms* need no debate.
- **IS / IS NOT** (in the effect editor): what, where, when and how much the
  effect IS -- and where it could be but is NOT. Each row becomes a reliable
  fact (K1, K2...) that a true cause must explain; the roles are told that a
  cause acting equally on both sides does not explain it. In a live check the
  judge ruled out "ice packs not cold enough" because boxes stayed cold on other
  days with the same ice packs.
- **Saved by name** in `rootcause/` (git-ignored; never packaged): *Save this
  analysis as*, *Saved analyses* / *Open* / *Delete* (with confirmation), and
  *New standalone analysis* (it asks first if the open one is unsaved). A debate
  analysis opened without its debate works as a standalone one.
- The Evidence column of a standalone analysis shows your facts, IS / IS NOT
  rows and verified material; an observed problem with none of these is flagged
  *confirm first*. The report lists the material and whether it was verified.

**Topic / question for this analysis.** The tab keeps its own copy of the
Topic / question. The copy is filled in whenever root cause work starts:
*Find effects*, *Add an effect* or *Add the Problem tab's symptoms*. You can edit it to frame the analysis
differently. Your own wording is kept when work starts again elsewhere, and
*Use it here* copies the Planner's topic back in. The copy frames every AI call
and heads the RCA report. It is saved with the debate. If the box is empty, the
Topic / question itself is used.

1. **Find effects** — one call (default: the Planner / Moderator / Synthesis
   provider) reads the consensus, the adjudicated claims and the transcript,
   and lists up to 15 effects, each tagged with its kind:
   *observed problem*, *predicted risk*, *weakness of a proposal*, or
   *unresolved disagreement*. It also records severity, who raised the effect,
   the claims it rests on, causes the speakers suggested (kept as hypotheses)
   and links between effects. The **Evidence** column comes from claim
   adjudication. An observed problem the debate's evidence does not support is
   marked *confirm first*: analysing the cause of something that isn't happening
   is the classic RCA mistake. Running Find effects again replaces the effects
   it found before, but keeps the ones you added or edited.
2. **Edit, add, tick.** Click a row to edit it. For each effect you can type
   the **facts you know**: where, when and to whom it happens, and where it does
   not. The analysis treats these as reliable evidence. Tick up to 5 effects;
   the tab shows the cost first.
3. **Analyse** (a background job; three calls per effect):
   * the **analyst** proposes up to 8 causes, looking under every heading
     (people, method, technology, materials, measurement, environment;
     for a disagreement: evidence, assumptions, definitions, values, scope,
     incentives), each with its mechanism, why-chain, cited facts and a test;
   * the **challenger** attacks each cause and adds up to 3 the analyst missed;
   * the **judge** relates every cause to every fact and proposes statuses. It
     also gives the tests that best tell the causes apart, actions (immediate
     fix, fix of the root cause, prevention) and the missing data.

   **Fixed rules then set the statuses:**
   * a cause the judge finds contradicted by a reliable fact (yours, or a
     *Supported* claim) is **unlikely** at best. Only the judge rules a cause
     out: on the first real run, models called facts "contradicting" that
     merely failed to confirm. The challenger's citations go to the judge as
     arguments, not verdicts;
   * a cause resting only on the panel's opinion or on unproven claims stays
     **possible** at best;
   * a cause no fact supports is labelled an **assumption**;
   * **likely** needs a reliable supporting fact *and* the judge's word that
     it explains all the facts.

   The judge names its root cause by id. If the rules leave no cause likely,
   the report says *no root cause is established yet* and names the leading
   hypothesis with its status; confidence is then never "high". A
   citation of a fact outside the evidence pack is dropped and counted.

   Kinds change the question. For a **predicted risk** the analysis is a
   pre-mortem: what would make it happen, early-warning tests, prevention. For
   a **disagreement** it asks why informed people differ, not who is right.
   Causes never name a person; they name the process, information, incentive or
   design that let the outcome happen.

4. **Evidence search**, only when you ask for it: tick *Then search for evidence*
   before analysing (off by default), or press *Search evidence for this effect*
   in the results. For the leading causes of each analysed effect
   (up to 5; never one already ruled out), Perplexity searches the literature
   for evidence **for and against** each one, up to 4 findings per cause, each
   with a word-for-word quote. Every source is then checked:
   * a study, review, trial or guideline must exist in Crossref / OpenAlex /
     Semantic Scholar. One that cannot be found is **dropped** as a likely
     invention;
   * its abstract must say what was attributed to it: either the searcher's
     quote appears in the abstract, or the abstract checker gives a verdict
     with a quote that does. A finding the abstract contradicts is dropped.

   Only a finding that passes both checks counts as **reliable**. Web pages,
   unclear matches and sources that could not be checked go into the evidence
   pack as weak facts. The judge then weighs the causes again with the larger
   pack, under the same fixed rules. If the judge fails at that point, the
   earlier judgement stands. When you search an effect again and the new search
   finds nothing usable (or the judge cannot weigh it), the earlier search's
   findings stay, because the judgement cites them. An effect edited after its
   analysis must be analysed again before it can be searched. The searcher has no fallback, because a model
   without web search would invent sources. The lookups have 4 minutes per
   effect (`RCA_LOOKUP_SECS`).

   The search costs about $0.05–0.10 per effect and takes 2–4 minutes. Known
   limit: guidelines and reports rarely state a specific finding in their
   abstract, so findings from them stay weak even when the source is verified.
   The search helps most where studies exist.

The default roles are three different providers in the app's priority order,
with the judge preferably one that was not on the panel and has a context window
of at least 32k tokens: the judge reads the whole evidence pack, which can reach
10–15k tokens after a search (Celeris, at 8k, had its reply cut off). Perplexity can be
chosen but is never preselected: its web search answers from the live web, and
here the causes should be weighed against this case's evidence. A role whose
provider fails twice is handed to its fallbacks for the rest of the job. The
effects and analyses are saved with the debate; a new run clears them. **RCA
report (PDF)** contains every analysed effect: causes and statuses, the causes
by heading (the fishbone), tests, actions, missing data and the evidence pack.

**Judge model.** Under the role pickers, the judge's model defaults to the
provider's fast model; models that reason are marked *(thinks)*, and those found slow in practice *(thinks: slow)*. A thinking
judge gets a 32k output budget (clamped to the provider's ceiling), and the tab
warns when the provider caps replies below 16k. A side-by-side test on the
metformin effect (2026-12-24), with the same causes and evidence for each judge:

| Judge | Result | Time | Cost |
|---|---|---|---|
| Mistral Medium 3.5 (fast) | 4 causes proposed *likely* on a "direct" fact that only restated the effect (the rules caught it); 9 contradiction marks, 2 causes ruled out on doubtful contradictions | ~25 s | ~$0.02 |
| Mistral Large 4 (thinks, 8k ceiling) | no answer: all 8,192 tokens spent reasoning | 76 s | $0.02 |
| GLM-5.4 (thinks, 131k ceiling) | no overreach, no rule needed to step in, 2 contradiction marks, no false "direct" | ~4.5 min | ~$0.13 |

So a thinking judge on a provider with room is clearly more careful, at about 5x
the cost and 10x the time; the fast judge stays the default, with the rules as
its safety net. Use a thinking judge for the analyses that matter.

Known limits: a deliberation is expert opinion, not incident data. The tab can
narrow down the cause and say which test would decide it, but only facts you
add (or a debate's supported claims) can move a cause to *likely*. The engine is
`R/rca_engine.R`.

### Hypotheses (its own tab, after Root Cause)

The Hypotheses tab tests competing explanations against the evidence. This is blueprint
section 3.3 and step 1 of
`docs/Hypotheses_and_Options_Implementation_Plan_2026-12-28.md`. The engine is
`R/hypothesis_engine.R`.

1. **Start the register** from any of these:
   - an analysed Root Cause effect: its likely and possible causes are ticked, and it brings
     its evidence pack, its judge's tests and its data gaps;
   - the claims the debate left contested, unresolved or never challenged;
   - the Problem tab's symptoms, as evidence;
   - your own hypotheses.
2. **Build** (three AI calls, run in the background):
   - a **generator** adds up to three rival explanations and the null ("nothing special
     is going on");
   - a **falsifier** writes what each hypothesis predicts if true and if false, what would
     refute it, which pairs exclude each other or can coexist, and checks that would tell
     them apart;
   - a **rater** marks every evidence item against every hypothesis: **C** consistent,
     **I** inconsistent, **N** says nothing, each with a strength, a reason and a quote.
3. **Fixed rules set each status**, checked in order. The rater can only make a status more
   cautious, and a rejection the rules do not support stays *weak*.
   1. **Rejected:** strong, reliable evidence against it.
   2. **Weak:** any reliable evidence against it, or more weight against than for.
   3. **Unknown:** nothing tells it apart from its rivals yet.
   4. **Plausible:** discriminating evidence for it, nothing reliable against.
   5. **Strongly supported:** discriminating, reliable evidence from two independent sources
      (two items resting on one source count once).
   6. **Verified:** strongly supported, plus a recorded check result.

   *Reliable* is decided by where an item came from, never by the rater: your data or
   observation, a recorded check result, or a claim the debate's judge found *Supported*. A
   source you type in counts as not checked.
4. **The most informative next check** is ranked in R: the pairs of live hypotheses a check
   separates, divided by its cost. *Record the result* adds your reading (C, I or N for each
   hypothesis) as a reliable item, and the statuses update at once, with no AI call.

You can add, edit and remove hypotheses and evidence, and say which pairs exclude each other.
After adding either, *Rate the evidence again* runs one call.

**Diagnosis approval** (step 5 on the tab, plan step 2):
- You answer *"Are the proposed causes sufficiently supported?"*: tick the hypotheses accepted as causes and the contributing ones, then **Accept**, **Accept with changes**, **Reject** or **Defer**. Saying why is required to reject or to accept with changes.
- The decision log records who decided (the Billing tab's author by default), when, why, and a fingerprint of the evidence the decision rested on.
- When that evidence changes, the approval is shown **for review** on the tab and on Home. This covers a new mark, a recorded result, or a claim adjudicated again. It is never undone silently.
- After a re-adjudication, evidence that came from a claim follows the claim's new status, matched by its text; one no longer in the register stops counting as reliable.
- **Send the accepted causes to the Invention brief** adds them to the Invention tab's problem.

The register, the options and the decision log are saved with the debate. *Hypothesis register (PDF)* prints the register, the evidence matrix, the checks and the decision; it also goes into the report bundle. A new debate or *Start a new problem* clears all three. A typical build costs about one US cent; a live check on a saved Root
Cause analysis took 3 calls, 26 seconds and $0.009.

### Options (its own tab, after Invention)

The Options tab compares interventions against your criteria. This is blueprint section 3.5 and plan step 3. The engine is `R/solution_evaluator.R`, and **no AI sets a score**.

1. **Gather the options** from:
   - the Invention run's ideas (its shortlist, when it has one);
   - the consensus's recommendations and the panel's pros and cons;
   - Root Cause's suggested actions;
   - your own options.

   *Generate options* (one call) proposes options for the causes accepted on the Hypotheses tab, each linked to the cause it addresses. You can edit which hypotheses an option addresses. An option that addresses only weak or rejected hypotheses is flagged.
2. **Criteria, weights and must-haves.**
   - Criteria come from the Problem tab's success criteria (their metric and target become the rating guide), plus any of cost, time to impact, feasibility, risk and equity, plus your own.
   - Each criterion has a weight slider from 0 to 100.
   - Must-haves come from the Problem tab's constraints and yours, and are checked first: an option that fails one is **filtered out**, never deleted.
3. **Rate the options** (three calls):
   - a first rater rates every option on every criterion from 1 to 5 (5 always means better) and checks the must-haves;
   - a second rater, on another provider, rates them too;
   - a challenger lists the load-bearing assumptions behind the leader.
4. **Results, all calculated in R:**
   - the weighted score S = Σ w×r with normalised weights;
   - the **Pareto** set (★), the options no other beats on every criterion;
   - how often the leader stays first when the weights vary randomly by up to 25% (1,000 seeded draws);
   - each criterion's **flip point**, the weight at which the leader changes;
   - whether a disputed rating moved by 1 would change the leader.

   Where the raters are more than 1 point apart, the cell is flagged ⚑ for you to settle with *Settle a rating*. Your rating wins and is marked ✎. Changing a weight recalculates at once, with no call.
5. **Solution approval** answers *"Which intervention should be pursued?"*. It is logged like the diagnosis, and shown **for review** when the weights, the ratings or the statuses of the hypotheses it addresses change.

*Options report (PDF)* holds the table, the sensitivity, the must-haves, the assumptions and the decision. Both tabs show the blueprint's scorecard measures from the records: hypothesis discrimination, solution diversity and robustness. Home's project status has a *Hypotheses and diagnosis* step and an *Options and solution* step. When the Problem tab's approach names competing hypotheses, multi-criteria analysis or Pareto analysis, Home and the two tabs say the tab is recommended. The Billing tab has fees for both stages.

## Token usage and cost

**Prompts ordered for the providers' caches.** Providers bill the start of a prompt at a
lower rate when it is identical to an earlier request. A debate turn is therefore built as
follows:
- **First, what stays the same** for that participant through the debate: the system
  prompt (rules, persona, objective, mode, dimensions, language, reply format).
- **Then the topic and the transcript**, which only grows at its end.
- **Last, what changes every turn**, under `=== THIS TURN ===`: the round, the group
  confidence, the provisional consensus, the knowledge graph and the turn's instruction.
  These used to sit in the system prompt, so every request differed from its first lines.

DeepSeek, Grok, Mistral and OpenAI cache such a prefix by themselves. In a live check,
DeepSeek served 1,024 of a round-3 turn's 2,040 input tokens from its cache.

Claude caches only where it is told to. The app sends the transcript to Claude as one
block per turn, with a cache mark after the last turn. The participant's next turn reads
everything up to that point at 0.1× the input rate; in real debates that turn comes about
2 minutes later, inside Claude's 5-minute cache. A cache write costs 1.25× input, and the
ledger prices writes and reads at those rates. The rates are in `config/pricing.json`,
from Anthropic's own page.

Every request the app sends to an AI provider is recorded, as the provider
reported it, in a permanent **ledger** under `usage/` (one CSV file per process
and day; git-ignored). That covers:
- debates, with their preparation (planner and role design before Run);
- claim adjudication;
- the Invention tab, the Topic Finder and the Workbench;
- key tests.

A logical call that needed a JSON retry or a failover is recorded as the two
or three requests it really was, each at its own provider's price. A failed
reply that still used tokens (a thinking model that spent its whole budget)
is recorded and costed.

Each row has:
- the time, and the debate or run it belongs to;
- the call type, participant and round;
- the provider and model;
- input tokens, with the part the provider served from its cache;
- output tokens, with the reasoning part;
- whether usage was reported at all;
- the price rates used at that moment, and the cost.

A request whose provider reported no usage has an **unknown** cost, flagged,
never a silent $0. A model without its own price in `config/pricing.json` is
costed at the default rate and flagged. Cached input is priced at the model's
`cached_input` rate where the provider publishes one, otherwise at the full
input rate.

- **Live Debate → Token usage & cost of this debate:**
  - the debate's total, including preparation, shown as its own line;
  - tokens, with their cached and reasoning parts;
  - any flags;
  - a breakdown by call type;
  - a download of the debate's calls.
- **Reports carry no usage or cost.** No report, and nothing in the report
  bundle, shows AI calls, tokens or their dollar cost (the bundle goes to the
  client; the fee is on the Billing tab). Each bundle's cost is kept in
  `reports/index.csv`, outside the bundles.
- **Settings → Token and cost ledger:** one line per debate, Invention run,
  Topic Finder day and Workbench run, the all-time and this-month totals, and
  the full ledger as CSV.

The Topic Finder, the Invention tab and the Workbench have their own records,
so a debate's cost includes only that debate.

## Providers out of credits

Providers say when an account has run out of credits, each in its own words
(OpenAI "You have no credits remaining", Anthropic "Your credit balance is too
low", DeepSeek "Insufficient Balance", Z.ai code 1113, and so on). The app
recognises these replies (`R/provider_credits.R`):

* **During any work** -- a debate, a background job, the Workbench -- a
  provider that answers "out of credits" is **turned off** (unticked) at once,
  with a note quoting its reply; the planner/moderator provider moves to a
  working one. Such a reply is not retried. Only the key that ran out is
  affected; a working call to that provider clears the note (notes also expire
  after 6 hours), so after adding credits just tick it again.
* **Test keys and credits (turn off failing)** (sidebar and Settings) sends
  each ticked provider a one-line request and says why any failed: out of
  credits, key rejected, model not available, no connection, the provider's own
  error. Failing providers are turned off -- except one that was only rate
  limited, which is temporary. DeepSeek is also asked its balance (a free
  query, `balance_url` in `config/providers.json`); a spent balance turns it off.
  The other providers have no balance query that works with an ordinary API
  key, so their reply to the request is what tells.

## Call timings

Every request is timed where it is made (`llm_chat`), by whichever process
makes it, and the ledger records three more columns:
- `started`: when the request was sent;
- `latency_s`: seconds to the complete reply, retries and their back-off waits
  included, so it is the time you actually wait;
- `attempts`: HTTP attempts, more than 1 after a rate limit or server error.

Failed requests are timed too. Cache hits are not requests, so they are left out.

- **Call timings tab:** one point per request, in the order made (x), against
  its seconds (y).
  - Each provider has a fixed colour **and** shape; a dark × marks a failure.
  - Light bands mark the stages: Planning, Round 1…, Consensus, Adjudication,
    and the Invention, Topic Finder and Workbench steps.
  - Hover a point for its stage, agent, model, tokens, status and attempts.
  - **Process** chooses a debate, Invention run, Topic Finder or Workbench run
    from the last 7 days, shows everything today, or (the default) follows the
    latest activity **since the app started**: a freshly opened app shows nothing
    until it makes a call, and earlier runs stay in the list.
  - **Seconds per 1,000 output tokens** separates a slow provider from a long
    answer. **Log scale** helps when one timeout dwarfs the rest. **One panel per
    provider** gives each provider its own strip.
  - Under the chart: where the waiting went, by provider (median, 90th
    percentile, slowest, total wait and its share, output tokens per second,
    retries), and the slowest requests.
  - **Download PDF (chart and tables)** saves what is on screen: the chosen
    process, height, log scale and panels. Page 1 is the chart, drawn with base R
    in the same colours, shapes, failure marks and stage bands; then the two
    tables, with the slowest 20 requests. No browser or extra software is needed.
- **Live Debate** and **Invention** (card 3) show the same chart for the
  current debate or run.

**How live the charts are:** a debate's chart updates between turns. Background
jobs (adjudication, Invention, Topic Finder, method audit) and the Workbench
update about every 1.5 s. Steps that hold the app (Run Planner, Consensus,
Generate) appear when they finish.

Ledger files written before 23 Dec 2026 have no timings, so their requests are
not plotted. Since then, files are named `…_v2.csv` and, from the cost-source column (also 23 Dec), `…_v3.csv`.

## Settings snapshot (diagnostics)

To find out why a debate project went wrong, the app writes **every setting**
to one text file: the inputs of every tab, grouped by tab (sub-tabs under their
tab), then what the tabs do not show -- which providers have keys and where each
key comes from, the participants and their models, the plan, the state of the
work (rounds run, adjudication, Root Cause, problem definition, invention run,
running jobs), the tabs shown, the configuration files' fingerprints and the
app, R and package versions. **API keys and email addresses are never
written**; the topic, background and rules are.

* A copy is written automatically to `diagnostics/settings_<debate id>.txt`
  each time a deliberation starts (git-ignored, left out of the installer).
* Settings -> *Diagnostics: all settings* -> *Download all settings*.
* The report bundle includes `settings.txt`.

## Billing

The **Billing** tab keeps the fee for each project stage, in rupees -- Problem,
Topic finding, Planner, Deliberation, Consensus, Root Cause, Hypotheses, Invention, Options -- with
the author's name, organisation, email and phone, and who requested the report.
Every report of a stage then carries, under its title:

* **Cost of this report: ₹1,25,000** -- bold, 14 pt (Indian digit grouping;
  "INR" in the plain PDF made when Chrome is not available);
* *Author:* name · organisation · email · phone;
* *Report requested by:* the client.

A stage with no fee shows no cost line; with nothing entered, reports are as
before. Reports per stage: the problem definition, the Topic Finder's issues
report, the plan, the transcript (PDF, text, Markdown and the generated formats
such as the Executive Summary), the consensus, the root cause analysis, and the
invention report (Markdown and a new PDF) -- downloads and the report bundle
alike. Data exports (JSON, CSV) carry nothing, and neither does a placeholder
("no consensus yet") from a stage that has not run.

No report carries the AI calls' own usage or cost in US dollars (see *Token
usage and cost*); the Root Cause tab and the ledger in Settings still show it.
On import, an empty value changes nothing; clear a field on the tab itself.

Changes are saved automatically in `prefs/billing.json` (git-ignored, left out
of the installer). The client is also saved with each debate session and
restored when it is loaded. **Import from a text file** reads lines such as
`Problem = 5,000`, `Root cause = Rs 8000`, `Author = ...`, `Requested by = ...`
(names in any case; commas, Rs, INR or ₹ allowed; `#` starts a comment);
**Download as a text file** writes the same format.

## Layout

```
app.R                   Integration layer: packages, keys, the page put together from ui/, and server() running server/
ui/                     The interface: 00_header, 01_sidebar, then one file per tab (02_home ... 21_settings), each adding its part to UI_PARTS
server/                 The server, one file per tab or task (01_session_state ... 35_new_problem), run in file order inside server()
R/
  app_files.R           The module list (APP_MODULES, shared with the tests) and the ui/ and server/ file lists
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
  topic_finder.R        Topic Finder: document reading, issue extraction and ranking, topic bank
  issue_map.R           Dependency map: prerequisites, kinds, dependencies, resolution order
  workbench.R           Workbench: bottom-up debates, verdicts, background runner
  claim_registry.R      Claim adjudication 1/3: claim register, ids, duplicates, extraction per round
  evidence_grader.R     Claim adjudication 2/3: evidence records, verification status, coverage
  claim_adjudicator.R   Claim adjudication 3/3: status machine, gates, judge, rules, override, metrics
  methodology_auditor.R Methodology Auditor: material (attached / open-access / abstract), audit, adversarial pass, checks
  invention_engine.R    Invention Engine phase 1: profiles, brief, seats, generation, merge, prior art, votes, shortlist
  bg_jobs.R             Background jobs: long AI work in a separate R process (keys via environment only)
  settings_snapshot.R   every setting of every tab as text, for diagnosis (never a key)
  billing.R             fees per stage (INR), author and client on every report; import/export
  provider_credits.R    which providers are out of credits; turns them off; DeepSeek balance
  problem_engine.R      Problem tab: drafter / challenger / reviser, quote and measurability rules, tables, report
  problem_structure.R   Problem tab, Structure step: taxonomy types, quote checks, methods, framings
  resolution_check.R    Consensus: how far the question was resolved; checks against the Problem tab's criteria and approach
  argument_check.R      Moderator: the taxonomy's argument-stage flaws, quote-checked; feedback to the speaker and the claim judge
  tme_registry.R        Token Management Engine: model capabilities and the reasoning settings sent per model
  tme_recovery.R        Token Management Engine: reply status; continuation, lower effort, retries, JSON split by fields
  tme_budget.R          Token Management Engine: a debate's estimate and budget, spending against it, warnings, modes
  tme_dashboard.R       Token Management Engine: the Tokens tab's tables
  tme_estimate.R        Token Management Engine: token estimates learnt from the ledger; the complexity classifier
  tme_quality.R         Token Management Engine: completeness manifests and checks; targeted completion of missing fields
  tme_compress.R        Token Management Engine: checked per-turn summaries for long transcripts; originals on demand
  rca_engine.R          Root Cause tab: find effects, analyst / challenger / judge, fixed status rules, report
  memory.R              Agent memory + session save/load (keys never persisted)
  ui_helpers.R          bslib theme + small UI building blocks
config/
  providers.json        12 providers (10 cloud, 2 local), 55 models, token limits, timeouts, web_search capability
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
topics/                 saved debate topics, maps (maps/) and workbench runs (workbench/) -- git-ignored
```

**Where new code goes.** A new module goes in `R/` and into `APP_MODULES`
(`R/app_files.R`); if a background job needs it, into `BG_MODULES`
(`R/bg_jobs.R`) or `WB_MODULES` (`R/workbench.R`) as well. A new tab is a new
`ui/` file that sets `UI_PARTS$<name>`, with `<name>` added to `UI_TAB_PARTS`
in `app.R` at the place the tab should appear; the app refuses to start if a
part is missing or not placed. Its server code goes in a new `server/` file
numbered for its place. The server parts share one environment and run in
order, so a part can use what an earlier part defined as soon as it runs, and
anything at all from inside an observer or a reactive.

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

The offline suite (more than 700 tests; a full run takes about 25 minutes on this machine) makes no API calls.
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
- **A reply cut off by its budget is retried on the same provider** (this is the rule when the Token Management Engine's recovery is switched off in `config/tme.json`; otherwise step 2 of *Tokens and reasoning* applies). When a
  provider says it stopped at the output limit (`finish_reason` "length",
  Claude's `max_tokens`, Gemini's `MAX_TOKENS`), whether the reply came back
  empty after hidden reasoning or stopped mid-sentence or mid-JSON, `llm_chat`
  sends it **once** more to the same provider and model with a larger budget:
  double, at least +2,048, at most 16,384 (`TOKEN_GROWTH_MAX`), clamped to the
  provider's cap and context window (`grown_output_tokens`). Only if that also
  fails does a debate seat fail over, or a JSON job move to its fallbacks. A
  provider already at its cap (Mistral, Grok, Claude, DeepSeek at 8,192) is not
  retried. Both requests are billed and both are in the ledger and Call timings;
  a debate's Run log says when it happened. The prompt's length guidance is
  unchanged, so the extra room goes to reasoning, not to a longer turn.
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
