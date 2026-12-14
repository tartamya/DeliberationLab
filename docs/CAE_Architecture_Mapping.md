# Claim Adjudication Engine — architecture mapping

Companion to the CAE v1.0 specification (§42: map the spec onto the real code
before changing it). Written 2026-12-13, before any CAE code existed.

## 1. Where the spec's names actually live

| Spec says | Actual code | Note |
|---|---|---|
| `debate_engine.R` runs the rounds | `app.R` → `start_run()` → `run_round(r)` (a `later::later` chain), and a second copy in `R/workbench.R` → `run_node_debate()` | `debate_engine.R` holds `run_turn()`, analytics, `claims_digest()`, `debate_quality()`, citation checks. CAE must hook both loops through ONE function. |
| Agent output | One **turn** list per seat per round: `round, agent, provider, agent_id, text, ok, error, confidence, usage, model, dropped, cached, citation`; the round's last turn also carries `moderator` (the extraction) | `history` = list of turns, in speaking order. |
| `agent_factory.R` agents | Agent list: `id, name, role, provider, model, history_view, digest_rounds, rules, …` | Five-role panel seats: Source Auditor, Proposer, Challenger, Steelman (+ the Synthesiser, which is the consensus call). |
| `knowledge_graph.R` | `list(nodes = data.frame(id, label, type, round), edges = data.frame(from, to, relation, round))`; ids are **round-scoped** (`r3_claim1`) because the moderator starts fresh each round. Vocabulary: Idea, Claim, Evidence, Question, Assumption, Counterargument / Supports, Contradicts, DependsOn, Extends, Refines, Rejects | No persistent claim identity exists. CAE keeps its own `CLM-` ids and **links** them to KG node ids; the KG id scheme is not changed (Idea Evolution depends on it). |
| `moderator.R` "controls progression" | `moderator_call()` only **extracts** nodes/edges and a round summary (`llm_json`, heuristic fallback) | Procedure enforcement will be deterministic CAE code that adds assignments to agents' next-turn instructions (step 2), not an LLM moderator. |
| `memory.R` | `update_agent_memory()` (small) + session save/load: the whole debate is ONE `.rds` (`session_state()` in app.R) plus a `.meta.json` sidecar | CAE records go in one new field, `state$cae`. Old sessions simply have no `cae` field → "not adjudicated". |
| `synthesis_engine.R` | `consensus_engine()` builds one JSON synthesis from the transcript + the KG claim ledger (`kg_structure_text`) | Step 4 adds the adjudication table to its input and an integrity check on its output. |
| LLM client | `llm_json()` (structured, with fallbacks and a JSON-repair retry) and `llm_chat()` | Reused as-is. No new connection code. Meta calls default to a non-thinking model (`meta_default_model`). |
| Config | JSON files in `config/` loaded by `load_config()`; per-run settings are Shiny inputs saved in `state$config` | CAE settings: a `cae` block in `state$config`; defaults in code. |
| Errors | Calls return `list(ok, error, …)`; heuristics on failure; `log_event()` + notifications in the app | CAE follows the same `ok/error` convention; a failed judge batch leaves its claims in a procedural status, never a guessed verdict. |
| Quality metrics | `debate_quality()` (5 dimensions) and `run_integrity()` (11 checks) | CAE metrics are a SEPARATE card; integrity gains CAE checks in step 4. |

## 2. Step 1 design — adjudicate a saved debate

New modules (sourced by `app.R` and `tests/testthat/helper-app.R`):

* **`R/claim_registry.R`** — vocabularies, `CAE_SCHEMA_VERSION`, id generation
  (`CLM-000001` …), `cae_new()` (the empty store, all record tables), claim
  registration with duplicate detection (the extractor's `duplicate_of` plus a
  deterministic near-identical-text check; provenance of every assertion kept),
  `update_claim()` with revision records, `get_claims()`, KG linking by text
  similarity, and `extract_debate_claims()` — ONE extraction call per round that
  returns new claims, challenges, responses, evidence mentions and claim relations.
* **`R/evidence_grader.R`** — evidence registration (always `NOT_VERIFIED` until
  step 3's link/DOI and Perplexity checks), type kept separate from quality,
  evidence coverage.
* **`R/claim_adjudicator.R`** — the complete status machine and transition
  validation, append-only status history, deterministic hard gates, the judge
  call (batched, ≤ 8 claims per call), the rule-based status decision (the judge
  proposes; rules decide; the judge may only be MORE cautious than the rules),
  falsification bookkeeping (SATISFIED needs linked evidence), human override,
  metrics, and `adjudicate_debate()`, the orchestrator.

Calls for the insulin debate: 4 extraction calls (one per round) + 2 judge
calls ≈ 6 calls. The judge runs on a provider that is not seated on the panel.

**Procedural vs final status.** A claim that never received an independent
challenge stays `CHALLENGE_REQUIRED` (shown as *not adjudicated*); it is not
confused with a claim that was examined and found `UNRESOLVED`.

**Claims from the question itself.** A proposition taken from the topic or a
cited study (e.g. "insulin secretion is constant") is registered with proposer
`TOPIC`; no seat can defend it, so the "claimant response" gate cannot pass, but
the spec's exception still allows `CONTRADICTED`.

UI: the Consensus tab becomes two pages, *Synthesis* (unchanged) and *Claims*
(status counts, claim table, detail panel, override, judge picker, run button).

Not in step 1: live-loop assignments (step 2), source verification and
six-dimension grading (step 3), synthesis and integrity integration (step 4),
background running (step 5).

## 3. Step 1 as built (2026-12-13)

Files: `R/claim_registry.R`, `R/evidence_grader.R`, `R/claim_adjudicator.R`, two
prompt builders in `R/prompt_templates.R`, the Claims page in `app.R`
(Consensus tab), `state$cae` in saved sessions, `tests/testthat/test-cae.R`
(258 checks: status machine, registry, evidence, decision rules, end-to-end on
a scripted debate, failure handling, the Claims page through `testServer`, save
and load). Full suite 1,313 passed, 0 failed.

Real runs on `sessions/Insulin_Response_2026-12-13_15-53.rds`, judge
deepseek / deepseek-chat (not on the panel), Standard level:

| Run | Calls | Cost | Time | Claims | Supported | Contradicted | Contested | Unresolved | Modified | Not adjudicated |
|---|---|---|---|---|---|---|---|---|---|---|
| 1 | 10 | $0.045 | 1.9 min | 32 | 6 | 5 | 3 | 14 | 3 | 1 |
| 2 | 10 | $0.048 | 2.2 min | 32 | 4 | 2 | 2 | 11 | 6 | 7 |
| 3 | 10 | $0.048 | 2.1 min | 32 | 4 | 1 | 3 | 18 | 6 | 0 |

What the runs exposed, and what was changed:

* **Run 1 — falsification vocabulary misread.** Three claims REPORTING the
  graded-meal study came out Contradicted: the judge marked their falsification
  tests "SATISFIED" meaning "the test passed". Fixed twice over: the judge now
  reports plain outcomes (CLAIM_FAILED / CLAIM_SURVIVED / MIXED …) that code
  maps to the spec's statuses, and a falsification counts against a claim only
  if the evidence it cites is on record as OPPOSING that claim.
* **Run 2 attempt — crash on a round with no new claims.** Fixed; one round's
  malformed extraction is now recorded as a failed round, never an abort.
* **Run 2 — the judge omitted 6 claims from one reply.** Omitted claims are now
  retried once, two at a time; run 3 adjudicated every in-scope claim.

Benchmark propositions (spec §39), run 3: all eight were found in the
register. The general constancy claim is Contradicted (as expected); the
inference "non-significance establishes constancy" appears in its negated form
("the null supports only a study-specific association, not constancy") and is
Supported — the same conclusion; the diabetic saturation / beta-cell
hypotheses are Unresolved or Contested (as expected); peripheral insulin ≠
secretion is Supported; every source is NOT_VERIFIED (correct: no verification
exists yet).

Known limitations of step 1:

* The register varies between runs; paraphrased restatements are not always
  merged (several claims say "the null supports only a study-specific
  association"). A merge pass is a candidate improvement.
* In a finished debate most claims end Unresolved: an objection the judge
  raises can never be answered after the fact, so the claimant-response gate
  cannot pass. Step 2 puts such objections to the agents during the debate.
* Responses are under-extracted (12 claimant answers for 40 challenges in
  run 3); some answers given in later rounds are not linked to their objection.
* The adjudication runs in the foreground (about 2 minutes; the app waits).
* The synthesis does not yet consume the statuses, and premature-consensus and
  disclosure metrics are therefore n/a (step 4).

## 4. Step 2 as built (2026-12-13): adjudication during the debate

Hook: `cae_after_round()` (R/claim_adjudicator.R) is called by `app.R`
`run_round` after the moderator, and `cae_turn_block()` adds each seat's
assignments to its phase instruction. Both are plain functions so the
Workbench loop (`run_node_debate`) can call the same ones; **it does not yet**
(the Workbench has no claim-adjudication switch).

Per round: extract (one call; the round's assignments are shown to the
extractor) → settle assignments (FULFILLED / MISSED) → mandatory-challenge
statuses → plan the next round's assignments. At the end: `cae_final_pass()`
(expire unused assignments, judge in batches, list what was left undone).
A stopped run keeps its register; Consensus → Claims offers *Run the judge*.

Assignment rules: answers first (one per claim, covering all its open
independent objections, to the proponent; cap 3 per seat per round), then
challenges for in-scope claims with no independent challenge and no
independent "no credible objection" (preferred challenger by claim type and
seat role, never an owner of the claim; cap 2 per seat per round); critical
before material; a missed assignment is re-issued once, to another seat if
possible. Independence: judge choices and judge failovers exclude panel
providers, and the judge's provider is removed from the seat-reallocation pool.

Real runs (3 seats on deepseek-chat, judge mistral-small-latest, Standard,
3 rounds, vitamin D and fractures in adults over 65):

| Run | Assignments done / missed | Claims | Supported | Contradicted | Contested | Unresolved | Modified | Withdrawn | Cost (engine) |
|---|---|---|---|---|---|---|---|---|---|
| 1 | 12 / 0 | 21 | 0 | 0 | 4 | 14 | 2 | 0 | $0.046 ($0.018) |
| 2 | 11 / 13 | 19 | 5 | 1 | 5 | 4 | 4 | 0 | $0.048 ($0.018) |
| 3 | 14 / 0 | 13 | 4 | 1 | 2 | 1 | 4 | 0 | $0.046 ($0.016) |
| 4 | 12 / 1 | 13 | 3 | 1 | 2 | 1 | 4 | 1 | $0.048 ($0.016) |

What the runs exposed, and what was changed:

* **Run 1 — answers crowded out.** One shared cap of 2 per seat: the
  Proponent owns most claims, so objections to them were never put to it and
  13 went unanswered; no claim could pass the claimant-response gate.
  Now: one answer per claim covering all its objections, linked to each, with
  its own cap (3). Also: an identical sentence was kept twice because the
  extractor paraphrased its population — duplicates now compare populations by
  containment, and against a claim's narrowed wordings too.
* **Run 2 — challenge-cap bug.** Subtracting answer load from challenge load
  gave the Proponent a negative load: 8 assignments in one turn, all missed.
  Fixed, with a regression test.
* **Run 3 — same-round restatement; a self-contradicting judge.** A narrowed
  claim was also listed as new in the same reply — now folded into the
  original. A judge proposed SUPPORTED yet reported a falsification test as
  failed, and the rules refuted the claim.
* **Run 4 — another self-contradicting judge** (proposed MODIFIED, test written
  the wrong way round). Now a failed falsification test counts ONLY if the
  judge itself proposes CONTRADICTED; the rules confirm it against linked
  opposing evidence and never refute from a falsification flag alone.
  Re-checked on the insulin benchmark: the constancy claim is still
  CONTRADICTED (via the decisive-evidence rule), 8 of 8 propositions found.
* **Found in testing:** planning crashed when nothing was in scope yet (e.g.
  round 1's extraction failed) — fixed.

Known limitations of step 2: the Workbench does not adjudicate claims yet;
claims raised in the final round can be challenged by nobody in the debate
(the judge then looks for objections itself); cheap judges remain weakest on
falsification semantics, hence the strict rule above; run-to-run variation in
the register persists.

## 5. Review fixes (2026-12-13)

A high-effort review of steps 1–2 found eight problems; all are fixed, each
with a test (suite: 1,449 passed, 0 failed).

1. A seat missing from the roster (participant renamed or removed after the
   run) crashed extraction with "subscript out of bounds" — `roles[[name]]` on
   a named vector errors. Now `cae_role_of()`.
2. Non-Latin claims (Hindi, Marathi) all normalised to "" and merged into one.
   Tokens are now Unicode letters/digits; empty texts never match; Hindi and
   Marathi negators added to the polarity check.
3. An untyped objection defaulted to LOGICAL — the type that can trigger an
   automatic contradiction. Now UNSPECIFIED.
4. A narrowed claim stopped at MODIFIED and was never judged. It now passes
   through MODIFIED (history and original wording kept) and gets its own
   verdict; the table marks it "narrowed".
5. The Claims-page buttons ran without error protection; an exception
   disconnected the session. Both are guarded now.
6. Seat names were matched by first substring ("Analyst" beat "Policy
   Analyst"). Now exact, then the longest whole-word match.
7. A co-asserter's objection counted as independent. Independence is now
   against everyone who asserted the claim.
8. Loading a debate restored the adjudication level but not the judge
   provider and model. Both are restored now.

## 6. Step 3 plan (revised 2026-12-14): checking the evidence against scholarly databases

Goal: replace "not verified" on every citation with real checks, at near-zero
cost, using the same open scholarly databases ThesisAI uses -- Crossref,
OpenAlex and Semantic Scholar -- and never manufacturing a verification
(spec 17.2). Perplexity is no longer needed for scholarly sources; it stays an
optional later fallback for reports and web pages.

### 6.1 Access (checked 2026-12-14)

| Database | Key | Limits | Role here |
|---|---|---|---|
| Crossref REST API | none | public pool: 5 req/s for DOI lookups, 1 req/s for searches; the "polite" pool (higher limits) requires a contact email | **Backbone**: DOI lookup, bibliographic search, metadata |
| Semantic Scholar Graph API | optional (free on request; gives a dedicated 1 req/s) | without a key: a shared pool, throttled under load (429s) | Title matching (`/paper/search/match`), **abstracts and TLDRs** |
| OpenAlex | **required since 13 Feb 2026** (free account; about $1/day of usage with a free key) | up to 100 req/s | Second search, abstracts (inverted index), work ids for de-duplication |

Consequences:
* Works with **no keys at all** (Crossref plus the shared Semantic Scholar
  pool). OpenAlex and a Semantic Scholar key improve coverage and speed and
  are **optional**: names `openalex` / `semantic_scholar` in
  `.secrets/keys.txt` (env `OPENALEX_API_KEY`, `S2_API_KEY`), shown on Settings.
* **No email is sent anywhere by default.** Crossref's polite pool needs a
  contact email; the app sends one only if the user types it into Settings.
  The User-Agent is a generic `DeliberationLab/1.0 (claim adjudication)`.
* Sequential requests, at most 1 per second for searches, retries with
  back-off on 429, a 10 s timeout, and a disk cache (`cache/sources/`,
  git-ignored) so a source is looked up once, ever, not once per debate
  (spec 40).

### 6.2 Layer A -- does the source exist? (free; milestone 3a)

For each evidence record (title as cited, DOI/URL if written, year, finding):

1. **DOI given** -> Crossref `/works/{doi}`. Compare the returned title and
   year with the citation: they agree -> FOUND; the DOI exists but the
   details clearly differ -> MISMATCH (a wrong or invented DOI); no record ->
   on to step 2 with the title.
2. **No DOI** -> Crossref `query.bibliographic` (top 5), then Semantic
   Scholar `/paper/search/match`, then OpenAlex search if keyed. A candidate
   whose title matches closely and whose year agrees (±1) is accepted
   automatically (FOUND).
3. **Ambiguous** (debaters often cite "the VITAL trial (NEJM 2019)" rather
   than a title): the candidates go to the judge model in ONE batched call
   that picks the matching record or "none" -- cheap, and only for the
   citations the rules could not settle.
4. **Not in these databases** by nature (government reports, guidelines,
   books, web pages: `GOVERNMENT_REPORT`, `EXPERT_CONSENSUS` ...) and no
   match -> NOT_CHECKABLE, never NOT_FOUND.

Statuses (replacing the step-1 placeholder vocabulary): FOUND, MISMATCH,
POSSIBLE_MATCH (shown as "check this"), NOT_FOUND, NOT_CHECKABLE, NOT_VERIFIED
(check not run or failed). `source_verified = TRUE` only for FOUND. A matched
record keeps its DOI, OpenAlex/Semantic Scholar ids, title, authors, year and
venue. Two citations that resolve to the same work become ONE evidence record
(spec 36.3: the same study is never counted twice).

### 6.3 Layer B -- does the source say what was claimed? (milestone 3b)

For FOUND sources, fetch the abstract (Semantic Scholar abstract/TLDR,
OpenAlex inverted index, Crossref JATS abstract -- whichever exists). One
batched judge call compares each debater's stated finding with the abstract:
SUPPORTED_BY_ABSTRACT / CONTRADICTED_BY_ABSTRACT / NOT_ADDRESSED /
CANNOT_TELL, with a quoted abstract sentence -- and the code checks that the
quote really is in the abstract (as Topic Finder does for documents), else
CANNOT_TELL. No abstract -> NO_ABSTRACT. Paywalled full texts are never read.

### 6.4 Layer C -- grading (milestone 3c)

The judge's adjudication call also grades each linked source on the spec's
six dimensions (source reliability, method quality, directness, population
relevance, measurement validity, replication), 0-4 with a reason each,
seeing the Layer A/B results; missing information is flagged as missing, not
scored as poor (spec 16.2). Sources reporting the same trial or dataset are
put in one independence group (same work id deterministically; same trial
flagged by the judge).

Rule changes:
* NOT_FOUND sources are not evidence: they no longer satisfy "evidence
  traceable", and can never support a contradiction.
* The decisive-evidence contradiction needs at least one opposing source that
  is FOUND (or NOT_CHECKABLE), not merely cited.
* **Decision for the user:** should a CRITICAL claim be SUPPORTED only if at
  least one supporting source is FOUND? (Stricter; more Unresolved where
  models cite from memory.) Proposed as a setting, default ON.

### 6.5 During the debate (milestone 3d)

Layer A runs after each round's extraction (free, a few seconds). A debater
whose citation is NOT_FOUND or MISMATCH gets an answer assignment in the next
turn: "Your citation EVD-x could not be found in Crossref, OpenAlex or
Semantic Scholar -- give the exact reference (authors, year, title or DOI) or
withdraw it." It counts against the answer cap; an honest withdrawal is
recorded.

### 6.6 User-visible changes

* Source badges in the claim detail: Found / Mismatch / Check this / Not found
  / Not checkable, plus Abstract supports / contradicts / silent; the matched
  record with a DOI link; the quoted abstract sentence.
* The table's Sources column becomes "3 (2 found)"; the summary reports
  sources found / not found; "sources verified" becomes a real figure.
* Settings: OpenAlex and Semantic Scholar key status; optional Crossref
  contact email (off by default).
* Run Integrity gains a "Citations exist" check, cross-referenced with the
  existing textual "Citation integrity" check (they test different things:
  markers without sources vs sources that do not exist).

### 6.7 Cost, time, tests

* Databases: free. LLM: one disambiguation call + one abstract-check call per
  debate (batched), about $0.005-0.01 on deepseek-chat; grading adds roughly a
  third to the judge's output. Time: 30-90 s per debate for 15-30 sources at
  1 search/s, mostly cached on re-runs.
* Tests never touch the network: the fetch function is injected (as in
  `provider_models`), with recorded real responses from each database saved
  as fixtures. One paid live run at the end of each milestone.

### 6.8 Impact on what exists

* `VERIFICATION_STATUSES` changes (NOT_VERIFIED stays the default, so old
  sessions read correctly); `source_verified` now means FOUND.
* Evidence de-duplication gains a second key (resolved work id).
* `evaluate_hard_gates` and the decisive-evidence rule change as above; the
  step-1/2 tests that assume every source is unverified are updated, not
  deleted.
* Topic Finder, the Workbench and debates with claim adjudication Off are
  unaffected.
* New git-ignored folder `cache/sources/`; two optional keys; no new R
  package (httr2 and jsonlite are already used).

## 7. Step 3 as built (2026-12-14)

Code: the source checks are in `R/evidence_grader.R` (fetch, cache, retries,
the three database adapters, matching, `cae_check_sources`, `cae_check_findings`,
`source_summary`); two prompts in `R/prompt_templates.R` (bibliographic
matcher, abstract checker); grading, evidence-aware gates, the citation
assignment and orchestration in `R/claim_adjudicator.R`; withdrawn and
corrected citations in `R/claim_registry.R`; Settings → *Source checks*, source
badges, grades and the sources line in `app.R`; *Cited sources exist* in
`R/integrity.R`. Tests: `tests/testthat/test-cae-sources.R` (112 checks) on
real database replies recorded 2026-12-14 in `fixtures/sources/`; the suite
runs with `DELIB_SOURCE_OFFLINE=1` and never goes online. Full suite 1,561
passed. `cache/` is git-ignored. No keys were present, so the runs below used
Crossref plus Semantic Scholar's shared pool (which rate-limited both times
and was correctly skipped).

Real runs:

| Run | Sources | Found | Check this | Not in databases | Abstracts support | Cost | Time |
|---|---|---|---|---|---|---|---|
| Insulin benchmark (after the fact; first attempt hit an internet outage) | 17 | 15 | 0 | 2 | 10 (0 contradict) | $0.054 | 4.9 min (cold cache) |
| Live vitamin D debate, 3 seats x 3 rounds | 11 | 4 | 5 | 2 | 1 (0 contradict) | $0.052 in all ($0.020 claim engine) | 7.2 min |

The two "not in databases" in the benchmark are the study under debate
(Badgujar & Dixit, Int J Basic Appl Physiol 2021): real, but not indexed. In
the live debate the abstract check marked "VITAL (Manson, NEJM 2019)" as
silent on fractures -- correct (fractures were a separate paper), and DO-HEALTH
"NEJM 2020" as *check this* -- it was published in JAMA. One citation
assignment ended in a withdrawal, the other was missed.

What the runs exposed, and what was changed:

* Extractors write **year 0** for "unknown"; it was read as a real year and
  failed every year check (all 7 "check this" in the first attempt). Years
  outside 1800-2100 are now unknown.
* Titles cut short with "..." are matched on the cited fragment; a
  **PubMed Central id** in a citation is looked up directly.
* A short generic record title inside a long citation was auto-matched
  ("Insulin Secretion in Type II Diabetes"); such cases now go to the judge.
* An author check misread title words ("Midlife and ...") as surnames;
  authors are now read only from author-year patterns.
* Without an OpenAlex key, a skipped OpenAlex search counted as "searched, not
  found", so an outage read as NOT_FOUND; skipped services no longer count.
* Speed: Crossref first, stop when it settles; a service that fails twice is
  skipped for the run (and for 10 minutes across rounds of a live debate); a
  3-minute limit on lookups; no judge retries in pairs when a call failed
  outright (during the outage: 23 calls instead of 6).

Known limitations: sources that are real but not indexed (regional journals,
many reports) read as "not in databases" and do not count as evidence; the
abstract is all that is read (never paywalled full text); Semantic Scholar's
shared pool is often rate-limited -- a free key, or an OpenAlex key, improves
coverage and speed; matching vague citations still depends on the judge, and
"check this" results need a human.

## 8. Review fixes, step 4 and step 5 (2026-12-14)

**Nine step-3 review fixes**, each with a test: a DOI that could not be checked
never makes a MISMATCH; "not in databases" needs an answer from Crossref
(otherwise NOT_VERIFIED, retried later); the strict rule applies to a claim
only if at least one of its sources was actually checked; a new citation is
never folded into a withdrawn or superseded record; keys and cache follow the
app folder (APP_DIR), not the working directory; a live round gets 40 s for
lookups (`CAE_ROUND_SOURCE_SECS`), the rest wait for the final pass; a failed
abstract check stays unchecked instead of becoming a verdict; an unparseable
reply is retried and never cached; a source found after correction regains
its evidence level. One more bug was found while testing them: when every
abstract fetch failed, an empty list crashed the abstract check.

**Step 4 -- the synthesis.** `consensus_engine(..., cae =)` adds the
adjudicated claims as a binding block (`cae_synthesis_block`) and asks for
`established_claims`. `cae_synthesis_audit()` computes the spec's premature
consensus rate (claims relied on -- self-reported, or cited in the
recommendations / deliverable -- that are not SUPPORTED) and the unresolved
disclosure (open claims the narrative mentions). `cae_claims_html()` /
`cae_claims_text()` add a code-written claim section to the consensus on
screen, in the PDF, on the clipboard and in the export bundle; the section
says when the consensus predates the latest adjudication. Run Integrity gains
"Consensus follows the claim adjudication". Real run (insulin debate,
deepseek-chat, about $0.01): the model relied on three claims, all Supported,
cited claim ids throughout and reported the constancy claim as contradicted --
premature consensus 0%; the narrative disclosed 58% of 19 open claims (the
claim section lists all of them).

**Step 5 -- background running.** `R/bg_jobs.R` runs a named task in a
separate R process (callr::r_bg, as the Workbench does): Topic Finder (`tf_job`:
extraction or Deep Read, map, structures), *Adjudicate this debate*
(`cae_job_adjudicate`), *Run the judge* and the live debate's final pass
(`cae_job_final_pass`). The app polls once a second, shows progress with a
Cancel button, and applies the result; a result for an older debate (new run
or loaded session in between: `rv$debate_token`) or another document is
discarded. Keys are `bg_secret()` markers in the job's arguments and travel
only as environment variables; the job folder is deleted after the result is
read. `DELIB_BG_SYNC=1` runs jobs in-process (the test suite). Real check
through the app's server code: the Extract click returned in 1.3 s, the status
line showed progress and Cancel, the issues arrived after 10 s, nothing was
left on disk. Not moved: the claim recording after each live round (inside the
debate loop, now capped at 40 s of lookups) and the debate itself.

Suite: 1,668 passed, 0 failed, 7 skipped (including two tests that start a
real background process).

## 9. Methodology Auditor, step 1: the audit stage (2026-12-14)

Design agreed: an audit stage inside the claim engine first; feeding findings
into challenges, grading and the rules (step 2), a report section and an
integrity check (step 3), and an optional built-in seat (step 4) later.

Code: `R/methodology_auditor.R` (material, selection, the audit and adversarial
calls, checks, summary), two prompts in `R/prompt_templates.R`, the job
`cae_job_method_audit` in `R/bg_jobs.R`, and a section on Consensus → Claims
(auditor picker that leaves out panel providers, number of sources, attached
full texts matched to sources by title, findings grouped per source).
Findings are stored in the claim store (`cae$method_findings`, MTH- ids;
`cae$method_audits` per source) and saved with the debate.

* **Material** (best first): a full text the user attaches; the open-access
  full text from Europe PMC (free, no key; only papers it marks open access --
  asking for any other full text hung for a minute and then failed; the text is
  never stored, only short quotes in findings); the abstract (at least 600
  characters -- a one-line summary is not audited). Every audit records which.
* **Checks**: a DEMONSTRATED_DEFECT must quote the material verbatim, else it
  becomes a POTENTIAL_WEAKNESS (the claimed quote is kept). The quote check is
  exact, then 5-word runs, then words-in-order within a short stretch -- needed
  because the insulin PDF is two-column and the text extractor interleaves the
  columns (17 of 18 real quotes failed the exact check for that reason; invented
  and shuffled sentences are still rejected). INSUFFICIENT_INFORMATION is never
  a defect; NO_MAJOR_DEFECT is informational only. Unchanged material is not
  re-audited.

Model comparison on the insulin study (full text attached):

| | deepseek-chat | deepseek-reasoner |
|---|---|---|
| Spec's nine insulin questions covered | 9 of 9 | 9 of 9 |
| Overall | inadequate for the claim | inadequate for the claim |
| Time / cost | 25 s / $0.010 | 232 s / $0.077 |
| Reply budget | fits 8,192 | needed ~31,000 (beyond the app's cap) |

The fast model is the default; thinking models stay selectable and marked.
Both found that the paper's correlation tables pair insulin with glucose rather
than food quantity, that meal size rose in a fixed day order (confounding),
that 54 observations from 18 people were analysed as independent, and that
three glycaemic groups were pooled.

Real audit of the debate's five key sources (deepseek-chat): $0.019, 2.2 min.
The study under debate (attached) -- inadequate for the claim, 23 findings;
two abstract-only sources -- adequate with reservations; two sources with only a
one-line summary -- cannot assess (not audited). Fixed after the first run:
Europe PMC's 10-second timeouts (now 25 s), one-line summaries being audited,
and too many information-gap findings for abstracts (capped at five).

Known limits: most papers are not open access, so audits beyond attached texts
are abstract-level; findings are model judgements; step 1 does not yet change
any claim status (step 2 connects the findings).
Suite: 1,751 passed, 0 failed, 7 skipped.

### 9.1 Design-conflict review (three passes, 2026-12-14)

Pass 1 (contracts between modules), pass 2 (state and lifecycle), pass 3
(settings, independence, privacy, documentation). Fixed:

| # | Conflict | Fix |
|---|---|---|
| 1 | A fresh adjudication renumbers sources, so attached texts pointed at the wrong source (EVD-000002 could become another paper) | attachments are re-matched by title; the user is told the old audit belonged to the previous adjudication |
| 2 | Loading a session kept the previous debate's attached texts | cleared on load, as on a new debate |
| 3 | Re-assigning a newly added attachment did not stick (the observer never re-ran for new pickers) | the observer depends on the number of attachments |
| 4 | The "unchanged, skip" check looked only at the text, so a different auditor or changed claims gave no new audit | the key covers text, claims and auditor |
| 5 | A re-audit left the old findings in the store, double-counted in the summary | the old findings are removed |
| 6 | Audits of sources later merged, withdrawn or superseded stayed in counts and view | only audits of active sources count |
| 7 | The job banner, Cancel notice and "already running" message all said "Claim adjudication" during a methodology audit (all share job kind "cae") | the running job's own label is used |
| 8 | When every keyed provider sat on the panel, the "not on the panel" auditor silently was one | label says "preferably", and the page warns the audit is not independent |
| 9 | With source checks switched off, the audit still went online (Europe PMC, Crossref, Semantic Scholar) | it now reads only attached texts and abstracts on record, and says so; the Settings text explains this |

Checked and found consistent: every writer of the claim store is either the
single "cae" job or blocked while one runs; the Crossref contact email goes to
Crossref only (not Europe PMC); the full text never enters the saved store
(only length and hash, and short quotes in findings); pricing is read the same
way as elsewhere. Suite: 1,769 passed, 0 failed, 7 skipped.
