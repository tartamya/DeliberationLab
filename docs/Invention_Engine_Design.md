# Invention Engine — design (phases 1–3)

Status: design only, nothing built. Date: 2026-12-14.
Scope agreed: a **generic** engine; the **kind of invention is chosen by the
user**; phases 1–3 (generation with a literature prior-art check, invention
claims with rule-based gates, a feasibility audit with a test plan). Patent
search and the multi-generation improvement loop are left for later; the design
leaves a socket for each.

## 1. The idea in one paragraph

The Deliberation Lab narrows a question down to what is true. The Invention
Engine first **widens out** — many candidate ideas, produced by structured
methods from deliberately different seats — and then **narrows down** with the
machinery the Lab already has: prior-art lookup, claims, a judge whose verdicts
rules can overrule, and an adversarial auditor. What comes out is a short list
of ideas, each with its closest prior art, what is new about it, what could
kill it, and the cheapest experiment that would settle it.

```
 brief ──► generate (independent) ──► cross-pollinate ──► dedupe
   │                                                        │
   │                 literature prior art (Crossref / S2 / OpenAlex)
   │                                                        ▼
   │                                              shortlist (phase 1)
   │                                                        │
   │                  invention claims + challenges + judge + rules (phase 2)
   │                                                        │
   │                  feasibility audit + adversarial pass + test plan (phase 3)
   ▼                                                        ▼
 invention type profile drives every step          invention report
```

## 2. Generic by design: invention-type profiles

Everything type-specific lives in **`config/invention_types.json`**, in the
same style as `domains.json` and `debate_modes.json`. The code knows nothing
about devices or drugs; it reads a profile. Starter profiles:

| Profile | Typical output |
|---|---|
| Physical product / device | concept + mechanism + bill of key parts |
| Process / method (manufacturing, chemical, clinical) | steps, conditions, what changes vs. the usual process |
| Material / formulation | composition, how it gets the property |
| Software / algorithm / system | architecture, data, complexity |
| Research hypothesis / experiment | hypothesis, mechanism, decisive experiment |
| Service / business model | value, who pays, what must be true |
| Social / policy intervention | mechanism of change, who acts, how to evaluate |
| **Custom** | the user describes the kind; the AI drafts a profile; the user edits and saves it |

A profile holds:

* `brief_fields` — what the problem brief must state (e.g. for a device:
  function, operating environment, constraints, success measure).
* `generation_methods` with weights — which idea methods suit this kind
  (below); e.g. trade-off resolution weighs heavily for devices and materials,
  analogy and inversion for services and policy.
* `seats` — which built-in seats take part (below), optionally renamed for the
  type ("clinician" instead of "user advocate" for a clinical process).
* `claim_types` — which invention claims each idea is broken into (§4).
* `feasibility_dimensions` — the auditor's lenses (§5): for a device physics,
  materials, manufacturability, safety, cost; for software complexity, data,
  security, maintainability; for a hypothesis testability, mechanism
  plausibility, measurement, confounding (this is today's Methodology Auditor).
* `prior_art_sources` — literature now; patents later (§3, socket).
* `report_template` — invention disclosure, research proposal, or concept note.

Adding a new kind of invention = adding a profile, by hand or via "Custom".
No code change.

## 3. Phase 1 — brief, generation, literature prior art

**Brief.** From a typed problem, uploaded documents, or both. The existing
Topic Finder reading pipeline (`read_document_text`, `extract_issues`,
`deep_read_issues`) gets an extra extraction kind, *opportunities*: unmet needs,
trade-offs ("improving X worsens Y"), failed attempts, stated limits — each with
a verbatim quote, checked as today. The AI fills the profile's brief fields;
the user edits the brief before anything is generated. The brief is the
contract for the rest of the run.

**Generation — forced variety.** Debaters drift towards agreement; idea
generation must not. So:

* *Methods*, each a prompt template: **trade-off resolution** (TRIZ-style:
  improve A without worsening B — separation in time, space, scale, condition),
  **cross-domain analogy** (who else solves this underlying function?),
  **morphological matrix** (list the solution's parts and options, combine
  unusual cells), **constraint relaxation / inversion** (drop or reverse one
  constraint, then recover it), **combination** (two existing solutions
  joined), **subtraction** (remove a part everyone assumes is needed).
* *Seats* (built in, defined in code — the user's `roles.json` is not touched):
  Analogist, Combiner, Constraint-breaker, Engineer/Implementer, User advocate,
  Cost & scale, Red team. Generation seats work **independently** in round 1
  (no one sees anyone else's ideas); round 2 is **cross-pollination** — each
  seat may combine or mutate others' ideas, credited to both.
* *Different providers on purpose* — each seat can sit on a different provider,
  as in debates; different models produce more different ideas.

Each idea is a record `IDEA-0001`: title, one-line summary, mechanism (how it
works), which brief trade-off/need it addresses, the claimed novel element,
method, seat(s), parent ideas.

**Deduplication.** Title/mechanism token overlap (the existing
`.title_tokens`/`.title_sim` helpers) proposes merges; a judge call confirms;
merged ideas keep their lineage.

**Literature prior art.** For each idea the AI writes 2–3 search queries from
its mechanism and novel element (not its title). They run through the existing
source context — Crossref, OpenAlex, Semantic Scholar, with caching, budgets,
circuit breaker and the "source checks off" switch all inherited. Needed:
a *topic* search alongside today's *citation* matching (`cr_search` asks for 5
rows by citation; prior art wants ~10 by relevance; Semantic Scholar's
relevance search endpoint rather than `search/match`). A comparison call reads
the top abstracts and returns the **closest prior art**, the **difference**,
and a preliminary call: *ANTICIPATED* (a source discloses every element) /
*CLOSE* / *NO CLOSE MATCH FOUND*. Rule as in the claim engine: the model may say
"anticipated" only with a quote from the abstract that is checked to be there.

**Shortlist.** Ranked by fit to the brief, distance from prior art, and the
generation seats' cross-votes (a seat cannot vote for its own idea). The user
can add or drop ideas before phase 2.

*Phase 1 on its own is already useful:* a varied, de-duplicated idea list, each
with its nearest published neighbour.

## 4. Phase 2 — invention claims and gates

Each shortlisted idea is broken into claims, stored with the existing claim
registry helpers in a **separate store** (`inv`, not `cae`) so debate
adjudication and its statuses are untouched:

| Claim type | "What must be true" |
|---|---|
| PROBLEM | the need/trade-off is real and matters |
| MECHANISM | it works the way stated |
| NOVELTY | it differs from the closest prior art by element X |
| NON_OBVIOUSNESS | X is not a routine step for someone skilled in the field |
| FEASIBILITY | it can be built/run under the brief's constraints |
| BENEFIT | it beats the current best on the brief's success measure |

The profile chooses which apply (a policy intervention has no NON_OBVIOUSNESS
claim). Seats then challenge the claims in short rounds — the Red team and a
**Prior-art examiner** seat lead — and the proposer seat defends, reusing the
claim engine's challenge / defence tasks.

The judge proposes a status per claim; **rules decide the idea's status**:

| Idea status | Rule (simplified) |
|---|---|
| ANTICIPATED | NOVELTY contradicted, with a checked quote from prior art |
| OBVIOUS | NON_OBVIOUSNESS contradicted |
| INFEASIBLE | a critical FEASIBILITY or MECHANISM claim contradicted with a named principle/constraint |
| UNPROVEN | any critical claim unresolved |
| PROMISING | NOVELTY and MECHANISM not contradicted, no critical claim contradicted, the rest at least plausible |

As in the claim engine, a model's enthusiasm cannot make an idea PROMISING: the
rules can downgrade the judge, never upgrade it.

## 5. Phase 3 — feasibility audit and test plan

The Methodology Auditor is generalised: today's seven dimensions become one
profile ("Research hypothesis"); other profiles supply their own lenses. For
each PROMISING or UNPROVEN idea:

* **Audit pass** — per dimension: risk, why, how severe, how confident.
* **Adversarial pass** — "assume it fails in practice: what is the most likely
  reason?" (the existing adversarial pass, re-aimed).
* **Evidence rule** — an idea has no text to quote, so the rule changes: a
  finding may be called a *demonstrated obstacle* only if it names a principle,
  a constraint from the brief, or a quoted prior-art result; otherwise it is a
  *risk*. Gaps stay *information needed*, never defects.
* **Test plan** — the decisive test generalised: the cheapest experiment,
  prototype, simulation or pilot that would kill or confirm the idea, what to
  measure, what result means what, rough cost and time.

Obstacles feed back into the FEASIBILITY / MECHANISM claims (so phase 3 can
move an idea to INFEASIBLE through the same rules).

## 6. Output

An invention report (PDF and on screen, existing report machinery) per run:
the brief; every idea generated (with lineage) and why most were dropped;
for each surviving idea — mechanism, closest prior art and the difference,
claim statuses, obstacles and risks, test plan; for the *disclosure* template,
draft patent-style claims marked clearly as a draft for an attorney. Plus the
usual cost table and integrity checks (e.g. "an idea called novel whose prior
art search failed").

## 7. Impact on the current design

| Area | Impact |
|---|---|
| Debates, claim adjudication, Methodology Auditor step 1 | Unchanged. Invention runs use their own store (`inv`) and statuses. |
| Methodology Auditor | Generalised to take dimensions from a profile; today's behaviour becomes the "Research hypothesis" profile, with its tests kept. Steps 2–3 of the auditor plan still apply to debates. |
| Source checks | Reused; gains a relevance (topic) search beside citation matching. Same cache, budget, switch. |
| Topic Finder | Gains an *opportunities* extraction kind; existing *issues* untouched. |
| Roles | Invention seats built into code; `config/roles.json` (your 9 roles) untouched. |
| Background jobs | Reused (generation, prior art and audits all run in the background). |
| Sessions | New field `inv`; older sessions load as before. |
| UI | A new top-level **Invention** tab, not mixed into the debate flow. |

## 8. Costs, limits, confidentiality

* **Cost (rough, fast models such as deepseek-chat):** 6 seats × 4 ideas, 2
  rounds ≈ 15 calls; prior-art comparison for ~20 ideas ≈ 20 calls (searches
  are free); phases 2–3 for ~6 shortlisted ideas ≈ 30–40 calls. Roughly
  $0.10–0.30 per run; thinking models several times more. An estimate is shown
  before each stage, as today.
* **"Novel" means "not found in what was searched"** — and until the patent
  socket is filled, that is the scientific literature only. For devices,
  processes and materials, much prior art is in patents; the report must say
  so prominently. Patentability is for an attorney, not the app.
* **Ideas are mostly recombinations.** That is why the prior-art and obvious
  gates carry the weight, not the generation step.
* **Confidentiality.** Idea text goes to the AI providers; search terms go to
  Crossref, OpenAlex and Semantic Scholar. A per-run "confidential" switch would
  keep searches offline and warn about providers whose terms allow training on
  inputs; keep a dated record of an idea before searching.

## 9. Build order

1. **Phase 1** — profiles file + loader; brief (typed and from documents);
   generation (methods, seats, independent then cross-pollination); dedupe;
   literature prior-art search and comparison; shortlist; Invention tab; tests
   with scripted models and fixture search replies; a real run on two types
   (e.g. a device and a research hypothesis). Report results before phase 2.
2. **Phase 2** — invention claims, challenges, judge, rule gates.
3. **Phase 3** — generalised feasibility auditor, test plan, invention report.
4. Later — patent prior-art source(s), the improvement loop over generations.

## 10. Phase 1 as built (2026-12-14)

Code: `config/invention_types.json` (7 kinds), `R/invention_engine.R`, eight
prompts in `R/prompt_templates.R` (INVENTION BRIEF, GENERATE IDEAS,
CROSS-POLLINATE, DUPLICATE IDEAS, SEARCH QUERIES, PRIOR ART COMPARISON, VOTE,
INVENTION PROFILE), jobs `inv_job_brief` / `inv_job_phase1` / `inv_job_profile`
in `R/bg_jobs.R`, the **Invention** tab in `app.R`, `tests/testthat/test-invention.R`
(scripted models, fake literature services, a testServer run of the tab).
Branch `invention`.

Differences from the design, decided while building:

* **The judge's own knowledge is asked as well as the literature.** In the first
  real run, with Semantic Scholar rate-limited, Crossref alone found only loose
  matches for ideas that are well-known products (solar freezers charging
  phase-change packs). The comparison call now also asks, from the model's
  knowledge, whether the idea is ESTABLISHED, a VARIANT_OF_KNOWN approach, or
  NOT_KNOWN_TO_JUDGE, naming the approach. It is unverified, so it never makes an
  idea ANTICIPATED; it caps the novelty part of the score (0.1 / 0.35) and is
  shown beside the verdict. It is asked even when the search fails or is off.
* **The search budget starts with the searches** (it started with the run, and
  generation used it up: 16 of 18 ideas came back "search failed" -- honestly
  reported, but useless).
* **A seat returns exactly the number of ideas asked;** round-2 ideas are always
  "cross-pollination"; ideas dropped for lacking a mechanism are reported.
* Shortlist score: 60% votes (relative to the best-voted idea) + 40% novelty.
* **Cross-pollination credit (2026-12-16).** Round 2 is a fresh call with no
  memory of round 1, so each seat's own ideas are now marked "(your own idea)"
  in its pool -- otherwise "build mostly on others' ideas" could not be followed.
  A round-2 idea stays the round-2 seat's, with parents as lineage; "credited to
  both" is applied at the vote: `inv_contributors()` (authors + merge credit +
  the authors of its parents and of its merged duplicates' parents) can't vote
  for it. A combination built only on the seat's own ideas is flagged.
* **What the 14-15 Dec runs showed, and the changes (2026-12-16).** Four real
  6-seat runs (Downloads/invention_2026121*.md): (a) *every* round-2 combination
  came back "search failed" -- the 300 s search budget was wall-clock and the
  judge's per-idea comparison calls ran between searches, so slow judges
  (gpt-5.5, claude-sonnet-5) spent it before the combinations, last in id order,
  were reached; (b) in one run 7 of 12 combinations were merged away, 6 into
  round-1 ideas, i.e. rewordings; (c) where it worked, combinations led (one run:
  6 of 10 shortlisted, 5.3 vs 2.9 mean vote points). Changes:
  - `inv_prior_art()` runs every search first, then every comparison; the budget
    starts after the query-writing calls and covers searching only; ideas are
    searched alternately by round (`.inv_interleave_rounds`).
  - `inv_assign_pairs()`: each seat's first round-2 idea must combine an assigned
    pair -- two ideas by two other seats, spread over the pool (load first), then
    least alike (token Jaccard of title + mechanism). Honoured pairs are marked
    `assigned_pair`; an ignored pair is noted. Other round-2 ideas stay free.
  - `.inv_uncovered()`: needs/trade-offs no round-1 idea `addresses` are listed in
    the round-2 prompt as targets for the free-choice ideas.
  - `inv_swap_providers()`: in round 2 each seat takes the next differing seat's
    provider, model, key and fallbacks (`swap_providers = TRUE`); shown on the tab
    before the run, recorded as `run$seats[[k]]$provider_r2`, priced in the estimate.
  - Not done yet: a "did cross-pollination pay?" section in the report; merging
    the pool before round 2; checking round-1 prior art before round 2; more
    generations.
* **Manual combinations (2026-12-16).** After a run the user can select 2-4
  ideas in the table and have one seat combine them into one new idea
  (`inv_combine()`; job `inv_job_combine`). The seat is the user's choice or,
  left automatic, one that wrote none of the ideas, on another model if possible
  (`inv_pick_combiner()`); an optional direction goes into the prompt. The parents
  are the chosen ideas, so their authors are credited as in round 2. The new idea
  is checked: one judge call asks whether it is the same invention as an existing
  idea (`inv_check_new_idea()`) -- if so it is merged INTO that idea, never the
  other way, so the run's voted ideas stay as they were -- otherwise its prior art
  is checked alone (`inv_prior_art(ids = )`, which leaves the run's search
  statistics alone). It is **never voted on**: the vote compares every idea in
  one go, and points from a later, smaller vote would not be comparable. So a
  manual idea has no rank, score or votes; it is marked "manual, unranked" in the
  table, report and CSV, and the user shortlists it or not. A new run replaces
  every idea, manual ones included, so the tab asks before starting one. Cost: 1
  seat call + 1 judge call + (with search) 1 query call and 1 comparison.
* **Problem framed from the documents (2026-12-16).** With no problem typed and
  documents attached, the brief call (`build_inv_brief_messages`) first frames the
  problem: a 2-4 sentence statement of the need (not a solution), the problem the
  documents treat as most important, 1-3 exact quotes (checked with
  `quote_in_document`) and up to 4 other problems they raise. Same call, no extra
  cost. `inv$brief$framed` keeps statement, quotes (with `found`) and alternatives;
  the statement becomes `brief$problem` and fills the tab's problem box, where the
  user edits it. The report marks it "framed from the documents" or "..., then
  edited by the user" (text compared with the framed statement). A typed problem
  is never reframed; redrafting with the framed text unchanged keeps the marker.
  Card 2 offers "use this instead" for each alternative (fills the box; the user
  redrafts).
* **TRIZ: the 40 principles and the Ideal Final Result (2026-12-16).** Two methods
  join the six. `TRIZ_PRINCIPLES`: take a trade-off from the brief (already a
  contradiction, improve A / worsens B) and apply the 2-3 most fitting of the 40
  inventive principles (`INV_TRIZ_PRINCIPLES`, names with one-line reminders in
  our own words, sent only to a seat that has the method), citing them by number.
  `IFR`: state the Ideal Final Result, list the resources already present, work
  back to the nearest achievable idea. Ideas keep `principles` (integers 1-40,
  others dropped) and `ideal`; shown in the detail, report and CSV. The Engineer
  now has TRADEOFF (the separation principles) + TRIZ_PRINCIPLES, the
  Constraint-breaker RELAXATION + IFR (they had MORPHOLOGICAL and SUBTRACTION,
  which the Combiner, User advocate and Cost-and-scale seats still use). Shipped
  kinds carry weights for both; a profile without them gets 0.5. The service and
  policy kinds seat no Engineer, so they get the IFR but not the 40 principles.
  Not used: the contradiction matrix (risky to reproduce from memory), Su-Field,
  trends of evolution, ARIZ.
* **SIT, biomimicry, SCAMPER, strong inference (2026-12-16).** Four more methods
  (twelve in all). `SIT`: the four SIT templates other than subtraction
  (multiplication, division, task unification, attribute dependency) in the closed
  world; the idea names its `template` (from `INV_SIT_TEMPLATES` only).
  `BIOMIMICRY`: biologise the function, transfer an organism's strategy; records
  `bio_model`. `SCAMPER`: one operator per idea, `scamper` from `INV_SCAMPER_OPS`.
  `STRONG_INFERENCE` (Platt): rival hypotheses and the crucial experiment; records
  `rivals` and `crucial_experiment`. `INV_METHOD_FIELDS` adds each method's reply
  fields to the round-1 prompt of a seat that has it; `inv_method_notes()` shows
  them in the detail and report; the CSV has a column for each. Seats now:
  Analogist analogy + combination + biomimicry; User advocate SCAMPER + trade-off;
  Cost and scale subtraction + relaxation + SIT (Engineer and Constraint-breaker as
  above, Combiner unchanged). Two seats have three methods so that combination and
  constraint relaxation -- judged too useful to lose -- keep two seats each, as
  before; with fewer ideas than methods the round-1 prompt tells the seat to use
  its most promising ones. A kind's own seat methods may also number up to three.
  A kind can give a seat its own methods (`seats[].methods`, validated); the
  research-hypothesis kind gives strong inference to its Experimentalist and its
  Assumption challenger. Weights: strong inference 0 outside that kind;
  biomimicry 0 for services and policy (the Analogist is topped up instead).
* **Shuffle providers (2026-12-16).** By default seats take the ticked providers
  round-robin in list order. The button deals the same round-robin slots to the
  seats in a random order (`inv_shuffle_perm()`, applied by
  `inv_seat_plan(perm = )`): every provider keeps its number of seats, personas
  and methods stay with the seats, and a new deal always differs from the current
  one. It needs two or more providers, applies to the next run, resets on a new
  kind or with the "back to the default order" link, and is not saved with the
  session (the run record keeps each seat's provider). Round 2's swap works on any
  deal. A shuffle changes the model behind each persona, not the persona's angle;
  judging whether one deal beats another needs repeat runs, since round 1 runs at
  temperature 0.9.

Real runs (seats on deepseek-chat, mistral-medium-3.5, grok-4.5; judge deepseek-chat):

| | Device: vaccine cold chain, off-grid clinics | Hypothesis: insulin vs meal size (from the attached paper) |
|---|---|---|
| Seats | 6 | 5 |
| Ideas / after merging | 30 / 18 | 22 / 15 |
| Time, cost (first run) | 6.4 min, $0.21 | 5.6 min, $0.16 |
| Prior art (after the fixes) | 7 close, 9 no close match, 2 search failed | 4 close, 11 no close match |
| Judge's knowledge | all 18 variants of known approaches | 14 variants, 1 not known to the judge |

Most of the cost is grok-4.5 (about 70% in the device run). Semantic Scholar
answered 429 on every run without a key, so searches were Crossref-only; a free
Semantic Scholar key (Settings) or an OpenAlex key would widen them. The honest
reading of these runs: phase 1 produces varied, well-reasoned ideas and is
candid that most are variants of known approaches -- deciding which variants
are non-obvious and workable is what phases 2 and 3 are for.
