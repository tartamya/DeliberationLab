# =============================================================================
# invention_engine.R -- the Invention Engine, phase 1
# (design: docs/Invention_Engine_Design.md)
# =============================================================================
#
# The Deliberation Lab narrows a question down to what is true. The Invention
# Engine first WIDENS out -- many candidate ideas from deliberately different
# seats, using structured methods -- and then narrows down: duplicates merged,
# each idea checked against the published literature, the seats vote (never
# for their own ideas), and the rules -- not the models -- build the shortlist.
#
# Everything specific to a kind of invention (device, process, hypothesis...)
# lives in a profile in config/invention_types.json; this code knows nothing
# about devices or drugs. Phase 1 stores its work in its own record (`inv`),
# separate from the claim engine's `cae`, so debates are untouched.
#
# Calls (all through llm_json): brief 1; per seat 2 (ideas, cross-pollination)
# + 1 vote; merge 1 (more when the ideas exceed the judge's window: see 4.); search queries 1 per 15 ideas; prior-art comparison 1 per
# idea. Searches (Crossref, Semantic Scholar, OpenAlex if keyed) are free and
# reuse the source-check machinery: cache, rate pacing, circuit breaker, budget.

# ---- vocabularies ----------------------------------------------------------------------

INV_METHODS <- list(
  TRADEOFF = list(label = "Trade-off resolution",
    how = paste("Pick one trade-off from the brief (improving A worsens B). Find a way to get A WITHOUT paying B:",
                "separate the conflicting requirements in time, in space, by scale (part versus whole) or by",
                "condition -- or change the working principle so the conflict disappears.")),
  ANALOGY = list(label = "Cross-domain analogy",
    how = paste("State the underlying FUNCTION the solution must perform in neutral words (e.g. 'move heat against",
                "a gradient', 'detect a rare event early'). Find fields far from this one -- biology, other",
                "industries, other sciences, nature -- that already perform that function well, and transfer",
                "their principle.")),
  MORPHOLOGICAL = list(label = "Morphological matrix",
    how = paste("Break a solution into 3-5 independent parts (e.g. energy source, mechanism, material, control,",
                "interaction). List several options for each. Build ideas from UNUSUAL combinations of options,",
                "not the conventional one.")),
  RELAXATION = list(label = "Constraint relaxation and inversion",
    how = paste("Take one constraint or assumption everyone accepts and drop or reverse it (what if it were free,",
                "instant, ten times larger, done by the user, done backwards?). Find what works in that world,",
                "then bring it back within the real constraints.")),
  COMBINATION = list(label = "Combination",
    how = paste("Take two existing solutions or technologies that each solve part of the problem and join them",
                "so that each covers the other's weakness.")),
  SUBTRACTION = list(label = "Subtraction",
    how = paste("Take the usual solution and remove a component everyone assumes is essential. Find how what",
                "remains can still do the job -- perhaps better.")),
  # TRIZ (Altshuller). TRADEOFF above carries TRIZ's separation principles; these
  # two add the 40 inventive principles and the Ideal Final Result.
  TRIZ_PRINCIPLES = list(label = "TRIZ inventive principles",
    how = paste("Pick one trade-off (a contradiction) from the brief: improving A worsens B. Work in three steps.",
                "(1) ABSTRACT it: restate the two conflicting properties in general, domain-free terms -- the words",
                "an engineer in ANY field would use. Do not reuse the brief's own wording, and do not copy the",
                "example that follows; it comes from a different field only to show the move. (In bridge design,",
                "'the span must carry more load' against 'the structure must not get heavier' -- neither phrase",
                "names a bridge.) Give the two properties in 'contradiction'.",
                "(2) Choose, from the 40 inventive principles below, the 2 or 3 that best attack the ABSTRACTED",
                "contradiction -- judge them against the general form, not the original wording, and do not settle",
                "for the principles that come to mind first. Name them by number in 'principles'.",
                "(3) Come back to this problem and apply those principles concretely -- for a non-physical invention,",
                "by analogy (segmenting a service, feedback in a policy, an intermediary in a process).",
                "The abstraction is the point: it is what lets a principle from a distant field reach this problem.")),
  IFR = list(label = "Ideal Final Result",
    how = paste("First state the Ideal Final Result: the needed function is delivered by the system ITSELF, with no",
                "added cost, no added complexity and no harm ('the window cleans itself'). List the resources",
                "already present that could do the work: materials, energy, time, space, information, the user,",
                "by-products, the surroundings. Then work back from the ideal to the nearest achievable invention that",
                "uses those resources. Give the ideal in 'ideal_final_result'.")),
  # Added 2026-12-16 with TRIZ: the rest of SIT (SUBTRACTION above is its fifth
  # template), biomimicry, SCAMPER, and Platt's strong inference for hypotheses.
  SIT = list(label = "Systematic Inventive Thinking",
    how = paste("Work in the CLOSED WORLD: use only components already in the product, process or service, or in its",
                "immediate surroundings. Apply one SIT template per idea: MULTIPLICATION (copy a component and change",
                "the copy so it does something new), DIVISION (split the product or a component and rearrange the",
                "parts in space or time), TASK_UNIFICATION (give an existing component an extra job, ideally one now",
                "done by something else), ATTRIBUTE_DEPENDENCY (make one attribute change with another where today",
                "they are independent, e.g. colour with temperature). Name the template in 'template'.")),
  BIOMIMICRY = list(label = "Biomimicry",
    how = paste("Biologise the question: restate the function as 'how does nature ...?' (e.g. 'how does nature stick",
                "to a surface without glue?'). Find one or two organisms or ecosystems that do it well, state their",
                "strategy and the mechanism behind it, then translate that strategy into a design principle for",
                "this problem. Name the organism and strategy in 'biological_model'.")),
  SCAMPER = list(label = "SCAMPER",
    how = paste("Take the usual solution, or the closest existing one, and apply ONE SCAMPER operator per idea:",
                "SUBSTITUTE (a part, material, actor or step), COMBINE (with another function or offer), ADAPT",
                "(borrow from a similar context), MODIFY (magnify, minify or reshape), PUT_TO_OTHER_USE, ELIMINATE,",
                "REVERSE (or rearrange). Name the operator in 'scamper'.")),
  STRONG_INFERENCE = list(label = "Strong inference",
    how = paste("Strong inference (Platt): for the question in the brief, set out your hypothesis AND the two or",
                "three strongest rival hypotheses that could explain the same observations. Then design the crucial",
                "experiment whose outcome would rule out one or more of them, with the result each hypothesis",
                "predicts. Give the rivals in 'rival_hypotheses' and the experiment in 'crucial_experiment'.")))

INV_SIT_TEMPLATES <- c("MULTIPLICATION", "DIVISION", "TASK_UNIFICATION", "ATTRIBUTE_DEPENDENCY")
INV_SCAMPER_OPS <- c("SUBSTITUTE", "COMBINE", "ADAPT", "MODIFY", "PUT_TO_OTHER_USE", "ELIMINATE", "REVERSE")

# What each method asks an idea to record, as it appears in the reply schema.
INV_METHOD_FIELDS <- list(
  TRIZ_PRINCIPLES  = paste('"contradiction": { "improving": string, "worsens": string } (the ABSTRACTED,',
                           'domain-free properties), "principles": [principle numbers] -- both for TRIZ_PRINCIPLES ideas'),
  IFR              = '"ideal_final_result": string (for IFR ideas)',
  SIT              = paste0('"template": "', paste(INV_SIT_TEMPLATES, collapse = "|"), '" (for SIT ideas)'),
  BIOMIMICRY       = '"biological_model": string (organism and strategy, for BIOMIMICRY ideas)',
  SCAMPER          = paste0('"scamper": "', paste(INV_SCAMPER_OPS, collapse = "|"), '" (for SCAMPER ideas)'),
  STRONG_INFERENCE = '"rival_hypotheses": [string], "crucial_experiment": string (for STRONG_INFERENCE ideas)')

#' The 40 TRIZ inventive principles (Altshuller), each with a one-line reminder
#' in our own words. Ideas made with TRIZ_PRINCIPLES cite them by number.
INV_TRIZ_PRINCIPLES <- c(
  "Segmentation -- divide into independent or easily separated parts",
  "Taking out -- separate the troublesome part or property, or keep only the needed one",
  "Local quality -- let each part have the structure or conditions that suit its own job",
  "Asymmetry -- replace a symmetrical form or arrangement with an asymmetrical one",
  "Merging -- bring identical or related objects or operations together in space or time",
  "Universality -- let one part perform several functions",
  "Nested doll -- place one object inside another, or pass one through a cavity in another",
  "Anti-weight -- offset a weight or load with lift, buoyancy or other forces",
  "Preliminary anti-action -- apply a counter-action in advance to cancel a harmful effect",
  "Preliminary action -- carry out the required change, fully or partly, in advance",
  "Beforehand cushioning -- prepare emergency measures in advance for what may fail",
  "Equipotentiality -- change the conditions so the object need not be raised, lowered or pushed",
  "The other way round -- invert the action; make the moving part fixed and the fixed part move",
  "Spheroidality -- use curves, rollers, spheres and rotary motion instead of straight lines",
  "Dynamics -- let characteristics change to be optimal at each stage; make rigid things movable",
  "Partial or excessive action -- if exactly 100% is hard, do a little less or a little more",
  "Another dimension -- move into two or three dimensions, use layers, tilt, or use the other side",
  "Mechanical vibration -- use oscillation, higher frequency or resonance",
  "Periodic action -- replace continuous action with pulses; use the pauses for something else",
  "Continuity of useful action -- keep every part working usefully all the time; remove idle runs",
  "Skipping -- carry out harmful or hazardous stages very quickly",
  "Blessing in disguise -- turn a harmful factor or by-product into a benefit",
  "Feedback -- introduce feedback, or change the existing feedback",
  "Intermediary -- use an intermediate carrier, object or process",
  "Self-service -- let the object serve, maintain or repair itself; use waste resources",
  "Copying -- use a cheap copy, image or model instead of the fragile or costly original",
  "Cheap short-living objects -- replace a costly durable object with cheap disposable ones",
  "Mechanics substitution -- replace a mechanical means with an optical, acoustic, thermal, electric or magnetic field",
  "Pneumatics and hydraulics -- use gas or liquid parts instead of solid ones",
  "Flexible shells and thin films -- use flexible membranes or thin films",
  "Porous materials -- make the object porous, or add porous elements",
  "Colour changes -- change colour or transparency to reveal or hide a state",
  "Homogeneity -- make interacting objects of the same material",
  "Discarding and recovering -- let parts that have done their job go away, or restore them in use",
  "Parameter changes -- change physical state, concentration, flexibility or temperature",
  "Phase transitions -- use the effects of phase changes (volume change, heat absorbed or released)",
  "Thermal expansion -- use the expansion or contraction of materials with heat",
  "Strong oxidants -- use more reactive agents or an enriched atmosphere",
  "Inert atmosphere -- replace the normal environment with an inert one",
  "Composite materials -- replace a uniform material with a composite")
inv_triz_label <- function(k) paste0(k, " ", sub(" -- .*$", "", INV_TRIZ_PRINCIPLES[k]))
#' What an idea's method made it record, as labelled lines for the detail panel
#' and the report (empty fields left out). @return named character vector
inv_method_notes <- function(i) {
  cd <- i$contradiction %||% list(improving = "", worsens = "")
  v <- c("Contradiction (abstracted)" = if (nzchar(cd$improving %||% ""))
           paste0(cd$improving, if (nzchar(cd$worsens %||% "")) paste0("  versus  ", cd$worsens) else "") else "",
         "TRIZ principles" = paste(vapply(i$principles %||% integer(0), inv_triz_label, ""), collapse = "; "),
         "Ideal final result" = i$ideal %||% "",
         "SIT template" = inv_method_text(i$template %||% ""),
         "SCAMPER" = inv_method_text(i$scamper %||% ""),
         "Biological model" = i$bio_model %||% "",
         "Rival hypotheses" = paste(i$rivals %||% character(0), collapse = "; "),
         "Crucial experiment" = i$crucial_experiment %||% "")
  v[nzchar(v)]
}
#' A method code or label for display in lower case -- "TRIZ" kept as written.
inv_method_text <- function(m) {
  x <- gsub("^ifr$", "ideal final result", tolower(gsub("_", " ", m)))
  x <- gsub("\\btriz\\b", "TRIZ", x); x <- gsub("^sit$", "SIT", x); gsub("^scamper$", "SCAMPER", x)
}

# Each seat's default methods (two or three). A kind may set a seat's own methods
# in its profile (seats: [{ "seat", "label", "methods" }]) -- the
# research-hypothesis kind does, to give strong inference to its Experimentalist
# and its Assumption challenger. History, 2026-12-16: the Engineer took TRIZ's
# contradiction tools (it had the morphological matrix, which the Combiner keeps),
# the Constraint-breaker the Ideal Final Result (it had subtraction, which the
# User advocate gave up for SCAMPER). The Analogist added biomimicry and Cost and
# scale SIT, as third methods, so that combination and constraint relaxation --
# too useful to lose -- stay on two seats each, as before.
INV_SEATS <- list(
  ANALOGIST = list(label = "Analogist", methods = c("ANALOGY", "COMBINATION", "BIOMIMICRY"),
    persona = "You find solutions that other fields, other industries and nature already use for the same underlying function."),
  COMBINER = list(label = "Combiner", methods = c("COMBINATION", "MORPHOLOGICAL"),
    persona = "You know a great many existing technologies and methods, and you join existing pieces in new ways."),
  BREAKER = list(label = "Constraint-breaker", methods = c("RELAXATION", "IFR"),
    persona = "You question every assumption and constraint, and ask what would work if the opposite were true."),
  ENGINEER = list(label = "Engineer", methods = c("TRADEOFF", "TRIZ_PRINCIPLES"),
    persona = "You think about how things actually work and get made, and you resolve conflicts between requirements."),
  USER = list(label = "User advocate", methods = c("SCAMPER", "TRADEOFF"),
    persona = "You think from the point of view of the people who will use or be affected by the invention: their real circumstances and unmet needs."),
  ECONOMIST = list(label = "Cost and scale", methods = c("SUBTRACTION", "RELAXATION", "SIT"),
    persona = "You think about cost, scale, supply and adoption, and look for the version that can be made or run cheaply at scale."))

INV_OPP_KINDS <- c("NEED", "TRADEOFF", "FAILED_ATTEMPT", "LIMIT")
INV_RELATIONS <- c("DISCLOSES_ALL", "CLOSE", "RELATED")
INV_VERDICTS  <- c("ANTICIPATED", "CLOSE", "NO_CLOSE_MATCH", "NOT_SEARCHED", "SEARCH_FAILED", "UNKNOWN")
# The judge's own knowledge, asked separately from the records (first real run,
# 2026-12-14: with Semantic Scholar rate-limited, Crossref alone found only loose
# matches for a solar freezer charging phase-change packs -- a well-known kind of
# vaccine fridge). Unverified, so it can never make an idea ANTICIPATED; it caps
# the idea's novelty score and is shown beside the verdict.
INV_KNOWN <- c("ESTABLISHED", "VARIANT_OF_KNOWN", "NOT_KNOWN_TO_JUDGE")
INV_KNOWN_CAP <- c(ESTABLISHED = 0.1, VARIANT_OF_KNOWN = 0.35, NOT_KNOWN_TO_JUDGE = 1)
# How much an idea's prior-art verdict counts towards the shortlist. An
# anticipated idea is never shortlisted; an idea we could not check is neither
# rewarded nor punished.
INV_NOVELTY_SCORE <- c(NO_CLOSE_MATCH = 1, CLOSE = 0.5, NOT_SEARCHED = 0.5, SEARCH_FAILED = 0.5, UNKNOWN = 0.5, ANTICIPATED = 0)
INV_MAX_TOKENS <- 6000L
INV_PRIOR_RECORDS <- 8L       # literature records compared with each idea
INV_PRIOR_QUERIES <- 3L
INV_PRIOR_SECS <- 300         # time budget for all literature searches of a run
INV_VOTE_TOP <- 5L
INV_QUERY_BATCH <- 15L
INV_COMBINE_MAX <- 4L         # ideas the user may combine by hand at once
INV_ARXIV_SECS <- 4           # extra search time per idea when arXiv is searched (one request every 3 s)

# A field of a parsed reply element that may be an object or a bare string.
.inv_get <- function(x, k) if (is.list(x)) x[[k]] else NULL

# ---- profiles ------------------------------------------------------------------------------

inv_types <- function(cfg) cfg$invention_types %||% list()
inv_type_names <- function(cfg) vapply(inv_types(cfg), function(t) t$name %||% "", "")
inv_profile <- function(cfg, name) {
  p <- cfg_find(inv_types(cfg), name)
  if (is.null(p)) NULL else inv_validate_profile(p)$profile
}

#' Check a profile and fill what is missing, so a hand-edited or AI-drafted
#' profile cannot break a run. @return list(ok, profile, problems)
inv_validate_profile <- function(p) {
  probs <- character(0)
  s <- function(x) .cae_str(x)
  p <- if (is.list(p)) p else list()
  p$name <- s(p$name); if (!nzchar(p$name)) { probs <- c(probs, "no name"); p$name <- "Custom invention" }
  p$description <- s(p$description)
  bf <- Filter(function(f) nzchar(s(f$name)) && nzchar(s(f$label)),
               lapply(p$brief_fields %||% list(), function(f) list(
                 name = gsub("[^a-z0-9_]", "_", tolower(s(f$name))), label = s(f$label), hint = s(f$hint))))
  bf <- bf[!duplicated(vapply(bf, `[[`, "", "name"))]
  if (!length(bf)) {
    probs <- c(probs, "no brief fields; generic ones used")
    bf <- list(list(name = "goal", label = "What it must achieve", hint = ""),
               list(name = "constraints", label = "Constraints", hint = ""),
               list(name = "success", label = "How success is measured", hint = ""),
               list(name = "current", label = "What exists today and why it falls short", hint = ""))
  }
  p$brief_fields <- bf
  ie <- p$idea_extra %||% list()
  p$idea_extra <- list(name = gsub("[^a-z0-9_]", "_", tolower(s(ie$name) %||% "")), label = s(ie$label), hint = s(ie$hint))
  if (!nzchar(p$idea_extra$name) || !nzchar(p$idea_extra$label))
    p$idea_extra <- list(name = "details", label = "Key details", hint = "The main parts or steps and how they work together")
  w <- p$method_weights %||% list()
  w <- vapply(names(INV_METHODS), function(m) { v <- suppressWarnings(as.numeric(w[[m]] %||% 0.5)); if (is.na(v)) 0.5 else max(0, min(1, v)) }, numeric(1))
  if (all(w == 0)) { probs <- c(probs, "all method weights were zero"); w[] <- 0.5 }
  p$method_weights <- as.list(w)
  seats <- Filter(function(x) x$seat %in% names(INV_SEATS),
                  lapply(p$seats %||% list(), function(x) {
                    o <- list(seat = toupper(s(if (is.list(x)) x$seat else x)), label = s(if (is.list(x)) x$label else ""))
                    # a seat's own methods for this kind: known ones only, at most three
                    m <- if (is.list(x)) unique(intersect(toupper(.cae_chr(x$methods)), names(INV_METHODS))) else character(0)
                    if (length(m)) o$methods <- head(m, 3)
                    o }))
  seats <- seats[!duplicated(vapply(seats, `[[`, "", "seat"))]
  if (length(seats) < 2) { if (length(p$seats)) probs <- c(probs, "fewer than two valid seats; all seats used")
                           seats <- lapply(names(INV_SEATS), function(k) list(seat = k, label = "")) }
  p$seats <- seats
  p$prior_art_note <- s(p$prior_art_note)
  # Search arXiv for prior art too? Technical kinds yes; a profile that does
  # not say (an older or hand-made one) no.
  p$arxiv <- isTRUE(as.logical(unlist(p$arxiv)[1]))
  p$claim_types <- .cae_chr(p$claim_types)
  p$feasibility_dimensions <- .cae_chr(p$feasibility_dimensions)
  p$report_template <- s(p$report_template) %||% ""
  if (!nzchar(p$report_template)) p$report_template <- "concept_note"
  list(ok = !length(probs), profile = p, problems = probs)
}

#' Add (or replace, by name) a profile in config/invention_types.json.
inv_save_profile <- function(config_dir, profile) {
  path <- file.path(config_dir, "invention_types.json")
  obj <- if (file.exists(path)) jsonlite::fromJSON(readLines(path, warn = FALSE, encoding = "UTF-8"), simplifyVector = FALSE)
         else list(invention_types = list())
  keep <- Filter(function(t) !identical(t$name, profile$name), obj$invention_types %||% list())
  obj$invention_types <- c(keep, list(profile))
  writeLines(enc2utf8(as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, null = "null"))), path, useBytes = TRUE)
  invisible(path)
}

# ---- the record ------------------------------------------------------------------------------

inv_new <- function(type, profile) {
  list(version = 1L, type = type, profile = profile, brief = NULL, ideas = list(), counters = list(),
       usage = list(), notes = character(0), created_at = Sys.time(), run = NULL)
}
inv_present <- function(inv) is.list(inv) && identical(inv$version, 1L)
inv_active <- function(inv) Filter(function(i) is.null(i$merged_into), inv$ideas %||% list())

# One model call. `who` = list(provider, key, model, fallbacks). Usage is
# recorded on the record by the caller with .inv_use.
.inv_llm <- function(cfg, who, msgs, temperature = 0.2, max_tokens = INV_MAX_TOKENS) {
  # Label the strict ledger's rows (R/usage_ledger.R) by the task that heads the
  # prompt, and the seat making the call; a background job writes them at once.
  if (exists("usage_note", mode = "function")) {
    task <- sub("^([A-Z -]+)\\..*$", "\\1", substr(msgs[[1]]$content %||% "", 1, 40))
    usage_note(INV_LEDGER_TYPES[[task]] %||% "invention", who$label %||% NULL)
  }
  llm_json(cfg, who$provider, msgs, who$key, max_tokens = max_tokens, temperature = temperature,
           use_cache = FALSE, fallbacks = who$fallbacks %||% list(), model = who$model)
}
INV_LEDGER_TYPES <- list(`INVENTION BRIEF` = "invention brief", `GENERATE IDEAS` = "invention ideas",
  `CROSS-POLLINATE` = "invention cross-pollination", `DUPLICATE IDEAS` = "invention merge",
  `SEARCH QUERIES` = "invention queries", `PRIOR ART COMPARISON` = "invention prior art", VOTE = "invention votes",
  `COMBINE IDEAS` = "invention manual combination", `SAME IDEA CHECK` = "invention same-idea check",
  `INVENTION PROFILE` = "invention profile", `PROBLEM FIT` = "invention problem fit")
.inv_use <- function(inv, r, type, who) {
  inv$usage[[length(inv$usage) + 1]] <- list(call_type = type, round = NA, provider = r$provider %||% who$provider,
                                             model = r$model, usage = r$usage, cached = isTRUE(r$cached))
  inv
}
.inv_fail <- function(r) substr(r$error %||% "no parseable reply", 1, 160)

# ---- 1. the brief ------------------------------------------------------------------------------

#' Draft the brief from a typed problem and/or documents. Quotes taken from the
#' documents are checked to be there.
inv_draft_brief <- function(inv, cfg, judge, problem = "", docs = list(), language = "") {
  doc_text <- paste(vapply(docs, function(d) paste0("### ", d$name, "\n", d$text), ""), collapse = "\n\n")
  ex <- if (nzchar(doc_text)) prepare_document_excerpt(doc_text) else list(text = "", truncated = FALSE)
  r <- .inv_llm(cfg, judge, build_inv_brief_messages(inv$profile, problem, ex$text, isTRUE(ex$truncated), language))
  inv <- .inv_use(inv, r, "invention brief", judge)
  if (!isTRUE(r$ok) || is.null(r$parsed)) { inv$notes <- c(inv$notes, paste0("Drafting the brief failed (", .inv_fail(r), ").")); return(inv) }
  p <- r$parsed
  fields <- stats::setNames(lapply(inv$profile$brief_fields, function(f) .cae_str(p$fields[[f$name]])),
                            vapply(inv$profile$brief_fields, `[[`, "", "name"))
  opps <- Filter(Negate(is.null), lapply(p$opportunities %||% list(), function(o) {
    if (!is.list(o)) return(NULL)
    kind <- .cae_vocab(o$kind, INV_OPP_KINDS, "NEED"); txt <- .cae_str(o$text)
    if (!nzchar(txt)) return(NULL)
    q <- .cae_str(o$quote)
    trim <- function(x) sub("[.;,: ]+$", "", .cae_str(x))       # "improving A. conflicts with B." reads badly
    list(kind = kind, text = txt, improve = trim(o$improve), worsens = trim(o$worsens), quote = q,
         quote_found = if (nzchar(q) && nzchar(doc_text)) quote_in_document(q, doc_text) else NA,
         source = if (nzchar(q)) "document" else "problem", include = TRUE)
  }))
  for (k in seq_along(opps)) opps[[k]]$id <- paste0("OPP-", k)
  # No problem typed: the judge framed one from the documents (see the prompt).
  # It becomes the brief's problem, marked as framed, with its quotes checked.
  framed <- NULL
  if (!nzchar(trimws(problem %||% "")) && nzchar(doc_text)) {
    pr <- p$problem
    st <- if (is.character(pr)) .cae_str(pr) else .cae_str(.inv_get(pr, "statement"))
    if (nzchar(st)) {
      qs <- .cae_chr(.inv_get(pr, "quotes")); qs <- head(qs[nzchar(qs)], 3)
      alt <- .cae_chr(.inv_get(pr, "other_problems")); alt <- head(alt[nzchar(alt)], 4)
      framed <- list(statement = st, quotes = lapply(qs, function(q) list(text = q, found = quote_in_document(q, doc_text))),
                     other_problems = alt)
      problem <- st
    } else inv$notes <- c(inv$notes, "No problem statement could be framed from the documents; write the problem yourself.")
  }
  inv$brief <- list(problem = problem, framed = framed, fields = fields, opportunities = opps,
                    docs = vapply(docs, `[[`, "", "name"), drafted_by = paste0(r$provider %||% judge$provider, " / ", r$model %||% "?"))
  inv
}

#' Apply the user's edits: field texts, which opportunities to keep, and extra
#' lines (a line with " / " is a trade-off: "improve X / without worsening Y").
inv_set_brief <- function(inv, fields = NULL, include = NULL, extra = "") {
  b <- inv$brief %||% list(problem = "", fields = list(), opportunities = list(), docs = character(0))
  if (!is.null(fields)) for (n in names(fields)) b$fields[[n]] <- .cae_str(fields[[n]])
  if (!is.null(include)) for (k in seq_along(b$opportunities)) b$opportunities[[k]]$include <- b$opportunities[[k]]$id %in% include
  b$opportunities <- Filter(function(o) !identical(o$source, "user"), b$opportunities)   # user lines are re-read each time
  lines <- trimws(strsplit(extra %||% "", "\n")[[1]]); lines <- lines[nzchar(lines)]
  n0 <- length(b$opportunities)
  for (k in seq_along(lines)) {
    parts <- trimws(strsplit(lines[k], " / ", fixed = TRUE)[[1]])
    tr <- length(parts) >= 2
    b$opportunities[[n0 + k]] <- list(id = paste0("OPP-U", k), kind = if (tr) "TRADEOFF" else "NEED", text = lines[k],
                                      improve = if (tr) parts[1] else "", worsens = if (tr) paste(parts[-1], collapse = " / ") else "",
                                      quote = "", quote_found = NA, source = "user", include = TRUE)
  }
  b$extra <- extra %||% ""
  inv$brief <- b
  inv
}
inv_brief_ready <- function(inv) !is.null(inv$brief) &&
  (any(nzchar(unlist(inv$brief$fields %||% list()))) || nzchar(.cae_str(inv$brief$problem)))
.inv_opps <- function(inv) Filter(function(o) isTRUE(o$include), inv$brief$opportunities %||% list())

# The brief as the models see it.
inv_brief_text <- function(inv) {
  b <- inv$brief; p <- inv$profile
  f <- vapply(p$brief_fields, function(x) { v <- .cae_str(b$fields[[x$name]]); if (nzchar(v)) paste0("- ", x$label, ": ", v) else "" }, "")
  o <- vapply(.inv_opps(inv), function(x) paste0("[", x$id, "] ", x$kind, ": ",
    if (identical(x$kind, "TRADEOFF") && nzchar(x$improve)) paste0("improving ", x$improve, " conflicts with ", x$worsens, " -- ") else "", x$text), "")
  paste0("KIND OF INVENTION: ", p$name, if (nzchar(p$description)) paste0(" (", p$description, ")"), "\n",
         if (nzchar(.cae_str(b$problem))) paste0("PROBLEM: ", b$problem, "\n"),
         if (any(nzchar(f))) paste0("BRIEF:\n", paste(f[nzchar(f)], collapse = "\n"), "\n"),
         if (length(o)) paste0("NEEDS, TRADE-OFFS AND LIMITS (refer to them by id):\n", paste(o, collapse = "\n"), "\n"))
}

# ---- 2. seats --------------------------------------------------------------------------------------

#' Who generates: the profile's seats, spread round-robin over the chosen
#' providers (different models give more different ideas).
#' @param providers character provider ids; models: named list provider -> model
#' @param perm a shuffle from inv_shuffle_perm(): the round-robin provider slots
#'   are dealt to the seats in this order. Ignored unless it fits the seats.
inv_seat_plan <- function(profile, providers, models = list(), perm = NULL) {
  if (!length(providers)) return(list())
  w <- unlist(profile$method_weights)
  slots <- .inv_slots(length(profile$seats), providers, perm)
  lapply(seq_along(profile$seats), function(i) {
    s <- profile$seats[[i]]; base <- INV_SEATS[[s$seat]]
    own <- s$methods %||% base$methods                         # the kind's choice for this seat, else the default
    m <- own[!is.na(w[own]) & w[own] > 0]
    if (length(m) < 2) m <- unique(c(m, names(sort(w[w > 0], decreasing = TRUE))))[1:min(2, sum(w > 0))]
    prov <- slots[i]
    list(seat = s$seat, label = if (nzchar(s$label %||% "")) s$label else base$label, persona = base$persona,
         methods = m, provider = prov, model = models[[prov]] %||% NULL)
  })
}

# Each seat's provider: round-robin over the providers, then -- if a valid
# shuffle is given -- the same slots dealt in that order, so every provider
# keeps as many seats as before.
.inv_valid_perm <- function(perm, n) length(perm) == n && n > 0 && setequal(perm, seq_len(n)) && !anyDuplicated(perm)
.inv_slots <- function(n, providers, perm = NULL) {
  slots <- providers[(seq_len(n) - 1) %% length(providers) + 1]
  if (.inv_valid_perm(perm, n)) slots[perm] else slots
}

#' A new shuffle of the seats' providers: the same providers, each with as
#' many seats as before, but on different seats than `current`. Personas and
#' methods stay with the seats; only the model behind each one changes.
#' @return an integer permutation for inv_seat_plan(perm = ), or NULL when
#'   there is nothing to shuffle (fewer than two providers or seats).
inv_shuffle_perm <- function(n, providers, current = NULL, tries = 100) {
  if (n < 2 || length(unique(providers)) < 2) return(NULL)
  cur <- .inv_slots(n, providers, current)
  base <- .inv_slots(n, providers)
  for (k in seq_len(tries)) { p <- sample.int(n); if (!identical(base[p], cur)) return(p) }
  NULL
}

# ---- 3. generation ------------------------------------------------------------------------------------

.inv_idea <- function(x, seat, r, round, methods, opp_ids, parents_ok = character(0), extra_name = "details") {
  title <- .cae_str(x$title); mech <- .cae_str(x$mechanism)
  if (!nzchar(title) || !nzchar(mech)) return(NULL)
  # round 2 is cross-pollination by definition; round 1 must name one of the seat's methods
  meth <- if (round == 2) "CROSS_POLLINATION" else { m <- .cae_vocab(x$method, names(INV_METHODS)); if (is.na(m) || !m %in% methods) methods[1] else m }
  # TRIZ: principles cited by number (only 1-40 kept, in order, once each) and an
  # Ideal Final Result. Recorded whenever given, whatever the method.
  pr <- suppressWarnings(as.integer(sub("^\\D*(\\d+).*$", "\\1", .cae_chr(x$principles))))
  pr <- unique(pr[!is.na(pr) & pr >= 1 & pr <= length(INV_TRIZ_PRINCIPLES)])
  # SIT template and SCAMPER operator: from their fixed lists only (lenient on
  # case, spaces and hyphens); the rest are free text.
  pick <- function(v, set) { v <- gsub("[^A-Z]+", "_", toupper(.cae_str(v))); v <- gsub("^_|_$", "", v)
                             hit <- set[nzchar(v) & (startsWith(set, v) | startsWith(v, set))]; if (length(hit)) hit[1] else "" }
  list(title = substr(title, 1, 160), summary = .cae_str(x$summary), mechanism = mech,
       principles = pr, contradiction = .inv_contradiction(x$contradiction),
       ideal = .cae_str(x$ideal_final_result),
       template = pick(x$template, INV_SIT_TEMPLATES), scamper = pick(x$scamper, INV_SCAMPER_OPS),
       bio_model = .cae_str(x$biological_model), rivals = head(.cae_chr(x$rival_hypotheses), 5),
       crucial_experiment = .cae_str(x$crucial_experiment),
       novel_element = .cae_str(x$novel_element), extra = .cae_str(x[[extra_name]] %||% x$extra),
       addresses = intersect(.cae_chr(x$addresses), opp_ids), method = meth,
       parents = intersect(.cae_chr(x$parents), parents_ok), round = as.integer(round),
       seat = seat$seat, seat_label = seat$label, seats = seat$seat,
       provider = r$provider %||% seat$provider, model = r$model %||% "", merged_into = NULL, created_at = Sys.time())
}
#' The abstracted contradiction a TRIZ idea worked from: the two conflicting
#' properties in general terms. "" / "" when the seat gave none.
.inv_contradiction <- function(x) {
  if (is.null(x)) return(list(improving = "", worsens = ""))
  if (!is.list(x)) { t <- .cae_str(x)                      # given as one line: "more X without more Y"
    p <- trimws(strsplit(t, "\\bversus\\b|\\bvs\\b\\.?|\\bagainst\\b|\\bbut\\b| / ")[[1]])
    return(list(improving = p[1] %||% "", worsens = if (length(p) > 1) paste(p[-1], collapse = "; ") else "")) }
  list(improving = .cae_str(x$improving), worsens = .cae_str(x$worsens))
}
.inv_add_idea <- function(inv, idea) .cae_add(inv, "ideas", "IDEA", idea, "idea_id")

#' Round 1: each seat alone, with its own methods; no seat sees another's ideas.
inv_generate_round1 <- function(inv, cfg, seats, n = 3, language = "", progress = NULL) {
  opp_ids <- vapply(.inv_opps(inv), `[[`, "", "id"); bt <- inv_brief_text(inv)
  for (k in seq_along(seats)) {
    s <- seats[[k]]
    if (is.function(progress)) progress(sprintf("Ideas: %s (%s), seat %d of %d...", s$label, s$provider, k, length(seats)))
    r <- .inv_llm(cfg, s, build_inv_generate_messages(inv$profile, bt, s, n, language), temperature = 0.9)
    inv <- .inv_use(inv, r, "invention ideas", s)
    if (!isTRUE(r$ok) || is.null(r$parsed)) { inv$notes <- c(inv$notes, sprintf("%s (%s) produced no ideas (%s).", s$label, s$provider, .inv_fail(r))); next }
    got <- head(r$parsed$ideas %||% list(), n); kept <- 0L
    for (x in Filter(is.list, got)) {
      idea <- .inv_idea(x, s, r, 1L, s$methods, opp_ids, extra_name = inv$profile$idea_extra$name)
      if (!is.null(idea)) { inv <- .inv_add_idea(inv, idea); kept <- kept + 1L }
    }
    if (kept < length(got)) inv$notes <- c(inv$notes, sprintf("%s: %d of %d ideas lacked a title or a mechanism and were dropped.", s$label, length(got) - kept, length(got)))
    if (!length(got)) inv$notes <- c(inv$notes, sprintf("%s returned no ideas.", s$label))
  }
  inv
}

# ---- round-2 helpers --------------------------------------------------------------------------------

# How alike two ideas are, 0-1: word overlap of their titles and mechanisms.
.inv_idea_sim <- function(a, b) {
  ta <- unique(.title_tokens(paste(a$title, a$mechanism))); tb <- unique(.title_tokens(paste(b$title, b$mechanism)))
  if (!length(ta) || !length(tb)) return(0)
  length(intersect(ta, tb)) / length(union(ta, tb))
}

#' One pair of round-1 ideas per seat to combine. Left to choose freely, seats
#' in the first real runs (14-15 Dec) often reworded an idea already in the pool
#' (one run: 6 of 12 combinations merged back into round-1 ideas) and favoured
#' the same few. So each seat is assigned two ideas by two OTHER seats, chosen to
#' spread the pool (no idea assigned again until all have been) and, among
#' those, to be as unlike each other as possible -- distant combinations are
#' where new ideas come from. With only two seats, its own idea is paired with
#' the other seat's; with nothing usable, no pair.
#' @return list named by seat code: character(2) idea ids, or NULL
inv_assign_pairs <- function(pool, seats) {
  ids <- names(pool); out <- list()
  if (length(ids) < 2) return(out)
  used <- stats::setNames(integer(length(ids)), ids)
  pr <- Filter(function(p) !length(intersect(pool[[p[1]]]$seats, pool[[p[2]]]$seats)),   # two different authors
               utils::combn(ids, 2, simplify = FALSE))
  sim <- vapply(pr, function(p) .inv_idea_sim(pool[[p[1]]], pool[[p[2]]]), numeric(1))
  for (s in seats) {
    mine <- function(id) s$seat %in% pool[[id]]$seats
    ok <- vapply(pr, function(p) !mine(p[1]) && !mine(p[2]), logical(1))
    if (!any(ok)) ok <- vapply(pr, function(p) xor(mine(p[1]), mine(p[2])), logical(1))
    if (!any(ok)) { out[s$seat] <- list(NULL); next }
    cand <- which(ok)
    load <- vapply(pr[cand], function(p) sum(used[p]), numeric(1))
    best <- cand[order(load, sim[cand], vapply(pr[cand], paste, "", collapse = " "))[1]]
    out[[s$seat]] <- pr[[best]]
    used[pr[[best]]] <- used[pr[[best]]] + 1L
  }
  out
}

#' The brief's needs and trade-offs that none of `ideas` addresses.
.inv_uncovered <- function(inv, ideas) {
  covered <- unique(unlist(lapply(ideas, function(i) i$addresses)))
  Filter(function(o) !o$id %in% covered, .inv_opps(inv))
}

#' Round 2 on other models: each seat takes the provider -- with its model, key
#' and fallbacks -- of the next seat that sits on a different provider, so the
#' pool is reworked by a model other than the one that wrote the seat's own
#' ideas. Persona, label and methods stay. With one provider nothing changes.
inv_swap_providers <- function(seats) {
  n <- length(seats); if (n < 2) return(seats)
  lapply(seq_len(n), function(k) {
    s <- seats[[k]]
    for (j in c(seq_len(n)[-seq_len(k)], seq_len(k - 1))) {          # the seats after k, wrapping round
      o <- seats[[j]]
      if (!identical(o$provider, s$provider)) {
        s[c("provider", "model", "key", "fallbacks")] <- list(o$provider, o$model, o$key, o$fallbacks)
        break
      }
    }
    s
  })
}

#' Round 2: each seat sees everyone's round-1 ideas, its own marked as its own
#' (the call has no memory of round 1). Its first idea combines the pair
#' assigned to it; the rest are its free choice, built mostly on others' ideas
#' and aimed at needs no idea addresses yet. Seats run on swapped providers.
#' Parents are kept as lineage, and inv_vote() treats their authors as
#' contributors.
inv_generate_round2 <- function(inv, cfg, seats, n = 2, language = "", progress = NULL, swap_providers = TRUE) {
  pool <- Filter(function(i) i$round == 1L, inv_active(inv))
  if (n <= 0 || length(pool) < 2) return(inv)
  opp_ids <- vapply(.inv_opps(inv), `[[`, "", "id"); bt <- inv_brief_text(inv)
  pairs <- inv_assign_pairs(pool, seats)
  gaps <- .inv_uncovered(inv, pool)
  rseats <- if (isTRUE(swap_providers)) inv_swap_providers(seats) else seats
  for (k in seq_along(rseats)) {
    s <- rseats[[k]]
    if (is.function(progress)) progress(sprintf("Cross-pollination: %s on %s, seat %d of %d...", s$label, s$provider, k, length(rseats)))
    others <- Filter(function(i) !identical(i$seat, s$seat), pool)
    if (!length(others)) next
    pair <- pairs[[s$seat]]
    r <- .inv_llm(cfg, s, build_inv_crosspoll_messages(inv$profile, bt, s, pool, n, language, pair = pair, gaps = gaps),
                  temperature = 0.8)
    inv <- .inv_use(inv, r, "invention cross-pollination", s)
    if (!isTRUE(r$ok) || is.null(r$parsed)) { inv$notes <- c(inv$notes, sprintf("Cross-pollination by %s failed (%s).", s$label, .inv_fail(r))); next }
    got <- head(r$parsed$ideas %||% list(), n)
    if (length(Filter(function(x) is.list(x) && nzchar(.cae_str(x$title)) && nzchar(.cae_str(x$mechanism)), got)) < length(got))
      inv$notes <- c(inv$notes, sprintf("%s: some combined ideas lacked a title or a mechanism and were dropped.", s$label))
    honoured <- FALSE
    for (x in Filter(is.list, got)) {
      idea <- .inv_idea(x, s, r, 2L, s$methods, opp_ids, parents_ok = names(pool), extra_name = inv$profile$idea_extra$name)
      if (is.null(idea)) next
      if (length(pair) == 2 && all(pair %in% idea$parents)) { idea$assigned_pair <- TRUE; honoured <- TRUE }
      if (!length(idea$parents)) idea$note <- "Offered as a combination, but named no existing idea as a parent."
      else if (all(vapply(idea$parents, function(p) s$seat %in% pool[[p]]$seats, logical(1))))
        idea$note <- "Built only on this seat's own first-round ideas."
      inv <- .inv_add_idea(inv, idea)
    }
    if (length(pair) == 2 && !honoured)
      inv$notes <- c(inv$notes, sprintf("%s did not combine its assigned pair (%s and %s).", s$label, pair[1], pair[2]))
  }
  inv$round2 <- list(pairs = pairs, gaps = vapply(gaps, `[[`, "", "id"),
                     providers = stats::setNames(vapply(rseats, function(s) s$provider, ""), vapply(rseats, function(s) s$seat, "")))
  inv
}

# ---- 4. merging duplicates ------------------------------------------------------------------------------

# The judge names groups of ideas with essentially the same mechanism; the
# first of each group is kept and credited to every seat in the group.
#
# Batching (the user's request, 2026-12-24): when the ideas do not fit the
# judge's context window in one call, they are split into batches of half the
# room and every PAIR of batches is compared in its own call -- so two
# duplicates in different batches still meet. Adjacent pairs go first, so every
# batch is compared with itself early; past INV_MERGE_MAX_CALLS the ideas are
# shortened (mechanism to 200 characters) and, if that is still too many,
# the remaining pairs are skipped and noted.
#
# A reply cut off mid-JSON (after llm_chat's budget retry, the JSON repair and
# the fallbacks) is not wasted: every group whose id list is complete in it is
# used.
INV_MERGE_REPLY <- 2000L          # output room kept for the reply: a list of id groups
INV_MERGE_MAX_CALLS <- 15L        # most calls one merge may make
INV_MERGE_CTX_DEFAULT <- 128000   # a provider with no context_window in providers.json
INV_MERGE_SHORT_MECH <- 200L      # mechanism characters kept when the ideas are shortened

#' Input tokens of ideas one merge call can hold on this judge.
inv_merge_room <- function(cfg, judge) {
  prov <- provider_by_id(cfg, judge$provider %||% "")
  ctx <- suppressWarnings(as.numeric(prov$context_window %||% NA)); if (length(ctx) != 1 || is.na(ctx)) ctx <- INV_MERGE_CTX_DEFAULT
  m <- judge$model %||% meta_default_model(cfg, judge$provider %||% "")
  reply <- if (model_thinks(cfg, judge$provider %||% "", m)) 4L * INV_MERGE_REPLY else INV_MERGE_REPLY
  sys <- llm_count_tokens(build_inv_merge_messages(list())[[1]]$content)
  as.integer(max(500, ctx - reply - sys - 768 - 200))    # 768: llm_chat's headroom; 200: message framing
}

.inv_merge_short <- function(ideas) lapply(ideas, function(i) {
  i$mechanism <- substr(i$mechanism %||% "", 1, INV_MERGE_SHORT_MECH); i$novel_element <- ""; i })

# Split idea ids into batches of at most `half` tokens (an idea bigger than
# that gets a batch of its own).
.inv_merge_batches <- function(ideas, half) {
  tok <- vapply(ideas, function(i) llm_count_tokens(.inv_idea_line(i, full = TRUE)) + 1L, integer(1))
  out <- list(); cur <- character(0); n <- 0L
  for (id in names(ideas)) {
    if (length(cur) && n + tok[[id]] > half) { out[[length(out) + 1]] <- cur; cur <- character(0); n <- 0L }
    cur <- c(cur, id); n <- n + tok[[id]]
  }
  if (length(cur)) out[[length(out) + 1]] <- cur
  out
}

#' The calls a merge will make: a list of idea-id vectors, plus whether the
#' ideas were shortened and how many batch pairs were left out.
inv_merge_plan <- function(ideas, cfg, judge, max_calls = INV_MERGE_MAX_CALLS) {
  room <- inv_merge_room(cfg, judge)
  plan_for <- function(ideas) {
    tot <- sum(vapply(ideas, function(i) llm_count_tokens(.inv_idea_line(i, full = TRUE)) + 1L, integer(1)))
    if (tot <= room) return(list(calls = list(names(ideas)), batches = 1L, pairs = 1L))
    b <- .inv_merge_batches(ideas, room %/% 2L)
    if (length(b) == 1) return(list(calls = b, batches = 1L, pairs = 1L))
    pr <- utils::combn(length(b), 2)
    pr <- pr[, order(pr[2, ] - pr[1, ], pr[1, ]), drop = FALSE]          # adjacent pairs first
    list(calls = lapply(seq_len(ncol(pr)), function(k) c(b[[pr[1, k]]], b[[pr[2, k]]])), batches = length(b), pairs = ncol(pr))
  }
  p <- plan_for(ideas); short <- FALSE
  if (length(p$calls) > max_calls) { ideas <- .inv_merge_short(ideas); p <- plan_for(ideas); short <- TRUE }
  skipped <- max(0L, length(p$calls) - max_calls)
  list(calls = utils::head(p$calls, max_calls), ideas = ideas, short = short, skipped = skipped,
       batches = p$batches, pairs = p$pairs, room = room)
}

#' The groups whose id list is complete in a reply cut off mid-JSON.
inv_salvage_groups <- function(text) {
  t <- paste(text %||% "", collapse = "\n"); if (!nzchar(t)) return(list())
  m <- regmatches(t, gregexpr('"ids"\\s*:\\s*\\[[^]]*\\]', t, perl = TRUE))[[1]]
  lapply(m, function(x) { body <- sub('^"ids"', "", x)
    list(ids = gsub('"', "", regmatches(body, gregexpr('"[^"]+"', body))[[1]], fixed = TRUE)) })
}

inv_merge_duplicates <- function(inv, cfg, judge, language = "", progress = NULL) {
  act <- inv_active(inv)
  if (length(act) < 2) return(inv)
  plan <- inv_merge_plan(act, cfg, judge)
  n <- length(plan$calls)
  if (n > 1) inv$notes <- c(inv$notes, sprintf(
    "Merging duplicates: the %d ideas did not fit %s's context window in one call; %d batches were compared in pairs (%d call%s)%s.",
    length(act), judge$provider %||% "the judge", plan$batches, n, if (n == 1) "" else "s",
    if (plan$short) ", with each idea's mechanism shortened" else ""))
  if (plan$skipped) inv$notes <- c(inv$notes, sprintf(
    "Merging duplicates: %d of %d batch pairs were not compared (at most %d calls), so duplicates between them may remain.",
    plan$skipped, plan$pairs, INV_MERGE_MAX_CALLS))
  keeper <- function(id) { seen <- id
    while (!is.null(k <- inv$ideas[[id]]$merged_into) && !(k %in% seen)) { id <- k; seen <- c(seen, k) }
    id }
  for (k in seq_len(n)) {
    ids_k <- plan$calls[[k]]
    if (n > 1 && is.function(progress)) progress(sprintf("Merging duplicate ideas (comparison %d of %d)...", k, n))
    r <- .inv_llm(cfg, judge, build_inv_merge_messages(plan$ideas[ids_k], language))
    inv <- .inv_use(inv, r, "invention merge", judge)
    groups <- if (!is.null(r$parsed)) r$parsed$groups %||% list() else inv_salvage_groups(r$text)
    where <- if (n > 1) sprintf(" (comparison %d of %d)", k, n) else ""
    if (is.null(r$parsed)) {
      if (length(groups)) inv$notes <- c(inv$notes, sprintf("Merging duplicates%s: the reply was cut off; the %d complete group%s in it %s used.",
                                                            where, length(groups), if (length(groups) == 1) "" else "s", if (length(groups) == 1) "was" else "were"))
      else {
        inv$notes <- c(inv$notes, paste0("Merging duplicates", where, " failed (", .inv_fail(r), ")",
                                         if (n > 1) "; those ideas were not compared with each other." else "; all ideas kept."))
        next
      }
    }
    earlier <- names(inv$ideas)[vapply(inv$ideas, function(i) length(i$merged_from) > 0, NA)]   # keepers from earlier calls
    used <- character(0)
    for (g in groups) {
      ids <- unique(intersect(.cae_chr(if (is.list(g)) g$ids %||% g else g), ids_k))
      # An idea merged by an earlier call stands for its keeper (duplicates across
      # batches); within one reply, an idea already grouped is not regrouped.
      ids <- setdiff(unique(vapply(ids, function(i) if (i %in% used) i else keeper(i), "")), used)
      if (length(ids) < 2) next
      keep <- if (any(ids %in% earlier)) ids[ids %in% earlier][1] else ids[1]   # no chains of keepers
      used <- c(used, ids)
      for (d in setdiff(ids, keep)) {
        inv$ideas[[d]]$merged_into <- keep
        inv$ideas[[keep]]$seats <- unique(c(inv$ideas[[keep]]$seats, inv$ideas[[d]]$seats))
        for (c0 in inv$ideas[[d]]$merged_from) inv$ideas[[c0]]$merged_into <- keep   # d's own duplicates follow it
        inv$ideas[[keep]]$merged_from <- unique(c(inv$ideas[[keep]]$merged_from, d, inv$ideas[[d]]$merged_from))
        inv$ideas[[d]]$merged_from <- NULL
      }
    }
  }
  inv
}

# ---- 5. literature prior art ------------------------------------------------------------------------------

# Idea ids in search order: alternately from each round (1st of round 1, 1st of
# round 2, 2nd of round 1, ...), so a budget that runs out spreads its loss.
.inv_interleave_rounds <- function(ideas) {
  ids <- names(ideas)
  r <- vapply(ideas, function(i) as.integer(i$round %||% 1L), integer(1))
  pos <- stats::ave(seq_along(ids), r, FUN = seq_along)
  ids[order(pos, r)]
}

# Topic searches (the source checks match CITATIONS; prior art needs relevance).
cr_topic_search <- function(ctx, q, rows = 6) {
  res <- .src_get(ctx, "crossref", "https://api.crossref.org/works",
                  list(query = q, rows = rows, select = "DOI,title,author,issued,container-title,abstract,type"), search = TRUE)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  lapply(res$body$message$items %||% list(), .cr_record)
}
s2_topic_search <- function(ctx, q, limit = 6) {
  res <- .src_get(ctx, "s2", "https://api.semanticscholar.org/graph/v1/paper/search",
                  list(query = q, limit = limit, fields = "title,year,authors,venue,abstract,tldr,externalIds"), search = TRUE)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  lapply(res$body$data %||% list(), .s2_record)
}

#' Search every service with every query. @return list(records, ok_services, errors)
inv_search_literature <- function(ctx, queries, max_records = INV_PRIOR_RECORDS, arxiv = FALSE) {
  svc <- list(crossref = cr_topic_search, s2 = s2_topic_search,
              openalex = if (nzchar(ctx$keys$openalex %||% "")) function(ctx, q) oa_search(ctx, q) else NULL)
  svc <- Filter(Negate(is.null), svc)
  recs <- list(); ok <- character(0); errs <- character(0)
  for (q in queries) for (s in names(svc)) {
    x <- svc[[s]](ctx, q)
    if (.is_error(x)) { errs <- c(errs, paste0(s, ": ", x$error)); next }
    ok <- union(ok, s); recs <- c(recs, x %||% list())
  }
  # arXiv: the first (best) query only -- it allows one request every 3 seconds.
  if (isTRUE(arxiv) && isTRUE(ctx$arxiv) && length(queries)) {
    x <- arxiv_search(ctx, queries[1])
    if (.is_error(x)) errs <- c(errs, paste0("arxiv: ", x$error)) else { ok <- union(ok, "arxiv"); recs <- c(recs, x %||% list()) }
  }
  # Figures, peer reviews and dataset entries are not prior art (Crossref returns "Figure 8: ..." records).
  recs <- Filter(function(r) nzchar(r$title %||% "") && !(r$type %||% "") %in% c("component", "peer-review", "dataset", "reference-entry") &&
                   !grepl("^(figure|fig\\.|table|supplementary)\\s*[0-9a-z]*[:.]", tolower(r$title)), recs)
  recs <- .dedupe_recs(recs)
  has_text <- vapply(recs, function(r) nzchar(r$abstract %||% "") || nzchar(r$tldr %||% ""), logical(1))
  recs <- c(recs[has_text], recs[!has_text])
  list(records = head(recs, max_records), ok_services = ok, errors = unique(errs))
}

.inv_record_text <- function(r) paste(r$title %||% "", r$abstract %||% "", r$tldr %||% "")

#' Compare one idea with the records found. The model proposes how close each
#' record is; the rules decide the verdict: ANTICIPATED only when a record is
#' said to disclose every element AND the quote offered is in that record.
inv_judge_prior_art <- function(idea, recs, parsed) {
  closest <- Filter(Negate(is.null), lapply(parsed$closest %||% list(), function(cl) {
    if (!is.list(cl)) return(NULL)
    k <- suppressWarnings(as.integer(sub("^R", "", .cae_str(cl$ref))))
    if (is.na(k) || k < 1 || k > length(recs)) return(NULL)
    rel <- .cae_vocab(cl$relation, INV_RELATIONS, "RELATED"); q <- .cae_str(cl$quote)
    found <- nzchar(q) && method_quote_found(q, .inv_record_text(recs[[k]]))
    note <- NULL
    if (identical(rel, "DISCLOSES_ALL") && !found) { rel <- "CLOSE"; note <- "Said to disclose the whole idea, but without a quote found in the record; treated as close." }
    rr <- recs[[k]]
    list(ref = k, title = rr$title, year = rr$year %||% NA, venue = rr$venue %||% "", doi = rr$doi %||% "", source = rr$source,
         relation = rel, shared = .cae_str(cl$shared), difference = .cae_str(cl$difference),
         quote = if (found) q else "", claimed_quote = q, note = note)
  }))
  closest <- closest[!duplicated(vapply(closest, `[[`, 0L, "ref"))]
  rels <- vapply(closest, `[[`, "", "relation")
  verdict <- if ("DISCLOSES_ALL" %in% rels) "ANTICIPATED" else if ("CLOSE" %in% rels) "CLOSE" else "NO_CLOSE_MATCH"
  closest <- closest[order(match(rels, INV_RELATIONS))]
  kn <- parsed$known
  known <- list(status = .cae_vocab(.inv_get(kn, "status"), INV_KNOWN, "NOT_KNOWN_TO_JUDGE"),
                approach = .cae_str(.inv_get(kn, "approach")), note = .cae_str(.inv_get(kn, "note")))
  list(verdict = verdict, closest = closest, difference = .cae_str(parsed$difference_summary),
       novelty_note = .cae_str(parsed$novelty_note), known = known)
}

#' Prior art for every active idea: queries (batched), searches, comparison.
#' @param ids only these ideas (a manual combination checked after the run);
#'   NULL = every active idea. The run's search statistics are kept then.
inv_prior_art <- function(inv, cfg, judge, ctx = NULL, online = TRUE, language = "", progress = NULL, ids = NULL) {
  act <- inv_active(inv)
  if (!is.null(ids)) act <- act[intersect(ids, names(act))]
  if (!length(act)) return(inv)
  online <- isTRUE(online)
  if (online) ctx <- ctx %||% source_context(budget_secs = INV_PRIOR_SECS)
  # search queries, from mechanism and novel element rather than the title
  qs <- list()
  if (online) for (b in split(names(act), ceiling(seq_along(act) / INV_QUERY_BATCH))) {
    if (is.function(progress)) progress("Prior art: writing search queries...")
    r <- .inv_llm(cfg, judge, build_inv_query_messages(inv$profile, act[b]))
    inv <- .inv_use(inv, r, "invention queries", judge)
    if (isTRUE(r$ok)) for (x in r$parsed$queries %||% list()) {
      id <- .cae_str(.inv_get(x, "idea_id")); q <- substr(.cae_chr(.inv_get(x, "queries")), 1, 200)
      if (id %in% b && length(q)) qs[[id]] <- head(q[nzchar(q)], INV_PRIOR_QUERIES)
    }
  }
  # Every search first, every comparison after. The time budget is wall-clock,
  # so when each idea's comparison call ran between searches, slow judge models
  # used it up and every idea late in the list -- all the round-2 combinations,
  # in every real run of 14-15 Dec -- came back "search failed". The budget now
  # starts here (not with the run, and not before the query-writing calls) and
  # covers searching only. Ideas are searched alternately from each round, so if
  # it still runs out, the loss is shared instead of falling on the combinations.
  found <- list()
  if (online) {
    ctx$state$started <- Sys.time()
    ord <- .inv_interleave_rounds(act)
    use_arxiv <- isTRUE(inv$profile$arxiv) && isTRUE(ctx$arxiv)
    if (use_arxiv) ctx$budget_secs <- ctx$budget_secs + INV_ARXIV_SECS * length(ord)   # its slower pace, on top
    for (k in seq_along(ord)) {
      id <- ord[k]; idea <- act[[id]]
      q <- qs[[id]] %||% paste(idea$title, substr(idea$novel_element, 1, 80))
      if (is.function(progress)) progress(sprintf("Prior art: searching for idea %d of %d (%s)...", k, length(ord), id))
      found[[id]] <- list(queries = q, search = inv_search_literature(ctx, q, arxiv = use_arxiv))
    }
  }
  for (k in seq_along(act)) {
    id <- names(act)[k]; idea <- act[[id]]
    if (is.function(progress)) progress(sprintf("Prior art: comparing idea %d of %d (%s)...", k, length(act), id))
    s <- if (online) found[[id]]$search else list(records = list(), ok_services = character(0), errors = character(0))
    pa <- list(queries = if (online) found[[id]]$queries else character(0), searched = s$ok_services, errors = s$errors, n_records = length(s$records))
    # What the search alone says; the comparison may then find a record CLOSE or anticipating.
    # arXiv holds preprints only: on its own it can show an idea is known, never that it is not.
    general <- setdiff(s$ok_services, "arxiv")
    base <- if (!online) list(verdict = "NOT_SEARCHED", note = "Literature search was switched off for this run.")
            else if (!length(s$ok_services)) list(verdict = "SEARCH_FAILED",
              note = paste0("No literature service answered (", paste(head(s$errors, 2), collapse = "; "), "); novelty unknown."))
            else if (!length(general) && !length(s$records)) list(verdict = "SEARCH_FAILED",
              note = paste0("Only arXiv answered, which holds preprints only (", paste(head(s$errors, 2), collapse = "; "), "); novelty unknown."))
            else if (!length(s$records)) list(verdict = "NO_CLOSE_MATCH", note = paste0("Nothing found in ", paste(s$ok_services, collapse = ", "), "."))
            else list(verdict = NULL, note = if (length(s$errors)) paste0("Some searches failed: ", paste(head(s$errors, 2), collapse = "; ")) else "")
    # One call per idea either way: compare with the records, and ask the judge's own knowledge.
    r <- .inv_llm(cfg, judge, build_inv_compare_messages(inv$profile, idea, s$records, language))
    inv <- .inv_use(inv, r, "invention prior art", judge)
    if (!isTRUE(r$ok) || is.null(r$parsed)) {
      inv$ideas[[id]]$prior_art <- c(pa, list(verdict = base$verdict %||% "UNKNOWN", closest = list(),
        note = paste(c(if (nzchar(base$note %||% "")) base$note, paste0("The comparison failed (", .inv_fail(r), ").")), collapse = " ")))
      next
    }
    j <- inv_judge_prior_art(idea, s$records, r$parsed)
    if (!is.null(base$verdict)) j$verdict <- base$verdict          # no records: the search status stands
    else if (!length(general) && identical(j$verdict, "NO_CLOSE_MATCH")) {
      j$verdict <- "SEARCH_FAILED"
      base$note <- trimws(paste(base$note, "Only arXiv answered: nothing close among its preprints, but the other services failed, so novelty is unknown."))
    }
    inv$ideas[[id]]$prior_art <- c(pa, j, list(note = base$note))
  }
  if (online && is.null(ids)) inv$search_stats <- list(requests = ctx$state$requests, cached = ctx$state$cached, failed = ctx$state$failed, down = ctx$state$down)
  inv
}

# ---- 6. votes and the shortlist ------------------------------------------------------------------------

#' Every seat with a stake in an idea: its authors (including seats credited by
#' merging) and the authors of the ideas it builds on -- its own parents and
#' the parents of any duplicate merged into it. A combination is credited to
#' both sides, so neither can vote for it.
inv_contributors <- function(inv, idea) {
  ids <- c(idea$idea_id, idea$merged_from)
  parents <- unique(unlist(lapply(ids, function(k) inv$ideas[[k]]$parents)))
  unique(c(idea$seats, unlist(lapply(parents, function(p) inv$ideas[[p]]$seats))))
}

#' Each seat ranks its top ideas -- never one it authored or co-authored, and
#' never one built on its own ideas.
inv_vote <- function(inv, cfg, seats, top = INV_VOTE_TOP, language = "", progress = NULL) {
  act <- inv_active(inv)
  if (length(act) < 2) return(inv)
  bt <- inv_brief_text(inv)
  for (id in names(act)) inv$ideas[[id]]$votes <- list()
  for (k in seq_along(seats)) {
    s <- seats[[k]]
    mine <- names(Filter(function(i) s$seat %in% inv_contributors(inv, i), act))
    cand <- setdiff(names(act), mine)
    if (!length(cand)) next
    if (is.function(progress)) progress(sprintf("Votes: %s, seat %d of %d...", s$label, k, length(seats)))
    r <- .inv_llm(cfg, s, build_inv_vote_messages(inv$profile, bt, s, act[cand], min(top, length(cand)), language))
    inv <- .inv_use(inv, r, "invention votes", s)
    if (!isTRUE(r$ok) || is.null(r$parsed)) { inv$notes <- c(inv$notes, sprintf("%s's vote failed (%s).", s$label, .inv_fail(r))); next }
    rk <- r$parsed$ranking %||% list()
    rid <- vapply(rk, function(x) .cae_str(.inv_get(x, "idea_id") %||% x), "")
    ranked <- unique(intersect(rid, cand))
    reasons <- stats::setNames(vapply(rk, function(x) .cae_str(.inv_get(x, "reason")), ""), rid)
    ranked <- head(ranked, top)
    for (j in seq_along(ranked)) {
      v <- list(seat = s$seat, seat_label = s$label, points = top - j + 1L, reason = reasons[[ranked[j]]] %||% "")
      inv$ideas[[ranked[j]]]$votes[[length(inv$ideas[[ranked[j]]]$votes) + 1]] <- v
    }
  }
  inv
}

#' Score = 60% the seats' votes (relative to the best-voted idea) + 40% novelty:
#' the prior-art verdict, capped when the judge knows the idea as established
#' (0.1) or a variant of something known (0.35). Anticipated ideas are never
#' shortlisted.
inv_shortlist <- function(inv, n = 6) {
  act <- inv_active(inv)
  if (!length(act)) return(inv)
  pts <- vapply(act, function(i) sum(vapply(i$votes %||% list(), function(v) as.numeric(v$points), numeric(1))), numeric(1))
  nov <- vapply(act, function(i) min(INV_NOVELTY_SCORE[[i$prior_art$verdict %||% "UNKNOWN"]],
                                     INV_KNOWN_CAP[[i$prior_art$known$status %||% "NOT_KNOWN_TO_JUDGE"]]), numeric(1))
  score <- 0.6 * (if (max(pts) > 0) pts / max(pts) else 0) + 0.4 * nov
  ok <- vapply(act, function(i) !identical(i$prior_art$verdict, "ANTICIPATED"), logical(1))
  ord <- order(-score, -pts, names(act))
  for (k in seq_along(ord)) {
    id <- names(act)[ord[k]]
    inv$ideas[[id]]$vote_points <- pts[[id]]; inv$ideas[[id]]$score <- round(score[[id]], 3); inv$ideas[[id]]$rank <- k
    inv$ideas[[id]]$shortlisted <- FALSE
  }
  short <- head(names(act)[ord][ok[ord]], n)
  for (id in short) inv$ideas[[id]]$shortlisted <- TRUE
  inv
}
inv_toggle_shortlist <- function(inv, id) {
  if (!is.null(inv$ideas[[id]]) && is.null(inv$ideas[[id]]$merged_into))
    inv$ideas[[id]]$shortlisted <- !isTRUE(inv$ideas[[id]]$shortlisted)
  inv
}

# ---- 7. manual combinations (after a run) ----------------------------------------------------------------
# The user picks 2-4 ideas from the table; one seat combines them into one new
# idea, which is then checked like the run's ideas -- duplicates, prior art --
# but never voted on: the vote compared every idea in one go, and a late idea
# scored against it would not be comparable. So a manual combination stays
# UNRANKED (no rank, score or votes) and the user decides whether to shortlist
# it. A new run replaces the ideas, manual ones included (the tab asks first).

inv_manual <- function(inv) Filter(function(i) isTRUE(i$manual), inv$ideas %||% list())

#' The seat to combine, when the user leaves it to the program: one that wrote
#' none of the ideas, and failing that, one on a model that wrote none of them.
inv_pick_combiner <- function(seats, ideas) {
  if (!length(seats)) return(NULL)
  authors <- unique(unlist(lapply(ideas, function(i) i$seats)))
  provs <- unique(vapply(ideas, function(i) i$provider %||% "", ""))
  cost <- vapply(seats, function(s) 2 * (s$seat %in% authors) + (s$provider %in% provs), numeric(1))
  seats[[order(cost, seq_along(seats))[1]]]
}

#' One seat combines the chosen ideas into ONE new idea. Its parents are the
#' chosen ideas (the user's choice is the lineage), so inv_contributors() credits
#' their authors as for a round-2 combination.
#' @param ids 2-4 active idea ids; seat: a seat with provider, key, fallbacks
#' @param direction the user's optional instruction ("use A's sensor with B's pricing")
inv_combine <- function(inv, cfg, seat, ids, direction = "", language = "") {
  ids <- unique(ids %||% character(0)); act <- inv_active(inv)
  bad <- setdiff(ids, names(act))
  if (length(bad)) { inv$notes <- c(inv$notes, paste0("Manual combination: not an active idea (merged or unknown): ", paste(bad, collapse = ", "), ".")); return(inv) }
  if (length(ids) < 2 || length(ids) > INV_COMBINE_MAX) {
    inv$notes <- c(inv$notes, sprintf("Manual combination needs 2 to %d ideas (%d chosen).", INV_COMBINE_MAX, length(ids))); return(inv) }
  if (is.null(seat)) { inv$notes <- c(inv$notes, "Manual combination: no seat to combine (choose a provider for the seats)."); return(inv) }
  direction <- trimws(direction %||% "")
  r <- .inv_llm(cfg, seat, build_inv_combine_messages(inv$profile, inv_brief_text(inv), seat, act[ids], direction, language),
                temperature = 0.8)
  inv <- .inv_use(inv, r, "invention manual combination", seat)
  if (!isTRUE(r$ok) || is.null(r$parsed)) {
    inv$notes <- c(inv$notes, sprintf("Manual combination of %s by %s failed (%s).", paste(ids, collapse = ", "), seat$label, .inv_fail(r))); return(inv) }
  x <- (r$parsed$ideas %||% list(r$parsed))[[1]]
  idea <- if (is.list(x)) .inv_idea(x, seat, r, 2L, seat$methods, vapply(.inv_opps(inv), `[[`, "", "id"), parents_ok = ids,
                                    extra_name = inv$profile$idea_extra$name) else NULL
  if (is.null(idea)) {
    inv$notes <- c(inv$notes, sprintf("Manual combination of %s by %s came back without a title or a mechanism.", paste(ids, collapse = ", "), seat$label)); return(inv) }
  idea$round <- 3L; idea$parents <- ids; idea$manual <- TRUE; idea$direction <- direction
  .inv_add_idea(inv, idea)
}

#' Check one new idea against the others: is it the same invention as one of
#' them (one judge call)? If so it is merged into that one -- never the other
#' way, so the run's voted ideas are left as they were. Otherwise its prior art
#' is checked as in the run.
inv_check_new_idea <- function(inv, cfg, judge, id, ctx = NULL, online = TRUE, language = "", progress = NULL) {
  idea <- inv$ideas[[id]]; if (is.null(idea) || !is.null(idea$merged_into)) return(inv)
  others <- inv_active(inv); others <- others[setdiff(names(others), id)]
  if (length(others)) {
    if (is.function(progress)) progress(sprintf("Checking whether %s repeats an existing idea...", id))
    r <- .inv_llm(cfg, judge, build_inv_same_messages(idea, others, language))
    inv <- .inv_use(inv, r, "invention same-idea check", judge)
    same <- if (isTRUE(r$ok) && is.list(r$parsed)) .cae_str(r$parsed$same_as) else ""
    if (!isTRUE(r$ok) || is.null(r$parsed)) inv$notes <- c(inv$notes, sprintf("The duplicate check of %s failed (%s); kept as new.", id, .inv_fail(r)))
    if (nzchar(same) && same %in% names(others)) {
      inv$ideas[[id]]$merged_into <- same
      inv$ideas[[id]]$note <- paste0("Judged the same invention as ", same, if (nzchar(.cae_str(r$parsed$why))) paste0(": ", .cae_str(r$parsed$why)) else "", ".")
      inv$ideas[[same]]$merged_from <- c(inv$ideas[[same]]$merged_from, id)
      return(inv)
    }
  }
  if (isTRUE(online)) ctx <- ctx %||% source_context(budget_secs = INV_PRIOR_SECS)
  inv <- inv_prior_art(inv, cfg, judge, ctx, online, language, progress, ids = id)
  inv_problem_fit(inv, cfg, judge, language, progress, ids = id)    # a combination is checked against the problem too
}

# ---- fit with the problem definition (2026-12-26) ---------------------------------------------------
# When the invention's problem came from the Problem tab, unchanged, the record
# carries its criteria, constraints and out-of-scope items (inv$problem_fit_context,
# set by the app). The judge checks the shortlisted ideas against them in one
# call; code keeps only verdicts on items that exist and decides each idea's fit:
#   conflicts -- it breaks a constraint or falls out of scope;
#   fits      -- it meets every criterion and breaks nothing;
#   partly    -- it meets some criteria, breaks nothing;
#   unclear   -- the descriptions do not say enough.
# Ideas are flagged, never removed: the shortlist stays the user's to change.

#' The fit of one idea from its checked verdicts.
inv_fit_verdict <- function(f) {
  if (is.null(f)) return("")
  cv <- vapply(f$criteria %||% list(), function(x) x$verdict, "")
  broken <- any(vapply(f$constraints %||% list(), function(x) identical(x$respects, FALSE), NA)) || length(f$out_of_scope %||% list()) > 0
  if (broken) "conflicts"
  else if (length(cv) && all(cv == "meets")) "fits"
  else if (any(cv %in% c("meets", "partly"))) "partly"
  else if (!length(cv) && length(f$constraints %||% list()) && all(vapply(f$constraints, function(x) isTRUE(x$respects), NA))) "fits"
  else "unclear"
}

#' Check ideas (the shortlisted ones by default) against the problem definition.
inv_problem_fit <- function(inv, cfg, judge, language = "", progress = NULL, ids = NULL) {
  ctx <- inv$problem_fit_context
  if (is.null(ctx)) return(inv)
  act <- inv_active(inv)
  ids <- ids %||% names(Filter(function(i) isTRUE(i$shortlisted), act))
  ids <- intersect(ids, names(act))
  if (!length(ids)) return(inv)
  if (is.function(progress)) progress(sprintf("Checking %d idea%s against the problem definition...", length(ids), if (length(ids) == 1) "" else "s"))
  r <- .inv_llm(cfg, judge, build_inv_fit_messages(ctx, act[ids], language))
  inv <- .inv_use(inv, r, "invention problem fit", judge)
  if (!isTRUE(r$ok) || !is.list(r$parsed)) {
    inv$notes <- c(inv$notes, paste0("The check against the problem definition failed (", .inv_fail(r), "); the ideas are not checked."))
    return(inv)
  }
  nc <- length(ctx$criteria); nk <- length(ctx$constraints); no <- length(ctx$out_of_scope)
  okn <- function(n, max) { v <- suppressWarnings(as.integer(.cae_str(n))); if (length(v) == 1 && !is.na(v) && v >= 1 && v <= max) v else NA_integer_ }
  for (x in r$parsed$ideas %||% list()) {
    id <- .cae_str(x$id); if (!(id %in% ids)) next                   # an id the judge was not given: ignored
    crit <- Filter(Negate(is.null), lapply(x$criteria %||% list(), function(c) { n <- okn(c$n, nc); v <- .cae_str(c$verdict)
      if (is.na(n) || !(v %in% c("meets", "partly", "does_not", "unclear"))) NULL else list(n = n, criterion = ctx$criteria[n], verdict = v, reason = .cae_str(c$reason)) }))
    cons <- Filter(Negate(is.null), lapply(x$constraints %||% list(), function(c) { n <- okn(c$n, nk); if (is.na(n)) return(NULL)
      list(n = n, constraint = ctx$constraints[n], respects = if (isTRUE(c$respects)) TRUE else if (identical(c$respects, FALSE)) FALSE else NA, reason = .cae_str(c$reason)) }))
    oos <- Filter(Negate(is.null), lapply(x$out_of_scope %||% list(), function(c) { n <- okn(c$n, no); if (is.na(n)) NULL else list(n = n, item = ctx$out_of_scope[n], reason = .cae_str(c$reason)) }))
    f <- list(criteria = crit[!duplicated(vapply(crit, function(z) z$n, 0L))], constraints = cons[!duplicated(vapply(cons, function(z) z$n, 0L))],
              out_of_scope = oos[!duplicated(vapply(oos, function(z) z$n, 0L))], summary = .cae_str(x$summary), checked_at = Sys.time())
    f$verdict <- inv_fit_verdict(f)
    inv$ideas[[id]]$problem_fit <- f
  }
  missing <- setdiff(ids, names(Filter(function(i) !is.null(i$problem_fit), inv$ideas[ids])))
  if (length(missing)) inv$notes <- c(inv$notes, paste0("Not checked against the problem definition (no verdict came back): ", paste(missing, collapse = ", "), "."))
  bad <- names(Filter(function(i) identical(i$problem_fit$verdict, "conflicts"), inv$ideas[ids]))
  if (length(bad)) inv$notes <- c(inv$notes, paste0("Shortlisted but in conflict with the problem definition (a constraint broken or out of scope): ",
                                                    paste(bad, collapse = ", "), ". They stay on the shortlist for you to decide."))
  inv
}

# ---- the whole of phase 1 ------------------------------------------------------------------------------

#' Generate, cross-pollinate, merge, check prior art, vote, shortlist.
#' A run starts afresh: earlier ideas of this record are replaced.
inv_run_phase1 <- function(inv, cfg, seats, judge, n1 = 3, n2 = 2, shortlist_n = 6, online = TRUE,
                           ctx = NULL, language = "", progress = NULL, swap_providers = TRUE) {
  if (!inv_brief_ready(inv)) { inv$notes <- c(inv$notes, "No brief: write the problem or fill the brief first."); return(inv) }
  if (!length(seats)) { inv$notes <- c(inv$notes, "No seats: choose at least one provider."); return(inv) }
  inv$ideas <- list(); inv$counters$IDEA <- 0L; inv$notes <- character(0); inv$round2 <- NULL
  t0 <- Sys.time()
  inv <- inv_generate_round1(inv, cfg, seats, n1, language, progress)
  if (!length(inv$ideas)) { inv$notes <- c(inv$notes, "No seat produced a usable idea."); return(inv) }
  inv <- inv_generate_round2(inv, cfg, seats, n2, language, progress, swap_providers = swap_providers)
  pr2 <- inv$round2$providers %||% character(0)
  if (is.function(progress)) progress("Merging duplicate ideas...")
  inv <- inv_merge_duplicates(inv, cfg, judge, language, progress)
  inv <- inv_prior_art(inv, cfg, judge, ctx, online, language, progress)
  inv <- inv_vote(inv, cfg, seats, language = language, progress = progress)
  inv <- inv_shortlist(inv, shortlist_n)
  inv <- inv_problem_fit(inv, cfg, judge, language, progress)       # only when the problem came from the Problem tab
  # what was run -- never the keys
  inv$run <- list(started = t0, finished = Sys.time(), n1 = n1, n2 = n2, shortlist_n = shortlist_n, online = isTRUE(online),
                  judge = list(provider = judge$provider, model = judge$model %||% ""),
                  seats = lapply(seats, function(s) list(seat = s$seat, label = s$label, provider = s$provider,
                                                         provider_r2 = if (s$seat %in% names(pr2)) pr2[[s$seat]] else "",
                                                         model = s$model %||% "", methods = s$methods)))
  inv
}

# ---- custom kinds ---------------------------------------------------------------------------------------

#' Draft a profile for a kind of invention the user describes.
inv_draft_profile <- function(cfg, judge, description, language = "") {
  r <- .inv_llm(cfg, judge, build_inv_profile_messages(description, language))
  out <- list(ok = FALSE, usage = list(list(call_type = "invention profile", round = NA, provider = r$provider %||% judge$provider,
                                             model = r$model, usage = r$usage, cached = isTRUE(r$cached))))
  if (!isTRUE(r$ok) || is.null(r$parsed)) { out$error <- .inv_fail(r); return(out) }
  v <- inv_validate_profile(r$parsed$profile %||% r$parsed)
  c(out[setdiff(names(out), "ok")], list(ok = TRUE, profile = v$profile, problems = v$problems))
}

# ---- cost estimate and outputs -------------------------------------------------------------------------

inv_estimate <- function(cfg, seats, judge, n1 = 3, n2 = 2, online = TRUE, arxiv = FALSE, fit = FALSE, shortlist_n = 6) {
  price <- function(prov, m) model_price(cfg, prov, m)
  cost <- function(p, tin, tout) (tin * p$input + tout * p$output) / 1e6      # (no request fee: as before)
  ideas <- length(seats) * (n1 + n2) * 0.85
  r2 <- inv_swap_providers(seats)                                   # round 2 runs on swapped providers
  seat_usd <- sum(vapply(seq_along(seats), function(k) { s <- seats[[k]]; p <- price(s$provider, s$model)
    p2 <- price(r2[[k]]$provider, r2[[k]]$model)
    cost(p, 1800, 2200) + (if (n2 > 0) cost(p2, 1800 + 120 * length(seats) * n1, 1600) else 0) + cost(p, 1500 + 150 * ideas, 700) }, numeric(1)))
  jp <- price(judge$provider, judge$model)
  # the merge: one call, or one per pair of batches when the ideas exceed the judge's window
  tot <- 250 * ideas; room <- inv_merge_room(cfg, judge)
  nb <- if (tot <= room) 1 else ceiling(tot / (room %/% 2))
  n_merge <- if (nb <= 1) 1 else min(choose(nb, 2), INV_MERGE_MAX_CALLS)
  judge_usd <- n_merge * cost(jp, min(tot, room) + 800, 600) + ideas * cost(jp, if (online) 4500 else 1200, 900) + if (online) cost(jp, ideas * 300, ideas * 120) else 0
  # the check against the problem definition: one judge call over the shortlist
  fit_usd <- if (isTRUE(fit)) cost(jp, 1500 + 300 * shortlist_n, 250 * shortlist_n) else 0
  usd <- seat_usd + judge_usd + fit_usd
  calls <- length(seats) * (2 + (n2 > 0)) + n_merge + ceiling(ideas) + (if (online) ceiling(ideas / INV_QUERY_BATCH) else 0) + isTRUE(fit)
  list(calls = as.integer(round(calls)), ideas = as.integer(round(ideas)), low = round(usd * 0.6, 2), high = round(usd * 1.8, 2),
       minutes = round((length(seats) * 3 * 15 + ideas * (if (online) 12 + (if (isTRUE(arxiv)) INV_ARXIV_SECS else 0) else 6)) / 60))   # first real runs: 6 seats ~6 min
}

#' One row per idea, for the table and the CSV.
inv_ideas_df <- function(inv) {
  ids <- names(inv$ideas %||% list())
  if (!length(ids)) return(data.frame(id = character(0), title = character(0), stringsAsFactors = FALSE))
  g <- function(f) vapply(inv$ideas, f, "")
  data.frame(
    id = ids, rank = vapply(inv$ideas, function(i) as.integer(i$rank %||% NA), integer(1)),
    shortlisted = vapply(inv$ideas, function(i) isTRUE(i$shortlisted), logical(1)),
    title = g(function(i) i$title), seats = g(function(i) paste(inv_seat_labels(inv$profile, i$seats), collapse = ", ")),
    method = g(function(i) i$method), round = vapply(inv$ideas, function(i) as.integer(i$round), integer(1)),
    manual = vapply(inv$ideas, function(i) isTRUE(i$manual), logical(1)),
    triz_principles = g(function(i) paste(vapply(i$principles %||% integer(0), inv_triz_label, ""), collapse = "; ")),
    contradiction = g(function(i) { cd <- i$contradiction %||% list()
      if (nzchar(cd$improving %||% "")) paste0(cd$improving, " vs ", cd$worsens) else "" }),
    ideal_final_result = g(function(i) i$ideal %||% ""),
    sit_template = g(function(i) inv_method_text(i$template %||% "")),
    scamper = g(function(i) inv_method_text(i$scamper %||% "")),
    biological_model = g(function(i) i$bio_model %||% ""),
    rival_hypotheses = g(function(i) paste(i$rivals %||% character(0), collapse = " | ")),
    crucial_experiment = g(function(i) i$crucial_experiment %||% ""),
    parents = g(function(i) paste(i$parents %||% character(0), collapse = " ")),
    prior_art = g(function(i) i$prior_art$verdict %||% ""),
    known = g(function(i) i$prior_art$known$status %||% ""),
    votes = vapply(inv$ideas, function(i) as.numeric(i$vote_points %||% 0), numeric(1)),
    score = vapply(inv$ideas, function(i) as.numeric(i$score %||% NA), numeric(1)),
    merged_into = g(function(i) i$merged_into %||% ""),
    problem_fit = g(function(i) i$problem_fit$verdict %||% ""),
    summary = g(function(i) i$summary), stringsAsFactors = FALSE, row.names = NULL)
}

.inv_verdict_text <- c(ANTICIPATED = "anticipated -- already published", CLOSE = "close prior art found",
                       NO_CLOSE_MATCH = "no close match found", NOT_SEARCHED = "not searched",
                       SEARCH_FAILED = "search failed -- novelty unknown", UNKNOWN = "comparison failed -- novelty unknown")

#' The run as a Markdown report.
# No AI-call count or cost: reports never carry usage (the user's request, 2026-12-25); usage_cost is ignored.
inv_report_md <- function(inv, usage_cost = NA) {
  p <- inv$profile; b <- inv$brief %||% list()
  line <- function(...) paste0(...)
  out <- c(line("# Invention run: ", p$name), "",
           line("*", format(inv$run$finished %||% Sys.time(), "%Y-%m-%d %H:%M"), "*"), "",
           "## Brief", "", if (nzchar(.cae_str(b$problem))) c(line("**Problem.** ", b$problem,
             if (!is.null(b$framed)) line(" *(framed from the documents",
               if (!identical(trimws(b$problem), trimws(b$framed$statement))) ", then edited by the user" else "", ")*") else ""), "",
             if (!is.null(b$framed) && length(b$framed$quotes)) c(vapply(b$framed$quotes, function(q) line("> \"", q$text, "\"",
               if (isFALSE(q$found)) " (quote NOT found in the documents)" else ""), ""), "")),
           unlist(lapply(p$brief_fields, function(f) { v <- .cae_str(b$fields[[f$name]]); if (nzchar(v)) line("- **", f$label, ":** ", v) })), "")
  opp <- .inv_opps(inv)
  if (length(opp)) out <- c(out, "**Needs, trade-offs and limits**", "",
    vapply(opp, function(o) line("- [", o$id, "] ", tolower(gsub("_", " ", o$kind)), ": ", o$text,
                                 if (nzchar(o$quote)) line(" -- \"", o$quote, "\"", if (isFALSE(o$quote_found)) " (quote NOT found in the document)" else "") else ""), ""), "")
  short <- Filter(function(i) isTRUE(i$shortlisted), inv_active(inv))
  short <- short[order(vapply(short, function(i) i$rank %||% 99L, integer(1)))]
  out <- c(out, line("## Shortlist (", length(short), ")"), "")
  for (i in short) {
    pa <- i$prior_art %||% list()
    out <- c(out, line("### ", i$idea_id, ": ", i$title), "", i$summary, "",
             line("- **How it works:** ", i$mechanism),
             if (nzchar(i$extra)) line("- **", p$idea_extra$label, ":** ", i$extra),
             if (nzchar(i$novel_element)) line("- **Claimed new element:** ", i$novel_element),
             { mn <- inv_method_notes(i); if (length(mn)) line("- **", names(mn), ":** ", mn) },
             if (length(i$addresses)) line("- **Addresses:** ", paste(i$addresses, collapse = ", ")),
             line("- **From:** ", paste(inv_seat_labels(p, i$seats), collapse = ", "),
                  if (isTRUE(i$manual)) " (manual combination, chosen by the user" else line(" (", inv_method_text(i$method), ", round ", i$round),
                  ")",
                  if (length(i$parents)) line("; builds on ", paste(i$parents, collapse = ", "),
                                              if (isTRUE(i$assigned_pair)) " (its assigned pair)" else "") else "",
                  if (nzchar(i$direction %||% "")) line("; direction given: \"", i$direction, "\"") else ""),
             line("- **Prior art:** ", .inv_verdict_text[[pa$verdict %||% "UNKNOWN"]],
                  if (nzchar(pa$difference %||% "")) line(". Difference: ", pa$difference) else ""),
             if (!is.null(pa$known) && !identical(pa$known$status, "NOT_KNOWN_TO_JUDGE"))
               line("- **The judge knows this as ", tolower(gsub("_", " ", pa$known$status)), ":** ", pa$known$approach,
                    if (nzchar(pa$known$note)) line(" -- ", pa$known$note) else "", " (from the model's knowledge; not verified)"))
    for (cl in head(pa$closest %||% list(), 3))
      out <- c(out, line("  - ", tolower(gsub("_", " ", cl$relation)), ": ", cl$title, " (", if (is.na(cl$year)) "n.d." else cl$year,
                         if (nzchar(cl$doi)) line(", doi:", cl$doi) else "", ")", if (nzchar(cl$difference)) line(" -- ", cl$difference) else ""))
    fl <- inv_fit_lines(i$problem_fit)
    if (length(fl)) out <- c(out, fl)
    out <- c(out, if (isTRUE(i$manual)) "- **Votes:** none -- added after the vote, so unranked; shortlisted by the user"
      else line("- **Votes:** ", i$vote_points %||% 0, " points", if (length(i$votes))
      line(" (", paste(vapply(i$votes, function(v) line(v$seat_label, ": ", v$reason), ""), collapse = "; "), ")") else ""), "")
  }
  df <- inv_ideas_df(inv)
  out <- c(out, "## All ideas", "", "| Id | Idea | Seats | Prior art | Judge knows it? | Votes | Status |", "|---|---|---|---|---|---|---|",
           # no ideas yet (a report downloaded after drafting the brief): no rows
           if (nrow(df)) apply(df, 1, function(r) line("| ", r[["id"]], " | ", gsub("\\|", "/", r[["title"]]), " | ", r[["seats"]], " | ",
                                         tolower(gsub("_", " ", r[["prior_art"]])), " | ", tolower(gsub("_", " ", sub("NOT_KNOWN_TO_JUDGE", "", r[["known"]]))), " | ", trimws(r[["votes"]]), " | ",
                                         if (nzchar(r[["merged_into"]])) line("merged into ", r[["merged_into"]])
                                         else paste(c(if (identical(trimws(r[["shortlisted"]]), "TRUE")) "shortlisted",
                                                      if (identical(trimws(r[["manual"]]), "TRUE")) line("manual, unranked (from ", r[["parents"]], ")")), collapse = "; "),
                                         " |")), "")
  out <- c(out, "## Limits", "",
           "- \"No close match\" means not found in the literature searched (Crossref, Semantic Scholar, and OpenAlex when a key is set) -- not that the idea is new.",
           "- \"The judge knows this as established\" comes from the AI model's own knowledge: a strong warning, but not verified, so it lowers an idea's score without excluding it.",
           if (length(inv$search_stats$down)) line("- Not used for most of this run (rate-limited or failing): ", paste(inv$search_stats$down, collapse = ", "), "."),
           if (nzchar(p$prior_art_note)) line("- ", p$prior_art_note),
           "- Patentability is decided by patent examiners and attorneys, not by this tool.",
           if (length(inv$notes)) line("- Notes from the run: ", paste(inv$notes, collapse = " ")), "")
  if (!is.null(inv$run)) out <- c(out, "## Run", "",
    line("- Seats: ", paste(vapply(inv$run$seats, function(s) line(s$label, " (", s$provider,
      if (nzchar(s$provider_r2 %||% "") && !identical(s$provider_r2, s$provider)) line("; round 2 on ", s$provider_r2) else "", ")"), ""), collapse = "; ")),
    line("- Judge (brief, merge, prior art): ", inv$run$judge$provider, if (nzchar(inv$run$judge$model)) line(" / ", inv$run$judge$model) else ""),
    if (length(inv_manual(inv))) line("- Manual combinations after the run: ", length(inv_manual(inv)),
      " (checked for duplicates and prior art; not voted on, so unranked)"))
  paste(out[!is.na(out)], collapse = "\n")
}

#' Seat codes -> the names this kind gives them.
inv_seat_labels <- function(profile, codes) vapply(codes, function(k) {
  s <- Filter(function(x) identical(x$seat, k), profile$seats %||% list())
  if (length(s) && nzchar(s[[1]]$label %||% "")) s[[1]]$label else INV_SEATS[[k]]$label %||% k }, "", USE.NAMES = FALSE)

#' Cost of the record's AI calls.
inv_cost <- function(inv, pricing) sum(vapply(inv$usage %||% list(), function(u) {
  if (isTRUE(u$cached)) return(0)
  pt <- suppressWarnings(as.numeric(u$usage$prompt_tokens %||% NA)); ct <- suppressWarnings(as.numeric(u$usage$completion_tokens %||% NA))
  v <- tryCatch(llm_cost(pricing, u$model, pt, ct), error = function(e) NA_real_); if (length(v) && !is.na(v)) v else 0 }, numeric(1)))

#' An idea's fit with the problem definition, as report lines (none if not checked).
INV_FIT_TEXT <- c(fits = "fits the problem definition", partly = "partly fits the problem definition",
                  conflicts = "conflicts with the problem definition", unclear = "fit with the problem definition unclear")
inv_fit_lines <- function(f) {
  if (is.null(f) || !nzchar(f$verdict %||% "")) return(character(0))
  vt <- c(meets = "meets", partly = "partly meets", does_not = "does not meet", unclear = "unclear on")
  c(paste0("- **Problem definition:** ", INV_FIT_TEXT[[f$verdict]], if (nzchar(f$summary %||% "")) paste0(" -- ", f$summary) else ""),
    vapply(f$criteria %||% list(), function(x) paste0("  - ", vt[[x$verdict]], " criterion ", x$n, " (", x$criterion, ")",
                                                     if (nzchar(x$reason)) paste0(": ", x$reason) else ""), ""),
    vapply(Filter(function(x) identical(x$respects, FALSE), f$constraints %||% list()),
           function(x) paste0("  - breaks constraint ", x$n, " (", x$constraint, ")", if (nzchar(x$reason)) paste0(": ", x$reason) else ""), ""),
    vapply(f$out_of_scope %||% list(), function(x) paste0("  - out of scope: ", x$item, if (nzchar(x$reason)) paste0(" -- ", x$reason) else ""), ""))
}
