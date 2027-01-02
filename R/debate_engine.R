# =============================================================================
# debate_engine.R -- turn execution, phase protocol, and analytics
# -----------------------------------------------------------------------------
# Pure (reactive-free) helpers used by the server's round loop. The server
# owns the later::later() round-stepping (it needs the reactive session);
# everything that can be a plain function lives here so it is testable and
# reusable:
#   - select_phase()      : map a round to a debate-mode phase instruction
#   - run_turn()          : execute one agent turn against a provider
#   - compute_analytics() : per-turn novelty/agreement/drift/confidence
#   - auto_stop_reached() : novelty-plateau stopping rule
# Concurrency model: cooperative sequential (agents speak in order, each sees
# prior turns). The server yields to Shiny between rounds via later::later().
# =============================================================================

# ---- Phase selection --------------------------------------------------------
# Ladder (see debate_modes.json _comment): round 1 -> opening; final round ->
# closing; the round before final -> revision else reflection; other rounds
# alternate response / cross_examination. Missing phases fall back sensibly.
select_phase <- function(mode_cfg, round_number, n_rounds, agent_index = 1) {
  # Ordered stage protocols (e.g. Narrative Forge's myth-engineering loop):
  # `phase_sequence` is an array of {name, instruction} stages traversed in
  # order. Rounds are mapped linearly onto the sequence -- round 1 is always
  # the first stage and the final round the last, so a shorter run compresses
  # the loop (skipping middles) rather than truncating its ending, and a longer
  # run revisits stages. Takes precedence over the generic `phases` ladder.
  seq_ph <- mode_cfg$phase_sequence %||% list()
  if (length(seq_ph) > 0) {
    len <- length(seq_ph)
    idx <- if (n_rounds <= 1) 1 else 1 + round((round_number - 1) * (len - 1) / (n_rounds - 1))
    idx <- max(1L, min(len, as.integer(idx)))
    st <- seq_ph[[idx]]
    return(paste0("[Stage ", idx, "/", len, " -- ", st$name %||% "", "] ", st$instruction %||% ""))
  }
  phases <- mode_cfg$phases %||% list()
  get_phase <- function(nm) if (!is.null(phases[[nm]]) && nzchar(phases[[nm]])) phases[[nm]] else NULL
  fallback <- function() get_phase("response") %||% get_phase("opening") %||%
    "Give your perspective on the topic, informed by the discussion so far."

  if (round_number <= 1) return(get_phase("opening") %||% fallback())
  if (round_number >= n_rounds) return(get_phase("closing") %||% fallback())
  if (round_number == n_rounds - 1) {
    p <- get_phase("revision") %||% get_phase("reflection")
    if (!is.null(p)) return(p)
  }
  # Alternate response / cross_examination across the "middle" rounds, offset
  # by agent index so a round isn't monotone when several agents speak.
  pick_two <- c(get_phase("response"), get_phase("cross_examination"))
  pick_two <- Filter(Negate(is.null), pick_two)
  if (length(pick_two) == 0) return(fallback())
  pick_two[[((round_number + agent_index) %% length(pick_two)) + 1]]
}

# ---- One agent turn ---------------------------------------------------------
# Builds the messages and calls the provider. Returns a turn record; on API
# failure the text is an "[ERROR: ...]" placeholder so the run continues and
# the failure is visible in the transcript rather than crashing the round.
run_turn <- function(cfg, agent, phase_instruction, topic, history, kg,
                     mode_name, objective_fragment, dimensions_txt,
                     round_number, api_key, max_tokens, temperature,
                     reasoning_effort, current_confidence = NULL,
                     current_consensus = NULL, language = NULL, use_cache = FALSE,
                     problem_details = NULL, critical_rules = NULL,
                     history_override_txt = NULL, on_prompt = NULL) {
  msgs <- build_turn_messages(
    topic = topic, history = history, kg_summary = kg_summary_text(kg), agent = agent, cfg = cfg,
    phase_instruction = phase_instruction, mode_name = mode_name,
    objective_fragment = objective_fragment, round_number = round_number,
    max_tokens = max_tokens, dimensions_txt = dimensions_txt,
    current_confidence = current_confidence, current_consensus = current_consensus,
    language = language, problem_details = problem_details, critical_rules = critical_rules,
    history_override_txt = history_override_txt)
  # Hand the assembled prompt to the caller BEFORE the API call, so the run log
  # can report the input load of the exact messages being sent. Taking the real
  # `msgs` (rather than rebuilding them) means the figure cannot drift from what
  # actually goes out. Never allowed to break a turn.
  if (is.function(on_prompt)) try(on_prompt(msgs), silent = TRUE)
  res <- llm_chat(cfg, agent$provider, msgs, api_key, model = agent$model %||% NULL,
                  max_tokens = max_tokens, temperature = temperature,
                  reasoning_effort = reasoning_effort, use_cache = use_cache)
  text <- if (isTRUE(res$ok)) res$text else paste0("[ERROR: ", res$error, "]")
  # round stored as integer so downstream vapply(..., integer(1)) is well-typed.
  list(round = as.integer(round_number), agent = agent$name, provider = agent$provider,
       agent_id = agent$id, text = text, ok = isTRUE(res$ok),
       error = if (isTRUE(res$ok)) NULL else res$error,
       confidence = extract_confidence(text),
       # token usage carried through for cost accounting (see log_usage, server/03_providers_ledger_log.R).
       usage = res$usage, model = res$model %||% agent$model,
       # Parameters the provider refused and llm_chat had to drop. Carried so
       # the run log can say so: a silently ignored temperature makes a run
       # look reproducible when it is not.
       dropped = res$dropped %||% NULL,
       # c(from, to) when the reply hit its output budget and was sent once more
       # to the same provider with a larger one (llm_chat).
       budget_raised = res$budget_raised %||% NULL,
       # What the Token Management Engine did about a cut-off or failed reply
       # (continued, reduced, retried; R/tme_recovery.R), for the Run log.
       recovery = res$recovery %||% NULL,
       cached = isTRUE(res$cached))
}

# ---- Analytics (base-R, transparent heuristics) -----------------------------
tokenize <- function(txt) {
  words <- tolower(unlist(strsplit(gsub("[^A-Za-z0-9 ]", " ", txt), "\\s+")))
  words[nchar(words) > 2]
}
jaccard <- function(a, b) {
  a <- unique(a); b <- unique(b)
  if (length(a) == 0 && length(b) == 0) return(0)
  length(intersect(a, b)) / length(union(a, b))
}
compute_novelty <- function(new_text, prior_texts) {
  if (length(prior_texts) == 0) return(1)
  new_tok <- tokenize(new_text)
  round(1 - max(vapply(prior_texts, function(p) jaccard(new_tok, tokenize(p)), numeric(1))), 3)
}
compute_agreement <- function(new_text, prev_text) {
  if (is.null(prev_text)) return(NA_real_)
  round(jaccard(tokenize(new_text), tokenize(prev_text)), 3)
}
compute_topic_drift <- function(new_text, topic) round(1 - jaccard(tokenize(new_text), tokenize(topic)), 3)
compute_word_count <- function(txt) length(tokenize(txt))

extract_confidence <- function(txt) {
  m <- regmatches(txt, regexpr("Confidence:\\s*([0-9]{1,3})%", txt, ignore.case = TRUE))
  if (length(m) > 0) as.numeric(gsub("[^0-9]", "", m)) else NA_real_
}

# One turn's analytics row. Turn i's metrics depend only on turns 1..i, so a
# row computed once never changes -- which is what makes incremental appending
# (analytics_append) exact, not approximate.
.analytics_row <- function(history, i, topic) {
  h <- history[[i]]
  prior_texts <- lapply(history[seq_len(i - 1)], function(x) x$text)
  prev_text <- if (i > 1) history[[i - 1]]$text else NULL
  data.frame(round = h$round, agent = h$agent, words = compute_word_count(h$text),
             novelty = compute_novelty(h$text, prior_texts),
             agreement = compute_agreement(h$text, prev_text),
             topic_drift = compute_topic_drift(h$text, topic),
             confidence = h$confidence %||% extract_confidence(h$text),
             stringsAsFactors = FALSE)
}

compute_analytics <- function(history, topic) {
  if (length(history) == 0) {
    return(data.frame(round = integer(), agent = character(), words = integer(),
                      novelty = numeric(), agreement = numeric(), topic_drift = numeric(),
                      confidence = numeric()))
  }
  out <- do.call(rbind, lapply(seq_along(history), function(i) .analytics_row(history, i, topic)))
  rownames(out) <- NULL
  out
}

# Incremental analytics: extend an existing table to cover the whole history,
# computing only the rows it does not already have. Rebuilding from scratch is
# quadratic per call (novelty compares each turn against all prior turns) and
# was measured at ~18s/call by turn 320.
#
# The caller updates analytics once per ROUND, by which point the history has
# grown by one entry PER AGENT -- so this must append however many rows are
# missing, not just one. (Assuming a single new row made the incremental path
# unreachable in any multi-agent debate, silently reverting to full recompute.)
#
# Falls back to a full recompute whenever the existing table cannot be a prefix
# of this history (fresh run, loaded session, cleared state), so the result can
# never drift from what compute_analytics would produce.
analytics_append <- function(analytics, history, topic) {
  n <- length(history)
  have <- if (is.null(analytics)) 0L else nrow(analytics)
  if (n == 0 || have >= n) return(compute_analytics(history, topic))
  new_rows <- lapply(seq.int(have + 1L, n), function(i) .analytics_row(history, i, topic))
  out <- rbind(analytics, do.call(rbind, new_rows))
  rownames(out) <- NULL
  out
}

# Novelty-plateau auto-stop: mean per-turn novelty over the last 3 rounds
# below `threshold`.
auto_stop_reached <- function(analytics, n_agents, threshold = 0.15) {
  if (is.null(analytics) || nrow(analytics) == 0) return(FALSE)
  recent <- utils::tail(analytics$novelty, 3 * max(1, n_agents))
  length(recent) > 0 && mean(recent, na.rm = TRUE) < threshold
}

# ---- Claims digest (independent-audit view) ---------------------------------
# A conclusion-free rendering of the debate for agents flagged with
# history_view = "claims_digest" (the Source Auditor): the moderator's per-round
# extractions -- claims, evidence, assumptions, questions, counterarguments --
# WITHOUT positions, group confidence, or agreement/disagreement lists, so the
# audit is formed from what was claimed and cited, not from who concluded what.
# Returns "" when no moderator data exists yet; the caller then falls back to
# the full transcript so the auditor never turns up empty-handed.
claims_digest <- function(history) {
  shown_types <- c("Claim", "Evidence", "Assumption", "Question", "Counterargument")
  parts <- character(0)
  for (h in history %||% list()) {
    m <- h$moderator
    if (is.null(m)) next
    nodes <- m$nodes %||% list()
    if (length(nodes) == 0) next
    by_type <- list()
    for (n in nodes) {
      ty <- as.character(n$type %||% "Idea"); lb <- trimws(as.character(n$label %||% ""))
      if (!(ty %in% shown_types) || !nzchar(lb)) next
      by_type[[ty]] <- c(by_type[[ty]], lb)
    }
    if (length(by_type) == 0) next
    lines <- vapply(names(by_type), function(ty)
      paste0("  ", ty, "s: ", paste(unique(by_type[[ty]]), collapse = "; ")), character(1))
    parts <- c(parts, paste0("[Round ", h$round %||% "?", "]\n", paste(lines, collapse = "\n")))
  }
  if (length(parts) == 0) return("")
  paste(parts, collapse = "\n\n")
}

# ---- Debate-quality scorecard -----------------------------------------------
# Derives a PROCESS-quality read from the moderator's per-round extractions plus
# the accumulated knowledge graph. Five 0-100 dimensions + an overall index and
# label. Measures rigour (grounding, clash, structure, reasoning, idea work) --
# NOT whether the conclusion is correct. $enough_data = FALSE when too sparse.
debate_quality <- function(history, kg) {
  mods <- Filter(Negate(is.null), lapply(history %||% list(), function(h) h$moderator))
  # nrow() is NULL for anything that isn't a data.frame, so default to 0 -- a
  # malformed kg must degrade to "not enough data", never crash the card.
  nn <- (if (!is.null(kg)) nrow(kg$nodes) else 0) %||% 0
  ne <- (if (!is.null(kg)) nrow(kg$edges) else 0) %||% 0
  if (length(mods) == 0 || nn == 0 || !is.data.frame(kg$nodes))
    return(list(enough_data = FALSE, n_rounds = length(mods),
                citations = citation_summary(history)))

  ntype <- function(t) sum(kg$nodes$type == t)
  n_claim <- ntype("Claim"); n_evi <- ntype("Evidence"); n_counter <- ntype("Counterargument")
  erel  <- function(r) if (ne > 0) sum(kg$edges$relation == r) else 0
  e_contra <- erel("Contradicts") + erel("Rejects")
  e_dev    <- erel("Extends") + erel("Refines")

  # Entries, not fields: a fallacy the moderator returned as {type, agent, quote,
  # why} is ONE fallacy (mod_count(), R/moderator.R). length(unlist()) counted it
  # four times -- the debate-mode study, 31 Dec 2026.
  tot   <- function(field) sum(vapply(mods, function(m) mod_count(m[[field]]), numeric(1)))
  n_disagree <- tot("disagreements"); n_newhyp <- tot("new_hypotheses")
  # Fallacies: per round, the free-text list or the checked reasoning flags
  # (R/argument_check.R), whichever is longer -- models given the typed field
  # often leave the free-text one empty, and counting only that would score a
  # flawed round as flawless. Not the sum: the two usually name the same flaws.
  n_fallacy <- sum(vapply(mods, function(m) max(mod_count(m$fallacies), length(m$argument_issues %||% list())), numeric(1)))
  # Turns that produced text: the unit for the per-turn rates below.
  n_turns <- max(1, sum(vapply(history, function(h) !isFALSE(h$ok) && nzchar(trimws(as.character(h$text %||% "")[1])), logical(1))))
  turns_txt <- paste0(n_turns, if (n_turns == 1) " turn" else " turns")
  # Robust scalar-numeric: moderators may emit confidence as 70, "70" or "70%".
  num1 <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character((x %||% NA)[1]))))
  confs <- vapply(mods, function(m) num1(m$group_confidence_pct), numeric(1))
  confs <- confs[!is.na(confs)]

  clamp <- function(x) max(0, min(100, x))
  band  <- function(s) if (s >= 67) "High" else if (s >= 34) "Medium" else "Low"

  s_evi <- clamp(100 * (n_evi / max(1, n_claim)) / 0.6)                    # evidence per claim
  claim_ids  <- kg$nodes$id[kg$nodes$type == "Claim"]
  challenged <- if (e_contra > 0)
    length(intersect(unique(kg$edges$to[kg$edges$relation %in% c("Contradicts", "Rejects")]), claim_ids)) else 0
  s_eng <- clamp(100 * (challenged / max(1, n_claim)) / 0.5)               # claims challenged
  if (s_eng == 0 && n_disagree > 0) s_eng <- 25                           # partial credit
  # Calibration (the debate-mode study, 31 Dec 2026: 32 debates, every mode at 3
  # and 5 rounds). The old scales read High in all 32 for connectivity and idea
  # productivity, and measured reasoning against graph claims -- a different
  # unit, which also marked a debate down merely for being longer.
  # Connectivity: a bare tree has about one link per node, so 1.0 scores the
  # middle (50) and 1.5 scores 100. (Study: 0.71 to 1.20, median 0.96.)
  s_con <- clamp(100 * (ne / max(1, nn) - 0.5))
  # Reasoning integrity: flagged fallacies per turn; one per turn scores 0.
  # High below one flagged fallacy in three turns, Low above two in three. (Study: 0 to 1.08 per turn.)
  s_rea <- clamp(100 * (1 - n_fallacy / n_turns))
  # Idea productivity: ideas built on (Extends / Refines links) per turn; 1.2 per
  # turn scores 100. The moderator's new-hypotheses list is reported but not
  # scored: it lists about one per turn in almost every debate, whatever happens.
  # (Study: 0.35 to 1.42 links per turn.)
  s_prod <- clamp(100 * (e_dev / n_turns) / 1.2)

  scores <- c(s_evi, s_eng, s_con, s_rea, s_prod)
  index  <- round(mean(scores))
  label  <- if (index >= 70) "Robust" else if (index >= 45) "Moderate" else "Shallow"
  # The headline is capped when reasoning integrity is low or the citations are
  # suspect: an average of process measures must not read "Robust" over a run
  # with many flagged fallacies or unsourced citations (the review of the
  # Coleman debate, 28 Dec 2026: "Robust -- 80/100" with 20 fallacies and no
  # properly sourced citation). The index itself is unchanged.
  cs0 <- citation_summary(history)
  cap <- c(if (s_rea < 34) sprintf("low reasoning integrity (%d fallacies flagged in %s)", n_fallacy, turns_txt),
           if (isTRUE(cs0$suspect > 0) && !isTRUE(cs0$sourced > 0)) "no properly sourced citation")
  if (length(cap) && identical(label, "Robust")) label <- "Moderate"
  if (length(cap) == 2 && identical(label, "Moderate")) label <- "Shallow"
  conv <- if (length(confs) >= 2) {
    d <- confs[length(confs)] - confs[1]
    list(dir = if (d > 5) "converging" else if (d < -5) "diverging" else "stable",
         first = confs[1], last = confs[length(confs)], delta = round(d))
  } else NULL
  dims <- list(
    list(name = "Evidence grounding",   band = band(s_evi),  raw = sprintf("%d evidence / %d claims", n_evi, n_claim)),
    list(name = "Critical engagement",  band = band(s_eng),  raw = sprintf("%d of %d claims challenged", challenged, n_claim)),
    list(name = "Argument connectivity",band = band(s_con),  raw = sprintf("%.2f links per node", ne / max(1, nn))),
    list(name = "Reasoning integrity",  band = band(s_rea),  raw = sprintf("%d fallacies flagged in %s", n_fallacy, turns_txt)),
    list(name = "Idea productivity",    band = band(s_prod), raw = sprintf("%d ideas built on in %s (%d new hypotheses listed)", e_dev, turns_txt, n_newhyp)))
  # Citation integrity rides along rather than folding into the index: a run
  # can score High on evidence grounding while its citations are unsourced,
  # and averaging the two would hide exactly that. Reported side by side so
  # the reader sees both. Score and bands are unchanged.
  list(enough_data = TRUE, index = index, label = label, dims = dims, capped = cap,
       citations = citation_summary(history),
       convergence = conv, n_rounds = length(mods))
}

# ---- Citation integrity -----------------------------------------------------
# A purely textual, zero-cost check run after every turn. It exists because the
# 2026-08-29 run produced the classic fabrication signature: the Source Auditor
# cited [1]..[21] in round 3 with NO Sources block and NO URLs -- citation
# formatting outliving the retrieval that justified it -- while a Proposer on a
# provider that cannot browse emitted 15 numbered citations of its own.
# Formatted citations read as more authoritative than plain assertions, so an
# unsourced marker is worse than no marker at all.
#
# The text is NEVER modified. An agent's words are the record; this only labels
# them, so a flagged turn stays auditable rather than being silently rewritten.
# `Sources:` + a numbered list is the same shape prompt_templates.R already
# treats as cited evidence -- kept deliberately consistent with that convention.
#
# Returns: markers/urls/has_block counts, web_capable, and one status:
#   "clean"             no citation apparatus at all
#   "sourced"           markers backed by a Sources block and URLs -- as intended
#   "unsourced_markers" markers with nothing behind them -- fabrication risk
#   "uncapable_sources" URLs/Sources from a provider that cannot retrieve
.count_matches <- function(txt, pattern, perl = FALSE) {
  if (!nzchar(txt)) return(0L)
  m <- gregexpr(pattern, txt, perl = perl)[[1]]
  if (length(m) == 1 && m[1] == -1) 0L else length(m)
}

citation_integrity <- function(text, web_capable = FALSE) {
  txt <- as.character(text %||% "")
  if (length(txt) != 1 || is.na(txt)) txt <- ""
  markers   <- .count_matches(txt, "\\[[0-9]{1,3}\\]")
  urls      <- .count_matches(txt, "https?://")
  has_block <- grepl("Sources:", txt, fixed = TRUE)
  cap       <- isTRUE(web_capable)
  status <-
    if (!cap && (urls > 0 || has_block))            "uncapable_sources"
    else if (markers > 0 && !has_block && urls == 0) "unsourced_markers"
    else if (markers > 0 || urls > 0)                "sourced"
    else                                             "clean"
  list(markers = markers, urls = urls, has_block = has_block,
       web_capable = cap, status = status, suspect = status %in%
         c("unsourced_markers", "uncapable_sources"))
}

# One-line human-readable warning for the run log, or "" when nothing is wrong.
citation_warning <- function(ci, agent, round_number, provider) {
  if (is.null(ci) || !isTRUE(ci$suspect)) return("")
  switch(ci$status,
    unsourced_markers = paste0(
      "Round ", round_number, " ", agent, " (", provider, "): ", ci$markers,
      " citation marker(s) with no Sources block and no URLs -- unverifiable, treat as unsourced."),
    uncapable_sources = paste0(
      "Round ", round_number, " ", agent, " (", provider, "): produced ", ci$urls,
      " URL(s)/Sources although '", provider, "' cannot retrieve web content -- likely fabricated."),
    "")
}

# Roll the per-turn results up for a report or scorecard.
citation_summary <- function(history) {
  h <- Filter(function(x) !is.null(x$citation), history %||% list())
  if (length(h) == 0) return(NULL)
  st <- vapply(h, function(x) as.character(x$citation$status %||% "clean"), character(1))
  list(turns = length(h), sourced = sum(st == "sourced"),
       unsourced_markers = sum(st == "unsourced_markers"),
       uncapable_sources = sum(st == "uncapable_sources"),
       suspect = sum(st %in% c("unsourced_markers", "uncapable_sources")))
}
