# =============================================================================
# integrity.R -- did this run do what the user configured?
# -----------------------------------------------------------------------------
# Every check here exists because the app once degraded SILENTLY in that exact
# way and the transcript looked perfectly normal afterwards:
#
#   * a Steelman configured on claude ran all four rounds on mistral, and by
#     round 3 two of four seats were the same model -- which is why that run's
#     "critical engagement" score was Low and nothing said so;
#   * gpt-5.x accepts only temperature = 1, so the handler dropped the setting
#     and retried, making a run look reproducible when it was not;
#   * a Source Auditor on a retrieval provider stopped returning sources after
#     round 2 but kept emitting [1]..[21] citation markers;
#   * a session saved with no consensus at all, because synthesis never ran;
#   * 18 models had no pricing entry and were billed at a fictional default;
#   * moderator rounds fell back to a first-sentence heuristic (2 of 156 rounds
#     across the saved sessions, 2 of 18 in one moderator comparison) and the
#     only signal was a 6-second toast during the live run.
#
# The data for all of it already existed, scattered across the history, the run
# log and the usage log. This module only COLLECTS it into one place the reader
# cannot miss. It computes nothing new and calls no API.
#
# Pure functions: no reactivity, no file I/O. The server (server/) renders the result.
# =============================================================================

# A finding is one row of the report.
#   status: "ok" | "warn" | "info"   (nothing here is fatal -- the run happened)
.finding <- function(name, status, detail) {
  list(name = name, status = status, detail = detail)
}

# ---- individual checks ------------------------------------------------------

# Which provider actually served each seat, against the roster as configured.
.check_seats <- function(history, agents) {
  if (length(agents) == 0 || length(history) == 0) return(NULL)
  conf <- setNames(vapply(agents, function(a) as.character(a$provider %||% ""), character(1)),
                   vapply(agents, function(a) as.character(a$name %||% ""), character(1)))
  drift <- character(0)
  for (nm in names(conf)) {
    turns <- Filter(function(h) identical(as.character(h$agent %||% ""), nm), history)
    if (length(turns) == 0) next
    served <- table(vapply(turns, function(h) as.character(h$provider %||% "?"), character(1)))
    off <- served[names(served) != conf[[nm]]]
    if (length(off) > 0)
      drift <- c(drift, sprintf("%s configured on %s but ran on %s", nm, conf[[nm]],
                                paste0(names(off), " x", as.integer(off), collapse = ", ")))
  }
  if (length(drift) == 0)
    .finding("Seat fidelity", "ok", "every turn ran on the provider you assigned")
  else
    .finding("Seat fidelity", "warn", paste(drift, collapse = "; "))
}

# Model-family diversity is the mechanism behind the whole panel design: four
# agents on one model share blind spots, so their agreement carries no
# information. Collapse is invisible in the transcript.
.check_diversity <- function(history) {
  if (length(history) == 0) return(NULL)
  by_agent <- split(vapply(history, function(h) as.character(h$model %||% h$provider %||% "?"),
                           character(1)),
                    vapply(history, function(h) as.character(h$agent %||% "?"), character(1)))
  if (length(by_agent) < 2) return(NULL)
  # The model that served the majority of each seat's turns.
  dom <- vapply(by_agent, function(v) names(sort(table(v), decreasing = TRUE))[1], character(1))
  shared <- table(dom)
  shared <- shared[shared > 1]
  if (length(shared) == 0)
    .finding("Model diversity", "ok",
             sprintf("%d seats on %d distinct models", length(dom), length(unique(dom))))
  else
    .finding("Model diversity", "warn",
             paste0(paste(vapply(names(shared), function(m)
               sprintf("%d seats both ran mostly on %s (%s)", as.integer(shared[[m]]), m,
                       paste(names(dom)[dom == m], collapse = " + ")), character(1)),
               collapse = "; "),
               " -- agreement between them is less informative than it looks"))
}

# Parameters the provider refused. run_turn carries these on the turn.
.check_dropped <- function(history) {
  if (length(history) == 0) return(NULL)
  d <- unlist(lapply(history, function(h) h$dropped))
  if (is.null(d)) return(.finding("Settings honoured", "info",
    "not recorded for this run (saved before refusals were tracked)"))
  if (length(d) == 0)
    .finding("Settings honoured", "ok", "no provider refused a parameter")
  else {
    t <- table(d)
    .finding("Settings honoured", "warn",
             paste0(paste(sprintf("%s (%d turns)", names(t), as.integer(t)), collapse = "; "),
                    " -- the request was retried without it"))
  }
}

# Citations with nothing behind them, or sources from a model that cannot browse.
.check_citations <- function(history) {
  cs <- citation_summary(history)
  if (is.null(cs)) return(.finding("Citation integrity", "info",
    "not recorded for this run (saved before citations were checked)"))
  if (cs$suspect == 0)
    .finding("Citation integrity", "ok",
             sprintf("%d turns checked, %d properly sourced, none unsupported",
                     cs$turns, cs$sourced))
  else {
    parts <- c(if (cs$unsourced_markers > 0)
                 sprintf("%d turns cited with nothing behind the markers", cs$unsourced_markers),
               if (cs$uncapable_sources > 0)
                 sprintf("%d turns produced sources from a provider that cannot retrieve",
                         cs$uncapable_sources))
    .finding("Citation integrity", "warn",
             sprintf("%d of %d turns suspect -- %s", cs$suspect, cs$turns,
                     paste(parts, collapse = "; ")))
  }
}

# A seat on a retrieval-capable provider that stopped returning sources mid-run
# is auditing from memory it does not have.
.check_retrieval <- function(history, cfg) {
  if (length(history) == 0 || is.null(cfg)) return(NULL)
  caps <- Filter(function(h) provider_web_capable(cfg, as.character(h$provider %||% "")), history)
  if (length(caps) == 0)
    return(.finding("Retrieval", "info", "no seat ran on a retrieval-capable provider"))
  sourced <- vapply(caps, function(h) grepl("Sources:", as.character(h$text %||% ""), fixed = TRUE),
                    logical(1))
  if (all(sourced))
    .finding("Retrieval", "ok",
             sprintf("all %d turns on a retrieval provider returned sources", length(caps)))
  else {
    miss <- vapply(caps[!sourced], function(h) sprintf("r%s %s", h$round %||% "?", h$agent %||% "?"),
                   character(1))
    .finding("Retrieval", "warn",
             sprintf("%d of %d turns on a retrieval provider returned NO sources (%s)",
                     sum(!sourced), length(caps), paste(miss, collapse = ", ")))
  }
}

# An evidence role (an auditor, a quantitative synthesis...) seated on a provider
# that cannot search works from memory: in the provider-shuffle study such roles
# sourced none of their turns, against every turn on Perplexity. Checked on the
# seats as they ran, since a seat's provider can be changed by hand after the
# participants were built.
.check_evidence_seats <- function(agents, cfg) {
  if (length(agents) == 0 || is.null(cfg)) return(NULL)
  ev <- Filter(function(a) isTRUE(role_needs_web(cfg, a$role %||% "", a$name %||% "")), agents)
  if (length(ev) == 0) return(NULL)
  blind <- Filter(function(a) !isTRUE(provider_web_capable(cfg, as.character(a$provider %||% ""))), ev)
  who <- function(x) paste(vapply(x, function(a) sprintf("%s (%s)", a$name %||% "?", a$provider %||% "?"), ""), collapse = ", ")
  if (length(blind) == 0)
    .finding("Evidence seats", "ok", sprintf("%d evidence role(s) on a provider that can search: %s", length(ev), who(ev)))
  else
    .finding("Evidence seats", "warn", sprintf("%d evidence role(s) without web access, working from memory: %s", length(blind), who(blind)))
}

# The run reads input$mode, which stays at its default until "Apply recommended
# mode/moderator" is clicked -- skipping it silently loses the blind first round.
.check_protocol <- function(settings, plan) {
  mode <- as.character(settings$mode %||% "")
  if (!nzchar(mode)) return(NULL)
  rec <- as.character(plan$recommended_mode %||% "")
  if (nzchar(rec) && !identical(rec, mode))
    .finding("Protocol", "warn",
             sprintf("ran as '%s' but the plan recommends '%s' -- 'Apply recommended mode/moderator' was not used",
                     mode, rec))
  else
    .finding("Protocol", "ok", sprintf("ran as '%s'", mode))
}

# A session saved without synthesis contains no consensus at all.
.check_synthesis <- function(consensus) {
  if (is.null(consensus))
    .finding("Synthesis", "warn",
             "never run -- there is no consensus in this debate. Run it before saving or exporting")
  else
    .finding("Synthesis", "ok", "produced")
}

# Off-schema node types and edge relations are silently dropped by the claim
# ledger, Idea Evolution and the scorecard's contradiction counts.
.check_vocabulary <- function(kg) {
  if (is.null(kg) || !is.data.frame(kg$nodes) || nrow(kg$nodes) == 0) return(NULL)
  offt <- setdiff(unique(kg$nodes$type), .KG_NODE_TYPES)
  offr <- if (is.data.frame(kg$edges) && nrow(kg$edges) > 0)
    setdiff(unique(kg$edges$relation), .KG_RELATIONS) else character(0)
  if (length(offt) == 0 && length(offr) == 0)
    .finding("Moderator vocabulary", "ok",
             sprintf("%d nodes and %d edges all inside the schema", nrow(kg$nodes),
                     if (is.data.frame(kg$edges)) nrow(kg$edges) else 0))
  else
    .finding("Moderator vocabulary", "warn",
             paste0("off-schema tokens are dropped from the claim ledger and the scorecard: ",
                    paste(c(offt, offr), collapse = ", ")))
}

# A model with no pricing entry bills at pricing$_default, so any total that
# includes it is fiction.
.check_cost <- function(usage_log, cfg) {
  if (length(usage_log) == 0 || is.null(cfg)) return(NULL)
  priced <- names(cfg$pricing$models %||% list())
  used <- vapply(usage_log, function(r) as.character(r$model %||% ""), character(1))
  used <- used[nzchar(used)]
  if (length(used) == 0) return(NULL)
  unpriced <- setdiff(unique(used), priced)
  total <- tryCatch(sum(usage_to_df(usage_log, cfg$pricing)$cost, na.rm = TRUE),
                    error = function(e) NA_real_)
  if (length(unpriced) == 0)
    .finding("Cost reliability", "ok",
             sprintf("$%.4f over %d calls, every model priced", total, length(usage_log)))
  else
    .finding("Cost reliability", "warn",
             sprintf("$%.4f is NOT reliable: %d of %d calls used a model with no pricing entry (%s) and billed at the $%s/$%s fallback",
                     total, sum(used %in% unpriced), length(used),
                     paste(unpriced, collapse = ", "),
                     cfg$pricing[["_default"]]$input %||% "?",
                     cfg$pricing[["_default"]]$output %||% "?"))
}

# Token Management Engine (step 3): how the AI calls ended. A call is its first
# request plus any recovery requests after it (continuation, reduce, retry,
# split); it ended incomplete when its last request was cut off, spent its
# budget thinking, or failed. Records written before the engine have no
# reply status: then nothing is said.
.check_replies <- function(usage_log) {
  if (length(usage_log) == 0) return(NULL)
  st <- vapply(usage_log, function(r) as.character(r$reply_status %||% "")[1], "")
  rk <- vapply(usage_log, function(r) as.character(r$recovery_kind %||% "")[1], "")
  st[is.na(st)] <- ""; rk[is.na(rk)] <- ""
  if (!any(nzchar(st))) return(NULL)
  g <- cumsum(!nzchar(rk)); g[g == 0] <- 1L
  last <- vapply(split(seq_along(st), g), function(ix) st[ix[length(ix)]], "")
  rec <- vapply(split(seq_along(rk), g), function(ix) any(nzchar(rk[ix])), NA)
  bad <- last %in% c("truncated_visible", "reasoning_exhausted", "failed_before_output")
  if (!any(bad))
    .finding("Reply completeness", "ok", sprintf("all %d calls ended complete%s", length(last),
             if (any(rec)) sprintf(" (%d after recovery)", sum(rec)) else ""))
  else
    .finding("Reply completeness", "warn", sprintf("%d of %d calls ended incomplete (cut off, out of budget after thinking, or failed)%s -- see the Run log",
             sum(bad), length(last), if (any(rec)) sprintf("; %d were recovered", sum(rec & !bad)) else ""))
}

# Models used in the run that have no record in config/model_capabilities.json:
# their limits and reasoning settings are the provider's defaults, unchecked.
.check_capabilities <- function(usage_log, cfg) {
  if (length(usage_log) == 0 || is.null(cfg) || !exists("tme_capability", mode = "function")) return(NULL)
  pm <- unique(vapply(usage_log, function(r) paste(r$provider %||% "", r$model %||% "", sep = "\r"), ""))
  pm <- pm[!startsWith(pm, "\r") & !endsWith(pm, "\r")]
  if (!length(pm)) return(NULL)
  un <- Filter(function(k) { p <- strsplit(k, "\r", fixed = TRUE)[[1]]; !isTRUE(tryCatch(tme_capability(cfg, p[1], p[2])$verified, error = function(e) FALSE)) }, pm)
  # The capability file's own consistency (tme_registry_problems): a broken record
  # would set wrong limits or reasoning for every run that uses it.
  probs <- if (exists("tme_registry_problems", mode = "function")) tryCatch(tme_registry_problems(cfg), error = function(e) character(0)) else character(0)
  if (length(probs)) return(.finding("Model records", "warn", paste0("the capability file has problems: ", paste(utils::head(probs, 3), collapse = "; "),
                                                                    if (length(probs) > 3) sprintf(" (and %d more)", length(probs) - 3) else "")))
  if (!length(un)) .finding("Model records", "ok", sprintf("all %d models used have a capability record", length(pm)))
  else .finding("Model records", "info", sprintf("no capability record for %s: provider defaults were used for limits and reasoning",
                                                 paste(sub("\r", " / ", un, fixed = TRUE), collapse = ", ")))
}

# Turns that failed outright still sit in the transcript as [ERROR ...].
.check_errors <- function(history) {
  if (length(history) == 0) return(NULL)
  bad <- Filter(function(h) grepl("^\\[ERROR", trimws(as.character(h$text %||% ""))), history)
  if (length(bad) == 0)
    .finding("Turn completion", "ok", sprintf("all %d turns produced content", length(history)))
  else
    .finding("Turn completion", "warn",
             sprintf("%d of %d turns failed and stand as [ERROR] in the transcript (%s)",
                     length(bad), length(history),
                     paste(vapply(bad, function(h) sprintf("r%s %s", h$round %||% "?",
                                  h$agent %||% "?"), character(1)), collapse = ", ")))
}

# Was each round's moderator record a real extraction? Two ways it is not:
#
#  * HEURISTIC FALLBACK -- the moderator call failed or its reply would not
#    parse (twice: llm_json self-corrects once), so heuristic_round_summary()
#    stood in: one Claim per turn whose label is the turn's first sentence --
#    often a markdown heading -- and no edges at all. Every downstream count
#    takes those as real claims, yet they can never be supported or
#    challenged, and the round adds nothing to the argument structure.
#  * EMPTY EXTRACTION -- the reply parsed but carried no nodes and no edges
#    (one saved session has a round whose record has no fields at all). It
#    took the ok path, so nothing at all was said about it.
#
# Either way the knowledge graph, claim ledger and scorecard do not reflect
# what was argued in that round. Detection reads the explicit flag written by
# heuristic_round_summary() and, for sessions saved before the flag existed,
# the uncertainty marker the two share (.HEURISTIC_UNCERTAINTY, moderator.R).
.is_heuristic_round <- function(m) {
  if (!is.list(m)) return(FALSE)
  isTRUE(m$heuristic) ||
    identical(as.character(m$uncertainty %||% "")[1], .HEURISTIC_UNCERTAINTY)
}

.check_extraction <- function(history) {
  if (length(history) == 0) return(NULL)
  # moderator_rounds() (synthesis_engine.R) is the one definition of "the
  # record for round r" -- the last turn of the round carries it -- shared
  # with the reports and the Moderator tab. Guarded: a malformed history must
  # degrade to "not readable", never crash the card.
  mr <- tryCatch(moderator_rounds(history), error = function(e) NULL)
  if (is.null(mr))
    return(.finding("Moderator extraction", "info",
                    "the per-round moderator records could not be read from this history"))
  if (length(mr) == 0)
    return(.finding("Moderator extraction", "info",
                    "no per-round moderator records in this session"))
  heur  <- Filter(function(z) .is_heuristic_round(z$m), mr)
  empty <- Filter(function(z) !.is_heuristic_round(z$m) &&
                    length(if (is.list(z$m)) z$m$nodes else NULL) == 0 &&
                    length(if (is.list(z$m)) z$m$edges else NULL) == 0, mr)
  if (length(heur) + length(empty) == 0)
    return(.finding("Moderator extraction", "ok",
                    sprintf("all %d rounds machine-extracted", length(mr))))
  lab <- function(z) {
    rs <- if (is.list(z$m)) as.character(z$m$heuristic_reason %||% "")[1] else ""
    if (is.na(rs) || !nzchar(rs)) sprintf("r%s", z$round) else sprintf("r%s (%s)", z$round, rs)
  }
  parts <- c(
    if (length(heur))
      paste0(paste(vapply(heur, lab, character(1)), collapse = ", "),
             " fell back to one first-sentence pseudo-claim per turn with no edges"),
    if (length(empty))
      paste0(paste(vapply(empty, function(z) sprintf("r%s", z$round), character(1)), collapse = ", "),
             " returned an extraction with no nodes or edges"))
  n_bad <- length(heur) + length(empty)
  .finding("Moderator extraction", "warn",
           sprintf("%d of %d rounds NOT machine-extracted -- %s. The knowledge graph, claim ledger and scorecard do not reflect what was argued in %s",
                   n_bad, length(mr), paste(parts, collapse = "; "),
                   if (n_bad == 1) "that round" else "those rounds"))
}

# ---- the report -------------------------------------------------------------

#' Compare what a run was configured to do with what it actually did.
#'
#' Returns list(findings, n_ok, n_warn, turns, clean). Safe on an empty debate
#' and on sessions saved before any of these fields existed -- those checks
#' report "info / not recorded" rather than a false pass.
# Cited sources exist (claim adjudication, step 3). A different test from
# .check_citations: that one flags citation MARKERS with nothing behind them;
# this one reports whether the sources the debaters named are real records.
.check_sources <- function(cae) {
  if (!is.list(cae) || is.null(cae$evidence) || !length(cae$evidence)) return(NULL)
  ss <- source_summary(cae)
  if (!isTRUE(ss$checked)) return(.finding("Cited sources exist", "info",
    sprintf("%d cited source(s) were not checked against Crossref / Semantic Scholar / OpenAlex.", ss$total)))
  b <- ss$by_status
  bad <- b[["NOT_FOUND"]] + b[["MISMATCH"]]
  .finding("Cited sources exist", if (bad > 0) "warn" else "ok",
           sprintf("%d of %d found; %d not found; %d mismatch; %d to check by hand; %d not checkable (reports, guidelines).%s",
                   b[["FOUND"]], ss$total, b[["NOT_FOUND"]], b[["MISMATCH"]], b[["POSSIBLE_MATCH"]], b[["NOT_CHECKABLE"]],
                   if (ss$abstract_contradicts > 0) sprintf(" %d abstract(s) contradict what was attributed to them.", ss$abstract_contradicts) else ""))
}

# Premature consensus (CAE step 4): did the synthesis present as established a
# claim that the adjudication did not support?
.check_premature_consensus <- function(consensus, cae) {
  if (is.null(consensus) || !cae_for_synthesis(cae)) return(NULL)
  a <- consensus$claim_audit
  if (is.null(a)) return(.finding("Consensus follows the claim adjudication", "info",
    "The consensus was written without the claim adjudication; regenerate it to check."))
  if (cae_audit_stale(cae, a)) return(.finding("Consensus follows the claim adjudication", "warn",
    "The claims were re-adjudicated after the consensus was written; regenerate the consensus."))
  if (length(a$premature)) return(.finding("Consensus follows the claim adjudication", "warn",
    sprintf("%d claim(s) presented as established without being adjudicated Supported: %s%s.", length(a$premature),
            paste(a$premature, collapse = ", "), if (length(a$premature_critical)) sprintf(" (%d critical)", length(a$premature_critical)) else "")))
  .finding("Consensus follows the claim adjudication", "ok",
           sprintf("No claim presented as established without support (%d relied on). %s of open claims disclosed in the narrative.",
                   length(a$relied), if (is.na(a$unresolved_disclosure)) "n/a" else paste0(a$unresolved_disclosure, "%")))
}

# The moderator's reasoning flags (R/argument_check.R): how many were kept, and
# how many it raised that did not check out (wrong speaker, words not in the turn).
.check_argument_flags <- function(history) {
  mods <- Filter(Negate(is.null), lapply(history %||% list(), function(h) h$moderator))
  if (!length(mods) || !any(vapply(mods, function(m) !is.null(m$argument_issues_dropped), NA))) return(NULL)
  kept <- sum(vapply(mods, function(m) length(m$argument_issues %||% list()), 0))
  drop <- sum(vapply(mods, function(m) as.numeric(m$argument_issues_dropped %||% 0), 0))
  st <- if (drop > 0 && drop >= kept) "warn" else "ok"
  .finding("Reasoning flags", st, sprintf("%d kept%s%s", kept,
    if (drop) sprintf("; %d raised by the moderator did not check out (speaker or quote not in the round) and were left out", drop) else "",
    if (st == "warn") " -- the moderator may be inventing flaws; read its flags with care" else ""))
}

# How far the question was resolved (R/resolution_check.R): the checks' warnings.
.check_resolution <- function(consensus) {
  a <- consensus$resolution_audit
  if (is.null(consensus) || is.null(a) || !exists("resolution_warnings", mode = "function")) return(NULL)
  w <- resolution_warnings(a)
  if (length(w)) return(.finding("Resolution", "warn", paste0(a$label, ". ", paste(w, collapse = " "))))
  .finding("Resolution", "ok", paste0(a$label, if (isTRUE(a$from_problem)) "; checked against the Problem tab" else "", "."))
}

# Did every dimension in play get a fair share of the debate, and did each owner take up its own
# (R/dimension_coverage.R, a word count)? settings$active_dimensions: the ticked ones.
.check_dimension_coverage <- function(history, plan, agents, cfg, active = NULL, judge = NULL) {   # judge: the AI judgement, when current
  if (is.null(plan) || !exists("dimension_coverage", mode = "function")) return(NULL)
  cv <- dimension_coverage(history, plan$dimensions, agents, cfg, active)
  if (!is.null(cv) && !is.null(judge)) cv <- dc_attach_judge(cv, judge)
  if (is.null(cv)) return(NULL)
  p <- dc_problems(cv)
  if (length(p)) return(.finding("Dimension coverage", "warn", paste0(paste(p, collapse = "; "), if (is.null(cv$judge)) " (word count; see the coverage table on the Consensus tab)" else "")))
  if (!is.null(cv$judge)) return(.finding("Dimension coverage", "ok", sprintf("all %d dimension(s) argued substantially%s (AI judgement)", length(cv$rows), if (cv$owners) ", each by its lead" else "")))
  .finding("Dimension coverage", "ok", sprintf("each of the %d dimension(s) got at least %.0f%% of an even share of the debate%s (word count)", length(cv$rows), 100 * .DC_LITTLE,
                                                if (cv$owners) ", each taken up by its lead" else ""))
}

# ---- evidence claims that name no source (the user's request, 1 Jan 2027) ----------------
# The citation check above only sees numbered markers. A debate on AI liability in India
# (AI_Regulation_P3, 28 Dec 2026) had every turn marked "clean" while one participant cited
# "access-to-justice studies ... (found in legal databases)" for a 60% figure four times and
# another wrote "cost-benefit analyses ... show" five times, neither naming a source. This finds
# such prose: a sentence that claims a body of evidence (studies / research / analyses / data ...
# show / find / suggest ...) or points to a vague place ("found in legal databases"), with nothing
# specific in it -- no year, no [n] marker, no link, no "et al.", no named report. A sentence
# that says its source is unverified ("a found lead only", "I have not read") is honest, not
# counted. A word pattern, not a fact check: it finds where to look.
.UNS_SUBJ <- "(studies|study|research|evidence|data|analyses|analysis|literature|surveys?|reports|estimates|findings|scholarship|meta-analys[ie]s|models|experience|experts|economists|scholars|statistics)"
.UNS_VERB <- "(show|shows|showed|shown|suggest|suggests|suggested|indicate|indicates|demonstrate|demonstrates|find|finds|found|confirm|confirms|reveal|reveals|prove|proves|establish|establishes|report|reports)"
.UNS_CLAIM <- paste0("\\b", .UNS_SUBJ, "\\b(?!-)[^.;!?]{0,110}?\\b", .UNS_VERB, "\\b|",
  "\\bfound in (the )?[a-z -]{0,40}(databases?|literature|commentary|research)\\b|",
  "\\baccording to (the )?(studies|research|experts|reports|data|the literature|estimates)\\b|",
  "\\bit is (well[- ])?(documented|established) that\\b|\\b(widely|well)[- ]documented\\b")
.UNS_SOURCED <- paste0("\\b(19|20)[0-9]{2}\\b|\\[[0-9]+\\]|https?://|\\bdoi\\b|\\bet al\\b|",
  "\\b[A-Z][A-Za-z&]+( [A-Z][A-Za-z&]+)* (Study|Report|Survey|Review|Index|Commission|Institute|Bank|Organisation|Organization)\\b")
.UNS_HEDGE <- "unverified|not verified|lead only|found lead|\\*found\\*|have not read|not confirmed|cannot confirm|could not verify|do not present (it|them) as verified"
# A source named NEXT TO the claim (within 60 characters either side of it):
# an organisation or publication word, an acronym that is not a method, a field or a law
# (IMA, WHO, CWC, NFHS -- not AI, RCT, or the IT Act), a title in *italics*, or authors
# ("Shanafelt, West, Tawfik"). A place ("Western Maharashtra projects") is not a source.
.UNS_ORG <- "\\b(Ministry|Commission|Institute|Council|Bank|Organi[sz]ation|Association|Journal|University|Authority|Board|Agency|Department|Court|Tribunal|Foundation|Centre|Center|Bureau|Office|Academy|Lancet|Cochrane|Nature|Science)\\b"
.UNS_ACR_STOP <- c("AI", "IT", "EU", "US", "UK", "ML", "LLM", "LLMS", "API", "APIS", "SME", "SMES", "MSME", "MSMES", "OK", "RCT", "RCTS", "GDP", "CEO", "R&D", "IP", "CE", "NGO", "NGOS", "MCH", "MMR", "NRW", "TCO", "KPI", "KPIS", "USD", "INR", "II", "III", "IV")
.uns_named <- function(win) {
  if (grepl(.UNS_ORG, win, perl = TRUE) || grepl("\\*[A-Z][^*]{3,}\\*", win, perl = TRUE) ||
      grepl("\\b[A-Z][a-z]+, [A-Z][a-z]+(,| and) [A-Z][a-z]+", win, perl = TRUE)) return(TRUE)
  acr <- regmatches(win, gregexpr("\\b[A-Z][A-Z&]{1,}[A-Za-z]*\\b(?! (Act|Rules|Code|Bill)\\b)", win, perl = TRUE))[[1]]
  any(!(toupper(acr) %in% .UNS_ACR_STOP))
}
# Saying what evidence does NOT show is the careful kind: not counted.
.UNS_NEG <- paste0("\\b(not|never|no longer|cannot|can't|don't|doesn't|fail to|fails to|yet to)\\b[^.;!?]{0,25}\\b", .UNS_VERB, "\\b")
# "No evidence suggests ..." (a negation), and evidence already named: "the cited surveys", "these studies",
# "the Fact Checker's sourced reporting" point back to sources given earlier.
.UNS_BACK <- paste0("\\b(no|cited|quoted|sourced|above|aforementioned|these|those|same|your|their)\\s+([A-Za-z'\u2019-]+\\s+){0,3}", .UNS_SUBJ, "\\b")
# A condition or a hypothetical, not a claim: "where lineage evidence shows a defect", "if the data suggest".
.UNS_COND <- paste0("\\b(where|if|when|whenever|unless|whether|until|once|should|would|could|might)\\s+([a-z-]+\\s+){0,3}", .UNS_SUBJ, "\\b")
.uns_sentences <- function(text) {
  t <- gsub("\\s+", " ", gsub("[*_]{2,}", "", as.character(text %||% "")[1]))
  unlist(strsplit(t, "(?<=[.;!?])\\s+(?=[A-Z(\"\u201c-])", perl = TRUE))
}
#' Evidence claims with no source, per turn. list(items, n, hedged, by_agent, repeats).
unsourced_claims <- function(history) {
  items <- list(); hedged <- 0L
  for (k in seq_along(history %||% list())) { h <- history[[k]]
    if (isFALSE(h$ok) || grepl("^\\[ERROR", as.character(h$text %||% "")[1])) next
    for (s in .uns_sentences(h$text)) {
      m <- regmatches(s, regexpr(.UNS_CLAIM, s, ignore.case = TRUE, perl = TRUE))
      if (!length(m) || grepl(.UNS_SOURCED, s, perl = TRUE)) next
      if (length(strsplit(s, " ", fixed = TRUE)[[1]]) < 8 || grepl(.UNS_NEG, m, ignore.case = TRUE, perl = TRUE)) next
      if (grepl(.UNS_BACK, substr(s, max(1, regexpr(m, s, fixed = TRUE) - 40), regexpr(m, s, fixed = TRUE) + 40), ignore.case = TRUE, perl = TRUE) ||
          grepl("\\b(sourced|cited) (reporting|evidence|material|figures|data)\\b", s, ignore.case = TRUE, perl = TRUE)) next
      at <- regexpr(m, s, fixed = TRUE); win <- substr(s, max(1, at - 60), at + nchar(m) + 60)   # either side: "well documented (NMC and WHO data show ...)"
      if (.uns_named(win)) next
      if (grepl(.UNS_COND, s, ignore.case = TRUE, perl = TRUE) && !grepl(paste0(.UNS_SUBJ, "[^.;!?]{0,40}\\(found in"), s, ignore.case = TRUE, perl = TRUE)) next
      if (grepl(.UNS_HEDGE, s, ignore.case = TRUE, perl = TRUE)) { hedged <- hedged + 1L; next }
      fig <- regmatches(s, gregexpr("[0-9]+(\\.[0-9]+)? ?(%|per ?cent|percent)", s, ignore.case = TRUE))[[1]]
      items <- c(items, list(list(turn = k, round = h$round %||% NA, agent = as.character(h$agent %||% "?")[1],
                                  phrase = m, figures = gsub(" ", "", tolower(fig)), sentence = s)))
    }
  }
  ag <- vapply(items, `[[`, "", "agent")
  by <- if (length(ag)) sort(table(ag), decreasing = TRUE) else integer(0)
  # the same figure in several unsourced claims by one participant ("60%" four times)
  reps <- list(); for (a in unique(ag)) { f <- unlist(lapply(items[ag == a], `[[`, "figures")); t <- table(f); t <- t[t >= 2]
    for (v in names(t)) reps <- c(reps, list(list(agent = a, figure = v, times = as.integer(t[[v]])))) }
  list(items = items, n = length(items), hedged = hedged, by_agent = stats::setNames(as.integer(by), names(by)), repeats = reps)
}
.uns_short <- function(a) sub(" \\(.*\\)$", "", a)
.check_unsourced <- function(history) {
  if (!length(history %||% list())) return(NULL)
  u <- unsourced_claims(history)
  hon <- if (u$hedged) sprintf("; %d more were honestly marked unverified", u$hedged) else ""
  if (u$n == 0) return(.finding("Unsourced claims", "ok", paste0("no claim of \"studies show\" without a named source", hon)))
  who <- paste(sprintf("%s %d", .uns_short(names(u$by_agent)), u$by_agent), collapse = ", ")
  rep <- if (length(u$repeats)) paste0("; ", paste(vapply(u$repeats, function(r) sprintf("%s used %s in %d of them", .uns_short(r$agent), r$figure, r$times), ""), collapse = "; ")) else ""
  figs <- any(vapply(u$items, function(i) length(i$figures) > 0, logical(1)))
  .finding("Unsourced claims", if (u$n >= 5 || figs) "warn" else "ok",   # a figure with no source is the risky kind (the 60% of 28 Dec)
           sprintf("%d evidence claim%s name no source (%s)%s%s -- see the list below Run Integrity", u$n, if (u$n == 1) "" else "s", who, rep, hon))
}
#' The list, for the Consensus page: each claim with its turn and speaker.
unsourced_html <- function(u) {
  if (is.null(u) || u$n == 0) return(NULL)
  h <- htmltools::tags
  hl <- function(s, m) { i <- regexpr(m, s, fixed = TRUE); if (i < 1) return(s)
    htmltools::tagList(substr(s, 1, i - 1), h$mark(m), substr(s, i + nchar(m), nchar(s))) }
  h$details(class = "small", style = "margin:-6px 0 14px 0;",
    h$summary(h$b(sprintf("Evidence claims with no source (%d)", u$n)),
              h$span(class = "text-muted", " -- claims of studies, research or analyses that name none; check them before relying on the consensus")),
    h$ul(style = "margin-top:6px;", lapply(u$items, function(i) h$li(
      h$span(class = "text-muted", sprintf("Round %s, %s: ", i$round, i$agent)), hl(i$sentence, i$phrase)))),
    h$p(class = "text-muted", style = "margin:0;", "A word pattern, not a fact check: it shows where to look. A sentence that names a year, a [n] source, a link or a named report is not listed."))
}

run_integrity <- function(history, agents = list(), cfg = NULL, kg = NULL,
                          consensus = NULL, usage_log = NULL, plan = NULL,
                          settings = list(), cae = NULL) {
  history <- history %||% list()
  f <- list(
    .check_seats(history, agents),
    .check_diversity(history),
    .check_dropped(history),
    .check_citations(history),
    .check_unsourced(history),
    .check_retrieval(history, cfg),
    .check_evidence_seats(agents, cfg),
    .check_protocol(settings, plan),
    .check_synthesis(consensus),
    .check_vocabulary(kg),
    .check_extraction(history),
    .check_cost(usage_log, cfg),
    .check_replies(usage_log),
    .check_capabilities(usage_log, cfg),
    .check_errors(history),
    .check_sources(cae),
    .check_premature_consensus(consensus, cae),
    .check_argument_flags(history),
    .check_resolution(consensus),
    .check_dimension_coverage(history, plan, agents, cfg, settings$active_dimensions, settings$dim_judge))
  f <- Filter(Negate(is.null), f)
  st <- vapply(f, function(x) x$status, character(1))
  list(findings = f, n_ok = sum(st == "ok"), n_warn = sum(st == "warn"),
       n_info = sum(st == "info"), turns = length(history),
       clean = sum(st == "warn") == 0)
}

# ---- renderers --------------------------------------------------------------

integrity_text <- function(ri) {
  if (is.null(ri) || length(ri$findings) == 0)
    return("RUN INTEGRITY\n  Nothing to check yet.\n")
  mark <- c(ok = "  ok  ", warn = "  WARN", info = "  --  ")
  lines <- c("RUN INTEGRITY",
             sprintf("  %d checks: %d ok, %d need attention%s", length(ri$findings),
                     ri$n_ok, ri$n_warn,
                     if (ri$n_info) sprintf(", %d not recorded", ri$n_info) else ""))
  for (x in ri$findings)
    lines <- c(lines, sprintf("%s %-22s %s", mark[[x$status]], x$name, x$detail))
  if (ri$clean)
    lines <- c(lines, "  This run did what it was configured to do.")
  paste(lines, collapse = "\n")
}

integrity_html <- function(ri) {
  if (is.null(ri) || length(ri$findings) == 0) return(NULL)
  col <- c(ok = "#1E8449", warn = "#C0392B", info = "#8A97A6")
  lab <- c(ok = "OK", warn = "CHECK", info = "n/a")
  rows <- lapply(ri$findings, function(x) htmltools::tags$li(
    style = "margin-bottom:4px; list-style:none;",
    htmltools::tags$span(style = paste0("display:inline-block; min-width:52px; font-weight:700;",
                                        "font-size:0.78em; color:", col[[x$status]], ";"),
                         lab[[x$status]]),
    htmltools::tags$b(x$name), " — ",
    htmltools::tags$span(class = "text-muted", x$detail)))
  htmltools::tags$div(
    class = "info-card",
    style = paste0("border-left-color:", if (ri$clean) col[["ok"]] else col[["warn"]], ";"),
    htmltools::tags$h5("Run Integrity"),
    htmltools::tags$p(style = "margin:2px 0 6px 0;",
      sprintf("%d checks · %d ok · %d need attention", length(ri$findings),
              ri$n_ok, ri$n_warn)),
    htmltools::tags$ul(style = "padding-left:0; margin-bottom:0;", rows),
    if (ri$clean) htmltools::tags$p(class = "text-muted", style = "font-size:0.85em;",
      "This run did what it was configured to do.") else NULL)
}
