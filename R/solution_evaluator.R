# =============================================================================
# solution_evaluator.R -- Option Evaluation (implementation plan step 3;
# blueprint 3.5: "Compare alternatives using Multi-Criteria Decision Analysis
# (MCDA), Pareto analysis and sensitivity testing")
# -----------------------------------------------------------------------------
#   * Options with provenance and the hypotheses (causes) they address: from the
#     Invention shortlist, the consensus's recommendations and the panel's pros
#     and cons, Root Cause's actions, a generator for the accepted causes, you.
#   * Criteria from the Problem tab's success criteria plus general ones (cost,
#     time to impact, feasibility, risk, equity); you set the weights (0-100).
#     Must-haves (the Problem tab's constraints, yours) are checked FIRST: a fail
#     removes the option from the scoring -- shown as filtered, never deleted.
#   * Two raters on different providers rate every option on every criterion,
#     1-5 (5 always = better on that criterion), with reasons. Within 1 point:
#     their mean. More apart: flagged "raters disagree", for you to settle.
#   * R does the arithmetic -- the blueprint's S_j = sum_i (w_i x r_ij) with
#     normalised weights, the Pareto set, and sensitivity: how often the leader
#     stays first when the weights vary by up to 25% (1,000 seeded draws), the
#     weight at which it loses the lead per criterion, and whether a flagged
#     rating moved by 1 changes the leader. AI never sets a score.
#   * A challenger lists the load-bearing assumptions behind the leader's
#     ratings, each tied to the cells it affects. It changes no score.
# =============================================================================

OPT_SCHEMA_VERSION <- 1L
OPT_MAX <- 10L
# General criteria offered beside the Problem tab's (plan 9.7); each editable or removable.
OPT_GENERAL <- list(
  cost = list(name = "Cost", guide = "5 = cheapest to set up and run; 1 = most expensive"),
  time = list(name = "Time to impact", guide = "5 = works soonest; 1 = slowest to show results"),
  feasibility = list(name = "Feasibility", guide = "5 = easiest to carry out with the means available; 1 = hardest"),
  risk = list(name = "Risk", guide = "5 = least risk of harm or failure; 1 = most"),
  equity = list(name = "Equity", guide = "5 = fairest across the people affected; 1 = least fair"))
OPT_DISAGREE <- 1      # raters more than this many points apart: flagged
OPT_SENS <- list(spread = 0.25, draws = 1000L, seed = 20261228L)

.opt_str <- function(x) { x <- as.character(unlist(x %||% ""))[1]; if (is.na(x)) "" else trimws(x) }
.opt_norm <- function(x) gsub("[^a-z0-9 ]", "", tolower(gsub("\\s+", " ", trimws(as.character(x)))))
.opt_clip <- function(x, n = 300) { x <- .opt_str(x); if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x }
.opt_next <- function(ids, p) { n <- suppressWarnings(as.integer(sub(paste0("^", p), "", ids[grepl(paste0("^", p, "[0-9]+$"), ids)])))
  paste0(p, if (length(n) && any(!is.na(n))) max(n, na.rm = TRUE) + 1L else 1L) }

opt_new <- function(question = "", topic = "", debate_id = "") {
  list(schema_version = OPT_SCHEMA_VERSION, question = .opt_str(question), topic = .opt_str(topic), debate_id = .opt_str(debate_id),
       created_at = Sys.time(), options = list(), criteria = list(), musts = list(), ratings = list(), must_checks = list(),
       assumptions = list(), usage = list(), notes = character(0), roles = list(), cost = NULL, rated_at = NULL)
}
opt_present <- function(o) is.list(o) && identical(o$schema_version, OPT_SCHEMA_VERSION) && is.list(o$options)

# ---- options, criteria, must-haves ----------------------------------------------------------------
opt_add_option <- function(reg, title, description = "", origin = list(source = "user", label = "You"), addresses = character(0)) {
  t <- .opt_clip(title, 160); if (!nzchar(t)) return(reg)
  dup <- Filter(function(o) identical(.opt_norm(o$title), .opt_norm(t)), reg$options)
  if (length(dup)) { attr(reg, "id") <- dup[[1]]$id; return(reg) }
  if (length(reg$options) >= OPT_MAX) { reg$notes <- c(reg$notes, paste0("Not added (", OPT_MAX, " options at most): ", t)); return(reg) }
  id <- .opt_next(names(reg$options), "O")
  reg$options[[id]] <- list(id = id, title = t, description = .opt_clip(description, 600), origin = origin,
                            addresses = unique(as.character(addresses)), assumptions = "")
  attr(reg, "id") <- id
  reg
}
# Drop the cells whose key matches; an empty list has NULL names (startsWith(NULL) is an error).
.opt_drop <- function(x, f) { k <- names(x) %||% character(0); x[!f(k)] }
opt_remove_option <- function(reg, id) {
  reg$options[[id]] <- NULL
  reg$ratings <- .opt_drop(reg$ratings, function(k) startsWith(k, paste0(id, "|")))
  reg$must_checks <- .opt_drop(reg$must_checks, function(k) startsWith(k, paste0(id, "|")))
  reg
}
opt_set_addresses <- function(reg, id, addresses) { if (!is.null(reg$options[[id]])) reg$options[[id]]$addresses <- unique(as.character(addresses)); reg }
opt_add_criterion <- function(reg, name, guide = "", weight = 50, from = "user") {
  nm <- .opt_clip(name, 120); if (!nzchar(nm)) return(reg)
  if (length(Filter(function(c) identical(.opt_norm(c$name), .opt_norm(nm)), reg$criteria))) return(reg)
  id <- .opt_next(names(reg$criteria), "C")
  reg$criteria[[id]] <- list(id = id, name = nm, guide = .opt_clip(guide, 300), weight = max(0, min(100, as.numeric(weight))), from = from)
  reg
}
opt_remove_criterion <- function(reg, id) { reg$criteria[[id]] <- NULL; reg$ratings <- .opt_drop(reg$ratings, function(k) endsWith(k, paste0("|", id))); reg }
opt_set_weight <- function(reg, id, weight) { if (!is.null(reg$criteria[[id]])) reg$criteria[[id]]$weight <- max(0, min(100, as.numeric(weight))); reg }
opt_add_must <- function(reg, text, from = "user") {
  tx <- .opt_clip(text, 200); if (!nzchar(tx)) return(reg)
  if (length(Filter(function(m) identical(.opt_norm(m$text), .opt_norm(tx)), reg$musts))) return(reg)
  id <- .opt_next(names(reg$musts), "M"); reg$musts[[id]] <- list(id = id, text = tx, from = from); reg
}
opt_remove_must <- function(reg, id) { reg$musts[[id]] <- NULL; reg$must_checks <- .opt_drop(reg$must_checks, function(k) endsWith(k, paste0("|", id))); reg }
#' Your rating overrides the raters' for that cell (marked as yours).
opt_set_rating <- function(reg, option_id, criterion_id, score) {
  k <- paste0(option_id, "|", criterion_id); r <- reg$ratings[[k]] %||% list()
  r$user <- max(1, min(5, round(as.numeric(score)))); reg$ratings[[k]] <- r; reg
}

# ---- intake -------------------------------------------------------------------------------------------
#' The Invention run's shortlisted (or active) ideas.
opt_from_inventions <- function(reg, inv) {
  if (!is.list(inv)) return(reg)
  ideas <- Filter(function(i) is.null(i$merged_into), inv$ideas %||% list())
  sl <- Filter(function(i) isTRUE(i$shortlisted), ideas); if (length(sl)) ideas <- sl
  for (i in ideas) reg <- opt_add_option(reg, i$title, i$summary, list(source = "invention", ref = .opt_str(i$idea_id), label = paste0("Invention ", .opt_str(i$idea_id))))
  attr(reg, "id") <- NULL; reg
}
#' The consensus's recommendations and the options in the panel's pros and cons.
opt_from_consensus <- function(reg, con) {
  if (!is.list(con)) return(reg)
  for (x in con$recommendations %||% list()) reg <- opt_add_option(reg, .opt_clip(x, 160), .opt_str(x), list(source = "consensus", label = "Consensus recommendation"))
  for (d in con$decision_matrix %||% list()) if (is.list(d))
    reg <- opt_add_option(reg, d$option, { j <- function(x) paste(trimws(as.character(unlist(x %||% character(0)))), collapse = "; ")   # a list of pros is kept whole
                                           paste0(if (nzchar(j(d$pros))) paste0("Pros: ", j(d$pros), ". ") else "", if (nzchar(j(d$cons))) paste0("Cons: ", j(d$cons), ".") else "") },
                          list(source = "consensus", label = "The panel's pros and cons"))
  attr(reg, "id") <- NULL; reg
}
#' Root Cause's suggested actions (fix the root cause; prevent it).
opt_from_rca <- function(reg, rca) {
  for (eid in names(rca$analyses %||% list())) {
    a <- rca$analyses[[eid]]; if (!isTRUE(a$ok)) next
    for (x in c(a$actions$root %||% character(0), a$actions$prevention %||% character(0)))
      reg <- opt_add_option(reg, x, "", list(source = "rca", ref = eid, label = paste0("Root Cause ", eid, " action")))
  }
  attr(reg, "id") <- NULL; reg
}
#' The Problem tab's success criteria (the metric and target as the rating guide)
#' and its constraints as must-haves.
opt_from_problem <- function(reg, prob) {
  a <- prob$analysis; if (is.null(a)) return(reg)
  for (cr in a$criteria %||% list()) {
    g <- paste(c(if (nzchar(.opt_str(cr$metric))) paste0("Metric: ", cr$metric), if (nzchar(.opt_str(cr$target))) paste0("target ", cr$target),
                 if (nzchar(.opt_str(cr$timeframe))) paste0("within ", cr$timeframe)), collapse = "; ")
    reg <- opt_add_criterion(reg, cr$criterion, paste0("5 = best meets it. ", g), 60, "problem")
  }
  for (k in a$scope$constraints %||% character(0)) reg <- opt_add_must(reg, k, "problem")
  if (!nzchar(reg$question)) reg$question <- .opt_str(a$statement %||% prob$original)
  reg
}
opt_add_general <- function(reg, ids = names(OPT_GENERAL)) {
  for (k in intersect(ids, names(OPT_GENERAL))) reg <- opt_add_criterion(reg, OPT_GENERAL[[k]]$name, OPT_GENERAL[[k]]$guide, 40, "general")
  reg
}

# ---- the arithmetic (no AI) ------------------------------------------------------------------------------
#' A cell's rating: yours, else the raters' mean; flagged when they disagree.
opt_cell <- function(reg, oid, cid) {
  r <- reg$ratings[[paste0(oid, "|", cid)]]
  if (is.null(r)) return(list(value = NA_real_, disagree = FALSE, user = FALSE))
  sc <- c(r$a$score %||% NA, r$b$score %||% NA); sc <- suppressWarnings(as.numeric(sc)); sc <- sc[!is.na(sc)]
  if (!is.null(r$user)) return(list(value = as.numeric(r$user), disagree = FALSE, user = TRUE, raters = sc))
  if (!length(sc)) return(list(value = NA_real_, disagree = FALSE, user = FALSE))
  list(value = mean(sc), disagree = length(sc) == 2 && abs(diff(sc)) > OPT_DISAGREE, user = FALSE, raters = sc)
}
#' Options that fail a must-have (a rater's "fail" on any of them).
opt_filtered <- function(reg) {
  ids <- names(reg$options)
  stats::setNames(lapply(ids, function(o) {
    f <- Filter(function(k) startsWith(k, paste0(o, "|")) && identical(reg$must_checks[[k]]$result, "fail"), names(reg$must_checks))
    unname(vapply(f, function(k) sub("^[^|]+\\|", "", k), "")) }), ids)
}
.opt_matrix <- function(reg) {
  os <- names(reg$options); cs <- names(reg$criteria)
  m <- matrix(NA_real_, length(os), length(cs), dimnames = list(os, cs))
  for (o in os) for (c in cs) m[o, c] <- opt_cell(reg, o, c)$value
  m
}
.opt_leader <- function(m, w) { s <- as.vector(m %*% (w / sum(w))); names(s) <- rownames(m); names(s)[which.max(s)] }
#' Scores, ranking, Pareto set and sensitivity (plan step 3.6). Options that
#' fail a must-have, or have an unrated cell, are left out of the scoring.
#' @return list(scores, ranked, pareto, dominated_by, filtered, unrated, leader, stability, flips, rating_flips, line) or NULL
opt_compute <- function(reg, weights = NULL) {
  if (!length(reg$options) || !length(reg$criteria)) return(NULL)
  w <- if (is.null(weights)) vapply(reg$criteria, function(c) as.numeric(c$weight), 0) else weights[names(reg$criteria)]
  w[is.na(w)] <- 0
  m <- .opt_matrix(reg); fl <- opt_filtered(reg)
  filtered <- names(fl)[lengths(fl) > 0]
  unrated <- setdiff(rownames(m)[apply(is.na(m), 1, any)], filtered)
  ok <- setdiff(rownames(m), c(filtered, unrated))
  out <- list(filtered = fl[filtered], unrated = unrated, weights = w, scores = NULL, ranked = character(0), pareto = character(0),
              dominated_by = list(), leader = NA_character_, tied = character(0), stability = NA_real_, flips = list(), rating_flips = character(0), line = "")
  if (!length(ok) || sum(w) <= 0) { out$line <- if (sum(w) <= 0) "Give at least one criterion a weight." else "No option can be scored yet."; return(out) }
  mm <- m[ok, , drop = FALSE]; wn <- w / sum(w)
  s <- as.vector(mm %*% wn); names(s) <- ok
  out$scores <- s; out$ranked <- names(sort(s, decreasing = TRUE)); out$leader <- out$ranked[1]
  # A tie at the top is reported as a tie: the leader is then only the first listed (2026-12-29: two
  # options scored exactly 3.583 and the line said one of them "leads").
  out$tied <- if (sum(abs(s - max(s)) < 1e-9) > 1) out$ranked[abs(s[out$ranked] - max(s)) < 1e-9] else character(0)
  # Pareto: dominated if another is at least as good on every criterion and better on one
  for (o in ok) {
    by <- Filter(function(p) p != o && all(mm[p, ] >= mm[o, ]) && any(mm[p, ] > mm[o, ]), ok)
    if (length(by)) out$dominated_by[[o]] <- by
  }
  out$pareto <- setdiff(ok, names(out$dominated_by))
  if (length(ok) >= 2) {
    # weights varied by up to +-25%, seeded so the same table always says the same
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    set.seed(OPT_SENS$seed)
    same <- 0L
    for (k in seq_len(OPT_SENS$draws)) {
      v <- w * stats::runif(length(w), 1 - OPT_SENS$spread, 1 + OPT_SENS$spread)
      if (sum(v) > 0 && identical(.opt_leader(mm, v), out$leader)) same <- same + 1L
    }
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()) else rm(".Random.seed", envir = globalenv())
    out$stability <- round(100 * same / OPT_SENS$draws)
    # flip points: per criterion, the nearest weight (0-100, others fixed) at which the leader changes
    for (c in names(w)) {
      grid <- 0:100; lead <- vapply(grid, function(x) { v <- w; v[c] <- x; if (sum(v) <= 0) NA_character_ else .opt_leader(mm, v) }, "")
      ch <- grid[!is.na(lead) & lead != out$leader]
      if (length(ch)) { at <- ch[which.min(abs(ch - w[[c]]))]; out$flips[[c]] <- list(at = at, to = lead[grid == at][1]) }
    }
    # a flagged rating moved by 1: does the leader change?
    for (o in ok) for (c in colnames(mm)) {
      cell <- opt_cell(reg, o, c); if (!isTRUE(cell$disagree)) next
      for (d in c(-1, 1)) { m2 <- mm; m2[o, c] <- max(1, min(5, m2[o, c] + d))
        if (!identical(.opt_leader(m2, w), out$leader)) { out$rating_flips <- unique(c(out$rating_flips, paste0(o, "|", c))); break } }
    }
  }
  near <- if (length(out$flips)) { c1 <- names(out$flips)[which.min(vapply(names(out$flips), function(c) abs(out$flips[[c]]$at - w[[c]]), 0))]
    sprintf("; it loses the lead to %s if the weight of %s reaches %d", out$flips[[c1]]$to, reg$criteria[[c1]]$name, as.integer(out$flips[[c1]]$at)) } else
    "; no single weight from 0 to 100 changes the leader"
  out$line <- paste0(if (length(out$tied)) paste0(paste(out$tied, collapse = " and "), " tie for the lead with ", sprintf("%.2f", s[[out$leader]]), " of 5. ", out$leader, " (", reg$options[[out$leader]]$title, ") is taken as the leader below only because it is listed first")
                     else paste0(out$leader, " (", reg$options[[out$leader]]$title, ") leads with ", sprintf("%.2f", s[[out$leader]]), " of 5"),
                     if (!is.na(out$stability)) sprintf(". It stays first in %d%% of %d random weight changes of up to %d%%%s.", as.integer(out$stability),
                                                       OPT_SENS$draws, as.integer(100 * OPT_SENS$spread), near) else ".",
                     if (length(out$rating_flips)) paste0(" A disputed rating could change the leader: ", paste(out$rating_flips, collapse = ", "), ".") else "")
  out
}
#' Solution diversity and robustness (blueprint 7), from the records.
opt_scorecard <- function(reg, res = NULL) {
  if (!opt_present(reg) || !length(reg$options)) return(NULL)
  res <- res %||% opt_compute(reg)
  kept <- setdiff(names(reg$options), names(res$filtered %||% list()))
  src <- unique(vapply(reg$options[kept], function(o) .opt_str(o$origin$source), ""))
  adr <- unique(unlist(lapply(reg$options[kept], function(o) o$addresses)))
  list(origins = length(src), causes = length(adr), stability = res$stability %||% NA,
       line = paste0("Solution diversity: ", length(kept), " options from ", length(src), " source", if (length(src) == 1) "" else "s",
                     ", addressing ", length(adr), " hypothes", if (length(adr) == 1) "is" else "es",
                     ". Robustness: ", if (is.na(res$stability %||% NA)) "not computed" else paste0("the leader stays first in ", res$stability, "% of weight changes"), "."))
}
#' Options addressing only hypotheses that are rejected or weak (plan step 3.1).
opt_weak_targets <- function(reg, hyp) {
  if (!is.list(hyp) || !length(hyp$hypotheses)) return(character(0))
  bad <- names(hyp$hypotheses)[vapply(hyp$hypotheses, function(h) h$status %in% c("REJECTED", "WEAK"), NA)]
  names(Filter(function(o) length(o$addresses) && all(o$addresses %in% bad), reg$options))
}

# ---- the calls ------------------------------------------------------------------------------------------
.opt_lang <- function(language) if (nzchar(.opt_str(language))) paste0("\nWrite every text field in ", language, " (keep ids and JSON keys in English).") else ""
.opt_lists <- function(reg, musts = FALSE) paste0(
  "OPTIONS:\n", paste(vapply(reg$options, function(o) sprintf("[%s] %s%s", o$id, o$title, if (nzchar(o$description)) paste0(" -- ", o$description) else ""), ""), collapse = "\n"),
  "\n\nCRITERIA (rate 1-5; 5 ALWAYS means better on that criterion):\n",
  paste(vapply(reg$criteria, function(c) sprintf("[%s] %s%s", c$id, c$name, if (nzchar(c$guide)) paste0(" (", c$guide, ")") else ""), ""), collapse = "\n"),
  if (musts && length(reg$musts)) paste0("\n\nMUST-HAVES (each option passes, fails or is unclear):\n",
                                         paste(vapply(reg$musts, function(m) sprintf("[%s] %s", m$id, m$text), ""), collapse = "\n")) else "")
opt_rater_messages <- function(reg, musts = FALSE, language = "") {
  sys <- paste0("You RATE OPTIONS against criteria for a multi-criteria decision analysis. Rate EVERY option on EVERY criterion from 1 to 5, ",
                "where 5 is always better on that criterion (for a cost criterion, 5 = cheapest). Give a one-line reason for each, from ",
                "what is known about the option; say 'uncertain' in the reason when you are guessing. Do NOT total, rank or recommend: ",
                "the scores are calculated from your ratings, and others rate too.",
                if (musts) " Also check each option against each MUST-HAVE: pass, fail, or unclear, with a reason. Fail only when the option clearly breaks it." else "",
                " Reply with ONLY a JSON object: {\"ratings\": [{\"option_id\": string, \"criterion_id\": string, \"score\": integer, \"reason\": string}]",
                if (musts) ", \"must_haves\": [{\"option_id\": string, \"must_id\": string, \"result\": \"pass\"|\"fail\"|\"unclear\", \"reason\": string}]" else "", "}.",
                .opt_lang(language))
  usr <- paste0("WHAT THE OPTIONS ARE FOR: ", reg$question, "\n\n", .opt_lists(reg, musts))
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}
opt_challenger_messages <- function(reg, res, language = "") {
  lead <- res$leader; ru <- if (length(res$ranked) >= 2) res$ranked[2] else ""   # [2] of one is NA, not NULL
  cells <- function(o) paste(vapply(names(reg$criteria), function(c) { r <- reg$ratings[[paste0(o, "|", c)]]
    sprintf("  [%s|%s] %s: %.1f -- %s", o, c, reg$criteria[[c]]$name, opt_cell(reg, o, c)$value, .opt_str(r$a$reason %||% r$b$reason)) }, ""), collapse = "\n")
  sys <- paste0("You are a CHALLENGER. An option leads a calculated multi-criteria ranking. List the load-bearing ASSUMPTIONS behind its ",
                "ratings -- the ones that, if wrong, would most change the result -- each tied to the cells (option|criterion) it affects, ",
                "and what would follow if it were wrong. Do not re-rate and do not recommend. Reply with ONLY a JSON object: ",
                "{\"assumptions\": [{\"assumption\": string, \"cells\": [string], \"if_wrong\": string}]}. At most 5.", .opt_lang(language))
  usr <- paste0("WHAT THE OPTIONS ARE FOR: ", reg$question, "\n\nLEADER: [", lead, "] ", reg$options[[lead]]$title, "\n", cells(lead),
                if (nzchar(ru)) paste0("\n\nRUNNER-UP: [", ru, "] ", reg$options[[ru]]$title, "\n", cells(ru)) else "")
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}
opt_generator_messages <- function(reg, causes, language = "") {
  sys <- paste0("You GENERATE INTERVENTIONS. For each accepted cause, propose up to two options that act on it -- incremental, radical or a ",
                "hybrid -- different from the options already listed. Reply with ONLY a JSON object: {\"options\": [{\"title\": string, ",
                "\"description\": string, \"addresses\": [string]}]} where addresses are the cause ids. At most 6.", .opt_lang(language))
  usr <- paste0("WHAT THE OPTIONS ARE FOR: ", reg$question, "\n\nACCEPTED CAUSES:\n", paste(sprintf("[%s] %s", names(causes), causes), collapse = "\n"),
                "\n\nOPTIONS ALREADY LISTED:\n", if (length(reg$options)) paste(vapply(reg$options, function(o) paste0("- ", o$title), ""), collapse = "\n") else "(none)")
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}
.opt_call <- function(reg, role, r, cfg, msgs, required, temperature) {
  k <- role_call(reg, role, r, cfg, msgs, required, prefix = "options", temperature = temperature, add_role = TRUE)
  list(reg = k$rec, res = k$res)
}
.opt_apply_ratings <- function(reg, parsed, slot) {
  n <- 0L
  for (x in parsed$ratings %||% list()) if (is.list(x)) {
    o <- .opt_str(x$option_id); c <- .opt_str(x$criterion_id); sc <- suppressWarnings(as.integer(.opt_str(x$score)))
    if (is.null(reg$options[[o]]) || is.null(reg$criteria[[c]]) || is.na(sc)) next
    k <- paste0(o, "|", c); r <- reg$ratings[[k]] %||% list()
    r[[slot]] <- list(score = max(1L, min(5L, sc)), reason = .opt_clip(x$reason, 240)); reg$ratings[[k]] <- r; n <- n + 1L
  }
  for (x in parsed$must_haves %||% list()) if (is.list(x)) {
    o <- .opt_str(x$option_id); m <- .opt_str(x$must_id); res <- tolower(.opt_str(x$result))
    if (is.null(reg$options[[o]]) || is.null(reg$musts[[m]]) || !res %in% c("pass", "fail", "unclear")) next
    reg$must_checks[[paste0(o, "|", m)]] <- list(result = res, reason = .opt_clip(x$reason, 240))
  }
  attr(reg, "n") <- n
  reg
}
#' Rate (rater A with the must-haves, rater B), compute, challenge.
#' `roles`: list(rater_a =, rater_b =, challenger =).
opt_rate <- function(reg, cfg, roles, language = "", progress = NULL) {
  say <- function(m) if (is.function(progress)) progress(m)
  reg$notes <- character(0)
  if (!length(reg$options) || !length(reg$criteria)) { reg$ok <- FALSE; reg$error <- "add options and criteria first"; return(reg) }
  for (k in names(reg$ratings)) { reg$ratings[[k]]$a <- NULL; reg$ratings[[k]]$b <- NULL }   # yours are kept
  reg$must_checks <- list()
  say("first rater rating the options and checking the must-haves")
  k <- .opt_call(reg, "rater a", roles$rater_a, cfg, opt_rater_messages(reg, TRUE, language), "ratings", 0.2); reg <- k$reg
  if (!is.null(k$res$parsed)) reg <- .opt_apply_ratings(reg, k$res$parsed, "a") else reg$notes <- c(reg$notes, "The first rater's reply was unusable.")
  if (!is.null(roles$rater_b)) {
    say("second rater rating the options")
    k <- .opt_call(reg, "rater b", roles$rater_b, cfg, opt_rater_messages(reg, FALSE, language), "ratings", 0.2); reg <- k$reg
    if (!is.null(k$res$parsed)) reg <- .opt_apply_ratings(reg, k$res$parsed, "b") else reg$notes <- c(reg$notes, "The second rater's reply was unusable: one rater's ratings only.")
  }
  attr(reg, "n") <- NULL
  res <- opt_compute(reg)
  if (is.null(res) || is.na(res$leader)) { reg$ok <- FALSE; reg$error <- "no option could be scored (no usable ratings)"; return(reg) }
  reg$assumptions <- list()
  if (!is.null(roles$challenger)) {
    say("challenger listing the assumptions behind the leader")
    k <- .opt_call(reg, "challenger", roles$challenger, cfg, opt_challenger_messages(reg, res, language), "assumptions", 0.3); reg <- k$reg
    for (a in utils::head(k$res$parsed$assumptions %||% list(), 5)) if (is.list(a) && nzchar(.opt_str(a$assumption)))
      reg$assumptions[[length(reg$assumptions) + 1L]] <- list(text = .opt_clip(a$assumption, 300), cells = as.character(unlist(a$cells %||% list())), if_wrong = .opt_clip(a$if_wrong, 300))
    if (is.null(k$res$parsed)) reg$notes <- c(reg$notes, "The challenger's reply was unusable: no assumptions listed.")
  }
  reg$rated_at <- Sys.time(); reg$ok <- TRUE
  reg
}
#' Options for the accepted causes (one call). `causes`: named character, id -> statement.
opt_generate <- function(reg, cfg, roles, causes, language = "", progress = NULL) {
  if (is.function(progress)) progress("generator proposing options for the accepted causes")
  k <- .opt_call(reg, "generator", roles$generator, cfg, opt_generator_messages(reg, causes, language), "options", 0.6); reg <- k$reg
  if (is.null(k$res$parsed)) { reg$ok <- FALSE; reg$error <- "the generator's reply was unusable"; return(reg) }
  for (x in utils::head(k$res$parsed$options %||% list(), 6)) if (is.list(x))
    reg <- opt_add_option(reg, x$title, x$description, list(source = "generator", label = "Generated for the accepted causes"),
                          intersect(as.character(unlist(x$addresses %||% list())), names(causes)))
  attr(reg, "id") <- NULL; reg$ok <- TRUE
  reg
}
opt_estimate <- function(cfg, roles, reg = NULL, generate = FALSE) {
  no <- max(3L, length(reg$options %||% list())); nc <- max(3L, length(reg$criteria %||% list()))
  pr <- function(r) model_price(cfg, roles[[r]]$provider %||% "", roles[[r]]$model)
  base <- 700 + 50 * no + 40 * nc
  if (generate) { usd <- price_usd(pr("generator"), base, 700); return(list(calls = 1L, low = round(usd * 0.6, 3), high = round(usd * 1.6, 3))) }
  usd <- price_usd(pr("rater_a"), base + 300, 60 * no * nc + 200) + price_usd(pr("rater_b"), base, 55 * no * nc) + price_usd(pr("challenger"), 900 + 80 * nc, 500)
  list(calls = 3L, low = round(usd * 0.6, 3), high = round(usd * 1.6, 3))
}

# ---- views ------------------------------------------------------------------------------------------------
#' The ratings and scores as HTML: a row per option (filtered ones last), a
#' column per criterion with its weight, flags for disagreement and your edits,
#' the score with a bar, the Pareto mark. Shared by the tab and the report.
opt_table_html <- function(reg, res, hyp = NULL) {
  if (is.null(res)) return("<p class='text-muted'>No options or criteria yet.</p>")
  esc <- function(x) htmltools::htmlEscape(as.character(x), attribute = TRUE)
  cs <- names(reg$criteria); wn <- if (sum(res$weights) > 0) round(100 * res$weights / sum(res$weights)) else res$weights * 0
  ord <- c(res$ranked, res$unrated, names(res$filtered)); ord <- c(ord, setdiff(names(reg$options), ord))   # rated but not scored (every weight 0) still listed
  weak <- opt_weak_targets(reg, hyp)
  head <- paste0("<tr><th>Option</th>", paste(vapply(cs, function(c) sprintf("<th style='text-align:center' title='%s'>%s<br><span style='font-weight:400;color:#6b7280'>%d%%</span></th>",
                                                                               esc(reg$criteria[[c]]$guide), esc(reg$criteria[[c]]$name), as.integer(wn[[c]])), ""), collapse = ""), "<th style='white-space:nowrap'>Score (R)</th></tr>")
  rows <- vapply(ord, function(o) {
    op <- reg$options[[o]]; f <- res$filtered[[o]]
    cells <- paste(vapply(cs, function(c) { x <- opt_cell(reg, o, c); r <- reg$ratings[[paste0(o, "|", c)]]
      tip <- paste(c(if (!is.null(r$a)) paste0("Rater 1: ", r$a$score, " -- ", r$a$reason), if (!is.null(r$b)) paste0("Rater 2: ", r$b$score, " -- ", r$b$reason),
                     if (isTRUE(x$user)) "Your rating."), collapse = " | ")
      sprintf("<td style='text-align:center;%s' title='%s'>%s%s</td>", if (isTRUE(x$disagree)) "background:#FFF4E5;" else "", esc(tip),
              if (is.na(x$value)) "&middot;" else format(round(x$value, 1), nsmall = 1), if (isTRUE(x$disagree)) " &#9873;" else if (isTRUE(x$user)) " &#9998;" else "") }, ""), collapse = "")
    sc <- if (length(f)) sprintf("<span style='color:#b42318'>Filtered: fails %s</span>", esc(paste(f, collapse = ", ")))
          else if (o %in% res$unrated) "<span style='color:#6b7280'>Not fully rated</span>"
          else if (is.null(res$scores) || !o %in% names(res$scores)) "<span style='color:#6b7280'>Not scored</span>"
          else sprintf("<span style='display:inline-block;height:9px;width:%dpx;background:#1f3a5f;border-radius:3px;vertical-align:middle'></span> %.2f%s",
                       as.integer(round(res$scores[[o]] / 5 * 80)), res$scores[[o]], if (o %in% res$pareto) " <span title='Pareto-efficient: no other option is at least as good on every criterion and better on one' style='color:#1b7a3d'>&#9733;</span>" else "")
    paste0("<tr><td><b>", o, "</b> ", esc(op$title), "<br><span style='color:#6b7280;font-size:0.85em'>", esc(.opt_str(op$origin$label)),
           if (length(op$addresses)) paste0("; addresses ", esc(paste(op$addresses, collapse = ", "))) else "",
           if (o %in% weak) " <span style='color:#b42318'>(addresses only weak or rejected hypotheses)</span>" else "", "</span></td>", cells, "<td style='white-space:nowrap'>", sc, "</td></tr>")
  }, "")
  paste0("<div style='overflow-x:auto'><table class='table table-sm dm opt-table'>", head, paste(rows, collapse = ""), "</table></div>",   # a wide table scrolls; the score stays on one line
         "<p style='color:#6b7280;font-size:0.85em'>Ratings 1-5, 5 = better on that criterion; the mean of two raters. &#9873; the raters are more than ",
         OPT_DISAGREE, " point apart (settle it) &middot; &#9998; your rating &middot; &#9733; Pareto-efficient. Hover a cell for the reasons.</p>")
}
opt_report_html <- function(reg, res, hyp = NULL, decision_html = "") {
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  sc <- opt_scorecard(reg, res)
  musts <- if (length(reg$musts)) paste0("<ul>", paste0("<li><b>", names(reg$musts), "</b> ", esc(vapply(reg$musts, function(m) m$text, "")), "</li>", collapse = ""), "</ul>") else "<p>None.</p>"
  ass <- if (length(reg$assumptions)) paste0("<ol>", paste(vapply(reg$assumptions, function(a) paste0("<li>", esc(a$text),
           if (length(a$cells)) paste0(" <span class='text-muted'>(", esc(paste(a$cells, collapse = ", ")), ")</span>") else "",
           if (nzchar(a$if_wrong)) paste0("<br>If wrong: ", esc(a$if_wrong)) else "", "</li>"), ""), collapse = ""), "</ol>") else "<p>None listed.</p>"
  paste0("<p><b>The options are for:</b> ", esc(reg$question), "</p>",
         if (!is.null(sc)) paste0("<p class='text-muted'>", esc(sc$line), "</p>") else "",
         "<h2>Ratings and scores</h2>", opt_table_html(reg, res, hyp),
         "<p><b>Sensitivity:</b> ", esc(res$line %||% ""), "</p>",
         "<h2>Must-haves</h2>", musts,
         "<h2>Assumptions behind the leader</h2>", ass,
         "<h2>Solution decision</h2>", if (nzchar(decision_html)) decision_html else "<p class='text-muted'>Not decided yet.</p>",
         "<p class='text-muted' style='font-size:0.85em'>Scores are calculated: the weighted sum of the ratings with normalised weights. AI raters gave the ratings; they did not total, rank or recommend.</p>")
}
