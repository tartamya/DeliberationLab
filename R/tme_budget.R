# =============================================================================
# tme_budget.R -- a debate's token budget, what it has spent, and warnings
# (Token Management Engine, step 3; docs/TME_Phase2_Specification.md sections
# 8, 12 and 15)
# -----------------------------------------------------------------------------
# Before a debate runs, tme_debate_plan() estimates its tokens and cost: every
# turn (its fixed part, the earlier turns it is shown, its reply), the
# moderator's call each round and the consensus. A turn's reply is the
# ledger's median for that model once it has enough turns of it, otherwise an
# assumed share of the turn's token limit. The BUDGET is that estimate plus a
# recovery reserve, scaled by the mode (economy 0.6, standard 1, comprehensive
# 1.8) -- or the user's own limit, when one is set on the Tokens tab.
#
# The budget only WARNS (the user's decision, 2026-12-26): no call is ever
# refused or cut short because of it. tme_budget_status() measures the debate's
# calls against it; tme_alerts() names what crossed a threshold -- the tokens
# used (70, 85, 95% by default), the money (80, 95%, when every model is
# priced), an agent past its allocation, calls left incomplete after recovery.
# The app shows each alert once (a notification and a Run log line) and keeps
# the list on the Tokens tab.
# =============================================================================

TME_MODES <- c("economy", "standard", "comprehensive")
TME_MODE_DEFAULTS <- list(
  economy       = list(budget_multiplier = 0.6, reserve_share = 0.08, max_continuations = 1),
  standard      = list(budget_multiplier = 1.0, reserve_share = 0.10, max_continuations = 2),
  comprehensive = list(budget_multiplier = 1.8, reserve_share = 0.15, max_continuations = 3))
TME_BUDGET_DEFAULTS <- list(ledger_min_turns = 5,
                            turn_base_input = 1500, history_window = 12, moderator_base_input = 1000,
                            moderator_output = 1500, consensus_base_input = 2500, consensus_output = 4000)
TME_ALERT_DEFAULTS <- list(tokens = c(0.70, 0.85, 0.95), money = c(0.80, 0.95), agent_over_share = 1.25,
                           recovery_failures_in_row = 2)
TME_INCOMPLETE <- c("truncated_visible", "reasoning_exhausted", "failed_before_output")

# Numeric settings from config/tme.json over the defaults (vectors kept whole).
.tme_numbers_over <- function(defaults, over) {
  for (k in intersect(names(over %||% list()), names(defaults))) {
    v <- suppressWarnings(as.numeric(unlist(over[[k]])))
    if (length(v) && !anyNA(v)) defaults[[k]] <- v
  }
  defaults
}

#' The current mode: config/tme.json "mode" (the Tokens tab changes it for the session).
tme_mode <- function(cfg) { m <- .tme_str(cfg$tme$mode); if (m %in% TME_MODES) m else "standard" }
tme_mode_settings <- function(cfg, mode = tme_mode(cfg))
  .tme_numbers_over(TME_MODE_DEFAULTS[[mode]] %||% TME_MODE_DEFAULTS$standard, cfg$tme$modes[[mode]])
tme_budget_settings <- function(cfg) .tme_numbers_over(TME_BUDGET_DEFAULTS, cfg$tme$budget)
tme_alert_settings <- function(cfg) .tme_numbers_over(TME_ALERT_DEFAULTS, cfg$tme$alerts)

# ---- Estimate and budget ------------------------------------------------------------

#' Expected reply tokens (visible and reasoning) of one debate turn for a
#' model: from the ledger (R/tme_estimate.R) once it has `ledger_min_turns` turns
#' of that model -- the median, moved towards the 90th percentile by `shift`
#' (the task's complexity) -- else an assumed share of the turn's limit.
#' `ledger`: ledger rows (summarised here) or `stats`: tme_ledger_stats().
#' @return list(tokens, source = "ledger" | "assumed")
tme_turn_output <- function(cfg, provider, model, max_tokens, ledger = NULL, stats = NULL, shift = 0) {
  b <- tme_budget_settings(cfg)
  limit <- tryCatch(effective_output_tokens(cfg, provider, max_tokens, 0, model = model), error = function(e) max_tokens)
  if (is.null(stats) && is.data.frame(ledger) && exists("tme_ledger_stats", mode = "function")) stats <- tme_ledger_stats(ledger)
  os <- if (!is.null(stats) && exists("tme_output_stats", mode = "function"))
    tme_output_stats(stats, "turn", provider, model %||% "", min_rows = b$ledger_min_turns) else NULL
  if (!is.null(os) && identical(os$source, "ledger (model)")) {
    s <- max(0, min(1, shift %||% 0))
    v <- os$visible_p50 + s * (os$visible_p90 - os$visible_p50)
    r <- if ((os$reasoning_n %||% 0) >= b$ledger_min_turns && !is.na(os$reasoning_p50)) os$reasoning_p50 + s * (os$reasoning_p90 - os$reasoning_p50) else 0
    return(list(tokens = round(min(limit, v + r)), source = "ledger"))
  }
  # Not enough turns in the ledger: the per-request estimator's figure for a turn
  # (R/tme_estimate.R) -- the same number the ledger records as each turn's
  # estimate, so the budget and the estimates agree (they differed: 2026-12-27).
  e <- tryCatch(tme_estimate_call(cfg, provider, model, "turn", chars = 0, max_tokens = limit, stats = stats, shift = shift),
                error = function(e) NULL)
  list(tokens = round(min(limit, e$expected_output %||% limit)), source = "assumed")
}

# A meta call's expected output (moderator, consensus): the ledger's, for its
# purpose and model, once it has enough; else the configured figure.
.tme_meta_output <- function(cfg, purpose, meta_provider, model, default, stats, shift) {
  if (is.null(stats) || !exists("tme_output_stats", mode = "function")) return(default)
  os <- tme_output_stats(stats, purpose, meta_provider %||% "", model %||% "", min_rows = tme_budget_settings(cfg)$ledger_min_turns)
  if (is.null(os)) return(default)
  s <- max(0, min(1, shift %||% 0))
  r <- if (!is.na(os$reasoning_p50 %||% NA)) os$reasoning_p50 + s * (os$reasoning_p90 - os$reasoning_p50) else 0
  os$visible_p50 + s * (os$visible_p90 - os$visible_p50) + r
}

.tme_price <- function(cfg, model, tin, tout, provider = NULL) {
  r <- usage_rates(cfg$pricing %||% list(), model, provider)
  list(usd = (tin * r$input + tout * r$output) / 1e6 + r$request, priced = isTRUE(r$priced))
}

#' A debate's estimate, budget and allocations.
#' @param agents the seated agents (name, provider, model)
#' @param meta list(provider, model) of the moderator and consensus calls
#' @param ledger the usage ledger (usage_read()), for reply sizes seen before
#' @param limits list(tokens, usd): the user's own limits (NA: none) -- they
#'   replace the estimated budget, for the warnings only
tme_debate_plan <- function(cfg, agents, rounds, max_tokens, meta = NULL, ledger = NULL,
                            moderator = TRUE, consensus = TRUE, limits = list(), stats = NULL, complexity = NULL) {
  mode <- tme_mode(cfg); ms <- tme_mode_settings(cfg, mode); b <- tme_budget_settings(cfg)
  n <- length(agents); R <- max(1L, as.integer(rounds %||% 1L))
  if (is.null(stats) && is.data.frame(ledger) && exists("tme_ledger_stats", mode = "function")) stats <- tme_ledger_stats(ledger)
  shift <- complexity$shift %||% 0                         # a more complex task: replies nearer the 90th percentile
  ag <- lapply(agents, function(a) {
    m <- a$model %||% provider_by_id(cfg, a$provider)$default_model
    o <- tme_turn_output(cfg, a$provider, m, max_tokens, stats = stats, shift = shift)
    list(agent = a$name %||% "?", provider = a$provider %||% "", model = m %||% "", out = o$tokens, source = o$source)
  })
  outs <- vapply(ag, function(x) as.numeric(x$out), 0); avg <- if (length(outs)) mean(outs) else 0
  priced <- TRUE
  # Turns: turn k of the run (1-based) is shown min(k - 1, history_window) earlier turns.
  agent_rows <- lapply(seq_along(ag), function(i) {
    tin <- 0; tout <- 0
    for (r in seq_len(R)) { k <- (r - 1L) * n + i; tin <- tin + b$turn_base_input + min(k - 1L, b$history_window) * avg; tout <- tout + ag[[i]]$out }
    p <- .tme_price(cfg, ag[[i]]$model, tin, tout, ag[[i]]$provider); if (!p$priced) priced <<- FALSE
    data.frame(agent = ag[[i]]$agent, provider = ag[[i]]$provider, model = ag[[i]]$model, turn_output = ag[[i]]$out,
               source = ag[[i]]$source, est_tokens = tin + tout, est_usd = p$usd, stringsAsFactors = FALSE)
  })
  agents_df <- if (length(agent_rows)) do.call(rbind, agent_rows) else
    data.frame(agent = character(0), provider = character(0), model = character(0), turn_output = numeric(0),
               source = character(0), est_tokens = numeric(0), est_usd = numeric(0), stringsAsFactors = FALSE)
  mm <- meta$model %||% tryCatch(meta_default_model(cfg, meta$provider %||% ""), error = function(e) NULL) %||% ""
  mod_out <- .tme_meta_output(cfg, "moderation", meta$provider, mm, b$moderator_output, stats, shift)
  con_out <- .tme_meta_output(cfg, "synthesis", meta$provider, mm, b$consensus_output, stats, shift)
  stage <- function(name, tin, tout) {
    p <- if (tin + tout > 0) .tme_price(cfg, mm, tin, tout, meta$provider) else list(usd = 0, priced = TRUE)
    if (!p$priced) priced <<- FALSE
    data.frame(stage = name, est_tokens = tin + tout, est_usd = p$usd, stringsAsFactors = FALSE)
  }
  stages <- rbind(
    data.frame(stage = "Turns", est_tokens = sum(agents_df$est_tokens), est_usd = sum(agents_df$est_usd), stringsAsFactors = FALSE),
    if (isTRUE(moderator)) stage("Moderation", R * (b$moderator_base_input + n * avg), R * mod_out) else stage("Moderation", 0, 0),
    if (isTRUE(consensus)) stage("Consensus", b$consensus_base_input + n * R * avg, con_out) else stage("Consensus", 0, 0))
  est_t <- sum(stages$est_tokens); est_u <- sum(stages$est_usd)
  res_t <- ms$reserve_share * est_t; res_u <- ms$reserve_share * est_u
  bt <- (est_t + res_t) * ms$budget_multiplier; bu <- (est_u + res_u) * ms$budget_multiplier
  lt <- suppressWarnings(as.numeric(limits$tokens %||% NA))[1]; lu <- suppressWarnings(as.numeric(limits$usd %||% NA))[1]
  basis_t <- if (!is.na(lt) && lt > 0) { bt <- lt; "your limit" } else "estimate"
  basis_u <- if (!is.na(lu) && lu > 0) { bu <- lu; "your limit" } else "estimate"
  st <- if (est_t + res_t > 0) bt / (est_t + res_t) else 1     # allocations: the estimate scaled to the budget
  su <- if (est_u + res_u > 0) bu / (est_u + res_u) else 1
  stages$allocated_tokens <- stages$est_tokens * st; stages$allocated_usd <- stages$est_usd * su
  agents_df$allocated_tokens <- agents_df$est_tokens * st; agents_df$allocated_usd <- agents_df$est_usd * su
  list(mode = mode, multiplier = ms$budget_multiplier, reserve_share = ms$reserve_share, n_agents = n, rounds = R, max_tokens = max_tokens,
       est_tokens = est_t, est_usd = est_u, reserve_tokens = res_t * st, reserve_usd = res_u * su,
       budget_tokens = bt, budget_usd = bu, basis_tokens = basis_t, basis_usd = basis_u,
       priced = priced, stages = stages, agents = agents_df, complexity = complexity, created = Sys.time())
}

# ---- What was spent -------------------------------------------------------------------

#' The debate's calls as one data frame, from the debate meter's records
#' (rv$usage_log) or from ledger rows (usage_read()).
tme_records_df <- function(records) {
  cols <- c("call_type", "agent", "round", "provider", "model", "phase", "debate_id", "status", "prompt_tokens",
            "completion_tokens", "reasoning_tokens", "cost", "latency_s", "reply_status", "recovery_kind", "purpose", "effort_sent")
  num <- c("round", "prompt_tokens", "completion_tokens", "reasoning_tokens", "cost", "latency_s")
  if (is.data.frame(records)) {
    d <- records
    if (!"cost" %in% names(d) && "cost_usd" %in% names(d)) d$cost <- d$cost_usd
    if (!"debate_id" %in% names(d) && "context_id" %in% names(d)) d$debate_id <- d$context_id
  } else {
    one <- function(r, k) { v <- r[[k]]; if (is.null(v) || !length(v)) NA else v[1] }
    d <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) vapply(records %||% list(), function(r) as.character(one(r, k)), "")),
                       stringsAsFactors = FALSE)
  }
  for (k in setdiff(cols, names(d))) d[[k]] <- if (nrow(d)) NA else character(0)
  d <- d[, cols, drop = FALSE]
  for (k in num) d[[k]] <- suppressWarnings(as.numeric(d[[k]]))
  for (k in setdiff(cols, num)) d[[k]] <- ifelse(is.na(d[[k]]) | d[[k]] == "NA", "", as.character(d[[k]]))
  d
}

#' The stage a call belongs to, from its call type.
tme_stage_of <- function(call_type) {
  ct <- tolower(if (is.null(call_type)) character(0) else as.character(call_type))   # (no calls: no stages)
  ifelse(ct == "agent turn", "Turns",
  ifelse(startsWith(ct, "moderator"), "Moderation",
  ifelse(ct == "consensus", "Consensus",
  ifelse(grepl("claim|cae|adjudic|evidence|source|method", ct), "Claims", "Other"))))
}

#' Calls, from requests: a request with no recovery kind starts a call; the
#' recovery requests after it (continuation, reduce, retry, split...) belong to it.
#' @return data.frame(call, first, last, requests, recovered, final_status)
tme_call_groups <- function(d) {
  if (!nrow(d)) return(data.frame(call = integer(0), first = integer(0), last = integer(0), requests = integer(0),
                                  recovered = logical(0), final_status = character(0)))
  g <- cumsum(!nzchar(d$recovery_kind)); g[g == 0] <- 1L
  out <- lapply(split(seq_len(nrow(d)), g), function(ix)
    data.frame(call = g[ix[1]], first = ix[1], last = ix[length(ix)], requests = length(ix),
               recovered = any(nzchar(d$recovery_kind[ix])), final_status = d$reply_status[ix[length(ix)]], stringsAsFactors = FALSE))
  do.call(rbind, out)
}

.tme_sum_na <- function(x) if (!length(x) || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

#' The debate's spending measured against its plan.
tme_budget_status <- function(plan, records) {
  d <- tme_records_df(records)
  d$tokens <- ifelse(is.na(d$prompt_tokens) & is.na(d$completion_tokens), NA_real_,
                     ifelse(is.na(d$prompt_tokens), 0, d$prompt_tokens) + ifelse(is.na(d$completion_tokens), 0, d$completion_tokens))
  d$stage <- tme_stage_of(d$call_type)
  calls <- tme_call_groups(d)
  spent_t <- sum(d$tokens, na.rm = TRUE); spent_u <- sum(d$cost, na.rm = TRUE)
  bt <- plan$budget_tokens %||% NA_real_; bu <- plan$budget_usd %||% NA_real_
  stage_names <- unique(c(plan$stages$stage %||% character(0), "Claims", "Other"))
  by_stage <- data.frame(stage = stage_names,
    allocated_tokens = vapply(stage_names, function(s) { v <- plan$stages$allocated_tokens[plan$stages$stage == s]; if (length(v)) v else NA_real_ }, 0),
    spent_tokens = vapply(stage_names, function(s) sum(d$tokens[d$stage == s], na.rm = TRUE), 0),
    calls = vapply(stage_names, function(s) sum(d$stage[calls$first] == s), 0), stringsAsFactors = FALSE, row.names = NULL)
  by_stage <- by_stage[by_stage$calls > 0 | !is.na(by_stage$allocated_tokens), , drop = FALSE]
  pa <- plan$agents %||% data.frame(agent = character(0), allocated_tokens = numeric(0))
  agent_names <- unique(c(pa$agent, d$agent[d$call_type == "agent turn" & nzchar(d$agent)]))
  by_agent <- do.call(rbind, c(list(data.frame(agent = character(0), provider = character(0), model = character(0),
                                               allocated_tokens = numeric(0), spent_tokens = numeric(0), reasoning_tokens = numeric(0),
                                               visible_tokens = numeric(0), turns = integer(0), incomplete = integer(0), share = numeric(0),
                                               stringsAsFactors = FALSE)),
    lapply(agent_names, function(a) {
      ix <- which(d$call_type == "agent turn" & d$agent == a)
      cg <- calls[d$call_type[calls$first] == "agent turn" & d$agent[calls$first] == a, , drop = FALSE]
      al <- pa$allocated_tokens[pa$agent == a]; al <- if (length(al)) al[1] else NA_real_
      rt <- .tme_sum_na(d$reasoning_tokens[ix]); ct <- .tme_sum_na(d$completion_tokens[ix]); sp <- sum(d$tokens[ix], na.rm = TRUE)
      data.frame(agent = a, provider = if (length(ix)) d$provider[ix[length(ix)]] else (pa$provider[pa$agent == a][1] %||% ""),
                 model = if (length(ix)) d$model[ix[length(ix)]] else (pa$model[pa$agent == a][1] %||% ""),
                 allocated_tokens = al, spent_tokens = sp, reasoning_tokens = rt,
                 visible_tokens = if (is.na(rt) || is.na(ct)) NA_real_ else ct - rt,
                 turns = nrow(cg), incomplete = sum(cg$final_status %in% TME_INCOMPLETE),
                 share = if (!is.na(al) && al > 0) sp / al else NA_real_, stringsAsFactors = FALSE)
    })))
  # Calls left incomplete after recovery, counted back from the latest call.
  rf <- calls$recovered & calls$final_status %in% TME_INCOMPLETE
  streak <- 0L; for (k in rev(seq_along(rf))) { if (rf[k]) streak <- streak + 1L else break }
  list(spent_tokens = spent_t, spent_usd = spent_u, unreported = sum(d$status == "no_usage_reported"),
       share_tokens = if (!is.na(bt) && bt > 0) spent_t / bt else NA_real_,
       share_usd = if (isTRUE(plan$priced) && !is.na(bu) && bu > 0) spent_u / bu else NA_real_,
       requests = nrow(d), calls = nrow(calls), incomplete = sum(calls$final_status %in% TME_INCOMPLETE),
       recovery_requests = sum(nzchar(d$recovery_kind)), recovered = sum(calls$recovered),
       recovered_ok = sum(calls$recovered & calls$final_status == "complete"),
       recovery_kinds = table(d$recovery_kind[nzchar(d$recovery_kind)]),
       failures_in_row = streak, by_stage = by_stage, by_agent = by_agent)
}

# ---- Warnings ---------------------------------------------------------------------------

.tme_n <- function(x) formatC(round(x), format = "d", big.mark = ",")
.tme_pct <- function(x) paste0(round(100 * x), "%")

#' Alerts not yet shown: each is list(id, level = "WARN", text). `fired` holds
#' the ids already shown for this debate; each alert is shown once.
tme_alerts <- function(plan, status, cfg, fired = character(0)) {
  a <- tme_alert_settings(cfg); out <- list()
  add <- function(id, text) if (!(id %in% fired)) out[[length(out) + 1L]] <<- list(id = id, level = "WARN", text = text)
  basis <- function(b) if (identical(b, "your limit")) "your limit" else "the estimate for this debate"
  if (!is.na(status$share_tokens)) {
    hit <- a$tokens[status$share_tokens >= a$tokens]
    if (length(hit)) { th <- max(hit)
      add(paste0("tokens_", th), sprintf("This debate has used %s of its token budget (%s of %s tokens; budget from %s).",
                                         .tme_pct(status$share_tokens), .tme_n(status$spent_tokens), .tme_n(plan$budget_tokens), basis(plan$basis_tokens))) }
    if (status$share_tokens > 1) add("tokens_over", sprintf("This debate is over its token budget: %s of %s tokens. Nothing is stopped -- this is a warning only.",
                                                            .tme_n(status$spent_tokens), .tme_n(plan$budget_tokens)))
  }
  if (!is.na(status$share_usd)) {
    hit <- a$money[status$share_usd >= a$money]
    if (length(hit)) { th <- max(hit)
      add(paste0("money_", th), sprintf("This debate has spent %s of its money budget (US$%.4f of US$%.4f; budget from %s).",
                                        .tme_pct(status$share_usd), status$spent_usd, plan$budget_usd, basis(plan$basis_usd))) }
  }
  ba <- status$by_agent
  if (!is.null(ba) && nrow(ba)) for (i in which(!is.na(ba$share) & ba$share > a$agent_over_share))
    add(paste0("agent_", ba$agent[i]), sprintf("%s (%s) has used %s of its allocation (%s of %s tokens).", ba$agent[i], ba$provider[i],
                                               .tme_pct(ba$share[i]), .tme_n(ba$spent_tokens[i]), .tme_n(ba$allocated_tokens[i])))
  if (status$failures_in_row >= a$recovery_failures_in_row)
    add(paste0("recovery_", status$calls), sprintf("%d calls in a row ended incomplete even after recovery. Check the Run log: a provider may be failing, or the token limit is too small.",
                                                   status$failures_in_row))
  out
}

# ---- The user's choices (prefs/tme.json) ---------------------------------------------------

tme_prefs_file <- function() file.path(prefs_dir(), "tme.json")

#' The mode and warning limits saved on the Tokens tab (NA where none).
tme_prefs_read <- function(path = tme_prefs_file()) {
  p <- if (file.exists(path)) tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE), error = function(e) NULL) else NULL
  n <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA))[1]; if (is.na(v) || v <= 0) NA_real_ else v }
  m <- .tme_str(p$mode)
  list(mode = if (m %in% TME_MODES) m else NA_character_, warn_tokens = n(p$warn_tokens), warn_usd = n(p$warn_usd))
}

#' Save the Tokens tab's choices. Never fails the app: FALSE on a write error.
tme_prefs_write <- function(mode, warn_tokens = NA, warn_usd = NA, path = tme_prefs_file()) {
  n <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA))[1]; if (is.na(v) || v <= 0) NULL else v }
  ok <- tryCatch(suppressWarnings({
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(jsonlite::toJSON(Filter(Negate(is.null), list(mode = if (mode %in% TME_MODES) mode else "standard",
                                                                       warn_tokens = n(warn_tokens), warn_usd = n(warn_usd),
                                                                       saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))),
                                             auto_unbox = TRUE, pretty = TRUE)), path, useBytes = TRUE)
    TRUE
  }), error = function(e) FALSE)
  invisible(ok)
}
