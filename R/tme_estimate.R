# =============================================================================
# tme_estimate.R -- how many tokens a call will take, learnt from the ledger,
# and how complex a task is (Token Management Engine, step 4;
# docs/TME_Phase2_Specification.md section 7)
# -----------------------------------------------------------------------------
# * Input tokens = characters x tokens-per-character, fitted per model and
#   script (Latin, Devanagari, other) from the ledger's own calls -- prompt
#   tokens as billed over the prompt's characters -- once there are enough,
#   else per provider, else a prior from config/tme.json (the Devanagari prior is
#   an assumption until the ledger has its calls).
# * A reply's visible size and its reasoning: the 50th and 90th percentiles of
#   the ledger's first requests for that purpose and model, then that purpose
#   and provider, then a default for the purpose. A model that reasons but
#   reports no reasoning tokens is assumed to reason a multiple of its visible
#   reply set by the effort; the estimate says so.
# * The complexity classifier scores a task by its STRUCTURE -- sub-questions,
#   dimensions, agents, rounds, evidence, options compared, outputs required --
#   never by its length, which only sizes the input. A more complex task's
#   replies are expected nearer the ledger's 90th percentile than its median.
# Every request's estimate goes into the ledger beside what it actually took,
# and tme_estimate_accuracy() reports how far off the estimates were.
# Estimates never change what is sent: they size budgets and warnings.
# =============================================================================

TME_SCRIPTS <- c("latin", "devanagari", "other")
TME_ESTIMATE_DEFAULTS <- list(
  tokens_per_char = list(latin = 0.25, devanagari = 0.6, other = 0.4), min_ratio_rows = 30, min_output_rows = 10,
  output_defaults = list(turn = 900, structured = 1200, moderation = 1500, adjudication = 1500, synthesis = 3000, compression = 800),
  effort_factor = list(none = 0, minimal = 0.25, low = 0.5, medium = 1, high = 2, xhigh = 3, max = 4),
  reserve_pct = 0.15, stats_max_age_s = 600, message_overhead_tokens = 8)
TME_COMPLEXITY_DEFAULTS <- list(
  weights = list(sub_questions = 0.15, dimensions = 0.15, agents = 0.10, rounds = 0.10, evidence = 0.15,
                 comparison = 0.10, expected_output = 0.15, purpose_depth = 0.10),
  caps = list(sub_questions = 5, dimensions = 6, agents = 7, rounds = 5, evidence = 3, comparison = 4,
              expected_output = 5, purpose_depth = 3),
  percentile_shift = list(low = 0, medium = 0.25, high = 0.5, `very high` = 0.75))
TME_PURPOSE_DEPTH <- c(structured = 0, compression = 0, moderation = 1, turn = 2, adjudication = 3, synthesis = 3)

# config/tme.json over the defaults, one level of named lists deep.
.tme_over <- function(defaults, over) {
  for (k in intersect(names(over %||% list()), names(defaults))) {
    if (is.list(defaults[[k]])) {
      for (j in names(over[[k]])) { v <- suppressWarnings(as.numeric(unlist(over[[k]][[j]]))[1]); if (!is.na(v)) defaults[[k]][[j]] <- v }
    } else { v <- suppressWarnings(as.numeric(unlist(over[[k]]))[1]); if (!is.na(v)) defaults[[k]] <- v }
  }
  defaults
}
tme_estimate_settings <- function(cfg) .tme_over(TME_ESTIMATE_DEFAULTS, cfg$tme$estimate)
tme_complexity_settings <- function(cfg) .tme_over(TME_COMPLEXITY_DEFAULTS, cfg$tme$complexity)

#' The script most of a text is written in: "devanagari", "other" (any other
#' non-Latin letters) or "latin".
tme_script <- function(text) {
  cp <- utf8ToInt(enc2utf8(paste(text %||% "", collapse = " ")))
  if (anyNA(cp)) cp <- cp[!is.na(cp)]
  letters <- cp[cp > 64 & !(cp %in% c(91:96, 123:191))]
  if (!length(letters)) return("latin")
  dev <- mean(letters >= 0x0900 & letters <= 0x097F); other <- mean(letters > 0x024F) - dev
  if (dev >= 0.3) "devanagari" else if (other >= 0.3) "other" else "latin"
}

#' The purpose of an older ledger row (written before the purpose column), from its call type.
tme_purpose_of <- function(call_type) {
  ct <- tolower(if (is.null(call_type)) character(0) else as.character(call_type))
  ifelse(ct == "agent turn", "turn",
  ifelse(startsWith(ct, "moderator"), "moderation",
  ifelse(ct == "consensus", "synthesis",
  ifelse(grepl("judge|adjudic", ct), "adjudication", "structured"))))
}

# ---- What the ledger has seen -------------------------------------------------------

.tme_q <- function(x, p) if (!length(x)) NA_real_ else as.numeric(stats::quantile(x, p, names = FALSE, type = 7))

#' Summaries of the ledger the estimator works from: tokens per character by
#' model and script, and reply sizes by purpose and model. Only first requests
#' (not recovery requests) that were billed with usage reported count.
tme_ledger_stats <- function(ledger) {
  empty <- list(ratio = data.frame(provider = character(0), model = character(0), script = character(0), chars = numeric(0),
                                   tokens = numeric(0), n = integer(0), stringsAsFactors = FALSE),
                output = data.frame(purpose = character(0), provider = character(0), model = character(0), n = integer(0),
                                    visible_p50 = numeric(0), visible_p90 = numeric(0), reasoning_n = integer(0),
                                    reasoning_p50 = numeric(0), reasoning_p90 = numeric(0), stringsAsFactors = FALSE),
                rows = 0L, built = Sys.time())
  if (!is.data.frame(ledger) || !nrow(ledger)) return(empty)
  col <- function(k, d = NA) if (k %in% names(ledger)) ledger[[k]] else rep(d, nrow(ledger))
  num <- function(k) suppressWarnings(as.numeric(col(k)))
  d <- data.frame(provider = as.character(col("provider", "")), model = as.character(col("model", "")),
                  status = as.character(col("status", "billed")), rk = as.character(col("recovery_kind", "")),
                  purpose = as.character(col("purpose", "")), call_type = as.character(col("call_type", "")),
                  script = as.character(col("script", "")), chars = num("prompt_chars"),
                  pt = num("prompt_tokens"), ct = num("completion_tokens"), rt = num("reasoning_tokens"), stringsAsFactors = FALSE)
  d$rk[is.na(d$rk)] <- ""; d$purpose[is.na(d$purpose)] <- ""; d$script[is.na(d$script) | !nzchar(d$script)] <- "latin"
  d$purpose <- ifelse(nzchar(d$purpose), d$purpose, tme_purpose_of(d$call_type))
  d <- d[d$status == "billed" & !nzchar(d$rk) & nzchar(d$provider), , drop = FALSE]
  if (!nrow(d)) return(empty)
  r <- d[!is.na(d$chars) & d$chars > 0 & !is.na(d$pt) & d$pt > 0, , drop = FALSE]
  ratio <- if (nrow(r)) do.call(rbind, lapply(split(r, paste(r$provider, r$model, r$script, sep = "\r")), function(x)
    data.frame(provider = x$provider[1], model = x$model[1], script = x$script[1], chars = sum(x$chars), tokens = sum(x$pt),
               n = nrow(x), stringsAsFactors = FALSE))) else empty$ratio
  o <- d[!is.na(d$ct), , drop = FALSE]
  output <- if (nrow(o)) do.call(rbind, lapply(split(o, paste(o$purpose, o$provider, o$model, sep = "\r")), function(x) {
    rr <- x$rt[!is.na(x$rt)]
    vis <- ifelse(is.na(x$rt), x$ct, pmax(0, x$ct - x$rt))       # visible = output less reasoning where reported
    data.frame(purpose = x$purpose[1], provider = x$provider[1], model = x$model[1], n = nrow(x),
               visible_p50 = .tme_q(vis, 0.5), visible_p90 = .tme_q(vis, 0.9), reasoning_n = length(rr),
               reasoning_p50 = .tme_q(rr, 0.5), reasoning_p90 = .tme_q(rr, 0.9), stringsAsFactors = FALSE)
  })) else empty$output
  rownames(ratio) <- NULL; rownames(output) <- NULL
  list(ratio = ratio, output = output, rows = nrow(d), built = Sys.time())
}

.TME_EST <- new.env()
#' The ledger summaries, re-read at most every stats_max_age_s (the last 90
#' days of ledger files). Never fails: an empty summary on any error.
tme_stats_cached <- function(cfg, force = FALSE) {
  age <- tme_estimate_settings(cfg)$stats_max_age_s
  dir <- tryCatch(usage_dir(), error = function(e) "")
  ok <- !force && !is.null(.TME_EST$stats) && identical(.TME_EST$dir, dir) &&
        as.numeric(difftime(Sys.time(), .TME_EST$stats$built, units = "secs")) < age
  if (ok) return(.TME_EST$stats)
  s <- tryCatch(tme_ledger_stats(usage_read(since = Sys.time() - 90 * 86400)), error = function(e) tme_ledger_stats(NULL))
  .TME_EST$stats <- s; .TME_EST$dir <- dir
  s
}

# ---- One call ---------------------------------------------------------------------------

#' Tokens per character for a model and script: the model's own ratio, then
#' the provider's, then the prior. @return list(ratio, source)
tme_token_ratio <- function(cfg, provider, model, script = "latin", stats = NULL) {
  es <- tme_estimate_settings(cfg); r <- stats$ratio
  if (is.data.frame(r) && nrow(r)) {
    m <- r[r$provider == provider & r$model == (model %||% "") & r$script == script, , drop = FALSE]
    if (nrow(m) && sum(m$n) >= es$min_ratio_rows) return(list(ratio = sum(m$tokens) / sum(m$chars), source = "ledger (model)"))
    p <- r[r$provider == provider & r$script == script, , drop = FALSE]
    if (nrow(p) && sum(p$n) >= es$min_ratio_rows) return(list(ratio = sum(p$tokens) / sum(p$chars), source = "ledger (provider)"))
  }
  list(ratio = es$tokens_per_char[[script]] %||% es$tokens_per_char$latin, source = if (script == "devanagari") "assumed" else "prior")
}

#' The ledger's reply sizes for a purpose and model, then for the purpose and
#' provider: the first group with `min_rows` requests, or NULL.
tme_output_stats <- function(stats, purpose, provider, model, min_rows = 10) {
  o <- stats$output
  if (!is.data.frame(o) || !nrow(o)) return(NULL)
  m <- o[o$purpose == purpose & o$provider == provider & o$model == (model %||% ""), , drop = FALSE]
  if (nrow(m) && m$n[1] >= min_rows) return(c(as.list(m[1, ]), source = "ledger (model)"))
  p <- o[o$purpose == purpose & o$provider == provider, , drop = FALSE]
  if (nrow(p) && sum(p$n) >= min_rows) {
    w <- p$n / sum(p$n); wr <- ifelse(is.na(p$reasoning_p50), 0, p$reasoning_n)
    return(list(purpose = purpose, provider = provider, model = "", n = sum(p$n),
                visible_p50 = sum(w * p$visible_p50), visible_p90 = sum(w * p$visible_p90), reasoning_n = sum(p$reasoning_n),
                reasoning_p50 = if (sum(wr)) sum(wr * ifelse(is.na(p$reasoning_p50), 0, p$reasoning_p50)) / sum(wr) else NA_real_,
                reasoning_p90 = if (sum(wr)) sum(wr * ifelse(is.na(p$reasoning_p90), 0, p$reasoning_p90)) / sum(wr) else NA_real_,
                source = "ledger (provider)"))
  }
  NULL
}

#' The estimate for one call. `chars`: the prompt's characters; `script`: as
#' tme_script(); `effort`: the reasoning level sent (NA: none or the default);
#' `max_tokens`: the call's output limit; `shift`: 0 (the median) to 1 (the
#' 90th percentile) -- from the task's complexity.
#' @return list(input, visible_p50, visible_p90, reasoning_p50, reasoning_p90,
#'   reserve, expected, expected_output, grant_target, *_source)
tme_estimate_call <- function(cfg, provider, model, purpose = "structured", chars = 0, script = "latin",
                              effort = NA, max_tokens = NA, stats = NULL, shift = 0, min_rows = NULL, messages = 1) {
  es <- tme_estimate_settings(cfg)
  cap <- tryCatch(tme_capability(cfg, provider, model), error = function(e) NULL)
  tr <- tme_token_ratio(cfg, provider, model, script, stats)
  # A ratio fitted from the ledger already includes each message's fixed tokens
  # (role markers, the provider's own wrapping); a prior does not: add them.
  input <- ceiling(chars * tr$ratio) + if (startsWith(tr$source, "ledger")) 0 else es$message_overhead_tokens * max(1, messages)
  os <- tme_output_stats(stats, purpose, provider, model, min_rows %||% es$min_output_rows)
  if (!is.null(os)) { v50 <- os$visible_p50; v90 <- os$visible_p90; vsrc <- os$source }
  else { v50 <- es$output_defaults[[purpose]] %||% es$output_defaults$structured; v90 <- 1.6 * v50; vsrc <- "default" }
  lvl <- .tme_str(effort); if (!nzchar(lvl)) lvl <- .tme_str(cap$reasoning$default)
  thinks <- isTRUE(cap$thinks_by_default) || (nzchar(.tme_str(effort)) && !identical(.tme_str(effort), "none"))
  if (!thinks) { r50 <- 0; r90 <- 0; rsrc <- "does not reason" }
  else if (!is.null(os) && (os$reasoning_n %||% 0) >= (min_rows %||% es$min_output_rows) && !is.na(os$reasoning_p50)) {
    r50 <- os$reasoning_p50; r90 <- os$reasoning_p90; rsrc <- os$source }
  else { f <- es$effort_factor[[if (nzchar(lvl)) lvl else "medium"]] %||% 1; r50 <- v50 * f; r90 <- v90 * f; rsrc <- "assumed" }
  shift <- max(0, min(1, shift %||% 0))
  v <- v50 + shift * (v90 - v50); r <- r50 + shift * (r90 - r50)
  reserve <- max((v90 + r90) - (v + r), es$reserve_pct * (v + r))
  lim <- c(suppressWarnings(as.numeric(max_tokens)), cap$max_output %||% NA,
           if (!is.na(cap$context_window %||% NA)) cap$context_window - input - 768 else NA)
  lim <- lim[!is.na(lim)]
  out_cap <- if (length(lim)) max(1, min(lim)) else Inf
  list(input = input, visible_p50 = v50, visible_p90 = v90, reasoning_p50 = r50, reasoning_p90 = r90,
       visible = v, reasoning = r, reserve = reserve, expected = input + min(v + r, out_cap),
       expected_output = min(v + r, out_cap), grant_target = min(v + r + reserve, out_cap),
       input_source = tr$source, output_source = vsrc, reasoning_source = rsrc)
}

# ---- How far off the estimates were -------------------------------------------------------

#' Per purpose and model: requests with an estimate, the median absolute
#' percentage error of the estimated output against the output billed, and
#' whether estimates ran high or low (median signed error).
tme_estimate_accuracy <- function(ledger) {
  out <- data.frame(purpose = character(0), provider = character(0), model = character(0), n = integer(0),
                    median_abs_pct_error = numeric(0), median_pct_error = numeric(0), stringsAsFactors = FALSE)
  if (!is.data.frame(ledger) || !nrow(ledger) || !all(c("est_output_tokens", "completion_tokens") %in% names(ledger))) return(out)
  est <- suppressWarnings(as.numeric(ledger$est_output_tokens)); act <- suppressWarnings(as.numeric(ledger$completion_tokens))
  rk <- if ("recovery_kind" %in% names(ledger)) ledger$recovery_kind else ""; rk[is.na(rk)] <- ""
  ok <- !is.na(est) & !is.na(act) & act > 0 & !nzchar(rk) & ledger$status == "billed"
  if (!any(ok)) return(out)
  d <- data.frame(purpose = ledger$purpose[ok], provider = ledger$provider[ok], model = ledger$model[ok],
                  err = (est[ok] - act[ok]) / act[ok], stringsAsFactors = FALSE)
  res <- do.call(rbind, lapply(split(d, paste(d$purpose, d$provider, d$model, sep = "\r")), function(x)
    data.frame(purpose = x$purpose[1], provider = x$provider[1], model = x$model[1], n = nrow(x),
               median_abs_pct_error = 100 * stats::median(abs(x$err)), median_pct_error = 100 * stats::median(x$err),
               stringsAsFactors = FALSE)))
  rownames(res) <- NULL
  res[order(-res$n), , drop = FALSE]
}

# ---- Complexity ---------------------------------------------------------------------------

#' How complex a task is, from its structure.
#' @param task list(topic, details, dimensions = n, agents = n, rounds = n,
#'   evidence = n (claim adjudication on, a Source Auditor seated, citations
#'   asked for...), options = n compared, outputs = n required outputs,
#'   criteria = n success criteria, deliverable = TRUE when one is asked for,
#'   purpose)
#' @return list(score 0-1, level, features = named counts, shift)
tme_classify <- function(task, cfg = NULL) {
  cs <- tme_complexity_settings(cfg %||% list())
  txt <- paste(task$topic %||% "", task$details %||% "", sep = "\n")
  qmarks <- lengths(regmatches(txt, gregexpr("?", txt, fixed = TRUE)))
  enum <- lengths(regmatches(txt, gregexpr("(^|\n)[[:space:]]*([0-9]{1,2}[.)]|[-*\u2022])[[:space:]]+[^\n]", txt)))
  vs <- lengths(regmatches(tolower(txt), gregexpr("\\b(compare|comparing|versus|vs\\.?|or)\\b", tolower(txt), perl = TRUE)))
  n <- function(x) { v <- suppressWarnings(as.numeric(x %||% 0))[1]; if (is.na(v)) 0 else v }
  f <- c(sub_questions = qmarks + enum,
         dimensions = n(task$dimensions), agents = n(task$agents), rounds = n(task$rounds), evidence = n(task$evidence),
         comparison = max(n(task$options), min(vs, 2)),                 # named options, else words of comparison (at most 2)
         expected_output = n(task$outputs) + n(task$criteria) + as.numeric(isTRUE(task$deliverable)),
         purpose_depth = TME_PURPOSE_DEPTH[[task$purpose %||% "turn"]] %||% 2)
  score <- sum(vapply(names(f), function(k) (cs$weights[[k]] %||% 0) * min(f[[k]] / max(1, cs$caps[[k]] %||% 1), 1), 0))
  level <- if (score < 0.25) "low" else if (score < 0.5) "medium" else if (score < 0.75) "high" else "very high"
  list(score = round(score, 3), level = level, features = f, shift = cs$percentile_shift[[level]] %||% 0)
}

#' The classifier's verdict in a line, for the Tokens tab.
tme_complexity_line <- function(cx) {
  if (is.null(cx)) return("not assessed")
  f <- cx$features
  sprintf("%s (score %.2f): %d sub-question(s), %d dimension(s), %d agent(s), %d round(s), %d evidence signal(s), %d option(s) compared, %d output(s) or criteria required",
          cx$level, cx$score, f[["sub_questions"]], f[["dimensions"]], f[["agents"]], f[["rounds"]], f[["evidence"]],
          f[["comparison"]], f[["expected_output"]])
}
