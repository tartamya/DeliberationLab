# =============================================================================
# tme_dashboard.R -- the Tokens tab's tables (Token Management Engine, step 3;
# docs/TME_Phase2_Specification.md section 15)
# -----------------------------------------------------------------------------
# Plain functions from a debate's plan and status (R/tme_budget.R) and ledger
# rows to the tables and lines the tab shows; the server only renders them. A count
# a provider did not report is shown as "not reported", never as zero. The tab
# is a screen for the user: none of this goes into a report.
# =============================================================================

tme_fmt_tokens <- function(x) ifelse(is.na(x), "not reported", formatC(round(x), format = "d", big.mark = ","))
tme_fmt_usd <- function(x) ifelse(is.na(x), "not known", sprintf("US$%.4f", x))
tme_fmt_share <- function(x) ifelse(is.na(x), "--", paste0(round(100 * x), "%"))

#' The run's headline lines: mode, budget, spent, remaining, calls, recovery.
tme_dash_summary <- function(plan, status) {
  if (is.null(plan)) return(c(Budget = "No debate has started yet: the budget is set when a debate starts."))
  rem_t <- plan$budget_tokens - status$spent_tokens
  kinds <- status$recovery_kinds
  kind_txt <- if (length(kinds)) paste0(" (", paste0(names(kinds), " ", as.integer(kinds), collapse = ", "), ")") else ""
  c(Mode = sprintf("%s -- budget = estimate + %s reserve, times %s", tools::toTitleCase(plan$mode),
                   tme_fmt_share(plan$reserve_share), plan$multiplier),
    Budget = sprintf("%s tokens (%s)%s", tme_fmt_tokens(plan$budget_tokens), plan$basis_tokens,
                     if (isTRUE(plan$priced)) sprintf("; %s (%s)", tme_fmt_usd(plan$budget_usd), plan$basis_usd)
                     else "; money not budgeted: a model in this debate has no price of its own"),
    Spent = sprintf("%s tokens, %s of the budget; %s%s", tme_fmt_tokens(status$spent_tokens), tme_fmt_share(status$share_tokens),
                    tme_fmt_usd(status$spent_usd),
                    if (status$unreported) sprintf("; %d call(s) reported no usage and are not counted", status$unreported) else ""),
    Remaining = if (rem_t >= 0) sprintf("%s tokens", tme_fmt_tokens(rem_t)) else sprintf("none -- %s tokens over (a warning only)", tme_fmt_tokens(-rem_t)),
    Calls = sprintf("%d calls (%d requests); %d ended incomplete", status$calls, status$requests, status$incomplete),
    Recovery = if (status$recovered) sprintf("%d call(s) recovered, %d of them complete%s", status$recovered, status$recovered_ok, kind_txt)
               else "no call needed recovery",
    Complexity = if (!is.null(plan$complexity) && exists("tme_complexity_line", mode = "function")) tme_complexity_line(plan$complexity)
                 else "not assessed")
}

#' How far the estimates were off, per purpose and model (R/tme_estimate.R).
tme_dash_accuracy <- function(ledger) {
  a <- tryCatch(tme_estimate_accuracy(ledger), error = function(e) NULL)
  if (is.null(a) || !nrow(a)) return(data.frame(Note = "No estimates recorded yet: they are kept from step 4 on, for every request."))
  data.frame(Purpose = a$purpose, Model = paste0(a$provider, " / ", a$model), Requests = as.integer(a$n),
             `Typical error` = sprintf("%.0f%%", a$median_abs_pct_error),
             Direction = ifelse(abs(a$median_pct_error) <= 10, "about right",
                                ifelse(a$median_pct_error > 0, sprintf("high by %.0f%%", a$median_pct_error),
                                       sprintf("low by %.0f%%", -a$median_pct_error))),
             check.names = FALSE, stringsAsFactors = FALSE)
}

#' Stages: allocated against spent.
tme_dash_stages <- function(plan, status) {
  s <- status$by_stage
  if (is.null(s) || !nrow(s)) return(data.frame(Stage = character(0)))
  data.frame(Stage = s$stage, Allocated = ifelse(is.na(s$allocated_tokens), "--", tme_fmt_tokens(s$allocated_tokens)),
             Spent = tme_fmt_tokens(s$spent_tokens), `Share used` = tme_fmt_share(ifelse(is.na(s$allocated_tokens) | s$allocated_tokens <= 0, NA, s$spent_tokens / s$allocated_tokens)),
             Calls = as.integer(s$calls), check.names = FALSE, stringsAsFactors = FALSE)
}

#' Agents: allocation, spent, reasoning and visible tokens, turns.
tme_dash_agents <- function(plan, status) {
  a <- status$by_agent
  if (is.null(a) || !nrow(a)) return(data.frame(Agent = character(0)))
  src <- vapply(a$agent, function(x) { v <- plan$agents$source[plan$agents$agent == x]; if (length(v)) v[1] else "" }, "")
  data.frame(Agent = a$agent, Model = paste0(a$provider, " / ", a$model),
             Allocated = ifelse(is.na(a$allocated_tokens), "--", paste0(tme_fmt_tokens(a$allocated_tokens), ifelse(src == "assumed", " *", ""))),
             Spent = tme_fmt_tokens(a$spent_tokens), `Share used` = tme_fmt_share(a$share),
             Reasoning = tme_fmt_tokens(a$reasoning_tokens), Visible = tme_fmt_tokens(a$visible_tokens),
             Turns = as.integer(a$turns), Incomplete = as.integer(a$incomplete), check.names = FALSE, stringsAsFactors = FALSE)
}

#' Providers and models: calls, tokens, cost, latency, how often replies ran
#' out of room, and whether the model has a capability record.
tme_dash_models <- function(records, cfg) {
  d <- tme_records_df(records)
  d <- d[nzchar(d$provider) & d$status != "app_cache", , drop = FALSE]
  if (!nrow(d)) return(data.frame(Provider = character(0)))
  key <- paste(d$provider, d$model, sep = "\r")
  out <- lapply(split(seq_len(nrow(d)), key), function(ix) {
    x <- d[ix, ]; p <- x$provider[1]; m <- x$model[1]
    cap <- tryCatch(tme_capability(cfg, p, m), error = function(e) NULL)
    first <- !nzchar(x$recovery_kind)                      # first requests: how often a call ran out of room
    ran_out <- sum(x$reply_status[first] %in% c("truncated_visible", "reasoning_exhausted"))
    data.frame(Provider = p, Model = m, Calls = sum(first), Requests = nrow(x),
               Tokens = tme_fmt_tokens(.tme_sum_na(ifelse(is.na(x$prompt_tokens) & is.na(x$completion_tokens), NA,
                                                          ifelse(is.na(x$prompt_tokens), 0, x$prompt_tokens) + ifelse(is.na(x$completion_tokens), 0, x$completion_tokens)))),
               Cost = tme_fmt_usd(.tme_sum_na(x$cost)),
               `Avg seconds` = if (all(is.na(x$latency_s))) "--" else sprintf("%.1f", mean(x$latency_s, na.rm = TRUE)),
               `Ran out of room` = if (any(nzchar(x$reply_status[first]))) sprintf("%d of %d", ran_out, sum(first & nzchar(x$reply_status))) else "--",
               Capabilities = if (isTRUE(cap$verified)) paste0("recorded (", cap$verified_on %||% "?", ")") else "no record: provider defaults",
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' The alerts shown so far, newest first, as a table.
tme_dash_alerts <- function(alerts) {
  if (!length(alerts)) return(data.frame(Time = character(0), Alert = character(0)))
  a <- rev(alerts)
  data.frame(Time = vapply(a, function(x) x$time %||% "", ""), Alert = vapply(a, function(x) x$text, ""), stringsAsFactors = FALSE)
}

#' What the current mode does, in a sentence (shown under the mode buttons).
tme_mode_line <- function(cfg) {
  m <- tme_mode(cfg); ms <- tme_mode_settings(cfg, m)
  lv <- function(p) { v <- tme_purpose_level(cfg, p); if (nzchar(v)) v else "--" }
  sprintf("%s: background work asks for %s reasoning (moderator %s, claim judge %s, consensus %s), only from models that reason by default and never above their own default; a reply cut off mid-text is continued at most %s; the budget is %s times the estimate plus a %s reserve.",
          tools::toTitleCase(m), lv("structured"), lv("moderation"), lv("adjudication"), lv("synthesis"),
          if (ms$max_continuations == 1) "once" else paste(ms$max_continuations, "times"), ms$budget_multiplier, tme_fmt_share(ms$reserve_share))
}
