# =============================================================================
# usage_ledger.R -- a strict, permanent record of every AI call and its cost
# -----------------------------------------------------------------------------
# Every request that reaches a provider passes through llm_chat(), which hands
# its result to usage_capture(): one ledger row per request actually made --
# retries, failovers and failed-but-billed calls included, and app-cache hits
# marked as free. Rows are appended to usage/ledger_<date>_<process>.csv (one
# file per process, so the app and its background jobs never write to the same
# file) the moment they are labelled: nothing depends on saving a session.
#
# Who labels a row:
#   * In the app, the row waits in the session's buffer until the code that made
#     the call reports it with log_usage() ("agent turn", agent, round); that call
#     names the debate it belongs to. Rows nobody claims are written as "other".
#   * In a background job or the Workbench process, the job's context (set by
#     bg_jobs.R / workbench.R) and an optional note (usage_note()) label the row,
#     and it is written at once. The app later reads the job's rows back.
# =============================================================================

LEDGER_COLS <- c("time", "process", "job_id", "context_type", "context_id", "context_label", "phase",
                 "call_type", "agent", "round", "provider", "model", "status", "usage_reported",
                 "prompt_tokens", "cached_prompt_tokens", "completion_tokens", "reasoning_tokens",
                 "rate_input", "rate_cached_input", "rate_output", "rate_request", "priced", "cost_usd",
                 "started", "latency_s", "attempts",              # call timings (2026-12-23)
                 "cost_source",                                   # provider | rates | recomputed (2026-12-23)
                 # Token Management Engine (2026-12-26): what the call was for, the
                 # reasoning effort sent, how the reply ended, and -- for a request
                 # made to recover a call -- what kind (continuation, reduce, retry,
                 # split, json_retry); the output tokens the request allowed.
                 "purpose", "effort_sent", "reply_status", "finish_raw", "recovery_kind", "grant_tokens",
                 # ... and its estimate before it was sent (step 4, R/tme_estimate.R): the
                 # prompt's characters and script, the input and output tokens expected.
                 "prompt_chars", "script", "est_input_tokens", "est_output_tokens")

.USAGE <- new.env()
.USAGE$ctx <- NULL        # a background job's / Workbench run's context; NULL in the app
.USAGE$note <- NULL       # list(call_type, agent, round) for the next calls in a job process
.USAGE$route <- NULL      # the app's router: function(row) TRUE when it buffered the row
.USAGE$process <- "app"

#' Folder of the ledger files; DELIB_USAGE_DIR overrides (the tests use a temp folder).
usage_dir <- function(app_dir = if (exists("APP_DIR")) get("APP_DIR") else getwd())
  Sys.getenv("DELIB_USAGE_DIR", unset = file.path(app_dir, "usage"))
# "_v2" to "_v5": the columns grew (call timings 2026-12-23; the Token
# Management Engine's 2026-12-26, twice); a new file name means a new header,
# never rows appended under an older file's header. usage_read() reads them all.
.usage_file <- function()
  file.path(usage_dir(), sprintf("ledger_%s_%s_%d_v5.csv", format(Sys.Date()), .USAGE$process, Sys.getpid()))

#' Price rates for a model: the model's own entry, or `_default` (priced = FALSE).
usage_rates <- function(pricing, model, provider = NULL) {
  # Local servers (Ollama, GPT4All) cost nothing whatever the model is called:
  # their names are the installed tags ("llama3.1:8b"), which no price key
  # matched, so local calls were billed at the _default rate (found 2026-12-27).
  if (length(provider) == 1 && !is.na(provider) && provider %in% as.character(unlist(pricing$free_providers %||% list())))
    return(list(input = 0, cached_input = 0, cache_write = 0, output = 0, request = 0, priced = TRUE))
  own <- if (!is.null(model) && length(model) == 1 && !is.na(model)) pricing$models[[model]] else NULL
  r <- own %||% pricing[["_default"]] %||% list(input = 0, output = 0)
  num <- function(x, d) { v <- suppressWarnings(as.numeric(x %||% d)); if (length(v) != 1 || is.na(v)) d else v }
  inp <- num(r$input, 0)
  # cache_write: the rate for prompt tokens WRITTEN to a provider's cache (only
  # Claude reports them); absent, 1.25x input -- Claude's 5-minute write rate
  # (platform.claude.com prompt-caching, read 2026-12-28) -- so never understated.
  list(input = inp, cached_input = num(r$cached_input, inp), cache_write = num(r$cache_write, inp * 1.25), output = num(r$output, 0),
       request = num(r$request, 0), priced = !is.null(own))
}

.num1 <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA)); if (length(v) != 1) NA_real_ else v }
.tme_col <- function(x) { v <- as.character(unlist(x %||% ""))[1]; if (is.na(v)) "" else substr(v, 1, 60) }
#' The cost of one request at given rates: the prompt (the cached part at the
#' cached rate), the output, and the per-request fee. Unknown counts count as 0.
.cost_at_rates <- function(r, prompt_tokens, completion_tokens, cached_prompt_tokens = 0, cache_write_tokens = 0) {
  z <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA))[1]; if (is.na(v)) 0 else v }
  p <- z(prompt_tokens); o <- z(completion_tokens); c0 <- min(z(cached_prompt_tokens), p)
  w <- min(z(cache_write_tokens), p - c0)                                # written to the cache (Claude)
  ((p - c0 - w) * r$input + c0 * r$cached_input + w * (r$cache_write %||% r$input) + o * r$output) / 1e6 + r$request
}

#' One ledger row for one request. `usage` is llm_api's normalised usage list
#' (prompt_tokens, completion_tokens, cached_prompt_tokens, reasoning_tokens);
#' `app_cached` = served from the app's own response cache (nothing billed).
usage_row <- function(pricing, provider, model, usage, app_cached = FALSE, ok = TRUE, ctx = NULL, note = NULL,
                      timing = NULL, tme = NULL) {
  u <- usage %||% list()
  pt <- .num1(u$prompt_tokens); ct <- .num1(u$completion_tokens)
  cpt <- .num1(u$cached_prompt_tokens); rt <- .num1(u$reasoning_tokens)
  reported <- !is.na(pt) || !is.na(ct)
  r <- usage_rates(pricing %||% list(), model, provider)
  # A failed call that reported nothing was not billed (an error response); a
  # successful one that reported nothing has an UNKNOWN cost -- NA, and flagged.
  cost <- if (isTRUE(app_cached)) 0 else if (!reported) (if (isTRUE(ok)) NA_real_ else 0) else .cost_at_rates(r, pt, ct, cpt, .num1(u$cache_write_tokens))
  # The provider's own charge, when it reports one, is the record (xAI); the
  # rates are the fallback. cost_source says which.
  pc <- .num1(u$provider_cost_usd)
  cost_source <- if (isTRUE(app_cached) || (!reported && is.na(pc))) "" else if (!is.na(pc)) "provider" else "rates"
  if (!is.na(pc) && !isTRUE(app_cached)) cost <- pc
  status <- if (isTRUE(app_cached)) "app_cache" else if (!reported) (if (isTRUE(ok)) "no_usage_reported" else "failed")
            else if (isTRUE(ok)) "billed" else "failed_billed"
  ctx <- ctx %||% list(); note <- note %||% list()
  data.frame(
    time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), process = .USAGE$process, job_id = as.character(ctx$job_id %||% ""),
    context_type = as.character(ctx$context_type %||% ""), context_id = as.character(ctx$context_id %||% ""),
    context_label = substr(gsub("[\r\n]+", " ", as.character(ctx$context_label %||% "")), 1, 120),
    phase = as.character(ctx$phase %||% ""),
    call_type = as.character(note$call_type %||% ctx$call_type %||% ""), agent = as.character(note$agent %||% ""),
    round = .num1(note$round), provider = as.character(provider %||% ""), model = as.character(model %||% ""),
    status = status, usage_reported = reported,
    prompt_tokens = pt, cached_prompt_tokens = cpt, completion_tokens = ct, reasoning_tokens = rt,
    rate_input = r$input, rate_cached_input = r$cached_input, rate_output = r$output, rate_request = r$request,
    priced = r$priced, cost_usd = cost,
    # call timings: when the request started, its wall time in seconds, HTTP attempts
    started = if (inherits(timing$started, "POSIXt")) format(timing$started, "%Y-%m-%d %H:%M:%OS3") else NA_character_,
    latency_s = if (is.numeric(timing$latency)) round(timing$latency, 3) else NA_real_,
    attempts = if (is.numeric(timing$attempts)) as.numeric(timing$attempts) else NA_real_,
    cost_source = cost_source,
    purpose = .tme_col(tme$purpose), effort_sent = .tme_col(tme$effort_sent), reply_status = .tme_col(tme$reply_status),
    finish_raw = .tme_col(tme$finish_raw), recovery_kind = .tme_col(tme$recovery_kind), grant_tokens = .num1(tme$grant_tokens),
    prompt_chars = .num1(tme$prompt_chars), script = .tme_col(tme$script),
    est_input_tokens = .num1(tme$est_input_tokens), est_output_tokens = .num1(tme$est_output_tokens),
    stringsAsFactors = FALSE)
}

#' Append rows to this process's ledger file. Never fails the caller: a write
#' error returns FALSE (the app also keeps the rows in the debate's record).
usage_write <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(invisible(TRUE))
  f <- .usage_file()
  ok <- tryCatch({
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    new <- !file.exists(f)
    utils::write.table(rows[, LEDGER_COLS, drop = FALSE], f, sep = ",", row.names = FALSE, col.names = new,
                       append = !new, qmethod = "double", fileEncoding = "UTF-8", na = "")
    TRUE
  }, error = function(e) FALSE)
  invisible(ok)
}

#' Called by llm_chat() for every request it made (and every app-cache hit).
usage_capture <- function(pricing, provider, model, usage, app_cached = FALSE, ok = TRUE, timing = NULL, tme = NULL) {
  row <- tryCatch(usage_row(pricing, provider, model, usage, app_cached, ok, .USAGE$ctx, .USAGE$note, timing, tme),
                  error = function(e) NULL)
  if (is.null(row)) return(invisible(NULL))
  # Each captured request gets a sequence number (returned, and on the row), so
  # the app can match a log_usage() call to its own rows.
  .USAGE$seq <- (.USAGE$seq %||% 0) + 1; s <- .USAGE$seq
  attr(row, "ledger_seq") <- s
  if (is.null(.USAGE$ctx) && is.function(.USAGE$route) && isTRUE(tryCatch(.USAGE$route(row), error = function(e) FALSE)))
    return(invisible(s))                                      # the app labels and writes it
  usage_write(row)
  invisible(s)
}

#' In a job process: label the calls that follow ("invention ideas", agent, round).
usage_note <- function(call_type = NULL, agent = NULL, round = NULL)
  .USAGE$note <- list(call_type = call_type, agent = agent, round = round)

#' Run `expr` under a job's context (bg_jobs.R, workbench.R); restores the previous one.
with_usage_context <- function(ctx, expr) {
  old_ctx <- .USAGE$ctx; old_note <- .USAGE$note; old_proc <- .USAGE$process
  .USAGE$ctx <- ctx; .USAGE$note <- NULL
  if (!is.null(ctx$process)) .USAGE$process <- ctx$process
  on.exit({ .USAGE$ctx <- old_ctx; .USAGE$note <- old_note; .USAGE$process <- old_proc }, add = TRUE)
  force(expr)
}

#' Read the ledger (all files, or those changed since `since`), as one data frame.
usage_read <- function(dir = usage_dir(), since = NULL) {
  fs <- list.files(dir, pattern = "^ledger_.*[.]csv$", full.names = TRUE)
  if (!is.null(since)) fs <- fs[file.mtime(fs) >= since - 5]
  empty <- as.data.frame(stats::setNames(replicate(length(LEDGER_COLS), character(0), simplify = FALSE), LEDGER_COLS),
                         stringsAsFactors = FALSE)
  if (!length(fs)) return(.usage_types(empty))
  parts <- lapply(fs, function(f) tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                                                            na.strings = "", fileEncoding = "UTF-8"),
                                           error = function(e) NULL))
  parts <- Filter(function(p) is.data.frame(p) && nrow(p), parts)
  if (!length(parts)) return(.usage_types(empty))
  parts <- lapply(parts, function(p) { for (k in setdiff(LEDGER_COLS, names(p))) p[[k]] <- NA_character_; p[, LEDGER_COLS] })
  d <- .usage_types(do.call(rbind, parts))
  if (!is.null(.USAGE$pricing)) d <- usage_correct_legacy(d, .USAGE$pricing)
  d
}

#' Rows written before 2026-12-23 (no cost_source) for Grok: xAI reports its
#' reasoning tokens outside completion_tokens, and the app then billed only the
#' completion -- at grok-4.5 rates that were also wrong ($3/$15 for $2/$6).
#' Here, at read time (the files are never rewritten), such a row's output
#' becomes completion + reasoning and its cost is recomputed at today's rates;
#' cost_source says "recomputed". Other providers' rows are left as written.
usage_correct_legacy <- function(d, pricing) {
  if (!nrow(d)) return(d)
  fix <- which(d$provider == "grok" & !nzchar(d$cost_source) & d$status %in% c("billed", "failed_billed") &
               !is.na(d$completion_tokens))
  for (i in fix) {
    r <- usage_rates(pricing, d$model[i], d$provider[i])
    rt <- if (is.na(d$reasoning_tokens[i])) 0 else d$reasoning_tokens[i]
    d$completion_tokens[i] <- d$completion_tokens[i] + rt
    p <- if (is.na(d$prompt_tokens[i])) 0 else d$prompt_tokens[i]
    c0 <- if (is.na(d$cached_prompt_tokens[i])) 0 else min(d$cached_prompt_tokens[i], p)
    d$cost_usd[i] <- ((p - c0) * r$input + c0 * r$cached_input + d$completion_tokens[i] * r$output) / 1e6 + r$request
    d$rate_input[i] <- r$input; d$rate_cached_input[i] <- r$cached_input; d$rate_output[i] <- r$output
    d$rate_request[i] <- r$request; d$priced[i] <- r$priced; d$cost_source[i] <- "recomputed"
  }
  d
}
.usage_types <- function(d) {
  nums <- c("round", "prompt_tokens", "cached_prompt_tokens", "completion_tokens", "reasoning_tokens",
            "rate_input", "rate_cached_input", "rate_output", "rate_request", "cost_usd", "latency_s", "attempts", "grant_tokens",
            "prompt_chars", "est_input_tokens", "est_output_tokens")
  for (k in nums) d[[k]] <- suppressWarnings(as.numeric(d[[k]]))
  for (k in c("usage_reported", "priced")) d[[k]] <- as.logical(d[[k]])
  for (k in setdiff(LEDGER_COLS, c(nums, "usage_reported", "priced")))
    d[[k]] <- ifelse(is.na(d[[k]]), "", as.character(d[[k]]))
  d
}

#' One line per context (debate, invention run, ...): calls, tokens, cost, and
#' how many calls had no reported usage or no price of their own.
usage_summary <- function(d) {
  if (!nrow(d)) return(data.frame(context_type = character(0), context_id = character(0), context_label = character(0),
                                  first = character(0), calls = integer(0), prompt_tokens = numeric(0),
                                  completion_tokens = numeric(0), cost_usd = numeric(0), unreported = integer(0),
                                  failed = integer(0), unpriced = integer(0), stringsAsFactors = FALSE))
  key <- paste(d$context_type, d$context_id, sep = "\r")
  out <- lapply(split(seq_len(nrow(d)), key), function(ix) {
    x <- d[ix, ]
    lab <- x$context_label[nzchar(x$context_label)]
    data.frame(context_type = x$context_type[1], context_id = x$context_id[1], context_label = if (length(lab)) lab[length(lab)] else "",
               first = min(x$time), calls = nrow(x), prompt_tokens = sum(x$prompt_tokens, na.rm = TRUE),
               completion_tokens = sum(x$completion_tokens, na.rm = TRUE), cost_usd = sum(x$cost_usd, na.rm = TRUE),
               unreported = sum(x$status == "no_usage_reported"), failed = sum(x$status %in% c("failed", "failed_billed")),
               unpriced = sum(!x$priced & x$status != "app_cache", na.rm = TRUE), stringsAsFactors = FALSE)
  })
  s <- do.call(rbind, out)
  s[order(s$first, decreasing = TRUE), , drop = FALSE]
}

#' A ledger row as the debate meter's record (rv$usage_log): the fields the
#' older code reads (call_type ... cost) plus the strict breakdown.
usage_row_to_record <- function(row) {
  list(call_type = row$call_type, agent = if (nzchar(row$agent)) row$agent else NA, round = row$round,
       provider = row$provider, model = row$model, prompt_tokens = row$prompt_tokens,
       completion_tokens = row$completion_tokens, cached = identical(row$status, "app_cache"), cost = row$cost_usd,
       cached_prompt_tokens = row$cached_prompt_tokens, reasoning_tokens = row$reasoning_tokens,
       status = row$status, usage_reported = isTRUE(row$usage_reported), priced = isTRUE(row$priced),
       rate_input = row$rate_input, rate_cached_input = row$rate_cached_input, rate_output = row$rate_output,
       debate_id = row$context_id, phase = row$phase, time = row$time,
       started = row$started %||% NA_character_, latency_s = row$latency_s %||% NA_real_, attempts = row$attempts %||% NA_real_,
       purpose = row$purpose %||% "", effort_sent = row$effort_sent %||% "", reply_status = row$reply_status %||% "",
       finish_raw = row$finish_raw %||% "", recovery_kind = row$recovery_kind %||% "", grant_tokens = row$grant_tokens %||% NA_real_,
       est_output_tokens = row$est_output_tokens %||% NA_real_)
}
