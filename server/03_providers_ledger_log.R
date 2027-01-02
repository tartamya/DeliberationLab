# server/03_providers_ledger_log.R -- the meta provider and model pickers, fallbacks, the token/cost ledger and the Run log.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # Provider used for planner / moderator / consensus meta-calls.
  # A provider picker and its model picker (merged 2026-12-25: eight tabs had
  # their own copy): when the provider changes, its models are offered with a
  # fast one preselected and the thinking ones marked (meta_model_choices). The
  # getter returns the chosen model if it belongs to the chosen provider, else
  # NULL -- the provider's fast default -- e.g. while the picker catches up.
  model_picker <- function(provider_id, model_id) {
    observeEvent(input[[provider_id]], {
      mc <- meta_model_choices(cfg, input[[provider_id]])
      updateSelectInput(session, model_id, choices = mc$choices, selected = mc$selected)
    })
    function() {
      p <- input[[provider_id]] %||% ""; m <- input[[model_id]] %||% ""
      if (nzchar(m) && nzchar(p) && m %in% provider_models(cfg, p)$models) m else NULL
    }
  }
  meta_key <- reactive(resolve_api_key(cfg, input$meta_provider, rv$ui_keys))
  meta_model <- model_picker("meta_provider", "meta_model")

  # Ordered fallback providers (with keys) for the meta-calls, so a failed/timed-
  # out meta provider (e.g. Sarvam) hands off to a working one before dropping to
  # the heuristic. Same priority as agent failover (DeepSeek first = cheapest),
  # excluding the primary and `local` (slow/unreliable for structured JSON).
  meta_fallbacks <- function(primary) {
    keyed  <- keyed_now()
    pri    <- PROVIDER_PRIORITY
    # Exclude local and perplexity: neither is suited to the structured-JSON meta
    # calls (local is slow; perplexity's web models aren't tuned for strict JSON
    # and bill a per-request search fee).
    ranked <- c(intersect(pri, keyed),
                setdiff(intersect(provider_ids(cfg), keyed), c(pri, "local", "gpt4all", "perplexity")))
    ranked <- setdiff(ranked, c(primary, "local", "gpt4all", "perplexity"))
    lapply(ranked, function(p) list(provider = p, key = resolve_api_key(cfg, p, rv$ui_keys)))
  }

  # Model override map from the Debate Setup selectors (provider_id -> model).
  model_for <- function(provider_id) {
    v <- input[[paste0("model_", provider_id)]]
    if (is.null(v) || !nzchar(v)) NULL else v
  }

  # ---- strict token/cost ledger (R/usage_ledger.R) ------------------------
  # llm_chat() records every request it made into this session's buffer; the
  # code that made the call then reports it with log_usage(), which LABELS those
  # rows (call type, agent, round, and the debate or job they belong to), writes
  # them to the permanent ledger and -- for the debate's own calls -- adds them to
  # the debate's meter. So one logical call that took a JSON retry or a failover
  # is recorded as the two or three requests it really was, each at its own
  # provider's price.
  session$userData$usage_pending <- new.env()
  session$userData$usage_pending$rows <- list()
  # Which record a call belongs to, by its type.
  usage_ctx_for <- function(call_type) {
    topic <- isolate(input$topic) %||% ""
    if (call_type %in% PREP_CALL_TYPES)
      return(list(context_type = "debate", context_id = isolate(rv$next_debate_id), context_label = topic, phase = "preparation"))
    if (startsWith(call_type, "topic"))
      return(list(context_type = "topic_finder", context_id = paste0("topics-", format(Sys.Date())),
                  context_label = isolate(tf$doc_name) %||% "", phase = ""))
    if (startsWith(call_type, "invention"))
      return(list(context_type = "invention", context_id = inv_usage_id(), context_label = isolate(rv$inv$type) %||% "", phase = ""))
    if (call_type %in% c("key test", "other"))
      return(list(context_type = "maintenance", context_id = "maintenance", context_label = call_type, phase = ""))
    list(context_type = "debate", context_id = isolate(rv$debate_id) %||% isolate(rv$next_debate_id), context_label = topic,
         phase = if (isTRUE(isolate(rv$running))) "run" else "after run")
  }
  # Label rows, write them to the ledger, add the debate's to its meter, and show
  # each request in the Run log (level "API").
  usage_commit <- function(rows, write = TRUE) {
    if (!length(rows)) return(invisible())
    df <- do.call(rbind, rows)
    if (write && !isTRUE(usage_write(df))) log_event("WARN", "The usage ledger could not be written (usage/); the debate's record keeps these calls.")
    for (k in seq_len(nrow(df))) {
      x <- df[k, ]
      if (identical(x$context_type, "debate") && x$context_id %in% c(isolate(rv$debate_id), isolate(rv$next_debate_id)))
        rv$usage_log <- c(isolate(rv$usage_log), list(usage_row_to_record(x)))
      det <- paste0(x$call_type, if (!is.na(x$round)) paste0(" R", x$round) else "", if (nzchar(x$agent)) paste0(" [", x$agent, "]") else "")
      toks <- if (!isTRUE(x$usage_reported)) " | usage NOT reported" else
        sprintf(" | %s+%s tok%s", format(x$prompt_tokens, big.mark = ","), format(x$completion_tokens, big.mark = ","),
                if (!is.na(x$cached_prompt_tokens) && x$cached_prompt_tokens > 0) sprintf(" (%s cached in)", format(x$cached_prompt_tokens, big.mark = ",")) else "")
      money <- switch(x$status, app_cache = " | from the app's cache, free", failed = " | failed, not billed",
                      if (!is.na(x$cost_usd)) sprintf(" | $%.5f%s", x$cost_usd, if (!isTRUE(x$priced)) " (model not priced: default rate)" else "") else "")
      log_event("API", paste0(det, " | ", x$provider, "/", x$model, if (x$status == "failed_billed") " | FAILED but billed" else "", toks, money))
    }
    invisible()
  }
  log_usage <- function(call_type, provider, model, usage, cached, agent = NA, round = NA, ctx = NULL) {
    ctx <- ctx %||% usage_ctx_for(call_type)
    note <- list(call_type = call_type, agent = if (is.na(agent)) NULL else as.character(agent),
                 round = if (is.na(round)) NULL else round)
    if (isTRUE(attr(usage, "not_sent", exact = TRUE))) return(invisible())   # no request was made (missing key)
    buf <- session$userData$usage_pending
    seq <- attr(usage, "ledger_seq", exact = TRUE)
    if (is.numeric(seq)) {
      # This call's own row, and any retries made before it -- never a later
      # call's (several calls can be made before the first is logged).
      take <- vapply(buf$rows, function(r) { s <- attr(r, "ledger_seq", exact = TRUE); !is.numeric(s) || s <= seq }, NA)
      rows <- buf$rows[take]; buf$rows <- buf$rows[!take]
      if (!length(rows)) return(invisible())                  # already claimed (logged twice)
    } else { rows <- buf$rows; buf$rows <- list() }
    if (length(rows)) {
      rows <- lapply(rows, function(r) {
        for (k in c("context_type", "context_id", "context_label", "phase")) r[[k]] <- as.character(ctx[[k]] %||% "")
        r$call_type <- call_type; r$agent <- note$agent %||% ""; r$round <- if (is.null(note$round)) NA_real_ else as.numeric(note$round)
        r })
    } else {
      # Nothing was captured (the call bypassed llm_chat, e.g. a stubbed model in
      # the tests, or a job whose own rows are missing): record what was reported.
      if (is.null(usage) && !isTRUE(cached) && is.null(model)) return(invisible())
      rows <- list(usage_row(cfg$pricing, provider, model, usage, app_cached = isTRUE(cached), ok = TRUE, ctx = ctx, note = note))
    }
    usage_commit(rows)
  }
  # Rows nobody labelled (a call with no log_usage after it) are written as "other"
  # rather than lost.
  observe({
    invalidateLater(5000, session)
    buf <- session$userData$usage_pending
    if (length(buf$rows)) { rows <- buf$rows; buf$rows <- list()
      ctx <- usage_ctx_for("other")
      usage_commit(lapply(rows, function(r) { r$context_type <- ctx$context_type; r$context_id <- ctx$context_id
                                              r$context_label <- "unlabelled call"; r$call_type <- "other"; r })) }
  })
  # A background job's calls were written to the ledger by the job itself:
  # read them back (for the debate's meter and the Run log); if the job wrote none
  # (it bypassed llm_chat), record what it reported instead.
  record_job_usage <- function(kind, reported) {
    job <- job_last[[kind]]
    rows <- if (!is.null(job$usage_ctx)) tryCatch({
      d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL) else NULL
    if (!is.null(rows) && nrow(rows)) {
      # already in the ledger: meter and Run log only
      usage_commit(lapply(seq_len(nrow(rows)), function(k) rows[k, ]), write = FALSE)
      return(invisible())
    }
    for (u in reported) log_usage(u$call_type %||% job$label %||% "job", u$provider, u$model, u$usage, u$cached,
                                  round = u$round %||% NA, ctx = job$usage_ctx)
  }
  inv_usage_id <- function() {
    inv <- isolate(rv$inv)
    if (!is.null(inv$created_at)) paste0("invention-", format(inv$created_at, "%Y%m%d-%H%M%S")) else "invention"
  }

  # Append an entry to the Run log (Debate Setup tab). level is
  # "ERROR" | "WARN" | "INFO" | "API" (API = per-call trace, not counted as an
  # issue in the summary). Bounded to the most recent 400 entries.
  # Report the input load of a turn's prompt to the run log, just before it is
  # sent. Uses llm_count_tokens -- the same estimator llm_chat uses for its
  # context-window guard -- so the number here and the one that can reject a
  # request are always the same. Split into system/user because they grow for
  # different reasons: the system block is persona + rules (roughly fixed), the
  # user block carries the topic, background and the rolling history window.
  log_prompt_load <- function(agent, round, msgs) {
    part <- function(role) {
      txt <- vapply(Filter(function(m) identical(m$role, role), msgs),
                    function(m) as.character(m$content %||% ""), character(1))
      llm_count_tokens(txt)
    }
    sys_t <- part("system"); usr_t <- part("user"); tot <- sys_t + usr_t
    prov <- provider_by_id(cfg, agent$provider)
    ctx  <- suppressWarnings(as.numeric(prov$context_window %||% NA))
    pct  <- if (!is.na(ctx) && ctx > 0) paste0(" = ", round(100 * tot / ctx), "% of ",
                                               format(ctx, big.mark = ","), " ctx") else ""
    msg <- sprintf("Prompt load R%d [%s] %s/%s | ~%s in (sys %s + user %s)%s",
                   round, agent$name, agent$provider, agent$model %||% "?",
                   format(tot, big.mark = ","), format(sys_t, big.mark = ","),
                   format(usr_t, big.mark = ","), pct)
    # Crowding the window is worth a warning: the output budget gets squeezed
    # first (effective_output_tokens), and past the window the call is refused.
    if (!is.na(ctx) && tot > 0.75 * ctx) log_event("WARN", paste0(msg, " -- nearing the context window"))
    else log_event("API", msg)
  }

  # Why a meta call was handed on, for the failover log lines. A rate limit, a
  # timeout and a model that cannot hold JSON all produce the same "failed over"
  # line without this.
  failover_reason <- function(res) {
    f <- res$failovers %||% character(0)
    if (length(f) == 0) "" else paste0(" Reason -- ", paste(f, collapse="; "))
  }

  log_event <- function(level, msg) {
    entry <- list(time = format(Sys.time(), "%H:%M:%S"), level = level, msg = as.character(msg))
    rv$run_log <- c(rv$run_log, list(entry))
    if (length(rv$run_log) > 400) rv$run_log <- utils::tail(rv$run_log, 400)
  }

