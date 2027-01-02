# server/19_replicates.R -- Consensus > Replicates: the same debate run again.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Replicates (R/replicates.R) -------------------------------------------------
  # The same debate run again by the app's own loop (start_run) and synthesis
  # (generate_consensus), so every repeat follows exactly the same procedure. The
  # original run's state -- and any work done on it -- is put aside first and put
  # back afterwards; the repeats are kept in rv$replicates and saved with the debate.
  repl <- reactiveValues(active = FALSE, target = 0L, runs = list(), base = NULL, cancel = FALSE, phase = "", stage = "", settings = NULL, usage = list())
  rep_env <- new.env()   # the overall progress bar in the corner (a shiny::Progress, not reactive)
  # How far the whole set has got: finished repeats plus the share of the current one
  # (its turns, then its synthesis). Reactive: it follows the turns as they arrive.
  rep_fraction <- function() {
    reps <- max(1L, repl$target - 1L); done <- max(0L, length(repl$runs) - 1L)
    expected <- max(1, length(rv$agents) * suppressWarnings(as.numeric(input$n_rounds %||% 1)), na.rm = TRUE)
    turns <- if (identical(repl$stage, "deliberating")) min(length(rv$history), expected) else if (identical(repl$stage, "starting")) 0 else expected
    f <- switch(repl$stage, deliberating = 0.9 * turns / expected, synthesising = 0.95, comparing = 1, 0)
    overall <- if (identical(repl$stage, "comparing")) 0.99 else min(0.99, (done + f) / reps)
    label <- if (identical(repl$stage, "comparing")) "comparing the runs"
             else sprintf("repeat %d of %d -- %s", min(done + 1L, reps), reps,
                          switch(repl$stage, synthesising = "writing its synthesis", starting = "starting",
                                 sprintf("turn %d of %d under way", as.integer(min(turns + 1, expected)), as.integer(expected))))
    list(overall = overall, label = label)
  }
  rep_take_state <- function() isolate(setNames(lapply(REP_STATE_FIELDS, function(k) rv[[k]]), REP_STATE_FIELDS))
  rep_put_state <- function(s) for (k in names(s)) rv[[k]] <- s[[k]]
  rep_record_now <- function(label) isolate(rep_run_record(label, rv$history, rv$consensus, rv$usage_log, rv$debate_id, rv$agents))
  rep_settings_now <- function() isolate(list(mode = input$mode %||% "", rounds = input$n_rounds, moderator = input$moderator %||% "",
    objective = input$objective %||% "", meta = paste0(input$meta_provider %||% "", " / ", meta_model() %||% "default"),
    seats = vapply(rv$agents, function(a) paste0(a$name %||% "?", "@", a$provider %||% "?"), "")))
  rep_busy_job <- function() { k <- Filter(job_running, c("cae", "rca", "hyp", "opt", "inv", "prob", "tf")); if (length(k)) k[1] else "" }
  observeEvent(input$run_replicates, {
    if (isTRUE(repl$active)) return(showNotification("Replicates are already running.", type = "warning"))
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before running replicates."))
    if (is.null(rv$consensus) || !length(rv$history))
      return(step_block("The repeats are compared with this debate's consensus: run the deliberation and generate the consensus first.",
                        c(DELIB_STEPS, "Consensus tab: Generate Consensus.")))
    if (nzchar(rep_busy_job())) return(step_block("A background job is running for this debate. Wait for it to finish, or stop it, before running replicates."))
    # The repeats must be the same debate: the topic box and the number of rounds as this run had them.
    wt <- trimws(rv$work_topic %||% "")
    if (nzchar(wt) && !identical(trimws(input$topic %||% ""), wt))
      return(step_block(paste0("The topic box no longer matches this debate's topic (\"", wt, "\"). Put it back before running replicates, so that the repeats are the same debate.")))
    ran <- max(vapply(rv$history, function(h) suppressWarnings(as.numeric(h$round %||% 0)), 0), na.rm = TRUE)
    want <- suppressWarnings(as.numeric(input$n_rounds %||% NA))
    if (!isTRUE(input$auto_stop) && is.finite(ran) && !is.na(want) && want != ran)
      return(step_block(sprintf("This debate ran %d round%s, but the Rounds setting is now %d. Set it back to %d before running replicates, so that the repeats are the same debate.",
                                as.integer(ran), if (ran == 1) "" else "s", as.integer(want), as.integer(ran))))
    n <- suppressWarnings(as.integer(input$rep_n)); if (!length(n) || is.na(n) || n < 1) n <- 1L; n <- min(n, REP_MAX_EXTRA)
    repl$base <- rep_take_state(); repl$usage <- list()
    repl$runs <- list(rep_record_now("Run 1 (original)"))
    repl$target <- n + 1L; repl$cancel <- FALSE; repl$settings <- rep_settings_now(); repl$active <- TRUE
    rep_env$prog <- shiny::Progress$new(session, min = 0, max = 1); rep_env$prog$set(message = "Replicates", detail = "starting", value = 0)
    log_event("INFO", sprintf("Replicates: %d more run%s of this debate started.", n, if (n == 1) "" else "s"))
    # Launched a moment later, not here: the first turn is a model call that can take a minute,
    # and run inside this click the page could not show the progress bar until it returned --
    # it looked frozen (the user, 1 Jan 2027). Returning first lets the page draw the bar.
    repl$stage <- "starting"
    later::later(function() if (!session_closed()) shiny::withReactiveDomain(session, isolate(rep_launch_next())), delay = 0.3)
  })
  # Started by a later::later callback after each repeat, where there is NO reactive
  # context: every read of a reactive value must be isolated, or Shiny stops the app
  # ("Can't access reactive value 'running' outside of reactive consumer" -- found by
  # the user, 31 Dec 2026; testServer runs callbacks in a reactive context, so the tests
  # did not see it). The whole body is therefore inside isolate().
  rep_launch_next <- function() isolate({
    if (isTRUE(repl$cancel)) return(rep_finish("stopped"))
    k <- length(repl$runs) + 1L
    repl$phase <- sprintf("run %d of %d: deliberating", k, repl$target); repl$stage <- "deliberating"
    start_run(sprintf("Replicate %d of %d", k, repl$target))
    if (!isTRUE(rv$running)) rep_finish("the run could not start; see the Run log")
  })
  # A run has ended: synthesise it, keep it, and start the next or compare.
  observeEvent(rv$running, {
    if (!isTRUE(repl$active) || isTRUE(rv$running)) return()
    k <- length(repl$runs) + 1L
    if (isTRUE(rv$stop_requested) || isTRUE(repl$cancel)) return(rep_finish("stopped"))
    if (!length(rv$history)) return(rep_finish(sprintf("run %d produced no turns", k)))
    repl$phase <- sprintf("run %d of %d: synthesising", k, repl$target); repl$stage <- "synthesising"
    ok <- tryCatch(generate_consensus(), error = function(e) { log_event("ERROR", paste("Replicate synthesis:", conditionMessage(e))); FALSE })
    if (!isTRUE(ok) || is.null(rv$consensus)) return(rep_finish(sprintf("the synthesis of run %d failed", k)))
    repl$usage <- c(repl$usage, Filter(function(r) identical(r$debate_id, rv$debate_id), rv$usage_log))
    repl$runs <- c(repl$runs, list(rep_record_now(sprintf("Run %d", k))))
    if (length(repl$runs) < repl$target && !isTRUE(repl$cancel))
      later::later(function() if (!session_closed()) shiny::withReactiveDomain(session, isolate(rep_launch_next())), delay = 0)   # nothing more once the browser has gone
    else rep_finish()
  }, ignoreInit = TRUE)
  # Compare the runs (two or more), put the original run back, keep the repeats' costs on the meter.
  rep_finish <- function(aborted = "") {
    isolate({
      base <- repl$base; cur <- rv$debate_id
      if (!is.null(base) && !identical(cur, base$debate_id) && !any(vapply(repl$usage, function(r) identical(r$debate_id, cur), NA)))
        repl$usage <- c(repl$usage, Filter(function(r) identical(r$debate_id, cur), rv$usage_log))   # a stopped run's calls cost too
      runs <- repl$runs; rep <- NULL; al <- NULL
      if (length(runs) >= 2) {
        repl$stage <- "comparing"
        items <- rep_items(runs)
        al <- withProgress(message = "Comparing the runs...", value = 0.5,
                           rep_align(cfg, items, input$meta_provider, meta_key(), model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider)))
        if (!isTRUE(al$ok)) log_event("WARN", paste0("Replicates: the grouping call failed (", al$error %||% "?", "); items were grouped by shared words."))
        themes <- rep_validate_themes(if (isTRUE(al$ok)) al$themes else rep_group_lexical(items), items)
        rep <- list(runs = runs, agreement = replicate_agreement(runs, themes, method = if (isTRUE(al$ok)) "model" else "words"),
                    settings = repl$settings, at = Sys.time(), aborted = aborted)
      }
      if (!is.null(base)) rep_put_state(base)
      if (length(repl$usage)) rv$usage_log <- c(rv$usage_log, repl$usage)   # each under its own debate id
      if (!is.null(al$usage)) log_usage("replicate comparison", al$provider %||% input$meta_provider, al$model, al$usage, FALSE)
      if (!is.null(rep)) rv$replicates <- rep
      n_done <- length(runs)
      repl$active <- FALSE; repl$base <- NULL; repl$runs <- list(); repl$usage <- list(); repl$phase <- ""; repl$cancel <- FALSE; repl$stage <- ""
      if (!is.null(rep_env$prog)) { try(rep_env$prog$close(), silent = TRUE); rep_env$prog <- NULL }
      msg <- if (!is.null(rep)) sprintf("Replicates %s: %d runs compared.", if (nzchar(aborted)) paste0("stopped (", aborted, ")") else "done", n_done)
             else sprintf("Replicates stopped (%s) before a repeat was finished; this debate is unchanged.", if (nzchar(aborted)) aborted else "no runs")
      log_event(if (nzchar(aborted)) "WARN" else "INFO", msg)
      showNotification(msg, type = if (nzchar(aborted)) "warning" else "message", duration = 10)
      announce(msg)
    })
    go_tab("Consensus"); nav_select("consensus_pages", "Replicates")
  }
  observeEvent(input$stop_replicates, {
    if (!isTRUE(repl$active)) return(showNotification("No replicates are running.", type = "message"))
    repl$cancel <- TRUE
    if (isTRUE(rv$running)) stop_click()
  })
  observe({
    session$sendCustomMessage("set_disabled", list(ids = list("run_replicates"), disabled = isTRUE(repl$active) || isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("stop_replicates"), disabled = !isTRUE(repl$active)))
  })
  output$rep_estimate <- renderUI({
    if (!length(rv$history) || is.null(rv$consensus)) return(p(class = "text-muted small", style = "margin-top:30px;", "Run the deliberation and generate its consensus first."))
    n <- suppressWarnings(as.integer(input$rep_n)); if (!length(n) || is.na(n) || n < 1) n <- 1L; n <- min(n, REP_MAX_EXTRA)
    cost <- rep_debate_cost(rv$usage_log, rv$debate_id); secs <- rep_debate_seconds(rv$usage_log, rv$debate_id)
    p(class = "small", style = "margin-top:30px;",
      if (cost > 0) sprintf("Each repeat costs about $%.3f, like this debate: %d more about $%.2f", cost, n, cost * n) else "This debate's cost is not on record; each repeat costs what the debate cost",
      if (!is.na(secs)) sprintf(", and takes about %s each.", if (secs < 90) paste0(round(secs), " seconds") else paste0(round(secs / 60, 1), " minutes")) else ".",
      " The app stays busy while they run.")
  })
  observe({
    if (!isTRUE(repl$active) || is.null(rep_env$prog)) return()
    p <- rep_fraction(); try(rep_env$prog$set(value = p$overall, message = "Replicates", detail = p$label), silent = TRUE)
  })
  output$rep_progress <- renderUI({
    if (!isTRUE(repl$active)) return(NULL)
    p <- rep_fraction(); pct <- round(100 * p$overall)
    tags$div(class = "gate-box gate-run",
      tags$div(style = "margin-bottom:6px;", icon("spinner"), " Replicates: ", p$label,
               if (isTRUE(rv$running) && length(rv$current_speaker)) paste0(" (", rv$current_speaker, ")") else "", "."),
      tags$div(class = "progress", style = "height:18px;",
        tags$div(class = "progress-bar progress-bar-striped progress-bar-animated", role = "progressbar",
                 style = sprintf("width:%d%%;", pct), `aria-valuenow` = pct, `aria-valuemin` = 0, `aria-valuemax` = 100, paste0(pct, "%"))),
      tags$div(class = "small text-muted", style = "margin-top:4px;", "The bar moves each time a reply arrives; a single turn can take a minute or more. The debate on screen changes while a repeat runs and returns at the end."))
  })
  output$rep_view <- renderUI({
    if (is.null(rv$replicates)) return(p(class = "text-muted", style = "margin-top:10px;", "No replicates yet."))
    HTML(replicate_html(rv$replicates))
  })
