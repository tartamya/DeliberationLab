# server/35_new_problem.R -- a clean slate for a new problem; loading a saved debate.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- A clean slate for a new problem (the user's request, 2026-12-28) -------
  # After a debate, a new problem used to start among the old one's plan,
  # transcript, graph, claims, root causes and definition. "Start a new problem"
  # (Home), and the offer made when Topic Finder's Use or the Problem tab's
  # "Use for the debate" brings a different problem while old work is present,
  # clear everything worked out for the current problem -- what a saved debate
  # holds, as loading one replaces it. Kept: settings, saved debates and
  # definitions, the Topic Finder, the Workbench, the run log and the ledger.
  work_topic_now <- function() trimws(rv$work_topic %||% rv$plan$topic_planned %||% "")
  fresh_items <- function(keep_prob = FALSE) {
    nk <- NROW(rv$kg$nodes)
    c(if (!is.null(rv$plan)) "the plan and the participants built for it",
      if (length(rv$history)) sprintf("the transcript (%d turn%s)", length(rv$history), if (length(rv$history) == 1) "" else "s"),
      if (nk) sprintf("the knowledge graph (%d point%s) and its argument map", nk, if (nk == 1) "" else "s"),
      if (!is.null(rv$consensus)) "the consensus",
      if (cae_present(rv$cae)) sprintf("the claim register (%d claim%s)", length(rv$cae$claims), if (length(rv$cae$claims) == 1) "" else "s"),
      if (rca_present(rv$rca)) sprintf("the root cause analysis (%d effect%s)", length(rv$rca$effects), if (length(rv$rca$effects) == 1) "" else "s"),
      if (!keep_prob && prob_present(rv$prob)) "the problem definition (Problem tab)",
      if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) sprintf("the hypothesis register (%d hypotheses)", length(rv$hyp$hypotheses)),
      if (opt_present(rv$opt) && length(rv$opt$options)) sprintf("the options and their ratings (%d options)", length(rv$opt$options)),
      if (length(rv$decisions)) sprintf("the decision log (%d decision%s)", length(rv$decisions), if (length(rv$decisions) == 1) "" else "s"),
      if (inv_present(rv$inv)) "the invention run",
      if (length(rv$usage_log)) "the debate's cost meter (the permanent ledger keeps every call)")
  }
  fresh_ctx <- new.env(); fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
  fresh_modal <- function(incoming = NULL, keep_prob = FALSE) {
    items <- fresh_items(keep_prob)
    old <- work_topic_now(); if (!nzchar(old)) old <- trimws(isolate(input$topic) %||% "")
    short <- function(x) if (nchar(x) > 200) paste0(substr(x, 1, 199), "\u2026") else x
    saved <- if (!length(items)) NULL
             else if (is.null(rv$saved_as)) tags$p(class = "text-danger", icon("triangle-exclamation"), " This work has not been saved.")
             else tags$p(class = "text-muted", sprintf("Last saved as '%s' at %s; anything done after that is not saved.",
                                                     rv$saved_as, format(rv$saved_at %||% Sys.time(), "%d %b %H:%M")))
    modalDialog(title = if (is.null(incoming)) "Start a new problem?" else "Start afresh with this problem?", easyClose = TRUE,
      if (!is.null(incoming)) tags$p("New problem: ", tags$b(short(trimws(incoming)))),
      if (length(items)) tagList(
        tags$p(if (nzchar(old)) "The tabs still hold the work on:" else "The tabs still hold the work on the previous problem."),
        if (nzchar(old)) tags$blockquote(style = "font-size:0.95em;", short(old)),
        tags$p("Starting afresh clears:"),
        tags$ul(lapply(items, tags$li)), saved)
      else tags$p("Nothing has been worked out yet: this only empties the topic boxes."),
      tags$p(class = "small text-muted", "Kept: your settings (providers, models, mode, rounds, critical rules, billing), ",
             "saved debates and problem definitions, the Topic Finder's topics and the Workbench."),
      footer = tagList(modalButton("Cancel"),
        if (!is.null(incoming)) actionButton("fresh_keep", "Keep the old work"),
        if (length(items)) actionButton("fresh_save_go", "Save it, then start afresh", class = "btn-primary"),
        actionButton("fresh_go", "Start afresh", class = "btn-danger")))
  }
  # Bring a problem in: when the tabs hold work on ANOTHER problem, ask first.
  # Work not yet tied to a problem (the Problem tab's own symptoms in Root
  # Cause, before anything went to the Planner) is the same problem: no question.
  fresh_offer <- function(new_topic, then, keep_prob = FALSE) {
    old <- work_topic_now()
    if (!length(fresh_items(keep_prob)) || !nzchar(old) || identical(trimws(new_topic %||% ""), old)) return(then())
    fresh_ctx$then <- then; fresh_ctx$keep_prob <- keep_prob
    showModal(fresh_modal(incoming = new_topic, keep_prob = keep_prob))
  }
  fresh_slate <- function(keep_prob = FALSE) {
    if (isTRUE(rv$running) || isTRUE(repl$active)) { step_block("A deliberation is running. Stop it first, then start a new problem."); return(FALSE) }
    for (k in c("cae", "rca", "hyp", "opt", "inv", if (!keep_prob) "prob")) if (job_running(k)) job_cancel(k)
    old <- work_topic_now()
    rv$debate_token <- rv$debate_token + 1; rv$inv_token <- rv$inv_token + 1   # any late job result is discarded
    rv$plan <- NULL; rv$plan_msg <- NULL
    rv$agents <- default_agents(cfg, DEFAULT_ACTIVE); rv$roster_ready <- FALSE; rv$roster_stale <- FALSE
    rv$history <- list(); rv$kg <- empty_kg(); rv$analytics <- NULL; rv$consensus <- NULL; rv$replicates <- NULL; rv$dim_judge <- NULL; rv$protocol <- NULL; rv$human_review <- NULL
    rv$formatted_output <- ""; rv$current_speaker <- NULL; rv$gate_flash_until <- NULL; rv$loaded_providers <- NULL
    rv$usage_log <- list(); rv$tme_plan <- NULL; rv$tme_plan_args <- NULL; rv$tme_alerts <- list(); rv$tme_fired <- character(0)
    rv$debate_id <- NULL; rv$next_debate_id <- new_debate_id(); rv$work_topic <- NULL
    rv$cae <- NULL; rv$mth_attachments <- list()
    if (!rca_standalone(rv$rca)) { rv$rca <- NULL; rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL; rv$rca_job_where <- NULL }   # a standalone analysis is not the debate's
    rv$hyp <- NULL; rv$hyp_job_where <- NULL; rv$opt <- NULL; rv$opt_job_where <- NULL; rv$decisions <- list(); hyp_bump(); opt_bump()
    rv$inv <- NULL; rv$inv_docs <- list(); rv$inv_custom <- NULL; rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "inv_problem", value = "")
    if (!keep_prob) {
      rv$prob <- NULL; rv$prob_origin <- NULL; rv$tf_define_pending <- NULL; rv$prob_ai_filled <- list()
      for (id in c("prob_text", "prob_background")) updateTextAreaInput(session, id, value = "")
      updateTextInput(session, "prob_save_name", value = ""); prob_bump()
    }
    rv$topic_source <- NULL; rv$saved_as <- NULL; rv$saved_at <- NULL; rv$reports_at <- NULL
    dims_state$shown_for <- NULL; dims_state$seen_for <- NULL; dims_state$restore <- NULL
    for (id in c("topic", "problem_details")) updateTextAreaInput(session, id, value = "")
    for (id in c("debate_title", "session_name", "session_name2")) updateTextInput(session, id, value = "")
    session_name_auto("")                                  # a save now cannot overwrite the old debate's file
    if (!rca_standalone(rv$rca)) rca_topic_set("")   # a standalone analysis keeps its own topic
    log_event("INFO", paste0("Started a new problem: the work on \u201c", if (nzchar(old)) substr(old, 1, 80) else "the previous problem",
                             "\u201d was cleared", if (keep_prob) " (the Problem tab's new definition kept)" else "", "."))
    TRUE
  }
  fresh_run <- function() {
    if (!isTRUE(fresh_slate(fresh_ctx$keep_prob))) return(invisible())
    then <- fresh_ctx$then; fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    if (is.function(then)) then()
    else { go_tab("Planner"); showNotification("A clean slate: type the new problem on the Planner tab, or bring one from the Problem tab or the Topic Finder.", type = "message", duration = 8) }
  }
  fresh_open <- function() {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Stop it first, then start a new problem."))
    fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    showModal(fresh_modal())
  }
  observeEvent(input$fresh_open, fresh_open())
  observeEvent(input$fresh_open_planner, fresh_open())
  observeEvent(input$fresh_go, { removeModal(); fresh_run() })
  observeEvent(input$fresh_save_go, {
    removeModal()
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Stop it first, then start a new problem."))
    t0 <- Sys.time()
    tryCatch(do_save_session(rv$saved_as %||% ""), error = function(e) NULL)   # its own name if saved or loaded, else a new one
    if (is.null(rv$saved_at) || rv$saved_at < t0) {       # not saved: clear nothing
      showNotification("The debate could not be saved, so nothing was cleared.", type = "error", duration = 10); return()
    }
    fresh_run()
  })
  observeEvent(input$fresh_keep, {
    removeModal(); then <- fresh_ctx$then; fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    if (is.function(then)) then()
  })
  output$fresh_hint <- renderUI({
    old <- work_topic_now(); t <- trimws(input$topic %||% "")
    if (!nzchar(old) || !nzchar(t) || identical(t, old) || !length(fresh_items())) return(NULL)
    p(class = "small text-warning", style = "margin:-6px 0 8px 0;", icon("broom"),
      paste0(" The other tabs still hold the work on \u201c", substr(old, 1, 90), if (nchar(old) > 90) "\u2026" else "", "\u201d. "),
      actionLink("fresh_open_planner", "Start a new problem"), " to clear it first.")
  })
  observeEvent(input$btn_load_session, do_load_session())
  # Selecting a saved debate in the table loads it immediately as the current
  # (default) debate -- topic, panel and config -- with no separate click.
  # Guarded so a de-selection or a selection made mid-run does nothing (the
  # button still gives an explicit warning in the running case).
  observeEvent(input$sessions_table_rows_selected, {
    if (length(input$sessions_table_rows_selected) == 1 && !isTRUE(rv$running)) do_load_session()
  }, ignoreNULL = TRUE)

  observeEvent(input$btn_delete_session, {
    m <- sessions_meta(); sel <- input$sessions_table_rows_selected
    if (length(sel) != 1) { showNotification("Select a saved debate first.", type = "warning"); return() }
    delete_session(m$file[sel])
    sessions_refresh(sessions_refresh() + 1)
    showNotification(paste0("Deleted '", m$name[sel], "'."), type = "message")
  })
