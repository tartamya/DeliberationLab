# server/30_problem.R -- the Problem tab: definition, saved definitions, chatbot answers.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Problem tab (R/problem_engine.R) ---------------------------------------
  # Works on its own record (rv$prob); "Use for the debate" is the only thing
  # that writes into the Planner. Drawn parts that hold the user's typing (the
  # answers, the statement) redraw only when a new analysis arrives
  # (rv$prob_rev), never on each edit.
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    for (r in c("drafter", "challenger")) {
      id <- paste0("prob_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else d[[r]])
    }
  })
  prob_roles <- function() {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    list(drafter = mk(input$prob_drafter %||% ""), challenger = mk(input$prob_challenger %||% ""))
  }
  prob_bump <- function() rv$prob_rev <- (isolate(rv$prob_rev) %||% 0) + 1
  prob_status_at <- function(where) renderUI(if (identical(rv$prob_job_where %||% "run", where)) job_status_ui("prob", "Problem analysis"))
  output$prob_job_status_run <- prob_status_at("run")
  output$prob_job_status_refine <- prob_status_at("refine")
  observeEvent(input$cancel_job_prob, { job_cancel("prob"); showNotification("Problem analysis stopped.", type = "message") })
  observeEvent(input$prob_from_topic, {
    updateTextAreaInput(session, "prob_text", value = input$topic %||% "")
    updateTextAreaInput(session, "prob_background",
                        value = trimws(sub("(?s)\\n*PROBLEM DEFINITION \\(agreed on the Problem tab.*$", "", input$problem_details %||% "", perl = TRUE)))
  })
  # ---- saved problem definitions (problems/) ----
  prob_list_rev <- reactiveVal(0)
  prob_list_bump <- function() prob_list_rev(isolate(prob_list_rev()) + 1)
  prob_saved_now <- reactive({ prob_list_rev(); prob_list(prob_dir(APP_DIR)) })
  observe({
    d <- prob_saved_now()
    ch <- if (nrow(d)) stats::setNames(d$file, sprintf("%s  (%d round%s, %s)", d$name, d$rounds, ifelse(d$rounds == 1, "", "s"), d$saved)) else character(0)
    cur <- isolate(rv$prob$name); sel <- if (!is.null(cur) && cur %in% d$name) d$file[d$name == cur][1] else if (nrow(d)) d$file[1] else character(0)
    updateSelectInput(session, "prob_saved", choices = ch, selected = sel)
  })
  output$prob_save_status <- renderUI({
    p <- rv$prob; if (!nzchar(p$name %||% "")) return(NULL)
    span(class = "small text-muted", sprintf(" Saved as \u201c%s\u201d; saved again after each round.", p$name))
  })
  observeEvent(input$prob_save, {
    p <- prob_now(rv$prob)
    txt <- trimws(input$prob_text %||% "")
    if (!prob_present(p)) { if (!nzchar(txt)) { showNotification("Write the problem first.", type = "warning"); return() }
                            p <- prob_new(txt, input$prob_background %||% "") }
    if (prob_analysed(p)) { st <- trimws(input$prob_statement_edit %||% ""); if (nzchar(st)) { p$analysis$statement <- st; p$analysis <- prob_check(p$analysis) } }
    nm <- trimws(input$prob_save_name %||% ""); if (!nzchar(nm)) nm <- NULL      # blank: its own name, else the first words
    f <- tryCatch(prob_save(p, nm, prob_dir(APP_DIR)), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(f)) return()
    p$name <- attr(f, "name"); p$saved_at <- Sys.time(); rv$prob <- p; prob_list_bump()
    updateTextInput(session, "prob_save_name", value = p$name)
    showNotification(sprintf("%s \u201c%s\u201d.", if (isTRUE(attr(f, "replaced"))) "Saved over" else "Saved as", p$name), type = "message")
  })
  observeEvent(input$prob_load, {
    f <- input$prob_saved %||% ""; if (!nzchar(f)) { showNotification("No saved definition chosen.", type = "warning"); return() }
    if (job_running("prob")) { showNotification("Wait for the problem analysis to finish, or cancel it.", type = "warning"); return() }
    p <- tryCatch(prob_load(f), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    rv$prob <- p; rv$prob_ai_filled <- prob_ai_filled_from(p); prob_bump()
    updateTextAreaInput(session, "prob_text", value = p$original %||% "")
    updateTextAreaInput(session, "prob_background", value = p$background %||% "")
    updateTextInput(session, "prob_save_name", value = p$name %||% "")
    showNotification(sprintf("Opened \u201c%s\u201d (%d round%s).", p$name %||% basename(f), length(p$iterations %||% list()),
                             if (length(p$iterations %||% list()) == 1) "" else "s"), type = "message")
  })
  observeEvent(input$prob_delete, {
    d <- prob_saved_now(); f <- input$prob_saved %||% ""
    if (!nzchar(f) || !f %in% d$file) { showNotification("No saved definition chosen.", type = "warning"); return() }
    showModal(modalDialog(title = "Delete a saved problem definition",
      sprintf("Delete \u201c%s\u201d, with its %d round(s) of clarification? This cannot be undone.", d$name[d$file == f][1], d$rounds[d$file == f][1]),
      footer = tagList(modalButton("Cancel"), actionButton("prob_delete_ok", "Delete", class = "btn-danger"))))
  })
  observeEvent(input$prob_delete_ok, {
    d <- prob_saved_now(); f <- input$prob_saved %||% ""; nm <- d$name[d$file == f][1]
    removeModal()
    if (!isTRUE(prob_delete(f, prob_dir(APP_DIR)))) { showNotification("Could not delete it.", type = "error"); return() }
    if (identical(rv$prob$name, nm)) { p <- rv$prob; p$name <- NULL; rv$prob <- p }   # the open definition stays, unsaved
    prob_list_bump()
    showNotification(sprintf("Deleted \u201c%s\u201d.", nm), type = "message")
  })
  output$prob_estimate <- renderUI({
    if (is.null(input$prob_drafter)) return(NULL)                     # the lists are still being filled in
    pr <- list(drafter = list(provider = input$prob_drafter %||% ""), challenger = list(provider = input$prob_challenger %||% ""))
    if (!nzchar(pr$drafter$provider)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- prob_estimate(cfg, pr, nchar(paste(input$prob_text %||% "", input$prob_background %||% "")))
    span(class = "small", sprintf(" %d AI calls, roughly $%.3f-$%.3f.", e$calls, e$low, e$high),
         if (identical(pr$drafter$provider, pr$challenger$provider)) span(class = "text-muted", " The same provider checking its own draft is a weaker check."),
         if (prob_analysed(rv$prob)) span(class = "text-muted", " Analysing again replaces the analysis below, with your edits."))
  })
  # A finished job: a failed one leaves the analysis as it was.
  prob_apply <- function(js, what) {
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("prob", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Problem: ", n))
    jrows <- tryCatch({ job <- job_last[["prob"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    lab <- if (identical(what, "refine")) "Refining the problem" else "Problem analysis"
    if (!isTRUE(r$ok) || !prob_analysed(r)) {
      log_event("ERROR", paste0(lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(lab, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cost <- rca_cost(jrows, r$usage, cfg)
    r$cost <- if (identical(what, "refine")) rca_cost_add(isolate(rv$prob)$cost, cost) else cost
    r$pending <- NULL                                   # the answers typed in Clarify are now in r$answered
    rv$prob_ai_filled <- list(); prob_chatbot_msg(NULL)   # the questions change with a new round
    r$usage <- list()
    saved <- if (nzchar(r$name %||% "")) tryCatch({ f <- prob_save(r, r$name, prob_dir(APP_DIR)); r$saved_at <- Sys.time(); TRUE },
                                                  error = function(e) { log_event("WARN", paste("Problem definition not saved:", conditionMessage(e))); FALSE }) else FALSE
    rv$prob <- r; prob_bump(); if (saved) prob_list_bump()
    showNotification(paste0(lab, " done.", if (saved) paste0(" Saved as \u201c", r$name, "\u201d.") else "", if (length(r$analysis$ambiguities)) sprintf(" %d question%s to answer in step 2.",
                     length(r$analysis$ambiguities), if (length(r$analysis$ambiguities) == 1) "" else "s") else ""), type = "message")
  }
  observeEvent(input$prob_run, {
    txt <- trimws(input$prob_text %||% "")
    if (!nzchar(txt)) { showNotification("Write the problem first (or copy the Planner's topic).", type = "warning"); return() }
    rl <- prob_roles()
    if (!nzchar(rl$drafter$provider)) { showNotification("Choose a drafter that has a key.", type = "warning"); return() }
    sec <- bg_keys_roles(rl)
    p <- prob_new(txt, input$prob_background %||% "")
    # Sent from the Topic Finder and not edited into another problem: say so on the record.
    if (!is.null(rv$prob_origin) && identical(.prob_norm(rv$prob_origin$text %||% ""), .prob_norm(txt)))
      p[["origin"]] <- rv$prob_origin[setdiff(names(rv$prob_origin), "text")]
    old <- rv$prob                                         # the same problem analysed again: one record, one log, one name
    if (prob_present(old) && identical(.prob_norm(old$original), .prob_norm(txt))) {
      p[["origin"]] <- p[["origin"]] %||% old[["origin"]]   # [[ ]]: $ would partially match "original"
      p$iterations <- old$iterations; p$name <- old$name; p$answered <- old$answered; p$used <- old$used
      p$used_statement <- old$used_statement; p$analysis <- old$analysis   # (the analysis is replaced when the job finishes)
      p$structure <- old$structure                                         # kept; marked out of date if the underlying problem changes
    }
    log_event("INFO", sprintf("Problem analysis started (drafter %s, challenger %s).", rl$drafter$provider, rl$challenger$provider))
    if (job_start("prob", "prob_job_analyse", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Problem analysis", on_done = function(js) prob_apply(js, "analyse"))) rv$prob_job_where <- "run"
  })
  # Step 2: the questions, with the user's answers kept while they type.
  output$prob_clarify <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "No analysis yet: write the problem and press 'Analyse the problem'."))
    am <- p$analysis$ambiguities; typed <- prob_pending_for(p)
    tagList(
      if (!length(am)) p(class = "small", "No ambiguous wording found.") else
        tagList(p(class = "small", "Answer what you can; leave the rest blank. Your answers are treated as authoritative; answers filled in from a chatbot (below) are passed on as suggestions, not as yours."),
          lapply(seq_along(am), function(k) { x <- am[[k]]
            div(style = "margin-bottom:6px;",
                textInput(paste0("prob_ans_", k), HTML(paste0("&ldquo;<b>", htmltools::htmlEscape(x$quote), "</b>&rdquo; -- ",
                                                             htmltools::htmlEscape(x$question))), value = typed[k], width = "100%",
                          placeholder = if (length(x$readings)) paste("e.g.", paste(x$readings, collapse = " / ")) else "")) })),
      # No one to answer? Copy the questions, with the problem, as a prompt for any chatbot, and
      # paste its reply back (the user's request, 1 Jan 2027). Nothing is sent by the app.
      if (length(am)) tags$details(class = "small", style = "margin:4px 0 10px 0;",
        tags$summary(tags$b("No one can answer? Ask a chatbot")),
        p(style = "margin-top:6px;", "Copies the problem, its background and these questions as a prompt for any chatbot (ChatGPT, Claude, Gemini...). ",
          "Paste its reply below and press Fill: the answers go into the boxes, marked as the chatbot's. The prompt contains your problem text."),
        actionButton("prob_chatbot_copy", "Copy questions as a chatbot prompt", class = "btn-sm", icon = icon("clipboard")),
        tags$details(style = "margin:6px 0;", tags$summary("Show the prompt"), verbatimTextOutput("prob_chatbot_prompt_txt")),
        textAreaInput("prob_chatbot_reply", "Paste the chatbot's reply here", rows = 5, width = "100%",
                      placeholder = "A1: ...\nA2: ..."),
        checkboxInput("prob_chatbot_replace", "Also replace answers already typed", value = FALSE),
        actionButton("prob_chatbot_fill", "Fill the answers", class = "btn-sm btn-primary", icon = icon("file-import")),
        uiOutput("prob_chatbot_status")),
      textAreaInput("prob_corrections", "Anything else to correct? (for example: out of scope -- urban clinics)", rows = 2, width = "100%"),
      div(actionButton("prob_refine", "Refine with my answers", class = "btn-sm btn-primary"),
          span(class = "small text-muted", sprintf(" 1 AI call, roughly $%.3f. Your table edits are included.",
               prob_estimate(cfg, list(drafter = list(provider = input$prob_drafter %||% "")), refine = TRUE)$high))))
  })
  # ---- answers from an outside chatbot (R/problem_engine.R: prob_chatbot_prompt) ----
  # rv$prob_ai_filled: question key -> the answer the chatbot gave. An answer still as filled is
  # the chatbot's; one the user has changed is the user's.
  prob_sources_now <- function(p, typed) {
    am <- p$analysis$ambiguities %||% list(); filled <- isolate(rv$prob_ai_filled) %||% list()
    vapply(seq_along(am), function(k) { f <- filled[[.prob_qkey(am[[k]])]]
      if (!is.null(f) && nzchar(trimws(typed[k] %||% "")) && identical(trimws(typed[k]), trimws(f))) "chatbot" else "user" }, "")
  }
  prob_ai_filled_from <- function(p) {   # after a load: the pending answers marked as the chatbot's
    out <- list(); for (x in p$pending %||% list()) if (identical(x$source, "chatbot")) out[[.prob_qkey(x)]] <- .cae_str(x$answer); out
  }
  prob_chatbot_text <- reactive({ rv$prob_rev; p <- rv$prob; if (!prob_analysed(p)) "" else prob_chatbot_prompt(p) })
  output$prob_chatbot_prompt_txt <- renderText(prob_chatbot_text())
  observeEvent(input$prob_chatbot_copy, {
    txt <- prob_chatbot_text()
    if (!nzchar(txt)) return(showNotification("There are no questions to copy.", type = "warning"))
    session$sendCustomMessage("clipboard_copy", txt)
    showNotification("Copied. Paste it into any chatbot, then paste its reply into the box below and press Fill.", type = "message", duration = 8)
  })
  prob_chatbot_msg <- reactiveVal(NULL)
  output$prob_chatbot_status <- renderUI({ m <- prob_chatbot_msg(); if (is.null(m)) NULL else p(class = "small", style = "margin-top:6px;", m) })
  observeEvent(input$prob_chatbot_fill, {
    p <- rv$prob; am <- p$analysis$ambiguities %||% list(); if (!length(am)) return()
    ans <- prob_parse_chatbot_answers(input$prob_chatbot_reply %||% "", length(am))
    if (!any(nzchar(ans))) {
      prob_chatbot_msg("No answers found. The reply should have lines starting A1:, A2: ... (or 1., 2. ...), as the prompt asks.")
      return(showNotification("No answers found in the reply.", type = "warning"))
    }
    filled <- rv$prob_ai_filled %||% list(); n_fill <- 0L; n_kept <- 0L; replace <- isTRUE(input$prob_chatbot_replace)
    for (k in seq_along(am)) {
      if (!nzchar(ans[k])) next
      cur <- trimws(input[[paste0("prob_ans_", k)]] %||% "")
      if (nzchar(cur) && !replace && !identical(cur, trimws(filled[[.prob_qkey(am[[k]])]] %||% ""))) { n_kept <- n_kept + 1L; next }
      updateTextInput(session, paste0("prob_ans_", k), value = ans[k])
      filled[[.prob_qkey(am[[k]])]] <- ans[k]; n_fill <- n_fill + 1L
    }
    rv$prob_ai_filled <- filled
    n_none <- sum(!nzchar(ans))
    msg <- paste0("Filled ", n_fill, " of ", length(am), " answer", if (length(am) == 1) "" else "s", " from the chatbot",
                  if (n_kept) paste0("; kept ", n_kept, " you had typed (tick the box to replace them)") else "",
                  if (n_none) paste0("; ", n_none, " left blank (UNKNOWN or missing)") else "",
                  ". Check them, change any you know better, then press Refine: answers still as filled go in as the chatbot's suggestions.")
    prob_chatbot_msg(msg); log_event("INFO", paste("Problem:", msg))
  })
  # The record with the answers typed in Clarify but not yet refined: the report,
  # a saved definition and a session carry them.
  prob_now <- function(p = isolate(rv$prob)) {
    if (!prob_analysed(p)) return(p)
    am <- p$analysis$ambiguities %||% list()
    if (length(am) && any(vapply(seq_along(am), function(k) !is.null(isolate(input[[paste0("prob_ans_", k)]])), TRUE)))
      { typed <- vapply(seq_along(am), function(k) isolate(input[[paste0("prob_ans_", k)]]) %||% "", "")
        p <- prob_with_pending(p, typed, prob_sources_now(p, typed)) }
    p
  }
  observeEvent(input$prob_refine, {
    p <- rv$prob; if (!prob_analysed(p)) return()
    am <- p$analysis$ambiguities
    typed <- vapply(seq_along(am), function(k) trimws(input[[paste0("prob_ans_", k)]] %||% ""), ""); src <- prob_sources_now(p, typed)
    p$answers <- lapply(seq_along(am), function(k) list(quote = am[[k]]$quote, question = am[[k]]$question, answer = typed[k], source = src[k]))
    p$corrections <- trimws(input$prob_corrections %||% "")
    st <- trimws(input$prob_statement_edit %||% "")
    if (nzchar(st)) p$analysis$statement <- st                     # an edited statement is the starting point
    if (!any(nzchar(vapply(p$answers, `[[`, "", "answer"))) && !nzchar(p$corrections))
      showNotification("No answers or corrections: the revision works from your table edits only.", type = "message")
    rl <- prob_roles(); sec <- bg_keys_roles(rl["drafter"])
    rv$prob <- p
    if (job_start("prob", "prob_job_refine", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Refining the problem", on_done = function(js) prob_apply(js, "refine"))) rv$prob_job_where <- "refine"
  })
  # Step 3: the analysis. The tables are drawn when an analysis arrives or a row
  # is added; a cell edit updates the record (and the criteria's status) in place.
  output$prob_analysis_head <- renderUI({
    p <- rv$prob; if (!prob_analysed(p)) return(NULL)
    a <- p$analysis
    tagList(
      if (length(a$flags)) div(class = "small", style = "color:#B26A00;margin-bottom:6px;", HTML(paste(htmltools::htmlEscape(a$flags), collapse = "<br>"))),
      p(tags$b("Underlying problem: "), a$underlying_problem %||% ""),
      if (length(p$notes)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(p$notes), collapse = "<br>"))),
      if (!is.null(p$cost)) p(class = "small text-muted", paste0("Cost: ", rca_cost_line(p$cost))))
  })
  prob_tab <- function(which, disable = integer(0)) DT::renderDT({
    rv$prob_rev; rv$prob_tables_rev
    df <- prob_tables(isolate(rv$prob)$analysis)[[which]]
    dt <- DT::datatable(df, rownames = FALSE, selection = "none", class = "compact",
                        editable = list(target = "cell", disable = list(columns = disable)),
                        options = list(dom = "t", paging = FALSE, language = list(emptyTable = "None yet.")))
    # the rules' verdict in colour; assumptions in red, as in Root Cause
    if (identical(which, "criteria")) dt <- DT::formatStyle(dt, "Status", fontWeight = "600",
      color = DT::styleEqual(c("measurable", "measurable, no timeframe", "not measurable"), c("#2E7D32", "#B26A00", RCA_ASSUMPTION_RED)))
    if (identical(which, "assumptions")) dt <- DT::formatStyle(dt, "Assumption", color = RCA_ASSUMPTION_RED)
    dt
  })
  output$prob_symptoms <- prob_tab("symptoms")
  output$prob_scope <- prob_tab("scope")
  output$prob_criteria <- prob_tab("criteria", disable = 6L)         # Status: set by the rules
  output$prob_assumptions <- prob_tab("assumptions")
  for (w in c("symptoms", "scope", "criteria", "assumptions")) local({
    which <- w
    observeEvent(input[[paste0("prob_", which, "_cell_edit")]], {
      p <- rv$prob; if (!prob_analysed(p)) return()
      df <- prob_tables(p$analysis)[[which]]
      df <- DT::editData(df, input[[paste0("prob_", which, "_cell_edit")]], rownames = FALSE)
      p$analysis <- prob_apply_table(p$analysis, which, df); p$edited <- TRUE
      rv$prob <- p
      new <- prob_tables(p$analysis)[[which]]
      if (nrow(new) != nrow(df)) rv$prob_tables_rev <- (isolate(rv$prob_tables_rev) %||% 0) + 1   # a row was removed: redraw
      else DT::replaceData(DT::dataTableProxy(paste0("prob_", which)), new, rownames = FALSE, resetPaging = FALSE)
    })
    observeEvent(input[[paste0("prob_add_", which)]], {
      p <- rv$prob; if (!prob_analysed(p)) { showNotification("Analyse the problem first.", type = "warning"); return() }
      p$analysis <- prob_add_row(p$analysis, which); p$edited <- TRUE
      rv$prob <- p; rv$prob_tables_rev <- (isolate(rv$prob_tables_rev) %||% 0) + 1
    })
  })
  output$prob_scope_extra <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob); if (!prob_analysed(p)) return(NULL)
    layout_columns(col_widths = c(6, 6),
      textInput("prob_time_horizon", "Time horizon", value = p$analysis$scope$time_horizon %||% "", width = "100%"),
      textInput("prob_geography", "Geography", value = p$analysis$scope$geography %||% "", width = "100%"))
  })
  observeEvent(list(input$prob_time_horizon, input$prob_geography), {
    p <- rv$prob; if (!prob_analysed(p)) return()
    th <- input$prob_time_horizon %||% p$analysis$scope$time_horizon; ge <- input$prob_geography %||% p$analysis$scope$geography
    if (identical(th, p$analysis$scope$time_horizon) && identical(ge, p$analysis$scope$geography)) return()
    p$analysis$scope$time_horizon <- th; p$analysis$scope$geography <- ge; p$edited <- TRUE
    rv$prob <- p
  }, ignoreInit = TRUE)
