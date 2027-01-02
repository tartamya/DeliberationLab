# server/31_problem_structure.R -- the Problem tab, step 4: the structure.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Step 4: the structure (R/problem_structure.R; the user's design, 2026-12-26) ----
  # Runs in the Problem job slot (one problem job at a time). Only p$structure is
  # taken from the finished job, so edits made meanwhile are kept.
  output$prob_job_status_structure <- prob_status_at("structure")
  output$pst_estimate <- renderUI({
    if (is.null(input$prob_drafter)) return(NULL)
    if (!prob_analysed(rv$prob)) return(span(class = "small text-muted", " Analyse the problem first."))
    pr <- list(drafter = list(provider = input$prob_drafter %||% ""), challenger = list(provider = input$prob_challenger %||% ""))
    if (!nzchar(pr$drafter$provider)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- pst_estimate(cfg, pr, nchar(pst_source(rv$prob)))
    span(class = "small", sprintf(" %d AI calls, roughly $%.3f-$%.3f, by the drafter and challenger above.", e$calls, e$low, e$high),
         if (pst_present(rv$prob)) span(class = "text-muted", " Diagnosing again replaces the types below and your decisions on them."))
  })
  pst_bump <- function() rv$pst_rev <- (isolate(rv$pst_rev) %||% 0) + 1
  pst_apply <- function(js) {
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(structure_error = paste("unexpected error --", js$error %||% "?"))
    s <- r$structure
    if (!is.null(r$structure_error) || !is.list(s) || !isTRUE(s$ok)) {
      log_event("ERROR", paste0("Problem structure failed: ", r$structure_error %||% "?"))
      showNotification(paste0("Problem structure failed: ", r$structure_error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    record_job_usage("prob", s$usage %||% list())
    for (n in s$notes %||% character(0)) log_event("WARN", paste0("Problem structure: ", n))
    jrows <- tryCatch({ job <- job_last[["prob"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    s$cost <- rca_cost(jrows, s$usage, cfg); s$usage <- list()
    p <- rv$prob; if (!prob_present(p)) return(invisible())
    p$structure <- s
    saved <- if (nzchar(p$name %||% "")) tryCatch({ prob_save(p, p$name, prob_dir(APP_DIR)); p$saved_at <- Sys.time(); TRUE },
                                                  error = function(e) { log_event("WARN", paste("Problem definition not saved:", conditionMessage(e))); FALSE }) else FALSE
    rv$prob <- p; pst_bump(); if (saved) prob_list_bump()
    n <- length(s$types)
    showNotification(paste0("Structure diagnosed: ", n, " type", if (n == 1) "" else "s", ". Confirm or reject each in step 4.",
                            if (saved) paste0(" Saved as \u201c", p$name, "\u201d.") else ""), type = "message")
  }
  observeEvent(input$pst_run, {
    p <- prob_now(rv$prob)
    if (!prob_analysed(p)) { return(step_block("Analyse the problem first.", c("Problem tab, step 1: Analyse the problem."))) }
    rl <- prob_roles()
    if (!nzchar(rl$drafter$provider)) { showNotification("Choose a drafter that has a key.", type = "warning"); return() }
    sec <- bg_keys_roles(rl)
    log_event("INFO", sprintf("Problem structure started (drafter %s, challenger %s).", rl$drafter$provider, rl$challenger$provider))
    if (job_start("prob", "pst_job_diagnose", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Problem structure", on_done = pst_apply)) rv$prob_job_where <- "structure"
  })
  # The types, each with its evidence and the user's decision. Drawn when a
  # diagnosis arrives or a type is added; a decision updates the record in place.
  output$pst_view <- renderUI({
    rv$pst_rev; rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "Analyse the problem first; then diagnose its structure here."))
    if (!pst_present(p)) return(p(class = "text-muted", "Not diagnosed yet."))
    s <- p$structure
    col <- c(high = "#C62828", medium = "#B26A00", low = "#5B6B7A")
    rows <- lapply(seq_along(s$types), function(k) {
      x <- s$types[[k]]
      div(style = paste0("border-left:3px solid ", col[[x$severity]] %||% "#CBD2D9", ";padding:4px 10px;margin-bottom:10px;"),
        div(tags$b(x$name), span(class = "small text-muted", paste0(" (", x$id, ", ", pst_family_name(cfg, x$family), ")")),
            span(class = "small", HTML(paste0(" -- confidence <b>", htmltools::htmlEscape(x$confidence), "</b>, severity <b>",
                 htmltools::htmlEscape(x$severity), "</b>",
                 if (identical(x$source, "challenger")) " -- added by the challenger" else if (identical(x$source, "you")) " -- added by you" else "")))),
        if (nzchar(x$quote)) div(class = "small", HTML(paste0("&ldquo;", htmltools::htmlEscape(x$quote), "&rdquo;"))),
        if (nzchar(x$why)) div(class = "small", x$why),
        if (nzchar(x$implication)) div(class = "small text-muted", paste("For the analysis:", x$implication)),
        if (nzchar(x$dispute)) div(class = "small", style = "color:#B26A00;", paste("Disputed by the challenger:", x$dispute)),
        radioButtons(paste0("pst_status_", k), NULL, choices = stats::setNames(names(PST_STATUSES), PST_STATUSES),
                     selected = x$status, inline = TRUE))
    })
    have <- vapply(s$types, function(x) as.integer(x$id), 0L)
    left <- Filter(function(t) !(as.integer(t$id) %in% have), pst_types(cfg))
    fams <- unique(vapply(left, function(t) t$family, ""))
    add_ch <- stats::setNames(lapply(fams, function(f) { ts <- Filter(function(t) identical(t$family, f), left)
      stats::setNames(as.character(vapply(ts, function(t) as.integer(t$id), 0L)), vapply(ts, function(t) paste0(t$id, ". ", t$name), "")) }),
      vapply(fams, function(f) pst_family_name(cfg, f), ""))
    fr <- s$framings %||% list()
    frame <- function(lab, txt, id) div(style = "margin-bottom:6px;", tags$b(paste0(lab, ": ")), txt,
                                        if (nzchar(txt %||% "")) actionLink(id, "use as the statement", style = "margin-left:6px;"))
    tagList(
      if (pst_stale(p)) div(class = "small text-warning", style = "margin:6px 0;", "The problem or its underlying problem has changed since this was diagnosed: diagnose it again."),
      if (nzchar(s$difficulty %||% "")) p(style = "margin-top:8px;", tags$b("Why it is hard: "), s$difficulty),
      if (nzchar(s$answer_shape %||% "")) p(tags$b("Answer to expect: "), PST_SHAPES[[s$answer_shape]]),
      if (length(pst_task_kinds(cfg))) div(style = "display:flex;gap:12px;align-items:flex-end;flex-wrap:wrap;",
        div(style = "flex:0 1 45%;", selectInput("pst_task_kind", "Kind of task", width = "100%", selected = s$task_kind %||% "",
          choices = c(list("Not set" = ""), stats::setNames(vapply(pst_task_kinds(cfg), function(k) k$id, ""), vapply(pst_task_kinds(cfg), function(k) k$name, ""))))),
        div(style = "flex:1 1 45%;padding-bottom:1rem;", class = "small text-muted", s$task_kind_why %||% "")),
      if (length(rows)) rows else p(class = "text-muted", "No structural difficulty was found."),
      if (length(left)) div(style = "display:flex;gap:8px;align-items:flex-end;",
        div(style = "flex:0 1 60%;", selectInput("pst_add_id", "Add a type the diagnosis missed", choices = c(list("Choose a type" = ""), add_ch), width = "100%")),
        div(style = "padding-bottom:1rem;", actionButton("pst_add", "Add", class = "btn-sm"))),
      uiOutput("pst_methods_ui"),
      selectInput("pst_primary", "Primary method", width = "60%", selected = s$primary %||% "",
        choices = c(list("The best scored (suggested)" = ""), {
          ms <- Filter(function(m) !identical(m$id, "argument_check"), pst_taxonomy(cfg)$methods %||% list())
          stats::setNames(vapply(ms, function(m) m$id, ""), vapply(ms, function(m) m$name, "")) })),
      h6("Framings"),
      frame("Original", fr$original, "pst_use_original"),
      frame("Diagnostic", fr$diagnostic, "pst_use_diagnostic"),
      frame("Solution-neutral", fr$solution_neutral, "pst_use_neutral"),
      if (length(s$flags)) div(class = "small", style = "color:#B26A00;", HTML(paste(htmltools::htmlEscape(s$flags), collapse = "<br>"))),
      if (length(s$notes)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(s$notes), collapse = "<br>"))),
      if (!is.null(s$cost)) p(class = "small text-muted", paste0("Cost: ", rca_cost_line(s$cost))))
  })
  output$pst_methods_ui <- renderUI({
    p <- rv$prob; if (!pst_present(p)) return(NULL)
    ap <- p$structure$approach
    if (is.null(ap)) return(p(class = "small text-muted", "No method suggested: no type or kind of task was found, or every type is rejected."))
    one <- function(m, lab) tags$li(tags$b(paste0(lab, ": ", m$name)), paste0(" -- ", m$what), br(),
                                    span(class = "small text-muted", paste0("because of: ", paste(m$because, collapse = ", "))))
    st <- ap$settings
    div(h6(pst_approach_title(ap)),
        tags$ul(one(ap$primary, "Primary"), lapply(ap$secondary %||% list(), one, "Secondary")),
        if (!is.null(st)) p(class = "small", style = "margin-top:-6px;", tags$b("Debate settings it suits: "),
          paste0(st$mode, " mode, ", st$moderator, " moderator, ", st$objective, " objective, ",
                 if (identical(st$panel, "five_role")) "five-role panel" else "free choice of experts", ".")),
        p(class = "small text-muted", style = "margin-top:-6px;",
          "Worked out from the kind of task and the types you have not rejected (a disputed type counts for half until you confirm it). ",
          "'Use for the debate' sends the Planner the confirmed types, the undisputed suspected ones and this approach; ",
          "the settings change only when you press 'Apply' on the Planner tab."),
        if (length(p$structure$resolution$rules)) HTML(pst_rules_html(p$structure)))
  })
  for (k in seq_len(40)) local({
    k <- k; id <- paste0("pst_status_", k)
    observeEvent(input[[id]], {
      p <- rv$prob; if (!pst_present(p) || k > length(p$structure$types)) return()
      v <- input[[id]]; if (identical(v, p$structure$types[[k]]$status)) return()
      p$structure <- pst_set_status(p$structure, k, v, cfg); rv$prob <- p
    }, ignoreInit = TRUE)
  })
  observeEvent(input$pst_task_kind, {
    p <- rv$prob; if (!pst_present(p) || identical(input$pst_task_kind, p$structure$task_kind %||% "")) return()
    before <- p$structure
    p$structure <- pst_set_task_kind(p$structure, cfg, input$pst_task_kind); rv$prob <- p
    sent <- !identical(prob_use_state(p, "debate"), "unused")
    showNotification(paste0("Kind of task: ", if (nzchar(p$structure$task_kind_name %||% "")) p$structure$task_kind_name else "not set", ". ",
                            pst_change_note(before, p$structure),
                            if (sent) " Send it to the Planner again (Use for the debate) for the debate to get it." else ""),
                     type = "message", duration = 10)
  }, ignoreInit = TRUE)
  observeEvent(input$pst_primary, {
    p <- rv$prob; if (!pst_present(p) || identical(input$pst_primary, p$structure$primary %||% "")) return()
    p$structure <- pst_set_primary(p$structure, cfg, input$pst_primary); rv$prob <- p
  }, ignoreInit = TRUE)
  # The Planner tab: the approach the Problem tab sent, and its settings on request.
  output$pst_planner_note <- renderUI({
    p <- rv$prob; used <- p$used_statement
    if (is.null(used) || !identical(trimws(input$topic %||% ""), trimws(used)) || !pst_present(p) || pst_stale(p)) return(NULL)
    ap <- p$structure$approach; if (is.null(ap)) return(NULL)
    st <- ap$settings
    same <- !is.null(st) && identical(input$mode, st$mode) && identical(input$objective, st$objective) &&
      identical(input$panel_design, st$panel) && identical(input$moderator, st$moderator)
    div(class = "small", style = "margin:-4px 0 10px 0;padding:6px 10px;border-left:3px solid #6C8EBF;background:#F5F8FC;",
      icon("shapes"), tags$b(" Approach from the Problem tab: "),
      paste0(ap$primary$name, if (length(ap$secondary)) paste0(" (with ", paste(vapply(ap$secondary, function(m) m$name, ""), collapse = " and "), ")") else "", "."),
      if (!is.null(st)) tagList(br(), "Suits: ", paste0(st$mode, " mode, ", st$moderator, " moderator, ", st$objective, " objective, ",
                                                       if (identical(st$panel, "five_role")) "five-role panel." else "free choice of experts."),
        if (same) span(class = "text-success", " Your settings match.")
        else actionLink("pst_apply_settings", "Apply these settings", style = "margin-left:6px;")))
  })
  # The Problem tab method's debate settings -- ONE function for "Apply these
  # settings" and "Use for the debate" (2026-12-27: one set the panel, the other
  # did not). A narrative target works only in the Narrative Forge mode, so when
  # one is set the mode and its settings are left alone, and the user is told.
  # @return a sentence on what was done ("" when there was nothing to apply)
  apply_method_settings <- function(st, method = "") {
    if (is.null(st) || !nzchar(st$mode %||% "")) return("")
    if (identical(isolate(input$mode), "Narrative Forge") && nzchar(isolate(input$narrative_type) %||% "")) {
      log_event("INFO", paste0("Problem method settings (", st$mode, ") not applied: a narrative target is set, and it works only in the Narrative Forge mode."))
      return(paste0(" The method suits the ", st$mode, " mode, but your narrative target needs Narrative Forge, so the mode was kept."))
    }
    ok <- function(v, list) nzchar(v %||% "") && v %in% list
    if (ok(st$mode, cfg_names(cfg$debate_modes))) updateSelectInput(session, "mode", selected = st$mode)
    if (ok(st$moderator, cfg_names(cfg$moderators))) updateSelectInput(session, "moderator", selected = st$moderator)
    if (ok(st$objective, cfg_names(cfg$objectives))) updateSelectInput(session, "objective", selected = st$objective)
    if (nzchar(st$panel %||% "")) updateRadioButtons(session, "panel_design", selected = st$panel)
    log_event("INFO", sprintf("Problem method%s applied: %s mode, %s moderator, %s objective, %s panel.",
                              if (nzchar(method)) paste0(" (", method, ")") else "", st$mode, st$moderator %||% "", st$objective %||% "", st$panel %||% ""))
    paste0(" Debate settings: ", st$mode, " mode, ", st$moderator %||% "", " moderator, ", st$objective %||% "", " objective, ",
           if (identical(st$panel, "five_role")) "five-role panel" else "free choice of experts",
           if (nzchar(st$structure_note %||% "")) paste0(" (", st$structure_note, ")") else "", ".")
  }
  observeEvent(input$pst_apply_settings, {
    st <- rv$prob$structure$approach$settings; if (is.null(st)) return()
    msg <- apply_method_settings(st, rv$prob$structure$approach$primary$name %||% "")
    showNotification(paste0("Applied.", msg), type = "message", duration = 8)
  })
  observeEvent(input$pst_add, {
    p <- rv$prob; id <- input$pst_add_id %||% ""
    if (!pst_present(p) || !nzchar(id)) { showNotification("Choose a type to add.", type = "warning"); return() }
    p$structure <- pst_add_type(p$structure, cfg, id); rv$prob <- p; pst_bump()
  })
  pst_use_framing <- function(which) {
    p <- rv$prob; if (!pst_present(p) || !prob_analysed(p)) return()
    txt <- trimws(p$structure$framings[[which]] %||% ""); if (!nzchar(txt)) return()
    p$analysis$statement <- txt; p$analysis <- prob_check(p$analysis); rv$prob <- p
    updateTextAreaInput(session, "prob_statement_edit", value = txt)
    showNotification("Copied into the precise statement (step 5). Press 'Use for the debate' to send it to the Planner.", type = "message")
  }
  observeEvent(input$pst_use_original, pst_use_framing("original"))
  observeEvent(input$pst_use_diagnostic, pst_use_framing("diagnostic"))
  observeEvent(input$pst_use_neutral, pst_use_framing("solution_neutral"))
  # Step 5: the statement beside the original; "Use for the debate".
  output$prob_statement_ui <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "The precise statement appears here after the analysis."))
    layout_columns(col_widths = c(5, 7),
      div(p(class = "small text-muted", style = "margin-bottom:2px;", "Your original"),
          div(style = "border-left:3px solid #CBD2D9;padding:6px 10px;color:#5B6B7A;", p$original)),
      div(textAreaInput("prob_statement_edit", "Precise statement (edit it if you like)", value = p$analysis$statement %||% "", rows = 4, width = "100%"),
          div(actionButton("prob_use", "Use for the debate", icon = icon("arrow-right"), class = "btn-success"),
              actionButton("prob_to_invention", "Use for an invention brief", icon = icon("lightbulb"), class = "btn-sm"),
              downloadButton("prob_pdf", "Problem definition (PDF)", class = "btn-sm")),
          uiOutput("prob_use_status")))
  })
  output$prob_use_status <- renderUI({
    p <- rv$prob; used <- p$used_statement
    deb <- if (is.null(used)) p(class = "small text-muted", style = "margin-top:6px;",
      "'Use for the debate' writes this statement into the Planner's Topic, and the scope, assumptions and success criteria into its ",
      "Problem details. 'Use for an invention brief' puts the definition in the Invention tab's problem. Root Cause can add the ",
      "symptoms as effects, and the Workbench can give every question the definition as background.")
    else if (!identical(trimws(input$topic %||% ""), trimws(used))) p(class = "small text-warning", style = "margin-top:6px;", "The Planner's topic has been changed since this definition was used.")
    else if (identical(prob_use_state(p, "debate"), "changed")) p(class = "small text-warning", style = "margin-top:6px;",
      "The definition has changed since it was sent to the Planner: press 'Use for the debate' again to update it.")
    else p(class = "small text-success", style = "margin-top:6px;", "In use as the Planner's topic.")
    tagList(deb, if (nzchar(prob_uses_line(p))) p(class = "small text-muted", prob_uses_line(p)))
  })
  # The Invention tab's problem, from the record (a button here, a link there).
  prob_send_invention <- function() {
    p <- rv$prob; if (!prob_analysed(p)) { showNotification("Analyse the problem on the Problem tab first.", type = "warning"); return(invisible()) }
    st <- trimws(input$prob_statement_edit %||% "")
    if (nzchar(st)) { p$analysis$statement <- st; p$analysis <- prob_check(p$analysis) }
    txt <- prob_invention_problem(p)
    updateTextAreaInput(session, "inv_problem", value = txt)
    rv$prob <- prob_mark_used(p, "invention", txt)
    log_event("INFO", "Problem definition copied into the Invention tab's problem.")
    showNotification("The definition is now the Invention tab's problem. Choose the kind of invention there and press 'Draft the brief'.",
                     type = "message", duration = 8)
  }
  observeEvent(input$prob_to_invention, prob_send_invention())
  observeEvent(input$inv_copy_problem, prob_send_invention())
  output$inv_from_problem <- renderUI({
    p <- rv$prob; if (!prob_analysed(p)) return(NULL)
    u <- p$used$invention
    here <- !is.null(u) && identical(trimws(input$inv_problem %||% ""), trimws(u$text %||% ""))
    div(class = "small", style = "margin:-6px 0 8px 0;",
      if (here && identical(prob_use_state(p, "invention"), "current")) span(class = "text-muted", icon("crosshairs"), " From the Problem tab.")
      else if (here) span(class = "text-warning", "The problem definition has changed since it was copied here. ",
                          actionLink("inv_copy_problem", "Copy it again"))
      else actionLink("inv_copy_problem", "Copy the Problem tab's definition here"))
  })
  # Root Cause: the symptoms as effects.
  output$rca_from_problem <- renderUI({
    p <- rv$prob; if (!prob_analysed(p) || !length(p$analysis$symptoms)) return(NULL)
    n <- length(prob_symptom_effects(p, if (rca_present(rv$rca)) rv$rca$effects else list()))
    if (!n) return(span(class = "small text-muted", style = "margin-left:6px;", "The Problem tab's symptoms are all listed."))
    actionButton("rca_add_symptoms", sprintf("Add the Problem tab's %d symptom%s", n, if (n == 1) "" else "s"),
                 icon = icon("crosshairs"), class = "btn-sm")
  })
  observeEvent(input$rca_add_symptoms, {
    if (rca_busy()) return()
    p <- rv$prob; if (!prob_analysed(p)) return()
    rca_invoked()
    r <- rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
    add <- prob_symptom_effects(p, r$effects)
    for (e in add) { r <- rca_add_effect(r, e); attr(r, "id") <- NULL }
    rv$rca <- r; rv$prob <- prob_mark_used(p, "rootcause")
    showNotification(sprintf("%d symptom%s added as effects. Tick them to analyse.", length(add), if (length(add) == 1) "" else "s"), type = "message")
  })
  # The Workbench: the definition as background for every question.
  output$wb_problem_note <- renderUI({
    p <- rv$prob
    p(class = "small text-muted", style = "margin:-8px 0 8px 0;",
      if (prob_analysed(p)) paste0("Uses: \u201c", substr(p$analysis$statement, 1, 120), if (nchar(p$analysis$statement) > 120) "...\u201d" else "\u201d")
      else "No definition on the Problem tab yet: the questions get none.")
  })
  observeEvent(input$prob_use, {
    p <- rv$prob; if (!prob_analysed(p)) return()
    st <- trimws(input$prob_statement_edit %||% p$analysis$statement %||% "")
    if (!nzchar(st)) { showNotification("The statement is empty.", type = "warning"); return() }
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    fresh_offer(st, function() prob_use_apply(st), keep_prob = TRUE)   # old work on another problem: start afresh?
  })
  prob_use_apply <- function(st) {
    p <- rv$prob; if (!prob_analysed(p)) return(invisible())
    rv$work_topic <- trimws(st)                            # the tabs' work now belongs to this problem
    p$analysis$statement <- st; p$analysis <- prob_check(p$analysis)
    pd <- prob_problem_details(p, input$problem_details %||% "")
    updateTextAreaInput(session, "topic", value = st)
    updateTextAreaInput(session, "problem_details", value = pd)
    rv$topic_source <- list(source = "problem", text = trimws(st))
    p$used_statement <- st; p$used_at <- Sys.time()
    p <- prob_mark_used(p, "debate", st)
    p$used$debate$resolution <- resolution_context(p, cfg)   # what the consensus is checked against (phase 3)
    rv$prob <- p
    # The recommended method chooses the debate's mode, moderator and objective
    # (the user's choice, 2026-12-26); the Planner keeps them as its recommendation.
    pa <- tryCatch(pst_plan_additions(p, cfg), error = function(e) NULL)
    set_msg <- if (!is.null(pa)) apply_method_settings(pa$settings, pa$method) else ""
    log_event("INFO", "Problem definition sent to the Planner (topic and problem details).")
    sent <- if (pst_present(p) && pst_stale(p)) " The structure is out of date, so it was not sent: diagnose it again on the Problem tab."
            else if (nzchar(pst_debate_text(p))) paste0(" They also carry the problem's structure and the approach (primary method: ",
                                                        p$structure$approach$primary$name %||% "none", ").") else ""
    if (nzchar(set_msg)) sent <- paste0(sent, set_msg)
    if (length(pa$dimensions)) sent <- paste0(sent, " The Planner will add ", length(pa$dimensions), " dimension", if (length(pa$dimensions) == 1) "" else "s", " from the problem's categories.")
    showNotification(paste0("The Planner's topic and problem details now carry this definition.", sent, " Run the Planner next."),
                     type = if (startsWith(sent, " The structure is out")) "warning" else "message", duration = 10)
  }
  output$topic_from_problem <- renderUI({
    used <- rv$prob$used_statement
    if (!is.null(used) && identical(trimws(input$topic %||% ""), trimws(used)))
      p(class = "small", style = "margin-top:-8px;", class = if (identical(prob_use_state(rv$prob, "debate"), "changed")) "text-warning" else "text-muted",
        icon("crosshairs"), if (identical(prob_use_state(rv$prob, "debate"), "changed"))
          " Defined on the Problem tab, which has changed since: send it again from there." else " Defined on the Problem tab.")
  })
  output$prob_pdf <- downloadHandler(
    filename = function() prob_pdf_filename(prob_now(rv$prob), input$prob_save_name %||% ""),   # from "Save this definition as"
    content = function(file) {
      ensure_writable(file)
      p <- prob_now(rv$prob)
      if (!prob_analysed(p)) { text_to_pdf("No problem definition yet.", file, title = "Problem definition"); return() }
      p$analysis$statement <- trimws(input$prob_statement_edit %||% p$analysis$statement)
      p$analysis <- prob_check(p$analysis)
      pdf_or_text(file, function() billed_html(prob_report_html(p), "problem"), function() billed_text(prob_report_text(p), "problem"),
                  title = "Problem definition", subtitle = p$original)
    })

