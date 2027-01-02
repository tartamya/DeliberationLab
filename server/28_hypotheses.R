# server/28_hypotheses.R -- the Hypotheses tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Hypotheses tab (R/hypothesis_engine.R; plan step 1) -------------------
  # Works on its own record (rv$hyp). Built in the background (three calls);
  # everything after -- adding, editing, recording a check's result -- is the
  # rules in R, with no AI call. (Saved with the debate from plan step 2.)
  hyp_bump <- function() rv$hyp_rev <- (isolate(rv$hyp_rev) %||% 0) + 1
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    third <- setdiff(c(intersect(PROVIDER_PRIORITY, ch), ch), c(d$drafter, d$challenger, "perplexity"))
    def <- list(generator = d$drafter, falsifier = d$challenger, rater = if (length(third)) third[1] else d$challenger)
    for (r in names(def)) {
      id <- paste0("hyp_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else def[[r]])
    }
  })
  hyp_roles <- function() {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    list(generator = mk(input$hyp_generator %||% ""), falsifier = mk(input$hyp_falsifier %||% ""), rater = mk(input$hyp_rater %||% ""))
  }
  observe({   # the analysed Root Cause effects
    r <- rv$rca
    ids <- if (rca_present(r)) names(Filter(function(a) isTRUE(a$ok), r$analyses %||% list())) else character(0)
    ids <- as.character(ids %||% character(0))   # names() of an empty list is NULL
    labs <- vapply(ids, function(i) paste0(i, ": ", substr(r$effects[[i]]$statement %||% r$analyses[[i]]$statement %||% "", 1, 80)), "")
    cur <- isolate(input$hyp_from_effect)
    updateSelectInput(session, "hyp_from_effect", choices = c(stats::setNames("", if (length(ids)) "(none)" else "(no analysed effect yet)"), stats::setNames(ids, labs)),
                      selected = if (!is.null(cur) && cur %in% ids) cur else if (length(ids)) ids[1] else "")
  })
  output$hyp_cause_pick <- renderUI({
    id <- input$hyp_from_effect %||% ""; r <- rv$rca
    a <- if (nzchar(id) && rca_present(r)) r$analyses[[id]] else NULL
    if (is.null(a) || !length(a$causes)) return(NULL)
    cs <- a$causes
    labs <- vapply(names(cs), function(k) paste0(k, " (", tolower(cs[[k]]$status %||% "?"), "): ", substr(cs[[k]]$cause %||% "", 1, 90)), "")
    checkboxGroupInput("hyp_causes", "Causes to test (likely and possible are ticked)", choices = stats::setNames(names(cs), labs),
                       selected = names(cs)[vapply(cs, function(c) (c$status %||% "") %in% c("LIKELY", "POSSIBLE"), NA)], width = "100%")
  })
  hyp_status_at <- function(where) renderUI(if (identical(rv$hyp_job_where %||% "build", where)) job_status_ui("hyp", "Hypothesis register"))
  output$hyp_job_status_build <- hyp_status_at("build")
  output$hyp_job_status_rate <- hyp_status_at("rate")
  observeEvent(input$cancel_job_hyp, { job_cancel("hyp"); showNotification("Hypothesis register stopped.", type = "message") })
  output$hyp_estimate <- renderUI({
    rl <- hyp_roles(); if (!nzchar(rl$generator$provider)) return(span(class = "text-danger small", "No provider with a key (Settings)."))
    e <- hyp_estimate(cfg, rl, rv$hyp)
    p(class = "small", sprintf("Three AI calls, about $%.3f-$%.3f.", e$low, e$high),
      if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) span(class = "text-muted", " Building again replaces the register, with its recorded results."),
      if (!is.null(rv$hyp$cost)) span(class = "text-muted", paste0(" Last run: ", rca_cost_line(rv$hyp$cost), ".")))
  })
  output$hyp_rate_estimate <- renderUI({
    if (!hyp_present(rv$hyp) || length(rv$hyp$hypotheses) < 2) return(NULL)
    e <- hyp_estimate(cfg, hyp_roles(), rv$hyp, rate_only = TRUE)
    span(class = "small text-muted", sprintf(" One AI call, about $%.3f. Needed after adding hypotheses or evidence.", e$high))
  })
  hyp_apply <- function(js, token, what) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Hypothesis register result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("hyp", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Hypotheses: ", n))
    jrows <- tryCatch({ job <- job_last[["hyp"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL)
    lab <- if (identical(what, "rate")) "Rating the evidence" else "Building the register"
    if (!hyp_present(r) || length(r$hypotheses) < 1) {
      log_event("ERROR", paste0(lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(lab, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cost <- rca_cost(jrows, r$usage, cfg)
    r$cost <- if (identical(what, "rate")) rca_cost_add(isolate(rv$hyp)$cost, cost) else cost
    r$usage <- list()
    rv$hyp <- r; hyp_bump()
    if (!isTRUE(r$ok)) {
      log_event("ERROR", paste0(lab, ": ", r$error %||% "?"))
      showNotification(paste0(lab, ": ", r$error %||% "?", ". The register is kept; rate the evidence again."), type = "warning", duration = 10)
      return(invisible())
    }
    st <- table(factor(vapply(r$hypotheses, function(h) h$status, ""), levels = HYP_STATUSES))
    showNotification(paste0(lab, " done: ", length(r$hypotheses), " hypotheses -- ",
                            paste(paste0(as.integer(st[st > 0]), " ", tolower(HYP_STATUS_LABELS[names(st)[st > 0]])), collapse = ", "), "."), type = "message")
  }
  observeEvent(input$hyp_build, {
    rl <- hyp_roles()
    if (!all(nzchar(c(rl$generator$provider, rl$falsifier$provider, rl$rater$provider)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    reg <- hyp_new("", topic = input$topic %||% "", debate_id = rv$debate_id %||% "")
    eid <- input$hyp_from_effect %||% ""
    if (nzchar(eid) && rca_present(rv$rca)) reg <- hyp_from_rca(reg, rv$rca, eid, cause_ids = input$hyp_causes %||% character(0))
    if (isTRUE(input$hyp_use_claims)) reg <- hyp_from_claims(reg, rv$cae)
    if (isTRUE(input$hyp_use_symptoms) && prob_analysed(rv$prob)) reg <- hyp_from_symptoms(reg, rv$prob)
    for (ln in strsplit(input$hyp_user_text %||% "", "\n", fixed = TRUE)[[1]]) reg <- hyp_add(reg, ln, "cause", list(source = "user", label = "You"))
    attr(reg, "id") <- NULL
    if (!length(reg$hypotheses)) { showNotification("Nothing to start from: choose an analysed effect's causes, add the unsettled claims, or type hypotheses.", type = "warning"); return() }
    if (!nzchar(reg$question)) reg$question <- trimws(input$topic %||% "")
    sec <- bg_keys_roles(rl); token <- rv$debate_token
    log_event("INFO", sprintf("Hypothesis register started from %d hypotheses and %d evidence items (generator %s, falsifier %s, rater %s).",
                              length(reg$hypotheses), length(reg$evidence), rl$generator$provider, rl$falsifier$provider, rl$rater$provider))
    if (job_start("hyp", "hyp_job_build", list(reg = reg, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Hypothesis register", on_done = function(js) hyp_apply(js, token, "build"))) rv$hyp_job_where <- "build"
  })
  observeEvent(input$hyp_rate, {
    if (!hyp_present(rv$hyp) || length(rv$hyp$hypotheses) < 2) { showNotification("Build the register first.", type = "warning"); return() }
    rl <- hyp_roles(); if (!nzchar(rl$rater$provider)) { showNotification("Choose a rater.", type = "warning"); return() }
    sec <- bg_keys_roles(rl["rater"]); token <- rv$debate_token
    r <- rv$hyp; r$usage <- list()
    if (job_start("hyp", "hyp_job_rate", list(reg = r, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Hypotheses: rating the evidence", on_done = function(js) hyp_apply(js, token, "rate"))) rv$hyp_job_where <- "rate"
  })
  hyp_busy <- function() { if (!job_running("hyp")) return(FALSE); showNotification("Wait for the hypothesis job to finish (or cancel it).", type = "warning"); TRUE }
  output$hyp_summary <- renderUI({
    r <- rv$hyp
    if (!hyp_present(r) || !length(r$hypotheses)) return(p(class = "text-muted", "No register yet: choose where to start (step 1) and press Build the register."))
    st <- table(factor(vapply(r$hypotheses, function(h) h$status, ""), levels = HYP_STATUSES)); st <- st[st > 0]
    sc <- hyp_scorecard(r); dg <- hyp_diag_state()
    tagList(if ("hypotheses" %in% prob_methods()) p(class = "small", style = "color:#1f3a5f;", icon("compass"), " Recommended by the Problem tab's approach (competing hypotheses)."),
            if (identical(dg, "for review")) p(class = "small text-warning", icon("triangle-exclamation"), " The accepted diagnosis rests on evidence that has changed since: review it (step 5)."),
            p(tags$b("Explaining: "), r$question),
            if (!is.null(sc)) p(class = "small text-muted", sc$line),
            p(class = "small", paste(paste0(as.integer(st), " ", tolower(HYP_STATUS_LABELS[names(st)])), collapse = " \u00b7 "),
              if (length(r$data_gaps)) span(class = "text-muted", paste0(" \u00b7 Missing data: ", paste(utils::head(r$data_gaps, 3), collapse = "; "))) ))
  })
  output$hyp_table <- DT::renderDT({
    t <- if (hyp_present(rv$hyp)) hyp_table(rv$hyp) else hyp_table(hyp_new())
    DT::datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 20))
  })
  hyp_selected <- reactive({ t <- if (hyp_present(rv$hyp)) hyp_table(rv$hyp) else NULL; s <- input$hyp_table_rows_selected
    if (is.null(t) || !length(s) || s > nrow(t)) NULL else t$ID[s] })
  output$hyp_detail <- renderUI({
    rv$hyp_rev; id <- hyp_selected(); r <- isolate(rv$hyp); if (is.null(id) || is.null(r$hypotheses[[id]])) return(NULL)
    h <- r$hypotheses[[id]]
    line <- function(lab, x) if (nzchar(x %||% "")) p(class = "small", tags$b(lab), x)
    card(card_header(paste0(id, ": ", HYP_STATUS_LABELS[[h$status]])), card_body(
      p(class = "small", tags$b("Why (the rules): "), h$reasons),
      line("The rater: ", h$confidence_rationale),
      line("If true we would see: ", h$if_true), line("If false: ", h$if_false), line("Refuted by: ", h$falsified_by),
      line("Origin: ", h$origin$label %||% ""),
      textAreaInput("hyp_ed_text", "Statement", value = h$statement, rows = 2, width = "100%"),
      layout_columns(col_widths = c(4, 8), selectInput("hyp_ed_kind", "Kind", choices = stats::setNames(names(HYP_KINDS), HYP_KINDS), selected = h$kind), div()),
      div(actionButton("hyp_ed_save", "Save", class = "btn-sm btn-primary"),
          actionButton("hyp_ed_remove", "Remove this hypothesis", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$hyp_ed_save, { id <- hyp_selected(); if (is.null(id) || hyp_busy()) return()
    rv$hyp <- hyp_edit(rv$hyp, id, input$hyp_ed_text, input$hyp_ed_kind); hyp_bump()
    showNotification("Saved. Rate the evidence again so the marks fit the new wording.", type = "message") })
  observeEvent(input$hyp_ed_remove, { id <- hyp_selected(); if (is.null(id) || hyp_busy()) return()
    rv$hyp <- hyp_remove(rv$hyp, id); hyp_bump(); showNotification(paste(id, "removed."), type = "message") })
  observeEvent(input$hyp_new_add, {
    if (hyp_busy()) return()
    tx <- trimws(input$hyp_new_text %||% ""); if (!nzchar(tx)) return()
    r <- if (hyp_present(rv$hyp)) rv$hyp else hyp_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    n0 <- length(r$hypotheses); r <- hyp_add(r, tx, "cause", list(source = "user", label = "You")); id <- attr(r, "id"); attr(r, "id") <- NULL
    rv$hyp <- hyp_update_statuses(r); hyp_bump(); updateTextInput(session, "hyp_new_text", value = "")
    showNotification(if (length(r$hypotheses) > n0) paste0("Added as ", id, ". Rate the evidence again to mark it.") else paste0("Already in the register as ", id, "."), type = "message")
  })
  output$hyp_matrix <- renderUI(HTML(hyp_matrix_html(if (hyp_present(rv$hyp)) rv$hyp else hyp_new())))
  observeEvent(input$hyp_ev_add, {
    if (hyp_busy()) return()
    tx <- trimws(input$hyp_ev_text %||% ""); if (!nzchar(tx)) return()
    if (!hyp_present(rv$hyp)) { showNotification("Build the register first.", type = "warning"); return() }
    r <- hyp_add_evidence(rv$hyp, tx, input$hyp_ev_kind %||% "user_data", label = "Added by you"); id <- attr(r, "id"); attr(r, "id") <- NULL
    rv$hyp <- hyp_update_statuses(r); hyp_bump(); updateTextInput(session, "hyp_ev_text", value = "")
    showNotification(paste0("Added as ", id, ". Rate the evidence again so it is marked against each hypothesis."), type = "message")
  })
  output$hyp_ev_remove_ui <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || !length(r$evidence)) return(NULL)
    tagList(div(style = "display:inline-block;width:110px;vertical-align:middle;", selectInput("hyp_ev_pick", NULL, choices = names(r$evidence))),
            actionButton("hyp_ev_remove", "Remove evidence", class = "btn-sm btn-outline-danger"))
  })
  observeEvent(input$hyp_ev_remove, { if (hyp_busy()) return(); id <- input$hyp_ev_pick %||% ""
    if (!hyp_present(rv$hyp) || is.null(rv$hyp$evidence[[id]])) return()
    rv$hyp <- hyp_remove_evidence(rv$hyp, id); hyp_bump(); showNotification(paste(id, "removed; the statuses were worked out again."), type = "message") })
  output$hyp_checks <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || !length(r$checks)) return(p(class = "text-muted", "No checks yet: the falsifier proposes them when the register is built."))
    k <- hyp_rank_checks(r)
    items <- lapply(seq_len(nrow(k)), function(i) {
      ck <- r$checks[[k$id[i]]]
      ex <- if (length(ck$expect)) tags$ul(class = "small", lapply(names(ck$expect), function(h) tags$li(tags$b(h), ": ", ck$expect[[h]]))) else NULL
      div(style = paste0("border-left:4px solid ", if (i == 1 && !k$done[i]) "#1f3a5f" else "#cfd6de", ";padding:4px 10px;margin:6px 0;"),
          p(style = "margin:0;", tags$b(k$id[i]), " ", ck$test,
            span(class = "small text-muted", sprintf("  (tells apart %s; cost %s%s)", if (nzchar(k$separates[i])) k$separates[i] else "nothing named", k$cost[i],
                                                      if (k$done[i]) "; done" else if (k$pairs[i] > 0) sprintf("; separates %d live pair%s", as.integer(k$pairs[i]), if (k$pairs[i] == 1) "" else "s") else ""))),
          if (i == 1 && !k$done[i] && k$pairs[i] > 0) p(class = "small", style = "margin:0;color:#1f3a5f;", icon("bullseye"), " The most informative next check."),
          ex, if (nzchar(ck$note)) p(class = "small text-muted", style = "margin:0;", ck$note),
          if (!is.null(ck$result)) p(class = "small", style = "margin:0;", tags$b("Found: "), ck$result$observed))
    })
    tagList(items)
  })
  output$hyp_result_form <- renderUI({
    rv$hyp_rev; r <- isolate(rv$hyp); if (!hyp_present(r) || !length(r$checks)) return(NULL)
    k <- hyp_rank_checks(r); open <- k$id[!k$done]; if (!length(open)) return(p(class = "small text-muted", "Every check has a recorded result."))
    card(card_header("Record a check's result"), card_body(
      selectInput("hyp_check_pick", "Check", choices = stats::setNames(open, paste0(open, ": ", substr(vapply(open, function(i) r$checks[[i]]$test, ""), 1, 80))), width = "100%"),
      textAreaInput("hyp_observed", "What was found", rows = 2, width = "100%"),
      uiOutput("hyp_result_marks"),
      actionButton("hyp_record", "Record the result", class = "btn-sm btn-primary")))
  })
  output$hyp_result_marks <- renderUI({
    r <- isolate(rv$hyp); id <- input$hyp_check_pick %||% ""; ck <- if (hyp_present(r)) r$checks[[id]] else NULL
    if (is.null(ck)) return(NULL)
    hs <- if (length(ck$separates)) ck$separates else hyp_live(r)
    tagList(p(class = "small text-muted", "For each hypothesis: is what was found consistent with it (C), inconsistent (I), or does it say nothing (N)?"),
            lapply(hs, function(h) radioButtons(paste0("hyp_mark_", h), paste0(h, ": ", substr(r$hypotheses[[h]]$statement, 1, 90)),
                                                choices = c(C = "C", I = "I", N = "N"), selected = "N", inline = TRUE)))
  })
  observeEvent(input$hyp_record, {
    if (hyp_busy()) return()
    r <- rv$hyp; id <- input$hyp_check_pick %||% ""; ck <- if (hyp_present(r)) r$checks[[id]] else NULL; if (is.null(ck)) return()
    ob <- trimws(input$hyp_observed %||% ""); if (!nzchar(ob)) { showNotification("Write what was found.", type = "warning"); return() }
    hs <- if (length(ck$separates)) ck$separates else hyp_live(r)
    marks <- vapply(hs, function(h) input[[paste0("hyp_mark_", h)]] %||% "N", "")
    before <- vapply(r$hypotheses, function(h) h$status, "")
    r <- hyp_record_result(r, id, ob, marks); rv$hyp <- r; hyp_bump()
    after <- vapply(r$hypotheses, function(h) h$status, ""); ch <- names(after)[after != before[names(after)]]
    log_event("INFO", paste0("Hypotheses: result of ", id, " recorded", if (length(ch)) paste0("; status changed for ", paste(ch, collapse = ", ")) else "", "."))
    showNotification(paste0("Recorded.", if (length(ch)) paste0(" Now: ", paste(sprintf("%s %s", ch, tolower(HYP_STATUS_LABELS[after[ch]])), collapse = ", "), ".") else " No status changed."), type = "message")
  })
  output$hyp_pairs <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || length(r$hypotheses) < 2) return(p(class = "text-muted small", "None yet."))
    ids <- names(r$hypotheses)
    tagList(
      if (length(r$pairs)) {   # grouped: a falsifier may name every pair
        grp <- function(rel) { ps <- Filter(function(x) identical(x$relation, rel), r$pairs); if (length(ps)) paste(vapply(ps, function(x) paste0(x$a, "–", x$b), ""), collapse = ", ") else "none" }
        tagList(p(class = "small", tags$b("Exclude each other"), " (at most one can be true): ", grp("exclusive")),
                p(class = "small", tags$b("Can coexist"), " (both can be true, as contributing causes): ", grp("coexist")))
      }
      else p(class = "small text-muted", "The falsifier has not said yet."),
      layout_columns(col_widths = c(2, 2, 4, 4),
        selectInput("hyp_pair_a", NULL, choices = ids), selectInput("hyp_pair_b", NULL, choices = ids, selected = ids[min(2, length(ids))]),
        selectInput("hyp_pair_rel", NULL, choices = c("Exclude each other" = "exclusive", "Can coexist" = "coexist")),
        actionButton("hyp_pair_set", "Set", class = "btn-sm")))
  })
  observeEvent(input$hyp_pair_set, { if (hyp_busy() || !hyp_present(rv$hyp)) return()
    rv$hyp <- hyp_set_pair(rv$hyp, input$hyp_pair_a, input$hyp_pair_b, input$hyp_pair_rel %||% "exclusive") })

  # The Hypotheses and Options steps for Home's project status (plan steps 2-4):
  # worked out here, so R/project_status.R needs neither engine.
  ps_stage_lines <- function() {
    r <- rv$hyp; o <- rv$opt
    h <- if (hyp_present(r) && length(r$hypotheses)) {
      st <- table(factor(vapply(r$hypotheses, function(x) x$status, ""), levels = HYP_STATUSES)); st <- st[st > 0]
      dg <- hyp_diag_state()
      list(state = switch(dg, current = "done", `for review` = "out of date", "in progress"),
           detail = paste0(length(r$hypotheses), " hypotheses (", paste(paste0(as.integer(st), " ", tolower(HYP_STATUS_LABELS[names(st)])), collapse = ", "), "); diagnosis ",
                           switch(dg, none = "not decided yet", current = "accepted", `for review` = "accepted, but its evidence has changed: review it", deferred = "deferred", rejected = "rejected"), "."))
    }
    p <- if (opt_present(o) && length(o$options)) {
      res <- opt_res(); sl <- opt_sol_state()
      list(state = switch(sl, current = "done", `for review` = "out of date", "in progress"),
           detail = paste0(length(o$options), " options on ", length(o$criteria), " criteria",
                           if (!is.null(res) && !is.na(res$leader)) paste0("; ", if (length(res$tied)) paste0(paste(res$tied, collapse = " and "), " tie for the lead") else paste0(res$leader, " leads"), if (!is.na(res$stability)) paste0(" (", res$stability, "% stable)") else "") else "; not rated yet",
                           "; solution ", switch(sl, none = "not decided yet", current = "accepted", `for review` = "accepted, but its basis has changed: review it", deferred = "deferred", rejected = "rejected"), "."))
    }
    list(hypotheses = h, options = p)
  }
