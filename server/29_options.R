# server/29_options.R -- approval gates and the Options tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Approval gates and the Options tab (plan steps 2-4) ------------------
  # The decision log (R/decision_log.R) holds both gates; each decision keeps a
  # fingerprint of the evidence it rested on and is shown FOR REVIEW when that
  # changes -- never undone silently (blueprint 6).
  bill_author_name <- function() trimws(input$bill_name %||% "")
  prob_methods <- function(p = rv$prob) {
    ap <- if (prob_present(p)) p$structure$approach else NULL
    if (is.null(ap)) return(character(0))
    c(.cae_str(ap$primary$id), vapply(ap$secondary %||% list(), function(m) .cae_str(m$id), ""))
  }
  hyp_diag_fp <- reactive({ e <- dl_latest(rv$decisions, "diagnosis"); if (is.null(e) || !hyp_present(rv$hyp)) "" else dl_fingerprint(hyp_evidence_basis(rv$hyp, e$items)) })
  hyp_diag_state <- reactive(dl_state(rv$decisions, "diagnosis", hyp_diag_fp()))
  hyp_accepted <- function() {   # the causes of the latest accepted diagnosis, id -> statement
    e <- dl_latest(rv$decisions, "diagnosis"); r <- rv$hyp
    if (is.null(e) || !e$action %in% c("accept", "modify") || !hyp_present(r)) return(character(0))
    ids <- intersect(c(e$detail$causes %||% character(0), e$detail$contributing %||% character(0)), names(r$hypotheses))
    stats::setNames(vapply(ids, function(i) r$hypotheses[[i]]$statement, ""), ids)
  }
  output$hyp_approval <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || length(r$hypotheses) < 2) return(p(class = "text-muted small", "Build the register first."))
    rv$hyp_rev
    hs <- r$hypotheses; ids <- names(hs); labs <- paste0(ids, " (", tolower(vapply(hs, function(h) HYP_STATUS_LABELS[[h$status]], "")), "): ", substr(vapply(hs, function(h) h$statement, ""), 1, 80))
    e <- dl_latest(rv$decisions, "diagnosis")
    sel_c <- if (!is.null(e)) e$detail$causes else ids[vapply(hs, function(h) h$status %in% c("VERIFIED", "STRONGLY_SUPPORTED"), NA)]
    sel_k <- if (!is.null(e)) e$detail$contributing else ids[vapply(hs, function(h) identical(h$status, "PLAUSIBLE"), NA)]
    st <- isolate(hyp_diag_state())
    tagList(
      p(class = paste("small", if (identical(st, "for review")) "text-warning" else "text-muted"), icon(if (identical(st, "for review")) "triangle-exclamation" else "gavel"), " ",
        dl_state_line(rv$decisions, "diagnosis", isolate(hyp_diag_fp()))),
      p(tags$b(DL_QUESTIONS[["diagnosis"]])),
      layout_columns(col_widths = c(6, 6),
        checkboxGroupInput("hyp_dec_cause", "Accepted as causes", choices = stats::setNames(ids, labs), selected = intersect(sel_c, ids), width = "100%"),
        checkboxGroupInput("hyp_dec_contrib", "Contributing (can coexist with them)", choices = stats::setNames(ids, labs), selected = intersect(sel_k, ids), width = "100%")),
      layout_columns(col_widths = c(8, 4),
        textAreaInput("hyp_dec_why", "Why (needed to reject or to accept with changes)", rows = 2, width = "100%"),
        textInput("hyp_dec_who", "Decided by", value = if (!is.null(e) && nzchar(e$who)) e$who else bill_author_name(), width = "100%")),
      div(actionButton("hyp_dec_accept", "Accept", class = "btn-sm btn-primary"), actionButton("hyp_dec_modify", "Accept with changes", class = "btn-sm"),
          actionButton("hyp_dec_reject", "Reject", class = "btn-sm"), actionButton("hyp_dec_defer", "Defer", class = "btn-sm"),
          if (length(hyp_accepted())) actionButton("hyp_to_invention", "Send the accepted causes to the Invention brief", icon = icon("lightbulb"), class = "btn-sm")))
  })
  hyp_record_decision <- function(action) {
    r <- rv$hyp; if (!hyp_present(r)) return()
    cs <- intersect(input$hyp_dec_cause %||% character(0), names(r$hypotheses)); ks <- setdiff(intersect(input$hyp_dec_contrib %||% character(0), names(r$hypotheses)), cs)
    why <- trimws(input$hyp_dec_why %||% "")
    if (action %in% c("accept", "modify") && !length(cs)) { showNotification("Tick at least one hypothesis as a cause.", type = "warning"); return() }
    if (action %in% c("reject", "modify") && !nzchar(why)) { showNotification("Say why.", type = "warning"); return() }
    items <- c(cs, ks)
    for (id in names(r$hypotheses))   # a rejected or deferred diagnosis leaves none standing from an earlier acceptance
      r$hypotheses[[id]]$disposition <- if (!action %in% c("accept", "modify")) NULL else if (id %in% cs) "accepted as a cause" else if (id %in% ks) "contributing" else "set aside"
    sm <- if (action %in% c("accept", "modify")) paste0("causes ", paste(cs, collapse = ", "), if (length(ks)) paste0("; contributing ", paste(ks, collapse = ", ")) else "") else ""
    rv$hyp <- r
    rv$decisions <- dl_add(rv$decisions, "diagnosis", action, items, input$hyp_dec_who %||% "", why,
                           dl_fingerprint(hyp_evidence_basis(r, items)), sm, list(causes = cs, contributing = ks))
    hyp_bump(); log_event("INFO", paste0("Diagnosis ", tolower(DL_ACTIONS[[action]]), if (nzchar(sm)) paste0(": ", sm) else "", "."))
    showNotification(paste0("Diagnosis ", tolower(DL_ACTIONS[[action]]), "."), type = "message")
  }
  observeEvent(input$hyp_dec_accept, hyp_record_decision("accept"))
  observeEvent(input$hyp_dec_modify, hyp_record_decision("modify"))
  observeEvent(input$hyp_dec_reject, hyp_record_decision("reject"))
  observeEvent(input$hyp_dec_defer, hyp_record_decision("defer"))
  observeEvent(input$hyp_to_invention, {   # plan step 4.2: accepted causes into the Invention brief
    cs <- hyp_accepted(); if (!length(cs)) return()
    cur <- trimws(input$inv_problem %||% "")
    add <- paste0("Causes to address (accepted on the Hypotheses tab):\n", paste0("- ", names(cs), ": ", cs, collapse = "\n"))
    updateTextAreaInput(session, "inv_problem", value = if (nzchar(cur)) paste0(cur, "\n\n", add) else add)
    go_tab("Invention"); showNotification("The accepted causes are in the Invention brief.", type = "message")
  })
  output$hyp_pdf <- downloadHandler(filename = function() out_filename("Hypotheses", "pdf"), content = function(file) {
    ensure_writable(file); r <- rv$hyp
    body <- if (hyp_present(r)) hyp_report_html(r, dl_html(rv$decisions, "diagnosis")) else "<p>No register yet.</p>"
    pdf_or_text(file, function() billed_html(.html_doc("Hypothesis register", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "hypotheses"),
                function() billed_text(html_to_plain(body), "hypotheses"), title = "Hypothesis register", subtitle = if (hyp_present(r)) r$question else "",
                plain = isTRUE(rv$running) || !hyp_present(r))
  })

  # Options tab
  opt_bump <- function() rv$opt_rev <- (isolate(rv$opt_rev) %||% 0) + 1
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    third <- setdiff(c(intersect(PROVIDER_PRIORITY, ch), ch), c(d$drafter, d$challenger, "perplexity"))
    def <- list(rater_a = d$drafter, rater_b = d$challenger, challenger = if (length(third)) third[1] else d$challenger, generator = d$drafter)
    for (r in names(def)) {
      id <- paste0("opt_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else def[[r]])
    }
  })
  opt_roles <- function(which = c("rater_a", "rater_b", "challenger")) {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    stats::setNames(lapply(which, function(r) mk(input[[paste0("opt_", r)]] %||% "")), which)
  }
  output$opt_method_note <- renderUI({
    m <- prob_methods(); hit <- intersect(m, c("mcda", "pareto"))
    if (length(hit)) p(class = "small", style = "color:#1f3a5f;", icon("compass"), " Recommended by the Problem tab's approach (",
                       paste(vapply(hit, function(x) .cae_str(pst_method(cfg, x)$name) %||% x, ""), collapse = ", "), ").")
  })
  output$opt_sources <- renderUI({
    ni <- if (inv_present(rv$inv)) length(Filter(function(i) is.null(i$merged_into), rv$inv$ideas %||% list())) else 0L
    nc <- if (is.list(rv$consensus)) length(rv$consensus$recommendations %||% list()) + length(rv$consensus$decision_matrix %||% list()) else 0L
    nr <- if (rca_present(rv$rca)) sum(vapply(rv$rca$analyses %||% list(), function(a) length(a$actions$root %||% character(0)) + length(a$actions$prevention %||% character(0)), 0)) else 0
    np <- if (prob_analysed(rv$prob)) length(rv$prob$analysis$criteria %||% list()) else 0L
    tagList(
      checkboxInput("opt_src_inv", sprintf("The Invention run's ideas (%d)", ni), ni > 0),
      checkboxInput("opt_src_con", sprintf("The consensus's recommendations and the panel's pros and cons (%d)", nc), nc > 0),
      checkboxInput("opt_src_rca", sprintf("Root Cause's suggested actions (%d)", as.integer(nr)), FALSE),
      checkboxInput("opt_src_prob", sprintf("The Problem tab's success criteria (%d) and constraints, as criteria and must-haves", np), np > 0),
      checkboxGroupInput("opt_general", "General criteria", choices = stats::setNames(names(OPT_GENERAL), vapply(OPT_GENERAL, `[[`, "", "name")),
                         selected = c("cost", "time", "feasibility", "risk"), inline = TRUE))
  })
  opt_busy <- function() { if (!job_running("opt")) return(FALSE); showNotification("Wait for the options job to finish (or cancel it).", type = "warning"); TRUE }
  observeEvent(input$opt_gather, {
    if (opt_busy()) return()
    q <- if (prob_analysed(rv$prob)) rv$prob$analysis$statement %||% "" else ""
    if (!nzchar(q)) q <- if (hyp_present(rv$hyp)) rv$hyp$question else trimws(input$topic %||% "")
    reg <- if (opt_present(rv$opt)) rv$opt else opt_new(q, input$topic %||% "", rv$debate_id %||% "")
    n0 <- length(reg$options)
    if (isTRUE(input$opt_src_inv)) reg <- opt_from_inventions(reg, rv$inv)
    if (isTRUE(input$opt_src_con)) reg <- opt_from_consensus(reg, rv$consensus)
    if (isTRUE(input$opt_src_rca) && rca_present(rv$rca)) reg <- opt_from_rca(reg, rv$rca)
    if (isTRUE(input$opt_src_prob) && prob_analysed(rv$prob)) reg <- opt_from_problem(reg, rv$prob)
    reg <- opt_add_general(reg, input$opt_general %||% character(0))
    for (ln in strsplit(input$opt_user_text %||% "", "\n", fixed = TRUE)[[1]]) reg <- opt_add_option(reg, ln, "", list(source = "user", label = "You"))
    attr(reg, "id") <- NULL
    rv$opt <- reg; opt_bump()
    showNotification(sprintf("%d option%s, %d criteria, %d must-have%s.", length(reg$options), if (length(reg$options) == 1) "" else "s",
                             length(reg$criteria), length(reg$musts), if (length(reg$musts) == 1) "" else "s"), type = "message")
  })
  output$opt_generate_note <- renderUI({
    cs <- hyp_accepted()
    if (!length(cs)) return(p(class = "small text-muted", "No diagnosis accepted yet (Hypotheses tab, step 5)."))
    e <- opt_estimate(cfg, opt_roles("generator"), rv$opt, generate = TRUE)
    p(class = "small text-muted", sprintf("For %s. About $%.3f.", paste(names(cs), collapse = ", "), e$high))
  })
  opt_status_at <- function(where) renderUI(if (identical(rv$opt_job_where %||% "rate", where)) job_status_ui("opt", "Options"))
  output$opt_job_status_generate <- opt_status_at("generate")
  output$opt_job_status_rate <- opt_status_at("rate")
  observeEvent(input$cancel_job_opt, { job_cancel("opt"); showNotification("Options job stopped.", type = "message") })
  opt_apply <- function(js, token, what) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Options result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("opt", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Options: ", n))
    jrows <- tryCatch({ job <- job_last[["opt"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL)
    if (!opt_present(r) || !isTRUE(r$ok)) {
      log_event("ERROR", paste0("Options ", what, " failed: ", r$error %||% "?"))
      showNotification(paste0("Options ", what, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cur <- isolate(rv$opt)
    if (opt_present(cur)) for (id in intersect(names(r$criteria), names(cur$criteria))) r$criteria[[id]]$weight <- cur$criteria[[id]]$weight   # weights moved while it ran
    r$cost <- rca_cost_add(cur$cost, rca_cost(jrows, r$usage, cfg)); r$usage <- list()
    rv$opt <- r; opt_bump()
    showNotification(if (identical(what, "generate")) sprintf("%d options now.", length(r$options)) else paste0("Rated. ", opt_compute(r)$line), type = "message", duration = 10)
  }
  observeEvent(input$opt_generate, {
    if (opt_busy()) return()
    cs <- hyp_accepted(); if (!length(cs)) { showNotification("Accept a diagnosis on the Hypotheses tab first.", type = "warning"); return() }
    rl <- opt_roles("generator"); if (!nzchar(rl$generator$provider)) { showNotification("Choose a generator.", type = "warning"); return() }
    reg <- if (opt_present(rv$opt)) rv$opt else opt_new(if (hyp_present(rv$hyp)) rv$hyp$question else input$topic %||% "", input$topic %||% "", rv$debate_id %||% "")
    sec <- bg_keys_roles(rl); token <- rv$debate_token; reg$usage <- list()
    if (job_start("opt", "opt_job_generate", list(reg = reg, cfg = cfg, roles = sec$roles, causes = cs, language = input$language %||% ""), sec$secrets,
                  label = "Options: generating", on_done = function(js) opt_apply(js, token, "generate"))) rv$opt_job_where <- "generate"
  })
  output$opt_options_table <- DT::renderDT({
    r <- rv$opt
    t <- if (opt_present(r) && length(r$options)) data.frame(ID = names(r$options), Option = vapply(r$options, `[[`, "", "title"),
                                                              From = vapply(r$options, function(o) .cae_str(o$origin$label), ""),
                                                              Addresses = vapply(r$options, function(o) paste(o$addresses, collapse = ", "), ""), check.names = FALSE, stringsAsFactors = FALSE)
         else data.frame(Message = "No options yet: choose the sources and press Gather the options.")
    DT::datatable(t, rownames = FALSE, selection = if ("ID" %in% names(t)) "single" else "none", options = list(dom = "t", pageLength = 20))
  })
  opt_selected <- reactive({ r <- rv$opt; s <- input$opt_options_table_rows_selected
    if (!opt_present(r) || !length(s) || s > length(r$options)) NULL else names(r$options)[s] })
  output$opt_option_edit <- renderUI({
    id <- opt_selected(); r <- isolate(rv$opt); if (is.null(id)) return(NULL)
    o <- r$options[[id]]; hs <- if (hyp_present(rv$hyp)) names(rv$hyp$hypotheses) else character(0)
    card(card_header(paste0(id, ": ", o$title)), card_body(
      if (nzchar(o$description)) p(class = "small", o$description),
      selectInput("opt_ed_addresses", "Hypotheses (causes) it addresses", choices = hs, selected = intersect(o$addresses, hs), multiple = TRUE, width = "100%"),
      div(actionButton("opt_ed_save", "Save", class = "btn-sm btn-primary"), actionButton("opt_ed_remove", "Remove this option", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$opt_ed_save, { id <- opt_selected(); if (is.null(id) || opt_busy()) return()
    rv$opt <- opt_set_addresses(rv$opt, id, input$opt_ed_addresses %||% character(0)); showNotification("Saved.", type = "message") })
  observeEvent(input$opt_ed_remove, { id <- opt_selected(); if (is.null(id) || opt_busy()) return()
    rv$opt <- opt_remove_option(rv$opt, id); opt_bump(); showNotification(paste(id, "removed."), type = "message") })
  # The weight sliders are named per drawing (opt_w_<rev>_<criterion>): after a load or a
  # new gather the old sliders still hold their values for a moment, and under the same
  # names those values were written into the new register.
  opt_w_id <- function(cid, rev = isolate(rv$opt_rev) %||% 0) paste0("opt_w_", rev, "_", cid)
  output$opt_criteria_ui <- renderUI({
    rv$opt_rev; r <- isolate(rv$opt)
    if (!opt_present(r) || !length(r$criteria)) return(p(class = "text-muted small", "No criteria yet: gather the options, or add one below."))
    tagList(lapply(r$criteria, function(c) layout_columns(col_widths = c(5, 6, 1),
      div(tags$b(c$name), tags$br(), span(class = "small text-muted", c$guide)),
      sliderInput(opt_w_id(c$id), NULL, min = 0, max = 100, value = c$weight, step = 5, width = "100%"),
      tags$a(href = "#", title = "Remove", onclick = sprintf("Shiny.setInputValue('opt_crit_remove', '%s', {priority:'event'}); return false;", c$id), icon("xmark")))))
  })
  observe({   # weights from the sliders (no AI: the results recalculate at once)
    rv$opt_rev                            # re-run when the criteria change, so the new sliders are read
    r <- isolate(rv$opt); if (!opt_present(r) || !length(r$criteria)) return()
    w <- vapply(names(r$criteria), function(id) { v <- input[[opt_w_id(id)]]; if (is.null(v)) NA_real_ else as.numeric(v) }, 0)
    cur <- vapply(r$criteria, function(c) as.numeric(c$weight), 0)
    ch <- names(w)[!is.na(w) & w != cur]
    if (length(ch)) { for (id in ch) r <- opt_set_weight(r, id, w[[id]]); rv$opt <- r }
  })
  observeEvent(input$opt_crit_remove, { if (opt_busy() || !opt_present(rv$opt)) return(); rv$opt <- opt_remove_criterion(rv$opt, input$opt_crit_remove); opt_bump() })
  observeEvent(input$opt_crit_add, { if (opt_busy()) return()
    r <- if (opt_present(rv$opt)) rv$opt else opt_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    rv$opt <- opt_add_criterion(r, input$opt_new_crit, input$opt_new_crit_guide %||% "", 50); opt_bump()
    updateTextInput(session, "opt_new_crit", value = ""); updateTextInput(session, "opt_new_crit_guide", value = "") })
  output$opt_musts_ui <- renderUI({
    r <- rv$opt; if (!opt_present(r) || !length(r$musts)) return(p(class = "small text-muted", "No must-haves."))
    tagList(p(class = "small", tags$b("Must-haves"), " (checked before scoring):"),
            tags$ul(class = "small", lapply(r$musts, function(m) tags$li(tags$b(m$id), " ", m$text, " ",
              tags$a(href = "#", title = "Remove", onclick = sprintf("Shiny.setInputValue('opt_must_remove', '%s', {priority:'event'}); return false;", m$id), icon("xmark"))))))
  })
  observeEvent(input$opt_must_remove, { if (opt_busy() || !opt_present(rv$opt)) return(); rv$opt <- opt_remove_must(rv$opt, input$opt_must_remove) })
  observeEvent(input$opt_must_add, { if (opt_busy()) return()
    r <- if (opt_present(rv$opt)) rv$opt else opt_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    rv$opt <- opt_add_must(r, input$opt_new_must); updateTextInput(session, "opt_new_must", value = "") })
  output$opt_estimate <- renderUI({
    rl <- opt_roles(); if (!nzchar(rl$rater_a$provider)) return(span(class = "text-danger small", "No provider with a key (Settings)."))
    e <- opt_estimate(cfg, rl, rv$opt)
    p(class = "small", sprintf("Three AI calls, about $%.3f-$%.3f.", e$low, e$high),
      if (identical(rl$rater_a$provider, rl$rater_b$provider)) span(class = "text-warning", " The two raters should be different providers."),
      if (!is.null(rv$opt$cost)) span(class = "text-muted", paste0(" So far: ", rca_cost_line(rv$opt$cost), ".")))
  })
  observeEvent(input$opt_rate, {
    if (opt_busy()) return()
    r <- rv$opt; if (!opt_present(r) || !length(r$options) || !length(r$criteria)) { showNotification("Gather the options and criteria first.", type = "warning"); return() }
    rl <- opt_roles(); if (!all(nzchar(c(rl$rater_a$provider, rl$rater_b$provider, rl$challenger$provider)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    sec <- bg_keys_roles(rl); token <- rv$debate_token; r$usage <- list()
    log_event("INFO", sprintf("Options: rating %d options on %d criteria (raters %s and %s, challenger %s).", length(r$options), length(r$criteria),
                              rl$rater_a$provider, rl$rater_b$provider, rl$challenger$provider))
    if (job_start("opt", "opt_job_rate", list(reg = r, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Options: rating", on_done = function(js) opt_apply(js, token, "rating"))) rv$opt_job_where <- "rate"
  })
  opt_res <- reactive(if (opt_present(rv$opt)) opt_compute(rv$opt) else NULL)
  observe({   # the rating picker
    r <- rv$opt; if (!opt_present(r)) return()
    oi <- as.character(names(r$options) %||% character(0)); ci <- as.character(names(r$criteria) %||% character(0))   # names() of an empty list is NULL
    updateSelectInput(session, "opt_ov_option", choices = stats::setNames(oi, paste0(oi, ": ", substr(vapply(r$options, `[[`, "", "title"), 1, 50))),
                      selected = isolate(input$opt_ov_option))
    updateSelectInput(session, "opt_ov_crit", choices = stats::setNames(ci, vapply(r$criteria, `[[`, "", "name")), selected = isolate(input$opt_ov_crit))
  })
  observeEvent(input$opt_ov_set, { if (opt_busy() || !opt_present(rv$opt)) return()
    o <- input$opt_ov_option %||% ""; c <- input$opt_ov_crit %||% ""; if (!nzchar(o) || !nzchar(c)) return()
    rv$opt <- opt_set_rating(rv$opt, o, c, input$opt_ov_score %||% 3); showNotification(paste0("Your rating for ", o, " on ", rv$opt$criteria[[c]]$name, " is set."), type = "message") })
  output$opt_results <- renderUI({
    r <- rv$opt; res <- opt_res()
    if (!opt_present(r) || is.null(res)) return(p(class = "text-muted", "No results yet: gather the options, then rate them."))
    sc <- opt_scorecard(r, res); weak <- opt_weak_targets(r, rv$hyp)
    tagList(
      HTML(opt_table_html(r, res, rv$hyp)),
      p(tags$b("Sensitivity: "), res$line),
      if (length(res$flips)) tags$ul(class = "small", lapply(names(res$flips), function(c) tags$li(sprintf("%s: the leader changes to %s at a weight of %d (now %d).",
        r$criteria[[c]]$name, res$flips[[c]]$to, as.integer(res$flips[[c]]$at), as.integer(r$criteria[[c]]$weight))))),
      if (!is.null(sc)) p(class = "small text-muted", sc$line),
      if (length(weak)) p(class = "small text-warning", "Address only weak or rejected hypotheses: ", paste(weak, collapse = ", "), "."),
      if (length(r$assumptions)) tagList(p(tags$b("Assumptions behind the leader"), span(class = "small text-muted", " (the challenger; no score changed)")),
        tags$ol(class = "small", lapply(r$assumptions, function(a) tags$li(a$text, if (length(a$cells)) span(class = "text-muted", paste0(" (", paste(a$cells, collapse = ", "), ")")),
                                                                            if (nzchar(a$if_wrong)) tagList(tags$br(), "If wrong: ", a$if_wrong))))),
      if (length(r$notes)) p(class = "small text-muted", paste(r$notes, collapse = " ")))
  })
  opt_basis <- function(r, items) {   # what a solution decision rests on
    res <- opt_compute(r)
    list(w = vapply(r$criteria, function(c) c$weight, 0), cells = lapply(items, function(o) vapply(names(r$criteria), function(c) opt_cell(r, o, c)$value, 0)),
         leader = res$leader, filtered = names(res$filtered),
         hyp = if (hyp_present(rv$hyp)) lapply(unique(unlist(lapply(r$options[intersect(items, names(r$options))], `[[`, "addresses"))), function(h) rv$hyp$hypotheses[[h]]$status) else NULL)
  }
  opt_sol_fp <- reactive({ e <- dl_latest(rv$decisions, "solution"); if (is.null(e) || !opt_present(rv$opt)) "" else dl_fingerprint(opt_basis(rv$opt, e$items)) })
  opt_sol_state <- reactive(dl_state(rv$decisions, "solution", opt_sol_fp()))
  output$opt_approval <- renderUI({
    r <- rv$opt; res <- opt_res(); if (!opt_present(r) || is.null(res) || is.na(res$leader)) return(p(class = "text-muted small", "Rate the options first."))
    st <- opt_sol_state(); e <- dl_latest(rv$decisions, "solution")
    ch <- c(res$ranked, res$unrated)
    tagList(
      p(class = paste("small", if (identical(st, "for review")) "text-warning" else "text-muted"), icon(if (identical(st, "for review")) "triangle-exclamation" else "gavel"), " ",
        dl_state_line(rv$decisions, "solution", opt_sol_fp())),
      p(tags$b(DL_QUESTIONS[["solution"]])),
      layout_columns(col_widths = c(4, 5, 3),
        selectInput("opt_dec_option", "Option", choices = stats::setNames(ch, paste0(ch, ": ", substr(vapply(r$options[ch], `[[`, "", "title"), 1, 60))),
                    selected = if (!is.null(e) && length(e$items)) e$items[1] else res$leader, width = "100%"),
        textAreaInput("opt_dec_why", "Why (needed to reject or to accept with changes)", rows = 2, width = "100%"),
        textInput("opt_dec_who", "Decided by", value = if (!is.null(e) && nzchar(e$who)) e$who else bill_author_name(), width = "100%")),
      div(actionButton("opt_dec_accept", "Accept", class = "btn-sm btn-primary"), actionButton("opt_dec_modify", "Accept with changes", class = "btn-sm"),
          actionButton("opt_dec_reject", "Reject", class = "btn-sm"), actionButton("opt_dec_defer", "Defer", class = "btn-sm")))
  })
  opt_decide <- function(action) {
    r <- rv$opt; o <- input$opt_dec_option %||% ""; if (!opt_present(r) || is.null(r$options[[o]])) return()
    why <- trimws(input$opt_dec_why %||% "")
    if (action %in% c("reject", "modify") && !nzchar(why)) { showNotification("Say why.", type = "warning"); return() }
    res <- opt_compute(r)
    sm <- paste0(o, " (", r$options[[o]]$title, ")", if (!identical(o, res$leader)) paste0(", not the calculated leader ", res$leader) else ", the calculated leader")
    rv$decisions <- dl_add(rv$decisions, "solution", action, o, input$opt_dec_who %||% "", why, dl_fingerprint(opt_basis(r, o)), sm,
                           list(leader = res$leader, stability = res$stability))
    log_event("INFO", paste0("Solution ", tolower(DL_ACTIONS[[action]]), ": ", sm, "."))
    showNotification(paste0("Solution ", tolower(DL_ACTIONS[[action]]), ": ", sm, "."), type = "message")
  }
  observeEvent(input$opt_dec_accept, opt_decide("accept"))
  observeEvent(input$opt_dec_modify, opt_decide("modify"))
  observeEvent(input$opt_dec_reject, opt_decide("reject"))
  observeEvent(input$opt_dec_defer, opt_decide("defer"))
  output$opt_pdf <- downloadHandler(filename = function() out_filename("Options", "pdf"), content = function(file) {
    ensure_writable(file); r <- rv$opt; res <- if (opt_present(r)) opt_compute(r) else NULL
    body <- if (!is.null(res)) opt_report_html(r, res, rv$hyp, dl_html(rv$decisions, "solution")) else "<p>No options yet.</p>"
    pdf_or_text(file, function() billed_html(.html_doc("Options", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "options"),
                function() billed_text(html_to_plain(body), "options"), title = "Options", subtitle = if (opt_present(r)) r$question else "",
                plain = isTRUE(rv$running) || is.null(res))
  })


