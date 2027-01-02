# server/21_claims.R -- Consensus > Claims (Claim Adjudication Engine), and adjudication during the run.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Claim Adjudication Engine: Consensus > Claims ------------------------------
  # Adjudicates the CURRENT debate (run here, or loaded from Sessions). The judge
  # must not have sat on the panel: its choices leave panel providers out, and
  # failovers are filtered the same way, so a failed judge call can never hand
  # the verdict back to a debater.
  # (CAE_STATUS_COLOURS: R/argument_map.R, shared with the argument map)
  SOURCE_BADGE <- list(FOUND = c("Found", "#2E7D32"), MISMATCH = c("Mismatch", "#C62828"), POSSIBLE_MATCH = c("Check this", "#B26A00"),
                       NOT_FOUND = c("Not in databases", "#C62828"), NOT_CHECKABLE = c("Not checkable", "#5F6B76"),
                       NOT_VERIFIED = c("Not verified", "#5F6B76"), VERIFIED = c("Verified", "#2E7D32"))
  source_badge <- function(st) {
    b <- SOURCE_BADGE[[st %||% "NOT_VERIFIED"]] %||% c(tolower(st), "#5F6B76")
    tags$span(b[1], style = paste0("font-size:0.8em;padding:0 6px;border-radius:5px;background:", b[2], "1A;color:", b[2], ";"))
  }
  finding_badge <- function(fc) {
    lab <- switch(fc, SUPPORTED_BY_ABSTRACT = "Abstract supports", CONTRADICTED_BY_ABSTRACT = "Abstract contradicts",
                  NOT_ADDRESSED = "Abstract silent", CANNOT_TELL = "Abstract: can't tell", NO_ABSTRACT = "No abstract", fc)
    col <- switch(fc, SUPPORTED_BY_ABSTRACT = "#2E7D32", CONTRADICTED_BY_ABSTRACT = "#C62828", "#5F6B76")
    tags$span(lab, style = paste0("font-size:0.8em;padding:0 6px;border-radius:5px;border:1px solid ", col, ";color:", col, ";"))
  }
  # arXiv lookups on or off for this app (source_arxiv_on() reads it; the
  # background jobs get it with their environment).
  observeEvent(input$src_arxiv, Sys.setenv(DELIB_ARXIV = if (isTRUE(input$src_arxiv)) "1" else "0"))
  output$source_key_status <- renderUI({
    k <- source_keys(file.path(APP_DIR, ".secrets", "keys.txt"))
    p(class = "small", "OpenAlex key: ", if (nzchar(k$openalex)) "present" else "not set (optional; free at openalex.org, needed since Feb 2026)",
      br(), "Semantic Scholar key: ", if (nzchar(k$semantic_scholar)) "present" else "not set (optional; works without one, more slowly)")
  })
  cae_badge <- function(status, overridden = FALSE, narrowed = FALSE) {
    proc <- status %in% CAE_PROCEDURAL_STATUSES
    lab <- if (proc) "Not adjudicated" else tools::toTitleCase(tolower(status))
    tagList(tags$span(lab, title = status, style = paste0(
      "display:inline-block;padding:1px 8px;border-radius:6px;font-size:0.8em;white-space:nowrap;",
      if (proc) "border:1px dashed #8a949c;color:#5F6B76;" else
        paste0("background:", CAE_STATUS_COLOURS[[status]], "1A;color:", CAE_STATUS_COLOURS[[status]], ";"))),
      if (isTRUE(narrowed)) tags$span(" narrowed", title = "The proponent narrowed this claim; the verdict is on the narrowed wording",
                                      style = "font-size:0.75em;color:#1565C0;"),
      if (isTRUE(overridden)) tags$span(" manual", style = "font-size:0.75em;color:#B26A00;"))
  }
  cae_panel <- reactive(cae_panel_providers(rv$history, rv$agents))
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    # Perplexity may judge (the default judge: the user's choice, 2026-12-23).
    ch <- ch[ch %in% keyed & !(ch %in% c("local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_panel())]
    use <- if (length(indep)) indep else ch
    cur <- isolate(input$cae_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else cae_default_judge(use)
    updateSelectInput(session, "cae_provider", choices = use, selected = sel)
  })
  cae_model <- model_picker("cae_provider", "cae_model")
  output$cae_estimate <- renderUI({
    if (!length(rv$history))
      return(p(class = "text-muted small", "No debate yet: run one, or load a saved debate, then adjudicate it here."))
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) return(p(class = "text-danger small", "No judge available: add a key for a provider that is not on the panel (Settings)."))
    e <- cae_estimate(rv$history, cfg, prov, cae_model(), input$cae_level %||% "standard")
    unjudged <- cae_present(rv$cae) && is.null(rv$cae$completed_at) && length(rv$cae$claims) > 0
    tagList(
      if (unjudged) div(class = "small", style = "margin-bottom:4px;",
        "This debate's claims were recorded during the run, but the judge has not ruled yet (the run was stopped early). ",
        actionButton("cae_finish_btn", "Run the judge", class = "btn-sm btn-outline-primary")),
      p(class = "small", sprintf("About %d AI calls on %s, roughly $%.2f-$%.2f.", e$calls, e$model, e$low, e$high),
        if (prov %in% cae_panel()) span(class = "text-danger", " This provider sat on the panel -- its verdicts would not be independent."),
        if (cae_present(rv$cae)) span(class = "text-muted", if (isTRUE(rv$cae$live))
          " 'Adjudicate this debate' re-reads the transcript from scratch and replaces the record made during the run, including its assignments and any overrides." else
          " Running again replaces the current adjudication, including any overrides.")))
  })
  observeEvent(input$cae_run, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    if (!length(rv$history)) { return(step_block("There is no debate to adjudicate yet.", DELIB_STEPS)) }
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a judge provider that has a key.", type = "warning"); return() }
    panel <- cae_panel()
    fb <- Filter(function(f) !(f$provider %in% panel), meta_fallbacks(prov))
    state <- list(topic = input$topic, problem_details = input$problem_details, history = rv$history,
                  agents = rv$agents, kg = rv$kg)
    log_event("INFO", paste0("Claim adjudication started: judge ", prov, " / ", cae_model() %||% meta_default_model(cfg, prov),
                             ", level ", input$cae_level, "."))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    args <- list(state = state, cfg = cfg, provider = prov, api_key = sec$api_key, model = cae_model(),
                 level = input$cae_level %||% "standard", fallbacks = sec$fallbacks, language = input$language %||% "",
                 check_sources = !identical(input$cae_check_sources, FALSE),
                 strict_sources = !identical(input$cae_strict_sources, FALSE),
                 crossref_email = input$cae_crossref_email %||% "")
    token <- rv$debate_token
    job_start("cae", "cae_job_adjudicate", args, sec$secrets, label = "Claim adjudication",
              on_done = function(js) cae_apply_adjudication(js, token))
  })
  # Apply a finished adjudication. Guarded: nothing here may disconnect the
  # session (review, 2026-12-13); a result for an older debate is discarded.
  cae_apply_adjudication <- function(js, token) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Claim adjudication result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    cae <- if (identical(js$state, "done")) js$result else
      list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list(), notes = character(0))
    if (!isTRUE(cae$ok)) log_event("ERROR", paste0("Claim adjudication failed: ", cae$error))
    record_job_usage("cae", cae$usage)
    for (n in cae$notes) log_event("WARN", paste0("Claim adjudication: ", n))
    if (!isTRUE(cae$ok)) {
      showNotification(paste0("Adjudication failed: ", cae$error), type = "error", duration = 10); return()
    }
    had_audit <- length(rv$cae$method_audits %||% list()) > 0
    rv$cae <- cae
    # The Root Cause tab's effects linked claims by id; the new register numbers
    # them afresh, so link them again by their text.
    if (rca_present(rv$rca) && length(rv$rca$effects)) {
      r <- rca_relink_claims(rv$rca, cae); n <- attr(r, "relinked"); attr(r, "relinked") <- NULL
      rv$rca <- r
      if (isTRUE(n[["lost"]] > 0)) log_event("WARN", sprintf("Root cause: %d of the effects' claim links were not found in the new adjudication and were dropped.", n[["lost"]]))
    }
    if (hyp_present(rv$hyp) && length(rv$hyp$evidence)) {   # the register's claim evidence follows the new statuses (plan step 2.3)
      h <- hyp_relink_claims(rv$hyp, cae); k <- attr(h, "relinked"); attr(h, "relinked") <- NULL
      rv$hyp <- h; if (exists("hyp_bump", mode = "function")) hyp_bump()
      if (isTRUE(k[["lost"]] > 0)) log_event("WARN", sprintf("Hypotheses: %d evidence item(s) came from claims no longer in the register and no longer count as reliable.", k[["lost"]]))
    }
    if (length(rv$mth_attachments)) {   # source ids were reassigned: match the attached texts again
      rv$mth_attachments <- lapply(rv$mth_attachments, function(a) { a$evidence_id <- method_match_attachment(cae, a$text); a })
    }
    if (had_audit) showNotification("The methodology audit belonged to the previous adjudication; run it again if needed.",
                                    type = "message", duration = 8)
    m <- cae$metrics
    showNotification(sprintf("Adjudicated: %d claims registered, %d in scope.%s", m$claims_registered, m$claims_in_scope,
                             if (length(cae$notes)) " Some steps had problems -- see Notes." else ""),
                     type = "message", duration = 8)
  }
  output$cae_summary <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae)) return(NULL)
    m <- cae_metrics(cae, if (!is.null(rv$consensus$claim_audit) && !cae_audit_stale(cae, rv$consensus$claim_audit)) rv$consensus$claim_audit)
    inscope <- cae_in_scope(cae)
    st <- vapply(inscope, function(c) c$resolution_status, "")
    box <- function(label, n, col) div(style = "background:#f5f6f7;border-radius:8px;padding:6px 10px;",
                                       div(class = "small text-muted", label),
                                       div(style = paste0("font-size:1.4em;font-weight:500;color:", col, ";"), n))
    pc <- function(x) if (is.na(x)) "n/a" else paste0(x, "%")
    tagList(
      layout_columns(col_widths = rep(2, 6),
        box("Supported", sum(st == "SUPPORTED"), CAE_STATUS_COLOURS[["SUPPORTED"]]),
        box("Contradicted", sum(st == "CONTRADICTED"), CAE_STATUS_COLOURS[["CONTRADICTED"]]),
        box("Contested", sum(st == "CONTESTED"), CAE_STATUS_COLOURS[["CONTESTED"]]),
        box("Unresolved", sum(st == "UNRESOLVED"), "#333"),
        # Narrowed claims also carry their own verdict, so this box overlaps the others.
        box("Narrowed / withdrawn", sum(st %in% c("MODIFIED", "WITHDRAWN", "SUPERSEDED") |
                                        vapply(inscope, function(c) !identical(c$current_text, c$claim_text), logical(1))),
            CAE_STATUS_COLOURS[["MODIFIED"]]),
        box("Not adjudicated", sum(st %in% CAE_PROCEDURAL_STATUSES), "#5F6B76")),
      p(class = "small", style = "margin-top:6px;",
        sprintf("Adjudication coverage %s · counterargument coverage %s · evidence traceability %s · falsifiability %s · cited sources found in a database %s",
                pc(m$adjudication_coverage), pc(m$counterargument_coverage), pc(m$evidence_traceability),
                pc(m$falsifiability_coverage), pc(m$sources_verified)),
        if (!is.null(m$sources) && m$sources$total > 0) tagList(br(), {
          ss <- m$sources; b <- ss$by_status
          if (!isTRUE(ss$checked)) span(class = "text-muted", sprintf("%d sources, not checked against databases.", ss$total))
          else span(sprintf("Sources: %d found · %d not found · %d mismatch · %d to check · %d not checkable · abstracts support %d, contradict %d, silent %d, none %d",
                            b[["FOUND"]], b[["NOT_FOUND"]], b[["MISMATCH"]], b[["POSSIBLE_MATCH"]], b[["NOT_CHECKABLE"]],
                            ss$abstract_supports, ss$abstract_contradicts, ss$abstract_silent, ss$no_abstract))
        }),
        br(), span(class = "text-muted", sprintf(
          "%d claims registered, %d in scope (%s level), %d challenges, %d claimant answers, %d sources, %d falsification conditions. Judge: %s / %s.%s",
          m$claims_registered, m$claims_in_scope, cae$level, m$challenges, m$responses, m$evidence, m$falsification,
          cae$judge$provider %||% "?", cae$judge$model %||% "?",
          if (m$overrides) sprintf(" %d status(es) overridden by hand.", m$overrides) else ""))),
      if (length(cae$notes)) tags$details(tags$summary(class = "small text-warning", sprintf("Notes (%d)", length(cae$notes))),
                                          tags$ul(class = "small", lapply(cae$notes, tags$li))))
  })
  cae_view <- reactive({
    cae <- rv$cae
    if (!cae_present(cae)) return(claims_table(NULL))
    tb <- claims_table(cae)
    f <- input$cae_filter %||% "all"
    scope <- names(cae_in_scope(cae))
    keep <- switch(f, all = rep(TRUE, nrow(tb)), scope = tb$id %in% scope,
                   changed = tb$status %in% c("MODIFIED", "WITHDRAWN", "SUPERSEDED") | tb$narrowed,
                   procedural = tb$status %in% CAE_PROCEDURAL_STATUSES & tb$id %in% scope,
                   tb$status == f)
    tb[keep, , drop = FALSE]
  })
  output$cae_table <- DT::renderDT({
    tb <- cae_view()
    if (!nrow(tb)) return(DT::datatable(data.frame(Message = if (cae_present(rv$cae)) "No claims match this filter." else
      "Not adjudicated yet."), rownames = FALSE, options = list(dom = "t")))
    show <- data.frame(ID = tb$id, Claim = htmltools::htmlEscape(tb$claim), Type = tolower(tb$type),
                       Criticality = tolower(tb$criticality), Proposer = htmltools::htmlEscape(tb$proposer),
                       Rd = tb$round,
                       Status = vapply(seq_len(nrow(tb)), function(i) as.character(cae_badge(tb$status[i], tb$overridden[i], tb$narrowed[i])), ""),
                       Challenges = tb$challenges, Answers = tb$responses,
                       Sources = ifelse(tb$sources_checked, sprintf("%d (%d found)", tb$evidence, tb$sources_found), as.character(tb$evidence)),
                       Gates = tb$gates,
                       stringsAsFactors = FALSE)
    DT::datatable(show, rownames = FALSE, escape = FALSE, selection = "single",
                  options = list(pageLength = 10, dom = "tip", autoWidth = FALSE,
                                 columnDefs = list(list(width = "40%", targets = 1))))
  })
  cae_selected <- reactive({
    i <- input$cae_table_rows_selected
    tb <- cae_view()
    if (length(i) != 1 || i > nrow(tb) || !cae_present(rv$cae)) return(NULL)
    tb$id[i]
  })
  output$cae_detail <- renderUI({
    id <- cae_selected()
    if (is.null(id)) return(if (cae_present(rv$cae)) p(class = "text-muted small", "Select a claim to see its record.") else NULL)
    cae <- rv$cae; c <- cae$claims[[id]]
    adj <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
    sec <- function(title, ...) div(style = "margin-top:8px;", div(class = "small text-muted", title), ...)
    hist <- Filter(function(h) identical(h$claim_id, id), cae$status_history)
    sc <- c$scope
    card(card_body(
      div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap;",
          tags$code(id), cae_badge(c$resolution_status, c$overridden, !identical(c$current_text, c$claim_text)),
          span(class = "small text-muted", sprintf("%s · %s · proposed by %s in round %d", tolower(c$criticality),
                                                   tolower(c$claim_type), c$proposer_agent, c$round_created)),
          div(style = "margin-left:auto;", actionButton("cae_override_btn", "Override status", icon = icon("pen"),
                                                        class = "btn-sm btn-outline-secondary"))),
      p(style = "margin:6px 0 0;", c$current_text),
      if (!identical(c$current_text, c$claim_text)) p(class = "small text-muted", "Originally: ", c$claim_text),
      p(class = "small text-muted", sprintf("Scope: %s%s%s", if (nzchar(sc$population)) sc$population else "population unstated",
                                            if (nzchar(sc$context)) paste0("; ", sc$context) else "",
                                            if (length(sc$conditions)) paste0("; ", paste(sc$conditions, collapse = "; ")) else "")),
      if (length(c$also_asserted_by)) p(class = "small text-muted", "Also asserted by: ",
        paste(vapply(c$also_asserted_by, function(p) sprintf("%s (round %d)", p$agent, p$round), ""), collapse = ", ")),
      layout_columns(col_widths = c(6, 6),
        div(
          sec("Status history", tags$ol(class = "small", style = "padding-left:1.2em;margin:0;", lapply(hist, function(h)
            tags$li(sprintf("%s%s -- %s", if (is.na(h$round)) "" else paste0("R", h$round, " "), h$new_status, h$reason),
                    if (isTRUE(h$override)) span(style = "color:#B26A00;", sprintf(" (override by %s)", h$operator %||% "?")))))),
          sec("Challenges and answers", if (!length(c$challenge_ids)) p(class = "small", "None on record.") else
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(c$challenge_ids, function(h) {
              ch <- cae$challenges[[h]]
              ans <- Filter(function(r) identical(r$challenge_id, h), cae$responses[c$response_ids])
              tags$li(tags$b(h), sprintf(" %s, %s, round %d%s: ", tolower(ch$challenge_type), ch$challenger_agent, ch$round_created,
                                         if (!is.null(ch$quality_grade)) sprintf(", grade %d/4", ch$quality_grade) else ""),
                      ch$challenge_text,
                      if (length(ans)) tags$ul(lapply(ans, function(r) tags$li(sprintf("%s %s: ", r$responding_agent, tolower(r$response_type)),
                        r$response_text, if (!is.null(r$adequate)) span(class = if (isTRUE(r$adequate)) "text-success" else "text-danger",
                                                                         if (isTRUE(r$adequate)) " (adequate)" else " (not adequate)")))) else
                        if (!identical(ch$source, "adjudicator")) div(class = "text-danger", "No answer from the claimant."))
            }))),
          if (length(adj$gates$failed_gates)) sec("Acceptance gates not met",
            p(class = "small", paste(gsub("_", " ", adj$gates$failed_gates), collapse = "; ")))),
        div(
          sec("Evidence", if (!length(c(c$supporting_evidence_ids, c$opposing_evidence_ids))) p(class = "small", "No source cited.") else
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(c(c$supporting_evidence_ids, c$opposing_evidence_ids), function(e) {
              ev <- cae$evidence[[e]]
              mr <- ev$matched_record
              tags$li(tags$b(e), if (e %in% c$supporting_evidence_ids) " supports: " else " opposes: ", ev$source_title,
                      sprintf(" (%s) ", tolower(gsub("_", " ", ev$source_type))), source_badge(ev$verification_status),
                      if (!is.null(ev$finding_check)) tagList(" ", finding_badge(ev$finding_check)),
                      if (!is.null(mr)) div(class = "text-muted", style = "margin-left:0.5em;",
                        "Record: ", mr$title, sprintf(" (%s%s)", if (is.na(mr$year %||% NA)) "?" else mr$year,
                                                       if (nzchar(mr$venue %||% "")) paste0(", ", mr$venue) else ""),
                        if (nzchar(mr$doi %||% "")) tagList(" ", tags$a(paste0("doi:", mr$doi), href = paste0("https://doi.org/", mr$doi), target = "_blank")),
                        if (nzchar(mr$arxiv_id %||% "")) tagList(" ", tags$a(paste0("arXiv:", mr$arxiv_id), href = paste0("https://arxiv.org/abs/", mr$arxiv_id), target = "_blank")),
                        if (source_is_preprint(mr)) tags$span(style = "color:#B26A00;font-weight:600;", paste0(" -- ", source_preprint_label))),
                      if (nzchar(ev$verification_note %||% "")) div(class = "text-muted", style = "margin-left:0.5em;", ev$verification_note),
                      if (!is.null(ev$finding_quote)) div(style = "margin-left:0.5em;font-style:italic;", paste0("Abstract: \"", ev$finding_quote, "\"")),
                      if (!is.null(ev$grades[[id]])) div(class = "text-muted", style = "margin-left:0.5em;",
                        sprintf("Grade for this claim: %s -- %s", tolower(ev$grades[[id]]$overall_grade %||% "?"),
                                paste(vapply(names(ev$grades[[id]]$quality_dimensions), function(d) {
                                  q <- ev$grades[[id]]$quality_dimensions[[d]]
                                  sprintf("%s %s", gsub("_", " ", d), if (isTRUE(q$missing)) "n/a" else q$score) }, ""), collapse = ", "))),
                      if (isTRUE(ev$withdrawn)) div(class = "text-danger", style = "margin-left:0.5em;", "Withdrawn by the debater."),
                      if (!is.null(cae$method_audits[[e]])) { mf <- method_findings_for(cae, e)
                        ns <- table(factor(vapply(mf, `[[`, "", "severity"), levels = METHOD_SEVERITIES))
                        div(style = "margin-left:0.5em;color:#8E3B00;", sprintf("Methodology audit: %s -- %d critical, %d major (see below).",
                          tolower(gsub("_", " ", cae$method_audits[[e]]$overall$assessment %||% "?")), ns[["CRITICAL"]], ns[["MAJOR"]])) })
            }))),
          if (length(c$falsification_ids)) sec("Falsification", tags$ul(class = "small", style = "padding-left:1.2em;margin:0;",
            lapply(c$falsification_ids, function(f) { fl <- cae$falsification[[f]]
              tags$li(tags$b(f), " ", fl$falsification_statement, span(class = "text-muted", sprintf(" -- %s", tolower(gsub("_", " ", fl$evaluation_status))))) }))),
          if (!is.null(adj)) sec(sprintf("Reasons (%s)", adj$adjudicator %||% "judge"),
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(adj$reasons, tags$li))),
          if (length(adj$evidence_assessment$evidence_gaps)) sec("Evidence gaps",
            p(class = "small", paste(adj$evidence_assessment$evidence_gaps, collapse = "; ")))))
    ))
  })
  observeEvent(input$cae_override_btn, {
    id <- cae_selected(); req(id)
    if (job_running("cae")) { showNotification("Wait for the claim adjudication running in the background to finish.", type = "warning"); return() }
    showModal(modalDialog(title = paste("Override the status of", id),
      selectInput("cae_ovr_status", "New status", choices = setNames(CAE_FINAL_STATUSES, tools::toTitleCase(tolower(CAE_FINAL_STATUSES))),
                  selected = rv$cae$claims[[id]]$resolution_status),
      textAreaInput("cae_ovr_reason", "Reason (required)", rows = 3, width = "100%"),
      textInput("cae_ovr_operator", "Your name", value = Sys.info()[["user"]] %||% ""),
      uiOutput("cae_ovr_error"),
      p(class = "small text-muted", "The override is recorded with your name and reason, and the claim is marked 'manual' everywhere."),
      footer = tagList(modalButton(label = "Cancel"), actionButton("cae_ovr_ok", "Override", class = "btn-primary"))))
  })
  observeEvent(input$cae_ovr_ok, {
    id <- cae_selected(); req(id)
    if (!nzchar(trimws(input$cae_ovr_reason %||% ""))) {
      output$cae_ovr_error <- renderUI(div(class = "text-danger small", "Give a reason for the override.")); return()
    }
    if (!nzchar(trimws(input$cae_ovr_operator %||% ""))) {
      output$cae_ovr_error <- renderUI(div(class = "text-danger small", "Enter your name.")); return()
    }
    res <- tryCatch(cae_override(rv$cae, id, input$cae_ovr_status, input$cae_ovr_reason, trimws(input$cae_ovr_operator)),
                    error = function(e) e)
    if (inherits(res, "error")) { output$cae_ovr_error <- renderUI(div(class = "text-danger small", conditionMessage(res))); return() }
    rv$cae <- res
    log_event("INFO", sprintf("Claim %s overridden to %s by %s: %s", id, input$cae_ovr_status, trimws(input$cae_ovr_operator), trimws(input$cae_ovr_reason)))
    output$cae_ovr_error <- renderUI(NULL)
    removeModal()
  })
  # ---- Claim adjudication during the run (sidebar; CAE step 2) --------------------
  cae_badge_id <- function(c) {
    st <- c$resolution_status
    col <- if (st %in% CAE_PROCEDURAL_STATUSES) "#5F6B76" else CAE_STATUS_COLOURS[[st]]
    tags$code(c$claim_id, style = paste0("font-size:0.75em;color:", col, ";border:1px ",
                                         if (st %in% CAE_PROCEDURAL_STATUSES) "dashed" else "solid", " ", col, ";padding:0 4px;"))
  }
  # Judge settings from a loaded debate, applied when the pickers next fill
  # (plain environment, not reactive: the pickers' own observers consume it).
  cae_pending <- new.env()
  cae_live_panel <- reactive({
    act <- input$active_providers %||% character(0)
    p <- unique(vapply(Filter(function(a) (a$provider %||% "") %in% act, rv$agents), function(a) a$provider, ""))
    p[nzchar(p)]
  })
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    # Perplexity may judge (the default judge: the user's choice, 2026-12-23).
    ch <- ch[ch %in% keyed & !(ch %in% c("local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_live_panel())]
    use <- if (length(indep)) indep else ch
    cur <- cae_pending$provider %||% isolate(input$cae_live_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else cae_default_judge(use)
    cae_pending$provider <- NULL
    updateSelectInput(session, "cae_live_provider", choices = use, selected = sel)
  })
  observeEvent(input$cae_live_provider, {
    mc <- meta_model_choices(cfg, input$cae_live_provider)
    # A just-loaded debate's judge model wins over the fast default, once.
    pm <- cae_pending$model
    sel <- if (!is.null(pm) && pm %in% mc$choices) { cae_pending$model <- NULL; pm } else mc$selected
    updateSelectInput(session, "cae_live_model", choices = mc$choices, selected = sel)
  })
  output$cae_live_estimate <- renderUI({
    prov <- input$cae_live_provider %||% ""
    if (!nzchar(prov)) return(p(class = "small text-danger", "No judge available: add a key for a provider that is not on the panel."))
    n_ag <- max(1L, length(Filter(function(a) (a$provider %||% "") %in% (input$active_providers %||% character(0)), rv$agents)))
    e <- cae_estimate_live(input$n_rounds %||% 2, n_ag, cfg, prov, input$cae_live_model, input$cae_live_level %||% "standard")
    p(class = "small text-muted", sprintf("About %d extra calls, $%.2f-$%.2f, plus slightly longer turns.", e$calls, e$low, e$high),
      if (prov %in% cae_live_panel()) span(class = "text-danger", " This provider is on the panel -- not independent."))
  })
  output$cae_live_strip <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae) || !isTRUE(cae$live)) return(NULL)
    tk <- vapply(cae$tasks %||% list(), function(t) paste(t$task_type, t$status), "")
    sc <- cae_in_scope(cae)
    div(class = "small", style = "background:#f5f6f7;border-radius:6px;padding:4px 8px;margin-bottom:6px;",
        tags$b("Claim audit: "),
        sprintf("%d claims (%d in scope) · challenges assigned %d · answers assigned %d · done %d · missed %d%s",
                length(cae$claims), length(sc), sum(grepl("^COUNTERARGUMENT", tk)), sum(grepl("^DEFENCE", tk)),
                sum(grepl("FULFILLED$", tk)), sum(grepl("MISSED$|EXPIRED$", tk)),
                if (!is.null(cae$completed_at)) " · judged (see Consensus > Claims)" else if (isTRUE(rv$running)) " · judge rules at the end"
                else if (job_running("cae")) " · the judge is ruling in the background" else " · not yet judged"))
  })
  observeEvent(input$cae_finish_btn, {
    cae <- rv$cae; req(cae_present(cae))
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a judge provider that has a key.", type = "warning"); return() }
    fb <- Filter(function(f) !(f$provider %in% cae_panel()), meta_fallbacks(prov))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    args <- list(cae = cae, cfg = cfg, provider = prov, api_key = sec$api_key, model = cae_model(), fallbacks = sec$fallbacks,
                 topic = input$topic, language = input$language %||% "")
    job_start("cae", "cae_job_final_pass", args, sec$secrets, label = "Claim adjudication (judge)",
              on_done = function(js) cae_apply_final_pass(js, rv$debate_token, length(cae$usage), length(cae$notes)))
  })
  # Apply a finished final pass (button, or the end of a live debate).
  cae_apply_final_pass <- function(js, token, n_usage, n_notes) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Judge result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    if (!identical(js$state, "done")) {
      log_event("ERROR", paste0("Claim adjudication (judge) failed: ", js$error))
      showNotification(paste0("The judge could not finish: ", js$error), type = "error", duration = 10)
      return(invisible())
    }
    res <- js$result
    record_job_usage("cae", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
    for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Claim adjudication: ", n))
    rv$cae <- res
    m <- res$metrics
    log_event("INFO", sprintf("Claim adjudication done: %d claims, %d in scope; see Consensus > Claims.", m$claims_registered, m$claims_in_scope))
    showNotification("Claims judged -- see Consensus > Claims.", type = "message")
  }
