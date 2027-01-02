# server/23_methodology_audit.R -- the methodology audit.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Methodology audit (R/methodology_auditor.R) -----------------------------
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    ch <- ch[ch %in% keyed & !(ch %in% c("perplexity", "local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_panel())]
    use <- if (length(indep)) indep else ch
    cur <- isolate(input$mth_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else if ("deepseek" %in% use) "deepseek" else unname(use[1])
    updateSelectInput(session, "mth_provider", choices = use, selected = sel)
  })
  mth_model <- model_picker("mth_provider", "mth_model")   # a fast model preselected; thinking models marked
  # Attached documents: read now, matched to a source by title, re-assignable.
  observeEvent(input$mth_files, {
    f <- input$mth_files; req(f)
    if (!cae_present(rv$cae)) { showNotification("Adjudicate the debate first, then attach full texts.", type = "warning"); return() }
    add <- list()
    for (i in seq_len(nrow(f))) {
      d <- read_document_text(f$datapath[i], f$name[i])
      if (!isTRUE(d$ok)) { showNotification(paste0("Could not read ", f$name[i], ": ", d$error), type = "error"); next }
      add[[length(add) + 1]] <- list(name = f$name[i], text = d$text, evidence_id = method_match_attachment(rv$cae, d$text))
    }
    rv$mth_attachments <- c(rv$mth_attachments, add)
  })
  output$mth_attach_ui <- renderUI({
    att <- rv$mth_attachments; cae <- rv$cae
    if (!length(att) || !cae_present(cae)) return(NULL)
    ev <- Filter(.evidence_active, cae$evidence)
    ch <- c("(not used)" = "", stats::setNames(names(ev), vapply(ev, function(e) paste0(e$evidence_id, ": ", substr(e$source_title, 1, 70)), "")))
    div(class = "small", lapply(seq_along(att), function(i)
      selectInput(paste0("mth_att_", i), paste0(att[[i]]$name, " (", format(nchar(att[[i]]$text), big.mark = ","), " characters) is the full text of"),
                  choices = ch, selected = att[[i]]$evidence_id, width = "100%")))
  })
  observe({
    n <- length(rv$mth_attachments)                     # re-run when attachments are added ...
    att <- isolate(rv$mth_attachments)                  # ... but not on our own write below
    for (i in seq_len(n)) { v <- input[[paste0("mth_att_", i)]]
      if (!is.null(v) && !identical(v, att[[i]]$evidence_id)) { att[[i]]$evidence_id <- v; rv$mth_attachments <- att } }
  })
  output$mth_estimate <- renderUI({
    prov <- input$mth_provider %||% ""
    if (!nzchar(prov)) return(span(class = "small text-danger", " No auditor available: add a key for a provider that is not on the panel."))
    e <- method_estimate(cfg, prov, mth_model(), max(1, min(10, as.integer(input$mth_max %||% 5))))
    tagList(span(class = "small text-muted", sprintf(" About %d calls on %s, $%.2f-$%.2f.%s", e$calls, e$model, e$low, e$high,
         if (model_thinks(cfg, prov, e$model)) " This model thinks: slower, and it may need a larger reply limit than the provider allows." else "")),
      if (prov %in% cae_panel()) span(class = "small", style = "color:#B26A00;",
        " This provider argued in the debate, so the audit is not independent: add a key for another provider if you can."),
      if (identical(input$cae_check_sources, FALSE)) span(class = "small", style = "color:#B26A00;",
        " Online lookups are off (Settings): only attached texts and abstracts on record will be read."))
  })
  observeEvent(input$mth_run, {
    cae <- rv$cae
    if (!cae_present(cae) || !length(cae$claims)) { return(step_block("Adjudicate the debate first.", c("Consensus tab, Claims page: Adjudicate the claims."))) }
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    prov <- input$mth_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose an auditor provider that has a key.", type = "warning"); return() }
    fb <- Filter(function(f) !(f$provider %in% cae_panel()), meta_fallbacks(prov))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    att <- Filter(function(a) nzchar(a$evidence_id %||% ""), rv$mth_attachments)
    args <- list(cae = cae, cfg = cfg, provider = prov, api_key = sec$api_key, model = mth_model(), fallbacks = sec$fallbacks,
                 attachments = att, max_sources = max(1L, min(10L, as.integer(input$mth_max %||% 5))), language = input$language %||% "",
                 online = !identical(input$cae_check_sources, FALSE))
    token <- rv$debate_token; n_usage <- length(cae$usage); n_notes <- length(cae$notes)
    job_start("cae", "cae_job_method_audit", args, sec$secrets, label = "Methodology audit", on_done = function(js) {
      if (!identical(token, rv$debate_token)) { log_event("INFO", "Methodology audit discarded: the debate changed."); return(invisible()) }
      if (identical(js$state, "cancelled")) return(invisible())
      if (!identical(js$state, "done")) {
        log_event("ERROR", paste0("Methodology audit failed: ", js$error))
        showNotification(paste0("Methodology audit failed: ", js$error), type = "error", duration = 10); return(invisible())
      }
      res <- js$result
      record_job_usage("cae", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
      for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Methodology audit: ", n))
      rv$cae <- res
      ms <- method_summary(res); bs <- ms$by_severity
      showNotification(sprintf("Methodology audit: %d source(s); %d critical, %d major, %d moderate finding(s).",
                               ms$sources, bs[["CRITICAL"]], bs[["MAJOR"]], bs[["MODERATE"]]), type = "message", duration = 8)
    })
  })
  MTH_SEV_COL <- c(CRITICAL = "#C62828", MAJOR = "#D84315", MODERATE = "#B26A00", MINOR = "#5F6B76", INFORMATIONAL = "#5F6B76")
  MTH_ACCESS <- c(full_text_uploaded = "full text (attached)", full_text_open_access = "open-access full text",
                  abstract = "abstract only", none = "no text available")
  output$mth_view <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae) || !length(method_audits_active(cae))) return(NULL)
    ms <- method_summary(cae); bs <- ms$by_severity
    sev_badge <- function(s) tags$span(s, style = paste0("font-size:0.75em;padding:0 5px;border-radius:4px;color:#fff;background:", MTH_SEV_COL[[s]], ";"))
    act <- method_audits_active(cae)
    audits <- act[order(-vapply(act, function(a)
      sum(vapply(method_findings_for(cae, a$evidence_id), function(f) 5 - match(f$severity, METHOD_SEVERITIES), numeric(1))), numeric(1)))]
    tagList(
      p(class = "small", sprintf("%d source(s) audited: %d critical, %d major, %d moderate, %d minor finding(s).", ms$sources,
                                 bs[["CRITICAL"]], bs[["MAJOR"]], bs[["MODERATE"]], bs[["MINOR"]])),
      lapply(audits, function(a) {
        f <- method_findings_for(cae, a$evidence_id)
        tags$details(style = "margin-bottom:6px;", open = NA,
          tags$summary(tags$b(a$evidence_id), " ", substr(a$source_title %||% "", 1, 90), " -- ",
                       tags$em(tolower(gsub("_", " ", a$overall$assessment %||% "?"))),
                       span(class = "small text-muted", sprintf(" [%s]", MTH_ACCESS[[a$material$access %||% "none"]] %||% "?"))),
          div(class = "small", style = "padding:4px 0 4px 16px;",
            if (nzchar(a$overall$summary %||% "")) p(a$overall$summary),
            if (length(a$study)) p(class = "text-muted", paste(Filter(nzchar, c(
              if (nzchar(a$study$design)) paste("Design:", a$study$design),
              if (nzchar(a$study$population)) paste("Population:", a$study$population),
              if (nzchar(a$study$sample)) paste("Sample:", a$study$sample))), collapse = " · ")),
            if (length(a$strengths)) p(tags$b("Strengths: "), paste(a$strengths, collapse = "; ")),
            if (length(f)) tags$ul(style = "padding-left:1.1em;", lapply(f, function(x) tags$li(
              sev_badge(x$severity), " ", tags$span(class = "text-muted", sprintf("%s · %s%s%s ", tolower(gsub("_", " ", x$audit_dimension)),
                tolower(gsub("_", " ", x$finding_type)), if (identical(x$phase, "adversarial")) " · adversarial" else "",
                if (!is.na(x$claim_id)) paste0(" · ", x$claim_id) else "")),
              x$finding_description,
              if (nzchar(x$supporting_material)) div(style = "font-style:italic;color:#555;", paste0("\"", x$supporting_material, "\"")),
              if (nzchar(x$missing_information) && identical(x$finding_type, "INSUFFICIENT_INFORMATION")) div(class = "text-muted", "Missing: ", x$missing_information),
              if (nzchar(x$recommended_action)) div(class = "text-muted", "Action: ", x$recommended_action),
              if (!is.null(x$note)) div(class = "text-muted", x$note)))),
            if (length(a$claim_implications)) p(tags$b("For the claims: "), paste(vapply(a$claim_implications, function(ci) paste0(ci$claim_id, ": ", ci$implication), ""), collapse = " | ")),
            if (nzchar(a$decisive_test %||% "")) p(tags$b("Decisive test: "), a$decisive_test),
            if (nzchar(a$material$note %||% "")) p(class = "text-muted", a$material$note),
            p(class = "text-muted", sprintf("Auditor: %s. Read: %s (%s characters).", a$auditor %||% "-", a$material$source %||% "-",
                                            format(a$material$chars %||% 0, big.mark = ",")))))
      }))
  })
  output$cae_csv <- downloadHandler(
    filename = function() paste0("claims_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".csv"),
    content = function(file) utils::write.csv(claims_table(rv$cae), file, row.names = FALSE))
  # Did this run do what it was configured to do? Collects the signals that
  # already exist (actual provider per turn, refused parameters, citation
  # status, retrieval, vocabulary drift, fallback pricing) into one place --
  # every one of them used to degrade silently with a normal-looking transcript.
  ri <- reactive({
    if (length(rv$history) == 0) return(NULL)
    run_integrity(rv$history, rv$agents, cfg, rv$kg, rv$consensus, rv$usage_log, rv$plan,
                  settings = list(mode = input$mode, moderator = input$moderator,
                                  temperature = input$temperature, max_tokens = input$max_tokens, active_dimensions = dims_active(), dim_judge = rv$dim_judge),
                  cae = rv$cae)
  })
  output$run_integrity_card <- renderUI(integrity_html(ri()))
  # Evidence claims that name no source (R/integrity.R: unsourced_claims), listed under Run Integrity.
  output$unsourced_card <- renderUI(if (length(rv$history)) unsourced_html(unsourced_claims(rv$history)) else NULL)
