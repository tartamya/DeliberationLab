# server/24_methods_record.R -- Consensus > Methods: the methods and reproducibility record.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Methods and reproducibility (R/methods_record.R) ----
  mrec <- reactive(if (!length(rv$history)) NULL else tryCatch(
    methods_record(rv$protocol, rv$history, rv$usage_log, rv$consensus, rv$cae, rv$replicates, rv$human_review, rv$decisions, cfg),
    error = function(e) { log_event("WARN", paste("Methods record:", conditionMessage(e))); NULL }))
  output$methods_view <- renderUI({ r <- mrec(); if (is.null(r)) p(class = "text-muted", style = "margin-top:10px;", "Run a deliberation first: the record is filled in from what runs.") else methods_html(r) })
  observeEvent(input$hr_save, {
    if (!nzchar(trimws(input$hr_names %||% ""))) return(showNotification("Name at least one reviewer.", type = "warning"))
    rv$human_review <- human_review_new(input$hr_names, identical(input$hr_independent, "yes"), input$hr_reviewed, format(input$hr_date %||% Sys.Date()), input$hr_findings)
    log_event("INFO", sprintf("Human review recorded: %d reviewer(s), %s.", length(rv$human_review$reviewers), if (identical(input$hr_independent, "yes")) "independent" else "involved"))
    showNotification("Review saved with this debate.", type = "message")
  })
  observeEvent(input$hr_clear, { rv$human_review <- NULL; showNotification("Review cleared.", type = "message") })
  observeEvent(rv$human_review, {   # the form shows the saved review (after a load, too)
    h <- rv$human_review; if (is.null(h)) return()
    updateTextAreaInput(session, "hr_names", value = paste(vapply(h$reviewers, function(r) paste0(r$name, if (nzchar(r$role %||% "")) paste0(" -- ", r$role) else ""), ""), collapse = "\n"))
    updateRadioButtons(session, "hr_independent", selected = if (length(h$reviewers) && isTRUE(h$reviewers[[1]]$independent)) "yes" else "no")
    updateCheckboxGroupInput(session, "hr_reviewed", selected = h$reviewed)
    updateTextAreaInput(session, "hr_findings", value = h$findings %||% "")
  }, ignoreNULL = TRUE)
  output$dl_methods_pack <- downloadHandler(
    filename = function() out_filename("Reproducibility", "txt"),
    content = function(file) { ensure_writable(file)
      writeLines(enc2utf8(methods_pack_text(mrec(), rv$protocol) %||% ""), file, useBytes = TRUE) })
  # How the debate's attention was shared between the dimensions, and by whom (R/dimension_coverage.R; a word count, no AI call).
  dcov <- reactive(if (length(rv$history) == 0 || is.null(rv$plan)) NULL else
    tryCatch(dc_attach_judge(dimension_coverage(rv$history, rv$plan$dimensions, rv$agents, cfg, dims_active()), rv$dim_judge, rv$debate_id), error = function(e) NULL))
  output$dimension_coverage_card <- renderUI(coverage_html(dcov()))
  # The AI judgement of the coverage (R/dimension_coverage.R: dimension_judge): one meta call, on request.
  output$dim_judge_box <- renderUI({
    cv <- dcov(); if (is.null(cv)) return(NULL)
    est <- tryCatch(dj_estimate(cfg, input$meta_provider, meta_model(), input$topic, .dj_dims(rv$plan$dimensions, dims_active()), rv$agents, rv$history),
                    error = function(e) NULL)
    stale <- !is.null(rv$dim_judge) && is.null(cv$judge)
    div(style = "margin:-6px 0 14px 0;",
      actionButton("dim_judge_run", if (is.null(cv$judge)) "Judge coverage with AI" else "Judge again", class = "btn-sm btn-outline-primary", icon = icon("scale-balanced")),
      span(class = "small text-muted", style = "margin-left:8px;",
        sprintf("One call to %s reads the debate and says, for each dimension, whether it was argued, touched in passing or not addressed, and by whom%s.",
                (provider_by_id(cfg, input$meta_provider %||% "")$name %||% input$meta_provider %||% "the meta provider"),
                if (!is.null(est) && !is.na(est$usd)) sprintf(" (about %s tokens, about $%.3f)", format(round(est$tokens_in + est$tokens_out), big.mark = ","), est$usd) else ""),
        if (stale) tags$b(style = "color:#B9770E;", " The last judgement was for an earlier state of this debate; judge again.") else NULL))
  })
  observeEvent(input$dim_judge_run, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Judge its coverage when it has finished."))
    if (is.null(rv$plan) || !length(rv$history)) return(step_block("There is no debate with dimensions to judge yet.", DELIB_STEPS))
    res <- withProgress(message = "Judging the dimension coverage...", value = 0.5,
      dimension_judge(cfg, input$topic %||% "", rv$plan$dimensions, rv$agents, rv$history, input$meta_provider, meta_key(),
                      model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider), active = dims_active(),
                      debate_id = rv$debate_id, use_cache = isTRUE(input$use_cache)))
    if (!is.null(res$usage)) log_usage("coverage judgement", res$provider %||% input$meta_provider, res$model, res$usage, FALSE)
    if (!isTRUE(res$ok)) { log_event("WARN", paste("Coverage judgement failed:", res$error %||% "?"))
      return(showNotification(paste("The coverage judgement failed:", res$error %||% "no reply"), type = "error", duration = 10)) }
    rv$dim_judge <- res$judgement
    n_bad <- length(dc_problems(dc_attach_judge(dcov(), res$judgement, rv$debate_id)))
    log_event("INFO", sprintf("Coverage judged by %s: %d point(s) need attention.", res$judgement$by_model, n_bad))
    showNotification(if (n_bad) sprintf("Coverage judged: %d point(s) need attention (see the table).", n_bad) else "Coverage judged: every dimension was argued.", type = "message")
  })

  observeEvent(input$copy_consensus, {
    if (is.null(rv$consensus)) { return(step_block("There is no consensus to copy yet.", c(DELIB_STEPS, "Consensus tab: Generate Consensus."))) }
    session$sendCustomMessage("clipboard_copy",
                              consensus_to_text(rv$consensus, input$topic, plan = consensus_plan(),
                                                quality = dq(), plan_inputs = plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()))
    showNotification("Consensus copied to clipboard.", type = "message")
  })
  output$dl_consensus_pdf <- downloadHandler(
    filename = function() out_filename("Consensus", "pdf"),
    content = function(file) {
      # Exact on-screen format via headless Chrome; fall back to the plain-text
      # PDF if chromote/Chrome is unavailable so the download never fails.
      # chromote pumps the later loop, so skip it while a deliberation is
      # running (it could re-enter the round loop mid-download).
      ensure_writable(file)
      meta <- coord_meta(); plan <- consensus_plan()
      # Optional landscape knowledge-graph page: render the graph to a static PNG
      # (skipped while a run is active, or if the graph is empty / render fails).
      kg_png <- NULL
      if (isTRUE(input$include_kg_consensus) && !isTRUE(rv$running) &&
          !is.null(rv$kg) && isTRUE(nrow(rv$kg$nodes) > 0)) {
        kg_png <- tryCatch(kg_to_png(rv$kg, tempfile(fileext = ".png")), error = function(e) NULL)
        if (is.null(kg_png)) showNotification("Could not render the knowledge graph; PDF made without it.",
                                              type = "warning", duration = 5)
      }
      quality <- dq()
      pdf_or_text(file,
        function() billed_html(consensus_html(input$topic, rv$consensus, meta = meta, plan = plan, kg_png = kg_png, quality = quality,
                                  synthesiser = identical(rv$plan$panel %||% "", "five_role"),
                                  plan_inputs = if (is.null(plan)) NULL else plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()), "consensus"),
        function() billed_text(consensus_to_text(rv$consensus, input$topic, plan = plan, quality = quality,
                                     plan_inputs = if (is.null(plan)) NULL else plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()), "consensus"),
        title = paste("Consensus:", input$topic), subtitle = meta, plain = isTRUE(rv$running))
      if (!is.null(kg_png)) unlink(kg_png)
    })
  output$consensus_view <- renderUI({
    con <- rv$consensus
    if (is.null(con)) return(p("No consensus yet. Run a deliberation, then generate."))
    dm <- con$decision_matrix
    dm_ui <- if (!is.null(dm) && length(dm) > 0) {
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("Option"), tags$th("Pros"), tags$th("Cons"), tags$th("Verdict"))),
        tags$tbody(lapply(dm, function(row) tags$tr(
          tags$td(row$option %||% ""), tags$td(row$pros %||% ""),
          tags$td(row$cons %||% ""), tags$td(row$verdict %||% "")))))
    } else NULL
    fo <- trimws(paste(unlist(con$final_output %||% ""), collapse = "\n"))
    tags$div(
      # Shown only when the debate was asked to produce a specific artifact; the
      # deliverable itself, pre-wrapped to keep any line breaks in drafted text.
      if (nzchar(fo)) info_card("Final output / deliverable",
                                tags$div(style = "white-space:pre-wrap;", fo), accent = "#0B6E4F"),
      HTML(resolution_html(con)),   # how far it was resolved (R/resolution_check.R)
      info_card("Consensus", tags$p(con$consensus %||% ""), accent = "#1E8449"),
      info_card("Minority report", tags$p(con$minority_report %||% ""), accent = "#C0392B"),
      info_card("Confidence interval", tags$p(con$confidence_interval %||% "")),
      info_card("Open questions", tags$ul(lapply(unlist(con$open_questions), tags$li))),
      info_card("Recommendations", tags$ul(lapply(unlist(con$recommendations), tags$li))),
      info_card("Future experiments", tags$ul(lapply(unlist(con$future_experiments), tags$li))),
      if (!is.null(dm_ui)) info_card("Decision matrix", dm_ui),
      # Claim adjudication (CAE step 4): written from the store, not by the model.
      cae_claims_html(rv$cae, con$claim_audit)
    )
  })

