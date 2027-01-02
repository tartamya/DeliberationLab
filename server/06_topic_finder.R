# server/06_topic_finder.R -- the Topic Finder tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Topic Finder ---------------------------------------------------------
  # Upload -> read text -> one meta call -> ranked issues -> topic bank on disk.
  # The bank path is resolved on each use (topic_bank_file) so tests can point
  # DELIB_TOPIC_BANK at a temp file and never touch the real bank.
  tf <- reactiveValues(doc = NULL, doc_name = "", result = NULL, issues = NULL,
                       bank = load_topic_bank(topic_bank_file(APP_DIR)))

  # Provider choices: every provider with a usable key (or none needed),
  # refreshed when keys are entered on Settings. First pick defaults to the
  # sidebar's meta provider; after that the user's choice is kept.
  observe({
    ids <- keyed_now()
    pc  <- provider_choices(cfg)                    # display labels, as the sidebar uses
    ch  <- pc[pc %in% ids]
    cur <- isolate(input$tf_provider); meta <- isolate(input$meta_provider)
    sel <- if (!is.null(cur) && cur %in% ids) cur else if (!is.null(meta) && meta %in% ids) meta else unname(ch[1])
    updateSelectInput(session, "tf_provider", choices = ch, selected = sel)
  })
  # Model choices follow the provider; its default_model is preselected.
  # Models to offer, default first. For a local server (Ollama, GPT4All) this
  # is what is actually INSTALLED -- the config list is only a guess there.
  tf_models_for <- function(pid) provider_models(cfg, pid)$models
  # Thinking models are labelled, and a fast one preselected when the provider
  # has one (meta_model_choices): reasoners are slow on these one-off jobs and
  # can spend their whole budget thinking and return nothing.
  model_picker("tf_provider", "tf_model")

  observeEvent(input$tf_file, {
    f <- input$tf_file
    req(f, nrow(f) >= 1)
    d <- read_document_text(f$datapath[1], f$name[1])
    tf$doc <- d; tf$doc_name <- f$name[1]
    tf$result <- NULL; tf$issues <- NULL; tf$map <- NULL   # results from a previous document no longer apply
    updateTextInput(session, "tf_doc_date", value = "")   # nor does its date
    if (!isTRUE(d$ok)) showNotification(paste0("Could not read ", f$name[1], ": ", d$error),
                                        type = "error", duration = 10)
  })

  output$tf_doc_info <- renderUI({
    d <- tf$doc
    if (is.null(d)) return(NULL)
    if (!isTRUE(d$ok))
      return(tags$p(class = "text-danger", style = "margin-top:10px;", tags$b(tf$doc_name), " -- ", d$error))
    ex <- prepare_document_excerpt(d$text)
    r  <- tf$result
    tags$div(style = "margin-top:10px; font-size:0.9em;",
      tags$p(tags$b(tf$doc_name), tags$br(),
             format(d$chars, big.mark = ","), " characters",
             if (!is.na(d$pages)) paste0(", ", d$pages, " pages") else ""),
      if (!is.null(r) && isTRUE(r$excerpt$deep))
        tags$p(class = if (length(r$excerpt$failed)) "text-warning" else "text-success",
               sprintf("Deep Read: %d of %d sections read (%d%% of the text)%s.",
                       r$excerpt$sections_read, r$excerpt$sections, round(100 * r$excerpt$used / max(1, r$excerpt$total)),
                       if (length(r$excerpt$failed)) paste0("; section ", paste(r$excerpt$failed, collapse = ", "), " failed") else ""))
      else if (ex$truncated) {
        k <- length(split_sections(d$text))
        if (isTRUE(input$tf_deep))
          tags$p(class = "text-success",
                 sprintf("Deep Read is on: all %d sections will be read (%d AI calls before structures).", k, k + 1L))
        else
          tags$p(class = "text-warning",
                 sprintf("Too long to send whole: %d evenly spaced excerpts covering about %d%% of the text will be read. ",
                         8L, round(100 * ex$used / ex$total)),
                 sprintf("Tick Deep Read to read all of it in %d sections (%d AI calls).", k, k + 1L))
      },
      if (isTRUE((d$empty_pages %||% 0) > 0))
        tags$p(class = "text-warning",
               sprintf("%d of %d pages have no extractable text (charts, tables or scans saved as images); their content will not be read.",
                       d$empty_pages, d$pages)),
      if (isTRUE((d$pdf_messages %||% 0) > 0))
        tags$p(class = "text-muted",
               sprintf("The PDF has %d minor font errors (common in designed reports); the text was extracted normally.",
                       d$pdf_messages)),
      if (!is.null(r) && isTRUE(r$ok) && nzchar(r$summary %||% ""))
        tags$p(class = "text-muted", tags$b("Summary: "), r$summary),
      if (!is.null(r))
        tags$p(class = "text-muted", sprintf("Extracted by %s / %s.", r$provider %||% "?", r$model %||% "?")))
  })

  # The provider/model/fallback the user chose on the tab, shared by the
  # extraction call and the structure call. NULL (with a notice) if unusable.
  tf_call <- function() {
    p <- input$tf_provider %||% ""
    if (!nzchar(p)) { showNotification("Choose a provider for the extraction.", type = "warning"); return(NULL) }
    # A model left over from the previous provider (picker not yet refreshed)
    # would be sent to the wrong API; fall back to this provider's default.
    mdl <- input$tf_model %||% ""
    if (!mdl %in% tf_models_for(p)) mdl <- ""
    list(p = p, model = mdl, key = resolve_api_key(cfg, p, rv$ui_keys),
         fallbacks = if (isTRUE(input$tf_fallback)) meta_fallbacks(p) else list())
  }

  # Suggest a debate structure for every current issue. On failure the issues
  # keep the app default (marked "default"), so nothing downstream breaks.
  tf_structure <- function(cc) {
    s <- suggest_structures(cfg, tf$issues, cc$p, cc$key, language = input$language %||% "",
                            fallbacks = cc$fallbacks, use_cache = isTRUE(input$use_cache), model = cc$model)
    log_usage("topic structures", s$provider %||% cc$p, s$model, s$usage, s$cached)
    tf$issues <- s$issues
    if (!isTRUE(s$ok)) log_event("WARN", paste("Topic Finder structures:", s$error))
    s
  }

  observeEvent(input$tf_extract, {
    d <- tf$doc
    if (is.null(d) || !isTRUE(d$ok)) {
      return(step_block("Upload a document first.", c("Topic Finder: upload a readable PDF, Word or text file.")))
    }
    cc <- tf_call(); if (is.null(cc)) return()
    p <- cc$p
    st <- NULL; mres <- NULL
    want_map <- identical(input$tf_shape, "map")
    n_req <- as.integer(input$tf_n %||% TOPIC_N_ISSUES)
    if (want_map) n_req <- min(n_req, MAP_MAX_TOP)   # a 20 x 3 map is unreadable
    tf$map <- NULL
    # Deep Read only when it changes anything: a document that fits in one
    # read is read whole either way.
    deep <- isTRUE(input$tf_deep) && nchar(d$text) > TOPIC_DOC_MAX_CHARS
    # In the background (R/bg_jobs.R): a slow model or a long Deep Read no
    # longer freezes the app; the tab shows progress and a Cancel button.
    sec <- bg_keys(cc$key, cc$fallbacks)
    args <- list(cfg = cfg, text = d$text, doc_name = tf$doc_name, provider = p, api_key = sec$api_key,
                 model = cc$model, n = n_req, focus = input$tf_focus %||% "", language = input$language %||% "",
                 fallbacks = sec$fallbacks, use_cache = isTRUE(input$use_cache), deep = deep, want_map = want_map)
    doc_at_start <- tf$doc_name
    job_start("tf", "tf_job", args, sec$secrets, label = if (deep) "Deep Read" else "Issue extraction",
              on_done = function(js) tf_apply(js, p, want_map, deep, doc_at_start))
  })

  # Apply a finished Topic Finder job (the notifications are as before).
  tf_apply <- function(js, p, want_map, deep, doc_at_start) {
    if (!identical(js$state, "done")) {
      if (identical(js$state, "failed")) {
        log_event("WARN", paste("Topic Finder:", js$error))
        showNotification(paste("Issue extraction failed:", js$error), type = "error", duration = 10)
      }
      return(invisible())
    }
    if (!identical(tf$doc_name, doc_at_start)) {      # a different document was loaded meanwhile
      log_event("INFO", "Topic Finder result discarded: the document changed while it ran."); return(invisible())
    }
    out <- js$result; res <- out$result; mres <- out$map; st <- out$structures
    tf$result <- res; tf$issues <- res$issues
    updateTextInput(session, "tf_doc_date", value = res$document_date %||% "")
    rep_u <- function(ct, x) if (!is.null(x)) list(call_type = ct, provider = x$provider %||% p, model = x$model, usage = x$usage, cached = x$cached)
    record_job_usage("tf", Filter(Negate(is.null), list(rep_u(if (deep) "topic deep read" else "topic extraction", res),
                                                     rep_u("topic map", mres), rep_u("topic structures", st))))
    if (!is.null(mres)) {
      if (isTRUE(mres$ok)) tf$map <- mres$map else log_event("WARN", paste("Topic Finder map:", mres$error))
    }
    if (!is.null(st)) {
      tf$issues <- st$issues
      if (!isTRUE(st$ok)) log_event("WARN", paste("Topic Finder structures:", st$error))
    }
    if (want_map && isTRUE(res$ok) && !isTRUE(mres$ok))
      showNotification(paste0("Issues found, but the dependency map failed (", mres$error %||% "?",
                              "). The ranked list is shown."), type = "warning", duration = 10)
    if (!isTRUE(res$ok)) {
      log_event("WARN", paste("Topic Finder:", res$error))
      showNotification(paste("Issue extraction failed:", res$error), type = "error", duration = 10)
      return()
    }
    if (!is.null(st) && !isTRUE(st$ok))
      showNotification(paste0("Issues found, but structure suggestions failed (", st$error,
                              "). The app's default structure is shown; try 'Suggest structures again'."),
                       type = "warning", duration = 10)
    else if (!is.null(st) && !is.null(st$error))          # some batches fell back to the default
      showNotification(paste0("Structure suggestions: ", st$error, ". Try 'Suggest structures again'."),
                       type = "warning", duration = 10)
    if (nzchar(res$note %||% "")) showNotification(res$note, type = "warning", duration = 10)
    # Only possible when the user ticked "try other providers" -- and then they
    # must be told, since the issues did not come from the provider they chose.
    switched <- !is.null(res$provider) && !identical(res$provider, p)
    if (switched)
      log_event("WARN", paste0("Topic Finder failed over from '", p, "' to '",
                               res$provider, "'.", failover_reason(res)))
    n <- nrow(res$issues); unq <- sum(!res$issues$quote_found); req_n <- res$requested %||% n
    # Fewer than requested is information, not a fault: the model is told not
    # to pad, so a short document legitimately yields a shorter list.
    msg <- paste0(if (switched) paste0(p, " failed, so ", res$provider, " / ", res$model %||% "?", " was used. ") else "",
                  n, " issue", if (n != 1) "s", " found",
                  if (n < req_n) paste0(" (up to ", req_n, " requested -- the document did not support more)") else "",
                  if (unq > 0) paste0("; ", unq, " passage", if (unq != 1) "s", " not located in the extracted text -- check by hand before relying on that either way") else "", ".",
                  if (nzchar(tf_extraction_warning(res$issues$quote_found))) " Most passages were not located: the document's text extraction is the likely fault." else "")
    showNotification(msg, type = if (switched || unq > 0) "warning" else "message", duration = 8)
  }

  output$tf_extraction_warn <- renderUI({
    iss <- tf$issues; w <- if (!is.null(iss) && nrow(iss)) tf_extraction_warning(iss$quote_found) else ""
    if (nzchar(w)) div(class = "alert alert-warning small", style = "padding:6px 10px;", icon("triangle-exclamation"), " ", w)
  })
  output$tf_issues <- renderDT({
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0)
      return(datatable(data.frame(Message = "Upload a document, then extract issues."),
                       rownames = FALSE, selection = "none", options = list(dom = "t")))
    struct <- if ("mode" %in% names(iss))
      ifelse(nzchar(iss$mode), paste0(iss$mode, ", ", iss$rounds, " rounds",
                                      ifelse(iss$structure_source == "default", " (default)", "")), "")
      else rep("", nrow(iss))
    disp <- data.frame(Rank = iss$rank, Issue = iss$proposition,
                       Importance = round(iss$importance),
                       `Passage located` = ifelse(iss$quote_found, "yes", "not located"),
                       `Suggested structure` = struct,
                       check.names = FALSE, stringsAsFactors = FALSE)
    # Sortable (2026-12-29): DT reports a selection by the row's index in this
    # data frame, not its place on screen, so sorting cannot save the wrong issue.
    datatable(disp, selection = "multiple", rownames = FALSE,
              options = list(dom = "t", pageLength = 50))
  })

  output$tf_issue_details <- renderUI({
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0) return(NULL)
    tags$div(style = "margin-top:14px;",
      tags$h6("Details"),
      lapply(seq_len(nrow(iss)), function(i) {
        x <- iss[i, ]
        tags$details(style = "margin-bottom:6px;",
          tags$summary(tags$b(paste0(x$rank, ". ", if (nzchar(x$title)) x$title else x$proposition))),
          tags$div(style = "padding:6px 0 4px 18px; font-size:0.9em;",
            tags$p(tags$b("Issue: "), x$proposition),
            if (nzchar(x$why)) tags$p(tags$b("Why it matters: "), x$why),
            if (nzchar(x$side_for)) tags$p(tags$b("Case for: "), x$side_for),
            if (nzchar(x$side_against)) tags$p(tags$b("Case against: "), x$side_against),
            if (nzchar(x$quote)) tags$p(tags$b("Source passage: "), tags$em(x$quote),
              if (!isTRUE(x$quote_found)) tags$span(class = "text-warning", " (not located in the extracted text -- check it by hand)")),
            if (nzchar(x$mode %||% "")) tags$div(
              style = "border-left:3px solid #2C5F8A; padding:4px 10px; margin-top:6px; background:#F5F7FA;",
              tags$p(tags$b("Suggested structure: "), structure_label(x),
                     if (identical(x$structure_source, "default")) tags$span(class = "text-muted", " (app default -- no suggestion returned)")),
              if (nzchar(x$lenses %||% "")) tags$p(tags$b("Perspectives: "), x$lenses),
              if (nzchar(x$structure_why %||% "")) tags$p(tags$b("Why: "), x$structure_why),
              if (nzchar(x$structure_note %||% "")) tags$p(class = "text-muted", tags$b("Adjusted by the app: "), x$structure_note))))
      }))
  })

  observeEvent(input$tf_restructure, {
    if (is.null(tf$issues) || nrow(tf$issues) == 0) {
      return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues.")))
    }
    cc <- tf_call(); if (is.null(cc)) return()
    s <- withProgress(message = "Suggesting a debate structure for each issue...", value = 0.5, tf_structure(cc))
    showNotification(if (isTRUE(s$ok)) "Debate structures updated."
                     else paste0("Structure suggestions failed (", s$error, "); the app default is shown."),
                     type = if (isTRUE(s$ok)) "message" else "warning", duration = 8)
  })

  # The map with its issues' CURRENT structures: structures are suggested (and
  # re-suggested) on tf$issues after the map is built, in the same row order.
  current_map <- function() {
    m <- tf$map
    if (is.null(m) || is.null(tf$issues) || nrow(tf$issues) != nrow(m$issues)) return(m)
    for (col in intersect(.STRUCTURE_COLS, names(tf$issues))) m$issues[[col]] <- tf$issues[[col]]
    m
  }

  tf_info <- function() {
    r <- tf$result %||% list()
    list(doc_name = tf$doc_name, provider = r$provider %||% "", model = r$model %||% "",
         summary = r$summary %||% "", excerpt = r$excerpt, requested = r$requested,
         generated = format(Sys.time(), "%d %B %Y %H:%M"))
  }

  # Everything the PDF report needs, from the current tab state.
  tf_report <- function() {
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0 || is.null(tf$doc)) return(NULL)
    info <- tf_info(); m <- current_map()
    png <- if (!is.null(m)) tryCatch(map_to_png(m, tempfile(fileext = ".png")), error = function(e) NULL)
    list(info = info, n = nrow(iss),
         html = billed_html(topic_report_html(tf$doc, info, iss, cfg, map = m, map_png = png), "topic"),
         text = billed_text(topic_report_text(tf$doc, info, iss, map = m), "topic"))
  }

  output$tf_map_card <- renderUI({
    m <- tf$map
    if (is.null(m)) return(NULL)
    card(
      card_header("Dependency map"),
      card_body(
        fillable = FALSE,
        helpText("Bottom row: prerequisite questions (S), coloured by kind. Above: the debatable issues (I). ",
                 "Dashed arrows: a prerequisite informs an issue. Solid arrows: settle one issue before another. ",
                 "Hover a node for the full question."),
        if (length(m$notes)) tags$p(class = "text-muted", tags$b("Adjusted by the app: "), paste(m$notes, collapse = "; ")),
        visNetworkOutput("tf_map_view", height = "560px"),
        tags$h6(style = "margin-top:12px;", "Resolution order"),
        DTOutput("tf_order"),
        br(),
        actionButton("tf_map_save", "Save map", icon = icon("floppy-disk"), class = "btn-sm btn-primary"),
        helpText("Saved maps are kept in topics/maps/ and can be run bottom-up in the workbench.")))
  })
  output$tf_map_view <- renderVisNetwork({ req(tf$map); map_visnetwork(current_map()) })
  output$tf_order <- renderDT({
    req(tf$map)
    datatable(map_order_table(current_map()), rownames = FALSE, selection = "none",
              options = list(dom = "t", pageLength = 100))
  })
  observeEvent(input$tf_map_save, {
    m <- current_map(); req(m)
    path <- tryCatch(save_issue_map(m, tf_info(), map_dir(APP_DIR)),
                     error = function(e) { showNotification(paste("Could not save the map:", conditionMessage(e)),
                                                            type = "error", duration = 10); NULL })
    if (!is.null(path)) {
      tf$maps_changed <- (tf$maps_changed %||% 0) + 1
      showNotification(paste0("Map saved: topics/maps/", basename(path)), type = "message", duration = 8)
    }
  })

  observeEvent(input$tf_report_save, {
    rp <- tf_report()
    if (is.null(rp)) { return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues."))) }
    out <- withProgress(message = "Writing the PDF report...", value = 0.5,
      tryCatch(save_topic_report(REPORTS_DIR, rp$info, rp$html, rp$text, rp$n),
               error = function(e) { showNotification(paste("Could not save the report:", conditionMessage(e)),
                                                      type = "error", duration = 10); NULL }))
    if (is.null(out)) return()
    log_event("INFO", paste0("Topic Finder report saved: ", out$file, " (", out$method, ")"))
    showNotification(paste0("Report saved to reports/", basename(out$folder), "/", basename(out$file),
                            if (identical(out$method, "text")) " (plain layout: no headless browser found)" else ""),
                     type = "message", duration = 10)
  })

  output$tf_report_dl <- downloadHandler(
    filename = function() paste0("Debate_Issues_", report_slug(tools::file_path_sans_ext(tf$doc_name %||% "document"), 40),
                                 "_", report_stamp(), ".pdf"),
    content = function(file) {
      rp <- tf_report()
      if (is.null(rp)) { text_to_pdf("No issues have been extracted yet.", file, title = "Debate Issues"); return() }
      write_topic_report(file, rp$html, rp$text, paste0("Debate Issues: ", rp$info$doc_name))
    })

  persist_bank <- function(bank) {
    ok <- tryCatch({ save_topic_bank(bank, topic_bank_file(APP_DIR)); TRUE },
                   error = function(e) { showNotification(paste("Could not save the topic bank:", conditionMessage(e)),
                                                          type = "error", duration = 10); FALSE })
    if (ok) tf$bank <- bank
    ok
  }

  observeEvent(input$tf_save, {
    iss <- tf$issues; sel <- input$tf_issues_rows_selected
    if (is.null(iss) || nrow(iss) == 0 || length(sel) == 0) {
      showNotification("Select one or more issues first.", type = "warning"); return()
    }
    sel <- sel[sel >= 1 & sel <= nrow(iss)]
    r <- add_topics(tf$bank, iss[sel, , drop = FALSE], source = tf$doc_name, doc_date = trimws(input$tf_doc_date %||% ""))
    if (persist_bank(r$bank))
      showNotification(paste0("Saved ", r$added, " debate topic", if (r$added != 1) "s",
                              if (r$skipped > 0) paste0("; ", r$skipped, " already saved") else "", "."),
                       type = "message")
  })

  output$tf_bank <- renderDT({
    b <- tf$bank
    if (nrow(b) == 0)
      return(datatable(data.frame(Message = "No saved debate topics yet."),
                       rownames = FALSE, selection = "none", options = list(dom = "t")))
    disp <- data.frame(Topic = b$topic,
                       Importance = round(b$importance),
                       Structure = ifelse(nzchar(b$mode), paste0(b$mode, ", ", b$rounds, " rounds"), ""),
                       Source = b$source, Saved = b$saved_at, check.names = FALSE, stringsAsFactors = FALSE)
    datatable(disp, selection = "multiple", rownames = FALSE,
              options = list(dom = "tp", pageLength = 10))
  })

  observeEvent(input$tf_use, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    if (length(sel) != 1 || sel > nrow(b)) {
      showNotification("Select exactly one saved topic to use.", type = "warning"); return()
    }
    row <- b[sel, , drop = FALSE]
    fresh_offer(row$topic, function() tf_use_apply(row))   # old work on another problem: start afresh?
  })
  tf_use_apply <- function(row) {
    rv$work_topic <- trimws(row$topic)                     # the tabs' work now belongs to this problem
    updateTextAreaInput(session, "topic", value = row$topic)
    rv$topic_source <- list(source = "topic_finder", text = trimws(row$topic))
    updateTextAreaInput(session, "problem_details", value = topic_problem_details(row))
    # Apply the suggested structure. Re-validated against the CURRENT config,
    # since a bank may outlive a mode or moderator that has since been removed.
    applied <- ""
    if (nzchar(row$mode %||% "")) {
      s <- validate_structure(list(panel = row$panel, mode = row$mode, moderator = row$moderator,
                                   objective = row$objective, rounds = row$rounds), cfg)
      updateRadioButtons(session, "panel_design", selected = s$panel)
      updateSelectInput(session, "mode", selected = s$mode)
      updateSelectInput(session, "moderator", selected = s$moderator)
      updateSelectInput(session, "objective", selected = s$objective)
      updateSliderInput(session, "n_rounds", value = s$rounds)
      rv$topic_source$structure <- s[c("panel", "mode", "moderator", "objective", "rounds")]   # so the plan can say these came from here
      applied <- paste0(" Structure applied: ", structure_label(s), ".")
    }
    go_tab("Planner")
    showNotification(paste0("Planner topic and problem details now hold the saved topic.", applied),
                     type = "message", duration = 10)
  }

  # ---- Define this problem: a Topic Finder issue to the Problem tab (2026-12-26) ----
  # The issue becomes the problem text; why it matters, the case for and against
  # and the checked source passage become its background, so the analysis starts
  # from the document's evidence. The definition records where it came from.
  tf_define_fill <- function(x) {
    updateTextAreaInput(session, "prob_text", value = x$text)
    updateTextAreaInput(session, "prob_background", value = x$background)
    rv$prob_origin <- c(x$origin, list(text = x$text))   # the text: the note and the analysis check it is still this problem
    go_tab("Problem")
    log_event("INFO", paste0("Topic Finder issue sent to the Problem tab: \"", substr(x$text, 1, 80), "\"",
                             if (nzchar(x$origin$document %||% "")) paste0(" (", x$origin$document, ")") else "", "."))
    showNotification("The issue is now the Problem tab's problem, with why it matters, the case for and against and the source passage as background. Check them, then press Analyse the problem.",
                     type = "message", duration = 10)
  }
  tf_define <- function(row, doc = "") {
    if (!"doc_date" %in% names(row)) row$doc_date <- trimws(input$tf_doc_date %||% "")   # an issue just found: the date typed above
    x <- tf_issue_to_problem(row, doc)
    if (is.null(x)) return(step_block("This issue has no text to define."))
    cur <- trimws(isolate(input$prob_text) %||% "")
    if (nzchar(cur) && !identical(.prob_norm(cur), .prob_norm(x$text))) {
      rv$tf_define_pending <- x
      showModal(modalDialog(title = "Replace the Problem tab's problem?", easyClose = TRUE,
        tags$p("The Problem tab holds another problem:"), tags$blockquote(substr(cur, 1, 300)),
        tags$p("Its text and background will be replaced by this issue. A definition you saved stays saved."),
        footer = tagList(modalButton("Cancel"), actionButton("tf_define_confirm", "Replace", class = "btn-danger"))))
      return(invisible())
    }
    tf_define_fill(x)
  }
  observeEvent(input$tf_define, {
    iss <- tf$issues; sel <- input$tf_issues_rows_selected
    if (is.null(iss) || nrow(iss) == 0) return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues.")))
    sel <- sel[sel >= 1 & sel <= nrow(iss)]
    if (length(sel) != 1) { showNotification("Select exactly one issue to define.", type = "warning"); return() }
    tf_define(iss[sel, , drop = FALSE], tf$doc_name %||% "")
  })
  observeEvent(input$tf_define_bank, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    if (nrow(b) == 0) return(step_block("There are no saved debate topics yet.", c("Topic Finder: extract issues and save the ones you want.")))
    sel <- sel[sel >= 1 & sel <= nrow(b)]
    if (length(sel) != 1) { showNotification("Select exactly one saved topic to define.", type = "warning"); return() }
    tf_define(b[sel, , drop = FALSE])
  })
  observeEvent(input$tf_define_confirm, {
    removeModal(); x <- rv$tf_define_pending; rv$tf_define_pending <- NULL
    if (!is.null(x)) tf_define_fill(x)
  })
  output$prob_origin_note <- renderUI({
    # the hand-off just made, else the origin a loaded definition carries
    o <- rv$prob_origin %||% (if (!is.null(rv$prob[["origin"]])) c(rv$prob[["origin"]], list(text = rv$prob$original)))
    if (is.null(o)) return(NULL)
    if (!identical(.prob_norm(input$prob_text %||% ""), .prob_norm(o$text %||% ""))) return(NULL)   # edited into another problem
    p(class = "small text-muted", style = "margin-top:-6px;", icon("file-lines"), " ", prob_origin_line(o))
  })

  observeEvent(input$tf_delete, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    sel <- sel[sel >= 1 & sel <= nrow(b)]
    if (length(sel) == 0) { showNotification("Select the topics to delete.", type = "warning"); return() }
    if (persist_bank(remove_topics(b, b$id[sel])))
      showNotification(paste0("Deleted ", length(sel), " topic", if (length(sel) != 1) "s", "."), type = "message")
  })

