# server/07_workbench.R -- the Workbench tab (runs a dependency map in the background).
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Workbench ------------------------------------------------------------
  # One run folder per run under topics/workbench/; state.json is the single
  # source of truth, written by the runner after every node and polled here.
  wb <- reactiveValues(dir = NULL, proc = NULL, tick = 0)

  wb_maps <- reactive({ tf$maps_changed; input$wb_refresh; list_issue_maps(map_dir(APP_DIR)) })
  observe({
    mp <- wb_maps()
    cur <- isolate(input$wb_map)
    updateSelectInput(session, "wb_map", choices = setNames(mp$path, mp$label),
                      selected = if (!is.null(cur) && cur %in% mp$path) cur else mp$path[1])
  })
  wb_map_obj <- reactive({ req(nzchar(input$wb_map %||% "")); load_issue_map(input$wb_map) })

  # Debater and meta pickers: providers with a usable key, as elsewhere.
  observe({
    ids <- keyed_now()
    pc <- provider_choices(cfg); ch <- pc[pc %in% ids]
    cur <- isolate(input$wb_providers)
    # Default seats: active providers minus celeris, whose 8,192-token context
    # overflows by round 2 of a long debate. Still selectable by hand.
    def <- setdiff(intersect(isolate(input$active_providers) %||% ids, ids), "celeris")
    updateSelectizeInput(session, "wb_providers", choices = ch,
                         selected = if (length(cur)) intersect(cur, ids) else utils::head(def, 4))
    mch <- ch[ch != "perplexity"]
    curm <- isolate(input$wb_meta_provider); meta <- isolate(input$meta_provider)
    updateSelectInput(session, "wb_meta_provider", choices = mch,
                      selected = if (!is.null(curm) && curm %in% mch) curm else if (!is.null(meta) && meta %in% mch) meta else unname(mch[1]))
  })
  model_picker("wb_meta_provider", "wb_meta_model")

  # Selecting a map shows its most recent run, so results survive app restarts.
  observeEvent(input$wb_map, {
    req(nzchar(input$wb_map %||% ""))
    tgt <- normalizePath(input$wb_map, "/", mustWork = FALSE)
    runs <- wb_runs(wb_root(APP_DIR))
    mine <- Filter(function(d) identical(wb_load_state(d)$map_path, tgt), runs)
    wb$dir <- if (length(mine)) mine[[1]] else NULL
  }, ignoreInit = FALSE)

  output$wb_map_info <- renderUI({
    m <- wb_map_obj(); req(m)
    tags$p(class = "text-muted", style = "font-size:0.9em;",
           sprintf("%s: %d issues, %d prerequisite questions, %d dependencies (saved %s).",
                   m$source, nrow(m$issues), nrow(m$subs), nrow(m$deps), m$saved_at))
  })

  wb_models <- function(provs) {
    out <- lapply(provs, function(p) model_for(p)); names(out) <- provs
    Filter(Negate(is.null), out)
  }
  output$wb_estimate <- renderUI({
    m <- wb_map_obj(); req(m, length(input$wb_providers))
    mm <- input$wb_meta_model %||% ""
    e <- tryCatch(wb_estimate(m, cfg, input$wb_providers, wb_models(input$wb_providers),
                              meta_model = if (nzchar(mm)) mm else NULL,
                              meta_provider = input$wb_meta_provider %||% "", include_prereqs = isTRUE(input$wb_prereqs)),
                  error = function(e) NULL)
    if (is.null(e)) return(NULL)
    tags$p(style = "font-size:0.9em; margin:8px 0;",
           tags$b(sprintf("%d debates, about %d turns. ", e$nodes, e$turns)),
           sprintf("Rough cost: $%.2f to $%.2f.", e$low, e$high),
           tags$br(), tags$span(class = "text-muted", "An estimate: actual cost depends on how long the agents write."))
  })

  wb_running <- function() !is.null(wb$proc) && isTRUE(tryCatch(wb$proc$is_alive(), error = function(e) FALSE))

  # Keys for every provider the run needs; NULL (with a notice) if any is missing.
  wb_keys <- function(provs) {
    keys <- lapply(provs, function(p) resolve_api_key(cfg, p, rv$ui_keys)); names(keys) <- provs
    missing <- provs[vapply(provs, function(p) isTRUE(provider_by_id(cfg, p)$needs_key) && !nzchar(keys[[p]]), logical(1))]
    if (length(missing)) {
      showNotification(paste("No API key for:", paste(missing, collapse = ", ")), type = "error", duration = 10)
      return(NULL)
    }
    keys
  }

  wb_start <- function(dir) {
    st <- wb_load_state(dir)
    keys <- wb_keys(unique(c(st$settings$providers, st$settings$meta_provider)))
    if (is.null(keys)) return(invisible(FALSE))
    wb$dir <- dir
    wb$proc <- tryCatch(wb_launch(dir, APP_DIR, keys), error = function(e) {
      showNotification(paste("Could not start the workbench:", conditionMessage(e)), type = "error", duration = 10)
      NULL })
    wb$tick <- wb$tick + 1
    log_event("INFO", paste("Workbench started:", basename(dir)))
    invisible(TRUE)
  }

  observeEvent(input$wb_run, {
    if (wb_running()) { showNotification("A workbench run is already in progress.", type = "warning"); return() }
    m <- wb_map_obj()
    if (is.null(m)) { return(step_block("Choose a saved map first.", c("Topic Finder: extract issues, open the Dependency map and Save map.", "Workbench: choose that map."))) }
    if (!length(input$wb_providers)) { showNotification("Choose at least one debater provider.", type = "warning"); return() }
    if (!nzchar(input$wb_meta_provider %||% "")) { showNotification("Choose a moderator / synthesis provider.", type = "warning"); return() }
    mm <- input$wb_meta_model %||% ""
    if (!mm %in% tf_models_for(input$wb_meta_provider)) mm <- ""
    settings <- list(providers = input$wb_providers, models = wb_models(input$wb_providers),
                     meta_provider = input$wb_meta_provider, meta_model = mm,
                     include_prereqs = isTRUE(input$wb_prereqs), apply_rules = isTRUE(input$wb_rules),
                     max_tokens = input$max_tokens %||% 4096L, temperature = input$temperature %||% 0.6,
                     reasoning_effort = reasoning_effort() %||% "low", language = input$language %||% "",
                     problem_definition = if (isTRUE(input$wb_problem) && prob_analysed(rv$prob)) prob_workbench_context(rv$prob) else "")
    if (nzchar(settings$problem_definition)) rv$prob <- prob_mark_used(rv$prob, "workbench")
    dir <- tryCatch(wb_new_run(input$wb_map, settings, wb_root(APP_DIR)),
                    error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (!is.null(dir) && isTRUE(wb_start(dir)))
      showNotification("Workbench started. Progress updates here every few seconds.", type = "message")
  })

  observeEvent(input$wb_resume, {
    if (wb_running()) { showNotification("A workbench run is already in progress.", type = "warning"); return() }
    d <- wb$dir; st <- if (!is.null(d)) wb_load_state(d)
    if (is.null(st)) { showNotification("No run for this map yet.", type = "warning"); return() }
    if (identical(st$run_status, "done")) { showNotification("That run is complete.", type = "message"); return() }
    if (isTRUE(wb_start(d))) showNotification("Resuming: finished questions are kept, the rest run now.", type = "message")
  })

  observeEvent(input$wb_stop, {
    if (is.null(wb$dir) || !wb_running()) { showNotification("Nothing is running.", type = "warning"); return() }
    wb_request_stop(wb$dir)
    showNotification("Stopping before the next turn. Resume continues from the unfinished question.", type = "message")
  })

  wb_state <- reactive({
    wb$tick
    if (wb_running()) invalidateLater(2500)
    d <- wb$dir; if (is.null(d)) return(NULL)
    wb_load_state(d)
  })
  wb_run_map <- reactive({ st <- wb_state(); if (is.null(st)) NULL else load_issue_map(st$map_path) })
  # Spoken: each question the workbench answers, and the end of its run. The first
  # look at a run only takes note, so opening an old run announces nothing.
  wb_heard <- new.env()
  observe({
    st <- wb_state(); if (is.null(st)) return()
    m <- tryCatch(wb_run_map(), error = function(e) NULL); if (is.null(m)) return()
    status <- tryCatch(wb_status_of(st, m), error = function(e) NULL); if (is.null(status)) return()
    n_done <- sum(status %in% WB_STATUSES); n_all <- sum(status != "skipped"); rs <- st$run_status %||% ""
    key <- isolate(wb$dir) %||% ""
    if (identical(wb_heard$dir, key)) {
      if (n_done > (wb_heard$n %||% 0L) && !identical(rs, "done"))
        announce(sprintf("Workbench: question %d of %d answered.", n_done, n_all))
      if (identical(rs, "done") && !identical(wb_heard$rs, "done")) announce("Workbench run complete.")
    }
    wb_heard$dir <- key; wb_heard$n <- n_done; wb_heard$rs <- rs
  })

  output$wb_status <- renderUI({
    st <- wb_state()
    if (is.null(st)) return(tags$p(class = "text-muted", "No run for this map yet."))
    m <- wb_run_map(); req(m)
    status <- wb_status_of(st, m)
    n_done <- sum(status %in% WB_STATUSES); n_all <- sum(status != "skipped")
    cost <- sum(vapply(st$results, function(r) as.numeric(r$cost %||% 0), numeric(1)), na.rm = TRUE)
    alive <- wb_running()
    rs <- st$run_status %||% "?"
    if (identical(rs, "running") && !alive) rs <- "interrupted (resume to continue)"
    tags$div(style = "font-size:0.92em;",
      tags$p(tags$b("Run: "), basename(wb$dir), "  |  ", tags$b("Status: "), rs,
             if (alive && nzchar(st$current %||% "")) paste0("  |  now debating ", st$current) else ""),
      tags$p(sprintf("%d of %d questions answered  |  cost so far $%.4f", n_done, n_all, cost)),
      if (length(st$log)) tags$pre(style = "max-height:120px; overflow-y:auto; font-size:0.8em; background:#F5F7FA; padding:6px;",
                                  paste(utils::tail(unlist(st$log), 8), collapse = "\n")))
  })

  output$wb_map_view <- renderVisNetwork({
    st <- wb_state(); m <- if (!is.null(st)) wb_run_map() else wb_map_obj()
    req(m)
    map_visnetwork(m, status = if (!is.null(st)) wb_status_of(st, m) else setNames(rep("pending", nrow(m$issues) + nrow(m$subs)), c(m$issues$id, m$subs$id)))
  })

  wb_table <- reactive({
    st <- wb_state(); m <- wb_run_map(); req(st, m)
    status <- wb_status_of(st, m)
    data.frame(Node = m$order,
               Question = vapply(m$order, function(id) if (startsWith(id, "S")) m$subs$question[m$subs$id == id]
                                 else m$issues$proposition[m$issues$id == id], ""),
               Verdict = unname(status[m$order]),
               `Conf. %` = vapply(m$order, function(id) { v <- st$results[[id]]$confidence
                 if (is.null(v) || is.na(v)) NA_real_ else round(as.numeric(v)) }, 0),
               Conclusion = vapply(m$order, function(id) substr(st$results[[id]]$conclusion %||% "", 1, 140), ""),
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$wb_nodes <- renderDT({
    datatable(wb_table(), rownames = FALSE, selection = "single",
              options = list(dom = "t", pageLength = 100))
  })
  output$wb_node_detail <- renderUI({
    sel <- input$wb_nodes_rows_selected; st <- wb_state(); m <- wb_run_map()
    req(length(sel) == 1, st, m)
    id <- m$order[sel]; r <- st$results[[id]] %||% list()
    q <- if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
    tags$div(class = "info-card", style = "margin-top:10px;",
      tags$h5(paste0(id, ": ", q)),
      tags$p(tags$b("Verdict: "), r$status %||% "not run",
             if (!is.null(r$confidence) && !is.na(r$confidence)) paste0(" (", round(as.numeric(r$confidence)), "%)")),
      if (nzchar(r$conclusion %||% "")) tags$p(r$conclusion),
      if (nzchar(r$dissent %||% "")) tags$p(tags$b("Unrefuted objection: "), r$dissent),
      if (nzchar(r[["error"]] %||% "")) tags$p(class = "text-danger", r[["error"]]),   # [[ ]]: `$` would match `errors`
      if (length(r$panel)) tags$p(class = "text-muted", "Panel: ", paste(unlist(r$panel), collapse = "; ")),
      if (length(node_inputs(m, id))) tags$p(class = "text-muted", "Built on: ", paste(node_inputs(m, id), collapse = ", ")))
  })

  output$wb_summary <- renderUI({
    st <- wb_state(); sm <- st$summary
    if (is.null(sm) || !nzchar(sm$overview %||% "")) return(NULL)
    tags$div(class = "info-card",
      tags$h5("Where the decision stands"), tags$p(sm$overview),
      if (length(sm$hinges)) tagList(tags$b("The decision hinges on"), tags$ul(lapply(unlist(sm$hinges), tags$li))),
      if (length(sm$next_steps)) tagList(tags$b("What would reduce the uncertainty"), tags$ul(lapply(unlist(sm$next_steps), tags$li))))
  })

  wb_report <- function() {
    st <- wb_state(); m <- wb_run_map()
    if (is.null(st) || is.null(m)) return(NULL)
    png <- tryCatch(map_to_png(m, tempfile(fileext = ".png"), status = wb_status_of(st, m)), error = function(e) NULL)
    list(st = st, html = workbench_report_html(st, m, png), text = workbench_report_text(st, m),
         title = paste0("Decision Workbench: ", st$source %||% "map"))
  }
  observeEvent(input$wb_report_save, {
    rp <- wb_report()
    if (is.null(rp)) { return(step_block("There is no workbench run to report on yet.", c("Workbench: Run workbench."))) }
    folder <- new_report_bundle_dir(REPORTS_DIR, paste("workbench", rp$st$source %||% "map"))
    file <- file.path(folder, "workbench_report.pdf")
    method <- tryCatch(write_topic_report(file, rp$html, rp$text, rp$title),
                       error = function(e) { showNotification(paste("Could not write the report:", conditionMessage(e)), type = "error"); NULL })
    if (is.null(method)) return()
    write_report_manifest(folder, list(kind = "workbench", source_document = rp$st$source %||% "",
                                       run = basename(wb$dir), run_status = rp$st$run_status,
                                       saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), files = list("workbench_report.pdf")))
    tryCatch(append_report_index(REPORTS_DIR, data.frame(saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      topic = paste0("Workbench: ", rp$st$source %||% ""), mode = "(workbench)", moderator = "", agents = NA, rounds = NA,
      est_cost_usd = sum(vapply(rp$st$results, function(r) as.numeric(r$cost %||% 0), numeric(1)), na.rm = TRUE),
      folder = basename(folder), n_files = 1L, stringsAsFactors = FALSE)), error = function(e) NULL)
    showNotification(paste0("Report saved to reports/", basename(folder), "/workbench_report.pdf"), type = "message", duration = 10)
  })
  output$wb_report_dl <- downloadHandler(
    filename = function() paste0("Decision_Workbench_", report_stamp(), ".pdf"),
    content = function(file) {
      rp <- wb_report()
      if (is.null(rp)) { text_to_pdf("No workbench run yet.", file, title = "Decision Workbench"); return() }
      write_topic_report(file, rp$html, rp$text, rp$title)
    })

