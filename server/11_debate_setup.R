# server/11_debate_setup.R -- the Debate Setup tab: models, RAM and local server checks, the Run log.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # DEBATE SETUP
  # =========================================================================
  output$model_selectors <- renderUI({
    provs <- input$active_providers
    if (length(provs) == 0) return(p("No active providers."))
    lapply(provs, function(id) {
      prov <- provider_by_id(cfg, id)
      pm <- provider_models(cfg, id)          # installed models for a local server
      selectInput(paste0("model_", id),
                  paste0(prov$label, if (identical(pm$source, "installed")) " (installed models)" else ""),
                  choices = pm$models, selected = pm$models[1])
    })
  })
  output$setup_summary <- renderUI({
    tags$div(
      tags$p(tags$b("Mode: "), input$mode, tags$b("  Moderator: "), input$moderator),
      tags$p(tags$b("Objective: "), input$objective),
      tags$p(tags$b("Rounds: "), input$n_rounds, tags$b("  Max tokens: "), input$max_tokens,
             tags$b("  Temp: "), input$temperature),
      tags$p(tags$b("Effective max tokens/turn: "),
             if (length(input$active_providers) == 0) "-" else
               paste(vapply(input$active_providers, function(id)
                 paste0(provider_by_id(cfg, id)$label, "=", provider_max_tokens(cfg, id, input$max_tokens)),
                 character(1)), collapse = "  •  ")),
      tags$p(tags$b("Active providers: "), paste(input$active_providers, collapse = ", ")),
      tags$p(tags$b("Agents on active providers: "),
             length(Filter(function(a) a$provider %in% input$active_providers, rv$agents)))
    )
  })

  # System RAM read (fast, no subprocess) via the ps package; NA if unavailable.
  system_ram <- function() {
    if (requireNamespace("ps", quietly = TRUE)) {
      m <- tryCatch(ps::ps_system_memory(), error = function(e) NULL)
      if (!is.null(m)) return(list(avail = m$avail / 1024^3, total = m$total / 1024^3))
    }
    list(avail = NA_real_, total = NA_real_)
  }
  # Live RAM gauge with an adequacy verdict (local 7-8B models need ~5 GB each,
  # so headroom matters). Refreshes every 5s.
  output$ram_status <- renderUI({
    invalidateLater(5000, session)
    r <- system_ram()
    if (is.na(r$avail))
      return(tags$p(class = "text-muted", style = "margin:6px 0;", "System RAM: unavailable."))
    a <- r$avail; tot <- r$total
    v <- if (a >= 6)
           list(col = "#2E7D32", tag = "Adequate",
                msg = "comfortable for a local 7-8B model plus the app, or any cloud debate.")
         else if (a >= 3)
           list(col = "#B9770E", tag = "Tight",
                msg = "cloud debates are fine; a local 7-8B model may be slow -- close heavy apps for local use.")
         else
           list(col = "#C0392B", tag = "Low",
                msg = "risk of slowdowns/instability -- close other apps, especially before running LOCAL models.")
    tags$div(style = paste0("border-left:4px solid ", v$col,
                            "; padding:6px 10px; margin:6px 0; background:rgba(0,0,0,0.03); border-radius:3px;"),
      tags$div(tags$b("Available RAM: "), sprintf("%.1f GB", a),
               tags$span(class = "text-muted", sprintf(" of %.1f GB", tot))),
      tags$div(style = paste0("color:", v$col, "; font-weight:600; margin-top:2px;"),
               v$tag, tags$span(style = "font-weight:400; color:inherit;", paste0(" — ", v$msg))))
  })

  # Quick reachability check for the local (Ollama) server: any HTTP response on
  # its host:port = up; connection refused/timeout = down. Bounded to ~2s.
  local_server_up <- function() {
    prov <- provider_by_id(cfg, "local")
    if (is.null(prov) || is.null(prov$endpoint)) return(NA)
    base <- sub("(https?://[^/]+).*", "\\1", prov$endpoint)   # http://localhost:11434
    resp <- tryCatch(
      httr2::req_perform(httr2::req_error(httr2::req_timeout(httr2::request(base), 2),
                                          is_error = function(r) FALSE)),
      error = function(e) NULL)
    !is.null(resp)
  }
  # Live "is the local model server running?" badge. Refreshes every 8s.
  output$local_server_status <- renderUI({
    invalidateLater(8000, session)
    up <- tryCatch(local_server_up(), error = function(e) NA)
    if (is.na(up)) return(NULL)
    active <- "local" %in% (input$active_providers %||% character(0))
    if (isTRUE(up)) {
      tags$div(style = "margin:4px 0; font-size:0.92em;",
        tags$span(style = "color:#2E7D32; font-weight:700;", "● "),
        tags$b("Local server (Ollama): up"),
        if (!active) tags$span(class = "text-muted", " — tick “Local” in Active providers to use it"))
    } else {
      tags$div(style = "margin:4px 0; font-size:0.92em;",
        tags$span(style = "color:#C0392B; font-weight:700;", "● "),
        tags$b(style = "color:#C0392B;", "Local server (Ollama): down"),
        tags$span(class = "text-muted", " — start Ollama to use local models"))
    }
  })

  # ---- Run log (Debate Setup tab) ----------------------------------------
  observeEvent(input$clear_run_log, { rv$run_log <- list(); showNotification("Run log cleared.", type = "message") })
  output$run_log_summary <- renderUI({
    log <- rv$run_log
    if (length(log) == 0) return(tags$p(class = "text-muted", "No issues logged. Run a deliberation to populate."))
    levels <- vapply(log, function(e) e$level, character(1))
    n_err <- sum(levels == "ERROR"); n_warn <- sum(levels == "WARN")
    tags$p(
      tags$span(class = if (n_err > 0) "text-danger" else "text-muted",
                style = "font-weight:600;", paste0(n_err, " error", if (n_err != 1) "s" else "")),
      "  •  ",
      tags$span(class = if (n_warn > 0) "text-warning" else "text-muted",
                style = "font-weight:600;", paste0(n_warn, " warning", if (n_warn != 1) "s" else "")),
      tags$span(class = "text-muted", paste0("  •  ", length(log), " entries"))
    )
  })
  output$run_log <- renderUI({
    log <- rv$run_log
    if (length(log) == 0) return(NULL)
    colour <- function(lvl) switch(lvl, ERROR = "#C0392B", WARN = "#B9770E", API = "#2C7A7B", "#5B6B7A")
    # newest first
    tags$div(lapply(rev(log), function(e) {
      tags$div(class = "run-log-line",
        tags$span(class = "run-log-time", e$time), " ",
        tags$span(style = paste0("color:", colour(e$level), "; font-weight:600;"),
                  sprintf("%-5s", e$level)), " ",
        tags$span(e$msg))
    }))
  })

