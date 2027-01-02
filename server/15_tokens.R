# server/15_tokens.R -- the Tokens tab (Token Management Engine).
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Tokens (Token Management Engine, step 3) ------------------------------
  # The mode (saved for next time), the optional warning limits, the debate's
  # budget against what it has spent, and the alerts -- each shown once.
  updateRadioButtons(session, "tme_mode", selected = tme_mode(cfg))
  if (!is.na(tme_saved$warn_tokens %||% NA)) updateNumericInput(session, "tme_warn_tokens", value = tme_saved$warn_tokens)
  if (!is.na(tme_saved$warn_usd %||% NA)) updateNumericInput(session, "tme_warn_usd", value = tme_saved$warn_usd)
  tme_plan_now <- function(args) {
    if (is.null(args)) return(NULL)
    c2 <- cfg; c2$tme$mode <- args$mode             # the mode the debate started under
    tryCatch(tme_debate_plan(c2, args$agents, args$rounds, args$max_tokens, meta = args$meta, ledger = args$ledger,
                             limits = list(tokens = isolate(input$tme_warn_tokens), usd = isolate(input$tme_warn_usd)),
                             stats = args$stats, complexity = args$complexity),
             error = function(e) NULL)
  }
  observeEvent(input$tme_mode, {
    req(input$tme_mode %in% TME_MODES)
    if (identical(input$tme_mode, tme_mode(cfg))) return()
    cfg$tme$mode <<- input$tme_mode
    tme_prefs_write(input$tme_mode, input$tme_warn_tokens, input$tme_warn_usd)
    log_event("INFO", paste0("Token mode: ", input$tme_mode, " (from the next call and the next debate's budget)."))
  }, ignoreInit = TRUE, priority = 10)                # before the line below reads the mode
  output$tme_mode_now <- renderText({ input$tme_mode; tme_mode_line(cfg) })
  observeEvent(list(input$tme_warn_tokens, input$tme_warn_usd), {
    tme_prefs_write(tme_mode(cfg), input$tme_warn_tokens, input$tme_warn_usd)
    if (!is.null(rv$tme_plan_args)) rv$tme_plan <- tme_plan_now(rv$tme_plan_args)   # the limits apply at once
  }, ignoreInit = TRUE)
  tme_records <- reactive({
    id <- rv$debate_id %||% ""
    Filter(function(r) identical(r$debate_id, id) && !identical(r$phase, "preparation"), rv$usage_log)
  })
  tme_status_now <- reactive({ p <- rv$tme_plan; if (is.null(p)) NULL else tryCatch(tme_budget_status(p, tme_records()), error = function(e) NULL) })
  observe({
    p <- rv$tme_plan; st <- tme_status_now(); if (is.null(p) || is.null(st)) return()
    new <- tryCatch(tme_alerts(p, st, cfg, isolate(rv$tme_fired)), error = function(e) list())
    for (a in new) {
      showNotification(paste("Tokens:", a$text), type = "warning", duration = 12)
      log_event("WARN", paste0("Tokens: ", a$text))
      a$time <- format(Sys.time(), "%H:%M:%S")
      isolate({ rv$tme_fired <- c(rv$tme_fired, a$id); rv$tme_alerts <- c(rv$tme_alerts, list(a)) })
    }
  })
  output$tme_summary <- renderTable({
    s <- tme_dash_summary(rv$tme_plan, tme_status_now())
    data.frame(Item = names(s), Value = unname(s))
  }, colnames = FALSE)
  output$tme_stages <- renderTable({ p <- rv$tme_plan; st <- tme_status_now(); req(p, st); tme_dash_stages(p, st) })
  output$tme_agents <- renderTable({ p <- rv$tme_plan; st <- tme_status_now(); req(p, st); tme_dash_agents(p, st) })
  output$tme_alerts <- renderTable({
    if (!length(rv$tme_alerts)) return(data.frame(Alert = "None so far."))
    tme_dash_alerts(rv$tme_alerts)
  })
  output$tme_models <- renderTable({
    recs <- if (identical(input$tme_scope, "today")) { d <- ledger_now(); d[startsWith(d$time, format(Sys.Date())), , drop = FALSE] } else tme_records()
    m <- tme_dash_models(recs, cfg)
    if (!nrow(m)) data.frame(Note = "No calls yet.") else m
  })
  output$tme_accuracy <- renderTable({
    d <- ledger_now(); d <- d[d$time >= format(Sys.Date() - 30), , drop = FALSE]
    tme_dash_accuracy(d)
  })
  output$tme_unverified <- renderUI({
    u <- tryCatch(tme_unverified_models(cfg), error = function(e) character(0))
    if (!length(u)) return(helpText("Every model the app offers has a capability record."))
    helpText(paste0("Models without a capability record (provider defaults are used): ", paste(u, collapse = "; "), "."))
  })

