# server/04_home.R -- the Home tab: status and project status.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Home status --------------------------------------------------------
  output$home_status <- renderUI({
    avail <- keyed_now()
    tags$div(
      labelled_list("Providers with keys", vapply(avail, function(id) provider_by_id(cfg, id)$label, character(1))),
      tags$p(tags$b("Agents: "), length(rv$agents)),
      tags$p(tags$b("Rounds completed: "),
             if (length(rv$history) == 0) 0 else as.integer(max(vapply(rv$history, function(h) h$round, numeric(1))))),
      tags$p(tags$b("Estimated cost this debate: "),
             sprintf("~$%.4f", sum(usage_to_df(rv$usage_log, cfg$pricing)$cost, na.rm = TRUE))),
      tags$p(tags$b("Cache entries: "), llm_cache_size())
    )
  })

  # ---- Project status (Home; R/project_status.R) ----------------------------
  project_status_now <- reactive({
    ts <- rv$topic_source; topic <- trimws(input$topic %||% "")
    src <- if (is.list(ts) && identical(ts$text, topic)) ts$source %||% "" else ""   # a topic edited since is the user's own
    project_status(list(
      topic = topic, topic_source = src, tf_issues = NROW(tf$issues), tf_doc = tf$doc_name %||% "",
      prob = rv$prob, inv = rv$inv, plan = rv$plan, plan_topic = rv$plan$topic_planned %||% "",
      agents = rv$agents, roster_ready = rv$roster_ready, roster_stale = rv$roster_stale,
      active_dimensions = dims_active(),
      mode = input$mode, moderator = input$moderator, objective = input$objective, n_rounds = input$n_rounds,
      history = rv$history, running = rv$running, kg = rv$kg, cae = rv$cae, consensus = rv$consensus, rca = rv$rca,
      saved_as = rv$saved_as, saved_at = rv$saved_at, reports_at = rv$reports_at,
      stages = ps_stage_lines(), methods = prob_methods()))
  })
  output$project_status <- renderUI({
    nm <- rv$saved_as %||% ""
    if (!nzchar(nm)) nm <- trimws(input$debate_title %||% "")
    HTML(project_status_html(project_status_now(), nm, go_input = "ps_go"))
  })
  observeEvent(input$ps_go, { if (nzchar(input$ps_go %||% "") && input$ps_go != "Home") go_tab(input$ps_go) })

  output$token_warning <- renderUI({
    if (is.null(input$max_tokens)) return(NULL)
    thinking <- Filter(function(p) isTRUE(provider_by_id(cfg, p)$thinking), input$active_providers)
    # Warn per provider using its EFFECTIVE budget (slider clamped by the
    # provider's max_tokens cap) -- so a thinking provider capped below the
    # threshold is flagged even when the slider itself is high enough.
    low <- Filter(function(p) provider_max_tokens(cfg, p, input$max_tokens) < THINKING_MIN_TOKENS, thinking)
    if (length(low) == 0) return(NULL)
    labels <- vapply(low, function(p) paste0(provider_by_id(cfg, p)$label, " (",
                                             provider_max_tokens(cfg, p, input$max_tokens), ")"), character(1))
    tags$div(style = "color:#8a6d00;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;padding:6px 8px;font-size:88%;",
             paste0(paste(labels, collapse = ", "),
                    if (length(low) > 1) " use thinking mode" else " uses thinking mode",
                    " with an effective budget below ", THINKING_MIN_TOKENS,
                    " and may return empty turns. Raise Max Tokens, or the provider's max_tokens cap."))
  })

