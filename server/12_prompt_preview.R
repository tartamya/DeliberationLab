# server/12_prompt_preview.R -- the Prompt Preview tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # PROMPT PREVIEW
  # =========================================================================
  observe({
    updateSelectInput(session, "preview_agent",
                      choices = setNames(seq_along(rv$agents), vapply(rv$agents, function(a) a$name, character(1))))
  })
  preview_msgs <- reactive({
    req(length(rv$agents) > 0, input$preview_agent, input$preview_round)
    req(!is.na(input$preview_round))   # numericInput is NA when cleared -> select_phase would error
    idx <- as.integer(input$preview_agent); req(idx <= length(rv$agents))
    a <- rv$agents[[idx]]
    mode_cfg <- cfg_find(cfg$debate_modes, input$mode)
    phase <- select_phase(mode_cfg, input$preview_round, input$n_rounds, idx)
    obj <- cfg_find(cfg$objectives, input$objective)
    build_turn_messages(input$topic, rv$history, kg_summary_text(rv$kg), a, cfg,
                        phase_instruction = phase, mode_name = input$mode,
                        objective_fragment = trimws(paste(obj$prompt_fragment %||% "",
                                                          narrative_fragment() %||% "", sep = "\n")),
                        round_number = input$preview_round, max_tokens = input$max_tokens,
                        dimensions_txt = dimensions_txt(),
                        language = if (nzchar(input$language)) input$language else NULL,
                        problem_details = input$problem_details,
                        # Same resolution the run uses, so the preview shows the
                        # rules THIS participant will actually receive.
                        critical_rules = agent_rules(
                          a, if (!identical(input$apply_rules_debate, FALSE)) input$critical_rules else ""))
  })
  output$preview_system <- renderText(preview_msgs()[[1]]$content)
  output$preview_user   <- renderText(preview_msgs()[[2]]$content)

