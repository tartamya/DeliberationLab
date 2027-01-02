# server/08_planner_view.R -- the Planner tab, continued: the plan shown, its PDF, applying it.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # What the currently selected debate mode is suited to, under the picker.
  output$mode_help <- renderUI({
    m <- cfg_find(cfg$debate_modes, input$mode)
    txt <- m$suited_to %||% m$description %||% ""
    if (!nzchar(txt)) return(NULL)
    tags$p(class = "text-muted", style = "font-size:0.85em; margin:-6px 0 10px 0;", txt)
  })

  output$planner_msg <- renderUI({
    if (is.null(rv$plan_msg)) return(NULL)
    tags$div(class = "text-warning", style = "margin-top:8px;", rv$plan_msg)
  })

  # Everything the USER supplied that shaped the plan. Gathered here rather than
  # stored on the plan object, which is saved into every session and embedded in
  # consensus reports -- the background text can be long and would be duplicated.
  plan_inputs <- function() list(
    title     = trimws(input$debate_title %||% ""),
    topic     = trimws(input$topic %||% ""),
    details   = trimws(input$problem_details %||% ""),
    narrative = { nf <- narrative_fragment(); if (is.null(nf)) "" else nf },
    rules     = trimws(input$critical_rules %||% ""),
    rules_debate    = !identical(input$apply_rules_debate, FALSE),
    rules_consensus = !identical(input$apply_rules_consensus, FALSE))

  # Save the current plan as a PDF (topic in the title, coordinator underneath,
  # same pattern as the consensus report: HTML->PDF with a plain-text fallback).
  output$dl_plan_pdf <- downloadHandler(
    filename = function() out_filename("Plan", "pdf"),
    content = function(file) {
      ensure_writable(file)
      title <- paste0("Deliberation Plan: ", trimws(input$topic %||% ""))
      meta <- coord_meta()
      ins <- plan_inputs()
      pdf_or_text(file, function() billed_html(.html_doc(title, plan_html(rv$plan, ins), meta = meta), "planner"),
                  function() billed_text(plan_to_text(rv$plan, input$topic %||% "", ins), "planner"), title = title, subtitle = meta, plain = is.null(rv$plan))
    })

  output$planner_view <- renderUI({
    p <- plan_tidy(rv$plan)
    if (is.null(p)) return(p("Run the planner to design a deliberation."))
    dim_items <- lapply(p$dimensions, function(d)
      tags$li(strong(d$name), sprintf(" (importance %.2f) ", d$importance %||% NA), em(d$why)))
    expert_items <- lapply(p$experts, function(e) {
      # Five-role plans: e$name is the panel label ("Challenger") and
      # e$expertise its planner-assigned domain lens.
      label <- e$name %||% e$role
      lens <- if (nzchar(e$expertise %||% "")) paste0(" [lens: ", e$expertise, "]") else ""
      if (nzchar(e$dimension %||% "")) lens <- paste0(" [leads on: ", e$dimension, "]", lens)
      tags$li(strong(label), lens, " -- ", e$reasoning, " / ", e$evidence, " ", em(e$why))
    })
    tags$div(
      info_card(paste0("Source: ", p$source, " | recommended agents: ", p$recommended_num_agents),
                tags$p(em(p$rationale))),
      info_card("Dimensions", tags$ul(dim_items)),
      info_card(if (identical(p$panel %||% "", "dimensions")) "Experts -- one per dimension" else "Experts", tags$ul(expert_items),
                if (length(p$panel_notes)) tags$p(class = "small text-muted", paste(unlist(p$panel_notes), collapse = " ")) else NULL),
      info_card("Debate questions", tags$ul(lapply(unlist(p$debate_questions), tags$li))),
      layout_columns(col_widths = c(6, 6),
        info_card("Mode and moderator",
                  tags$p(tags$b("Mode: "), p$recommended_mode, tags$span(class = "text-muted", paste0(" (", .origin_note(.setting_origin(p, "mode")), ")"))),
                  # Why that mode. Without it a considered choice is
                  # indistinguishable from a fallback default. When the mode is your
                  # selection, the planner may only comment on it, so it is labelled so.
                  if (nzchar(p$mode_rationale %||% ""))
                    tags$p(class = "text-muted", em(paste0(if (.setting_origin(p, "mode") %in% c("user", "topic_finder")) "Planner's comment: " else "", p$mode_rationale))) else NULL,
                  tags$p(tags$b("Moderator: "), p$recommended_moderator, tags$span(class = "text-muted", paste0(" (", .origin_note(.setting_origin(p, "moderator")), ")")))),
        info_card("Evidence required", tags$ul(lapply(unlist(p$required_evidence), tags$li)))),
      layout_columns(col_widths = c(6, 6),
        info_card("Expected agreements", tags$ul(lapply(unlist(p$expected_agreements), tags$li)), accent = "#1E8449"),
        info_card("Expected controversies", tags$ul(lapply(unlist(p$expected_controversies), tags$li)), accent = "#C0392B"))
    )
  })

  observeEvent(input$apply_plan_agents, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before changing its participants."))
    if (is.null(rv$plan)) return(step_block("Run the Planner first: the participants are built from its plan.", c("Planner tab: write the topic, then Run Planner.")))
    provs <- input$active_providers
    # cfg_live(): seat from the live library so a role imported this session
    # arrives with its expertise, constraints and dials rather than as a bare
    # fallback agent.
    plan_b <- rv$plan; skipped <- character(0)
    if (identical(plan_b$panel %||% "", "dimensions")) {   # one per dimension: a seat for each TICKED dimension
      act <- dims_active()
      if (!is.null(act)) {
        keep <- vapply(plan_b$experts, function(e) (e$dimension %||% "") %in% act, logical(1))
        skipped <- vapply(plan_b$experts[!keep], function(e) e$dimension %||% "", "")
        plan_b$experts <- plan_b$experts[keep]
        if (!length(plan_b$experts)) return(step_block("Every dimension is unticked, so no one would be seated.", c("Planner tab: tick at least one dimension.")))
      }
    }
    built <- agents_from_plan(cfg_live(), plan_b, provs)
    notes <- attr(built, "seating_notes"); attr(built, "seating_notes") <- NULL
    rv$agents <- built
    rv$roster_ready <- length(rv$agents) > 0
    showNotification(paste("Built", length(rv$agents), "participants from the plan."), type = "message")
    if (length(skipped)) showNotification(paste0("Not seated (dimension unticked): the expert for ", paste(skipped, collapse = ", "), "."), type = "message", duration = 10)
    # An evidence role that cannot search, or several sharing one searching provider (R/agent_factory.R).
    if (length(notes)) showNotification(paste(notes, collapse = " "), type = "warning", duration = 15)
    go_tab("Participants")
  })

  observeEvent(input$apply_plan_setup, {
    req(rv$plan)
    if (rv$plan$recommended_mode %in% cfg_names(cfg$debate_modes))
      updateSelectInput(session, "mode", selected = rv$plan$recommended_mode)
    if (rv$plan$recommended_moderator %in% cfg_names(cfg$moderators))
      updateSelectInput(session, "moderator", selected = rv$plan$recommended_moderator)
    obj <- rv$plan$recommended_objective %||% ""
    if (nzchar(obj) && obj %in% cfg_names(cfg$objectives)) updateSelectInput(session, "objective", selected = obj)
    showNotification(paste0("Applied recommended mode and moderator", if (nzchar(obj)) " and objective" else "", "."), type = "message")
  })

