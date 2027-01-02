# server/05_planner.R -- the Planner tab: rules, narrative type, the plan call.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # PLANNER
  # =========================================================================
  # Restore the shipped default ruleset (config/critical_rules.txt) after free edits.
  observeEvent(input$reset_critical_rules, {
    updateTextAreaInput(session, "critical_rules", value = CONFIG$critical_rules %||% "")
    showNotification("Critical rules reset to the default set.", type = "message")
  })

  # The selected narrative/myth type as a prompt line, or NULL when unset.
  # Preset -> its configured fragment; Custom -> the user's own description.
  # Gated on the Narrative Forge mode to match the control's visibility: the
  # selector only shows in that mode, and a value chosen there must not keep
  # injecting a NARRATIVE TARGET into other modes from its hidden state.
  narrative_fragment <- function() {
    if (!identical(input$mode, "Narrative Forge")) return(NULL)
    sel <- input$narrative_type %||% ""
    if (!nzchar(sel)) return(NULL)
    if (identical(sel, "__custom__")) {
      d <- trimws(input$narrative_type_custom %||% "")
      return(if (nzchar(d)) paste0("NARRATIVE TARGET (custom type): ", d) else NULL)
    }
    nt <- cfg_find(cfg$narrative_types, sel)
    if (is.null(nt)) return(NULL)
    paste0("NARRATIVE TARGET -- ", nt$name, ": ", nt$prompt_fragment %||% nt$description %||% "")
  }

  observeEvent(input$run_planner, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before planning another."))
    if (!nzchar(trimws(input$topic %||% ""))) return(step_block("The Planner needs a topic first.",
      c("Planner tab: write the topic -- or send one from the Problem tab or the Topic Finder.")))
    key <- meta_key()
    # numericInput becomes NA when cleared; NA would break head()/messaging.
    n_hint <- if (is.null(input$planner_n_hint) || is.na(input$planner_n_hint)) NULL else input$planner_n_hint
    withProgress(message = "Planning deliberation...", value = 0.5, {
      # The planner sees the narrative target as part of the brief, so it
      # designs dimensions/lenses (or experts) for that kind of story.
      pd <- input$problem_details
      nf <- narrative_fragment()
      if (!is.null(nf)) pd <- trimws(paste(pd %||% "", nf, sep = "\n\n"))
      # cfg_live(): the planner's role vocabulary must reflect roles imported
      # or deleted this session, not the snapshot taken at app start.
      out <- run_planner(input$topic, cfg_live(), input$meta_provider, key,
                         n_agents_hint = n_hint, use_cache = input$use_cache,
                         problem_details = pd,
                         fallbacks = meta_fallbacks(input$meta_provider),
                         model = meta_model(),
                         panel = input$panel_design %||% "five_role",
                         # The user's own run settings. Without these the planner
                         # re-recommends from scratch and the plan report shows a
                         # recommendation the user already overrode.
                         settings = list(mode = input$mode,
                                         moderator = input$moderator,
                                         objective = input$objective))
    })
    # The Problem tab's structure (when this topic came from there, unchanged):
    # its recommended method sets the recommended mode, moderator and objective,
    # and the problem's categories are added to the dimensions (the user's
    # choice, 2026-12-26). A narrative target, below, still overrides the mode.
    pa <- if (!is.null(out$plan) && identical(trimws(input$topic %||% ""), trimws(rv$prob$used_statement %||% "")))
            tryCatch(pst_plan_additions(rv$prob, cfg), error = function(e) NULL)
    if (!is.null(pa)) {
      out$plan <- pst_apply_to_plan(out$plan, pa)
      out$plan <- plan_fill_dimension_owners(out$plan, cfg_live())   # one-per-dimension panel: the added dimensions get an expert too
      if (length(pa$dimensions)) log_event("INFO", paste0("Planner: dimensions added from the problem's categories: ", paste(vapply(pa$dimensions, function(d) d$name, ""), collapse = "; "), "."))
      if (!is.null(pa$settings)) log_event("INFO", paste0("Planner: mode set by the problem's method (", pa$method, "): ", pa$settings$mode, ", ", pa$settings$objective, "."))
    }
    # Stamp the narrative target onto the plan so the plan PDF (the design
    # record) shows what kind of story the deliberation was planned around.
    # Also pin the plan's recommendation to Narrative Forge: the target only
    # operates in that mode, so a plan recommending any other mode (five-role
    # plans always recommend Adversarial Scrutiny) would make "Apply
    # recommended mode" silently disable the target the user just configured.
    if (!is.null(out$plan) && !is.null(nf)) {
      out$plan$narrative <- nf
      out$plan$recommended_mode <- "Narrative Forge"
      out$plan$recommended_moderator <- "Facilitator"
      # Overriding the mode invalidates whatever rationale the planner gave for
      # its own choice, so replace it rather than leave a stale explanation.
      out$plan$mode_rationale <- paste("Fixed by the narrative target you set: the myth-engineering",
                                       "loop only operates in this mode.")
    }
    # Settings still as the Topic Finder suggested them (this topic, not changed since):
    # the plan names that as their origin rather than a bare "your selection".
    ts <- rv$topic_source
    if (!is.null(out$plan) && identical(ts$source, "topic_finder") && !is.null(ts$structure) &&
        identical(trimws(ts$text %||% ""), trimws(input$topic %||% "")))
      out$plan$structure_from_tf <- Filter(function(k) identical(as.character(input[[k]] %||% ""), as.character(ts$structure[[k]] %||% "")),
                                            c("mode", "moderator", "objective"))
    if (!is.null(out$plan)) out$plan$topic_planned <- trimws(input$topic %||% "")   # the Home status flags a plan whose topic has changed since
    rv$plan <- plan_tidy(out$plan)
    rv$plan_msg <- out$error
    # A new plan needs its participants: the roster built for an earlier plan
    # (or the starter roster) no longer counts until it is built or edited.
    if (!is.null(rv$plan)) {
      rv$roster_stale <- isTRUE(rv$roster_ready) && length(rv$agents) > 0   # built for the plan just replaced (the gate says so)
      rv$roster_ready <- FALSE
    }
    if (!is.null(out$error)) log_event("WARN", paste("Planner:", out$error))
    if (is.null(out$error) && !is.null(out$provider) && !identical(out$provider, input$meta_provider))
      log_event("WARN", paste0("Planner failed over from '", input$meta_provider, "' to '",
                               out$provider, "'.", failover_reason(out)))
    log_usage("planner", out$provider %||% input$meta_provider, out$model, out$usage, out$cached)
  })

