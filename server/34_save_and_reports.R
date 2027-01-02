# server/34_save_and_reports.R -- saving the debate and the report bundle.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # Shared save routine (used by the Home button and the Debate Setup copy).
  # The full, reloadable debate state -- shared by "Save debate" (-> sessions/)
  # and the report bundle's debate.rds, so both capture identical content.
  session_state <- function() {
    models <- setNames(lapply(provider_ids(cfg), function(id) input[[paste0("model_", id)]]),
                       provider_ids(cfg))
    list(
      # ---- results ----
      topic = input$topic, problem_details = input$problem_details,
      critical_rules = input$critical_rules,
      apply_rules_debate = input$apply_rules_debate, apply_rules_consensus = input$apply_rules_consensus,
      arg_feedback = input$arg_feedback,
      plan = rv$plan, agents = rv$agents, history = rv$history,
      kg = rv$kg, analytics = rv$analytics, consensus = rv$consensus,
      usage_log = rv$usage_log, debate_id = rv$debate_id, formatted_output = rv$formatted_output,
      tme_plan = rv$tme_plan, tme_alerts = rv$tme_alerts,   # the debate's token budget and its warnings (Tokens tab)
      cae = rv$cae,   # claim adjudication (NULL if never adjudicated)
      inv = rv$inv,   # the invention run (NULL if none); documents are not saved
      rca = rca_with_topic(rv$rca),   # the Root Cause tab: effects and their analyses, with its topic (NULL if none)
      hyp = rv$hyp, opt = rv$opt,     # the Hypotheses and Options tabs (plan steps 2-3; NULL if none)
      decisions = rv$decisions,       # the approval gates' decision log (R/decision_log.R)
      replicates = rv$replicates,     # repeat runs and what they agree on (R/replicates.R; NULL if none)
      dim_judge = rv$dim_judge,       # the AI judgement of the dimension coverage (R/dimension_coverage.R; NULL if none)
      protocol = rv$protocol,         # the run's protocol: settings, shared material, system prompts (R/methods_record.R)
      human_review = rv$human_review, # who reviewed the debate (Consensus > Methods; NULL if none)
      prob = prob_now(rv$prob), # the Problem tab: the problem definition (NULL if none), with answers typed in Clarify
      billing_requested_by = input$bill_requested_by %||% "",   # the client this debate's reports are for
      topic_source = rv$topic_source,   # where the topic came from (Home > Project status)
      # ---- full configuration ----
      config = list(
        active_providers = input$active_providers, meta_provider = input$meta_provider,
        mode = input$mode, moderator = input$moderator, objective = input$objective,
        n_rounds = input$n_rounds, max_tokens = input$max_tokens, temperature = input$temperature,
        reasoning_effort_idx = input$reasoning_effort_idx, language = input$language,
        auto_stop = input$auto_stop, use_cache = input$use_cache,
        active_dimensions = dims_active(), models = models,
        coordinator = input$coordinator, include_plan_in_consensus = input$include_plan_in_consensus,
        include_moderator_in_transcript = input$include_moderator_in_transcript,
        narrative_type = input$narrative_type, narrative_type_custom = input$narrative_type_custom,
        panel_design = input$panel_design, debate_title = input$debate_title,
        cae_live_level = input$cae_live_level, cae_live_provider = input$cae_live_provider,
        cae_live_model = input$cae_live_model
      )
    )
  }

  # #2/#3: write the FULL report BUNDLE for the current debate into its own
  # dated folder under reports/, and append a row to reports/index.csv. Every
  # artifact is best-effort (a failure on one file never aborts the rest).
  do_save_reports <- function() {
    if (length(rv$history) == 0) return(step_block("There is nothing to save yet: run a deliberation first.", DELIB_STEPS))
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, first."))
    topic <- input$topic %||% ""
    meta  <- tryCatch(coord_meta(), error = function(e) "")
    folder <- tryCatch(new_report_bundle_dir(REPORTS_DIR, topic),
                       error = function(e) NULL)
    if (is.null(folder)) {
      showNotification("Could not create the reports folder.", type = "error"); return()
    }
    files <- character(0)
    put <- function(name, expr) {
      ok <- tryCatch({ force(expr); TRUE }, error = function(e) {
        log_event("WARN", paste0("Report '", name, "' skipped: ", conditionMessage(e))); FALSE })
      if (ok) files <<- c(files, name)
    }
    fp <- function(name) file.path(folder, name)

    # -- transcript (md / txt / pdf) --
    put("transcript.md",  writeLines(billed_md(paste0(export_markdown(topic, rv$history), mod_comments()), "deliberation"), fp("transcript.md"), useBytes = TRUE))
    put("transcript.txt", writeLines(billed_text(paste0(export_txt(rv$history), mod_comments()), "deliberation"), fp("transcript.txt"), useBytes = TRUE))
    put("transcript.pdf", {
      # Skip headless-Chrome (chromote) while a run is in progress -- it can
      # collide with the live render; fall back to the base-R text PDF. Mirrors
      # the download handlers.
      ok <- if (isTRUE(rv$running)) FALSE else
        tryCatch({ html_to_pdf(billed_html(debate_html(topic, rv$history, meta = meta, moderator = incl_mod()), "deliberation"), fp("transcript.pdf")); TRUE },
                 error = function(e) FALSE)
      if (!ok) {
        body_txt <- export_txt(rv$history)
        if (incl_mod()) body_txt <- paste0(body_txt, "\n\f\n", moderator_comments_text(rv$history))
        text_to_pdf(billed_text(body_txt, "deliberation"), fp("transcript.pdf"), title = paste("Deliberation:", topic), subtitle = meta)
      }
    })
    # -- data --
    put("debate-data.json", writeLines(as.character(export_json(topic, rv$history, rv$kg, rv$analytics, rv$plan, rv$consensus)), fp("debate-data.json")))
    put("analytics.csv",    utils::write.csv(export_csv_history(rv$history), fp("analytics.csv"), row.names = FALSE))
    # -- plan (if present) --
    if (!is.null(rv$plan))
      put("plan.txt", writeLines(billed_text(plan_to_text(rv$plan, topic), "planner"), fp("plan.txt"), useBytes = TRUE))
    # -- consensus (if present) --
    if (!is.null(rv$consensus)) {
      cp <- tryCatch(consensus_plan(), error = function(e) NULL)
      put("consensus.txt", writeLines(billed_text(consensus_to_text(rv$consensus, topic, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"), fp("consensus.txt"), useBytes = TRUE))
      put("consensus.pdf", {
        pdf_or_text(fp("consensus.pdf"), function() billed_html(consensus_html(topic, rv$consensus, meta = meta, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"),
                    function() billed_text(consensus_to_text(rv$consensus, topic, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"),
                    title = paste("Consensus:", topic), subtitle = meta, plain = isTRUE(rv$running))
      })
    }
    # -- the Root Cause tab's analyses, if any --
    if (rca_present(rv$rca) && length(rv$rca$analyses)) {
      put("root_cause.pdf", {
        r <- rca_with_topic(rv$rca)   # headed by the Root Cause tab's own topic, as its download is
        pdf_or_text(fp("root_cause.pdf"), function() billed_html(rca_report_html(r), "rootcause"), function() billed_text(rca_report_text(r), "rootcause"),
                    title = "Root cause analysis", subtitle = rca_topic_now(), plain = isTRUE(rv$running))
      })
    }
    # -- the Hypotheses and Options tabs, if any (plan steps 2-4) --
    if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) {
      put("hypotheses.pdf", {
        body <- hyp_report_html(rv$hyp, dl_html(rv$decisions, "diagnosis"))
        pdf_or_text(fp("hypotheses.pdf"), function() billed_html(.html_doc("Hypothesis register", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "hypotheses"),
                    function() billed_text(html_to_plain(body), "hypotheses"), title = "Hypothesis register", subtitle = rv$hyp$question, plain = isTRUE(rv$running))
      })
    }
    if (opt_present(rv$opt) && length(rv$opt$options)) {
      put("options.pdf", {
        res <- opt_compute(rv$opt)
        body <- if (!is.null(res)) opt_report_html(rv$opt, res, rv$hyp, dl_html(rv$decisions, "solution")) else "<p>No options scored.</p>"
        pdf_or_text(fp("options.pdf"), function() billed_html(.html_doc("Options", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "options"),
                    function() billed_text(html_to_plain(body), "options"), title = "Options", subtitle = rv$opt$question, plain = isTRUE(rv$running))
      })
    }
    # -- the Problem tab's definition, if any --
    if (prob_analysed(rv$prob)) {
      put("problem_definition.pdf", {
        pdf_or_text(fp("problem_definition.pdf"), function() billed_html(prob_report_html(prob_now()), "problem"), function() billed_text(prob_report_text(prob_now()), "problem"),
                    title = "Problem definition", subtitle = rv$prob$original, plain = isTRUE(rv$running))
      })
    }
    # -- every setting, as text (never a key) --
    put("settings.txt", writeLines(snapshot_now("report bundle"), fp("settings.txt"), useBytes = TRUE))
    # -- full reloadable session --
    put("debate.rds", saveRDS(session_state(), fp("debate.rds")))
    # No usage.csv, and no cost or usage in manifest.json: the bundle goes to the
    # client and carries no AI-call usage or cost (the user's request, 2026-12-25).
    # The cost stays in reports/index.csv (your own log, outside the bundles) and
    # in the usage ledger in Settings.
    udf <- tryCatch(usage_to_df(rv$usage_log, cfg$pricing), error = function(e) NULL)

    rounds <- if (length(rv$history)) max(vapply(rv$history, function(h) as.integer(h$round), integer(1))) else 0L
    cost   <- if (is.null(udf)) NA_real_ else sum(udf$cost, na.rm = TRUE)
    now    <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    rv$reports_at <- Sys.time()
    write_report_manifest(folder, list(
      topic = topic, saved_at = now, coordinator = input$coordinator %||% "",
      mode = input$mode, moderator = input$moderator, agents = length(rv$agents),
      rounds = rounds, debate_id = rv$debate_id %||% "",
      files = as.list(files)))
    tryCatch(append_report_index(REPORTS_DIR, data.frame(
      saved_at = now, topic = topic, mode = input$mode %||% "", moderator = input$moderator %||% "",
      agents = length(rv$agents), rounds = rounds,
      est_cost_usd = if (is.na(cost)) NA_real_ else round(cost, 6),
      folder = basename(folder), n_files = length(files), stringsAsFactors = FALSE)),
      error = function(e) log_event("WARN", paste("index.csv update skipped:", conditionMessage(e))))

    log_event("INFO", paste0("Saved report bundle (", length(files), " files) to ", folder, "."))
    showNotification(paste0("Saved ", length(files), " reports to reports/", basename(folder)),
                     type = "message", duration = 8)
  }
  observeEvent(input$btn_save_reports, do_save_reports())

  do_save_session <- function(name) {
    # Blank name -> the default scheme <debate title>_<date-time>, so one click
    # saves under a meaningful name. Overwrite semantics: an EXPLICIT name may
    # overwrite (that is how a loaded session is updated -- selecting a row
    # copies its name into this field), but a DEFAULTED name never does -- two
    # quick saves in the same minute get a numbered suffix instead of the
    # second silently clobbering the first.
    name <- trimws(name %||% "")
    # "Defaulted" = blank, or still exactly the value we auto-filled from the
    # debate title. Both get collision protection; only a name the user actually
    # typed may overwrite an existing session.
    defaulted <- !nzchar(name) || identical(name, trimws(session_name_auto()))
    if (!nzchar(name)) name <- session_default_name()
    if (defaulted) {
      taken <- function(n) file.exists(file.path(sessions_dir(),
                                                 paste0(gsub("[^A-Za-z0-9_-]", "_", n), ".rds")))
      if (taken(name)) {
        i <- 2L
        while (taken(paste0(name, "_", i))) i <- i + 1L
        name <- paste0(name, "_", i)
      }
    }
    state <- session_state()
    save_session(state, name)
    rv$saved_as <- name; rv$saved_at <- Sys.time()
    sessions_refresh(sessions_refresh() + 1)
    showNotification(paste0("Saved debate '", name, "'."), type = "message")
  }
  observeEvent(input$btn_save_session,  do_save_session(input$session_name))
  observeEvent(input$btn_save_session2, do_save_session(input$session_name2))

  do_load_session <- function() {
    if (isTRUE(rv$running) || isTRUE(repl$active)) {
      showNotification("Stop the running deliberation before loading a saved debate.", type = "warning"); return()
    }
    m <- sessions_meta(); sel <- input$sessions_table_rows_selected
    if (length(sel) != 1) { showNotification("Select a saved debate first.", type = "warning"); return() }
    state <- load_session(m$file[sel])
    if (is.null(state)) { showNotification("Could not load debate.", type = "error"); return() }
    # ---- restore results ----
    rv$agents <- state$agents %||% rv$agents
    rv$plan <- plan_tidy(state$plan)          # a plan saved before plan_tidy() may hold list-valued fields
    rv$roster_ready <- !is.null(rv$plan) && length(rv$agents) > 0   # a saved debate had both steps
    rv$history <- state$history %||% list()
    rv$kg <- state$kg %||% empty_kg()
    rv$analytics <- state$analytics
    rv$consensus <- state$consensus
    rv$usage_log <- state$usage_log %||% list()
    rv$tme_plan <- state$tme_plan; rv$tme_plan_args <- NULL
    rv$tme_alerts <- state$tme_alerts %||% list()
    rv$tme_fired <- vapply(rv$tme_alerts, function(a) as.character(a$id %||% ""), "")
    # Calls made on this debate from now on (a new consensus, an export) go on its
    # record; a session saved before ids existed gets one from its save time.
    rv$debate_id <- state$debate_id %||% paste0("debate-loaded-", format(state$saved_at %||% Sys.time(), "%Y%m%d-%H%M%S"))
    rv$formatted_output <- state$formatted_output %||% ""
    # Sessions saved before the claim engine existed have no `cae`: not adjudicated.
    if (job_running("cae")) job_cancel("cae")
    rv$debate_token <- rv$debate_token + 1
    rv$mth_attachments <- list()
    rv$cae <- if (cae_present(state$cae)) state$cae else NULL
    # The Root Cause tab's effects and analyses (none in sessions saved before it).
    if (job_running("rca") && (rca_present(state$rca) || !rca_standalone(rv$rca))) job_cancel("rca")
    keep_alone <- !rca_present(state$rca) && rca_standalone(rv$rca)   # an open standalone analysis survives a load without one
    if (rca_present(state$rca) && rca_standalone(rv$rca) && length(rv$rca$effects)) showNotification(paste0("The open standalone analysis was replaced by the debate's",
      if (nzchar(rv$rca$name %||% "")) paste0("; it is saved as \u201c", rv$rca$name, "\u201d.") else " (it was not saved)."), type = "warning", duration = 10)
    if (!keep_alone) rv$rca <- if (rca_present(state$rca)) state$rca else NULL
    if (!keep_alone) { rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL }
    for (k in c("hyp", "opt")) if (job_running(k)) job_cancel(k)
    rv$hyp <- if (hyp_present(state$hyp)) state$hyp else NULL      # none in debates saved before them
    rv$opt <- if (opt_present(state$opt)) state$opt else NULL
    rv$decisions <- if (is.list(state$decisions)) state$decisions else list()
    rv$replicates <- if (length(state$replicates$runs)) state$replicates else NULL   # none in debates saved before them
    rv$dim_judge <- if (length(state$dim_judge$rows)) state$dim_judge else NULL
    rv$protocol <- state$protocol %||% (if (length(state$history)) tryCatch(protocol_from_saved(state, cfg), error = function(e) NULL))   # older debates: from their saved settings
    rv$human_review <- state$human_review
    if (exists("hyp_bump", mode = "function")) { hyp_bump(); opt_bump() }
    if (!keep_alone) {   # a kept standalone analysis keeps its own topic
    rt <- trimws(if (rca_present(state$rca)) .cae_str(state$rca$topic) else "")   # its own topic, else the debate's
    if (!nzchar(rt)) rt <- trimws(state$topic %||% "")
    rca_topic_set(rt, manual = !identical(rt, trimws(state$topic %||% ""))) }
    if (nzchar(state$billing_requested_by %||% "")) updateTextAreaInput(session, "bill_requested_by", value = state$billing_requested_by)
    # The Problem tab's definition (none in sessions saved before it).
    if (job_running("prob")) job_cancel("prob")
    rv$prob <- if (prob_present(state$prob)) state$prob else NULL
    rv$prob_ai_filled <- prob_ai_filled_from(rv$prob)   # which pending answers were the chatbot's
    updateTextAreaInput(session, "prob_text", value = rv$prob$original %||% "")
    updateTextAreaInput(session, "prob_background", value = rv$prob$background %||% "")
    updateTextInput(session, "prob_save_name", value = rv$prob$name %||% "")
    rv$prob_rev <- (isolate(rv$prob_rev) %||% 0) + 1
    # The invention run saved with the session (none in older sessions).
    if (job_running("inv")) job_cancel("inv")
    rv$inv <- if (inv_present(state$inv)) state$inv else NULL
    rv$inv_docs <- list(); rv$inv_token <- rv$inv_token + 1
    if (inv_present(state$inv)) {
      if (state$inv$type %in% inv_type_names(cfg)) updateSelectInput(session, "inv_type", selected = state$inv$type)
      else { rv$inv_custom <- state$inv$profile; updateSelectInput(session, "inv_type", selected = ".custom") }
      updateTextAreaInput(session, "inv_problem", value = state$inv$brief$problem %||% "")
    }
    rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "topic", value = state$topic %||% "")
    updateTextAreaInput(session, "problem_details", value = state$problem_details %||% "")
    rv$topic_source <- state$topic_source
    rv$work_topic <- trimws(state$topic %||% "")
    rv$saved_as <- m$name[sel]; rv$saved_at <- state$saved_at %||% file.mtime(m$file[sel]); rv$reports_at <- NULL
    if (!is.null(state$critical_rules))
      updateTextAreaInput(session, "critical_rules", value = state$critical_rules)
    if (!is.null(state$apply_rules_debate))
      updateCheckboxInput(session, "apply_rules_debate", value = isTRUE(state$apply_rules_debate))
    if (!is.null(state$apply_rules_consensus))
      updateCheckboxInput(session, "apply_rules_consensus", value = isTRUE(state$apply_rules_consensus))
    if (!is.null(state$arg_feedback)) updateCheckboxInput(session, "arg_feedback", value = isTRUE(state$arg_feedback))
    # ---- restore configuration (update the actual UI controls) ----
    cf <- state$config %||% list()
    # The active set the loaded debate needs = its saved active_providers PLUS
    # every provider its agents actually use (guards against the async checkbox
    # update not arriving before a re-run, and against an agent whose provider
    # was not in the saved active set).
    agent_provs <- unique(vapply(rv$agents, function(a) a$provider %||% "", character(1)))
    agent_provs <- agent_provs[nzchar(agent_provs)]
    loaded_provs <- union(cf$active_providers %||% character(0), agent_provs)
    rv$loaded_providers <- if (length(loaded_provs)) loaded_provs else NULL
    if (length(loaded_provs)) updateCheckboxGroupInput(session, "active_providers", selected = loaded_provs)
    if (!is.null(cf$meta_provider))    updateSelectInput(session, "meta_provider", selected = cf$meta_provider)
    if (!is.null(cf$mode))             updateSelectInput(session, "mode", selected = cf$mode)
    if (!is.null(cf$moderator))        updateSelectInput(session, "moderator", selected = cf$moderator)
    if (!is.null(cf$objective))        updateSelectInput(session, "objective", selected = cf$objective)
    if (!is.null(cf$n_rounds))         updateSliderInput(session, "n_rounds", value = cf$n_rounds)
    if (!is.null(cf$max_tokens))       updateSliderInput(session, "max_tokens", value = cf$max_tokens)
    if (!is.null(cf$temperature))      updateSliderInput(session, "temperature", value = cf$temperature)
    if (!is.null(cf$reasoning_effort_idx)) updateSliderInput(session, "reasoning_effort_idx", value = cf$reasoning_effort_idx)
    if (!is.null(cf$language))         updateTextInput(session, "language", value = cf$language)
    if (!is.null(cf$auto_stop))        updateCheckboxInput(session, "auto_stop", value = cf$auto_stop)
    if (!is.null(cf$use_cache))        updateCheckboxInput(session, "use_cache", value = cf$use_cache)
    if (!is.null(cf$coordinator))      updateTextInput(session, "coordinator", value = cf$coordinator)
    if (!is.null(cf$include_plan_in_consensus)) updateCheckboxInput(session, "include_plan_in_consensus", value = cf$include_plan_in_consensus)
    if (!is.null(cf$include_moderator_in_transcript)) updateCheckboxInput(session, "include_moderator_in_transcript", value = cf$include_moderator_in_transcript)
    if (!is.null(cf$narrative_type))        updateSelectInput(session, "narrative_type", selected = cf$narrative_type)
    if (!is.null(cf$narrative_type_custom)) updateTextAreaInput(session, "narrative_type_custom", value = cf$narrative_type_custom)
    if (!is.null(cf$panel_design))          updateRadioButtons(session, "panel_design", selected = cf$panel_design)
    if (!is.null(cf$debate_title))          updateTextInput(session, "debate_title", value = cf$debate_title)
    if (!is.null(cf$cae_live_level))        updateSelectInput(session, "cae_live_level", selected = cf$cae_live_level)
    if (!is.null(cf$cae_live_provider)) {
      cae_pending$provider <- cf$cae_live_provider; cae_pending$model <- cf$cae_live_model
      updateSelectInput(session, "cae_live_provider", selected = cf$cae_live_provider)
      # Same provider as now: its observer will not fire, so set the model directly.
      if (identical(cf$cae_live_provider, isolate(input$cae_live_provider)) && !is.null(cf$cae_live_model)) {
        updateSelectInput(session, "cae_live_model", selected = cf$cae_live_model); cae_pending$model <- NULL
      }
    }
    # The saved ticks belong to the saved plan: they wait until the Planner tab draws its tick-boxes.
    dims_state$restore <- list(names = dims_names(rv$plan), sel = cf$active_dimensions)
    if (!is.null(cf$active_dimensions) && identical(isolate(dims_state$shown_for), dims_names(rv$plan)))
      updateCheckboxGroupInput(session, "active_dimensions", selected = cf$active_dimensions)
    for (id in names(cf$models %||% list())) {
      v <- cf$models[[id]]
      if (!is.null(v) && nzchar(v)) updateSelectInput(session, paste0("model_", id), selected = v)
    }
    updateTextInput(session, "session_name", value = m$name[sel])
    updateTextInput(session, "session_name2", value = m$name[sel])  # keep both save fields in sync
    showNotification(paste0("Loaded '", m$name[sel], "' as the current debate (topic + panel)."), type = "message")
  }

