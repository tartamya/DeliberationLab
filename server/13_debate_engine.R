# server/13_debate_engine.R -- the deliberation itself: the round loop, Stop, the gates before Run.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # DEBATE ENGINE (cooperative-sequential round loop)
  # =========================================================================
  # Stop (the sidebar's and the Live Debate tab's): honoured after the turn in
  # progress -- a turn already sent to a provider is not cut off.
  stop_click <- function() {
    if (!isTRUE(rv$running)) { showNotification("No deliberation is running.", type = "message"); return() }
    if (isTRUE(rv$stop_requested)) return()
    rv$stop_requested <- TRUE
    log_event("INFO", paste0("Stop clicked: the deliberation stops after the current turn (", rv$current_speaker %||% "-", ")."))
    showNotification("Stopping after the current turn...", type = "warning", duration = 6)
  }
  observeEvent(input$stop_discussion, stop_click(), ignoreInit = TRUE)
  observeEvent(input$stop_discussion2, stop_click(), ignoreInit = TRUE)

  start_run <- function(source = "manual") {
    if (isTRUE(rv$running)) {
      log_event("WARN", paste0("Run deliberation clicked (", source, ") while a run is in progress -- ignored."))
      showNotification("A deliberation is already running. Click Stop first.", type = "warning"); return()
    }
    rv$run_log <- list()   # fresh diagnostics log for this run attempt
    log_event("INFO", paste0("Run deliberation clicked (", source, ")."))
    # A deliberation REQUIRES a topic. The planner guards this, but a panel can
    # be built and run without planning, so validate here too -- before any
    # side effects (gc / Ollama unload / building agents).
    if (!nzchar(trimws(input$topic %||% ""))) {
      log_event("ERROR", "No debate topic entered -- run aborted.")
      showNotification("Enter a debate topic before running a deliberation.", type = "error")
      return()
    }
    # ---- Free memory before a (potentially heavy) run -----------------------
    # Reclaim R's own heap and, when caching is off, drop the response cache
    # (which can hold every prior reply's full text). NOTE: gc() frees only
    # memory held by THIS R process -- it cannot reclaim RAM used by other
    # processes such as Ollama's loaded models. Wrapped so a failure here can
    # never block the run.
    tryCatch({
      if (!isTRUE(input$use_cache)) llm_cache_clear()
      g0 <- gc(full = TRUE)  # full collection across generations
      freed_mb <- tryCatch(round(sum(as.numeric(g0[, "(Mb)"]))), error = function(e) NA_real_)
      log_event("INFO", paste0("Reclaimed R memory before run (gc",
                               if (!isTRUE(input$use_cache)) " + cache purge" else "",
                               "); R heap now ~", freed_mb, " Mb."))
    }, error = function(e) log_event("WARN", paste("Pre-run gc skipped:", conditionMessage(e))))
    # Right after loading a saved debate, the active-providers checkbox update
    # may not have round-tripped from the client yet -- union in the loaded
    # debate's providers (one-shot) so a re-run never fails with a spurious
    # "no agents". Cleared here so subsequent manual runs respect the checkbox.
    active_set <- input$active_providers
    if (!is.null(rv$loaded_providers)) {
      active_set <- union(active_set, rv$loaded_providers); rv$loaded_providers <- NULL
    }
    if (length(active_set) == 0) {
      log_event("ERROR", "No active provider selected.")
      showNotification("Select at least one active provider.", type = "error"); return()
    }
    active_agents <- Filter(function(a) a$provider %in% active_set, rv$agents)
    if (length(active_agents) == 0) {
      log_event("ERROR", "No agents use an active provider (check each agent's provider vs. the active set).")
      showNotification("No agents use an active provider.", type = "error"); return()
    }
    # Agents on an unticked provider were dropped here in silence -- the run
    # simply proceeded with fewer participants than the roster showed. Two ways
    # in: unticking a provider after building the roster, and "Test keys", which
    # DESELECTS a provider whose key fails. Say plainly who is not debating.
    dropped <- Filter(function(a) !(a$provider %in% active_set), rv$agents)
    if (length(dropped) > 0) {
      who <- paste(vapply(dropped, function(a) paste0(a$name, " (", a$provider, ")"), character(1)),
                   collapse = ", ")
      log_event("WARN", paste0(length(dropped), " of ", length(rv$agents),
                               " roster participants are NOT debating -- their provider is not ticked in ",
                               "Active providers: ", who, "."))
      showNotification(paste0(length(dropped), " participant",
                              if (length(dropped) == 1) "" else "s",
                              " excluded (provider not active): ", who),
                       type = "warning", duration = 10)
    }
    # The seated roster, in order, so the transcript can always be reconciled
    # against what was actually asked to debate.
    log_event("INFO", paste0("Seated ", length(active_agents), " participant(s): ",
                             paste(vapply(active_agents, function(a)
                               paste0(a$name, "/", a$provider), character(1)), collapse = ", "), "."))
    # Fresh run: clear prior state so round numbering and the KG start clean.
    # The cost meter starts afresh for THIS debate -- except its preparation: the
    # planner and role-design calls made since the last debate were filed under
    # the id this debate now takes, and stay in its record (the user's choice,
    # 2026-12-22). The permanent ledger (usage/) keeps every call regardless.
    rv$history <- list(); rv$kg <- empty_kg(); rv$analytics <- NULL; rv$consensus <- NULL
    if (!isTRUE(repl$active)) rv$replicates <- NULL   # replicates belong to the previous debate (a replicate run keeps them)
    rv$dim_judge <- NULL   # the coverage judgement belongs to the previous debate (a replicate run puts it back with the original)
    if (!isTRUE(repl$active)) rv$human_review <- NULL   # a review is of one debate (a replicate run keeps the original's)
    rv$cae <- NULL   # claim adjudication belongs to the previous debate
    if (!rca_standalone(rv$rca)) { rv$rca <- NULL; rv$rca_edit <- NULL   # ... and so do its effects and root causes (a standalone analysis is not the debate's)
    rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL }  # (EFF-01 of the next debate is another effect)
    rv$hyp <- NULL; if (job_running("hyp")) job_cancel("hyp")   # the hypothesis register belongs to the previous debate too
    rv$opt <- NULL; rv$decisions <- list(); if (job_running("opt")) job_cancel("opt")   # ... and so do its options and decisions
    hyp_bump(); opt_bump()                                # their tabs redraw empty (the sliders and editors redraw only on a bump)
    if (!rca_standalone(rv$rca)) rca_topic_set(input$topic)   # the Root Cause tab's topic: this debate's (a standalone analysis keeps its own)
    rv$work_topic <- trimws(input$topic %||% "")          # the problem the tabs' work now belongs to
    if (job_running("rca") && !rca_standalone(rv$rca)) job_cancel("rca")
    if (job_running("cae")) job_cancel("cae")             # ... and so does any judging still running
    rv$mth_attachments <- list()
    rv$debate_token <- rv$debate_token + 1
    rv$debate_id <- rv$next_debate_id; rv$next_debate_id <- new_debate_id()
    snapshot_save(paste0("deliberation started, ", rv$debate_id), rv$debate_id)   # the exact settings of this run (diagnostics/)
    rv$usage_log <- Filter(function(r) identical(r$debate_id, rv$debate_id) && identical(r$phase, "preparation"), rv$usage_log)
    rv$stop_requested <- FALSE; rv$running <- TRUE
    # The debate's token budget (R/tme_budget.R): an estimate of its turns,
    # moderation and consensus, scaled by the mode -- warnings only.
    rv$tme_alerts <- list(); rv$tme_fired <- character(0)
    rv$tme_plan_args <- tryCatch({
      # How complex the task is, from its structure (R/tme_estimate.R): replies of a
      # more complex task are expected nearer the ledger's 90th percentile.
      rc <- tryCatch(resolution_context_for(rv$prob, input$topic, input$problem_details, cfg), error = function(e) NULL)
      cx <- tme_classify(list(topic = input$topic, details = input$problem_details,
                              dimensions = length(rv$plan$dimensions %||% list()), agents = length(active_agents), rounds = input$n_rounds,
                              evidence = as.numeric(!identical(input$cae_live_level %||% "off", "off")) +
                                         as.numeric(any(vapply(active_agents, function(a) grepl("Source Auditor", a$role %||% "", fixed = TRUE), NA))),
                              outputs = length(rc$outputs), criteria = length(rc$criteria) + length(rc$rules),
                              deliverable = nzchar(trimws(input$problem_details %||% "")), purpose = "turn"), cfg)
      list(agents = active_agents, rounds = input$n_rounds, max_tokens = input$max_tokens, mode = tme_mode(cfg),
           meta = list(provider = input$meta_provider, model = meta_model()), stats = tme_stats_cached(cfg), complexity = cx)
    }, error = function(e) NULL)
    rv$tme_plan <- tme_plan_now(rv$tme_plan_args)
    if (!is.null(rv$tme_plan))
      log_event("INFO", paste0("Token budget (", rv$tme_plan$mode, " mode): ", tme_fmt_tokens(rv$tme_plan$budget_tokens), " tokens",
                               if (isTRUE(rv$tme_plan$priced)) paste0(", ", tme_fmt_usd(rv$tme_plan$budget_usd)) else "",
                               " (", rv$tme_plan$basis_tokens, "). Warnings only -- see the Tokens tab."))
    log_event("INFO", paste0("Started: mode=", input$mode, ", moderator=", input$moderator,
                             ", ", length(active_agents), " agents, ", input$n_rounds, " rounds."))
    topic <- input$topic; mode_name <- input$mode; moderator_name <- input$moderator
    pdetails <- input$problem_details
    # Critical rules apply to agent turns unless "During deliberation" is
    # explicitly unticked. (Default-ON: an unset/NULL value must still count as
    # ON, so we test against FALSE rather than isTRUE, which would treat NULL as off.)
    crules <- if (!identical(input$apply_rules_debate, FALSE)) input$critical_rules else ""
    n_rounds <- input$n_rounds; mode_cfg <- cfg_find(cfg$debate_modes, mode_name)
    # Staged protocols (phase_sequence modes like Narrative Forge) ignore the
    # novelty auto-stop: revision/testing stages rework existing material, so
    # novelty naturally plateaus -- stopping there would skip the remaining
    # stages, including the final candidate the whole loop builds toward.
    staged_mode <- length(mode_cfg$phase_sequence %||% list()) > 0
    if (staged_mode && isTRUE(input$auto_stop))
      log_event("INFO", paste0("Auto-stop ignored: '", mode_name,
                               "' is a staged protocol and always completes its stages."))
    obj_name <- input$objective %||% ""                      # captured at run start, like the fragment (the moderator gets it too)
    obj_fragment <- (cfg_find(cfg$objectives, obj_name)$prompt_fragment) %||% ""
    # Narrative target rides with the objective so every turn engineers the
    # same kind of story (captured once at run start, like the objective).
    nf <- narrative_fragment()
    if (!is.null(nf)) obj_fragment <- trimws(paste(obj_fragment, nf, sep = "\n"))
    dims_txt <- dimensions_txt()
    meta_prov <- input$meta_provider; meta_k <- meta_key(); meta_mdl <- meta_model()
    meta_fb <- meta_fallbacks(meta_prov)   # meta-call provider failover list
    # Claim adjudication during the run (CAE step 2). The judge must not sit on
    # the panel; its failovers are filtered the same way, and below its provider
    # is removed from the seat-reallocation pool, so a debater's failover can
    # never land on the judge.
    cae_level <- input$cae_live_level %||% "off"
    cae_on <- !identical(cae_level, "off")
    cae_prov <- input$cae_live_provider %||% ""
    if (cae_on && !nzchar(cae_prov)) {
      cae_on <- FALSE
      log_event("WARN", "Claim adjudication skipped: no judge provider with a key.")
      showNotification("Claim adjudication skipped: choose a judge provider (not on the panel) with a key.", type = "warning")
    }
    if (cae_on) {
      panel_provs <- unique(vapply(active_agents, function(a) a$provider %||% "", ""))
      cae_mdl <- { m <- input$cae_live_model %||% ""; if (nzchar(m) && m %in% provider_models(cfg, cae_prov)$models) m else NULL }
      cae_key <- resolve_api_key(cfg, cae_prov, rv$ui_keys)
      cae_fb <- Filter(function(f) !(f$provider %in% panel_provs), meta_fallbacks(cae_prov))
      rv$cae <- cae_live_new(topic, cae_level, cae_prov, cae_mdl %||% meta_default_model(cfg, cae_prov), panel_provs,
                             check_sources = !identical(input$cae_check_sources, FALSE),
                             strict_sources = !identical(input$cae_strict_sources, FALSE),
                             crossref_email = input$cae_crossref_email %||% "")
      if (cae_prov %in% panel_provs) rv$cae$notes <- c(rv$cae$notes, paste0("The judge (", cae_prov, ") also sits on the panel -- its verdicts are not independent."))
      log_event("INFO", paste0("Claim adjudication on (", cae_level, "): judge ", cae_prov, " / ",
                               cae_mdl %||% meta_default_model(cfg, cae_prov), "."))
    }
    # Free local (Ollama) RAM when THIS debate uses no local model -- neither any
    # participant nor the meta (planner/moderator/consensus) provider. Skipped
    # entirely if a local model is in play, so it never unloads a model we need.
    uses_local <- identical(meta_prov, "local") ||
      any(vapply(active_agents, function(a) identical(a$provider, "local"), logical(1)))
    if (!uses_local) {
      unloaded <- ollama_unload_all(ollama_base_url(cfg))
      if (length(unloaded) > 0)
        log_event("INFO", paste0("Freed RAM: unloaded ", length(unloaded),
                                 " idle Ollama model(s): ", paste(unloaded, collapse = ", "), "."))
    }
    max_tokens <- input$max_tokens; temperature <- input$temperature
    reff <- reasoning_effort(); lang <- if (nzchar(input$language)) input$language else NULL
    use_cache <- input$use_cache
    # The protocol of this run (R/methods_record.R): what a reader needs to repeat it. Each seat's
    # system prompt is added as it is sent (run_turn's on_prompt, below).
    rv$protocol <- tryCatch(protocol_new(
      settings = list(mode = mode_name, moderator = moderator_name, objective = obj_name, n_rounds = n_rounds,
                      auto_stop = isTRUE(input$auto_stop) && !staged_mode, temperature = temperature, max_tokens = max_tokens,
                      reasoning_effort = paste(unlist(reff), collapse = " "), language = lang %||% "", use_cache = isTRUE(use_cache),
                      meta_provider = meta_prov, meta_model = meta_mdl %||% "", cae_level = if (cae_on) cae_level else "off",
                      cae_judge = if (cae_on) cae_prov else "", rules_debate = nzchar(crules %||% ""),
                      rules_consensus = !identical(input$apply_rules_consensus, FALSE), panel_design = input$panel_design %||% "", dimensions = dims_txt),
      shared = list(topic = topic, problem_details = pdetails %||% "", critical_rules = crules %||% "", objective_fragment = obj_fragment),
      agents = active_agents, cfg = cfg,
      app = list(version = snapshot_app_version(APP_DIR), r = R.version.string,
                 config = .mr_md5(snapshot_config_files(file.path(APP_DIR, "config"))))),
      error = function(e) { log_event("WARN", paste("Protocol not recorded:", conditionMessage(e))); NULL })

    # ---- Provider failover --------------------------------------------------
    # If an agent's (provider, model) errors mid-run, reassign it to a working
    # one and retry, so one flaky provider can't kill participants' turns.
    #
    # Failover works on SLOTS = (provider, model) pairs, so a failed LOCAL model
    # can fall back to another LOCAL model before touching paid cloud.
    #  - CLOUD agent fails  -> cloud slots only, in fixed priority: DeepSeek,
    #    Mistral, Celeris, Claude, OpenAI, then any other keyed provider. `local`
    #    is never an auto-target for a cloud agent.
    #  - LOCAL agent fails  -> other LOCAL models FIRST (prefer-local policy),
    #    then the cloud priority list as a last resort.
    # Within either order we first try slots NOT already used by another agent
    # (diversity); only if every fresh slot is exhausted do we allow a repeat.
    # `run_failed_keys` accumulates slots that errored so a known-bad one is
    # never re-picked. Slots are keyed "provider|model" (model resolved to the
    # provider default when unset) so tracking is consistent.
    keyed_pool <- keyed_now()
    realloc_priority <- PROVIDER_PRIORITY
    cloud_ranked <- {
      pref  <- intersect(realloc_priority, keyed_pool)              # preferred, in order
      other <- setdiff(intersect(provider_ids(cfg), keyed_pool),        # remaining keyed, config
                       c(realloc_priority, "local", "gpt4all", "perplexity"))  # order; no local servers/perplexity
      c(pref, other)
    }
    if (cae_on) cloud_ranked <- setdiff(cloud_ranked, cae_prov)   # a seat may never fail over onto the judge
    local_models <- unlist(provider_by_id(cfg, "local")$models %||% list())
    # No explicit choice -> the first model the provider can actually serve
    # (for a local server: an installed one, not the config's guess).
    resolve_model <- function(p, m) m %||% (provider_models(cfg, p)$models[1] %||% provider_by_id(cfg, p)$default_model)
    slot_key   <- function(p, m) paste0(p, "|", resolve_model(p, m))
    cloud_slots <- lapply(cloud_ranked, function(p) list(provider = p, model = model_for(p)))
    local_slots <- lapply(local_models, function(m) list(provider = "local", model = m))
    run_failed_keys <- character(0)
    used_slot_keys <- function()
      vapply(active_agents, function(x) slot_key(x$provider, x$model), character(1))
    pick_replacement <- function(cur_p, cur_m, failed_keys, in_use_keys = character(0), order = character(0)) {
      ck <- slot_key(cur_p, cur_m)
      # A role with its own fallback order (seat_fallback_order(): for the Source
      # Auditor, providers that can search first -- Perplexity -- then Grok, Claude) tries those first, even
      # if another seat already uses one; Perplexity is allowed here although the
      # general pool leaves it out. Never the claim judge.
      if (length(order)) {
        own <- intersect(order, setdiff(keyed_pool, if (cae_on) cae_prov else character(0)))
        own <- Filter(function(s) { k <- slot_key(s$provider, s$model); !identical(k, ck) && !(k %in% failed_keys) },
                      lapply(own, function(p) list(provider = p, model = model_for(p))))
        if (length(own)) return(own[[1]])
      }
      cands <- if (identical(cur_p, "local")) c(local_slots, cloud_slots) else cloud_slots
      cands <- Filter(function(s) {
        k <- slot_key(s$provider, s$model); !identical(k, ck) && !(k %in% failed_keys)
      }, cands)
      if (length(cands) == 0) return(NULL)
      fresh <- Filter(function(s) !(slot_key(s$provider, s$model) %in% in_use_keys), cands)
      pool  <- if (length(fresh) > 0) fresh else cands
      pool[[1]]
    }

    progress <- shiny::Progress$new(session, min = 0, max = n_rounds)
    progress$set(message = "Running deliberation...", value = 0)
    finish_run <- function() { try(progress$close(), silent = TRUE); rv$running <- FALSE; rv$current_speaker <- NULL }
    # The claim engine's final pass: the independent judge rules on every
    # in-scope claim. A failure here never loses the debate -- the register
    # stays, and Consensus > Claims can run the judge again.
    # The judge's final pass runs in the background (R/bg_jobs.R): the debate
    # ends at once and the app stays usable while the claims are judged.
    cae_finish <- function() {
      cur <- isolate(rv$cae)
      sec <- bg_keys(cae_key, cae_fb)
      args <- list(cae = cur, cfg = cfg, provider = cae_prov, api_key = sec$api_key, model = cae_mdl,
                   fallbacks = sec$fallbacks, topic = topic, language = lang %||% "")
      token <- isolate(rv$debate_token)
      job_start("cae", "cae_job_final_pass", args, sec$secrets, label = "Claim adjudication (judge)",
                on_done = function(js) cae_apply_final_pass(js, token, length(cur$usage), length(cur$notes)))
    }

    # Each TURN is its own step, chained with later::later, so a Stop click is
    # seen between turns -- before, a whole round ran as one block and Stop
    # waited for the round to end. A round = run_round (start) -> run_seat for
    # each seat -> round_tail (moderator, graph, claims) -> the next round.
    round_texts <- list()
    stopped_note <- function(r, done) {
      msg <- if (done > 0) sprintf("Deliberation stopped by you during round %d, after %d of %d turns.", r, done, length(active_agents))
             else sprintf("Deliberation stopped by you before round %d.", r)
      log_event("INFO", msg)
      showNotification(msg, type = "warning", duration = 10)
      announce("Deliberation stopped.")
    }
    # The tab closed (see session_closed): stop without a word -- there is no
    # one to tell -- and make no more calls.
    orphaned <- function(where) {
      message("Deliberation Lab: the tab closed -- deliberation stopped ", where, ".")
      isolate(finish_run()); invisible(NULL)
    }
    run_round <- function(r) {
      if (session_closed()) return(orphaned(paste("before round", r)))
      isolate({
        if (r > n_rounds || rv$stop_requested) {
          if (isTRUE(rv$stop_requested)) stopped_note(r, 0L)
          finish_run(); return(invisible(NULL))
        }
        round_texts <<- list()
      })
      run_seat(r, 1L)
    }
    run_seat <- function(r, i) {
      if (session_closed()) return(orphaned(sprintf("in round %d, before turn %d", r, i)))
      isolate({
        if (isTRUE(rv$stop_requested) && i > 1L) {
          # Stopped part-way through a round: its turns so far are kept and
          # counted in the analytics; the moderator does not close the round.
          stopped_note(r, i - 1L)
          rv$analytics <- tryCatch(analytics_append(rv$analytics, rv$history, topic), error = function(e) rv$analytics)
          finish_run(); return(invisible(NULL))
        }
        ok <- tryCatch({
            a <- active_agents[[i]]
            # Resolve the concrete model up front so slot keys are consistent.
            # Keep an already-set model (e.g. a prior round's reallocation);
            # otherwise take the UI selector, else the provider default. Without
            # the `a$model %||%` guard, a reallocated local agent would be reset
            # to the UI/default model each round and flip-flop between models.
            a$model <- resolve_model(a$provider, a$model %||% model_for(a$provider))
            # Pre-emptive swap: if this agent's (provider|model) already failed
            # earlier this run, move it before wasting a guaranteed error.
            if (slot_key(a$provider, a$model) %in% run_failed_keys) {
              rp <- pick_replacement(a$provider, a$model, run_failed_keys, used_slot_keys(), order = seat_fallback_order(cfg, a$role, a$name))   # evidence roles: providers that can search first (R/agent_factory.R)
              if (!is.null(rp)) {
                old <- slot_key(a$provider, a$model)
                a$provider <- rp$provider; a$model <- resolve_model(rp$provider, rp$model)
                log_event("INFO", paste0("Round ", r, ": moved ", a$name, " off failed '",
                                         old, "' to '", slot_key(a$provider, a$model), "'."))
              }
            }
            rv$current_speaker <- a$name
            phase <- select_phase(mode_cfg, r, n_rounds, i)
            # Claim-audit assignments for this seat this round (CAE step 2):
            # challenges to make and objections to answer, plus its concessions.
            cae_block <- if (cae_on) cae_turn_block(rv$cae, a$name, r) else ""
            if (nzchar(cae_block)) phase <- paste0(phase, "\n\n", cae_block)
            # The moderator's checked reasoning flags on this seat's last turn (phase 4).
            arg_block <- if (!identical(input$arg_feedback, FALSE)) arg_turn_block(rv$history, a$name, r) else ""
            if (nzchar(arg_block)) phase <- paste0(phase, "\n\n", arg_block)
            # Try the turn; on error, remember the bad slot, reallocate to a fresh
            # one (local-first for local agents), and retry until one works or the
            # pool is exhausted (then the [ERROR:] placeholder stands, as before).
            # "Commit before you converse": in a mode flagged independent_first_round
            # (Adversarial Scrutiny), round-1 turns are formed blind -- each agent
            # sees the topic and problem details but no same-round peers, so first
            # positions are independent judgments, not reactions to whoever spoke
            # first. From round 2 the full history flows as usual.
            blind <- r == 1 && isTRUE(mode_cfg$independent_first_round)
            hist_for_turn <- if (blind) Filter(function(h) (h$round %||% 0) < r, rv$history) else rv$history
            # Independent-audit window (Source Auditor): within the agent's
            # digest_rounds window it sees a conclusion-free claims digest
            # instead of the verbatim transcript. Empty digest (moderator
            # produced nothing yet) falls back to the full transcript, so the
            # auditor never audits from nothing.
            digest_txt <- if (!blind && identical(a$history_view %||% "", "claims_digest") &&
                              r <= (a$digest_rounds %||% 0)) claims_digest(hist_for_turn) else ""
            audit_view <- nzchar(digest_txt)
            turn <- NULL
            repeat {
              # A blind turn gets NO same-round signals: history is filtered above,
              # and group confidence / provisional consensus are withheld too --
              # analytics update per turn, so they would leak the peers' positions
              # into a round that is supposed to produce independent judgments.
              # The audit view withholds the same signals: both exist to keep the
              # turn's judgment independent of the group's stated conclusions.
              turn <- run_turn(cfg, a, phase, topic, hist_for_turn, rv$kg, mode_name, obj_fragment,
                               dims_txt, r, resolve_api_key(cfg, a$provider, rv$ui_keys),
                               max_tokens, temperature, reff,
                               on_prompt = function(msgs) { log_prompt_load(a, r, msgs); rv$protocol <- protocol_note_prompt(isolate(rv$protocol), a$name, msgs) },
                               history_override_txt = if (audit_view) digest_txt else NULL,
                               current_confidence = if (!blind && !audit_view && !is.null(rv$analytics) && nrow(rv$analytics) > 0)
                                 paste0(round(mean(rv$analytics$confidence, na.rm = TRUE)), "%") else NULL,
                               current_consensus = if (!blind && !audit_view && !is.null(rv$consensus)) rv$consensus$consensus else NULL,
                               language = lang, use_cache = use_cache,
                               problem_details = pdetails,
                               # Per-participant: their own ruleset if they have one,
                               # the Planner tab's if they inherit, nothing at all if
                               # their rules checkbox is off.
                               critical_rules = agent_rules(a, crules))
              if (isTRUE(turn$ok)) break
              run_failed_keys <<- union(run_failed_keys, slot_key(a$provider, a$model))
              rp <- pick_replacement(a$provider, a$model, run_failed_keys, used_slot_keys(), order = seat_fallback_order(cfg, a$role, a$name))   # evidence roles: providers that can search first (R/agent_factory.R)
              if (is.null(rp)) break   # no working alternative -- keep the error turn
              old  <- slot_key(a$provider, a$model)
              a$provider <- rp$provider; a$model <- resolve_model(rp$provider, rp$model)
              newk <- slot_key(a$provider, a$model)
              log_event("WARN", paste0("Round ", r, " ", a$name, ": '", old, "' failed (",
                                       turn$error %||% "error", ") -- reallocating to '", newk, "'."))
              # Carry a short reason in the toast too: the full error goes to the
              # Run log, but the toast is what the user actually sees, and
              # "X failed" without a cause sends them hunting for it later.
              why <- gsub("[[:space:]]+", " ", trimws(turn$error %||% ""))
              if (nchar(why) > 90) why <- paste0(substr(why, 1, 90), "...")
              showNotification(paste0(a$name, ": ", old, " failed -- switched to ", newk,
                                      if (nzchar(why)) paste0("\n", why) else ""),
                               type = "warning", duration = 8)
            }
            # Keep the reassignment for the rest of THIS run (so a reallocated
            # agent stays on its working provider next round instead of reverting
            # and re-erroring). Deliberately NOT written back to rv$agents: the
            # configured roster stays intact so the next run starts fresh from the
            # user's chosen providers (and retries a recovered provider). The
            # actual provider used each turn is recorded in the transcript/log.
            active_agents[[i]] <<- a
            # Citation integrity: label the turn before it is stored. Purely
            # textual and free. A model that cannot retrieve has no legitimate
            # way to produce a URL or a Sources block, and citation markers with
            # nothing behind them read as more authoritative than plain
            # assertions -- both are flagged, never rewritten, so the agent's
            # words remain the record and the flag stays auditable beside them.
            turn$citation <- citation_integrity(turn$text,
                                                provider_web_capable(cfg, turn$provider))
            cw <- citation_warning(turn$citation, turn$agent, r, turn$provider)
            if (nzchar(cw)) log_event("WARN", cw)
            # Say when the provider refused a parameter. gpt-5.x/6.x accept only
            # temperature = 1, so the handler drops the setting and retries; without
            # this line the run looks as though it honoured the slider.
            if (length(turn$dropped))
              log_event("WARN", paste0("Round ", r, " ", turn$agent, " (", turn$provider,
                        "): provider refused ", paste(turn$dropped, collapse = ", "),
                        " -- retried without it."))
            rnote <- if (length(turn$recovery$kind) && exists("tme_recovery_note", mode = "function")) tme_recovery_note(turn$recovery) else ""
            if (nzchar(rnote))
              log_event(attr(rnote, "level") %||% "INFO", paste0("Round ", r, " ", turn$agent, " (", turn$provider, "): ", rnote))
            else if (length(turn$budget_raised) == 2)
              log_event("INFO", paste0("Round ", r, " ", turn$agent, " (", turn$provider,
                        "): the reply used its whole ", turn$budget_raised[[1]], "-token budget -- sent again with ",
                        turn$budget_raised[[2]], if (isTRUE(turn$ok)) "." else ", which did not help either."))
            if (cae_on) turn$cae_tasks <- cae_task_labels(rv$cae, a$name, r)
            if (nzchar(arg_block)) turn$arg_feedback <- unique(vapply(Filter(function(x) identical(x$agent, a$name) && identical(x$round, as.integer(r) - 1L),
                                                                      arg_issues(rv$history)), `[[`, "", "name"))
            rv$history <- c(rv$history, list(turn))
            rv$agents <- update_agent_memory(rv$agents, turn)
            round_texts[[a$name]] <<- turn$text
            log_usage("agent turn", turn$provider, turn$model, turn$usage, turn$cached,
                      agent = turn$agent, round = r)
            if (!isTRUE(turn$ok)) {
              log_event("ERROR", paste0("Round ", r, " ", turn$agent, " (", turn$provider, "): ",
                                        turn$error %||% "unknown error (no working provider left to reallocate)"))
            }
          TRUE
        }, error = function(e) {
          log_event("ERROR", paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)))
          showNotification(paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)),
                           type = "error", duration = 10); FALSE
        })
        if (!isTRUE(ok)) { announce(sprintf("Deliberation stopped on round %d.", r)); finish_run(); return(invisible(NULL)) }
        progress$set(value = r - 1 + i / length(active_agents), detail = paste0("Round ", r, " of ", n_rounds, " -- turn ", i, " of ", length(active_agents)))
        if (i < length(active_agents)) later::later(function() shiny::withReactiveDomain(session, run_seat(r, i + 1L)), delay = 0)
        else later::later(function() shiny::withReactiveDomain(session, round_tail(r)), delay = 0)
      })
    }
    round_tail <- function(r) {
      if (session_closed()) return(orphaned(sprintf("at the end of round %d, before the moderator", r)))
      isolate({
        ok <- tryCatch({
          mod <- moderator_call(cfg, topic, round_texts, r, meta_prov, meta_k, mode_name, moderator_name,
                                fallbacks = meta_fb, model = meta_mdl, objective = obj_name)
          if (isTRUE(mod$ok) && !is.null(mod$provider) && !identical(mod$provider, meta_prov))
            log_event("WARN", paste0("Round ", r, " moderator failed over from '", meta_prov,
                                     "' to '", mod$provider, "'.", failover_reason(mod)))
          log_usage("moderator", mod$provider %||% meta_prov, mod$model, mod$usage, mod$cached, round = r)
          if (!isTRUE(mod$ok)) {
            log_event("WARN", paste0("Round ", r, " moderator fell back to heuristic: ", mod$error))
            showNotification(paste0("Round ", r, " moderator fell back to heuristic: ", mod$error),
                             type = "warning", duration = 6)
          }
          rv$kg <- kg_add_round(rv$kg, mod$data$nodes %||% list(), mod$data$edges %||% list(), r)
          rv$history[[length(rv$history)]]$moderator <- mod$data
          if (length(mod$data$argument_issues) || (mod$data$argument_issues_dropped %||% 0) > 0)
            log_event("INFO", paste0("Round ", r, " reasoning flags: ", length(mod$data$argument_issues), " kept",
                                     if ((mod$data$argument_issues_dropped %||% 0) > 0) paste0(", ", mod$data$argument_issues_dropped, " left out (did not check out)") else "",
                                     if (length(mod$data$argument_issues)) paste0(": ", paste(vapply(mod$data$argument_issues, function(x) paste0(x$name, " (", x$agent, ")"), ""), collapse = "; ")) else "", "."))
          rv$analytics <- analytics_append(rv$analytics, rv$history, topic)
          if (cae_on) {
            progress$set(value = r, detail = paste("Round", r, "-- recording claims and assigning challenges"))
            notes_before <- length(rv$cae$notes); use_before <- length(rv$cae$usage)
            rv$cae <- cae_after_round(rv$cae, cfg, rv$history, r, active_agents, topic, pdetails, cae_prov, cae_key,
                                      cae_mdl, cae_fb, lang %||% "", next_round = if (r < n_rounds) r + 1L else NULL)
            for (u in rv$cae$usage[seq_len(length(rv$cae$usage) - use_before) + use_before])
              log_usage(u$call_type, u$provider, u$model, u$usage, u$cached, round = r)
            for (n in rv$cae$notes[seq_len(length(rv$cae$notes) - notes_before) + notes_before]) log_event("WARN", paste0("Claim adjudication: ", n))
            rv$cae$argument_flags <- arg_issues(rv$history)   # the moderator's reasoning flags, for the judge's final pass
          }
          progress$set(value = r, detail = paste("Round", r, "of", n_rounds))
          if (r < n_rounds) announce(sprintf("Round %d of %d complete.", r, n_rounds))   # the last round: "Deliberation complete"
          TRUE
        }, error = function(e) {
          log_event("ERROR", paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)))
          showNotification(paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)),
                           type = "error", duration = 10); FALSE
        })
        if (!isTRUE(ok)) { announce(sprintf("Deliberation stopped on round %d.", r)); finish_run(); return(invisible(NULL)) }
        stop_now <- isTRUE(input$auto_stop) && !staged_mode && r >= 3 &&
          auto_stop_reached(rv$analytics, length(active_agents))
        if (stop_now) {
          log_event("INFO", paste0("Auto-stopped at round ", r, " (novelty plateaued)."))
          showNotification(paste("Auto-stopped at round", r, "-- novelty plateaued."), type = "message")
        }
        if (r >= n_rounds || stop_now) {
          announce(sprintf("Deliberation complete after %d round%s.", r, if (r == 1) "" else "s"))
          log_event("INFO", paste0("Deliberation finished at round ", r, "."))
          if (cae_on) cae_finish()
          finish_run()
        }
        else later::later(function() shiny::withReactiveDomain(session, run_round(r + 1)), delay = 0)
      })
    }
    run_round(1)
  }
  # Every "Run deliberation" click is logged (from either button). A rejected
  # click (no panel yet) is logged here; an accepted one is logged as the first
  # line of the fresh run log inside start_run() (which clears the log per run).
  # ---- Steps that need an earlier one (the same treatment everywhere) --------
  # A click before its step's prerequisite: a large message saying what to do
  # first, read aloud, and a Run log line -- instead of a small toast or nothing.
  DELIB_STEPS <- c("Planner tab: Run Planner.", "Planner tab: Build participants from plan.", "Run Deliberation.")
  step_block <- function(why, steps = character(0), spoken = NULL) {
    log_event("WARN", paste0("Not done -- ", why))
    showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"),
      tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " ", why),
               if (length(steps)) tags$div(tags$p(style = "margin:6px 0 2px 0;", "First:"), tags$ol(lapply(steps, tags$li))))))
    announce(spoken %||% why)
    invisible(NULL)
  }
  # Downloads cannot answer a click with a message, so they are off until there
  # is something to download.
  observe({
    off <- function(ids, cond) session$sendCustomMessage("set_disabled", list(ids = as.list(ids), disabled = !isTRUE(cond)))
    debate_ok <- length(rv$history) > 0 && !isTRUE(rv$running)
    off(c("dl_debate_pdf", "dl_txt", "dl_md", "dl_json", "dl_csv"), debate_ok)
    off("dl_formatted", nzchar(rv$formatted_output %||% ""))
    off("dl_consensus_pdf", !is.null(rv$consensus))
    off("dl_plan_pdf", !is.null(rv$plan))
    off(c("dl_graphml", "dl_kg_csv"), NROW(rv$kg$nodes) > 0)
    off(c("dl_kg_amap_pdf", "dl_kg_amap_html"), amap_kg_present(rv$kg))
    off(c("inv_pdf", "inv_md", "inv_csv"), inv_present(rv$inv) && length(rv$inv$ideas) > 0)
    off("cae_csv", cae_present(rv$cae))
    off(c("rca_csv", "rca_pdf"), length(rv$rca$effects %||% list()) > 0)
    off("tf_report_dl", !is.null(tryCatch(tf_report(), error = function(e) NULL)))
    off("wb_report_dl", !is.null(tryCatch(wb_report(), error = function(e) NULL)))
  })
  output$export_gate_box <- renderUI({
    if (isTRUE(rv$running)) return(tags$div(class = "gate-box gate-run", icon("spinner"), " A deliberation is running: the exports are ready when it finishes."))
    if (length(rv$history)) return(NULL)
    tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " Nothing to export yet."),
             tags$p("Run the Planner, build the participants and run the deliberation first."))
  })

  # ---- The step order: Planner -> Participants -> Deliberation -> Consensus ----
  # The deliberation starts only once the Planner has run and the participants
  # are built (the user's rule, 2026-12-26); the consensus only once a
  # deliberation exists and is not running. A banner above each Run button says
  # what is missing; a click before then shows it large and announces it.
  delib_gate <- reactive({
    plan_ok <- !is.null(rv$plan)
    roster_ok <- isTRUE(rv$roster_ready) && length(rv$agents) > 0
    # Participants on screen, but the Planner ran again after they were built
    # (a new plan un-readies them): say so, and let the user keep them (the
    # user's report, 2026-12-27: "Participants are created but deliberation
    # doesn't run").
    stale <- plan_ok && !roster_ok && length(rv$agents) > 0 && isTRUE(rv$roster_stale)
    starter <- !roster_ok && length(rv$agents) > 0 && !stale              # the starter panel shown at start-up never counts
    list(ok = plan_ok && roster_ok, plan = plan_ok, roster = roster_ok, stale = stale,
         missing = c(if (!plan_ok) "Step 1 -- run the Planner (Planner tab, Run Planner)",
                     if (stale) paste0("Step 2 -- the Planner ran again after these ", length(rv$agents), " participants were built, so they may not fit the new plan. ",
                                       "Build them from the new plan (Planner tab, Build participants from plan), or keep them as they are.")
                     else if (!roster_ok) paste0("Step 2 -- build the participants (Planner tab, Build participants from plan; or compose them on the Participants tab)",
                                                 if (starter) paste0(". The ", length(rv$agents), " participants now shown are the starter panel, which does not count") else "")),
         spoken = c(if (!plan_ok) "First run the Planner.",
                    if (stale) "The Planner ran again after the participants were built. Build them from the new plan, or keep them."
                    else if (!roster_ok) (if (plan_ok) "Build the participants from the plan." else "Then build the participants.")))
  })
  gate_box <- function(g, big = FALSE) {
    if (isTRUE(g$ok)) return(tags$div(class = "gate-box gate-ok", icon("circle-check"), " Ready: plan and ", length(rv$agents), " participants are set."))
    tags$div(class = paste("gate-box", if (big) "gate-big"),
             tags$p(class = "gate-title", icon("triangle-exclamation"), " The deliberation cannot start yet."),
             tags$ol(lapply(g$missing, tags$li)),
             # a link, not a button: this box can show in the sidebar and a dialog at once
             if (isTRUE(g$stale)) tags$p(style = "margin:6px 0 0 0;",
               tags$a(href = "#", class = "btn btn-sm btn-outline-primary",
                      onclick = "Shiny.setInputValue('keep_roster', Date.now(), {priority: 'event'}); return false;",
                      icon("users"), paste0(" Keep these ", length(rv$agents), " participants"))))
  }
  observeEvent(input$keep_roster, {
    if (isTRUE(rv$running) || is.null(rv$plan) || !length(rv$agents)) return()
    rv$roster_ready <- TRUE; rv$roster_stale <- FALSE; rv$gate_flash_until <- NULL
    removeModal()
    log_event("INFO", paste0("Kept the ", length(rv$agents), " participants built before the Planner ran again."))
    showNotification(paste0("Kept the ", length(rv$agents), " participants. Click Run Deliberation."), type = "message")
  })
  consensus_gate <- reactive({
    if (isTRUE(rv$running)) list(ok = FALSE, why = "The deliberation is still running. The consensus can be generated when it finishes, or after you stop it.")
    else if (!length(rv$history)) list(ok = FALSE, why = "No deliberation has run yet. Run the Planner, build the participants and run the deliberation first.")
    else list(ok = TRUE, why = "")
  })
  # Nothing above Run until it is clicked too early (the user's choice,
  # 2026-12-26): then the missing steps show, large, for GATE_FLASH_S seconds or
  # until both steps are done. While a deliberation runs, one small line says so.
  GATE_FLASH_S <- 30
  run_gate_ui <- function() {
    if (isTRUE(rv$running)) return(tags$div(class = "gate-box gate-run", icon("spinner"), " Deliberation running -- ", rv$current_speaker %||% "starting", "."))
    g <- delib_gate(); until <- rv$gate_flash_until
    if (isTRUE(g$ok) || is.null(until)) return(NULL)
    left <- as.numeric(difftime(until, Sys.time(), units = "secs"))
    if (left <= 0) return(NULL)
    invalidateLater(ceiling(left * 1000) + 50)                 # gone when the time is up
    gate_box(g, big = TRUE)
  }
  output$run_gate <- renderUI(run_gate_ui())
  output$run_gate2 <- renderUI(run_gate_ui())
  output$consensus_gate_box <- renderUI({
    cg <- consensus_gate(); if (cg$ok) return(NULL)
    tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " The consensus is not available yet."), tags$p(cg$why))
  })
  # Buttons follow the state: Run is off while a deliberation runs (and stays
  # clickable before the steps are done, so the click can say what is missing);
  # Stop only while running; Generate Consensus only after a deliberation.
  observe({
    session$sendCustomMessage("set_disabled", list(ids = list("run_discussion", "run_discussion2"), disabled = isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("stop_discussion", "stop_discussion2"), disabled = !isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("run_consensus"), disabled = !isTRUE(consensus_gate()$ok)))
  })
  handle_run_click <- function(source) {
    if (isTRUE(repl$active)) { showNotification("Replicates are running. Stop them on the Consensus tab (Replicates) first.", type = "warning"); return(invisible()) }
    g <- delib_gate()
    if (!isTRUE(rv$running) && !g$ok) {
      log_event("WARN", paste0("Run deliberation clicked (", source, ") before the steps it needs: ", paste(g$missing, collapse = "; "), " -- not started."))
      showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"), gate_box(g, big = TRUE)))
      rv$gate_flash_until <- Sys.time() + GATE_FLASH_S
      announce(paste("The deliberation cannot start yet.", paste(g$spoken, collapse = " ")))
      return(invisible())
    }
    start_run(source)                     # (an empty roster cannot pass the gate above)
  }
  observeEvent(input$run_discussion,  handle_run_click("Debate Setup"), ignoreInit = TRUE)
  observeEvent(input$run_discussion2, handle_run_click("Live Debate"),  ignoreInit = TRUE)

