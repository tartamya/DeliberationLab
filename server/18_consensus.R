# server/18_consensus.R -- Generate Consensus: the synthesis and its views.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # CONSENSUS
  # =========================================================================
  observeEvent(input$run_consensus, {
    cg <- consensus_gate()
    if (!cg$ok) {
      log_event("WARN", paste0("Generate Consensus clicked: ", cg$why))
      showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"),
                            tags$div(class = "gate-box gate-big", tags$p(tags$b("The consensus is not available yet.")), tags$p(cg$why))))
      announce(paste("The consensus is not available yet.", cg$why))
      return()
    }
    generate_consensus()
  })
  # The synthesis itself: used by Generate Consensus and by the replicate runs (R/replicates.R).
  # TRUE when a consensus was produced.
  generate_consensus <- function() {
    res_ctx <- resolution_context_for(rv$prob, input$topic, input$problem_details, cfg)
    # Compression (R/tme_compress.R): a transcript too long for the consensus has
    # its older turns summarised -- each checked in code, the original kept where
    # a summary would lose anything -- and the verdict may ask for originals.
    cp <- tryCatch(tme_compress_plan(cfg, rv$history), error = function(e) list(needed = FALSE))
    if (isTRUE(cp$needed)) {
      hist <- rv$history
      who <- list(provider = input$meta_provider, key = meta_key(), model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider))
      todo <- Filter(function(i) is.null(hist[[i]]$summary_ok), cp$turns)      # a later consensus does not summarise again
      if (length(todo)) withProgress(message = "Summarising earlier turns for the consensus...", value = 0, {
        for (i in todo) {
          s <- tryCatch(tme_summarise_turn(cfg, hist[[i]], who), error = function(e) list(ok = FALSE, problems = conditionMessage(e), usage = list()))
          for (u in s$usage) log_usage("compression", u$provider %||% input$meta_provider, u$model, u$usage, u$cached,
                                       agent = hist[[i]]$agent, round = hist[[i]]$round)
          hist[[i]]$summary_ok <- isTRUE(s$ok); hist[[i]]$summary_text <- s$text %||% ""; hist[[i]]$summary <- s$summary
          if (!isTRUE(s$ok)) log_event("INFO", paste0("Compression: round ", hist[[i]]$round, " ", hist[[i]]$agent,
                                                      " kept in full (", paste(s$problems, collapse = "; "), ")."))
          incProgress(1 / length(todo))
        }
      })
      rv$history <- hist
      n_ok <- sum(vapply(hist[cp$turns], function(h) isTRUE(h$summary_ok), NA))
      log_event("INFO", sprintf("Compression: the transcript (about %s tokens) is over the consensus's %s; %d of %d earlier turns are given as checked summaries, the rest in full.",
                                tme_fmt_tokens(cp$tokens), tme_fmt_tokens(cp$budget), n_ok, length(cp$turns)))
    }
    con_tx <- if (isTRUE(cp$needed)) tme_consensus_transcript(rv$history) else export_txt(rv$history)
    con_k <- tme_compress_settings(cfg)$max_originals
    con_note <- if (isTRUE(cp$needed)) tme_originals_note(rv$history, con_k) else ""
    withProgress(message = "Synthesizing consensus...", value = 0.5, {
      res <- consensus_engine(cfg, input$topic, con_tx, input$meta_provider, meta_key(),
                              objective = input$objective %||% "",   # what the debate was for: what the verdict puts first
                              use_cache = input$use_cache,
                              fallbacks = meta_fallbacks(input$meta_provider),
                              model = meta_model(),
                              critical_rules = if (!identical(input$apply_rules_consensus, FALSE)) input$critical_rules else NULL,
                              synthesiser = identical(rv$plan$panel %||% "", "five_role"),
                              # Lets the verdict detect and PRODUCE a concrete deliverable
                              # when the user asked for one (shown in its own box + the PDF).
                              problem_details = input$problem_details,
                              # The transcript alone hides the argument structure the
                              # moderator already extracted; hand the graph over as a
                              # claim ledger so the verdict can cite what survived.
                              extra_context = paste(Filter(nzchar, c(
                                narrative_fragment() %||% "",
                                kg_structure_text(rv$kg))), collapse = "\n\n"),
                              # Claim adjudication (CAE step 4): finished statuses are binding.
                              cae = if (cae_for_synthesis(rv$cae)) rv$cae else NULL,
                              # The Problem tab's criteria and required outputs (phase 3), if this debate came from there.
                              resolution = res_ctx, originals_note = con_note)
      # Originals on demand: the verdict named summarised turns it needs in full.
      want <- if (isTRUE(res$ok) && nzchar(con_note)) intersect(as.character(unlist(res$data$need_originals %||% list())),
                                                                vapply(seq_along(rv$history), function(i) if (isTRUE(rv$history[[i]]$summary_ok)) tme_turn_id(i) else "", "")) else character(0)
      if (length(want)) {
        want <- utils::head(want, con_k)
        log_usage("consensus", res$provider %||% input$meta_provider, res$model, res$usage, res$cached)
        log_event("INFO", paste0("Consensus asked for ", paste(want, collapse = ", "), " in full -- sent again with them."))
        res2 <- consensus_engine(cfg, input$topic, tme_consensus_transcript(rv$history, originals = want), input$meta_provider, meta_key(),
                                 objective = input$objective %||% "", use_cache = input$use_cache, fallbacks = meta_fallbacks(input$meta_provider),
                                 model = meta_model(),
                                 critical_rules = if (!identical(input$apply_rules_consensus, FALSE)) input$critical_rules else NULL,
                                 synthesiser = identical(rv$plan$panel %||% "", "five_role"), problem_details = input$problem_details,
                                 extra_context = paste(Filter(nzchar, c(narrative_fragment() %||% "", kg_structure_text(rv$kg))), collapse = "\n\n"),
                                 cae = if (cae_for_synthesis(rv$cae)) rv$cae else NULL, resolution = res_ctx, originals_note = "")
        if (isTRUE(res2$ok)) res <- res2
        else { log_usage("consensus", res2$provider %||% input$meta_provider, res2$model, res2$usage, res2$cached)
               log_event("WARN", "The second consensus (with the originals) failed; the first is kept.") }
      }
    })
    if (isTRUE(res$ok)) res$data$need_originals <- NULL
    qnote <- if (exists("tme_quality_note", mode = "function")) tme_quality_note(res$quality, "The consensus") else ""
    if (nzchar(qnote)) log_event("WARN", qnote)
    if (!isTRUE(res$ok)) {
      log_event("ERROR", paste("Consensus failed:", res$error))
      showNotification(paste("Consensus failed:", res$error), type = "error")
      announce("Consensus failed.")
    } else {
      announce("Consensus ready.")
      con <- res$data
      if (cae_for_synthesis(rv$cae)) {
        con$claim_audit <- cae_synthesis_audit(rv$cae, con)
        if (length(con$claim_audit$premature)) {
          msg <- paste0("The consensus presents as established claim(s) not adjudicated Supported: ",
                        paste(con$claim_audit$premature, collapse = ", "), ".")
          log_event("WARN", msg); showNotification(msg, type = "warning", duration = 10)
        }
      }
      # How far the question was resolved, checked against the Problem tab (R/resolution_check.R).
      con$resolution_audit <- resolution_audit(con, res_ctx, con$claim_audit)
      rw <- resolution_warnings(con$resolution_audit)
      log_event(if (length(rw)) "WARN" else "INFO", paste0("Resolution: ", con$resolution_audit$label, ".", if (length(rw)) paste0(" ", paste(rw, collapse = " ")) else ""))
      if (length(rw)) showNotification(paste0("Resolution check: ", length(rw), " point(s) to review on the Consensus tab."), type = "warning", duration = 10)
      rv$consensus <- con
    }
    if (isTRUE(res$ok) && !is.null(res$provider) && !identical(res$provider, input$meta_provider))
      log_event("WARN", paste0("Consensus failed over from '", input$meta_provider, "' to '",
                               res$provider, "'.", failover_reason(res)))
    cnote <- if (length(res$recovery$kind) && exists("tme_recovery_note", mode = "function")) tme_recovery_note(res$recovery) else ""
    if (nzchar(cnote)) log_event(attr(cnote, "level") %||% "INFO", paste0("Consensus: ", cnote))
    log_usage("consensus", res$provider %||% input$meta_provider, res$model, res$usage, res$cached)
    isTRUE(res$ok)
  }

