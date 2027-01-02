# server/22_invention.R -- the Invention tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Invention (R/invention_engine.R) ------------------------------------------
  # One invention job at a time; its status line shows beside the button that
  # started it -- the brief (and custom-kind) drafting in card 1, runs in card 3,
  # manual combinations in card 4 -- not always in card 3, out of sight.
  inv_status_place <- function() {
    lab <- jobs$list[["inv"]]$label %||% ""
    if (lab %in% c("Brief drafting", "Profile drafting")) "brief" else if (identical(lab, "Manual combination")) "comb" else "run"
  }
  output$inv_job_status   <- renderUI(if (identical(inv_status_place(), "run"))   job_status_ui("inv", "Invention"))
  output$inv_brief_status <- renderUI(if (identical(inv_status_place(), "brief")) job_status_ui("inv", "Invention"))
  output$inv_comb_status  <- renderUI(if (identical(inv_status_place(), "comb"))  job_status_ui("inv", "Invention"))
  observeEvent(input$cancel_job_inv, {
    lab <- isolate(jobs$list[["inv"]])$label %||% "Invention run"
    job_cancel("inv"); showNotification(paste(lab, "stopped."), type = "message") })
  inv_keyed <- reactive(setdiff(keyed_now(), c("perplexity", "local", "gpt4all")))
  observe({
    ids <- inv_keyed(); pc <- provider_choices(cfg); ch <- pc[pc %in% ids]
    cur <- isolate(input$inv_provider); meta <- isolate(input$meta_provider)
    sel <- if (!is.null(cur) && cur %in% ids) cur else if (!is.null(meta) && meta %in% ids) meta else unname(ch[1])
    updateSelectInput(session, "inv_provider", choices = ch, selected = sel)
    curp <- isolate(input$inv_providers)
    updateCheckboxGroupInput(session, "inv_providers", choices = ch, inline = TRUE,
                             # first visit: the cheaper providers first (seat calls are many)
                             selected = if (length(curp)) intersect(curp, ids) else
                               head(c(intersect(c("deepseek", "mistral", "grok", "celeris"), ids), setdiff(unname(ch), c("deepseek", "mistral", "grok", "celeris"))), 3))
  })
  model_picker("inv_provider", "inv_model")                # a fast model preselected; thinking models marked
  # Literature lookups switched off in Settings -> this tab starts unticked too.
  observeEvent(input$cae_check_sources, if (identical(input$cae_check_sources, FALSE)) updateCheckboxInput(session, "inv_online", value = FALSE))
  inv_judge <- function() {
    p <- input$inv_provider %||% ""
    if (!nzchar(p)) return(NULL)
    m <- input$inv_model %||% ""; if (!m %in% provider_models(cfg, p)$models) m <- ""
    list(provider = p, model = if (nzchar(m)) m else NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
  }
  inv_judge_bg <- function(j) { sec <- bg_keys(j$key, j$fallbacks); j$key <- sec$api_key; j$fallbacks <- sec$fallbacks
                                list(judge = j, secrets = sec$secrets) }
  inv_cur_profile <- reactive({
    t <- input$inv_type %||% ""
    if (identical(t, ".custom")) rv$inv_custom else inv_profile(cfg, t)
  })
  # The record for the chosen kind -- a fresh one when the kind changed.
  inv_ensure <- function() {
    p <- inv_cur_profile(); if (is.null(p)) return(NULL)
    if (!inv_present(rv$inv) || !identical(rv$inv$type, p$name)) {
      if (job_running("inv")) job_cancel("inv")
      rv$inv <- inv_new(p$name, p); rv$inv_token <- rv$inv_token + 1
    }
    rv$inv
  }
  # A finished invention job: stale or failed results are dropped; usage logged.
  inv_job_result <- function(js, token, n_usage, n_notes, label) {
    if (!identical(token, rv$inv_token)) { log_event("INFO", paste(label, "result discarded: the invention run changed.")); return(NULL) }
    if (identical(js$state, "cancelled")) return(NULL)
    if (!identical(js$state, "done")) {
      log_event("ERROR", paste0(label, " failed: ", js$error))
      showNotification(paste0(label, " failed: ", js$error), type = "error", duration = 10); return(NULL)
    }
    res <- js$result
    record_job_usage("inv", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
    for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Invention: ", n))
    res
  }
  output$inv_type_info <- renderUI({
    p <- inv_cur_profile()
    if (is.null(p)) return(if (identical(input$inv_type, ".custom")) helpText("Describe the kind of invention, then draft a profile.") else NULL)
    div(class = "small text-muted", style = "margin-bottom:8px;", p$description,
        if (nzchar(p$prior_art_note)) div(style = "color:#B26A00;", "Prior art: ", p$prior_art_note))
  })
  # Custom kinds: the AI drafts a profile; the user may save it to the library.
  observeEvent(input$inv_custom_draft, {
    d <- trimws(input$inv_custom_desc %||% "")
    if (!nzchar(d)) { showNotification("Describe the kind of invention first.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    jb <- inv_judge_bg(j)
    job_start("inv", "inv_job_profile", list(cfg = cfg, judge = jb$judge, description = d, language = input$language %||% ""),
              jb$secrets, label = "Profile drafting", on_done = function(js) {
      if (!identical(js$state, "done")) {
        if (identical(js$state, "failed")) showNotification(paste("Profile drafting failed:", js$error), type = "error")
        return(invisible())
      }
      res <- js$result
      record_job_usage("inv", res$usage)
      if (!isTRUE(res$ok)) { showNotification(paste("Profile drafting failed:", res$error), type = "error"); return(invisible()) }
      rv$inv_custom <- res$profile; rv$inv_brief_rev <- rv$inv_brief_rev + 1
      if (length(res$problems)) showNotification(paste("Profile adjusted:", paste(res$problems, collapse = "; ")), type = "message")
    })
  })
  output$inv_custom_view <- renderUI({
    p <- rv$inv_custom; if (is.null(p)) return(NULL)
    div(class = "small", style = "margin:6px 0;", tags$b(p$name), ": ", p$description,
        tags$ul(lapply(p$brief_fields, function(f) tags$li(f$label))),
        "Every idea gives: ", p$idea_extra$label, ". Seats: ", paste(inv_seat_labels(p, vapply(p$seats, `[[`, "", "seat")), collapse = ", "), ".",
        div(actionButton("inv_custom_save", "Save this kind to the library", class = "btn-sm")))
  })
  observeEvent(input$inv_custom_save, {
    p <- rv$inv_custom; req(p)
    if (p$name %in% inv_type_names(cfg)) p$name <- paste0(p$name, " (custom)")   # never replaces a kind already there
    res <- tryCatch(inv_save_profile(CONFIG_DIR, p), error = function(e) e)
    if (inherits(res, "error")) { showNotification(paste("Could not save:", conditionMessage(res)), type = "error"); return() }
    cfg$invention_types <<- c(Filter(function(t) !identical(t$name, p$name), inv_types(cfg)), list(p))
    rv$inv_custom <- p
    updateSelectInput(session, "inv_type", choices = c(stats::setNames(inv_type_names(cfg), inv_type_names(cfg)), "Custom (describe it)" = ".custom"),
                      selected = p$name)
    showNotification(paste0("Saved '", p$name, "' to config/invention_types.json."), type = "message")
  })
  observeEvent(input$inv_docs, {
    f <- input$inv_docs; req(f)
    add <- list()
    for (i in seq_len(nrow(f))) {
      d <- read_document_text(f$datapath[i], f$name[i])
      if (!isTRUE(d$ok)) { showNotification(paste0("Could not read ", f$name[i], ": ", d$error), type = "error"); next }
      add[[length(add) + 1]] <- list(name = f$name[i], text = d$text)
    }
    rv$inv_docs <- c(rv$inv_docs, add)
  })
  output$inv_docs_info <- renderUI({
    d <- rv$inv_docs; if (!length(d)) return(NULL)
    div(class = "small text-muted", style = "margin:-8px 0 8px 0;",
        paste(vapply(d, function(x) sprintf("%s (%s characters)", x$name, format(nchar(x$text), big.mark = ",")), ""), collapse = "; "),
        " ", actionLink("inv_docs_clear", "clear"))
  })
  observeEvent(input$inv_docs_clear, rv$inv_docs <- list())
  observeEvent(input$inv_brief_btn, {
    p <- inv_cur_profile()
    if (is.null(p)) { return(step_block("Choose a kind of invention first.", c("Invention tab: choose a kind, or draft a custom profile."))) }
    if (!nzchar(trimws(input$inv_problem %||% "")) && !length(rv$inv_docs)) {
      return(step_block("Write the problem or attach a document first.", c("Invention tab: describe the problem, or attach a document."))) }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    inv <- inv_ensure(); jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage); n_notes <- length(inv$notes)
    problem_typed <- input$inv_problem %||% ""
    prev_framed <- inv$brief$framed
    job_start("inv", "inv_job_brief", list(inv = inv, cfg = cfg, judge = jb$judge, problem = problem_typed,
                                           docs = rv$inv_docs, language = input$language %||% ""),
              jb$secrets, label = "Brief drafting", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, n_notes, "Brief drafting"); if (is.null(res)) return(invisible())
      # Redrafted with the framed statement still in the box: it is still the
      # framed problem (edits to it are detected later by comparing the text).
      if (!is.null(res$brief) && is.null(res$brief$framed) && !is.null(prev_framed) &&
          identical(trimws(problem_typed), trimws(prev_framed$statement))) res$brief$framed <- prev_framed
      rv$inv <- res; rv$inv_brief_rev <- rv$inv_brief_rev + 1
      if (is.null(res$brief)) showNotification("The brief could not be drafted (see the log); fill it in by hand.", type = "error")
      # A problem framed from the documents goes into the problem box -- unless the
      # user typed one meanwhile -- where they read it and may edit it.
      fr <- res$brief$framed
      if (!is.null(fr) && !nzchar(trimws(isolate(input$inv_problem) %||% ""))) {
        updateTextAreaInput(session, "inv_problem", value = fr$statement)
        showNotification(paste0("The problem was framed from your documents and put in 'The problem' (card 1). Read it and edit it if needed",
                                if (length(fr$other_problems)) sprintf("; the documents raise %d other problem%s, listed in card 2.",
                                                                        length(fr$other_problems), if (length(fr$other_problems) > 1) "s" else "") else ".")
                         , type = "message", duration = 12)
      } else if (!is.null(res$brief) && is.null(fr) && !nzchar(trimws(problem_typed)))
        showNotification("No problem statement could be framed from the documents; write the problem yourself.", type = "warning")
    })
  })
  # The brief editor is redrawn only when the brief itself is replaced, so
  # unsaved typing survives other changes to the run (votes, shortlist).
  output$inv_brief_ui <- renderUI({
    rv$inv_brief_rev
    p <- inv_cur_profile(); if (is.null(p)) return(helpText("Choose a kind of invention first."))
    inv <- isolate(rv$inv)
    b <- if (inv_present(inv) && identical(inv$type, p$name)) inv$brief else NULL
    opps <- Filter(function(o) !identical(o$source, "user"), b$opportunities %||% list())
    tagList(
      if (!is.null(b$drafted_by)) p(class = "small text-muted", "Drafted by ", b$drafted_by, ". Edit anything: the seats see exactly this."),
      if (!is.null(b$framed)) { fr <- b$framed
        div(class = "small", style = "background:#EEF4FA;border-left:4px solid #2C5F8A;border-radius:4px;padding:8px 10px;margin-bottom:10px;",
          tags$b("Problem framed from your documents"), " -- it is in 'The problem' in card 1; edit it there.",
          if (length(fr$quotes)) tags$ul(style = "margin:4px 0;", lapply(fr$quotes, function(q) tags$li(tags$em(paste0("\"", q$text, "\"")),
            span(class = if (isTRUE(q$found)) "text-muted" else "text-danger",
                 if (isTRUE(q$found)) " [found in the documents]" else " [NOT found in the documents]")))),
          if (length(fr$other_problems)) div(style = "margin-top:4px;", tags$b("The documents also raise:"),
            tags$ul(style = "margin:4px 0;", lapply(seq_along(fr$other_problems), function(k) tags$li(fr$other_problems[k], " ",
              tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('inv_use_alt', %d, {priority: 'event'}); return false;", k),
                     "use this instead")))),
            span(class = "text-muted", "Choosing one puts it in 'The problem'; then click Draft the brief again so the brief fits it.")))
      },
      lapply(p$brief_fields, function(f) textAreaInput(paste0("inv_bf_", f$name), f$label, value = b$fields[[f$name]] %||% "",
                                                       rows = 2, width = "100%", placeholder = f$hint)),
      if (length(opps)) checkboxGroupInput("inv_opps", "Needs, trade-offs and limits to attack (untick to drop)", width = "100%",
        choiceNames = lapply(opps, function(o) tagList(tags$b(o$id), " ", tolower(gsub("_", " ", o$kind)), ": ", o$text,
          if (nzchar(o$quote)) span(class = "text-muted", if (isTRUE(o$quote_found)) " [quote found in the document]"
                                    else if (isFALSE(o$quote_found)) " [quote not located in the extracted text -- check it by hand]" else ""))),
        choiceValues = vapply(opps, `[[`, "", "id"), selected = vapply(Filter(function(o) isTRUE(o$include), opps), `[[`, "", "id")),
      textAreaInput("inv_opps_extra", "Add needs or trade-offs (one per line; a trade-off as 'improve this / without worsening that')",
                    value = b$extra %||% "", rows = 2, width = "100%"))
  })
  # Another problem the documents raise, chosen in place of the framed one.
  observeEvent(input$inv_use_alt, {
    alt <- rv$inv$brief$framed$other_problems %||% character(0); k <- as.integer(input$inv_use_alt)
    if (is.na(k) || k < 1 || k > length(alt)) return()
    updateTextAreaInput(session, "inv_problem", value = alt[k])
    showNotification("Problem replaced in card 1. Click Draft the brief again so the brief fits it.", type = "message", duration = 10)
  })
  # The brief as edited on screen, written into the record.
  inv_brief_inputs <- function(inv) {
    p <- inv$profile
    fields <- stats::setNames(lapply(p$brief_fields, function(f) input[[paste0("inv_bf_", f$name)]] %||% ""),
                              vapply(p$brief_fields, `[[`, "", "name"))
    has_opps <- length(Filter(function(o) !identical(o$source, "user"), inv$brief$opportunities %||% list())) > 0
    inv <- inv_set_brief(inv, fields, include = if (has_opps) input$inv_opps %||% character(0) else NULL, extra = input$inv_opps_extra %||% "")
    inv$brief$problem <- input$inv_problem %||% ""
    inv
  }
  inv_n <- function(x, lo, hi, def) { v <- suppressWarnings(as.integer(x %||% def)); if (is.na(v)) def else max(lo, min(hi, v)) }
  inv_seats_now <- function() {
    p <- inv_cur_profile(); provs <- intersect(input$inv_providers %||% character(0), inv_keyed())
    if (is.null(p) || !length(provs)) return(list())
    inv_seat_plan(p, provs, perm = rv$inv_perm)
  }
  # Shuffle: the ticked providers dealt to different seats, each keeping its
  # number of seats (inv_shuffle_perm). It applies to the next run; the run
  # record keeps the seats as run. Reset with the link, or by changing the kind.
  observeEvent(input$inv_shuffle, {
    p <- inv_cur_profile(); provs <- intersect(input$inv_providers %||% character(0), inv_keyed())
    if (is.null(p)) { showNotification("Choose a kind of invention first.", type = "warning"); return() }
    perm <- inv_shuffle_perm(length(p$seats), provs, rv$inv_perm)
    if (is.null(perm)) { showNotification("Tick at least two providers for the seats to shuffle them.", type = "warning"); return() }
    rv$inv_perm <- perm
  })
  observeEvent(input$inv_shuffle_reset, rv$inv_perm <- NULL)
  observeEvent(input$inv_type, rv$inv_perm <- NULL, ignoreInit = TRUE)
  output$inv_seats_view <- renderUI({
    sp <- inv_seats_now(); if (!length(sp)) return(helpText("Choose at least one provider for the seats."))
    # Round 2 runs each seat on another seat's provider (inv_swap_providers), so it is
    # shown here before the run, not discovered in the report afterwards.
    r2 <- if (inv_n(input$inv_n2, 0, 3, 2) > 0) inv_swap_providers(sp) else sp
    div(class = "small text-muted", "Seats: ", paste(vapply(seq_along(sp), function(k) { s <- sp[[k]]
        sprintf("%s on %s%s (%s)", s$label, s$provider,
                if (!identical(r2[[k]]$provider, s$provider)) paste0(", round 2 on ", r2[[k]]$provider) else "",
                paste(inv_method_text(vapply(s$methods, function(m) INV_METHODS[[m]]$label, "")), collapse = ", ")) }, ""), collapse = "; "), ".",
        if (!is.null(rv$inv_perm) && length(unique(vapply(sp, `[[`, "", "provider"))) > 1) span(" Providers shuffled; ", actionLink("inv_shuffle_reset", "back to the default order"), "."))
  })
  output$inv_estimate <- renderUI({
    sp <- inv_seats_now(); j <- input$inv_provider %||% ""
    if (!length(sp) || !nzchar(j)) return(NULL)
    e <- inv_estimate(cfg, sp, list(provider = j, model = if (nzchar(input$inv_model %||% "")) input$inv_model else NULL),
                      inv_n(input$inv_n1, 1, 5, 3), inv_n(input$inv_n2, 0, 3, 2), isTRUE(input$inv_online),
                      arxiv = isTRUE(inv_cur_profile()$arxiv) && isTRUE(input$src_arxiv),
                      fit = prob_linked_invention(rv$prob, input$inv_problem) && !is.null(prob_fit_context(rv$prob)),
                      shortlist_n = inv_n(input$inv_short, 2, 12, 6))
    span(class = "small text-muted", sprintf(" About %d AI calls for ~%d ideas, $%.2f-$%.2f, roughly %d min. Runs in the background.",
                                             e$calls, e$ideas, e$low, e$high, max(1, e$minutes)))
  })
  # A new run replaces every idea -- manual combinations too -- so ask first.
  observeEvent(input$inv_run, {
    nm <- if (inv_present(rv$inv)) length(inv_manual(rv$inv)) else 0L
    if (nm > 0 && !job_running("inv")) {
      showModal(modalDialog(title = "Replace the ideas?",
        sprintf("A new run replaces all the ideas of this run, including your %d manual combination%s. Download the report first if you want to keep %s.",
                nm, if (nm > 1) "s" else "", if (nm > 1) "them" else "it"),
        footer = tagList(modalButton(label = "Cancel"), actionButton("inv_run_confirm", "Run anyway", class = "btn-danger"))))
      return()
    }
    inv_start_run()
  })
  observeEvent(input$inv_run_confirm, { removeModal(); inv_start_run() })
  inv_start_run <- function() {
    p <- inv_cur_profile()
    if (is.null(p)) { return(step_block("Choose a kind of invention first.", c("Invention tab: choose a kind, or draft a custom profile."))) }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    sp <- inv_seats_now(); if (!length(sp)) { showNotification("Choose at least one provider for the seats.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    inv <- inv_brief_inputs(inv_ensure())
    if (!inv_brief_ready(inv)) { return(step_block("Write the problem or fill in the brief first.", c("Invention tab: describe the problem, then Draft the brief."))) }
    # Checked against the Problem tab's definition (criteria, constraints, scope)
    # when the problem was copied from there and has not changed since.
    linked <- prob_linked_invention(rv$prob, input$inv_problem)
    inv$problem_fit_context <- if (linked) prob_fit_context(rv$prob) else NULL
    if (!linked && prob_analysed(rv$prob) && !is.null(rv$prob$used$invention))
      log_event("INFO", "Invention: the problem differs from the Problem tab's definition now, so the ideas will not be checked against it (copy it again to check them).")
    rv$inv <- inv
    # Keys: one marker per provider, resolved in the job from its environment -- never written to disk.
    secrets <- character(0)
    for (pr in unique(vapply(sp, `[[`, "", "provider"))) secrets[[paste0("seat_", pr)]] <- resolve_api_key(cfg, pr, rv$ui_keys)
    sp <- lapply(sp, function(s) { s$key <- bg_secret(paste0("seat_", s$provider)); s })
    jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage)
    args <- list(inv = inv, cfg = cfg, seats = sp, judge = jb$judge, n1 = inv_n(input$inv_n1, 1, 5, 3), n2 = inv_n(input$inv_n2, 0, 3, 2),
                 shortlist_n = inv_n(input$inv_short, 2, 12, 6), online = isTRUE(input$inv_online),
                 mailto = trimws(input$cae_crossref_email %||% ""), language = input$language %||% "")
    job_start("inv", "inv_job_phase1", args, c(secrets, jb$secrets), label = "Invention run", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, 0L, "Invention run"); if (is.null(res)) return(invisible())
      rv$inv <- res
      a <- inv_active(res)
      showNotification(sprintf("%d ideas, %d after merging duplicates; %d shortlisted.", length(res$ideas), length(a),
                               sum(vapply(a, function(i) isTRUE(i$shortlisted), logical(1)))), type = "message", duration = 8)
    })
  }
  output$inv_summary <- renderUI({
    inv <- rv$inv
    if (!inv_present(inv) || !length(inv$ideas)) return(helpText("No ideas yet."))
    a <- inv_active(inv)
    v <- table(factor(vapply(a, function(i) i$prior_art$verdict %||% "UNKNOWN", ""), levels = INV_VERDICTS))
    tagList(
      p(tags$b(inv$type), sprintf(": %d ideas generated, %d after merging duplicates; %d shortlisted%s. Cost about $%.3f.",
                                  length(inv$ideas), length(a), sum(vapply(a, function(i) isTRUE(i$shortlisted), logical(1))),
                                  { nm <- length(inv_manual(inv)); if (nm) sprintf("; %d manual combination%s (unranked)", nm, if (nm > 1) "s" else "") else "" },
                                  inv_cost(inv, cfg$pricing))),
      p(class = "small text-muted", "Prior art: ", paste(sprintf("%s %d", .inv_verdict_text[names(v)], v)[v > 0], collapse = "; "), ". ",
        inv$profile$prior_art_note),
      if (length(inv$notes)) p(class = "small", style = "color:#B26A00;", paste(inv$notes, collapse = " ")))
  })
  inv_df <- reactive({
    inv <- rv$inv; if (!inv_present(inv) || !length(inv$ideas)) return(NULL)
    d <- inv_ideas_df(inv); d[order(is.na(d$rank), d$rank, d$id), , drop = FALSE]
  })
  output$inv_table <- renderDT({
    d <- inv_df(); req(d)
    show <- data.frame(Id = d$id, Rank = ifelse(d$manual, NA_integer_, as.integer(d$rank)), Shortlist = ifelse(d$shortlisted, ifelse(d$manual, "yes (your combination)", "yes"), ifelse(d$manual, "your combination", "")), Idea = d$title, Seats = d$seats,
                       Method = inv_method_text(d$method), `Prior art` = tolower(gsub("_", " ", d$prior_art)),
                       `Judge knows it` = tolower(gsub("_", " ", sub("NOT_KNOWN_TO_JUDGE", "", d$known))),
                       Votes = ifelse(d$manual, NA_integer_, as.integer(d$votes)),
                       `Problem fit` = ifelse(nzchar(d$problem_fit), d$problem_fit, ifelse(d$shortlisted, "not checked", "")),
                       `Merged into` = d$merged_into, check.names = FALSE)
    datatable(show, selection = "multiple", rownames = FALSE, options = list(pageLength = 15, dom = "tip"))
  })
  # Several rows can be selected (to combine them); the detail shows the last one clicked.
  inv_selected_all <- function() { d <- inv_df(); s <- input$inv_table_rows_selected
    if (is.null(d) || !length(s)) character(0) else d$id[s[s >= 1 & s <= nrow(d)]] }
  inv_selected <- function() { ids <- inv_selected_all(); if (length(ids)) ids[length(ids)] else NULL }
  output$inv_detail <- renderUI({
    id <- inv_selected(); if (is.null(id)) return(NULL)
    inv <- rv$inv; i <- inv$ideas[[id]]; pr <- inv$profile; pa <- i$prior_art %||% list()
    div(class = "small", style = "margin-top:8px;border-top:1px solid #ddd;padding-top:6px;",
      h6(i$idea_id, ": ", i$title), p(i$summary),
      p(tags$b("How it works: "), i$mechanism),
      if (nzchar(i$extra)) p(tags$b(pr$idea_extra$label, ": "), i$extra),
      if (nzchar(i$novel_element)) p(tags$b("Claimed new element: "), i$novel_element),
      { mn <- inv_method_notes(i); lapply(names(mn), function(k) p(tags$b(k, ": "), mn[[k]])) },
      if (length(i$addresses)) p(tags$b("Addresses: "), paste(i$addresses, collapse = ", ")),
      p(class = "text-muted", sprintf("From %s; %s%s%s. %s / %s.", paste(inv_seat_labels(pr, i$seats), collapse = ", "),
        if (isTRUE(i$manual)) paste0("manual combination of the ideas you chose", if (nzchar(i$direction %||% "")) paste0(" (direction: \"", i$direction, "\")") else "")
        else sprintf("%s; round %d", inv_method_text(i$method), i$round), if (length(i$parents)) paste0("; builds on ", paste(i$parents, collapse = ", "),
                                                                                    if (isTRUE(i$assigned_pair)) " (its assigned pair)" else "") else "",
        if (length(i$merged_from)) paste0("; merged with ", paste(i$merged_from, collapse = ", ")) else "", i$provider, i$model)),
      if (!is.null(i$merged_into)) p(class = "text-muted", "Merged into ", i$merged_into, "."),
      if (isTRUE(i$manual) && is.null(i$merged_into)) p(style = "color:#B26A00;", "Added after the vote, so not voted on and unranked. Shortlist it yourself if you want it in the report's shortlist."),
      if (!is.null(i$note)) p(class = "text-muted", i$note),
      p(tags$b("Prior art: "), .inv_verdict_text[[pa$verdict %||% "UNKNOWN"]],
        if (nzchar(pa$difference %||% "")) paste0(". Difference: ", pa$difference) else "",
        if (length(pa$queries)) span(class = "text-muted", " Searched: ", paste(sprintf("\"%s\"", pa$queries), collapse = ", "),
                                     if (length(pa$searched)) paste0(" in ", paste(pa$searched, collapse = ", ")) else "", ".")),
      if (!is.null(pa$known) && !identical(pa$known$status, "NOT_KNOWN_TO_JUDGE"))
        p(style = "color:#B26A00;", tags$b("The judge knows this as ", tolower(gsub("_", " ", pa$known$status)), ": "), pa$known$approach,
          if (nzchar(pa$known$note)) paste0(" -- ", pa$known$note) else "", span(class = "text-muted", " (the model's own knowledge; not verified)")),
      if (length(pa$closest)) tags$ul(lapply(pa$closest, function(cl) tags$li(
        tags$em(tolower(gsub("_", " ", cl$relation))), ": ", cl$title,
        sprintf(" (%s%s) ", if (is.na(cl$year)) "n.d." else cl$year, if (nzchar(cl$venue)) paste0(", ", cl$venue) else ""),
        if (nzchar(cl$doi)) tags$a(paste0("doi:", cl$doi), href = paste0("https://doi.org/", cl$doi), target = "_blank"),
        if (nzchar(cl$shared)) div(class = "text-muted", "Shared: ", cl$shared),
        if (nzchar(cl$difference)) div(class = "text-muted", "Difference: ", cl$difference),
        if (nzchar(cl$quote)) div(style = "font-style:italic;", paste0("\"", cl$quote, "\"")),
        if (!is.null(cl$note)) div(class = "text-muted", cl$note)))),
      if (nzchar(pa$note %||% "")) p(class = "text-muted", pa$note),
      if (length(i$votes)) p(tags$b(sprintf("Votes (%s points): ", i$vote_points %||% 0)),
        paste(vapply(i$votes, function(v) sprintf("%s (%d): %s", v$seat_label, as.integer(v$points), v$reason), ""), collapse = " | ")),
      # against the Problem tab's definition (when the run was linked to it)
      { fl <- inv_fit_lines(i$problem_fit)
        if (length(fl)) div(style = if (identical(i$problem_fit$verdict, "conflicts")) "color:#9b1c1c;" else NULL,
                            p(tags$b("Problem definition: "), INV_FIT_TEXT[[i$problem_fit$verdict]],
                              if (nzchar(i$problem_fit$summary %||% "")) paste0(" -- ", i$problem_fit$summary) else ""),
                            tags$ul(lapply(sub("^  - ", "", fl[-1]), tags$li))) })
  })
  # Every selected idea flips; merged ones are skipped.
  observeEvent(input$inv_toggle, {
    ids <- inv_selected_all()
    if (!length(ids)) { showNotification("Select an idea in the table first.", type = "warning"); return() }
    if (job_running("inv")) { showNotification("Wait for the running invention job.", type = "warning"); return() }
    merged <- ids[vapply(ids, function(id) !is.null(rv$inv$ideas[[id]]$merged_into), logical(1))]
    if (length(merged)) showNotification(paste0("A merged idea cannot be shortlisted; pick the one it was merged into (skipped ",
                                                paste(merged, collapse = ", "), ")."), type = "warning")
    inv <- rv$inv
    for (id in setdiff(ids, merged)) inv <- inv_toggle_shortlist(inv, id)
    rv$inv <- inv
  })
  # Seats offered for a manual combination: those of the providers ticked in step 3.
  observe({
    sp <- inv_seats_now()
    ch <- c("Automatic (a seat that wrote none of them)" = "",
            if (length(sp)) stats::setNames(vapply(sp, `[[`, "", "seat"), vapply(sp, function(s) sprintf("%s (%s)", s$label, s$provider), "")))
    cur <- isolate(input$inv_comb_seat) %||% ""
    updateSelectInput(session, "inv_comb_seat", choices = ch, selected = if (cur %in% ch) cur else "")
  })
  observeEvent(input$inv_combine, {
    ids <- inv_selected_all(); inv <- rv$inv
    if (!inv_present(inv) || !length(inv$ideas)) { return(step_block("Generate the ideas first.", c("Invention tab: Generate and check ideas."))) }
    if (length(ids) < 2 || length(ids) > INV_COMBINE_MAX) {
      showNotification(sprintf("Select 2 to %d ideas in the table (Ctrl-click or Shift-click); %d selected.", INV_COMBINE_MAX, length(ids)), type = "warning"); return() }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    merged <- ids[vapply(ids, function(id) !is.null(inv$ideas[[id]]$merged_into), logical(1))]
    if (length(merged)) { showNotification(paste0(paste(merged, collapse = ", "), " was merged into another idea; select that one instead."), type = "warning"); return() }
    sp <- inv_seats_now(); if (!length(sp)) { showNotification("Choose at least one provider for the seats (step 3).", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    want <- input$inv_comb_seat %||% ""
    seat <- if (nzchar(want)) { m <- Filter(function(s) identical(s$seat, want), sp); if (length(m)) m[[1]] }
    if (is.null(seat)) seat <- inv_pick_combiner(sp, inv$ideas[ids])
    secrets <- character(0); secrets[[paste0("seat_", seat$provider)]] <- resolve_api_key(cfg, seat$provider, rv$ui_keys)
    seat$key <- bg_secret(paste0("seat_", seat$provider))
    jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage); n_notes <- length(inv$notes); before <- names(inv$ideas)
    args <- list(inv = inv, cfg = cfg, seat = seat, ids = ids, judge = jb$judge, direction = input$inv_comb_note %||% "",
                 online = isTRUE(input$inv_online), mailto = trimws(input$cae_crossref_email %||% ""), language = input$language %||% "")
    job_start("inv", "inv_job_combine", args, c(secrets, jb$secrets), label = "Manual combination", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, n_notes, "Manual combination"); if (is.null(res)) return(invisible())
      rv$inv <- res
      new <- setdiff(names(res$ideas), before)
      if (!length(new)) { showNotification("The combination produced no idea (see the log).", type = "error", duration = 10); return(invisible()) }
      i <- res$ideas[[new[1]]]
      if (!is.null(i$merged_into))
        showNotification(sprintf("%s (%s) repeats %s, so it was merged into it.", new[1], i$title, i$merged_into), type = "warning", duration = 12)
      else {
        showNotification(sprintf("%s added: %s. Unranked -- shortlist it if you want it.", new[1], i$title), type = "message", duration = 10)
        updateTextInput(session, "inv_comb_note", value = "")
      }
    })
  })
  output$inv_md <- downloadHandler(
    filename = function() paste0("invention_", format(Sys.time(), "%Y%m%d_%H%M"), ".md"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv))
      writeLines(enc2utf8(billed_md(inv_report_md(inv), "invention")), file, useBytes = TRUE) })
  output$inv_pdf <- downloadHandler(
    filename = function() paste0("invention_", format(Sys.time(), "%Y%m%d_%H%M"), ".pdf"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv)); ensure_writable(file)
      md <- inv_report_md(inv)
      pdf_or_text(file, function() billed_html(inv_report_page(md), "invention"), function() billed_text(md, "invention"),
                  title = paste("Invention run:", inv$profile$name %||% ""), plain = isTRUE(rv$running)) })
  output$inv_csv <- downloadHandler(
    filename = function() paste0("invention_ideas_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv)); utils::write.csv(inv_ideas_df(inv), file, row.names = FALSE) })
  observeEvent(input$inv_reset, {
    if (job_running("inv")) job_cancel("inv")
    rv$inv <- NULL; rv$inv_docs <- list(); rv$inv_token <- rv$inv_token + 1; rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "inv_problem", value = "")
  })

