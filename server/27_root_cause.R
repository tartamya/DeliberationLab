# server/27_root_cause.R -- the Root Cause tab, debate and standalone.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Root Cause tab (R/rca_engine.R) ---------------------------------------
  # Find the effects of the current debate, let the user edit and tick them,
  # analyse the ticked ones in the background. The result belongs to the debate
  # (saved with it, cleared by a new run) like the claim adjudication.
  rca_choices <- reactive({
    ch <- provider_choices(cfg)
    ch[ch %in% keyed_now() & !(ch %in% c("local", "gpt4all"))]
  })
  observe({
    ch <- rca_choices()
    cur <- isolate(input$rca_find_provider); mp <- isolate(input$meta_provider)
    updateSelectInput(session, "rca_find_provider", choices = ch,
                      selected = if (!is.null(cur) && cur %in% ch) cur else if (!is.null(mp) && mp %in% ch) mp else unname(ch[1]))
    d <- rca_default_roles(ch, cae_panel(), PROVIDER_PRIORITY, small = rca_small_context(cfg, unname(ch)))
    for (r in names(d)) {
      id <- paste0("rca_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else d[[r]])
    }
  })
  rca_find_model <- model_picker("rca_find_provider", "rca_find_model")
  # What the jobs read: the debate as it stands.
  # The Root Cause tab's own copy of the Topic / question (the user's request,
  # 2026-12-27). It is copied in whenever root cause work starts -- Find effects,
  # Add an effect, the Problem tab's symptoms -- unless the
  # user has typed their own wording there, which is kept until they press
  # "Use it here". It frames the AI calls and heads the report; empty means the
  # Topic / question itself.
  rca_topic_now <- function() { t <- trimws(rv$rca_topic %||% ""); if (nzchar(t)) return(t)
    if (rca_standalone(rv$rca)) { p <- rv$prob; return(if (prob_analysed(p)) trimws(p$analysis$statement %||% p$original %||% "") else "") }   # never the Planner's
    trimws(input$topic %||% "") }
  rca_topic_set <- function(t, manual = FALSE) {
    t <- trimws(t %||% ""); rv$rca_topic <- t; rv$rca_topic_manual <- isTRUE(manual)
    if (!identical(trimws(isolate(input$rca_topic) %||% ""), t)) updateTextAreaInput(session, "rca_topic", value = t)
    if (rca_present(isolate(rv$rca)) && !identical(isolate(rv$rca)$topic, rca_topic_now())) rv$rca$topic <- rca_topic_now()
  }
  rca_invoked <- function() {   # root cause work starting: copy the Topic / question in
    if (!rca_standalone(rv$rca) && (!isTRUE(rv$rca_topic_manual) || !nzchar(trimws(rv$rca_topic %||% "")))) rca_topic_set(input$topic)   # a standalone analysis keeps its own
    rca_topic_now()
  }
  rca_with_topic <- function(r) { if (rca_present(r)) r$topic <- rca_topic_now(); r }
  observeEvent(input$rca_topic, {
    v <- trimws(input$rca_topic %||% "")
    if (identical(v, trimws(rv$rca_topic %||% ""))) return()   # our own update coming back
    rv$rca_topic <- v
    rv$rca_topic_manual <- nzchar(v) && !identical(v, trimws(input$topic %||% ""))
  }, ignoreInit = TRUE)
  observeEvent(input$rca_topic_copy, rca_topic_set(input$topic))
  output$rca_topic_note <- renderUI({
    if (rca_standalone(rv$rca)) return(p(class = "small text-muted", style = "margin:-6px 0 10px 0;",
      "Standalone analysis: its own topic (the Planner's Topic / question is not used)", if (!nzchar(trimws(rv$rca_topic %||% "")) && prob_analysed(rv$prob)) "; empty, so the Problem tab's statement is used." else "."))
    mine <- trimws(rv$rca_topic %||% ""); main <- trimws(input$topic %||% "")
    note <- function(cls, ...) p(class = paste("small", cls), style = "margin:-6px 0 10px 0;", ...)
    if (!nzchar(mine) && !nzchar(main)) return(note("text-muted", "No topic yet: type it here, or set the Topic / question on the Planner tab."))
    if (!nzchar(mine)) return(note("text-muted", "Empty, so the Topic / question (Planner tab) is used. ", actionLink("rca_topic_copy", "Copy it here")))
    if (identical(mine, main)) return(note("text-muted", icon("link"), " Same as the Topic / question (Planner tab)."))
    note("text-warning", if (isTRUE(rv$rca_topic_manual)) "Your own wording: kept when root cause work starts elsewhere. "
                         else "Differs from the Topic / question (Planner tab). ",
         if (nzchar(main)) tagList(paste0("The Planner's topic is \u201c", main, "\u201d. "), actionLink("rca_topic_copy", "Use it here"))
         else "The Topic / question on the Planner tab is empty.")
  })
  # What the analysis reads. A standalone analysis ignores the loaded debate: its own material and
  # the Problem tab's definition only. A debate analysis reads the debate, and any material too.
  rca_state_now <- function() { r <- rv$rca; alone <- rca_standalone(r) || (!rca_present(r) && !length(rv$history))
    list(topic = rca_topic_now(), problem_details = if (alone) "" else input$problem_details %||% "",
         debate_id = if (alone) "" else rv$debate_id %||% "", history = if (alone) list() else rv$history,
         consensus = if (alone) NULL else rv$consensus, cae = if (!alone && cae_present(rv$cae)) rv$cae else NULL,
         documents = if (rca_present(r)) r$documents %||% list() else list(), origin = if (alone) "standalone" else "debate",
         problem_text = if (alone && prob_analysed(rv$prob)) prob_definition_text(rv$prob) else "") }
  # A new store: from the debate when there is one, else standalone.
  rca_fresh <- function(standalone = !length(rv$history)) rca_new("", if (standalone) "" else rv$debate_id %||% "", origin = if (standalone) "standalone" else "debate")
  rca_store <- function() rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
  rca_tb <- reactive(rca_effects_table(if (rca_present(rv$rca)) rv$rca else rca_new(), rv$cae))
  output$rca_origin_note <- renderUI({
    r <- rv$rca; nm <- if (rca_present(r) && nzchar(r$name %||% "")) paste0(" Saved as \u201c", r$name, "\u201d.") else ""
    if (rca_standalone(r)) return(div(class = "gate-box", style = "margin:6px 0 10px 0;", tags$p(class = "small", style = "margin:0;", icon("circle-info"),
      tags$b(" Standalone analysis."), " It works from its own material, your facts and the Problem tab's definition -- not from the loaded debate -- and running a debate leaves it as it is.", nm)))
    if (rca_present(r)) return(p(class = "small text-muted", style = "margin:6px 0 10px 0;", icon("link"), " From the current debate",
      if (nzchar(r$debate_id %||% "")) paste0(" (", r$debate_id, ")") else "", "; a new debate run replaces it unless it is saved.", nm))
    p(class = "small text-muted", style = "margin:6px 0 10px 0;", if (length(rv$history)) "It will work from the current debate; press New standalone analysis to work without it."
      else "No debate loaded: the analysis will be standalone.")
  })
  # ---- the analysis's material (documents, pasted text, data) ----
  rca_docs_tb <- reactive({ r <- rv$rca; d <- if (rca_present(r)) r$documents %||% list() else list()
    data.frame(ID = names(d) %||% character(0), Title = vapply(d, function(x) x$title, ""),
               Kind = vapply(d, function(x) if (identical(x$kind, "data")) "data (summarised)" else "text", ""),
               Size = vapply(d, function(x) if (identical(x$kind, "data")) "" else paste0(format(x$chars, big.mark = ","), " characters", if (isTRUE(x$cut)) " (cut)" else ""), ""),
               Verified = vapply(d, function(x) if (isTRUE(x$verified)) "yes" else "no", ""), stringsAsFactors = FALSE, check.names = FALSE) })
  output$rca_docs_table <- DT::renderDT({ tb <- rca_docs_tb()
    if (!nrow(tb)) return(DT::datatable(data.frame(Material = "None yet."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(tb, rownames = FALSE, selection = "multiple", options = list(dom = "tp", pageLength = 8)) })
  rca_docs_selected <- function() { tb <- rca_docs_tb(); s <- input$rca_docs_table_rows_selected
    s <- s[s >= 1 & s <= nrow(tb)]; if (length(s)) tb$ID[s] else character(0) }
  rca_add_docs <- function(docs) { r <- rca_store(); for (d in docs) { r <- rca_add_doc(r, d); attr(r, "id") <- NULL }; rv$rca <- r }
  observeEvent(input$rca_files, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    f <- input$rca_files; req(f); got <- list(); msgs <- character(0)
    for (k in seq_len(nrow(f))) { nm <- f$name[k]; ext <- tolower(tools::file_ext(nm))
      d <- tryCatch(if (ext == "csv") rca_read_csv(f$datapath[k], nm) else {
          t <- read_document_text(f$datapath[k], nm); if (!isTRUE(t$ok)) stop(t$error %||% "unreadable"); rca_doc(nm, t$text, file = nm) },
        error = function(e) { msgs <<- c(msgs, paste0(nm, ": ", conditionMessage(e))); NULL })
      if (!is.null(d)) { got <- c(got, list(d))
        if (isTRUE(d$cut)) msgs <- c(msgs, sprintf("%s is long: its first %s characters are used", nm, format(RCA_DOC_MAX_CHARS, big.mark = ","))) } }
    if (length(got)) { rca_add_docs(got); log_event("INFO", sprintf("Root cause: %d file(s) added to the material.", length(got)))
      showNotification(sprintf("%d file%s added to the material.", length(got), if (length(got) == 1) "" else "s"), type = "message") }
    if (length(msgs)) showNotification(paste(msgs, collapse = " | "), type = "warning", duration = 12)
  })
  observeEvent(input$rca_paste_add, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    txt <- trimws(input$rca_paste %||% ""); if (!nzchar(txt)) return(showNotification("Paste some text first.", type = "warning"))
    ttl <- trimws(input$rca_paste_title %||% ""); if (!nzchar(ttl)) ttl <- paste("Pasted text", length(rv$rca$documents %||% list()) + 1L)
    rca_add_docs(list(rca_doc(ttl, txt)))
    updateTextAreaInput(session, "rca_paste", value = ""); updateTextInput(session, "rca_paste_title", value = "")
    showNotification("Text added to the material.", type = "message")
  })
  rca_docs_act <- function(fun, msg) { if (rca_busy() || !rca_present(rv$rca)) return(); ids <- rca_docs_selected()
    if (!length(ids)) return(showNotification("Select documents in the Material table first.", type = "warning"))
    rv$rca <- fun(rv$rca, ids); showNotification(sprintf(msg, length(ids)), type = "message") }
  observeEvent(input$rca_docs_verify, rca_docs_act(function(r, ids) rca_set_verified(r, ids, TRUE), "%d marked as verified: their passages count as reliable evidence."))
  observeEvent(input$rca_docs_unverify, rca_docs_act(function(r, ids) rca_set_verified(r, ids, FALSE), "%d marked as not verified."))
  observeEvent(input$rca_docs_remove, rca_docs_act(rca_remove_doc, "%d removed from the material."))
  # ---- save, open, delete, start anew ----
  observeEvent(input$rca_save, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    r <- rv$rca
    if (!rca_present(r) || (!length(r$effects) && !length(r$documents %||% list()))) return(showNotification("Nothing to save yet: add material or effects first.", type = "warning"))
    nm <- trimws(input$rca_save_name %||% "")
    fsv <- tryCatch(rca_save(rca_with_topic(r), if (nzchar(nm)) nm else NULL), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(fsv)) return()
    r$name <- attr(fsv, "name"); r$saved_at <- Sys.time(); rv$rca <- r; rca_saved_rev(rca_saved_rev() + 1)
    updateTextInput(session, "rca_save_name", value = attr(fsv, "name"))
    showNotification(sprintf("%s \u201c%s\u201d.", if (isTRUE(attr(fsv, "replaced"))) "Saved over" else "Saved as", attr(fsv, "name")), type = "message")
  })
  observeEvent(input$rca_load, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    fl <- input$rca_saved %||% ""; if (!nzchar(fl)) return(showNotification("No saved analysis chosen.", type = "warning"))
    r <- tryCatch(rca_load(fl), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }); if (is.null(r)) return()
    # one made from a debate that is not loaded now works on its own (its claim links point at that debate)
    if (!rca_standalone(r) && !identical(r$debate_id %||% "", rv$debate_id %||% "")) {
      r$origin <- "standalone"; r$notes <- c(r$notes, "Opened without the debate it came from: it works as a standalone analysis.") }
    rv$rca <- r; rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL
    rca_topic_set(r$topic %||% "", manual = TRUE); updateTextInput(session, "rca_save_name", value = r$name %||% "")
    log_event("INFO", sprintf("Root cause: opened the saved analysis \u201c%s\u201d.", r$name %||% "?"))
    showNotification(sprintf("Opened \u201c%s\u201d: %d effect(s), %d analysed.", r$name %||% "?", length(r$effects), length(r$analyses)), type = "message")
  })
  observeEvent(input$rca_delete, {
    d <- rca_saved_now(); fl <- input$rca_saved %||% ""
    if (!nzchar(fl) || !fl %in% d$file) return(showNotification("No saved analysis chosen.", type = "warning"))
    showModal(modalDialog(title = "Delete a saved root cause analysis",
      sprintf("Delete \u201c%s\u201d, with its %d effect(s) and %d document(s)? This cannot be undone.", d$name[d$file == fl][1], d$effects[d$file == fl][1], d$documents[d$file == fl][1]),
      footer = tagList(modalButton("Cancel"), actionButton("rca_delete_ok", "Delete", class = "btn-danger"))))
  })
  observeEvent(input$rca_delete_ok, { removeModal(); fl <- input$rca_saved %||% ""
    if (isTRUE(rca_delete(fl))) { rca_saved_rev(rca_saved_rev() + 1); showNotification("Deleted.", type = "message") }
    else showNotification("Could not delete it.", type = "error") })
  rca_start_new <- function() {
    rv$rca <- rca_fresh(standalone = TRUE); rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL
    rca_topic_set("", manual = TRUE); updateTextInput(session, "rca_save_name", value = "")
    showNotification("A new standalone analysis: add material, the Problem tab's symptoms or effects of your own.", type = "message") }
  observeEvent(input$rca_new_standalone, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    r <- rv$rca
    if (rca_present(r) && (length(r$effects) || length(r$documents %||% list())) && !nzchar(r$name %||% ""))
      return(showModal(modalDialog(title = "Start a new standalone analysis",
        "The open analysis is not saved. Close it and start anew? (Save it first to keep it: Save this analysis as.)",
        footer = tagList(modalButton("Cancel"), actionButton("rca_new_ok", "Start anew", class = "btn-primary")))))
    rca_start_new()
  })
  observeEvent(input$rca_new_ok, { removeModal(); rca_start_new() })
  rca_saved_rev <- reactiveVal(0)
  rca_saved_now <- reactive({ rca_saved_rev(); rca_list() })
  observe({ d <- rca_saved_now()
    updateSelectInput(session, "rca_saved", choices = if (nrow(d)) stats::setNames(d$file, sprintf("%s (%d effects, %s)", d$name, d$effects, d$saved)) else c("(none saved)" = "")) })
  # The ticked effects, kept by ID: a row number would point at another effect
  # once one above it is removed.
  observeEvent(input$rca_table_rows_selected, {
    tb <- rca_tb(); s <- input$rca_table_rows_selected %||% integer(0)
    rv$rca_sel_ids <- tb$ID[s[s >= 1 & s <= nrow(tb)]]
  }, ignoreNULL = FALSE)
  rca_selected <- reactive({ tb <- rca_tb(); tb$ID[tb$ID %in% (rv$rca_sel_ids %||% character(0))] })
  rca_busy <- function() {
    if (!job_running("rca")) return(FALSE)
    showNotification("Wait for the root cause job to finish (or cancel it) before changing the effects.", type = "warning")
    TRUE
  }
  # The job's status line and progress bar sit under the step that started it
  # (the user's request, 2026-12-24): find under step 1, analyse under step 3,
  # a search started from the results view under its button.
  rca_status_at <- function(where) renderUI(if (identical(rv$rca_job_where %||% "run", where)) job_status_ui("rca", "Root cause analysis"))
  output$rca_job_status_find <- rca_status_at("find")
  output$rca_job_status_run <- rca_status_at("run")
  output$rca_job_status_search <- rca_status_at("search")
  observeEvent(input$cancel_job_rca, {
    lab <- isolate(jobs$list[["rca"]])$label %||% "Root cause analysis"
    job_cancel("rca"); showNotification(paste(lab, "stopped."), type = "message") })

  output$rca_find_estimate <- renderUI({
    st <- rca_state_now(); alone <- identical(st$origin, "standalone")
    if (!rca_has_material(st)) return(span(class = "text-muted small", " No debate yet, and no material or Problem tab definition: add documents or text above, define the problem, or run or load a debate."))
    prov <- input$rca_find_provider %||% ""
    if (!nzchar(prov)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- rca_estimate_find(st, cfg, prov, rca_find_model())
    span(class = "small", sprintf(" One AI call on %s, about $%.3f.", e$model, e$high), if (alone) span(class = "text-muted", " It reads the material and the Problem tab's definition."),
         if (!alone && is.null(rv$consensus)) span(class = "text-muted", " No consensus yet: the transcript is read instead -- generate the consensus first for a better list."),
         if (!alone && !cae_present(rv$cae)) span(class = "text-muted", " The debate is not adjudicated, so the Evidence column cannot say which effects are supported."),
         if (rca_present(rv$rca) && length(rv$rca$effects)) span(class = "text-muted", " Running again replaces the effects found before, with their analyses; the ones you added or edited are kept."),
         if (rca_present(rv$rca) && !is.null(rv$rca$finder$cost)) span(class = "text-muted", paste0(" Last run: ", rca_cost_line(rv$rca$finder$cost), ".")))
  })
  observeEvent(input$rca_find, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    if (!rca_has_material(rca_state_now())) { return(step_block("There is nothing to read yet.",
      c("Material (above): add documents, pasted text or a CSV of occurrences", "or define the problem on the Problem tab",
        "or run or load a debate", "or add effects yourself (Add an effect)"))) }
    prov <- input$rca_find_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a provider that has a key.", type = "warning"); return() }
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), meta_fallbacks(prov))
    rca_invoked()
    r <- rca_with_topic(rv$rca); if (rca_present(r)) { r$usage <- list(); r$notes <- character(0) }
    args <- list(state = rca_state_now(), cfg = cfg, provider = prov, api_key = sec$api_key, model = rca_find_model(),
                 fallbacks = sec$fallbacks, language = input$language %||% "", rca = r)
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", paste0("Root cause: finding the effects of the debate with ", prov, "."))
    if (job_start("rca", "rca_job_find", args, sec$secrets, label = "Root cause: find effects",
                  on_done = function(js) rca_apply(js, token, "find", cae_then = cae_then))) rv$rca_job_where <- "find"
  })
  # Apply a finished job. A result for an older debate is discarded; a failed
  # job leaves the effects as they were.
  rca_apply <- function(js, token, what, ids = character(0), cae_then = NULL) {
    if (!identical(token, rv$debate_token) && !rca_standalone(rv$rca)) { log_event("INFO", "Root cause result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else
      list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list(), notes = character(0))
    record_job_usage("rca", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Root cause: ", n))
    # The job's own ledger rows: what each analysis (and the finder) cost, by role.
    jrows <- tryCatch({ job <- job_last[["rca"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    what_lab <- switch(what, find = "Finding effects", search = "Evidence search", "Root cause analysis")
    if (!isTRUE(r$ok) || !rca_present(r)) {
      log_event("ERROR", paste0(what_lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(what_lab, " failed: ", r$error %||% "?"), type = "error"); return(invisible())
    }
    if (identical(what, "find") && is.list(r$finder)) r$finder$cost <- rca_cost(jrows, r$usage, cfg)
    # The claims were adjudicated again while the job ran (new claim ids): link
    # the effects to them by text, as a re-adjudication does to the stored effects.
    if (cae_present(rv$cae) && !identical(cae_then, rv$cae)) {
      r <- rca_relink_claims(r, rv$cae); attr(r, "relinked") <- NULL
    }
    r$usage <- list()                                     # in the ledger already
    if (identical(what, "find")) {
      rv$rca <- r; rv$rca_edit <- NULL
      showNotification(sprintf("%d effects listed. Tick the ones to analyse.", length(r$effects)), type = "message")
      return(invisible())
    }
    for (id in ids) {
      a <- r$analyses[[id]]; if (is.null(a)) next
      prev <- isolate(rv$rca)$analyses[[id]]
      rows <- if (is.data.frame(jrows)) jrows[jrows$agent == id, , drop = FALSE] else NULL
      new_use <- if (identical(what, "search")) utils::tail(a$usage %||% list(), max(0, length(a$usage) - length(prev$usage %||% list())))
                 else a$usage %||% list()
      cost <- rca_cost(rows, new_use, cfg)
      a$cost <- if (identical(what, "search")) rca_cost_add(prev$cost, cost) else cost
      r$analyses[[id]] <- a
      for (n in a$notes %||% character(0)) log_event("WARN", paste0("Root cause ", id, ": ", n))
      if (!isTRUE(a$ok)) log_event("ERROR", paste0("Root cause ", id, " failed: ", a$error %||% "?"))
    }
    done <- ids[vapply(ids, function(i) isTRUE(r$analyses[[i]]$ok), NA)]
    rv$rca_focus <- if (length(done)) done[1] else ids[1]   # shown first in the results picker
    rv$rca <- r
    showNotification(sprintf("%s: %d of %d effects %s.%s", what_lab, length(done), length(ids), if (identical(what, "search")) "searched" else "analysed",
                             if (length(done) < length(ids)) " See the Run log for the failures." else ""),
                     type = if (length(done)) "message" else "error")
  }

  output$rca_table <- DT::renderDT({
    tb <- rca_tb()
    if (!nrow(tb)) return(DT::datatable(data.frame(Message = if (length(rv$history) && !rca_standalone(rv$rca)) "No effects yet: press Find effects, or add one."
                                                   else "No effects yet: add material and press Find effects, add the Problem tab's symptoms, or add an effect yourself."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(tb, rownames = FALSE, selection = list(mode = "multiple", selected = which(tb$ID %in% (isolate(rv$rca_sel_ids) %||% character(0)))),
                  options = list(dom = "tp", pageLength = 15))
  })
  output$rca_csv <- downloadHandler(filename = function() out_filename("Effects", "csv"),
                                    content = function(file) utils::write.csv(rca_tb(), file, row.names = FALSE))
  observeEvent(input$rca_table_row_last_clicked, {
    tb <- rca_tb(); i <- input$rca_table_row_last_clicked
    if (length(i) == 1 && i >= 1 && i <= nrow(tb)) rv$rca_edit <- tb$ID[i]
  })
  observeEvent(input$rca_add, {
    if (rca_busy()) return()
    if (!rca_present(rv$rca)) rv$rca <- rca_fresh()   # no debate needed: a standalone analysis starts here
    rca_invoked()
    rv$rca_edit <- ".new"
  })
  # Drawn when it opens (rv$rca_edit), not each time the store changes -- a job
  # finishing would otherwise wipe what the user is typing.
  output$rca_editor <- renderUI({
    id <- rv$rca_edit; if (is.null(id)) return(NULL)
    new <- identical(id, ".new")
    r0 <- isolate(rv$rca); cae0 <- isolate(rv$cae)
    e <- if (new) rca_effect("", origin = "added") else if (rca_present(r0)) r0$effects[[id]] else NULL
    if (is.null(e)) return(NULL)
    ctx <- if (!new) {
      bits <- c(if (length(e$raised_by)) paste0("Raised by ", paste(e$raised_by, collapse = ", "),
                                                if (length(e$rounds)) paste0(" (round ", paste(e$rounds, collapse = ", "), ")") else ""),
                if (nzchar(e$quote)) paste0("\u201c", e$quote, "\u201d"),
                if (length(e$suggested_causes)) paste0("Causes suggested: ", paste(e$suggested_causes, collapse = "; ")),
                if (length(e$claim_ids)) paste0("Claims: ", paste(e$claim_ids, collapse = ", "), " (", rca_evidence_status(e, cae0), ")"),
                if (length(e$related_to)) paste0("Linked effects: ", paste(e$related_to, collapse = ", ")))
      if (length(bits)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(bits), collapse = "<br>")))
    }
    card(card_header(if (new) "New effect" else paste("Edit", id)), card_body(
      textAreaInput("rca_ed_statement", "Effect -- what happens, not why", value = e$statement, rows = 2, width = "100%"),
      layout_columns(col_widths = c(4, 4, 4),
        { ks <- rca_kinds_for(rca_standalone(r0)); selectInput("rca_ed_kind", "Kind", choices = stats::setNames(names(ks), ks), selected = if (e$kind %in% names(ks)) e$kind else "observed") },
        selectInput("rca_ed_severity", "Severity", choices = RCA_SEVERITIES, selected = e$severity),
        div()),
      textAreaInput("rca_ed_facts", "Facts you know about it, one per line: where, when and to whom it happens -- and where it does not",
                    value = paste(e$facts, collapse = "\n"), rows = 4, width = "100%"),
      # IS / IS NOT (Kepner-Tregoe): a true cause explains why the effect is here and not there.
      tags$details(open = if (length(e$isnot %||% list())) NA else NULL, style = "margin-bottom:8px;",
        tags$summary(class = "small", tags$b("IS / IS NOT"), " -- where the effect happens and where it does not (a true cause must explain the difference)"),
        if (length(r0$contrasts)) tags$p(class = "small text-muted", style = "margin:4px 0;", "Contrasts in the material (for IS NOT): ", paste(r0$contrasts, collapse = "; ")),
        lapply(names(RCA_ISNOT_DIMS), function(d) layout_columns(col_widths = c(2, 5, 5),
          tags$div(class = "small", style = "padding-top:0.5rem;", tags$b(RCA_ISNOT_DIMS[[d]])),
          textInput(paste0("rca_isnot_", d, "_is"), NULL, value = e$isnot[[d]]$is %||% "", placeholder = "it IS ...", width = "100%"),
          textInput(paste0("rca_isnot_", d, "_not"), NULL, value = e$isnot[[d]]$not %||% "", placeholder = "it is NOT ... (where it could be, but is not)", width = "100%")))),
      ctx,
      div(actionButton("rca_ed_save", "Save", class = "btn-sm btn-primary"),
          actionButton("rca_ed_close", "Close", class = "btn-sm"),
          if (!new) actionButton("rca_ed_remove", "Remove this effect", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$rca_ed_save, {
    id <- rv$rca_edit; if (is.null(id) || rca_busy()) return()
    st <- trimws(input$rca_ed_statement %||% "")
    if (!nzchar(st)) { showNotification("Write the effect first.", type = "warning"); return() }
    facts <- strsplit(input$rca_ed_facts %||% "", "\n", fixed = TRUE)[[1]]
    r <- rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
    if (identical(id, ".new")) {
      r <- rca_add_effect(r, rca_effect(st, input$rca_ed_kind, input$rca_ed_severity, facts = facts, origin = "added"))
      rv$rca_edit <- attr(r, "id"); attr(r, "id") <- NULL
    } else {
      r <- tryCatch(rca_edit_effect(r, id, st, input$rca_ed_kind, input$rca_ed_severity, facts), error = function(e) {
        showNotification(conditionMessage(e), type = "warning"); NULL })
      if (is.null(r)) return()
    }
    isn <- lapply(stats::setNames(names(RCA_ISNOT_DIMS), names(RCA_ISNOT_DIMS)), function(d)
      list(is = input[[paste0("rca_isnot_", d, "_is")]] %||% "", not = input[[paste0("rca_isnot_", d, "_not")]] %||% ""))
    eid <- if (identical(id, ".new")) rv$rca_edit else id
    if (!is.null(r$effects[[eid]])) r <- rca_set_isnot(r, eid, isn)
    rv$rca <- r
    showNotification("Effect saved.", type = "message")
  })
  observeEvent(input$rca_ed_close, rv$rca_edit <- NULL)
  observeEvent(input$rca_ed_remove, {
    id <- rv$rca_edit; if (is.null(id) || rca_busy() || !rca_present(rv$rca)) return()
    rv$rca <- rca_remove_effect(rv$rca, id); rv$rca_edit <- NULL
    showNotification(paste(id, "removed."), type = "message")
  })

  rca_roles_now <- function() list(analyst = input$rca_analyst %||% "", challenger = input$rca_challenger %||% "",
                                   judge = input$rca_judge %||% "")
  # The judge's model: the provider's fast model unless the user picks another
  # ("(thinks: slow)" marks the thinking ones).
  rca_judge_model <- model_picker("rca_judge", "rca_judge_model")
  rca_judge_label <- function() paste0(input$rca_judge %||% "", if (!is.null(rca_judge_model())) paste0(" / ", rca_judge_model()) else "")
  # The evidence searcher: Perplexity when it has a key (no fallback -- a model
  # without web search would invent sources).
  rca_searcher_ok <- function() any(RCA_SEARCHERS %in% keyed_now())
  rca_searcher <- function() { p <- intersect(RCA_SEARCHERS, keyed_now())[1]
    list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = list()) }
  rca_job_roles <- function(rl, search) {
    roles <- lapply(rl, function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys),
                                         fallbacks = meta_fallbacks(p)))
    roles$judge$model <- rca_judge_model()
    if (isTRUE(search)) roles$searcher <- rca_searcher()
    roles
  }
  output$rca_run_estimate <- renderUI({
    ids <- rca_selected()
    if (!length(ids)) return(p(class = "text-muted small", "Tick the effects to analyse in the table above."))
    rl <- rca_roles_now()
    if (!all(nzchar(unlist(rl)))) return(p(class = "text-danger small", "Choose a provider for each role (each needs a key)."))
    n <- min(length(ids), RCA_MAX_SEND)
    search <- isTRUE(input$rca_search) && rca_searcher_ok()
    er <- lapply(rl, function(p) list(provider = p)); if (search) er$searcher <- list(provider = intersect(RCA_SEARCHERS, keyed_now())[1])
    er$judge$model <- rca_judge_model()
    jm <- rca_judge_model() %||% meta_default_model(cfg, rl$judge); thinks <- rca_role_thinks(cfg, er$judge)
    e <- rca_estimate(n, cfg, er, search = search)
    unsure <- ids[vapply(ids, function(i) rca_needs_confirming(rv$rca$effects[[i]], rv$cae), NA)]
    tagList(
      p(class = "small", sprintf("%d effect%s: %d AI calls, roughly $%.2f-$%.2f.", n, if (n == 1) "" else "s", e$calls, e$low, e$high),
        if (length(ids) > RCA_MAX_SEND) span(class = "text-danger", sprintf(" Only the first %d ticked will be analysed.", RCA_MAX_SEND)),
        if (length(unique(unlist(rl))) < 3) span(class = "text-muted", " Two roles on the same provider weakens the challenge."),
        if (rl$judge %in% cae_panel()) span(class = "text-muted", " The judge sat on the debate's panel: it weighs its own side's reasoning."),
        if (length(rca_small_context(cfg, rl$judge))) span(class = "text-danger", sprintf(
          " The judge (%s) has a small context window: the evidence pack may not fit%s -- choose one with a larger window.",
          rl$judge, if (search) ", above all with the evidence search" else "")),
        if ("perplexity" %in% unlist(rl)) span(class = "text-muted", " Perplexity searches the web on every call (a fee per call; less reproducible)."),
        if (search) span(class = "text-muted", sprintf(" Includes the evidence search (up to %d causes per effect); it takes a minute or two per effect.", RCA_SEARCH_CAUSES)),
        if (isTRUE(input$rca_search) && !rca_searcher_ok()) span(class = "text-danger", " The evidence search needs a Perplexity key (Settings): it will be skipped."),
        if (thinks) span(class = "text-muted", " The judge's model thinks: about 1-2 minutes per judgement, and its reasoning is billed as output."),
        if (thinks && !rca_think_room(cfg, rl$judge, jm)) span(class = "text-danger", sprintf(
          " %s caps replies at %s tokens: the reasoning may leave too little room for a long judgement (it then falls to the fallbacks).",
          rl$judge, format(provider_by_id(cfg, rl$judge)$max_tokens, big.mark = ",")))),
      if (length(unsure)) p(class = "small text-warning", paste0(paste(unsure, collapse = ", "),
        ": an observed problem the debate's evidence does not support -- confirm it is real, or add the facts you know, before relying on the analysis.")),
      if (any(ids %in% names(rv$rca$analyses))) p(class = "small text-muted", "Analysing again replaces the earlier analysis of those effects."))
  })
  observeEvent(input$rca_run, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    ids <- utils::head(rca_selected(), RCA_MAX_SEND)
    if (!length(ids)) { showNotification("Tick at least one effect.", type = "warning"); return() }
    rl <- rca_roles_now()
    if (!all(nzchar(unlist(rl)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    search <- isTRUE(input$rca_search) && rca_searcher_ok()
    sec <- bg_keys_roles(rca_job_roles(rl, search))
    r <- rca_with_topic(rv$rca); r$usage <- list(); r$notes <- character(0)
    args <- list(rca = r, state = rca_state_now(), cfg = cfg, roles = sec$roles, ids = ids, language = input$language %||% "",
                 search = search, mailto = input$cae_crossref_email %||% "")
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", sprintf("Root cause analysis started: %s (analyst %s, challenger %s, judge %s%s).",
                              paste(ids, collapse = ", "), rl$analyst, rl$challenger,
                              rca_judge_label(),
                              if (search) ", then an evidence search" else ""))
    if (job_start("rca", "rca_job_analyse", args, sec$secrets, label = "Root cause analysis",
                  on_done = function(js) rca_apply(js, token, "analyse", ids, cae_then))) rv$rca_job_where <- "run"
  })

  # Results: one effect at a time, chosen in the picker (the user's preference,
  # 2026-12-24, over one panel per effect). The picker says how many effects
  # were analysed and each entry carries its verdict, so none is missed.
  observe({
    r <- rv$rca
    ids <- if (rca_present(r)) names(r$analyses) %||% character(0) else character(0)   # names(list()) is NULL
    ids <- ids[order(ids)]
    labs <- vapply(ids, function(i) { a <- r$analyses[[i]]
      verdict <- if (!isTRUE(a$ok)) "failed" else if (isTRUE(a$established)) paste("root cause", a$root_cause_id %||% "found")
                 else "no root cause established yet"
      if (isTRUE(a$stale)) verdict <- paste0(verdict, if (identical(a$stale_why, "material")) " (material changed since: analyse again)" else " (effect edited since: analyse again)")
      paste0(i, ": ", substr(r$effects[[i]]$statement %||% a$statement %||% "", 1, 70), " \u2014 ", verdict) }, "")
    focus <- isolate(rv$rca_focus); cur <- isolate(input$rca_view_id)
    sel <- if (!is.null(focus) && focus %in% ids) focus else if (!is.null(cur) && cur %in% ids) cur else if (length(ids)) ids[1] else NULL
    if (!is.null(focus)) rv$rca_focus <- NULL
    updateSelectInput(session, "rca_view_id", choices = stats::setNames(ids, labs), selected = sel,
                      label = if (length(ids) > 1) sprintf("Effect (%d analysed \u2014 choose one)", length(ids)) else "Effect")
  })
  output$rca_view <- renderUI({
    r <- rv$rca; id <- input$rca_view_id %||% ""
    if (!rca_present(r) || !nzchar(id) || is.null(r$analyses[[id]]))
      return(p(class = "text-muted", "No analysis yet: tick effects above and press 'Analyse ticked effects'."))
    a <- r$analyses[[id]]
    tagList(
      if (isTRUE(a$ok)) {
        e <- if (rca_searcher_ok()) rca_estimate(1, cfg, list(judge = list(provider = input$rca_judge %||% "", model = rca_judge_model()),
                                                             searcher = list(provider = intersect(RCA_SEARCHERS, keyed_now())[1])),
                                                 search = TRUE, analyse = FALSE)
        div(class = "small", style = "margin-bottom:6px;",
            actionButton("rca_search_one", if (is.null(a$search)) "Search evidence for this effect" else "Search again",
                         icon = icon("magnifying-glass"), class = "btn-sm btn-outline-primary"),
            if (!rca_searcher_ok()) span(class = "text-danger", " Needs a Perplexity key (Settings).")
            else span(class = "text-muted", sprintf(" Up to %d causes, %d AI calls, roughly $%.2f-$%.2f; the judge (%s) then weighs the causes again.",
                                                    RCA_SEARCH_CAUSES, e$calls, e$low, e$high, rca_judge_label())),
            uiOutput("rca_job_status_search"))
      },
      div(class = "rca-result", HTML(rca_analysis_html(r$effects[[id]] %||% list(), a))))
  })
  observeEvent(input$rca_search_one, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    id <- input$rca_view_id %||% ""
    if (!rca_present(rv$rca) || !isTRUE(rv$rca$analyses[[id]]$ok)) { showNotification("Analyse the effect first.", type = "warning"); return() }
    if (isTRUE(rv$rca$analyses[[id]]$stale)) {   # its causes were proposed for the old wording
      showNotification("The effect was edited after its analysis: analyse it again before searching.", type = "warning"); return() }
    if (!rca_searcher_ok()) { showNotification("The evidence search needs a Perplexity key (Settings).", type = "warning"); return() }
    rl <- rca_roles_now()
    if (!nzchar(rl$judge)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    sec <- bg_keys_roles(rca_job_roles(rl, TRUE))
    r <- rca_with_topic(rv$rca); r$usage <- list(); r$notes <- character(0)
    args <- list(rca = r, state = rca_state_now(), cfg = cfg, roles = sec$roles, ids = id, language = input$language %||% "",
                 mailto = input$cae_crossref_email %||% "")
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", paste0("Root cause: searching for evidence on ", id, " (judge ", rca_judge_label(), ")."))
    if (job_start("rca", "rca_job_search", args, sec$secrets, label = "Root cause: evidence search",
                  on_done = function(js) rca_apply(js, token, "search", id, cae_then))) rv$rca_job_where <- "search"
  })
  output$rca_pdf <- downloadHandler(
    filename = function() out_filename("Root cause", "pdf"),
    content = function(file) {
      ensure_writable(file)
      r <- rca_with_topic(rv$rca)
      pdf_or_text(file, function() billed_html(rca_report_html(r), "rootcause"), function() billed_text(rca_report_text(r), "rootcause"), title = "Root cause analysis",
                  subtitle = rca_topic_now(), plain = isTRUE(rv$running) || !rca_present(r) || !length(r$analyses))
    })

