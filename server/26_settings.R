# server/26_settings.R -- the Settings tab: keys, cache, sessions.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # SETTINGS: keys, cache, sessions
  # =========================================================================
  # The boxes start with the keys this session already has (a key file or
  # remembered keys may arrive before the Settings tab is first drawn).
  output$key_inputs <- renderUI({
    have <- isolate(rv$ui_keys)
    lapply(cfg$providers, function(p) {
      if (!isTRUE(p$needs_key)) return(NULL)
      passwordInput(paste0("key_", p$key_name), p$label, value = have[[p$key_name]] %||% "")
    })
  })
  # Keys typed, loaded from a file or remembered in the browser all go through
  # here, so the boxes, the session's keys and the remembered copy agree.
  # Messages name the providers, never the keys.
  keys_remember_on <- reactiveVal(FALSE)
  keys_store_send <- function(keys) keys_browser_send(session, keys)
  apply_user_keys <- function(keys) {
    before <- available_providers(cfg, isolate(rv$ui_keys) %||% list())
    rv$ui_keys <- keys
    for (p in cfg$providers) if (isTRUE(p$needs_key))
      updateTextInput(session, paste0("key_", p$key_name), value = keys[[p$key_name]] %||% "")
    # The key-file reload's rule: a provider that gained a key is ticked unless it
    # is opt-in (OpenAI, Claude, Perplexity, local); one that lost its key is
    # unticked; every other tick stays as the user left it. (Replacing the ticks
    # with every keyed provider re-ticked opt-in and unticked ones -- on every page
    # load once keys were remembered; bug check, 2026-12-25.)
    after <- available_providers(cfg, keys)
    cur <- isolate(input$active_providers) %||% character(0)
    updateCheckboxGroupInput(session, "active_providers",
                             selected = union(setdiff(cur, setdiff(before, after)), setdiff(setdiff(after, before), OPT_IN_PROVIDERS)))
    if (isTRUE(keys_remember_on())) keys_store_send(keys)
  }
  observeEvent(input$save_keys, {
    keys <- list()
    for (p in cfg$providers) {
      if (!isTRUE(p$needs_key)) next
      v <- input[[paste0("key_", p$key_name)]]
      if (!is.null(v) && nzchar(v)) keys[[p$key_name]] <- v
    }
    k <- keys_known(cfg, keys); ign <- attr(k, "ignored") %||% 0L; attr(k, "ignored") <- NULL
    apply_user_keys(k)
    showNotification(paste0("Using entered keys for this session.", if (isTRUE(keys_remember_on())) " They are remembered on this computer." else "",
                            if (ign) sprintf(" %d key%s skipped: a key has no spaces and is at most %d characters.", ign, if (ign == 1) " was" else "s were", KEYS_MAX_CHARS) else ""),
                     type = if (ign) "warning" else "message")
  })
  # A key file from the user's computer: read, then the uploaded copy deleted
  # at once (Shiny writes every upload to a temporary file on the app's computer).
  observeEvent(input$keys_file, {
    f <- input$keys_file
    path <- f$datapath[1] %||% ""
    on.exit(if (nzchar(path)) unlink(path), add = TRUE)
    if (!nzchar(path) || !file.exists(path)) return()
    if (isTRUE(file.size(path) > 64 * 1024)) { showNotification("That file is too large to be a key file.", type = "error"); return() }
    raw <- tryCatch(read_keys_file(path), error = function(e) NULL)
    k <- if (is.list(raw)) keys_known(cfg, raw) else structure(list(), ignored = 0L)
    ign <- attr(k, "ignored") %||% 0L; attr(k, "ignored") <- NULL
    if (!length(k)) {
      showNotification(paste0("No usable keys in that file. Each line should read provider=key, as in .secrets/keys.txt",
                              if (ign) sprintf(" (%d line%s not recognised).", ign, if (ign == 1) "" else "s") else "."), type = "error", duration = 10)
      return()
    }
    keys <- rv$ui_keys %||% list(); for (n in names(k)) keys[[n]] <- k[[n]]
    apply_user_keys(keys)
    log_event("INFO", paste0("Keys loaded from a file for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), "."))
    showNotification(paste0("Keys loaded for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), ".",
                            if (ign) sprintf(" %d line%s not recognised and skipped.", ign, if (ign == 1) "" else "s") else "",
                            if (isTRUE(keys_remember_on())) " They are remembered on this computer." else ""),
                     type = "message", duration = 8)
  })
  # Keys remembered in this browser, sent by the page when it connects.
  observeEvent(input$keys_remembered, {
    raw <- tryCatch(jsonlite::fromJSON(input$keys_remembered, simplifyVector = FALSE), error = function(e) NULL)
    k <- if (is.list(raw) && length(raw) && !is.null(names(raw))) keys_known(cfg, raw) else list()
    attr(k, "ignored") <- NULL
    keys_remember_on(TRUE)
    updateCheckboxInput(session, "keys_remember", value = TRUE)
    if (!length(k)) { keys_store_send(list()); return() }       # nothing usable: clear the stored copy
    keys <- k; ui <- rv$ui_keys %||% list(); for (n in names(ui)) keys[[n]] <- ui[[n]]   # keys typed this session win
    apply_user_keys(keys)
    showNotification(paste0("Keys remembered on this computer were loaded for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), "."),
                     type = "message", duration = 6)
  })
  observeEvent(input$keys_remember, {
    on <- isTRUE(input$keys_remember)
    if (identical(on, keys_remember_on())) return()             # set by the page itself: nothing to do
    keys_remember_on(on)
    if (on) {
      keys_store_send(rv$ui_keys %||% list())
      showNotification(if (length(rv$ui_keys)) "These keys are now remembered on this computer, in this browser."
                       else "Keys you enter or load will be remembered on this computer, in this browser.", type = "message")
    } else {
      keys_store_send(list())
      showNotification("Remembered keys removed from this computer. The keys stay in use until you close the app.", type = "message")
    }
  }, ignoreInit = TRUE)

  key_test <- reactiveVal(NULL)
  credit_handled <- character(0)   # out-of-credits notes already acted on in this session

  # Ping every active provider; then DESELECT any whose key failed so a broken
  # provider can't silently poison a run. Shared by the sidebar button and the
  # Settings button.
  test_and_prune_keys <- function() {
    provs <- input$active_providers
    if (length(provs) == 0) {
      key_test(list(list(id = NA_character_, label = "", ok = FALSE, msg = "No active providers.")))
      return(invisible())
    }
    log_event("INFO", paste0("Test keys clicked: pinging ", length(provs), " active provider(s)."))
    ping <- list(list(role = "user", content = "Reply with just: OK"))
    res <- withProgress(message = "Testing keys...", value = 0, {
      lapply(seq_along(provs), function(i) {
        p <- provs[i]; incProgress(1 / length(provs), detail = provider_by_id(cfg, p)$label)
        key <- resolve_api_key(cfg, p, rv$ui_keys)
        bal <- tryCatch(provider_balance(provider_by_id(cfg, p), key), error = function(e) NULL)   # free, where offered
        r <- llm_chat(cfg, p, ping, key, max_tokens = 768, temperature = 0, reasoning_effort = NULL, use_cache = FALSE)
        log_event("API", paste0("key test | ", p, "/", r$model %||% "?", " | ",
                                if (isTRUE(r$ok)) "OK" else paste0("FAILED: ", r$error %||% "unknown error")))
        log_usage("key test", p, r$model, r$usage, r$cached)
        kind <- if (isTRUE(r$ok)) "" else provider_failure_kind(r$error)
        if (isTRUE(r$ok) && isTRUE(bal$ok) && isFALSE(bal$available)) kind <- "credits"      # answered, but the balance is spent
        if (identical(kind, "")) credit_clear(p)                                              # working again: forget an old flag
        list(id = p, label = provider_by_id(cfg, p)$label, ok = identical(kind, ""), kind = kind,
             balance = if (isTRUE(bal$ok)) bal$text else "",
             msg = if (identical(kind, "")) "working" else (r$error %||% "the balance is used up"))
      })
    })
    key_test(res)
    # What the test found is reported here; the watcher below need not repeat it.
    fl <- credit_flags(); credit_handled <<- unique(c(credit_handled, vapply(names(fl), function(p) credit_tag(p, fl[[p]]), "")))
    # Prune providers whose key did not work -- but not one that was only rate
    # limited: that passes, and the calls retry it.
    failing <- vapply(res, function(x) if (isTRUE(x$ok) || identical(x$kind, "rate_limit")) NA_character_ else (x$id %||% NA_character_), character(1))
    failing <- failing[!is.na(failing)]
    if (length(failing) > 0) {
      updateCheckboxGroupInput(session, "active_providers", selected = setdiff(provs, failing))
      # A failing provider used for meta calls is a problem too -- move it to a
      # working provider if one remains.
      working <- setdiff(provs, failing)
      if (input$meta_provider %in% failing && length(working) > 0) {
        updateSelectInput(session, "meta_provider", selected = working[1])
      }
      lbls <- vapply(failing, function(id) { x <- Filter(function(r) identical(r$id, id), res)[[1]]
        paste0(provider_by_id(cfg, id)$label, " (", PC_KINDS[[x$kind %||% "other"]] %||% "failed", ")") }, character(1))
      showNotification(paste0("Turned off: ", paste(lbls, collapse = ", "), "."), type = "warning", duration = 10)
    } else {
      showNotification("All active providers are working.", type = "message")
    }
    invisible()
  }
  observeEvent(input$test_keys, test_and_prune_keys())
  observeEvent(input$test_keys_sidebar, test_and_prune_keys())

  # Shared renderer for the test results (used in Settings and the sidebar).
  render_key_test <- function() {
    res <- key_test(); if (is.null(res)) return(NULL)
    tags$div(style = "margin-top:6px;", lapply(res, function(r) {
      bal <- if (nzchar(r$balance %||% "")) paste0(" (balance ", r$balance, ")") else ""
      if (isTRUE(r$ok)) tags$div(style = "color:#1a7f37;font-size:88%;", paste0("✓ ", r$label, ": ", r$msg, bal))
      else if (identical(r$kind, "rate_limit")) tags$div(style = "color:#9a6700;font-size:88%;", title = r$msg,
        paste0("\u26a0 ", r$label, ": rate limited just now (temporary) -- left on"))
      else tags$div(style = "color:#b00020;font-size:88%;", title = r$msg,
        paste0("✗ ", r$label, ": ", if (!is.null(r$kind) && nzchar(r$kind)) paste0(PC_KINDS[[r$kind]], " -- turned off", bal, ". ") else "",
               substr(r$msg, 1, 140)))
    }))
  }
  # A provider that ran out of credits during any work (a debate, a job, the
  # Workbench) is turned off, with a note saying so (R/provider_credits.R).
  # Only for the key that ran out: a session using another key for it is not affected.
  credit_turn_off <- function() {
    fl <- credit_flags(); if (!length(fl)) return(invisible())
    for (p in names(fl)) {
      f <- fl[[p]]; tag <- credit_tag(p, f)
      if (tag %in% credit_handled) next
      credit_handled <<- c(credit_handled, tag)
      if (nzchar(f$key_fp %||% "") && !identical(f$key_fp, pc_key_fp(resolve_api_key(cfg, p, rv$ui_keys)))) next
      provs <- isolate(input$active_providers) %||% character(0)
      lbl <- provider_by_id(cfg, p)$label %||% p
      log_event("WARN", paste0(lbl, " is out of credits: ", f$error))
      if (!p %in% provs) next
      working <- setdiff(provs, p)
      updateCheckboxGroupInput(session, "active_providers", selected = working)
      if (identical(isolate(input$meta_provider), p) && length(working)) updateSelectInput(session, "meta_provider", selected = working[1])
      showNotification(paste0(lbl, " has run out of credits, so it has been turned off. Its reply: \u201c", substr(f$error, 1, 160),
                              "\u201d. Add credits, then tick it again (or use Test keys and credits)."), type = "error", duration = NULL)
    }
    invisible()
  }
  observe({ invalidateLater(3000); credit_turn_off() })
  output$key_test_result <- renderUI(render_key_test())
  output$key_test_result_sidebar <- renderUI(render_key_test())
  observeEvent(input$clear_cache, { llm_cache_clear(); showNotification("Cache cleared.", type = "message") })
  output$cache_status <- renderText(paste0("Cache entries: ", llm_cache_size()))

  # Bumped after save/delete so the sessions table refreshes.
  sessions_refresh <- reactiveVal(0)
  sessions_meta <- reactive({ sessions_refresh(); list_session_meta() })

  output$sessions_table <- renderDT({
    m <- sessions_meta()
    if (nrow(m) == 0) {
      return(datatable(data.frame(Message = "No saved debates yet."),
                       rownames = FALSE, options = list(dom = "t")))
    }
    disp <- data.frame(Name = m$name, Topic = substr(m$topic, 1, 60), Saved = m$saved_at,
                       Rounds = m$rounds, Agents = m$agents,
                       `Cost $` = round(m$cost, 4),
                       check.names = FALSE, stringsAsFactors = FALSE)
    datatable(disp, selection = "single", rownames = FALSE,
              options = list(dom = "tp", pageLength = 6))
  })

