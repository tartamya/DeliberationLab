# server/02_jobs_keys_tabs.R -- background jobs, keys reloaded while the app runs, the tabs shown, job status lines.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- background jobs (R/bg_jobs.R) ---------------------------------------
  # Long AI work runs in its own R process so the app stays usable: one job per
  # kind ("tf" = Topic Finder, "cae" = claim adjudication). Polled once a
  # second; on completion its handler gets bg_status() and applies the result.
  jobs <- reactiveValues(list = list(), progress = list())
  job_handlers <- new.env()
  # Spoken announcements (R/speech.R), unless switched off in Settings.
  announce <- function(text) if (!identical(isolate(input$speak_stages), FALSE)) speak_loudly(text)
  observeEvent(input$speak_test, {
    if (!speech_available()) { showNotification("Speech is not available on this system.", type = "warning"); return() }
    speak_loudly("The Deliberation Lab will announce completed stages like this.")
  })
  # ---- keys added or removed while the app runs ------------------------------
  # Providers with a usable key, re-read whenever keys.txt was reloaded: every
  # provider list and fallback order goes through this.
  keyed_now <- function() { rv$keys_rev; available_providers(cfg, rv$ui_keys) }
  # Reacts to a reload of the FILE only -- a key typed in Settings has its own
  # handler -- comparing the file's keys before and after, with this session's typed keys.
  keys_version_seen <- KEYS_STATE$version
  observe({
    invalidateLater(3000, session)
    refresh_api_keys()                                   # shared by all sessions; cheap when nothing changed
    if (identical(KEYS_STATE$version, keys_version_seen)) return()
    keys_version_seen <<- KEYS_STATE$version
    ui <- isolate(rv$ui_keys)
    was <- available_providers(cfg, ui, file_keys = KEYS_STATE$previous)
    now_av <- available_providers(cfg, ui)
    added <- setdiff(now_av, was); removed <- setdiff(was, now_av)
    rv$keys_rev <- isolate(rv$keys_rev) + 1
    # A new key ticks its provider by the start-up rule (opt-in ones stay unticked);
    # a removed key unticks its provider, which could no longer answer.
    cur <- isolate(input$active_providers) %||% character(0)
    updateCheckboxGroupInput(session, "active_providers",
                             selected = union(setdiff(cur, removed), setdiff(added, OPT_IN_PROVIDERS)))
    lab <- function(ids) paste(vapply(ids, function(p) provider_by_id(cfg, p)$label %||% p, ""), collapse = ", ")
    msg <- paste0("Keys reloaded from .secrets/keys.txt.",
                  if (length(added)) paste0(" Now available: ", lab(added), ".") else "",
                  if (length(removed)) paste0(" No longer available: ", lab(removed), ".") else "")
    log_event("INFO", msg); showNotification(msg, type = "message", duration = 10)
  })
  # ---- tabs shown (R/ui_prefs.R) -------------------------------------------
  # At start: the saved choice goes into the checkboxes and the other tabs are
  # hidden. Each change is applied at once and saved for the next start.
  apply_tabs <- function(show) for (t in OPTIONAL_TABS) if (t %in% show) nav_show("navbar", t) else nav_hide("navbar", t)
  local({
    saved <- read_ui_prefs()$visible_tabs
    updateCheckboxGroupInput(session, "visible_tabs", selected = saved)
    apply_tabs(saved)
  })
  observeEvent(input$visible_tabs, {
    show <- input$visible_tabs %||% character(0)
    apply_tabs(show)
    if (!isTRUE(write_ui_prefs(show))) showNotification("Could not save the tab choice; it applies to this session only.", type = "warning")
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  for (pr in names(TAB_PRESETS)) local({
    p <- pr
    observeEvent(input[[paste0("tabs_", p)]], updateCheckboxGroupInput(session, "visible_tabs", selected = TAB_PRESETS[[p]]))
  })
  # Go to a tab, showing it first if it is hidden (the app moves the user to the
  # Planner and to Participants itself).
  go_tab <- function(tab) {
    if (tab %in% OPTIONAL_TABS && !tab %in% (isolate(input$visible_tabs) %||% character(0))) {
      nav_show("navbar", tab)
      showNotification(paste0("The ", tab, " tab was hidden; it is shown for now. Tick it in Settings > Tabs to show to keep it."), type = "message")
    }
    nav_select("navbar", tab)
  }

  job_stage <- new.env()                              # last announced-stage key per job kind
  job_running <- function(kind) !is.null(jobs$list[[kind]])
  job_last <- new.env()                                # the job each kind finished last (record_job_usage)
  job_finish <- function(kind, job, st = bg_status(job)) {
    job_last[[kind]] <- job
    # Spoken: the job's end -- not when the user cancelled it.
    lab <- job$label %||% isolate(jobs$list[[kind]])$label %||% "Background job"
    if (identical(st$state, "done")) announce(paste0(lab, " complete."))
    else if (identical(st$state, "failed")) announce(paste0(lab, " failed."))
    if (exists(kind, envir = job_stage, inherits = FALSE)) rm(list = kind, envir = job_stage)
    l <- jobs$list; l[[kind]] <- NULL; jobs$list <- l
    pr <- jobs$progress; pr[[kind]] <- NULL; jobs$progress <- pr
    h <- job_handlers[[kind]]
    if (exists(kind, envir = job_handlers, inherits = FALSE)) rm(list = kind, envir = job_handlers)
    bg_cleanup(job)
    # A job that failed or was cancelled was still billed for the calls it made:
    # bring its ledger rows into the debate's meter and the Run log too (a
    # finished job's handler does this itself, with its own fallback).
    if (!identical(st$state, "done")) tryCatch(record_job_usage(kind, list()), error = function(e)
      log_event("WARN", paste0("Could not read a stopped job's usage from the ledger: ", conditionMessage(e))))
    if (is.function(h)) tryCatch(h(st), error = function(e)
      log_event("ERROR", paste0("Applying a background result failed: ", conditionMessage(e))))
  }
  job_start <- function(kind, task, args, secrets, label, on_done) {
    if (job_running(kind)) {
      busy <- isolate(jobs$list[[kind]])$label %||% "Another job"
      showNotification(paste0(busy, " is still running: wait for it, or cancel it, before starting ", tolower(label), "."), type = "warning")
      return(FALSE)
    }
    # The job's AI calls go to the strict ledger under its debate / invention run / Topic Finder.
    uctx <- usage_ctx_for(switch(kind, inv = "invention", tf = "topic", rca = "root cause analysis", hyp = "hypotheses", opt = "options", prob = "problem definition", "claim adjudication"))
    job <- tryCatch(bg_start(task, args, secrets, app_dir = APP_DIR, label = label, usage_ctx = uctx), error = function(e) e)
    if (inherits(job, "error")) {
      showNotification(paste0("Could not start ", label, ": ", conditionMessage(job)), type = "error"); return(FALSE)
    }
    job_handlers[[kind]] <- on_done
    if (!is.null(job$sync_result)) { job_finish(kind, job); return(TRUE) }   # DELIB_BG_SYNC (tests)
    l <- jobs$list; l[[kind]] <- job; jobs$list <- l
    log_event("INFO", paste0(label, " started in the background."))
    TRUE
  }
  # A closed tab -- closed, reloaded, or its connection lost -- cannot get its
  # session back, and nothing it computes is saved without a button press: its
  # background jobs are cancelled at once (each is an R process of about 85 MB, measured 2026-12-28,
  # still calling paid APIs), and a running deliberation stops at its next turn
  # (run_round / run_seat / round_tail check session_closed()). The Workbench is
  # left to finish: it writes its answers to disk and can resume. (Memory
  # review, 2026-12-28.)
  session_closed <- function() isTRUE(tryCatch(session$isClosed(), error = function(e) FALSE))
  session$onSessionEnded(function() {
    l <- isolate(jobs$list)
    for (kind in names(l)) {
      try(bg_cancel(l[[kind]]), silent = TRUE); try(bg_cleanup(l[[kind]]), silent = TRUE)
      message("Deliberation Lab: the tab closed -- background job '", l[[kind]]$label %||% kind, "' cancelled.")
    }
    if (isTRUE(isolate(rv$running))) message("Deliberation Lab: the tab closed -- its deliberation stops at the next turn.")
  })
  job_cancel <- function(kind) {
    job <- isolate(jobs$list[[kind]]); if (is.null(job)) return(invisible())
    bg_cancel(job); job_finish(kind, job, list(state = "cancelled", elapsed = 0))
  }
  observe({
    if (!length(jobs$list)) return()
    invalidateLater(1000, session)
    for (kind in names(jobs$list)) {
      job <- jobs$list[[kind]]
      st <- bg_status(job)
      if (identical(st$state, "running")) {
        pr <- isolate(jobs$progress); pr[[kind]] <- st; jobs$progress <- pr
        # An Invention run's stages are announced as each one ends (R/speech.R).
        if (identical(job$label, "Invention run")) {
          now <- inv_stage_of(st$progress); was <- job_stage[[kind]] %||% ""
          if (nzchar(now) && !identical(now, was)) {
            if (was %in% names(INV_STAGE_SPEECH)) announce(INV_STAGE_SPEECH[[was]])
            job_stage[[kind]] <- now
          }
        }
      }
      else isolate(job_finish(kind, job, st))
    }
  })
  # A status line with a Cancel button, while a job of this kind runs.
  job_status_ui <- function(kind, label) {
    if (!job_running(kind)) return(NULL)
    label <- jobs$list[[kind]]$label %||% label
    st <- jobs$progress[[kind]] %||% list(progress = "", elapsed = 0)
    msg <- st$progress %||% ""
    div(class = "job-status",
        tags$b(label, ": "), if (nzchar(msg)) msg else "starting...",
        span(class = "job-status-elapsed", sprintf(" (%d s; the app stays usable)", as.integer(st$elapsed %||% 0))),
        actionButton(paste0("cancel_job_", kind), "Cancel", class = "btn-sm btn-outline-secondary", style = "margin-left:8px;"),
        job_progress_bar(msg))
  }
  # The bar under a job's status line: the fraction when the step says "k of n"
  # ("seat 2 of 6", "idea 7 of 18"), else a moving striped bar for a single step
  # (drafting a brief) -- so the user can see the job is alive either way.
  job_progress_bar <- function(msg) {
    m <- regmatches(msg, regexec("([0-9]+) of ([0-9]+)", msg))[[1]]
    frac <- if (length(m) == 3 && as.numeric(m[3]) > 0) min(1, as.numeric(m[2]) / as.numeric(m[3])) else NA
    div(class = "progress job-progress", role = "progressbar",
        div(class = if (is.na(frac)) "progress-bar progress-bar-striped progress-bar-animated" else "progress-bar",
            style = sprintf("width:%d%%;", if (is.na(frac)) 100L else max(3L, as.integer(round(100 * frac))))))
  }
  observeEvent(input$cancel_job_tf,  { job_cancel("tf");  showNotification("Topic Finder stopped.", type = "message") })
  observeEvent(input$cancel_job_cae, {
    lab <- isolate(jobs$list[["cae"]])$label %||% "Claim adjudication"
    job_cancel("cae"); showNotification(paste(lab, "stopped."), type = "message") })
  output$tf_job_status  <- renderUI(job_status_ui("tf", "Topic Finder"))
  output$cae_job_status <- renderUI(job_status_ui("cae", "Claim adjudication"))

  reasoning_effort <- reactive(REASONING_EFFORT_LEVELS[input$reasoning_effort_idx])
  output$reasoning_effort_label <- renderText(paste0("Level: ", tools::toTitleCase(reasoning_effort())))

