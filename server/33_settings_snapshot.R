# server/33_settings_snapshot.R -- the settings snapshot.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- settings snapshot (R/settings_snapshot.R) -------------------------------------
  # Every setting of every tab, plus what the tabs do not show, as text -- for
  # finding out why a debate project went wrong. Never a key or an email.
  SNAP_TAB_MAP <- tryCatch(snapshot_tab_map(app_ui_lines(APP_DIR), APP_TABS), error = function(e) character(0))
  snapshot_now <- function(reason = "downloaded from Settings") {
    vals <- isolate(reactiveValuesToList(input))
    ui <- isolate(rv$ui_keys) %||% list()
    key_lines <- vapply(cfg$providers, function(p) {
      kn <- p$key_name %||% p$id
      src <- if (!isTRUE(p$needs_key)) "needs no key"
             else if (nzchar(Sys.getenv(p$key_env %||% ""))) "key set (environment variable)"
             else if (nzchar(ui[[kn]] %||% "")) "key set (typed, loaded or remembered this session)"
             else if (nzchar((if (exists("API_KEYS")) API_KEYS else list())[[kn]] %||% "")) "key set (keys file)"
             else "no key"
      sprintf("%-12s %s; default model %s; chosen %s", p$id, src, p$default_model %||% "?", model_for(p$id) %||% "(default)")
    }, "")
    ag <- isolate(rv$agents) %||% list()
    agent_lines <- if (length(ag)) vapply(seq_along(ag), function(k) { a <- ag[[k]]
      sprintf("%d. %s -- role %s; provider %s (model %s); reasoning %s; evidence %s; rules %s%s",
              k, a$name %||% "?", a$role %||% "?", a$provider %||% "?", model_for(a$provider %||% "") %||% "default",
              a$reasoning %||% "?", a$evidence %||% "?", if (isTRUE(a$apply_rules)) (if (nzchar(a$rules %||% "")) "own" else "the Planner's") else "none",
              if (isTRUE(a$seeded)) " (placeholder roster)" else "") }, "") else "(no participants yet)"
    pl <- isolate(rv$plan)
    plan_lines <- if (is.null(pl)) "(no plan yet)" else
      c(sprintf("panel design %s; source %s; recommended mode %s, moderator %s; %d experts; %d dimensions; %d questions",
                pl$panel %||% "?", pl$source %||% "?", pl$recommended_mode %||% "?", pl$recommended_moderator %||% "?",
                length(pl$experts), length(pl$dimensions), length(pl$debate_questions)))
    hist <- isolate(rv$history) %||% list()
    cae <- isolate(rv$cae); rca <- isolate(rv$rca); prb <- isolate(rv$prob); inv <- isolate(rv$inv)
    running <- names(Filter(Negate(is.null), isolate(jobs$list) %||% list()))
    work_lines <- c(
      sprintf("debate id %s; %d turns over %d round(s); running now: %s", isolate(rv$debate_id) %||% "(none)", length(hist),
              length(unique(vapply(hist, function(h) as.integer(h$round %||% NA), 0L))), if (isTRUE(isolate(rv$running))) "yes" else "no"),
      sprintf("consensus: %s; claim adjudication: %s", if (is.null(isolate(rv$consensus))) "no" else "yes",
              if (cae_present(cae)) sprintf("%d claims", length(cae$claims)) else "no"),
      sprintf("Root Cause: %s", if (rca_present(rca)) sprintf("%d effects, %d analysed", length(rca$effects), length(rca$analyses)) else "no"),
      sprintf("Problem definition: %s", if (prob_analysed(prb)) sprintf("\u201c%s\u201d, %d round(s)%s", substr(prb$analysis$statement, 1, 90),
              length(prb$iterations %||% list()), if (nzchar(prb$name %||% "")) paste0(", saved as ", prb$name) else "") else "no"),
      sprintf("Invention run: %s", if (inv_present(inv)) sprintf("%s, %d ideas", inv$type %||% "?", length(inv$ideas %||% list())) else "no"),
      sprintf("background jobs running: %s", if (length(running)) paste(running, collapse = ", ") else "none"))
    prefs <- tryCatch(read_ui_prefs()$visible_tabs, error = function(e) character(0))
    header <- c(sprintf("Written: %s (%s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), reason),
                sprintf("App: %s", snapshot_app_version(APP_DIR)),
                sprintf("R %s.%s on %s; shiny %s, bslib %s, htmltools %s, httr2 %s", R.version$major, R.version$minor,
                        utils::sessionInfo()$running %||% R.version$platform, utils::packageVersion("shiny"), utils::packageVersion("bslib"),
                        utils::packageVersion("htmltools"), utils::packageVersion("httr2")),
                sprintf("arXiv lookups: %s", if (source_arxiv_on()) "on" else "off"))
    snapshot_text(vals, SNAP_TAB_MAP, tabs = APP_TABS, header = header,
                  sections = list(`Providers and keys (never the keys themselves)` = key_lines, `Participants (the roster)` = agent_lines,
                                  `Plan` = plan_lines, `The work so far` = work_lines,
                                  `Tabs shown` = if (length(prefs)) paste(prefs, collapse = ", ") else "(all)",
                                  `Configuration files` = snapshot_config_files(CONFIG_DIR)))
  }
  output$dl_settings <- downloadHandler(
    filename = function() out_filename("Settings", "txt"),
    content = function(file) { ensure_writable(file); writeLines(snapshot_now("downloaded from Settings"), file, useBytes = TRUE) })
  # Written by the app itself when a deliberation starts: the exact settings of that run.
  snapshot_save <- function(reason, tag) {
    d <- snapshot_dir(APP_DIR)
    f <- file.path(d, paste0("settings_", gsub("[^A-Za-z0-9_-]", "_", tag), ".txt"))
    ok <- tryCatch({ dir.create(d, recursive = TRUE, showWarnings = FALSE); writeLines(snapshot_now(reason), f, useBytes = TRUE); TRUE },
                   error = function(e) { log_event("WARN", paste("Settings snapshot not written:", conditionMessage(e))); FALSE })
    if (ok) log_event("INFO", paste0("Settings snapshot written: ", f))
    invisible(if (ok) f else NULL)
  }

