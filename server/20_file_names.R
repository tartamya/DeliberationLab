# server/20_file_names.R -- file names, the coordinator line and the save-name boxes.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # Coordinator line shown under the heading of every exported PDF.
  coord_meta <- function() {
    c0 <- trimws(input$coordinator %||% "")
    if (nzchar(c0)) paste0("Debate coordinator: ", c0) else NULL
  }
  # Debate title sanitized for the filesystem ("" when blank/unusable).
  # Truncated so a paragraph-length title cannot push paths past Windows'
  # 260-character limit when combined with the sessions/Downloads directory.
  clean_title <- function() {
    t <- trimws(input$debate_title %||% "")
    t <- gsub("[^A-Za-z0-9_-]+", "_", t)
    t <- gsub("^_+|_+$", "", gsub("_+", "_", t))
    substr(t, 1, 60)
  }
  # Uniform output filenames: <prefix>_<debate title>_<date-time>.<ext>.
  # A blank title drops that segment.
  out_filename <- function(prefix, ext) {
    t <- clean_title()
    # Fall back to the topic so a download always carries an identifier even when
    # no explicit debate title was set (keeps download names descriptive -- #1).
    if (!nzchar(t)) {
      t <- gsub("[^A-Za-z0-9_-]+", "_", trimws(input$topic %||% ""))
      t <- substr(gsub("^_+|_+$", "", gsub("_+", "_", t)), 1, 60)
    }
    paste0(prefix, if (nzchar(t)) paste0("_", t) else "", "_",
           format(Sys.time(), "%Y-%m-%d_%H-%M"), ".", ext)
  }
  # Default saved-session name: <debate title>_<date-time> (Session_... when
  # no title is set), matching the download-filename scheme.
  session_default_name <- function() {
    t <- clean_title()
    paste0(if (nzchar(t)) t else "Session", "_", format(Sys.time(), "%Y-%m-%d_%H-%M"))
  }
  # The value last auto-filled into the save-name boxes. Tracked so we can
  # (a) refresh them when the debate title changes WITHOUT clobbering a name the
  # user typed, and (b) still treat an auto-filled name as "defaulted" at save
  # time, so it keeps the never-overwrite protection a blank field would get.
  session_name_auto <- reactiveVal("")

  # Debate title (Planner tab) -> the "Save as" boxes, so the name you will save
  # under is visible up front instead of hiding behind a placeholder. Clearing
  # the title clears the boxes again (restoring the placeholder hint).
  observeEvent(input$debate_title, {
    nm <- if (nzchar(clean_title())) session_default_name() else ""
    prev <- session_name_auto()
    for (id in c("session_name", "session_name2")) {
      cur <- trimws(input[[id]] %||% "")
      # Only touch a field the user has not customized (blank, or still holding
      # exactly what we put there last time).
      if (!nzchar(cur) || identical(cur, prev)) updateTextInput(session, id, value = nm)
    }
    session_name_auto(nm)
  }, ignoreInit = TRUE)
  # Plan to fold into the consensus report, when the checkbox is ticked.
  consensus_plan <- function() if (isTRUE(input$include_plan_in_consensus)) rv$plan else NULL
  # Debate-quality scorecard from the moderator/KG data (NULL until there's a run).
  dq <- reactive(if (length(rv$history) == 0) NULL else debate_quality(rv$history, rv$kg))
  # Live card on the Consensus tab (same markup used in the report).
  output$debate_quality_card <- renderUI({ q <- dq(); if (is.null(q)) return(NULL); quality_html(q) })

