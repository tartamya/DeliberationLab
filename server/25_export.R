# server/25_export.R -- the Export tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # EXPORT
  # =========================================================================
  observeEvent(input$gen_export, {
    if (!length(rv$history)) return(step_block("There is no debate to format yet.", DELIB_STEPS))
    withProgress(message = "Generating output...", value = 0.5, {
      res <- synthesize_format(cfg, input$export_format, input$topic, rv$history, rv$kg, rv$analytics,
                               rv$plan, rv$consensus, input$meta_provider, meta_key(), use_cache = input$use_cache,
                               model = meta_model())
    })
    if (!isTRUE(res$ok)) {
      log_event("ERROR", paste("Export failed:", res$error))
      showNotification(paste("Export failed:", res$error), type = "error"); return()
    }
    rv$formatted_output <- res$text
    if (!is.null(res$model)) log_usage("export", input$meta_provider, res$model, res$usage, res$cached)
  })
  output$export_preview <- renderText({
    if (!nzchar(rv$formatted_output)) "Generate a format to preview it here." else
      substr(rv$formatted_output, 1, 6000)
  })
  output$dl_formatted <- downloadHandler(
    filename = function() {
      fmt <- cfg_find(cfg$output_formats, input$export_format)
      out_filename(paste0("Deliberation_", gsub("[^A-Za-z0-9]", "_", input$export_format)),
                   fmt$extension %||% "txt")
    },
    content = function(file) { ensure_writable(file)
      ext <- cfg_find(cfg$output_formats, input$export_format)$extension %||% "txt"
      out <- rv$formatted_output
      out <- switch(ext, md = billed_md(out, "deliberation"), txt = billed_text(out, "deliberation"), out)
      writeLines(out, file, useBytes = TRUE) })
  # Moderator-comments block for text/markdown transcripts, when requested.
  mod_comments <- function() if (isTRUE(input$include_moderator_in_transcript)) moderator_comments_text(rv$history) else ""
  incl_mod     <- function() isTRUE(input$include_moderator_in_transcript)

  observeEvent(input$copy_debate, {
    if (length(rv$history) == 0) { return(step_block("There is no debate to copy yet.", DELIB_STEPS)) }
    session$sendCustomMessage("clipboard_copy",
                              paste0(export_markdown(input$topic, rv$history), mod_comments()))
    showNotification("Debate transcript copied to clipboard.", type = "message")
  })
  output$dl_debate_pdf <- downloadHandler(
    filename = function() out_filename("Deliberation", "pdf"),
    content = function(file) {
      meta <- coord_meta()
      ok <- if (isTRUE(rv$running)) FALSE else
        tryCatch({ html_to_pdf(billed_html(debate_html(input$topic, rv$history, meta = meta, moderator = incl_mod()), "deliberation"), file); TRUE },
                 error = function(e) FALSE)
      if (!ok) {
        body_txt <- export_txt(rv$history)
        # "\f" starts the moderator comments on a fresh page in the text PDF.
        if (incl_mod()) body_txt <- paste0(body_txt, "\n\f\n", moderator_comments_text(rv$history))
        text_to_pdf(billed_text(body_txt, "deliberation"), file, title = paste("Deliberation:", input$topic), subtitle = meta)
      }
    })
  output$dl_txt <- downloadHandler(function() out_filename("Deliberation", "txt"), function(file) {
    ensure_writable(file)
    writeLines(billed_text(paste0(export_txt(rv$history), mod_comments()), "deliberation"), file) })
  output$dl_md  <- downloadHandler(function() out_filename("Deliberation", "md"), function(file) {
    ensure_writable(file)
    writeLines(billed_md(paste0(export_markdown(input$topic, rv$history), mod_comments()), "deliberation"), file, useBytes = TRUE) })
  output$dl_json <- downloadHandler(function() out_filename("Deliberation", "json"), function(file) {
    ensure_writable(file)
    writeLines(as.character(export_json(input$topic, rv$history, rv$kg, rv$analytics, rv$plan, rv$consensus)), file) })
  output$dl_csv <- downloadHandler(function() out_filename("Deliberation", "csv"), function(file) {
    ensure_writable(file)
    write.csv(export_csv_history(rv$history), file, row.names = FALSE) })

