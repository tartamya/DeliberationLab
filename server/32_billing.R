# server/32_billing.R -- the Billing tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Billing tab (R/billing.R) -------------------------------------------------------
  # The saved details fill the tab when it opens; every change is saved again
  # (prefs/billing.json). Each stage's report gets them under its title.
  bill_file <- billing_file(APP_DIR)
  bill_saved <- reactiveVal(billing_read(bill_file))
  bill_saved_at <- reactiveVal(NULL)
  bill_fill <- function(b) {
    for (k in names(BILL_STAGES)) updateNumericInput(session, paste0("bill_fee_", k), value = if (is.na(b$fees[[k]])) NA else b$fees[[k]])
    for (k in names(BILL_AUTHOR)) updateTextInput(session, paste0("bill_", k), value = b$author[[k]])
    updateTextAreaInput(session, "bill_requested_by", value = b$requested_by)
  }
  bill_fill(isolate(bill_saved()))
  bill_now <- reactive(billing_clean(list(
    fees = stats::setNames(lapply(names(BILL_STAGES), function(k) input[[paste0("bill_fee_", k)]]), names(BILL_STAGES)),
    author = stats::setNames(lapply(names(BILL_AUTHOR), function(k) input[[paste0("bill_", k)]]), names(BILL_AUTHOR)),
    requested_by = input$bill_requested_by)))
  # Saved as soon as the typing pauses, by the Save button, and when the page
  # closes. Nothing is written until the tab has shown the saved details (or the
  # user has changed something): the tab's first, empty values never overwrite the file.
  bill_ready <- reactiveVal(FALSE)
  bill_store <- function(b, quiet = TRUE) {
    if (identical(b, isolate(bill_saved()))) { if (!quiet) showNotification("Billing details saved.", type = "message"); return(invisible(TRUE)) }
    ok <- isTRUE(billing_write(b, bill_file))
    if (ok) { bill_saved(b); bill_saved_at(Sys.time()); if (!quiet) showNotification("Billing details saved.", type = "message") }
    else showNotification("The billing details could not be saved.", type = "error")
    invisible(ok)
  }
  bill_settled <- debounce(bill_now, 300)
  observeEvent(bill_settled(), {
    b <- bill_settled()
    if (!bill_ready()) { if (identical(b, bill_saved())) bill_ready(TRUE); return() }
    bill_store(b)
  })   # the first run counts too: with no saved details the empty tab already matches them
  observeEvent(input$bill_save, { bill_ready(TRUE); bill_store(bill_now(), quiet = FALSE) })
  session$onSessionEnded(function() {
    b <- tryCatch(isolate(bill_now()), error = function(e) NULL)
    if (!is.null(b) && isTRUE(isolate(bill_ready())) && !identical(b, isolate(bill_saved()))) billing_write(b, bill_file)
  })
  output$bill_status <- renderUI({
    at <- bill_saved_at()
    p(class = "small text-muted", if (is.null(at)) "Changes are saved automatically, on this computer only."
                                  else paste0("Saved automatically at ", format(at, "%H:%M:%S"), ", on this computer only."))
  })
  observeEvent(input$bill_import, {
    path <- input$bill_import$datapath[1] %||% ""; on.exit(if (nzchar(path)) unlink(path), add = TRUE)
    if (!nzchar(path) || !file.exists(path)) return()
    if (isTRUE(file.size(path) > 64 * 1024)) { showNotification("That file is too large to be a billing file.", type = "error"); return() }
    r <- billing_parse_text(readLines(path, warn = FALSE, encoding = "UTF-8"), bill_now())
    if (!r$read) { showNotification(paste0("Nothing usable in that file. ", paste(utils::head(r$problems, 3), collapse = "; ")), type = "error", duration = 10); return() }
    bill_ready(TRUE); bill_fill(r$billing)
    showNotification(paste0(r$read, " setting", if (r$read == 1) "" else "s", " imported.",
                            if (length(r$problems)) paste0(" Skipped: ", paste(utils::head(r$problems, 3), collapse = "; "),
                                                           if (length(r$problems) > 3) " ..." else "") else ""),
                     type = if (length(r$problems)) "warning" else "message", duration = 10)
  })
  output$bill_export <- downloadHandler(
    filename = function() out_filename("Billing", "txt"),
    content = function(file) writeLines(enc2utf8(billing_to_text(bill_now())), file, useBytes = TRUE))
  output$bill_preview <- renderUI({
    h <- billing_block_html(bill_now(), input$bill_preview_stage %||% "consensus")
    if (!nzchar(h)) p(class = "text-muted small", "Nothing to show yet: enter a fee, the author or the client.") else HTML(h)
  })
  # On every report: the block for its stage, under the title -- but not on a
  # placeholder ("No consensus generated", an empty transcript): nothing to bill.
  bill_stage_done <- function(stage) isolate(switch(stage,
    problem = prob_analysed(rv$prob), topic = !is.null(tf$issues) && nrow(tf$issues) > 0, planner = !is.null(rv$plan),
    deliberation = length(rv$history) > 0, consensus = !is.null(rv$consensus),
    rootcause = rca_present(rv$rca) && length(rv$rca$analyses) > 0, invention = inv_present(rv$inv), FALSE))
  bill_for <- function(stage, fmt) if (bill_stage_done(stage)) fmt(isolate(bill_now()), stage) else character(0)
  billed_html <- function(html, stage) with_billing(html, paste(bill_for(stage, billing_block_html), collapse = ""))
  billed_text <- function(text, stage) with_billing_text(text, bill_for(stage, billing_block_text))
  billed_md   <- function(md, stage) with_billing_md(md, bill_for(stage, billing_block_md))

