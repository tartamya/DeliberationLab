# ui/20_billing.R -- the Billing tab. app.R puts the parts together into the page.

# ---- Billing (R/billing.R; the user's design, 2026-12-25) -----------------
# Fees per stage (INR), the author and the client: every report of a stage
# carries them under its title. Saved in prefs/billing.json.
UI_PARTS$billing <- nav_panel(
  "Billing", icon = icon("indian-rupee-sign"),
  layout_columns(col_widths = c(6, 6),
    card(card_header("Fee per stage (INR)"), card_body(fillable = FALSE,
      p(class = "small text-muted", "The cost of each stage's report for the client. It appears under the report's title, in bold, ",
        "14 pt. Leave a stage empty for no cost line."),
      layout_columns(col_widths = c(6, 6),
        numericInput("bill_fee_problem", "Problem", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_topic", "Topic finding", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_planner", "Planner", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_deliberation", "Deliberation", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_consensus", "Consensus", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_rootcause", "Root Cause", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_hypotheses", "Hypotheses", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_invention", "Invention", value = NA, min = 0, step = 500, width = "100%"),
        numericInput("bill_fee_options", "Options", value = NA, min = 0, step = 500, width = "100%"),
        div()),
      p(class = "small text-muted", "Reports: Problem -> the problem definition; Topic finding -> the Topic Finder's issues report; ",
        "Planner -> the plan; Deliberation -> the transcript; Consensus -> the consensus; Root Cause -> the root cause analysis; ",
        "Hypotheses -> the hypothesis register; Invention -> the invention report (PDF and Markdown); Options -> the options report."))),
    card(card_header("Author and client"), card_body(fillable = FALSE,
      textInput("bill_name", "Author", width = "100%"),
      textInput("bill_organisation", "Organisation", width = "100%"),
      layout_columns(col_widths = c(6, 6),
        textInput("bill_email", "Email", width = "100%"),
        textInput("bill_phone", "Phone", width = "100%")),
      textAreaInput("bill_requested_by", "Report requested by (the client)", rows = 2, width = "100%"),
      div(actionButton("bill_save", "Save", icon = icon("floppy-disk"), class = "btn-sm btn-primary"), uiOutput("bill_status", inline = TRUE))))),
  layout_columns(col_widths = c(6, 6),
    card(card_header("Import or export"), card_body(fillable = FALSE,
      fileInput("bill_import", NULL, buttonLabel = "Import from a text file...", accept = c(".txt", "text/plain"), width = "100%"),
      downloadButton("bill_export", "Download as a text file", class = "btn-sm"),
      p(class = "small text-muted", style = "margin-top:8px;",
        "The downloaded file is the format to import: edit a copy for each client."))),
    card(card_header("How it looks on a report"), card_body(fillable = FALSE,
      selectInput("bill_preview_stage", "Report", choices = stats::setNames(names(BILL_STAGES), BILL_STAGES), selected = "consensus"),
      uiOutput("bill_preview"))))
)
