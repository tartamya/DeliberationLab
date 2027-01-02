# ui/16_export.R -- the Export tab. app.R puts the parts together into the page.

# ---- Export -------------------------------------------------------------
UI_PARTS$export <- nav_panel(
  "Export", icon = icon("file-export"),
  layout_columns(
    col_widths = c(5, 7),
    card(card_header("Generate formatted output"), card_body(
      uiOutput("export_gate_box"),
      selectInput("export_format", "Format", choices = vocab_choices(CONFIG$output_formats)),
      actionButton("gen_export", "Generate", class = "btn-primary"),
      br(), br(),
      downloadButton("dl_formatted", "Download generated"),
      hr(),
      h6("Debate transcript"),
      checkboxInput("include_moderator_in_transcript",
                    "Append moderator comments at the end of the transcript", value = TRUE),
      actionButton("copy_debate", "Copy to clipboard", icon = icon("clipboard")),
      downloadButton("dl_debate_pdf", "PDF"),
      hr(),
      h6("Raw downloads"),
      downloadButton("dl_txt", "TXT"), downloadButton("dl_md", "Markdown"),
      downloadButton("dl_json", "JSON"), downloadButton("dl_csv", "CSV"),
      hr(),
      h6("Save full report bundle"),
      helpText("Writes transcript, consensus, plan, data and a reloadable copy",
               "into one dated folder under reports/, and logs it in reports/index.csv."),
      actionButton("btn_save_reports", "Save all reports to disk",
                   class = "btn-success", icon = icon("folder-open")))),
    card(card_header("Preview"), card_body(verbatimTextOutput("export_preview")))
  )
)
