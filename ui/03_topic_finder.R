# ui/03_topic_finder.R -- the Topic Finder tab. app.R puts the parts together into the page.

# ---- Topic Finder -------------------------------------------------------
# Document -> ten ranked, debatable issues -> a saved bank of debate topics.
# Sits before the Planner because it feeds it: "Use as debate topic" fills
# the Planner's topic and problem details. Logic lives in R/topic_finder.R.
UI_PARTS$topic_finder <- nav_panel(
  "Topic Finder", icon = icon("file-lines"),
  layout_columns(
    col_widths = c(4, 8),
    card(
      card_header("1. Document"),
      card_body(
        fillable = FALSE,
        fileInput("tf_file", "PDF, Word (.docx) or text file",
                  accept = c(".pdf", ".docx", ".txt", ".md")),
        textAreaInput("tf_focus", "Focus (optional)", rows = 2, width = "100%",
                      placeholder = "e.g. implications for Indian small businesses"),
        # Chosen here, independently of the sidebar's Planner/Moderator/Synthesis
        # provider: extraction is a one-off job and may suit a different model.
        layout_columns(col_widths = c(6, 6),
          selectInput("tf_provider", "Provider", choices = NULL),
          selectInput("tf_model", "Model", choices = NULL)),
        checkboxInput("tf_fallback", "If this provider fails, try other providers", value = FALSE),
        uiOutput("tf_job_status"),
        # A ceiling, not a quota: the model returns fewer if the document
        # does not support that many genuinely debatable issues.
        radioButtons("tf_shape", "Output",
                     choices = c("Ranked list" = "list", "Dependency map" = "map"), inline = TRUE),
        selectInput("tf_n", "Issues to find (at most)", choices = TOPIC_N_CHOICES,
                    selected = TOPIC_N_ISSUES, width = "180px"),
        checkboxInput("tf_deep", "Deep Read: read the whole document in sections (one AI call per section, then a merge)",
                      value = FALSE),
        conditionalPanel("input.tf_shape == 'map'",
          helpText("Map: up to ", MAP_MAX_TOP, " top issues, each with up to ", MAP_SUBS_PER_ISSUE,
                   " prerequisite questions (factual ones included), their kinds, and the order to settle them.")),
        tags$div(actionButton("tf_extract", "Extract debatable issues", class = "btn-primary")),
        helpText("Prefer a non-reasoning model (e.g. deepseek-chat, mistral-small-latest): ",
                 "reasoning models can spend the whole budget thinking and return nothing. ",
                 "Long documents are sampled across their whole length. Legacy .doc files: save as .docx first."),
        uiOutput("tf_doc_info")
      )
    ),
    card(
      card_header("2. Ranked issues"),
      card_body(
        fillable = FALSE,
        helpText("Ranked by importance, each with a suggested debate structure. Select the rows to keep, ",
                 "then save them as debate topics. 'Passage located' checks that each issue's supporting ",
                 "passage occurs in the document's extracted text; 'not located' can be a text-extraction fault."),
        # The document's date travels with the topics, so relative time phrases in
        # it count from that date, not from today (fix 2, 2026-12-28).
        layout_columns(col_widths = c(4, 8),
          textInput("tf_doc_date", "Document written (year or date)", placeholder = "e.g. 1989"),
          div(class = "small text-muted", style = "padding-top:1.9rem;", "Filled in from the document when it states it; correct it if needed.")),
        uiOutput("tf_extraction_warn"),
        DTOutput("tf_issues"),
        br(),
        actionButton("tf_save", "Save selected as debate topics", class = "btn-sm btn-primary"),
        actionButton("tf_define", "Define this problem", icon = icon("crosshairs"), class = "btn-sm"),
        actionButton("tf_restructure", "Suggest structures again", class = "btn-sm"),
        actionButton("tf_report_save", "Save PDF report", icon = icon("file-pdf"), class = "btn-sm"),
        downloadButton("tf_report_dl", "Download PDF report", class = "btn-sm"),
        uiOutput("tf_issue_details")
      )
    )
  ),
  # Rendered only once a map exists (Output: Dependency map).
  uiOutput("tf_map_card"),
  card(
    card_header("3. Debate topics"),
    card_body(
      fillable = FALSE,
      helpText("Saved topics are kept across sessions. 'Use as debate topic' fills the Planner's ",
               "topic and problem details, then opens the Planner. 'Define this problem' (here or on a ranked issue) ",
               "sends one issue to the Problem tab first, to be defined precisely before it is debated."),
      DTOutput("tf_bank"),
      br(),
      actionButton("tf_use", "Use as debate topic", class = "btn-sm btn-primary"),
      actionButton("tf_define_bank", "Define this problem", icon = icon("crosshairs"), class = "btn-sm"),
      actionButton("tf_delete", "Delete selected", class = "btn-sm btn-danger")
    )
  )
)
