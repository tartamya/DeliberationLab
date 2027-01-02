# ui/05_workbench.R -- the Workbench tab. app.R puts the parts together into the page.

# ---- Workbench ----------------------------------------------------------
# Runs a saved dependency map bottom-up: one debate per node, in resolution
# order, each verdict handed to the debates that depend on it. Runs in a
# background R process (R/workbench.R) so the app stays usable.
UI_PARTS$workbench <- nav_panel(
  "Workbench", icon = icon("sitemap"),
  layout_columns(
    col_widths = c(4, 8),
    card(
      card_header("1. Map and settings"),
      card_body(
        fillable = FALSE,
        selectInput("wb_map", "Saved map", choices = NULL, width = "100%"),
        actionButton("wb_refresh", "Refresh list", icon = icon("rotate"), class = "btn-sm"),
        uiOutput("wb_map_info"),
        selectizeInput("wb_providers", "Debater providers (dealt round-robin across seats)",
                       choices = NULL, multiple = TRUE, width = "100%"),
        layout_columns(col_widths = c(6, 6),
          selectInput("wb_meta_provider", "Moderator / synthesis provider", choices = NULL),
          selectInput("wb_meta_model", "Model", choices = NULL)),
        checkboxInput("wb_prereqs", "Debate the prerequisite questions too", value = TRUE),
        checkboxInput("wb_rules", "Apply the critical rules (Planner tab)", value = TRUE),
        checkboxInput("wb_problem", "Give every question the Problem tab's definition as background", value = TRUE),
        uiOutput("wb_problem_note"),
        helpText("Max tokens, temperature, reasoning effort and response language follow the sidebar. ",
                 "Prefer a non-reasoning model for moderator and synthesis."),
        uiOutput("wb_estimate"),
        actionButton("wb_run", "Run workbench", icon = icon("play"), class = "btn-primary"),
        actionButton("wb_resume", "Resume last run", class = "btn-sm"),
        actionButton("wb_stop", "Stop", icon = icon("stop"), class = "btn-sm btn-danger")
      )
    ),
    card(
      card_header("2. Progress"),
      card_body(
        fillable = FALSE,
        uiOutput("wb_status"),
        visNetworkOutput("wb_map_view", height = "480px")
      )
    )
  ),
  card(
    card_header("3. Verdicts"),
    card_body(
      fillable = FALSE,
      uiOutput("wb_summary"),
      helpText("Select a row for the full verdict."),
      DTOutput("wb_nodes"),
      uiOutput("wb_node_detail"),
      br(),
      actionButton("wb_report_save", "Save PDF report", icon = icon("file-pdf"), class = "btn-sm"),
      downloadButton("wb_report_dl", "Download PDF report", class = "btn-sm")
    )
  )
)
