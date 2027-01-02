# ui/08_debate_setup.R -- the Debate Setup tab. app.R puts the parts together into the page.

# ---- Debate Setup -------------------------------------------------------
UI_PARTS$debate_setup <- nav_panel(
  "Debate Setup", icon = icon("sliders"),
  layout_columns(
    col_widths = c(6, 6),
    card(card_header("Model per active provider"),
         card_body(
           p(class = "text-muted", "Overrides the provider default from providers.json for this run."),
           uiOutput("model_selectors"))),
    card(card_header("Run summary"),
         card_body(uiOutput("setup_summary"),
                   uiOutput("ram_status"),
                   uiOutput("local_server_status"),
                   br(),
                   uiOutput("run_gate2"),
                   actionButton("run_discussion2", "Run Deliberation", class = "btn-primary"),
                   br(), br(),
                   actionButton("stop_discussion2", "Stop deliberation", class = "btn-danger", icon = icon("stop")),
                   helpText("Stops after the turn in progress; the turns so far are kept."),
                   hr(),
                   textInput("session_name2", "Save as", value = "",
                             placeholder = "blank = <debate title>_<date-time>"),
                   actionButton("btn_save_session2", "Save current debate", class = "btn-sm"),
                   helpText("Saves the full configuration + results (same as Home → Saved debates).")))
  ),
  card(
    card_header(
      div(style = "display:flex; justify-content:space-between; align-items:center;",
          span("Run log — errors & warnings during deliberation (newest first)"),
          actionButton("clear_run_log", "Clear", class = "btn-sm"))
    ),
    card_body(
      uiOutput("run_log_summary"),
      div(class = "run-log", uiOutput("run_log"))
    )
  )
)
