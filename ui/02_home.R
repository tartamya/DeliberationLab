# ui/02_home.R -- the Home tab. app.R puts the parts together into the page.

# ---- Home ---------------------------------------------------------------
UI_PARTS$home <- nav_panel(
  "Home", icon = icon("house"),
  layout_columns(
    col_widths = c(8, 4),
    card(
      card_header("Generic Multi-LLM Deliberation Laboratory"),
      card_body(
        p("Run structured intellectual deliberations among multiple LLM agents ",
          "(OpenAI, Claude, Grok, Sarvam, Gemini, Celeris, Mistral, DeepSeek, GLM, Perplexity, or a local or other OpenAI-compatible server)."),
        tags$ol(
          tags$li(strong("Topic Finder (optional):"), " upload a PDF, Word or text file; get up to 20 ranked debatable issues, or a map of the questions they depend on, and save the ones you want as debate topics."),
          tags$li(strong("Problem (optional):"), " define a messy problem precisely first -- ambiguities, hidden assumptions, symptoms vs the problem, scope, measurable success criteria -- and send the precise statement to the Planner."),
          tags$li(strong("Planner:"), " enter a topic; the planner infers dimensions, experts, questions, a debate mode and a moderator."),
          tags$li(strong("Participants:"), " build the roster from the plan, or design agents by hand."),
          tags$li(strong("Debate Setup / sidebar:"), " choose mode, moderator, objective, rounds and models."),
          tags$li(strong("Prompt Preview:"), " inspect the exact prompt any agent will receive."),
          tags$li(strong("Live Debate:"), " run it; watch turns, confidence and moderation stream in."),
          tags$li(strong("Knowledge Graph / Consensus:"), " the moderator's notes, the synthesis, the adjudicated claims and the argument map."),
          tags$li(strong("Root Cause:"), " list the effects the debate raised -- problems, risks, weaknesses, disagreements -- and analyse their causes."),
          tags$li(strong("Hypotheses:"), " test competing explanations against the evidence, then approve the diagnosis."),
          tags$li(strong("Invention / Options:"), " generate and check ideas; compare the interventions against your criteria, then approve one."),
          tags$li(strong("Export:"), " the transcript and every report, alone or as a bundle.")
        ),
        p(class = "text-muted",
          "Everything is config-driven: add a provider, role, mode, dimension or output format ",
          "by editing config/*.json -- no R changes for the common cases.")
      )
    ),
    card(
      card_header("Status"),
      card_body(uiOutput("home_status"))
    )
  ),
  # Where the current project stands, step by step (R/project_status.R; the
  # user's request, 2026-12-27). A saved debate selected below is loaded as the
  # current one, so this shows the selected project.
  card(
    card_header(class = "d-flex justify-content-between align-items-center",
                span(icon("list-check"), " Project status"),
                # A clean slate for the next problem (the user's request, 2026-12-28)
                actionButton("fresh_open", "Start a new problem", icon = icon("broom"), class = "btn-sm btn-outline-secondary")),
    card_body(fillable = FALSE, tags$style(HTML(PS_CSS)), uiOutput("project_status"))
  ),
  # Saved debates lives here rather than in Settings: loading a past debate is
  # a starting action, not a configuration one. fillable=FALSE so a long
  # sessions table pushes the buttons down instead of flexing over them.
  card(
    card_header("Saved debates"),
    card_body(
      fillable = FALSE,
      p(class = "text-muted", "Saves the full configuration (providers, mode, moderator, ",
        "objective, rounds, tokens, dimensions, models) AND all results (agents, plan, ",
        "transcript, knowledge graph, analytics, consensus, cost)."),
      textInput("session_name", "Name", value = "",
                placeholder = "blank = <debate title>_<date-time>"),
      actionButton("btn_save_session", "Save current debate", class = "btn-sm btn-primary"),
      hr(),
      helpText("Select a saved debate, then Load or Delete."),
      DTOutput("sessions_table"),
      br(),
      actionButton("btn_load_session", "Load selected", class = "btn-sm"),
      actionButton("btn_delete_session", "Delete selected", class = "btn-sm btn-danger")
    )
  )
)
