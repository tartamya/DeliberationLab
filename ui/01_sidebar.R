# ui/01_sidebar.R -- the sidebar shared by every tab: providers and the run controls. app.R puts the parts together into the page.

# ---- Persistent sidebar: core run controls, shared by every tab ---------
UI_PARTS$sidebar <- sidebar(
  width = 300,
  h5("Providers"),
  checkboxGroupInput("active_providers", "Active providers",
                     choices = provider_choices(CONFIG),
                     selected = DEFAULT_ACTIVE),
  actionButton("test_keys_sidebar", "Test keys and credits (turn off failing)",
               class = "btn-sm btn-outline-secondary", width = "100%"),
  uiOutput("key_test_result_sidebar"),
  selectInput("meta_provider", "Planner / Moderator / Synthesis provider",
              # Perplexity is omitted here: its web models aren't tuned for the
              # strict-JSON meta calls (it stays selectable as an agent provider).
              choices = local({ ch <- provider_choices(CONFIG); ch[ch != "perplexity"] }),
              # Planner, moderator and synthesis default to Mistral (the user's
              # choice): Sarvam broke the JSON of a plan on 2026-12-23. Then
              # Sarvam, then the first available provider.
              selected = META_DEFAULT_PROVIDER),
  # Its model. A model that does not think is preselected: thinking models
  # spend these structured jobs' whole budget reasoning and return nothing.
  selectInput("meta_model", "Planner / Moderator / Synthesis model", choices = NULL),
  hr(),
  # Claim Adjudication Engine during the run (step 2): after each round the
  # claims are recorded and challenges / answers are assigned into the next
  # round's turns; an independent judge rules at the end. Off by default.
  h5("Claim adjudication"),
  selectInput("cae_live_level", "During the debate",
              choices = c("Off" = "off", "Light (critical claims)" = "light",
                          "Standard (critical + material)" = "standard", "Thorough (all claims)" = "thorough"),
              selected = "off"),
  conditionalPanel("input.cae_live_level != 'off'",
    selectInput("cae_live_provider", "Judge (not on the panel)", choices = NULL),
    selectInput("cae_live_model", "Judge model", choices = NULL),
    uiOutput("cae_live_estimate")),
  hr(),
  h5("Run settings"),
  selectInput("mode", "Debate mode", choices = vocab_choices(CONFIG$debate_modes),
              selected = "Panel Discussion"),
  # What the selected mode is FOR -- the dropdown otherwise offers 16 bare
  # names and no way to choose between them without reading the config.
  uiOutput("mode_help"),
  selectInput("moderator", "Moderator", choices = vocab_choices(CONFIG$moderators),
              selected = "Neutral"),
  selectInput("objective", "Objective", choices = vocab_choices(CONFIG$objectives),
              selected = "Truth Seeking"),
  sliderInput("n_rounds", "Rounds", min = 1, max = 20, value = 2),   # default 2 (the user's choice, 2026-12-25)
  sliderInput("max_tokens", "Max tokens", min = 256, max = 8192, value = 4096, step = 256),
  uiOutput("token_warning"),
  sliderInput("temperature", "Temperature", min = 0, max = 1, value = 0.7, step = 0.05),
  sliderInput("reasoning_effort_idx", "Reasoning effort", min = 1,
              max = length(REASONING_EFFORT_LEVELS), value = 3, step = 1, ticks = FALSE),
  textOutput("reasoning_effort_label"),
  textInput("language", "Response language (optional)", value = ""),
  checkboxInput("auto_stop", "Auto-stop on novelty plateau", value = FALSE),
  checkboxInput("use_cache", "Cache LLM responses", value = TRUE),
  actionButton("shuffle_settings", "🎲 Shuffle settings", class = "btn-sm btn-outline-secondary", width = "100%"),
  hr(),
  uiOutput("run_gate"),
  actionButton("run_discussion", "Run Deliberation", class = "btn-primary", width = "100%"),
  br(), br(),
  actionButton("stop_discussion", "Stop deliberation", class = "btn-danger", width = "100%", icon = icon("stop")),
  helpText("Stops after the turn in progress; the turns so far are kept.")
)
