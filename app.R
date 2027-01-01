# =============================================================================
# GENERIC MULTI-LLM DELIBERATION LABORATORY
# =============================================================================
# A configuration-driven Shiny platform for structured multi-agent LLM
# deliberation. Nothing here knows anything topic-specific: the Planner infers
# the shape of each deliberation, and roles / reasoning styles / debate modes /
# dimensions / moderators / evidence types / output formats / providers all
# live in config/*.json.
#
# LAYERS:   Topic -> Planner -> Debate Engine -> Synthesis Engine
#
# This app.R is the INTEGRATION layer. Domain logic lives in R/*.R:
#   config_loader . llm_api . prompt_templates . planner . agent_factory
#   moderator . knowledge_graph . debate_engine . synthesis_engine . memory
#   ui_helpers
#
# Concurrency: cooperative-sequential. Agents speak in order (each sees prior
# turns); the server yields to Shiny between rounds via later::later() so the
# UI stays live and Stop works mid-run.
# =============================================================================

library(shiny)
library(bslib)
library(DT)
library(plotly)
library(visNetwork)
library(igraph)
library(later)
library(httr2)
library(jsonlite)
library(digest)

options(shiny.maxRequestSize = 30 * 1024^2)
APP_STARTED <- Sys.time()   # Call timings: "latest activity" counts only this run's calls
options(shiny.launch.browser = TRUE)

# Notifications stay up longer than Shiny's 5 s, which was too short to read
# the larger messages (www/custom.css): 7 s, and 10 s for warnings and errors.
# A call that sets its own duration -- including NULL, "until closed" -- keeps it.
showNotification <- function(ui, ..., duration, type = c("default", "message", "warning", "error")) {
  type <- match.arg(type)
  if (missing(duration)) duration <- if (type %in% c("warning", "error")) 10 else 7
  shiny::showNotification(ui, ..., duration = duration, type = type)
}
# ---- Source modules (order matters: config -> utils -> engines) -------------
APP_DIR    <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
if (!dir.exists(file.path(APP_DIR, "R"))) APP_DIR <- getwd()
CONFIG_DIR <- file.path(APP_DIR, "config")
# Root for saved report bundles (#2/#3). Fixed under the app folder so every
# debate's artifacts land in one predictable place.
REPORTS_DIR <- Sys.getenv("DELIB_REPORTS_DIR", unset = file.path(APP_DIR, "reports"))   # tests redirect it to a temporary folder

for (f in c("config_loader.R", "llm_api.R", "prompt_templates.R", "planner.R",
            "agent_factory.R", "moderator.R", "knowledge_graph.R", "debate_engine.R",
            "synthesis_engine.R", "integrity.R", "dimension_coverage.R", "methods_record.R", "memory.R", "ui_helpers.R", "reports.R",
            "topic_finder.R", "issue_map.R", "workbench.R",
            "claim_registry.R", "evidence_grader.R", "claim_adjudicator.R", "methodology_auditor.R", "invention_engine.R", "bg_jobs.R",
            "speech.R", "ui_prefs.R", "usage_ledger.R", "timings.R", "desktop.R", "rca_engine.R", "hypothesis_engine.R", "decision_log.R", "solution_evaluator.R", "problem_engine.R", "problem_structure.R", "resolution_check.R", "replicates.R", "argument_check.R", "tme_registry.R", "tme_recovery.R", "tme_estimate.R", "tme_quality.R", "tme_budget.R", "tme_dashboard.R", "tme_compress.R", "argument_map.R", "amap_cards.R", "project_status.R", "settings_snapshot.R", "billing.R", "provider_credits.R")) {
  # local = TRUE sources into THIS (the app's) environment. Under runApp the
  # app body runs in its own env, not globalenv -- so sourcing modules/secrets
  # here (rather than into globalenv with local = FALSE) is what lets
  # resolve_api_key() and the server see API_KEYS and the module functions.
  source(file.path(APP_DIR, "R", f), local = TRUE)
}
# Where this app's processes note a provider out of credits (R/provider_credits.R):
# one file per app process, in its own temporary folder.
if (!nzchar(Sys.getenv("DELIB_CREDITS_FILE"))) Sys.setenv(DELIB_CREDITS_FILE = file.path(tempdir(), "delib_credits.rds"))

# ---- Load configuration + secrets ------------------------------------------
CONFIG <- load_config(CONFIG_DIR)
# The ledger reader corrects pre-2026-12-23 Grok rows at today's rates (usage_correct_legacy).
.USAGE$pricing <- CONFIG$pricing

# API_KEYS resolution order (first hit wins):
#   1. .secrets/keys.txt        -- plain `provider=key` lines, hidden + git-ignored
#   2. config/secrets.R         -- legacy R file (still supported as a fallback)
#   3. config/secrets.example.R -- blank template (so the app still runs keyless)
# resolve_api_key() (below) additionally lets an environment variable or a key
# typed in the Settings tab override these at runtime.
API_KEYS <- list()
keys_txt <- file.path(APP_DIR, ".secrets", "keys.txt")
if (file.exists(keys_txt)) {
  API_KEYS <- read_keys_file(keys_txt)
} else if (file.exists(file.path(CONFIG_DIR, "secrets.R"))) {
  source(file.path(CONFIG_DIR, "secrets.R"), local = TRUE)
} else if (file.exists(file.path(CONFIG_DIR, "secrets.example.R"))) {
  source(file.path(CONFIG_DIR, "secrets.example.R"), local = TRUE)
}

# .secrets/keys.txt is re-read when it changes, so a key added (or removed) while
# the app runs takes effect without a restart. Checked at most every 2 seconds
# (a file-time look, nothing more); a file that vanishes -- e.g. mid-save by an
# editor -- leaves the keys as they were.
KEYS_STATE <- new.env()
KEYS_STATE$mtime <- if (file.exists(keys_txt)) file.mtime(keys_txt) else NA
KEYS_STATE$checked <- Sys.time()
KEYS_STATE$version <- 0L          # +1 on each reload; sessions compare it with the last one they saw
KEYS_STATE$previous <- list()     # the keys before the latest reload
#' TRUE when the keys were just reloaded from a changed keys.txt.
refresh_api_keys <- function(force = FALSE) {
  now <- Sys.time()
  if (!force && difftime(now, KEYS_STATE$checked, units = "secs") < 2) return(FALSE)
  KEYS_STATE$checked <- now
  if (!file.exists(keys_txt)) return(FALSE)
  mt <- file.mtime(keys_txt)
  if (!is.na(KEYS_STATE$mtime) && identical(mt, KEYS_STATE$mtime)) return(FALSE)
  fresh <- tryCatch(read_keys_file(keys_txt), error = function(e) NULL)
  if (is.null(fresh)) return(FALSE)
  # An empty file while keys are loaded is an editor caught mid-save (Notepad
  # empties the file, then writes it): keep the keys, and look again next time
  # (the file time is not recorded). Without this, every keyed provider would be
  # unticked and the opt-in ones (Claude, OpenAI...) would stay unticked.
  if (!length(fresh) && length(API_KEYS)) return(FALSE)
  KEYS_STATE$mtime <- mt
  KEYS_STATE$previous <- API_KEYS
  KEYS_STATE$version <- KEYS_STATE$version + 1L
  API_KEYS <<- fresh
  TRUE
}

# Resolve a provider's key: env var > runtime UI key > secrets file.
# `file_keys` defaults to the keys file's current contents (another set is only
# passed to compare availability before and after a reload).
resolve_api_key <- function(cfg, provider_id, ui_keys = list(), file_keys = NULL) {
  refresh_api_keys()
  if (is.null(file_keys)) file_keys <- if (exists("API_KEYS")) API_KEYS else list()
  prov <- provider_by_id(cfg, provider_id)
  if (is.null(prov)) return("")
  env_val <- if (nzchar(prov$key_env %||% "")) Sys.getenv(prov$key_env) else ""
  if (nzchar(env_val)) return(env_val)
  kn <- prov$key_name %||% provider_id
  if (!is.null(ui_keys[[kn]]) && nzchar(ui_keys[[kn]])) return(ui_keys[[kn]])
  if (!is.null(file_keys[[kn]]) && nzchar(file_keys[[kn]])) return(file_keys[[kn]])
  ""
}

# Keys remembered in the browser (Settings > API keys): store them in the
# page's localStorage, or -- with no keys -- remove the stored copy.
keys_browser_send <- function(session, keys) {
  if (length(keys)) session$sendCustomMessage("deliblab_keys_store", keys)
  else session$sendCustomMessage("deliblab_keys_forget", TRUE)
}

# Providers usable at startup (needs no key, or a key resolves). Drives the
# default Active Providers selection.
available_providers <- function(cfg, ui_keys = list(), file_keys = NULL) {
  Filter(function(id) {
    prov <- provider_by_id(cfg, id)
    !isTRUE(prov$needs_key) || nzchar(resolve_api_key(cfg, id, ui_keys, file_keys))
  }, provider_ids(cfg))
}

REASONING_EFFORT_LEVELS <- c("minimal", "low", "medium", "high")
# Order in which a failed seat or meta call is moved to another provider (cheapest
# first, as the user set it); GLM was added at the end on 2026-12-22. Keyed providers
# not listed come after, in config order; local servers and Perplexity never.
PROVIDER_PRIORITY <- c("deepseek", "mistral", "celeris", "claude", "openai", "glm")
# Minimum output budget below which a thinking-mode provider is likely to spend
# the whole allowance on hidden reasoning and return an EMPTY turn. Raised from
# 1000 to 2600 on 2026-11-20: in the 29 Aug run deepseek-reasoner, gpt-5.5 and
# sarvam-105b each burned ~2500 reasoning tokens at a 2500 budget and returned
# nothing, and at 1000 the guard warned about none of them.
THINKING_MIN_TOKENS <- 2600

# Providers enabled by default: those with a usable key, EXCLUDING `local`
# (needs_key = FALSE, but points at a localhost server that may not be
# running -- defaulting agents onto it would make every turn error) and also
# EXCLUDING `openai` and `claude` (left unchecked by default -- opt in when
# wanted). Each exclusion falls back gracefully if it would leave nothing:
# if only local / only openai+claude are available, they are used so the app
# always has a sensible default selection.
# Opt-in providers: never ticked automatically, at start or when a key appears.
OPT_IN_PROVIDERS <- c("local", "gpt4all", "openai", "claude", "perplexity")

# ---- Strict token/cost ledger (R/usage_ledger.R) -----------------------------
# llm_chat() records every request; in the app the row is held in the calling
# session's buffer until log_usage() labels it (call type, agent, round, debate).
.USAGE$route <- function(row) {
  dom <- shiny::getDefaultReactiveDomain()
  buf <- if (!is.null(dom)) dom$userData$usage_pending else NULL
  if (!is.environment(buf)) return(FALSE)
  buf$rows <- c(buf$rows, list(row))
  TRUE
}
# Calls that PREPARE the next debate: they count toward it, as "preparation".
PREP_CALL_TYPES <- c("planner", "role generation", "problem definition")   # the Problem tab prepares the next debate too
new_debate_id <- function() paste0("debate-", format(Sys.time(), "%Y%m%d-%H%M%S"), "-", sample(100:999, 1))
DEFAULT_ACTIVE <- local({
  av   <- available_providers(CONFIG)
  pref <- setdiff(av, c("local", "gpt4all"))   # local servers: opt-in (may be off)
  # openai/claude (premium) and perplexity (per-request web-search fee) are left
  # unchecked by default -- opt in when wanted.
  pref_no_premium <- setdiff(pref, OPT_IN_PROVIDERS)
  if (length(pref_no_premium)) pref_no_premium
  else if (length(pref)) pref
  else if (length(av)) av
  else provider_ids(CONFIG)[1]
})
# Planner / moderator / synthesis provider at start: Mistral (the user's choice),
# else Sarvam, else the first available provider.
META_DEFAULT_PROVIDER <- local({
  pick <- intersect(c("mistral", "sarvam"), DEFAULT_ACTIVE)
  if (length(pick)) pick[1] else DEFAULT_ACTIVE[1]
})

# =============================================================================
# UI
# =============================================================================
ui <- page_navbar(
  title = "Deliberation Lab",
  id = "navbar",
  theme = app_theme(),
  header = tagList(tags$head(
    # The argument map's cards and their few lines of JavaScript (R/amap_cards.R).
    tags$style(HTML(AMAP_CARDS_CSS)), tags$script(HTML(AMAP_CARDS_JS)),
    # Version the stylesheet with its own modification time. Browsers cache
    # www/custom.css aggressively, so a CSS edit appeared not to have taken
    # effect until the user happened to hard-refresh -- which is not something
    # they should have to know. The query changes whenever the file does.
    tags$link(rel = "stylesheet",
              href = paste0("custom.css?v=", as.integer(tryCatch(
                as.numeric(file.info(file.path(APP_DIR, "www", "custom.css"))$mtime),
                error = function(e) 0)))),
    # Click-to-sort for the app's own HTML tables (DT tables sort themselves).
    tags$script(src = paste0("sortable_tables.js?v=", as.integer(tryCatch(
      as.numeric(file.info(file.path(APP_DIR, "www", "sortable_tables.js"))$mtime), error = function(e) 0)))),
    # Client-side clipboard copy. Triggered from the server via
    # session$sendCustomMessage("clipboard_copy", <text>). Uses the async
    # Clipboard API in a secure context (localhost counts) and falls back to
    # a hidden-textarea execCommand for older/non-secure contexts.
    # Enable or disable buttons from the server (the step order: Run waits for the
    # Planner and Participants, Stop only while running, Consensus after a debate).
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('set_disabled', function(m){",
      "  (m.ids || []).forEach(function(id){ var b=document.getElementById(id); if(b){ b.disabled=!!m.disabled; b.classList.toggle('disabled', !!m.disabled); } });",
      "});"
    )),
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('clipboard_copy', function(text){",
      "  if (navigator.clipboard && window.isSecureContext){",
      "    navigator.clipboard.writeText(text);",
      "  } else {",
      "    var ta=document.createElement('textarea'); ta.value=text;",
      "    ta.style.position='fixed'; ta.style.top='-1000px'; ta.style.opacity='0';",
      "    document.body.appendChild(ta); ta.focus(); ta.select();",
      "    try{document.execCommand('copy');}catch(e){}",
      "    document.body.removeChild(ta);",
      "  }",
      "});"
    )),
    # Keys remembered in this browser (Settings > API keys, "Remember these
    # keys on this computer"): kept in localStorage on the user's computer,
    # never on the server's disk, and handed to the session when it connects.
    tags$script(HTML(
      "(function(){",
      "  var K='deliblab_keys';",
      "  Shiny.addCustomMessageHandler('deliblab_keys_store', function(m){ try{ localStorage.setItem(K, JSON.stringify(m)); }catch(e){} });",
      "  Shiny.addCustomMessageHandler('deliblab_keys_forget', function(m){ try{ localStorage.removeItem(K); }catch(e){} });",
      "  $(document).on('shiny:connected', function(){",
      "    var v=null; try{ v=localStorage.getItem(K); }catch(e){}",
      "    if (v) Shiny.setInputValue('keys_remembered', v, {priority:'event'});",
      "  });",
      "})();"
    ))
  ),
    # The current debate topic, at the top of every tab (the user's request,
    # 2026-12-27; www/custom.css .topic-banner).
    uiOutput("topic_banner")),
  fillable = FALSE,

  # ---- Persistent sidebar: core run controls, shared by every tab ---------
  sidebar = sidebar(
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
  ),

  # ---- Home ---------------------------------------------------------------
  nav_panel(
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
  ),

  # ---- Topic Finder -------------------------------------------------------
  # Document -> ten ranked, debatable issues -> a saved bank of debate topics.
  # Sits before the Planner because it feeds it: "Use as debate topic" fills
  # the Planner's topic and problem details. Logic lives in R/topic_finder.R.
  nav_panel(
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
  ),

  # ---- Problem (R/problem_engine.R; the user's design, 2026-12-25) -----------
  # Define the problem before debating it. Works on its own draft: nothing
  # reaches the Planner until "Use for the debate".
  nav_panel(
    "Problem", icon = icon("crosshairs"),
    card(card_header("Problem definition and analysis"), card_body(fillable = FALSE,
      p(class = "text-muted", "Define the problem precisely before it is debated: what is ambiguous in it, what it takes for granted, ",
        "which complaints are symptoms of a deeper problem, what is in and out of scope, and how success would be measured. ",
        "One model drafts the definition, a second checks it, and the first revises it; fixed rules then check the quotes and ",
        "whether each success criterion can be measured. Nothing changes elsewhere until you press 'Use for the debate'."),
      # Saved definitions (problems/): defining a problem takes several rounds,
      # so a definition is saved, reopened and refined over time.
      layout_columns(col_widths = c(6, 6),
        div(selectInput("prob_saved", "Saved problem definitions", choices = NULL, width = "100%"),
            actionButton("prob_load", "Open", icon = icon("folder-open"), class = "btn-sm"),
            actionButton("prob_delete", "Delete", class = "btn-sm btn-outline-danger")),
        div(textInput("prob_save_name", "Save this definition as", width = "100%", placeholder = "blank = the first words of the statement"),
            actionButton("prob_save", "Save", icon = icon("floppy-disk"), class = "btn-sm btn-primary"),
            uiOutput("prob_save_status", inline = TRUE))),
      hr(),
      h5("1. Your problem"),
      textAreaInput("prob_text", "The problem, in your own words", rows = 3, width = "100%",
                    placeholder = "e.g. Our rural clinics keep losing vaccines because the power is unreliable."),
      textAreaInput("prob_background", "Background (optional): context, numbers, constraints you already know", rows = 4, width = "100%"),
      uiOutput("prob_origin_note"),
      div(class = "small", style = "margin:-6px 0 8px 0;", actionLink("prob_from_topic", "Copy the Planner's topic and background here")),
      layout_columns(col_widths = c(3, 3, 6),
        selectInput("prob_drafter", "Drafter (defines it)", choices = NULL),
        selectInput("prob_challenger", "Challenger (checks it)", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("prob_run", "Analyse the problem", class = "btn-primary"),
            uiOutput("prob_estimate", inline = TRUE))),
      uiOutput("prob_job_status_run"),
      hr(),
      h5("2. Clarify"),
      uiOutput("prob_clarify"),
      uiOutput("prob_job_status_refine"),
      hr(),
      h5("3. Analysis"),
      p(class = "small text-muted", "Every table can be edited: click a cell to change it, empty its first cell to remove the row. ",
        "Your edits are kept, the rules are applied again, and Refine works from them."),
      uiOutput("prob_analysis_head"),
      h6("Symptoms observed"), DTOutput("prob_symptoms"), actionLink("prob_add_symptoms", "Add a symptom"),
      h6(style = "margin-top:14px;", "Scope"), DTOutput("prob_scope"), actionLink("prob_add_scope", "Add a scope item"),
      uiOutput("prob_scope_extra"),
      h6(style = "margin-top:14px;", "Success criteria"), DTOutput("prob_criteria"), actionLink("prob_add_criteria", "Add a criterion"),
      h6(style = "margin-top:14px;", "Hidden assumptions"), DTOutput("prob_assumptions"), actionLink("prob_add_assumptions", "Add an assumption"),
      hr(),
      # The Structure step (R/problem_structure.R; the user's design, 2026-12-26)
      h5("4. Structure and framing"),
      p(class = "small text-muted", "What kind of problem this is and why it is hard: options that cannot be compared on one scale, ",
        "values in conflict, evidence that cannot decide, strategic interaction, feedback, or a question that is itself badly posed ",
        "(config/problem_taxonomy.json). The drafter diagnoses, the challenger adds what was missed and disputes what was ",
        "over-claimed, and every type must quote the words that show it. Each type is a hypothesis: confirm or reject it. The kind ",
        "of task and the types suggest a method and the debate settings it suits; 'Use for the debate' sends them with the definition."),
      div(actionButton("pst_run", "Diagnose the structure", icon = icon("shapes"), class = "btn-sm btn-primary"),
          uiOutput("pst_estimate", inline = TRUE)),
      uiOutput("prob_job_status_structure"),
      uiOutput("pst_view"),
      hr(),
      h5("5. Precise problem statement"),
      uiOutput("prob_statement_ui")
    ))
  ),

  # ---- Workbench ----------------------------------------------------------
  # Runs a saved dependency map bottom-up: one debate per node, in resolution
  # order, each verdict handed to the debates that depend on it. Runs in a
  # background R process (R/workbench.R) so the app stays usable.
  nav_panel(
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
  ),

  # ---- Planner ------------------------------------------------------------
  nav_panel(
    "Planner", icon = icon("brain"),
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("Topic"),
        card_body(
          # No default topic (the user's request, 2026-12-27): the box starts
          # empty; the placeholder is an example, not a value.
          textAreaInput("topic", "Topic / question", rows = 2, width = "100%", value = "",
                        placeholder = "Type the question to debate, e.g. Should the city meter household water?"),
          uiOutput("fresh_hint"),   # a new topic typed while the tabs hold the old one's work
          uiOutput("topic_from_problem"),
          uiOutput("pst_planner_note"),   # the Problem tab's approach and its settings (R/problem_structure.R, phase 2)
          textAreaInput("problem_details", "Problem details / background (optional)", rows = 8, width = "100%",
                        placeholder = paste("Paste the full case, background, constraints, data...",
                                            "The Planner and every agent see this as context.",
                                            "(Longer text = more tokens per turn.)")),
          conditionalPanel("input.mode == 'Narrative Forge'",
            selectInput("narrative_type", "Narrative / myth type (optional)",
                        choices = c("None" = "",
                                    setNames(cfg_names(CONFIG$narrative_types), cfg_names(CONFIG$narrative_types)),
                                    "Custom..." = "__custom__")),
            conditionalPanel("input.narrative_type == '__custom__'",
              textAreaInput("narrative_type_custom", "Describe the narrative/myth type to engineer", rows = 3,
                            placeholder = paste("e.g. A lullaby-cycle that encodes water discipline",
                                                "for children of a drought region..."))),
            helpText("Every agent (and the Planner) receives this as the NARRATIVE TARGET for the ",
                     "8-stage myth-engineering loop. Seat the Narrative roles from the participant library.")),
          conditionalPanel("input.mode != 'Narrative Forge'",
            helpText(class = "text-muted",
                     "To engineer narratives/myths: pick the 'Narrative Forge' debate mode on the ",
                     "Debate Setup tab -- a narrative/myth type selector then appears here.")),
          tags$label(class = "control-label", "Apply critical rules"),
          # Not "every agent turn" any more: a participant with its own ruleset
          # keeps it whatever this says, and one with rules unticked gets none.
          checkboxInput("apply_rules_debate", "During deliberation (default for participants)", value = FALSE),
          checkboxInput("apply_rules_consensus", "At consensus (final verdict)", value = TRUE),
          # The moderator's reasoning flags (R/argument_check.R, phase 4) go back to the speaker.
          checkboxInput("arg_feedback", "Tell a participant, next round, when the moderator flags a flaw in their reasoning", value = TRUE),
          helpText("The deliberation setting is the default. On the Participants tab each ",
                   "participant can override this ruleset or opt out of rules entirely."),
          textAreaInput("critical_rules", "Critical rules (the ruleset applied above)",
                        value = CONFIG$critical_rules %||% "", rows = 10, width = "100%",
                        placeholder = paste("Epistemic ground rules injected into every turn as",
                                            "authoritative, overriding persuasion. Type freely --",
                                            "one rule per line. Edit, add, or clear as needed.")),
          actionButton("reset_critical_rules", "Reset to default rules",
                       class = "btn-sm btn-outline-secondary"),
          br(), br(),
          textInput("debate_title", "Debate title", value = "",
                    placeholder = "Short name used in all output filenames, e.g. Myth"),
          helpText("Files are named <type>_<title>_<date-time>: Plan_Myth_..., ",
                   "Deliberation_Myth_..., Consensus_Myth_... Leave blank to omit the title part."),
          textInput("coordinator", "Debate coordinator", value = "",
                    placeholder = "Name shown under the heading of every exported PDF"),
          radioButtons("panel_design", "Panel design",
                       choices = c("Five-role adversarial scrutiny (Proposer / Challenger / Steelman / Source Auditor + Synthesiser verdict)" = "five_role",
                                   "Planner's free choice of experts" = "free",
                                   "One expert per dimension -- analytical diversity (each leads on a different dimension, with a different reasoning style)" = "dimensions"),
                       selected = "five_role"),
          helpText("Five-role: the four debating roles are fixed; the Planner assigns each a ",
                   "topic-specific domain lens, and the consensus step acts as the Synthesiser. ",
                   "The Source Auditor speaks first each round and, for the first two rounds, ",
                   "sees only a claims-and-evidence digest -- not the other participants' ",
                   "conclusions -- so its audit is formed independently. ",
                   "Free choice: the Planner designs the panel from the full role library (previous behaviour). ",
                   "One per dimension: the Planner chooses the dimensions, then seats one expert to lead on each, no two with the ",
                   "same reasoning style, so every angle has an owner. Only ticked dimensions get a seat."),
          conditionalPanel("input.panel_design != 'five_role'",
            numericInput("planner_n_hint", "Target number of agents (hint; one per dimension: the number of dimensions, at most 8)", value = 4, min = 2, max = 20)),
          actionButton("run_planner", "Run Planner", class = "btn-primary"),
          br(), br(),
          actionButton("apply_plan_agents", "Build participants from plan", class = "btn-success"),
          actionButton("apply_plan_setup", "Apply recommended mode/moderator"),
          br(), br(),
          downloadButton("dl_plan_pdf", "Save plan as PDF", class = "btn-sm btn-outline-secondary"),
          helpText("The PDF includes the debate topic, the debate coordinator named above, ",
                   "and the full plan (panel, lenses, dimensions, questions, recommendations)."),
          uiOutput("planner_msg")
        )
      ),
      card(
        card_header("Deliberation plan"),
        card_body(uiOutput("planner_view"))
      )
    ),
    # The dimensions the Planner chose, to untick here (their own tab until
    # 2026-12-28: they are part of the plan, so they sit with it).
    card(
      card_header(icon("layer-group"), " Discussion dimensions"),
      card_body(
        p(class = "text-muted small", "The dimensions the Planner chose for this topic. Ticked dimensions are ",
          "emphasised to every agent during the debate."),
        uiOutput("dimensions_view")
      )
    )
  ),

  # ---- Participants -------------------------------------------------------
  nav_panel(
    "Participants", icon = icon("users"),
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Add / edit agent"),
        card_body(
          textInput("ag_name", "Name", value = "New Agent"),
          selectInput("ag_role", "Role (from roles.json)",
                      # merged: the picker must offer the built-in panel roles too,
                      # otherwise they exist in the library but cannot be chosen here.
                      choices = c("Custom", cfg_names(merge_builtin_roles(CONFIG$roles)))),
          textInput("ag_expertise", "Expertise", value = ""),
          selectInput("ag_reasoning", "Reasoning style", choices = vocab_choices(CONFIG$reasoning_styles)),
          selectInput("ag_evidence", "Evidence preference", choices = vocab_choices(CONFIG$evidence_types)),
          selectInput("ag_provider", "Provider", choices = provider_choices(CONFIG)),
          textAreaInput("ag_goal", "Goal (optional)", rows = 2),
          sliderInput("ag_creativity", "Creativity", 0, 1, 0.5),
          sliderInput("ag_skepticism", "Skepticism", 0, 1, 0.5),
          sliderInput("ag_risk", "Risk tolerance", 0, 1, 0.5),
          sliderInput("ag_confidence", "Starting confidence", 0, 1, 0.5),
          helpText("Select a row in the roster to edit it. Instructions and rules for the ",
                   "selected participant are below the roster; Save is there too.")
        )
      ),
      card(
        card_header("Current roster"),
        # fillable=FALSE for the same reason as the library card below: a tall
        # roster table must push the buttons down, not flex over them.
        card_body(
          fillable = FALSE,
          DTOutput("agents_table"),
          br(),
          div(
            actionButton("shuffle_roster", "🎲 Shuffle roster", class = "btn-sm btn-outline-secondary"),
            actionButton("ag_remove", "Remove", class = "btn-danger btn-sm"),
            actionButton("ag_duplicate", "Duplicate", class = "btn-sm"),
            actionButton("ag_up", "Move up", class = "btn-sm"),
            actionButton("ag_down", "Move down", class = "btn-sm"),
            actionButton("ag_randomize", "Randomize dials", class = "btn-sm"),
            actionButton("ag_reset_dials", "Reset dials", class = "btn-sm"),
            actionButton("save_agent_to_library", "💾 Save to library", class = "btn-sm btn-outline-secondary")
          ),
          helpText("Shuffle roster replaces all participants with a fresh random set on the active providers. ",
                   "Save to library adds the selected agent's role to config/roles.json so it's reusable in future sessions ",
                   "(saves expertise/reasoning/evidence/communication/bias, any role constraints, and the dials as presets; ",
                   "goal, custom instructions and per-participant rules stay per-agent).")
        )
      )
    ),
    # Full width, directly under the roster: these are long free-text fields that
    # were unusable squeezed into the 4-wide editor column. Save lives here too,
    # so it is the last control in the top-to-bottom flow.
    card(
      card_header("Instructions & rules for the selected participant"),
      card_body(
        fillable = FALSE,
        textAreaInput("ag_prompt", "Custom instructions (optional)", rows = 3, width = "100%"),
        checkboxInput("ag_apply_rules", "Apply critical rules to this participant", value = TRUE),
        conditionalPanel("input.ag_apply_rules == true",
          # Seeded with the shipped ruleset so the box is never blank on load;
          # selecting a participant replaces it with what that agent receives.
          textAreaInput("ag_rules", "Rules for this participant", rows = 8, width = "100%",
                        value = CONFIG$critical_rules %||% ""),
          actionButton("ag_rules_reset", "↺ Use the Planner tab's rules",
                       class = "btn-sm btn-outline-secondary")),
        helpText("Starts from the Planner tab's ruleset. Edit to override it for this ",
                 "participant only; leave it matching the Planner text to keep inheriting ",
                 "future changes. Unticked, this participant debates with no rules at all."),
        # With the Planner default off, an INHERITING participant receives nothing
        # even though the box above shows the ruleset. Say so rather than let the
        # displayed text imply it is in force.
        conditionalPanel("input.apply_rules_debate == false && input.ag_apply_rules == true",
          tags$p(class = "text-warning", style = "margin-top:6px;",
                 tags$b("Note: "), "the Planner tab's \"During deliberation\" setting is off, ",
                 "so participants that inherit receive no rules. Edit the box above to give ",
                 "this participant its own ruleset, or tick that setting to apply the shared one.")),
        hr(),
        actionButton("ag_add", "Add Agent", class = "btn-success"),
        helpText("Adds a new participant, or saves the one selected in the roster ",
                 "(the button label changes). Click a selected row again to deselect.")
      )
    ),
    card(
      card_header("Participant library"),
      # fillable=FALSE: let the body flow top-to-bottom. The default fill layout
      # flexes the DT against the button row, which overlaps them once the
      # table is taller than the allotted space.
      card_body(
        fillable = FALSE,
        p(class = "text-muted",
          "Every role in roles.json. Click a participant to seat it on the roster AND open it ",
          "in the editor on the left -- your changes save back to that seated agent. ",
          "Search and filter with the boxes under the headers."),
        DTOutput("library_table"),
        br(),
        div(
          actionButton("lib_delete_selected", "🗑 Delete selected", class = "btn-sm btn-danger"),
          actionButton("lib_delete_all", "Delete all roles", class = "btn-sm btn-outline-danger"),
          span(class = "text-muted", style = "margin-left:8px;",
               "Rules ✓ = the role carries constraints (what it must not do).")
        ),
        helpText("Deleting edits config/roles.json. A timestamped backup is written beside it ",
                 "first, and agents already seated on the roster are not affected."),
        hr(),
        tags$h6("Generate roles"),
        p(class = "text-muted",
          "Have the Planner/Moderator provider design new library roles. Name a field to ",
          "stay inside it, or leave it blank for a broad mix. Generated roles land in the ",
          "same preview below -- nothing is written until you press Import."),
        layout_columns(
          col_widths = c(7, 2, 3),
          textInput("gen_roles_field", NULL, value = "",
                    placeholder = "Field, e.g. automotive engineering (blank = broad mix)"),
          numericInput("gen_roles_n", NULL, value = 5, min = 1, max = 20),
          actionButton("gen_roles", "Generate", class = "btn-sm btn-primary")
        ),
        hr(),
        tags$h6("Import roles"),
        p(class = "text-muted",
          "The box starts with a ready-made prompt: copy it into any LLM, then replace it ",
          "with what comes back. It also accepts a markdown table or spreadsheet rows with a ",
          "header naming the columns (Name / Category / Expertise / Reasoning / Evidence / ",
          "Communication / Bias / Constraints, plus optional Creativity, Skepticism, Risk ",
          "tolerance). Preview first; importing appends to config/roles.json and the roles ",
          "are usable immediately."),
        # Pre-filled with the generation prompt: copy it into any LLM, then
        # replace it with the JSON that comes back. Built from the live config,
        # so it always names the real vocabulary and the real taken names.
        textAreaInput("lib_import_text", NULL, rows = 8, width = "100%",
                      # merged, so the prompt lists the built-ins as taken names too
                      value = role_prompt_text(CONFIG, 5, cfg_names(merge_builtin_roles(CONFIG$roles)))),
        div(
          actionButton("lib_import_preview", "Preview", class = "btn-sm"),
          actionButton("lib_import_do", "Import", class = "btn-sm btn-success"),
          actionButton("lib_import_reset", "↺ Restore prompt", class = "btn-sm btn-outline-secondary")
        ),
        uiOutput("lib_import_report")
      )
    )
  ),

  # ---- Debate Setup -------------------------------------------------------
  nav_panel(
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
  ),

  # ---- Live Debate --------------------------------------------------------
  nav_panel(
    "Live Debate", icon = icon("comments"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header(textOutput("live_header")), card_body(
        uiOutput("cae_live_strip"),
        checkboxInput("cae_show_chips", "Show claim ids in the transcript", value = FALSE),
        uiOutput("conversation_view"))),
      card(card_header("Moderator (per round)"), card_body(uiOutput("moderator_view")))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Confidence"), card_body(plotlyOutput("plot_confidence", height = 260))),
      card(card_header("Novelty"), card_body(plotlyOutput("plot_novelty", height = 260)))
    ),
    card(
      card_header("Call timings of this debate (live)"),
      card_body(
        plotlyOutput("debate_timing_plot", height = 280),
        div(class = "small text-muted", textOutput("debate_timing_line", inline = TRUE), " ",
            actionLink("go_timings_debate", "Bottlenecks in detail"))
      )
    ),
    card(
      card_header("Token usage & cost of this debate"),
      # fillable = FALSE: in a fill container a table gets a fixed 400 px box and the
      # rest spills over what follows (the user saw buttons over the ledger, 2026-12-24).
      card_body(fillable = FALSE,
        uiOutput("cost_summary"),
        div(downloadButton("dl_debate_usage", "This debate's calls (CSV)", class = "btn-sm"),
            actionButton("reset_cost", "Clear this meter", class = "btn-sm"),
            span(class = "text-muted", style = "font-size:85%; margin-left:8px;",
                 "Every AI request, as the provider reported it, priced at the rates in config/pricing.json. ",
                 "Clearing the meter does not touch the permanent ledger (Settings > Token and cost ledger).")),
        br(),
        DTOutput("cost_table")
      )
    )
  ),

  # ---- Knowledge Graph ----------------------------------------------------
  nav_panel(
    "Knowledge Graph", icon = icon("diagram-project"),
    uiOutput("kg_source_strip"),   # whose claims these are: the moderator's notes, not checked (2026-12-27)
    layout_columns(
      col_widths = c(9, 3),
      # Two views of the moderator's graph: as drawn, and as an argument map
      # (R/argument_map.R, amap_kg_build; the user's request, 2026-12-27).
      navset_card_underline(id = "kg_views",
        nav_panel("Graph", visNetworkOutput("kg_plot", height = "560px")),
        nav_panel("Argument map",
          p(class = "text-muted small", "The same graph as a tree: the question, the positions, the arguments for (solid blue) and against (dashed orange), ",
            "assumptions, questions and methods under the point they serve (grey), and the evidence; other links are dotted. Repeated wording is merged. ",
            "The graph records no speakers or verdicts: with claim adjudication on, Consensus > Argument map has both, and the position matrix."),
          uiOutput("kg_amap_summary"),
          uiOutput("kg_amap_cards"))),
      card(card_header("Export"), card_body(fillable = FALSE,   # buttons stacked, not stretched to the card's height
        downloadButton("dl_graphml", "GraphML"), br(), br(),
        downloadButton("dl_kg_csv", "Nodes+Edges CSV"), br(), br(),
        # the Argument map view, as on screen (R/amap_cards.R)
        downloadButton("dl_kg_amap_pdf", "Argument map (PDF)"), br(), br(),
        downloadButton("dl_kg_amap_html", "Argument map (HTML)"),
        helpText("The PDF has the map's cards on landscape pages, every branch open; the HTML page opens in a browser and works as on screen.")))
    ),
    card(card_header("Idea evolution"), card_body(fillable = FALSE, DTOutput("idea_evolution_table")))
  ),

  # ---- Consensus ----------------------------------------------------------
  nav_panel(
    "Consensus", icon = icon("handshake"),
    # Two pages: the synthesis (as before) and the claim register from the
    # Claim Adjudication Engine (R/claim_*.R). They sit together because the
    # synthesis will consume the adjudicated statuses (CAE step 4).
    navset_card_underline(
      id = "consensus_pages",
      nav_panel("Synthesis",
        uiOutput("consensus_gate_box"),
        div(
          actionButton("run_consensus", "Generate Consensus", class = "btn-primary"),
          actionButton("copy_consensus", "Copy to clipboard", icon = icon("clipboard")),
          downloadButton("dl_consensus_pdf", "PDF")
        ),
        checkboxInput("include_plan_in_consensus",
                      "Include the deliberation plan in the consensus report (PDF & clipboard)", value = TRUE),
        checkboxInput("include_kg_consensus",
                      "Append the knowledge graph as a landscape page (PDF only; adds a few seconds)", value = FALSE),
        uiOutput("run_integrity_card"),
        uiOutput("unsourced_card"),
        uiOutput("dimension_coverage_card"),
        uiOutput("dim_judge_box"),
        uiOutput("debate_quality_card"),
        uiOutput("consensus_view")
      ),
      # Repeat runs (R/replicates.R): the same debate run again by the app's own loop and
      # synthesis, and what the runs agree on. The studies of 31 Dec 2026 found a single
      # verdict label unreliable (an identical rerun changed it in four modes of five).
      nav_panel("Replicates", div(class = "claims-page",
        p(class = "text-muted small",
          "Runs this debate again, with the same plan, participants and settings, and compares the syntheses. ",
          "A single debate is one sample: in our tests an identical rerun often changed the verdict while the substance held. ",
          "What every run recommends is the robust core; what appears in one run only may be chance. ",
          "This debate (run 1) is kept as it is, with any work done on it; the repeats are stored with it and go into the Consensus PDF."),
        layout_columns(col_widths = c(3, 9),
          numericInput("rep_n", "Extra runs", value = 2, min = 1, max = REP_MAX_EXTRA, step = 1),
          uiOutput("rep_estimate")),
        div(actionButton("run_replicates", "Run replicates", class = "btn-primary", icon = icon("clone")),
            actionButton("stop_replicates", "Stop", class = "btn-outline-danger", icon = icon("stop"))),
        uiOutput("rep_progress"),
        uiOutput("rep_view"))),
      # Methods and reproducibility (R/methods_record.R; the user's request, 1 Jan 2027): the nine
      # questions a reader asks of an experiment, answered from the protocol recorded at the run's
      # start and what the run produced; the human review is recorded here.
      nav_panel("Methods", div(class = "claims-page",
        p(class = "text-muted small",
          "What a reader needs to judge or repeat this debate: the models, the prompts, the material, web access, how references were checked, ",
          "the round structure, how the consensus was reached, replicate runs and human review. Filled in from what actually ran; a gap is marked, never filled. ",
          "It also goes into the Consensus PDF."),
        div(downloadButton("dl_methods_pack", "Reproducibility pack (.txt)", class = "btn-sm btn-outline-secondary"),
            span(class = "small text-muted", style = "margin-left:8px;", "The record, the settings, the shared material and every seat's system prompt in full.")),
        uiOutput("methods_view"),
        card(card_header(icon("user-check"), " Human review"), card_body(
          p(class = "small text-muted", "Record who reviewed this debate. Nothing here is checked by the app: it is your statement, and the report quotes it."),
          textAreaInput("hr_names", "Reviewers, one per line (name -- role)", rows = 2, width = "100%", placeholder = "Dr A. Rao -- health economist"),
          radioButtons("hr_independent", NULL, inline = TRUE, choices = c("Independent: not involved in setting up or running this debate" = "yes",
                                                                          "Involved in the debate" = "no"), selected = "yes"),
          checkboxGroupInput("hr_reviewed", "What they reviewed", inline = TRUE,
                             choices = c("the transcript" = "transcript", "the references" = "references", "the claim rulings" = "claims", "the consensus" = "consensus")),
          layout_columns(col_widths = c(3, 9), dateInput("hr_date", "Date", value = Sys.Date()),
                         textAreaInput("hr_findings", "Findings", rows = 2, width = "100%")),
          div(actionButton("hr_save", "Save the review", class = "btn-sm btn-primary"), actionButton("hr_clear", "Clear it", class = "btn-sm btn-outline-secondary")))))),
      # The page sits in a fillable card (navset_card_underline). Left as fill
      # items, its parts -- the claims table above all -- were squeezed to the
      # height they had before adjudication, and once the claims arrived the table
      # overflowed onto the methodology audit below. A plain div takes its natural
      # height, and the card scrolls.
      # The argument map and the position matrix (design note "Interactive
      # deliberation", step 3: view only), drawn from the claim register.
      nav_panel("Argument map", div(class = "claims-page",
        p(class = "text-muted small",
          "Drawn from the claim register (turn on claim adjudication during the debate, or adjudicate it on the Claims page) or, without one, from the knowledge graph. ",
          "The map runs from the question to the positions, then to the arguments for and against, the objections (a dashed box while not answered) ",
          "and the evidence cited. Past 15 claims, click a position to open its branch. Hover a card for its full wording. Both also go into the Consensus PDF."),
        uiOutput("amap_summary"),
        uiOutput("amap_cards"),
        tags$h6(style = "margin-top:14px;", "Position matrix"),
        uiOutput("amap_matrix_view"))),
      nav_panel("Claims", div(class = "claims-page",
        uiOutput("cae_source_strip"),   # whose claims these are: the register's, judged (2026-12-27)
        p(class = "text-muted small",
          "Adjudicates the current debate claim by claim: extracts what was asserted, challenged, answered and cited ",
          "(one AI call per round), then an independent judge -- a provider that was NOT on the panel -- grades each ",
          "claim and fixed rules decide its status. To adjudicate a saved debate, load it first (Sessions)."),
        layout_columns(col_widths = c(3, 3, 3, 3),
          selectInput("cae_level", "Level", choices = c("Light (critical claims)" = "light",
                                                        "Standard (critical + material)" = "standard",
                                                        "Thorough (all claims)" = "thorough"), selected = "standard"),
          selectInput("cae_provider", "Judge (not on the panel)", choices = NULL),
          selectInput("cae_model", "Judge model", choices = NULL),
          div(style = "padding-top: 1.9rem;", actionButton("cae_run", "Adjudicate this debate", class = "btn-primary"))),
        uiOutput("cae_estimate"),
        uiOutput("cae_job_status"),
        uiOutput("cae_summary"),
        layout_columns(col_widths = c(4, 8),
          selectInput("cae_filter", "Show", choices = c("All claims" = "all", "In scope" = "scope",
                                                        "Supported" = "SUPPORTED", "Contradicted" = "CONTRADICTED",
                                                        "Contested" = "CONTESTED", "Unresolved" = "UNRESOLVED",
                                                        "Narrowed / withdrawn" = "changed",
                                                        "Not adjudicated" = "procedural")),
          div(style = "padding-top: 1.9rem; text-align: right;",
              downloadButton("cae_csv", "Claims CSV", class = "btn-sm"))),
        DT::DTOutput("cae_table"),
        uiOutput("cae_detail"),
        # Methodology Auditor, step 1 (R/methodology_auditor.R): is the research
        # behind the key sources adequate for the claims it is cited for?
        tags$hr(),
        h5("Methodology audit of key evidence"),
        p(class = "text-muted small",
          "Audits the most consequential sources of the adjudicated claims: research design, sampling and power, ",
          "measurement, controls, statistics, interpretation and reproducibility, then an adversarial pass. It reads ",
          "a full text you attach (e.g. the study under debate), else the open-access full text from Europe PMC, else ",
          "the abstract -- and says which. The auditor does not decide claim statuses. Runs in the background."),
        layout_columns(col_widths = c(3, 3, 2, 4),
          selectInput("mth_provider", "Auditor (preferably not on the panel)", choices = NULL),
          selectInput("mth_model", "Auditor model", choices = NULL),
          numericInput("mth_max", "Sources", value = 5, min = 1, max = 10, step = 1),
          fileInput("mth_files", "Attach full texts (optional)", multiple = TRUE, accept = c(".pdf", ".docx", ".txt", ".md"))),
        uiOutput("mth_attach_ui"),
        div(actionButton("mth_run", "Audit key evidence", class = "btn-primary"), uiOutput("mth_estimate", inline = TRUE)),
        uiOutput("mth_view")
      ))
    )
  ),

  # ---- Root Cause (R/rca_engine.R) -----------------------------------------
  # Effects of the current debate, picked by the user, analysed for their causes.
  nav_panel(
    "Root Cause", icon = icon("magnifying-glass"),
    div(class = "rca-page",
      p(class = "text-muted small",
        "Finds the effects in the current debate -- problems, predicted risks, weaknesses of a proposal, unresolved ",
        "disagreements -- and analyses the ones you tick for their root causes: an analyst proposes causes under fixed ",
        "headings, a challenger attacks them, a judge weighs each against the evidence, and fixed rules set each cause's ",
        "status. A cause resting only on the panel's opinion stays 'possible' at best. To use a saved debate, load it first (Sessions). ",
        "It also works on its own, without a debate: add documents, text or data under Material, the Problem tab's definition, or effects yourself."),
      # Standalone work (R/rca_engine.R; the user's request, 1 Jan 2027): where this analysis comes from, and its own save / load.
      uiOutput("rca_origin_note"),
      layout_columns(col_widths = c(3, 2, 3, 4),
        textInput("rca_save_name", "Save this analysis as", placeholder = "a name"),
        div(style = "padding-top: 1.9rem;", actionButton("rca_save", "Save", icon = icon("floppy-disk"), class = "btn-sm")),
        selectInput("rca_saved", "Saved analyses", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("rca_load", "Open", class = "btn-sm"), actionButton("rca_delete", "Delete", class = "btn-sm btn-outline-danger"),
            actionButton("rca_new_standalone", "New standalone analysis", icon = icon("file"), class = "btn-sm"))),
      # The analysis's own copy of the Topic / question (the user's request, 2026-12-27).
      div(class = "rca-topic",
          textAreaInput("rca_topic", "Topic / question for this analysis", rows = 2, width = "100%",
                        placeholder = "Copied from the Topic / question (Planner tab) when root cause work starts; you can also type it."),
          uiOutput("rca_topic_note")),
      h5("Material (optional)"),
      p(class = "text-muted small",
        "Documents, text and data the analysis works from -- incident reports, complaint logs, audits, notes, a CSV of occurrences. ",
        "For each effect, the passages most relevant to it go into its evidence. Data is summarised by the app (counts, ranges, months), never sent whole. ",
        "Mark a document verified only if you vouch for it: its passages then count as reliable evidence; unverified ones are reports."),
      layout_columns(col_widths = c(4, 8),
        fileInput("rca_files", "Add files (PDF, Word, text, CSV)", multiple = TRUE, accept = c(".pdf", ".docx", ".txt", ".md", ".csv")),
        div(textInput("rca_paste_title", "Or paste text -- its title", placeholder = "e.g. Site inspection notes, March"),
            textAreaInput("rca_paste", NULL, rows = 3, width = "100%", placeholder = "Paste the text here"),
            actionButton("rca_paste_add", "Add the text", icon = icon("plus"), class = "btn-sm"))),
      DT::DTOutput("rca_docs_table"),
      div(style = "margin:6px 0 14px 0;",
          actionButton("rca_docs_verify", "Mark selected as verified", icon = icon("check"), class = "btn-sm"),
          actionButton("rca_docs_unverify", "Mark as not verified", class = "btn-sm"),
          actionButton("rca_docs_remove", "Remove selected", class = "btn-sm btn-outline-danger")),
      h5("1. Find effects"),
      layout_columns(col_widths = c(3, 3, 6),
        selectInput("rca_find_provider", "Reader", choices = NULL),
        selectInput("rca_find_model", "Model", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("rca_find", "Find effects", class = "btn-primary"),
            uiOutput("rca_find_estimate", inline = TRUE))),
      uiOutput("rca_job_status_find"),
      h5("2. Effects"),
      p(class = "text-muted small",
        "Tick rows to analyse them (at most ", RCA_MAX_SEND, " at a time); the last row you click opens below for editing. ",
        "Add facts you know about an effect -- where and when it happens, and where it does not: the analysis treats them as reliable evidence."),
      DT::DTOutput("rca_table"),
      div(style = "margin-top:6px;",
          actionButton("rca_add", "Add an effect", icon = icon("plus"), class = "btn-sm"),
          downloadButton("rca_csv", "Effects CSV", class = "btn-sm"),
          uiOutput("rca_from_problem", inline = TRUE)),   # the Problem tab's symptoms
      uiOutput("rca_editor"),
      tags$hr(),
      h5("3. Root cause analysis"),
      layout_columns(col_widths = c(3, 3, 3, 3),
        selectInput("rca_analyst", "Analyst (proposes causes)", choices = NULL),
        selectInput("rca_challenger", "Challenger (attacks them)", choices = NULL),
        selectInput("rca_judge", "Judge (weighs the evidence)", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("rca_run", "Analyse ticked effects", class = "btn-primary"))),
      layout_columns(col_widths = c(3, 3, 3, 3), div(), div(),
        selectInput("rca_judge_model", "Judge model", choices = NULL), div()),
      checkboxInput("rca_search", paste0("Then search for evidence on the leading causes: Perplexity searches the literature for and ",
                                         "against each, every source is checked in the scholarly databases, and only findings its ",
                                         "abstract confirms count as reliable (only when you ask: off by default)"), value = FALSE, width = "100%"),
      uiOutput("rca_run_estimate"),
      uiOutput("rca_job_status_run"),
      tags$hr(),
      h5("Results"),
      layout_columns(col_widths = c(6, 6),
        selectInput("rca_view_id", "Effect", choices = NULL, width = "100%"),
        div(style = "padding-top: 1.9rem; text-align: right;", downloadButton("rca_pdf", "RCA report (PDF, every effect)", class = "btn-sm"))),
      uiOutput("rca_view")
    )
  ),

  # ---- Hypotheses (R/hypothesis_engine.R; plan step 1, blueprint 3.3) ---------
  # Competing explanations, tested against the evidence: a generator, a
  # falsifier and a rater propose and mark; fixed rules set each status.
  nav_panel(
    "Hypotheses", icon = icon("flask"),
    div(class = "hyp-page",
      p(class = "text-muted small",
        "Tests competing explanations against the evidence. Start from a Root Cause analysis, the claims the debate left unsettled, ",
        "the Problem tab or your own ideas. A generator adds rivals and the null (\u201cnothing special is going on\u201d), a falsifier ",
        "writes what each predicts and the checks that would tell them apart, and a rater marks every evidence item against every ",
        "hypothesis: consistent, inconsistent, or saying nothing. Fixed rules then set each status; the rater can only make one more ",
        "cautious. Recording a check's result updates the statuses at once, with no AI call."),
      h5("1. Start the register"),
      layout_columns(col_widths = c(6, 6),
        div(selectInput("hyp_from_effect", "From a Root Cause analysis (an analysed effect)", choices = NULL, width = "100%"),
            uiOutput("hyp_cause_pick")),
        div(checkboxInput("hyp_use_claims", "Add the claims the debate left contested, unresolved or never challenged", FALSE),
            checkboxInput("hyp_use_symptoms", "Add the Problem tab's symptoms as evidence", FALSE),
            textAreaInput("hyp_user_text", "Your own hypotheses, one per line (optional)", rows = 3, width = "100%"))),
      layout_columns(col_widths = c(3, 3, 3, 3),
        selectInput("hyp_generator", "Generator (adds rivals)", choices = NULL),
        selectInput("hyp_falsifier", "Falsifier (predictions, checks)", choices = NULL),
        selectInput("hyp_rater", "Rater (marks the evidence)", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("hyp_build", "Build the register", class = "btn-primary"))),
      uiOutput("hyp_estimate"),
      uiOutput("hyp_job_status_build"),
      tags$hr(),
      h5("2. The register"),
      uiOutput("hyp_summary"),
      DT::DTOutput("hyp_table"),
      uiOutput("hyp_detail"),
      layout_columns(col_widths = c(9, 3),
        textInput("hyp_new_text", NULL, placeholder = "Add a hypothesis", width = "100%"),
        actionButton("hyp_new_add", "Add hypothesis", icon = icon("plus"), class = "btn-sm")),
      tags$hr(),
      h5("3. The evidence"),
      uiOutput("hyp_matrix"),
      layout_columns(col_widths = c(6, 3, 3),
        textInput("hyp_ev_text", NULL, placeholder = "Add an evidence item (an observation, a figure, a source)", width = "100%"),
        selectInput("hyp_ev_kind", NULL, choices = stats::setNames(c("user_data", "source", "reasoning"),
                                                                    c("Your data or observation", "A source (not checked)", "Reasoning or opinion"))),
        actionButton("hyp_ev_add", "Add evidence", icon = icon("plus"), class = "btn-sm")),
      layout_columns(col_widths = c(6, 6),
        div(actionButton("hyp_rate", "Rate the evidence again", class = "btn-sm"), uiOutput("hyp_rate_estimate", inline = TRUE)),
        div(style = "text-align:right;", uiOutput("hyp_ev_remove_ui", inline = TRUE))),
      uiOutput("hyp_job_status_rate"),
      tags$hr(),
      h5("4. Checks that tell them apart"),
      uiOutput("hyp_checks"),
      uiOutput("hyp_result_form"),
      tags$hr(),
      h5("Which hypotheses exclude each other"),
      uiOutput("hyp_pairs"),
      tags$hr(),
      h5("5. Diagnosis approval"),
      uiOutput("hyp_approval"),
      div(style = "margin-top:8px;", downloadButton("hyp_pdf", "Hypothesis register (PDF)", class = "btn-sm"))
    )
  ),

  # ---- Invention ----------------------------------------------------------
  # The Invention Engine, phase 1 (R/invention_engine.R; design in
  # docs/Invention_Engine_Design.md): widen out -- many ideas from different
  # seats, with structured methods -- then narrow down: merge duplicates, check
  # the literature for prior art, seats vote (never for their own), and the
  # rules build the shortlist. Its record (`inv`) is separate from debates.
  nav_panel(
    "Invention", icon = icon("lightbulb"),
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("1. Kind of invention and problem"),
        card_body(
          fillable = FALSE,
          selectInput("inv_type", "Kind of invention", width = "100%",
                      choices = c(stats::setNames(inv_type_names(CONFIG), inv_type_names(CONFIG)), "Custom (describe it)" = ".custom")),
          uiOutput("inv_type_info"),
          conditionalPanel("input.inv_type == '.custom'",
            textAreaInput("inv_custom_desc", "Describe the kind of invention", rows = 2, width = "100%",
                          placeholder = "e.g. a kitchen tool for Indian cooking; a board-game mechanic; a crop-rotation practice"),
            actionButton("inv_custom_draft", "Draft a profile", class = "btn-sm"),
            uiOutput("inv_custom_view")),
          textAreaInput("inv_problem", "The problem", rows = 4, width = "100%",
                        placeholder = paste("What needs solving, for whom, and why today's answers fall short.",
                                            "Or leave it empty and attach documents: Draft the brief then frames the problem from them.")),
          uiOutput("inv_from_problem"),   # the Problem tab's definition (R/problem_engine.R)
          fileInput("inv_docs", "Documents (optional): papers, complaints, field notes", multiple = TRUE,
                    accept = c(".pdf", ".docx", ".txt", ".md")),
          uiOutput("inv_docs_info"),
          layout_columns(col_widths = c(6, 6),
            selectInput("inv_provider", "Judge (brief, merging, prior art)", choices = NULL),
            selectInput("inv_model", "Judge model", choices = NULL)),
          actionButton("inv_brief_btn", "Draft the brief", class = "btn-primary"),
          uiOutput("inv_brief_status"),
          helpText("Or fill in the brief yourself and go straight to step 3.")
        )
      ),
      card(
        card_header("2. Brief (edit it before generating)"),
        card_body(fillable = FALSE, uiOutput("inv_brief_ui"))
      )
    ),
    card(
      card_header("3. Generate and check ideas"),
      card_body(
        fillable = FALSE,
        layout_columns(col_widths = c(6, 2, 2, 2),
          checkboxGroupInput("inv_providers", "Providers for the seats (seats are spread across them; different models give more different ideas)",
                             choices = NULL, inline = TRUE),
          numericInput("inv_n1", "Ideas per seat", 3, min = 1, max = 5),
          numericInput("inv_n2", "Combined ideas per seat", 2, min = 0, max = 3),
          numericInput("inv_short", "Shortlist size", 6, min = 2, max = 12)),
        checkboxInput("inv_online", "Search the literature for prior art (sends search terms to Crossref, Semantic Scholar and, with a key, OpenAlex)",
                      value = TRUE, width = "100%"),
        uiOutput("inv_seats_view"),
        div(style = "margin:4px 0 8px 0;",
            actionButton("inv_shuffle", "Shuffle providers", icon = icon("shuffle"), class = "btn-sm btn-outline-secondary",
                         title = "Deal the ticked providers to different seats; each provider keeps its number of seats")),
        div(actionButton("inv_run", "Generate and check ideas", class = "btn-primary"), uiOutput("inv_estimate", inline = TRUE)),
        uiOutput("inv_job_status"),
        tags$details(class = "timing-fold", open = NA,
          tags$summary("Call timings of this run (live)"),
          plotlyOutput("inv_timing_plot", height = 250),
          div(class = "small text-muted", textOutput("inv_timing_line", inline = TRUE), " ",
              actionLink("go_timings_inv", "Bottlenecks in detail"))),
        helpText("Your problem and the ideas go to the AI providers chosen here, and search terms go to the literature services. ",
                 "For something you may want to patent, keep a dated record first, and prefer providers whose terms do not allow ",
                 "training on your inputs. 'No close match' means not found in the literature searched -- not that the idea is new.")
      )
    ),
    card(
      card_header("4. Ideas"),
      card_body(
        fillable = FALSE,
        uiOutput("inv_summary"),
        DTOutput("inv_table"),
        div(style = "margin-top:6px;",
            actionButton("inv_toggle", "Add to / remove from shortlist", class = "btn-sm"),
            downloadButton("inv_pdf", "Report (PDF)", class = "btn-sm"),
            downloadButton("inv_md", "Report (Markdown)", class = "btn-sm"),
            downloadButton("inv_csv", "Ideas (CSV)", class = "btn-sm"),
            actionButton("inv_reset", "New invention run", class = "btn-sm btn-outline-secondary")),
        # Manual cross-pollination after a run (inv_combine): checked like the run's
        # ideas, but never voted on -- so unranked; the user shortlists it or not.
        div(style = "margin-top:10px;padding:8px 10px;border:1px solid #e3e3e3;border-radius:4px;",
          tags$b("Combine ideas yourself"),
          helpText("Select 2 to 4 ideas in the table (Ctrl-click or Shift-click) and combine them into one new idea. ",
                   "It is checked for duplicates and, when the literature search is ticked in step 3, for prior art -- but it is ",
                   "not voted on, so it stays unranked: shortlist it yourself if you want it. About 3-5 AI calls, a few cents, ",
                   "1-3 minutes with the search."),
          layout_columns(col_widths = c(4, 8),
            selectInput("inv_comb_seat", "Combined by", choices = c("Automatic (a seat that wrote none of them)" = ""), width = "100%"),
            textInput("inv_comb_note", "Direction (optional)", width = "100%",
                      placeholder = "e.g. use the sensor of the first with the pricing of the second")),
          actionButton("inv_combine", "Combine selected ideas", class = "btn-sm btn-primary"),
          uiOutput("inv_comb_status")),
        uiOutput("inv_detail")
      )
    )
  ),

  # ---- Options (R/solution_evaluator.R; plan step 3, blueprint 3.5) ---------
  # Interventions compared against your criteria: AI raters give the ratings,
  # R calculates the scores, the Pareto set and how robust the ranking is.
  nav_panel(
    "Options", icon = icon("scale-balanced"),
    div(class = "opt-page",
      p(class = "text-muted small",
        "Compares the possible interventions against your criteria (multi-criteria decision analysis). Options come from the ",
        "Invention shortlist, the consensus, Root Cause's actions, a generator for the causes you accepted on the Hypotheses tab, or ",
        "you. Must-haves are checked first: an option that fails one is filtered out, never deleted. Two raters on different providers ",
        "rate every option on every criterion; R calculates the weighted scores, the Pareto set and how robust the ranking is to changes ",
        "in the weights. A challenger lists the assumptions behind the leader. No AI sets a score."),
      uiOutput("opt_method_note"),
      h5("1. Gather the options"),
      layout_columns(col_widths = c(6, 6),
        div(uiOutput("opt_sources"),
            textAreaInput("opt_user_text", "Your own options, one per line (optional)", rows = 3, width = "100%"),
            actionButton("opt_gather", "Gather the options", icon = icon("layer-group"), class = "btn-sm btn-primary")),
        div(p(class = "small", tags$b("Options for the accepted causes"), " (one AI call; needs a diagnosis accepted on the Hypotheses tab)"),
            layout_columns(col_widths = c(7, 5), selectInput("opt_generator", "Generator", choices = NULL),
                           div(style = "padding-top:1.9rem;", actionButton("opt_generate", "Generate options", class = "btn-sm"))),
            uiOutput("opt_generate_note"))),
      uiOutput("opt_job_status_generate"),
      DT::DTOutput("opt_options_table"),
      uiOutput("opt_option_edit"),
      tags$hr(),
      h5("2. Criteria, weights and must-haves"),
      uiOutput("opt_criteria_ui"),
      layout_columns(col_widths = c(5, 5, 2),
        textInput("opt_new_crit", NULL, placeholder = "Add a criterion", width = "100%"),
        textInput("opt_new_crit_guide", NULL, placeholder = "What a 5 means (optional)", width = "100%"),
        actionButton("opt_crit_add", "Add", class = "btn-sm")),
      uiOutput("opt_musts_ui"),
      layout_columns(col_widths = c(10, 2),
        textInput("opt_new_must", NULL, placeholder = "Add a must-have: a hard limit such as a budget, a law or a deadline", width = "100%"),
        actionButton("opt_must_add", "Add", class = "btn-sm")),
      tags$hr(),
      h5("3. Rate the options"),
      layout_columns(col_widths = c(3, 3, 3, 3),
        selectInput("opt_rater_a", "First rater (and the must-haves)", choices = NULL),
        selectInput("opt_rater_b", "Second rater (another provider)", choices = NULL),
        selectInput("opt_challenger", "Challenger (assumptions)", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("opt_rate", "Rate the options", class = "btn-primary"))),
      uiOutput("opt_estimate"),
      uiOutput("opt_job_status_rate"),
      tags$hr(),
      h5("4. Results"),
      uiOutput("opt_results"),
      layout_columns(col_widths = c(4, 4, 2, 2),
        selectInput("opt_ov_option", "Settle a rating: option", choices = NULL, width = "100%"),
        selectInput("opt_ov_crit", "criterion", choices = NULL, width = "100%"),
        numericInput("opt_ov_score", "your score (1-5)", 3, min = 1, max = 5, step = 1),
        div(style = "padding-top:1.9rem;", actionButton("opt_ov_set", "Set", class = "btn-sm"))),
      tags$hr(),
      h5("5. Solution approval"),
      uiOutput("opt_approval"),
      div(style = "margin-top:8px;", downloadButton("opt_pdf", "Options report (PDF)", class = "btn-sm"))
    )
  ),

  # ---- Export -------------------------------------------------------------
  nav_panel(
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
  ),

  # ---- Prompt Preview -----------------------------------------------------
  nav_panel(
    "Prompt Preview", icon = icon("eye"),
    card(
      card_header("Exact prompt an agent will receive (no API call)"),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          selectInput("preview_agent", "Agent", choices = NULL),
          numericInput("preview_round", "Round", value = 1, min = 1, max = 20)
        ),
        h6("SYSTEM"), verbatimTextOutput("preview_system"),
        h6("USER"), verbatimTextOutput("preview_user")
      )
    )
  ),

  # ---- Tokens (Token Management Engine, step 3; R/tme_budget.R, R/tme_dashboard.R)
  # The debate's token budget, what it has spent and the warnings so far; the
  # mode. Warnings only: nothing is ever stopped. A screen, never a report.
  nav_panel(
    "Tokens", icon = icon("coins"),
    layout_columns(col_widths = c(4, 8),
      card(card_header("Mode and warnings"), card_body(
        radioButtons("tme_mode", "Mode", choices = c("Economy" = "economy", "Standard" = "standard", "Comprehensive" = "comprehensive"),
                     selected = "standard"),
        tags$p(class = "small", textOutput("tme_mode_now", inline = TRUE)),
        helpText("The mode sets how much reasoning background work asks for, how many times a cut-off reply is continued, ",
                 "and the size of the budget: Economy 0.6 times the estimate, Standard 1, Comprehensive 1.8. ",
                 "It never changes the debate you designed. A new mode applies from the next debate's budget and the next call."),
        numericInput("tme_warn_tokens", "Warn at this many tokens per debate (optional)", value = NA, min = 0, step = 10000),
        numericInput("tme_warn_usd", "Warn at this many US dollars per debate (optional)", value = NA, min = 0, step = 0.1),
        helpText("Empty: the warnings use the debate's estimated budget. A limit here replaces it. ",
                 "Warnings only -- no call is stopped or shortened."),
        uiOutput("tme_unverified"))),
      card(card_header("This debate"), card_body(
        tableOutput("tme_summary"),
        tags$h6("Stages"), tableOutput("tme_stages"),
        tags$h6("Agents"), tableOutput("tme_agents"),
        helpText("* the allocation assumes a reply size: the ledger has fewer than 5 turns of that model yet. ",
                 "Reasoning and visible tokens are shown only where the provider reports them."),
        tags$h6("Warnings"), tableOutput("tme_alerts")))),
    card(card_header("Providers and models"), card_body(
      radioButtons("tme_scope", NULL, inline = TRUE, choices = c("This debate" = "debate", "Today, every process" = "today")),
      tableOutput("tme_models"),
      helpText("Ran out of room: first requests whose reply was cut off or spent its budget thinking (they were then recovered ",
               "where possible). Capabilities: whether the model has a record in config/model_capabilities.json."))),
    card(card_header("How good the estimates are (last 30 days)"), card_body(
      tableOutput("tme_accuracy"),
      helpText("Every request's output is estimated before it is sent -- from the ledger's own record of that purpose and model, ",
               "else a default -- and kept beside what it took. Typical error: the median absolute difference. The estimates ",
               "size the budget and its warnings; they never change what is sent.")))
  ),

  # ---- Call timings ---------------------------------------------------------
  nav_panel(
    "Call timings", icon = icon("stopwatch"),
    card(
      card_header("How long each AI request took"),
      card_body(
        div(class = "timing-controls",
            selectInput("tm_scope", "Process", choices = c("Latest activity since the app started" = "__latest__",
                                                            "Everything today" = "__today__"), width = "420px"),
            radioButtons("tm_y", "Height of each point", inline = TRUE,
                         choices = c("Seconds to complete" = "seconds", "Seconds per 1,000 output tokens" = "per1k")),
            checkboxInput("tm_log", "Log scale", FALSE),
            checkboxInput("tm_split", "One panel per provider", FALSE),
            downloadButton("tm_pdf", "Download PDF (chart and tables)", class = "btn-sm btn-outline-primary")),
        tags$p(tags$b(textOutput("tm_headline", inline = TRUE))),
        plotlyOutput("tm_plot", height = 440),
        helpText("One point per request, in the order made, coloured and shaped by provider; a dark × marks a request that failed. ",
                 "The time is from sending the request to the full reply, retries and their waits included -- the time you wait. ",
                 "Bands mark the stages (Planning, Round 1, Consensus, ...). Hover a point for its details. ",
                 "Updates live while a process runs: between turns in a debate, continuously for background jobs and the Workbench. ",
                 "Seconds per 1,000 output tokens separates a slow provider from a long answer."),
        tags$h6("Where the waiting went, by provider (largest first)"), tableOutput("tm_summary"),
        tags$h6("Slowest requests"), tableOutput("tm_slowest")
      )
    )
  ),

  # ---- Billing (R/billing.R; the user's design, 2026-12-25) -----------------
  # Fees per stage (INR), the author and the client: every report of a stage
  # carries them under its title. Saved in prefs/billing.json.
  nav_panel(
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
  ),

  # ---- Settings -----------------------------------------------------------
  nav_panel(
    "Settings", icon = icon("gear"),
    layout_columns(
      col_widths = c(6),
      # R/ui_prefs.R: which tabs are shown, saved to prefs/ui_prefs.json and applied
      # whenever the app starts. Home and Settings are always shown.
      card(card_header("Tabs to show"), card_body(
        checkboxGroupInput("visible_tabs", NULL, choices = OPTIONAL_TABS, selected = OPTIONAL_TABS, inline = TRUE, width = "100%"),
        div(actionLink("tabs_all", "Check all"), " | ", actionLink("tabs_none", "Uncheck all"), " | ", actionLink("tabs_debate", "Debate only"), " | ",
            actionLink("tabs_invention", "Invention only")),
        p(class = "small text-muted", style = "margin-top:6px;",
          "Unticked tabs are hidden, and your choice is remembered the next time the app starts. Home and Settings are always shown. ",
          "Hiding a tab only hides it: nothing it does is switched off, and the app shows it again if it needs to take you there."))),
      # R/usage_ledger.R: every AI request the app has made, kept in usage/.
      card(card_header("Token and cost ledger"), card_body(fillable = FALSE,
        p(class = "small text-muted", "Every AI request the app has made -- debates (with their preparation), the Invention tab, ",
          "the Topic Finder, the Workbench, key tests -- recorded as the provider reported it and priced at the rates in ",
          "config/pricing.json when it was made. Kept in the usage/ folder, whether or not a session is saved."),
        uiOutput("ledger_totals"),
        DTOutput("ledger_table"),
        div(style = "margin-top:6px;", actionButton("ledger_refresh", "Refresh", class = "btn-sm"),
            downloadButton("dl_ledger", "Full ledger (CSV, one row per request)", class = "btn-sm")))),
      # R/settings_snapshot.R: every setting of every tab as text, for diagnosing a run.
      card(card_header("Diagnostics: all settings"), card_body(fillable = FALSE,
        p(class = "small text-muted", "Every setting of every tab, the participants, the plan, the state of the work, which ",
          "providers have keys (never the keys), the configuration files and the versions -- as one text file, for finding out ",
          "why a debate project went wrong. A copy is written automatically to the diagnostics folder each time a deliberation ",
          "starts, and the report bundle includes one. API keys and email addresses are never written; the topic, background ",
          "and rules are."),
        downloadButton("dl_settings", "Download all settings (text file)", class = "btn-sm"))),
      card(card_header("API keys"), card_body(
        # Must match resolve_api_key(): env var > key typed here > keys file.
        p(class = "text-muted", "Each provider's key comes from the first of: an environment variable, a key typed or loaded here, then .secrets/keys.txt. ",
          "Keys typed or loaded here are used for this session and are never written to the app's files (Remember, below, keeps them in your browser instead). A newly keyed provider is ticked unless it is opt-in (OpenAI, Claude, Perplexity): tick those yourself."),
        # A key file from the user's own computer (the same provider=key lines as
        # .secrets/keys.txt): read into this session, the uploaded copy deleted at once.
        fileInput("keys_file", NULL, buttonLabel = "Load keys from a file...", placeholder = "provider=key lines, as in keys.txt",
                  accept = c(".txt", "text/plain"), width = "100%"),
        uiOutput("key_inputs"),
        checkboxInput("keys_remember", "Remember these keys on this computer, in this browser", value = FALSE, width = "100%"),
        p(class = "small text-muted", style = "margin-top:-6px;",
          "Remembered keys are kept in this browser's storage on your computer (not on the app's server) and filled in the next time ",
          "you open the app here. Anyone who uses this computer account and browser could find them: use it only on your own computer, ",
          "ideally with keys that have a spending limit. Untick to remove them."),
        actionButton("save_keys", "Use these keys", class = "btn-sm"),
        actionButton("test_keys", "Test keys and credits (turn off failing)", class = "btn-sm"),
        uiOutput("key_test_result"),
        hr(),
        actionButton("clear_cache", "Clear response cache", class = "btn-sm"),
        textOutput("cache_status"),
        hr(),
        # R/speech.R: Windows speech, one announcement at a time, never blocking the app.
        checkboxInput("speak_stages", "Announce completed stages aloud (debate rounds, consensus, invention stages, background jobs, workbench)",
                      value = TRUE, width = "100%"),
        actionButton("speak_test", "Test the voice", class = "btn-sm"))),
      # Claim adjudication, step 3: cited sources are looked up in open
      # scholarly databases. Free; no key needed for Crossref.
      card(card_header("Source checks (claim adjudication)"), card_body(
        checkboxInput("cae_check_sources", "Check cited sources against Crossref, Semantic Scholar and OpenAlex", value = TRUE),
        checkboxInput("cae_strict_sources", "A critical claim can be Supported only if at least one of its sources was found there (a preprint counts only once published)", value = TRUE),
        # arXiv (the user's choice, 2026-12-24): exact arXiv ids, abstracts other
        # services lack, and prior art for technical inventions. Reaches the
        # background jobs through DELIB_ARXIV (source_arxiv_on()).
        checkboxInput("src_arxiv", "Also look up arXiv: cited arXiv papers by their id, abstracts the other services lack, and prior art for technical inventions", value = TRUE),
        textInput("cae_crossref_email", "Contact email for Crossref's faster lane (optional)", value = "", placeholder = "leave blank -- nothing is sent"),
        p(class = "small text-muted", "The email, if given, is sent to Crossref only. Lookups are cached in cache/sources, so each source is looked up once. ",
          "Unticking the first box also stops the methodology audit looking up open-access full texts and abstracts (Europe PMC, Crossref, Semantic Scholar), ",
          "and unticks the Invention tab's literature search. arXiv allows one request every 3 seconds, so its lookups are slower. ",
          "A preprint (arXiv, bioRxiv, medRxiv, SSRN...) is marked as not peer reviewed; it counts as a reliable source only when its published version is known."),
        uiOutput("source_key_status")))
    )
  )
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {
  cfg <- CONFIG
  # The Token Management Engine's mode chosen on the Tokens tab last time
  # (prefs/tme.json), for this session's copy of the settings.
  tme_saved <- tryCatch(tme_prefs_read(), error = function(e) list(mode = NA_character_))
  if (!is.na(tme_saved$mode)) cfg$tme$mode <- tme_saved$mode
  # Installed desktop build only (R/desktop.R): stop once the last tab is closed.
  desktop_watch(session)

  rv <- reactiveValues(
    agents = default_agents(cfg, DEFAULT_ACTIVE),
    plan = NULL, plan_msg = NULL,
    history = list(), kg = empty_kg(), analytics = NULL, consensus = NULL,
    running = FALSE, stop_requested = FALSE,
    current_speaker = NULL, formatted_output = "",
    ui_keys = list(),
    keys_rev = 0,            # bumped when .secrets/keys.txt is reloaded (refresh_api_keys)
    usage_log = list(),  # the debate's meter: one record per AI request (from the strict ledger)
    tme_plan = NULL, tme_plan_args = NULL,      # the debate's token budget (R/tme_budget.R), set when it starts
    roster_ready = FALSE,   # the Participants step done for the current plan (built from it, or composed by hand)
    gate_flash_until = NULL,   # after a premature Run click: show the missing steps above Run until then (30 s)
    tme_alerts = list(), tme_fired = character(0),   # the budget warnings shown for this debate
    debate_id = NULL,    # the debate the current transcript belongs to (set by Run, or by loading one)
    next_debate_id = new_debate_id(),   # the debate being prepared: planner / role calls count toward it
    run_log = list(),    # activity log: run clicks, API calls, warnings/errors (Debate Setup tab)
    loaded_providers = NULL,  # one-shot: providers a just-loaded debate needs active
    cae = NULL,              # Claim Adjudication Engine store for the current debate (R/claim_*.R)
    mth_attachments = list(),  # full texts attached for the methodology audit (this session only)
    inv = NULL,              # the invention run (R/invention_engine.R); saved with the session
    inv_docs = list(),       # documents read for the invention brief (this session only, never saved)
    inv_custom = NULL,       # a drafted profile for a custom kind of invention
    inv_token = 0,           # bumped when the invention run is replaced: stale job results are dropped
    inv_brief_rev = 0,       # bumped when the brief editor must be redrawn (drafted, loaded, reset)
    debate_token = 0         # bumped when a new debate starts or one is loaded: a background
                             # result for an older debate is then discarded, never applied
  )

  # ---- background jobs (R/bg_jobs.R) ---------------------------------------
  # Long AI work runs in its own R process so the app stays usable: one job per
  # kind ("tf" = Topic Finder, "cae" = claim adjudication). Polled once a
  # second; on completion its handler gets bg_status() and applies the result.
  jobs <- reactiveValues(list = list(), progress = list())
  job_handlers <- new.env()
  # Spoken announcements (R/speech.R), unless switched off in Settings.
  announce <- function(text) if (!identical(isolate(input$speak_stages), FALSE)) speak_loudly(text)
  observeEvent(input$speak_test, {
    if (!speech_available()) { showNotification("Speech is not available on this system.", type = "warning"); return() }
    speak_loudly("The Deliberation Lab will announce completed stages like this.")
  })
  # ---- keys added or removed while the app runs ------------------------------
  # Providers with a usable key, re-read whenever keys.txt was reloaded: every
  # provider list and fallback order goes through this.
  keyed_now <- function() { rv$keys_rev; available_providers(cfg, rv$ui_keys) }
  # Reacts to a reload of the FILE only -- a key typed in Settings has its own
  # handler -- comparing the file's keys before and after, with this session's typed keys.
  keys_version_seen <- KEYS_STATE$version
  observe({
    invalidateLater(3000, session)
    refresh_api_keys()                                   # shared by all sessions; cheap when nothing changed
    if (identical(KEYS_STATE$version, keys_version_seen)) return()
    keys_version_seen <<- KEYS_STATE$version
    ui <- isolate(rv$ui_keys)
    was <- available_providers(cfg, ui, file_keys = KEYS_STATE$previous)
    now_av <- available_providers(cfg, ui)
    added <- setdiff(now_av, was); removed <- setdiff(was, now_av)
    rv$keys_rev <- isolate(rv$keys_rev) + 1
    # A new key ticks its provider by the start-up rule (opt-in ones stay unticked);
    # a removed key unticks its provider, which could no longer answer.
    cur <- isolate(input$active_providers) %||% character(0)
    updateCheckboxGroupInput(session, "active_providers",
                             selected = union(setdiff(cur, removed), setdiff(added, OPT_IN_PROVIDERS)))
    lab <- function(ids) paste(vapply(ids, function(p) provider_by_id(cfg, p)$label %||% p, ""), collapse = ", ")
    msg <- paste0("Keys reloaded from .secrets/keys.txt.",
                  if (length(added)) paste0(" Now available: ", lab(added), ".") else "",
                  if (length(removed)) paste0(" No longer available: ", lab(removed), ".") else "")
    log_event("INFO", msg); showNotification(msg, type = "message", duration = 10)
  })
  # ---- tabs shown (R/ui_prefs.R) -------------------------------------------
  # At start: the saved choice goes into the checkboxes and the other tabs are
  # hidden. Each change is applied at once and saved for the next start.
  apply_tabs <- function(show) for (t in OPTIONAL_TABS) if (t %in% show) nav_show("navbar", t) else nav_hide("navbar", t)
  local({
    saved <- read_ui_prefs()$visible_tabs
    updateCheckboxGroupInput(session, "visible_tabs", selected = saved)
    apply_tabs(saved)
  })
  observeEvent(input$visible_tabs, {
    show <- input$visible_tabs %||% character(0)
    apply_tabs(show)
    if (!isTRUE(write_ui_prefs(show))) showNotification("Could not save the tab choice; it applies to this session only.", type = "warning")
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  for (pr in names(TAB_PRESETS)) local({
    p <- pr
    observeEvent(input[[paste0("tabs_", p)]], updateCheckboxGroupInput(session, "visible_tabs", selected = TAB_PRESETS[[p]]))
  })
  # Go to a tab, showing it first if it is hidden (the app moves the user to the
  # Planner and to Participants itself).
  go_tab <- function(tab) {
    if (tab %in% OPTIONAL_TABS && !tab %in% (isolate(input$visible_tabs) %||% character(0))) {
      nav_show("navbar", tab)
      showNotification(paste0("The ", tab, " tab was hidden; it is shown for now. Tick it in Settings > Tabs to show to keep it."), type = "message")
    }
    nav_select("navbar", tab)
  }

  job_stage <- new.env()                              # last announced-stage key per job kind
  job_running <- function(kind) !is.null(jobs$list[[kind]])
  job_last <- new.env()                                # the job each kind finished last (record_job_usage)
  job_finish <- function(kind, job, st = bg_status(job)) {
    job_last[[kind]] <- job
    # Spoken: the job's end -- not when the user cancelled it.
    lab <- job$label %||% isolate(jobs$list[[kind]])$label %||% "Background job"
    if (identical(st$state, "done")) announce(paste0(lab, " complete."))
    else if (identical(st$state, "failed")) announce(paste0(lab, " failed."))
    if (exists(kind, envir = job_stage, inherits = FALSE)) rm(list = kind, envir = job_stage)
    l <- jobs$list; l[[kind]] <- NULL; jobs$list <- l
    pr <- jobs$progress; pr[[kind]] <- NULL; jobs$progress <- pr
    h <- job_handlers[[kind]]
    if (exists(kind, envir = job_handlers, inherits = FALSE)) rm(list = kind, envir = job_handlers)
    bg_cleanup(job)
    # A job that failed or was cancelled was still billed for the calls it made:
    # bring its ledger rows into the debate's meter and the Run log too (a
    # finished job's handler does this itself, with its own fallback).
    if (!identical(st$state, "done")) tryCatch(record_job_usage(kind, list()), error = function(e)
      log_event("WARN", paste0("Could not read a stopped job's usage from the ledger: ", conditionMessage(e))))
    if (is.function(h)) tryCatch(h(st), error = function(e)
      log_event("ERROR", paste0("Applying a background result failed: ", conditionMessage(e))))
  }
  job_start <- function(kind, task, args, secrets, label, on_done) {
    if (job_running(kind)) {
      busy <- isolate(jobs$list[[kind]])$label %||% "Another job"
      showNotification(paste0(busy, " is still running: wait for it, or cancel it, before starting ", tolower(label), "."), type = "warning")
      return(FALSE)
    }
    # The job's AI calls go to the strict ledger under its debate / invention run / Topic Finder.
    uctx <- usage_ctx_for(switch(kind, inv = "invention", tf = "topic", rca = "root cause analysis", hyp = "hypotheses", opt = "options", prob = "problem definition", "claim adjudication"))
    job <- tryCatch(bg_start(task, args, secrets, app_dir = APP_DIR, label = label, usage_ctx = uctx), error = function(e) e)
    if (inherits(job, "error")) {
      showNotification(paste0("Could not start ", label, ": ", conditionMessage(job)), type = "error"); return(FALSE)
    }
    job_handlers[[kind]] <- on_done
    if (!is.null(job$sync_result)) { job_finish(kind, job); return(TRUE) }   # DELIB_BG_SYNC (tests)
    l <- jobs$list; l[[kind]] <- job; jobs$list <- l
    log_event("INFO", paste0(label, " started in the background."))
    TRUE
  }
  # A closed tab -- closed, reloaded, or its connection lost -- cannot get its
  # session back, and nothing it computes is saved without a button press: its
  # background jobs are cancelled at once (each is an R process of about 85 MB, measured 2026-12-28,
  # still calling paid APIs), and a running deliberation stops at its next turn
  # (run_round / run_seat / round_tail check session_closed()). The Workbench is
  # left to finish: it writes its answers to disk and can resume. (Memory
  # review, 2026-12-28.)
  session_closed <- function() isTRUE(tryCatch(session$isClosed(), error = function(e) FALSE))
  session$onSessionEnded(function() {
    l <- isolate(jobs$list)
    for (kind in names(l)) {
      try(bg_cancel(l[[kind]]), silent = TRUE); try(bg_cleanup(l[[kind]]), silent = TRUE)
      message("Deliberation Lab: the tab closed -- background job '", l[[kind]]$label %||% kind, "' cancelled.")
    }
    if (isTRUE(isolate(rv$running))) message("Deliberation Lab: the tab closed -- its deliberation stops at the next turn.")
  })
  job_cancel <- function(kind) {
    job <- isolate(jobs$list[[kind]]); if (is.null(job)) return(invisible())
    bg_cancel(job); job_finish(kind, job, list(state = "cancelled", elapsed = 0))
  }
  observe({
    if (!length(jobs$list)) return()
    invalidateLater(1000, session)
    for (kind in names(jobs$list)) {
      job <- jobs$list[[kind]]
      st <- bg_status(job)
      if (identical(st$state, "running")) {
        pr <- isolate(jobs$progress); pr[[kind]] <- st; jobs$progress <- pr
        # An Invention run's stages are announced as each one ends (R/speech.R).
        if (identical(job$label, "Invention run")) {
          now <- inv_stage_of(st$progress); was <- job_stage[[kind]] %||% ""
          if (nzchar(now) && !identical(now, was)) {
            if (was %in% names(INV_STAGE_SPEECH)) announce(INV_STAGE_SPEECH[[was]])
            job_stage[[kind]] <- now
          }
        }
      }
      else isolate(job_finish(kind, job, st))
    }
  })
  # A status line with a Cancel button, while a job of this kind runs.
  job_status_ui <- function(kind, label) {
    if (!job_running(kind)) return(NULL)
    label <- jobs$list[[kind]]$label %||% label
    st <- jobs$progress[[kind]] %||% list(progress = "", elapsed = 0)
    msg <- st$progress %||% ""
    div(class = "job-status",
        tags$b(label, ": "), if (nzchar(msg)) msg else "starting...",
        span(class = "job-status-elapsed", sprintf(" (%d s; the app stays usable)", as.integer(st$elapsed %||% 0))),
        actionButton(paste0("cancel_job_", kind), "Cancel", class = "btn-sm btn-outline-secondary", style = "margin-left:8px;"),
        job_progress_bar(msg))
  }
  # The bar under a job's status line: the fraction when the step says "k of n"
  # ("seat 2 of 6", "idea 7 of 18"), else a moving striped bar for a single step
  # (drafting a brief) -- so the user can see the job is alive either way.
  job_progress_bar <- function(msg) {
    m <- regmatches(msg, regexec("([0-9]+) of ([0-9]+)", msg))[[1]]
    frac <- if (length(m) == 3 && as.numeric(m[3]) > 0) min(1, as.numeric(m[2]) / as.numeric(m[3])) else NA
    div(class = "progress job-progress", role = "progressbar",
        div(class = if (is.na(frac)) "progress-bar progress-bar-striped progress-bar-animated" else "progress-bar",
            style = sprintf("width:%d%%;", if (is.na(frac)) 100L else max(3L, as.integer(round(100 * frac))))))
  }
  observeEvent(input$cancel_job_tf,  { job_cancel("tf");  showNotification("Topic Finder stopped.", type = "message") })
  observeEvent(input$cancel_job_cae, {
    lab <- isolate(jobs$list[["cae"]])$label %||% "Claim adjudication"
    job_cancel("cae"); showNotification(paste(lab, "stopped."), type = "message") })
  output$tf_job_status  <- renderUI(job_status_ui("tf", "Topic Finder"))
  output$cae_job_status <- renderUI(job_status_ui("cae", "Claim adjudication"))

  reasoning_effort <- reactive(REASONING_EFFORT_LEVELS[input$reasoning_effort_idx])
  output$reasoning_effort_label <- renderText(paste0("Level: ", tools::toTitleCase(reasoning_effort())))

  # Provider used for planner / moderator / consensus meta-calls.
  # A provider picker and its model picker (merged 2026-12-25: eight tabs had
  # their own copy): when the provider changes, its models are offered with a
  # fast one preselected and the thinking ones marked (meta_model_choices). The
  # getter returns the chosen model if it belongs to the chosen provider, else
  # NULL -- the provider's fast default -- e.g. while the picker catches up.
  model_picker <- function(provider_id, model_id) {
    observeEvent(input[[provider_id]], {
      mc <- meta_model_choices(cfg, input[[provider_id]])
      updateSelectInput(session, model_id, choices = mc$choices, selected = mc$selected)
    })
    function() {
      p <- input[[provider_id]] %||% ""; m <- input[[model_id]] %||% ""
      if (nzchar(m) && nzchar(p) && m %in% provider_models(cfg, p)$models) m else NULL
    }
  }
  meta_key <- reactive(resolve_api_key(cfg, input$meta_provider, rv$ui_keys))
  meta_model <- model_picker("meta_provider", "meta_model")

  # Ordered fallback providers (with keys) for the meta-calls, so a failed/timed-
  # out meta provider (e.g. Sarvam) hands off to a working one before dropping to
  # the heuristic. Same priority as agent failover (DeepSeek first = cheapest),
  # excluding the primary and `local` (slow/unreliable for structured JSON).
  meta_fallbacks <- function(primary) {
    keyed  <- keyed_now()
    pri    <- PROVIDER_PRIORITY
    # Exclude local and perplexity: neither is suited to the structured-JSON meta
    # calls (local is slow; perplexity's web models aren't tuned for strict JSON
    # and bill a per-request search fee).
    ranked <- c(intersect(pri, keyed),
                setdiff(intersect(provider_ids(cfg), keyed), c(pri, "local", "gpt4all", "perplexity")))
    ranked <- setdiff(ranked, c(primary, "local", "gpt4all", "perplexity"))
    lapply(ranked, function(p) list(provider = p, key = resolve_api_key(cfg, p, rv$ui_keys)))
  }

  # Model override map from the Debate Setup selectors (provider_id -> model).
  model_for <- function(provider_id) {
    v <- input[[paste0("model_", provider_id)]]
    if (is.null(v) || !nzchar(v)) NULL else v
  }

  # ---- strict token/cost ledger (R/usage_ledger.R) ------------------------
  # llm_chat() records every request it made into this session's buffer; the
  # code that made the call then reports it with log_usage(), which LABELS those
  # rows (call type, agent, round, and the debate or job they belong to), writes
  # them to the permanent ledger and -- for the debate's own calls -- adds them to
  # the debate's meter. So one logical call that took a JSON retry or a failover
  # is recorded as the two or three requests it really was, each at its own
  # provider's price.
  session$userData$usage_pending <- new.env()
  session$userData$usage_pending$rows <- list()
  # Which record a call belongs to, by its type.
  usage_ctx_for <- function(call_type) {
    topic <- isolate(input$topic) %||% ""
    if (call_type %in% PREP_CALL_TYPES)
      return(list(context_type = "debate", context_id = isolate(rv$next_debate_id), context_label = topic, phase = "preparation"))
    if (startsWith(call_type, "topic"))
      return(list(context_type = "topic_finder", context_id = paste0("topics-", format(Sys.Date())),
                  context_label = isolate(tf$doc_name) %||% "", phase = ""))
    if (startsWith(call_type, "invention"))
      return(list(context_type = "invention", context_id = inv_usage_id(), context_label = isolate(rv$inv$type) %||% "", phase = ""))
    if (call_type %in% c("key test", "other"))
      return(list(context_type = "maintenance", context_id = "maintenance", context_label = call_type, phase = ""))
    list(context_type = "debate", context_id = isolate(rv$debate_id) %||% isolate(rv$next_debate_id), context_label = topic,
         phase = if (isTRUE(isolate(rv$running))) "run" else "after run")
  }
  # Label rows, write them to the ledger, add the debate's to its meter, and show
  # each request in the Run log (level "API").
  usage_commit <- function(rows, write = TRUE) {
    if (!length(rows)) return(invisible())
    df <- do.call(rbind, rows)
    if (write && !isTRUE(usage_write(df))) log_event("WARN", "The usage ledger could not be written (usage/); the debate's record keeps these calls.")
    for (k in seq_len(nrow(df))) {
      x <- df[k, ]
      if (identical(x$context_type, "debate") && x$context_id %in% c(isolate(rv$debate_id), isolate(rv$next_debate_id)))
        rv$usage_log <- c(isolate(rv$usage_log), list(usage_row_to_record(x)))
      det <- paste0(x$call_type, if (!is.na(x$round)) paste0(" R", x$round) else "", if (nzchar(x$agent)) paste0(" [", x$agent, "]") else "")
      toks <- if (!isTRUE(x$usage_reported)) " | usage NOT reported" else
        sprintf(" | %s+%s tok%s", format(x$prompt_tokens, big.mark = ","), format(x$completion_tokens, big.mark = ","),
                if (!is.na(x$cached_prompt_tokens) && x$cached_prompt_tokens > 0) sprintf(" (%s cached in)", format(x$cached_prompt_tokens, big.mark = ",")) else "")
      money <- switch(x$status, app_cache = " | from the app's cache, free", failed = " | failed, not billed",
                      if (!is.na(x$cost_usd)) sprintf(" | $%.5f%s", x$cost_usd, if (!isTRUE(x$priced)) " (model not priced: default rate)" else "") else "")
      log_event("API", paste0(det, " | ", x$provider, "/", x$model, if (x$status == "failed_billed") " | FAILED but billed" else "", toks, money))
    }
    invisible()
  }
  log_usage <- function(call_type, provider, model, usage, cached, agent = NA, round = NA, ctx = NULL) {
    ctx <- ctx %||% usage_ctx_for(call_type)
    note <- list(call_type = call_type, agent = if (is.na(agent)) NULL else as.character(agent),
                 round = if (is.na(round)) NULL else round)
    if (isTRUE(attr(usage, "not_sent", exact = TRUE))) return(invisible())   # no request was made (missing key)
    buf <- session$userData$usage_pending
    seq <- attr(usage, "ledger_seq", exact = TRUE)
    if (is.numeric(seq)) {
      # This call's own row, and any retries made before it -- never a later
      # call's (several calls can be made before the first is logged).
      take <- vapply(buf$rows, function(r) { s <- attr(r, "ledger_seq", exact = TRUE); !is.numeric(s) || s <= seq }, NA)
      rows <- buf$rows[take]; buf$rows <- buf$rows[!take]
      if (!length(rows)) return(invisible())                  # already claimed (logged twice)
    } else { rows <- buf$rows; buf$rows <- list() }
    if (length(rows)) {
      rows <- lapply(rows, function(r) {
        for (k in c("context_type", "context_id", "context_label", "phase")) r[[k]] <- as.character(ctx[[k]] %||% "")
        r$call_type <- call_type; r$agent <- note$agent %||% ""; r$round <- if (is.null(note$round)) NA_real_ else as.numeric(note$round)
        r })
    } else {
      # Nothing was captured (the call bypassed llm_chat, e.g. a stubbed model in
      # the tests, or a job whose own rows are missing): record what was reported.
      if (is.null(usage) && !isTRUE(cached) && is.null(model)) return(invisible())
      rows <- list(usage_row(cfg$pricing, provider, model, usage, app_cached = isTRUE(cached), ok = TRUE, ctx = ctx, note = note))
    }
    usage_commit(rows)
  }
  # Rows nobody labelled (a call with no log_usage after it) are written as "other"
  # rather than lost.
  observe({
    invalidateLater(5000, session)
    buf <- session$userData$usage_pending
    if (length(buf$rows)) { rows <- buf$rows; buf$rows <- list()
      ctx <- usage_ctx_for("other")
      usage_commit(lapply(rows, function(r) { r$context_type <- ctx$context_type; r$context_id <- ctx$context_id
                                              r$context_label <- "unlabelled call"; r$call_type <- "other"; r })) }
  })
  # A background job's calls were written to the ledger by the job itself:
  # read them back (for the debate's meter and the Run log); if the job wrote none
  # (it bypassed llm_chat), record what it reported instead.
  record_job_usage <- function(kind, reported) {
    job <- job_last[[kind]]
    rows <- if (!is.null(job$usage_ctx)) tryCatch({
      d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL) else NULL
    if (!is.null(rows) && nrow(rows)) {
      # already in the ledger: meter and Run log only
      usage_commit(lapply(seq_len(nrow(rows)), function(k) rows[k, ]), write = FALSE)
      return(invisible())
    }
    for (u in reported) log_usage(u$call_type %||% job$label %||% "job", u$provider, u$model, u$usage, u$cached,
                                  round = u$round %||% NA, ctx = job$usage_ctx)
  }
  inv_usage_id <- function() {
    inv <- isolate(rv$inv)
    if (!is.null(inv$created_at)) paste0("invention-", format(inv$created_at, "%Y%m%d-%H%M%S")) else "invention"
  }

  # Append an entry to the Run log (Debate Setup tab). level is
  # "ERROR" | "WARN" | "INFO" | "API" (API = per-call trace, not counted as an
  # issue in the summary). Bounded to the most recent 400 entries.
  # Report the input load of a turn's prompt to the run log, just before it is
  # sent. Uses llm_count_tokens -- the same estimator llm_chat uses for its
  # context-window guard -- so the number here and the one that can reject a
  # request are always the same. Split into system/user because they grow for
  # different reasons: the system block is persona + rules (roughly fixed), the
  # user block carries the topic, background and the rolling history window.
  log_prompt_load <- function(agent, round, msgs) {
    part <- function(role) {
      txt <- vapply(Filter(function(m) identical(m$role, role), msgs),
                    function(m) as.character(m$content %||% ""), character(1))
      llm_count_tokens(txt)
    }
    sys_t <- part("system"); usr_t <- part("user"); tot <- sys_t + usr_t
    prov <- provider_by_id(cfg, agent$provider)
    ctx  <- suppressWarnings(as.numeric(prov$context_window %||% NA))
    pct  <- if (!is.na(ctx) && ctx > 0) paste0(" = ", round(100 * tot / ctx), "% of ",
                                               format(ctx, big.mark = ","), " ctx") else ""
    msg <- sprintf("Prompt load R%d [%s] %s/%s | ~%s in (sys %s + user %s)%s",
                   round, agent$name, agent$provider, agent$model %||% "?",
                   format(tot, big.mark = ","), format(sys_t, big.mark = ","),
                   format(usr_t, big.mark = ","), pct)
    # Crowding the window is worth a warning: the output budget gets squeezed
    # first (effective_output_tokens), and past the window the call is refused.
    if (!is.na(ctx) && tot > 0.75 * ctx) log_event("WARN", paste0(msg, " -- nearing the context window"))
    else log_event("API", msg)
  }

  # Why a meta call was handed on, for the failover log lines. A rate limit, a
  # timeout and a model that cannot hold JSON all produce the same "failed over"
  # line without this.
  failover_reason <- function(res) {
    f <- res$failovers %||% character(0)
    if (length(f) == 0) "" else paste0(" Reason -- ", paste(f, collapse="; "))
  }

  log_event <- function(level, msg) {
    entry <- list(time = format(Sys.time(), "%H:%M:%S"), level = level, msg = as.character(msg))
    rv$run_log <- c(rv$run_log, list(entry))
    if (length(rv$run_log) > 400) rv$run_log <- utils::tail(rv$run_log, 400)
  }

  # ---- Home status --------------------------------------------------------
  output$home_status <- renderUI({
    avail <- keyed_now()
    tags$div(
      labelled_list("Providers with keys", vapply(avail, function(id) provider_by_id(cfg, id)$label, character(1))),
      tags$p(tags$b("Agents: "), length(rv$agents)),
      tags$p(tags$b("Rounds completed: "),
             if (length(rv$history) == 0) 0 else as.integer(max(vapply(rv$history, function(h) h$round, numeric(1))))),
      tags$p(tags$b("Estimated cost this debate: "),
             sprintf("~$%.4f", sum(usage_to_df(rv$usage_log, cfg$pricing)$cost, na.rm = TRUE))),
      tags$p(tags$b("Cache entries: "), llm_cache_size())
    )
  })

  # ---- Project status (Home; R/project_status.R) ----------------------------
  project_status_now <- reactive({
    ts <- rv$topic_source; topic <- trimws(input$topic %||% "")
    src <- if (is.list(ts) && identical(ts$text, topic)) ts$source %||% "" else ""   # a topic edited since is the user's own
    project_status(list(
      topic = topic, topic_source = src, tf_issues = NROW(tf$issues), tf_doc = tf$doc_name %||% "",
      prob = rv$prob, inv = rv$inv, plan = rv$plan, plan_topic = rv$plan$topic_planned %||% "",
      agents = rv$agents, roster_ready = rv$roster_ready, roster_stale = rv$roster_stale,
      active_dimensions = dims_active(),
      mode = input$mode, moderator = input$moderator, objective = input$objective, n_rounds = input$n_rounds,
      history = rv$history, running = rv$running, kg = rv$kg, cae = rv$cae, consensus = rv$consensus, rca = rv$rca,
      saved_as = rv$saved_as, saved_at = rv$saved_at, reports_at = rv$reports_at,
      stages = ps_stage_lines(), methods = prob_methods()))
  })
  output$project_status <- renderUI({
    nm <- rv$saved_as %||% ""
    if (!nzchar(nm)) nm <- trimws(input$debate_title %||% "")
    HTML(project_status_html(project_status_now(), nm, go_input = "ps_go"))
  })
  observeEvent(input$ps_go, { if (nzchar(input$ps_go %||% "") && input$ps_go != "Home") go_tab(input$ps_go) })

  output$token_warning <- renderUI({
    if (is.null(input$max_tokens)) return(NULL)
    thinking <- Filter(function(p) isTRUE(provider_by_id(cfg, p)$thinking), input$active_providers)
    # Warn per provider using its EFFECTIVE budget (slider clamped by the
    # provider's max_tokens cap) -- so a thinking provider capped below the
    # threshold is flagged even when the slider itself is high enough.
    low <- Filter(function(p) provider_max_tokens(cfg, p, input$max_tokens) < THINKING_MIN_TOKENS, thinking)
    if (length(low) == 0) return(NULL)
    labels <- vapply(low, function(p) paste0(provider_by_id(cfg, p)$label, " (",
                                             provider_max_tokens(cfg, p, input$max_tokens), ")"), character(1))
    tags$div(style = "color:#8a6d00;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;padding:6px 8px;font-size:88%;",
             paste0(paste(labels, collapse = ", "),
                    if (length(low) > 1) " use thinking mode" else " uses thinking mode",
                    " with an effective budget below ", THINKING_MIN_TOKENS,
                    " and may return empty turns. Raise Max Tokens, or the provider's max_tokens cap."))
  })

  # =========================================================================
  # PLANNER
  # =========================================================================
  # Restore the shipped default ruleset (config/critical_rules.txt) after free edits.
  observeEvent(input$reset_critical_rules, {
    updateTextAreaInput(session, "critical_rules", value = CONFIG$critical_rules %||% "")
    showNotification("Critical rules reset to the default set.", type = "message")
  })

  # The selected narrative/myth type as a prompt line, or NULL when unset.
  # Preset -> its configured fragment; Custom -> the user's own description.
  # Gated on the Narrative Forge mode to match the control's visibility: the
  # selector only shows in that mode, and a value chosen there must not keep
  # injecting a NARRATIVE TARGET into other modes from its hidden state.
  narrative_fragment <- function() {
    if (!identical(input$mode, "Narrative Forge")) return(NULL)
    sel <- input$narrative_type %||% ""
    if (!nzchar(sel)) return(NULL)
    if (identical(sel, "__custom__")) {
      d <- trimws(input$narrative_type_custom %||% "")
      return(if (nzchar(d)) paste0("NARRATIVE TARGET (custom type): ", d) else NULL)
    }
    nt <- cfg_find(cfg$narrative_types, sel)
    if (is.null(nt)) return(NULL)
    paste0("NARRATIVE TARGET -- ", nt$name, ": ", nt$prompt_fragment %||% nt$description %||% "")
  }

  observeEvent(input$run_planner, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before planning another."))
    if (!nzchar(trimws(input$topic %||% ""))) return(step_block("The Planner needs a topic first.",
      c("Planner tab: write the topic -- or send one from the Problem tab or the Topic Finder.")))
    key <- meta_key()
    # numericInput becomes NA when cleared; NA would break head()/messaging.
    n_hint <- if (is.null(input$planner_n_hint) || is.na(input$planner_n_hint)) NULL else input$planner_n_hint
    withProgress(message = "Planning deliberation...", value = 0.5, {
      # The planner sees the narrative target as part of the brief, so it
      # designs dimensions/lenses (or experts) for that kind of story.
      pd <- input$problem_details
      nf <- narrative_fragment()
      if (!is.null(nf)) pd <- trimws(paste(pd %||% "", nf, sep = "\n\n"))
      # cfg_live(): the planner's role vocabulary must reflect roles imported
      # or deleted this session, not the snapshot taken at app start.
      out <- run_planner(input$topic, cfg_live(), input$meta_provider, key,
                         n_agents_hint = n_hint, use_cache = input$use_cache,
                         problem_details = pd,
                         fallbacks = meta_fallbacks(input$meta_provider),
                         model = meta_model(),
                         panel = input$panel_design %||% "five_role",
                         # The user's own run settings. Without these the planner
                         # re-recommends from scratch and the plan report shows a
                         # recommendation the user already overrode.
                         settings = list(mode = input$mode,
                                         moderator = input$moderator,
                                         objective = input$objective))
    })
    # The Problem tab's structure (when this topic came from there, unchanged):
    # its recommended method sets the recommended mode, moderator and objective,
    # and the problem's categories are added to the dimensions (the user's
    # choice, 2026-12-26). A narrative target, below, still overrides the mode.
    pa <- if (!is.null(out$plan) && identical(trimws(input$topic %||% ""), trimws(rv$prob$used_statement %||% "")))
            tryCatch(pst_plan_additions(rv$prob, cfg), error = function(e) NULL)
    if (!is.null(pa)) {
      out$plan <- pst_apply_to_plan(out$plan, pa)
      out$plan <- plan_fill_dimension_owners(out$plan, cfg_live())   # one-per-dimension panel: the added dimensions get an expert too
      if (length(pa$dimensions)) log_event("INFO", paste0("Planner: dimensions added from the problem's categories: ", paste(vapply(pa$dimensions, function(d) d$name, ""), collapse = "; "), "."))
      if (!is.null(pa$settings)) log_event("INFO", paste0("Planner: mode set by the problem's method (", pa$method, "): ", pa$settings$mode, ", ", pa$settings$objective, "."))
    }
    # Stamp the narrative target onto the plan so the plan PDF (the design
    # record) shows what kind of story the deliberation was planned around.
    # Also pin the plan's recommendation to Narrative Forge: the target only
    # operates in that mode, so a plan recommending any other mode (five-role
    # plans always recommend Adversarial Scrutiny) would make "Apply
    # recommended mode" silently disable the target the user just configured.
    if (!is.null(out$plan) && !is.null(nf)) {
      out$plan$narrative <- nf
      out$plan$recommended_mode <- "Narrative Forge"
      out$plan$recommended_moderator <- "Facilitator"
      # Overriding the mode invalidates whatever rationale the planner gave for
      # its own choice, so replace it rather than leave a stale explanation.
      out$plan$mode_rationale <- paste("Fixed by the narrative target you set: the myth-engineering",
                                       "loop only operates in this mode.")
    }
    # Settings still as the Topic Finder suggested them (this topic, not changed since):
    # the plan names that as their origin rather than a bare "your selection".
    ts <- rv$topic_source
    if (!is.null(out$plan) && identical(ts$source, "topic_finder") && !is.null(ts$structure) &&
        identical(trimws(ts$text %||% ""), trimws(input$topic %||% "")))
      out$plan$structure_from_tf <- Filter(function(k) identical(as.character(input[[k]] %||% ""), as.character(ts$structure[[k]] %||% "")),
                                            c("mode", "moderator", "objective"))
    if (!is.null(out$plan)) out$plan$topic_planned <- trimws(input$topic %||% "")   # the Home status flags a plan whose topic has changed since
    rv$plan <- plan_tidy(out$plan)
    rv$plan_msg <- out$error
    # A new plan needs its participants: the roster built for an earlier plan
    # (or the starter roster) no longer counts until it is built or edited.
    if (!is.null(rv$plan)) {
      rv$roster_stale <- isTRUE(rv$roster_ready) && length(rv$agents) > 0   # built for the plan just replaced (the gate says so)
      rv$roster_ready <- FALSE
    }
    if (!is.null(out$error)) log_event("WARN", paste("Planner:", out$error))
    if (is.null(out$error) && !is.null(out$provider) && !identical(out$provider, input$meta_provider))
      log_event("WARN", paste0("Planner failed over from '", input$meta_provider, "' to '",
                               out$provider, "'.", failover_reason(out)))
    log_usage("planner", out$provider %||% input$meta_provider, out$model, out$usage, out$cached)
  })

  # ---- Topic Finder ---------------------------------------------------------
  # Upload -> read text -> one meta call -> ranked issues -> topic bank on disk.
  # The bank path is resolved on each use (topic_bank_file) so tests can point
  # DELIB_TOPIC_BANK at a temp file and never touch the real bank.
  tf <- reactiveValues(doc = NULL, doc_name = "", result = NULL, issues = NULL,
                       bank = load_topic_bank(topic_bank_file(APP_DIR)))

  # Provider choices: every provider with a usable key (or none needed),
  # refreshed when keys are entered on Settings. First pick defaults to the
  # sidebar's meta provider; after that the user's choice is kept.
  observe({
    ids <- keyed_now()
    pc  <- provider_choices(cfg)                    # display labels, as the sidebar uses
    ch  <- pc[pc %in% ids]
    cur <- isolate(input$tf_provider); meta <- isolate(input$meta_provider)
    sel <- if (!is.null(cur) && cur %in% ids) cur else if (!is.null(meta) && meta %in% ids) meta else unname(ch[1])
    updateSelectInput(session, "tf_provider", choices = ch, selected = sel)
  })
  # Model choices follow the provider; its default_model is preselected.
  # Models to offer, default first. For a local server (Ollama, GPT4All) this
  # is what is actually INSTALLED -- the config list is only a guess there.
  tf_models_for <- function(pid) provider_models(cfg, pid)$models
  # Thinking models are labelled, and a fast one preselected when the provider
  # has one (meta_model_choices): reasoners are slow on these one-off jobs and
  # can spend their whole budget thinking and return nothing.
  model_picker("tf_provider", "tf_model")

  observeEvent(input$tf_file, {
    f <- input$tf_file
    req(f, nrow(f) >= 1)
    d <- read_document_text(f$datapath[1], f$name[1])
    tf$doc <- d; tf$doc_name <- f$name[1]
    tf$result <- NULL; tf$issues <- NULL; tf$map <- NULL   # results from a previous document no longer apply
    updateTextInput(session, "tf_doc_date", value = "")   # nor does its date
    if (!isTRUE(d$ok)) showNotification(paste0("Could not read ", f$name[1], ": ", d$error),
                                        type = "error", duration = 10)
  })

  output$tf_doc_info <- renderUI({
    d <- tf$doc
    if (is.null(d)) return(NULL)
    if (!isTRUE(d$ok))
      return(tags$p(class = "text-danger", style = "margin-top:10px;", tags$b(tf$doc_name), " -- ", d$error))
    ex <- prepare_document_excerpt(d$text)
    r  <- tf$result
    tags$div(style = "margin-top:10px; font-size:0.9em;",
      tags$p(tags$b(tf$doc_name), tags$br(),
             format(d$chars, big.mark = ","), " characters",
             if (!is.na(d$pages)) paste0(", ", d$pages, " pages") else ""),
      if (!is.null(r) && isTRUE(r$excerpt$deep))
        tags$p(class = if (length(r$excerpt$failed)) "text-warning" else "text-success",
               sprintf("Deep Read: %d of %d sections read (%d%% of the text)%s.",
                       r$excerpt$sections_read, r$excerpt$sections, round(100 * r$excerpt$used / max(1, r$excerpt$total)),
                       if (length(r$excerpt$failed)) paste0("; section ", paste(r$excerpt$failed, collapse = ", "), " failed") else ""))
      else if (ex$truncated) {
        k <- length(split_sections(d$text))
        if (isTRUE(input$tf_deep))
          tags$p(class = "text-success",
                 sprintf("Deep Read is on: all %d sections will be read (%d AI calls before structures).", k, k + 1L))
        else
          tags$p(class = "text-warning",
                 sprintf("Too long to send whole: %d evenly spaced excerpts covering about %d%% of the text will be read. ",
                         8L, round(100 * ex$used / ex$total)),
                 sprintf("Tick Deep Read to read all of it in %d sections (%d AI calls).", k, k + 1L))
      },
      if (isTRUE((d$empty_pages %||% 0) > 0))
        tags$p(class = "text-warning",
               sprintf("%d of %d pages have no extractable text (charts, tables or scans saved as images); their content will not be read.",
                       d$empty_pages, d$pages)),
      if (isTRUE((d$pdf_messages %||% 0) > 0))
        tags$p(class = "text-muted",
               sprintf("The PDF has %d minor font errors (common in designed reports); the text was extracted normally.",
                       d$pdf_messages)),
      if (!is.null(r) && isTRUE(r$ok) && nzchar(r$summary %||% ""))
        tags$p(class = "text-muted", tags$b("Summary: "), r$summary),
      if (!is.null(r))
        tags$p(class = "text-muted", sprintf("Extracted by %s / %s.", r$provider %||% "?", r$model %||% "?")))
  })

  # The provider/model/fallback the user chose on the tab, shared by the
  # extraction call and the structure call. NULL (with a notice) if unusable.
  tf_call <- function() {
    p <- input$tf_provider %||% ""
    if (!nzchar(p)) { showNotification("Choose a provider for the extraction.", type = "warning"); return(NULL) }
    # A model left over from the previous provider (picker not yet refreshed)
    # would be sent to the wrong API; fall back to this provider's default.
    mdl <- input$tf_model %||% ""
    if (!mdl %in% tf_models_for(p)) mdl <- ""
    list(p = p, model = mdl, key = resolve_api_key(cfg, p, rv$ui_keys),
         fallbacks = if (isTRUE(input$tf_fallback)) meta_fallbacks(p) else list())
  }

  # Suggest a debate structure for every current issue. On failure the issues
  # keep the app default (marked "default"), so nothing downstream breaks.
  tf_structure <- function(cc) {
    s <- suggest_structures(cfg, tf$issues, cc$p, cc$key, language = input$language %||% "",
                            fallbacks = cc$fallbacks, use_cache = isTRUE(input$use_cache), model = cc$model)
    log_usage("topic structures", s$provider %||% cc$p, s$model, s$usage, s$cached)
    tf$issues <- s$issues
    if (!isTRUE(s$ok)) log_event("WARN", paste("Topic Finder structures:", s$error))
    s
  }

  observeEvent(input$tf_extract, {
    d <- tf$doc
    if (is.null(d) || !isTRUE(d$ok)) {
      return(step_block("Upload a document first.", c("Topic Finder: upload a readable PDF, Word or text file.")))
    }
    cc <- tf_call(); if (is.null(cc)) return()
    p <- cc$p
    st <- NULL; mres <- NULL
    want_map <- identical(input$tf_shape, "map")
    n_req <- as.integer(input$tf_n %||% TOPIC_N_ISSUES)
    if (want_map) n_req <- min(n_req, MAP_MAX_TOP)   # a 20 x 3 map is unreadable
    tf$map <- NULL
    # Deep Read only when it changes anything: a document that fits in one
    # read is read whole either way.
    deep <- isTRUE(input$tf_deep) && nchar(d$text) > TOPIC_DOC_MAX_CHARS
    # In the background (R/bg_jobs.R): a slow model or a long Deep Read no
    # longer freezes the app; the tab shows progress and a Cancel button.
    sec <- bg_keys(cc$key, cc$fallbacks)
    args <- list(cfg = cfg, text = d$text, doc_name = tf$doc_name, provider = p, api_key = sec$api_key,
                 model = cc$model, n = n_req, focus = input$tf_focus %||% "", language = input$language %||% "",
                 fallbacks = sec$fallbacks, use_cache = isTRUE(input$use_cache), deep = deep, want_map = want_map)
    doc_at_start <- tf$doc_name
    job_start("tf", "tf_job", args, sec$secrets, label = if (deep) "Deep Read" else "Issue extraction",
              on_done = function(js) tf_apply(js, p, want_map, deep, doc_at_start))
  })

  # Apply a finished Topic Finder job (the notifications are as before).
  tf_apply <- function(js, p, want_map, deep, doc_at_start) {
    if (!identical(js$state, "done")) {
      if (identical(js$state, "failed")) {
        log_event("WARN", paste("Topic Finder:", js$error))
        showNotification(paste("Issue extraction failed:", js$error), type = "error", duration = 10)
      }
      return(invisible())
    }
    if (!identical(tf$doc_name, doc_at_start)) {      # a different document was loaded meanwhile
      log_event("INFO", "Topic Finder result discarded: the document changed while it ran."); return(invisible())
    }
    out <- js$result; res <- out$result; mres <- out$map; st <- out$structures
    tf$result <- res; tf$issues <- res$issues
    updateTextInput(session, "tf_doc_date", value = res$document_date %||% "")
    rep_u <- function(ct, x) if (!is.null(x)) list(call_type = ct, provider = x$provider %||% p, model = x$model, usage = x$usage, cached = x$cached)
    record_job_usage("tf", Filter(Negate(is.null), list(rep_u(if (deep) "topic deep read" else "topic extraction", res),
                                                     rep_u("topic map", mres), rep_u("topic structures", st))))
    if (!is.null(mres)) {
      if (isTRUE(mres$ok)) tf$map <- mres$map else log_event("WARN", paste("Topic Finder map:", mres$error))
    }
    if (!is.null(st)) {
      tf$issues <- st$issues
      if (!isTRUE(st$ok)) log_event("WARN", paste("Topic Finder structures:", st$error))
    }
    if (want_map && isTRUE(res$ok) && !isTRUE(mres$ok))
      showNotification(paste0("Issues found, but the dependency map failed (", mres$error %||% "?",
                              "). The ranked list is shown."), type = "warning", duration = 10)
    if (!isTRUE(res$ok)) {
      log_event("WARN", paste("Topic Finder:", res$error))
      showNotification(paste("Issue extraction failed:", res$error), type = "error", duration = 10)
      return()
    }
    if (!is.null(st) && !isTRUE(st$ok))
      showNotification(paste0("Issues found, but structure suggestions failed (", st$error,
                              "). The app's default structure is shown; try 'Suggest structures again'."),
                       type = "warning", duration = 10)
    else if (!is.null(st) && !is.null(st$error))          # some batches fell back to the default
      showNotification(paste0("Structure suggestions: ", st$error, ". Try 'Suggest structures again'."),
                       type = "warning", duration = 10)
    if (nzchar(res$note %||% "")) showNotification(res$note, type = "warning", duration = 10)
    # Only possible when the user ticked "try other providers" -- and then they
    # must be told, since the issues did not come from the provider they chose.
    switched <- !is.null(res$provider) && !identical(res$provider, p)
    if (switched)
      log_event("WARN", paste0("Topic Finder failed over from '", p, "' to '",
                               res$provider, "'.", failover_reason(res)))
    n <- nrow(res$issues); unq <- sum(!res$issues$quote_found); req_n <- res$requested %||% n
    # Fewer than requested is information, not a fault: the model is told not
    # to pad, so a short document legitimately yields a shorter list.
    msg <- paste0(if (switched) paste0(p, " failed, so ", res$provider, " / ", res$model %||% "?", " was used. ") else "",
                  n, " issue", if (n != 1) "s", " found",
                  if (n < req_n) paste0(" (up to ", req_n, " requested -- the document did not support more)") else "",
                  if (unq > 0) paste0("; ", unq, " passage", if (unq != 1) "s", " not located in the extracted text -- check by hand before relying on that either way") else "", ".",
                  if (nzchar(tf_extraction_warning(res$issues$quote_found))) " Most passages were not located: the document's text extraction is the likely fault." else "")
    showNotification(msg, type = if (switched || unq > 0) "warning" else "message", duration = 8)
  }

  output$tf_extraction_warn <- renderUI({
    iss <- tf$issues; w <- if (!is.null(iss) && nrow(iss)) tf_extraction_warning(iss$quote_found) else ""
    if (nzchar(w)) div(class = "alert alert-warning small", style = "padding:6px 10px;", icon("triangle-exclamation"), " ", w)
  })
  output$tf_issues <- renderDT({
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0)
      return(datatable(data.frame(Message = "Upload a document, then extract issues."),
                       rownames = FALSE, selection = "none", options = list(dom = "t")))
    struct <- if ("mode" %in% names(iss))
      ifelse(nzchar(iss$mode), paste0(iss$mode, ", ", iss$rounds, " rounds",
                                      ifelse(iss$structure_source == "default", " (default)", "")), "")
      else rep("", nrow(iss))
    disp <- data.frame(Rank = iss$rank, Issue = iss$proposition,
                       Importance = round(iss$importance),
                       `Passage located` = ifelse(iss$quote_found, "yes", "not located"),
                       `Suggested structure` = struct,
                       check.names = FALSE, stringsAsFactors = FALSE)
    # Sortable (2026-12-29): DT reports a selection by the row's index in this
    # data frame, not its place on screen, so sorting cannot save the wrong issue.
    datatable(disp, selection = "multiple", rownames = FALSE,
              options = list(dom = "t", pageLength = 50))
  })

  output$tf_issue_details <- renderUI({
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0) return(NULL)
    tags$div(style = "margin-top:14px;",
      tags$h6("Details"),
      lapply(seq_len(nrow(iss)), function(i) {
        x <- iss[i, ]
        tags$details(style = "margin-bottom:6px;",
          tags$summary(tags$b(paste0(x$rank, ". ", if (nzchar(x$title)) x$title else x$proposition))),
          tags$div(style = "padding:6px 0 4px 18px; font-size:0.9em;",
            tags$p(tags$b("Issue: "), x$proposition),
            if (nzchar(x$why)) tags$p(tags$b("Why it matters: "), x$why),
            if (nzchar(x$side_for)) tags$p(tags$b("Case for: "), x$side_for),
            if (nzchar(x$side_against)) tags$p(tags$b("Case against: "), x$side_against),
            if (nzchar(x$quote)) tags$p(tags$b("Source passage: "), tags$em(x$quote),
              if (!isTRUE(x$quote_found)) tags$span(class = "text-warning", " (not located in the extracted text -- check it by hand)")),
            if (nzchar(x$mode %||% "")) tags$div(
              style = "border-left:3px solid #2C5F8A; padding:4px 10px; margin-top:6px; background:#F5F7FA;",
              tags$p(tags$b("Suggested structure: "), structure_label(x),
                     if (identical(x$structure_source, "default")) tags$span(class = "text-muted", " (app default -- no suggestion returned)")),
              if (nzchar(x$lenses %||% "")) tags$p(tags$b("Perspectives: "), x$lenses),
              if (nzchar(x$structure_why %||% "")) tags$p(tags$b("Why: "), x$structure_why),
              if (nzchar(x$structure_note %||% "")) tags$p(class = "text-muted", tags$b("Adjusted by the app: "), x$structure_note))))
      }))
  })

  observeEvent(input$tf_restructure, {
    if (is.null(tf$issues) || nrow(tf$issues) == 0) {
      return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues.")))
    }
    cc <- tf_call(); if (is.null(cc)) return()
    s <- withProgress(message = "Suggesting a debate structure for each issue...", value = 0.5, tf_structure(cc))
    showNotification(if (isTRUE(s$ok)) "Debate structures updated."
                     else paste0("Structure suggestions failed (", s$error, "); the app default is shown."),
                     type = if (isTRUE(s$ok)) "message" else "warning", duration = 8)
  })

  # The map with its issues' CURRENT structures: structures are suggested (and
  # re-suggested) on tf$issues after the map is built, in the same row order.
  current_map <- function() {
    m <- tf$map
    if (is.null(m) || is.null(tf$issues) || nrow(tf$issues) != nrow(m$issues)) return(m)
    for (col in intersect(.STRUCTURE_COLS, names(tf$issues))) m$issues[[col]] <- tf$issues[[col]]
    m
  }

  tf_info <- function() {
    r <- tf$result %||% list()
    list(doc_name = tf$doc_name, provider = r$provider %||% "", model = r$model %||% "",
         summary = r$summary %||% "", excerpt = r$excerpt, requested = r$requested,
         generated = format(Sys.time(), "%d %B %Y %H:%M"))
  }

  # Everything the PDF report needs, from the current tab state.
  tf_report <- function() {
    iss <- tf$issues
    if (is.null(iss) || nrow(iss) == 0 || is.null(tf$doc)) return(NULL)
    info <- tf_info(); m <- current_map()
    png <- if (!is.null(m)) tryCatch(map_to_png(m, tempfile(fileext = ".png")), error = function(e) NULL)
    list(info = info, n = nrow(iss),
         html = billed_html(topic_report_html(tf$doc, info, iss, cfg, map = m, map_png = png), "topic"),
         text = billed_text(topic_report_text(tf$doc, info, iss, map = m), "topic"))
  }

  output$tf_map_card <- renderUI({
    m <- tf$map
    if (is.null(m)) return(NULL)
    card(
      card_header("Dependency map"),
      card_body(
        fillable = FALSE,
        helpText("Bottom row: prerequisite questions (S), coloured by kind. Above: the debatable issues (I). ",
                 "Dashed arrows: a prerequisite informs an issue. Solid arrows: settle one issue before another. ",
                 "Hover a node for the full question."),
        if (length(m$notes)) tags$p(class = "text-muted", tags$b("Adjusted by the app: "), paste(m$notes, collapse = "; ")),
        visNetworkOutput("tf_map_view", height = "560px"),
        tags$h6(style = "margin-top:12px;", "Resolution order"),
        DTOutput("tf_order"),
        br(),
        actionButton("tf_map_save", "Save map", icon = icon("floppy-disk"), class = "btn-sm btn-primary"),
        helpText("Saved maps are kept in topics/maps/ and can be run bottom-up in the workbench.")))
  })
  output$tf_map_view <- renderVisNetwork({ req(tf$map); map_visnetwork(current_map()) })
  output$tf_order <- renderDT({
    req(tf$map)
    datatable(map_order_table(current_map()), rownames = FALSE, selection = "none",
              options = list(dom = "t", pageLength = 100))
  })
  observeEvent(input$tf_map_save, {
    m <- current_map(); req(m)
    path <- tryCatch(save_issue_map(m, tf_info(), map_dir(APP_DIR)),
                     error = function(e) { showNotification(paste("Could not save the map:", conditionMessage(e)),
                                                            type = "error", duration = 10); NULL })
    if (!is.null(path)) {
      tf$maps_changed <- (tf$maps_changed %||% 0) + 1
      showNotification(paste0("Map saved: topics/maps/", basename(path)), type = "message", duration = 8)
    }
  })

  observeEvent(input$tf_report_save, {
    rp <- tf_report()
    if (is.null(rp)) { return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues."))) }
    out <- withProgress(message = "Writing the PDF report...", value = 0.5,
      tryCatch(save_topic_report(REPORTS_DIR, rp$info, rp$html, rp$text, rp$n),
               error = function(e) { showNotification(paste("Could not save the report:", conditionMessage(e)),
                                                      type = "error", duration = 10); NULL }))
    if (is.null(out)) return()
    log_event("INFO", paste0("Topic Finder report saved: ", out$file, " (", out$method, ")"))
    showNotification(paste0("Report saved to reports/", basename(out$folder), "/", basename(out$file),
                            if (identical(out$method, "text")) " (plain layout: no headless browser found)" else ""),
                     type = "message", duration = 10)
  })

  output$tf_report_dl <- downloadHandler(
    filename = function() paste0("Debate_Issues_", report_slug(tools::file_path_sans_ext(tf$doc_name %||% "document"), 40),
                                 "_", report_stamp(), ".pdf"),
    content = function(file) {
      rp <- tf_report()
      if (is.null(rp)) { text_to_pdf("No issues have been extracted yet.", file, title = "Debate Issues"); return() }
      write_topic_report(file, rp$html, rp$text, paste0("Debate Issues: ", rp$info$doc_name))
    })

  persist_bank <- function(bank) {
    ok <- tryCatch({ save_topic_bank(bank, topic_bank_file(APP_DIR)); TRUE },
                   error = function(e) { showNotification(paste("Could not save the topic bank:", conditionMessage(e)),
                                                          type = "error", duration = 10); FALSE })
    if (ok) tf$bank <- bank
    ok
  }

  observeEvent(input$tf_save, {
    iss <- tf$issues; sel <- input$tf_issues_rows_selected
    if (is.null(iss) || nrow(iss) == 0 || length(sel) == 0) {
      showNotification("Select one or more issues first.", type = "warning"); return()
    }
    sel <- sel[sel >= 1 & sel <= nrow(iss)]
    r <- add_topics(tf$bank, iss[sel, , drop = FALSE], source = tf$doc_name, doc_date = trimws(input$tf_doc_date %||% ""))
    if (persist_bank(r$bank))
      showNotification(paste0("Saved ", r$added, " debate topic", if (r$added != 1) "s",
                              if (r$skipped > 0) paste0("; ", r$skipped, " already saved") else "", "."),
                       type = "message")
  })

  output$tf_bank <- renderDT({
    b <- tf$bank
    if (nrow(b) == 0)
      return(datatable(data.frame(Message = "No saved debate topics yet."),
                       rownames = FALSE, selection = "none", options = list(dom = "t")))
    disp <- data.frame(Topic = b$topic,
                       Importance = round(b$importance),
                       Structure = ifelse(nzchar(b$mode), paste0(b$mode, ", ", b$rounds, " rounds"), ""),
                       Source = b$source, Saved = b$saved_at, check.names = FALSE, stringsAsFactors = FALSE)
    datatable(disp, selection = "multiple", rownames = FALSE,
              options = list(dom = "tp", pageLength = 10))
  })

  observeEvent(input$tf_use, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    if (length(sel) != 1 || sel > nrow(b)) {
      showNotification("Select exactly one saved topic to use.", type = "warning"); return()
    }
    row <- b[sel, , drop = FALSE]
    fresh_offer(row$topic, function() tf_use_apply(row))   # old work on another problem: start afresh?
  })
  tf_use_apply <- function(row) {
    rv$work_topic <- trimws(row$topic)                     # the tabs' work now belongs to this problem
    updateTextAreaInput(session, "topic", value = row$topic)
    rv$topic_source <- list(source = "topic_finder", text = trimws(row$topic))
    updateTextAreaInput(session, "problem_details", value = topic_problem_details(row))
    # Apply the suggested structure. Re-validated against the CURRENT config,
    # since a bank may outlive a mode or moderator that has since been removed.
    applied <- ""
    if (nzchar(row$mode %||% "")) {
      s <- validate_structure(list(panel = row$panel, mode = row$mode, moderator = row$moderator,
                                   objective = row$objective, rounds = row$rounds), cfg)
      updateRadioButtons(session, "panel_design", selected = s$panel)
      updateSelectInput(session, "mode", selected = s$mode)
      updateSelectInput(session, "moderator", selected = s$moderator)
      updateSelectInput(session, "objective", selected = s$objective)
      updateSliderInput(session, "n_rounds", value = s$rounds)
      rv$topic_source$structure <- s[c("panel", "mode", "moderator", "objective", "rounds")]   # so the plan can say these came from here
      applied <- paste0(" Structure applied: ", structure_label(s), ".")
    }
    go_tab("Planner")
    showNotification(paste0("Planner topic and problem details now hold the saved topic.", applied),
                     type = "message", duration = 10)
  }

  # ---- Define this problem: a Topic Finder issue to the Problem tab (2026-12-26) ----
  # The issue becomes the problem text; why it matters, the case for and against
  # and the checked source passage become its background, so the analysis starts
  # from the document's evidence. The definition records where it came from.
  tf_define_fill <- function(x) {
    updateTextAreaInput(session, "prob_text", value = x$text)
    updateTextAreaInput(session, "prob_background", value = x$background)
    rv$prob_origin <- c(x$origin, list(text = x$text))   # the text: the note and the analysis check it is still this problem
    go_tab("Problem")
    log_event("INFO", paste0("Topic Finder issue sent to the Problem tab: \"", substr(x$text, 1, 80), "\"",
                             if (nzchar(x$origin$document %||% "")) paste0(" (", x$origin$document, ")") else "", "."))
    showNotification("The issue is now the Problem tab's problem, with why it matters, the case for and against and the source passage as background. Check them, then press Analyse the problem.",
                     type = "message", duration = 10)
  }
  tf_define <- function(row, doc = "") {
    if (!"doc_date" %in% names(row)) row$doc_date <- trimws(input$tf_doc_date %||% "")   # an issue just found: the date typed above
    x <- tf_issue_to_problem(row, doc)
    if (is.null(x)) return(step_block("This issue has no text to define."))
    cur <- trimws(isolate(input$prob_text) %||% "")
    if (nzchar(cur) && !identical(.prob_norm(cur), .prob_norm(x$text))) {
      rv$tf_define_pending <- x
      showModal(modalDialog(title = "Replace the Problem tab's problem?", easyClose = TRUE,
        tags$p("The Problem tab holds another problem:"), tags$blockquote(substr(cur, 1, 300)),
        tags$p("Its text and background will be replaced by this issue. A definition you saved stays saved."),
        footer = tagList(modalButton("Cancel"), actionButton("tf_define_confirm", "Replace", class = "btn-danger"))))
      return(invisible())
    }
    tf_define_fill(x)
  }
  observeEvent(input$tf_define, {
    iss <- tf$issues; sel <- input$tf_issues_rows_selected
    if (is.null(iss) || nrow(iss) == 0) return(step_block("Extract the debatable issues first.", c("Topic Finder: upload a document, then Extract debatable issues.")))
    sel <- sel[sel >= 1 & sel <= nrow(iss)]
    if (length(sel) != 1) { showNotification("Select exactly one issue to define.", type = "warning"); return() }
    tf_define(iss[sel, , drop = FALSE], tf$doc_name %||% "")
  })
  observeEvent(input$tf_define_bank, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    if (nrow(b) == 0) return(step_block("There are no saved debate topics yet.", c("Topic Finder: extract issues and save the ones you want.")))
    sel <- sel[sel >= 1 & sel <= nrow(b)]
    if (length(sel) != 1) { showNotification("Select exactly one saved topic to define.", type = "warning"); return() }
    tf_define(b[sel, , drop = FALSE])
  })
  observeEvent(input$tf_define_confirm, {
    removeModal(); x <- rv$tf_define_pending; rv$tf_define_pending <- NULL
    if (!is.null(x)) tf_define_fill(x)
  })
  output$prob_origin_note <- renderUI({
    # the hand-off just made, else the origin a loaded definition carries
    o <- rv$prob_origin %||% (if (!is.null(rv$prob[["origin"]])) c(rv$prob[["origin"]], list(text = rv$prob$original)))
    if (is.null(o)) return(NULL)
    if (!identical(.prob_norm(input$prob_text %||% ""), .prob_norm(o$text %||% ""))) return(NULL)   # edited into another problem
    p(class = "small text-muted", style = "margin-top:-6px;", icon("file-lines"), " ", prob_origin_line(o))
  })

  observeEvent(input$tf_delete, {
    b <- tf$bank; sel <- input$tf_bank_rows_selected
    sel <- sel[sel >= 1 & sel <= nrow(b)]
    if (length(sel) == 0) { showNotification("Select the topics to delete.", type = "warning"); return() }
    if (persist_bank(remove_topics(b, b$id[sel])))
      showNotification(paste0("Deleted ", length(sel), " topic", if (length(sel) != 1) "s", "."), type = "message")
  })

  # ---- Workbench ------------------------------------------------------------
  # One run folder per run under topics/workbench/; state.json is the single
  # source of truth, written by the runner after every node and polled here.
  wb <- reactiveValues(dir = NULL, proc = NULL, tick = 0)

  wb_maps <- reactive({ tf$maps_changed; input$wb_refresh; list_issue_maps(map_dir(APP_DIR)) })
  observe({
    mp <- wb_maps()
    cur <- isolate(input$wb_map)
    updateSelectInput(session, "wb_map", choices = setNames(mp$path, mp$label),
                      selected = if (!is.null(cur) && cur %in% mp$path) cur else mp$path[1])
  })
  wb_map_obj <- reactive({ req(nzchar(input$wb_map %||% "")); load_issue_map(input$wb_map) })

  # Debater and meta pickers: providers with a usable key, as elsewhere.
  observe({
    ids <- keyed_now()
    pc <- provider_choices(cfg); ch <- pc[pc %in% ids]
    cur <- isolate(input$wb_providers)
    # Default seats: active providers minus celeris, whose 8,192-token context
    # overflows by round 2 of a long debate. Still selectable by hand.
    def <- setdiff(intersect(isolate(input$active_providers) %||% ids, ids), "celeris")
    updateSelectizeInput(session, "wb_providers", choices = ch,
                         selected = if (length(cur)) intersect(cur, ids) else utils::head(def, 4))
    mch <- ch[ch != "perplexity"]
    curm <- isolate(input$wb_meta_provider); meta <- isolate(input$meta_provider)
    updateSelectInput(session, "wb_meta_provider", choices = mch,
                      selected = if (!is.null(curm) && curm %in% mch) curm else if (!is.null(meta) && meta %in% mch) meta else unname(mch[1]))
  })
  model_picker("wb_meta_provider", "wb_meta_model")

  # Selecting a map shows its most recent run, so results survive app restarts.
  observeEvent(input$wb_map, {
    req(nzchar(input$wb_map %||% ""))
    tgt <- normalizePath(input$wb_map, "/", mustWork = FALSE)
    runs <- wb_runs(wb_root(APP_DIR))
    mine <- Filter(function(d) identical(wb_load_state(d)$map_path, tgt), runs)
    wb$dir <- if (length(mine)) mine[[1]] else NULL
  }, ignoreInit = FALSE)

  output$wb_map_info <- renderUI({
    m <- wb_map_obj(); req(m)
    tags$p(class = "text-muted", style = "font-size:0.9em;",
           sprintf("%s: %d issues, %d prerequisite questions, %d dependencies (saved %s).",
                   m$source, nrow(m$issues), nrow(m$subs), nrow(m$deps), m$saved_at))
  })

  wb_models <- function(provs) {
    out <- lapply(provs, function(p) model_for(p)); names(out) <- provs
    Filter(Negate(is.null), out)
  }
  output$wb_estimate <- renderUI({
    m <- wb_map_obj(); req(m, length(input$wb_providers))
    mm <- input$wb_meta_model %||% ""
    e <- tryCatch(wb_estimate(m, cfg, input$wb_providers, wb_models(input$wb_providers),
                              meta_model = if (nzchar(mm)) mm else NULL,
                              meta_provider = input$wb_meta_provider %||% "", include_prereqs = isTRUE(input$wb_prereqs)),
                  error = function(e) NULL)
    if (is.null(e)) return(NULL)
    tags$p(style = "font-size:0.9em; margin:8px 0;",
           tags$b(sprintf("%d debates, about %d turns. ", e$nodes, e$turns)),
           sprintf("Rough cost: $%.2f to $%.2f.", e$low, e$high),
           tags$br(), tags$span(class = "text-muted", "An estimate: actual cost depends on how long the agents write."))
  })

  wb_running <- function() !is.null(wb$proc) && isTRUE(tryCatch(wb$proc$is_alive(), error = function(e) FALSE))

  # Keys for every provider the run needs; NULL (with a notice) if any is missing.
  wb_keys <- function(provs) {
    keys <- lapply(provs, function(p) resolve_api_key(cfg, p, rv$ui_keys)); names(keys) <- provs
    missing <- provs[vapply(provs, function(p) isTRUE(provider_by_id(cfg, p)$needs_key) && !nzchar(keys[[p]]), logical(1))]
    if (length(missing)) {
      showNotification(paste("No API key for:", paste(missing, collapse = ", ")), type = "error", duration = 10)
      return(NULL)
    }
    keys
  }

  wb_start <- function(dir) {
    st <- wb_load_state(dir)
    keys <- wb_keys(unique(c(st$settings$providers, st$settings$meta_provider)))
    if (is.null(keys)) return(invisible(FALSE))
    wb$dir <- dir
    wb$proc <- tryCatch(wb_launch(dir, APP_DIR, keys), error = function(e) {
      showNotification(paste("Could not start the workbench:", conditionMessage(e)), type = "error", duration = 10)
      NULL })
    wb$tick <- wb$tick + 1
    log_event("INFO", paste("Workbench started:", basename(dir)))
    invisible(TRUE)
  }

  observeEvent(input$wb_run, {
    if (wb_running()) { showNotification("A workbench run is already in progress.", type = "warning"); return() }
    m <- wb_map_obj()
    if (is.null(m)) { return(step_block("Choose a saved map first.", c("Topic Finder: extract issues, open the Dependency map and Save map.", "Workbench: choose that map."))) }
    if (!length(input$wb_providers)) { showNotification("Choose at least one debater provider.", type = "warning"); return() }
    if (!nzchar(input$wb_meta_provider %||% "")) { showNotification("Choose a moderator / synthesis provider.", type = "warning"); return() }
    mm <- input$wb_meta_model %||% ""
    if (!mm %in% tf_models_for(input$wb_meta_provider)) mm <- ""
    settings <- list(providers = input$wb_providers, models = wb_models(input$wb_providers),
                     meta_provider = input$wb_meta_provider, meta_model = mm,
                     include_prereqs = isTRUE(input$wb_prereqs), apply_rules = isTRUE(input$wb_rules),
                     max_tokens = input$max_tokens %||% 4096L, temperature = input$temperature %||% 0.6,
                     reasoning_effort = reasoning_effort() %||% "low", language = input$language %||% "",
                     problem_definition = if (isTRUE(input$wb_problem) && prob_analysed(rv$prob)) prob_workbench_context(rv$prob) else "")
    if (nzchar(settings$problem_definition)) rv$prob <- prob_mark_used(rv$prob, "workbench")
    dir <- tryCatch(wb_new_run(input$wb_map, settings, wb_root(APP_DIR)),
                    error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (!is.null(dir) && isTRUE(wb_start(dir)))
      showNotification("Workbench started. Progress updates here every few seconds.", type = "message")
  })

  observeEvent(input$wb_resume, {
    if (wb_running()) { showNotification("A workbench run is already in progress.", type = "warning"); return() }
    d <- wb$dir; st <- if (!is.null(d)) wb_load_state(d)
    if (is.null(st)) { showNotification("No run for this map yet.", type = "warning"); return() }
    if (identical(st$run_status, "done")) { showNotification("That run is complete.", type = "message"); return() }
    if (isTRUE(wb_start(d))) showNotification("Resuming: finished questions are kept, the rest run now.", type = "message")
  })

  observeEvent(input$wb_stop, {
    if (is.null(wb$dir) || !wb_running()) { showNotification("Nothing is running.", type = "warning"); return() }
    wb_request_stop(wb$dir)
    showNotification("Stopping before the next turn. Resume continues from the unfinished question.", type = "message")
  })

  wb_state <- reactive({
    wb$tick
    if (wb_running()) invalidateLater(2500)
    d <- wb$dir; if (is.null(d)) return(NULL)
    wb_load_state(d)
  })
  wb_run_map <- reactive({ st <- wb_state(); if (is.null(st)) NULL else load_issue_map(st$map_path) })
  # Spoken: each question the workbench answers, and the end of its run. The first
  # look at a run only takes note, so opening an old run announces nothing.
  wb_heard <- new.env()
  observe({
    st <- wb_state(); if (is.null(st)) return()
    m <- tryCatch(wb_run_map(), error = function(e) NULL); if (is.null(m)) return()
    status <- tryCatch(wb_status_of(st, m), error = function(e) NULL); if (is.null(status)) return()
    n_done <- sum(status %in% WB_STATUSES); n_all <- sum(status != "skipped"); rs <- st$run_status %||% ""
    key <- isolate(wb$dir) %||% ""
    if (identical(wb_heard$dir, key)) {
      if (n_done > (wb_heard$n %||% 0L) && !identical(rs, "done"))
        announce(sprintf("Workbench: question %d of %d answered.", n_done, n_all))
      if (identical(rs, "done") && !identical(wb_heard$rs, "done")) announce("Workbench run complete.")
    }
    wb_heard$dir <- key; wb_heard$n <- n_done; wb_heard$rs <- rs
  })

  output$wb_status <- renderUI({
    st <- wb_state()
    if (is.null(st)) return(tags$p(class = "text-muted", "No run for this map yet."))
    m <- wb_run_map(); req(m)
    status <- wb_status_of(st, m)
    n_done <- sum(status %in% WB_STATUSES); n_all <- sum(status != "skipped")
    cost <- sum(vapply(st$results, function(r) as.numeric(r$cost %||% 0), numeric(1)), na.rm = TRUE)
    alive <- wb_running()
    rs <- st$run_status %||% "?"
    if (identical(rs, "running") && !alive) rs <- "interrupted (resume to continue)"
    tags$div(style = "font-size:0.92em;",
      tags$p(tags$b("Run: "), basename(wb$dir), "  |  ", tags$b("Status: "), rs,
             if (alive && nzchar(st$current %||% "")) paste0("  |  now debating ", st$current) else ""),
      tags$p(sprintf("%d of %d questions answered  |  cost so far $%.4f", n_done, n_all, cost)),
      if (length(st$log)) tags$pre(style = "max-height:120px; overflow-y:auto; font-size:0.8em; background:#F5F7FA; padding:6px;",
                                  paste(utils::tail(unlist(st$log), 8), collapse = "\n")))
  })

  output$wb_map_view <- renderVisNetwork({
    st <- wb_state(); m <- if (!is.null(st)) wb_run_map() else wb_map_obj()
    req(m)
    map_visnetwork(m, status = if (!is.null(st)) wb_status_of(st, m) else setNames(rep("pending", nrow(m$issues) + nrow(m$subs)), c(m$issues$id, m$subs$id)))
  })

  wb_table <- reactive({
    st <- wb_state(); m <- wb_run_map(); req(st, m)
    status <- wb_status_of(st, m)
    data.frame(Node = m$order,
               Question = vapply(m$order, function(id) if (startsWith(id, "S")) m$subs$question[m$subs$id == id]
                                 else m$issues$proposition[m$issues$id == id], ""),
               Verdict = unname(status[m$order]),
               `Conf. %` = vapply(m$order, function(id) { v <- st$results[[id]]$confidence
                 if (is.null(v) || is.na(v)) NA_real_ else round(as.numeric(v)) }, 0),
               Conclusion = vapply(m$order, function(id) substr(st$results[[id]]$conclusion %||% "", 1, 140), ""),
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$wb_nodes <- renderDT({
    datatable(wb_table(), rownames = FALSE, selection = "single",
              options = list(dom = "t", pageLength = 100))
  })
  output$wb_node_detail <- renderUI({
    sel <- input$wb_nodes_rows_selected; st <- wb_state(); m <- wb_run_map()
    req(length(sel) == 1, st, m)
    id <- m$order[sel]; r <- st$results[[id]] %||% list()
    q <- if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
    tags$div(class = "info-card", style = "margin-top:10px;",
      tags$h5(paste0(id, ": ", q)),
      tags$p(tags$b("Verdict: "), r$status %||% "not run",
             if (!is.null(r$confidence) && !is.na(r$confidence)) paste0(" (", round(as.numeric(r$confidence)), "%)")),
      if (nzchar(r$conclusion %||% "")) tags$p(r$conclusion),
      if (nzchar(r$dissent %||% "")) tags$p(tags$b("Unrefuted objection: "), r$dissent),
      if (nzchar(r[["error"]] %||% "")) tags$p(class = "text-danger", r[["error"]]),   # [[ ]]: `$` would match `errors`
      if (length(r$panel)) tags$p(class = "text-muted", "Panel: ", paste(unlist(r$panel), collapse = "; ")),
      if (length(node_inputs(m, id))) tags$p(class = "text-muted", "Built on: ", paste(node_inputs(m, id), collapse = ", ")))
  })

  output$wb_summary <- renderUI({
    st <- wb_state(); sm <- st$summary
    if (is.null(sm) || !nzchar(sm$overview %||% "")) return(NULL)
    tags$div(class = "info-card",
      tags$h5("Where the decision stands"), tags$p(sm$overview),
      if (length(sm$hinges)) tagList(tags$b("The decision hinges on"), tags$ul(lapply(unlist(sm$hinges), tags$li))),
      if (length(sm$next_steps)) tagList(tags$b("What would reduce the uncertainty"), tags$ul(lapply(unlist(sm$next_steps), tags$li))))
  })

  wb_report <- function() {
    st <- wb_state(); m <- wb_run_map()
    if (is.null(st) || is.null(m)) return(NULL)
    png <- tryCatch(map_to_png(m, tempfile(fileext = ".png"), status = wb_status_of(st, m)), error = function(e) NULL)
    list(st = st, html = workbench_report_html(st, m, png), text = workbench_report_text(st, m),
         title = paste0("Decision Workbench: ", st$source %||% "map"))
  }
  observeEvent(input$wb_report_save, {
    rp <- wb_report()
    if (is.null(rp)) { return(step_block("There is no workbench run to report on yet.", c("Workbench: Run workbench."))) }
    folder <- new_report_bundle_dir(REPORTS_DIR, paste("workbench", rp$st$source %||% "map"))
    file <- file.path(folder, "workbench_report.pdf")
    method <- tryCatch(write_topic_report(file, rp$html, rp$text, rp$title),
                       error = function(e) { showNotification(paste("Could not write the report:", conditionMessage(e)), type = "error"); NULL })
    if (is.null(method)) return()
    write_report_manifest(folder, list(kind = "workbench", source_document = rp$st$source %||% "",
                                       run = basename(wb$dir), run_status = rp$st$run_status,
                                       saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), files = list("workbench_report.pdf")))
    tryCatch(append_report_index(REPORTS_DIR, data.frame(saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      topic = paste0("Workbench: ", rp$st$source %||% ""), mode = "(workbench)", moderator = "", agents = NA, rounds = NA,
      est_cost_usd = sum(vapply(rp$st$results, function(r) as.numeric(r$cost %||% 0), numeric(1)), na.rm = TRUE),
      folder = basename(folder), n_files = 1L, stringsAsFactors = FALSE)), error = function(e) NULL)
    showNotification(paste0("Report saved to reports/", basename(folder), "/workbench_report.pdf"), type = "message", duration = 10)
  })
  output$wb_report_dl <- downloadHandler(
    filename = function() paste0("Decision_Workbench_", report_stamp(), ".pdf"),
    content = function(file) {
      rp <- wb_report()
      if (is.null(rp)) { text_to_pdf("No workbench run yet.", file, title = "Decision Workbench"); return() }
      write_topic_report(file, rp$html, rp$text, rp$title)
    })

  # What the currently selected debate mode is suited to, under the picker.
  output$mode_help <- renderUI({
    m <- cfg_find(cfg$debate_modes, input$mode)
    txt <- m$suited_to %||% m$description %||% ""
    if (!nzchar(txt)) return(NULL)
    tags$p(class = "text-muted", style = "font-size:0.85em; margin:-6px 0 10px 0;", txt)
  })

  output$planner_msg <- renderUI({
    if (is.null(rv$plan_msg)) return(NULL)
    tags$div(class = "text-warning", style = "margin-top:8px;", rv$plan_msg)
  })

  # Everything the USER supplied that shaped the plan. Gathered here rather than
  # stored on the plan object, which is saved into every session and embedded in
  # consensus reports -- the background text can be long and would be duplicated.
  plan_inputs <- function() list(
    title     = trimws(input$debate_title %||% ""),
    topic     = trimws(input$topic %||% ""),
    details   = trimws(input$problem_details %||% ""),
    narrative = { nf <- narrative_fragment(); if (is.null(nf)) "" else nf },
    rules     = trimws(input$critical_rules %||% ""),
    rules_debate    = !identical(input$apply_rules_debate, FALSE),
    rules_consensus = !identical(input$apply_rules_consensus, FALSE))

  # Save the current plan as a PDF (topic in the title, coordinator underneath,
  # same pattern as the consensus report: HTML->PDF with a plain-text fallback).
  output$dl_plan_pdf <- downloadHandler(
    filename = function() out_filename("Plan", "pdf"),
    content = function(file) {
      ensure_writable(file)
      title <- paste0("Deliberation Plan: ", trimws(input$topic %||% ""))
      meta <- coord_meta()
      ins <- plan_inputs()
      pdf_or_text(file, function() billed_html(.html_doc(title, plan_html(rv$plan, ins), meta = meta), "planner"),
                  function() billed_text(plan_to_text(rv$plan, input$topic %||% "", ins), "planner"), title = title, subtitle = meta, plain = is.null(rv$plan))
    })

  output$planner_view <- renderUI({
    p <- plan_tidy(rv$plan)
    if (is.null(p)) return(p("Run the planner to design a deliberation."))
    dim_items <- lapply(p$dimensions, function(d)
      tags$li(strong(d$name), sprintf(" (importance %.2f) ", d$importance %||% NA), em(d$why)))
    expert_items <- lapply(p$experts, function(e) {
      # Five-role plans: e$name is the panel label ("Challenger") and
      # e$expertise its planner-assigned domain lens.
      label <- e$name %||% e$role
      lens <- if (nzchar(e$expertise %||% "")) paste0(" [lens: ", e$expertise, "]") else ""
      if (nzchar(e$dimension %||% "")) lens <- paste0(" [leads on: ", e$dimension, "]", lens)
      tags$li(strong(label), lens, " -- ", e$reasoning, " / ", e$evidence, " ", em(e$why))
    })
    tags$div(
      info_card(paste0("Source: ", p$source, " | recommended agents: ", p$recommended_num_agents),
                tags$p(em(p$rationale))),
      info_card("Dimensions", tags$ul(dim_items)),
      info_card(if (identical(p$panel %||% "", "dimensions")) "Experts -- one per dimension" else "Experts", tags$ul(expert_items),
                if (length(p$panel_notes)) tags$p(class = "small text-muted", paste(unlist(p$panel_notes), collapse = " ")) else NULL),
      info_card("Debate questions", tags$ul(lapply(unlist(p$debate_questions), tags$li))),
      layout_columns(col_widths = c(6, 6),
        info_card("Mode and moderator",
                  tags$p(tags$b("Mode: "), p$recommended_mode, tags$span(class = "text-muted", paste0(" (", .origin_note(.setting_origin(p, "mode")), ")"))),
                  # Why that mode. Without it a considered choice is
                  # indistinguishable from a fallback default. When the mode is your
                  # selection, the planner may only comment on it, so it is labelled so.
                  if (nzchar(p$mode_rationale %||% ""))
                    tags$p(class = "text-muted", em(paste0(if (.setting_origin(p, "mode") %in% c("user", "topic_finder")) "Planner's comment: " else "", p$mode_rationale))) else NULL,
                  tags$p(tags$b("Moderator: "), p$recommended_moderator, tags$span(class = "text-muted", paste0(" (", .origin_note(.setting_origin(p, "moderator")), ")")))),
        info_card("Evidence required", tags$ul(lapply(unlist(p$required_evidence), tags$li)))),
      layout_columns(col_widths = c(6, 6),
        info_card("Expected agreements", tags$ul(lapply(unlist(p$expected_agreements), tags$li)), accent = "#1E8449"),
        info_card("Expected controversies", tags$ul(lapply(unlist(p$expected_controversies), tags$li)), accent = "#C0392B"))
    )
  })

  observeEvent(input$apply_plan_agents, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before changing its participants."))
    if (is.null(rv$plan)) return(step_block("Run the Planner first: the participants are built from its plan.", c("Planner tab: write the topic, then Run Planner.")))
    provs <- input$active_providers
    # cfg_live(): seat from the live library so a role imported this session
    # arrives with its expertise, constraints and dials rather than as a bare
    # fallback agent.
    plan_b <- rv$plan; skipped <- character(0)
    if (identical(plan_b$panel %||% "", "dimensions")) {   # one per dimension: a seat for each TICKED dimension
      act <- dims_active()
      if (!is.null(act)) {
        keep <- vapply(plan_b$experts, function(e) (e$dimension %||% "") %in% act, logical(1))
        skipped <- vapply(plan_b$experts[!keep], function(e) e$dimension %||% "", "")
        plan_b$experts <- plan_b$experts[keep]
        if (!length(plan_b$experts)) return(step_block("Every dimension is unticked, so no one would be seated.", c("Planner tab: tick at least one dimension.")))
      }
    }
    built <- agents_from_plan(cfg_live(), plan_b, provs)
    notes <- attr(built, "seating_notes"); attr(built, "seating_notes") <- NULL
    rv$agents <- built
    rv$roster_ready <- length(rv$agents) > 0
    showNotification(paste("Built", length(rv$agents), "participants from the plan."), type = "message")
    if (length(skipped)) showNotification(paste0("Not seated (dimension unticked): the expert for ", paste(skipped, collapse = ", "), "."), type = "message", duration = 10)
    # An evidence role that cannot search, or several sharing one searching provider (R/agent_factory.R).
    if (length(notes)) showNotification(paste(notes, collapse = " "), type = "warning", duration = 15)
    go_tab("Participants")
  })

  observeEvent(input$apply_plan_setup, {
    req(rv$plan)
    if (rv$plan$recommended_mode %in% cfg_names(cfg$debate_modes))
      updateSelectInput(session, "mode", selected = rv$plan$recommended_mode)
    if (rv$plan$recommended_moderator %in% cfg_names(cfg$moderators))
      updateSelectInput(session, "moderator", selected = rv$plan$recommended_moderator)
    obj <- rv$plan$recommended_objective %||% ""
    if (nzchar(obj) && obj %in% cfg_names(cfg$objectives)) updateSelectInput(session, "objective", selected = obj)
    showNotification(paste0("Applied recommended mode and moderator", if (nzchar(obj)) " and objective" else "", "."), type = "message")
  })

  # =========================================================================
  # PARTICIPANTS
  # =========================================================================
  editing_idx <- reactiveVal(NULL)
  agents_proxy <- dataTableProxy("agents_table")

  # Keep the agent provider dropdown limited to active providers.
  observeEvent(input$active_providers, {
    cur <- input$ag_provider %||% ""   # NULL on the very first flush -> "" (avoids if(logical(0)))
    sel <- if (cur %in% input$active_providers) cur else
      if (length(input$active_providers)) input$active_providers[1] else character(0)
    updateSelectInput(session, "ag_provider",
                      choices = provider_choices(cfg)[provider_choices(cfg) %in% input$active_providers],
                      selected = sel)
    # Once the checkbox reflects a real selection (incl. the post-load update
    # arriving, or any manual change), drop the one-shot loaded-provider set so
    # it can't later re-enable a provider the user has since disabled.
    rv$loaded_providers <- NULL
  }, ignoreNULL = FALSE)

  # The starter roster (Optimist + Skeptic) exists so the app is usable before
  # anything is configured. Every add path APPENDS, so those two silently
  # survived into rosters the user had built -- a roster of "4 experts" was
  # really 6, and the extras debated. Clear them the first time the user seats
  # anything of their own. Returns TRUE if it cleared, so callers can say so.
  clear_seeded_roster <- function() {
    cur <- rv$agents
    if (length(cur) == 0 || !all(vapply(cur, function(a) isTRUE(a$seeded), logical(1)))) return(FALSE)
    log_event("INFO", paste0("Replaced the starter participants (",
                             paste(vapply(cur, function(a) a$name, character(1)), collapse = ", "),
                             ") with your own."))
    rv$agents <- list()
    TRUE
  }

  # Loading an existing agent into the form also changes ag_role, which re-fires
  # the prefill observer below on the next flush -- after the row observer has
  # written the agent's own values. Left unguarded it overwrites the agent's
  # customized expertise and dials with the role's defaults. The row observer
  # parks the role name here; the prefill skips that one firing.
  skip_role_prefill <- reactiveVal(NULL)

  # The startup config with its role list swapped for the LIVE library. Anything
  # that reads roles at runtime must use this: `cfg` is a snapshot from app
  # start, so a role imported/generated this session would be invisible to it
  # and a role deleted this session would still be found by it.
  cfg_live <- function() { c2 <- cfg; c2$roles <- role_lib(); c2 }

  # The live participant library. Starts as the roles loaded from roles.json and
  # grows when "Save to library" appends one, so a role saved this session is
  # immediately pickable and seatable -- previously only its NAME reached the
  # dropdown, so selecting it prefilled nothing.
  # Built-ins merged in for any name roles.json does not define, so the four
  # panel roles are visible and selectable everywhere -- not merely resolvable
  # deep inside agent_from_role.
  role_lib <- reactiveVal(merge_builtin_roles(CONFIG$roles))

  # Selecting a role prefills expertise/reasoning/evidence and any dial presets.
  observeEvent(input$ag_role, {
    if (identical(skip_role_prefill(), input$ag_role)) { skip_role_prefill(NULL); return() }
    skip_role_prefill(NULL)
    r <- cfg_find(role_lib(), input$ag_role)
    if (!is.null(r)) {
      updateTextInput(session, "ag_expertise", value = r$expertise %||% "")
      if ((r$reasoning %||% "") %in% cfg_names(cfg$reasoning_styles))
        updateSelectInput(session, "ag_reasoning", selected = r$reasoning)
      if ((r$evidence %||% "") %in% cfg_names(cfg$evidence_types))
        updateSelectInput(session, "ag_evidence", selected = r$evidence)
      # Optional per-role dial presets (Red-Team arrives sceptical, not neutral).
      for (d in list(c("ag_creativity", "creativity"), c("ag_skepticism", "skepticism"),
                     c("ag_risk", "risk_tolerance"))) {
        v <- suppressWarnings(as.numeric(r[[d[2]]] %||% NA))
        if (!is.na(v)) updateSliderInput(session, d[1], value = v)
      }
    }
  })

  reset_agent_form <- function() {
    skip_role_prefill(NULL)
    updateTextInput(session, "ag_name", value = "New Agent")
    updateSelectInput(session, "ag_role", selected = "Custom")
    updateTextInput(session, "ag_expertise", value = "")
    updateTextAreaInput(session, "ag_goal", value = "")
    updateTextAreaInput(session, "ag_prompt", value = "")
    # A new agent starts from the Planner tab's ruleset, rules applied.
    updateCheckboxInput(session, "ag_apply_rules", value = TRUE)
    updateTextAreaInput(session, "ag_rules", value = input$critical_rules %||% "")
    for (s in c("ag_creativity", "ag_skepticism", "ag_risk", "ag_confidence"))
      updateSliderInput(session, s, value = 0.5)
  }

  # Load a seated roster agent (by index) into the editor in "Save Changes"
  # mode. Shared by roster-row selection AND by seating from the library, so
  # both paths edit the agent in place rather than adding a duplicate.
  edit_roster_agent <- function(idx) {
    a <- rv$agents[[idx]]
    editing_idx(idx)
    updateTextInput(session, "ag_name", value = a$name)
    role_sel <- if (a$role %in% cfg_names(role_lib())) a$role else "Custom"
    # Keep the agent's own values, not the role defaults -- but only park the
    # skip if the dropdown will actually change (no change = no event = the
    # parked skip would go stale and swallow the next genuine selection).
    if (!identical(input$ag_role, role_sel)) skip_role_prefill(role_sel)
    updateSelectInput(session, "ag_role", selected = role_sel)
    updateTextInput(session, "ag_expertise", value = a$expertise)
    if (a$reasoning %in% cfg_names(cfg$reasoning_styles)) updateSelectInput(session, "ag_reasoning", selected = a$reasoning)
    if (a$evidence %in% cfg_names(cfg$evidence_types)) updateSelectInput(session, "ag_evidence", selected = a$evidence)
    updateSelectInput(session, "ag_provider", choices = union(input$active_providers, a$provider), selected = a$provider)
    updateTextAreaInput(session, "ag_goal", value = a$goal)
    updateSliderInput(session, "ag_creativity", value = a$creativity)
    updateSliderInput(session, "ag_skepticism", value = a$skepticism)
    updateSliderInput(session, "ag_risk", value = a$risk_tolerance)
    updateSliderInput(session, "ag_confidence", value = a$confidence)
    updateTextAreaInput(session, "ag_prompt", value = a$prompt)
    # Show this participant's own rules; an agent that inherits shows the
    # Planner text, so the box always displays what the agent will receive.
    updateCheckboxInput(session, "ag_apply_rules", value = isTRUE(a$apply_rules %||% TRUE))
    updateTextAreaInput(session, "ag_rules",
                        value = if (nzchar(a$rules %||% "")) a$rules else (input$critical_rules %||% ""))
    updateActionButton(session, "ag_add", label = "Save Changes")
  }
  observeEvent(input$agents_table_rows_selected, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && sel <= length(rv$agents)) edit_roster_agent(sel)
    else { editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent") }
  }, ignoreNULL = FALSE)

  observeEvent(input$ag_add, {
    # One lookup for every role-derived field. Six separate cfg_find() calls used
    # to sit here, which is how this path drifted from the by-name resolution the
    # planner and shuffle use.
    r <- cfg_find(role_lib(), input$ag_role)
    dr <- suppressWarnings(as.integer((r$digest_rounds %||% 0)[1]))
    a <- new_agent(cfg, name = input$ag_name,
                   role = if (identical(input$ag_role, "Custom")) input$ag_name else input$ag_role,
                   category = if (is.null(r)) "Custom" else r$category,
                   expertise = input$ag_expertise, reasoning = input$ag_reasoning, evidence = input$ag_evidence,
                   communication = r$communication %||% "",
                   bias = r$bias %||% "",
                   constraints = r$constraints %||% "",
                   history_view = r$history_view %||% "",
                   digest_rounds = if (length(dr) == 0 || is.na(dr)) 0L else dr,
                   # Store "" when the box still matches the Planner text, so the
                   # agent keeps INHERITING later edits there; store the text only
                   # once it genuinely differs, which is what an override means.
                   rules = { txt <- trimws(input$ag_rules %||% "")
                             if (identical(txt, trimws(input$critical_rules %||% ""))) "" else txt },
                   apply_rules = isTRUE(input$ag_apply_rules),
                   goal = input$ag_goal, creativity = input$ag_creativity, skepticism = input$ag_skepticism,
                   risk_tolerance = input$ag_risk, confidence = input$ag_confidence,
                   prompt = input$ag_prompt, provider = input$ag_provider)
    idx <- editing_idx()
    if (!is.null(idx) && idx <= length(rv$agents)) {
      # Names key the transcript/analytics; uniquify against the OTHER agents
      # so an edit can keep its own name without being renamed to "(2)".
      a$name <- unique_agent_name(a$name, rv$agents[-idx])
      a$id <- rv$agents[[idx]]$id; a$dimension <- rv$agents[[idx]]$dimension; rv$agents[[idx]] <- a   # the lead dimension stays with the seat
      showNotification(paste("Saved:", a$name), type = "message")
    } else {
      # First participant of the user's own replaces the starter pair.
      cleared <- clear_seeded_roster()
      a$name <- unique_agent_name(a$name, rv$agents)
      rv$agents <- c(rv$agents, list(a))
      rv$roster_ready <- TRUE
      showNotification(paste0("Added: ", a$name,
                              if (cleared) " (replaced the starter participants)" else ""),
                       type = "message")
    }
    editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent")
    selectRows(agents_proxy, NULL); reset_agent_form()
  })

  output$agents_table <- renderDT({
    datatable(agents_to_df(rv$agents), selection = "single", rownames = FALSE,
              options = list(pageLength = 10, dom = "tp"))
  })

  observeEvent(input$ag_remove, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && length(rv$agents) >= sel) rv$agents <- rv$agents[-sel]
    editing_idx(NULL); selectRows(agents_proxy, NULL); reset_agent_form()
  })
  observeEvent(input$ag_duplicate, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && length(rv$agents) >= sel) {
      a <- rv$agents[[sel]]; a$id <- digest::digest(paste(a$name, Sys.time(), runif(1)), algo = "crc32")
      a$name <- paste0(a$name, " (copy)")
      rv$agents <- append(rv$agents, list(a), after = sel)
    }
  })
  move_agent <- function(dir) {
    sel <- input$agents_table_rows_selected
    if (length(sel) != 1) return()
    j <- sel + dir
    if (j < 1 || j > length(rv$agents)) return()
    tmp <- rv$agents[[sel]]; rv$agents[[sel]] <- rv$agents[[j]]; rv$agents[[j]] <- tmp
    selectRows(agents_proxy, j)
  }
  observeEvent(input$ag_up, move_agent(-1))
  observeEvent(input$ag_down, move_agent(1))
  # Randomize / reset the three personality dials by moving the FORM sliders,
  # exactly like every other field on this form: the change is visible and is
  # applied on Save/Add. Deliberately does NOT write rv$agents -- doing so would
  # re-render the roster table, drop the row selection, revert the button to
  # "Add Agent", and risk adding a duplicate on the next click.
  apply_to_agent_hint <- function()
    if (!is.null(editing_idx())) "Click 'Save Changes' to apply." else "Click 'Add Agent' to apply."
  observeEvent(input$ag_randomize, {
    cr <- round(runif(1), 2); sk <- round(runif(1), 2); rk <- round(runif(1), 2)
    updateSliderInput(session, "ag_creativity", value = cr)
    updateSliderInput(session, "ag_skepticism", value = sk)
    updateSliderInput(session, "ag_risk", value = rk)
    showNotification(sprintf("Randomized dials -- creativity %.2f, skepticism %.2f, risk %.2f. %s",
                             cr, sk, rk, apply_to_agent_hint()), type = "message")
  })
  observeEvent(input$ag_reset_dials, {
    updateSliderInput(session, "ag_creativity", value = 0.5)
    updateSliderInput(session, "ag_skepticism", value = 0.5)
    updateSliderInput(session, "ag_risk", value = 0.5)
    showNotification(sprintf("Reset dials to default (0.50). %s", apply_to_agent_hint()), type = "message")
  })
  observeEvent(input$shuffle_roster, {
    if (isTRUE(rv$running)) {
      showNotification("Stop the running deliberation before shuffling the roster.", type = "warning"); return()
    }
    # Shuffle draws from the live library, so roles added this session count.
    roster <- random_roster(cfg_live(), input$active_providers)
    if (length(roster) == 0) { showNotification("Could not build a roster.", type = "error"); return() }
    rv$agents <- roster
    rv$roster_ready <- TRUE       # composed on the Participants tab
    rv$loaded_providers <- NULL   # a fresh random roster, not a loaded debate's
    editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent")
    selectRows(agents_proxy, NULL); reset_agent_form()
    showNotification(paste0("Shuffled ", length(roster), " participants."), type = "message")
  })

  # Names saved to the library this session (so the role picker shows them and
  # a double-save can't duplicate the file entry -- without relying on mutating
  # the shared `cfg` from inside an observer).

  # ---- Participant library (browse / seat / edit-then-seat) ----------------
  # Flat view of role_lib() for the table. `Rules` marks roles that carry
  # constraints, since that is what distinguishes otherwise similar roles.
  library_df <- reactive({
    lib <- role_lib()
    if (length(lib) == 0)
      return(data.frame(Role = character(), Category = character(),
                        Expertise = character(), Rules = character(), Source = character()))
    data.frame(
      Role      = vapply(lib, function(r) r$name %||% "", character(1)),
      Category  = vapply(lib, function(r) r$category %||% "", character(1)),
      Expertise = vapply(lib, function(r) r$expertise %||% "", character(1)),
      Rules     = vapply(lib, function(r) if (nzchar(r$constraints %||% "")) "✓" else "", character(1)),
      # Built-in = supplied by the app, not from roles.json. Without this a role
      # the user never added simply appears, with no explanation.
      Source    = vapply(lib, function(r) if (is_builtin_record(r)) "built-in" else "library", character(1)),
      stringsAsFactors = FALSE)
  })

  output$library_table <- renderDT({
    datatable(library_df(), rownames = FALSE, selection = "single", filter = "top",
              options = list(pageLength = 8, lengthMenu = c(5, 8, 15, 30), dom = "ltip",
                             columnDefs = list(list(width = "46px", targets = 3),
                                               list(width = "70px", targets = 4))))
  })

  # The library table is rebuilt whenever role_lib() changes, which clears the
  # selection; keep a proxy so handlers can deselect deliberately.
  library_proxy <- dataTableProxy("library_table")

  # Selecting ONE participant in the library seats it on the roster AND opens it
  # in the editor for modification (edit_roster_agent puts the form in "Save
  # Changes" mode, so tweaks save back to this seated agent in place). The table
  # is single-selection, so each click seats exactly one. The library selection
  # is intentionally NOT cleared, so the Delete-selected button still has a
  # target -- note that selecting a role to delete it also seats a copy on the
  # roster, which you can remove if unwanted.
  observeEvent(input$library_table_rows_selected, {
    sel <- input$library_table_rows_selected
    if (length(sel) != 1) return()
    if (isTRUE(rv$running)) {
      showNotification("Stop the running deliberation before changing the roster.", type = "warning"); return()
    }
    provs <- input$active_providers
    if (length(provs) == 0) provs <- provider_ids(cfg)
    if (length(provs) == 0) { showNotification("No active providers to assign.", type = "error"); return() }
    r <- role_lib()[[sel]]
    cleared <- clear_seeded_roster()   # the user's first own pick replaces the starter pair
    a <- agent_from_role_record(cfg, r, provider = preferred_seat_provider(cfg, r$name, provs,
                                       taken = vapply(rv$agents, function(x) x$provider %||% "", "")) %||% provs[[1]])
    a$name <- unique_agent_name(r$name %||% "Agent", rv$agents)
    rv$agents <- c(rv$agents, list(a))
    rv$roster_ready <- TRUE
    idx <- length(rv$agents)
    edit_roster_agent(idx)             # load into the editor in Save-Changes mode
    selectRows(agents_proxy, idx)      # reflect the seated agent as the selected roster row
    showNotification(paste0("Seated '", a$name, "' on the roster",
                            if (cleared) " (replaced the starter participants)" else "",
                            " -- adjust it on the left; changes save to the roster."),
                     type = "message")
  }, ignoreNULL = TRUE)

  # ---- Delete roles from the library ---------------------------------------
  # Both paths stage the names, show what will go, and only write on confirm.
  delete_pending <- reactiveVal(character(0))

  # Roles the five-role panel seats by name -- deleting one silently degrades
  # that panel to a generic agent, so it is called out before the write.
  .panel_role_names <- function() vapply(.FIVE_ROLE_PANEL, function(x) x$lib, character(1))

  confirm_delete_modal <- function(names, all = FALSE) {
    needed <- intersect(names, .panel_role_names())
    showModal(modalDialog(
      title = if (all) "Delete every role?" else "Delete selected roles?",
      if (all)
        tags$p(tags$b(sprintf("This removes all %d roles from the library.", length(names))),
               " The library will be empty until you import or generate new ones.")
      else
        tagList(tags$p(sprintf("Removing %d role%s:", length(names), if (length(names) == 1) "" else "s")),
                tags$ul(lapply(names, tags$li))),
      if (length(needed))
        tags$p(class = "text-muted",
               tags$b("Note: "), paste(needed, collapse = ", "),
               if (length(needed) == 1) " is" else " are",
               " supplied by the app for the five-role panel. Deleting removes your ",
               "customization and reverts to the built-in definition -- the ",
               if (length(needed) == 1) "role stays" else "roles stay",
               " in the library and the panel keeps working.") else NULL,
      tags$p(class = "text-muted",
             "config/roles.json is backed up beside itself first. Seated agents are unaffected."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("lib_delete_confirm", "Delete", class = "btn-danger")),
      easyClose = TRUE))
  }

  observeEvent(input$lib_delete_selected, {
    sel <- input$library_table_rows_selected
    if (length(sel) == 0) {
      showNotification("Tick the roles to delete in the library first.", type = "warning"); return()
    }
    nms <- vapply(role_lib()[sel], function(r) r$name %||% "", character(1))
    delete_pending(nms)
    confirm_delete_modal(nms, all = FALSE)
  })

  observeEvent(input$lib_delete_all, {
    nms <- cfg_names(role_lib())
    if (length(nms) == 0) { showNotification("The library is already empty.", type = "warning"); return() }
    delete_pending(nms)
    confirm_delete_modal(nms, all = TRUE)
  })

  observeEvent(input$lib_delete_confirm, {
    nms <- delete_pending()
    removeModal()
    if (length(nms) == 0) return()
    res <- tryCatch(delete_roles_from_library(CONFIG_DIR, nms),
                    error = function(e) { showNotification(paste("Delete failed:", conditionMessage(e)),
                                                           type = "error"); NULL })
    if (is.null(res)) return()
    # Re-merge after removing: deleting a role whose name is also a built-in
    # reverts it to the app's definition rather than making it vanish, which is
    # the same thing that happens on the next restart.
    role_lib(merge_builtin_roles(Filter(function(r) !((r$name %||% "") %in% nms), role_lib())))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    selectRows(library_proxy, NULL)
    delete_pending(character(0))
    log_event("WARN", paste0("Deleted ", res$removed, " role(s) from the library: ",
                             paste(nms, collapse = ", "), ". Backup: ", basename(res$backup %||% "none"), "."))
    showNotification(paste0("Deleted ", res$removed, " role(s). Backup saved as ",
                            basename(res$backup %||% "none"), "."), type = "message", duration = 8)
  })

  # ---- Import roles (paste JSON / markdown table / spreadsheet rows) --------
  # Validated on Preview and held here, so Import can only ever write exactly
  # what was shown -- a bad paste cannot silently corrupt the library.
  import_staged <- reactiveVal(NULL)

  # Check a parsed batch against the live library and the config vocabularies.
  # Returns the roles that may be imported, plus per-role notes.
  validate_import <- function(roles) {
    existing <- cfg_names(role_lib())
    rs <- cfg_names(cfg$reasoning_styles); ev <- cfg_names(cfg$evidence_types)
    seen <- character(0); ok <- list(); rejected <- list(); notes <- list()
    for (r in roles) {
      why <- character(0)
      if (r$name %in% existing) why <- c(why, "a role with this name already exists")
      if (r$name %in% seen)     why <- c(why, "duplicated within this paste")
      if (length(why) > 0) { rejected[[length(rejected) + 1]] <- list(role = r, why = why); next }
      n <- character(0)
      # Unknown vocabulary is allowed (custom roles already do it) but the
      # persona then carries the raw text with no configured style fragment.
      if (!(r$reasoning %in% rs)) n <- c(n, paste0("reasoning '", r$reasoning, "' is not a configured style"))
      if (!(r$evidence %in% ev))  n <- c(n, paste0("evidence '", r$evidence, "' is not a configured type"))
      if (!nzchar(r$constraints)) n <- c(n, "no constraints -- the role has no enforced boundary")
      seen <- c(seen, r$name); ok[[length(ok) + 1]] <- r
      notes[[length(notes) + 1]] <- n
    }
    list(ok = ok, notes = notes, rejected = rejected)
  }

  # Put the prompt back (refreshed with the current library's taken names).
  observeEvent(input$lib_import_reset, {
    updateTextAreaInput(session, "lib_import_text",
                        value = role_prompt_text(cfg, 5, cfg_names(role_lib())))
    import_staged(NULL)
  })

  observeEvent(input$lib_import_preview, {
    txt <- input$lib_import_text %||% ""
    # The box ships pre-filled with the prompt; previewing it would otherwise
    # fail with a parser message that explains nothing about what to do next.
    if (grepl("Respond with ONLY a JSON object", txt, fixed = TRUE)) {
      import_staged(list(error = paste0(
        "That is still the prompt. Copy it into an LLM, then paste the JSON it returns ",
        "here -- or use Generate above to have the app do it.")))
      return()
    }
    res <- parse_roles_text(txt)
    if (!is.null(res$error)) {
      import_staged(list(error = res$error)); return()
    }
    v <- validate_import(res$roles)
    import_staged(c(v, list(error = NULL)))
  })

  # Ask the meta provider to design new roles. The result goes through the same
  # staging/preview/validate path as a paste, so generation is never a direct
  # write -- the model proposes, the preview shows, the user commits.
  observeEvent(input$gen_roles, {
    n <- suppressWarnings(as.integer(input$gen_roles_n))
    if (is.na(n) || n < 1) n <- 5
    n <- min(n, 20L)
    field <- trimws(input$gen_roles_field %||% "")
    prov <- input$meta_provider
    log_event("INFO", paste0("Generate roles clicked: n=", n,
                             if (nzchar(field)) paste0(", field='", field, "'") else ", no field",
                             ", provider=", prov, "."))
    msgs <- build_role_gen_messages(cfg, field, n, existing = cfg_names(role_lib()))
    r <- withProgress(message = "Designing roles...", value = 0.5, {
      # Warmer than the other meta calls: role design wants variety, and the
      # schema is simple enough that temperature does not threaten the JSON.
      llm_json(cfg, prov, msgs, meta_key(), max_tokens = META_MAX_TOKENS, temperature = 0.7,
               use_cache = FALSE, fallbacks = meta_fallbacks(prov),
               model = if (identical(prov, input$meta_provider)) meta_model() else NULL)
    })
    log_usage("role generation", r$provider %||% prov, r$model, r$usage, r$cached)
    if (!isTRUE(r$ok) || is.null(r$parsed)) {
      msg <- r$error %||% "the model did not return usable JSON"
      log_event("ERROR", paste("Role generation failed:", msg))
      import_staged(list(error = paste("Role generation failed:", msg)))
      return()
    }
    raw <- r$parsed
    if (!is.null(raw$roles)) raw <- raw$roles      # tolerate a {"roles": [...]} wrapper
    if (!is.null(raw$name)) raw <- list(raw)       # ...or a single object
    v <- validate_import(lapply(raw, .normalize_imported_role))
    if (length(v$ok) == 0 && length(v$rejected) == 0) {
      import_staged(list(error = "The model returned no usable roles.")); return()
    }
    import_staged(c(v, list(error = NULL)))
    showNotification(paste0("Designed ", length(v$ok), " role(s) -- review below, then Import."),
                     type = "message")
  })

  output$lib_import_report <- renderUI({
    s <- import_staged()
    if (is.null(s)) return(NULL)
    if (!is.null(s$error))
      return(tags$div(class = "text-danger", style = "margin-top:8px;", s$error))
    items <- lapply(seq_along(s$ok), function(i) {
      r <- s$ok[[i]]; n <- s$notes[[i]]
      tags$li(tags$b(r$name), tags$span(class = "text-muted",
        paste0(" [", r$category, "] ", r$reasoning, " / ", r$evidence)),
        if (length(n)) tags$div(class = "text-warning", style = "font-size:0.85em;",
                                paste("⚠", paste(n, collapse = "; "))) else NULL)
    })
    rej <- lapply(s$rejected, function(x)
      tags$li(tags$b(x$role$name), tags$span(class = "text-danger",
                                             paste0(" -- skipped: ", paste(x$why, collapse = "; ")))))
    tags$div(style = "margin-top:10px;",
      tags$p(tags$b(paste0(
        sprintf("%d role%s ready to import", length(s$ok), if (length(s$ok) == 1) "" else "s"),
        if (length(s$rejected)) sprintf(", %d skipped", length(s$rejected)) else ""))),
      if (length(items)) tags$ul(items) else NULL,
      if (length(rej)) tags$ul(rej) else NULL)
  })

  observeEvent(input$lib_import_do, {
    s <- import_staged()
    if (is.null(s) || !is.null(s$error) || length(s$ok %||% list()) == 0) {
      showNotification("Nothing staged -- press Preview first.", type = "warning"); return()
    }
    ok <- tryCatch({ append_roles_to_library(CONFIG_DIR, s$ok); TRUE },
                   error = function(e) { showNotification(paste("Import failed:", conditionMessage(e)),
                                                          type = "error"); FALSE })
    if (!ok) return()
    role_lib(c(role_lib(), s$ok))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    import_staged(NULL)
    # Restore the prompt rather than blanking the box, and refresh it so the
    # just-imported names are listed as taken next time.
    updateTextAreaInput(session, "lib_import_text",
                        value = role_prompt_text(cfg, 5, cfg_names(role_lib())))
    log_event("INFO", paste0("Imported ", length(s$ok), " role(s) into the library: ",
                             paste(vapply(s$ok, function(r) r$name, character(1)), collapse = ", "), "."))
    showNotification(paste0("Imported ", length(s$ok), " role(s) into the library."), type = "message")
  })

  # Put the Planner tab's ruleset back in the box (drops this agent's override).
  observeEvent(input$ag_rules_reset, {
    updateTextAreaInput(session, "ag_rules", value = input$critical_rules %||% "")
  })

  # The box tracks the Planner ruleset until the user actually edits it. Without
  # this, editing the Planner rules while a participant is loaded leaves the box
  # holding the OLD text -- and saving then stores it as a frozen override of a
  # ruleset that no longer exists, silently. Only refresh a box that still holds
  # exactly what we last put there; a real edit is left alone.
  last_global_rules <- reactiveVal(CONFIG$critical_rules %||% "")
  observeEvent(input$critical_rules, {
    cur <- input$critical_rules %||% ""
    if (identical(trimws(input$ag_rules %||% ""), trimws(last_global_rules())))
      updateTextAreaInput(session, "ag_rules", value = cur)
    last_global_rules(cur)
  }, ignoreInit = TRUE)

  # Save the selected agent's role into config/roles.json so it becomes a
  # reusable, pickable role in future sessions (and this one's role picker).
  observeEvent(input$save_agent_to_library, {
    sel <- input$agents_table_rows_selected
    if (length(sel) != 1 || sel > length(rv$agents)) {
      showNotification("Select an agent in the roster first.", type = "warning"); return()
    }
    a <- rv$agents[[sel]]
    role_name <- trimws(a$name %||% "")
    if (!nzchar(role_name)) { showNotification("The agent needs a name first.", type = "warning"); return() }
    if (!is.null(cfg_find(role_lib(), role_name))) {
      showNotification(paste0("A library role named '", role_name, "' already exists -- rename the agent first."),
                       type = "warning"); return()
    }
    # constraints are part of the role's identity, not per-agent trim -- dropping
    # them here would silently save e.g. a Red-Team stripped of its prohibition.
    # Dials go too, so a saved role is re-seated with the temperament it had.
    role <- list(name = role_name,
                 category = if (nzchar(a$category %||% "")) a$category else "Custom",
                 expertise = a$expertise %||% "", reasoning = a$reasoning %||% "Pragmatist",
                 evidence = a$evidence %||% "Expert Consensus",
                 communication = a$communication %||% "", bias = a$bias %||% "",
                 constraints = a$constraints %||% "",
                 history_view = a$history_view %||% "",
                 digest_rounds = a$digest_rounds %||% 0,
                 creativity = a$creativity, skepticism = a$skepticism,
                 risk_tolerance = a$risk_tolerance)
    ok <- tryCatch({ append_role_to_library(CONFIG_DIR, role); TRUE },
                   error = function(e) { showNotification(paste("Could not save:", conditionMessage(e)), type = "error"); FALSE })
    if (!ok) return()
    # Append to the live library so the role is immediately usable this session:
    # it appears in the library table, the picker, and prefills when selected.
    role_lib(c(role_lib(), list(role)))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    showNotification(paste0("Saved '", role_name, "' to the participant library (config/roles.json)."), type = "message")
  })

  # Randomize the run settings (mode, moderator, objective, rounds, tokens,
  # temperature, reasoning effort). Providers/keys are left alone on purpose.
  observeEvent(input$shuffle_settings, {
    updateSelectInput(session, "mode", selected = sample(cfg_names(cfg$debate_modes), 1))
    updateSelectInput(session, "moderator", selected = sample(cfg_names(cfg$moderators), 1))
    updateSelectInput(session, "objective", selected = sample(cfg_names(cfg$objectives), 1))
    updateSliderInput(session, "n_rounds", value = sample(2:6, 1))
    # On the slider's 256 grid and never below the thinking-model floor
    # (THINKING_MIN_TOKENS): a shuffle must not cause empty turns from GLM, Sarvam...
    updateSliderInput(session, "max_tokens", value = sample(seq(256 * ceiling(THINKING_MIN_TOKENS / 256), 6144, by = 256), 1))
    updateSliderInput(session, "temperature", value = round(runif(1, 0.3, 1.0) / 0.05) * 0.05)
    updateSliderInput(session, "reasoning_effort_idx", value = sample(seq_along(REASONING_EFFORT_LEVELS), 1))
    showNotification("Shuffled run settings.", type = "message")
  })

  # =========================================================================
  # DIMENSIONS
  # =========================================================================
  output$dimensions_view <- renderUI({
    # The Planner chooses the dimensions for the topic from the library in
    # config/domains.json. Before it runs there are none: the library is not
    # shown as if it were this debate's (the user's request, 2026-12-27).
    if (is.null(rv$plan)) return(tags$div(class = "gate-box", tags$p(class = "gate-title", icon("circle-info"), " No dimensions yet."),
      tags$p("Run the Planner (above): it chooses the dimensions for your topic, and you can untick any of them here.")))
    dims <- rv$plan$dimensions
    if (length(dims) == 0) return(p("The plan has no dimensions."))
    default_sel <- dims_names(rv$plan)
    sel <- isolate(dims_active()); if (is.null(sel)) sel <- default_sel   # redrawn for the same plan, or restored: the ticks stay
    # The new boxes report only if their value differs from the input's: if it
    # is the same, the input is already right for them.
    same <- setequal(as.character(isolate(input$active_dimensions) %||% character(0)), sel)
    dims_state$seen_for <- if (same) default_sel else NULL
    dims_state$shown_for <- default_sel; dims_state$restore <- NULL
    tagList(
      checkboxGroupInput("active_dimensions", NULL, choices = default_sel, selected = sel),
      hr(),
      lapply(dims, function(d) info_card(d$name, tags$p(em(d$why)),
                                         tags$span(class = "phase-tag", sprintf("importance %.2f", d$importance %||% NA))))
    )
  })
  # The dimensions ticked for the CURRENT plan: NULL = all of them (the tab never
  # drawn for this plan), character(0) = all unticked. input$active_dimensions
  # counts only when its tick-boxes were drawn for this plan: after the Planner
  # runs again they hold the old plan's names until the tab is opened (a
  # debate then used the old plan's dimensions). A loaded debate's ticks wait
  # in dims_state$restore until the tab draws them or the user changes a tick.
  # The tick-boxes count once they have reported for this plan (seen_for):
  # just after a redraw the input still holds the old boxes' value until the
  # browser sends the new one. Shiny sends NULL, not character(0), when every
  # box is unticked: from boxes that have reported, NULL means none.
  dims_names <- function(plan) vapply(plan$dimensions %||% list(), function(d) as.character(d$name %||% ""), "")
  dims_state <- reactiveValues(shown_for = NULL, seen_for = NULL, restore = NULL)
  dims_active <- function() {
    if (is.null(rv$plan)) return(NULL)
    nm <- dims_names(rv$plan)
    r <- dims_state$restore
    if (!is.null(r) && identical(r$names, nm)) return(if (is.null(r$sel)) NULL else intersect(as.character(r$sel), nm))
    if (!identical(dims_state$shown_for, nm) || !identical(dims_state$seen_for, nm)) return(NULL)
    sel <- input$active_dimensions
    if (is.null(sel)) character(0) else intersect(as.character(sel), nm)
  }
  observeEvent(input$active_dimensions, {   # the boxes on screen reported (or the user changed a tick)
    dims_state$restore <- NULL; dims_state$seen_for <- dims_state$shown_for
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  dimensions_txt <- reactive({
    if (is.null(rv$plan)) return("")   # no plan, no dimensions (an old tick-box value does not count)
    d <- dims_active(); if (is.null(d)) d <- dims_names(rv$plan)
    paste(d, collapse = ", ")
  })

  # =========================================================================
  # DEBATE SETUP
  # =========================================================================
  output$model_selectors <- renderUI({
    provs <- input$active_providers
    if (length(provs) == 0) return(p("No active providers."))
    lapply(provs, function(id) {
      prov <- provider_by_id(cfg, id)
      pm <- provider_models(cfg, id)          # installed models for a local server
      selectInput(paste0("model_", id),
                  paste0(prov$label, if (identical(pm$source, "installed")) " (installed models)" else ""),
                  choices = pm$models, selected = pm$models[1])
    })
  })
  output$setup_summary <- renderUI({
    tags$div(
      tags$p(tags$b("Mode: "), input$mode, tags$b("  Moderator: "), input$moderator),
      tags$p(tags$b("Objective: "), input$objective),
      tags$p(tags$b("Rounds: "), input$n_rounds, tags$b("  Max tokens: "), input$max_tokens,
             tags$b("  Temp: "), input$temperature),
      tags$p(tags$b("Effective max tokens/turn: "),
             if (length(input$active_providers) == 0) "-" else
               paste(vapply(input$active_providers, function(id)
                 paste0(provider_by_id(cfg, id)$label, "=", provider_max_tokens(cfg, id, input$max_tokens)),
                 character(1)), collapse = "  •  ")),
      tags$p(tags$b("Active providers: "), paste(input$active_providers, collapse = ", ")),
      tags$p(tags$b("Agents on active providers: "),
             length(Filter(function(a) a$provider %in% input$active_providers, rv$agents)))
    )
  })

  # System RAM read (fast, no subprocess) via the ps package; NA if unavailable.
  system_ram <- function() {
    if (requireNamespace("ps", quietly = TRUE)) {
      m <- tryCatch(ps::ps_system_memory(), error = function(e) NULL)
      if (!is.null(m)) return(list(avail = m$avail / 1024^3, total = m$total / 1024^3))
    }
    list(avail = NA_real_, total = NA_real_)
  }
  # Live RAM gauge with an adequacy verdict (local 7-8B models need ~5 GB each,
  # so headroom matters). Refreshes every 5s.
  output$ram_status <- renderUI({
    invalidateLater(5000, session)
    r <- system_ram()
    if (is.na(r$avail))
      return(tags$p(class = "text-muted", style = "margin:6px 0;", "System RAM: unavailable."))
    a <- r$avail; tot <- r$total
    v <- if (a >= 6)
           list(col = "#2E7D32", tag = "Adequate",
                msg = "comfortable for a local 7-8B model plus the app, or any cloud debate.")
         else if (a >= 3)
           list(col = "#B9770E", tag = "Tight",
                msg = "cloud debates are fine; a local 7-8B model may be slow -- close heavy apps for local use.")
         else
           list(col = "#C0392B", tag = "Low",
                msg = "risk of slowdowns/instability -- close other apps, especially before running LOCAL models.")
    tags$div(style = paste0("border-left:4px solid ", v$col,
                            "; padding:6px 10px; margin:6px 0; background:rgba(0,0,0,0.03); border-radius:3px;"),
      tags$div(tags$b("Available RAM: "), sprintf("%.1f GB", a),
               tags$span(class = "text-muted", sprintf(" of %.1f GB", tot))),
      tags$div(style = paste0("color:", v$col, "; font-weight:600; margin-top:2px;"),
               v$tag, tags$span(style = "font-weight:400; color:inherit;", paste0(" — ", v$msg))))
  })

  # Quick reachability check for the local (Ollama) server: any HTTP response on
  # its host:port = up; connection refused/timeout = down. Bounded to ~2s.
  local_server_up <- function() {
    prov <- provider_by_id(cfg, "local")
    if (is.null(prov) || is.null(prov$endpoint)) return(NA)
    base <- sub("(https?://[^/]+).*", "\\1", prov$endpoint)   # http://localhost:11434
    resp <- tryCatch(
      httr2::req_perform(httr2::req_error(httr2::req_timeout(httr2::request(base), 2),
                                          is_error = function(r) FALSE)),
      error = function(e) NULL)
    !is.null(resp)
  }
  # Live "is the local model server running?" badge. Refreshes every 8s.
  output$local_server_status <- renderUI({
    invalidateLater(8000, session)
    up <- tryCatch(local_server_up(), error = function(e) NA)
    if (is.na(up)) return(NULL)
    active <- "local" %in% (input$active_providers %||% character(0))
    if (isTRUE(up)) {
      tags$div(style = "margin:4px 0; font-size:0.92em;",
        tags$span(style = "color:#2E7D32; font-weight:700;", "● "),
        tags$b("Local server (Ollama): up"),
        if (!active) tags$span(class = "text-muted", " — tick “Local” in Active providers to use it"))
    } else {
      tags$div(style = "margin:4px 0; font-size:0.92em;",
        tags$span(style = "color:#C0392B; font-weight:700;", "● "),
        tags$b(style = "color:#C0392B;", "Local server (Ollama): down"),
        tags$span(class = "text-muted", " — start Ollama to use local models"))
    }
  })

  # ---- Run log (Debate Setup tab) ----------------------------------------
  observeEvent(input$clear_run_log, { rv$run_log <- list(); showNotification("Run log cleared.", type = "message") })
  output$run_log_summary <- renderUI({
    log <- rv$run_log
    if (length(log) == 0) return(tags$p(class = "text-muted", "No issues logged. Run a deliberation to populate."))
    levels <- vapply(log, function(e) e$level, character(1))
    n_err <- sum(levels == "ERROR"); n_warn <- sum(levels == "WARN")
    tags$p(
      tags$span(class = if (n_err > 0) "text-danger" else "text-muted",
                style = "font-weight:600;", paste0(n_err, " error", if (n_err != 1) "s" else "")),
      "  •  ",
      tags$span(class = if (n_warn > 0) "text-warning" else "text-muted",
                style = "font-weight:600;", paste0(n_warn, " warning", if (n_warn != 1) "s" else "")),
      tags$span(class = "text-muted", paste0("  •  ", length(log), " entries"))
    )
  })
  output$run_log <- renderUI({
    log <- rv$run_log
    if (length(log) == 0) return(NULL)
    colour <- function(lvl) switch(lvl, ERROR = "#C0392B", WARN = "#B9770E", API = "#2C7A7B", "#5B6B7A")
    # newest first
    tags$div(lapply(rev(log), function(e) {
      tags$div(class = "run-log-line",
        tags$span(class = "run-log-time", e$time), " ",
        tags$span(style = paste0("color:", colour(e$level), "; font-weight:600;"),
                  sprintf("%-5s", e$level)), " ",
        tags$span(e$msg))
    }))
  })

  # =========================================================================
  # PROMPT PREVIEW
  # =========================================================================
  observe({
    updateSelectInput(session, "preview_agent",
                      choices = setNames(seq_along(rv$agents), vapply(rv$agents, function(a) a$name, character(1))))
  })
  preview_msgs <- reactive({
    req(length(rv$agents) > 0, input$preview_agent, input$preview_round)
    req(!is.na(input$preview_round))   # numericInput is NA when cleared -> select_phase would error
    idx <- as.integer(input$preview_agent); req(idx <= length(rv$agents))
    a <- rv$agents[[idx]]
    mode_cfg <- cfg_find(cfg$debate_modes, input$mode)
    phase <- select_phase(mode_cfg, input$preview_round, input$n_rounds, idx)
    obj <- cfg_find(cfg$objectives, input$objective)
    build_turn_messages(input$topic, rv$history, kg_summary_text(rv$kg), a, cfg,
                        phase_instruction = phase, mode_name = input$mode,
                        objective_fragment = trimws(paste(obj$prompt_fragment %||% "",
                                                          narrative_fragment() %||% "", sep = "\n")),
                        round_number = input$preview_round, max_tokens = input$max_tokens,
                        dimensions_txt = dimensions_txt(),
                        language = if (nzchar(input$language)) input$language else NULL,
                        problem_details = input$problem_details,
                        # Same resolution the run uses, so the preview shows the
                        # rules THIS participant will actually receive.
                        critical_rules = agent_rules(
                          a, if (!identical(input$apply_rules_debate, FALSE)) input$critical_rules else ""))
  })
  output$preview_system <- renderText(preview_msgs()[[1]]$content)
  output$preview_user   <- renderText(preview_msgs()[[2]]$content)

  # =========================================================================
  # DEBATE ENGINE (cooperative-sequential round loop)
  # =========================================================================
  # Stop (the sidebar's and the Live Debate tab's): honoured after the turn in
  # progress -- a turn already sent to a provider is not cut off.
  stop_click <- function() {
    if (!isTRUE(rv$running)) { showNotification("No deliberation is running.", type = "message"); return() }
    if (isTRUE(rv$stop_requested)) return()
    rv$stop_requested <- TRUE
    log_event("INFO", paste0("Stop clicked: the deliberation stops after the current turn (", rv$current_speaker %||% "-", ")."))
    showNotification("Stopping after the current turn...", type = "warning", duration = 6)
  }
  observeEvent(input$stop_discussion, stop_click(), ignoreInit = TRUE)
  observeEvent(input$stop_discussion2, stop_click(), ignoreInit = TRUE)

  start_run <- function(source = "manual") {
    if (isTRUE(rv$running)) {
      log_event("WARN", paste0("Run deliberation clicked (", source, ") while a run is in progress -- ignored."))
      showNotification("A deliberation is already running. Click Stop first.", type = "warning"); return()
    }
    rv$run_log <- list()   # fresh diagnostics log for this run attempt
    log_event("INFO", paste0("Run deliberation clicked (", source, ")."))
    # A deliberation REQUIRES a topic. The planner guards this, but a panel can
    # be built and run without planning, so validate here too -- before any
    # side effects (gc / Ollama unload / building agents).
    if (!nzchar(trimws(input$topic %||% ""))) {
      log_event("ERROR", "No debate topic entered -- run aborted.")
      showNotification("Enter a debate topic before running a deliberation.", type = "error")
      return()
    }
    # ---- Free memory before a (potentially heavy) run -----------------------
    # Reclaim R's own heap and, when caching is off, drop the response cache
    # (which can hold every prior reply's full text). NOTE: gc() frees only
    # memory held by THIS R process -- it cannot reclaim RAM used by other
    # processes such as Ollama's loaded models. Wrapped so a failure here can
    # never block the run.
    tryCatch({
      if (!isTRUE(input$use_cache)) llm_cache_clear()
      g0 <- gc(full = TRUE)  # full collection across generations
      freed_mb <- tryCatch(round(sum(as.numeric(g0[, "(Mb)"]))), error = function(e) NA_real_)
      log_event("INFO", paste0("Reclaimed R memory before run (gc",
                               if (!isTRUE(input$use_cache)) " + cache purge" else "",
                               "); R heap now ~", freed_mb, " Mb."))
    }, error = function(e) log_event("WARN", paste("Pre-run gc skipped:", conditionMessage(e))))
    # Right after loading a saved debate, the active-providers checkbox update
    # may not have round-tripped from the client yet -- union in the loaded
    # debate's providers (one-shot) so a re-run never fails with a spurious
    # "no agents". Cleared here so subsequent manual runs respect the checkbox.
    active_set <- input$active_providers
    if (!is.null(rv$loaded_providers)) {
      active_set <- union(active_set, rv$loaded_providers); rv$loaded_providers <- NULL
    }
    if (length(active_set) == 0) {
      log_event("ERROR", "No active provider selected.")
      showNotification("Select at least one active provider.", type = "error"); return()
    }
    active_agents <- Filter(function(a) a$provider %in% active_set, rv$agents)
    if (length(active_agents) == 0) {
      log_event("ERROR", "No agents use an active provider (check each agent's provider vs. the active set).")
      showNotification("No agents use an active provider.", type = "error"); return()
    }
    # Agents on an unticked provider were dropped here in silence -- the run
    # simply proceeded with fewer participants than the roster showed. Two ways
    # in: unticking a provider after building the roster, and "Test keys", which
    # DESELECTS a provider whose key fails. Say plainly who is not debating.
    dropped <- Filter(function(a) !(a$provider %in% active_set), rv$agents)
    if (length(dropped) > 0) {
      who <- paste(vapply(dropped, function(a) paste0(a$name, " (", a$provider, ")"), character(1)),
                   collapse = ", ")
      log_event("WARN", paste0(length(dropped), " of ", length(rv$agents),
                               " roster participants are NOT debating -- their provider is not ticked in ",
                               "Active providers: ", who, "."))
      showNotification(paste0(length(dropped), " participant",
                              if (length(dropped) == 1) "" else "s",
                              " excluded (provider not active): ", who),
                       type = "warning", duration = 10)
    }
    # The seated roster, in order, so the transcript can always be reconciled
    # against what was actually asked to debate.
    log_event("INFO", paste0("Seated ", length(active_agents), " participant(s): ",
                             paste(vapply(active_agents, function(a)
                               paste0(a$name, "/", a$provider), character(1)), collapse = ", "), "."))
    # Fresh run: clear prior state so round numbering and the KG start clean.
    # The cost meter starts afresh for THIS debate -- except its preparation: the
    # planner and role-design calls made since the last debate were filed under
    # the id this debate now takes, and stay in its record (the user's choice,
    # 2026-12-22). The permanent ledger (usage/) keeps every call regardless.
    rv$history <- list(); rv$kg <- empty_kg(); rv$analytics <- NULL; rv$consensus <- NULL
    if (!isTRUE(repl$active)) rv$replicates <- NULL   # replicates belong to the previous debate (a replicate run keeps them)
    rv$dim_judge <- NULL   # the coverage judgement belongs to the previous debate (a replicate run puts it back with the original)
    if (!isTRUE(repl$active)) rv$human_review <- NULL   # a review is of one debate (a replicate run keeps the original's)
    rv$cae <- NULL   # claim adjudication belongs to the previous debate
    if (!rca_standalone(rv$rca)) { rv$rca <- NULL; rv$rca_edit <- NULL   # ... and so do its effects and root causes (a standalone analysis is not the debate's)
    rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL }  # (EFF-01 of the next debate is another effect)
    rv$hyp <- NULL; if (job_running("hyp")) job_cancel("hyp")   # the hypothesis register belongs to the previous debate too
    rv$opt <- NULL; rv$decisions <- list(); if (job_running("opt")) job_cancel("opt")   # ... and so do its options and decisions
    hyp_bump(); opt_bump()                                # their tabs redraw empty (the sliders and editors redraw only on a bump)
    if (!rca_standalone(rv$rca)) rca_topic_set(input$topic)   # the Root Cause tab's topic: this debate's (a standalone analysis keeps its own)
    rv$work_topic <- trimws(input$topic %||% "")          # the problem the tabs' work now belongs to
    if (job_running("rca") && !rca_standalone(rv$rca)) job_cancel("rca")
    if (job_running("cae")) job_cancel("cae")             # ... and so does any judging still running
    rv$mth_attachments <- list()
    rv$debate_token <- rv$debate_token + 1
    rv$debate_id <- rv$next_debate_id; rv$next_debate_id <- new_debate_id()
    snapshot_save(paste0("deliberation started, ", rv$debate_id), rv$debate_id)   # the exact settings of this run (diagnostics/)
    rv$usage_log <- Filter(function(r) identical(r$debate_id, rv$debate_id) && identical(r$phase, "preparation"), rv$usage_log)
    rv$stop_requested <- FALSE; rv$running <- TRUE
    # The debate's token budget (R/tme_budget.R): an estimate of its turns,
    # moderation and consensus, scaled by the mode -- warnings only.
    rv$tme_alerts <- list(); rv$tme_fired <- character(0)
    rv$tme_plan_args <- tryCatch({
      # How complex the task is, from its structure (R/tme_estimate.R): replies of a
      # more complex task are expected nearer the ledger's 90th percentile.
      rc <- tryCatch(resolution_context_for(rv$prob, input$topic, input$problem_details, cfg), error = function(e) NULL)
      cx <- tme_classify(list(topic = input$topic, details = input$problem_details,
                              dimensions = length(rv$plan$dimensions %||% list()), agents = length(active_agents), rounds = input$n_rounds,
                              evidence = as.numeric(!identical(input$cae_live_level %||% "off", "off")) +
                                         as.numeric(any(vapply(active_agents, function(a) grepl("Source Auditor", a$role %||% "", fixed = TRUE), NA))),
                              outputs = length(rc$outputs), criteria = length(rc$criteria) + length(rc$rules),
                              deliverable = nzchar(trimws(input$problem_details %||% "")), purpose = "turn"), cfg)
      list(agents = active_agents, rounds = input$n_rounds, max_tokens = input$max_tokens, mode = tme_mode(cfg),
           meta = list(provider = input$meta_provider, model = meta_model()), stats = tme_stats_cached(cfg), complexity = cx)
    }, error = function(e) NULL)
    rv$tme_plan <- tme_plan_now(rv$tme_plan_args)
    if (!is.null(rv$tme_plan))
      log_event("INFO", paste0("Token budget (", rv$tme_plan$mode, " mode): ", tme_fmt_tokens(rv$tme_plan$budget_tokens), " tokens",
                               if (isTRUE(rv$tme_plan$priced)) paste0(", ", tme_fmt_usd(rv$tme_plan$budget_usd)) else "",
                               " (", rv$tme_plan$basis_tokens, "). Warnings only -- see the Tokens tab."))
    log_event("INFO", paste0("Started: mode=", input$mode, ", moderator=", input$moderator,
                             ", ", length(active_agents), " agents, ", input$n_rounds, " rounds."))
    topic <- input$topic; mode_name <- input$mode; moderator_name <- input$moderator
    pdetails <- input$problem_details
    # Critical rules apply to agent turns unless "During deliberation" is
    # explicitly unticked. (Default-ON: an unset/NULL value must still count as
    # ON, so we test against FALSE rather than isTRUE, which would treat NULL as off.)
    crules <- if (!identical(input$apply_rules_debate, FALSE)) input$critical_rules else ""
    n_rounds <- input$n_rounds; mode_cfg <- cfg_find(cfg$debate_modes, mode_name)
    # Staged protocols (phase_sequence modes like Narrative Forge) ignore the
    # novelty auto-stop: revision/testing stages rework existing material, so
    # novelty naturally plateaus -- stopping there would skip the remaining
    # stages, including the final candidate the whole loop builds toward.
    staged_mode <- length(mode_cfg$phase_sequence %||% list()) > 0
    if (staged_mode && isTRUE(input$auto_stop))
      log_event("INFO", paste0("Auto-stop ignored: '", mode_name,
                               "' is a staged protocol and always completes its stages."))
    obj_name <- input$objective %||% ""                      # captured at run start, like the fragment (the moderator gets it too)
    obj_fragment <- (cfg_find(cfg$objectives, obj_name)$prompt_fragment) %||% ""
    # Narrative target rides with the objective so every turn engineers the
    # same kind of story (captured once at run start, like the objective).
    nf <- narrative_fragment()
    if (!is.null(nf)) obj_fragment <- trimws(paste(obj_fragment, nf, sep = "\n"))
    dims_txt <- dimensions_txt()
    meta_prov <- input$meta_provider; meta_k <- meta_key(); meta_mdl <- meta_model()
    meta_fb <- meta_fallbacks(meta_prov)   # meta-call provider failover list
    # Claim adjudication during the run (CAE step 2). The judge must not sit on
    # the panel; its failovers are filtered the same way, and below its provider
    # is removed from the seat-reallocation pool, so a debater's failover can
    # never land on the judge.
    cae_level <- input$cae_live_level %||% "off"
    cae_on <- !identical(cae_level, "off")
    cae_prov <- input$cae_live_provider %||% ""
    if (cae_on && !nzchar(cae_prov)) {
      cae_on <- FALSE
      log_event("WARN", "Claim adjudication skipped: no judge provider with a key.")
      showNotification("Claim adjudication skipped: choose a judge provider (not on the panel) with a key.", type = "warning")
    }
    if (cae_on) {
      panel_provs <- unique(vapply(active_agents, function(a) a$provider %||% "", ""))
      cae_mdl <- { m <- input$cae_live_model %||% ""; if (nzchar(m) && m %in% provider_models(cfg, cae_prov)$models) m else NULL }
      cae_key <- resolve_api_key(cfg, cae_prov, rv$ui_keys)
      cae_fb <- Filter(function(f) !(f$provider %in% panel_provs), meta_fallbacks(cae_prov))
      rv$cae <- cae_live_new(topic, cae_level, cae_prov, cae_mdl %||% meta_default_model(cfg, cae_prov), panel_provs,
                             check_sources = !identical(input$cae_check_sources, FALSE),
                             strict_sources = !identical(input$cae_strict_sources, FALSE),
                             crossref_email = input$cae_crossref_email %||% "")
      if (cae_prov %in% panel_provs) rv$cae$notes <- c(rv$cae$notes, paste0("The judge (", cae_prov, ") also sits on the panel -- its verdicts are not independent."))
      log_event("INFO", paste0("Claim adjudication on (", cae_level, "): judge ", cae_prov, " / ",
                               cae_mdl %||% meta_default_model(cfg, cae_prov), "."))
    }
    # Free local (Ollama) RAM when THIS debate uses no local model -- neither any
    # participant nor the meta (planner/moderator/consensus) provider. Skipped
    # entirely if a local model is in play, so it never unloads a model we need.
    uses_local <- identical(meta_prov, "local") ||
      any(vapply(active_agents, function(a) identical(a$provider, "local"), logical(1)))
    if (!uses_local) {
      unloaded <- ollama_unload_all(ollama_base_url(cfg))
      if (length(unloaded) > 0)
        log_event("INFO", paste0("Freed RAM: unloaded ", length(unloaded),
                                 " idle Ollama model(s): ", paste(unloaded, collapse = ", "), "."))
    }
    max_tokens <- input$max_tokens; temperature <- input$temperature
    reff <- reasoning_effort(); lang <- if (nzchar(input$language)) input$language else NULL
    use_cache <- input$use_cache
    # The protocol of this run (R/methods_record.R): what a reader needs to repeat it. Each seat's
    # system prompt is added as it is sent (run_turn's on_prompt, below).
    rv$protocol <- tryCatch(protocol_new(
      settings = list(mode = mode_name, moderator = moderator_name, objective = obj_name, n_rounds = n_rounds,
                      auto_stop = isTRUE(input$auto_stop) && !staged_mode, temperature = temperature, max_tokens = max_tokens,
                      reasoning_effort = paste(unlist(reff), collapse = " "), language = lang %||% "", use_cache = isTRUE(use_cache),
                      meta_provider = meta_prov, meta_model = meta_mdl %||% "", cae_level = if (cae_on) cae_level else "off",
                      cae_judge = if (cae_on) cae_prov else "", rules_debate = nzchar(crules %||% ""),
                      rules_consensus = !identical(input$apply_rules_consensus, FALSE), panel_design = input$panel_design %||% "", dimensions = dims_txt),
      shared = list(topic = topic, problem_details = pdetails %||% "", critical_rules = crules %||% "", objective_fragment = obj_fragment),
      agents = active_agents, cfg = cfg,
      app = list(version = snapshot_app_version(APP_DIR), r = R.version.string,
                 config = .mr_md5(snapshot_config_files(file.path(APP_DIR, "config"))))),
      error = function(e) { log_event("WARN", paste("Protocol not recorded:", conditionMessage(e))); NULL })

    # ---- Provider failover --------------------------------------------------
    # If an agent's (provider, model) errors mid-run, reassign it to a working
    # one and retry, so one flaky provider can't kill participants' turns.
    #
    # Failover works on SLOTS = (provider, model) pairs, so a failed LOCAL model
    # can fall back to another LOCAL model before touching paid cloud.
    #  - CLOUD agent fails  -> cloud slots only, in fixed priority: DeepSeek,
    #    Mistral, Celeris, Claude, OpenAI, then any other keyed provider. `local`
    #    is never an auto-target for a cloud agent.
    #  - LOCAL agent fails  -> other LOCAL models FIRST (prefer-local policy),
    #    then the cloud priority list as a last resort.
    # Within either order we first try slots NOT already used by another agent
    # (diversity); only if every fresh slot is exhausted do we allow a repeat.
    # `run_failed_keys` accumulates slots that errored so a known-bad one is
    # never re-picked. Slots are keyed "provider|model" (model resolved to the
    # provider default when unset) so tracking is consistent.
    keyed_pool <- keyed_now()
    realloc_priority <- PROVIDER_PRIORITY
    cloud_ranked <- {
      pref  <- intersect(realloc_priority, keyed_pool)              # preferred, in order
      other <- setdiff(intersect(provider_ids(cfg), keyed_pool),        # remaining keyed, config
                       c(realloc_priority, "local", "gpt4all", "perplexity"))  # order; no local servers/perplexity
      c(pref, other)
    }
    if (cae_on) cloud_ranked <- setdiff(cloud_ranked, cae_prov)   # a seat may never fail over onto the judge
    local_models <- unlist(provider_by_id(cfg, "local")$models %||% list())
    # No explicit choice -> the first model the provider can actually serve
    # (for a local server: an installed one, not the config's guess).
    resolve_model <- function(p, m) m %||% (provider_models(cfg, p)$models[1] %||% provider_by_id(cfg, p)$default_model)
    slot_key   <- function(p, m) paste0(p, "|", resolve_model(p, m))
    cloud_slots <- lapply(cloud_ranked, function(p) list(provider = p, model = model_for(p)))
    local_slots <- lapply(local_models, function(m) list(provider = "local", model = m))
    run_failed_keys <- character(0)
    used_slot_keys <- function()
      vapply(active_agents, function(x) slot_key(x$provider, x$model), character(1))
    pick_replacement <- function(cur_p, cur_m, failed_keys, in_use_keys = character(0), order = character(0)) {
      ck <- slot_key(cur_p, cur_m)
      # A role with its own fallback order (seat_fallback_order(): for the Source
      # Auditor, providers that can search first -- Perplexity -- then Grok, Claude) tries those first, even
      # if another seat already uses one; Perplexity is allowed here although the
      # general pool leaves it out. Never the claim judge.
      if (length(order)) {
        own <- intersect(order, setdiff(keyed_pool, if (cae_on) cae_prov else character(0)))
        own <- Filter(function(s) { k <- slot_key(s$provider, s$model); !identical(k, ck) && !(k %in% failed_keys) },
                      lapply(own, function(p) list(provider = p, model = model_for(p))))
        if (length(own)) return(own[[1]])
      }
      cands <- if (identical(cur_p, "local")) c(local_slots, cloud_slots) else cloud_slots
      cands <- Filter(function(s) {
        k <- slot_key(s$provider, s$model); !identical(k, ck) && !(k %in% failed_keys)
      }, cands)
      if (length(cands) == 0) return(NULL)
      fresh <- Filter(function(s) !(slot_key(s$provider, s$model) %in% in_use_keys), cands)
      pool  <- if (length(fresh) > 0) fresh else cands
      pool[[1]]
    }

    progress <- shiny::Progress$new(session, min = 0, max = n_rounds)
    progress$set(message = "Running deliberation...", value = 0)
    finish_run <- function() { try(progress$close(), silent = TRUE); rv$running <- FALSE; rv$current_speaker <- NULL }
    # The claim engine's final pass: the independent judge rules on every
    # in-scope claim. A failure here never loses the debate -- the register
    # stays, and Consensus > Claims can run the judge again.
    # The judge's final pass runs in the background (R/bg_jobs.R): the debate
    # ends at once and the app stays usable while the claims are judged.
    cae_finish <- function() {
      cur <- isolate(rv$cae)
      sec <- bg_keys(cae_key, cae_fb)
      args <- list(cae = cur, cfg = cfg, provider = cae_prov, api_key = sec$api_key, model = cae_mdl,
                   fallbacks = sec$fallbacks, topic = topic, language = lang %||% "")
      token <- isolate(rv$debate_token)
      job_start("cae", "cae_job_final_pass", args, sec$secrets, label = "Claim adjudication (judge)",
                on_done = function(js) cae_apply_final_pass(js, token, length(cur$usage), length(cur$notes)))
    }

    # Each TURN is its own step, chained with later::later, so a Stop click is
    # seen between turns -- before, a whole round ran as one block and Stop
    # waited for the round to end. A round = run_round (start) -> run_seat for
    # each seat -> round_tail (moderator, graph, claims) -> the next round.
    round_texts <- list()
    stopped_note <- function(r, done) {
      msg <- if (done > 0) sprintf("Deliberation stopped by you during round %d, after %d of %d turns.", r, done, length(active_agents))
             else sprintf("Deliberation stopped by you before round %d.", r)
      log_event("INFO", msg)
      showNotification(msg, type = "warning", duration = 10)
      announce("Deliberation stopped.")
    }
    # The tab closed (see session_closed): stop without a word -- there is no
    # one to tell -- and make no more calls.
    orphaned <- function(where) {
      message("Deliberation Lab: the tab closed -- deliberation stopped ", where, ".")
      isolate(finish_run()); invisible(NULL)
    }
    run_round <- function(r) {
      if (session_closed()) return(orphaned(paste("before round", r)))
      isolate({
        if (r > n_rounds || rv$stop_requested) {
          if (isTRUE(rv$stop_requested)) stopped_note(r, 0L)
          finish_run(); return(invisible(NULL))
        }
        round_texts <<- list()
      })
      run_seat(r, 1L)
    }
    run_seat <- function(r, i) {
      if (session_closed()) return(orphaned(sprintf("in round %d, before turn %d", r, i)))
      isolate({
        if (isTRUE(rv$stop_requested) && i > 1L) {
          # Stopped part-way through a round: its turns so far are kept and
          # counted in the analytics; the moderator does not close the round.
          stopped_note(r, i - 1L)
          rv$analytics <- tryCatch(analytics_append(rv$analytics, rv$history, topic), error = function(e) rv$analytics)
          finish_run(); return(invisible(NULL))
        }
        ok <- tryCatch({
            a <- active_agents[[i]]
            # Resolve the concrete model up front so slot keys are consistent.
            # Keep an already-set model (e.g. a prior round's reallocation);
            # otherwise take the UI selector, else the provider default. Without
            # the `a$model %||%` guard, a reallocated local agent would be reset
            # to the UI/default model each round and flip-flop between models.
            a$model <- resolve_model(a$provider, a$model %||% model_for(a$provider))
            # Pre-emptive swap: if this agent's (provider|model) already failed
            # earlier this run, move it before wasting a guaranteed error.
            if (slot_key(a$provider, a$model) %in% run_failed_keys) {
              rp <- pick_replacement(a$provider, a$model, run_failed_keys, used_slot_keys(), order = seat_fallback_order(cfg, a$role, a$name))   # evidence roles: providers that can search first (R/agent_factory.R)
              if (!is.null(rp)) {
                old <- slot_key(a$provider, a$model)
                a$provider <- rp$provider; a$model <- resolve_model(rp$provider, rp$model)
                log_event("INFO", paste0("Round ", r, ": moved ", a$name, " off failed '",
                                         old, "' to '", slot_key(a$provider, a$model), "'."))
              }
            }
            rv$current_speaker <- a$name
            phase <- select_phase(mode_cfg, r, n_rounds, i)
            # Claim-audit assignments for this seat this round (CAE step 2):
            # challenges to make and objections to answer, plus its concessions.
            cae_block <- if (cae_on) cae_turn_block(rv$cae, a$name, r) else ""
            if (nzchar(cae_block)) phase <- paste0(phase, "\n\n", cae_block)
            # The moderator's checked reasoning flags on this seat's last turn (phase 4).
            arg_block <- if (!identical(input$arg_feedback, FALSE)) arg_turn_block(rv$history, a$name, r) else ""
            if (nzchar(arg_block)) phase <- paste0(phase, "\n\n", arg_block)
            # Try the turn; on error, remember the bad slot, reallocate to a fresh
            # one (local-first for local agents), and retry until one works or the
            # pool is exhausted (then the [ERROR:] placeholder stands, as before).
            # "Commit before you converse": in a mode flagged independent_first_round
            # (Adversarial Scrutiny), round-1 turns are formed blind -- each agent
            # sees the topic and problem details but no same-round peers, so first
            # positions are independent judgments, not reactions to whoever spoke
            # first. From round 2 the full history flows as usual.
            blind <- r == 1 && isTRUE(mode_cfg$independent_first_round)
            hist_for_turn <- if (blind) Filter(function(h) (h$round %||% 0) < r, rv$history) else rv$history
            # Independent-audit window (Source Auditor): within the agent's
            # digest_rounds window it sees a conclusion-free claims digest
            # instead of the verbatim transcript. Empty digest (moderator
            # produced nothing yet) falls back to the full transcript, so the
            # auditor never audits from nothing.
            digest_txt <- if (!blind && identical(a$history_view %||% "", "claims_digest") &&
                              r <= (a$digest_rounds %||% 0)) claims_digest(hist_for_turn) else ""
            audit_view <- nzchar(digest_txt)
            turn <- NULL
            repeat {
              # A blind turn gets NO same-round signals: history is filtered above,
              # and group confidence / provisional consensus are withheld too --
              # analytics update per turn, so they would leak the peers' positions
              # into a round that is supposed to produce independent judgments.
              # The audit view withholds the same signals: both exist to keep the
              # turn's judgment independent of the group's stated conclusions.
              turn <- run_turn(cfg, a, phase, topic, hist_for_turn, rv$kg, mode_name, obj_fragment,
                               dims_txt, r, resolve_api_key(cfg, a$provider, rv$ui_keys),
                               max_tokens, temperature, reff,
                               on_prompt = function(msgs) { log_prompt_load(a, r, msgs); rv$protocol <- protocol_note_prompt(isolate(rv$protocol), a$name, msgs) },
                               history_override_txt = if (audit_view) digest_txt else NULL,
                               current_confidence = if (!blind && !audit_view && !is.null(rv$analytics) && nrow(rv$analytics) > 0)
                                 paste0(round(mean(rv$analytics$confidence, na.rm = TRUE)), "%") else NULL,
                               current_consensus = if (!blind && !audit_view && !is.null(rv$consensus)) rv$consensus$consensus else NULL,
                               language = lang, use_cache = use_cache,
                               problem_details = pdetails,
                               # Per-participant: their own ruleset if they have one,
                               # the Planner tab's if they inherit, nothing at all if
                               # their rules checkbox is off.
                               critical_rules = agent_rules(a, crules))
              if (isTRUE(turn$ok)) break
              run_failed_keys <<- union(run_failed_keys, slot_key(a$provider, a$model))
              rp <- pick_replacement(a$provider, a$model, run_failed_keys, used_slot_keys(), order = seat_fallback_order(cfg, a$role, a$name))   # evidence roles: providers that can search first (R/agent_factory.R)
              if (is.null(rp)) break   # no working alternative -- keep the error turn
              old  <- slot_key(a$provider, a$model)
              a$provider <- rp$provider; a$model <- resolve_model(rp$provider, rp$model)
              newk <- slot_key(a$provider, a$model)
              log_event("WARN", paste0("Round ", r, " ", a$name, ": '", old, "' failed (",
                                       turn$error %||% "error", ") -- reallocating to '", newk, "'."))
              # Carry a short reason in the toast too: the full error goes to the
              # Run log, but the toast is what the user actually sees, and
              # "X failed" without a cause sends them hunting for it later.
              why <- gsub("[[:space:]]+", " ", trimws(turn$error %||% ""))
              if (nchar(why) > 90) why <- paste0(substr(why, 1, 90), "...")
              showNotification(paste0(a$name, ": ", old, " failed -- switched to ", newk,
                                      if (nzchar(why)) paste0("\n", why) else ""),
                               type = "warning", duration = 8)
            }
            # Keep the reassignment for the rest of THIS run (so a reallocated
            # agent stays on its working provider next round instead of reverting
            # and re-erroring). Deliberately NOT written back to rv$agents: the
            # configured roster stays intact so the next run starts fresh from the
            # user's chosen providers (and retries a recovered provider). The
            # actual provider used each turn is recorded in the transcript/log.
            active_agents[[i]] <<- a
            # Citation integrity: label the turn before it is stored. Purely
            # textual and free. A model that cannot retrieve has no legitimate
            # way to produce a URL or a Sources block, and citation markers with
            # nothing behind them read as more authoritative than plain
            # assertions -- both are flagged, never rewritten, so the agent's
            # words remain the record and the flag stays auditable beside them.
            turn$citation <- citation_integrity(turn$text,
                                                provider_web_capable(cfg, turn$provider))
            cw <- citation_warning(turn$citation, turn$agent, r, turn$provider)
            if (nzchar(cw)) log_event("WARN", cw)
            # Say when the provider refused a parameter. gpt-5.x/6.x accept only
            # temperature = 1, so the handler drops the setting and retries; without
            # this line the run looks as though it honoured the slider.
            if (length(turn$dropped))
              log_event("WARN", paste0("Round ", r, " ", turn$agent, " (", turn$provider,
                        "): provider refused ", paste(turn$dropped, collapse = ", "),
                        " -- retried without it."))
            rnote <- if (length(turn$recovery$kind) && exists("tme_recovery_note", mode = "function")) tme_recovery_note(turn$recovery) else ""
            if (nzchar(rnote))
              log_event(attr(rnote, "level") %||% "INFO", paste0("Round ", r, " ", turn$agent, " (", turn$provider, "): ", rnote))
            else if (length(turn$budget_raised) == 2)
              log_event("INFO", paste0("Round ", r, " ", turn$agent, " (", turn$provider,
                        "): the reply used its whole ", turn$budget_raised[[1]], "-token budget -- sent again with ",
                        turn$budget_raised[[2]], if (isTRUE(turn$ok)) "." else ", which did not help either."))
            if (cae_on) turn$cae_tasks <- cae_task_labels(rv$cae, a$name, r)
            if (nzchar(arg_block)) turn$arg_feedback <- unique(vapply(Filter(function(x) identical(x$agent, a$name) && identical(x$round, as.integer(r) - 1L),
                                                                      arg_issues(rv$history)), `[[`, "", "name"))
            rv$history <- c(rv$history, list(turn))
            rv$agents <- update_agent_memory(rv$agents, turn)
            round_texts[[a$name]] <<- turn$text
            log_usage("agent turn", turn$provider, turn$model, turn$usage, turn$cached,
                      agent = turn$agent, round = r)
            if (!isTRUE(turn$ok)) {
              log_event("ERROR", paste0("Round ", r, " ", turn$agent, " (", turn$provider, "): ",
                                        turn$error %||% "unknown error (no working provider left to reallocate)"))
            }
          TRUE
        }, error = function(e) {
          log_event("ERROR", paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)))
          showNotification(paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)),
                           type = "error", duration = 10); FALSE
        })
        if (!isTRUE(ok)) { announce(sprintf("Deliberation stopped on round %d.", r)); finish_run(); return(invisible(NULL)) }
        progress$set(value = r - 1 + i / length(active_agents), detail = paste0("Round ", r, " of ", n_rounds, " -- turn ", i, " of ", length(active_agents)))
        if (i < length(active_agents)) later::later(function() shiny::withReactiveDomain(session, run_seat(r, i + 1L)), delay = 0)
        else later::later(function() shiny::withReactiveDomain(session, round_tail(r)), delay = 0)
      })
    }
    round_tail <- function(r) {
      if (session_closed()) return(orphaned(sprintf("at the end of round %d, before the moderator", r)))
      isolate({
        ok <- tryCatch({
          mod <- moderator_call(cfg, topic, round_texts, r, meta_prov, meta_k, mode_name, moderator_name,
                                fallbacks = meta_fb, model = meta_mdl, objective = obj_name)
          if (isTRUE(mod$ok) && !is.null(mod$provider) && !identical(mod$provider, meta_prov))
            log_event("WARN", paste0("Round ", r, " moderator failed over from '", meta_prov,
                                     "' to '", mod$provider, "'.", failover_reason(mod)))
          log_usage("moderator", mod$provider %||% meta_prov, mod$model, mod$usage, mod$cached, round = r)
          if (!isTRUE(mod$ok)) {
            log_event("WARN", paste0("Round ", r, " moderator fell back to heuristic: ", mod$error))
            showNotification(paste0("Round ", r, " moderator fell back to heuristic: ", mod$error),
                             type = "warning", duration = 6)
          }
          rv$kg <- kg_add_round(rv$kg, mod$data$nodes %||% list(), mod$data$edges %||% list(), r)
          rv$history[[length(rv$history)]]$moderator <- mod$data
          if (length(mod$data$argument_issues) || (mod$data$argument_issues_dropped %||% 0) > 0)
            log_event("INFO", paste0("Round ", r, " reasoning flags: ", length(mod$data$argument_issues), " kept",
                                     if ((mod$data$argument_issues_dropped %||% 0) > 0) paste0(", ", mod$data$argument_issues_dropped, " left out (did not check out)") else "",
                                     if (length(mod$data$argument_issues)) paste0(": ", paste(vapply(mod$data$argument_issues, function(x) paste0(x$name, " (", x$agent, ")"), ""), collapse = "; ")) else "", "."))
          rv$analytics <- analytics_append(rv$analytics, rv$history, topic)
          if (cae_on) {
            progress$set(value = r, detail = paste("Round", r, "-- recording claims and assigning challenges"))
            notes_before <- length(rv$cae$notes); use_before <- length(rv$cae$usage)
            rv$cae <- cae_after_round(rv$cae, cfg, rv$history, r, active_agents, topic, pdetails, cae_prov, cae_key,
                                      cae_mdl, cae_fb, lang %||% "", next_round = if (r < n_rounds) r + 1L else NULL)
            for (u in rv$cae$usage[seq_len(length(rv$cae$usage) - use_before) + use_before])
              log_usage(u$call_type, u$provider, u$model, u$usage, u$cached, round = r)
            for (n in rv$cae$notes[seq_len(length(rv$cae$notes) - notes_before) + notes_before]) log_event("WARN", paste0("Claim adjudication: ", n))
            rv$cae$argument_flags <- arg_issues(rv$history)   # the moderator's reasoning flags, for the judge's final pass
          }
          progress$set(value = r, detail = paste("Round", r, "of", n_rounds))
          if (r < n_rounds) announce(sprintf("Round %d of %d complete.", r, n_rounds))   # the last round: "Deliberation complete"
          TRUE
        }, error = function(e) {
          log_event("ERROR", paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)))
          showNotification(paste0("Deliberation aborted on round ", r, ": ", conditionMessage(e)),
                           type = "error", duration = 10); FALSE
        })
        if (!isTRUE(ok)) { announce(sprintf("Deliberation stopped on round %d.", r)); finish_run(); return(invisible(NULL)) }
        stop_now <- isTRUE(input$auto_stop) && !staged_mode && r >= 3 &&
          auto_stop_reached(rv$analytics, length(active_agents))
        if (stop_now) {
          log_event("INFO", paste0("Auto-stopped at round ", r, " (novelty plateaued)."))
          showNotification(paste("Auto-stopped at round", r, "-- novelty plateaued."), type = "message")
        }
        if (r >= n_rounds || stop_now) {
          announce(sprintf("Deliberation complete after %d round%s.", r, if (r == 1) "" else "s"))
          log_event("INFO", paste0("Deliberation finished at round ", r, "."))
          if (cae_on) cae_finish()
          finish_run()
        }
        else later::later(function() shiny::withReactiveDomain(session, run_round(r + 1)), delay = 0)
      })
    }
    run_round(1)
  }
  # Every "Run deliberation" click is logged (from either button). A rejected
  # click (no panel yet) is logged here; an accepted one is logged as the first
  # line of the fresh run log inside start_run() (which clears the log per run).
  # ---- Steps that need an earlier one (the same treatment everywhere) --------
  # A click before its step's prerequisite: a large message saying what to do
  # first, read aloud, and a Run log line -- instead of a small toast or nothing.
  DELIB_STEPS <- c("Planner tab: Run Planner.", "Planner tab: Build participants from plan.", "Run Deliberation.")
  step_block <- function(why, steps = character(0), spoken = NULL) {
    log_event("WARN", paste0("Not done -- ", why))
    showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"),
      tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " ", why),
               if (length(steps)) tags$div(tags$p(style = "margin:6px 0 2px 0;", "First:"), tags$ol(lapply(steps, tags$li))))))
    announce(spoken %||% why)
    invisible(NULL)
  }
  # Downloads cannot answer a click with a message, so they are off until there
  # is something to download.
  observe({
    off <- function(ids, cond) session$sendCustomMessage("set_disabled", list(ids = as.list(ids), disabled = !isTRUE(cond)))
    debate_ok <- length(rv$history) > 0 && !isTRUE(rv$running)
    off(c("dl_debate_pdf", "dl_txt", "dl_md", "dl_json", "dl_csv"), debate_ok)
    off("dl_formatted", nzchar(rv$formatted_output %||% ""))
    off("dl_consensus_pdf", !is.null(rv$consensus))
    off("dl_plan_pdf", !is.null(rv$plan))
    off(c("dl_graphml", "dl_kg_csv"), NROW(rv$kg$nodes) > 0)
    off(c("dl_kg_amap_pdf", "dl_kg_amap_html"), amap_kg_present(rv$kg))
    off(c("inv_pdf", "inv_md", "inv_csv"), inv_present(rv$inv) && length(rv$inv$ideas) > 0)
    off("cae_csv", cae_present(rv$cae))
    off(c("rca_csv", "rca_pdf"), length(rv$rca$effects %||% list()) > 0)
    off("tf_report_dl", !is.null(tryCatch(tf_report(), error = function(e) NULL)))
    off("wb_report_dl", !is.null(tryCatch(wb_report(), error = function(e) NULL)))
  })
  output$export_gate_box <- renderUI({
    if (isTRUE(rv$running)) return(tags$div(class = "gate-box gate-run", icon("spinner"), " A deliberation is running: the exports are ready when it finishes."))
    if (length(rv$history)) return(NULL)
    tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " Nothing to export yet."),
             tags$p("Run the Planner, build the participants and run the deliberation first."))
  })

  # ---- The step order: Planner -> Participants -> Deliberation -> Consensus ----
  # The deliberation starts only once the Planner has run and the participants
  # are built (the user's rule, 2026-12-26); the consensus only once a
  # deliberation exists and is not running. A banner above each Run button says
  # what is missing; a click before then shows it large and announces it.
  delib_gate <- reactive({
    plan_ok <- !is.null(rv$plan)
    roster_ok <- isTRUE(rv$roster_ready) && length(rv$agents) > 0
    # Participants on screen, but the Planner ran again after they were built
    # (a new plan un-readies them): say so, and let the user keep them (the
    # user's report, 2026-12-27: "Participants are created but deliberation
    # doesn't run").
    stale <- plan_ok && !roster_ok && length(rv$agents) > 0 && isTRUE(rv$roster_stale)
    starter <- !roster_ok && length(rv$agents) > 0 && !stale              # the starter panel shown at start-up never counts
    list(ok = plan_ok && roster_ok, plan = plan_ok, roster = roster_ok, stale = stale,
         missing = c(if (!plan_ok) "Step 1 -- run the Planner (Planner tab, Run Planner)",
                     if (stale) paste0("Step 2 -- the Planner ran again after these ", length(rv$agents), " participants were built, so they may not fit the new plan. ",
                                       "Build them from the new plan (Planner tab, Build participants from plan), or keep them as they are.")
                     else if (!roster_ok) paste0("Step 2 -- build the participants (Planner tab, Build participants from plan; or compose them on the Participants tab)",
                                                 if (starter) paste0(". The ", length(rv$agents), " participants now shown are the starter panel, which does not count") else "")),
         spoken = c(if (!plan_ok) "First run the Planner.",
                    if (stale) "The Planner ran again after the participants were built. Build them from the new plan, or keep them."
                    else if (!roster_ok) (if (plan_ok) "Build the participants from the plan." else "Then build the participants.")))
  })
  gate_box <- function(g, big = FALSE) {
    if (isTRUE(g$ok)) return(tags$div(class = "gate-box gate-ok", icon("circle-check"), " Ready: plan and ", length(rv$agents), " participants are set."))
    tags$div(class = paste("gate-box", if (big) "gate-big"),
             tags$p(class = "gate-title", icon("triangle-exclamation"), " The deliberation cannot start yet."),
             tags$ol(lapply(g$missing, tags$li)),
             # a link, not a button: this box can show in the sidebar and a dialog at once
             if (isTRUE(g$stale)) tags$p(style = "margin:6px 0 0 0;",
               tags$a(href = "#", class = "btn btn-sm btn-outline-primary",
                      onclick = "Shiny.setInputValue('keep_roster', Date.now(), {priority: 'event'}); return false;",
                      icon("users"), paste0(" Keep these ", length(rv$agents), " participants"))))
  }
  observeEvent(input$keep_roster, {
    if (isTRUE(rv$running) || is.null(rv$plan) || !length(rv$agents)) return()
    rv$roster_ready <- TRUE; rv$roster_stale <- FALSE; rv$gate_flash_until <- NULL
    removeModal()
    log_event("INFO", paste0("Kept the ", length(rv$agents), " participants built before the Planner ran again."))
    showNotification(paste0("Kept the ", length(rv$agents), " participants. Click Run Deliberation."), type = "message")
  })
  consensus_gate <- reactive({
    if (isTRUE(rv$running)) list(ok = FALSE, why = "The deliberation is still running. The consensus can be generated when it finishes, or after you stop it.")
    else if (!length(rv$history)) list(ok = FALSE, why = "No deliberation has run yet. Run the Planner, build the participants and run the deliberation first.")
    else list(ok = TRUE, why = "")
  })
  # Nothing above Run until it is clicked too early (the user's choice,
  # 2026-12-26): then the missing steps show, large, for GATE_FLASH_S seconds or
  # until both steps are done. While a deliberation runs, one small line says so.
  GATE_FLASH_S <- 30
  run_gate_ui <- function() {
    if (isTRUE(rv$running)) return(tags$div(class = "gate-box gate-run", icon("spinner"), " Deliberation running -- ", rv$current_speaker %||% "starting", "."))
    g <- delib_gate(); until <- rv$gate_flash_until
    if (isTRUE(g$ok) || is.null(until)) return(NULL)
    left <- as.numeric(difftime(until, Sys.time(), units = "secs"))
    if (left <= 0) return(NULL)
    invalidateLater(ceiling(left * 1000) + 50)                 # gone when the time is up
    gate_box(g, big = TRUE)
  }
  output$run_gate <- renderUI(run_gate_ui())
  output$run_gate2 <- renderUI(run_gate_ui())
  output$consensus_gate_box <- renderUI({
    cg <- consensus_gate(); if (cg$ok) return(NULL)
    tags$div(class = "gate-box gate-big", tags$p(class = "gate-title", icon("triangle-exclamation"), " The consensus is not available yet."), tags$p(cg$why))
  })
  # Buttons follow the state: Run is off while a deliberation runs (and stays
  # clickable before the steps are done, so the click can say what is missing);
  # Stop only while running; Generate Consensus only after a deliberation.
  observe({
    session$sendCustomMessage("set_disabled", list(ids = list("run_discussion", "run_discussion2"), disabled = isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("stop_discussion", "stop_discussion2"), disabled = !isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("run_consensus"), disabled = !isTRUE(consensus_gate()$ok)))
  })
  handle_run_click <- function(source) {
    if (isTRUE(repl$active)) { showNotification("Replicates are running. Stop them on the Consensus tab (Replicates) first.", type = "warning"); return(invisible()) }
    g <- delib_gate()
    if (!isTRUE(rv$running) && !g$ok) {
      log_event("WARN", paste0("Run deliberation clicked (", source, ") before the steps it needs: ", paste(g$missing, collapse = "; "), " -- not started."))
      showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"), gate_box(g, big = TRUE)))
      rv$gate_flash_until <- Sys.time() + GATE_FLASH_S
      announce(paste("The deliberation cannot start yet.", paste(g$spoken, collapse = " ")))
      return(invisible())
    }
    start_run(source)                     # (an empty roster cannot pass the gate above)
  }
  observeEvent(input$run_discussion,  handle_run_click("Debate Setup"), ignoreInit = TRUE)
  observeEvent(input$run_discussion2, handle_run_click("Live Debate"),  ignoreInit = TRUE)

  # ---- Live views ---------------------------------------------------------
  output$live_header <- renderText({
    if (isTRUE(rv$running)) paste0("Running... current speaker: ", rv$current_speaker %||% "-")
    else if (length(rv$history) > 0) "Deliberation complete" else "Not started"
  })
  output$conversation_view <- renderUI({
    if (length(rv$history) == 0) return(p("No deliberation yet. Configure and click Run Deliberation."))
    tags$div(lapply(rv$history, function(h) {
      is_err <- grepl("^\\[ERROR", trimws(h$text))
      conf <- h$confidence %||% NA
      chips <- if (isTRUE(input$cae_show_chips) && cae_present(rv$cae)) {
        cl <- Filter(function(c) identical(c$source_turn$agent, h$agent) && identical(c$source_turn$round, as.integer(h$round)),
                     rv$cae$claims)
        if (length(cl)) tags$div(style = "margin-top:4px;", lapply(cl, function(c) tags$span(style = "margin-right:4px;",
          title = c$current_text, cae_badge_id(c))))
      }
      tags$div(class = if (is_err) "turn-card turn-error" else "turn-card",
        tags$div(class = "turn-head",
                 paste0("Round ", h$round, " -- ", h$agent, " (", h$provider, ")"),
                 if (!is.na(conf)) tags$span(class = "conf-badge", paste0("conf ", conf, "%")),
                 if (length(h$cae_tasks)) tags$span(class = "small text-muted", style = "margin-left:6px;",
                                                     paste0("assigned: ", paste(h$cae_tasks, collapse = "; "))),
                 if (length(h$arg_feedback)) tags$span(class = "small text-muted", style = "margin-left:6px;",
                                                        paste0("asked to repair: ", paste(h$arg_feedback, collapse = "; ")))),
        tags$div(class = "turn-body", h$text), chips)
    }))
  })
  output$moderator_view <- renderUI({
    if (length(rv$history) == 0) return(p("No moderator summaries yet."))
    rounds <- sort(unique(vapply(rv$history, function(h) h$round, numeric(1))))
    cards <- lapply(rounds, function(r) {
      entries <- Filter(function(h) h$round == r && !is.null(h$moderator), rv$history)
      if (length(entries) == 0) return(NULL)
      m <- entries[[length(entries)]]$moderator
      info_card(paste("Round", r),
        tags$p(tags$b("Group confidence: "), paste0(m$group_confidence_pct %||% "NA", "%")),
        labelled_list("Agreements", m$agreements),
        labelled_list("Disagreements", m$disagreements),
        labelled_list("New hypotheses", m$new_hypotheses),
        labelled_list("Fallacies", m$fallacies),
        if (length(m$argument_issues)) labelled_list("Reasoning flags (checked against the transcript)", arg_round_lines(m)),
        tags$p(tags$b("Uncertainty: "), m$uncertainty %||% ""))
    })
    tags$div(Filter(Negate(is.null), cards))
  })
  # Per-agent line colours. plotly's default qualitative palette is Set2, which
  # caps at 8 -- a 9+ agent roster (one click via the participant library) made
  # every render warn and interpolate. Same Set2 look up to 8 agents; beyond
  # that, distinct hues from base R's hcl palette, which scales to any n.
  agent_palette <- function(agents) {
    n <- length(unique(agents))
    set2 <- c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3",
              "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3")
    if (n <= length(set2)) set2[seq_len(max(n, 1))] else grDevices::hcl.colors(n, "Dark 3")
  }
  output$plot_confidence <- renderPlotly({
    df <- rv$analytics; req(df, nrow(df) > 0)
    plot_ly(df, x = ~round, y = ~confidence, color = ~agent, colors = agent_palette(df$agent),
            type = "scatter", mode = "lines+markers") |>
      plotly::layout(yaxis = list(title = "Confidence %"), xaxis = list(title = "Round"))
  })
  output$plot_novelty <- renderPlotly({
    df <- rv$analytics; req(df, nrow(df) > 0)
    plot_ly(df, x = ~round, y = ~novelty, color = ~agent, colors = agent_palette(df$agent),
            type = "scatter", mode = "lines+markers") |>
      plotly::layout(yaxis = list(title = "Novelty"), xaxis = list(title = "Round"))
  })

  # ---- Cost / token accounting -------------------------------------------
  usage_df <- reactive(usage_to_df(rv$usage_log, cfg$pricing))
  observeEvent(input$reset_cost, {
    rv$usage_log <- list()
    showNotification("Meter cleared. The permanent ledger still has every call.", type = "message")
  })
  ledger_now <- reactive({
    input$ledger_refresh; rv$usage_log; rv$inv; jobs$list             # re-read after new calls
    tryCatch(usage_read(), error = function(e) usage_read(tempfile()))
  })
  # ---- Argument map and position matrix (Consensus tab; R/argument_map.R) ----
  amap_now <- reactive(tryCatch(amap_for(rv$cae, rv$kg, input$topic), error = function(e) NULL))   # the register's map, else the knowledge graph's
  output$amap_summary <- renderUI({
    m <- amap_now()
    if (is.null(m)) return(tags$div(class = "gate-box", tags$p(class = "gate-title", icon("circle-info"), " Nothing to map yet."),
      tags$p("The map is drawn from the claim register (claim adjudication: sidebar, or the Claims page) or, without one, from the knowledge graph the moderator builds each round. Run the deliberation first.")))
    tagList(if (identical(m$source, "kg")) claim_strip_kg(fallback = TRUE) else claim_strip_reg(),
            p(tags$b("Argument map: "), amap_summary_line(m)))
  })
  output$amap_cards <- renderUI({ m <- amap_now(); req(m); HTML(amap_cards_html(m, "screen", id = "amap-consensus", actions = TRUE)) })
  output$amap_matrix_view <- renderUI({
    if (!amap_present(rv$cae)) return(p(class = "text-muted", "The position matrix needs the claim register: it records who said what. The knowledge graph does not."))
    HTML(amap_matrix_cards_html(amap_matrix(rv$cae)))
  })
  # The Knowledge Graph tab's second view: the same graph as an argument map.
  kg_amap_now <- reactive(tryCatch(amap_kg_build(rv$kg, input$topic), error = function(e) NULL))
  # Two kinds of claims, told apart wherever they are shown (the user's request,
  # 2026-12-27): the knowledge graph's are the moderator's notes after each
  # round, not checked; the claim register's are extracted from the transcript
  # and graded by an independent judge. Each view says which it shows, in its
  # colour (www/custom.css .claim-src-*); the map's id chips match (K... / CLM-...).
  claim_strip <- function(cls, label, ...) tags$div(class = paste("claim-src", cls), tags$div(class = "claim-src-label", label), tags$div(class = "claim-src-text", ...))
  claim_strip_kg <- function(fallback = FALSE) {
    nd <- rv$kg$nodes
    n <- if (is.data.frame(nd) && nrow(nd)) sum(nd$type %in% "Claim") else 0L
    rd <- if (n) suppressWarnings(max(as.integer(nd$round[nd$type %in% "Claim"]), na.rm = TRUE)) else NA
    claim_strip("claim-src-kg", "Moderator's notes \u00b7 not checked",
      if (fallback) "This map is drawn from the knowledge graph because the debate has not been adjudicated, so its claims are the moderator's notes after each round. "
      else "The claims here are the moderator's notes after each round. ",
      "They carry no speakers or verdicts and are not checked against evidence. ",
      "Ids K1, K2\u2026 on the argument map. ",
      tags$span(class = "claim-src-count", if (n) sprintf("%d claim%s noted%s.", n, if (n == 1) "" else "s", if (is.finite(rd)) paste0(" up to round ", rd) else "") else "None noted yet."), " ",
      if (fallback) "Adjudicate it (Claims page) for the judged map, its speakers and the position matrix."
      else if (cae_present(rv$cae)) "The judged claims are on Consensus \u203a Claims."
      else "To have the claims judged, adjudicate the debate (Consensus \u203a Claims).")
  }
  claim_strip_reg <- function() {
    cae <- rv$cae
    n <- if (cae_present(cae)) length(cae$claims) else 0L
    k <- if (n) length(cae_in_scope(cae)) else 0L
    claim_strip("claim-src-reg", "Adjudicated claims \u00b7 judged",
      "Claims from the claim register: extracted from the transcript round by round, each with its speaker, then graded by an independent judge ",
      "(a provider not on the panel) against the objections and the evidence; fixed rules set its status. Ids CLM-\u2026 ",
      tags$span(class = "claim-src-count", if (n) sprintf("%d claim%s, %d in scope.", n, if (n == 1) "" else "s", k) else "None yet: adjudicate the debate below."), " ",
      "The moderator's own notes are on the Knowledge Graph tab.")
  }
  output$kg_source_strip <- renderUI(claim_strip_kg())
  output$cae_source_strip <- renderUI(claim_strip_reg())
  output$kg_amap_summary <- renderUI({
    m <- kg_amap_now()
    if (is.null(m)) return(p(class = "text-muted", "No claims in the knowledge graph yet: the moderator adds them after each round."))
    p(tags$b("Argument map: "), amap_summary_line(m))
  })
  output$kg_amap_cards <- renderUI({ m <- kg_amap_now(); req(m); HTML(amap_cards_html(m, "screen", id = "amap-kg", actions = TRUE)) })
  # The Knowledge Graph tab's map to download: a PDF (landscape pages, as on
  # screen) and an interactive HTML page. No usage or cost in either.
  kg_amap_sub <- function() paste0("From the knowledge graph of the current debate, ", format(Sys.time(), "%d %b %Y, %H:%M"), ".")
  output$dl_kg_amap_pdf <- downloadHandler(
    filename = function() out_filename("ArgumentMap", "pdf"),
    content = function(file) {
      ensure_writable(file); m <- kg_amap_now(); sub <- kg_amap_sub()
      pdf_or_text(file, function() amap_document_html(m, input$topic %||% "", sub),
                  function() paste(c(amap_summary_line(m), "", amap_outline_text(m)), collapse = "\n"),
                  title = paste("Argument map:", input$topic %||% ""), subtitle = sub, plain = isTRUE(rv$running))
    })
  output$dl_kg_amap_html <- downloadHandler(
    filename = function() out_filename("ArgumentMap", "html"),
    content = function(file) {
      ensure_writable(file)
      writeLines(enc2utf8(amap_document_html(kg_amap_now(), input$topic %||% "", kg_amap_sub(), interactive = TRUE)), file, useBytes = TRUE)
    })
  # The topic banner at the top of every tab.
  output$topic_banner <- renderUI({
    t <- trimws(input$topic %||% "")
    if (!nzchar(t)) return(tags$div(class = "topic-banner topic-banner-empty", icon("circle-info"),
      " No debate topic yet: write one on the Planner tab, or send one from the Problem, Topic Finder or Invention tab."))
    tags$div(class = "topic-banner", title = t, tags$span(class = "tb-label", "Debate topic"), tags$span(class = "tb-text", t))
  })

  # ---- Tokens (Token Management Engine, step 3) ------------------------------
  # The mode (saved for next time), the optional warning limits, the debate's
  # budget against what it has spent, and the alerts -- each shown once.
  updateRadioButtons(session, "tme_mode", selected = tme_mode(cfg))
  if (!is.na(tme_saved$warn_tokens %||% NA)) updateNumericInput(session, "tme_warn_tokens", value = tme_saved$warn_tokens)
  if (!is.na(tme_saved$warn_usd %||% NA)) updateNumericInput(session, "tme_warn_usd", value = tme_saved$warn_usd)
  tme_plan_now <- function(args) {
    if (is.null(args)) return(NULL)
    c2 <- cfg; c2$tme$mode <- args$mode             # the mode the debate started under
    tryCatch(tme_debate_plan(c2, args$agents, args$rounds, args$max_tokens, meta = args$meta, ledger = args$ledger,
                             limits = list(tokens = isolate(input$tme_warn_tokens), usd = isolate(input$tme_warn_usd)),
                             stats = args$stats, complexity = args$complexity),
             error = function(e) NULL)
  }
  observeEvent(input$tme_mode, {
    req(input$tme_mode %in% TME_MODES)
    if (identical(input$tme_mode, tme_mode(cfg))) return()
    cfg$tme$mode <<- input$tme_mode
    tme_prefs_write(input$tme_mode, input$tme_warn_tokens, input$tme_warn_usd)
    log_event("INFO", paste0("Token mode: ", input$tme_mode, " (from the next call and the next debate's budget)."))
  }, ignoreInit = TRUE, priority = 10)                # before the line below reads the mode
  output$tme_mode_now <- renderText({ input$tme_mode; tme_mode_line(cfg) })
  observeEvent(list(input$tme_warn_tokens, input$tme_warn_usd), {
    tme_prefs_write(tme_mode(cfg), input$tme_warn_tokens, input$tme_warn_usd)
    if (!is.null(rv$tme_plan_args)) rv$tme_plan <- tme_plan_now(rv$tme_plan_args)   # the limits apply at once
  }, ignoreInit = TRUE)
  tme_records <- reactive({
    id <- rv$debate_id %||% ""
    Filter(function(r) identical(r$debate_id, id) && !identical(r$phase, "preparation"), rv$usage_log)
  })
  tme_status_now <- reactive({ p <- rv$tme_plan; if (is.null(p)) NULL else tryCatch(tme_budget_status(p, tme_records()), error = function(e) NULL) })
  observe({
    p <- rv$tme_plan; st <- tme_status_now(); if (is.null(p) || is.null(st)) return()
    new <- tryCatch(tme_alerts(p, st, cfg, isolate(rv$tme_fired)), error = function(e) list())
    for (a in new) {
      showNotification(paste("Tokens:", a$text), type = "warning", duration = 12)
      log_event("WARN", paste0("Tokens: ", a$text))
      a$time <- format(Sys.time(), "%H:%M:%S")
      isolate({ rv$tme_fired <- c(rv$tme_fired, a$id); rv$tme_alerts <- c(rv$tme_alerts, list(a)) })
    }
  })
  output$tme_summary <- renderTable({
    s <- tme_dash_summary(rv$tme_plan, tme_status_now())
    data.frame(Item = names(s), Value = unname(s))
  }, colnames = FALSE)
  output$tme_stages <- renderTable({ p <- rv$tme_plan; st <- tme_status_now(); req(p, st); tme_dash_stages(p, st) })
  output$tme_agents <- renderTable({ p <- rv$tme_plan; st <- tme_status_now(); req(p, st); tme_dash_agents(p, st) })
  output$tme_alerts <- renderTable({
    if (!length(rv$tme_alerts)) return(data.frame(Alert = "None so far."))
    tme_dash_alerts(rv$tme_alerts)
  })
  output$tme_models <- renderTable({
    recs <- if (identical(input$tme_scope, "today")) { d <- ledger_now(); d[startsWith(d$time, format(Sys.Date())), , drop = FALSE] } else tme_records()
    m <- tme_dash_models(recs, cfg)
    if (!nrow(m)) data.frame(Note = "No calls yet.") else m
  })
  output$tme_accuracy <- renderTable({
    d <- ledger_now(); d <- d[d$time >= format(Sys.Date() - 30), , drop = FALSE]
    tme_dash_accuracy(d)
  })
  output$tme_unverified <- renderUI({
    u <- tryCatch(tme_unverified_models(cfg), error = function(e) character(0))
    if (!length(u)) return(helpText("Every model the app offers has a capability record."))
    helpText(paste0("Models without a capability record (provider defaults are used): ", paste(u, collapse = "; "), "."))
  })

  # ---- Call timings (R/timings.R): read live from the ledger ---------------
  # Polls the ledger folder's file times (cheap) and re-reads only on a change;
  # polling stops by itself while no timing chart is on screen.
  timing_ledger <- reactivePoll(1500, session,
    checkFunc = function() {
      fs <- list.files(usage_dir(), pattern = "^ledger_.*[.]csv$", full.names = TRUE)
      if (!length(fs)) return("")
      i <- file.info(fs); paste(nrow(i), sum(i$size), max(i$mtime))
    },
    valueFunc = function() tryCatch(usage_read(since = Sys.time() - 7 * 86400), error = function(e) usage_read(tempfile())))
  timing_scope_df <- function(scope) tryCatch(timing_frame(timing_ledger(), scope), error = function(e) timing_frame(usage_read(tempfile())))
  debate_timings <- reactive({
    id <- if (length(Filter(function(r) identical(r$debate_id, rv$debate_id), rv$usage_log)) || isTRUE(rv$running)) rv$debate_id
          else rv$next_debate_id                                       # before the first run: the planning calls
    timing_scope_df(list(type = "context", context_type = "debate", context_id = id %||% ""))
  })
  inv_timings <- reactive({ rv$inv$created_at                         # a new run: follow it at once
    timing_scope_df(list(type = "context", context_type = "invention", context_id = inv_usage_id())) })
  output$debate_timing_plot <- renderPlotly(timing_plot(debate_timings(), compact = TRUE))
  output$debate_timing_line <- renderText(timing_headline(debate_timings()))
  output$inv_timing_plot <- renderPlotly(timing_plot(inv_timings(), compact = TRUE))
  output$inv_timing_line <- renderText(timing_headline(inv_timings()))
  observe({
    ch <- timing_contexts(timing_ledger())
    cur <- isolate(input$tm_scope)
    updateSelectInput(session, "tm_scope", choices = c("Latest activity since the app started" = "__latest__", "Everything today" = "__today__", ch),
                      selected = if (!is.null(cur) && cur %in% c("__latest__", "__today__", ch)) cur else "__latest__")
  })
  tm_df <- reactive({
    sc <- input$tm_scope %||% "__latest__"
    scope <- if (identical(sc, "__latest__")) list(type = "latest", since = APP_STARTED) else if (identical(sc, "__today__")) list(type = "today")
             else { k <- strsplit(sc, "|", fixed = TRUE)[[1]]; list(type = "context", context_type = k[1], context_id = paste(k[-1], collapse = "|")) }
    timing_scope_df(scope)
  })
  output$tm_headline <- renderText({
    df <- tm_df()
    if (!nrow(df) && identical(input$tm_scope %||% "__latest__", "__latest__"))
      return("No AI requests since the app started. Earlier processes are in the Process list.")
    timing_headline(df)
  })
  output$tm_plot <- renderPlotly(timing_plot(tm_df(), y = input$tm_y %||% "seconds", log = isTRUE(input$tm_log),
                                             by_provider = isTRUE(input$tm_split)))
  output$tm_summary <- renderTable(timing_summary(tm_df()), striped = TRUE, spacing = "xs", na = "", digits = 1)
  output$tm_slowest <- renderTable(timing_slowest(tm_df()), striped = TRUE, spacing = "xs", na = "", digits = 1)
  # The PDF follows the view on screen: the process, the height, log scale, panels.
  tm_scope_label <- reactive({
    df <- tm_df(); sc <- input$tm_scope %||% "__latest__"
    if (identical(sc, "__today__")) return(paste("Everything on", format(Sys.Date(), "%d %b %Y")))
    if (!nrow(df)) return("No requests yet")
    type <- c(debate = "Debate", invention = "Invention run", topic_finder = "Topic Finder", workbench = "Workbench",
              maintenance = "Key tests and other")
    ct <- df$context_type[1]
    paste0(if (ct %in% names(type)) type[[ct]] else ct, if (nzchar(df$context_label[1])) paste0(": ", df$context_label[1]) else "")
  })
  output$tm_pdf <- downloadHandler(
    filename = function() {
      slug <- substr(gsub("[^a-z0-9]+", "-", tolower(tm_scope_label())), 1, 50)
      paste0("call-timings_", gsub("^-|-$", "", slug), "_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".pdf")
    },
    content = function(file) {
      ensure_writable(file)
      df <- tm_df()
      tryCatch(timing_pdf(df, file, title = "Call timings", subtitle = tm_scope_label(),
                          note = paste("written", format(Sys.time(), "%d %b %Y %H:%M")), y = input$tm_y %||% "seconds",
                          log = isTRUE(input$tm_log), by_provider = isTRUE(input$tm_split)),
               error = function(e) { log_event("ERROR", paste("Call timings PDF failed:", conditionMessage(e))); stop(e) })
    })
  open_timings <- function(scope) { go_tab("Call timings"); updateSelectInput(session, "tm_scope", selected = scope) }
  observeEvent(input$go_timings_debate, open_timings(paste0("debate|", rv$debate_id %||% rv$next_debate_id)))
  observeEvent(input$go_timings_inv, open_timings(paste0("invention|", inv_usage_id())))

  output$ledger_totals <- renderUI({
    d <- ledger_now(); if (!nrow(d)) return(p(class = "text-muted", "No requests recorded yet."))
    month <- d[substr(d$time, 1, 7) == format(Sys.Date(), "%Y-%m"), , drop = FALSE]
    p(tags$b(sprintf("$%.4f", sum(d$cost_usd, na.rm = TRUE))), sprintf(" over %s requests in all", format(nrow(d), big.mark = ",")),
      span(class = "text-muted", sprintf("  \u2022  this month $%.4f (%s requests)", sum(month$cost_usd, na.rm = TRUE), nrow(month))))
  })
  output$ledger_table <- renderDT({
    sm <- usage_summary(ledger_now())
    show <- data.frame(When = substr(sm$first, 1, 16), What = gsub("_", " ", sm$context_type), Subject = substr(sm$context_label, 1, 70),
                       Requests = sm$calls, `Input tok` = sm$prompt_tokens, `Output tok` = sm$completion_tokens,
                       `Cost (USD)` = sprintf("$%.5f", sm$cost_usd),
                       Flags = paste0(ifelse(sm$unreported > 0, paste0(sm$unreported, " without usage; "), ""),
                                      ifelse(sm$unpriced > 0, paste0(sm$unpriced, " unpriced; "), ""),
                                      ifelse(sm$failed > 0, paste0(sm$failed, " failed"), "")),
                       check.names = FALSE, stringsAsFactors = FALSE)
    # A narrow column on the Settings tab: compact rows, and the table scrolls sideways rather than squashing its columns.
    DT::formatStyle(datatable(show, rownames = FALSE, class = "compact stripe", options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)),
                    c("When", "What", "Requests", "Input tok", "Output tok", "Cost (USD)"), `white-space` = "nowrap") |>   # the subject alone wraps,
      DT::formatStyle("Subject", `min-width` = "240px")                                                          # in lines of a few words
  })
  output$dl_ledger <- downloadHandler(
    filename = function() out_filename("UsageLedger", "csv"),
    content = function(file) { ensure_writable(file); utils::write.csv(ledger_now(), file, row.names = FALSE) })
  output$dl_debate_usage <- downloadHandler(
    filename = function() out_filename("DebateUsage", "csv"),
    content = function(file) { ensure_writable(file); utils::write.csv(usage_to_df(rv$usage_log, cfg$pricing), file, row.names = FALSE) })
  output$cost_summary <- renderUI({
    df <- usage_df()
    if (nrow(df) == 0) return(p(class = "text-muted", "No AI calls for this debate yet."))
    f <- function(x) format(round(sum(x, na.rm = TRUE)), big.mark = ",")
    total <- sum(df$cost, na.rm = TRUE)
    prep <- df$phase %in% "preparation"
    n_unrep <- sum(df$status %in% "no_usage_reported")
    n_unpriced <- sum(!df$priced & !df$status %in% c("app_cache", "failed"), na.rm = TRUE)
    n_failbill <- sum(df$status %in% "failed_billed")
    flag <- function(n, txt) if (n > 0) tags$li(style = "color:#B26A00;", sprintf(txt, n, if (n > 1) "s" else ""))
    tags$div(
      tags$span(style = "font-size:150%; font-weight:600; color:#2C5F8A;", sprintf("$%.4f", total)),
      tags$span(class = "text-muted", style = "margin-left:10px;",
                sprintf("%s AI requests%s  \u2022  %s input tokens (%s cached)  \u2022  %s output tokens (%s reasoning)",
                        nrow(df), if (any(prep)) sprintf(", incl. preparation $%.4f", sum(df$cost[prep], na.rm = TRUE)) else "",
                        f(df$prompt_tokens), f(df$cached_prompt_tokens), f(df$completion_tokens), f(df$reasoning_tokens))),
      if (n_unrep + n_unpriced + n_failbill > 0) tags$ul(class = "small", style = "margin:6px 0 0 0;",
        flag(n_unrep, "%d request%s with no usage reported by the provider: its cost is unknown and NOT in the total."),
        flag(n_unpriced, "%d request%s on a model with no price in config/pricing.json: costed at the default rate."),
        flag(n_failbill, "%d failed request%s that still used (and was billed for) tokens: included in the total."))
    )
  })
  output$cost_table <- renderDT({
    bd <- cost_breakdown(usage_df())
    if (nrow(bd) > 0) bd$cost_usd <- sprintf("$%.5f", bd$cost_usd)
    datatable(bd, rownames = FALSE, options = list(dom = "t", pageLength = 50),
              colnames = c("Call type", "Requests", "From app cache", "Input tok", "of which cached", "Output tok",
                           "of which reasoning", "Usage not reported", "Cost (USD)"))
  })

  # =========================================================================
  # KNOWLEDGE GRAPH
  # =========================================================================
  output$kg_plot <- renderVisNetwork(render_kg_visnetwork(rv$kg))
  output$idea_evolution_table <- renderDT({
    current_round <- if (length(rv$history) == 0) 1L else as.integer(max(vapply(rv$history, function(h) h$round, numeric(1))))
    datatable(idea_evolution_table(rv$kg, current_round), rownames = FALSE, options = list(dom = "tp"))
  })
  output$dl_graphml <- downloadHandler(
    filename = function() out_filename("KnowledgeGraph", "graphml"),
    content = function(file) { ensure_writable(file); export_graphml(rv$kg, file) })
  output$dl_kg_csv <- downloadHandler(
    filename = function() out_filename("KnowledgeGraph", "csv"),
    content = function(file) {
      ensure_writable(file)
      nodes_out <- if (nrow(rv$kg$nodes) > 0) data.frame(record_type = "NODE", id = rv$kg$nodes$id,
        label = rv$kg$nodes$label, type_or_relation = rv$kg$nodes$type, from = NA, to = NA,
        round = rv$kg$nodes$round, stringsAsFactors = FALSE) else NULL
      edges_out <- if (nrow(rv$kg$edges) > 0) data.frame(record_type = "EDGE", id = NA, label = NA,
        type_or_relation = rv$kg$edges$relation, from = rv$kg$edges$from, to = rv$kg$edges$to,
        round = rv$kg$edges$round, stringsAsFactors = FALSE) else NULL
      out <- rbind(nodes_out, edges_out)  # both NULL when the graph is empty
      if (is.null(out)) out <- data.frame(record_type = character(), id = character(),
        label = character(), type_or_relation = character(), from = character(),
        to = character(), round = integer(), stringsAsFactors = FALSE)
      write.csv(out, file, row.names = FALSE)
    })

  # =========================================================================
  # CONSENSUS
  # =========================================================================
  observeEvent(input$run_consensus, {
    cg <- consensus_gate()
    if (!cg$ok) {
      log_event("WARN", paste0("Generate Consensus clicked: ", cg$why))
      showModal(modalDialog(title = NULL, easyClose = TRUE, footer = modalButton("OK"),
                            tags$div(class = "gate-box gate-big", tags$p(tags$b("The consensus is not available yet.")), tags$p(cg$why))))
      announce(paste("The consensus is not available yet.", cg$why))
      return()
    }
    generate_consensus()
  })
  # The synthesis itself: used by Generate Consensus and by the replicate runs (R/replicates.R).
  # TRUE when a consensus was produced.
  generate_consensus <- function() {
    res_ctx <- resolution_context_for(rv$prob, input$topic, input$problem_details, cfg)
    # Compression (R/tme_compress.R): a transcript too long for the consensus has
    # its older turns summarised -- each checked in code, the original kept where
    # a summary would lose anything -- and the verdict may ask for originals.
    cp <- tryCatch(tme_compress_plan(cfg, rv$history), error = function(e) list(needed = FALSE))
    if (isTRUE(cp$needed)) {
      hist <- rv$history
      who <- list(provider = input$meta_provider, key = meta_key(), model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider))
      todo <- Filter(function(i) is.null(hist[[i]]$summary_ok), cp$turns)      # a later consensus does not summarise again
      if (length(todo)) withProgress(message = "Summarising earlier turns for the consensus...", value = 0, {
        for (i in todo) {
          s <- tryCatch(tme_summarise_turn(cfg, hist[[i]], who), error = function(e) list(ok = FALSE, problems = conditionMessage(e), usage = list()))
          for (u in s$usage) log_usage("compression", u$provider %||% input$meta_provider, u$model, u$usage, u$cached,
                                       agent = hist[[i]]$agent, round = hist[[i]]$round)
          hist[[i]]$summary_ok <- isTRUE(s$ok); hist[[i]]$summary_text <- s$text %||% ""; hist[[i]]$summary <- s$summary
          if (!isTRUE(s$ok)) log_event("INFO", paste0("Compression: round ", hist[[i]]$round, " ", hist[[i]]$agent,
                                                      " kept in full (", paste(s$problems, collapse = "; "), ")."))
          incProgress(1 / length(todo))
        }
      })
      rv$history <- hist
      n_ok <- sum(vapply(hist[cp$turns], function(h) isTRUE(h$summary_ok), NA))
      log_event("INFO", sprintf("Compression: the transcript (about %s tokens) is over the consensus's %s; %d of %d earlier turns are given as checked summaries, the rest in full.",
                                tme_fmt_tokens(cp$tokens), tme_fmt_tokens(cp$budget), n_ok, length(cp$turns)))
    }
    con_tx <- if (isTRUE(cp$needed)) tme_consensus_transcript(rv$history) else export_txt(rv$history)
    con_k <- tme_compress_settings(cfg)$max_originals
    con_note <- if (isTRUE(cp$needed)) tme_originals_note(rv$history, con_k) else ""
    withProgress(message = "Synthesizing consensus...", value = 0.5, {
      res <- consensus_engine(cfg, input$topic, con_tx, input$meta_provider, meta_key(),
                              objective = input$objective %||% "",   # what the debate was for: what the verdict puts first
                              use_cache = input$use_cache,
                              fallbacks = meta_fallbacks(input$meta_provider),
                              model = meta_model(),
                              critical_rules = if (!identical(input$apply_rules_consensus, FALSE)) input$critical_rules else NULL,
                              synthesiser = identical(rv$plan$panel %||% "", "five_role"),
                              # Lets the verdict detect and PRODUCE a concrete deliverable
                              # when the user asked for one (shown in its own box + the PDF).
                              problem_details = input$problem_details,
                              # The transcript alone hides the argument structure the
                              # moderator already extracted; hand the graph over as a
                              # claim ledger so the verdict can cite what survived.
                              extra_context = paste(Filter(nzchar, c(
                                narrative_fragment() %||% "",
                                kg_structure_text(rv$kg))), collapse = "\n\n"),
                              # Claim adjudication (CAE step 4): finished statuses are binding.
                              cae = if (cae_for_synthesis(rv$cae)) rv$cae else NULL,
                              # The Problem tab's criteria and required outputs (phase 3), if this debate came from there.
                              resolution = res_ctx, originals_note = con_note)
      # Originals on demand: the verdict named summarised turns it needs in full.
      want <- if (isTRUE(res$ok) && nzchar(con_note)) intersect(as.character(unlist(res$data$need_originals %||% list())),
                                                                vapply(seq_along(rv$history), function(i) if (isTRUE(rv$history[[i]]$summary_ok)) tme_turn_id(i) else "", "")) else character(0)
      if (length(want)) {
        want <- utils::head(want, con_k)
        log_usage("consensus", res$provider %||% input$meta_provider, res$model, res$usage, res$cached)
        log_event("INFO", paste0("Consensus asked for ", paste(want, collapse = ", "), " in full -- sent again with them."))
        res2 <- consensus_engine(cfg, input$topic, tme_consensus_transcript(rv$history, originals = want), input$meta_provider, meta_key(),
                                 objective = input$objective %||% "", use_cache = input$use_cache, fallbacks = meta_fallbacks(input$meta_provider),
                                 model = meta_model(),
                                 critical_rules = if (!identical(input$apply_rules_consensus, FALSE)) input$critical_rules else NULL,
                                 synthesiser = identical(rv$plan$panel %||% "", "five_role"), problem_details = input$problem_details,
                                 extra_context = paste(Filter(nzchar, c(narrative_fragment() %||% "", kg_structure_text(rv$kg))), collapse = "\n\n"),
                                 cae = if (cae_for_synthesis(rv$cae)) rv$cae else NULL, resolution = res_ctx, originals_note = "")
        if (isTRUE(res2$ok)) res <- res2
        else { log_usage("consensus", res2$provider %||% input$meta_provider, res2$model, res2$usage, res2$cached)
               log_event("WARN", "The second consensus (with the originals) failed; the first is kept.") }
      }
    })
    if (isTRUE(res$ok)) res$data$need_originals <- NULL
    qnote <- if (exists("tme_quality_note", mode = "function")) tme_quality_note(res$quality, "The consensus") else ""
    if (nzchar(qnote)) log_event("WARN", qnote)
    if (!isTRUE(res$ok)) {
      log_event("ERROR", paste("Consensus failed:", res$error))
      showNotification(paste("Consensus failed:", res$error), type = "error")
      announce("Consensus failed.")
    } else {
      announce("Consensus ready.")
      con <- res$data
      if (cae_for_synthesis(rv$cae)) {
        con$claim_audit <- cae_synthesis_audit(rv$cae, con)
        if (length(con$claim_audit$premature)) {
          msg <- paste0("The consensus presents as established claim(s) not adjudicated Supported: ",
                        paste(con$claim_audit$premature, collapse = ", "), ".")
          log_event("WARN", msg); showNotification(msg, type = "warning", duration = 10)
        }
      }
      # How far the question was resolved, checked against the Problem tab (R/resolution_check.R).
      con$resolution_audit <- resolution_audit(con, res_ctx, con$claim_audit)
      rw <- resolution_warnings(con$resolution_audit)
      log_event(if (length(rw)) "WARN" else "INFO", paste0("Resolution: ", con$resolution_audit$label, ".", if (length(rw)) paste0(" ", paste(rw, collapse = " ")) else ""))
      if (length(rw)) showNotification(paste0("Resolution check: ", length(rw), " point(s) to review on the Consensus tab."), type = "warning", duration = 10)
      rv$consensus <- con
    }
    if (isTRUE(res$ok) && !is.null(res$provider) && !identical(res$provider, input$meta_provider))
      log_event("WARN", paste0("Consensus failed over from '", input$meta_provider, "' to '",
                               res$provider, "'.", failover_reason(res)))
    cnote <- if (length(res$recovery$kind) && exists("tme_recovery_note", mode = "function")) tme_recovery_note(res$recovery) else ""
    if (nzchar(cnote)) log_event(attr(cnote, "level") %||% "INFO", paste0("Consensus: ", cnote))
    log_usage("consensus", res$provider %||% input$meta_provider, res$model, res$usage, res$cached)
    isTRUE(res$ok)
  }

  # ---- Replicates (R/replicates.R) -------------------------------------------------
  # The same debate run again by the app's own loop (start_run) and synthesis
  # (generate_consensus), so every repeat follows exactly the same procedure. The
  # original run's state -- and any work done on it -- is put aside first and put
  # back afterwards; the repeats are kept in rv$replicates and saved with the debate.
  repl <- reactiveValues(active = FALSE, target = 0L, runs = list(), base = NULL, cancel = FALSE, phase = "", stage = "", settings = NULL, usage = list())
  rep_env <- new.env()   # the overall progress bar in the corner (a shiny::Progress, not reactive)
  # How far the whole set has got: finished repeats plus the share of the current one
  # (its turns, then its synthesis). Reactive: it follows the turns as they arrive.
  rep_fraction <- function() {
    reps <- max(1L, repl$target - 1L); done <- max(0L, length(repl$runs) - 1L)
    expected <- max(1, length(rv$agents) * suppressWarnings(as.numeric(input$n_rounds %||% 1)), na.rm = TRUE)
    turns <- if (identical(repl$stage, "deliberating")) min(length(rv$history), expected) else if (identical(repl$stage, "starting")) 0 else expected
    f <- switch(repl$stage, deliberating = 0.9 * turns / expected, synthesising = 0.95, comparing = 1, 0)
    overall <- if (identical(repl$stage, "comparing")) 0.99 else min(0.99, (done + f) / reps)
    label <- if (identical(repl$stage, "comparing")) "comparing the runs"
             else sprintf("repeat %d of %d -- %s", min(done + 1L, reps), reps,
                          switch(repl$stage, synthesising = "writing its synthesis", starting = "starting",
                                 sprintf("turn %d of %d under way", as.integer(min(turns + 1, expected)), as.integer(expected))))
    list(overall = overall, label = label)
  }
  rep_take_state <- function() isolate(setNames(lapply(REP_STATE_FIELDS, function(k) rv[[k]]), REP_STATE_FIELDS))
  rep_put_state <- function(s) for (k in names(s)) rv[[k]] <- s[[k]]
  rep_record_now <- function(label) isolate(rep_run_record(label, rv$history, rv$consensus, rv$usage_log, rv$debate_id, rv$agents))
  rep_settings_now <- function() isolate(list(mode = input$mode %||% "", rounds = input$n_rounds, moderator = input$moderator %||% "",
    objective = input$objective %||% "", meta = paste0(input$meta_provider %||% "", " / ", meta_model() %||% "default"),
    seats = vapply(rv$agents, function(a) paste0(a$name %||% "?", "@", a$provider %||% "?"), "")))
  rep_busy_job <- function() { k <- Filter(job_running, c("cae", "rca", "hyp", "opt", "inv", "prob", "tf")); if (length(k)) k[1] else "" }
  observeEvent(input$run_replicates, {
    if (isTRUE(repl$active)) return(showNotification("Replicates are already running.", type = "warning"))
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, before running replicates."))
    if (is.null(rv$consensus) || !length(rv$history))
      return(step_block("The repeats are compared with this debate's consensus: run the deliberation and generate the consensus first.",
                        c(DELIB_STEPS, "Consensus tab: Generate Consensus.")))
    if (nzchar(rep_busy_job())) return(step_block("A background job is running for this debate. Wait for it to finish, or stop it, before running replicates."))
    # The repeats must be the same debate: the topic box and the number of rounds as this run had them.
    wt <- trimws(rv$work_topic %||% "")
    if (nzchar(wt) && !identical(trimws(input$topic %||% ""), wt))
      return(step_block(paste0("The topic box no longer matches this debate's topic (\"", wt, "\"). Put it back before running replicates, so that the repeats are the same debate.")))
    ran <- max(vapply(rv$history, function(h) suppressWarnings(as.numeric(h$round %||% 0)), 0), na.rm = TRUE)
    want <- suppressWarnings(as.numeric(input$n_rounds %||% NA))
    if (!isTRUE(input$auto_stop) && is.finite(ran) && !is.na(want) && want != ran)
      return(step_block(sprintf("This debate ran %d round%s, but the Rounds setting is now %d. Set it back to %d before running replicates, so that the repeats are the same debate.",
                                as.integer(ran), if (ran == 1) "" else "s", as.integer(want), as.integer(ran))))
    n <- suppressWarnings(as.integer(input$rep_n)); if (!length(n) || is.na(n) || n < 1) n <- 1L; n <- min(n, REP_MAX_EXTRA)
    repl$base <- rep_take_state(); repl$usage <- list()
    repl$runs <- list(rep_record_now("Run 1 (original)"))
    repl$target <- n + 1L; repl$cancel <- FALSE; repl$settings <- rep_settings_now(); repl$active <- TRUE
    rep_env$prog <- shiny::Progress$new(session, min = 0, max = 1); rep_env$prog$set(message = "Replicates", detail = "starting", value = 0)
    log_event("INFO", sprintf("Replicates: %d more run%s of this debate started.", n, if (n == 1) "" else "s"))
    # Launched a moment later, not here: the first turn is a model call that can take a minute,
    # and run inside this click the page could not show the progress bar until it returned --
    # it looked frozen (the user, 1 Jan 2027). Returning first lets the page draw the bar.
    repl$stage <- "starting"
    later::later(function() if (!session_closed()) shiny::withReactiveDomain(session, isolate(rep_launch_next())), delay = 0.3)
  })
  # Started by a later::later callback after each repeat, where there is NO reactive
  # context: every read of a reactive value must be isolated, or Shiny stops the app
  # ("Can't access reactive value 'running' outside of reactive consumer" -- found by
  # the user, 31 Dec 2026; testServer runs callbacks in a reactive context, so the tests
  # did not see it). The whole body is therefore inside isolate().
  rep_launch_next <- function() isolate({
    if (isTRUE(repl$cancel)) return(rep_finish("stopped"))
    k <- length(repl$runs) + 1L
    repl$phase <- sprintf("run %d of %d: deliberating", k, repl$target); repl$stage <- "deliberating"
    start_run(sprintf("Replicate %d of %d", k, repl$target))
    if (!isTRUE(rv$running)) rep_finish("the run could not start; see the Run log")
  })
  # A run has ended: synthesise it, keep it, and start the next or compare.
  observeEvent(rv$running, {
    if (!isTRUE(repl$active) || isTRUE(rv$running)) return()
    k <- length(repl$runs) + 1L
    if (isTRUE(rv$stop_requested) || isTRUE(repl$cancel)) return(rep_finish("stopped"))
    if (!length(rv$history)) return(rep_finish(sprintf("run %d produced no turns", k)))
    repl$phase <- sprintf("run %d of %d: synthesising", k, repl$target); repl$stage <- "synthesising"
    ok <- tryCatch(generate_consensus(), error = function(e) { log_event("ERROR", paste("Replicate synthesis:", conditionMessage(e))); FALSE })
    if (!isTRUE(ok) || is.null(rv$consensus)) return(rep_finish(sprintf("the synthesis of run %d failed", k)))
    repl$usage <- c(repl$usage, Filter(function(r) identical(r$debate_id, rv$debate_id), rv$usage_log))
    repl$runs <- c(repl$runs, list(rep_record_now(sprintf("Run %d", k))))
    if (length(repl$runs) < repl$target && !isTRUE(repl$cancel))
      later::later(function() if (!session_closed()) shiny::withReactiveDomain(session, isolate(rep_launch_next())), delay = 0)   # nothing more once the browser has gone
    else rep_finish()
  }, ignoreInit = TRUE)
  # Compare the runs (two or more), put the original run back, keep the repeats' costs on the meter.
  rep_finish <- function(aborted = "") {
    isolate({
      base <- repl$base; cur <- rv$debate_id
      if (!is.null(base) && !identical(cur, base$debate_id) && !any(vapply(repl$usage, function(r) identical(r$debate_id, cur), NA)))
        repl$usage <- c(repl$usage, Filter(function(r) identical(r$debate_id, cur), rv$usage_log))   # a stopped run's calls cost too
      runs <- repl$runs; rep <- NULL; al <- NULL
      if (length(runs) >= 2) {
        repl$stage <- "comparing"
        items <- rep_items(runs)
        al <- withProgress(message = "Comparing the runs...", value = 0.5,
                           rep_align(cfg, items, input$meta_provider, meta_key(), model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider)))
        if (!isTRUE(al$ok)) log_event("WARN", paste0("Replicates: the grouping call failed (", al$error %||% "?", "); items were grouped by shared words."))
        themes <- rep_validate_themes(if (isTRUE(al$ok)) al$themes else rep_group_lexical(items), items)
        rep <- list(runs = runs, agreement = replicate_agreement(runs, themes, method = if (isTRUE(al$ok)) "model" else "words"),
                    settings = repl$settings, at = Sys.time(), aborted = aborted)
      }
      if (!is.null(base)) rep_put_state(base)
      if (length(repl$usage)) rv$usage_log <- c(rv$usage_log, repl$usage)   # each under its own debate id
      if (!is.null(al$usage)) log_usage("replicate comparison", al$provider %||% input$meta_provider, al$model, al$usage, FALSE)
      if (!is.null(rep)) rv$replicates <- rep
      n_done <- length(runs)
      repl$active <- FALSE; repl$base <- NULL; repl$runs <- list(); repl$usage <- list(); repl$phase <- ""; repl$cancel <- FALSE; repl$stage <- ""
      if (!is.null(rep_env$prog)) { try(rep_env$prog$close(), silent = TRUE); rep_env$prog <- NULL }
      msg <- if (!is.null(rep)) sprintf("Replicates %s: %d runs compared.", if (nzchar(aborted)) paste0("stopped (", aborted, ")") else "done", n_done)
             else sprintf("Replicates stopped (%s) before a repeat was finished; this debate is unchanged.", if (nzchar(aborted)) aborted else "no runs")
      log_event(if (nzchar(aborted)) "WARN" else "INFO", msg)
      showNotification(msg, type = if (nzchar(aborted)) "warning" else "message", duration = 10)
      announce(msg)
    })
    go_tab("Consensus"); nav_select("consensus_pages", "Replicates")
  }
  observeEvent(input$stop_replicates, {
    if (!isTRUE(repl$active)) return(showNotification("No replicates are running.", type = "message"))
    repl$cancel <- TRUE
    if (isTRUE(rv$running)) stop_click()
  })
  observe({
    session$sendCustomMessage("set_disabled", list(ids = list("run_replicates"), disabled = isTRUE(repl$active) || isTRUE(rv$running)))
    session$sendCustomMessage("set_disabled", list(ids = list("stop_replicates"), disabled = !isTRUE(repl$active)))
  })
  output$rep_estimate <- renderUI({
    if (!length(rv$history) || is.null(rv$consensus)) return(p(class = "text-muted small", style = "margin-top:30px;", "Run the deliberation and generate its consensus first."))
    n <- suppressWarnings(as.integer(input$rep_n)); if (!length(n) || is.na(n) || n < 1) n <- 1L; n <- min(n, REP_MAX_EXTRA)
    cost <- rep_debate_cost(rv$usage_log, rv$debate_id); secs <- rep_debate_seconds(rv$usage_log, rv$debate_id)
    p(class = "small", style = "margin-top:30px;",
      if (cost > 0) sprintf("Each repeat costs about $%.3f, like this debate: %d more about $%.2f", cost, n, cost * n) else "This debate's cost is not on record; each repeat costs what the debate cost",
      if (!is.na(secs)) sprintf(", and takes about %s each.", if (secs < 90) paste0(round(secs), " seconds") else paste0(round(secs / 60, 1), " minutes")) else ".",
      " The app stays busy while they run.")
  })
  observe({
    if (!isTRUE(repl$active) || is.null(rep_env$prog)) return()
    p <- rep_fraction(); try(rep_env$prog$set(value = p$overall, message = "Replicates", detail = p$label), silent = TRUE)
  })
  output$rep_progress <- renderUI({
    if (!isTRUE(repl$active)) return(NULL)
    p <- rep_fraction(); pct <- round(100 * p$overall)
    tags$div(class = "gate-box gate-run",
      tags$div(style = "margin-bottom:6px;", icon("spinner"), " Replicates: ", p$label,
               if (isTRUE(rv$running) && length(rv$current_speaker)) paste0(" (", rv$current_speaker, ")") else "", "."),
      tags$div(class = "progress", style = "height:18px;",
        tags$div(class = "progress-bar progress-bar-striped progress-bar-animated", role = "progressbar",
                 style = sprintf("width:%d%%;", pct), `aria-valuenow` = pct, `aria-valuemin` = 0, `aria-valuemax` = 100, paste0(pct, "%"))),
      tags$div(class = "small text-muted", style = "margin-top:4px;", "The bar moves each time a reply arrives; a single turn can take a minute or more. The debate on screen changes while a repeat runs and returns at the end."))
  })
  output$rep_view <- renderUI({
    if (is.null(rv$replicates)) return(p(class = "text-muted", style = "margin-top:10px;", "No replicates yet."))
    HTML(replicate_html(rv$replicates))
  })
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

  # ---- Claim Adjudication Engine: Consensus > Claims ------------------------------
  # Adjudicates the CURRENT debate (run here, or loaded from Sessions). The judge
  # must not have sat on the panel: its choices leave panel providers out, and
  # failovers are filtered the same way, so a failed judge call can never hand
  # the verdict back to a debater.
  # (CAE_STATUS_COLOURS: R/argument_map.R, shared with the argument map)
  SOURCE_BADGE <- list(FOUND = c("Found", "#2E7D32"), MISMATCH = c("Mismatch", "#C62828"), POSSIBLE_MATCH = c("Check this", "#B26A00"),
                       NOT_FOUND = c("Not in databases", "#C62828"), NOT_CHECKABLE = c("Not checkable", "#5F6B76"),
                       NOT_VERIFIED = c("Not verified", "#5F6B76"), VERIFIED = c("Verified", "#2E7D32"))
  source_badge <- function(st) {
    b <- SOURCE_BADGE[[st %||% "NOT_VERIFIED"]] %||% c(tolower(st), "#5F6B76")
    tags$span(b[1], style = paste0("font-size:0.8em;padding:0 6px;border-radius:5px;background:", b[2], "1A;color:", b[2], ";"))
  }
  finding_badge <- function(fc) {
    lab <- switch(fc, SUPPORTED_BY_ABSTRACT = "Abstract supports", CONTRADICTED_BY_ABSTRACT = "Abstract contradicts",
                  NOT_ADDRESSED = "Abstract silent", CANNOT_TELL = "Abstract: can't tell", NO_ABSTRACT = "No abstract", fc)
    col <- switch(fc, SUPPORTED_BY_ABSTRACT = "#2E7D32", CONTRADICTED_BY_ABSTRACT = "#C62828", "#5F6B76")
    tags$span(lab, style = paste0("font-size:0.8em;padding:0 6px;border-radius:5px;border:1px solid ", col, ";color:", col, ";"))
  }
  # arXiv lookups on or off for this app (source_arxiv_on() reads it; the
  # background jobs get it with their environment).
  observeEvent(input$src_arxiv, Sys.setenv(DELIB_ARXIV = if (isTRUE(input$src_arxiv)) "1" else "0"))
  output$source_key_status <- renderUI({
    k <- source_keys(file.path(APP_DIR, ".secrets", "keys.txt"))
    p(class = "small", "OpenAlex key: ", if (nzchar(k$openalex)) "present" else "not set (optional; free at openalex.org, needed since Feb 2026)",
      br(), "Semantic Scholar key: ", if (nzchar(k$semantic_scholar)) "present" else "not set (optional; works without one, more slowly)")
  })
  cae_badge <- function(status, overridden = FALSE, narrowed = FALSE) {
    proc <- status %in% CAE_PROCEDURAL_STATUSES
    lab <- if (proc) "Not adjudicated" else tools::toTitleCase(tolower(status))
    tagList(tags$span(lab, title = status, style = paste0(
      "display:inline-block;padding:1px 8px;border-radius:6px;font-size:0.8em;white-space:nowrap;",
      if (proc) "border:1px dashed #8a949c;color:#5F6B76;" else
        paste0("background:", CAE_STATUS_COLOURS[[status]], "1A;color:", CAE_STATUS_COLOURS[[status]], ";"))),
      if (isTRUE(narrowed)) tags$span(" narrowed", title = "The proponent narrowed this claim; the verdict is on the narrowed wording",
                                      style = "font-size:0.75em;color:#1565C0;"),
      if (isTRUE(overridden)) tags$span(" manual", style = "font-size:0.75em;color:#B26A00;"))
  }
  cae_panel <- reactive(cae_panel_providers(rv$history, rv$agents))
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    # Perplexity may judge (the default judge: the user's choice, 2026-12-23).
    ch <- ch[ch %in% keyed & !(ch %in% c("local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_panel())]
    use <- if (length(indep)) indep else ch
    cur <- isolate(input$cae_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else cae_default_judge(use)
    updateSelectInput(session, "cae_provider", choices = use, selected = sel)
  })
  cae_model <- model_picker("cae_provider", "cae_model")
  output$cae_estimate <- renderUI({
    if (!length(rv$history))
      return(p(class = "text-muted small", "No debate yet: run one, or load a saved debate, then adjudicate it here."))
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) return(p(class = "text-danger small", "No judge available: add a key for a provider that is not on the panel (Settings)."))
    e <- cae_estimate(rv$history, cfg, prov, cae_model(), input$cae_level %||% "standard")
    unjudged <- cae_present(rv$cae) && is.null(rv$cae$completed_at) && length(rv$cae$claims) > 0
    tagList(
      if (unjudged) div(class = "small", style = "margin-bottom:4px;",
        "This debate's claims were recorded during the run, but the judge has not ruled yet (the run was stopped early). ",
        actionButton("cae_finish_btn", "Run the judge", class = "btn-sm btn-outline-primary")),
      p(class = "small", sprintf("About %d AI calls on %s, roughly $%.2f-$%.2f.", e$calls, e$model, e$low, e$high),
        if (prov %in% cae_panel()) span(class = "text-danger", " This provider sat on the panel -- its verdicts would not be independent."),
        if (cae_present(rv$cae)) span(class = "text-muted", if (isTRUE(rv$cae$live))
          " 'Adjudicate this debate' re-reads the transcript from scratch and replaces the record made during the run, including its assignments and any overrides." else
          " Running again replaces the current adjudication, including any overrides.")))
  })
  observeEvent(input$cae_run, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    if (!length(rv$history)) { return(step_block("There is no debate to adjudicate yet.", DELIB_STEPS)) }
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a judge provider that has a key.", type = "warning"); return() }
    panel <- cae_panel()
    fb <- Filter(function(f) !(f$provider %in% panel), meta_fallbacks(prov))
    state <- list(topic = input$topic, problem_details = input$problem_details, history = rv$history,
                  agents = rv$agents, kg = rv$kg)
    log_event("INFO", paste0("Claim adjudication started: judge ", prov, " / ", cae_model() %||% meta_default_model(cfg, prov),
                             ", level ", input$cae_level, "."))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    args <- list(state = state, cfg = cfg, provider = prov, api_key = sec$api_key, model = cae_model(),
                 level = input$cae_level %||% "standard", fallbacks = sec$fallbacks, language = input$language %||% "",
                 check_sources = !identical(input$cae_check_sources, FALSE),
                 strict_sources = !identical(input$cae_strict_sources, FALSE),
                 crossref_email = input$cae_crossref_email %||% "")
    token <- rv$debate_token
    job_start("cae", "cae_job_adjudicate", args, sec$secrets, label = "Claim adjudication",
              on_done = function(js) cae_apply_adjudication(js, token))
  })
  # Apply a finished adjudication. Guarded: nothing here may disconnect the
  # session (review, 2026-12-13); a result for an older debate is discarded.
  cae_apply_adjudication <- function(js, token) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Claim adjudication result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    cae <- if (identical(js$state, "done")) js$result else
      list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list(), notes = character(0))
    if (!isTRUE(cae$ok)) log_event("ERROR", paste0("Claim adjudication failed: ", cae$error))
    record_job_usage("cae", cae$usage)
    for (n in cae$notes) log_event("WARN", paste0("Claim adjudication: ", n))
    if (!isTRUE(cae$ok)) {
      showNotification(paste0("Adjudication failed: ", cae$error), type = "error", duration = 10); return()
    }
    had_audit <- length(rv$cae$method_audits %||% list()) > 0
    rv$cae <- cae
    # The Root Cause tab's effects linked claims by id; the new register numbers
    # them afresh, so link them again by their text.
    if (rca_present(rv$rca) && length(rv$rca$effects)) {
      r <- rca_relink_claims(rv$rca, cae); n <- attr(r, "relinked"); attr(r, "relinked") <- NULL
      rv$rca <- r
      if (isTRUE(n[["lost"]] > 0)) log_event("WARN", sprintf("Root cause: %d of the effects' claim links were not found in the new adjudication and were dropped.", n[["lost"]]))
    }
    if (hyp_present(rv$hyp) && length(rv$hyp$evidence)) {   # the register's claim evidence follows the new statuses (plan step 2.3)
      h <- hyp_relink_claims(rv$hyp, cae); k <- attr(h, "relinked"); attr(h, "relinked") <- NULL
      rv$hyp <- h; if (exists("hyp_bump", mode = "function")) hyp_bump()
      if (isTRUE(k[["lost"]] > 0)) log_event("WARN", sprintf("Hypotheses: %d evidence item(s) came from claims no longer in the register and no longer count as reliable.", k[["lost"]]))
    }
    if (length(rv$mth_attachments)) {   # source ids were reassigned: match the attached texts again
      rv$mth_attachments <- lapply(rv$mth_attachments, function(a) { a$evidence_id <- method_match_attachment(cae, a$text); a })
    }
    if (had_audit) showNotification("The methodology audit belonged to the previous adjudication; run it again if needed.",
                                    type = "message", duration = 8)
    m <- cae$metrics
    showNotification(sprintf("Adjudicated: %d claims registered, %d in scope.%s", m$claims_registered, m$claims_in_scope,
                             if (length(cae$notes)) " Some steps had problems -- see Notes." else ""),
                     type = "message", duration = 8)
  }
  output$cae_summary <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae)) return(NULL)
    m <- cae_metrics(cae, if (!is.null(rv$consensus$claim_audit) && !cae_audit_stale(cae, rv$consensus$claim_audit)) rv$consensus$claim_audit)
    inscope <- cae_in_scope(cae)
    st <- vapply(inscope, function(c) c$resolution_status, "")
    box <- function(label, n, col) div(style = "background:#f5f6f7;border-radius:8px;padding:6px 10px;",
                                       div(class = "small text-muted", label),
                                       div(style = paste0("font-size:1.4em;font-weight:500;color:", col, ";"), n))
    pc <- function(x) if (is.na(x)) "n/a" else paste0(x, "%")
    tagList(
      layout_columns(col_widths = rep(2, 6),
        box("Supported", sum(st == "SUPPORTED"), CAE_STATUS_COLOURS[["SUPPORTED"]]),
        box("Contradicted", sum(st == "CONTRADICTED"), CAE_STATUS_COLOURS[["CONTRADICTED"]]),
        box("Contested", sum(st == "CONTESTED"), CAE_STATUS_COLOURS[["CONTESTED"]]),
        box("Unresolved", sum(st == "UNRESOLVED"), "#333"),
        # Narrowed claims also carry their own verdict, so this box overlaps the others.
        box("Narrowed / withdrawn", sum(st %in% c("MODIFIED", "WITHDRAWN", "SUPERSEDED") |
                                        vapply(inscope, function(c) !identical(c$current_text, c$claim_text), logical(1))),
            CAE_STATUS_COLOURS[["MODIFIED"]]),
        box("Not adjudicated", sum(st %in% CAE_PROCEDURAL_STATUSES), "#5F6B76")),
      p(class = "small", style = "margin-top:6px;",
        sprintf("Adjudication coverage %s · counterargument coverage %s · evidence traceability %s · falsifiability %s · cited sources found in a database %s",
                pc(m$adjudication_coverage), pc(m$counterargument_coverage), pc(m$evidence_traceability),
                pc(m$falsifiability_coverage), pc(m$sources_verified)),
        if (!is.null(m$sources) && m$sources$total > 0) tagList(br(), {
          ss <- m$sources; b <- ss$by_status
          if (!isTRUE(ss$checked)) span(class = "text-muted", sprintf("%d sources, not checked against databases.", ss$total))
          else span(sprintf("Sources: %d found · %d not found · %d mismatch · %d to check · %d not checkable · abstracts support %d, contradict %d, silent %d, none %d",
                            b[["FOUND"]], b[["NOT_FOUND"]], b[["MISMATCH"]], b[["POSSIBLE_MATCH"]], b[["NOT_CHECKABLE"]],
                            ss$abstract_supports, ss$abstract_contradicts, ss$abstract_silent, ss$no_abstract))
        }),
        br(), span(class = "text-muted", sprintf(
          "%d claims registered, %d in scope (%s level), %d challenges, %d claimant answers, %d sources, %d falsification conditions. Judge: %s / %s.%s",
          m$claims_registered, m$claims_in_scope, cae$level, m$challenges, m$responses, m$evidence, m$falsification,
          cae$judge$provider %||% "?", cae$judge$model %||% "?",
          if (m$overrides) sprintf(" %d status(es) overridden by hand.", m$overrides) else ""))),
      if (length(cae$notes)) tags$details(tags$summary(class = "small text-warning", sprintf("Notes (%d)", length(cae$notes))),
                                          tags$ul(class = "small", lapply(cae$notes, tags$li))))
  })
  cae_view <- reactive({
    cae <- rv$cae
    if (!cae_present(cae)) return(claims_table(NULL))
    tb <- claims_table(cae)
    f <- input$cae_filter %||% "all"
    scope <- names(cae_in_scope(cae))
    keep <- switch(f, all = rep(TRUE, nrow(tb)), scope = tb$id %in% scope,
                   changed = tb$status %in% c("MODIFIED", "WITHDRAWN", "SUPERSEDED") | tb$narrowed,
                   procedural = tb$status %in% CAE_PROCEDURAL_STATUSES & tb$id %in% scope,
                   tb$status == f)
    tb[keep, , drop = FALSE]
  })
  output$cae_table <- DT::renderDT({
    tb <- cae_view()
    if (!nrow(tb)) return(DT::datatable(data.frame(Message = if (cae_present(rv$cae)) "No claims match this filter." else
      "Not adjudicated yet."), rownames = FALSE, options = list(dom = "t")))
    show <- data.frame(ID = tb$id, Claim = htmltools::htmlEscape(tb$claim), Type = tolower(tb$type),
                       Criticality = tolower(tb$criticality), Proposer = htmltools::htmlEscape(tb$proposer),
                       Rd = tb$round,
                       Status = vapply(seq_len(nrow(tb)), function(i) as.character(cae_badge(tb$status[i], tb$overridden[i], tb$narrowed[i])), ""),
                       Challenges = tb$challenges, Answers = tb$responses,
                       Sources = ifelse(tb$sources_checked, sprintf("%d (%d found)", tb$evidence, tb$sources_found), as.character(tb$evidence)),
                       Gates = tb$gates,
                       stringsAsFactors = FALSE)
    DT::datatable(show, rownames = FALSE, escape = FALSE, selection = "single",
                  options = list(pageLength = 10, dom = "tip", autoWidth = FALSE,
                                 columnDefs = list(list(width = "40%", targets = 1))))
  })
  cae_selected <- reactive({
    i <- input$cae_table_rows_selected
    tb <- cae_view()
    if (length(i) != 1 || i > nrow(tb) || !cae_present(rv$cae)) return(NULL)
    tb$id[i]
  })
  output$cae_detail <- renderUI({
    id <- cae_selected()
    if (is.null(id)) return(if (cae_present(rv$cae)) p(class = "text-muted small", "Select a claim to see its record.") else NULL)
    cae <- rv$cae; c <- cae$claims[[id]]
    adj <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
    sec <- function(title, ...) div(style = "margin-top:8px;", div(class = "small text-muted", title), ...)
    hist <- Filter(function(h) identical(h$claim_id, id), cae$status_history)
    sc <- c$scope
    card(card_body(
      div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap;",
          tags$code(id), cae_badge(c$resolution_status, c$overridden, !identical(c$current_text, c$claim_text)),
          span(class = "small text-muted", sprintf("%s · %s · proposed by %s in round %d", tolower(c$criticality),
                                                   tolower(c$claim_type), c$proposer_agent, c$round_created)),
          div(style = "margin-left:auto;", actionButton("cae_override_btn", "Override status", icon = icon("pen"),
                                                        class = "btn-sm btn-outline-secondary"))),
      p(style = "margin:6px 0 0;", c$current_text),
      if (!identical(c$current_text, c$claim_text)) p(class = "small text-muted", "Originally: ", c$claim_text),
      p(class = "small text-muted", sprintf("Scope: %s%s%s", if (nzchar(sc$population)) sc$population else "population unstated",
                                            if (nzchar(sc$context)) paste0("; ", sc$context) else "",
                                            if (length(sc$conditions)) paste0("; ", paste(sc$conditions, collapse = "; ")) else "")),
      if (length(c$also_asserted_by)) p(class = "small text-muted", "Also asserted by: ",
        paste(vapply(c$also_asserted_by, function(p) sprintf("%s (round %d)", p$agent, p$round), ""), collapse = ", ")),
      layout_columns(col_widths = c(6, 6),
        div(
          sec("Status history", tags$ol(class = "small", style = "padding-left:1.2em;margin:0;", lapply(hist, function(h)
            tags$li(sprintf("%s%s -- %s", if (is.na(h$round)) "" else paste0("R", h$round, " "), h$new_status, h$reason),
                    if (isTRUE(h$override)) span(style = "color:#B26A00;", sprintf(" (override by %s)", h$operator %||% "?")))))),
          sec("Challenges and answers", if (!length(c$challenge_ids)) p(class = "small", "None on record.") else
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(c$challenge_ids, function(h) {
              ch <- cae$challenges[[h]]
              ans <- Filter(function(r) identical(r$challenge_id, h), cae$responses[c$response_ids])
              tags$li(tags$b(h), sprintf(" %s, %s, round %d%s: ", tolower(ch$challenge_type), ch$challenger_agent, ch$round_created,
                                         if (!is.null(ch$quality_grade)) sprintf(", grade %d/4", ch$quality_grade) else ""),
                      ch$challenge_text,
                      if (length(ans)) tags$ul(lapply(ans, function(r) tags$li(sprintf("%s %s: ", r$responding_agent, tolower(r$response_type)),
                        r$response_text, if (!is.null(r$adequate)) span(class = if (isTRUE(r$adequate)) "text-success" else "text-danger",
                                                                         if (isTRUE(r$adequate)) " (adequate)" else " (not adequate)")))) else
                        if (!identical(ch$source, "adjudicator")) div(class = "text-danger", "No answer from the claimant."))
            }))),
          if (length(adj$gates$failed_gates)) sec("Acceptance gates not met",
            p(class = "small", paste(gsub("_", " ", adj$gates$failed_gates), collapse = "; ")))),
        div(
          sec("Evidence", if (!length(c(c$supporting_evidence_ids, c$opposing_evidence_ids))) p(class = "small", "No source cited.") else
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(c(c$supporting_evidence_ids, c$opposing_evidence_ids), function(e) {
              ev <- cae$evidence[[e]]
              mr <- ev$matched_record
              tags$li(tags$b(e), if (e %in% c$supporting_evidence_ids) " supports: " else " opposes: ", ev$source_title,
                      sprintf(" (%s) ", tolower(gsub("_", " ", ev$source_type))), source_badge(ev$verification_status),
                      if (!is.null(ev$finding_check)) tagList(" ", finding_badge(ev$finding_check)),
                      if (!is.null(mr)) div(class = "text-muted", style = "margin-left:0.5em;",
                        "Record: ", mr$title, sprintf(" (%s%s)", if (is.na(mr$year %||% NA)) "?" else mr$year,
                                                       if (nzchar(mr$venue %||% "")) paste0(", ", mr$venue) else ""),
                        if (nzchar(mr$doi %||% "")) tagList(" ", tags$a(paste0("doi:", mr$doi), href = paste0("https://doi.org/", mr$doi), target = "_blank")),
                        if (nzchar(mr$arxiv_id %||% "")) tagList(" ", tags$a(paste0("arXiv:", mr$arxiv_id), href = paste0("https://arxiv.org/abs/", mr$arxiv_id), target = "_blank")),
                        if (source_is_preprint(mr)) tags$span(style = "color:#B26A00;font-weight:600;", paste0(" -- ", source_preprint_label))),
                      if (nzchar(ev$verification_note %||% "")) div(class = "text-muted", style = "margin-left:0.5em;", ev$verification_note),
                      if (!is.null(ev$finding_quote)) div(style = "margin-left:0.5em;font-style:italic;", paste0("Abstract: \"", ev$finding_quote, "\"")),
                      if (!is.null(ev$grades[[id]])) div(class = "text-muted", style = "margin-left:0.5em;",
                        sprintf("Grade for this claim: %s -- %s", tolower(ev$grades[[id]]$overall_grade %||% "?"),
                                paste(vapply(names(ev$grades[[id]]$quality_dimensions), function(d) {
                                  q <- ev$grades[[id]]$quality_dimensions[[d]]
                                  sprintf("%s %s", gsub("_", " ", d), if (isTRUE(q$missing)) "n/a" else q$score) }, ""), collapse = ", "))),
                      if (isTRUE(ev$withdrawn)) div(class = "text-danger", style = "margin-left:0.5em;", "Withdrawn by the debater."),
                      if (!is.null(cae$method_audits[[e]])) { mf <- method_findings_for(cae, e)
                        ns <- table(factor(vapply(mf, `[[`, "", "severity"), levels = METHOD_SEVERITIES))
                        div(style = "margin-left:0.5em;color:#8E3B00;", sprintf("Methodology audit: %s -- %d critical, %d major (see below).",
                          tolower(gsub("_", " ", cae$method_audits[[e]]$overall$assessment %||% "?")), ns[["CRITICAL"]], ns[["MAJOR"]])) })
            }))),
          if (length(c$falsification_ids)) sec("Falsification", tags$ul(class = "small", style = "padding-left:1.2em;margin:0;",
            lapply(c$falsification_ids, function(f) { fl <- cae$falsification[[f]]
              tags$li(tags$b(f), " ", fl$falsification_statement, span(class = "text-muted", sprintf(" -- %s", tolower(gsub("_", " ", fl$evaluation_status))))) }))),
          if (!is.null(adj)) sec(sprintf("Reasons (%s)", adj$adjudicator %||% "judge"),
            tags$ul(class = "small", style = "padding-left:1.2em;margin:0;", lapply(adj$reasons, tags$li))),
          if (length(adj$evidence_assessment$evidence_gaps)) sec("Evidence gaps",
            p(class = "small", paste(adj$evidence_assessment$evidence_gaps, collapse = "; ")))))
    ))
  })
  observeEvent(input$cae_override_btn, {
    id <- cae_selected(); req(id)
    if (job_running("cae")) { showNotification("Wait for the claim adjudication running in the background to finish.", type = "warning"); return() }
    showModal(modalDialog(title = paste("Override the status of", id),
      selectInput("cae_ovr_status", "New status", choices = setNames(CAE_FINAL_STATUSES, tools::toTitleCase(tolower(CAE_FINAL_STATUSES))),
                  selected = rv$cae$claims[[id]]$resolution_status),
      textAreaInput("cae_ovr_reason", "Reason (required)", rows = 3, width = "100%"),
      textInput("cae_ovr_operator", "Your name", value = Sys.info()[["user"]] %||% ""),
      uiOutput("cae_ovr_error"),
      p(class = "small text-muted", "The override is recorded with your name and reason, and the claim is marked 'manual' everywhere."),
      footer = tagList(modalButton(label = "Cancel"), actionButton("cae_ovr_ok", "Override", class = "btn-primary"))))
  })
  observeEvent(input$cae_ovr_ok, {
    id <- cae_selected(); req(id)
    if (!nzchar(trimws(input$cae_ovr_reason %||% ""))) {
      output$cae_ovr_error <- renderUI(div(class = "text-danger small", "Give a reason for the override.")); return()
    }
    if (!nzchar(trimws(input$cae_ovr_operator %||% ""))) {
      output$cae_ovr_error <- renderUI(div(class = "text-danger small", "Enter your name.")); return()
    }
    res <- tryCatch(cae_override(rv$cae, id, input$cae_ovr_status, input$cae_ovr_reason, trimws(input$cae_ovr_operator)),
                    error = function(e) e)
    if (inherits(res, "error")) { output$cae_ovr_error <- renderUI(div(class = "text-danger small", conditionMessage(res))); return() }
    rv$cae <- res
    log_event("INFO", sprintf("Claim %s overridden to %s by %s: %s", id, input$cae_ovr_status, trimws(input$cae_ovr_operator), trimws(input$cae_ovr_reason)))
    output$cae_ovr_error <- renderUI(NULL)
    removeModal()
  })
  # ---- Claim adjudication during the run (sidebar; CAE step 2) --------------------
  cae_badge_id <- function(c) {
    st <- c$resolution_status
    col <- if (st %in% CAE_PROCEDURAL_STATUSES) "#5F6B76" else CAE_STATUS_COLOURS[[st]]
    tags$code(c$claim_id, style = paste0("font-size:0.75em;color:", col, ";border:1px ",
                                         if (st %in% CAE_PROCEDURAL_STATUSES) "dashed" else "solid", " ", col, ";padding:0 4px;"))
  }
  # Judge settings from a loaded debate, applied when the pickers next fill
  # (plain environment, not reactive: the pickers' own observers consume it).
  cae_pending <- new.env()
  cae_live_panel <- reactive({
    act <- input$active_providers %||% character(0)
    p <- unique(vapply(Filter(function(a) (a$provider %||% "") %in% act, rv$agents), function(a) a$provider, ""))
    p[nzchar(p)]
  })
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    # Perplexity may judge (the default judge: the user's choice, 2026-12-23).
    ch <- ch[ch %in% keyed & !(ch %in% c("local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_live_panel())]
    use <- if (length(indep)) indep else ch
    cur <- cae_pending$provider %||% isolate(input$cae_live_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else cae_default_judge(use)
    cae_pending$provider <- NULL
    updateSelectInput(session, "cae_live_provider", choices = use, selected = sel)
  })
  observeEvent(input$cae_live_provider, {
    mc <- meta_model_choices(cfg, input$cae_live_provider)
    # A just-loaded debate's judge model wins over the fast default, once.
    pm <- cae_pending$model
    sel <- if (!is.null(pm) && pm %in% mc$choices) { cae_pending$model <- NULL; pm } else mc$selected
    updateSelectInput(session, "cae_live_model", choices = mc$choices, selected = sel)
  })
  output$cae_live_estimate <- renderUI({
    prov <- input$cae_live_provider %||% ""
    if (!nzchar(prov)) return(p(class = "small text-danger", "No judge available: add a key for a provider that is not on the panel."))
    n_ag <- max(1L, length(Filter(function(a) (a$provider %||% "") %in% (input$active_providers %||% character(0)), rv$agents)))
    e <- cae_estimate_live(input$n_rounds %||% 2, n_ag, cfg, prov, input$cae_live_model, input$cae_live_level %||% "standard")
    p(class = "small text-muted", sprintf("About %d extra calls, $%.2f-$%.2f, plus slightly longer turns.", e$calls, e$low, e$high),
      if (prov %in% cae_live_panel()) span(class = "text-danger", " This provider is on the panel -- not independent."))
  })
  output$cae_live_strip <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae) || !isTRUE(cae$live)) return(NULL)
    tk <- vapply(cae$tasks %||% list(), function(t) paste(t$task_type, t$status), "")
    sc <- cae_in_scope(cae)
    div(class = "small", style = "background:#f5f6f7;border-radius:6px;padding:4px 8px;margin-bottom:6px;",
        tags$b("Claim audit: "),
        sprintf("%d claims (%d in scope) · challenges assigned %d · answers assigned %d · done %d · missed %d%s",
                length(cae$claims), length(sc), sum(grepl("^COUNTERARGUMENT", tk)), sum(grepl("^DEFENCE", tk)),
                sum(grepl("FULFILLED$", tk)), sum(grepl("MISSED$|EXPIRED$", tk)),
                if (!is.null(cae$completed_at)) " · judged (see Consensus > Claims)" else if (isTRUE(rv$running)) " · judge rules at the end"
                else if (job_running("cae")) " · the judge is ruling in the background" else " · not yet judged"))
  })
  observeEvent(input$cae_finish_btn, {
    cae <- rv$cae; req(cae_present(cae))
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    prov <- input$cae_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a judge provider that has a key.", type = "warning"); return() }
    fb <- Filter(function(f) !(f$provider %in% cae_panel()), meta_fallbacks(prov))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    args <- list(cae = cae, cfg = cfg, provider = prov, api_key = sec$api_key, model = cae_model(), fallbacks = sec$fallbacks,
                 topic = input$topic, language = input$language %||% "")
    job_start("cae", "cae_job_final_pass", args, sec$secrets, label = "Claim adjudication (judge)",
              on_done = function(js) cae_apply_final_pass(js, rv$debate_token, length(cae$usage), length(cae$notes)))
  })
  # Apply a finished final pass (button, or the end of a live debate).
  cae_apply_final_pass <- function(js, token, n_usage, n_notes) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Judge result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    if (!identical(js$state, "done")) {
      log_event("ERROR", paste0("Claim adjudication (judge) failed: ", js$error))
      showNotification(paste0("The judge could not finish: ", js$error), type = "error", duration = 10)
      return(invisible())
    }
    res <- js$result
    record_job_usage("cae", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
    for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Claim adjudication: ", n))
    rv$cae <- res
    m <- res$metrics
    log_event("INFO", sprintf("Claim adjudication done: %d claims, %d in scope; see Consensus > Claims.", m$claims_registered, m$claims_in_scope))
    showNotification("Claims judged -- see Consensus > Claims.", type = "message")
  }
  # ---- Invention (R/invention_engine.R) ------------------------------------------
  # One invention job at a time; its status line shows beside the button that
  # started it -- the brief (and custom-kind) drafting in card 1, runs in card 3,
  # manual combinations in card 4 -- not always in card 3, out of sight.
  inv_status_place <- function() {
    lab <- jobs$list[["inv"]]$label %||% ""
    if (lab %in% c("Brief drafting", "Profile drafting")) "brief" else if (identical(lab, "Manual combination")) "comb" else "run"
  }
  output$inv_job_status   <- renderUI(if (identical(inv_status_place(), "run"))   job_status_ui("inv", "Invention"))
  output$inv_brief_status <- renderUI(if (identical(inv_status_place(), "brief")) job_status_ui("inv", "Invention"))
  output$inv_comb_status  <- renderUI(if (identical(inv_status_place(), "comb"))  job_status_ui("inv", "Invention"))
  observeEvent(input$cancel_job_inv, {
    lab <- isolate(jobs$list[["inv"]])$label %||% "Invention run"
    job_cancel("inv"); showNotification(paste(lab, "stopped."), type = "message") })
  inv_keyed <- reactive(setdiff(keyed_now(), c("perplexity", "local", "gpt4all")))
  observe({
    ids <- inv_keyed(); pc <- provider_choices(cfg); ch <- pc[pc %in% ids]
    cur <- isolate(input$inv_provider); meta <- isolate(input$meta_provider)
    sel <- if (!is.null(cur) && cur %in% ids) cur else if (!is.null(meta) && meta %in% ids) meta else unname(ch[1])
    updateSelectInput(session, "inv_provider", choices = ch, selected = sel)
    curp <- isolate(input$inv_providers)
    updateCheckboxGroupInput(session, "inv_providers", choices = ch, inline = TRUE,
                             # first visit: the cheaper providers first (seat calls are many)
                             selected = if (length(curp)) intersect(curp, ids) else
                               head(c(intersect(c("deepseek", "mistral", "grok", "celeris"), ids), setdiff(unname(ch), c("deepseek", "mistral", "grok", "celeris"))), 3))
  })
  model_picker("inv_provider", "inv_model")                # a fast model preselected; thinking models marked
  # Literature lookups switched off in Settings -> this tab starts unticked too.
  observeEvent(input$cae_check_sources, if (identical(input$cae_check_sources, FALSE)) updateCheckboxInput(session, "inv_online", value = FALSE))
  inv_judge <- function() {
    p <- input$inv_provider %||% ""
    if (!nzchar(p)) return(NULL)
    m <- input$inv_model %||% ""; if (!m %in% provider_models(cfg, p)$models) m <- ""
    list(provider = p, model = if (nzchar(m)) m else NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
  }
  inv_judge_bg <- function(j) { sec <- bg_keys(j$key, j$fallbacks); j$key <- sec$api_key; j$fallbacks <- sec$fallbacks
                                list(judge = j, secrets = sec$secrets) }
  inv_cur_profile <- reactive({
    t <- input$inv_type %||% ""
    if (identical(t, ".custom")) rv$inv_custom else inv_profile(cfg, t)
  })
  # The record for the chosen kind -- a fresh one when the kind changed.
  inv_ensure <- function() {
    p <- inv_cur_profile(); if (is.null(p)) return(NULL)
    if (!inv_present(rv$inv) || !identical(rv$inv$type, p$name)) {
      if (job_running("inv")) job_cancel("inv")
      rv$inv <- inv_new(p$name, p); rv$inv_token <- rv$inv_token + 1
    }
    rv$inv
  }
  # A finished invention job: stale or failed results are dropped; usage logged.
  inv_job_result <- function(js, token, n_usage, n_notes, label) {
    if (!identical(token, rv$inv_token)) { log_event("INFO", paste(label, "result discarded: the invention run changed.")); return(NULL) }
    if (identical(js$state, "cancelled")) return(NULL)
    if (!identical(js$state, "done")) {
      log_event("ERROR", paste0(label, " failed: ", js$error))
      showNotification(paste0(label, " failed: ", js$error), type = "error", duration = 10); return(NULL)
    }
    res <- js$result
    record_job_usage("inv", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
    for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Invention: ", n))
    res
  }
  output$inv_type_info <- renderUI({
    p <- inv_cur_profile()
    if (is.null(p)) return(if (identical(input$inv_type, ".custom")) helpText("Describe the kind of invention, then draft a profile.") else NULL)
    div(class = "small text-muted", style = "margin-bottom:8px;", p$description,
        if (nzchar(p$prior_art_note)) div(style = "color:#B26A00;", "Prior art: ", p$prior_art_note))
  })
  # Custom kinds: the AI drafts a profile; the user may save it to the library.
  observeEvent(input$inv_custom_draft, {
    d <- trimws(input$inv_custom_desc %||% "")
    if (!nzchar(d)) { showNotification("Describe the kind of invention first.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    jb <- inv_judge_bg(j)
    job_start("inv", "inv_job_profile", list(cfg = cfg, judge = jb$judge, description = d, language = input$language %||% ""),
              jb$secrets, label = "Profile drafting", on_done = function(js) {
      if (!identical(js$state, "done")) {
        if (identical(js$state, "failed")) showNotification(paste("Profile drafting failed:", js$error), type = "error")
        return(invisible())
      }
      res <- js$result
      record_job_usage("inv", res$usage)
      if (!isTRUE(res$ok)) { showNotification(paste("Profile drafting failed:", res$error), type = "error"); return(invisible()) }
      rv$inv_custom <- res$profile; rv$inv_brief_rev <- rv$inv_brief_rev + 1
      if (length(res$problems)) showNotification(paste("Profile adjusted:", paste(res$problems, collapse = "; ")), type = "message")
    })
  })
  output$inv_custom_view <- renderUI({
    p <- rv$inv_custom; if (is.null(p)) return(NULL)
    div(class = "small", style = "margin:6px 0;", tags$b(p$name), ": ", p$description,
        tags$ul(lapply(p$brief_fields, function(f) tags$li(f$label))),
        "Every idea gives: ", p$idea_extra$label, ". Seats: ", paste(inv_seat_labels(p, vapply(p$seats, `[[`, "", "seat")), collapse = ", "), ".",
        div(actionButton("inv_custom_save", "Save this kind to the library", class = "btn-sm")))
  })
  observeEvent(input$inv_custom_save, {
    p <- rv$inv_custom; req(p)
    if (p$name %in% inv_type_names(cfg)) p$name <- paste0(p$name, " (custom)")   # never replaces a kind already there
    res <- tryCatch(inv_save_profile(CONFIG_DIR, p), error = function(e) e)
    if (inherits(res, "error")) { showNotification(paste("Could not save:", conditionMessage(res)), type = "error"); return() }
    cfg$invention_types <<- c(Filter(function(t) !identical(t$name, p$name), inv_types(cfg)), list(p))
    rv$inv_custom <- p
    updateSelectInput(session, "inv_type", choices = c(stats::setNames(inv_type_names(cfg), inv_type_names(cfg)), "Custom (describe it)" = ".custom"),
                      selected = p$name)
    showNotification(paste0("Saved '", p$name, "' to config/invention_types.json."), type = "message")
  })
  observeEvent(input$inv_docs, {
    f <- input$inv_docs; req(f)
    add <- list()
    for (i in seq_len(nrow(f))) {
      d <- read_document_text(f$datapath[i], f$name[i])
      if (!isTRUE(d$ok)) { showNotification(paste0("Could not read ", f$name[i], ": ", d$error), type = "error"); next }
      add[[length(add) + 1]] <- list(name = f$name[i], text = d$text)
    }
    rv$inv_docs <- c(rv$inv_docs, add)
  })
  output$inv_docs_info <- renderUI({
    d <- rv$inv_docs; if (!length(d)) return(NULL)
    div(class = "small text-muted", style = "margin:-8px 0 8px 0;",
        paste(vapply(d, function(x) sprintf("%s (%s characters)", x$name, format(nchar(x$text), big.mark = ",")), ""), collapse = "; "),
        " ", actionLink("inv_docs_clear", "clear"))
  })
  observeEvent(input$inv_docs_clear, rv$inv_docs <- list())
  observeEvent(input$inv_brief_btn, {
    p <- inv_cur_profile()
    if (is.null(p)) { return(step_block("Choose a kind of invention first.", c("Invention tab: choose a kind, or draft a custom profile."))) }
    if (!nzchar(trimws(input$inv_problem %||% "")) && !length(rv$inv_docs)) {
      return(step_block("Write the problem or attach a document first.", c("Invention tab: describe the problem, or attach a document."))) }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    inv <- inv_ensure(); jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage); n_notes <- length(inv$notes)
    problem_typed <- input$inv_problem %||% ""
    prev_framed <- inv$brief$framed
    job_start("inv", "inv_job_brief", list(inv = inv, cfg = cfg, judge = jb$judge, problem = problem_typed,
                                           docs = rv$inv_docs, language = input$language %||% ""),
              jb$secrets, label = "Brief drafting", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, n_notes, "Brief drafting"); if (is.null(res)) return(invisible())
      # Redrafted with the framed statement still in the box: it is still the
      # framed problem (edits to it are detected later by comparing the text).
      if (!is.null(res$brief) && is.null(res$brief$framed) && !is.null(prev_framed) &&
          identical(trimws(problem_typed), trimws(prev_framed$statement))) res$brief$framed <- prev_framed
      rv$inv <- res; rv$inv_brief_rev <- rv$inv_brief_rev + 1
      if (is.null(res$brief)) showNotification("The brief could not be drafted (see the log); fill it in by hand.", type = "error")
      # A problem framed from the documents goes into the problem box -- unless the
      # user typed one meanwhile -- where they read it and may edit it.
      fr <- res$brief$framed
      if (!is.null(fr) && !nzchar(trimws(isolate(input$inv_problem) %||% ""))) {
        updateTextAreaInput(session, "inv_problem", value = fr$statement)
        showNotification(paste0("The problem was framed from your documents and put in 'The problem' (card 1). Read it and edit it if needed",
                                if (length(fr$other_problems)) sprintf("; the documents raise %d other problem%s, listed in card 2.",
                                                                        length(fr$other_problems), if (length(fr$other_problems) > 1) "s" else "") else ".")
                         , type = "message", duration = 12)
      } else if (!is.null(res$brief) && is.null(fr) && !nzchar(trimws(problem_typed)))
        showNotification("No problem statement could be framed from the documents; write the problem yourself.", type = "warning")
    })
  })
  # The brief editor is redrawn only when the brief itself is replaced, so
  # unsaved typing survives other changes to the run (votes, shortlist).
  output$inv_brief_ui <- renderUI({
    rv$inv_brief_rev
    p <- inv_cur_profile(); if (is.null(p)) return(helpText("Choose a kind of invention first."))
    inv <- isolate(rv$inv)
    b <- if (inv_present(inv) && identical(inv$type, p$name)) inv$brief else NULL
    opps <- Filter(function(o) !identical(o$source, "user"), b$opportunities %||% list())
    tagList(
      if (!is.null(b$drafted_by)) p(class = "small text-muted", "Drafted by ", b$drafted_by, ". Edit anything: the seats see exactly this."),
      if (!is.null(b$framed)) { fr <- b$framed
        div(class = "small", style = "background:#EEF4FA;border-left:4px solid #2C5F8A;border-radius:4px;padding:8px 10px;margin-bottom:10px;",
          tags$b("Problem framed from your documents"), " -- it is in 'The problem' in card 1; edit it there.",
          if (length(fr$quotes)) tags$ul(style = "margin:4px 0;", lapply(fr$quotes, function(q) tags$li(tags$em(paste0("\"", q$text, "\"")),
            span(class = if (isTRUE(q$found)) "text-muted" else "text-danger",
                 if (isTRUE(q$found)) " [found in the documents]" else " [NOT found in the documents]")))),
          if (length(fr$other_problems)) div(style = "margin-top:4px;", tags$b("The documents also raise:"),
            tags$ul(style = "margin:4px 0;", lapply(seq_along(fr$other_problems), function(k) tags$li(fr$other_problems[k], " ",
              tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('inv_use_alt', %d, {priority: 'event'}); return false;", k),
                     "use this instead")))),
            span(class = "text-muted", "Choosing one puts it in 'The problem'; then click Draft the brief again so the brief fits it.")))
      },
      lapply(p$brief_fields, function(f) textAreaInput(paste0("inv_bf_", f$name), f$label, value = b$fields[[f$name]] %||% "",
                                                       rows = 2, width = "100%", placeholder = f$hint)),
      if (length(opps)) checkboxGroupInput("inv_opps", "Needs, trade-offs and limits to attack (untick to drop)", width = "100%",
        choiceNames = lapply(opps, function(o) tagList(tags$b(o$id), " ", tolower(gsub("_", " ", o$kind)), ": ", o$text,
          if (nzchar(o$quote)) span(class = "text-muted", if (isTRUE(o$quote_found)) " [quote found in the document]"
                                    else if (isFALSE(o$quote_found)) " [quote not located in the extracted text -- check it by hand]" else ""))),
        choiceValues = vapply(opps, `[[`, "", "id"), selected = vapply(Filter(function(o) isTRUE(o$include), opps), `[[`, "", "id")),
      textAreaInput("inv_opps_extra", "Add needs or trade-offs (one per line; a trade-off as 'improve this / without worsening that')",
                    value = b$extra %||% "", rows = 2, width = "100%"))
  })
  # Another problem the documents raise, chosen in place of the framed one.
  observeEvent(input$inv_use_alt, {
    alt <- rv$inv$brief$framed$other_problems %||% character(0); k <- as.integer(input$inv_use_alt)
    if (is.na(k) || k < 1 || k > length(alt)) return()
    updateTextAreaInput(session, "inv_problem", value = alt[k])
    showNotification("Problem replaced in card 1. Click Draft the brief again so the brief fits it.", type = "message", duration = 10)
  })
  # The brief as edited on screen, written into the record.
  inv_brief_inputs <- function(inv) {
    p <- inv$profile
    fields <- stats::setNames(lapply(p$brief_fields, function(f) input[[paste0("inv_bf_", f$name)]] %||% ""),
                              vapply(p$brief_fields, `[[`, "", "name"))
    has_opps <- length(Filter(function(o) !identical(o$source, "user"), inv$brief$opportunities %||% list())) > 0
    inv <- inv_set_brief(inv, fields, include = if (has_opps) input$inv_opps %||% character(0) else NULL, extra = input$inv_opps_extra %||% "")
    inv$brief$problem <- input$inv_problem %||% ""
    inv
  }
  inv_n <- function(x, lo, hi, def) { v <- suppressWarnings(as.integer(x %||% def)); if (is.na(v)) def else max(lo, min(hi, v)) }
  inv_seats_now <- function() {
    p <- inv_cur_profile(); provs <- intersect(input$inv_providers %||% character(0), inv_keyed())
    if (is.null(p) || !length(provs)) return(list())
    inv_seat_plan(p, provs, perm = rv$inv_perm)
  }
  # Shuffle: the ticked providers dealt to different seats, each keeping its
  # number of seats (inv_shuffle_perm). It applies to the next run; the run
  # record keeps the seats as run. Reset with the link, or by changing the kind.
  observeEvent(input$inv_shuffle, {
    p <- inv_cur_profile(); provs <- intersect(input$inv_providers %||% character(0), inv_keyed())
    if (is.null(p)) { showNotification("Choose a kind of invention first.", type = "warning"); return() }
    perm <- inv_shuffle_perm(length(p$seats), provs, rv$inv_perm)
    if (is.null(perm)) { showNotification("Tick at least two providers for the seats to shuffle them.", type = "warning"); return() }
    rv$inv_perm <- perm
  })
  observeEvent(input$inv_shuffle_reset, rv$inv_perm <- NULL)
  observeEvent(input$inv_type, rv$inv_perm <- NULL, ignoreInit = TRUE)
  output$inv_seats_view <- renderUI({
    sp <- inv_seats_now(); if (!length(sp)) return(helpText("Choose at least one provider for the seats."))
    # Round 2 runs each seat on another seat's provider (inv_swap_providers), so it is
    # shown here before the run, not discovered in the report afterwards.
    r2 <- if (inv_n(input$inv_n2, 0, 3, 2) > 0) inv_swap_providers(sp) else sp
    div(class = "small text-muted", "Seats: ", paste(vapply(seq_along(sp), function(k) { s <- sp[[k]]
        sprintf("%s on %s%s (%s)", s$label, s$provider,
                if (!identical(r2[[k]]$provider, s$provider)) paste0(", round 2 on ", r2[[k]]$provider) else "",
                paste(inv_method_text(vapply(s$methods, function(m) INV_METHODS[[m]]$label, "")), collapse = ", ")) }, ""), collapse = "; "), ".",
        if (!is.null(rv$inv_perm) && length(unique(vapply(sp, `[[`, "", "provider"))) > 1) span(" Providers shuffled; ", actionLink("inv_shuffle_reset", "back to the default order"), "."))
  })
  output$inv_estimate <- renderUI({
    sp <- inv_seats_now(); j <- input$inv_provider %||% ""
    if (!length(sp) || !nzchar(j)) return(NULL)
    e <- inv_estimate(cfg, sp, list(provider = j, model = if (nzchar(input$inv_model %||% "")) input$inv_model else NULL),
                      inv_n(input$inv_n1, 1, 5, 3), inv_n(input$inv_n2, 0, 3, 2), isTRUE(input$inv_online),
                      arxiv = isTRUE(inv_cur_profile()$arxiv) && isTRUE(input$src_arxiv),
                      fit = prob_linked_invention(rv$prob, input$inv_problem) && !is.null(prob_fit_context(rv$prob)),
                      shortlist_n = inv_n(input$inv_short, 2, 12, 6))
    span(class = "small text-muted", sprintf(" About %d AI calls for ~%d ideas, $%.2f-$%.2f, roughly %d min. Runs in the background.",
                                             e$calls, e$ideas, e$low, e$high, max(1, e$minutes)))
  })
  # A new run replaces every idea -- manual combinations too -- so ask first.
  observeEvent(input$inv_run, {
    nm <- if (inv_present(rv$inv)) length(inv_manual(rv$inv)) else 0L
    if (nm > 0 && !job_running("inv")) {
      showModal(modalDialog(title = "Replace the ideas?",
        sprintf("A new run replaces all the ideas of this run, including your %d manual combination%s. Download the report first if you want to keep %s.",
                nm, if (nm > 1) "s" else "", if (nm > 1) "them" else "it"),
        footer = tagList(modalButton(label = "Cancel"), actionButton("inv_run_confirm", "Run anyway", class = "btn-danger"))))
      return()
    }
    inv_start_run()
  })
  observeEvent(input$inv_run_confirm, { removeModal(); inv_start_run() })
  inv_start_run <- function() {
    p <- inv_cur_profile()
    if (is.null(p)) { return(step_block("Choose a kind of invention first.", c("Invention tab: choose a kind, or draft a custom profile."))) }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    sp <- inv_seats_now(); if (!length(sp)) { showNotification("Choose at least one provider for the seats.", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    inv <- inv_brief_inputs(inv_ensure())
    if (!inv_brief_ready(inv)) { return(step_block("Write the problem or fill in the brief first.", c("Invention tab: describe the problem, then Draft the brief."))) }
    # Checked against the Problem tab's definition (criteria, constraints, scope)
    # when the problem was copied from there and has not changed since.
    linked <- prob_linked_invention(rv$prob, input$inv_problem)
    inv$problem_fit_context <- if (linked) prob_fit_context(rv$prob) else NULL
    if (!linked && prob_analysed(rv$prob) && !is.null(rv$prob$used$invention))
      log_event("INFO", "Invention: the problem differs from the Problem tab's definition now, so the ideas will not be checked against it (copy it again to check them).")
    rv$inv <- inv
    # Keys: one marker per provider, resolved in the job from its environment -- never written to disk.
    secrets <- character(0)
    for (pr in unique(vapply(sp, `[[`, "", "provider"))) secrets[[paste0("seat_", pr)]] <- resolve_api_key(cfg, pr, rv$ui_keys)
    sp <- lapply(sp, function(s) { s$key <- bg_secret(paste0("seat_", s$provider)); s })
    jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage)
    args <- list(inv = inv, cfg = cfg, seats = sp, judge = jb$judge, n1 = inv_n(input$inv_n1, 1, 5, 3), n2 = inv_n(input$inv_n2, 0, 3, 2),
                 shortlist_n = inv_n(input$inv_short, 2, 12, 6), online = isTRUE(input$inv_online),
                 mailto = trimws(input$cae_crossref_email %||% ""), language = input$language %||% "")
    job_start("inv", "inv_job_phase1", args, c(secrets, jb$secrets), label = "Invention run", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, 0L, "Invention run"); if (is.null(res)) return(invisible())
      rv$inv <- res
      a <- inv_active(res)
      showNotification(sprintf("%d ideas, %d after merging duplicates; %d shortlisted.", length(res$ideas), length(a),
                               sum(vapply(a, function(i) isTRUE(i$shortlisted), logical(1)))), type = "message", duration = 8)
    })
  }
  output$inv_summary <- renderUI({
    inv <- rv$inv
    if (!inv_present(inv) || !length(inv$ideas)) return(helpText("No ideas yet."))
    a <- inv_active(inv)
    v <- table(factor(vapply(a, function(i) i$prior_art$verdict %||% "UNKNOWN", ""), levels = INV_VERDICTS))
    tagList(
      p(tags$b(inv$type), sprintf(": %d ideas generated, %d after merging duplicates; %d shortlisted%s. Cost about $%.3f.",
                                  length(inv$ideas), length(a), sum(vapply(a, function(i) isTRUE(i$shortlisted), logical(1))),
                                  { nm <- length(inv_manual(inv)); if (nm) sprintf("; %d manual combination%s (unranked)", nm, if (nm > 1) "s" else "") else "" },
                                  inv_cost(inv, cfg$pricing))),
      p(class = "small text-muted", "Prior art: ", paste(sprintf("%s %d", .inv_verdict_text[names(v)], v)[v > 0], collapse = "; "), ". ",
        inv$profile$prior_art_note),
      if (length(inv$notes)) p(class = "small", style = "color:#B26A00;", paste(inv$notes, collapse = " ")))
  })
  inv_df <- reactive({
    inv <- rv$inv; if (!inv_present(inv) || !length(inv$ideas)) return(NULL)
    d <- inv_ideas_df(inv); d[order(is.na(d$rank), d$rank, d$id), , drop = FALSE]
  })
  output$inv_table <- renderDT({
    d <- inv_df(); req(d)
    show <- data.frame(Id = d$id, Rank = ifelse(d$manual, NA_integer_, as.integer(d$rank)), Shortlist = ifelse(d$shortlisted, ifelse(d$manual, "yes (your combination)", "yes"), ifelse(d$manual, "your combination", "")), Idea = d$title, Seats = d$seats,
                       Method = inv_method_text(d$method), `Prior art` = tolower(gsub("_", " ", d$prior_art)),
                       `Judge knows it` = tolower(gsub("_", " ", sub("NOT_KNOWN_TO_JUDGE", "", d$known))),
                       Votes = ifelse(d$manual, NA_integer_, as.integer(d$votes)),
                       `Problem fit` = ifelse(nzchar(d$problem_fit), d$problem_fit, ifelse(d$shortlisted, "not checked", "")),
                       `Merged into` = d$merged_into, check.names = FALSE)
    datatable(show, selection = "multiple", rownames = FALSE, options = list(pageLength = 15, dom = "tip"))
  })
  # Several rows can be selected (to combine them); the detail shows the last one clicked.
  inv_selected_all <- function() { d <- inv_df(); s <- input$inv_table_rows_selected
    if (is.null(d) || !length(s)) character(0) else d$id[s[s >= 1 & s <= nrow(d)]] }
  inv_selected <- function() { ids <- inv_selected_all(); if (length(ids)) ids[length(ids)] else NULL }
  output$inv_detail <- renderUI({
    id <- inv_selected(); if (is.null(id)) return(NULL)
    inv <- rv$inv; i <- inv$ideas[[id]]; pr <- inv$profile; pa <- i$prior_art %||% list()
    div(class = "small", style = "margin-top:8px;border-top:1px solid #ddd;padding-top:6px;",
      h6(i$idea_id, ": ", i$title), p(i$summary),
      p(tags$b("How it works: "), i$mechanism),
      if (nzchar(i$extra)) p(tags$b(pr$idea_extra$label, ": "), i$extra),
      if (nzchar(i$novel_element)) p(tags$b("Claimed new element: "), i$novel_element),
      { mn <- inv_method_notes(i); lapply(names(mn), function(k) p(tags$b(k, ": "), mn[[k]])) },
      if (length(i$addresses)) p(tags$b("Addresses: "), paste(i$addresses, collapse = ", ")),
      p(class = "text-muted", sprintf("From %s; %s%s%s. %s / %s.", paste(inv_seat_labels(pr, i$seats), collapse = ", "),
        if (isTRUE(i$manual)) paste0("manual combination of the ideas you chose", if (nzchar(i$direction %||% "")) paste0(" (direction: \"", i$direction, "\")") else "")
        else sprintf("%s; round %d", inv_method_text(i$method), i$round), if (length(i$parents)) paste0("; builds on ", paste(i$parents, collapse = ", "),
                                                                                    if (isTRUE(i$assigned_pair)) " (its assigned pair)" else "") else "",
        if (length(i$merged_from)) paste0("; merged with ", paste(i$merged_from, collapse = ", ")) else "", i$provider, i$model)),
      if (!is.null(i$merged_into)) p(class = "text-muted", "Merged into ", i$merged_into, "."),
      if (isTRUE(i$manual) && is.null(i$merged_into)) p(style = "color:#B26A00;", "Added after the vote, so not voted on and unranked. Shortlist it yourself if you want it in the report's shortlist."),
      if (!is.null(i$note)) p(class = "text-muted", i$note),
      p(tags$b("Prior art: "), .inv_verdict_text[[pa$verdict %||% "UNKNOWN"]],
        if (nzchar(pa$difference %||% "")) paste0(". Difference: ", pa$difference) else "",
        if (length(pa$queries)) span(class = "text-muted", " Searched: ", paste(sprintf("\"%s\"", pa$queries), collapse = ", "),
                                     if (length(pa$searched)) paste0(" in ", paste(pa$searched, collapse = ", ")) else "", ".")),
      if (!is.null(pa$known) && !identical(pa$known$status, "NOT_KNOWN_TO_JUDGE"))
        p(style = "color:#B26A00;", tags$b("The judge knows this as ", tolower(gsub("_", " ", pa$known$status)), ": "), pa$known$approach,
          if (nzchar(pa$known$note)) paste0(" -- ", pa$known$note) else "", span(class = "text-muted", " (the model's own knowledge; not verified)")),
      if (length(pa$closest)) tags$ul(lapply(pa$closest, function(cl) tags$li(
        tags$em(tolower(gsub("_", " ", cl$relation))), ": ", cl$title,
        sprintf(" (%s%s) ", if (is.na(cl$year)) "n.d." else cl$year, if (nzchar(cl$venue)) paste0(", ", cl$venue) else ""),
        if (nzchar(cl$doi)) tags$a(paste0("doi:", cl$doi), href = paste0("https://doi.org/", cl$doi), target = "_blank"),
        if (nzchar(cl$shared)) div(class = "text-muted", "Shared: ", cl$shared),
        if (nzchar(cl$difference)) div(class = "text-muted", "Difference: ", cl$difference),
        if (nzchar(cl$quote)) div(style = "font-style:italic;", paste0("\"", cl$quote, "\"")),
        if (!is.null(cl$note)) div(class = "text-muted", cl$note)))),
      if (nzchar(pa$note %||% "")) p(class = "text-muted", pa$note),
      if (length(i$votes)) p(tags$b(sprintf("Votes (%s points): ", i$vote_points %||% 0)),
        paste(vapply(i$votes, function(v) sprintf("%s (%d): %s", v$seat_label, as.integer(v$points), v$reason), ""), collapse = " | ")),
      # against the Problem tab's definition (when the run was linked to it)
      { fl <- inv_fit_lines(i$problem_fit)
        if (length(fl)) div(style = if (identical(i$problem_fit$verdict, "conflicts")) "color:#9b1c1c;" else NULL,
                            p(tags$b("Problem definition: "), INV_FIT_TEXT[[i$problem_fit$verdict]],
                              if (nzchar(i$problem_fit$summary %||% "")) paste0(" -- ", i$problem_fit$summary) else ""),
                            tags$ul(lapply(sub("^  - ", "", fl[-1]), tags$li))) })
  })
  # Every selected idea flips; merged ones are skipped.
  observeEvent(input$inv_toggle, {
    ids <- inv_selected_all()
    if (!length(ids)) { showNotification("Select an idea in the table first.", type = "warning"); return() }
    if (job_running("inv")) { showNotification("Wait for the running invention job.", type = "warning"); return() }
    merged <- ids[vapply(ids, function(id) !is.null(rv$inv$ideas[[id]]$merged_into), logical(1))]
    if (length(merged)) showNotification(paste0("A merged idea cannot be shortlisted; pick the one it was merged into (skipped ",
                                                paste(merged, collapse = ", "), ")."), type = "warning")
    inv <- rv$inv
    for (id in setdiff(ids, merged)) inv <- inv_toggle_shortlist(inv, id)
    rv$inv <- inv
  })
  # Seats offered for a manual combination: those of the providers ticked in step 3.
  observe({
    sp <- inv_seats_now()
    ch <- c("Automatic (a seat that wrote none of them)" = "",
            if (length(sp)) stats::setNames(vapply(sp, `[[`, "", "seat"), vapply(sp, function(s) sprintf("%s (%s)", s$label, s$provider), "")))
    cur <- isolate(input$inv_comb_seat) %||% ""
    updateSelectInput(session, "inv_comb_seat", choices = ch, selected = if (cur %in% ch) cur else "")
  })
  observeEvent(input$inv_combine, {
    ids <- inv_selected_all(); inv <- rv$inv
    if (!inv_present(inv) || !length(inv$ideas)) { return(step_block("Generate the ideas first.", c("Invention tab: Generate and check ideas."))) }
    if (length(ids) < 2 || length(ids) > INV_COMBINE_MAX) {
      showNotification(sprintf("Select 2 to %d ideas in the table (Ctrl-click or Shift-click); %d selected.", INV_COMBINE_MAX, length(ids)), type = "warning"); return() }
    if (job_running("inv")) { showNotification("Wait for the running invention job, or cancel it.", type = "warning"); return() }
    merged <- ids[vapply(ids, function(id) !is.null(inv$ideas[[id]]$merged_into), logical(1))]
    if (length(merged)) { showNotification(paste0(paste(merged, collapse = ", "), " was merged into another idea; select that one instead."), type = "warning"); return() }
    sp <- inv_seats_now(); if (!length(sp)) { showNotification("Choose at least one provider for the seats (step 3).", type = "warning"); return() }
    j <- inv_judge(); if (is.null(j)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    want <- input$inv_comb_seat %||% ""
    seat <- if (nzchar(want)) { m <- Filter(function(s) identical(s$seat, want), sp); if (length(m)) m[[1]] }
    if (is.null(seat)) seat <- inv_pick_combiner(sp, inv$ideas[ids])
    secrets <- character(0); secrets[[paste0("seat_", seat$provider)]] <- resolve_api_key(cfg, seat$provider, rv$ui_keys)
    seat$key <- bg_secret(paste0("seat_", seat$provider))
    jb <- inv_judge_bg(j)
    token <- rv$inv_token; n_usage <- length(inv$usage); n_notes <- length(inv$notes); before <- names(inv$ideas)
    args <- list(inv = inv, cfg = cfg, seat = seat, ids = ids, judge = jb$judge, direction = input$inv_comb_note %||% "",
                 online = isTRUE(input$inv_online), mailto = trimws(input$cae_crossref_email %||% ""), language = input$language %||% "")
    job_start("inv", "inv_job_combine", args, c(secrets, jb$secrets), label = "Manual combination", on_done = function(js) {
      res <- inv_job_result(js, token, n_usage, n_notes, "Manual combination"); if (is.null(res)) return(invisible())
      rv$inv <- res
      new <- setdiff(names(res$ideas), before)
      if (!length(new)) { showNotification("The combination produced no idea (see the log).", type = "error", duration = 10); return(invisible()) }
      i <- res$ideas[[new[1]]]
      if (!is.null(i$merged_into))
        showNotification(sprintf("%s (%s) repeats %s, so it was merged into it.", new[1], i$title, i$merged_into), type = "warning", duration = 12)
      else {
        showNotification(sprintf("%s added: %s. Unranked -- shortlist it if you want it.", new[1], i$title), type = "message", duration = 10)
        updateTextInput(session, "inv_comb_note", value = "")
      }
    })
  })
  output$inv_md <- downloadHandler(
    filename = function() paste0("invention_", format(Sys.time(), "%Y%m%d_%H%M"), ".md"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv))
      writeLines(enc2utf8(billed_md(inv_report_md(inv), "invention")), file, useBytes = TRUE) })
  output$inv_pdf <- downloadHandler(
    filename = function() paste0("invention_", format(Sys.time(), "%Y%m%d_%H%M"), ".pdf"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv)); ensure_writable(file)
      md <- inv_report_md(inv)
      pdf_or_text(file, function() billed_html(inv_report_page(md), "invention"), function() billed_text(md, "invention"),
                  title = paste("Invention run:", inv$profile$name %||% ""), plain = isTRUE(rv$running)) })
  output$inv_csv <- downloadHandler(
    filename = function() paste0("invention_ideas_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) { inv <- rv$inv; req(inv_present(inv)); utils::write.csv(inv_ideas_df(inv), file, row.names = FALSE) })
  observeEvent(input$inv_reset, {
    if (job_running("inv")) job_cancel("inv")
    rv$inv <- NULL; rv$inv_docs <- list(); rv$inv_token <- rv$inv_token + 1; rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "inv_problem", value = "")
  })

  # ---- Methodology audit (R/methodology_auditor.R) -----------------------------
  observe({
    keyed <- keyed_now()
    ch <- provider_choices(cfg)
    ch <- ch[ch %in% keyed & !(ch %in% c("perplexity", "local", "gpt4all"))]
    indep <- ch[!(ch %in% cae_panel())]
    use <- if (length(indep)) indep else ch
    cur <- isolate(input$mth_provider)
    sel <- if (!is.null(cur) && cur %in% use) cur else if ("deepseek" %in% use) "deepseek" else unname(use[1])
    updateSelectInput(session, "mth_provider", choices = use, selected = sel)
  })
  mth_model <- model_picker("mth_provider", "mth_model")   # a fast model preselected; thinking models marked
  # Attached documents: read now, matched to a source by title, re-assignable.
  observeEvent(input$mth_files, {
    f <- input$mth_files; req(f)
    if (!cae_present(rv$cae)) { showNotification("Adjudicate the debate first, then attach full texts.", type = "warning"); return() }
    add <- list()
    for (i in seq_len(nrow(f))) {
      d <- read_document_text(f$datapath[i], f$name[i])
      if (!isTRUE(d$ok)) { showNotification(paste0("Could not read ", f$name[i], ": ", d$error), type = "error"); next }
      add[[length(add) + 1]] <- list(name = f$name[i], text = d$text, evidence_id = method_match_attachment(rv$cae, d$text))
    }
    rv$mth_attachments <- c(rv$mth_attachments, add)
  })
  output$mth_attach_ui <- renderUI({
    att <- rv$mth_attachments; cae <- rv$cae
    if (!length(att) || !cae_present(cae)) return(NULL)
    ev <- Filter(.evidence_active, cae$evidence)
    ch <- c("(not used)" = "", stats::setNames(names(ev), vapply(ev, function(e) paste0(e$evidence_id, ": ", substr(e$source_title, 1, 70)), "")))
    div(class = "small", lapply(seq_along(att), function(i)
      selectInput(paste0("mth_att_", i), paste0(att[[i]]$name, " (", format(nchar(att[[i]]$text), big.mark = ","), " characters) is the full text of"),
                  choices = ch, selected = att[[i]]$evidence_id, width = "100%")))
  })
  observe({
    n <- length(rv$mth_attachments)                     # re-run when attachments are added ...
    att <- isolate(rv$mth_attachments)                  # ... but not on our own write below
    for (i in seq_len(n)) { v <- input[[paste0("mth_att_", i)]]
      if (!is.null(v) && !identical(v, att[[i]]$evidence_id)) { att[[i]]$evidence_id <- v; rv$mth_attachments <- att } }
  })
  output$mth_estimate <- renderUI({
    prov <- input$mth_provider %||% ""
    if (!nzchar(prov)) return(span(class = "small text-danger", " No auditor available: add a key for a provider that is not on the panel."))
    e <- method_estimate(cfg, prov, mth_model(), max(1, min(10, as.integer(input$mth_max %||% 5))))
    tagList(span(class = "small text-muted", sprintf(" About %d calls on %s, $%.2f-$%.2f.%s", e$calls, e$model, e$low, e$high,
         if (model_thinks(cfg, prov, e$model)) " This model thinks: slower, and it may need a larger reply limit than the provider allows." else "")),
      if (prov %in% cae_panel()) span(class = "small", style = "color:#B26A00;",
        " This provider argued in the debate, so the audit is not independent: add a key for another provider if you can."),
      if (identical(input$cae_check_sources, FALSE)) span(class = "small", style = "color:#B26A00;",
        " Online lookups are off (Settings): only attached texts and abstracts on record will be read."))
  })
  observeEvent(input$mth_run, {
    cae <- rv$cae
    if (!cae_present(cae) || !length(cae$claims)) { return(step_block("Adjudicate the debate first.", c("Consensus tab, Claims page: Adjudicate the claims."))) }
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    prov <- input$mth_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose an auditor provider that has a key.", type = "warning"); return() }
    fb <- Filter(function(f) !(f$provider %in% cae_panel()), meta_fallbacks(prov))
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), fb)
    att <- Filter(function(a) nzchar(a$evidence_id %||% ""), rv$mth_attachments)
    args <- list(cae = cae, cfg = cfg, provider = prov, api_key = sec$api_key, model = mth_model(), fallbacks = sec$fallbacks,
                 attachments = att, max_sources = max(1L, min(10L, as.integer(input$mth_max %||% 5))), language = input$language %||% "",
                 online = !identical(input$cae_check_sources, FALSE))
    token <- rv$debate_token; n_usage <- length(cae$usage); n_notes <- length(cae$notes)
    job_start("cae", "cae_job_method_audit", args, sec$secrets, label = "Methodology audit", on_done = function(js) {
      if (!identical(token, rv$debate_token)) { log_event("INFO", "Methodology audit discarded: the debate changed."); return(invisible()) }
      if (identical(js$state, "cancelled")) return(invisible())
      if (!identical(js$state, "done")) {
        log_event("ERROR", paste0("Methodology audit failed: ", js$error))
        showNotification(paste0("Methodology audit failed: ", js$error), type = "error", duration = 10); return(invisible())
      }
      res <- js$result
      record_job_usage("cae", res$usage[seq_len(max(0, length(res$usage) - n_usage)) + n_usage])
      for (n in res$notes[seq_len(max(0, length(res$notes) - n_notes)) + n_notes]) log_event("WARN", paste0("Methodology audit: ", n))
      rv$cae <- res
      ms <- method_summary(res); bs <- ms$by_severity
      showNotification(sprintf("Methodology audit: %d source(s); %d critical, %d major, %d moderate finding(s).",
                               ms$sources, bs[["CRITICAL"]], bs[["MAJOR"]], bs[["MODERATE"]]), type = "message", duration = 8)
    })
  })
  MTH_SEV_COL <- c(CRITICAL = "#C62828", MAJOR = "#D84315", MODERATE = "#B26A00", MINOR = "#5F6B76", INFORMATIONAL = "#5F6B76")
  MTH_ACCESS <- c(full_text_uploaded = "full text (attached)", full_text_open_access = "open-access full text",
                  abstract = "abstract only", none = "no text available")
  output$mth_view <- renderUI({
    cae <- rv$cae
    if (!cae_present(cae) || !length(method_audits_active(cae))) return(NULL)
    ms <- method_summary(cae); bs <- ms$by_severity
    sev_badge <- function(s) tags$span(s, style = paste0("font-size:0.75em;padding:0 5px;border-radius:4px;color:#fff;background:", MTH_SEV_COL[[s]], ";"))
    act <- method_audits_active(cae)
    audits <- act[order(-vapply(act, function(a)
      sum(vapply(method_findings_for(cae, a$evidence_id), function(f) 5 - match(f$severity, METHOD_SEVERITIES), numeric(1))), numeric(1)))]
    tagList(
      p(class = "small", sprintf("%d source(s) audited: %d critical, %d major, %d moderate, %d minor finding(s).", ms$sources,
                                 bs[["CRITICAL"]], bs[["MAJOR"]], bs[["MODERATE"]], bs[["MINOR"]])),
      lapply(audits, function(a) {
        f <- method_findings_for(cae, a$evidence_id)
        tags$details(style = "margin-bottom:6px;", open = NA,
          tags$summary(tags$b(a$evidence_id), " ", substr(a$source_title %||% "", 1, 90), " -- ",
                       tags$em(tolower(gsub("_", " ", a$overall$assessment %||% "?"))),
                       span(class = "small text-muted", sprintf(" [%s]", MTH_ACCESS[[a$material$access %||% "none"]] %||% "?"))),
          div(class = "small", style = "padding:4px 0 4px 16px;",
            if (nzchar(a$overall$summary %||% "")) p(a$overall$summary),
            if (length(a$study)) p(class = "text-muted", paste(Filter(nzchar, c(
              if (nzchar(a$study$design)) paste("Design:", a$study$design),
              if (nzchar(a$study$population)) paste("Population:", a$study$population),
              if (nzchar(a$study$sample)) paste("Sample:", a$study$sample))), collapse = " · ")),
            if (length(a$strengths)) p(tags$b("Strengths: "), paste(a$strengths, collapse = "; ")),
            if (length(f)) tags$ul(style = "padding-left:1.1em;", lapply(f, function(x) tags$li(
              sev_badge(x$severity), " ", tags$span(class = "text-muted", sprintf("%s · %s%s%s ", tolower(gsub("_", " ", x$audit_dimension)),
                tolower(gsub("_", " ", x$finding_type)), if (identical(x$phase, "adversarial")) " · adversarial" else "",
                if (!is.na(x$claim_id)) paste0(" · ", x$claim_id) else "")),
              x$finding_description,
              if (nzchar(x$supporting_material)) div(style = "font-style:italic;color:#555;", paste0("\"", x$supporting_material, "\"")),
              if (nzchar(x$missing_information) && identical(x$finding_type, "INSUFFICIENT_INFORMATION")) div(class = "text-muted", "Missing: ", x$missing_information),
              if (nzchar(x$recommended_action)) div(class = "text-muted", "Action: ", x$recommended_action),
              if (!is.null(x$note)) div(class = "text-muted", x$note)))),
            if (length(a$claim_implications)) p(tags$b("For the claims: "), paste(vapply(a$claim_implications, function(ci) paste0(ci$claim_id, ": ", ci$implication), ""), collapse = " | ")),
            if (nzchar(a$decisive_test %||% "")) p(tags$b("Decisive test: "), a$decisive_test),
            if (nzchar(a$material$note %||% "")) p(class = "text-muted", a$material$note),
            p(class = "text-muted", sprintf("Auditor: %s. Read: %s (%s characters).", a$auditor %||% "-", a$material$source %||% "-",
                                            format(a$material$chars %||% 0, big.mark = ",")))))
      }))
  })
  output$cae_csv <- downloadHandler(
    filename = function() paste0("claims_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".csv"),
    content = function(file) utils::write.csv(claims_table(rv$cae), file, row.names = FALSE))
  # Did this run do what it was configured to do? Collects the signals that
  # already exist (actual provider per turn, refused parameters, citation
  # status, retrieval, vocabulary drift, fallback pricing) into one place --
  # every one of them used to degrade silently with a normal-looking transcript.
  ri <- reactive({
    if (length(rv$history) == 0) return(NULL)
    run_integrity(rv$history, rv$agents, cfg, rv$kg, rv$consensus, rv$usage_log, rv$plan,
                  settings = list(mode = input$mode, moderator = input$moderator,
                                  temperature = input$temperature, max_tokens = input$max_tokens, active_dimensions = dims_active(), dim_judge = rv$dim_judge),
                  cae = rv$cae)
  })
  output$run_integrity_card <- renderUI(integrity_html(ri()))
  # Evidence claims that name no source (R/integrity.R: unsourced_claims), listed under Run Integrity.
  output$unsourced_card <- renderUI(if (length(rv$history)) unsourced_html(unsourced_claims(rv$history)) else NULL)
  # ---- Methods and reproducibility (R/methods_record.R) ----
  mrec <- reactive(if (!length(rv$history)) NULL else tryCatch(
    methods_record(rv$protocol, rv$history, rv$usage_log, rv$consensus, rv$cae, rv$replicates, rv$human_review, rv$decisions, cfg),
    error = function(e) { log_event("WARN", paste("Methods record:", conditionMessage(e))); NULL }))
  output$methods_view <- renderUI({ r <- mrec(); if (is.null(r)) p(class = "text-muted", style = "margin-top:10px;", "Run a deliberation first: the record is filled in from what runs.") else methods_html(r) })
  observeEvent(input$hr_save, {
    if (!nzchar(trimws(input$hr_names %||% ""))) return(showNotification("Name at least one reviewer.", type = "warning"))
    rv$human_review <- human_review_new(input$hr_names, identical(input$hr_independent, "yes"), input$hr_reviewed, format(input$hr_date %||% Sys.Date()), input$hr_findings)
    log_event("INFO", sprintf("Human review recorded: %d reviewer(s), %s.", length(rv$human_review$reviewers), if (identical(input$hr_independent, "yes")) "independent" else "involved"))
    showNotification("Review saved with this debate.", type = "message")
  })
  observeEvent(input$hr_clear, { rv$human_review <- NULL; showNotification("Review cleared.", type = "message") })
  observeEvent(rv$human_review, {   # the form shows the saved review (after a load, too)
    h <- rv$human_review; if (is.null(h)) return()
    updateTextAreaInput(session, "hr_names", value = paste(vapply(h$reviewers, function(r) paste0(r$name, if (nzchar(r$role %||% "")) paste0(" -- ", r$role) else ""), ""), collapse = "\n"))
    updateRadioButtons(session, "hr_independent", selected = if (length(h$reviewers) && isTRUE(h$reviewers[[1]]$independent)) "yes" else "no")
    updateCheckboxGroupInput(session, "hr_reviewed", selected = h$reviewed)
    updateTextAreaInput(session, "hr_findings", value = h$findings %||% "")
  }, ignoreNULL = TRUE)
  output$dl_methods_pack <- downloadHandler(
    filename = function() out_filename("Reproducibility", "txt"),
    content = function(file) { ensure_writable(file)
      writeLines(enc2utf8(methods_pack_text(mrec(), rv$protocol) %||% ""), file, useBytes = TRUE) })
  # How the debate's attention was shared between the dimensions, and by whom (R/dimension_coverage.R; a word count, no AI call).
  dcov <- reactive(if (length(rv$history) == 0 || is.null(rv$plan)) NULL else
    tryCatch(dc_attach_judge(dimension_coverage(rv$history, rv$plan$dimensions, rv$agents, cfg, dims_active()), rv$dim_judge, rv$debate_id), error = function(e) NULL))
  output$dimension_coverage_card <- renderUI(coverage_html(dcov()))
  # The AI judgement of the coverage (R/dimension_coverage.R: dimension_judge): one meta call, on request.
  output$dim_judge_box <- renderUI({
    cv <- dcov(); if (is.null(cv)) return(NULL)
    est <- tryCatch(dj_estimate(cfg, input$meta_provider, meta_model(), input$topic, .dj_dims(rv$plan$dimensions, dims_active()), rv$agents, rv$history),
                    error = function(e) NULL)
    stale <- !is.null(rv$dim_judge) && is.null(cv$judge)
    div(style = "margin:-6px 0 14px 0;",
      actionButton("dim_judge_run", if (is.null(cv$judge)) "Judge coverage with AI" else "Judge again", class = "btn-sm btn-outline-primary", icon = icon("scale-balanced")),
      span(class = "small text-muted", style = "margin-left:8px;",
        sprintf("One call to %s reads the debate and says, for each dimension, whether it was argued, touched in passing or not addressed, and by whom%s.",
                (provider_by_id(cfg, input$meta_provider %||% "")$name %||% input$meta_provider %||% "the meta provider"),
                if (!is.null(est) && !is.na(est$usd)) sprintf(" (about %s tokens, about $%.3f)", format(round(est$tokens_in + est$tokens_out), big.mark = ","), est$usd) else ""),
        if (stale) tags$b(style = "color:#B9770E;", " The last judgement was for an earlier state of this debate; judge again.") else NULL))
  })
  observeEvent(input$dim_judge_run, {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Judge its coverage when it has finished."))
    if (is.null(rv$plan) || !length(rv$history)) return(step_block("There is no debate with dimensions to judge yet.", DELIB_STEPS))
    res <- withProgress(message = "Judging the dimension coverage...", value = 0.5,
      dimension_judge(cfg, input$topic %||% "", rv$plan$dimensions, rv$agents, rv$history, input$meta_provider, meta_key(),
                      model = meta_model(), fallbacks = meta_fallbacks(input$meta_provider), active = dims_active(),
                      debate_id = rv$debate_id, use_cache = isTRUE(input$use_cache)))
    if (!is.null(res$usage)) log_usage("coverage judgement", res$provider %||% input$meta_provider, res$model, res$usage, FALSE)
    if (!isTRUE(res$ok)) { log_event("WARN", paste("Coverage judgement failed:", res$error %||% "?"))
      return(showNotification(paste("The coverage judgement failed:", res$error %||% "no reply"), type = "error", duration = 10)) }
    rv$dim_judge <- res$judgement
    n_bad <- length(dc_problems(dc_attach_judge(dcov(), res$judgement, rv$debate_id)))
    log_event("INFO", sprintf("Coverage judged by %s: %d point(s) need attention.", res$judgement$by_model, n_bad))
    showNotification(if (n_bad) sprintf("Coverage judged: %d point(s) need attention (see the table).", n_bad) else "Coverage judged: every dimension was argued.", type = "message")
  })

  observeEvent(input$copy_consensus, {
    if (is.null(rv$consensus)) { return(step_block("There is no consensus to copy yet.", c(DELIB_STEPS, "Consensus tab: Generate Consensus."))) }
    session$sendCustomMessage("clipboard_copy",
                              consensus_to_text(rv$consensus, input$topic, plan = consensus_plan(),
                                                quality = dq(), plan_inputs = plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()))
    showNotification("Consensus copied to clipboard.", type = "message")
  })
  output$dl_consensus_pdf <- downloadHandler(
    filename = function() out_filename("Consensus", "pdf"),
    content = function(file) {
      # Exact on-screen format via headless Chrome; fall back to the plain-text
      # PDF if chromote/Chrome is unavailable so the download never fails.
      # chromote pumps the later loop, so skip it while a deliberation is
      # running (it could re-enter the round loop mid-download).
      ensure_writable(file)
      meta <- coord_meta(); plan <- consensus_plan()
      # Optional landscape knowledge-graph page: render the graph to a static PNG
      # (skipped while a run is active, or if the graph is empty / render fails).
      kg_png <- NULL
      if (isTRUE(input$include_kg_consensus) && !isTRUE(rv$running) &&
          !is.null(rv$kg) && isTRUE(nrow(rv$kg$nodes) > 0)) {
        kg_png <- tryCatch(kg_to_png(rv$kg, tempfile(fileext = ".png")), error = function(e) NULL)
        if (is.null(kg_png)) showNotification("Could not render the knowledge graph; PDF made without it.",
                                              type = "warning", duration = 5)
      }
      quality <- dq()
      pdf_or_text(file,
        function() billed_html(consensus_html(input$topic, rv$consensus, meta = meta, plan = plan, kg_png = kg_png, quality = quality,
                                  synthesiser = identical(rv$plan$panel %||% "", "five_role"),
                                  plan_inputs = if (is.null(plan)) NULL else plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()), "consensus"),
        function() billed_text(consensus_to_text(rv$consensus, input$topic, plan = plan, quality = quality,
                                     plan_inputs = if (is.null(plan)) NULL else plan_inputs(), cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = dcov(), methods = mrec()), "consensus"),
        title = paste("Consensus:", input$topic), subtitle = meta, plain = isTRUE(rv$running))
      if (!is.null(kg_png)) unlink(kg_png)
    })
  output$consensus_view <- renderUI({
    con <- rv$consensus
    if (is.null(con)) return(p("No consensus yet. Run a deliberation, then generate."))
    dm <- con$decision_matrix
    dm_ui <- if (!is.null(dm) && length(dm) > 0) {
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("Option"), tags$th("Pros"), tags$th("Cons"), tags$th("Verdict"))),
        tags$tbody(lapply(dm, function(row) tags$tr(
          tags$td(row$option %||% ""), tags$td(row$pros %||% ""),
          tags$td(row$cons %||% ""), tags$td(row$verdict %||% "")))))
    } else NULL
    fo <- trimws(paste(unlist(con$final_output %||% ""), collapse = "\n"))
    tags$div(
      # Shown only when the debate was asked to produce a specific artifact; the
      # deliverable itself, pre-wrapped to keep any line breaks in drafted text.
      if (nzchar(fo)) info_card("Final output / deliverable",
                                tags$div(style = "white-space:pre-wrap;", fo), accent = "#0B6E4F"),
      HTML(resolution_html(con)),   # how far it was resolved (R/resolution_check.R)
      info_card("Consensus", tags$p(con$consensus %||% ""), accent = "#1E8449"),
      info_card("Minority report", tags$p(con$minority_report %||% ""), accent = "#C0392B"),
      info_card("Confidence interval", tags$p(con$confidence_interval %||% "")),
      info_card("Open questions", tags$ul(lapply(unlist(con$open_questions), tags$li))),
      info_card("Recommendations", tags$ul(lapply(unlist(con$recommendations), tags$li))),
      info_card("Future experiments", tags$ul(lapply(unlist(con$future_experiments), tags$li))),
      if (!is.null(dm_ui)) info_card("Decision matrix", dm_ui),
      # Claim adjudication (CAE step 4): written from the store, not by the model.
      cae_claims_html(rv$cae, con$claim_audit)
    )
  })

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

  # =========================================================================
  # SETTINGS: keys, cache, sessions
  # =========================================================================
  # The boxes start with the keys this session already has (a key file or
  # remembered keys may arrive before the Settings tab is first drawn).
  output$key_inputs <- renderUI({
    have <- isolate(rv$ui_keys)
    lapply(cfg$providers, function(p) {
      if (!isTRUE(p$needs_key)) return(NULL)
      passwordInput(paste0("key_", p$key_name), p$label, value = have[[p$key_name]] %||% "")
    })
  })
  # Keys typed, loaded from a file or remembered in the browser all go through
  # here, so the boxes, the session's keys and the remembered copy agree.
  # Messages name the providers, never the keys.
  keys_remember_on <- reactiveVal(FALSE)
  keys_store_send <- function(keys) keys_browser_send(session, keys)
  apply_user_keys <- function(keys) {
    before <- available_providers(cfg, isolate(rv$ui_keys) %||% list())
    rv$ui_keys <- keys
    for (p in cfg$providers) if (isTRUE(p$needs_key))
      updateTextInput(session, paste0("key_", p$key_name), value = keys[[p$key_name]] %||% "")
    # The key-file reload's rule: a provider that gained a key is ticked unless it
    # is opt-in (OpenAI, Claude, Perplexity, local); one that lost its key is
    # unticked; every other tick stays as the user left it. (Replacing the ticks
    # with every keyed provider re-ticked opt-in and unticked ones -- on every page
    # load once keys were remembered; bug check, 2026-12-25.)
    after <- available_providers(cfg, keys)
    cur <- isolate(input$active_providers) %||% character(0)
    updateCheckboxGroupInput(session, "active_providers",
                             selected = union(setdiff(cur, setdiff(before, after)), setdiff(setdiff(after, before), OPT_IN_PROVIDERS)))
    if (isTRUE(keys_remember_on())) keys_store_send(keys)
  }
  observeEvent(input$save_keys, {
    keys <- list()
    for (p in cfg$providers) {
      if (!isTRUE(p$needs_key)) next
      v <- input[[paste0("key_", p$key_name)]]
      if (!is.null(v) && nzchar(v)) keys[[p$key_name]] <- v
    }
    k <- keys_known(cfg, keys); ign <- attr(k, "ignored") %||% 0L; attr(k, "ignored") <- NULL
    apply_user_keys(k)
    showNotification(paste0("Using entered keys for this session.", if (isTRUE(keys_remember_on())) " They are remembered on this computer." else "",
                            if (ign) sprintf(" %d key%s skipped: a key has no spaces and is at most %d characters.", ign, if (ign == 1) " was" else "s were", KEYS_MAX_CHARS) else ""),
                     type = if (ign) "warning" else "message")
  })
  # A key file from the user's computer: read, then the uploaded copy deleted
  # at once (Shiny writes every upload to a temporary file on the app's computer).
  observeEvent(input$keys_file, {
    f <- input$keys_file
    path <- f$datapath[1] %||% ""
    on.exit(if (nzchar(path)) unlink(path), add = TRUE)
    if (!nzchar(path) || !file.exists(path)) return()
    if (isTRUE(file.size(path) > 64 * 1024)) { showNotification("That file is too large to be a key file.", type = "error"); return() }
    raw <- tryCatch(read_keys_file(path), error = function(e) NULL)
    k <- if (is.list(raw)) keys_known(cfg, raw) else structure(list(), ignored = 0L)
    ign <- attr(k, "ignored") %||% 0L; attr(k, "ignored") <- NULL
    if (!length(k)) {
      showNotification(paste0("No usable keys in that file. Each line should read provider=key, as in .secrets/keys.txt",
                              if (ign) sprintf(" (%d line%s not recognised).", ign, if (ign == 1) "" else "s") else "."), type = "error", duration = 10)
      return()
    }
    keys <- rv$ui_keys %||% list(); for (n in names(k)) keys[[n]] <- k[[n]]
    apply_user_keys(keys)
    log_event("INFO", paste0("Keys loaded from a file for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), "."))
    showNotification(paste0("Keys loaded for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), ".",
                            if (ign) sprintf(" %d line%s not recognised and skipped.", ign, if (ign == 1) "" else "s") else "",
                            if (isTRUE(keys_remember_on())) " They are remembered on this computer." else ""),
                     type = "message", duration = 8)
  })
  # Keys remembered in this browser, sent by the page when it connects.
  observeEvent(input$keys_remembered, {
    raw <- tryCatch(jsonlite::fromJSON(input$keys_remembered, simplifyVector = FALSE), error = function(e) NULL)
    k <- if (is.list(raw) && length(raw) && !is.null(names(raw))) keys_known(cfg, raw) else list()
    attr(k, "ignored") <- NULL
    keys_remember_on(TRUE)
    updateCheckboxInput(session, "keys_remember", value = TRUE)
    if (!length(k)) { keys_store_send(list()); return() }       # nothing usable: clear the stored copy
    keys <- k; ui <- rv$ui_keys %||% list(); for (n in names(ui)) keys[[n]] <- ui[[n]]   # keys typed this session win
    apply_user_keys(keys)
    showNotification(paste0("Keys remembered on this computer were loaded for: ", paste(keys_labels(cfg, names(k)), collapse = ", "), "."),
                     type = "message", duration = 6)
  })
  observeEvent(input$keys_remember, {
    on <- isTRUE(input$keys_remember)
    if (identical(on, keys_remember_on())) return()             # set by the page itself: nothing to do
    keys_remember_on(on)
    if (on) {
      keys_store_send(rv$ui_keys %||% list())
      showNotification(if (length(rv$ui_keys)) "These keys are now remembered on this computer, in this browser."
                       else "Keys you enter or load will be remembered on this computer, in this browser.", type = "message")
    } else {
      keys_store_send(list())
      showNotification("Remembered keys removed from this computer. The keys stay in use until you close the app.", type = "message")
    }
  }, ignoreInit = TRUE)

  key_test <- reactiveVal(NULL)
  credit_handled <- character(0)   # out-of-credits notes already acted on in this session

  # Ping every active provider; then DESELECT any whose key failed so a broken
  # provider can't silently poison a run. Shared by the sidebar button and the
  # Settings button.
  test_and_prune_keys <- function() {
    provs <- input$active_providers
    if (length(provs) == 0) {
      key_test(list(list(id = NA_character_, label = "", ok = FALSE, msg = "No active providers.")))
      return(invisible())
    }
    log_event("INFO", paste0("Test keys clicked: pinging ", length(provs), " active provider(s)."))
    ping <- list(list(role = "user", content = "Reply with just: OK"))
    res <- withProgress(message = "Testing keys...", value = 0, {
      lapply(seq_along(provs), function(i) {
        p <- provs[i]; incProgress(1 / length(provs), detail = provider_by_id(cfg, p)$label)
        key <- resolve_api_key(cfg, p, rv$ui_keys)
        bal <- tryCatch(provider_balance(provider_by_id(cfg, p), key), error = function(e) NULL)   # free, where offered
        r <- llm_chat(cfg, p, ping, key, max_tokens = 768, temperature = 0, reasoning_effort = NULL, use_cache = FALSE)
        log_event("API", paste0("key test | ", p, "/", r$model %||% "?", " | ",
                                if (isTRUE(r$ok)) "OK" else paste0("FAILED: ", r$error %||% "unknown error")))
        log_usage("key test", p, r$model, r$usage, r$cached)
        kind <- if (isTRUE(r$ok)) "" else provider_failure_kind(r$error)
        if (isTRUE(r$ok) && isTRUE(bal$ok) && isFALSE(bal$available)) kind <- "credits"      # answered, but the balance is spent
        if (identical(kind, "")) credit_clear(p)                                              # working again: forget an old flag
        list(id = p, label = provider_by_id(cfg, p)$label, ok = identical(kind, ""), kind = kind,
             balance = if (isTRUE(bal$ok)) bal$text else "",
             msg = if (identical(kind, "")) "working" else (r$error %||% "the balance is used up"))
      })
    })
    key_test(res)
    # What the test found is reported here; the watcher below need not repeat it.
    fl <- credit_flags(); credit_handled <<- unique(c(credit_handled, vapply(names(fl), function(p) credit_tag(p, fl[[p]]), "")))
    # Prune providers whose key did not work -- but not one that was only rate
    # limited: that passes, and the calls retry it.
    failing <- vapply(res, function(x) if (isTRUE(x$ok) || identical(x$kind, "rate_limit")) NA_character_ else (x$id %||% NA_character_), character(1))
    failing <- failing[!is.na(failing)]
    if (length(failing) > 0) {
      updateCheckboxGroupInput(session, "active_providers", selected = setdiff(provs, failing))
      # A failing provider used for meta calls is a problem too -- move it to a
      # working provider if one remains.
      working <- setdiff(provs, failing)
      if (input$meta_provider %in% failing && length(working) > 0) {
        updateSelectInput(session, "meta_provider", selected = working[1])
      }
      lbls <- vapply(failing, function(id) { x <- Filter(function(r) identical(r$id, id), res)[[1]]
        paste0(provider_by_id(cfg, id)$label, " (", PC_KINDS[[x$kind %||% "other"]] %||% "failed", ")") }, character(1))
      showNotification(paste0("Turned off: ", paste(lbls, collapse = ", "), "."), type = "warning", duration = 10)
    } else {
      showNotification("All active providers are working.", type = "message")
    }
    invisible()
  }
  observeEvent(input$test_keys, test_and_prune_keys())
  observeEvent(input$test_keys_sidebar, test_and_prune_keys())

  # Shared renderer for the test results (used in Settings and the sidebar).
  render_key_test <- function() {
    res <- key_test(); if (is.null(res)) return(NULL)
    tags$div(style = "margin-top:6px;", lapply(res, function(r) {
      bal <- if (nzchar(r$balance %||% "")) paste0(" (balance ", r$balance, ")") else ""
      if (isTRUE(r$ok)) tags$div(style = "color:#1a7f37;font-size:88%;", paste0("✓ ", r$label, ": ", r$msg, bal))
      else if (identical(r$kind, "rate_limit")) tags$div(style = "color:#9a6700;font-size:88%;", title = r$msg,
        paste0("\u26a0 ", r$label, ": rate limited just now (temporary) -- left on"))
      else tags$div(style = "color:#b00020;font-size:88%;", title = r$msg,
        paste0("✗ ", r$label, ": ", if (!is.null(r$kind) && nzchar(r$kind)) paste0(PC_KINDS[[r$kind]], " -- turned off", bal, ". ") else "",
               substr(r$msg, 1, 140)))
    }))
  }
  # A provider that ran out of credits during any work (a debate, a job, the
  # Workbench) is turned off, with a note saying so (R/provider_credits.R).
  # Only for the key that ran out: a session using another key for it is not affected.
  credit_turn_off <- function() {
    fl <- credit_flags(); if (!length(fl)) return(invisible())
    for (p in names(fl)) {
      f <- fl[[p]]; tag <- credit_tag(p, f)
      if (tag %in% credit_handled) next
      credit_handled <<- c(credit_handled, tag)
      if (nzchar(f$key_fp %||% "") && !identical(f$key_fp, pc_key_fp(resolve_api_key(cfg, p, rv$ui_keys)))) next
      provs <- isolate(input$active_providers) %||% character(0)
      lbl <- provider_by_id(cfg, p)$label %||% p
      log_event("WARN", paste0(lbl, " is out of credits: ", f$error))
      if (!p %in% provs) next
      working <- setdiff(provs, p)
      updateCheckboxGroupInput(session, "active_providers", selected = working)
      if (identical(isolate(input$meta_provider), p) && length(working)) updateSelectInput(session, "meta_provider", selected = working[1])
      showNotification(paste0(lbl, " has run out of credits, so it has been turned off. Its reply: \u201c", substr(f$error, 1, 160),
                              "\u201d. Add credits, then tick it again (or use Test keys and credits)."), type = "error", duration = NULL)
    }
    invisible()
  }
  observe({ invalidateLater(3000); credit_turn_off() })
  output$key_test_result <- renderUI(render_key_test())
  output$key_test_result_sidebar <- renderUI(render_key_test())
  observeEvent(input$clear_cache, { llm_cache_clear(); showNotification("Cache cleared.", type = "message") })
  output$cache_status <- renderText(paste0("Cache entries: ", llm_cache_size()))

  # Bumped after save/delete so the sessions table refreshes.
  sessions_refresh <- reactiveVal(0)
  sessions_meta <- reactive({ sessions_refresh(); list_session_meta() })

  output$sessions_table <- renderDT({
    m <- sessions_meta()
    if (nrow(m) == 0) {
      return(datatable(data.frame(Message = "No saved debates yet."),
                       rownames = FALSE, options = list(dom = "t")))
    }
    disp <- data.frame(Name = m$name, Topic = substr(m$topic, 1, 60), Saved = m$saved_at,
                       Rounds = m$rounds, Agents = m$agents,
                       `Cost $` = round(m$cost, 4),
                       check.names = FALSE, stringsAsFactors = FALSE)
    datatable(disp, selection = "single", rownames = FALSE,
              options = list(dom = "tp", pageLength = 6))
  })

  # ---- Root Cause tab (R/rca_engine.R) ---------------------------------------
  # Find the effects of the current debate, let the user edit and tick them,
  # analyse the ticked ones in the background. The result belongs to the debate
  # (saved with it, cleared by a new run) like the claim adjudication.
  rca_choices <- reactive({
    ch <- provider_choices(cfg)
    ch[ch %in% keyed_now() & !(ch %in% c("local", "gpt4all"))]
  })
  observe({
    ch <- rca_choices()
    cur <- isolate(input$rca_find_provider); mp <- isolate(input$meta_provider)
    updateSelectInput(session, "rca_find_provider", choices = ch,
                      selected = if (!is.null(cur) && cur %in% ch) cur else if (!is.null(mp) && mp %in% ch) mp else unname(ch[1]))
    d <- rca_default_roles(ch, cae_panel(), PROVIDER_PRIORITY, small = rca_small_context(cfg, unname(ch)))
    for (r in names(d)) {
      id <- paste0("rca_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else d[[r]])
    }
  })
  rca_find_model <- model_picker("rca_find_provider", "rca_find_model")
  # What the jobs read: the debate as it stands.
  # The Root Cause tab's own copy of the Topic / question (the user's request,
  # 2026-12-27). It is copied in whenever root cause work starts -- Find effects,
  # Add an effect, the Problem tab's symptoms -- unless the
  # user has typed their own wording there, which is kept until they press
  # "Use it here". It frames the AI calls and heads the report; empty means the
  # Topic / question itself.
  rca_topic_now <- function() { t <- trimws(rv$rca_topic %||% ""); if (nzchar(t)) return(t)
    if (rca_standalone(rv$rca)) { p <- rv$prob; return(if (prob_analysed(p)) trimws(p$analysis$statement %||% p$original %||% "") else "") }   # never the Planner's
    trimws(input$topic %||% "") }
  rca_topic_set <- function(t, manual = FALSE) {
    t <- trimws(t %||% ""); rv$rca_topic <- t; rv$rca_topic_manual <- isTRUE(manual)
    if (!identical(trimws(isolate(input$rca_topic) %||% ""), t)) updateTextAreaInput(session, "rca_topic", value = t)
    if (rca_present(isolate(rv$rca)) && !identical(isolate(rv$rca)$topic, rca_topic_now())) rv$rca$topic <- rca_topic_now()
  }
  rca_invoked <- function() {   # root cause work starting: copy the Topic / question in
    if (!rca_standalone(rv$rca) && (!isTRUE(rv$rca_topic_manual) || !nzchar(trimws(rv$rca_topic %||% "")))) rca_topic_set(input$topic)   # a standalone analysis keeps its own
    rca_topic_now()
  }
  rca_with_topic <- function(r) { if (rca_present(r)) r$topic <- rca_topic_now(); r }
  observeEvent(input$rca_topic, {
    v <- trimws(input$rca_topic %||% "")
    if (identical(v, trimws(rv$rca_topic %||% ""))) return()   # our own update coming back
    rv$rca_topic <- v
    rv$rca_topic_manual <- nzchar(v) && !identical(v, trimws(input$topic %||% ""))
  }, ignoreInit = TRUE)
  observeEvent(input$rca_topic_copy, rca_topic_set(input$topic))
  output$rca_topic_note <- renderUI({
    if (rca_standalone(rv$rca)) return(p(class = "small text-muted", style = "margin:-6px 0 10px 0;",
      "Standalone analysis: its own topic (the Planner's Topic / question is not used)", if (!nzchar(trimws(rv$rca_topic %||% "")) && prob_analysed(rv$prob)) "; empty, so the Problem tab's statement is used." else "."))
    mine <- trimws(rv$rca_topic %||% ""); main <- trimws(input$topic %||% "")
    note <- function(cls, ...) p(class = paste("small", cls), style = "margin:-6px 0 10px 0;", ...)
    if (!nzchar(mine) && !nzchar(main)) return(note("text-muted", "No topic yet: type it here, or set the Topic / question on the Planner tab."))
    if (!nzchar(mine)) return(note("text-muted", "Empty, so the Topic / question (Planner tab) is used. ", actionLink("rca_topic_copy", "Copy it here")))
    if (identical(mine, main)) return(note("text-muted", icon("link"), " Same as the Topic / question (Planner tab)."))
    note("text-warning", if (isTRUE(rv$rca_topic_manual)) "Your own wording: kept when root cause work starts elsewhere. "
                         else "Differs from the Topic / question (Planner tab). ",
         if (nzchar(main)) tagList(paste0("The Planner's topic is \u201c", main, "\u201d. "), actionLink("rca_topic_copy", "Use it here"))
         else "The Topic / question on the Planner tab is empty.")
  })
  # What the analysis reads. A standalone analysis ignores the loaded debate: its own material and
  # the Problem tab's definition only. A debate analysis reads the debate, and any material too.
  rca_state_now <- function() { r <- rv$rca; alone <- rca_standalone(r) || (!rca_present(r) && !length(rv$history))
    list(topic = rca_topic_now(), problem_details = if (alone) "" else input$problem_details %||% "",
         debate_id = if (alone) "" else rv$debate_id %||% "", history = if (alone) list() else rv$history,
         consensus = if (alone) NULL else rv$consensus, cae = if (!alone && cae_present(rv$cae)) rv$cae else NULL,
         documents = if (rca_present(r)) r$documents %||% list() else list(), origin = if (alone) "standalone" else "debate",
         problem_text = if (alone && prob_analysed(rv$prob)) prob_definition_text(rv$prob) else "") }
  # A new store: from the debate when there is one, else standalone.
  rca_fresh <- function(standalone = !length(rv$history)) rca_new("", if (standalone) "" else rv$debate_id %||% "", origin = if (standalone) "standalone" else "debate")
  rca_store <- function() rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
  rca_tb <- reactive(rca_effects_table(if (rca_present(rv$rca)) rv$rca else rca_new(), rv$cae))
  output$rca_origin_note <- renderUI({
    r <- rv$rca; nm <- if (rca_present(r) && nzchar(r$name %||% "")) paste0(" Saved as \u201c", r$name, "\u201d.") else ""
    if (rca_standalone(r)) return(div(class = "gate-box", style = "margin:6px 0 10px 0;", tags$p(class = "small", style = "margin:0;", icon("circle-info"),
      tags$b(" Standalone analysis."), " It works from its own material, your facts and the Problem tab's definition -- not from the loaded debate -- and running a debate leaves it as it is.", nm)))
    if (rca_present(r)) return(p(class = "small text-muted", style = "margin:6px 0 10px 0;", icon("link"), " From the current debate",
      if (nzchar(r$debate_id %||% "")) paste0(" (", r$debate_id, ")") else "", "; a new debate run replaces it unless it is saved.", nm))
    p(class = "small text-muted", style = "margin:6px 0 10px 0;", if (length(rv$history)) "It will work from the current debate; press New standalone analysis to work without it."
      else "No debate loaded: the analysis will be standalone.")
  })
  # ---- the analysis's material (documents, pasted text, data) ----
  rca_docs_tb <- reactive({ r <- rv$rca; d <- if (rca_present(r)) r$documents %||% list() else list()
    data.frame(ID = names(d) %||% character(0), Title = vapply(d, function(x) x$title, ""),
               Kind = vapply(d, function(x) if (identical(x$kind, "data")) "data (summarised)" else "text", ""),
               Size = vapply(d, function(x) if (identical(x$kind, "data")) "" else paste0(format(x$chars, big.mark = ","), " characters", if (isTRUE(x$cut)) " (cut)" else ""), ""),
               Verified = vapply(d, function(x) if (isTRUE(x$verified)) "yes" else "no", ""), stringsAsFactors = FALSE, check.names = FALSE) })
  output$rca_docs_table <- DT::renderDT({ tb <- rca_docs_tb()
    if (!nrow(tb)) return(DT::datatable(data.frame(Material = "None yet."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(tb, rownames = FALSE, selection = "multiple", options = list(dom = "tp", pageLength = 8)) })
  rca_docs_selected <- function() { tb <- rca_docs_tb(); s <- input$rca_docs_table_rows_selected
    s <- s[s >= 1 & s <= nrow(tb)]; if (length(s)) tb$ID[s] else character(0) }
  rca_add_docs <- function(docs) { r <- rca_store(); for (d in docs) { r <- rca_add_doc(r, d); attr(r, "id") <- NULL }; rv$rca <- r }
  observeEvent(input$rca_files, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    f <- input$rca_files; req(f); got <- list(); msgs <- character(0)
    for (k in seq_len(nrow(f))) { nm <- f$name[k]; ext <- tolower(tools::file_ext(nm))
      d <- tryCatch(if (ext == "csv") rca_read_csv(f$datapath[k], nm) else {
          t <- read_document_text(f$datapath[k], nm); if (!isTRUE(t$ok)) stop(t$error %||% "unreadable"); rca_doc(nm, t$text, file = nm) },
        error = function(e) { msgs <<- c(msgs, paste0(nm, ": ", conditionMessage(e))); NULL })
      if (!is.null(d)) { got <- c(got, list(d))
        if (isTRUE(d$cut)) msgs <- c(msgs, sprintf("%s is long: its first %s characters are used", nm, format(RCA_DOC_MAX_CHARS, big.mark = ","))) } }
    if (length(got)) { rca_add_docs(got); log_event("INFO", sprintf("Root cause: %d file(s) added to the material.", length(got)))
      showNotification(sprintf("%d file%s added to the material.", length(got), if (length(got) == 1) "" else "s"), type = "message") }
    if (length(msgs)) showNotification(paste(msgs, collapse = " | "), type = "warning", duration = 12)
  })
  observeEvent(input$rca_paste_add, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    txt <- trimws(input$rca_paste %||% ""); if (!nzchar(txt)) return(showNotification("Paste some text first.", type = "warning"))
    ttl <- trimws(input$rca_paste_title %||% ""); if (!nzchar(ttl)) ttl <- paste("Pasted text", length(rv$rca$documents %||% list()) + 1L)
    rca_add_docs(list(rca_doc(ttl, txt)))
    updateTextAreaInput(session, "rca_paste", value = ""); updateTextInput(session, "rca_paste_title", value = "")
    showNotification("Text added to the material.", type = "message")
  })
  rca_docs_act <- function(fun, msg) { if (rca_busy() || !rca_present(rv$rca)) return(); ids <- rca_docs_selected()
    if (!length(ids)) return(showNotification("Select documents in the Material table first.", type = "warning"))
    rv$rca <- fun(rv$rca, ids); showNotification(sprintf(msg, length(ids)), type = "message") }
  observeEvent(input$rca_docs_verify, rca_docs_act(function(r, ids) rca_set_verified(r, ids, TRUE), "%d marked as verified: their passages count as reliable evidence."))
  observeEvent(input$rca_docs_unverify, rca_docs_act(function(r, ids) rca_set_verified(r, ids, FALSE), "%d marked as not verified."))
  observeEvent(input$rca_docs_remove, rca_docs_act(rca_remove_doc, "%d removed from the material."))
  # ---- save, open, delete, start anew ----
  observeEvent(input$rca_save, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    r <- rv$rca
    if (!rca_present(r) || (!length(r$effects) && !length(r$documents %||% list()))) return(showNotification("Nothing to save yet: add material or effects first.", type = "warning"))
    nm <- trimws(input$rca_save_name %||% "")
    fsv <- tryCatch(rca_save(rca_with_topic(r), if (nzchar(nm)) nm else NULL), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(fsv)) return()
    r$name <- attr(fsv, "name"); r$saved_at <- Sys.time(); rv$rca <- r; rca_saved_rev(rca_saved_rev() + 1)
    updateTextInput(session, "rca_save_name", value = attr(fsv, "name"))
    showNotification(sprintf("%s \u201c%s\u201d.", if (isTRUE(attr(fsv, "replaced"))) "Saved over" else "Saved as", attr(fsv, "name")), type = "message")
  })
  observeEvent(input$rca_load, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    fl <- input$rca_saved %||% ""; if (!nzchar(fl)) return(showNotification("No saved analysis chosen.", type = "warning"))
    r <- tryCatch(rca_load(fl), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }); if (is.null(r)) return()
    # one made from a debate that is not loaded now works on its own (its claim links point at that debate)
    if (!rca_standalone(r) && !identical(r$debate_id %||% "", rv$debate_id %||% "")) {
      r$origin <- "standalone"; r$notes <- c(r$notes, "Opened without the debate it came from: it works as a standalone analysis.") }
    rv$rca <- r; rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL
    rca_topic_set(r$topic %||% "", manual = TRUE); updateTextInput(session, "rca_save_name", value = r$name %||% "")
    log_event("INFO", sprintf("Root cause: opened the saved analysis \u201c%s\u201d.", r$name %||% "?"))
    showNotification(sprintf("Opened \u201c%s\u201d: %d effect(s), %d analysed.", r$name %||% "?", length(r$effects), length(r$analyses)), type = "message")
  })
  observeEvent(input$rca_delete, {
    d <- rca_saved_now(); fl <- input$rca_saved %||% ""
    if (!nzchar(fl) || !fl %in% d$file) return(showNotification("No saved analysis chosen.", type = "warning"))
    showModal(modalDialog(title = "Delete a saved root cause analysis",
      sprintf("Delete \u201c%s\u201d, with its %d effect(s) and %d document(s)? This cannot be undone.", d$name[d$file == fl][1], d$effects[d$file == fl][1], d$documents[d$file == fl][1]),
      footer = tagList(modalButton("Cancel"), actionButton("rca_delete_ok", "Delete", class = "btn-danger"))))
  })
  observeEvent(input$rca_delete_ok, { removeModal(); fl <- input$rca_saved %||% ""
    if (isTRUE(rca_delete(fl))) { rca_saved_rev(rca_saved_rev() + 1); showNotification("Deleted.", type = "message") }
    else showNotification("Could not delete it.", type = "error") })
  rca_start_new <- function() {
    rv$rca <- rca_fresh(standalone = TRUE); rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL
    rca_topic_set("", manual = TRUE); updateTextInput(session, "rca_save_name", value = "")
    showNotification("A new standalone analysis: add material, the Problem tab's symptoms or effects of your own.", type = "message") }
  observeEvent(input$rca_new_standalone, {
    if (rca_busy()) return(showNotification("Wait for the root cause job to finish.", type = "warning"))
    r <- rv$rca
    if (rca_present(r) && (length(r$effects) || length(r$documents %||% list())) && !nzchar(r$name %||% ""))
      return(showModal(modalDialog(title = "Start a new standalone analysis",
        "The open analysis is not saved. Close it and start anew? (Save it first to keep it: Save this analysis as.)",
        footer = tagList(modalButton("Cancel"), actionButton("rca_new_ok", "Start anew", class = "btn-primary")))))
    rca_start_new()
  })
  observeEvent(input$rca_new_ok, { removeModal(); rca_start_new() })
  rca_saved_rev <- reactiveVal(0)
  rca_saved_now <- reactive({ rca_saved_rev(); rca_list() })
  observe({ d <- rca_saved_now()
    updateSelectInput(session, "rca_saved", choices = if (nrow(d)) stats::setNames(d$file, sprintf("%s (%d effects, %s)", d$name, d$effects, d$saved)) else c("(none saved)" = "")) })
  # The ticked effects, kept by ID: a row number would point at another effect
  # once one above it is removed.
  observeEvent(input$rca_table_rows_selected, {
    tb <- rca_tb(); s <- input$rca_table_rows_selected %||% integer(0)
    rv$rca_sel_ids <- tb$ID[s[s >= 1 & s <= nrow(tb)]]
  }, ignoreNULL = FALSE)
  rca_selected <- reactive({ tb <- rca_tb(); tb$ID[tb$ID %in% (rv$rca_sel_ids %||% character(0))] })
  rca_busy <- function() {
    if (!job_running("rca")) return(FALSE)
    showNotification("Wait for the root cause job to finish (or cancel it) before changing the effects.", type = "warning")
    TRUE
  }
  # The job's status line and progress bar sit under the step that started it
  # (the user's request, 2026-12-24): find under step 1, analyse under step 3,
  # a search started from the results view under its button.
  rca_status_at <- function(where) renderUI(if (identical(rv$rca_job_where %||% "run", where)) job_status_ui("rca", "Root cause analysis"))
  output$rca_job_status_find <- rca_status_at("find")
  output$rca_job_status_run <- rca_status_at("run")
  output$rca_job_status_search <- rca_status_at("search")
  observeEvent(input$cancel_job_rca, {
    lab <- isolate(jobs$list[["rca"]])$label %||% "Root cause analysis"
    job_cancel("rca"); showNotification(paste(lab, "stopped."), type = "message") })

  output$rca_find_estimate <- renderUI({
    st <- rca_state_now(); alone <- identical(st$origin, "standalone")
    if (!rca_has_material(st)) return(span(class = "text-muted small", " No debate yet, and no material or Problem tab definition: add documents or text above, define the problem, or run or load a debate."))
    prov <- input$rca_find_provider %||% ""
    if (!nzchar(prov)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- rca_estimate_find(st, cfg, prov, rca_find_model())
    span(class = "small", sprintf(" One AI call on %s, about $%.3f.", e$model, e$high), if (alone) span(class = "text-muted", " It reads the material and the Problem tab's definition."),
         if (!alone && is.null(rv$consensus)) span(class = "text-muted", " No consensus yet: the transcript is read instead -- generate the consensus first for a better list."),
         if (!alone && !cae_present(rv$cae)) span(class = "text-muted", " The debate is not adjudicated, so the Evidence column cannot say which effects are supported."),
         if (rca_present(rv$rca) && length(rv$rca$effects)) span(class = "text-muted", " Running again replaces the effects found before, with their analyses; the ones you added or edited are kept."),
         if (rca_present(rv$rca) && !is.null(rv$rca$finder$cost)) span(class = "text-muted", paste0(" Last run: ", rca_cost_line(rv$rca$finder$cost), ".")))
  })
  observeEvent(input$rca_find, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    if (!rca_has_material(rca_state_now())) { return(step_block("There is nothing to read yet.",
      c("Material (above): add documents, pasted text or a CSV of occurrences", "or define the problem on the Problem tab",
        "or run or load a debate", "or add effects yourself (Add an effect)"))) }
    prov <- input$rca_find_provider %||% ""
    if (!nzchar(prov)) { showNotification("Choose a provider that has a key.", type = "warning"); return() }
    sec <- bg_keys(resolve_api_key(cfg, prov, rv$ui_keys), meta_fallbacks(prov))
    rca_invoked()
    r <- rca_with_topic(rv$rca); if (rca_present(r)) { r$usage <- list(); r$notes <- character(0) }
    args <- list(state = rca_state_now(), cfg = cfg, provider = prov, api_key = sec$api_key, model = rca_find_model(),
                 fallbacks = sec$fallbacks, language = input$language %||% "", rca = r)
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", paste0("Root cause: finding the effects of the debate with ", prov, "."))
    if (job_start("rca", "rca_job_find", args, sec$secrets, label = "Root cause: find effects",
                  on_done = function(js) rca_apply(js, token, "find", cae_then = cae_then))) rv$rca_job_where <- "find"
  })
  # Apply a finished job. A result for an older debate is discarded; a failed
  # job leaves the effects as they were.
  rca_apply <- function(js, token, what, ids = character(0), cae_then = NULL) {
    if (!identical(token, rv$debate_token) && !rca_standalone(rv$rca)) { log_event("INFO", "Root cause result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else
      list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list(), notes = character(0))
    record_job_usage("rca", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Root cause: ", n))
    # The job's own ledger rows: what each analysis (and the finder) cost, by role.
    jrows <- tryCatch({ job <- job_last[["rca"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    what_lab <- switch(what, find = "Finding effects", search = "Evidence search", "Root cause analysis")
    if (!isTRUE(r$ok) || !rca_present(r)) {
      log_event("ERROR", paste0(what_lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(what_lab, " failed: ", r$error %||% "?"), type = "error"); return(invisible())
    }
    if (identical(what, "find") && is.list(r$finder)) r$finder$cost <- rca_cost(jrows, r$usage, cfg)
    # The claims were adjudicated again while the job ran (new claim ids): link
    # the effects to them by text, as a re-adjudication does to the stored effects.
    if (cae_present(rv$cae) && !identical(cae_then, rv$cae)) {
      r <- rca_relink_claims(r, rv$cae); attr(r, "relinked") <- NULL
    }
    r$usage <- list()                                     # in the ledger already
    if (identical(what, "find")) {
      rv$rca <- r; rv$rca_edit <- NULL
      showNotification(sprintf("%d effects listed. Tick the ones to analyse.", length(r$effects)), type = "message")
      return(invisible())
    }
    for (id in ids) {
      a <- r$analyses[[id]]; if (is.null(a)) next
      prev <- isolate(rv$rca)$analyses[[id]]
      rows <- if (is.data.frame(jrows)) jrows[jrows$agent == id, , drop = FALSE] else NULL
      new_use <- if (identical(what, "search")) utils::tail(a$usage %||% list(), max(0, length(a$usage) - length(prev$usage %||% list())))
                 else a$usage %||% list()
      cost <- rca_cost(rows, new_use, cfg)
      a$cost <- if (identical(what, "search")) rca_cost_add(prev$cost, cost) else cost
      r$analyses[[id]] <- a
      for (n in a$notes %||% character(0)) log_event("WARN", paste0("Root cause ", id, ": ", n))
      if (!isTRUE(a$ok)) log_event("ERROR", paste0("Root cause ", id, " failed: ", a$error %||% "?"))
    }
    done <- ids[vapply(ids, function(i) isTRUE(r$analyses[[i]]$ok), NA)]
    rv$rca_focus <- if (length(done)) done[1] else ids[1]   # shown first in the results picker
    rv$rca <- r
    showNotification(sprintf("%s: %d of %d effects %s.%s", what_lab, length(done), length(ids), if (identical(what, "search")) "searched" else "analysed",
                             if (length(done) < length(ids)) " See the Run log for the failures." else ""),
                     type = if (length(done)) "message" else "error")
  }

  output$rca_table <- DT::renderDT({
    tb <- rca_tb()
    if (!nrow(tb)) return(DT::datatable(data.frame(Message = if (length(rv$history) && !rca_standalone(rv$rca)) "No effects yet: press Find effects, or add one."
                                                   else "No effects yet: add material and press Find effects, add the Problem tab's symptoms, or add an effect yourself."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(tb, rownames = FALSE, selection = list(mode = "multiple", selected = which(tb$ID %in% (isolate(rv$rca_sel_ids) %||% character(0)))),
                  options = list(dom = "tp", pageLength = 15))
  })
  output$rca_csv <- downloadHandler(filename = function() out_filename("Effects", "csv"),
                                    content = function(file) utils::write.csv(rca_tb(), file, row.names = FALSE))
  observeEvent(input$rca_table_row_last_clicked, {
    tb <- rca_tb(); i <- input$rca_table_row_last_clicked
    if (length(i) == 1 && i >= 1 && i <= nrow(tb)) rv$rca_edit <- tb$ID[i]
  })
  observeEvent(input$rca_add, {
    if (rca_busy()) return()
    if (!rca_present(rv$rca)) rv$rca <- rca_fresh()   # no debate needed: a standalone analysis starts here
    rca_invoked()
    rv$rca_edit <- ".new"
  })
  # Drawn when it opens (rv$rca_edit), not each time the store changes -- a job
  # finishing would otherwise wipe what the user is typing.
  output$rca_editor <- renderUI({
    id <- rv$rca_edit; if (is.null(id)) return(NULL)
    new <- identical(id, ".new")
    r0 <- isolate(rv$rca); cae0 <- isolate(rv$cae)
    e <- if (new) rca_effect("", origin = "added") else if (rca_present(r0)) r0$effects[[id]] else NULL
    if (is.null(e)) return(NULL)
    ctx <- if (!new) {
      bits <- c(if (length(e$raised_by)) paste0("Raised by ", paste(e$raised_by, collapse = ", "),
                                                if (length(e$rounds)) paste0(" (round ", paste(e$rounds, collapse = ", "), ")") else ""),
                if (nzchar(e$quote)) paste0("\u201c", e$quote, "\u201d"),
                if (length(e$suggested_causes)) paste0("Causes suggested: ", paste(e$suggested_causes, collapse = "; ")),
                if (length(e$claim_ids)) paste0("Claims: ", paste(e$claim_ids, collapse = ", "), " (", rca_evidence_status(e, cae0), ")"),
                if (length(e$related_to)) paste0("Linked effects: ", paste(e$related_to, collapse = ", ")))
      if (length(bits)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(bits), collapse = "<br>")))
    }
    card(card_header(if (new) "New effect" else paste("Edit", id)), card_body(
      textAreaInput("rca_ed_statement", "Effect -- what happens, not why", value = e$statement, rows = 2, width = "100%"),
      layout_columns(col_widths = c(4, 4, 4),
        { ks <- rca_kinds_for(rca_standalone(r0)); selectInput("rca_ed_kind", "Kind", choices = stats::setNames(names(ks), ks), selected = if (e$kind %in% names(ks)) e$kind else "observed") },
        selectInput("rca_ed_severity", "Severity", choices = RCA_SEVERITIES, selected = e$severity),
        div()),
      textAreaInput("rca_ed_facts", "Facts you know about it, one per line: where, when and to whom it happens -- and where it does not",
                    value = paste(e$facts, collapse = "\n"), rows = 4, width = "100%"),
      # IS / IS NOT (Kepner-Tregoe): a true cause explains why the effect is here and not there.
      tags$details(open = if (length(e$isnot %||% list())) NA else NULL, style = "margin-bottom:8px;",
        tags$summary(class = "small", tags$b("IS / IS NOT"), " -- where the effect happens and where it does not (a true cause must explain the difference)"),
        if (length(r0$contrasts)) tags$p(class = "small text-muted", style = "margin:4px 0;", "Contrasts in the material (for IS NOT): ", paste(r0$contrasts, collapse = "; ")),
        lapply(names(RCA_ISNOT_DIMS), function(d) layout_columns(col_widths = c(2, 5, 5),
          tags$div(class = "small", style = "padding-top:0.5rem;", tags$b(RCA_ISNOT_DIMS[[d]])),
          textInput(paste0("rca_isnot_", d, "_is"), NULL, value = e$isnot[[d]]$is %||% "", placeholder = "it IS ...", width = "100%"),
          textInput(paste0("rca_isnot_", d, "_not"), NULL, value = e$isnot[[d]]$not %||% "", placeholder = "it is NOT ... (where it could be, but is not)", width = "100%")))),
      ctx,
      div(actionButton("rca_ed_save", "Save", class = "btn-sm btn-primary"),
          actionButton("rca_ed_close", "Close", class = "btn-sm"),
          if (!new) actionButton("rca_ed_remove", "Remove this effect", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$rca_ed_save, {
    id <- rv$rca_edit; if (is.null(id) || rca_busy()) return()
    st <- trimws(input$rca_ed_statement %||% "")
    if (!nzchar(st)) { showNotification("Write the effect first.", type = "warning"); return() }
    facts <- strsplit(input$rca_ed_facts %||% "", "\n", fixed = TRUE)[[1]]
    r <- rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
    if (identical(id, ".new")) {
      r <- rca_add_effect(r, rca_effect(st, input$rca_ed_kind, input$rca_ed_severity, facts = facts, origin = "added"))
      rv$rca_edit <- attr(r, "id"); attr(r, "id") <- NULL
    } else {
      r <- tryCatch(rca_edit_effect(r, id, st, input$rca_ed_kind, input$rca_ed_severity, facts), error = function(e) {
        showNotification(conditionMessage(e), type = "warning"); NULL })
      if (is.null(r)) return()
    }
    isn <- lapply(stats::setNames(names(RCA_ISNOT_DIMS), names(RCA_ISNOT_DIMS)), function(d)
      list(is = input[[paste0("rca_isnot_", d, "_is")]] %||% "", not = input[[paste0("rca_isnot_", d, "_not")]] %||% ""))
    eid <- if (identical(id, ".new")) rv$rca_edit else id
    if (!is.null(r$effects[[eid]])) r <- rca_set_isnot(r, eid, isn)
    rv$rca <- r
    showNotification("Effect saved.", type = "message")
  })
  observeEvent(input$rca_ed_close, rv$rca_edit <- NULL)
  observeEvent(input$rca_ed_remove, {
    id <- rv$rca_edit; if (is.null(id) || rca_busy() || !rca_present(rv$rca)) return()
    rv$rca <- rca_remove_effect(rv$rca, id); rv$rca_edit <- NULL
    showNotification(paste(id, "removed."), type = "message")
  })

  rca_roles_now <- function() list(analyst = input$rca_analyst %||% "", challenger = input$rca_challenger %||% "",
                                   judge = input$rca_judge %||% "")
  # The judge's model: the provider's fast model unless the user picks another
  # ("(thinks: slow)" marks the thinking ones).
  rca_judge_model <- model_picker("rca_judge", "rca_judge_model")
  rca_judge_label <- function() paste0(input$rca_judge %||% "", if (!is.null(rca_judge_model())) paste0(" / ", rca_judge_model()) else "")
  # The evidence searcher: Perplexity when it has a key (no fallback -- a model
  # without web search would invent sources).
  rca_searcher_ok <- function() any(RCA_SEARCHERS %in% keyed_now())
  rca_searcher <- function() { p <- intersect(RCA_SEARCHERS, keyed_now())[1]
    list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = list()) }
  rca_job_roles <- function(rl, search) {
    roles <- lapply(rl, function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys),
                                         fallbacks = meta_fallbacks(p)))
    roles$judge$model <- rca_judge_model()
    if (isTRUE(search)) roles$searcher <- rca_searcher()
    roles
  }
  output$rca_run_estimate <- renderUI({
    ids <- rca_selected()
    if (!length(ids)) return(p(class = "text-muted small", "Tick the effects to analyse in the table above."))
    rl <- rca_roles_now()
    if (!all(nzchar(unlist(rl)))) return(p(class = "text-danger small", "Choose a provider for each role (each needs a key)."))
    n <- min(length(ids), RCA_MAX_SEND)
    search <- isTRUE(input$rca_search) && rca_searcher_ok()
    er <- lapply(rl, function(p) list(provider = p)); if (search) er$searcher <- list(provider = intersect(RCA_SEARCHERS, keyed_now())[1])
    er$judge$model <- rca_judge_model()
    jm <- rca_judge_model() %||% meta_default_model(cfg, rl$judge); thinks <- rca_role_thinks(cfg, er$judge)
    e <- rca_estimate(n, cfg, er, search = search)
    unsure <- ids[vapply(ids, function(i) rca_needs_confirming(rv$rca$effects[[i]], rv$cae), NA)]
    tagList(
      p(class = "small", sprintf("%d effect%s: %d AI calls, roughly $%.2f-$%.2f.", n, if (n == 1) "" else "s", e$calls, e$low, e$high),
        if (length(ids) > RCA_MAX_SEND) span(class = "text-danger", sprintf(" Only the first %d ticked will be analysed.", RCA_MAX_SEND)),
        if (length(unique(unlist(rl))) < 3) span(class = "text-muted", " Two roles on the same provider weakens the challenge."),
        if (rl$judge %in% cae_panel()) span(class = "text-muted", " The judge sat on the debate's panel: it weighs its own side's reasoning."),
        if (length(rca_small_context(cfg, rl$judge))) span(class = "text-danger", sprintf(
          " The judge (%s) has a small context window: the evidence pack may not fit%s -- choose one with a larger window.",
          rl$judge, if (search) ", above all with the evidence search" else "")),
        if ("perplexity" %in% unlist(rl)) span(class = "text-muted", " Perplexity searches the web on every call (a fee per call; less reproducible)."),
        if (search) span(class = "text-muted", sprintf(" Includes the evidence search (up to %d causes per effect); it takes a minute or two per effect.", RCA_SEARCH_CAUSES)),
        if (isTRUE(input$rca_search) && !rca_searcher_ok()) span(class = "text-danger", " The evidence search needs a Perplexity key (Settings): it will be skipped."),
        if (thinks) span(class = "text-muted", " The judge's model thinks: about 1-2 minutes per judgement, and its reasoning is billed as output."),
        if (thinks && !rca_think_room(cfg, rl$judge, jm)) span(class = "text-danger", sprintf(
          " %s caps replies at %s tokens: the reasoning may leave too little room for a long judgement (it then falls to the fallbacks).",
          rl$judge, format(provider_by_id(cfg, rl$judge)$max_tokens, big.mark = ",")))),
      if (length(unsure)) p(class = "small text-warning", paste0(paste(unsure, collapse = ", "),
        ": an observed problem the debate's evidence does not support -- confirm it is real, or add the facts you know, before relying on the analysis.")),
      if (any(ids %in% names(rv$rca$analyses))) p(class = "small text-muted", "Analysing again replaces the earlier analysis of those effects."))
  })
  observeEvent(input$rca_run, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    ids <- utils::head(rca_selected(), RCA_MAX_SEND)
    if (!length(ids)) { showNotification("Tick at least one effect.", type = "warning"); return() }
    rl <- rca_roles_now()
    if (!all(nzchar(unlist(rl)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    search <- isTRUE(input$rca_search) && rca_searcher_ok()
    sec <- bg_keys_roles(rca_job_roles(rl, search))
    r <- rca_with_topic(rv$rca); r$usage <- list(); r$notes <- character(0)
    args <- list(rca = r, state = rca_state_now(), cfg = cfg, roles = sec$roles, ids = ids, language = input$language %||% "",
                 search = search, mailto = input$cae_crossref_email %||% "")
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", sprintf("Root cause analysis started: %s (analyst %s, challenger %s, judge %s%s).",
                              paste(ids, collapse = ", "), rl$analyst, rl$challenger,
                              rca_judge_label(),
                              if (search) ", then an evidence search" else ""))
    if (job_start("rca", "rca_job_analyse", args, sec$secrets, label = "Root cause analysis",
                  on_done = function(js) rca_apply(js, token, "analyse", ids, cae_then))) rv$rca_job_where <- "run"
  })

  # Results: one effect at a time, chosen in the picker (the user's preference,
  # 2026-12-24, over one panel per effect). The picker says how many effects
  # were analysed and each entry carries its verdict, so none is missed.
  observe({
    r <- rv$rca
    ids <- if (rca_present(r)) names(r$analyses) %||% character(0) else character(0)   # names(list()) is NULL
    ids <- ids[order(ids)]
    labs <- vapply(ids, function(i) { a <- r$analyses[[i]]
      verdict <- if (!isTRUE(a$ok)) "failed" else if (isTRUE(a$established)) paste("root cause", a$root_cause_id %||% "found")
                 else "no root cause established yet"
      if (isTRUE(a$stale)) verdict <- paste0(verdict, if (identical(a$stale_why, "material")) " (material changed since: analyse again)" else " (effect edited since: analyse again)")
      paste0(i, ": ", substr(r$effects[[i]]$statement %||% a$statement %||% "", 1, 70), " \u2014 ", verdict) }, "")
    focus <- isolate(rv$rca_focus); cur <- isolate(input$rca_view_id)
    sel <- if (!is.null(focus) && focus %in% ids) focus else if (!is.null(cur) && cur %in% ids) cur else if (length(ids)) ids[1] else NULL
    if (!is.null(focus)) rv$rca_focus <- NULL
    updateSelectInput(session, "rca_view_id", choices = stats::setNames(ids, labs), selected = sel,
                      label = if (length(ids) > 1) sprintf("Effect (%d analysed \u2014 choose one)", length(ids)) else "Effect")
  })
  output$rca_view <- renderUI({
    r <- rv$rca; id <- input$rca_view_id %||% ""
    if (!rca_present(r) || !nzchar(id) || is.null(r$analyses[[id]]))
      return(p(class = "text-muted", "No analysis yet: tick effects above and press 'Analyse ticked effects'."))
    a <- r$analyses[[id]]
    tagList(
      if (isTRUE(a$ok)) {
        e <- if (rca_searcher_ok()) rca_estimate(1, cfg, list(judge = list(provider = input$rca_judge %||% "", model = rca_judge_model()),
                                                             searcher = list(provider = intersect(RCA_SEARCHERS, keyed_now())[1])),
                                                 search = TRUE, analyse = FALSE)
        div(class = "small", style = "margin-bottom:6px;",
            actionButton("rca_search_one", if (is.null(a$search)) "Search evidence for this effect" else "Search again",
                         icon = icon("magnifying-glass"), class = "btn-sm btn-outline-primary"),
            if (!rca_searcher_ok()) span(class = "text-danger", " Needs a Perplexity key (Settings).")
            else span(class = "text-muted", sprintf(" Up to %d causes, %d AI calls, roughly $%.2f-$%.2f; the judge (%s) then weighs the causes again.",
                                                    RCA_SEARCH_CAUSES, e$calls, e$low, e$high, rca_judge_label())),
            uiOutput("rca_job_status_search"))
      },
      div(class = "rca-result", HTML(rca_analysis_html(r$effects[[id]] %||% list(), a))))
  })
  observeEvent(input$rca_search_one, {
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    id <- input$rca_view_id %||% ""
    if (!rca_present(rv$rca) || !isTRUE(rv$rca$analyses[[id]]$ok)) { showNotification("Analyse the effect first.", type = "warning"); return() }
    if (isTRUE(rv$rca$analyses[[id]]$stale)) {   # its causes were proposed for the old wording
      showNotification("The effect was edited after its analysis: analyse it again before searching.", type = "warning"); return() }
    if (!rca_searcher_ok()) { showNotification("The evidence search needs a Perplexity key (Settings).", type = "warning"); return() }
    rl <- rca_roles_now()
    if (!nzchar(rl$judge)) { showNotification("Choose a judge provider.", type = "warning"); return() }
    sec <- bg_keys_roles(rca_job_roles(rl, TRUE))
    r <- rca_with_topic(rv$rca); r$usage <- list(); r$notes <- character(0)
    args <- list(rca = r, state = rca_state_now(), cfg = cfg, roles = sec$roles, ids = id, language = input$language %||% "",
                 mailto = input$cae_crossref_email %||% "")
    token <- rv$debate_token; cae_then <- rv$cae
    log_event("INFO", paste0("Root cause: searching for evidence on ", id, " (judge ", rca_judge_label(), ")."))
    if (job_start("rca", "rca_job_search", args, sec$secrets, label = "Root cause: evidence search",
                  on_done = function(js) rca_apply(js, token, "search", id, cae_then))) rv$rca_job_where <- "search"
  })
  output$rca_pdf <- downloadHandler(
    filename = function() out_filename("Root cause", "pdf"),
    content = function(file) {
      ensure_writable(file)
      r <- rca_with_topic(rv$rca)
      pdf_or_text(file, function() billed_html(rca_report_html(r), "rootcause"), function() billed_text(rca_report_text(r), "rootcause"), title = "Root cause analysis",
                  subtitle = rca_topic_now(), plain = isTRUE(rv$running) || !rca_present(r) || !length(r$analyses))
    })

  # ---- Hypotheses tab (R/hypothesis_engine.R; plan step 1) -------------------
  # Works on its own record (rv$hyp). Built in the background (three calls);
  # everything after -- adding, editing, recording a check's result -- is the
  # rules in R, with no AI call. (Saved with the debate from plan step 2.)
  hyp_bump <- function() rv$hyp_rev <- (isolate(rv$hyp_rev) %||% 0) + 1
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    third <- setdiff(c(intersect(PROVIDER_PRIORITY, ch), ch), c(d$drafter, d$challenger, "perplexity"))
    def <- list(generator = d$drafter, falsifier = d$challenger, rater = if (length(third)) third[1] else d$challenger)
    for (r in names(def)) {
      id <- paste0("hyp_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else def[[r]])
    }
  })
  hyp_roles <- function() {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    list(generator = mk(input$hyp_generator %||% ""), falsifier = mk(input$hyp_falsifier %||% ""), rater = mk(input$hyp_rater %||% ""))
  }
  observe({   # the analysed Root Cause effects
    r <- rv$rca
    ids <- if (rca_present(r)) names(Filter(function(a) isTRUE(a$ok), r$analyses %||% list())) else character(0)
    ids <- as.character(ids %||% character(0))   # names() of an empty list is NULL
    labs <- vapply(ids, function(i) paste0(i, ": ", substr(r$effects[[i]]$statement %||% r$analyses[[i]]$statement %||% "", 1, 80)), "")
    cur <- isolate(input$hyp_from_effect)
    updateSelectInput(session, "hyp_from_effect", choices = c(stats::setNames("", if (length(ids)) "(none)" else "(no analysed effect yet)"), stats::setNames(ids, labs)),
                      selected = if (!is.null(cur) && cur %in% ids) cur else if (length(ids)) ids[1] else "")
  })
  output$hyp_cause_pick <- renderUI({
    id <- input$hyp_from_effect %||% ""; r <- rv$rca
    a <- if (nzchar(id) && rca_present(r)) r$analyses[[id]] else NULL
    if (is.null(a) || !length(a$causes)) return(NULL)
    cs <- a$causes
    labs <- vapply(names(cs), function(k) paste0(k, " (", tolower(cs[[k]]$status %||% "?"), "): ", substr(cs[[k]]$cause %||% "", 1, 90)), "")
    checkboxGroupInput("hyp_causes", "Causes to test (likely and possible are ticked)", choices = stats::setNames(names(cs), labs),
                       selected = names(cs)[vapply(cs, function(c) (c$status %||% "") %in% c("LIKELY", "POSSIBLE"), NA)], width = "100%")
  })
  hyp_status_at <- function(where) renderUI(if (identical(rv$hyp_job_where %||% "build", where)) job_status_ui("hyp", "Hypothesis register"))
  output$hyp_job_status_build <- hyp_status_at("build")
  output$hyp_job_status_rate <- hyp_status_at("rate")
  observeEvent(input$cancel_job_hyp, { job_cancel("hyp"); showNotification("Hypothesis register stopped.", type = "message") })
  output$hyp_estimate <- renderUI({
    rl <- hyp_roles(); if (!nzchar(rl$generator$provider)) return(span(class = "text-danger small", "No provider with a key (Settings)."))
    e <- hyp_estimate(cfg, rl, rv$hyp)
    p(class = "small", sprintf("Three AI calls, about $%.3f-$%.3f.", e$low, e$high),
      if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) span(class = "text-muted", " Building again replaces the register, with its recorded results."),
      if (!is.null(rv$hyp$cost)) span(class = "text-muted", paste0(" Last run: ", rca_cost_line(rv$hyp$cost), ".")))
  })
  output$hyp_rate_estimate <- renderUI({
    if (!hyp_present(rv$hyp) || length(rv$hyp$hypotheses) < 2) return(NULL)
    e <- hyp_estimate(cfg, hyp_roles(), rv$hyp, rate_only = TRUE)
    span(class = "small text-muted", sprintf(" One AI call, about $%.3f. Needed after adding hypotheses or evidence.", e$high))
  })
  hyp_apply <- function(js, token, what) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Hypothesis register result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("hyp", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Hypotheses: ", n))
    jrows <- tryCatch({ job <- job_last[["hyp"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL)
    lab <- if (identical(what, "rate")) "Rating the evidence" else "Building the register"
    if (!hyp_present(r) || length(r$hypotheses) < 1) {
      log_event("ERROR", paste0(lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(lab, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cost <- rca_cost(jrows, r$usage, cfg)
    r$cost <- if (identical(what, "rate")) rca_cost_add(isolate(rv$hyp)$cost, cost) else cost
    r$usage <- list()
    rv$hyp <- r; hyp_bump()
    if (!isTRUE(r$ok)) {
      log_event("ERROR", paste0(lab, ": ", r$error %||% "?"))
      showNotification(paste0(lab, ": ", r$error %||% "?", ". The register is kept; rate the evidence again."), type = "warning", duration = 10)
      return(invisible())
    }
    st <- table(factor(vapply(r$hypotheses, function(h) h$status, ""), levels = HYP_STATUSES))
    showNotification(paste0(lab, " done: ", length(r$hypotheses), " hypotheses -- ",
                            paste(paste0(as.integer(st[st > 0]), " ", tolower(HYP_STATUS_LABELS[names(st)[st > 0]])), collapse = ", "), "."), type = "message")
  }
  observeEvent(input$hyp_build, {
    rl <- hyp_roles()
    if (!all(nzchar(c(rl$generator$provider, rl$falsifier$provider, rl$rater$provider)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    reg <- hyp_new("", topic = input$topic %||% "", debate_id = rv$debate_id %||% "")
    eid <- input$hyp_from_effect %||% ""
    if (nzchar(eid) && rca_present(rv$rca)) reg <- hyp_from_rca(reg, rv$rca, eid, cause_ids = input$hyp_causes %||% character(0))
    if (isTRUE(input$hyp_use_claims)) reg <- hyp_from_claims(reg, rv$cae)
    if (isTRUE(input$hyp_use_symptoms) && prob_analysed(rv$prob)) reg <- hyp_from_symptoms(reg, rv$prob)
    for (ln in strsplit(input$hyp_user_text %||% "", "\n", fixed = TRUE)[[1]]) reg <- hyp_add(reg, ln, "cause", list(source = "user", label = "You"))
    attr(reg, "id") <- NULL
    if (!length(reg$hypotheses)) { showNotification("Nothing to start from: choose an analysed effect's causes, add the unsettled claims, or type hypotheses.", type = "warning"); return() }
    if (!nzchar(reg$question)) reg$question <- trimws(input$topic %||% "")
    sec <- bg_keys_roles(rl); token <- rv$debate_token
    log_event("INFO", sprintf("Hypothesis register started from %d hypotheses and %d evidence items (generator %s, falsifier %s, rater %s).",
                              length(reg$hypotheses), length(reg$evidence), rl$generator$provider, rl$falsifier$provider, rl$rater$provider))
    if (job_start("hyp", "hyp_job_build", list(reg = reg, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Hypothesis register", on_done = function(js) hyp_apply(js, token, "build"))) rv$hyp_job_where <- "build"
  })
  observeEvent(input$hyp_rate, {
    if (!hyp_present(rv$hyp) || length(rv$hyp$hypotheses) < 2) { showNotification("Build the register first.", type = "warning"); return() }
    rl <- hyp_roles(); if (!nzchar(rl$rater$provider)) { showNotification("Choose a rater.", type = "warning"); return() }
    sec <- bg_keys_roles(rl["rater"]); token <- rv$debate_token
    r <- rv$hyp; r$usage <- list()
    if (job_start("hyp", "hyp_job_rate", list(reg = r, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Hypotheses: rating the evidence", on_done = function(js) hyp_apply(js, token, "rate"))) rv$hyp_job_where <- "rate"
  })
  hyp_busy <- function() { if (!job_running("hyp")) return(FALSE); showNotification("Wait for the hypothesis job to finish (or cancel it).", type = "warning"); TRUE }
  output$hyp_summary <- renderUI({
    r <- rv$hyp
    if (!hyp_present(r) || !length(r$hypotheses)) return(p(class = "text-muted", "No register yet: choose where to start (step 1) and press Build the register."))
    st <- table(factor(vapply(r$hypotheses, function(h) h$status, ""), levels = HYP_STATUSES)); st <- st[st > 0]
    sc <- hyp_scorecard(r); dg <- hyp_diag_state()
    tagList(if ("hypotheses" %in% prob_methods()) p(class = "small", style = "color:#1f3a5f;", icon("compass"), " Recommended by the Problem tab's approach (competing hypotheses)."),
            if (identical(dg, "for review")) p(class = "small text-warning", icon("triangle-exclamation"), " The accepted diagnosis rests on evidence that has changed since: review it (step 5)."),
            p(tags$b("Explaining: "), r$question),
            if (!is.null(sc)) p(class = "small text-muted", sc$line),
            p(class = "small", paste(paste0(as.integer(st), " ", tolower(HYP_STATUS_LABELS[names(st)])), collapse = " \u00b7 "),
              if (length(r$data_gaps)) span(class = "text-muted", paste0(" \u00b7 Missing data: ", paste(utils::head(r$data_gaps, 3), collapse = "; "))) ))
  })
  output$hyp_table <- DT::renderDT({
    t <- if (hyp_present(rv$hyp)) hyp_table(rv$hyp) else hyp_table(hyp_new())
    DT::datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 20))
  })
  hyp_selected <- reactive({ t <- if (hyp_present(rv$hyp)) hyp_table(rv$hyp) else NULL; s <- input$hyp_table_rows_selected
    if (is.null(t) || !length(s) || s > nrow(t)) NULL else t$ID[s] })
  output$hyp_detail <- renderUI({
    rv$hyp_rev; id <- hyp_selected(); r <- isolate(rv$hyp); if (is.null(id) || is.null(r$hypotheses[[id]])) return(NULL)
    h <- r$hypotheses[[id]]
    line <- function(lab, x) if (nzchar(x %||% "")) p(class = "small", tags$b(lab), x)
    card(card_header(paste0(id, ": ", HYP_STATUS_LABELS[[h$status]])), card_body(
      p(class = "small", tags$b("Why (the rules): "), h$reasons),
      line("The rater: ", h$confidence_rationale),
      line("If true we would see: ", h$if_true), line("If false: ", h$if_false), line("Refuted by: ", h$falsified_by),
      line("Origin: ", h$origin$label %||% ""),
      textAreaInput("hyp_ed_text", "Statement", value = h$statement, rows = 2, width = "100%"),
      layout_columns(col_widths = c(4, 8), selectInput("hyp_ed_kind", "Kind", choices = stats::setNames(names(HYP_KINDS), HYP_KINDS), selected = h$kind), div()),
      div(actionButton("hyp_ed_save", "Save", class = "btn-sm btn-primary"),
          actionButton("hyp_ed_remove", "Remove this hypothesis", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$hyp_ed_save, { id <- hyp_selected(); if (is.null(id) || hyp_busy()) return()
    rv$hyp <- hyp_edit(rv$hyp, id, input$hyp_ed_text, input$hyp_ed_kind); hyp_bump()
    showNotification("Saved. Rate the evidence again so the marks fit the new wording.", type = "message") })
  observeEvent(input$hyp_ed_remove, { id <- hyp_selected(); if (is.null(id) || hyp_busy()) return()
    rv$hyp <- hyp_remove(rv$hyp, id); hyp_bump(); showNotification(paste(id, "removed."), type = "message") })
  observeEvent(input$hyp_new_add, {
    if (hyp_busy()) return()
    tx <- trimws(input$hyp_new_text %||% ""); if (!nzchar(tx)) return()
    r <- if (hyp_present(rv$hyp)) rv$hyp else hyp_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    n0 <- length(r$hypotheses); r <- hyp_add(r, tx, "cause", list(source = "user", label = "You")); id <- attr(r, "id"); attr(r, "id") <- NULL
    rv$hyp <- hyp_update_statuses(r); hyp_bump(); updateTextInput(session, "hyp_new_text", value = "")
    showNotification(if (length(r$hypotheses) > n0) paste0("Added as ", id, ". Rate the evidence again to mark it.") else paste0("Already in the register as ", id, "."), type = "message")
  })
  output$hyp_matrix <- renderUI(HTML(hyp_matrix_html(if (hyp_present(rv$hyp)) rv$hyp else hyp_new())))
  observeEvent(input$hyp_ev_add, {
    if (hyp_busy()) return()
    tx <- trimws(input$hyp_ev_text %||% ""); if (!nzchar(tx)) return()
    if (!hyp_present(rv$hyp)) { showNotification("Build the register first.", type = "warning"); return() }
    r <- hyp_add_evidence(rv$hyp, tx, input$hyp_ev_kind %||% "user_data", label = "Added by you"); id <- attr(r, "id"); attr(r, "id") <- NULL
    rv$hyp <- hyp_update_statuses(r); hyp_bump(); updateTextInput(session, "hyp_ev_text", value = "")
    showNotification(paste0("Added as ", id, ". Rate the evidence again so it is marked against each hypothesis."), type = "message")
  })
  output$hyp_ev_remove_ui <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || !length(r$evidence)) return(NULL)
    tagList(div(style = "display:inline-block;width:110px;vertical-align:middle;", selectInput("hyp_ev_pick", NULL, choices = names(r$evidence))),
            actionButton("hyp_ev_remove", "Remove evidence", class = "btn-sm btn-outline-danger"))
  })
  observeEvent(input$hyp_ev_remove, { if (hyp_busy()) return(); id <- input$hyp_ev_pick %||% ""
    if (!hyp_present(rv$hyp) || is.null(rv$hyp$evidence[[id]])) return()
    rv$hyp <- hyp_remove_evidence(rv$hyp, id); hyp_bump(); showNotification(paste(id, "removed; the statuses were worked out again."), type = "message") })
  output$hyp_checks <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || !length(r$checks)) return(p(class = "text-muted", "No checks yet: the falsifier proposes them when the register is built."))
    k <- hyp_rank_checks(r)
    items <- lapply(seq_len(nrow(k)), function(i) {
      ck <- r$checks[[k$id[i]]]
      ex <- if (length(ck$expect)) tags$ul(class = "small", lapply(names(ck$expect), function(h) tags$li(tags$b(h), ": ", ck$expect[[h]]))) else NULL
      div(style = paste0("border-left:4px solid ", if (i == 1 && !k$done[i]) "#1f3a5f" else "#cfd6de", ";padding:4px 10px;margin:6px 0;"),
          p(style = "margin:0;", tags$b(k$id[i]), " ", ck$test,
            span(class = "small text-muted", sprintf("  (tells apart %s; cost %s%s)", if (nzchar(k$separates[i])) k$separates[i] else "nothing named", k$cost[i],
                                                      if (k$done[i]) "; done" else if (k$pairs[i] > 0) sprintf("; separates %d live pair%s", as.integer(k$pairs[i]), if (k$pairs[i] == 1) "" else "s") else ""))),
          if (i == 1 && !k$done[i] && k$pairs[i] > 0) p(class = "small", style = "margin:0;color:#1f3a5f;", icon("bullseye"), " The most informative next check."),
          ex, if (nzchar(ck$note)) p(class = "small text-muted", style = "margin:0;", ck$note),
          if (!is.null(ck$result)) p(class = "small", style = "margin:0;", tags$b("Found: "), ck$result$observed))
    })
    tagList(items)
  })
  output$hyp_result_form <- renderUI({
    rv$hyp_rev; r <- isolate(rv$hyp); if (!hyp_present(r) || !length(r$checks)) return(NULL)
    k <- hyp_rank_checks(r); open <- k$id[!k$done]; if (!length(open)) return(p(class = "small text-muted", "Every check has a recorded result."))
    card(card_header("Record a check's result"), card_body(
      selectInput("hyp_check_pick", "Check", choices = stats::setNames(open, paste0(open, ": ", substr(vapply(open, function(i) r$checks[[i]]$test, ""), 1, 80))), width = "100%"),
      textAreaInput("hyp_observed", "What was found", rows = 2, width = "100%"),
      uiOutput("hyp_result_marks"),
      actionButton("hyp_record", "Record the result", class = "btn-sm btn-primary")))
  })
  output$hyp_result_marks <- renderUI({
    r <- isolate(rv$hyp); id <- input$hyp_check_pick %||% ""; ck <- if (hyp_present(r)) r$checks[[id]] else NULL
    if (is.null(ck)) return(NULL)
    hs <- if (length(ck$separates)) ck$separates else hyp_live(r)
    tagList(p(class = "small text-muted", "For each hypothesis: is what was found consistent with it (C), inconsistent (I), or does it say nothing (N)?"),
            lapply(hs, function(h) radioButtons(paste0("hyp_mark_", h), paste0(h, ": ", substr(r$hypotheses[[h]]$statement, 1, 90)),
                                                choices = c(C = "C", I = "I", N = "N"), selected = "N", inline = TRUE)))
  })
  observeEvent(input$hyp_record, {
    if (hyp_busy()) return()
    r <- rv$hyp; id <- input$hyp_check_pick %||% ""; ck <- if (hyp_present(r)) r$checks[[id]] else NULL; if (is.null(ck)) return()
    ob <- trimws(input$hyp_observed %||% ""); if (!nzchar(ob)) { showNotification("Write what was found.", type = "warning"); return() }
    hs <- if (length(ck$separates)) ck$separates else hyp_live(r)
    marks <- vapply(hs, function(h) input[[paste0("hyp_mark_", h)]] %||% "N", "")
    before <- vapply(r$hypotheses, function(h) h$status, "")
    r <- hyp_record_result(r, id, ob, marks); rv$hyp <- r; hyp_bump()
    after <- vapply(r$hypotheses, function(h) h$status, ""); ch <- names(after)[after != before[names(after)]]
    log_event("INFO", paste0("Hypotheses: result of ", id, " recorded", if (length(ch)) paste0("; status changed for ", paste(ch, collapse = ", ")) else "", "."))
    showNotification(paste0("Recorded.", if (length(ch)) paste0(" Now: ", paste(sprintf("%s %s", ch, tolower(HYP_STATUS_LABELS[after[ch]])), collapse = ", "), ".") else " No status changed."), type = "message")
  })
  output$hyp_pairs <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || length(r$hypotheses) < 2) return(p(class = "text-muted small", "None yet."))
    ids <- names(r$hypotheses)
    tagList(
      if (length(r$pairs)) {   # grouped: a falsifier may name every pair
        grp <- function(rel) { ps <- Filter(function(x) identical(x$relation, rel), r$pairs); if (length(ps)) paste(vapply(ps, function(x) paste0(x$a, "–", x$b), ""), collapse = ", ") else "none" }
        tagList(p(class = "small", tags$b("Exclude each other"), " (at most one can be true): ", grp("exclusive")),
                p(class = "small", tags$b("Can coexist"), " (both can be true, as contributing causes): ", grp("coexist")))
      }
      else p(class = "small text-muted", "The falsifier has not said yet."),
      layout_columns(col_widths = c(2, 2, 4, 4),
        selectInput("hyp_pair_a", NULL, choices = ids), selectInput("hyp_pair_b", NULL, choices = ids, selected = ids[min(2, length(ids))]),
        selectInput("hyp_pair_rel", NULL, choices = c("Exclude each other" = "exclusive", "Can coexist" = "coexist")),
        actionButton("hyp_pair_set", "Set", class = "btn-sm")))
  })
  observeEvent(input$hyp_pair_set, { if (hyp_busy() || !hyp_present(rv$hyp)) return()
    rv$hyp <- hyp_set_pair(rv$hyp, input$hyp_pair_a, input$hyp_pair_b, input$hyp_pair_rel %||% "exclusive") })

  # The Hypotheses and Options steps for Home's project status (plan steps 2-4):
  # worked out here, so R/project_status.R needs neither engine.
  ps_stage_lines <- function() {
    r <- rv$hyp; o <- rv$opt
    h <- if (hyp_present(r) && length(r$hypotheses)) {
      st <- table(factor(vapply(r$hypotheses, function(x) x$status, ""), levels = HYP_STATUSES)); st <- st[st > 0]
      dg <- hyp_diag_state()
      list(state = switch(dg, current = "done", `for review` = "out of date", "in progress"),
           detail = paste0(length(r$hypotheses), " hypotheses (", paste(paste0(as.integer(st), " ", tolower(HYP_STATUS_LABELS[names(st)])), collapse = ", "), "); diagnosis ",
                           switch(dg, none = "not decided yet", current = "accepted", `for review` = "accepted, but its evidence has changed: review it", deferred = "deferred", rejected = "rejected"), "."))
    }
    p <- if (opt_present(o) && length(o$options)) {
      res <- opt_res(); sl <- opt_sol_state()
      list(state = switch(sl, current = "done", `for review` = "out of date", "in progress"),
           detail = paste0(length(o$options), " options on ", length(o$criteria), " criteria",
                           if (!is.null(res) && !is.na(res$leader)) paste0("; ", if (length(res$tied)) paste0(paste(res$tied, collapse = " and "), " tie for the lead") else paste0(res$leader, " leads"), if (!is.na(res$stability)) paste0(" (", res$stability, "% stable)") else "") else "; not rated yet",
                           "; solution ", switch(sl, none = "not decided yet", current = "accepted", `for review` = "accepted, but its basis has changed: review it", deferred = "deferred", rejected = "rejected"), "."))
    }
    list(hypotheses = h, options = p)
  }
  # ---- Approval gates and the Options tab (plan steps 2-4) ------------------
  # The decision log (R/decision_log.R) holds both gates; each decision keeps a
  # fingerprint of the evidence it rested on and is shown FOR REVIEW when that
  # changes -- never undone silently (blueprint 6).
  bill_author_name <- function() trimws(input$bill_name %||% "")
  prob_methods <- function(p = rv$prob) {
    ap <- if (prob_present(p)) p$structure$approach else NULL
    if (is.null(ap)) return(character(0))
    c(.cae_str(ap$primary$id), vapply(ap$secondary %||% list(), function(m) .cae_str(m$id), ""))
  }
  hyp_diag_fp <- reactive({ e <- dl_latest(rv$decisions, "diagnosis"); if (is.null(e) || !hyp_present(rv$hyp)) "" else dl_fingerprint(hyp_evidence_basis(rv$hyp, e$items)) })
  hyp_diag_state <- reactive(dl_state(rv$decisions, "diagnosis", hyp_diag_fp()))
  hyp_accepted <- function() {   # the causes of the latest accepted diagnosis, id -> statement
    e <- dl_latest(rv$decisions, "diagnosis"); r <- rv$hyp
    if (is.null(e) || !e$action %in% c("accept", "modify") || !hyp_present(r)) return(character(0))
    ids <- intersect(c(e$detail$causes %||% character(0), e$detail$contributing %||% character(0)), names(r$hypotheses))
    stats::setNames(vapply(ids, function(i) r$hypotheses[[i]]$statement, ""), ids)
  }
  output$hyp_approval <- renderUI({
    r <- rv$hyp; if (!hyp_present(r) || length(r$hypotheses) < 2) return(p(class = "text-muted small", "Build the register first."))
    rv$hyp_rev
    hs <- r$hypotheses; ids <- names(hs); labs <- paste0(ids, " (", tolower(vapply(hs, function(h) HYP_STATUS_LABELS[[h$status]], "")), "): ", substr(vapply(hs, function(h) h$statement, ""), 1, 80))
    e <- dl_latest(rv$decisions, "diagnosis")
    sel_c <- if (!is.null(e)) e$detail$causes else ids[vapply(hs, function(h) h$status %in% c("VERIFIED", "STRONGLY_SUPPORTED"), NA)]
    sel_k <- if (!is.null(e)) e$detail$contributing else ids[vapply(hs, function(h) identical(h$status, "PLAUSIBLE"), NA)]
    st <- isolate(hyp_diag_state())
    tagList(
      p(class = paste("small", if (identical(st, "for review")) "text-warning" else "text-muted"), icon(if (identical(st, "for review")) "triangle-exclamation" else "gavel"), " ",
        dl_state_line(rv$decisions, "diagnosis", isolate(hyp_diag_fp()))),
      p(tags$b(DL_QUESTIONS[["diagnosis"]])),
      layout_columns(col_widths = c(6, 6),
        checkboxGroupInput("hyp_dec_cause", "Accepted as causes", choices = stats::setNames(ids, labs), selected = intersect(sel_c, ids), width = "100%"),
        checkboxGroupInput("hyp_dec_contrib", "Contributing (can coexist with them)", choices = stats::setNames(ids, labs), selected = intersect(sel_k, ids), width = "100%")),
      layout_columns(col_widths = c(8, 4),
        textAreaInput("hyp_dec_why", "Why (needed to reject or to accept with changes)", rows = 2, width = "100%"),
        textInput("hyp_dec_who", "Decided by", value = if (!is.null(e) && nzchar(e$who)) e$who else bill_author_name(), width = "100%")),
      div(actionButton("hyp_dec_accept", "Accept", class = "btn-sm btn-primary"), actionButton("hyp_dec_modify", "Accept with changes", class = "btn-sm"),
          actionButton("hyp_dec_reject", "Reject", class = "btn-sm"), actionButton("hyp_dec_defer", "Defer", class = "btn-sm"),
          if (length(hyp_accepted())) actionButton("hyp_to_invention", "Send the accepted causes to the Invention brief", icon = icon("lightbulb"), class = "btn-sm")))
  })
  hyp_decide <- function(action) {
    r <- rv$hyp; if (!hyp_present(r)) return()
    cs <- intersect(input$hyp_dec_cause %||% character(0), names(r$hypotheses)); ks <- setdiff(intersect(input$hyp_dec_contrib %||% character(0), names(r$hypotheses)), cs)
    why <- trimws(input$hyp_dec_why %||% "")
    if (action %in% c("accept", "modify") && !length(cs)) { showNotification("Tick at least one hypothesis as a cause.", type = "warning"); return() }
    if (action %in% c("reject", "modify") && !nzchar(why)) { showNotification("Say why.", type = "warning"); return() }
    items <- c(cs, ks)
    for (id in names(r$hypotheses))   # a rejected or deferred diagnosis leaves none standing from an earlier acceptance
      r$hypotheses[[id]]$disposition <- if (!action %in% c("accept", "modify")) NULL else if (id %in% cs) "accepted as a cause" else if (id %in% ks) "contributing" else "set aside"
    sm <- if (action %in% c("accept", "modify")) paste0("causes ", paste(cs, collapse = ", "), if (length(ks)) paste0("; contributing ", paste(ks, collapse = ", ")) else "") else ""
    rv$hyp <- r
    rv$decisions <- dl_add(rv$decisions, "diagnosis", action, items, input$hyp_dec_who %||% "", why,
                           dl_fingerprint(hyp_evidence_basis(r, items)), sm, list(causes = cs, contributing = ks))
    hyp_bump(); log_event("INFO", paste0("Diagnosis ", tolower(DL_ACTIONS[[action]]), if (nzchar(sm)) paste0(": ", sm) else "", "."))
    showNotification(paste0("Diagnosis ", tolower(DL_ACTIONS[[action]]), "."), type = "message")
  }
  observeEvent(input$hyp_dec_accept, hyp_decide("accept"))
  observeEvent(input$hyp_dec_modify, hyp_decide("modify"))
  observeEvent(input$hyp_dec_reject, hyp_decide("reject"))
  observeEvent(input$hyp_dec_defer, hyp_decide("defer"))
  observeEvent(input$hyp_to_invention, {   # plan step 4.2: accepted causes into the Invention brief
    cs <- hyp_accepted(); if (!length(cs)) return()
    cur <- trimws(input$inv_problem %||% "")
    add <- paste0("Causes to address (accepted on the Hypotheses tab):\n", paste0("- ", names(cs), ": ", cs, collapse = "\n"))
    updateTextAreaInput(session, "inv_problem", value = if (nzchar(cur)) paste0(cur, "\n\n", add) else add)
    go_tab("Invention"); showNotification("The accepted causes are in the Invention brief.", type = "message")
  })
  output$hyp_pdf <- downloadHandler(filename = function() out_filename("Hypotheses", "pdf"), content = function(file) {
    ensure_writable(file); r <- rv$hyp
    body <- if (hyp_present(r)) hyp_report_html(r, dl_html(rv$decisions, "diagnosis")) else "<p>No register yet.</p>"
    pdf_or_text(file, function() billed_html(.html_doc("Hypothesis register", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "hypotheses"),
                function() billed_text(html_to_plain(body), "hypotheses"), title = "Hypothesis register", subtitle = if (hyp_present(r)) r$question else "",
                plain = isTRUE(rv$running) || !hyp_present(r))
  })

  # Options tab
  opt_bump <- function() rv$opt_rev <- (isolate(rv$opt_rev) %||% 0) + 1
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    third <- setdiff(c(intersect(PROVIDER_PRIORITY, ch), ch), c(d$drafter, d$challenger, "perplexity"))
    def <- list(rater_a = d$drafter, rater_b = d$challenger, challenger = if (length(third)) third[1] else d$challenger, generator = d$drafter)
    for (r in names(def)) {
      id <- paste0("opt_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else def[[r]])
    }
  })
  opt_roles <- function(which = c("rater_a", "rater_b", "challenger")) {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    stats::setNames(lapply(which, function(r) mk(input[[paste0("opt_", r)]] %||% "")), which)
  }
  output$opt_method_note <- renderUI({
    m <- prob_methods(); hit <- intersect(m, c("mcda", "pareto"))
    if (length(hit)) p(class = "small", style = "color:#1f3a5f;", icon("compass"), " Recommended by the Problem tab's approach (",
                       paste(vapply(hit, function(x) .cae_str(pst_method(cfg, x)$name) %||% x, ""), collapse = ", "), ").")
  })
  output$opt_sources <- renderUI({
    ni <- if (inv_present(rv$inv)) length(Filter(function(i) is.null(i$merged_into), rv$inv$ideas %||% list())) else 0L
    nc <- if (is.list(rv$consensus)) length(rv$consensus$recommendations %||% list()) + length(rv$consensus$decision_matrix %||% list()) else 0L
    nr <- if (rca_present(rv$rca)) sum(vapply(rv$rca$analyses %||% list(), function(a) length(a$actions$root %||% character(0)) + length(a$actions$prevention %||% character(0)), 0)) else 0
    np <- if (prob_analysed(rv$prob)) length(rv$prob$analysis$criteria %||% list()) else 0L
    tagList(
      checkboxInput("opt_src_inv", sprintf("The Invention run's ideas (%d)", ni), ni > 0),
      checkboxInput("opt_src_con", sprintf("The consensus's recommendations and the panel's pros and cons (%d)", nc), nc > 0),
      checkboxInput("opt_src_rca", sprintf("Root Cause's suggested actions (%d)", as.integer(nr)), FALSE),
      checkboxInput("opt_src_prob", sprintf("The Problem tab's success criteria (%d) and constraints, as criteria and must-haves", np), np > 0),
      checkboxGroupInput("opt_general", "General criteria", choices = stats::setNames(names(OPT_GENERAL), vapply(OPT_GENERAL, `[[`, "", "name")),
                         selected = c("cost", "time", "feasibility", "risk"), inline = TRUE))
  })
  opt_busy <- function() { if (!job_running("opt")) return(FALSE); showNotification("Wait for the options job to finish (or cancel it).", type = "warning"); TRUE }
  observeEvent(input$opt_gather, {
    if (opt_busy()) return()
    q <- if (prob_analysed(rv$prob)) rv$prob$analysis$statement %||% "" else ""
    if (!nzchar(q)) q <- if (hyp_present(rv$hyp)) rv$hyp$question else trimws(input$topic %||% "")
    reg <- if (opt_present(rv$opt)) rv$opt else opt_new(q, input$topic %||% "", rv$debate_id %||% "")
    n0 <- length(reg$options)
    if (isTRUE(input$opt_src_inv)) reg <- opt_from_inventions(reg, rv$inv)
    if (isTRUE(input$opt_src_con)) reg <- opt_from_consensus(reg, rv$consensus)
    if (isTRUE(input$opt_src_rca) && rca_present(rv$rca)) reg <- opt_from_rca(reg, rv$rca)
    if (isTRUE(input$opt_src_prob) && prob_analysed(rv$prob)) reg <- opt_from_problem(reg, rv$prob)
    reg <- opt_add_general(reg, input$opt_general %||% character(0))
    for (ln in strsplit(input$opt_user_text %||% "", "\n", fixed = TRUE)[[1]]) reg <- opt_add_option(reg, ln, "", list(source = "user", label = "You"))
    attr(reg, "id") <- NULL
    rv$opt <- reg; opt_bump()
    showNotification(sprintf("%d option%s, %d criteria, %d must-have%s.", length(reg$options), if (length(reg$options) == 1) "" else "s",
                             length(reg$criteria), length(reg$musts), if (length(reg$musts) == 1) "" else "s"), type = "message")
  })
  output$opt_generate_note <- renderUI({
    cs <- hyp_accepted()
    if (!length(cs)) return(p(class = "small text-muted", "No diagnosis accepted yet (Hypotheses tab, step 5)."))
    e <- opt_estimate(cfg, opt_roles("generator"), rv$opt, generate = TRUE)
    p(class = "small text-muted", sprintf("For %s. About $%.3f.", paste(names(cs), collapse = ", "), e$high))
  })
  opt_status_at <- function(where) renderUI(if (identical(rv$opt_job_where %||% "rate", where)) job_status_ui("opt", "Options"))
  output$opt_job_status_generate <- opt_status_at("generate")
  output$opt_job_status_rate <- opt_status_at("rate")
  observeEvent(input$cancel_job_opt, { job_cancel("opt"); showNotification("Options job stopped.", type = "message") })
  opt_apply <- function(js, token, what) {
    if (!identical(token, rv$debate_token)) { log_event("INFO", "Options result discarded: the debate changed."); return(invisible()) }
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("opt", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Options: ", n))
    jrows <- tryCatch({ job <- job_last[["opt"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] }, error = function(e) NULL)
    if (!opt_present(r) || !isTRUE(r$ok)) {
      log_event("ERROR", paste0("Options ", what, " failed: ", r$error %||% "?"))
      showNotification(paste0("Options ", what, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cur <- isolate(rv$opt)
    if (opt_present(cur)) for (id in intersect(names(r$criteria), names(cur$criteria))) r$criteria[[id]]$weight <- cur$criteria[[id]]$weight   # weights moved while it ran
    r$cost <- rca_cost_add(cur$cost, rca_cost(jrows, r$usage, cfg)); r$usage <- list()
    rv$opt <- r; opt_bump()
    showNotification(if (identical(what, "generate")) sprintf("%d options now.", length(r$options)) else paste0("Rated. ", opt_compute(r)$line), type = "message", duration = 10)
  }
  observeEvent(input$opt_generate, {
    if (opt_busy()) return()
    cs <- hyp_accepted(); if (!length(cs)) { showNotification("Accept a diagnosis on the Hypotheses tab first.", type = "warning"); return() }
    rl <- opt_roles("generator"); if (!nzchar(rl$generator$provider)) { showNotification("Choose a generator.", type = "warning"); return() }
    reg <- if (opt_present(rv$opt)) rv$opt else opt_new(if (hyp_present(rv$hyp)) rv$hyp$question else input$topic %||% "", input$topic %||% "", rv$debate_id %||% "")
    sec <- bg_keys_roles(rl); token <- rv$debate_token; reg$usage <- list()
    if (job_start("opt", "opt_job_generate", list(reg = reg, cfg = cfg, roles = sec$roles, causes = cs, language = input$language %||% ""), sec$secrets,
                  label = "Options: generating", on_done = function(js) opt_apply(js, token, "generate"))) rv$opt_job_where <- "generate"
  })
  output$opt_options_table <- DT::renderDT({
    r <- rv$opt
    t <- if (opt_present(r) && length(r$options)) data.frame(ID = names(r$options), Option = vapply(r$options, `[[`, "", "title"),
                                                              From = vapply(r$options, function(o) .cae_str(o$origin$label), ""),
                                                              Addresses = vapply(r$options, function(o) paste(o$addresses, collapse = ", "), ""), check.names = FALSE, stringsAsFactors = FALSE)
         else data.frame(Message = "No options yet: choose the sources and press Gather the options.")
    DT::datatable(t, rownames = FALSE, selection = if ("ID" %in% names(t)) "single" else "none", options = list(dom = "t", pageLength = 20))
  })
  opt_selected <- reactive({ r <- rv$opt; s <- input$opt_options_table_rows_selected
    if (!opt_present(r) || !length(s) || s > length(r$options)) NULL else names(r$options)[s] })
  output$opt_option_edit <- renderUI({
    id <- opt_selected(); r <- isolate(rv$opt); if (is.null(id)) return(NULL)
    o <- r$options[[id]]; hs <- if (hyp_present(rv$hyp)) names(rv$hyp$hypotheses) else character(0)
    card(card_header(paste0(id, ": ", o$title)), card_body(
      if (nzchar(o$description)) p(class = "small", o$description),
      selectInput("opt_ed_addresses", "Hypotheses (causes) it addresses", choices = hs, selected = intersect(o$addresses, hs), multiple = TRUE, width = "100%"),
      div(actionButton("opt_ed_save", "Save", class = "btn-sm btn-primary"), actionButton("opt_ed_remove", "Remove this option", class = "btn-sm btn-outline-danger"))))
  })
  observeEvent(input$opt_ed_save, { id <- opt_selected(); if (is.null(id) || opt_busy()) return()
    rv$opt <- opt_set_addresses(rv$opt, id, input$opt_ed_addresses %||% character(0)); showNotification("Saved.", type = "message") })
  observeEvent(input$opt_ed_remove, { id <- opt_selected(); if (is.null(id) || opt_busy()) return()
    rv$opt <- opt_remove_option(rv$opt, id); opt_bump(); showNotification(paste(id, "removed."), type = "message") })
  # The weight sliders are named per drawing (opt_w_<rev>_<criterion>): after a load or a
  # new gather the old sliders still hold their values for a moment, and under the same
  # names those values were written into the new register.
  opt_w_id <- function(cid, rev = isolate(rv$opt_rev) %||% 0) paste0("opt_w_", rev, "_", cid)
  output$opt_criteria_ui <- renderUI({
    rv$opt_rev; r <- isolate(rv$opt)
    if (!opt_present(r) || !length(r$criteria)) return(p(class = "text-muted small", "No criteria yet: gather the options, or add one below."))
    tagList(lapply(r$criteria, function(c) layout_columns(col_widths = c(5, 6, 1),
      div(tags$b(c$name), tags$br(), span(class = "small text-muted", c$guide)),
      sliderInput(opt_w_id(c$id), NULL, min = 0, max = 100, value = c$weight, step = 5, width = "100%"),
      tags$a(href = "#", title = "Remove", onclick = sprintf("Shiny.setInputValue('opt_crit_remove', '%s', {priority:'event'}); return false;", c$id), icon("xmark")))))
  })
  observe({   # weights from the sliders (no AI: the results recalculate at once)
    rv$opt_rev                            # re-run when the criteria change, so the new sliders are read
    r <- isolate(rv$opt); if (!opt_present(r) || !length(r$criteria)) return()
    w <- vapply(names(r$criteria), function(id) { v <- input[[opt_w_id(id)]]; if (is.null(v)) NA_real_ else as.numeric(v) }, 0)
    cur <- vapply(r$criteria, function(c) as.numeric(c$weight), 0)
    ch <- names(w)[!is.na(w) & w != cur]
    if (length(ch)) { for (id in ch) r <- opt_set_weight(r, id, w[[id]]); rv$opt <- r }
  })
  observeEvent(input$opt_crit_remove, { if (opt_busy() || !opt_present(rv$opt)) return(); rv$opt <- opt_remove_criterion(rv$opt, input$opt_crit_remove); opt_bump() })
  observeEvent(input$opt_crit_add, { if (opt_busy()) return()
    r <- if (opt_present(rv$opt)) rv$opt else opt_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    rv$opt <- opt_add_criterion(r, input$opt_new_crit, input$opt_new_crit_guide %||% "", 50); opt_bump()
    updateTextInput(session, "opt_new_crit", value = ""); updateTextInput(session, "opt_new_crit_guide", value = "") })
  output$opt_musts_ui <- renderUI({
    r <- rv$opt; if (!opt_present(r) || !length(r$musts)) return(p(class = "small text-muted", "No must-haves."))
    tagList(p(class = "small", tags$b("Must-haves"), " (checked before scoring):"),
            tags$ul(class = "small", lapply(r$musts, function(m) tags$li(tags$b(m$id), " ", m$text, " ",
              tags$a(href = "#", title = "Remove", onclick = sprintf("Shiny.setInputValue('opt_must_remove', '%s', {priority:'event'}); return false;", m$id), icon("xmark"))))))
  })
  observeEvent(input$opt_must_remove, { if (opt_busy() || !opt_present(rv$opt)) return(); rv$opt <- opt_remove_must(rv$opt, input$opt_must_remove) })
  observeEvent(input$opt_must_add, { if (opt_busy()) return()
    r <- if (opt_present(rv$opt)) rv$opt else opt_new(trimws(input$topic %||% ""), input$topic %||% "", rv$debate_id %||% "")
    rv$opt <- opt_add_must(r, input$opt_new_must); updateTextInput(session, "opt_new_must", value = "") })
  output$opt_estimate <- renderUI({
    rl <- opt_roles(); if (!nzchar(rl$rater_a$provider)) return(span(class = "text-danger small", "No provider with a key (Settings)."))
    e <- opt_estimate(cfg, rl, rv$opt)
    p(class = "small", sprintf("Three AI calls, about $%.3f-$%.3f.", e$low, e$high),
      if (identical(rl$rater_a$provider, rl$rater_b$provider)) span(class = "text-warning", " The two raters should be different providers."),
      if (!is.null(rv$opt$cost)) span(class = "text-muted", paste0(" So far: ", rca_cost_line(rv$opt$cost), ".")))
  })
  observeEvent(input$opt_rate, {
    if (opt_busy()) return()
    r <- rv$opt; if (!opt_present(r) || !length(r$options) || !length(r$criteria)) { showNotification("Gather the options and criteria first.", type = "warning"); return() }
    rl <- opt_roles(); if (!all(nzchar(c(rl$rater_a$provider, rl$rater_b$provider, rl$challenger$provider)))) { showNotification("Choose a provider for each role.", type = "warning"); return() }
    sec <- bg_keys_roles(rl); token <- rv$debate_token; r$usage <- list()
    log_event("INFO", sprintf("Options: rating %d options on %d criteria (raters %s and %s, challenger %s).", length(r$options), length(r$criteria),
                              rl$rater_a$provider, rl$rater_b$provider, rl$challenger$provider))
    if (job_start("opt", "opt_job_rate", list(reg = r, cfg = cfg, roles = sec$roles, language = input$language %||% ""), sec$secrets,
                  label = "Options: rating", on_done = function(js) opt_apply(js, token, "rating"))) rv$opt_job_where <- "rate"
  })
  opt_res <- reactive(if (opt_present(rv$opt)) opt_compute(rv$opt) else NULL)
  observe({   # the rating picker
    r <- rv$opt; if (!opt_present(r)) return()
    oi <- as.character(names(r$options) %||% character(0)); ci <- as.character(names(r$criteria) %||% character(0))   # names() of an empty list is NULL
    updateSelectInput(session, "opt_ov_option", choices = stats::setNames(oi, paste0(oi, ": ", substr(vapply(r$options, `[[`, "", "title"), 1, 50))),
                      selected = isolate(input$opt_ov_option))
    updateSelectInput(session, "opt_ov_crit", choices = stats::setNames(ci, vapply(r$criteria, `[[`, "", "name")), selected = isolate(input$opt_ov_crit))
  })
  observeEvent(input$opt_ov_set, { if (opt_busy() || !opt_present(rv$opt)) return()
    o <- input$opt_ov_option %||% ""; c <- input$opt_ov_crit %||% ""; if (!nzchar(o) || !nzchar(c)) return()
    rv$opt <- opt_set_rating(rv$opt, o, c, input$opt_ov_score %||% 3); showNotification(paste0("Your rating for ", o, " on ", rv$opt$criteria[[c]]$name, " is set."), type = "message") })
  output$opt_results <- renderUI({
    r <- rv$opt; res <- opt_res()
    if (!opt_present(r) || is.null(res)) return(p(class = "text-muted", "No results yet: gather the options, then rate them."))
    sc <- opt_scorecard(r, res); weak <- opt_weak_targets(r, rv$hyp)
    tagList(
      HTML(opt_table_html(r, res, rv$hyp)),
      p(tags$b("Sensitivity: "), res$line),
      if (length(res$flips)) tags$ul(class = "small", lapply(names(res$flips), function(c) tags$li(sprintf("%s: the leader changes to %s at a weight of %d (now %d).",
        r$criteria[[c]]$name, res$flips[[c]]$to, as.integer(res$flips[[c]]$at), as.integer(r$criteria[[c]]$weight))))),
      if (!is.null(sc)) p(class = "small text-muted", sc$line),
      if (length(weak)) p(class = "small text-warning", "Address only weak or rejected hypotheses: ", paste(weak, collapse = ", "), "."),
      if (length(r$assumptions)) tagList(p(tags$b("Assumptions behind the leader"), span(class = "small text-muted", " (the challenger; no score changed)")),
        tags$ol(class = "small", lapply(r$assumptions, function(a) tags$li(a$text, if (length(a$cells)) span(class = "text-muted", paste0(" (", paste(a$cells, collapse = ", "), ")")),
                                                                            if (nzchar(a$if_wrong)) tagList(tags$br(), "If wrong: ", a$if_wrong))))),
      if (length(r$notes)) p(class = "small text-muted", paste(r$notes, collapse = " ")))
  })
  opt_basis <- function(r, items) {   # what a solution decision rests on
    res <- opt_compute(r)
    list(w = vapply(r$criteria, function(c) c$weight, 0), cells = lapply(items, function(o) vapply(names(r$criteria), function(c) opt_cell(r, o, c)$value, 0)),
         leader = res$leader, filtered = names(res$filtered),
         hyp = if (hyp_present(rv$hyp)) lapply(unique(unlist(lapply(r$options[intersect(items, names(r$options))], `[[`, "addresses"))), function(h) rv$hyp$hypotheses[[h]]$status) else NULL)
  }
  opt_sol_fp <- reactive({ e <- dl_latest(rv$decisions, "solution"); if (is.null(e) || !opt_present(rv$opt)) "" else dl_fingerprint(opt_basis(rv$opt, e$items)) })
  opt_sol_state <- reactive(dl_state(rv$decisions, "solution", opt_sol_fp()))
  output$opt_approval <- renderUI({
    r <- rv$opt; res <- opt_res(); if (!opt_present(r) || is.null(res) || is.na(res$leader)) return(p(class = "text-muted small", "Rate the options first."))
    st <- opt_sol_state(); e <- dl_latest(rv$decisions, "solution")
    ch <- c(res$ranked, res$unrated)
    tagList(
      p(class = paste("small", if (identical(st, "for review")) "text-warning" else "text-muted"), icon(if (identical(st, "for review")) "triangle-exclamation" else "gavel"), " ",
        dl_state_line(rv$decisions, "solution", opt_sol_fp())),
      p(tags$b(DL_QUESTIONS[["solution"]])),
      layout_columns(col_widths = c(4, 5, 3),
        selectInput("opt_dec_option", "Option", choices = stats::setNames(ch, paste0(ch, ": ", substr(vapply(r$options[ch], `[[`, "", "title"), 1, 60))),
                    selected = if (!is.null(e) && length(e$items)) e$items[1] else res$leader, width = "100%"),
        textAreaInput("opt_dec_why", "Why (needed to reject or to accept with changes)", rows = 2, width = "100%"),
        textInput("opt_dec_who", "Decided by", value = if (!is.null(e) && nzchar(e$who)) e$who else bill_author_name(), width = "100%")),
      div(actionButton("opt_dec_accept", "Accept", class = "btn-sm btn-primary"), actionButton("opt_dec_modify", "Accept with changes", class = "btn-sm"),
          actionButton("opt_dec_reject", "Reject", class = "btn-sm"), actionButton("opt_dec_defer", "Defer", class = "btn-sm")))
  })
  opt_decide <- function(action) {
    r <- rv$opt; o <- input$opt_dec_option %||% ""; if (!opt_present(r) || is.null(r$options[[o]])) return()
    why <- trimws(input$opt_dec_why %||% "")
    if (action %in% c("reject", "modify") && !nzchar(why)) { showNotification("Say why.", type = "warning"); return() }
    res <- opt_compute(r)
    sm <- paste0(o, " (", r$options[[o]]$title, ")", if (!identical(o, res$leader)) paste0(", not the calculated leader ", res$leader) else ", the calculated leader")
    rv$decisions <- dl_add(rv$decisions, "solution", action, o, input$opt_dec_who %||% "", why, dl_fingerprint(opt_basis(r, o)), sm,
                           list(leader = res$leader, stability = res$stability))
    log_event("INFO", paste0("Solution ", tolower(DL_ACTIONS[[action]]), ": ", sm, "."))
    showNotification(paste0("Solution ", tolower(DL_ACTIONS[[action]]), ": ", sm, "."), type = "message")
  }
  observeEvent(input$opt_dec_accept, opt_decide("accept"))
  observeEvent(input$opt_dec_modify, opt_decide("modify"))
  observeEvent(input$opt_dec_reject, opt_decide("reject"))
  observeEvent(input$opt_dec_defer, opt_decide("defer"))
  output$opt_pdf <- downloadHandler(filename = function() out_filename("Options", "pdf"), content = function(file) {
    ensure_writable(file); r <- rv$opt; res <- if (opt_present(r)) opt_compute(r) else NULL
    body <- if (!is.null(res)) opt_report_html(r, res, rv$hyp, dl_html(rv$decisions, "solution")) else "<p>No options yet.</p>"
    pdf_or_text(file, function() billed_html(.html_doc("Options", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "options"),
                function() billed_text(html_to_plain(body), "options"), title = "Options", subtitle = if (opt_present(r)) r$question else "",
                plain = isTRUE(rv$running) || is.null(res))
  })


  # ---- Problem tab (R/problem_engine.R) ---------------------------------------
  # Works on its own record (rv$prob); "Use for the debate" is the only thing
  # that writes into the Planner. Drawn parts that hold the user's typing (the
  # answers, the statement) redraw only when a new analysis arrives
  # (rv$prob_rev), never on each edit.
  observe({
    ch <- rca_choices()
    d <- prob_default_roles(unname(ch), isolate(input$meta_provider) %||% "", PROVIDER_PRIORITY)
    for (r in c("drafter", "challenger")) {
      id <- paste0("prob_", r); cur <- isolate(input[[id]])
      updateSelectInput(session, id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else d[[r]])
    }
  })
  prob_roles <- function() {
    mk <- function(p) list(provider = p, model = NULL, key = resolve_api_key(cfg, p, rv$ui_keys), fallbacks = meta_fallbacks(p))
    list(drafter = mk(input$prob_drafter %||% ""), challenger = mk(input$prob_challenger %||% ""))
  }
  prob_bump <- function() rv$prob_rev <- (isolate(rv$prob_rev) %||% 0) + 1
  prob_status_at <- function(where) renderUI(if (identical(rv$prob_job_where %||% "run", where)) job_status_ui("prob", "Problem analysis"))
  output$prob_job_status_run <- prob_status_at("run")
  output$prob_job_status_refine <- prob_status_at("refine")
  observeEvent(input$cancel_job_prob, { job_cancel("prob"); showNotification("Problem analysis stopped.", type = "message") })
  observeEvent(input$prob_from_topic, {
    updateTextAreaInput(session, "prob_text", value = input$topic %||% "")
    updateTextAreaInput(session, "prob_background",
                        value = trimws(sub("(?s)\\n*PROBLEM DEFINITION \\(agreed on the Problem tab.*$", "", input$problem_details %||% "", perl = TRUE)))
  })
  # ---- saved problem definitions (problems/) ----
  prob_list_rev <- reactiveVal(0)
  prob_list_bump <- function() prob_list_rev(isolate(prob_list_rev()) + 1)
  prob_saved_now <- reactive({ prob_list_rev(); prob_list(prob_dir(APP_DIR)) })
  observe({
    d <- prob_saved_now()
    ch <- if (nrow(d)) stats::setNames(d$file, sprintf("%s  (%d round%s, %s)", d$name, d$rounds, ifelse(d$rounds == 1, "", "s"), d$saved)) else character(0)
    cur <- isolate(rv$prob$name); sel <- if (!is.null(cur) && cur %in% d$name) d$file[d$name == cur][1] else if (nrow(d)) d$file[1] else character(0)
    updateSelectInput(session, "prob_saved", choices = ch, selected = sel)
  })
  output$prob_save_status <- renderUI({
    p <- rv$prob; if (!nzchar(p$name %||% "")) return(NULL)
    span(class = "small text-muted", sprintf(" Saved as \u201c%s\u201d; saved again after each round.", p$name))
  })
  observeEvent(input$prob_save, {
    p <- prob_now(rv$prob)
    txt <- trimws(input$prob_text %||% "")
    if (!prob_present(p)) { if (!nzchar(txt)) { showNotification("Write the problem first.", type = "warning"); return() }
                            p <- prob_new(txt, input$prob_background %||% "") }
    if (prob_analysed(p)) { st <- trimws(input$prob_statement_edit %||% ""); if (nzchar(st)) { p$analysis$statement <- st; p$analysis <- prob_check(p$analysis) } }
    nm <- trimws(input$prob_save_name %||% ""); if (!nzchar(nm)) nm <- NULL      # blank: its own name, else the first words
    f <- tryCatch(prob_save(p, nm, prob_dir(APP_DIR)), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(f)) return()
    p$name <- attr(f, "name"); p$saved_at <- Sys.time(); rv$prob <- p; prob_list_bump()
    updateTextInput(session, "prob_save_name", value = p$name)
    showNotification(sprintf("%s \u201c%s\u201d.", if (isTRUE(attr(f, "replaced"))) "Saved over" else "Saved as", p$name), type = "message")
  })
  observeEvent(input$prob_load, {
    f <- input$prob_saved %||% ""; if (!nzchar(f)) { showNotification("No saved definition chosen.", type = "warning"); return() }
    if (job_running("prob")) { showNotification("Wait for the problem analysis to finish, or cancel it.", type = "warning"); return() }
    p <- tryCatch(prob_load(f), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    rv$prob <- p; rv$prob_ai_filled <- prob_ai_filled_from(p); prob_bump()
    updateTextAreaInput(session, "prob_text", value = p$original %||% "")
    updateTextAreaInput(session, "prob_background", value = p$background %||% "")
    updateTextInput(session, "prob_save_name", value = p$name %||% "")
    showNotification(sprintf("Opened \u201c%s\u201d (%d round%s).", p$name %||% basename(f), length(p$iterations %||% list()),
                             if (length(p$iterations %||% list()) == 1) "" else "s"), type = "message")
  })
  observeEvent(input$prob_delete, {
    d <- prob_saved_now(); f <- input$prob_saved %||% ""
    if (!nzchar(f) || !f %in% d$file) { showNotification("No saved definition chosen.", type = "warning"); return() }
    showModal(modalDialog(title = "Delete a saved problem definition",
      sprintf("Delete \u201c%s\u201d, with its %d round(s) of clarification? This cannot be undone.", d$name[d$file == f][1], d$rounds[d$file == f][1]),
      footer = tagList(modalButton("Cancel"), actionButton("prob_delete_ok", "Delete", class = "btn-danger"))))
  })
  observeEvent(input$prob_delete_ok, {
    d <- prob_saved_now(); f <- input$prob_saved %||% ""; nm <- d$name[d$file == f][1]
    removeModal()
    if (!isTRUE(prob_delete(f, prob_dir(APP_DIR)))) { showNotification("Could not delete it.", type = "error"); return() }
    if (identical(rv$prob$name, nm)) { p <- rv$prob; p$name <- NULL; rv$prob <- p }   # the open definition stays, unsaved
    prob_list_bump()
    showNotification(sprintf("Deleted \u201c%s\u201d.", nm), type = "message")
  })
  output$prob_estimate <- renderUI({
    if (is.null(input$prob_drafter)) return(NULL)                     # the lists are still being filled in
    pr <- list(drafter = list(provider = input$prob_drafter %||% ""), challenger = list(provider = input$prob_challenger %||% ""))
    if (!nzchar(pr$drafter$provider)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- prob_estimate(cfg, pr, nchar(paste(input$prob_text %||% "", input$prob_background %||% "")))
    span(class = "small", sprintf(" %d AI calls, roughly $%.3f-$%.3f.", e$calls, e$low, e$high),
         if (identical(pr$drafter$provider, pr$challenger$provider)) span(class = "text-muted", " The same provider checking its own draft is a weaker check."),
         if (prob_analysed(rv$prob)) span(class = "text-muted", " Analysing again replaces the analysis below, with your edits."))
  })
  # A finished job: a failed one leaves the analysis as it was.
  prob_apply <- function(js, what) {
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(ok = FALSE, error = paste("unexpected error --", js$error %||% "?"), usage = list())
    record_job_usage("prob", r$usage %||% list())
    for (n in r$notes %||% character(0)) log_event("WARN", paste0("Problem: ", n))
    jrows <- tryCatch({ job <- job_last[["prob"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    lab <- if (identical(what, "refine")) "Refining the problem" else "Problem analysis"
    if (!isTRUE(r$ok) || !prob_analysed(r)) {
      log_event("ERROR", paste0(lab, " failed: ", r$error %||% "?"))
      showNotification(paste0(lab, " failed: ", r$error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    cost <- rca_cost(jrows, r$usage, cfg)
    r$cost <- if (identical(what, "refine")) rca_cost_add(isolate(rv$prob)$cost, cost) else cost
    r$pending <- NULL                                   # the answers typed in Clarify are now in r$answered
    rv$prob_ai_filled <- list(); prob_chatbot_msg(NULL)   # the questions change with a new round
    r$usage <- list()
    saved <- if (nzchar(r$name %||% "")) tryCatch({ f <- prob_save(r, r$name, prob_dir(APP_DIR)); r$saved_at <- Sys.time(); TRUE },
                                                  error = function(e) { log_event("WARN", paste("Problem definition not saved:", conditionMessage(e))); FALSE }) else FALSE
    rv$prob <- r; prob_bump(); if (saved) prob_list_bump()
    showNotification(paste0(lab, " done.", if (saved) paste0(" Saved as \u201c", r$name, "\u201d.") else "", if (length(r$analysis$ambiguities)) sprintf(" %d question%s to answer in step 2.",
                     length(r$analysis$ambiguities), if (length(r$analysis$ambiguities) == 1) "" else "s") else ""), type = "message")
  }
  observeEvent(input$prob_run, {
    txt <- trimws(input$prob_text %||% "")
    if (!nzchar(txt)) { showNotification("Write the problem first (or copy the Planner's topic).", type = "warning"); return() }
    rl <- prob_roles()
    if (!nzchar(rl$drafter$provider)) { showNotification("Choose a drafter that has a key.", type = "warning"); return() }
    sec <- bg_keys_roles(rl)
    p <- prob_new(txt, input$prob_background %||% "")
    # Sent from the Topic Finder and not edited into another problem: say so on the record.
    if (!is.null(rv$prob_origin) && identical(.prob_norm(rv$prob_origin$text %||% ""), .prob_norm(txt)))
      p[["origin"]] <- rv$prob_origin[setdiff(names(rv$prob_origin), "text")]
    old <- rv$prob                                         # the same problem analysed again: one record, one log, one name
    if (prob_present(old) && identical(.prob_norm(old$original), .prob_norm(txt))) {
      p[["origin"]] <- p[["origin"]] %||% old[["origin"]]   # [[ ]]: $ would partially match "original"
      p$iterations <- old$iterations; p$name <- old$name; p$answered <- old$answered; p$used <- old$used
      p$used_statement <- old$used_statement; p$analysis <- old$analysis   # (the analysis is replaced when the job finishes)
      p$structure <- old$structure                                         # kept; marked out of date if the underlying problem changes
    }
    log_event("INFO", sprintf("Problem analysis started (drafter %s, challenger %s).", rl$drafter$provider, rl$challenger$provider))
    if (job_start("prob", "prob_job_analyse", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Problem analysis", on_done = function(js) prob_apply(js, "analyse"))) rv$prob_job_where <- "run"
  })
  # Step 2: the questions, with the user's answers kept while they type.
  output$prob_clarify <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "No analysis yet: write the problem and press 'Analyse the problem'."))
    am <- p$analysis$ambiguities; typed <- prob_pending_for(p)
    tagList(
      if (!length(am)) p(class = "small", "No ambiguous wording found.") else
        tagList(p(class = "small", "Answer what you can; leave the rest blank. Your answers are treated as authoritative; answers filled in from a chatbot (below) are passed on as suggestions, not as yours."),
          lapply(seq_along(am), function(k) { x <- am[[k]]
            div(style = "margin-bottom:6px;",
                textInput(paste0("prob_ans_", k), HTML(paste0("&ldquo;<b>", htmltools::htmlEscape(x$quote), "</b>&rdquo; -- ",
                                                             htmltools::htmlEscape(x$question))), value = typed[k], width = "100%",
                          placeholder = if (length(x$readings)) paste("e.g.", paste(x$readings, collapse = " / ")) else "")) })),
      # No one to answer? Copy the questions, with the problem, as a prompt for any chatbot, and
      # paste its reply back (the user's request, 1 Jan 2027). Nothing is sent by the app.
      if (length(am)) tags$details(class = "small", style = "margin:4px 0 10px 0;",
        tags$summary(tags$b("No one can answer? Ask a chatbot")),
        p(style = "margin-top:6px;", "Copies the problem, its background and these questions as a prompt for any chatbot (ChatGPT, Claude, Gemini...). ",
          "Paste its reply below and press Fill: the answers go into the boxes, marked as the chatbot's. The prompt contains your problem text."),
        actionButton("prob_chatbot_copy", "Copy questions as a chatbot prompt", class = "btn-sm", icon = icon("clipboard")),
        tags$details(style = "margin:6px 0;", tags$summary("Show the prompt"), verbatimTextOutput("prob_chatbot_prompt_txt")),
        textAreaInput("prob_chatbot_reply", "Paste the chatbot's reply here", rows = 5, width = "100%",
                      placeholder = "A1: ...\nA2: ..."),
        checkboxInput("prob_chatbot_replace", "Also replace answers already typed", value = FALSE),
        actionButton("prob_chatbot_fill", "Fill the answers", class = "btn-sm btn-primary", icon = icon("file-import")),
        uiOutput("prob_chatbot_status")),
      textAreaInput("prob_corrections", "Anything else to correct? (for example: out of scope -- urban clinics)", rows = 2, width = "100%"),
      div(actionButton("prob_refine", "Refine with my answers", class = "btn-sm btn-primary"),
          span(class = "small text-muted", sprintf(" 1 AI call, roughly $%.3f. Your table edits are included.",
               prob_estimate(cfg, list(drafter = list(provider = input$prob_drafter %||% "")), refine = TRUE)$high))))
  })
  # ---- answers from an outside chatbot (R/problem_engine.R: prob_chatbot_prompt) ----
  # rv$prob_ai_filled: question key -> the answer the chatbot gave. An answer still as filled is
  # the chatbot's; one the user has changed is the user's.
  prob_sources_now <- function(p, typed) {
    am <- p$analysis$ambiguities %||% list(); filled <- isolate(rv$prob_ai_filled) %||% list()
    vapply(seq_along(am), function(k) { f <- filled[[.prob_qkey(am[[k]])]]
      if (!is.null(f) && nzchar(trimws(typed[k] %||% "")) && identical(trimws(typed[k]), trimws(f))) "chatbot" else "user" }, "")
  }
  prob_ai_filled_from <- function(p) {   # after a load: the pending answers marked as the chatbot's
    out <- list(); for (x in p$pending %||% list()) if (identical(x$source, "chatbot")) out[[.prob_qkey(x)]] <- .cae_str(x$answer); out
  }
  prob_chatbot_text <- reactive({ rv$prob_rev; p <- rv$prob; if (!prob_analysed(p)) "" else prob_chatbot_prompt(p) })
  output$prob_chatbot_prompt_txt <- renderText(prob_chatbot_text())
  observeEvent(input$prob_chatbot_copy, {
    txt <- prob_chatbot_text()
    if (!nzchar(txt)) return(showNotification("There are no questions to copy.", type = "warning"))
    session$sendCustomMessage("clipboard_copy", txt)
    showNotification("Copied. Paste it into any chatbot, then paste its reply into the box below and press Fill.", type = "message", duration = 8)
  })
  prob_chatbot_msg <- reactiveVal(NULL)
  output$prob_chatbot_status <- renderUI({ m <- prob_chatbot_msg(); if (is.null(m)) NULL else p(class = "small", style = "margin-top:6px;", m) })
  observeEvent(input$prob_chatbot_fill, {
    p <- rv$prob; am <- p$analysis$ambiguities %||% list(); if (!length(am)) return()
    ans <- prob_parse_chatbot_answers(input$prob_chatbot_reply %||% "", length(am))
    if (!any(nzchar(ans))) {
      prob_chatbot_msg("No answers found. The reply should have lines starting A1:, A2: ... (or 1., 2. ...), as the prompt asks.")
      return(showNotification("No answers found in the reply.", type = "warning"))
    }
    filled <- rv$prob_ai_filled %||% list(); n_fill <- 0L; n_kept <- 0L; replace <- isTRUE(input$prob_chatbot_replace)
    for (k in seq_along(am)) {
      if (!nzchar(ans[k])) next
      cur <- trimws(input[[paste0("prob_ans_", k)]] %||% "")
      if (nzchar(cur) && !replace && !identical(cur, trimws(filled[[.prob_qkey(am[[k]])]] %||% ""))) { n_kept <- n_kept + 1L; next }
      updateTextInput(session, paste0("prob_ans_", k), value = ans[k])
      filled[[.prob_qkey(am[[k]])]] <- ans[k]; n_fill <- n_fill + 1L
    }
    rv$prob_ai_filled <- filled
    n_none <- sum(!nzchar(ans))
    msg <- paste0("Filled ", n_fill, " of ", length(am), " answer", if (length(am) == 1) "" else "s", " from the chatbot",
                  if (n_kept) paste0("; kept ", n_kept, " you had typed (tick the box to replace them)") else "",
                  if (n_none) paste0("; ", n_none, " left blank (UNKNOWN or missing)") else "",
                  ". Check them, change any you know better, then press Refine: answers still as filled go in as the chatbot's suggestions.")
    prob_chatbot_msg(msg); log_event("INFO", paste("Problem:", msg))
  })
  # The record with the answers typed in Clarify but not yet refined: the report,
  # a saved definition and a session carry them.
  prob_now <- function(p = isolate(rv$prob)) {
    if (!prob_analysed(p)) return(p)
    am <- p$analysis$ambiguities %||% list()
    if (length(am) && any(vapply(seq_along(am), function(k) !is.null(isolate(input[[paste0("prob_ans_", k)]])), TRUE)))
      { typed <- vapply(seq_along(am), function(k) isolate(input[[paste0("prob_ans_", k)]]) %||% "", "")
        p <- prob_with_pending(p, typed, prob_sources_now(p, typed)) }
    p
  }
  observeEvent(input$prob_refine, {
    p <- rv$prob; if (!prob_analysed(p)) return()
    am <- p$analysis$ambiguities
    typed <- vapply(seq_along(am), function(k) trimws(input[[paste0("prob_ans_", k)]] %||% ""), ""); src <- prob_sources_now(p, typed)
    p$answers <- lapply(seq_along(am), function(k) list(quote = am[[k]]$quote, question = am[[k]]$question, answer = typed[k], source = src[k]))
    p$corrections <- trimws(input$prob_corrections %||% "")
    st <- trimws(input$prob_statement_edit %||% "")
    if (nzchar(st)) p$analysis$statement <- st                     # an edited statement is the starting point
    if (!any(nzchar(vapply(p$answers, `[[`, "", "answer"))) && !nzchar(p$corrections))
      showNotification("No answers or corrections: the revision works from your table edits only.", type = "message")
    rl <- prob_roles(); sec <- bg_keys_roles(rl["drafter"])
    rv$prob <- p
    if (job_start("prob", "prob_job_refine", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Refining the problem", on_done = function(js) prob_apply(js, "refine"))) rv$prob_job_where <- "refine"
  })
  # Step 3: the analysis. The tables are drawn when an analysis arrives or a row
  # is added; a cell edit updates the record (and the criteria's status) in place.
  output$prob_analysis_head <- renderUI({
    p <- rv$prob; if (!prob_analysed(p)) return(NULL)
    a <- p$analysis
    tagList(
      if (length(a$flags)) div(class = "small", style = "color:#B26A00;margin-bottom:6px;", HTML(paste(htmltools::htmlEscape(a$flags), collapse = "<br>"))),
      p(tags$b("Underlying problem: "), a$underlying_problem %||% ""),
      if (length(p$notes)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(p$notes), collapse = "<br>"))),
      if (!is.null(p$cost)) p(class = "small text-muted", paste0("Cost: ", rca_cost_line(p$cost))))
  })
  prob_tab <- function(which, disable = integer(0)) DT::renderDT({
    rv$prob_rev; rv$prob_tables_rev
    df <- prob_tables(isolate(rv$prob)$analysis)[[which]]
    dt <- DT::datatable(df, rownames = FALSE, selection = "none", class = "compact",
                        editable = list(target = "cell", disable = list(columns = disable)),
                        options = list(dom = "t", paging = FALSE, language = list(emptyTable = "None yet.")))
    # the rules' verdict in colour; assumptions in red, as in Root Cause
    if (identical(which, "criteria")) dt <- DT::formatStyle(dt, "Status", fontWeight = "600",
      color = DT::styleEqual(c("measurable", "measurable, no timeframe", "not measurable"), c("#2E7D32", "#B26A00", RCA_ASSUMPTION_RED)))
    if (identical(which, "assumptions")) dt <- DT::formatStyle(dt, "Assumption", color = RCA_ASSUMPTION_RED)
    dt
  })
  output$prob_symptoms <- prob_tab("symptoms")
  output$prob_scope <- prob_tab("scope")
  output$prob_criteria <- prob_tab("criteria", disable = 6L)         # Status: set by the rules
  output$prob_assumptions <- prob_tab("assumptions")
  for (w in c("symptoms", "scope", "criteria", "assumptions")) local({
    which <- w
    observeEvent(input[[paste0("prob_", which, "_cell_edit")]], {
      p <- rv$prob; if (!prob_analysed(p)) return()
      df <- prob_tables(p$analysis)[[which]]
      df <- DT::editData(df, input[[paste0("prob_", which, "_cell_edit")]], rownames = FALSE)
      p$analysis <- prob_apply_table(p$analysis, which, df); p$edited <- TRUE
      rv$prob <- p
      new <- prob_tables(p$analysis)[[which]]
      if (nrow(new) != nrow(df)) rv$prob_tables_rev <- (isolate(rv$prob_tables_rev) %||% 0) + 1   # a row was removed: redraw
      else DT::replaceData(DT::dataTableProxy(paste0("prob_", which)), new, rownames = FALSE, resetPaging = FALSE)
    })
    observeEvent(input[[paste0("prob_add_", which)]], {
      p <- rv$prob; if (!prob_analysed(p)) { showNotification("Analyse the problem first.", type = "warning"); return() }
      p$analysis <- prob_add_row(p$analysis, which); p$edited <- TRUE
      rv$prob <- p; rv$prob_tables_rev <- (isolate(rv$prob_tables_rev) %||% 0) + 1
    })
  })
  output$prob_scope_extra <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob); if (!prob_analysed(p)) return(NULL)
    layout_columns(col_widths = c(6, 6),
      textInput("prob_time_horizon", "Time horizon", value = p$analysis$scope$time_horizon %||% "", width = "100%"),
      textInput("prob_geography", "Geography", value = p$analysis$scope$geography %||% "", width = "100%"))
  })
  observeEvent(list(input$prob_time_horizon, input$prob_geography), {
    p <- rv$prob; if (!prob_analysed(p)) return()
    th <- input$prob_time_horizon %||% p$analysis$scope$time_horizon; ge <- input$prob_geography %||% p$analysis$scope$geography
    if (identical(th, p$analysis$scope$time_horizon) && identical(ge, p$analysis$scope$geography)) return()
    p$analysis$scope$time_horizon <- th; p$analysis$scope$geography <- ge; p$edited <- TRUE
    rv$prob <- p
  }, ignoreInit = TRUE)
  # ---- Step 4: the structure (R/problem_structure.R; the user's design, 2026-12-26) ----
  # Runs in the Problem job slot (one problem job at a time). Only p$structure is
  # taken from the finished job, so edits made meanwhile are kept.
  output$prob_job_status_structure <- prob_status_at("structure")
  output$pst_estimate <- renderUI({
    if (is.null(input$prob_drafter)) return(NULL)
    if (!prob_analysed(rv$prob)) return(span(class = "small text-muted", " Analyse the problem first."))
    pr <- list(drafter = list(provider = input$prob_drafter %||% ""), challenger = list(provider = input$prob_challenger %||% ""))
    if (!nzchar(pr$drafter$provider)) return(span(class = "text-danger small", " No provider with a key (Settings)."))
    e <- pst_estimate(cfg, pr, nchar(pst_source(rv$prob)))
    span(class = "small", sprintf(" %d AI calls, roughly $%.3f-$%.3f, by the drafter and challenger above.", e$calls, e$low, e$high),
         if (pst_present(rv$prob)) span(class = "text-muted", " Diagnosing again replaces the types below and your decisions on them."))
  })
  pst_bump <- function() rv$pst_rev <- (isolate(rv$pst_rev) %||% 0) + 1
  pst_apply <- function(js) {
    if (identical(js$state, "cancelled")) return(invisible())
    r <- if (identical(js$state, "done")) js$result else list(structure_error = paste("unexpected error --", js$error %||% "?"))
    s <- r$structure
    if (!is.null(r$structure_error) || !is.list(s) || !isTRUE(s$ok)) {
      log_event("ERROR", paste0("Problem structure failed: ", r$structure_error %||% "?"))
      showNotification(paste0("Problem structure failed: ", r$structure_error %||% "?"), type = "error", duration = 10); return(invisible())
    }
    record_job_usage("prob", s$usage %||% list())
    for (n in s$notes %||% character(0)) log_event("WARN", paste0("Problem structure: ", n))
    jrows <- tryCatch({ job <- job_last[["prob"]]; d <- usage_read(since = job$started); d[d$job_id == job$id, , drop = FALSE] },
                      error = function(e) NULL)
    s$cost <- rca_cost(jrows, s$usage, cfg); s$usage <- list()
    p <- rv$prob; if (!prob_present(p)) return(invisible())
    p$structure <- s
    saved <- if (nzchar(p$name %||% "")) tryCatch({ prob_save(p, p$name, prob_dir(APP_DIR)); p$saved_at <- Sys.time(); TRUE },
                                                  error = function(e) { log_event("WARN", paste("Problem definition not saved:", conditionMessage(e))); FALSE }) else FALSE
    rv$prob <- p; pst_bump(); if (saved) prob_list_bump()
    n <- length(s$types)
    showNotification(paste0("Structure diagnosed: ", n, " type", if (n == 1) "" else "s", ". Confirm or reject each in step 4.",
                            if (saved) paste0(" Saved as \u201c", p$name, "\u201d.") else ""), type = "message")
  }
  observeEvent(input$pst_run, {
    p <- prob_now(rv$prob)
    if (!prob_analysed(p)) { return(step_block("Analyse the problem first.", c("Problem tab, step 1: Analyse the problem."))) }
    rl <- prob_roles()
    if (!nzchar(rl$drafter$provider)) { showNotification("Choose a drafter that has a key.", type = "warning"); return() }
    sec <- bg_keys_roles(rl)
    log_event("INFO", sprintf("Problem structure started (drafter %s, challenger %s).", rl$drafter$provider, rl$challenger$provider))
    if (job_start("prob", "pst_job_diagnose", list(prob = p, cfg = cfg, roles = sec$roles, language = input$language %||% ""),
                  sec$secrets, label = "Problem structure", on_done = pst_apply)) rv$prob_job_where <- "structure"
  })
  # The types, each with its evidence and the user's decision. Drawn when a
  # diagnosis arrives or a type is added; a decision updates the record in place.
  output$pst_view <- renderUI({
    rv$pst_rev; rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "Analyse the problem first; then diagnose its structure here."))
    if (!pst_present(p)) return(p(class = "text-muted", "Not diagnosed yet."))
    s <- p$structure
    col <- c(high = "#C62828", medium = "#B26A00", low = "#5B6B7A")
    rows <- lapply(seq_along(s$types), function(k) {
      x <- s$types[[k]]
      div(style = paste0("border-left:3px solid ", col[[x$severity]] %||% "#CBD2D9", ";padding:4px 10px;margin-bottom:10px;"),
        div(tags$b(x$name), span(class = "small text-muted", paste0(" (", x$id, ", ", pst_family_name(cfg, x$family), ")")),
            span(class = "small", HTML(paste0(" -- confidence <b>", htmltools::htmlEscape(x$confidence), "</b>, severity <b>",
                 htmltools::htmlEscape(x$severity), "</b>",
                 if (identical(x$source, "challenger")) " -- added by the challenger" else if (identical(x$source, "you")) " -- added by you" else "")))),
        if (nzchar(x$quote)) div(class = "small", HTML(paste0("&ldquo;", htmltools::htmlEscape(x$quote), "&rdquo;"))),
        if (nzchar(x$why)) div(class = "small", x$why),
        if (nzchar(x$implication)) div(class = "small text-muted", paste("For the analysis:", x$implication)),
        if (nzchar(x$dispute)) div(class = "small", style = "color:#B26A00;", paste("Disputed by the challenger:", x$dispute)),
        radioButtons(paste0("pst_status_", k), NULL, choices = stats::setNames(names(PST_STATUSES), PST_STATUSES),
                     selected = x$status, inline = TRUE))
    })
    have <- vapply(s$types, function(x) as.integer(x$id), 0L)
    left <- Filter(function(t) !(as.integer(t$id) %in% have), pst_types(cfg))
    fams <- unique(vapply(left, function(t) t$family, ""))
    add_ch <- stats::setNames(lapply(fams, function(f) { ts <- Filter(function(t) identical(t$family, f), left)
      stats::setNames(as.character(vapply(ts, function(t) as.integer(t$id), 0L)), vapply(ts, function(t) paste0(t$id, ". ", t$name), "")) }),
      vapply(fams, function(f) pst_family_name(cfg, f), ""))
    fr <- s$framings %||% list()
    frame <- function(lab, txt, id) div(style = "margin-bottom:6px;", tags$b(paste0(lab, ": ")), txt,
                                        if (nzchar(txt %||% "")) actionLink(id, "use as the statement", style = "margin-left:6px;"))
    tagList(
      if (pst_stale(p)) div(class = "small text-warning", style = "margin:6px 0;", "The problem or its underlying problem has changed since this was diagnosed: diagnose it again."),
      if (nzchar(s$difficulty %||% "")) p(style = "margin-top:8px;", tags$b("Why it is hard: "), s$difficulty),
      if (nzchar(s$answer_shape %||% "")) p(tags$b("Answer to expect: "), PST_SHAPES[[s$answer_shape]]),
      if (length(pst_task_kinds(cfg))) div(style = "display:flex;gap:12px;align-items:flex-end;flex-wrap:wrap;",
        div(style = "flex:0 1 45%;", selectInput("pst_task_kind", "Kind of task", width = "100%", selected = s$task_kind %||% "",
          choices = c(list("Not set" = ""), stats::setNames(vapply(pst_task_kinds(cfg), function(k) k$id, ""), vapply(pst_task_kinds(cfg), function(k) k$name, ""))))),
        div(style = "flex:1 1 45%;padding-bottom:1rem;", class = "small text-muted", s$task_kind_why %||% "")),
      if (length(rows)) rows else p(class = "text-muted", "No structural difficulty was found."),
      if (length(left)) div(style = "display:flex;gap:8px;align-items:flex-end;",
        div(style = "flex:0 1 60%;", selectInput("pst_add_id", "Add a type the diagnosis missed", choices = c(list("Choose a type" = ""), add_ch), width = "100%")),
        div(style = "padding-bottom:1rem;", actionButton("pst_add", "Add", class = "btn-sm"))),
      uiOutput("pst_methods_ui"),
      selectInput("pst_primary", "Primary method", width = "60%", selected = s$primary %||% "",
        choices = c(list("The best scored (suggested)" = ""), {
          ms <- Filter(function(m) !identical(m$id, "argument_check"), pst_taxonomy(cfg)$methods %||% list())
          stats::setNames(vapply(ms, function(m) m$id, ""), vapply(ms, function(m) m$name, "")) })),
      h6("Framings"),
      frame("Original", fr$original, "pst_use_original"),
      frame("Diagnostic", fr$diagnostic, "pst_use_diagnostic"),
      frame("Solution-neutral", fr$solution_neutral, "pst_use_neutral"),
      if (length(s$flags)) div(class = "small", style = "color:#B26A00;", HTML(paste(htmltools::htmlEscape(s$flags), collapse = "<br>"))),
      if (length(s$notes)) p(class = "small text-muted", HTML(paste(htmltools::htmlEscape(s$notes), collapse = "<br>"))),
      if (!is.null(s$cost)) p(class = "small text-muted", paste0("Cost: ", rca_cost_line(s$cost))))
  })
  output$pst_methods_ui <- renderUI({
    p <- rv$prob; if (!pst_present(p)) return(NULL)
    ap <- p$structure$approach
    if (is.null(ap)) return(p(class = "small text-muted", "No method suggested: no type or kind of task was found, or every type is rejected."))
    one <- function(m, lab) tags$li(tags$b(paste0(lab, ": ", m$name)), paste0(" -- ", m$what), br(),
                                    span(class = "small text-muted", paste0("because of: ", paste(m$because, collapse = ", "))))
    st <- ap$settings
    div(h6(pst_approach_title(ap)),
        tags$ul(one(ap$primary, "Primary"), lapply(ap$secondary %||% list(), one, "Secondary")),
        if (!is.null(st)) p(class = "small", style = "margin-top:-6px;", tags$b("Debate settings it suits: "),
          paste0(st$mode, " mode, ", st$moderator, " moderator, ", st$objective, " objective, ",
                 if (identical(st$panel, "five_role")) "five-role panel" else "free choice of experts", ".")),
        p(class = "small text-muted", style = "margin-top:-6px;",
          "Worked out from the kind of task and the types you have not rejected (a disputed type counts for half until you confirm it). ",
          "'Use for the debate' sends the Planner the confirmed types, the undisputed suspected ones and this approach; ",
          "the settings change only when you press 'Apply' on the Planner tab."),
        if (length(p$structure$resolution$rules)) HTML(pst_rules_html(p$structure)))
  })
  for (k in seq_len(40)) local({
    k <- k; id <- paste0("pst_status_", k)
    observeEvent(input[[id]], {
      p <- rv$prob; if (!pst_present(p) || k > length(p$structure$types)) return()
      v <- input[[id]]; if (identical(v, p$structure$types[[k]]$status)) return()
      p$structure <- pst_set_status(p$structure, k, v, cfg); rv$prob <- p
    }, ignoreInit = TRUE)
  })
  observeEvent(input$pst_task_kind, {
    p <- rv$prob; if (!pst_present(p) || identical(input$pst_task_kind, p$structure$task_kind %||% "")) return()
    before <- p$structure
    p$structure <- pst_set_task_kind(p$structure, cfg, input$pst_task_kind); rv$prob <- p
    sent <- !identical(prob_use_state(p, "debate"), "unused")
    showNotification(paste0("Kind of task: ", if (nzchar(p$structure$task_kind_name %||% "")) p$structure$task_kind_name else "not set", ". ",
                            pst_change_note(before, p$structure),
                            if (sent) " Send it to the Planner again (Use for the debate) for the debate to get it." else ""),
                     type = "message", duration = 10)
  }, ignoreInit = TRUE)
  observeEvent(input$pst_primary, {
    p <- rv$prob; if (!pst_present(p) || identical(input$pst_primary, p$structure$primary %||% "")) return()
    p$structure <- pst_set_primary(p$structure, cfg, input$pst_primary); rv$prob <- p
  }, ignoreInit = TRUE)
  # The Planner tab: the approach the Problem tab sent, and its settings on request.
  output$pst_planner_note <- renderUI({
    p <- rv$prob; used <- p$used_statement
    if (is.null(used) || !identical(trimws(input$topic %||% ""), trimws(used)) || !pst_present(p) || pst_stale(p)) return(NULL)
    ap <- p$structure$approach; if (is.null(ap)) return(NULL)
    st <- ap$settings
    same <- !is.null(st) && identical(input$mode, st$mode) && identical(input$objective, st$objective) &&
      identical(input$panel_design, st$panel) && identical(input$moderator, st$moderator)
    div(class = "small", style = "margin:-4px 0 10px 0;padding:6px 10px;border-left:3px solid #6C8EBF;background:#F5F8FC;",
      icon("shapes"), tags$b(" Approach from the Problem tab: "),
      paste0(ap$primary$name, if (length(ap$secondary)) paste0(" (with ", paste(vapply(ap$secondary, function(m) m$name, ""), collapse = " and "), ")") else "", "."),
      if (!is.null(st)) tagList(br(), "Suits: ", paste0(st$mode, " mode, ", st$moderator, " moderator, ", st$objective, " objective, ",
                                                       if (identical(st$panel, "five_role")) "five-role panel." else "free choice of experts."),
        if (same) span(class = "text-success", " Your settings match.")
        else actionLink("pst_apply_settings", "Apply these settings", style = "margin-left:6px;")))
  })
  # The Problem tab method's debate settings -- ONE function for "Apply these
  # settings" and "Use for the debate" (2026-12-27: one set the panel, the other
  # did not). A narrative target works only in the Narrative Forge mode, so when
  # one is set the mode and its settings are left alone, and the user is told.
  # @return a sentence on what was done ("" when there was nothing to apply)
  apply_method_settings <- function(st, method = "") {
    if (is.null(st) || !nzchar(st$mode %||% "")) return("")
    if (identical(isolate(input$mode), "Narrative Forge") && nzchar(isolate(input$narrative_type) %||% "")) {
      log_event("INFO", paste0("Problem method settings (", st$mode, ") not applied: a narrative target is set, and it works only in the Narrative Forge mode."))
      return(paste0(" The method suits the ", st$mode, " mode, but your narrative target needs Narrative Forge, so the mode was kept."))
    }
    ok <- function(v, list) nzchar(v %||% "") && v %in% list
    if (ok(st$mode, cfg_names(cfg$debate_modes))) updateSelectInput(session, "mode", selected = st$mode)
    if (ok(st$moderator, cfg_names(cfg$moderators))) updateSelectInput(session, "moderator", selected = st$moderator)
    if (ok(st$objective, cfg_names(cfg$objectives))) updateSelectInput(session, "objective", selected = st$objective)
    if (nzchar(st$panel %||% "")) updateRadioButtons(session, "panel_design", selected = st$panel)
    log_event("INFO", sprintf("Problem method%s applied: %s mode, %s moderator, %s objective, %s panel.",
                              if (nzchar(method)) paste0(" (", method, ")") else "", st$mode, st$moderator %||% "", st$objective %||% "", st$panel %||% ""))
    paste0(" Debate settings: ", st$mode, " mode, ", st$moderator %||% "", " moderator, ", st$objective %||% "", " objective, ",
           if (identical(st$panel, "five_role")) "five-role panel" else "free choice of experts",
           if (nzchar(st$structure_note %||% "")) paste0(" (", st$structure_note, ")") else "", ".")
  }
  observeEvent(input$pst_apply_settings, {
    st <- rv$prob$structure$approach$settings; if (is.null(st)) return()
    msg <- apply_method_settings(st, rv$prob$structure$approach$primary$name %||% "")
    showNotification(paste0("Applied.", msg), type = "message", duration = 8)
  })
  observeEvent(input$pst_add, {
    p <- rv$prob; id <- input$pst_add_id %||% ""
    if (!pst_present(p) || !nzchar(id)) { showNotification("Choose a type to add.", type = "warning"); return() }
    p$structure <- pst_add_type(p$structure, cfg, id); rv$prob <- p; pst_bump()
  })
  pst_use_framing <- function(which) {
    p <- rv$prob; if (!pst_present(p) || !prob_analysed(p)) return()
    txt <- trimws(p$structure$framings[[which]] %||% ""); if (!nzchar(txt)) return()
    p$analysis$statement <- txt; p$analysis <- prob_check(p$analysis); rv$prob <- p
    updateTextAreaInput(session, "prob_statement_edit", value = txt)
    showNotification("Copied into the precise statement (step 5). Press 'Use for the debate' to send it to the Planner.", type = "message")
  }
  observeEvent(input$pst_use_original, pst_use_framing("original"))
  observeEvent(input$pst_use_diagnostic, pst_use_framing("diagnostic"))
  observeEvent(input$pst_use_neutral, pst_use_framing("solution_neutral"))
  # Step 5: the statement beside the original; "Use for the debate".
  output$prob_statement_ui <- renderUI({
    rv$prob_rev; p <- isolate(rv$prob)
    if (!prob_analysed(p)) return(p(class = "text-muted", "The precise statement appears here after the analysis."))
    layout_columns(col_widths = c(5, 7),
      div(p(class = "small text-muted", style = "margin-bottom:2px;", "Your original"),
          div(style = "border-left:3px solid #CBD2D9;padding:6px 10px;color:#5B6B7A;", p$original)),
      div(textAreaInput("prob_statement_edit", "Precise statement (edit it if you like)", value = p$analysis$statement %||% "", rows = 4, width = "100%"),
          div(actionButton("prob_use", "Use for the debate", icon = icon("arrow-right"), class = "btn-success"),
              actionButton("prob_to_invention", "Use for an invention brief", icon = icon("lightbulb"), class = "btn-sm"),
              downloadButton("prob_pdf", "Problem definition (PDF)", class = "btn-sm")),
          uiOutput("prob_use_status")))
  })
  output$prob_use_status <- renderUI({
    p <- rv$prob; used <- p$used_statement
    deb <- if (is.null(used)) p(class = "small text-muted", style = "margin-top:6px;",
      "'Use for the debate' writes this statement into the Planner's Topic, and the scope, assumptions and success criteria into its ",
      "Problem details. 'Use for an invention brief' puts the definition in the Invention tab's problem. Root Cause can add the ",
      "symptoms as effects, and the Workbench can give every question the definition as background.")
    else if (!identical(trimws(input$topic %||% ""), trimws(used))) p(class = "small text-warning", style = "margin-top:6px;", "The Planner's topic has been changed since this definition was used.")
    else if (identical(prob_use_state(p, "debate"), "changed")) p(class = "small text-warning", style = "margin-top:6px;",
      "The definition has changed since it was sent to the Planner: press 'Use for the debate' again to update it.")
    else p(class = "small text-success", style = "margin-top:6px;", "In use as the Planner's topic.")
    tagList(deb, if (nzchar(prob_uses_line(p))) p(class = "small text-muted", prob_uses_line(p)))
  })
  # The Invention tab's problem, from the record (a button here, a link there).
  prob_send_invention <- function() {
    p <- rv$prob; if (!prob_analysed(p)) { showNotification("Analyse the problem on the Problem tab first.", type = "warning"); return(invisible()) }
    st <- trimws(input$prob_statement_edit %||% "")
    if (nzchar(st)) { p$analysis$statement <- st; p$analysis <- prob_check(p$analysis) }
    txt <- prob_invention_problem(p)
    updateTextAreaInput(session, "inv_problem", value = txt)
    rv$prob <- prob_mark_used(p, "invention", txt)
    log_event("INFO", "Problem definition copied into the Invention tab's problem.")
    showNotification("The definition is now the Invention tab's problem. Choose the kind of invention there and press 'Draft the brief'.",
                     type = "message", duration = 8)
  }
  observeEvent(input$prob_to_invention, prob_send_invention())
  observeEvent(input$inv_copy_problem, prob_send_invention())
  output$inv_from_problem <- renderUI({
    p <- rv$prob; if (!prob_analysed(p)) return(NULL)
    u <- p$used$invention
    here <- !is.null(u) && identical(trimws(input$inv_problem %||% ""), trimws(u$text %||% ""))
    div(class = "small", style = "margin:-6px 0 8px 0;",
      if (here && identical(prob_use_state(p, "invention"), "current")) span(class = "text-muted", icon("crosshairs"), " From the Problem tab.")
      else if (here) span(class = "text-warning", "The problem definition has changed since it was copied here. ",
                          actionLink("inv_copy_problem", "Copy it again"))
      else actionLink("inv_copy_problem", "Copy the Problem tab's definition here"))
  })
  # Root Cause: the symptoms as effects.
  output$rca_from_problem <- renderUI({
    p <- rv$prob; if (!prob_analysed(p) || !length(p$analysis$symptoms)) return(NULL)
    n <- length(prob_symptom_effects(p, if (rca_present(rv$rca)) rv$rca$effects else list()))
    if (!n) return(span(class = "small text-muted", style = "margin-left:6px;", "The Problem tab's symptoms are all listed."))
    actionButton("rca_add_symptoms", sprintf("Add the Problem tab's %d symptom%s", n, if (n == 1) "" else "s"),
                 icon = icon("crosshairs"), class = "btn-sm")
  })
  observeEvent(input$rca_add_symptoms, {
    if (rca_busy()) return()
    p <- rv$prob; if (!prob_analysed(p)) return()
    rca_invoked()
    r <- rca_with_topic(if (rca_present(rv$rca)) rv$rca else rca_fresh())
    add <- prob_symptom_effects(p, r$effects)
    for (e in add) { r <- rca_add_effect(r, e); attr(r, "id") <- NULL }
    rv$rca <- r; rv$prob <- prob_mark_used(p, "rootcause")
    showNotification(sprintf("%d symptom%s added as effects. Tick them to analyse.", length(add), if (length(add) == 1) "" else "s"), type = "message")
  })
  # The Workbench: the definition as background for every question.
  output$wb_problem_note <- renderUI({
    p <- rv$prob
    p(class = "small text-muted", style = "margin:-8px 0 8px 0;",
      if (prob_analysed(p)) paste0("Uses: \u201c", substr(p$analysis$statement, 1, 120), if (nchar(p$analysis$statement) > 120) "...\u201d" else "\u201d")
      else "No definition on the Problem tab yet: the questions get none.")
  })
  observeEvent(input$prob_use, {
    p <- rv$prob; if (!prob_analysed(p)) return()
    st <- trimws(input$prob_statement_edit %||% p$analysis$statement %||% "")
    if (!nzchar(st)) { showNotification("The statement is empty.", type = "warning"); return() }
    if (isTRUE(rv$running)) { return(step_block("A deliberation is running. Wait for it to finish, or stop it, first.")) }
    fresh_offer(st, function() prob_use_apply(st), keep_prob = TRUE)   # old work on another problem: start afresh?
  })
  prob_use_apply <- function(st) {
    p <- rv$prob; if (!prob_analysed(p)) return(invisible())
    rv$work_topic <- trimws(st)                            # the tabs' work now belongs to this problem
    p$analysis$statement <- st; p$analysis <- prob_check(p$analysis)
    pd <- prob_problem_details(p, input$problem_details %||% "")
    updateTextAreaInput(session, "topic", value = st)
    updateTextAreaInput(session, "problem_details", value = pd)
    rv$topic_source <- list(source = "problem", text = trimws(st))
    p$used_statement <- st; p$used_at <- Sys.time()
    p <- prob_mark_used(p, "debate", st)
    p$used$debate$resolution <- resolution_context(p, cfg)   # what the consensus is checked against (phase 3)
    rv$prob <- p
    # The recommended method chooses the debate's mode, moderator and objective
    # (the user's choice, 2026-12-26); the Planner keeps them as its recommendation.
    pa <- tryCatch(pst_plan_additions(p, cfg), error = function(e) NULL)
    set_msg <- if (!is.null(pa)) apply_method_settings(pa$settings, pa$method) else ""
    log_event("INFO", "Problem definition sent to the Planner (topic and problem details).")
    sent <- if (pst_present(p) && pst_stale(p)) " The structure is out of date, so it was not sent: diagnose it again on the Problem tab."
            else if (nzchar(pst_debate_text(p))) paste0(" They also carry the problem's structure and the approach (primary method: ",
                                                        p$structure$approach$primary$name %||% "none", ").") else ""
    if (nzchar(set_msg)) sent <- paste0(sent, set_msg)
    if (length(pa$dimensions)) sent <- paste0(sent, " The Planner will add ", length(pa$dimensions), " dimension", if (length(pa$dimensions) == 1) "" else "s", " from the problem's categories.")
    showNotification(paste0("The Planner's topic and problem details now carry this definition.", sent, " Run the Planner next."),
                     type = if (startsWith(sent, " The structure is out")) "warning" else "message", duration = 10)
  }
  output$topic_from_problem <- renderUI({
    used <- rv$prob$used_statement
    if (!is.null(used) && identical(trimws(input$topic %||% ""), trimws(used)))
      p(class = "small", style = "margin-top:-8px;", class = if (identical(prob_use_state(rv$prob, "debate"), "changed")) "text-warning" else "text-muted",
        icon("crosshairs"), if (identical(prob_use_state(rv$prob, "debate"), "changed"))
          " Defined on the Problem tab, which has changed since: send it again from there." else " Defined on the Problem tab.")
  })
  output$prob_pdf <- downloadHandler(
    filename = function() prob_pdf_filename(prob_now(rv$prob), input$prob_save_name %||% ""),   # from "Save this definition as"
    content = function(file) {
      ensure_writable(file)
      p <- prob_now(rv$prob)
      if (!prob_analysed(p)) { text_to_pdf("No problem definition yet.", file, title = "Problem definition"); return() }
      p$analysis$statement <- trimws(input$prob_statement_edit %||% p$analysis$statement)
      p$analysis <- prob_check(p$analysis)
      pdf_or_text(file, function() billed_html(prob_report_html(p), "problem"), function() billed_text(prob_report_text(p), "problem"),
                  title = "Problem definition", subtitle = p$original)
    })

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

  # ---- settings snapshot (R/settings_snapshot.R) -------------------------------------
  # Every setting of every tab, plus what the tabs do not show, as text -- for
  # finding out why a debate project went wrong. Never a key or an email.
  SNAP_TAB_MAP <- tryCatch(snapshot_tab_map(readLines(file.path(APP_DIR, "app.R"), warn = FALSE), APP_TABS), error = function(e) character(0))
  snapshot_now <- function(reason = "downloaded from Settings") {
    vals <- isolate(reactiveValuesToList(input))
    ui <- isolate(rv$ui_keys) %||% list()
    key_lines <- vapply(cfg$providers, function(p) {
      kn <- p$key_name %||% p$id
      src <- if (!isTRUE(p$needs_key)) "needs no key"
             else if (nzchar(Sys.getenv(p$key_env %||% ""))) "key set (environment variable)"
             else if (nzchar(ui[[kn]] %||% "")) "key set (typed, loaded or remembered this session)"
             else if (nzchar((if (exists("API_KEYS")) API_KEYS else list())[[kn]] %||% "")) "key set (keys file)"
             else "no key"
      sprintf("%-12s %s; default model %s; chosen %s", p$id, src, p$default_model %||% "?", model_for(p$id) %||% "(default)")
    }, "")
    ag <- isolate(rv$agents) %||% list()
    agent_lines <- if (length(ag)) vapply(seq_along(ag), function(k) { a <- ag[[k]]
      sprintf("%d. %s -- role %s; provider %s (model %s); reasoning %s; evidence %s; rules %s%s",
              k, a$name %||% "?", a$role %||% "?", a$provider %||% "?", model_for(a$provider %||% "") %||% "default",
              a$reasoning %||% "?", a$evidence %||% "?", if (isTRUE(a$apply_rules)) (if (nzchar(a$rules %||% "")) "own" else "the Planner's") else "none",
              if (isTRUE(a$seeded)) " (placeholder roster)" else "") }, "") else "(no participants yet)"
    pl <- isolate(rv$plan)
    plan_lines <- if (is.null(pl)) "(no plan yet)" else
      c(sprintf("panel design %s; source %s; recommended mode %s, moderator %s; %d experts; %d dimensions; %d questions",
                pl$panel %||% "?", pl$source %||% "?", pl$recommended_mode %||% "?", pl$recommended_moderator %||% "?",
                length(pl$experts), length(pl$dimensions), length(pl$debate_questions)))
    hist <- isolate(rv$history) %||% list()
    cae <- isolate(rv$cae); rca <- isolate(rv$rca); prb <- isolate(rv$prob); inv <- isolate(rv$inv)
    running <- names(Filter(Negate(is.null), isolate(jobs$list) %||% list()))
    work_lines <- c(
      sprintf("debate id %s; %d turns over %d round(s); running now: %s", isolate(rv$debate_id) %||% "(none)", length(hist),
              length(unique(vapply(hist, function(h) as.integer(h$round %||% NA), 0L))), if (isTRUE(isolate(rv$running))) "yes" else "no"),
      sprintf("consensus: %s; claim adjudication: %s", if (is.null(isolate(rv$consensus))) "no" else "yes",
              if (cae_present(cae)) sprintf("%d claims", length(cae$claims)) else "no"),
      sprintf("Root Cause: %s", if (rca_present(rca)) sprintf("%d effects, %d analysed", length(rca$effects), length(rca$analyses)) else "no"),
      sprintf("Problem definition: %s", if (prob_analysed(prb)) sprintf("\u201c%s\u201d, %d round(s)%s", substr(prb$analysis$statement, 1, 90),
              length(prb$iterations %||% list()), if (nzchar(prb$name %||% "")) paste0(", saved as ", prb$name) else "") else "no"),
      sprintf("Invention run: %s", if (inv_present(inv)) sprintf("%s, %d ideas", inv$type %||% "?", length(inv$ideas %||% list())) else "no"),
      sprintf("background jobs running: %s", if (length(running)) paste(running, collapse = ", ") else "none"))
    prefs <- tryCatch(read_ui_prefs()$visible_tabs, error = function(e) character(0))
    header <- c(sprintf("Written: %s (%s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), reason),
                sprintf("App: %s", snapshot_app_version(APP_DIR)),
                sprintf("R %s.%s on %s; shiny %s, bslib %s, htmltools %s, httr2 %s", R.version$major, R.version$minor,
                        utils::sessionInfo()$running %||% R.version$platform, utils::packageVersion("shiny"), utils::packageVersion("bslib"),
                        utils::packageVersion("htmltools"), utils::packageVersion("httr2")),
                sprintf("arXiv lookups: %s", if (source_arxiv_on()) "on" else "off"))
    snapshot_text(vals, SNAP_TAB_MAP, tabs = APP_TABS, header = header,
                  sections = list(`Providers and keys (never the keys themselves)` = key_lines, `Participants (the roster)` = agent_lines,
                                  `Plan` = plan_lines, `The work so far` = work_lines,
                                  `Tabs shown` = if (length(prefs)) paste(prefs, collapse = ", ") else "(all)",
                                  `Configuration files` = snapshot_config_files(CONFIG_DIR)))
  }
  output$dl_settings <- downloadHandler(
    filename = function() out_filename("Settings", "txt"),
    content = function(file) { ensure_writable(file); writeLines(snapshot_now("downloaded from Settings"), file, useBytes = TRUE) })
  # Written by the app itself when a deliberation starts: the exact settings of that run.
  snapshot_save <- function(reason, tag) {
    d <- snapshot_dir(APP_DIR)
    f <- file.path(d, paste0("settings_", gsub("[^A-Za-z0-9_-]", "_", tag), ".txt"))
    ok <- tryCatch({ dir.create(d, recursive = TRUE, showWarnings = FALSE); writeLines(snapshot_now(reason), f, useBytes = TRUE); TRUE },
                   error = function(e) { log_event("WARN", paste("Settings snapshot not written:", conditionMessage(e))); FALSE })
    if (ok) log_event("INFO", paste0("Settings snapshot written: ", f))
    invisible(if (ok) f else NULL)
  }

  # Shared save routine (used by the Home button and the Debate Setup copy).
  # The full, reloadable debate state -- shared by "Save debate" (-> sessions/)
  # and the report bundle's debate.rds, so both capture identical content.
  session_state <- function() {
    models <- setNames(lapply(provider_ids(cfg), function(id) input[[paste0("model_", id)]]),
                       provider_ids(cfg))
    list(
      # ---- results ----
      topic = input$topic, problem_details = input$problem_details,
      critical_rules = input$critical_rules,
      apply_rules_debate = input$apply_rules_debate, apply_rules_consensus = input$apply_rules_consensus,
      arg_feedback = input$arg_feedback,
      plan = rv$plan, agents = rv$agents, history = rv$history,
      kg = rv$kg, analytics = rv$analytics, consensus = rv$consensus,
      usage_log = rv$usage_log, debate_id = rv$debate_id, formatted_output = rv$formatted_output,
      tme_plan = rv$tme_plan, tme_alerts = rv$tme_alerts,   # the debate's token budget and its warnings (Tokens tab)
      cae = rv$cae,   # claim adjudication (NULL if never adjudicated)
      inv = rv$inv,   # the invention run (NULL if none); documents are not saved
      rca = rca_with_topic(rv$rca),   # the Root Cause tab: effects and their analyses, with its topic (NULL if none)
      hyp = rv$hyp, opt = rv$opt,     # the Hypotheses and Options tabs (plan steps 2-3; NULL if none)
      decisions = rv$decisions,       # the approval gates' decision log (R/decision_log.R)
      replicates = rv$replicates,     # repeat runs and what they agree on (R/replicates.R; NULL if none)
      dim_judge = rv$dim_judge,       # the AI judgement of the dimension coverage (R/dimension_coverage.R; NULL if none)
      protocol = rv$protocol,         # the run's protocol: settings, shared material, system prompts (R/methods_record.R)
      human_review = rv$human_review, # who reviewed the debate (Consensus > Methods; NULL if none)
      prob = prob_now(rv$prob), # the Problem tab: the problem definition (NULL if none), with answers typed in Clarify
      billing_requested_by = input$bill_requested_by %||% "",   # the client this debate's reports are for
      topic_source = rv$topic_source,   # where the topic came from (Home > Project status)
      # ---- full configuration ----
      config = list(
        active_providers = input$active_providers, meta_provider = input$meta_provider,
        mode = input$mode, moderator = input$moderator, objective = input$objective,
        n_rounds = input$n_rounds, max_tokens = input$max_tokens, temperature = input$temperature,
        reasoning_effort_idx = input$reasoning_effort_idx, language = input$language,
        auto_stop = input$auto_stop, use_cache = input$use_cache,
        active_dimensions = dims_active(), models = models,
        coordinator = input$coordinator, include_plan_in_consensus = input$include_plan_in_consensus,
        include_moderator_in_transcript = input$include_moderator_in_transcript,
        narrative_type = input$narrative_type, narrative_type_custom = input$narrative_type_custom,
        panel_design = input$panel_design, debate_title = input$debate_title,
        cae_live_level = input$cae_live_level, cae_live_provider = input$cae_live_provider,
        cae_live_model = input$cae_live_model
      )
    )
  }

  # #2/#3: write the FULL report BUNDLE for the current debate into its own
  # dated folder under reports/, and append a row to reports/index.csv. Every
  # artifact is best-effort (a failure on one file never aborts the rest).
  do_save_reports <- function() {
    if (length(rv$history) == 0) return(step_block("There is nothing to save yet: run a deliberation first.", DELIB_STEPS))
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Wait for it to finish, or stop it, first."))
    topic <- input$topic %||% ""
    meta  <- tryCatch(coord_meta(), error = function(e) "")
    folder <- tryCatch(new_report_bundle_dir(REPORTS_DIR, topic),
                       error = function(e) NULL)
    if (is.null(folder)) {
      showNotification("Could not create the reports folder.", type = "error"); return()
    }
    files <- character(0)
    put <- function(name, expr) {
      ok <- tryCatch({ force(expr); TRUE }, error = function(e) {
        log_event("WARN", paste0("Report '", name, "' skipped: ", conditionMessage(e))); FALSE })
      if (ok) files <<- c(files, name)
    }
    fp <- function(name) file.path(folder, name)

    # -- transcript (md / txt / pdf) --
    put("transcript.md",  writeLines(billed_md(paste0(export_markdown(topic, rv$history), mod_comments()), "deliberation"), fp("transcript.md"), useBytes = TRUE))
    put("transcript.txt", writeLines(billed_text(paste0(export_txt(rv$history), mod_comments()), "deliberation"), fp("transcript.txt"), useBytes = TRUE))
    put("transcript.pdf", {
      # Skip headless-Chrome (chromote) while a run is in progress -- it can
      # collide with the live render; fall back to the base-R text PDF. Mirrors
      # the download handlers.
      ok <- if (isTRUE(rv$running)) FALSE else
        tryCatch({ html_to_pdf(billed_html(debate_html(topic, rv$history, meta = meta, moderator = incl_mod()), "deliberation"), fp("transcript.pdf")); TRUE },
                 error = function(e) FALSE)
      if (!ok) {
        body_txt <- export_txt(rv$history)
        if (incl_mod()) body_txt <- paste0(body_txt, "\n\f\n", moderator_comments_text(rv$history))
        text_to_pdf(billed_text(body_txt, "deliberation"), fp("transcript.pdf"), title = paste("Deliberation:", topic), subtitle = meta)
      }
    })
    # -- data --
    put("debate-data.json", writeLines(as.character(export_json(topic, rv$history, rv$kg, rv$analytics, rv$plan, rv$consensus)), fp("debate-data.json")))
    put("analytics.csv",    utils::write.csv(export_csv_history(rv$history), fp("analytics.csv"), row.names = FALSE))
    # -- plan (if present) --
    if (!is.null(rv$plan))
      put("plan.txt", writeLines(billed_text(plan_to_text(rv$plan, topic), "planner"), fp("plan.txt"), useBytes = TRUE))
    # -- consensus (if present) --
    if (!is.null(rv$consensus)) {
      cp <- tryCatch(consensus_plan(), error = function(e) NULL)
      put("consensus.txt", writeLines(billed_text(consensus_to_text(rv$consensus, topic, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"), fp("consensus.txt"), useBytes = TRUE))
      put("consensus.pdf", {
        pdf_or_text(fp("consensus.pdf"), function() billed_html(consensus_html(topic, rv$consensus, meta = meta, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"),
                    function() billed_text(consensus_to_text(rv$consensus, topic, plan = cp, cae = rv$cae, kg = rv$kg, replicates = rv$replicates, coverage = isolate(dcov()), methods = isolate(mrec())), "consensus"),
                    title = paste("Consensus:", topic), subtitle = meta, plain = isTRUE(rv$running))
      })
    }
    # -- the Root Cause tab's analyses, if any --
    if (rca_present(rv$rca) && length(rv$rca$analyses)) {
      put("root_cause.pdf", {
        r <- rca_with_topic(rv$rca)   # headed by the Root Cause tab's own topic, as its download is
        pdf_or_text(fp("root_cause.pdf"), function() billed_html(rca_report_html(r), "rootcause"), function() billed_text(rca_report_text(r), "rootcause"),
                    title = "Root cause analysis", subtitle = rca_topic_now(), plain = isTRUE(rv$running))
      })
    }
    # -- the Hypotheses and Options tabs, if any (plan steps 2-4) --
    if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) {
      put("hypotheses.pdf", {
        body <- hyp_report_html(rv$hyp, dl_html(rv$decisions, "diagnosis"))
        pdf_or_text(fp("hypotheses.pdf"), function() billed_html(.html_doc("Hypothesis register", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "hypotheses"),
                    function() billed_text(html_to_plain(body), "hypotheses"), title = "Hypothesis register", subtitle = rv$hyp$question, plain = isTRUE(rv$running))
      })
    }
    if (opt_present(rv$opt) && length(rv$opt$options)) {
      put("options.pdf", {
        res <- opt_compute(rv$opt)
        body <- if (!is.null(res)) opt_report_html(rv$opt, res, rv$hyp, dl_html(rv$decisions, "solution")) else "<p>No options scored.</p>"
        pdf_or_text(fp("options.pdf"), function() billed_html(.html_doc("Options", body, meta = format(Sys.time(), "%Y-%m-%d %H:%M")), "options"),
                    function() billed_text(html_to_plain(body), "options"), title = "Options", subtitle = rv$opt$question, plain = isTRUE(rv$running))
      })
    }
    # -- the Problem tab's definition, if any --
    if (prob_analysed(rv$prob)) {
      put("problem_definition.pdf", {
        pdf_or_text(fp("problem_definition.pdf"), function() billed_html(prob_report_html(prob_now()), "problem"), function() billed_text(prob_report_text(prob_now()), "problem"),
                    title = "Problem definition", subtitle = rv$prob$original, plain = isTRUE(rv$running))
      })
    }
    # -- every setting, as text (never a key) --
    put("settings.txt", writeLines(snapshot_now("report bundle"), fp("settings.txt"), useBytes = TRUE))
    # -- full reloadable session --
    put("debate.rds", saveRDS(session_state(), fp("debate.rds")))
    # No usage.csv, and no cost or usage in manifest.json: the bundle goes to the
    # client and carries no AI-call usage or cost (the user's request, 2026-12-25).
    # The cost stays in reports/index.csv (your own log, outside the bundles) and
    # in the usage ledger in Settings.
    udf <- tryCatch(usage_to_df(rv$usage_log, cfg$pricing), error = function(e) NULL)

    rounds <- if (length(rv$history)) max(vapply(rv$history, function(h) as.integer(h$round), integer(1))) else 0L
    cost   <- if (is.null(udf)) NA_real_ else sum(udf$cost, na.rm = TRUE)
    now    <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    rv$reports_at <- Sys.time()
    write_report_manifest(folder, list(
      topic = topic, saved_at = now, coordinator = input$coordinator %||% "",
      mode = input$mode, moderator = input$moderator, agents = length(rv$agents),
      rounds = rounds, debate_id = rv$debate_id %||% "",
      files = as.list(files)))
    tryCatch(append_report_index(REPORTS_DIR, data.frame(
      saved_at = now, topic = topic, mode = input$mode %||% "", moderator = input$moderator %||% "",
      agents = length(rv$agents), rounds = rounds,
      est_cost_usd = if (is.na(cost)) NA_real_ else round(cost, 6),
      folder = basename(folder), n_files = length(files), stringsAsFactors = FALSE)),
      error = function(e) log_event("WARN", paste("index.csv update skipped:", conditionMessage(e))))

    log_event("INFO", paste0("Saved report bundle (", length(files), " files) to ", folder, "."))
    showNotification(paste0("Saved ", length(files), " reports to reports/", basename(folder)),
                     type = "message", duration = 8)
  }
  observeEvent(input$btn_save_reports, do_save_reports())

  do_save_session <- function(name) {
    # Blank name -> the default scheme <debate title>_<date-time>, so one click
    # saves under a meaningful name. Overwrite semantics: an EXPLICIT name may
    # overwrite (that is how a loaded session is updated -- selecting a row
    # copies its name into this field), but a DEFAULTED name never does -- two
    # quick saves in the same minute get a numbered suffix instead of the
    # second silently clobbering the first.
    name <- trimws(name %||% "")
    # "Defaulted" = blank, or still exactly the value we auto-filled from the
    # debate title. Both get collision protection; only a name the user actually
    # typed may overwrite an existing session.
    defaulted <- !nzchar(name) || identical(name, trimws(session_name_auto()))
    if (!nzchar(name)) name <- session_default_name()
    if (defaulted) {
      taken <- function(n) file.exists(file.path(sessions_dir(),
                                                 paste0(gsub("[^A-Za-z0-9_-]", "_", n), ".rds")))
      if (taken(name)) {
        i <- 2L
        while (taken(paste0(name, "_", i))) i <- i + 1L
        name <- paste0(name, "_", i)
      }
    }
    state <- session_state()
    save_session(state, name)
    rv$saved_as <- name; rv$saved_at <- Sys.time()
    sessions_refresh(sessions_refresh() + 1)
    showNotification(paste0("Saved debate '", name, "'."), type = "message")
  }
  observeEvent(input$btn_save_session,  do_save_session(input$session_name))
  observeEvent(input$btn_save_session2, do_save_session(input$session_name2))

  do_load_session <- function() {
    if (isTRUE(rv$running) || isTRUE(repl$active)) {
      showNotification("Stop the running deliberation before loading a saved debate.", type = "warning"); return()
    }
    m <- sessions_meta(); sel <- input$sessions_table_rows_selected
    if (length(sel) != 1) { showNotification("Select a saved debate first.", type = "warning"); return() }
    state <- load_session(m$file[sel])
    if (is.null(state)) { showNotification("Could not load debate.", type = "error"); return() }
    # ---- restore results ----
    rv$agents <- state$agents %||% rv$agents
    rv$plan <- plan_tidy(state$plan)          # a plan saved before plan_tidy() may hold list-valued fields
    rv$roster_ready <- !is.null(rv$plan) && length(rv$agents) > 0   # a saved debate had both steps
    rv$history <- state$history %||% list()
    rv$kg <- state$kg %||% empty_kg()
    rv$analytics <- state$analytics
    rv$consensus <- state$consensus
    rv$usage_log <- state$usage_log %||% list()
    rv$tme_plan <- state$tme_plan; rv$tme_plan_args <- NULL
    rv$tme_alerts <- state$tme_alerts %||% list()
    rv$tme_fired <- vapply(rv$tme_alerts, function(a) as.character(a$id %||% ""), "")
    # Calls made on this debate from now on (a new consensus, an export) go on its
    # record; a session saved before ids existed gets one from its save time.
    rv$debate_id <- state$debate_id %||% paste0("debate-loaded-", format(state$saved_at %||% Sys.time(), "%Y%m%d-%H%M%S"))
    rv$formatted_output <- state$formatted_output %||% ""
    # Sessions saved before the claim engine existed have no `cae`: not adjudicated.
    if (job_running("cae")) job_cancel("cae")
    rv$debate_token <- rv$debate_token + 1
    rv$mth_attachments <- list()
    rv$cae <- if (cae_present(state$cae)) state$cae else NULL
    # The Root Cause tab's effects and analyses (none in sessions saved before it).
    if (job_running("rca") && (rca_present(state$rca) || !rca_standalone(rv$rca))) job_cancel("rca")
    keep_alone <- !rca_present(state$rca) && rca_standalone(rv$rca)   # an open standalone analysis survives a load without one
    if (rca_present(state$rca) && rca_standalone(rv$rca) && length(rv$rca$effects)) showNotification(paste0("The open standalone analysis was replaced by the debate's",
      if (nzchar(rv$rca$name %||% "")) paste0("; it is saved as \u201c", rv$rca$name, "\u201d.") else " (it was not saved)."), type = "warning", duration = 10)
    if (!keep_alone) rv$rca <- if (rca_present(state$rca)) state$rca else NULL
    if (!keep_alone) { rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL }
    for (k in c("hyp", "opt")) if (job_running(k)) job_cancel(k)
    rv$hyp <- if (hyp_present(state$hyp)) state$hyp else NULL      # none in debates saved before them
    rv$opt <- if (opt_present(state$opt)) state$opt else NULL
    rv$decisions <- if (is.list(state$decisions)) state$decisions else list()
    rv$replicates <- if (length(state$replicates$runs)) state$replicates else NULL   # none in debates saved before them
    rv$dim_judge <- if (length(state$dim_judge$rows)) state$dim_judge else NULL
    rv$protocol <- state$protocol %||% (if (length(state$history)) tryCatch(protocol_from_saved(state, cfg), error = function(e) NULL))   # older debates: from their saved settings
    rv$human_review <- state$human_review
    if (exists("hyp_bump", mode = "function")) { hyp_bump(); opt_bump() }
    if (!keep_alone) {   # a kept standalone analysis keeps its own topic
    rt <- trimws(if (rca_present(state$rca)) .cae_str(state$rca$topic) else "")   # its own topic, else the debate's
    if (!nzchar(rt)) rt <- trimws(state$topic %||% "")
    rca_topic_set(rt, manual = !identical(rt, trimws(state$topic %||% ""))) }
    if (nzchar(state$billing_requested_by %||% "")) updateTextAreaInput(session, "bill_requested_by", value = state$billing_requested_by)
    # The Problem tab's definition (none in sessions saved before it).
    if (job_running("prob")) job_cancel("prob")
    rv$prob <- if (prob_present(state$prob)) state$prob else NULL
    rv$prob_ai_filled <- prob_ai_filled_from(rv$prob)   # which pending answers were the chatbot's
    updateTextAreaInput(session, "prob_text", value = rv$prob$original %||% "")
    updateTextAreaInput(session, "prob_background", value = rv$prob$background %||% "")
    updateTextInput(session, "prob_save_name", value = rv$prob$name %||% "")
    rv$prob_rev <- (isolate(rv$prob_rev) %||% 0) + 1
    # The invention run saved with the session (none in older sessions).
    if (job_running("inv")) job_cancel("inv")
    rv$inv <- if (inv_present(state$inv)) state$inv else NULL
    rv$inv_docs <- list(); rv$inv_token <- rv$inv_token + 1
    if (inv_present(state$inv)) {
      if (state$inv$type %in% inv_type_names(cfg)) updateSelectInput(session, "inv_type", selected = state$inv$type)
      else { rv$inv_custom <- state$inv$profile; updateSelectInput(session, "inv_type", selected = ".custom") }
      updateTextAreaInput(session, "inv_problem", value = state$inv$brief$problem %||% "")
    }
    rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "topic", value = state$topic %||% "")
    updateTextAreaInput(session, "problem_details", value = state$problem_details %||% "")
    rv$topic_source <- state$topic_source
    rv$work_topic <- trimws(state$topic %||% "")
    rv$saved_as <- m$name[sel]; rv$saved_at <- state$saved_at %||% file.mtime(m$file[sel]); rv$reports_at <- NULL
    if (!is.null(state$critical_rules))
      updateTextAreaInput(session, "critical_rules", value = state$critical_rules)
    if (!is.null(state$apply_rules_debate))
      updateCheckboxInput(session, "apply_rules_debate", value = isTRUE(state$apply_rules_debate))
    if (!is.null(state$apply_rules_consensus))
      updateCheckboxInput(session, "apply_rules_consensus", value = isTRUE(state$apply_rules_consensus))
    if (!is.null(state$arg_feedback)) updateCheckboxInput(session, "arg_feedback", value = isTRUE(state$arg_feedback))
    # ---- restore configuration (update the actual UI controls) ----
    cf <- state$config %||% list()
    # The active set the loaded debate needs = its saved active_providers PLUS
    # every provider its agents actually use (guards against the async checkbox
    # update not arriving before a re-run, and against an agent whose provider
    # was not in the saved active set).
    agent_provs <- unique(vapply(rv$agents, function(a) a$provider %||% "", character(1)))
    agent_provs <- agent_provs[nzchar(agent_provs)]
    loaded_provs <- union(cf$active_providers %||% character(0), agent_provs)
    rv$loaded_providers <- if (length(loaded_provs)) loaded_provs else NULL
    if (length(loaded_provs)) updateCheckboxGroupInput(session, "active_providers", selected = loaded_provs)
    if (!is.null(cf$meta_provider))    updateSelectInput(session, "meta_provider", selected = cf$meta_provider)
    if (!is.null(cf$mode))             updateSelectInput(session, "mode", selected = cf$mode)
    if (!is.null(cf$moderator))        updateSelectInput(session, "moderator", selected = cf$moderator)
    if (!is.null(cf$objective))        updateSelectInput(session, "objective", selected = cf$objective)
    if (!is.null(cf$n_rounds))         updateSliderInput(session, "n_rounds", value = cf$n_rounds)
    if (!is.null(cf$max_tokens))       updateSliderInput(session, "max_tokens", value = cf$max_tokens)
    if (!is.null(cf$temperature))      updateSliderInput(session, "temperature", value = cf$temperature)
    if (!is.null(cf$reasoning_effort_idx)) updateSliderInput(session, "reasoning_effort_idx", value = cf$reasoning_effort_idx)
    if (!is.null(cf$language))         updateTextInput(session, "language", value = cf$language)
    if (!is.null(cf$auto_stop))        updateCheckboxInput(session, "auto_stop", value = cf$auto_stop)
    if (!is.null(cf$use_cache))        updateCheckboxInput(session, "use_cache", value = cf$use_cache)
    if (!is.null(cf$coordinator))      updateTextInput(session, "coordinator", value = cf$coordinator)
    if (!is.null(cf$include_plan_in_consensus)) updateCheckboxInput(session, "include_plan_in_consensus", value = cf$include_plan_in_consensus)
    if (!is.null(cf$include_moderator_in_transcript)) updateCheckboxInput(session, "include_moderator_in_transcript", value = cf$include_moderator_in_transcript)
    if (!is.null(cf$narrative_type))        updateSelectInput(session, "narrative_type", selected = cf$narrative_type)
    if (!is.null(cf$narrative_type_custom)) updateTextAreaInput(session, "narrative_type_custom", value = cf$narrative_type_custom)
    if (!is.null(cf$panel_design))          updateRadioButtons(session, "panel_design", selected = cf$panel_design)
    if (!is.null(cf$debate_title))          updateTextInput(session, "debate_title", value = cf$debate_title)
    if (!is.null(cf$cae_live_level))        updateSelectInput(session, "cae_live_level", selected = cf$cae_live_level)
    if (!is.null(cf$cae_live_provider)) {
      cae_pending$provider <- cf$cae_live_provider; cae_pending$model <- cf$cae_live_model
      updateSelectInput(session, "cae_live_provider", selected = cf$cae_live_provider)
      # Same provider as now: its observer will not fire, so set the model directly.
      if (identical(cf$cae_live_provider, isolate(input$cae_live_provider)) && !is.null(cf$cae_live_model)) {
        updateSelectInput(session, "cae_live_model", selected = cf$cae_live_model); cae_pending$model <- NULL
      }
    }
    # The saved ticks belong to the saved plan: they wait until the Planner tab draws its tick-boxes.
    dims_state$restore <- list(names = dims_names(rv$plan), sel = cf$active_dimensions)
    if (!is.null(cf$active_dimensions) && identical(isolate(dims_state$shown_for), dims_names(rv$plan)))
      updateCheckboxGroupInput(session, "active_dimensions", selected = cf$active_dimensions)
    for (id in names(cf$models %||% list())) {
      v <- cf$models[[id]]
      if (!is.null(v) && nzchar(v)) updateSelectInput(session, paste0("model_", id), selected = v)
    }
    updateTextInput(session, "session_name", value = m$name[sel])
    updateTextInput(session, "session_name2", value = m$name[sel])  # keep both save fields in sync
    showNotification(paste0("Loaded '", m$name[sel], "' as the current debate (topic + panel)."), type = "message")
  }

  # ---- A clean slate for a new problem (the user's request, 2026-12-28) -------
  # After a debate, a new problem used to start among the old one's plan,
  # transcript, graph, claims, root causes and definition. "Start a new problem"
  # (Home), and the offer made when Topic Finder's Use or the Problem tab's
  # "Use for the debate" brings a different problem while old work is present,
  # clear everything worked out for the current problem -- what a saved debate
  # holds, as loading one replaces it. Kept: settings, saved debates and
  # definitions, the Topic Finder, the Workbench, the run log and the ledger.
  work_topic_now <- function() trimws(rv$work_topic %||% rv$plan$topic_planned %||% "")
  fresh_items <- function(keep_prob = FALSE) {
    nk <- NROW(rv$kg$nodes)
    c(if (!is.null(rv$plan)) "the plan and the participants built for it",
      if (length(rv$history)) sprintf("the transcript (%d turn%s)", length(rv$history), if (length(rv$history) == 1) "" else "s"),
      if (nk) sprintf("the knowledge graph (%d point%s) and its argument map", nk, if (nk == 1) "" else "s"),
      if (!is.null(rv$consensus)) "the consensus",
      if (cae_present(rv$cae)) sprintf("the claim register (%d claim%s)", length(rv$cae$claims), if (length(rv$cae$claims) == 1) "" else "s"),
      if (rca_present(rv$rca)) sprintf("the root cause analysis (%d effect%s)", length(rv$rca$effects), if (length(rv$rca$effects) == 1) "" else "s"),
      if (!keep_prob && prob_present(rv$prob)) "the problem definition (Problem tab)",
      if (hyp_present(rv$hyp) && length(rv$hyp$hypotheses)) sprintf("the hypothesis register (%d hypotheses)", length(rv$hyp$hypotheses)),
      if (opt_present(rv$opt) && length(rv$opt$options)) sprintf("the options and their ratings (%d options)", length(rv$opt$options)),
      if (length(rv$decisions)) sprintf("the decision log (%d decision%s)", length(rv$decisions), if (length(rv$decisions) == 1) "" else "s"),
      if (inv_present(rv$inv)) "the invention run",
      if (length(rv$usage_log)) "the debate's cost meter (the permanent ledger keeps every call)")
  }
  fresh_ctx <- new.env(); fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
  fresh_modal <- function(incoming = NULL, keep_prob = FALSE) {
    items <- fresh_items(keep_prob)
    old <- work_topic_now(); if (!nzchar(old)) old <- trimws(isolate(input$topic) %||% "")
    short <- function(x) if (nchar(x) > 200) paste0(substr(x, 1, 199), "\u2026") else x
    saved <- if (!length(items)) NULL
             else if (is.null(rv$saved_as)) tags$p(class = "text-danger", icon("triangle-exclamation"), " This work has not been saved.")
             else tags$p(class = "text-muted", sprintf("Last saved as '%s' at %s; anything done after that is not saved.",
                                                     rv$saved_as, format(rv$saved_at %||% Sys.time(), "%d %b %H:%M")))
    modalDialog(title = if (is.null(incoming)) "Start a new problem?" else "Start afresh with this problem?", easyClose = TRUE,
      if (!is.null(incoming)) tags$p("New problem: ", tags$b(short(trimws(incoming)))),
      if (length(items)) tagList(
        tags$p(if (nzchar(old)) "The tabs still hold the work on:" else "The tabs still hold the work on the previous problem."),
        if (nzchar(old)) tags$blockquote(style = "font-size:0.95em;", short(old)),
        tags$p("Starting afresh clears:"),
        tags$ul(lapply(items, tags$li)), saved)
      else tags$p("Nothing has been worked out yet: this only empties the topic boxes."),
      tags$p(class = "small text-muted", "Kept: your settings (providers, models, mode, rounds, critical rules, billing), ",
             "saved debates and problem definitions, the Topic Finder's topics and the Workbench."),
      footer = tagList(modalButton("Cancel"),
        if (!is.null(incoming)) actionButton("fresh_keep", "Keep the old work"),
        if (length(items)) actionButton("fresh_save_go", "Save it, then start afresh", class = "btn-primary"),
        actionButton("fresh_go", "Start afresh", class = "btn-danger")))
  }
  # Bring a problem in: when the tabs hold work on ANOTHER problem, ask first.
  # Work not yet tied to a problem (the Problem tab's own symptoms in Root
  # Cause, before anything went to the Planner) is the same problem: no question.
  fresh_offer <- function(new_topic, then, keep_prob = FALSE) {
    old <- work_topic_now()
    if (!length(fresh_items(keep_prob)) || !nzchar(old) || identical(trimws(new_topic %||% ""), old)) return(then())
    fresh_ctx$then <- then; fresh_ctx$keep_prob <- keep_prob
    showModal(fresh_modal(incoming = new_topic, keep_prob = keep_prob))
  }
  fresh_slate <- function(keep_prob = FALSE) {
    if (isTRUE(rv$running) || isTRUE(repl$active)) { step_block("A deliberation is running. Stop it first, then start a new problem."); return(FALSE) }
    for (k in c("cae", "rca", "hyp", "opt", "inv", if (!keep_prob) "prob")) if (job_running(k)) job_cancel(k)
    old <- work_topic_now()
    rv$debate_token <- rv$debate_token + 1; rv$inv_token <- rv$inv_token + 1   # any late job result is discarded
    rv$plan <- NULL; rv$plan_msg <- NULL
    rv$agents <- default_agents(cfg, DEFAULT_ACTIVE); rv$roster_ready <- FALSE; rv$roster_stale <- FALSE
    rv$history <- list(); rv$kg <- empty_kg(); rv$analytics <- NULL; rv$consensus <- NULL; rv$replicates <- NULL; rv$dim_judge <- NULL; rv$protocol <- NULL; rv$human_review <- NULL
    rv$formatted_output <- ""; rv$current_speaker <- NULL; rv$gate_flash_until <- NULL; rv$loaded_providers <- NULL
    rv$usage_log <- list(); rv$tme_plan <- NULL; rv$tme_plan_args <- NULL; rv$tme_alerts <- list(); rv$tme_fired <- character(0)
    rv$debate_id <- NULL; rv$next_debate_id <- new_debate_id(); rv$work_topic <- NULL
    rv$cae <- NULL; rv$mth_attachments <- list()
    if (!rca_standalone(rv$rca)) { rv$rca <- NULL; rv$rca_edit <- NULL; rv$rca_sel_ids <- character(0); rv$rca_focus <- NULL; rv$rca_job_where <- NULL }   # a standalone analysis is not the debate's
    rv$hyp <- NULL; rv$hyp_job_where <- NULL; rv$opt <- NULL; rv$opt_job_where <- NULL; rv$decisions <- list(); hyp_bump(); opt_bump()
    rv$inv <- NULL; rv$inv_docs <- list(); rv$inv_custom <- NULL; rv$inv_brief_rev <- rv$inv_brief_rev + 1
    updateTextAreaInput(session, "inv_problem", value = "")
    if (!keep_prob) {
      rv$prob <- NULL; rv$prob_origin <- NULL; rv$tf_define_pending <- NULL; rv$prob_ai_filled <- list()
      for (id in c("prob_text", "prob_background")) updateTextAreaInput(session, id, value = "")
      updateTextInput(session, "prob_save_name", value = ""); prob_bump()
    }
    rv$topic_source <- NULL; rv$saved_as <- NULL; rv$saved_at <- NULL; rv$reports_at <- NULL
    dims_state$shown_for <- NULL; dims_state$seen_for <- NULL; dims_state$restore <- NULL
    for (id in c("topic", "problem_details")) updateTextAreaInput(session, id, value = "")
    for (id in c("debate_title", "session_name", "session_name2")) updateTextInput(session, id, value = "")
    session_name_auto("")                                  # a save now cannot overwrite the old debate's file
    if (!rca_standalone(rv$rca)) rca_topic_set("")   # a standalone analysis keeps its own topic
    log_event("INFO", paste0("Started a new problem: the work on \u201c", if (nzchar(old)) substr(old, 1, 80) else "the previous problem",
                             "\u201d was cleared", if (keep_prob) " (the Problem tab's new definition kept)" else "", "."))
    TRUE
  }
  fresh_run <- function() {
    if (!isTRUE(fresh_slate(fresh_ctx$keep_prob))) return(invisible())
    then <- fresh_ctx$then; fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    if (is.function(then)) then()
    else { go_tab("Planner"); showNotification("A clean slate: type the new problem on the Planner tab, or bring one from the Problem tab or the Topic Finder.", type = "message", duration = 8) }
  }
  fresh_open <- function() {
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Stop it first, then start a new problem."))
    fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    showModal(fresh_modal())
  }
  observeEvent(input$fresh_open, fresh_open())
  observeEvent(input$fresh_open_planner, fresh_open())
  observeEvent(input$fresh_go, { removeModal(); fresh_run() })
  observeEvent(input$fresh_save_go, {
    removeModal()
    if (isTRUE(rv$running)) return(step_block("A deliberation is running. Stop it first, then start a new problem."))
    t0 <- Sys.time()
    tryCatch(do_save_session(rv$saved_as %||% ""), error = function(e) NULL)   # its own name if saved or loaded, else a new one
    if (is.null(rv$saved_at) || rv$saved_at < t0) {       # not saved: clear nothing
      showNotification("The debate could not be saved, so nothing was cleared.", type = "error", duration = 10); return()
    }
    fresh_run()
  })
  observeEvent(input$fresh_keep, {
    removeModal(); then <- fresh_ctx$then; fresh_ctx$then <- NULL; fresh_ctx$keep_prob <- FALSE
    if (is.function(then)) then()
  })
  output$fresh_hint <- renderUI({
    old <- work_topic_now(); t <- trimws(input$topic %||% "")
    if (!nzchar(old) || !nzchar(t) || identical(t, old) || !length(fresh_items())) return(NULL)
    p(class = "small text-warning", style = "margin:-6px 0 8px 0;", icon("broom"),
      paste0(" The other tabs still hold the work on \u201c", substr(old, 1, 90), if (nchar(old) > 90) "\u2026" else "", "\u201d. "),
      actionLink("fresh_open_planner", "Start a new problem"), " to clear it first.")
  })
  observeEvent(input$btn_load_session, do_load_session())
  # Selecting a saved debate in the table loads it immediately as the current
  # (default) debate -- topic, panel and config -- with no separate click.
  # Guarded so a de-selection or a selection made mid-run does nothing (the
  # button still gives an explicit warning in the running case).
  observeEvent(input$sessions_table_rows_selected, {
    if (length(input$sessions_table_rows_selected) == 1 && !isTRUE(rv$running)) do_load_session()
  }, ignoreNULL = TRUE)

  observeEvent(input$btn_delete_session, {
    m <- sessions_meta(); sel <- input$sessions_table_rows_selected
    if (length(sel) != 1) { showNotification("Select a saved debate first.", type = "warning"); return() }
    delete_session(m$file[sel])
    sessions_refresh(sessions_refresh() + 1)
    showNotification(paste0("Deleted '", m$name[sel], "'."), type = "message")
  })
}

shinyApp(ui, server)
