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
# This app.R is the INTEGRATION layer: packages, keys, the page and server().
#   R/        domain logic (the modules, listed in R/app_files.R)
#   ui/       the interface: the header, the sidebar and one file per tab
#   server/   the server, one file per tab or task, run in file order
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

source(file.path(APP_DIR, "R", "app_files.R"), local = TRUE)   # APP_MODULES: the module list, shared with the test suite
for (f in APP_MODULES) {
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
# UI -- put together from ui/: the header, the sidebar and one file per tab,
# each adding its part to UI_PARTS. The tabs appear in the order of UI_TAB_PARTS.
# =============================================================================
UI_PARTS <- list()
for (f in app_ui_files(APP_DIR)) source(f, local = TRUE)
UI_TAB_PARTS <- c(
  "home", "topic_finder", "problem", "workbench", "planner", "participants", "debate_setup",
  "live_debate", "knowledge_graph", "consensus", "root_cause", "hypotheses", "invention",
  "options", "export", "prompt_preview", "tokens", "call_timings", "billing", "settings"
)
local({
  want <- c("header", "sidebar", UI_TAB_PARTS)
  lost <- setdiff(want, names(UI_PARTS)); extra <- setdiff(names(UI_PARTS), want)
  if (length(lost)) stop("interface parts missing from ui/: ", paste(lost, collapse = ", "))
  if (length(extra)) stop("ui/ parts not placed on the page (add them to UI_TAB_PARTS): ", paste(extra, collapse = ", "))
})
ui <- do.call(page_navbar, c(list(
  title = "Deliberation Lab",
  id = "navbar",
  theme = app_theme(),
  header = UI_PARTS$header,
  fillable = FALSE,
  sidebar = UI_PARTS$sidebar), unname(UI_PARTS[UI_TAB_PARTS])))

# =============================================================================
# SERVER -- server/, one file per tab or task. For each session the parts run
# in file order inside server(), in the session's own environment, as if they
# were written out here one after another: each sees rv, input, output,
# session and everything the parts before it defined. Parsed once, at start.
# =============================================================================
SERVER_CODE <- lapply(app_server_files(APP_DIR), parse)
server <- function(input, output, session) {
  for (.part in SERVER_CODE) for (.expr in .part) eval(.expr, environment())
  rm(.part, .expr)
}

shinyApp(ui, server)
