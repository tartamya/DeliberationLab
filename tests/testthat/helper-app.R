# =============================================================================
# helper-app.R -- shared setup for every test file
# -----------------------------------------------------------------------------
# testthat sources helper-*.R before any test-*.R, so everything here is in
# scope for all of them.
#
# TWO RULES FOR THIS SUITE:
#   1. NO LIVE API CALLS by default. Tests that need a real provider are
#      skipped unless DELIB_LIVE_TESTS=1, because they cost real money.
#   2. NEVER WRITE INTO THE PROJECT. Anything that touches disk uses a
#      per-test tempdir, so the user's config/, sessions/ and reports/ are
#      read-only as far as the suite is concerned.
# =============================================================================

# renv's autoloader costs ~55s; point straight at the library instead.
.lib <- "C:/R Projects/renv/library/windows/R-4.4/x86_64-w64-mingw32"
if (dir.exists(.lib)) .libPaths(.lib)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Claim adjudication step 3 looks sources up in Crossref / Semantic Scholar /
# OpenAlex. In the suite every lookup is "offline" (rule 1), and the lookup
# cache goes to a temp folder (rule 2). Tests that exercise lookups inject a
# fake fetch with recorded replies (fixtures/sources/).
# Background jobs (R/bg_jobs.R) run in-process and synchronously in the suite.
Sys.setenv(DELIB_BG_SYNC = "1")
# Spoken announcements (R/speech.R) stay silent in the suite.
Sys.setenv(DELIB_SPEAK = "0")
# Interface preferences (R/ui_prefs.R) go to a temp folder, never the project's prefs/.
Sys.setenv(DELIB_PREFS_DIR = file.path(tempdir(), "delib_prefs"))
Sys.setenv(DELIB_PROBLEMS_DIR = file.path(tempdir(), "delib_problems"))
Sys.setenv(DELIB_ROOTCAUSE_DIR = file.path(tempdir(), "delib_rootcause"))   # saved root cause analyses: never the project folder
Sys.setenv(DELIB_DIAG_DIR = file.path(tempdir(), "delib_diagnostics"))      # settings snapshots: never the project's diagnostics/   # saved problem definitions: never the project's problems/
# The token/cost ledger (R/usage_ledger.R) likewise: a temp folder, never usage/.
Sys.setenv(DELIB_USAGE_DIR = file.path(tempdir(), "delib_usage"))
Sys.setenv(DELIB_SESSIONS_DIR = file.path(tempdir(), "delib_sessions"))   # saved debates: never the project's sessions/
Sys.setenv(DELIB_REPORTS_DIR = file.path(tempdir(), "delib_reports"))     # report bundles: never the project's reports/
Sys.setenv(DELIB_CREDITS_FILE = file.path(tempdir(), "delib_credits.rds"))   # out-of-credits notes: a temp file
Sys.setenv(DELIB_SOURCE_OFFLINE = "1",
           DELIB_SOURCE_CACHE = file.path(tempdir(), "delib_source_cache"))

# ---- locate the app -------------------------------------------------------
# testthat runs with the working directory at tests/testthat/, but the suite
# must also work when sourced from the project root.
app_dir <- function() {
  for (p in c("../..", ".", "C:/R Projects/Debate Simulator")) {
    if (file.exists(file.path(p, "app.R")) && dir.exists(file.path(p, "R"))) {
      return(normalizePath(p, winslash = "/"))
    }
  }
  stop("cannot locate the app directory from ", getwd())
}
APP <- app_dir()

# ---- load the domain modules (no Shiny server) ----------------------------
# Loaded once into the global env. app.R itself is NOT sourced here: it starts
# a Shiny app object and pulls in API keys. Tests that genuinely need the
# server use load_app_env() below.
.MODULES <- c("config_loader.R", "llm_api.R", "prompt_templates.R", "planner.R",
              "agent_factory.R", "moderator.R", "knowledge_graph.R",
              "debate_engine.R", "synthesis_engine.R", "integrity.R", "dimension_coverage.R", "methods_record.R",
              "memory.R", "ui_helpers.R", "reports.R", "topic_finder.R", "issue_map.R", "workbench.R",
              "claim_registry.R", "evidence_grader.R", "claim_adjudicator.R", "methodology_auditor.R", "invention_engine.R", "bg_jobs.R",
              "speech.R", "ui_prefs.R", "usage_ledger.R", "timings.R", "desktop.R", "rca_engine.R", "hypothesis_engine.R", "decision_log.R", "solution_evaluator.R", "problem_engine.R", "problem_structure.R", "resolution_check.R", "replicates.R", "argument_check.R", "tme_registry.R", "tme_recovery.R", "tme_estimate.R", "tme_quality.R", "tme_budget.R", "tme_dashboard.R", "tme_compress.R", "argument_map.R", "amap_cards.R", "project_status.R", "settings_snapshot.R", "billing.R", "provider_credits.R")
for (f in .MODULES) {
  p <- file.path(APP, "R", f)
  if (file.exists(p)) sys.source(p, envir = globalenv(), chdir = TRUE)
}

# RULE 1, enforced: no request may reach a real AI provider from the suite (one
# did, 2026-12-22, through an unstubbed copy of llm_chat -- a fake key, rejected,
# but it should never have left the machine). Any request that gets this far is
# refused with a warning naming it. Tests stub safe_api_post themselves; the
# DELIB_LIVE_TESTS=1 run keeps the real one.
.blocked_post <- function(url, ...) {
  warning("real network request blocked in the test suite: ", url, call. = FALSE)
  list(ok = FALSE, error = "network disabled in the test suite", raw = NULL)
}
.blocked_get <- function(url, ...) {
  warning("real network request blocked in the test suite: ", url, call. = FALSE)
  list(status = NA_integer_, error = "network disabled in the test suite")
}
if (!identical(Sys.getenv("DELIB_LIVE_TESTS"), "1")) { assign("safe_api_post", .blocked_post, envir = globalenv()); assign("pc_http_get", .blocked_get, envir = globalenv()) }

# The real configuration, read-only. If a test needs to mutate config it must
# copy this object, never the files on disk.
CFG <- load_config(file.path(APP, "config"))

# ---- the full app environment, for tests that need server-scope code ------
# Sourcing app.R defines ui/server plus the module functions in one env.
load_app_env <- function() {
  if (is.null(.test_cache$app_env)) {
    e <- new.env(parent = globalenv())
    old <- getwd(); on.exit(setwd(old), add = TRUE)
    setwd(APP)
    suppressMessages(sys.source(file.path(APP, "app.R"), envir = e, chdir = TRUE))
    if (!identical(Sys.getenv("DELIB_LIVE_TESTS"), "1")) { assign("safe_api_post", .blocked_post, envir = e); assign("pc_http_get", .blocked_get, envir = e) }
    .test_cache$app_env <- e
  }
  .test_cache$app_env
}
.test_cache <- new.env(parent = emptyenv())
.test_cache$app_env <- NULL

# ---- guards ---------------------------------------------------------------
# Call at the top of any test that would spend money.
skip_unless_live <- function() {
  testthat::skip_if_not(
    identical(Sys.getenv("DELIB_LIVE_TESTS"), "1"),
    "live API test -- set DELIB_LIVE_TESTS=1 to run (costs real money)")
}

# Scratch directory that cleans itself up when the calling test exits.
test_tmpdir <- function(env = parent.frame()) {
  d <- file.path(tempdir(), paste0("delib_", as.integer(runif(1, 1e6, 9e6))))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  withr::defer(unlink(d, recursive = TRUE), envir = env)
  d
}

# ---- fixtures -------------------------------------------------------------
# A history turn shaped exactly like run_turn() returns one. NOTE the field is
# `text`, not `content` -- getting that wrong silently produces empty
# transcripts, which cost real debugging time in August.
fake_turn <- function(round = 1L, agent = "A", provider = "deepseek",
                      text = "a contribution", ...) {
  c(list(round = as.integer(round), agent = agent, role = "R", provider = provider,
         model = "m", text = text, ok = TRUE, confidence = 70,
         usage = list(prompt_tokens = 100, completion_tokens = 50), cached = FALSE), list(...))
}

fake_history <- function(rounds = 2, agents = c("A", "B")) {
  out <- list()
  for (r in seq_len(rounds)) for (a in agents)
    out[[length(out) + 1]] <- fake_turn(r, a, text = paste("point", r, a))
  out
}

# A knowledge graph with one claim, one evidence node and a supporting edge.
fake_kg <- function() {
  kg <- empty_kg()
  kg_add_round(kg,
    list(list(id = "c1", type = "Claim",    label = "statins reduce events"),
         list(id = "e1", type = "Evidence", label = "trial 2024")),
    list(list(from = "e1", to = "c1", relation = "Supports")), 1)
}

# The deliberation starts only after the Planner and the Participants steps
# (app.R, delib_gate). Tests that run a debate directly mark both done: a plan
# (kept if the test set one) and a roster built for it.
delib_ready <- function(rv) {
  if (is.null(shiny::isolate(rv$plan))) rv$plan <- list(dimensions = list())
  rv$roster_ready <- TRUE
  invisible(rv)
}

# Whether a provider's models think: the capability record decides for recorded
# models (model_thinks(), 2026-12-27), providers.json thinking_models for the
# rest -- so a test that needs "every model thinks" (or none) sets both.
cfg_thinks <- function(cfg, provider, thinks = TRUE) {
  i <- which(vapply(cfg$providers, function(p) identical(p$id, provider), TRUE))
  cfg$providers[[i]]$thinking_models <- if (thinks) as.list(unlist(cfg$providers[[i]]$models)) else list()
  for (k in seq_along(cfg$model_capabilities$models))
    if (identical(cfg$model_capabilities$models[[k]]$provider, provider)) cfg$model_capabilities$models[[k]]$thinks_by_default <- thinks
  if (!is.null(cfg$model_capabilities$providers[[provider]])) cfg$model_capabilities$providers[[provider]]$thinks_by_default <- thinks
  cfg
}
