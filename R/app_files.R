# =============================================================================
# app_files.R -- the files that make up the app
# -----------------------------------------------------------------------------
#   app.R      the integration layer: packages, keys, the page and server()
#   R/         the domain modules, sourced in the order of APP_MODULES
#   ui/        the interface: the header, the sidebar and one file per tab,
#              each adding its part to UI_PARTS (app.R puts the page together)
#   server/    the server, one file per tab or task, run in file order inside
#              server() for each session (see app.R)
#
# The test suite loads the same module list, so a new module is added here
# once. Background processes load their own, smaller lists (BG_MODULES in
# R/bg_jobs.R, WB_MODULES in R/workbench.R): a module a background job needs
# goes there too (test-static.R checks both are in APP_MODULES).
# =============================================================================

# Order matters: config -> utilities -> engines.
APP_MODULES <- c("config_loader.R", "llm_api.R", "prompt_templates.R", "planner.R",
                 "agent_factory.R", "moderator.R", "knowledge_graph.R", "debate_engine.R",
                 "synthesis_engine.R", "integrity.R", "dimension_coverage.R", "methods_record.R", "memory.R",
                 "ui_helpers.R", "reports.R", "topic_finder.R", "issue_map.R", "workbench.R",
                 "claim_registry.R", "evidence_grader.R", "claim_adjudicator.R", "methodology_auditor.R",
                 "invention_engine.R", "bg_jobs.R", "speech.R", "ui_prefs.R", "usage_ledger.R", "timings.R",
                 "desktop.R", "rca_engine.R", "hypothesis_engine.R", "decision_log.R", "solution_evaluator.R",
                 "problem_engine.R", "problem_structure.R", "resolution_check.R", "replicates.R",
                 "argument_check.R", "tme_registry.R", "tme_recovery.R", "tme_estimate.R", "tme_quality.R",
                 "tme_budget.R", "tme_dashboard.R", "tme_compress.R", "argument_map.R", "amap_cards.R",
                 "project_status.R", "settings_snapshot.R", "billing.R", "provider_credits.R")

#' The interface parts and the server parts, in the order they are used.
app_ui_files     <- function(dir) sort(list.files(file.path(dir, "ui"), "[.]R$", full.names = TRUE))
app_server_files <- function(dir) sort(list.files(file.path(dir, "server"), "[.]R$", full.names = TRUE))
#' app.R with its interface and server parts: the app's own code, outside R/.
app_code_files   <- function(dir) c(file.path(dir, "app.R"), app_ui_files(dir), app_server_files(dir))
#' The interface's source lines (for the settings snapshot's tab of each input).
app_ui_lines     <- function(dir) unlist(lapply(app_ui_files(dir), readLines, warn = FALSE))
#' All of app_code_files() as one set of lines (the tests read the code this way).
app_source_lines <- function(dir) unlist(lapply(app_code_files(dir), readLines, warn = FALSE))
