# =============================================================================
# ui_prefs.R -- the user's interface preferences, kept between runs of the app
# -----------------------------------------------------------------------------
# For now: which tabs are shown. The Settings tab has a checkbox per tab; the
# choice is saved to prefs/ui_prefs.json (git-ignored: it belongs to this
# machine, not to the project) and applied every time the app starts. Hiding a
# tab only hides it -- nothing it does is switched off.
# =============================================================================

# Every tab of the navbar, in order (their titles are also their ids).
# In the order of the work (2026-12-28): discover and define, prepare, debate,
# diagnose and solve, deliver; then the checks and the settings. Dimensions is
# a card on the Planner tab now.
APP_TABS <- c("Home", "Topic Finder", "Problem", "Workbench", "Planner", "Participants", "Debate Setup", "Live Debate",
              "Knowledge Graph", "Consensus", "Root Cause", "Hypotheses", "Invention", "Options", "Export", "Prompt Preview", "Tokens",
              "Call timings", "Billing", "Settings")
# Tabs added after a prefs file could have been saved without them. A file
# records the tabs that existed when it was saved (known_tabs); one written
# before that field existed knew every tab except these. A tab the file did not
# know is shown -- a new tab never starts hidden.
TABS_ADDED_LATER <- c("Call timings", "Root Cause", "Problem", "Billing", "Tokens", "Hypotheses", "Options")
# Never hidden: Home is where the app opens, Settings holds the tab switches --
# hiding it would leave no way back.
ALWAYS_TABS <- c("Home", "Settings")
OPTIONAL_TABS <- setdiff(APP_TABS, ALWAYS_TABS)
# One-click choices in Settings ("Check all", "Uncheck all", ...); each is the
# link tabs_<name>.
TAB_PRESETS <- list(
  all = OPTIONAL_TABS,
  none = character(0),                         # only Home and Settings remain
  debate = c("Problem", "Planner", "Participants", "Debate Setup", "Prompt Preview", "Live Debate",
             "Knowledge Graph", "Consensus", "Root Cause", "Hypotheses", "Options", "Export", "Billing"),
  invention = c("Invention", "Billing"))          # Billing: its fees and author go on every stage's reports

# The folder for preference files; DELIB_PREFS_DIR overrides it (the tests use a temp folder).
prefs_dir <- function(app_dir = if (exists("APP_DIR")) get("APP_DIR") else getwd())
  Sys.getenv("DELIB_PREFS_DIR", unset = file.path(app_dir, "prefs"))
prefs_file <- function(...) file.path(prefs_dir(...), "ui_prefs.json")

#' The saved preferences, or the defaults when there are none or the file is
#' unreadable. @return list(visible_tabs = optional tabs to show, in tab order)
read_ui_prefs <- function(path = prefs_file()) {
  p <- if (file.exists(path)) tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE), error = function(e) NULL) else NULL
  tabs <- if (is.list(p) && "visible_tabs" %in% names(p)) as.character(unlist(p$visible_tabs)) else OPTIONAL_TABS
  if (is.list(p) && "visible_tabs" %in% names(p)) {
    known <- if ("known_tabs" %in% names(p)) as.character(unlist(p$known_tabs)) else setdiff(OPTIONAL_TABS, TABS_ADDED_LATER)
    tabs <- c(tabs, setdiff(OPTIONAL_TABS, known))              # tabs new since the file was saved
  }
  list(visible_tabs = OPTIONAL_TABS[OPTIONAL_TABS %in% tabs])     # unknown names dropped, tab order kept
}

#' Save the tabs to show (others in OPTIONAL_TABS will be hidden). Never fails
#' the app: a write error is returned as FALSE.
write_ui_prefs <- function(visible_tabs, path = prefs_file()) {
  tabs <- OPTIONAL_TABS[OPTIONAL_TABS %in% as.character(visible_tabs %||% character(0))]
  ok <- tryCatch(suppressWarnings({
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(jsonlite::toJSON(list(visible_tabs = I(tabs), known_tabs = I(OPTIONAL_TABS),
                                                  saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
                                              auto_unbox = TRUE, pretty = TRUE)), path, useBytes = TRUE)
    TRUE
  }), error = function(e) FALSE)
  invisible(ok)
}
