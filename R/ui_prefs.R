# =============================================================================
# ui_prefs.R -- the user's interface preferences, kept between runs of the app
# -----------------------------------------------------------------------------
# For now: which tabs are shown. The Settings tab has a checkbox per tab; the
# choice is saved to prefs/ui_prefs.json (git-ignored: it belongs to this
# machine, not to the project) and applied every time the app starts. Hiding a
# tab only hides it -- nothing it does is switched off.
# =============================================================================

# Every tab of the navbar, in order (their titles are also their ids).
APP_TABS <- c("Home", "Topic Finder", "Invention", "Workbench", "Planner", "Participants", "Dimensions",
              "Debate Setup", "Prompt Preview", "Live Debate", "Knowledge Graph", "Consensus", "Export", "Settings")
# Never hidden: Home is where the app opens, Settings holds the tab switches --
# hiding it would leave no way back.
ALWAYS_TABS <- c("Home", "Settings")
OPTIONAL_TABS <- setdiff(APP_TABS, ALWAYS_TABS)
# One-click choices in Settings ("Check all", "Uncheck all", ...); each is the
# link tabs_<name>.
TAB_PRESETS <- list(
  all = OPTIONAL_TABS,
  none = character(0),                         # only Home and Settings remain
  debate = c("Planner", "Participants", "Dimensions", "Debate Setup", "Prompt Preview", "Live Debate",
             "Knowledge Graph", "Consensus", "Export"),
  invention = "Invention")

# The folder for preference files; DELIB_PREFS_DIR overrides it (the tests use a temp folder).
prefs_dir <- function(app_dir = if (exists("APP_DIR")) get("APP_DIR") else getwd())
  Sys.getenv("DELIB_PREFS_DIR", unset = file.path(app_dir, "prefs"))
prefs_file <- function(...) file.path(prefs_dir(...), "ui_prefs.json")

#' The saved preferences, or the defaults when there are none or the file is
#' unreadable. @return list(visible_tabs = optional tabs to show, in tab order)
read_ui_prefs <- function(path = prefs_file()) {
  p <- if (file.exists(path)) tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE), error = function(e) NULL) else NULL
  tabs <- if (is.list(p) && "visible_tabs" %in% names(p)) as.character(unlist(p$visible_tabs)) else OPTIONAL_TABS
  list(visible_tabs = OPTIONAL_TABS[OPTIONAL_TABS %in% tabs])     # unknown names dropped, tab order kept
}

#' Save the tabs to show (others in OPTIONAL_TABS will be hidden). Never fails
#' the app: a write error is returned as FALSE.
write_ui_prefs <- function(visible_tabs, path = prefs_file()) {
  tabs <- OPTIONAL_TABS[OPTIONAL_TABS %in% as.character(visible_tabs %||% character(0))]
  ok <- tryCatch(suppressWarnings({
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(jsonlite::toJSON(list(visible_tabs = I(tabs), saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
                                              auto_unbox = TRUE, pretty = TRUE)), path, useBytes = TRUE)
    TRUE
  }), error = function(e) FALSE)
  invisible(ok)
}
