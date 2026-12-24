# =============================================================================
# desktop.R -- behaviour of the installed desktop build (packaging/)
# -----------------------------------------------------------------------------
# The installer's launcher (packaging/launch.R) runs the app with no console
# window, so there is no window to close when the user is done. Instead the app
# stops by itself once the last browser tab has been closed for a while -- but
# never while one of its background jobs (callr processes: the claim judge, the
# Workbench, invention steps) is still running; then it checks again later.
#
# Off unless option delib.exit_when_idle (seconds) is set, which only
# packaging/launch.R does: run_local.R, the .bat and the tests are unaffected.
# =============================================================================

.DESKTOP <- new.env()
.DESKTOP$sessions <- 0L
.DESKTOP$pending  <- FALSE
.DESKTOP$closed   <- NULL     # when the last tab closed

#' Seconds of idleness after which the desktop build stops, or NULL when off.
desktop_idle_seconds <- function() {
  s <- suppressWarnings(as.numeric(getOption("delib.exit_when_idle", NA)))
  if (length(s) != 1 || is.na(s) || s <= 0) NULL else s
}

#' Which of these process names are R -- a background job is an R process
#' (callr). Other children are not jobs: the headless Chrome / Edge that the
#' styled PDF export starts stays alive after it, and counting it kept the
#' desktop build running for good after one PDF (review, 2026-12-24).
desktop_job_names <- function(names) grepl("^(r|rterm|rscript|rcmd)(\\.exe)?$", tolower(names %||% character(0)))
#' Background jobs (R child processes of this R process) still running.
desktop_busy_children <- function() {
  if (!requireNamespace("ps", quietly = TRUE)) return(0L)
  kids <- tryCatch(ps::ps_children(ps::ps_handle()), error = function(e) list())
  sum(vapply(kids, function(p) isTRUE(tryCatch(ps::ps_is_running(p) && desktop_job_names(ps::ps_name(p)),
                                               error = function(e) FALSE)), NA))
}

#' The check made `after` seconds after the last tab closed: stop if still no
#' tab is open and no job runs; with a job running, look again later.
#' `stop`, `busy` and `schedule` are injectable for the tests.
desktop_idle_check <- function(after, stop = function() shiny::stopApp(),
                               busy = desktop_busy_children,
                               schedule = function(f, s) later::later(f, s)) {
  .DESKTOP$pending <- FALSE
  if (.DESKTOP$sessions > 0L) return(invisible("in use"))
  # A tab reopened and closed again since this check was scheduled: wait the
  # full time from the LAST close.
  left <- if (is.null(.DESKTOP$closed)) 0 else after - as.numeric(difftime(Sys.time(), .DESKTOP$closed, units = "secs"))
  if (left > 1) {
    .DESKTOP$pending <- TRUE
    schedule(function() desktop_idle_check(after, stop, busy, schedule), left)
    return(invisible("waiting"))
  }
  if (busy() > 0L) {
    .DESKTOP$pending <- TRUE
    schedule(function() desktop_idle_check(after, stop, busy, schedule), after)
    return(invisible("busy"))
  }
  stop()
  invisible("stopped")
}

#' Called once per browser session from the server. A no-op unless enabled.
desktop_watch <- function(session, after = desktop_idle_seconds(),
                          schedule = function(f, s) later::later(f, s), ...) {
  if (is.null(after)) return(invisible(FALSE))
  .DESKTOP$sessions <- .DESKTOP$sessions + 1L
  session$onSessionEnded(function() {
    .DESKTOP$sessions <- max(0L, .DESKTOP$sessions - 1L)
    if (.DESKTOP$sessions == 0L) .DESKTOP$closed <- Sys.time()
    if (.DESKTOP$sessions == 0L && !.DESKTOP$pending) {
      .DESKTOP$pending <- TRUE
      schedule(function() desktop_idle_check(after, schedule = schedule, ...), after)
    }
  })
  invisible(TRUE)
}
