# =============================================================================
# decision_log.R -- human approval gates (implementation plan step 2; blueprint 6)
# -----------------------------------------------------------------------------
# "The system should not autonomously declare that a consequential problem has
# been solved. Add explicit approval gates, with accept, reject, modify and
# defer actions. Record the decision-maker, date, rationale and version of the
# evidence considered." Two gates here: the diagnosis (Hypotheses tab) and the
# solution (Options tab). Each entry keeps a FINGERPRINT of the evidence it
# rested on; when that evidence changes the decision is shown FOR REVIEW --
# never undone silently (blueprint 6: "An upstream verdict must not silently
# propagate as settled truth").
# =============================================================================

DL_GATES <- c(diagnosis = "Diagnosis approval", solution = "Solution approval")
DL_QUESTIONS <- c(diagnosis = "Are the proposed causes sufficiently supported?",
                  solution = "Which intervention should be pursued?")
DL_ACTIONS <- c(accept = "Accepted", reject = "Rejected", modify = "Accepted with changes", defer = "Deferred")

dl_new <- function() list()
dl_present <- function(log) is.list(log) && length(log) > 0
#' A digest of whatever a decision rested on (the caller says what that is).
dl_fingerprint <- function(x) digest::digest(x, algo = "xxhash64")
#' Record a decision. `items`: the ids decided (hypotheses, options);
#' `summary`: one line on what was decided, in words.
dl_add <- function(log, gate, action, items = character(0), who = "", rationale = "", fingerprint = "", summary = "", detail = list()) {
  if (!gate %in% names(DL_GATES) || !action %in% names(DL_ACTIONS)) stop("unknown gate or action")
  n <- length(log) + 1L
  log[[n]] <- list(id = paste0("D", n), gate = gate, action = action, items = as.character(items), who = trimws(who %||% ""),
                   rationale = trimws(rationale %||% ""), fingerprint = fingerprint, summary = trimws(summary %||% ""),
                   detail = detail, at = Sys.time())
  log
}
dl_latest <- function(log, gate) {
  hits <- Filter(function(e) identical(e$gate, gate), log %||% list())
  if (length(hits)) hits[[length(hits)]] else NULL
}
#' Where a gate stands: "none" (never decided), "deferred", "rejected",
#' "current" (accepted on the evidence as it is), "for review" (accepted, but
#' the evidence has changed since).
dl_state <- function(log, gate, fingerprint) {
  e <- dl_latest(log, gate)
  if (is.null(e)) return("none")
  if (identical(e$action, "defer")) return("deferred")
  if (identical(e$action, "reject")) return("rejected")
  if (!identical(e$fingerprint, fingerprint)) "for review" else "current"
}
dl_state_line <- function(log, gate, fingerprint) {
  e <- dl_latest(log, gate); st <- dl_state(log, gate, fingerprint)
  if (is.null(e)) return(paste0(DL_GATES[[gate]], ": not decided yet."))
  paste0(DL_GATES[[gate]], ": ", tolower(DL_ACTIONS[[e$action]]), " by ", if (nzchar(e$who)) e$who else "(unnamed)", ", ",
         format(e$at, "%d %b %Y %H:%M"), if (nzchar(e$summary)) paste0(" -- ", e$summary) else "", ".",
         if (identical(st, "for review")) " FOR REVIEW: the evidence it rested on has changed since." else "")
}
#' The log as HTML (the reports and the tabs share it).
dl_html <- function(log, gates = names(DL_GATES)) {
  es <- Filter(function(e) e$gate %in% gates, log %||% list())
  if (!length(es)) return("<p class='text-muted'>No decision recorded yet.</p>")
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  rows <- vapply(es, function(e) paste0("<tr><td>", esc(e$id), "</td><td>", esc(DL_GATES[[e$gate]]), "</td><td>", esc(DL_ACTIONS[[e$action]]),
                                        "</td><td>", esc(paste(e$items, collapse = ", ")), "</td><td>", esc(e$summary), "</td><td>", esc(e$rationale),
                                        "</td><td>", esc(if (nzchar(e$who)) e$who else "(unnamed)"), "</td><td>", esc(format(e$at, "%d %b %Y %H:%M")), "</td></tr>"), "")
  paste0("<table class='dm'><tr><th>#</th><th>Gate</th><th>Decision</th><th>Items</th><th>What</th><th>Why</th><th>Who</th><th>When</th></tr>",
         paste(rows, collapse = ""), "</table>")
}
