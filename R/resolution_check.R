# =============================================================================
# resolution_check.R -- how far did the deliberation resolve the question?
# (phase 3 of the problem-structure work; the user's design, 2026-12-26)
# -----------------------------------------------------------------------------
# Every consensus now says which of five outcomes it reached. Three of them
# mean "no single defensible solution" -- a valid, honest finding, not a
# failure. When the debate came from the Problem tab, the verdict is also
# asked to judge each success criterion and to cover the outputs the chosen
# analytical approach requires; code then checks the answer for completeness
# and coherence (it cannot check that the judgements are right).
#
#   resolution_context(p), resolution_context_for(...)  in problem_structure.R: what the
#                                      Problem tab sent, if this debate is the one it was sent to
#   resolution_prompt(ctx)             the consensus prompt block and JSON fields
#   resolution_audit(con, ctx, ...)    the checks, stored as con$resolution_audit
#   resolution_html / resolution_text  the report section
# =============================================================================

RES_TYPES <- c(resolved = "Resolved",
               resolved_with_tradeoffs = "Resolved, with trade-offs",
               value_disagreement = "Legitimate value disagreement",
               underdetermined = "Underdetermined by the evidence",
               insufficient_evidence = "Insufficient evidence")
RES_NO_SINGLE <- c("value_disagreement", "underdetermined", "insufficient_evidence")
RES_VERDICTS <- c(meets = "Expected to meet", partly = "Partly", fails = "Not expected to meet", unknown = "Cannot tell")
# The consensus fields a "where" may name.
RES_FIELDS <- c("consensus", "minority_report", "open_questions", "confidence_interval", "recommendations",
                "future_experiments", "decision_matrix", "final_output")

.res_str <- function(x) trimws(paste(unlist(x %||% ""), collapse = " "))
#' "decision_matrix" -> "Decision matrix" (the report's names for the consensus fields; other text as given).
res_where_label <- function(w) { w <- .res_str(w); if (!nzchar(w)) return("")
  for (f in RES_FIELDS) w <- gsub(gsub("_", "[ _]", f), paste0(toupper(substr(f, 1, 1)), gsub("_", " ", substring(f, 2))), w, ignore.case = TRUE)
  w }
.res_norm <- function(x) gsub("[^a-z0-9]+", "_", tolower(.res_str(x)))

# ---- the consensus prompt -----------------------------------------------------------------------
#' list(block = prompt text, fields = extra JSON fields) for consensus_engine.
resolution_prompt <- function(ctx = NULL) {
  block <- paste0(
    "RESOLUTION: Classify how far the deliberation resolved the question, in \"resolution_type\", as exactly one of:\n",
    "- \"resolved\": one answer is clearly the most defensible on the evidence and arguments.\n",
    "- \"resolved_with_tradeoffs\": one answer is preferred, but it gives something up; say what, and for whom.\n",
    "- \"value_disagreement\": what remains is a disagreement about values or priorities that evidence cannot settle; ",
    "set out each defensible position and what it values.\n",
    "- \"underdetermined\": the evidence is in, but more than one answer fits it about equally well.\n",
    "- \"insufficient_evidence\": the evidence needed to decide has not been gathered; say what would settle it.\n",
    "The last three mean there is no single defensible solution. That is a valid, honest finding, not a failure: ",
    "report it when it is true, even if the objective, the moderator or the panel pushed for agreement. ",
    "Give the reason in \"resolution_reason\" (2-4 sentences).\n")
  fields <- ', "resolution_type": string, "resolution_reason": string'
  if (length(ctx$criteria)) {
    block <- paste0(block, "SUCCESS CRITERIA (agreed on the Problem tab). For each, judge whether the recommended course, ",
                    "if carried out, would meet it. In \"criteria_assessment\" give its number n, a verdict -- \"meets\", ",
                    "\"partly\", \"fails\" or \"unknown\" (the deliberation cannot tell) -- and a one-sentence reason:\n",
                    paste0(seq_along(ctx$criteria), ". ", ctx$criteria, collapse = "\n"), "\n")
    fields <- paste0(fields, ', "criteria_assessment": [{"n": integer, "verdict": string, "reason": string}]')
  }
  if (length(ctx$outputs)) {
    block <- paste0(block, "REQUIRED OUTPUTS (the analytical approach chosen on the Problem tab). The synthesis must cover ",
                    "each one. In \"required_outputs\" give its number n, \"addressed\" (true or false) and \"where\" -- the ",
                    "field that covers it (", paste(RES_FIELDS, collapse = ", "), "):\n",
                    paste0(seq_along(ctx$outputs), ". ", vapply(ctx$outputs, function(o) paste0(o$output, " (", o$method, ")"), ""),
                           collapse = "\n"), "\n")
    fields <- paste0(fields, ', "required_outputs": [{"n": integer, "addressed": boolean, "where": string}]')
  }
  list(block = paste0(block, "\n"), fields = fields)
}

# ---- the checks ---------------------------------------------------------------------------------
.res_type <- function(x) {
  v <- gsub("^_+|_+$", "", .res_norm(x))
  v <- sub("^resolved_with_trade_offs$", "resolved_with_tradeoffs", v)
  v <- sub("^(legitimate_)?value(s)?_disagreement$", "value_disagreement", v)
  v <- sub("^underdetermined_by_the_evidence$", "underdetermined", v)
  if (v %in% names(RES_TYPES)) v else ""
}
.res_verdict <- function(x) {
  v <- gsub("^_+|_+$", "", .res_norm(x))
  map <- c(meets = "meets", met = "meets", meet = "meets", expected_to_meet = "meets", partly = "partly", partial = "partly",
           partly_met = "partly", partially = "partly", fails = "fails", fail = "fails", not_met = "fails",
           unknown = "unknown", cannot_tell = "unknown")
  if (v %in% names(map)) map[[v]] else "unknown"
}
.res_true <- function(x) isTRUE(x) || tolower(.res_str(x)) %in% c("true", "yes", "1")
#' The model's item for number i (by n; else by position when it gave no numbers).
.res_item <- function(items, i) {
  items <- Filter(is.list, items %||% list())
  ns <- suppressWarnings(as.integer(vapply(items, function(x) .res_str(x$n), "")))
  if (any(!is.na(ns))) { k <- which(ns == i); if (length(k)) items[[k[1]]] else NULL }
  else if (i <= length(items)) items[[i]] else NULL
}
.res_empty <- function(x) !length(unlist(x)) || !any(nzchar(trimws(as.character(unlist(x)))))

#' Check a consensus. `ctx` = resolution_context_for(...) or NULL; `claim_audit`
#' = cae_synthesis_audit(...) or NULL. Flags: list(level = "warn"|"note", text).
resolution_audit <- function(con, ctx = NULL, claim_audit = NULL) {
  type <- .res_type(con$resolution_type)
  flags <- list(); flag <- function(level, text) flags[[length(flags) + 1L]] <<- list(level = level, text = text)
  if (!nzchar(type)) flag("warn", "The synthesis did not say how far the question was resolved.")
  shape <- ctx$answer_shape %||% ""
  if (identical(shape, "disagreement") && type %in% c("resolved", "resolved_with_tradeoffs"))
    flag("warn", "The Problem tab expected a legitimate disagreement, but the verdict reports one answer. Check that the minority view was not overridden.")
  if (identical(shape, "evidence_limited") && identical(type, "resolved"))
    flag("warn", "The Problem tab expected the evidence to limit any answer, but the verdict reports the question fully resolved. Check the confidence it claims.")
  if (identical(shape, "trade_off") && identical(type, "resolved"))
    flag("warn", "The Problem tab expected a trade-off, but the verdict names none. Check what the preferred answer gives up.")
  if (identical(shape, "one_answer") && type %in% RES_NO_SINGLE)
    flag("note", "The Problem tab expected one defensible answer; the verdict found none. That can be an honest finding: read the reason.")
  if (identical(type, "value_disagreement") && .res_empty(con$minority_report))
    flag("warn", "A value disagreement is reported, but the minority report is empty: the other position is not set out.")
  if (type %in% c("underdetermined", "insufficient_evidence") && .res_empty(con$open_questions) && .res_empty(con$future_experiments))
    flag("warn", "The verdict says the evidence does not settle the question, but lists no open question or experiment that would.")
  if (type %in% c("resolved", "resolved_with_tradeoffs") && length(claim_audit$premature_critical))
    flag("warn", paste0("The question is reported resolved, but the verdict relies on critical claims not adjudicated Supported: ",
                        paste(claim_audit$premature_critical, collapse = ", "), "."))
  crit <- lapply(seq_along(ctx$criteria %||% character(0)), function(i) {
    it <- .res_item(con$criteria_assessment, i)
    v <- if (is.null(it)) "" else .res_verdict(it$verdict)
    list(n = i, criterion = ctx$criteria[[i]], assessed = !is.null(it), verdict = v,
         label = if (nzchar(v)) RES_VERDICTS[[v]] else "Not assessed", reason = if (is.null(it)) "" else .res_str(it$reason))
  })
  miss <- Filter(function(x) !x$assessed, crit)
  if (length(miss)) flag("warn", paste0("Success criteria not assessed: ", paste(vapply(miss, function(x) x$criterion, ""), collapse = "; "), "."))
  if (length(crit) && type %in% c("resolved", "resolved_with_tradeoffs") &&
      !any(vapply(crit, function(x) x$verdict %in% c("meets", "partly"), NA)))
    flag("warn", "The question is reported resolved, but the recommended course is not expected to meet any success criterion.")
  outs <- lapply(seq_along(ctx$outputs %||% list()), function(i) {
    it <- .res_item(con$required_outputs, i); o <- ctx$outputs[[i]]
    where <- if (is.null(it)) "" else .res_str(it$where)
    named <- RES_FIELDS[vapply(RES_FIELDS, function(f) grepl(gsub("_", "[ _]", f), tolower(where)), NA)]
    empty <- length(named) && all(vapply(named, function(f) .res_empty(con[[f]]), NA))
    list(n = i, method = o$method, output = o$output, addressed = !is.null(it) && .res_true(it$addressed),
         where = where, empty_where = empty)
  })
  gone <- Filter(function(x) !x$addressed, outs)
  if (length(gone)) flag("warn", paste0("Required outputs not covered: ", paste(vapply(gone, function(x) paste0(x$output, " (", x$method, ")"), ""), collapse = "; "), "."))
  hollow <- Filter(function(x) x$addressed && x$empty_where, outs)
  if (length(hollow)) flag("warn", paste0("Said to be covered in a section that is empty: ",
                                          paste(vapply(hollow, function(x) paste0(x$output, " (", x$where, ")"), ""), collapse = "; "), "."))
  list(type = type, label = if (nzchar(type)) RES_TYPES[[type]] else "Not classified", no_single = type %in% RES_NO_SINGLE,
       reason = .res_str(con$resolution_reason), expected = shape, task_kind = ctx$task_kind %||% "",
       criteria = crit, outputs = outs, flags = flags, from_problem = !is.null(ctx), at = Sys.time())
}
#' The warnings only (for notifications and Run Integrity).
resolution_warnings <- function(a) vapply(Filter(function(f) identical(f$level, "warn"), a$flags %||% list()), function(f) f$text, "")

# ---- the report section -------------------------------------------------------------------------
.res_accent <- function(a) if (isTRUE(a$no_single)) "#B26A00" else if (identical(a$type, "resolved_with_tradeoffs")) "#2C5F8A" else if (nzchar(a$type %||% "")) "#1E8449" else "#5B6B7A"
.res_headline <- function(a) paste0(a$label, if (isTRUE(a$no_single)) " -- no single defensible solution" else "")
.res_checks_ok <- function(a) paste0("Checks passed: ", paste(c(
  if (nzchar(a$expected %||% "")) "the verdict fits the answer the Problem tab expected",
  if (length(a$criteria)) "every success criterion is assessed",
  if (length(a$outputs)) "the synthesis says it covers every required output"), collapse = "; "), ".")

#' HTML for the consensus view and report ("" when the consensus has no audit).
resolution_html <- function(con) {
  a <- con$resolution_audit; if (is.null(a)) return("")
  e <- html_esc
  fl <- vapply(a$flags, function(f) paste0("<li>", if (identical(f$level, "warn")) "&#9888; " else "&#8505; ", e(f$text), "</li>"), "")
  crit <- if (length(a$criteria)) paste0(
    "<p style='margin:8px 0 4px 0;'><b>Success criteria</b> (as judged by the synthesis)</p><table class='table table-sm dm'><tr><th style='width:34%;'>Criterion</th><th style='width:16%;'>Verdict</th><th>Why</th></tr>",
    paste0(vapply(a$criteria, function(x) paste0("<tr><td>", e(x$criterion), "</td><td>", e(x$label), "</td><td>", e(x$reason), "</td></tr>"), ""), collapse = ""),
    "</table>") else ""
  outs <- if (length(a$outputs)) paste0(
    "<p style='margin:8px 0 4px 0;'><b>Required outputs</b> (from the approach chosen on the Problem tab; where each is covered is as the synthesis states it)</p>",
    "<table class='table table-sm dm'><tr><th>Output</th><th style='width:12%;white-space:nowrap;'>Covered</th><th style='width:24%;'>Where</th></tr>",
    paste0(vapply(a$outputs, function(x) paste0("<tr><td>", e(x$output), "<br><span class='small text-muted'>", e(x$method), "</span></td><td>", if (x$addressed) "Yes" else "<b>No</b>",
                                                "</td><td>", e(res_where_label(x$where)), if (isTRUE(x$empty_where)) " (empty)" else "", "</td></tr>"), ""), collapse = ""),
    "</table>") else ""
  paste0("<div class='info-card' style='border-left-color:", .res_accent(a), ";'><h5>Resolution</h5>",
         "<p><b>", e(.res_headline(a)), "</b></p>",
         if (nzchar(a$reason)) paste0("<p>", e(a$reason), "</p>") else "",
         if (nzchar(a$expected %||% "") && exists("PST_SHAPES") && a$expected %in% names(PST_SHAPES))
           paste0("<p class='small text-muted'>The Problem tab expected: ", e(PST_SHAPES[[a$expected]]), ".</p>") else "",
         if (length(fl)) paste0("<ul>", paste(fl, collapse = ""), "</ul>")
         else if (isTRUE(a$from_problem)) paste0("<p class='small'>", e(.res_checks_ok(a)), "</p>") else "",
         crit, outs,
         if (!isTRUE(a$from_problem)) "<p class='small text-muted'>Not checked against a Problem tab definition (none was sent to this debate).</p>" else "",
         "</div>")
}

#' The same as text, for the .txt report.
resolution_text <- function(con) {
  a <- con$resolution_audit; if (is.null(a)) return("")
  li <- function(x) paste0("  - ", x, collapse = "\n")
  paste0("## Resolution\n", .res_headline(a), "\n",
         if (nzchar(a$reason)) paste0(a$reason, "\n") else "",
         if (nzchar(a$expected %||% "") && exists("PST_SHAPES") && a$expected %in% names(PST_SHAPES)) paste0("The Problem tab expected: ", PST_SHAPES[[a$expected]], ".\n") else "",
         if (length(a$flags)) paste0(li(vapply(a$flags, function(f) paste0(if (identical(f$level, "warn")) "WARNING -- " else "Note -- ", f$text), "")), "\n")
         else if (isTRUE(a$from_problem)) paste0(.res_checks_ok(a), "\n") else "",
         if (length(a$criteria)) paste0("Success criteria (as judged by the synthesis):\n",
                                        li(vapply(a$criteria, function(x) paste0(x$criterion, ": ", x$label, if (nzchar(x$reason)) paste0(" -- ", x$reason) else ""), "")), "\n") else "",
         if (length(a$outputs)) paste0("Required outputs (where each is covered, as the synthesis states it):\n",
                                       li(vapply(a$outputs, function(x) paste0(x$output, " (", x$method, "): ", if (x$addressed) paste0("covered", if (nzchar(x$where)) paste0(" in ", res_where_label(x$where), if (isTRUE(x$empty_where)) " (empty)" else "") else "") else "NOT covered"), "")), "\n") else "",
         if (!isTRUE(a$from_problem)) "Not checked against a Problem tab definition (none was sent to this debate).\n" else "")
}
