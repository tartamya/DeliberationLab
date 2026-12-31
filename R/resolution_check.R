# =============================================================================
# resolution_check.R -- how far did the deliberation resolve the question?
# (phase 3 of the problem-structure work; the user's design, 2026-12-26)
# -----------------------------------------------------------------------------
# Every consensus now says which of six outcomes it reached. Three of them
# mean "no single defensible solution" -- a valid, honest finding, not a
# failure; "question reframed" (phase 3b) is another. When the debate came
# from the Problem tab, the verdict is also
# asked to judge each success criterion and to cover the outputs the chosen
# analytical approach requires, and to state what the problem's categories
# and types require (phase 3b: config/problem_taxonomy.json "resolution");
# code then checks the answer for completeness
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
               insufficient_evidence = "Insufficient evidence",
               reframed = "Question reframed")          # phase 3b: the honest answer may be a better question
RES_NO_SINGLE <- c("value_disagreement", "underdetermined", "insufficient_evidence")
# The VERDICT answers the question itself, on a fixed scale; the resolution type
# above says how far it was settled. The two studies of 31 Dec 2026 coded every
# synthesis's verdict by hand, because the resolution type read "resolved with
# trade-offs" in all 32 debates and the answer itself was only in prose. A fixed
# field lets the app compare runs (R/replicates.R) without anyone reading them.
VERDICTS <- c(yes = "Yes", yes_with_conditions = "Yes, with conditions", partial = "Partly / limited",
              not_now = "Not now", no = "No", no_single_answer = "No single answer")
VERDICT_HELP <- c(yes = "do it, or the proposition holds, as posed",
                  yes_with_conditions = "yes, but only with the conditions stated",
                  partial = "only in a limited or partial form",
                  not_now = "not on present evidence: prepare or gather evidence first, then decide",
                  no = "do not, or the proposition does not hold",
                  no_single_answer = "the question is open-ended, or no single answer is defensible")
# Words models use for each value; anything else is left unrecognised (and flagged).
.VERDICT_SYNONYMS <- list(
  yes = c("yes", "go", "adopt", "approve", "accept", "support", "proceed", "do_it", "affirmative", "true", "holds"),
  yes_with_conditions = c("yes_with_conditions", "yes_conditionally", "conditional_yes", "conditional", "yes_conditional",
                          "go_with_conditions", "gated", "yes_but", "qualified_yes", "conditionally"),
  partial = c("partial", "partly", "limited", "limited_yes", "partially", "narrow", "in_part", "some"),
  not_now = c("not_now", "not_yet", "defer", "deferred", "postpone", "wait", "later", "not_at_present", "hold"),
  no = c("no", "reject", "oppose", "do_not", "dont", "negative", "false", "decline"),
  no_single_answer = c("no_single_answer", "no_single", "none", "no_verdict", "open", "not_applicable", "n_a", "na",
                       "undecided", "split", "mixed", "it_depends", "depends"))
#' A model's verdict as one of names(VERDICTS), or "" when it is none of them.
verdict_norm <- function(x) {
  v <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(.cae_join(x))))
  if (!nzchar(v)) return("")
  if (v %in% names(VERDICTS)) return(v)
  for (k in names(.VERDICT_SYNONYMS)) if (v %in% .VERDICT_SYNONYMS[[k]]) return(k)
  ""
}
verdict_label <- function(v) if (nzchar(v %||% "") && v %in% names(VERDICTS)) VERDICTS[[v]] else "Not given"
RES_VERDICTS <- c(meets = "Expected to meet", partly = "Partly", fails = "Not expected to meet", unknown = "Cannot tell")
# The consensus fields a "where" may name.
RES_FIELDS <- c("consensus", "minority_report", "open_questions", "confidence_interval", "recommendations",
                "future_experiments", "decision_matrix", "final_output")

#' "decision_matrix" -> "Decision matrix" (the report's names for the consensus fields; other text as given).
res_where_label <- function(w) { w <- .cae_join(w); if (!nzchar(w)) return("")
  for (f in RES_FIELDS) w <- gsub(gsub("_", "[ _]", f), paste0(toupper(substr(f, 1, 1)), gsub("_", " ", substring(f, 2))), w, ignore.case = TRUE)
  w }
.res_norm <- function(x) gsub("[^a-z0-9]+", "_", tolower(.cae_join(x)))

# ---- the consensus prompt -----------------------------------------------------------------------
.res_list_block <- function(title, field, items, text_of) paste0(
  title, " In \"", field, "\" give its number n, \"addressed\" (true or false) and \"where\" -- the field that covers it (",
  paste(RES_FIELDS, collapse = ", "), "):\n", paste0(seq_along(items), ". ", vapply(items, text_of, ""), collapse = "\n"), "\n")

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
    "- \"reframed\": the deliberation showed the question as posed is the wrong one; put the better question, and why, ",
    "in final_output.\n",
    "\"value_disagreement\", \"underdetermined\" and \"insufficient_evidence\" mean there is no single defensible solution. ",
    "That is a valid, honest finding, not a failure, and so is \"reframed\": report them when true, even if the objective, ",
    "the moderator or the panel pushed for agreement. Give the reason in \"resolution_reason\" (2-4 sentences).\n",
    "VERDICT: Answer the question itself in \"verdict\" as exactly one of:\n",
    paste0("- \"", names(VERDICTS), "\": ", VERDICT_HELP, ".\n", collapse = ""),
    "Give the reason in one sentence in \"verdict_reason\". The verdict must agree with the consensus statement: ",
    "a consensus that recommends a pilot under conditions is \"yes_with_conditions\" or \"partial\", not \"yes\".\n")
  fields <- ', "resolution_type": string, "resolution_reason": string, "verdict": string, "verdict_reason": string'
  if (length(ctx$criteria)) {
    block <- paste0(block, "SUCCESS CRITERIA (agreed on the Problem tab). For each, judge whether the recommended course, ",
                    "if carried out, would meet it. In \"criteria_assessment\" give its number n, a verdict -- \"meets\", ",
                    "\"partly\", \"fails\" or \"unknown\" (the deliberation cannot tell) -- and a one-sentence reason:\n",
                    paste0(seq_along(ctx$criteria), ". ", ctx$criteria, collapse = "\n"), "\n")
    fields <- paste0(fields, ', "criteria_assessment": [{"n": integer, "verdict": string, "reason": string}]')
  }
  if (length(ctx$outputs)) {
    block <- paste0(block, .res_list_block("REQUIRED OUTPUTS (the analytical approach chosen on the Problem tab). The synthesis must cover each one.",
                                           "required_outputs", ctx$outputs, function(o) paste0(o$output, " (", o$method, ")")))
    fields <- paste0(fields, ', "required_outputs": [{"n": integer, "addressed": boolean, "where": string}]')
  }
  if (length(ctx$rules)) {
    block <- paste0(block, .res_list_block(paste0("WHAT THIS KIND OF PROBLEM REQUIRES (from the problem's diagnosed categories and types). ",
                                                  "The synthesis must state each one."),
                                           "category_rules", ctx$rules, function(r) paste0(r$must_state, " [", r$from, "]")))
    fields <- paste0(fields, ', "category_rules": [{"n": integer, "addressed": boolean, "where": string}]')
  }
  list(block = paste0(block, "\n"), fields = fields)
}

# ---- the checks ---------------------------------------------------------------------------------
.res_type <- function(x) {
  v <- gsub("^_+|_+$", "", .res_norm(x))
  v <- sub("^resolved_with_trade_offs$", "resolved_with_tradeoffs", v)
  v <- sub("^(legitimate_)?value(s)?_disagreement$", "value_disagreement", v)
  v <- sub("^underdetermined_by_the_evidence$", "underdetermined", v)
  v <- sub("^(question_)?reframed$|^reframe(d)?_question$", "reframed", v)
  if (v %in% names(RES_TYPES)) v else ""
}
.res_verdict <- function(x) {
  v <- gsub("^_+|_+$", "", .res_norm(x))
  map <- c(meets = "meets", met = "meets", meet = "meets", expected_to_meet = "meets", partly = "partly", partial = "partly",
           partly_met = "partly", partially = "partly", fails = "fails", fail = "fails", not_met = "fails",
           unknown = "unknown", cannot_tell = "unknown")
  if (v %in% names(map)) map[[v]] else "unknown"
}
.res_true <- function(x) isTRUE(x) || tolower(.cae_join(x)) %in% c("true", "yes", "1")
#' The model's item for number i (by n; else by position when it gave no numbers).
.res_item <- function(items, i) {
  items <- Filter(is.list, items %||% list())
  ns <- suppressWarnings(as.integer(vapply(items, function(x) .cae_join(x$n), "")))
  if (any(!is.na(ns))) { k <- which(ns == i); if (length(k)) items[[k[1]]] else NULL }
  else if (i <= length(items)) items[[i]] else NULL
}
.res_empty <- function(x) !length(unlist(x)) || !any(nzchar(trimws(as.character(unlist(x)))))
#' Coverage of a numbered list (required outputs, category rules): addressed,
#' where, and whether the section named is empty.
.res_cover <- function(items, answers, con) lapply(seq_along(items), function(i) {
  it <- .res_item(answers, i)
  where <- if (is.null(it)) "" else .cae_join(it$where)
  named <- RES_FIELDS[vapply(RES_FIELDS, function(f) grepl(gsub("_", "[ _]", f), tolower(where)), NA)]
  c(items[[i]], list(n = i, addressed = !is.null(it) && .res_true(it$addressed), where = where,
                     empty_where = length(named) > 0 && all(vapply(named, function(f) .res_empty(con[[f]]), NA))))
})

#' Check a consensus. `ctx` = resolution_context_for(...) or NULL; `claim_audit`
#' = cae_synthesis_audit(...) or NULL. Flags: list(level = "warn"|"note", text).
resolution_audit <- function(con, ctx = NULL, claim_audit = NULL) {
  type <- .res_type(con$resolution_type)
  flags <- list(); flag <- function(level, text) flags[[length(flags) + 1L]] <<- list(level = level, text = text)
  if (!nzchar(type)) flag("warn", "The synthesis did not say how far the question was resolved.")
  # The verdict: given, one of the fixed values, and consistent with the resolution type.
  v_raw <- .cae_join(con$verdict); verdict <- verdict_norm(v_raw)
  if (!nzchar(v_raw)) flag("warn", "The synthesis gave no verdict (yes, yes with conditions, partly, not now, no, or no single answer).")
  else if (!nzchar(verdict)) flag("warn", paste0("The verdict \"", v_raw, "\" is not one of the fixed values, so it cannot be compared with other runs."))
  if (identical(verdict, "no_single_answer") && type %in% c("resolved", "resolved_with_tradeoffs"))
    flag("warn", "The verdict says there is no single answer, but the resolution says the question was resolved. One of them is wrong.")
  if (verdict %in% c("yes", "yes_with_conditions", "partial", "no") && type %in% RES_NO_SINGLE)
    flag("note", "The verdict answers the question, though the resolution says no single defensible solution: read both reasons.")
  shape <- ctx$answer_shape %||% ""
  if (identical(shape, "disagreement") && type %in% c("resolved", "resolved_with_tradeoffs"))
    flag("warn", "The Problem tab expected a legitimate disagreement, but the verdict reports one answer. Check that the minority view was not overridden.")
  if (identical(shape, "evidence_limited") && identical(type, "resolved"))
    flag("warn", "The Problem tab expected the evidence to limit any answer, but the verdict reports the question fully resolved. Check the confidence it claims.")
  if (identical(shape, "trade_off") && identical(type, "resolved"))
    flag("warn", "The Problem tab expected a trade-off, but the verdict names none. Check what the preferred answer gives up.")
  if (identical(shape, "one_answer") && type %in% c(RES_NO_SINGLE, "reframed"))
    flag("note", "The Problem tab expected one defensible answer; the verdict found none. That can be an honest finding: read the reason.")
  # The categories' usual outcomes (phase 3b): a verdict outside them is noted, not failed.
  for (o in ctx$outcomes %||% list())
    if (nzchar(type) && length(o$outcomes) && !(type %in% o$outcomes))
      flag("note", paste0("\"", RES_TYPES[[type]], "\" is unusual for ", o$family, ", which usually end", if (length(o$outcomes) == 1) "s" else "",
                          " as ", paste(vapply(o$outcomes, function(x) RES_TYPES[[x]] %||% x, ""), collapse = " or "), ". Read the reason."))
  if (identical(type, "value_disagreement") && .res_empty(con$minority_report))
    flag("warn", "A value disagreement is reported, but the minority report is empty: the other position is not set out.")
  if (type %in% c("underdetermined", "insufficient_evidence") && .res_empty(con$open_questions) && .res_empty(con$future_experiments))
    flag("warn", "The verdict says the evidence does not settle the question, but lists no open question or experiment that would.")
  if (identical(type, "reframed") && .res_empty(con$final_output))
    flag("warn", "The question is reported reframed, but the final output does not state the better question.")
  if (type %in% c("resolved", "resolved_with_tradeoffs") && length(claim_audit$premature_critical))
    flag("warn", paste0("The question is reported resolved, but the verdict relies on critical claims not adjudicated Supported: ",
                        paste(claim_audit$premature_critical, collapse = ", "), "."))
  crit <- lapply(seq_along(ctx$criteria %||% character(0)), function(i) {
    it <- .res_item(con$criteria_assessment, i)
    v <- if (is.null(it)) "" else .res_verdict(it$verdict)
    list(n = i, criterion = ctx$criteria[[i]], assessed = !is.null(it), verdict = v,
         label = if (nzchar(v)) RES_VERDICTS[[v]] else "Not assessed", reason = if (is.null(it)) "" else .cae_join(it$reason))
  })
  miss <- Filter(function(x) !x$assessed, crit)
  if (length(miss)) flag("warn", paste0("Success criteria not assessed: ", paste(vapply(miss, function(x) x$criterion, ""), collapse = "; "), "."))
  if (length(crit) && type %in% c("resolved", "resolved_with_tradeoffs") &&
      !any(vapply(crit, function(x) x$verdict %in% c("meets", "partly"), NA)))
    flag("warn", "The question is reported resolved, but the recommended course is not expected to meet any success criterion.")
  outs <- .res_cover(ctx$outputs %||% list(), con$required_outputs, con)
  gone <- Filter(function(x) !x$addressed, outs)
  if (length(gone)) flag("warn", paste0("Required outputs not covered: ", paste(vapply(gone, function(x) paste0(x$output, " (", x$method, ")"), ""), collapse = "; "), "."))
  rules <- .res_cover(ctx$rules %||% list(), con$category_rules, con)
  unmet <- Filter(function(x) !x$addressed, rules)
  if (length(unmet)) flag("warn", paste0("Not stated, though this kind of problem requires it: ", paste(vapply(unmet, function(x) paste0(x$must_state, " [", x$from, "]"), ""), collapse = "; "), "."))
  hollow <- Filter(function(x) x$addressed && x$empty_where, c(outs, rules))
  if (length(hollow)) flag("warn", paste0("Said to be covered in a section that is empty: ",
                                          paste(vapply(hollow, function(x) paste0(x$output %||% x$must_state, " (", x$where, ")"), ""), collapse = "; "), "."))
  list(verdict = verdict, verdict_label = verdict_label(verdict), verdict_reason = .cae_join(con$verdict_reason),
       type = type, label = if (nzchar(type)) RES_TYPES[[type]] else "Not classified", no_single = type %in% RES_NO_SINGLE,
       reason = .cae_join(con$resolution_reason), expected = shape, task_kind = ctx$task_kind %||% "",
       types = ctx$types %||% list(), criteria = crit, outputs = outs, rules = rules, flags = flags,
       from_problem = !is.null(ctx), at = Sys.time())
}
#' The warnings only (for notifications and Run Integrity).
resolution_warnings <- function(a) vapply(Filter(function(f) identical(f$level, "warn"), a$flags %||% list()), function(f) f$text, "")

# ---- the report section -------------------------------------------------------------------------
.res_accent <- function(a) if (isTRUE(a$no_single)) "#B26A00" else if (identical(a$type, "reframed")) "#6A3D9A" else
  if (identical(a$type, "resolved_with_tradeoffs")) "#2C5F8A" else if (nzchar(a$type %||% "")) "#1E8449" else "#5B6B7A"
.res_headline <- function(a) paste0(a$label, if (isTRUE(a$no_single)) " -- no single defensible solution" else "")
.res_checks_ok <- function(a) paste0("Checks passed: ", paste(c(
  if (nzchar(a$expected %||% "")) "the verdict fits the answer the Problem tab expected",
  if (length(a$criteria)) "every success criterion is assessed",
  if (length(a$outputs)) "the synthesis says it covers every required output",
  if (length(a$rules)) "it says it states everything this kind of problem requires"), collapse = "; "), ".")
#' The problem as diagnosed, in one line: the kind of task and the types with their categories.
res_problem_line <- function(a) {
  ts <- vapply(a$types %||% list(), function(t) paste0(t$name, " (", t$family_name, if (identical(t$status, "confirmed")) ", confirmed" else "", ")"), "")
  if (!nzchar(a$task_kind %||% "") && !length(ts)) return("")
  paste0(if (nzchar(a$task_kind %||% "")) paste0("Kind of task: ", a$task_kind, ". ") else "",
         if (length(ts)) paste0("Problem types: ", paste(ts, collapse = "; "), ".") else "")
}
.res_cover_rows <- function(items, label_of, sub_of, e) paste0(vapply(items, function(x) paste0(
  "<tr><td>", e(label_of(x)), "<br><span class='small text-muted'>", e(sub_of(x)), "</span></td><td>", if (x$addressed) "Yes" else "<b>No</b>",
  "</td><td>", e(res_where_label(x$where)), if (isTRUE(x$empty_where)) " (empty)" else "", "</td></tr>"), ""), collapse = "")
.res_cover_table <- function(title, items, label_of, sub_of, e) if (length(items)) paste0(
  "<p style='margin:8px 0 4px 0;'>", title, "</p>",
  "<table class='table table-sm dm'><tr><th>Required</th><th style='width:12%;white-space:nowrap;'>Covered</th><th style='width:24%;'>Where</th></tr>",
  .res_cover_rows(items, label_of, sub_of, e), "</table>") else ""

# The verdict line (absent from audits made before the verdict existed).
.verdict_html <- function(a, e = html_esc) {
  if (is.null(a$verdict_label)) return("")
  col <- if (identical(a$verdict, "no_single_answer") || !nzchar(a$verdict %||% "")) "#5B6B7A" else "#14284B"
  paste0("<p class='verdict-line' style='font-size:1.05em;'><span style='display:inline-block;padding:2px 10px;border-radius:12px;background:", col,
         ";color:#fff;font-weight:bold;'>Verdict: ", e(a$verdict_label), "</span>",
         if (nzchar(a$verdict_reason %||% "")) paste0(" &nbsp;", e(a$verdict_reason)) else "", "</p>")
}
.verdict_text <- function(a) {
  if (is.null(a$verdict_label)) return("")
  paste0("## Verdict\n", a$verdict_label, if (nzchar(a$verdict_reason %||% "")) paste0(" -- ", a$verdict_reason) else "", "\n\n")
}

#' HTML for the consensus view and report ("" when the consensus has no audit).
resolution_html <- function(con) {
  a <- con$resolution_audit; if (is.null(a)) return("")
  e <- html_esc
  fl <- vapply(a$flags, function(f) paste0("<li>", if (identical(f$level, "warn")) "&#9888; " else "&#8505; ", e(f$text), "</li>"), "")
  crit <- if (length(a$criteria)) paste0(
    "<p style='margin:8px 0 4px 0;'><b>Success criteria</b> (as judged by the synthesis)</p><table class='table table-sm dm'><tr><th style='width:34%;'>Criterion</th><th style='width:16%;'>Verdict</th><th>Why</th></tr>",
    paste0(vapply(a$criteria, function(x) paste0("<tr><td>", e(x$criterion), "</td><td>", e(x$label), "</td><td>", e(x$reason), "</td></tr>"), ""), collapse = ""),
    "</table>") else ""
  outs <- .res_cover_table("<b>Required outputs</b> (from the approach chosen on the Problem tab; where each is covered is as the synthesis states it)",
                           a$outputs, function(x) x$output, function(x) x$method, e)
  rules <- .res_cover_table("<b>What this kind of problem requires</b> (from its diagnosed categories and types; where each is stated is as the synthesis says)",
                            a$rules, function(x) x$must_state, function(x) x$from, e)
  pl <- res_problem_line(a)
  paste0("<div class='info-card can-break' style='border-left-color:", .res_accent(a), ";'><h5>Resolution</h5>", .verdict_html(a, e),
         "<p><b>", e(.res_headline(a)), "</b></p>",
         if (nzchar(a$reason)) paste0("<p>", e(a$reason), "</p>") else "",
         if (nzchar(pl)) paste0("<p class='small text-muted'>", e(pl), "</p>") else "",
         if (nzchar(a$expected %||% "") && exists("PST_SHAPES") && a$expected %in% names(PST_SHAPES))
           paste0("<p class='small text-muted'>The Problem tab expected: ", e(PST_SHAPES[[a$expected]]), ".</p>") else "",
         if (length(fl)) paste0("<ul>", paste(fl, collapse = ""), "</ul>")
         else if (isTRUE(a$from_problem)) paste0("<p class='small'>", e(.res_checks_ok(a)), "</p>") else "",
         crit, outs, rules,
         if (!isTRUE(a$from_problem)) "<p class='small text-muted'>Not checked against a Problem tab definition (none was sent to this debate).</p>" else "",
         "</div>")
}

#' The same as text, for the .txt report.
resolution_text <- function(con) {
  a <- con$resolution_audit; if (is.null(a)) return("")
  li <- function(x) paste0("  - ", x, collapse = "\n")
  cov <- function(x, what) paste0(what, ": ", if (x$addressed) paste0("covered", if (nzchar(x$where)) paste0(" in ", res_where_label(x$where), if (isTRUE(x$empty_where)) " (empty)" else "") else "") else "NOT covered")
  pl <- res_problem_line(a)
  paste0(.verdict_text(a), "## Resolution\n", .res_headline(a), "\n",
         if (nzchar(a$reason)) paste0(a$reason, "\n") else "",
         if (nzchar(pl)) paste0(pl, "\n") else "",
         if (nzchar(a$expected %||% "") && exists("PST_SHAPES") && a$expected %in% names(PST_SHAPES)) paste0("The Problem tab expected: ", PST_SHAPES[[a$expected]], ".\n") else "",
         if (length(a$flags)) paste0(li(vapply(a$flags, function(f) paste0(if (identical(f$level, "warn")) "WARNING -- " else "Note -- ", f$text), "")), "\n")
         else if (isTRUE(a$from_problem)) paste0(.res_checks_ok(a), "\n") else "",
         if (length(a$criteria)) paste0("Success criteria (as judged by the synthesis):\n",
                                        li(vapply(a$criteria, function(x) paste0(x$criterion, ": ", x$label, if (nzchar(x$reason)) paste0(" -- ", x$reason) else ""), "")), "\n") else "",
         if (length(a$outputs)) paste0("Required outputs (where each is covered, as the synthesis states it):\n",
                                       li(vapply(a$outputs, function(x) cov(x, paste0(x$output, " (", x$method, ")")), "")), "\n") else "",
         if (length(a$rules)) paste0("What this kind of problem requires (as the synthesis states it):\n",
                                     li(vapply(a$rules, function(x) cov(x, paste0(x$must_state, " [", x$from, "]")), "")), "\n") else "",
         if (!isTRUE(a$from_problem)) "Not checked against a Problem tab definition (none was sent to this debate).\n" else "")
}
