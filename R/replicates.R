# =============================================================================
# replicates.R -- run the same debate again, and see what the runs agree on
# -----------------------------------------------------------------------------
# The two studies of 31 Dec 2026 (the debate-mode and provider-shuffle studies)
# found that WHAT a debate recommends is stable across runs, while its VERDICT
# LABEL is not: an identical rerun changed the verdict in four modes of five.
# A single debate's verdict is therefore a sample. Replicates turn that noise
# into information: the same debate is run again (by the app's own loop and
# synthesis, so every repeat follows exactly the same procedure), and the
# Replicates page shows what all the runs share, what most share, and what
# appeared only once.
#
#   rep_run_record(...)         one finished run, reduced to what is compared
#   rep_items(runs)             the recommendations and dissents to align
#   rep_align(cfg, items, ...)  one AI call groups items that say the same thing;
#                               code checks every id, and works out which runs
#                               each theme came from (never the model)
#   rep_group_lexical(items)    the fallback when that call fails
#   replicate_agreement(...)    the comparison
#   replicate_html / _text      the Replicates page and the report section
# =============================================================================

REP_MAX_EXTRA <- 4L          # at most four extra runs (five in all)

# The fields of the app's state that a run replaces (start_run() clears them) and that
# the original run must get back after its replicates. Downstream work (root causes,
# hypotheses, options, decisions, claim adjudication) belongs to the original debate.
REP_STATE_FIELDS <- c("history", "kg", "analytics", "consensus", "cae", "rca", "rca_edit", "rca_sel_ids", "rca_focus",
                      "hyp", "opt", "decisions", "work_topic", "mth_attachments", "debate_id", "usage_log", "run_log",
                      "tme_alerts", "tme_fired", "tme_plan_args", "tme_plan", "agents", "dim_judge", "protocol")

#' Does a minority report record an actual dissent (not "None", "No minority emerged"...)?
rep_has_dissent <- function(text) {
  t <- trimws(.cae_join(text))
  if (!nzchar(t)) return(FALSE)
  !grepl(paste0("^(none|n/?a|nil|no (formal |substantive |clear |explicit )?(minority|dissent|dissenting)",
                "( (position|report|view|opinion)s?)?( (emerged|was recorded|recorded|expressed|articulated|identified))?)\\b"),
         tolower(t), perl = TRUE)
}

#' The cost of one debate's calls on the session's meter (rows of that debate id).
rep_debate_cost <- function(usage_log, debate_id) {
  rows <- Filter(function(r) identical(r$debate_id, debate_id), usage_log %||% list())
  sum(vapply(rows, function(r) suppressWarnings(as.numeric(r$cost %||% NA)), 0), na.rm = TRUE)
}
#' Wall-clock span of one debate's calls, in seconds (NA when unknown).
rep_debate_seconds <- function(usage_log, debate_id) {
  rows <- Filter(function(r) identical(r$debate_id, debate_id), usage_log %||% list())
  tt <- suppressWarnings(as.POSIXct(vapply(rows, function(r) as.character(r$time %||% NA), ""), tz = ""))
  tt <- tt[!is.na(tt)]
  if (length(tt) < 2) NA_real_ else as.numeric(difftime(max(tt), min(tt), units = "secs"))
}

#' One finished run, reduced to what the comparison needs.
rep_run_record <- function(label, history, consensus, usage_log = list(), debate_id = NULL, agents = list()) {
  con <- consensus %||% list()
  a <- con$resolution_audit
  v <- if (!is.null(a$verdict)) a$verdict else verdict_norm(con$verdict)
  served <- unique(vapply(Filter(function(h) !isFALSE(h$ok), history %||% list()), function(h) as.character(h$provider %||% ""), ""))
  list(label = label, at = Sys.time(), debate_id = debate_id %||% "",
       verdict = v, verdict_label = verdict_label(v), verdict_reason = .cae_join(con$verdict_reason),
       resolution = .res_type(con$resolution_type), confidence = .cae_join(con$confidence_interval),
       consensus = .cae_join(con$consensus), minority = .cae_join(con$minority_report),
       dissent = rep_has_dissent(con$minority_report),
       recommendations = as.character(unlist(con$recommendations %||% list())),
       turns = length(history %||% list()), providers = served[nzchar(served)],
       seats = vapply(agents %||% list(), function(x) paste0(x$name %||% "?", "@", x$provider %||% "?"), ""),
       cost = rep_debate_cost(usage_log, debate_id), seconds = rep_debate_seconds(usage_log, debate_id))
}

#' The items to align: each run's recommendations (R2.3 = run 2, item 3) and its dissent (M2).
rep_items <- function(runs) {
  out <- list()
  for (k in seq_along(runs)) {
    recs <- runs[[k]]$recommendations
    for (i in seq_along(recs)) if (nzchar(trimws(recs[i])))
      out[[length(out) + 1]] <- list(id = sprintf("R%d.%d", k, i), run = k, kind = "recommendation", text = trimws(recs[i]))
    if (isTRUE(runs[[k]]$dissent))
      out[[length(out) + 1]] <- list(id = sprintf("M%d", k), run = k, kind = "dissent", text = trimws(runs[[k]]$minority))
  }
  out
}

# ---- grouping ---------------------------------------------------------------------
.rep_words <- function(t) {
  w <- unique(strsplit(gsub("[^a-z0-9 ]+", " ", tolower(t)), "\\s+")[[1]])
  w[nchar(w) >= 4 & !(w %in% c("should", "would", "could", "their", "there", "these", "those", "which", "with", "from", "into",
                                "that", "this", "than", "then", "also", "only", "must", "each", "before", "after", "about", "such"))]
}
.rep_jac <- function(a, b) { if (!length(a) || !length(b)) return(0); length(intersect(a, b)) / length(union(a, b)) }

#' Fallback grouping by shared content words (same kind only). Crude, and said to be.
rep_group_lexical <- function(items, threshold = 0.3) {
  groups <- list()
  for (it in items) {
    w <- .rep_words(it$text); hit <- 0L
    for (g in seq_along(groups)) if (identical(groups[[g]]$kind, it$kind) && .rep_jac(w, groups[[g]]$words) >= threshold) { hit <- g; break }
    if (hit) groups[[hit]]$ids <- c(groups[[hit]]$ids, it$id)
    else groups[[length(groups) + 1]] <- list(kind = it$kind, label = it$text, ids = it$id, words = w)
  }
  lapply(groups, function(g) list(kind = g$kind, label = g$label, ids = g$ids))
}

#' Code's check of a proposed grouping: only known ids, of the theme's kind, each once;
#' every item not placed becomes a theme of its own. The runs a theme came from are
#' worked out from its ids here -- the model is never trusted to count them.
rep_validate_themes <- function(themes, items) {
  by_id <- setNames(items, vapply(items, `[[`, "", "id")); used <- character(0); out <- list()
  for (t in themes %||% list()) {
    kind <- if (identical(tolower(.cae_join(t$kind)), "dissent")) "dissent" else "recommendation"
    ids <- unique(as.character(unlist(t$items %||% t$ids %||% list())))
    ids <- ids[ids %in% names(by_id) & !(ids %in% used)]
    ids <- ids[vapply(ids, function(i) identical(by_id[[i]]$kind, kind), NA)]
    if (!length(ids)) next
    used <- c(used, ids)
    lab <- trimws(.cae_join(t$label))
    out[[length(out) + 1]] <- list(kind = kind, label = if (nzchar(lab)) lab else by_id[[ids[1]]]$text, ids = ids)
  }
  for (it in items) if (!(it$id %in% used)) out[[length(out) + 1]] <- list(kind = it$kind, label = it$text, ids = it$id)
  lapply(out, function(t) { t$runs <- sort(unique(vapply(t$ids, function(i) by_id[[i]]$run, 0L))); t })
}

#' Ask one model to group items that say the same thing. list(themes, ok, usage, provider, model, error).
rep_align <- function(cfg, items, provider_id, api_key, model = NULL, fallbacks = list()) {
  if (!length(items)) return(list(themes = list(), ok = TRUE, usage = NULL))
  listing <- paste(vapply(items, function(it) sprintf("%s [%s] %s", it$id, it$kind, gsub("\\s+", " ", it$text)), ""), collapse = "\n")
  prompt <- paste0(
    "The same deliberation was run several times. Below are the recommendations (ids R<run>.<n>) and the dissents ",
    "(ids M<run>) that each run's synthesis gave. Group the items that state the SAME recommendation or the SAME dissent, ",
    "even in different words. Never group a recommendation with a dissent. Items that match nothing stay alone. ",
    "Give each group a short label (under 15 words) in plain language.\n\n", listing, "\n\n",
    "Respond with ONLY a JSON object: {\"themes\": [{\"label\": string, \"kind\": \"recommendation\" or \"dissent\", \"items\": [id, ...]}]}")
  r <- tryCatch(llm_json(cfg, provider_id, list(list(role = "user", content = prompt)), api_key, max_tokens = 3000, temperature = 0,
                         use_cache = FALSE, fallbacks = fallbacks, model = model, required = "themes", purpose = "structured"),
                error = function(e) list(ok = FALSE, error = conditionMessage(e)))
  if (!isTRUE(r$ok) || is.null(r$parsed$themes))
    return(list(themes = NULL, ok = FALSE, usage = r$usage, provider = r$provider, model = r$model, error = r$error %||% "no themes returned"))
  list(themes = r$parsed$themes, ok = TRUE, usage = r$usage, provider = r$provider, model = r$model)
}

# ---- the comparison -------------------------------------------------------------------
#' What the runs agree on. `themes`: validated themes (rep_validate_themes).
replicate_agreement <- function(runs, themes, method = "model") {
  n <- length(runs)
  v <- vapply(runs, function(r) r$verdict %||% "", "")
  tab <- table(factor(v[nzchar(v)], levels = names(VERDICTS)))
  tab <- tab[tab > 0]
  top <- if (length(tab)) names(tab)[which.max(tab)] else ""
  top_n <- if (length(tab)) max(tab) else 0L
  res <- vapply(runs, function(r) r$resolution %||% "", "")
  rtab <- table(res[nzchar(res)])
  share <- function(t) length(t$runs)
  rec <- Filter(function(t) identical(t$kind, "recommendation"), themes)
  dis <- Filter(function(t) identical(t$kind, "dissent"), themes)
  ord <- function(x) x[order(-vapply(x, share, 0), vapply(x, function(t) min(t$runs), 0))]
  rec <- ord(rec); dis <- ord(dis)
  majority <- floor(n / 2) + 1
  list(n = n, verdicts = v, verdict_table = as.list(tab), verdict_top = top, verdict_top_n = top_n,
       verdict_stable = n > 0 && top_n == n && all(nzchar(v)),
       resolutions = res, resolution_table = as.list(rtab),
       themes_all = Filter(function(t) share(t) == n, rec),
       themes_most = Filter(function(t) share(t) >= majority && share(t) < n, rec),
       themes_some = Filter(function(t) share(t) > 1 && share(t) < majority, rec),
       themes_once = Filter(function(t) share(t) == 1, rec),
       dissent = dis, dissent_runs = sum(vapply(runs, function(r) isTRUE(r$dissent), NA)),
       cost = sum(vapply(runs, function(r) r$cost %||% 0, 0)), method = method)
}

# ---- renderers --------------------------------------------------------------------------
.rep_dots <- function(t, n) paste(ifelse(seq_len(n) %in% t$runs, "\u25CF", "\u25CB"), collapse = "")
.rep_verdict_sentence <- function(ag) {
  if (!ag$n) return("")
  if (isTRUE(ag$verdict_stable)) return(sprintf("All %d runs gave the same verdict: %s.", ag$n, verdict_label(ag$verdict_top)))
  if (!nzchar(ag$verdict_top)) return("No run gave a verdict on the fixed scale.")
  parts <- vapply(names(ag$verdict_table), function(k) sprintf("%s in %d", verdict_label(k), ag$verdict_table[[k]]), "")
  sprintf("The verdict varied between runs: %s of %d. Treat the label as uncertain and rely on what the runs share.",
          paste(parts, collapse = ", "), ag$n)
}

#' The Replicates page and report section (HTML string; "" when there are none).
replicate_html <- function(rep, e = html_esc) {
  if (is.null(rep) || !length(rep$runs)) return("")
  ag <- rep$agreement; n <- ag$n
  row <- function(k, r) paste0("<tr><td>", e(r$label), "</td><td><b>", e(r$verdict_label), "</b>",
                              if (nzchar(r$verdict_reason)) paste0("<br><span class='small text-muted'>", e(r$verdict_reason), "</span>") else "",
                              "</td><td>", e(if (nzchar(r$resolution)) RES_TYPES[[r$resolution]] else "-"), "</td><td>", e(r$confidence),
                              "</td><td>", if (isTRUE(r$dissent)) "Yes" else "No", "</td><td>", sprintf("$%.3f", r$cost %||% 0), "</td></tr>")
  th_list <- function(title, xs, note = "") if (length(xs)) paste0(
    "<p style='margin:10px 0 4px 0;'><b>", title, "</b>", if (nzchar(note)) paste0(" <span class='small text-muted'>", note, "</span>") else "", "</p><ul>",
    paste0(vapply(xs, function(t) paste0("<li><span style='font-family:monospace;letter-spacing:2px;color:#14284B;'>", .rep_dots(t, n),
                                         "</span> ", e(t$label), "</li>"), ""), collapse = ""), "</ul>") else ""
  paste0(
    "<div class='info-card can-break' style='border-left-color:#14284B;'><h5>Replicates: what the runs agree on</h5>",
    "<p><b>", e(.rep_verdict_sentence(ag)), "</b></p>",
    if (nzchar(rep$aborted %||% "")) paste0("<p class='small' style='color:#B26A00;'>&#9888; Stopped early (", e(rep$aborted), "): ", n, " runs compared.</p>") else "",
    "<table class='table table-sm dm'><tr><th>Run</th><th>Verdict</th><th>Resolution</th><th>Confidence</th><th>Dissent</th><th>Cost</th></tr>",
    paste0(vapply(seq_along(rep$runs), function(k) row(k, rep$runs[[k]]), ""), collapse = ""), "</table>",
    th_list(sprintf("In every run (%d of %d)", n, n), ag$themes_all, "-- the robust core of the recommendation"),
    th_list("In most runs", ag$themes_most),
    th_list("In some runs", ag$themes_some),
    th_list("In one run only", ag$themes_once, "-- may be chance"),
    if (length(ag$dissent)) th_list(sprintf("Dissent (recorded in %d of %d runs)", ag$dissent_runs, n), ag$dissent)
    else paste0("<p style='margin:10px 0 4px 0;'><b>Dissent:</b> no run recorded a minority view.</p>"),
    "<p class='small text-muted'>Each dot is a run (filled: the item appears in it). ",
    if (identical(ag$method, "model")) "Items saying the same thing were grouped by one AI call; which runs each came from was counted in code. "
    else "Items were grouped by shared words (the grouping call was unavailable), which can split items that say the same thing differently. ",
    sprintf("Replicates used the settings in force when they started; total cost of the runs compared: $%.3f.", ag$cost %||% 0), "</p>",
    "</div>")
}

#' The same as text, for the .txt report and the clipboard.
replicate_text <- function(rep) {
  if (is.null(rep) || !length(rep$runs)) return("")
  ag <- rep$agreement; n <- ag$n
  li <- function(xs) paste0(vapply(xs, function(t) paste0("  ", .rep_dots(t, n), "  ", t$label), ""), collapse = "\n")
  sec <- function(title, xs) if (length(xs)) paste0(title, ":\n", li(xs), "\n") else ""
  paste0("## Replicates: what the runs agree on\n", .rep_verdict_sentence(ag), "\n",
         if (nzchar(rep$aborted %||% "")) paste0("(Stopped early: ", rep$aborted, ".)\n") else "",
         paste0(vapply(rep$runs, function(r) sprintf("  %s: %s%s | %s | dissent: %s", r$label, r$verdict_label,
                                                     if (nzchar(r$verdict_reason)) paste0(" (", r$verdict_reason, ")") else "",
                                                     if (nzchar(r$resolution)) RES_TYPES[[r$resolution]] else "-", if (isTRUE(r$dissent)) "yes" else "no"), ""), collapse = "\n"), "\n",
         sec(sprintf("In every run (%d of %d)", n, n), ag$themes_all), sec("In most runs", ag$themes_most),
         sec("In some runs", ag$themes_some), sec("In one run only (may be chance)", ag$themes_once),
         if (length(ag$dissent)) sec(sprintf("Dissent (in %d of %d runs)", ag$dissent_runs, n), ag$dissent) else "Dissent: no run recorded a minority view.\n")
}
