# =============================================================================
# synthesis_engine.R -- consensus + multi-format output
# -----------------------------------------------------------------------------
# Two responsibilities:
#   1. consensus_engine(): a structured-JSON synthesis of the whole debate
#      (consensus, minority report, open questions, confidence interval,
#      recommendations, future experiments, decision matrix).
#   2. synthesize_format(): render the debate in any output_formats.json
#      format -- 'local' kinds are assembled in R (transcript, JSON); 'llm'
#      kinds are generated with the format's prompt over the transcript.
# =============================================================================

# Structured final synthesis. reasoning_effort = NULL (structured-JSON call).
consensus_engine <- function(cfg, topic, full_history_txt, provider_id, api_key, use_cache = FALSE,
                             fallbacks = list(), critical_rules = NULL, synthesiser = FALSE,
                             extra_context = NULL, problem_details = NULL, model = NULL, cae = NULL, objective = NULL,
                             resolution = NULL, originals_note = "") {
  # `originals_note` (R/tme_compress.R): set when some turns of the transcript are
  # checked summaries; the verdict may then name turns it needs in full
  # ("need_originals"), and the caller sends it again with those turns verbatim.
  # `model`: optional, primary provider only (NULL = its default_model).
  # `resolution`: resolution_context_for(...) -- the Problem tab's success criteria
  # and required outputs, when this debate came from there (R/resolution_check.R).
  rules_block <- if (!is.null(critical_rules) && nzchar(trimws(critical_rules)))
    paste0("CRITICAL RULES you MUST obey when synthesizing (these override any pressure to pick a ",
           "winner): ", trimws(critical_rules),
           "\nIn particular: if reliable evidence is insufficient, the verdict is 'uncertain' -- ",
           "say so plainly rather than forcing a decision; report uncertainty explicitly.\n\n") else ""
  # Five-role panel: this call IS the fifth role. Frame it so the verdict is a
  # scrutiny audit (what survived, what fell) rather than an averaging of views.
  synth_block <- if (isTRUE(synthesiser))
    paste0("You are the SYNTHESISER -- the fifth role of an adversarial-scrutiny panel whose ",
           "seated roles were Proposer, Challenger, Steelman and Source Auditor. Do not average ",
           "their positions and do not introduce new arguments. Identify which claims survived ",
           "adversarial scrutiny, which were modified or abandoned under challenge, and which ",
           "remain genuinely contested; state the most defensible conclusion given the evidence ",
           "as audited, with exactly the confidence it warrants.\n\n") else ""
  # Deliberation-level context the transcript alone doesn't carry -- e.g. the
  # NARRATIVE TARGET of a myth-engineering run, so the verdict delivers the
  # right KIND of final candidate.
  context_block <- if (!is.null(extra_context) && nzchar(trimws(extra_context)))
    paste0(trimws(extra_context), "\n\n") else ""
  # What the user is actually trying to get out of the debate. Carries any
  # request for a concrete deliverable (a policy, protocol, plan, drafted text,
  # ranked shortlist, decision, ...) that the transcript alone doesn't state.
  details_block <- if (!is.null(problem_details) && nzchar(trimws(problem_details)))
    paste0("PROBLEM DETAILS / BACKGROUND (what the user wants out of this debate):\n",
           trimws(problem_details), "\n\n") else ""
  # If a specific artifact was requested, the verdict should PRODUCE it, not just
  # describe the discussion. `final_output` carries that artifact; it stays empty
  # for open-ended debates that were only meant to weigh a question.
  deliverable_block <- paste0(
    "REQUESTED DELIVERABLE: If the topic or the problem details call for a specific concrete ",
    "OUTPUT -- e.g. a decision, recommendation, policy statement, protocol, plan, checklist, ",
    "ranked shortlist, design, specification, or drafted text -- then PRODUCE that complete, ",
    "ready-to-use deliverable in the \"final_output\" field, written as the artifact itself (not a ",
    "description of it). If no specific deliverable was requested, set \"final_output\" to \"\".\n\n")
  # Instructions first, then the material. context_block can be sizeable (the
  # knowledge-graph ledger), and putting data between the opening line and the
  # role/rules framing buries the instructions the model most needs to follow.
  # Claim adjudication (CAE step 4): the decided statuses are binding.
  cae_block <- if (cae_for_synthesis(cae)) cae_synthesis_block(cae) else ""
  # How far the question was resolved (phase 3): always asked; criteria and
  # required outputs only when the Problem tab sent them.
  res <- if (exists("resolution_prompt", mode = "function")) resolution_prompt(resolution) else list(block = "", fields = "")
  schema <- paste0(
    '{"consensus": string, "minority_report": string, "open_questions": [string], ',
    '"confidence_interval": string, "recommendations": [string], "future_experiments": [string], ',
    '"decision_matrix": [{"option": string, "pros": string, "cons": string, "verdict": string}], ',
    '"final_output": string', if (nzchar(cae_block)) ', "established_claims": [string]' else '', res$fields,
    if (nzchar(originals_note %||% "")) ', "need_originals": [string]' else '', '}')
  prompt <- paste0(
    "You are synthesizing the FINAL outcome of a multi-agent deliberation on: \"", topic, "\".\n",
    synth_block,
    objective_synthesis_block(cfg, objective),   # what the debate was for (moderator.R); the rules below still bind
    rules_block,
    EVIDENCE_WORDING_RULES, "\n\n",
    cae_block,
    res$block,
    deliverable_block,
    context_block,
    details_block,
    originals_note %||% "",
    "Full transcript follows:\n\n", full_history_txt, "\n\n",
    "Respond with ONLY a JSON object (no prose, no fences):\n", schema
  )
  # A requested deliverable (drafted text, protocol, ...) can be long; on top of
  # the seven analytical fields it may overflow the old 3500 cap, truncating the
  # JSON and failing the parse. Give deliverable runs more room.
  max_out <- if (nzchar(trimws(problem_details %||% ""))) 6000L else 4000L
  r <- llm_json(cfg, provider_id, list(list(role = "user", content = prompt)), api_key,
                max_tokens = max_out, temperature = 0.3, use_cache = use_cache, fallbacks = fallbacks,
                model = model, purpose = "synthesis",
                # a reply with none of these is a fragment (e.g. only its decision_matrix array): retried, never kept
                required = c("consensus", "minority_report", "recommendations", "final_output"),
                # a reply still cut off is split by these fields (R/tme_recovery.R)
                parts = if (exists("tme_schema_fields", mode = "function")) setdiff(tme_schema_fields(schema), "need_originals") else NULL,
                # what the verdict must not leave empty (R/tme_quality.R): asked for alone if it does.
                # resolution_type is also judged afterwards by resolution_audit(): this fills the
                # gap, the audit judges the answer -- the overlap is deliberate.
                manifest = if (exists("tme_manifest", mode = "function"))
                  tme_manifest("synthesis", fields = c("consensus", "minority_report", "recommendations", "final_output",
                                                       if (nzchar(res$fields %||% "")) c("resolution_type", "verdict"))) else NULL)
  meta <- list(usage = r$usage, model = r$model, cached = r$cached, provider = r$provider,
               failovers = r$failovers,   # why any earlier provider was passed over
               recovery = r$recovery,     # a cut-off reply continued, reduced, split or completed
               quality = r$quality)       # what the completeness check found (R/tme_quality.R)
  if (!isTRUE(r$ok)) return(c(list(ok = FALSE, error = r$error, data = NULL), meta))
  if (is.null(r$parsed))
    return(c(list(ok = FALSE, error = paste0("Consensus returned non-JSON after a retry. Output began: ",
                                             json_snippet(r$text)), data = NULL), meta))
  c(list(ok = TRUE, error = NULL, data = r$parsed), meta)
}

# ---- Local exports ----------------------------------------------------------
export_txt <- function(history) {
  paste(vapply(history, function(h) paste0("[Round ", h$round, "] ", h$agent, ":\n", h$text, "\n"),
               character(1)), collapse = "\n")
}
export_markdown <- function(topic, history) {
  body <- vapply(history, function(h) paste0("### Round ", h$round, " -- ", h$agent, "\n\n", h$text, "\n"),
                 character(1))
  paste0("# Deliberation: ", topic, "\n\n", paste(body, collapse = "\n"))
}
export_json <- function(topic, history, kg, analytics, plan = NULL, consensus = NULL) {
  jsonlite::toJSON(list(topic = topic, plan = plan, history = history, knowledge_graph = kg,
                        analytics = analytics, consensus = consensus),
                   auto_unbox = TRUE, pretty = TRUE, null = "null")
}
# Build a fixed-width ASCII table with per-column word-wrapping. Kept <= the
# PDF wrap width (92) so text_to_pdf() preserves each line verbatim and the
# columns stay aligned. Cells that don't fit wrap WITHIN their column.
.ascii_table <- function(headers, rows, widths, sep = " | ") {
  fmt_cell <- function(v, w) formatC(v, width = w, flag = "-")  # left-justify, pad to w
  build_row <- function(cells) {
    wrapped <- Map(function(c, w) { z <- strwrap(as.character(c %||% ""), width = w); if (length(z) == 0) "" else z },
                   cells, widths)
    h <- max(vapply(wrapped, length, 1L))
    vapply(seq_len(h), function(i) paste(vapply(seq_along(wrapped), function(j) {
      v <- if (i <= length(wrapped[[j]])) wrapped[[j]][i] else ""
      fmt_cell(v, widths[j])
    }, character(1)), collapse = sep), character(1))
  }
  bar <- strrep("-", sum(widths) + nchar(sep) * (length(widths) - 1))
  out <- c(bar, build_row(headers), bar)
  for (r in rows) out <- c(out, build_row(r), bar)
  out
}

# (An older plan_to_text lived here and was shadowed by the fuller definition
# further down -- same name, so the later one always won. Removed: it rendered
# neither the domain lens, the mode rationale nor the narrative target.)

# Render a consensus object as readable markdown-ish plain text (for the
# clipboard and the PDF export). If `plan` is supplied it is appended as a
# combined "consensus + plan" report.
# ---- Debate-quality scorecard renderers (from debate_quality()) --------------
# One-line, app-specific remediation tip per dimension -- shown only for a Low band.
.quality_tips <- c(
  "Evidence grounding"    = "seat a Perplexity (web) agent and set agents' evidence preference to empirical.",
  "Critical engagement"   = "raise Skepticism dials or add a devil's-advocate role; try Oxford mode.",
  "Argument connectivity" = "add rounds and a stronger moderator provider; have agents engage prior points.",
  "Reasoning integrity"   = "apply stricter critical rules, use stronger models, and lower Creativity dials.",
  "Idea productivity"     = "raise Creativity dials, add rounds, and activate more discussion dimensions.")
.tip_for <- function(name) { t <- .quality_tips[name]; if (is.na(t)) NULL else unname(t) }

# Plain-text block for the text PDF / clipboard.
# One line describing citation integrity across the debate, or "" when the run
# predates the check (old sessions carry no citation field). Deliberately NOT
# folded into the quality index -- see debate_quality().
.citation_line <- function(q) {
  cs <- q$citations
  if (is.null(cs) || is.null(cs$turns) || cs$turns == 0) return("")
  if (cs$suspect == 0)
    return(sprintf("Citations: %d turn(s) checked, %d properly sourced, none unsupported.",
                   cs$turns, cs$sourced))
  parts <- c(if (cs$unsourced_markers > 0)
               sprintf("%d turn(s) cited with nothing behind the markers", cs$unsourced_markers),
             if (cs$uncapable_sources > 0)
               sprintf("%d turn(s) produced sources from a provider that cannot retrieve",
                       cs$uncapable_sources))
  sprintf("Citations: %d of %d turn(s) suspect -- %s.",
          cs$suspect, cs$turns, paste(parts, collapse = "; "))
}

quality_text <- function(q) {
  if (is.null(q) || !isTRUE(q$enough_data))
    return("DEBATE QUALITY\n  Not enough moderated structure to score.\n")
  lines <- c("DEBATE PROCESS QUALITY", sprintf("  Overall: %s (process score %d/100)%s", q$label, q$index,
                                               if (length(q$capped)) paste0(" -- capped: ", paste(q$capped, collapse = "; ")) else ""))
  for (d in q$dims) {
    lines <- c(lines, sprintf("  - %s: %s (%s)", d$name, d$band, d$raw))
    tip <- if (identical(d$band, "Low")) .tip_for(d$name) else NULL
    if (!is.null(tip)) lines <- c(lines, sprintf("      -> To improve: %s", tip))
  }
  if (!is.null(q$convergence))
    lines <- c(lines, sprintf("  Confidence: %s (%d%% -> %d%%)",
                              q$convergence$dir, round(q$convergence$first), round(q$convergence$last)))
  cl <- .citation_line(q)
  if (nzchar(cl)) lines <- c(lines, paste0("  ", cl))
  lines <- c(lines, sprintf("  (Process rigour over %d moderated round%s; not a verdict on correctness.)",
                            q$n_rounds, if (q$n_rounds != 1) "s" else ""))
  paste(lines, collapse = "\n")
}
# htmltools card for the consensus HTML/PDF and the live app card (same markup).
quality_html <- function(q) {
  card <- function(...) htmltools::tags$div(class = "info-card", style = "border-left-color:#6C5CE7;", ...)
  if (is.null(q) || !isTRUE(q$enough_data))
    return(card(htmltools::tags$h5("Debate process quality"),
                htmltools::tags$p(htmltools::tags$em("Not enough moderated structure to score yet."))))
  lc   <- switch(q$label, Robust = "#1E8449", Moderate = "#B9770E", Shallow = "#C0392B", "#5B6B7A")
  bcol <- function(b) switch(b, High = "#1E8449", Medium = "#B9770E", Low = "#C0392B", "#5B6B7A")
  rows <- lapply(q$dims, function(d) {
    tip <- if (identical(d$band, "Low")) .tip_for(d$name) else NULL
    tip_el <- if (!is.null(tip)) htmltools::tags$div(
      style = "font-size:0.82em; color:#C0392B; margin:2px 0 0 1.1em;",
      htmltools::tags$em(paste0("→ To improve: ", tip))) else NULL
    htmltools::tags$li(
      htmltools::tags$b(d$name), " — ",
      htmltools::tags$span(style = paste0("color:", bcol(d$band), "; font-weight:600;"), d$band),
      htmltools::tags$span(class = "text-muted", paste0("  (", d$raw, ")")),
      tip_el)
  })
  conv <- if (!is.null(q$convergence)) htmltools::tags$p(
    htmltools::tags$b("Confidence: "),
    sprintf("%s (%d%% → %d%%)", q$convergence$dir, round(q$convergence$first), round(q$convergence$last))) else NULL
  # Red only when something is actually suspect; a clean result reads as reassurance.
  cline <- .citation_line(q)
  cit <- if (nzchar(cline)) htmltools::tags$p(
    style = paste0("margin:4px 0 0 0; font-size:0.9em; color:",
                   if (isTRUE(q$citations$suspect > 0)) "#C0392B" else "#1E8449", ";"),
    cline) else NULL
  card(
    htmltools::tags$h5("Debate process quality"),
    htmltools::tags$p(style = paste0("font-size:1.15em; color:", lc, "; font-weight:700; margin:2px 0;"),
                      sprintf("%s — process score %d / 100", q$label, q$index)),
    if (length(q$capped)) htmltools::tags$p(style = "margin:0 0 4px 0; font-size:0.9em; color:#8A5A00;",
                                            paste0("Capped: ", paste(q$capped, collapse = "; "), ".")),
    htmltools::tags$p(style = "margin:0 0 4px 0; font-size:0.85em; color:#555;",
                      "How the debate was conducted, not whether its conclusions are right."),
    htmltools::tags$ul(rows), conv, cit,
    htmltools::tags$p(class = "text-muted", style = "font-size:0.85em;",
      sprintf("Process rigour over %d moderated round%s; not a verdict on correctness.",
              q$n_rounds, if (q$n_rounds != 1) "s" else "")))
}

consensus_to_text <- function(con, topic = "", plan = NULL, quality = NULL, plan_inputs = NULL, cae = NULL, kg = NULL, replicates = NULL, coverage = NULL, methods = NULL) {
  if (is.null(con)) return("(no consensus generated yet)")
  bullets <- function(x) { x <- unlist(x); if (length(x) == 0) "  (none)" else paste0("  - ", x, collapse = "\n") }
  dm <- con$decision_matrix
  dm_txt <- if (!is.null(dm) && length(dm) > 0) {
    rows <- lapply(dm, function(r) list(r$option %||% "", r$pros %||% "", r$cons %||% "", r$verdict %||% ""))
    paste(.ascii_table(c("Option", "Pros", "Cons", "Verdict"), rows, c(16L, 26L, 26L, 12L)), collapse = "\n")
  } else "  (none)"
  # Coerce defensively: the model may return final_output as a JSON array of
  # lines rather than a single string; unlist+paste keeps `fo` scalar so the
  # nzchar() gate can't hit R 4.4's "condition has length > 1" error.
  fo <- trimws(paste(unlist(con$final_output %||% ""), collapse = "\n"))
  consensus_body <- paste0(
    "CONSENSUS SYNTHESIS\n",
    if (nzchar(topic)) paste0("Topic: ", topic, "\n") else "",
    if (!is.null(quality)) paste0("\n", quality_text(quality), "\n") else "",
    if (!is.null(coverage)) paste0("\n", coverage_text(coverage), "\n") else "",   # R/dimension_coverage.R
    if (nzchar(fo)) paste0("\n## Final Output / Deliverable\n", fo, "\n") else "",
    if (exists("resolution_text", mode = "function") && nzchar(resolution_text(con))) paste0("\n", resolution_text(con)) else "",
    "\n## Consensus\n", con$consensus %||% "",
    "\n\n## Minority Report\n", con$minority_report %||% "",
    "\n\n## Confidence Interval\n", con$confidence_interval %||% "",
    "\n\n## Open Questions\n", bullets(con$open_questions),
    "\n\n## Recommendations\n", bullets(con$recommendations),
    "\n\n## Future Experiments\n", bullets(con$future_experiments),
    "\n\n## Decision Matrix\n", dm_txt, "\n",
    if (cae_for_synthesis(cae)) paste0("\n", cae_claims_text(cae, con$claim_audit), "\n") else "",
    if (exists("amap_report_text", mode = "function")) { a <- tryCatch(amap_report_text(cae, topic, kg = kg), error = function(e) ""); if (nzchar(a)) paste0("\n", a) else "" } else "",
    # repeat runs and what they agree on (R/replicates.R)
    if (exists("replicate_text", mode = "function") && length(replicates$runs)) paste0("\n", replicate_text(replicates)) else "",
    # Methods and reproducibility, as the appendix (R/methods_record.R)
    if (!is.null(methods)) paste0("\n\n", methods_text(methods), "\n") else ""
  )
  # Combined report: plan FIRST, then the consensus.
  if (!is.null(plan)) paste0(plan_to_text(plan, topic, plan_inputs), "\n", strrep("=", 60),
                             "\n\n", consensus_body) else consensus_body
}

# Dependency-free PDF: render wrapped monospaced text across A4 pages using the
# Belt-and-suspenders against aggressive temp cleaners: recreate R's session
# tempdir if it was deleted mid-run, and ensure the directory for `path` exists,
# so temp/PDF writes don't fail with "cannot open the connection". Returns path.
ensure_writable <- function(path = NULL) {
  td <- tempdir()
  if (!dir.exists(td)) dir.create(td, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(path)) {
    d <- dirname(path)
    if (nzchar(d) && !dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(path)
}

# base graphics device (no pandoc/LaTeX needed). Uses cairo_pdf when available
# (better UTF-8 handling), falling back to pdf().
text_to_pdf <- function(text, file, title = NULL, subtitle = NULL) {
  ensure_writable(file)
  raw <- unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE))
  # Lines already within the wrap width are kept VERBATIM (spaces preserved),
  # so pre-formatted content -- e.g. the ASCII decision-matrix table -- stays
  # aligned. Only genuinely over-width prose is word-wrapped (which collapses
  # runs of whitespace, acceptable for prose but not for tables).
  wrapped <- unlist(lapply(raw, function(l) {
    if (!nzchar(l)) return("")
    if (nchar(l) <= 92) return(l)
    strwrap(l, width = 92)
  }))
  if (!is.null(title) && nzchar(title)) {
    header <- c(title, strrep("=", min(nchar(title), 92)))
    if (!is.null(subtitle) && nzchar(subtitle)) header <- c(header, subtitle)  # e.g. coordinator
    wrapped <- c(header, "", wrapped)
  }
  if (length(wrapped) == 0) wrapped <- " "
  per_page <- 56L
  # Build pages, honouring an explicit form-feed ("\f") line as a hard page
  # break (used to start moderator comments on a fresh page) plus the normal
  # per_page overflow break.
  pages_list <- list(); cur <- character(0)
  flush <- function() { pages_list[[length(pages_list) + 1L]] <<- cur; cur <<- character(0) }
  for (l in wrapped) {
    if (identical(l, "\f")) { flush(); next }
    if (length(cur) >= per_page) flush()
    cur <- c(cur, l)
  }
  flush()
  pages_list <- Filter(function(pg) length(pg) > 0, pages_list)
  if (length(pages_list) == 0) pages_list <- list(" ")
  opened <- tryCatch({ grDevices::cairo_pdf(file, width = 8.27, height = 11.69, onefile = TRUE); TRUE },
                     error = function(e) FALSE)
  if (!opened) grDevices::pdf(file, width = 8.27, height = 11.69)
  on.exit(grDevices::dev.off(), add = TRUE)
  old <- graphics::par(mar = c(0.4, 0.6, 0.4, 0.6)); on.exit(graphics::par(old), add = TRUE)
  y <- seq(0.985, 0.015, length.out = per_page)
  for (pg in pages_list) {
    graphics::plot.new(); graphics::plot.window(c(0, 1), c(0, 1))
    for (i in seq_along(pg)) {
      # The billing cost line (R/billing.R) in bold, 14 pt (the device's base size is 12 pt).
      cost <- startsWith(pg[i], "COST OF THIS REPORT:")
      graphics::text(0.02, y[i], pg[i], adj = c(0, 1), cex = if (cost) 14 / 12 else 0.7, font = if (cost) 2 else 1, family = "mono")
    }
  }
  file
}

# =============================================================================
# EXACT-FORMAT (HTML) PDF EXPORT
# -----------------------------------------------------------------------------
# Renders the SAME styled HTML shown on screen (turn cards, info cards, the
# decision-matrix table, confidence badges, colours) to a real PDF via headless
# Chrome (chromote). Callers fall back to text_to_pdf() if chromote/Chrome is
# unavailable, so a download never fails.
# =============================================================================

# CSS mirroring www/custom.css (self-contained; print-color-adjust keeps the
# card backgrounds/accents in the PDF).
.PDF_CSS <- "
  body { font-family: 'Times New Roman', Times, Georgia, serif; color:#1f2933; font-size:15px; line-height:1.5; margin:0; overflow-wrap:break-word; word-break:break-word; }
  h1 { font-size:25px; color:#2C5F8A; border-bottom:2px solid #2C5F8A; padding-bottom:4px; }
  h2 { font-size:20px; color:#2C5F8A; margin:20px 0 8px 0; border-top:1px solid #DFE1E6; padding-top:12px; }
  h2.newpage { page-break-before: always; break-before: page; border-top:none; margin-top:0; padding-top:0; }
  .doc-meta { color:#5B6B7A; font-size:15px; font-weight:600; margin:2px 0 12px 0; }
  .turn-card { border-left:3px solid #2C5F8A; padding:8px 12px; margin-bottom:10px; background:#F5F7FA; border-radius:4px; page-break-inside:avoid; }
  .turn-card.turn-error { border-left-color:#C0392B; background:#FDEDEC; }
  .turn-head { font-weight:600; color:#2C5F8A; }
  .turn-body { white-space:pre-wrap; margin-top:4px; }
  .conf-badge { display:inline-block; font-size:85%; padding:1px 8px; border-radius:10px; background:#EAF0F6; color:#2C5F8A; margin-left:6px; }
  .info-card { border:1px solid #DFE1E6; border-left:4px solid #2C5F8A; border-radius:6px; padding:10px 12px; margin-bottom:10px; background:#FFFFFF; page-break-inside:avoid; }
  .info-card.can-break { page-break-inside:auto; break-inside:auto; }   /* a long card may run across pages rather than leave one blank */
  .info-card.can-break tr, .info-card.can-break li { page-break-inside:avoid; break-inside:avoid; }
  .info-card h5 { margin:0 0 6px 0; font-size:17px; }
  .info-card p { margin:2px 0; white-space:pre-wrap; }
  /* bslib supplies .text-muted in the app; the report has no Bootstrap, so
     define it here or the quality card's detail text loses its hierarchy. */
  .text-muted { color:#6B778C; }
  ul { margin:4px 0 4px 0; padding-left:20px; }
  table.dm { border-collapse:collapse; width:100%; font-size:13px; margin-top:4px; }
  table.dm th, table.dm td { border:1px solid #CBD2D9; padding:4px 6px; text-align:left; vertical-align:top; }
  table.dm th { background:#EEF2F6; }
  * { -webkit-print-color-adjust:exact; print-color-adjust:exact; }
  @page { margin:14mm; }
  /* Dedicated LANDSCAPE page for the knowledge-graph image (rest stays portrait). */
  @page kg { size: A4 landscape; margin: 10mm; }
  .kg-landscape { page: kg; page-break-before: always; text-align: center; }
  .kg-landscape h2 { border-top:none; margin:0 0 6px 0; padding-top:0; }
  .kg-landscape img { max-width:100%; max-height:172mm; height:auto; }
  .kg-landscape .cap { color:#5B6B7A; font-size:12px; margin-top:6px; }
"

# `meta` (optional) renders as a line right under the <h1> heading -- used for
# the debate coordinator.
.html_doc <- function(title, body_html, meta = NULL) {
  meta_html <- if (!is.null(meta) && nzchar(meta))
    paste0("<div class='doc-meta'>", htmltools::htmlEscape(meta), "</div>") else ""
  paste0("<!doctype html><html><head><meta charset='utf-8'><title>",
         htmltools::htmlEscape(title), "</title><style>", .PDF_CSS, "</style></head><body>",
         "<h1>", htmltools::htmlEscape(title), "</h1>", meta_html, body_html, "</body></html>")
}

# HTML section for a deliberation plan (used when combining plan + consensus).
# `inputs` carries what the USER supplied -- topic, background, ruleset and the
# design choices -- which lives in Shiny inputs rather than in the plan object.
# Passed rather than stamped onto `plan`, because the plan is saved into every
# session and embedded in consensus reports, and the background can be long.
# Where a plan's mode/moderator came from. The plan report is the record of the
# deliberation that will actually RUN, so presenting the planner's superseded
# recommendation as though it were the setting was actively misleading.
#   "five_role" -- fixed by the panel architecture, no choice possible
#   "user"      -- the user selected it; the planner was told to design around it
#   "planner"   -- the planner chose it freely
#   "topic_finder" -- the user's selection, as the Topic Finder suggested it
.setting_origin <- function(plan, field) {
  chosen <- nzchar(as.character((plan$chosen %||% list())[[field]] %||% ""))
  if (identical(plan$panel %||% "", "five_role") && (identical(field, "mode") || !chosen)) return("five_role")
  if (chosen) return(if (field %in% (plan$structure_from_tf %||% character(0))) "topic_finder" else "user")
  "planner"
}
.origin_note <- function(origin) switch(origin,
  five_role = "fixed by the five-role panel",
  user      = "your selection",
  topic_finder = "the Topic Finder's suggested structure",
  planner   = "planner's choice",
  "")

plan_html <- function(plan, inputs = NULL) {
  plan <- plan_tidy(plan)
  if (is.null(plan)) return("")
  card <- function(title, ...) htmltools::tags$div(class = "info-card", htmltools::tags$h5(title), ...)
  # Long free text: keep the author's line breaks rather than reflowing to a blob.
  para <- function(txt) htmltools::tags$p(style = "white-space:pre-wrap;", txt)
  field <- function(lbl, val) if (nzchar(val %||% ""))
    htmltools::tagList(htmltools::tags$p(htmltools::tags$b(lbl)), para(val)) else NULL
  inputs_card <- if (is.null(inputs)) NULL else {
    rules_note <- if (nzchar(inputs$rules %||% ""))
      paste0("Applied during deliberation: ", if (isTRUE(inputs$rules_debate)) "yes" else "no",
             "  |  at consensus: ", if (isTRUE(inputs$rules_consensus)) "yes" else "no") else ""
    card("Inputs",
         field("Debate title", inputs$title),
         field("Topic", inputs$topic),
         field("Problem details / background", inputs$details),
         field("Narrative / myth type", inputs$narrative),
         if (nzchar(inputs$rules %||% ""))
           htmltools::tagList(
             htmltools::tags$p(htmltools::tags$b("Critical rules"),
                               htmltools::tags$span(class = "text-muted", paste0("  (", rules_note, ")"))),
             para(inputs$rules)) else NULL)
  }
  ul <- function(x) { x <- unlist(x)
    if (length(x) == 0) htmltools::tags$p(htmltools::tags$em("(none)"))
    else htmltools::tags$ul(lapply(x, htmltools::tags$li)) }
  dims <- htmltools::tags$ul(lapply(plan$dimensions, function(d) htmltools::tags$li(
    htmltools::tags$b(d$name %||% ""),
    sprintf(" (importance %.2f) ", suppressWarnings(as.numeric(d$importance %||% NA))),
    htmltools::tags$em(d$why %||% ""))))
  experts <- htmltools::tags$ul(lapply(plan$experts, function(e) htmltools::tags$li(
    # Five-role plans: e$name is the panel label ("Challenger") and e$expertise
    # its planner-assigned domain lens; free plans fall back to the role name.
    htmltools::tags$b(e$name %||% e$role %||% ""),
    if (nzchar(e$dimension %||% "")) paste0(" [leads on: ", e$dimension, "]") else "",
    if (nzchar(e$expertise %||% "")) paste0(" [lens: ", e$expertise, "]") else "",
    " — ", e$reasoning %||% "", " / ", e$evidence %||% "", " ",
    htmltools::tags$em(e$why %||% ""))))
  design_line <- paste0(
    "Panel: ", if (identical(plan$panel %||% "", "five_role"))
      "five-role adversarial scrutiny (Synthesiser verdict at consensus)" else if (identical(plan$panel %||% "", "dimensions")) "one expert per dimension (analytical diversity)" else "planner's free choice",
    "   |   Source: ", plan$source %||% "?",
    "   |   Recommended agents: ", plan$recommended_num_agents %||% "?")
  as.character(htmltools::tagList(
    htmltools::tags$h2("Deliberation Plan"),
    inputs_card,
    card("Design", htmltools::tags$p(design_line),
         if (nzchar(plan$narrative %||% "")) htmltools::tags$p(htmltools::tags$b(plan$narrative)) else NULL,
         if (nzchar(plan$rationale %||% "")) htmltools::tags$p(htmltools::tags$em(plan$rationale)) else NULL),
    card("Dimensions", dims),
    card("Experts", experts),
    card("Debate questions", ul(plan$debate_questions)),
    card("Protocol", htmltools::tags$p(
        htmltools::tags$b("Mode: "), plan$recommended_mode %||% "",
        htmltools::tags$span(class = "text-muted", style = "font-size:0.88em;",
                             paste0(" (", .origin_note(.setting_origin(plan, "mode")), ")")),
        htmltools::tags$b("   Moderator: "), plan$recommended_moderator %||% "",
        htmltools::tags$span(class = "text-muted", style = "font-size:0.88em;",
                             paste0(" (", .origin_note(.setting_origin(plan, "moderator")), ")"))),
      if (nzchar(plan$objective %||% ""))
        htmltools::tags$p(htmltools::tags$b("Objective: "), plan$objective,
          htmltools::tags$span(class = "text-muted", style = "font-size:0.88em;",
                               " (your selection -- the panel and questions were designed for it)"))
      else NULL,
         if (nzchar(plan$mode_rationale %||% ""))
           htmltools::tags$p(htmltools::tags$em(plan$mode_rationale)) else NULL),
    card("Expected agreements", ul(plan$expected_agreements)),
    card("Expected controversies", ul(plan$expected_controversies)),
    card("Evidence required", ul(plan$required_evidence))
  ))
}

# Plain-text plan rendering: the fallback when the HTML->PDF pipeline (chromote)
# is unavailable, mirroring the consensus report's text fallback.
plan_to_text <- function(plan, topic = "", inputs = NULL) {
  plan <- plan_tidy(plan)
  if (is.null(plan)) return("No plan yet. Run the Planner first.")
  b <- function(x) { x <- unlist(x); if (length(x) == 0) "  (none)" else paste0("  - ", x, collapse = "\n") }
  fld <- function(lbl, val) if (nzchar(val %||% "")) paste0("\n", lbl, ":\n", val, "\n") else ""
  inputs_block <- if (is.null(inputs)) "" else paste0(
    "\n## Inputs",
    fld("Debate title", inputs$title),
    fld("Topic", inputs$topic),
    fld("Problem details / background", inputs$details),
    fld("Narrative / myth type", inputs$narrative),
    if (nzchar(inputs$rules %||% ""))
      paste0("\nCritical rules (deliberation: ", if (isTRUE(inputs$rules_debate)) "yes" else "no",
             ", consensus: ", if (isTRUE(inputs$rules_consensus)) "yes" else "no", "):\n",
             inputs$rules, "\n") else "",
    "\n")
  experts <- paste(vapply(plan$experts %||% list(), function(e) paste0(
    "  - ", e$name %||% e$role %||% "",
    if (nzchar(e$dimension %||% "")) paste0(" [leads on: ", e$dimension, "]") else "",
    if (nzchar(e$expertise %||% "")) paste0(" [lens: ", e$expertise, "]") else "",
    " -- ", e$reasoning %||% "", " / ", e$evidence %||% "",
    if (nzchar(e$why %||% "")) paste0(" (", e$why, ")") else ""), character(1)), collapse = "\n")
  dims <- paste(vapply(plan$dimensions %||% list(), function(d) sprintf(
    "  - %s (importance %.2f) %s", d$name %||% "", suppressWarnings(as.numeric(d$importance %||% NA)),
    d$why %||% ""), character(1)), collapse = "\n")
  paste0(
    "DELIBERATION PLAN\n",
    if (nzchar(topic)) paste0("Topic: ", topic, "\n") else "",
    inputs_block,
    "Panel: ", if (identical(plan$panel %||% "", "five_role")) "five-role adversarial scrutiny" else if (identical(plan$panel %||% "", "dimensions")) "one expert per dimension (analytical diversity)" else "free choice",
    " | Source: ", plan$source %||% "?", " | Recommended agents: ", plan$recommended_num_agents %||% "?", "\n",
    if (nzchar(plan$narrative %||% "")) paste0(plan$narrative, "\n") else "",
    if (nzchar(plan$rationale %||% "")) paste0("Rationale: ", plan$rationale, "\n") else "",
    "\n## Dimensions\n", dims,
    "\n\n## Experts\n", experts,
    "\n\n## Debate questions\n", b(plan$debate_questions),
    "\n\n## Protocol\n  Mode: ", plan$recommended_mode %||% "",
    " (", .origin_note(.setting_origin(plan, "mode")), ")",
    if (nzchar(plan$mode_rationale %||% "")) paste0("\n    (", plan$mode_rationale, ")") else "",
    "\n  Moderator: ", plan$recommended_moderator %||% "",
    " (", .origin_note(.setting_origin(plan, "moderator")), ")",
    if (nzchar(plan$objective %||% "")) paste0("\n  Objective: ", plan$objective,
      " (your selection)") else "",
    "\n\n## Expected agreements\n", b(plan$expected_agreements),
    "\n\n## Expected controversies\n", b(plan$expected_controversies),
    "\n\n## Evidence required\n", b(plan$required_evidence), "\n")
}

# Per-round moderator summaries: the last turn of each round carries $moderator.
moderator_rounds <- function(history) {
  if (length(history) == 0) return(list())
  rounds <- sort(unique(vapply(history, function(h) h$round, numeric(1))))
  Filter(Negate(is.null), lapply(rounds, function(r) {
    entries <- Filter(function(h) h$round == r && !is.null(h$moderator), history)
    if (length(entries) == 0) NULL else list(round = r, m = entries[[length(entries)]]$moderator)
  }))
}

# Moderator comments as plain text (appended to text/markdown transcripts).
moderator_comments_text <- function(history) {
  mr <- moderator_rounds(history)
  if (length(mr) == 0) return("")
  j <- function(x) { x <- mod_items(x); if (length(x) == 0) "(none)" else paste(x, collapse = "; ") }   # one item per entry (R/moderator.R)
  blocks <- vapply(mr, function(z) { m <- z$m
    paste0("Round ", z$round, "\n",
           "  Group confidence: ", m$group_confidence_pct %||% "NA", "%\n",
           "  Agreements: ", j(m$agreements), "\n",
           "  Disagreements: ", j(m$disagreements), "\n",
           "  New hypotheses: ", j(m$new_hypotheses), "\n",
           "  Fallacies: ", j(m$fallacies), "\n",
           if (length(m$argument_issues)) paste0("  Reasoning flags (checked): ", j(arg_round_lines(m)), "\n") else "",
           "  Uncertainty: ", m$uncertainty %||% "")
  }, character(1))
  paste0("\n", strrep("=", 60), "\nMODERATOR COMMENTS\n\n", paste(blocks, collapse = "\n\n"), "\n")
}

# Moderator comments as HTML (appended to the styled debate PDF).
moderator_comments_html <- function(history) {
  mr <- moderator_rounds(history)
  if (length(mr) == 0) return("")
  lbl <- function(label, x) { x <- mod_items(x)
    htmltools::tags$p(htmltools::tags$b(paste0(label, ": ")),
                      if (length(x) == 0) htmltools::tags$em("(none)") else paste(x, collapse = "; ")) }
  cards <- lapply(mr, function(z) { m <- z$m
    htmltools::tags$div(class = "info-card",
      htmltools::tags$h5(paste("Round", z$round)),
      htmltools::tags$p(htmltools::tags$b("Group confidence: "), paste0(m$group_confidence_pct %||% "NA", "%")),
      lbl("Agreements", m$agreements), lbl("Disagreements", m$disagreements),
      lbl("New hypotheses", m$new_hypotheses), lbl("Fallacies", m$fallacies),
      if (length(m$argument_issues)) lbl("Reasoning flags (checked)", arg_round_lines(m)),
      htmltools::tags$p(htmltools::tags$b("Uncertainty: "), m$uncertainty %||% ""))
  })
  # `newpage` class forces the moderator section onto a fresh page.
  paste0("<h2 class='newpage'>Moderator Comments</h2>", as.character(htmltools::tagList(cards)))
}

# Full HTML document for the debate transcript (mirrors conversation_view).
# `moderator = TRUE` appends the per-round moderator summaries at the end.
debate_html <- function(topic, history, meta = NULL, moderator = FALSE) {
  cards <- lapply(history, function(h) {
    is_err <- grepl("^\\[ERROR", trimws(h$text))
    conf <- h$confidence %||% NA
    htmltools::tags$div(class = if (is_err) "turn-card turn-error" else "turn-card",
      htmltools::tags$div(class = "turn-head",
        paste0("Round ", h$round, " — ", h$agent, " (", h$provider, ")"),
        if (!is.na(conf)) htmltools::tags$span(class = "conf-badge", paste0("conf ", conf, "%"))),
      htmltools::tags$div(class = "turn-body", h$text))
  })
  body <- as.character(htmltools::tagList(cards))
  if (isTRUE(moderator)) body <- paste0(body, moderator_comments_html(history))
  .html_doc(paste0("Deliberation: ", topic), body, meta = meta)
}

# Full HTML document for the consensus report (mirrors consensus_view). `meta`
# = coordinator line under the heading; `plan` (optional) appends the plan.
consensus_html <- function(topic, con, meta = NULL, plan = NULL, kg_png = NULL, quality = NULL,
                           synthesiser = FALSE, plan_inputs = NULL, cae = NULL, kg = NULL, replicates = NULL, coverage = NULL, methods = NULL) {   # kg: the argument map's fallback without a claim register
  if (is.null(con)) return(.html_doc(paste0("Consensus: ", topic), "<p>No consensus generated.</p>", meta = meta))
  card <- function(title, ..., accent = "#2C5F8A")
    htmltools::tags$div(class = "info-card", style = paste0("border-left-color:", accent, ";"),
                        htmltools::tags$h5(title), ...)
  bullets <- function(x) { x <- unlist(x)
    if (length(x) == 0) htmltools::tags$p(htmltools::tags$em("(none)"))
    else htmltools::tags$ul(lapply(x, htmltools::tags$li)) }
  dm <- con$decision_matrix
  dm_ui <- if (!is.null(dm) && length(dm) > 0)
    htmltools::tags$table(class = "dm",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Option"), htmltools::tags$th("Pros"),
                                               htmltools::tags$th("Cons"), htmltools::tags$th("Verdict"))),
      htmltools::tags$tbody(lapply(dm, function(r) htmltools::tags$tr(
        htmltools::tags$td(r$option %||% ""), htmltools::tags$td(r$pros %||% ""),
        htmltools::tags$td(r$cons %||% ""), htmltools::tags$td(r$verdict %||% ""))))) else NULL
  fo <- trimws(paste(unlist(con$final_output %||% ""), collapse = "\n"))
  body <- htmltools::tagList(
    if (!is.null(quality)) quality_html(quality),
    if (!is.null(coverage)) coverage_html(coverage),
    # The requested artifact itself, shown first and pre-wrapped so drafted text
    # keeps its line breaks. Omitted entirely for open-ended debates (empty fo).
    if (nzchar(fo)) card("Final output / deliverable",
                         htmltools::tags$p(style = "white-space:pre-wrap;", fo), accent = "#0B6E4F"),
    if (exists("resolution_html", mode = "function")) htmltools::HTML(resolution_html(con)),   # how far it was resolved (phase 3)
    card(if (isTRUE(synthesiser)) "Consensus — Synthesiser verdict (five-role panel)" else "Consensus",
         htmltools::tags$p(con$consensus %||% ""), accent = "#1E8449"),
    card("Minority report", htmltools::tags$p(con$minority_report %||% ""), accent = "#C0392B"),
    card("Confidence interval", htmltools::tags$p(con$confidence_interval %||% "")),
    card("Open questions", bullets(con$open_questions)),
    card("Recommendations", bullets(con$recommendations)),
    card("Future experiments", bullets(con$future_experiments)),
    if (!is.null(dm_ui)) card("Decision matrix", dm_ui),
    cae_claims_html(cae, con$claim_audit),
    # the argument map and the position matrix, from the claim register (R/argument_map.R)
    if (exists("amap_report_html", mode = "function")) htmltools::HTML(tryCatch(amap_report_html(cae, topic, kg = kg), error = function(e) "")),
    # repeat runs and what they agree on (R/replicates.R)
    if (exists("replicate_html", mode = "function") && length(replicates$runs)) htmltools::HTML(replicate_html(replicates)),
    # Methods and reproducibility, as the appendix (R/methods_record.R)
    if (!is.null(methods)) methods_html(methods)
  )
  consensus_cards <- as.character(body)
  # Optional final LANDSCAPE page with a static knowledge-graph image, embedded
  # as base64 so the (self-contained) HTML prints without external files.
  kg_section <- ""
  if (!is.null(kg_png) && file.exists(kg_png)) {
    b64 <- jsonlite::base64_enc(readBin(kg_png, "raw", file.info(kg_png)$size))
    kg_section <- paste0(
      "<div class='kg-landscape'><h2>Knowledge Graph</h2>",
      "<img src='data:image/png;base64,", b64, "' alt='Knowledge graph'/>",
      "<div class='cap'>Nodes coloured by type (Claim / Evidence / Question / Assumption / ",
      "Counterargument); edges labelled by relation; red edges = Contradicts / Rejects.</div></div>")
  }
  if (!is.null(plan)) {
    # Combined report: plan FIRST, then the consensus, under a broader title.
    .html_doc(paste0("Deliberation Report: ", topic),
              paste0(plan_html(plan, plan_inputs), "<h2>Consensus</h2>", consensus_cards, kg_section), meta = meta)
  } else {
    .html_doc(paste0("Consensus: ", topic), paste0(consensus_cards, kg_section), meta = meta)
  }
}

# ---- shared report helpers (merged 2026-12-25: Root Cause and the Problem tab had their own copies) ----
#' Text made safe for HTML.
html_esc <- function(x) htmltools::htmlEscape(x %||% "")
#' A bulleted list, or a line saying there is nothing (`empty`).
html_ul <- function(x, empty = "None.") if (length(x)) paste0("<ul>", paste0("<li>", html_esc(x), "</li>", collapse = ""), "</ul>") else paste0("<p><i>", empty, "</i></p>")
#' A report's HTML as plain text, for the PDF made without Chrome.
html_to_plain <- function(h) {
  h <- sub("(?s)^.*<body>", "", h, perl = TRUE)
  h <- gsub("</(h1|h2|h3|p|li|tr|ul|ol|table)>|<br>|<hr>", "\n", h)
  h <- gsub("</td>", " | ", h)
  h <- gsub("<[^>]+>", "", h)
  for (p in list(c("&rarr;", "->"), c("&ldquo;", "\""), c("&rdquo;", "\""), c("&middot;", "-"),
                 c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&")))   # &amp; last
    h <- gsub(p[1], p[2], h, fixed = TRUE)
  gsub("\n{3,}", "\n\n", trimws(h))
}
#' A PDF report: from HTML through Chrome, or from plain text when Chrome
#' cannot make it or `plain` is TRUE (during a run). `html` and `text` are
#' functions, so only the one needed is built. @return TRUE if the HTML route worked
pdf_or_text <- function(file, html, text, title = NULL, subtitle = NULL, plain = FALSE) {
  ok <- !isTRUE(plain) && tryCatch({ html_to_pdf(html(), file); TRUE }, error = function(e) FALSE)
  if (!ok) text_to_pdf(text(), file, title = title, subtitle = subtitle)
  invisible(ok)
}

# Render an HTML string to `file` as PDF via headless Chrome (chromote).
# Errors (no chromote / no Chrome / timeout) propagate so callers can fall back.
html_to_pdf <- function(html, file) {
  if (!requireNamespace("chromote", quietly = TRUE)) stop("chromote not available")
  ensure_writable(file)          # recreate tempdir/target dir if a cleaner nuked it
  tmp <- tempfile(fileext = ".html")
  writeLines(enc2utf8(html), tmp, useBytes = TRUE)
  on.exit(unlink(tmp), add = TRUE)
  url <- paste0("file:///", gsub("\\\\", "/", normalizePath(tmp)))
  # A dedicated Chrome process per export, closed when done. The default
  # chromote process would otherwise stay resident (~250 MB) for the entire app
  # session after the first export -- meaningful on a machine sharing RAM with
  # local models. Costs ~2s of Chrome startup per export, which exports can afford.
  chrome <- chromote::Chromote$new()
  on.exit(try(chrome$close(), silent = TRUE), add = TRUE)
  b <- chromote::ChromoteSession$new(parent = chrome)
  on.exit(try(b$close(), silent = TRUE), add = TRUE, after = FALSE)
  # Register the load listener BEFORE navigating (a fast file:// can otherwise
  # fire the load event before we start waiting -> timeout).
  p <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(url, wait_ = FALSE)
  b$wait_for(p)
  res <- b$Page$printToPDF(printBackground = TRUE)
  writeBin(jsonlite::base64_dec(res$data), file)
  file
}

export_csv_history <- function(history) {
  do.call(rbind, lapply(history, function(h) {
    data.frame(round = h$round, agent = h$agent, provider = h$provider %||% NA,
               confidence = h$confidence %||% NA, text = h$text, stringsAsFactors = FALSE)
  }))
}

# ---- Format renderer --------------------------------------------------------
# Returns list(ok, text, error). 'local' formats never call the LLM.
synthesize_format <- function(cfg, format_name, topic, history, kg = NULL, analytics = NULL,
                              plan = NULL, consensus = NULL, provider_id = NULL, api_key = NULL,
                              use_cache = FALSE, model = NULL) {
  fmt <- cfg_find(cfg$output_formats, format_name)
  if (is.null(fmt)) return(list(ok = FALSE, text = NULL, error = paste("Unknown format:", format_name)))
  if (identical(fmt$kind, "local")) {
    txt <- switch(format_name,
                  "Transcript" = export_txt(history),
                  "JSON" = as.character(export_json(topic, history, kg, analytics, plan, consensus)),
                  export_txt(history))
    return(list(ok = TRUE, text = txt, error = NULL))  # local formats: no LLM call, no usage
  }
  # LLM formats: give the model the transcript + the format's instruction.
  prompt <- paste0(fmt$prompt, "\n\nTopic: ", topic, "\n\nFull transcript:\n\n", export_txt(history))
  if (is.null(model) || !nzchar(model)) model <- meta_default_model(cfg, provider_id)
  res <- llm_chat(cfg, provider_id, list(list(role = "user", content = prompt)), api_key,
                  model = model, max_tokens = META_MAX_TOKENS, temperature = 0.4, reasoning_effort = NULL, use_cache = use_cache)
  meta <- list(usage = res$usage, model = res$model, cached = isTRUE(res$cached))
  if (!isTRUE(res$ok)) return(c(list(ok = FALSE, text = NULL, error = res$error), meta))
  c(list(ok = TRUE, text = res$text, error = NULL), meta)
}

# =============================================================================
# COST / TOKEN ACCOUNTING
# -----------------------------------------------------------------------------
# The app keeps a usage log: one record per LLM call (agent turn, moderator,
# planner, consensus, export). These helpers turn that log into a per-call
# data.frame and a cost breakdown by call type. Cached calls are billed at 0.
# =============================================================================

# Flatten the usage log (list of records from log_usage, server/03_providers_ledger_log.R) to a data.frame.
usage_to_df <- function(usage_log, pricing = NULL) {
  if (length(usage_log) == 0) {
    return(data.frame(call_type = character(), provider = character(), model = character(),
                      prompt_tokens = numeric(), completion_tokens = numeric(),
                      cached = logical(), cost = numeric(), cached_prompt_tokens = numeric(),
                      reasoning_tokens = numeric(), status = character(), phase = character(),
                      usage_reported = logical(), priced = logical(), stringsAsFactors = FALSE))
  }
  num <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA)); if (length(v) != 1) NA_real_ else v }
  do.call(rbind, lapply(usage_log, function(r) {
    pt <- num(r$prompt_tokens); ct <- num(r$completion_tokens)
    # A record from the strict ledger carries its own cost (NA when the provider
    # reported no usage -- unknown, not zero); an older record is priced here.
    cost <- if (isTRUE(r$cached)) 0 else if ("cost" %in% names(r)) num(r$cost)
            else if (!is.null(pricing)) llm_cost(pricing, r$model, pt, ct) else NA_real_
    priced <- if (!is.null(r$priced)) isTRUE(r$priced) else !is.null(pricing$models[[r$model %||% ""]])
    data.frame(call_type = r$call_type %||% "other", provider = r$provider %||% NA_character_,
               model = r$model %||% NA_character_, prompt_tokens = pt, completion_tokens = ct,
               cached = isTRUE(r$cached), cost = cost, cached_prompt_tokens = num(r$cached_prompt_tokens),
               reasoning_tokens = num(r$reasoning_tokens),
               status = r$status %||% (if (isTRUE(r$cached)) "app_cache" else if (is.na(pt) && is.na(ct)) "no_usage_reported" else "billed"),
               phase = r$phase %||% "", usage_reported = if (!is.null(r$usage_reported)) isTRUE(r$usage_reported) else !(is.na(pt) && is.na(ct)),
               priced = priced, stringsAsFactors = FALSE)
  }))
}

# Aggregate a usage data.frame into a per-call-type breakdown with subtotals.
cost_breakdown <- function(df) {
  if (nrow(df) == 0) {
    return(data.frame(call_type = character(), calls = integer(), cached = integer(),
                      prompt_tokens = numeric(), cached_prompt_tokens = numeric(), completion_tokens = numeric(),
                      reasoning_tokens = numeric(), not_reported = integer(), cost_usd = numeric(),
                      stringsAsFactors = FALSE))
  }
  # Preparation (planner, role design before the run) is its own line.
  lab <- ifelse(df$phase %in% "preparation", paste0(df$call_type, " (preparation)"), df$call_type)
  do.call(rbind, lapply(unique(lab), function(t) {
    s <- df[lab == t, ]
    data.frame(call_type = t, calls = nrow(s), cached = sum(s$cached),
               prompt_tokens = sum(s$prompt_tokens, na.rm = TRUE),
               cached_prompt_tokens = sum(s$cached_prompt_tokens, na.rm = TRUE),
               completion_tokens = sum(s$completion_tokens, na.rm = TRUE),
               reasoning_tokens = sum(s$reasoning_tokens, na.rm = TRUE),
               not_reported = sum(s$status %in% "no_usage_reported"),
               cost_usd = round(sum(s$cost, na.rm = TRUE), 6), stringsAsFactors = FALSE)
  }))
}

# =============================================================================
# Claim adjudication in the synthesis (CAE step 4; spec 30)
# -----------------------------------------------------------------------------
# The consensus is told which claims were adjudicated SUPPORTED, CONTRADICTED,
# CONTESTED, UNRESOLVED or not adjudicated, and must build on SUPPORTED claims
# only. The model reports which claims it presents as established; code then
# audits that (premature consensus) and how many open claims the narrative
# discloses. The report's claim section is written by code from the store, so
# the statuses appear exactly as decided -- the model cannot restate them.
# =============================================================================

#' Is there a finished adjudication to hand to the synthesis?
cae_for_synthesis <- function(cae) cae_present(cae) && !is.null(cae$completed_at) && length(cae$claims) > 0

# A function, not a constant: this file loads before claim_adjudicator.R,
# which defines CAE_PROCEDURAL_STATUSES.
.cae_groups_def <- function() list(
  list(key = "SUPPORTED", title = "Supported", note = "survived independent scrutiny within their stated scope"),
  list(key = "CONTRADICTED", title = "Contradicted", note = "refuted on the record -- not to be presented as established"),
  list(key = "CONTESTED", title = "Contested", note = "a strong objection still stands"),
  list(key = "UNRESOLVED", title = "Unresolved", note = "examined, but the evidence or the record does not settle them"),
  list(key = c("WITHDRAWN", "SUPERSEDED", "MODIFIED"), title = "Withdrawn or superseded", note = "no longer asserted"),
  list(key = CAE_PROCEDURAL_STATUSES, title = "Not adjudicated", note = "never independently examined"))

.cae_grouped <- function(cae) {
  sc <- cae_in_scope(cae)
  lapply(.cae_groups_def(), function(g) c(g, list(claims = Filter(function(c) c$resolution_status %in% g$key, sc))))
}

#' The prompt block that tells the synthesis what was decided.
cae_synthesis_block <- function(cae, max_text = 220) {
  if (!cae_for_synthesis(cae)) return("")
  line <- function(c) {
    t <- c$current_text; if (nchar(t) > max_text) t <- paste0(substr(t, 1, max_text), "...")
    sprintf("- [%s]%s %s", c$claim_id, if (identical(c$criticality, "CRITICAL")) " (critical)" else "", t)
  }
  parts <- unlist(lapply(.cae_grouped(cae), function(g) if (length(g$claims))
    c(sprintf("%s -- %s:", toupper(g$title), g$note), vapply(g$claims, line, "")) else character(0)))
  paste0(
    "ADJUDICATED CLAIMS. An independent judge and fixed rules examined the debate's claims; these statuses are ",
    "BINDING for your synthesis:\n", paste(parts, collapse = "\n"), "\n",
    "RULES FOR THIS SYNTHESIS: build the consensus and the recommendations ONLY on SUPPORTED claims. Never present a ",
    "CONTRADICTED, CONTESTED, UNRESOLVED or not-adjudicated claim as established: report contradicted claims as ",
    "rejected, and contested / unresolved / not-adjudicated ones as open (minority report or open questions). Cite ",
    "claim ids in square brackets, e.g. [CLM-000002], wherever you rely on or discuss a claim. In ",
    "'established_claims' list EVERY claim id your consensus, recommendations or final output present as established.\n\n")
}

#' Audit a consensus against the adjudication (spec 31.5-31.6).
#' relied = ids the model says it presents as established, plus ids cited in
#' the recommendations or the deliverable (where citing is relying).
cae_synthesis_audit <- function(cae, con) {
  ids_in <- function(x) unique(regmatches(paste(unlist(x), collapse = " "), gregexpr("CLM-[0-9]{6}", paste(unlist(x), collapse = " ")))[[1]])
  known <- names(cae$claims)
  self <- intersect(.cae_chr(con$established_claims), known)
  relied <- unique(c(self, intersect(ids_in(list(con$recommendations, con$final_output)), known)))
  st <- function(i) cae$claims[[i]]$resolution_status
  premature <- relied[!vapply(relied, function(i) identical(st(i), "SUPPORTED"), logical(1))]
  crit <- premature[vapply(premature, function(i) identical(cae$claims[[i]]$criticality, "CRITICAL"), logical(1))]
  open <- names(Filter(function(c) c$resolution_status %in% c("CONTESTED", "UNRESOLVED", CAE_PROCEDURAL_STATUSES), cae_in_scope(cae)))
  mentioned <- ids_in(list(con$consensus, con$minority_report, con$open_questions, con$recommendations,
                           con$final_output, con$confidence_interval, con$future_experiments))
  list(relied = relied, self_reported = self, premature = premature, premature_critical = crit,
       premature_consensus_rate = if (length(relied)) round(100 * length(premature) / length(relied)) else 0,
       open_claims = open, undisclosed = setdiff(open, mentioned),
       unresolved_disclosure = if (length(open)) round(100 * length(intersect(open, mentioned)) / length(open)) else NA_real_,
       cae_completed_at = cae$completed_at, audited_at = Sys.time())
}

#' Is this consensus out of date with the adjudication (re-run since)?
cae_audit_stale <- function(cae, audit) !is.null(audit) && cae_for_synthesis(cae) &&
  !isTRUE(all.equal(as.numeric(audit$cae_completed_at %||% 0), as.numeric(cae$completed_at)))

# One claim's facts for the report: reason, sources, open objections, falsification.
.cae_claim_facts <- function(cae, c) {
  adj <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
  srcs <- c(c$supporting_evidence_ids, c$opposing_evidence_ids)
  found <- sum(vapply(srcs, function(i) identical(cae$evidence[[i]]$verification_status, "FOUND"), logical(1)))
  open_obj <- Filter(function(ch) (ch$quality_grade %||% 0L) >= 2L && isTRUE(ch$independent) &&
                       !length(.claimant_answers(ch, unname(cae$responses[c$response_ids]))), cae$challenges[c$challenge_ids])
  fal <- if (length(c$falsification_ids)) cae$falsification[[c$falsification_ids[1]]] else NULL
  list(reason = (adj$reasons %||% character(0))[1] %||% "",
       sources = if (length(srcs)) sprintf("%d source(s), %d found in databases", length(srcs), found) else "no source cited",
       objections = vapply(head(unname(open_obj), 2), function(ch) ch$challenge_text, ""),
       falsification = if (!is.null(fal)) sprintf("%s (%s)", fal$falsification_statement, tolower(gsub("_", " ", fal$evaluation_status))) else "",
       narrowed = !identical(c$current_text, c$claim_text), overridden = isTRUE(c$overridden))
}

#' The report section, as HTML (consensus PDF and on screen).
cae_claims_html <- function(cae, audit = NULL) {
  if (!cae_for_synthesis(cae)) return(NULL)
  h <- htmltools::tags
  m <- cae_metrics(cae, audit)
  pc <- function(x) if (is.null(x) || is.na(x)) "n/a" else paste0(x, "%")
  warn <- if (!is.null(audit) && length(audit$premature))
    h$div(class = "info-card", style = "border-left-color:#C62828;",
          h$h5("Premature consensus"),
          h$p(sprintf("The synthesis presents %d claim(s) as established that were not adjudicated Supported: %s.",
                      length(audit$premature), paste(audit$premature, collapse = ", "))))
  stale <- if (cae_audit_stale(cae, audit) || (is.null(audit)))
    h$p(style = "color:#B26A00;", if (is.null(audit)) "This consensus was written without the claim adjudication; regenerate it to align the two." else
        "The claims were re-adjudicated after this consensus was written; regenerate it to align the two.")
  groups <- lapply(Filter(function(g) length(g$claims) > 0, .cae_grouped(cae)), function(g)
    h$div(h$h5(sprintf("%s (%d)", g$title, length(g$claims))), h$p(style = "font-size:0.85em;color:#555;", paste0("Claims that ", g$note, ".")),
          h$ul(lapply(g$claims, function(c) { f <- .cae_claim_facts(cae, c)
            h$li(h$b(c$claim_id), if (identical(c$criticality, "CRITICAL")) " (critical)", ": ", c$current_text,
                 if (f$narrowed) h$em(" -- narrowed by its proponent"), if (f$overridden) h$em(" -- status set by hand"),
                 h$div(style = "font-size:0.85em;color:#555;", f$sources, if (nzchar(f$reason)) paste0(" · ", f$reason)),
                 if (length(f$objections)) h$div(style = "font-size:0.85em;color:#555;", "Outstanding objection: ", paste(f$objections, collapse = " | ")),
                 if (nzchar(f$falsification)) h$div(style = "font-size:0.85em;color:#555;", "Falsification test: ", f$falsification)) }))))
  h$div(class = "info-card", style = "border-left-color:#5F6B76;",
        h$h5("Claim adjudication"),
        h$p(sprintf("%d claims registered, %d in scope. Judge: %s / %s. Coverage %s · counterargument coverage %s · evidence traceability %s · cited sources found in a database %s · premature consensus %s · open claims disclosed in the narrative %s.",
                    m$claims_registered, m$claims_in_scope, cae$judge$provider %||% "?", cae$judge$model %||% "?",
                    pc(m$adjudication_coverage), pc(m$counterargument_coverage), pc(m$evidence_traceability),
                    pc(m$sources_verified), pc(m$premature_consensus_rate), pc(m$unresolved_disclosure))),
        stale, warn, groups)
}

#' The report section, as plain text (clipboard, text PDF).
cae_claims_text <- function(cae, audit = NULL) {
  if (!cae_for_synthesis(cae)) return("")
  m <- cae_metrics(cae, audit)
  pc <- function(x) if (is.null(x) || is.na(x)) "n/a" else paste0(x, "%")
  out <- c("## Claim Adjudication",
           sprintf("%d claims registered, %d in scope. Premature consensus %s; open claims disclosed in the narrative %s.",
                   m$claims_registered, m$claims_in_scope, pc(m$premature_consensus_rate), pc(m$unresolved_disclosure)))
  if (is.null(audit)) out <- c(out, "(This consensus was written without the claim adjudication; regenerate it to align the two.)")
  else if (cae_audit_stale(cae, audit)) out <- c(out, "(The claims were re-adjudicated after this consensus was written; regenerate it.)")
  if (!is.null(audit) && length(audit$premature))
    out <- c(out, paste0("WARNING -- presented as established but not Supported: ", paste(audit$premature, collapse = ", ")))
  for (g in Filter(function(g) length(g$claims) > 0, .cae_grouped(cae))) {
    out <- c(out, "", sprintf("### %s (%d)", g$title, length(g$claims)))
    for (c in g$claims) {
      f <- .cae_claim_facts(cae, c)
      out <- c(out, sprintf("  - %s%s: %s", c$claim_id, if (identical(c$criticality, "CRITICAL")) " (critical)" else "", c$current_text),
               sprintf("      %s%s", f$sources, if (nzchar(f$reason)) paste0("; ", f$reason) else ""))
      if (length(f$objections)) out <- c(out, paste0("      Outstanding objection: ", paste(f$objections, collapse = " | ")))
      if (nzchar(f$falsification)) out <- c(out, paste0("      Falsification test: ", f$falsification))
    }
  }
  paste(out, collapse = "\n")
}
